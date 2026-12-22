(define-module (potato rules)
  #:use-module (ice-9 format)
  #:use-module (ice-9 optargs)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (potato exceptions)
  #:use-module (potato builtins)
  #:use-module (potato makevars)
  #:use-module (potato text)
  #:export(<target-rule>
           <suffix-rule>
           <node>
           %target-rules
           %suffix-rules
           initialize-rules
           first-target-rule-name
           install-alternate-system-driver
           target-rule         :
           suffix-rule         ->
           target-name         $@
           newer-prerequisites $? $$?
           primary-prerequisite $<
           target-basename     $*
           prerequisites       $^ $$^
           build
           probe-build
           current-verbosity
           recipe-failure-count
           string-compose         ~
           silent-compose         ~@
           always-execute-compose ~+
           continue-on-error-compose ~k
           ignore-error-compose   ~-
           serial-recipe
           phony-recipe
           call-with-local-rules
           ))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; GLOBALS

(define %ignore-errors? #f)
(define %continue-on-error? #f)
(define %no-execution? #f)
;; The most jobs to run at once.  A job is the recipes of one target.
(define %jobs 1)
(define %verbosity 2)
(define %ascii? #f)
(define %top-level-targets '())
;; How many recipes have failed so far, not counting ignored failures.
(define %recipe-failures 0)

(define (current-verbosity)
  "The output level: 0 = silent, 1 = terse, 2 = default, 3 = verbose."
  %verbosity)

(define (recipe-failure-count)
  "The number of recipes that have failed since this module was loaded,
not counting ignored failures.  If a build fails and this number is
still the same, it failed for want of a rule or a file."
  %recipe-failures)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HELPER FUNCTIONS


(define (basename str)
  "Strip off the '.ext' part of a filename string."
  (unless (string? str)
    (scm-error 'wrong-type-arg "basename" "Not a string: ~S" (list str) #f))

  (let ((idx (string-index-right str #\.)))
    (if idx
        (substring str 0 idx)
        str)))

(define (base-compose . args)
  "Returns a lambda that appends args together as a string,
adding intermediate spaces.  If an arg is a procedure,
it is evaluated."
  (define (composer)
    ;; Loop over all the args, appending them together as a
    ;; string. Try to be smart about the types of args.
    (let loop ((args args)
               (result ""))
      (cond
       ((null? args)
        result)
       (else
        (let ((arg (car args))
              (effective-arg #f))
          (cond
           ((procedure? arg)
            (set! effective-arg (arg))

            (unless (string? effective-arg)
              (bad-proc-output "~" arg)))

           ((string? arg)
            (set! effective-arg arg))
           (else
            ;; Not a string or procedure?
            ;; Let's just write it, I guess. YOLO!
            (set! effective-arg
              (format #f "~a" arg))))

          ;; Loop, only adding spaces as necessary
          (let ((need-a-space?
                 (and (not (string-null? result))
                      (not (string-null? effective-arg)))))
            (loop
             (cdr args)
             (string-append
              result
              (if need-a-space? " " "")
              effective-arg))))))))
  ;; Mark the procedure as one that only builds a command string and
  ;; has no side effects, so that it is safe to call it just to print
  ;; the command in no-execution mode.
  (set-procedure-property! composer 'potato-compose #t)
  composer)

(define (compose-procedure? proc)
  "True if PROC was made by one of the compose helpers."
  (and (procedure? proc)
       (procedure-property proc 'potato-compose)))

(define (string-compose . args)
  (cons 'default (apply base-compose args)))

(define ~ string-compose)

(define (ignore-error-compose . args)
  (cons 'ignore-error (apply base-compose args)))

(define ~- ignore-error-compose)

(define (silent-compose . args)
  (cons 'silent (apply base-compose args)))

(define ~@ silent-compose)

(define (always-execute-compose . args)
  (cons 'always-execute (apply base-compose args)))

(define ~+ always-execute-compose)

(define (continue-on-error-compose . args)
  (cons 'continue-on-error (apply base-compose args)))

(define ~k continue-on-error-compose)

(define (serial-recipe recipe)
  "Mark RECIPE, which was made by one of the compose helpers, as one that
must not run at the same time as any other recipe marked so.  Returns
RECIPE."
  (set-procedure-property! (cdr recipe) 'potato-serial #t)
  recipe)

(define (phony-recipe recipe)
  "Mark RECIPE, which was made by one of the compose helpers, as one that
doesn't make the file that its target is named after.  Its target is
never up to date, even if there is such a file.  Returns RECIPE."
  (set-procedure-property! (cdr recipe) 'potato-phony #t)
  recipe)

(define (regular-file? filename)
  (unless (string? filename)
    (scm-error 'wrong-type-arg "regular-file?" "Not a string: ~S" (list filename) #f))

  (let ((st (stat filename #f)))
    (eq? (stat:type st) 'regular)))

(define (compute-mtime filename)
  (unless (string? filename)
    (scm-error 'wrong-type-arg "regular-file?" "Not a string: ~S" (list filename) #f))

  (let ((st (stat filename #f)))
    (+ (* 1000000000 (stat:mtime st))
       (stat:mtimensec st))))

(define %system-proc system)

(define (install-alternate-system-driver proc)
  "Give a procure to use rather than the standard 'system' procedure,
installs it as the system driver.  Returns the old system driver."
  (unless (procedure? proc)
    (scm-error 'wrong-type-arg "install-alternate-system-driver" "Not a procedure: ~S" (list proc) #f))
  (let ((old-proc %system-proc))
    (set! %system-proc proc)
    old-proc))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TARGET STRUCT AND METHODS

(define-record-type <target-rule>
  (make-target-rule name prerequisites recipes priority)
  target-rule?
  ;; A filename, for real targets, or just a name for phony targets
  (name          target-rule-get-name target-rule-set-name!)
  ;; A list of filenames and/or phony targets that have target rules
  (prerequisites target-rule-get-prerequisites
                 target-rule-set-prerequisites!)
  ;; A list of strings or procedures
  (recipes       target-rule-get-recipes
                 target-rule-set-recipes!)
  ;; 1 = script-defined. 2 = built-in
  (priority      target-rule-get-priority
                 target-rule-set-priority!))

;; List of all target rules in order of importance
(define %target-rules '())

(define* (target-rule name #:optional (prerequisites '()) #:rest recipes)
  "Register a new target rule.  If there are no RECIPES, the rule just
adds PREREQUISITES to the prerequisites of the target NAME."

  (when (>= %verbosity 3)
    (if (null? prerequisites)
        (out "Target rule: ~a~A~a~%~!" (lquo) name (rquo))
        (out "Target rule: ~a~A~a ~A ~A~%~!" (lquo) name (rquo) (left-arrow) prerequisites)))

  ;; A rule with no recipes only adds to the prerequisites of its
  ;; target.  The recipes come from another target rule for the same
  ;; target, or from a suffix rule.  Only one target rule for a given
  ;; target should have recipes.
  (when (and (not (null? recipes))
             (any (lambda (rule)
                    (and (string=? name (target-rule-get-name rule))
                         (not (null? (target-rule-get-recipes rule)))))
                  %target-rules))
    (format (current-error-port)
            "Warning: overriding the recipes of target ~s with those of a later rule.~%"
            name))

  ;; If any recipes are raw strings, we need to make them into
  ;; (cons 'default string)
  (let ((recipes2
         (map (lambda (recipe)
                (cond
                 ((pair? recipe)
                  recipe)
                     (else
                      (cons 'default recipe))))
              recipes)))

    (let ((rule (make-target-rule name prerequisites recipes2 1)))
      ;; Add to %target-rules
      (set! %target-rules (cons rule %target-rules)))))

;; Alias
(define : target-rule)

(define (first-target-rule-name)
  (if (null? %target-rules)
      #f
      ;; else
      (target-rule-get-name (last %target-rules))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SUFFIX STRUCT AND METHODS

(define-record-type <suffix-rule>
  (make-suffix-rule source-suffix target-suffix recipes priority)
  suffix-rule?
  ;; A string, usually like ".c". Or a string->string proc.
  (source-suffix  suffix-rule-get-source
                  suffix-rule-set-source)
  ;; A string, usually like ".o". Or a string->bool proc.
  (target-suffix  suffix-rule-get-target
                  suffix-rule-set-suffix!)
  ;; A list of strings or procedures
  (recipes       suffix-rule-get-recipes
                 suffix-rule-set-recipes!)
  ;; 1 = script-defined. 2 = built-in
  (priority      suffix-rule-get-priority
                 suffix-rule-set-priority!))

;; The list of all registered suffix rules, most recently defined
;; first.
(define %suffix-rules '())

(define (suffix-rules-in-order)
  "The suffix rules in the order in which they are to be tried: the
rules defined by the script, in the order they were defined, and then
the built-in rules, in the order they were defined."
  (stable-sort (reverse %suffix-rules)
               (lambda (a b)
                 (< (suffix-rule-get-priority a)
                    (suffix-rule-get-priority b)))))

(define (suffix-rule source target . recipes)
  "Register a suffix rule"
  (if (and (string? source)
           (string? target)
           (string=? source target))
      (format (current-error-port)
              "Warning: ignoring invalid suffix rule ~s -> ~s (source and target suffix must differ).~%"
              source target)

      ;; else
      (begin
        ;; FIXME: Typecheck
        (when (>= %verbosity 3)
          (out "Suffix rule: ~a~A~a ~A ~a~A~a~%~!"
                  (lquo) source (rquo) (right-arrow) (lquo) target (rquo)))

        ;; If any recipes are raw strings, we need to make them into
        ;; (cons 'default string)
        (let ((recipes2
               (map (lambda (recipe)
                      (cond
                       ((pair? recipe)
                        recipe)
                       (else
                        (cons 'default recipe))))
                    recipes)))

          (let ((rule (make-suffix-rule source target recipes2 1)))
            (set! %suffix-rules (cons rule %suffix-rules)))))))

;; Alias
(define -> suffix-rule)

(define (call-with-local-rules thunk)
  "Call THUNK, and then forget the rules that it has registered."
  (let ((target-rules %target-rules)
        (suffix-rules %suffix-rules))
    (dynamic-wind
      (const #t)
      thunk
      (lambda ()
        (set! %target-rules target-rules)
        (set! %suffix-rules suffix-rules)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; NODE STRUCT AND METHODS

(define-record-type <node>
  (make-node name status)
  node?
  ;; For a real target, this is a filename. For a phony target it is
  ;; just a label.
  (name      node-get-name node-set-name!)
  ;; N.B.: a node has no parent field.  The nodes form a directed
  ;; acyclic graph, not a tree: a node that is a prerequisite of
  ;; several targets is shared between them, so it may have many
  ;; parents.
  ;; If 'name' is a regular file, mtime holds its last modification
  ;; time in nanoseconds since the epoch. If 'name' does not exist,
  ;; _mtime is #f.
  (mtime     node-get-mtime node-set-mtime!)
  ;; One of 'pass, 'fail, or 'undetermined
  (status    node-get-status node-set-status!)
  ;; Either 'target or 'suffix or 'default
  (rule-type     node-get-rule-type node-set-rule-type!)
  ;; A list of rules
  (rules     node-get-rules node-set-rules!)
  ;; A list of nodes.  For a 'target node, these are its
  ;; prerequisites, all of which must pass.  For a 'suffix node, there
  ;; is one child per rule, the source of that rule, and just one of
  ;; them must pass.
  (children  node-get-children node-set-children!)
  ;; A list of nodes.  For a 'suffix node, these are the prerequisites
  ;; that were added by target rules that have no recipes.  All of
  ;; them must pass.  Otherwise, this is empty.
  (extras    node-get-extras node-set-extras!)
  ;; The rest is the scheduler's.
  ;; The number of the build in which this node was last requested, or
  ;; #f.  The three fields after it only mean something in that build.
  (epoch     node-get-epoch node-set-epoch!)
  ;; The nodes that requested this node, and that are to be told when
  ;; it is PASS or FAIL.
  (waiters   node-get-waiters node-set-waiters!)
  ;; True while the recipes of this node are being run.
  (running   node-running? node-set-running!)
  ;; How far this node is below the top-level target, by way of the
  ;; node that requested it first.  It indents the messages.
  (depth     node-get-depth node-set-depth!)
  ;; True if a suffix rule that matches this node was passed over when
  ;; the node was constructed, because of where the node was being
  ;; constructed from.  Elsewhere, that rule might have applied.
  (pruned    node-pruned? node-set-pruned!)
  )

(define (using-target-rule? node)
  (eq? 'target (node-get-rule-type node)))
(define (using-suffix-rules? node)
  (eq? 'suffix (node-get-rule-type node)))
(define (using-default-rule? node)
  (eq? 'default (node-get-rule-type node)))

(define (set-fail! node)
  (node-set-status! node 'fail))

(define (set-pass! node)
  (node-set-status! node 'pass))

(define (failed? node)
  (eqv? (node-get-status node) 'fail))

(define (passed? node)
  (eqv? (node-get-status node) 'pass))

(define (leaf-node? node)
  (null? (node-get-children node)))

(define (undetermined? node)
  (eq? (node-get-status node) 'undetermined))

(define (any-child-has-passed? node)
  (unless (node? node)
    (scm-error 'wrong-type-arg "any-child-has-passed?" "Not a node: ~S" (list node) #f))
  (when (null? (node-get-children node))
    (scm-error 'misc-error "any-child-has-passed?" "Node ~a has no children"
               (list (node-get-name node)) #t))

  (let ((children (node-get-children node)))
    (any passed? children)))

(define (every-child-has-passed? node)
  (unless (node? node)
    (scm-error 'wrong-type-arg "every-child-has-passed?" "Not a node: ~S" (list node) #f))
  (when (null? (node-get-children node))
    (scm-error 'misc-error "every-child-has-passed?" "Node ~a has no children"
               (list (node-get-name node)) #t))

  (let ((children (node-get-children node)))
    (every passed? children)))

(define (any-child-has-failed? node)
  (unless (node? node)
    (scm-error 'wrong-type-arg "any-child-has-failed?" "Not a node: ~S" (list node) #f))
  (when (null? (node-get-children node))
    (scm-error 'misc-error "any-child-has-failed?" "Node ~a has no children"
               (list (node-get-name node)) #t))

  (let ((children (node-get-children node)))
    (any failed? children)))

(define (every-child-has-failed? node)
  (unless (node? node)
    (scm-error 'wrong-type-arg "every-child-has-failed?" "Not a node: ~S" (list node) #f))
  (when (null? (node-get-children node))
    (scm-error 'misc-error "every-child-has-failed?" "Node ~a has no children"
               (list (node-get-name node)) #t))

  (let ((children (node-get-children node)))
    (every failed? children)))

(define (prerequisites-complete? nodes)
  "True if there is nothing more to do for NODES, a list of
prerequisites all of which must pass."
  (if %continue-on-error?
      ;; Keep going after a failure: every prerequisite gets its turn,
      ;; so that as much as possible is built, even though the node
      ;; that requires them is bound to fail.
      (not (any undetermined? nodes))
      (or (every passed? nodes)
          (any failed? nodes))))

(define (first-unfailed-child node)
  "Returns the first child of this node that has not failed, or #f if
they all have."
  (find (lambda (child)
          (not (failed? child)))
        (node-get-children node)))

(define (selected-suffix-source node)
  "Returns the child of this suffix node whose suffix rule is the one
to use, or #f if there isn't one, or if it isn't known yet.

The children of a suffix node are in order of priority, and the one to
use is the first one that passes.  A child counts only once every
child before it has failed.  A later child may well have passed
already, because some other target required it, but that doesn't let
it jump the queue."
  (let ((child (first-unfailed-child node)))
    (and child
         (passed? child)
         child)))

(define (suffix-sources-complete? node)
  "True if there is nothing more to do for the sources of the suffix
rules of this node: one has been selected, or they have all failed."
  (let ((child (first-unfailed-child node)))
    (or (not child)
        (passed? child))))

(define (children-complete? node)
  "True if there is nothing more to do for the children of this node,
so that the node itself can be decided."
  (cond
   ((leaf-node? node)
    #t)
   ((eqv? 'target (node-get-rule-type node))
    (prerequisites-complete? (node-get-children node)))
   ((eqv? 'suffix (node-get-rule-type node))
    (and (suffix-sources-complete? node)
         (or (prerequisites-complete? (node-get-extras node))
             ;; Without a usable source, the node has failed, and the
             ;; extra prerequisites only matter if we're to keep going.
             (and (not %continue-on-error?)
                  (every-child-has-failed? node)))))
   (else
    #f)))

(define (children-passed? node)
  (cond
   ((null? (node-get-children node))
    #t)
   ((eq? 'target (node-get-rule-type node))
    (every-child-has-passed? node))
   ((eq? 'suffix (node-get-rule-type node))
    (and (selected-suffix-source node)
         (every passed? (node-get-extras node))))
   (else
    #f)))

(define (needed-children node)
  "Returns the children of this node that have yet to be decided, and
that are needed right now to make progress on it.  For a target node
that is all of them.  For a suffix node, the sources are needed one at
a time, in order of priority, and the extra prerequisites are needed
once a source has been selected."
  (cond
   ((eq? 'suffix (node-get-rule-type node))
    (if (suffix-sources-complete? node)
        (filter undetermined? (node-get-extras node))
        (list (first-unfailed-child node))))
   (else
    (filter undetermined? (node-get-children node)))))

(define (has-children? node)
  (if (null? (node-get-children node))
      #f
      #t))

(define (node-recipes node)
  "The recipes that make NODE, whose children have been decided."
  (cond
   ((using-target-rule? node)
    (target-rule-get-recipes (car (node-get-rules node))))
   ((and (using-suffix-rules? node)
         (selected-suffix-source node))
    => (lambda (source)
         ;; There is one suffix rule per child, in the same order.
         (suffix-rule-get-recipes
          (list-ref (node-get-rules node)
                    (list-index (lambda (child) (eq? child source))
                                (node-get-children node))))))
   (else '())))

(define (recipe-marked? node mark)
  "True if a recipe of NODE has been marked with the procedure property
MARK."
  (any (lambda (recipe)
         (and (procedure? (cdr recipe))
              (procedure-property (cdr recipe) mark)))
       (node-recipes node)))

(define (serial-node? node)
  (recipe-marked? node 'potato-serial))

;; Files that were written just before this build.  All that is made
;; from them is made again, whatever the time stamps say: they may be
;; too coarse to tell, or wrong.
(define %changed-files '())
;; Whether each node is one of those files or is made from one.
(define %changed-nodes (make-hash-table))

(define (same-file? a b)
  (or (string=? a b)
      (let ((a (stat a #f))
            (b (stat b #f)))
        (and a b
             (= (stat:dev a) (stat:dev b))
             (= (stat:ino a) (stat:ino b))))))

(define (changed? node)
  "True if NODE, which has been decided, is one of the files that were
written just before this build, or is made from one."
  (and (not (null? %changed-files))
       (let ((entry (hashq-get-handle %changed-nodes node)))
         (if entry
             (cdr entry)
             (let ((result
                    (or (any (lambda (file)
                               (same-file? file (node-get-name node)))
                             %changed-files)
                        (any changed? (used-children node)))))
               (hashq-set! %changed-nodes node result)
               result)))))

(define (used-children node)
  "The children that NODE is made from.  Of the sources of a suffix
node, that is only the selected one."
  (if (using-suffix-rules? node)
      (let ((source (selected-suffix-source node)))
        (if source
            (cons source (node-get-extras node))
            '()))
      (node-get-children node)))

(define (up-to-date? node)
  "Checks if node is up to date:
- it isn't phony
- none of its children is made from a file that was just written
- it has children
- it has an mtime
- all its children, and extra children, have mtimes
- none of its children, or extra children, has a later mtime than its own

Of the children of a suffix node, only the selected source counts."
  (let ((children (used-children node))
        (parent-mtime (node-get-mtime node)))
    (if (or (null? children) (not (integer? parent-mtime))
            (recipe-marked? node 'potato-phony)
            (any changed? children))
        ;; Targets without children are always rebuilt.
        ;; Targets without mtimes are always rebuilt.
        #f
        (let ((children-mtime (map node-get-mtime children)))
          (if (every (lambda (child-mtime)
                       (and (integer? child-mtime)
                            (>= parent-mtime child-mtime)))
                     children-mtime)
              #t
              #f)))))

(define (depth-string depth)
  "The indentation used when printing messages about a node that is
DEPTH levels below the top-level target."
  (make-string (* 2 depth) #\space))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; AUTOMATIC VARIABLES

(define target-name 'unspecified)
(define target-basename 'unspecified)
(define prerequisites '())
(define primary-prerequisite 'unspecified)
(define newer-prerequisites '())

(define (string-append-with-spaces lst)
  "Appends the strings in lst, adding spaces in between."
  (if (null? lst)
      ""
      ;; else
      (fold
       (lambda (elem prev)
         (string-append prev " " elem))
       (car lst)
       (cdr lst))))

(define $@  (lambda () target-name))
(define $*  (lambda () target-basename))
(define $<  (lambda () primary-prerequisite))
(define $$? (lambda () newer-prerequisites))
(define $?  (lambda () (string-append-with-spaces newer-prerequisites)))
(define $$^ (lambda () prerequisites))
(define $^  (lambda () (string-append-with-spaces prerequisites)))

(define (newer-than-node node names)
  "Returns those of NAMES, a list of prerequisites of NODE, that are
newer than it is."
  ;; If this node doesn't have a real file attached, then all
  ;; prerequistes are "newer".
  (if (not (node-get-mtime node))
      names
      ;; Prerequisites that have no mtime or a higher mtime are
      ;; "newer".
      (filter
       (lambda (name)
         (or (not (file-exists? name))
             (and (regular-file? name)
                  (> (compute-mtime name) (node-get-mtime node)))))
       names)))

(define (target-rule-prep-automatic-variables node rule)
  (set! target-name (node-get-name node))
  (set! target-basename (basename target-name))
  (set! prerequisites (target-rule-get-prerequisites rule))
  (set! primary-prerequisite (if (null? prerequisites) "" (car prerequisites)))
  (set! newer-prerequisites (newer-than-node node prerequisites)))

(define (suffix-rule-prep-automatic-variables node rule)
  (set! target-name (node-get-name node))
  ;; For a suffix rule, the basename is the target name with the
  ;; rule's target suffix removed.  This matters when the target
  ;; suffix has more than one dot, or is empty.
  (set! target-basename
    (string-drop-right target-name
                       (string-length (suffix-rule-get-target rule))))
  (set! primary-prerequisite (string-append target-basename (suffix-rule-get-source rule)))
  ;; The source of the suffix rule comes first, and then any
  ;; prerequisites added by target rules that have no recipes.
  (set! prerequisites
    (cons primary-prerequisite
          (delete primary-prerequisite
                  (map node-get-name (node-get-extras node)))))
  (set! newer-prerequisites (newer-than-node node prerequisites)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MIXED METHODS
;; requiring more than one of node, automatic variables, suffix rules
;; and target rules

;; The built-in rules are registered before the build script has had
;; a chance to assign any makevars, so they must look up their
;; makevars when the recipe runs, not when the rule is defined.
(define-syntax-rule ($~ key)
  (lambda () ($ key)))

(define (add-builtins)
  #|
  (-> ".c" ""
    (~ ($~ CC) ($~ CFLAGS) ($~ LDFLAGS) "-o" $@ $<))
  (-> ".f" ""
    (~ ($~ FC) ($~ FFLAGS) ($~ LDFLAGS) "-o" $@ $<))
  (-> ".sh" ""
    (~ "cp" $< $@)
    (~ "chmod a+x" $< $@))
  |#
  (-> ".c" ".o"
    (~ ($~ CC) ($~ CFLAGS) "-c" $<))
  (-> ".f" ".o"
    (~ ($~ FC) ($~ FFLAGS) "-c" $<))
  (-> ".y" ".o"
    (~ ($~ YACC) ($~ YFLAGS) $<))
  (-> ".l" ".o"
    (~ ($~ LEX) ($~ LFLAGS) $<)
    (~ ($~ CC) ($~ CFLAGS) "-c lex.yy.c")
    "rm -f lex.yy.c"
    (~ "mv lex.yy.o" $@))
  (-> ".y" ".c"
    (~ ($~ YACC) ($~ YFLAGS) $<)
    (~ "mv y.tab.c" $@))
  (-> ".l" ".c"
    (~ ($~ LEX) ($~ LFLAGS) $<)
    (~ "mv lex.yy.c" $@))
  (-> ".scm" ".go"
    (~ ($~ GUILD) "compile" ($~ GFLAGS) $<))
  ;; Every rule so far is a built-in rule.  Mark them as such, so that
  ;; the rules defined by the script are tried before them.
  (for-each (lambda (rule)
              (suffix-rule-set-priority! rule 2))
            %suffix-rules))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; OUTPUT AND EVENTS
;;
;; Commands are run by helper threads, but only the controlling
;; thread, the one that called 'build', ever writes to the screen or
;; touches the graph.  Everything the helper threads have to say goes
;; through two first-in first-out queues that are guarded by a mutex.
;; - The output queue holds the text to be written.
;; - The event queue holds the commands that have finished.
;; The controlling thread writes its own messages through the output
;; queue as well, so that all the output comes out in the order in
;; which it was produced.

(define %queue-mutex (make-mutex))
(define %queue-condition (make-condition-variable))
;; Each entry is a pair of 'out or 'err and a string.  Newest first.
(define %output-queue '())
;; Each entry is a pair of a job and a boolean, which is true if the
;; command of the job succeeded.  Newest first.
(define %event-queue '())
;; The events that the controlling thread has taken out of the event
;; queue and has yet to deal with.  Oldest first.  This one belongs to
;; the controlling thread, and needs no mutex.
(define %event-backlog '())

(define (enqueue-output! kind text)
  "Queue TEXT to be written to the current output port, if KIND is
'out, or to the current error port, if it is 'err.  This may be called
from any thread."
  (with-mutex %queue-mutex
    (set! %output-queue (cons (cons kind text) %output-queue))
    (signal-condition-variable %queue-condition)))

(define (enqueue-event! job passed?)
  "Queue the news that the command of JOB has finished.  This may be
called from any thread."
  (with-mutex %queue-mutex
    (set! %event-queue (cons (cons job passed?) %event-queue))
    (signal-condition-variable %queue-condition)))

(define (write-output entries)
  "Write ENTRIES, a list of output queue entries, oldest first."
  (unless (null? entries)
    (for-each (lambda (entry)
                (display (cdr entry)
                         (if (eq? 'err (car entry))
                             (current-error-port)
                             (current-output-port))))
              entries)
    (force-output (current-output-port))
    (force-output (current-error-port))))

(define (flush-output!)
  "Write everything in the output queue.  Only the controlling thread
may call this."
  (write-output
   (with-mutex %queue-mutex
     (let ((entries (reverse %output-queue)))
       (set! %output-queue '())
       entries))))

(define (wait-for-events!)
  "Wait until some command has finished, writing the output of the
commands as it arrives.  Returns the list of events, oldest first.
Only the controlling thread may call this."
  (let loop ()
    (let* ((output+events
            (with-mutex %queue-mutex
              (when (and (null? %output-queue) (null? %event-queue))
                (wait-condition-variable %queue-condition %queue-mutex))
              (let ((output (reverse %output-queue))
                    (events (reverse %event-queue)))
                (set! %output-queue '())
                (set! %event-queue '())
                (cons output events))))
           (events (cdr output+events)))
      (write-output (car output+events))
      (if (null? events)
          (loop)
          events))))

(define (next-event!)
  "Wait until some command has finished, and return the event for it.
Only the controlling thread may call this.

The events are handed out one at a time, although they may arrive
several at a time, so that when dealing with one of them goes wrong,
the others are still there to be found by whoever tidies up."
  (when (null? %event-backlog)
    (set! %event-backlog (wait-for-events!)))
  (let ((event (car %event-backlog)))
    (set! %event-backlog (cdr %event-backlog))
    event))

(define (out spec . args)
  "Like (out SPEC ARGS ...), by way of the output queue.  Only
the controlling thread may call this."
  (let ((text (apply format #f spec args))
        (receiver (message-receiver)))
    (cond
     (receiver
      (receiver text))
     (else
      (enqueue-output! 'out text)
      (flush-output!)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; COMMANDS

(define %spawn
  ;; Guile's 'spawn' procedure, which is new in Guile 3.0.9, or #f.
  (let ((guile (resolve-interface '(guile))))
    (and (module-defined? guile 'spawn)
         (module-ref guile 'spawn))))

(define (asynchronous-commands?)
  "True if commands are run in the background by helper threads.
Otherwise each command is run to completion by the controlling thread,
and so only one job runs at a time.  That is the case when an
alternate system driver is installed, or when this Guile lacks threads
or the 'spawn' procedure."
  (and (eq? %system-proc system)
       %spawn
       (provided? 'threads)))

(define (copy-lines-to-output-queue port kind)
  "Read PORT to its end, queueing what is read, a line at a time."
  (let loop ()
    (let ((line (read-delimited "\n" port 'concat)))
      (unless (eof-object? line)
        (enqueue-output! kind line)
        (loop))))
  (close-port port))

(define (spawn-command! job command)
  "Start the shell command COMMAND in the background, on behalf of
JOB.  Its output goes to the output queue.  When it has finished, that
is announced in the event queue.  Returns the process ID of the
command, or #f if it couldn't be started."
  (let* ((out-pipe (pipe))
         (err-pipe (pipe))
         (input (if (file-port? (current-input-port))
                    (current-input-port)
                    (open-input-file "/dev/null")))
         (pid (catch #t
                (lambda ()
                  (%spawn "/bin/sh" (list "sh" "-c" command)
                          #:input input
                          #:output (cdr out-pipe)
                          #:error (cdr err-pipe)))
                (lambda (key . args)
                  (enqueue-output! 'err
                                   (format #f "Cannot run command: ~s ~s~%"
                                           key args))
                  #f))))
    (close-port (cdr out-pipe))
    (close-port (cdr err-pipe))
    (unless (eq? input (current-input-port))
      (close-port input))
    (call-with-new-thread
     (lambda ()
       (let ((passed?
              (catch #t
                (lambda ()
                  (let ((err-thread
                         (call-with-new-thread
                          (lambda ()
                            (copy-lines-to-output-queue (car err-pipe) 'err)))))
                    (copy-lines-to-output-queue (car out-pipe) 'out)
                    (join-thread err-thread)
                    (and pid
                         (zero? (cdr (waitpid pid))))))
                (lambda (key . args)
                  (enqueue-output! 'err
                                   (format #f "Lost track of command: ~s ~s~%"
                                           key args))
                  #f))))
         ;; This comes after all of the output of the command.
         (enqueue-event! job passed?))))
    pid))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; JOBS
;;
;; A job is the running of the recipes of one node.  The recipes are
;; run in order.  When a recipe is a shell command that is run in the
;; background, the job is set aside until the command has finished.

(define-record-type <job>
  (make-job node recipes variables)
  job?
  (node       job-get-node)
  ;; The recipes that have yet to be run.
  (recipes    job-get-recipes job-set-recipes!)
  ;; The values of the automatic variables for this job.
  (variables  job-get-variables)
  ;; The tag of the recipe whose command is running in the background.
  (opt        job-get-opt job-set-opt!)
  ;; True once a recipe has failed, which ends the job.
  (failed     job-failed? job-set-failed!)
  ;; True once a 'continue-on-error recipe has failed, which doesn't.
  (deferred-failure job-deferred-failure? job-set-deferred-failure!))

;; The number of jobs that have been started and that haven't
;; finished.
(define %running-jobs 0)
;; The number of commands that are running in the background.
(define %pending-commands 0)
;; The process IDs of those commands.  Each entry is a pair of a job
;; and a process ID.
(define %running-commands '())
;; The nodes whose recipes are being run.
(define %running-nodes '())

(define (slot-available?)
  "True if another job may be started."
  (< %running-jobs %jobs))

(define (must-wait-its-turn? node)
  "True if NODE has a serial recipe, and so does a running job."
  (and (serial-node? node)
       (any serial-node? %running-nodes)))

(define (save-automatic-variables)
  (list target-name target-basename prerequisites
        primary-prerequisite newer-prerequisites))

(define (restore-automatic-variables! variables)
  "The automatic variables are global, and the recipes of several jobs
are interleaved, so they are set afresh before each recipe is run."
  (set! target-name (list-ref variables 0))
  (set! target-basename (list-ref variables 1))
  (set! prerequisites (list-ref variables 2))
  (set! primary-prerequisite (list-ref variables 3))
  (set! newer-prerequisites (list-ref variables 4)))

(define (start-job! node on-finish)
  "Start running the recipes of NODE, which is a target node or a
suffix node.  ON-FINISH is called with the node once it is PASS or
FAIL.  That may happen before this procedure returns."
  (let ((recipes
         (cond
          ((using-target-rule? node)
           (let ((rule (car (node-get-rules node))))
             (target-rule-prep-automatic-variables node rule)
             (target-rule-get-recipes rule)))
          (else
           ;; There is one suffix rule per child, in the same order.
           (let* ((source (selected-suffix-source node))
                  (rule (list-ref (node-get-rules node)
                                  (list-index (lambda (child)
                                                (eq? child source))
                                              (node-get-children node)))))
             (when (>= %verbosity 3)
               (out "~A~a~A~a: attempting to make using ~a~A~a ~a ~a~A~a rule~%"
                    (depth-string (node-get-depth node))
                    (lquo) (node-get-name node) (rquo)
                    (lquo) (suffix-rule-get-source rule) (rquo)
                    (right-arrow)
                    (lquo) (suffix-rule-get-target rule) (rquo)))
             (suffix-rule-prep-automatic-variables node rule)
             (suffix-rule-get-recipes rule))))))
    (set! %running-jobs (1+ %running-jobs))
    (set! %running-nodes (cons node %running-nodes))
    (node-set-running! node #t)
    (continue-job! (make-job node recipes (save-automatic-variables))
                   on-finish)))

(define (print-command node opt command)
  (when (= %verbosity 1)
    (out "~a~%" (node-get-name node)))
  (when (or (and (= %verbosity 2) (not (eq? 'silent opt)))
            (= %verbosity 3))
    (out "~A~%" command)))

(define (continue-job! job on-finish)
  "Run the remaining recipes of JOB, one by one, until they have all
been run, or one fails, or one is a command that is run in the
background.  In that last case, 'command-finished!' takes it from
there."
  (let ((node (job-get-node job)))
    (let loop ()
      (cond
       ((or (job-failed? job) (null? (job-get-recipes job)))
        (finish-job! job on-finish))
       (else
        (let* ((opt/recipe (car (job-get-recipes job)))
               (opt (car opt/recipe))
               (recipe (cdr opt/recipe)))
          (job-set-recipes! job (cdr (job-get-recipes job)))
          (job-set-opt! job opt)
          (restore-automatic-variables! (job-get-variables job))
          (cond
           ((and %no-execution?
                 (not (eq? 'always-execute opt)))
            ;; In no-execution mode, recipes are skipped unless they
            ;; are explicitly marked always-execute.
            ;; Print the commands that would have been run.  Arbitrary
            ;; procedures can't be called to see if they'd return a
            ;; command, since they may have side effects.
            (when (or (and (= %verbosity 2) (not (eq? 'silent opt)))
                      (= %verbosity 3))
              (cond
               ((string? recipe)
                (out "~A~%" recipe))
               ((compose-procedure? recipe)
                (out "~A~%" (recipe)))))
            (loop))
           (else
            ;; Recipes are either
            ;; - booleans
            ;; - strings to pass to the shell
            ;; - procedures that return a string which is passed to
            ;;   the shell
            ;; - procedures (that don't return a string) that pass
            ;;   unless they return #f or a non-zero integer, which is
            ;;   treated like an exit status
            ;; OPT is one of 'default, 'ignore-error,
            ;; 'continue-on-error, 'silent, 'always-execute
            (let ((command-or-result
                   (cond
                    ((boolean? recipe)
                     recipe)
                    ((string? recipe)
                     recipe)
                    ((procedure? recipe)
                     (let ((retval (recipe)))
                       (cond
                        ((string? retval) retval)
                        ((eqv? retval #f) #f)
                        ((and (integer? retval) (not (zero? retval))) #f)
                        (else #t))))
                    (else
                     ;; Can't be converted to a viable string or
                     ;; procedure
                     (scm-error 'misc-error "run-recipes!" "bad recipe: ~S"
                                (list recipe) #f)))))
              (cond
               ((boolean? command-or-result)
                (record-recipe-result! job command-or-result)
                (loop))
               (else
                (print-command node opt command-or-result)
                (cond
                 ((asynchronous-commands?)
                  ;; To be continued, in 'command-finished!'.
                  (let ((pid (spawn-command! job command-or-result)))
                    ;; Only now is there a helper thread that will
                    ;; announce that the command has finished.
                    (set! %pending-commands (1+ %pending-commands))
                    (when pid
                      (set! %running-commands
                        (cons (cons job pid) %running-commands)))))
                 (else
                  (record-recipe-result!
                   job (zero? (%system-proc command-or-result)))
                  (loop))))))))))))))

(define (record-recipe-result! job passed?)
  "Note whether the recipe that JOB has just run has PASSED?."
  (unless passed?
    (let ((opt (job-get-opt job)))
      (cond
       ((or %ignore-errors?
            (eq? 'ignore-error opt))
        ;; Ignore this recipe failure and keep going.
        #t)
       ((eq? 'continue-on-error opt)
        ;; Keep going, but don't forget this recipe failure.
        (set! %recipe-failures (1+ %recipe-failures))
        (job-set-deferred-failure! job #t))
       (else
        (set! %recipe-failures (1+ %recipe-failures))
        (job-set-failed! job #t))))))

(define (command-finished! job passed? on-finish)
  "Carry on with JOB now that the command it was waiting for has
finished."
  (set! %pending-commands (1- %pending-commands))
  (set! %running-commands
    (filter (lambda (entry)
              (not (eq? job (car entry))))
            %running-commands))
  (record-recipe-result! job passed?)
  (continue-job! job on-finish))

(define (finish-job! job on-finish)
  "The recipes of JOB are over.  Decide whether its node is PASS or
FAIL."
  (let ((node (job-get-node job)))
    (if (or (job-failed? job) (job-deferred-failure? job))
        (set-fail! node)
        (begin
          (set-pass! node)
          ;; The recipes probably wrote the file.
          (let ((name (node-get-name node)))
            (when (and (file-exists? name)
                       (regular-file? name))
              (node-set-mtime! node (compute-mtime name))))))
    (node-set-running! node #f)
    (set! %running-nodes (delq node %running-nodes))
    (set! %running-jobs (1- %running-jobs))
    (on-finish node)))

(define (run-default-rule! node)
  "The default rule if not other rule exists. It just passes if the
file exists."
  (let ((name (node-get-name node)))
    (if (and (file-exists? name)
             (regular-file? name))
        (begin
          (set-pass! node)
          (node-set-mtime! node (compute-mtime name)))
        ;; else
        (set-fail! node))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; THE BUILD ALGORITHM
;;
;; A build has two phases.  First, 'create-node' constructs a graph of
;; nodes for a top-level target.  Then, 'build' walks that graph,
;; deciding for each node whether it is PASS or FAIL.
;;
;; PHASE 1: CONSTRUCTING THE GRAPH
;;
;; There is exactly one node per target name.  The nodes are kept in a
;; hash table that is shared by all the top-level targets of a run, so
;; a target that is a prerequisite of several others is a single node
;; with several parents.  The graph is directed and acyclic.
;;
;; Every node starts as UNDETERMINED, and records the mtime of its
;; file, if the file exists.  Then the node gets its rules and its
;; children.
;;
;; 1. Target rules have priority.  All the target rules for the name
;;    are gathered, and their prerequisites are combined: first those
;;    of the rule that has recipes, then the rest in script order,
;;    without duplicates.  If one of the rules has recipes, this is a
;;    TARGET node, and its children are the nodes of the combined
;;    prerequisites.  (If several rules have recipes, the last one
;;    defined is used.)
;;
;; 2. Otherwise, the suffix rules are checked in the order in which
;;    they were defined, those of the script before the built-in
;;    ones.  A suffix rule is a candidate if the name ends with its
;;    target suffix and its source, which is the name with the target
;;    suffix replaced by the source suffix, exists as a file or can
;;    itself be made by some rule.  If there are any candidates, this
;;    is a SUFFIX node.  It has one child per candidate, the node of
;;    that candidate's source, in order of priority.  Its extra
;;    children are the nodes of the combined prerequisites from step
;;    1, if there were target rules without recipes.
;;
;; 3. Otherwise, if there were target rules, none of which has
;;    recipes, this is a TARGET node whose only recipe is one that
;;    always passes.  Its children are the nodes of the combined
;;    prerequisites.
;;
;; 4. Otherwise, this is a DEFAULT node, which has no rules and no
;;    children.
;;
;; Three things keep the construction finite.
;; - A name that is still under construction is marked as in progress
;;   in the hash table.  If a prerequisite of a target rule turns out
;;   to be in progress, a target depends on itself, and that is an
;;   error.
;; - A suffix rule whose source is in progress is not a candidate.
;; - A suffix rule is used at most once in a chain of suffix rules.
;;
;; Those last two depend on where a node is being constructed from,
;; and yet there is only one node per name.  So when a source is
;; looked at as a way to make something else, and it turns out to be
;; unmakeable only because a suffix rule was passed over on those
;; grounds, its node is forgotten rather than kept.  It is constructed
;; afresh if it is ever wanted in its own right.
;;
;; PHASE 2: WALKING THE GRAPH
;;
;; The walk is driven by requests.  A node that is needed is
;; requested by the node that needs it ('request!'), and when it
;; becomes PASS or FAIL, the nodes that requested it are woken up to
;; be looked at again ('finish!', 'pump!').  It starts with a request
;; for the root, and the status of the root is the result of the
;; build.  Since nodes are shared, a node that has been requested on
;; behalf of one parent is not set in motion again on behalf of
;; another, which just joins the nodes that are waiting for it.
;;
;; Whenever an UNDETERMINED node is looked at ('advance!'), three
;; questions are asked in turn.
;;
;; A. Are we done with the children?  ('children-complete?')
;; - A node without children: yes.
;; - A TARGET node needs all of its children (AND): yes, if every
;;   child is PASS or if any child is FAIL.
;; - A SUFFIX node needs one of its children (OR), and they are
;;   tried strictly in order of priority.  The first child that is
;;   PASS, when every child before it is FAIL, is the selected
;;   source.  A later child that happens to be PASS already, because
;;   another parent had it built, doesn't count until then.  If every
;;   child is FAIL, yes.  If a source has been selected, then the
;;   extra children are needed as well (AND), as for a TARGET node.
;; If not, request the children that are needed now, in order: all of
;; the children of a TARGET node that are UNDETERMINED, but only the
;; next source of a SUFFIX node, or, once a source is selected, all of
;; its extra children.  Then wait to be woken up.
;;
;; B. Did the children pass?  ('children-passed?')
;; - A node without children: yes.
;; - A TARGET node: yes, if every child is PASS.
;; - A SUFFIX node: yes, if a source has been selected and every
;;   extra child is PASS.
;; If not, the node is FAIL, and none of its recipes are run.
;;
;; C. Is the node up to date?  ('up-to-date?')
;; Yes, if it has children, its file exists, the files of all of its
;; children and extra children exist, and none of them is newer than
;; its own file.  If so, the node is PASS, and none of its recipes are
;; run.  A node without children is never up to date.  Of the children
;; of a SUFFIX node, only the selected source counts here.
;;
;; If the node is not up to date, its rules are run ('decide!'), and
;; they decide whether it is PASS or FAIL.  For a TARGET or a SUFFIX
;; node, that is a job.
;; - A TARGET node runs the recipes of its rule.
;; - A SUFFIX node runs the recipes of the suffix rule that belongs
;;   to its selected source.  If they fail, no other suffix rule is
;;   tried.
;; - A DEFAULT node is PASS if its file exists, and FAIL otherwise.
;; After the recipes of a node have passed, the mtime of the node is
;; read again, since the recipes probably wrote the file.
;;
;; So a target rule without prerequisites has its recipes run every
;; time, and a file that no rule can make is PASS just when it
;; exists.
;;
;; JOBS AND JOB SLOTS
;;
;; A job is the running of the recipes of one node.  At most N jobs
;; run at once, where N is given by --jobs, and is 1 by default.
;;
;; A request for a child is advanced there and then, recursively, all
;; the way down to the nodes that have a job to run or that can be
;; decided on the spot.  But when all N job slots are taken, nothing
;; new is requested and no job is started.  The node that wanted to is
;; set aside, to be looked at again when a job has finished.
;;
;; So with one job slot, this is a depth-first walk: the prerequisites
;; of a target are built one after the other, in the order they are
;; listed, each one completely before the next is looked at.  With
;; more slots, the prerequisites of a target are built together, and
;; they may finish in any order.  Either way, the recipes of a node
;; are not run until its children are done.
;;
;; Recipes may be marked as serial, as those that run tests are.  A
;; node that has one is set aside, too, while the job of another such
;; node is running, even if there is a free slot.
;;
;; Only the controlling thread, the one that called 'build', looks at
;; the graph, runs recipes that are procedures, and writes to the
;; screen.  A recipe that is a shell command is started in the
;; background, and a helper thread waits for it.  The helper thread
;; passes on the output of the command, and the news that it has
;; finished, through queues that are guarded by a mutex.  The
;; controlling thread sleeps on those queues whenever jobs are
;; running and there is nothing else to do.  (If a stand-in for the
;; 'system' procedure is installed, or if Guile can't do this, the
;; controlling thread runs each command itself, and waits for it, so
;; only one job runs at a time.)
;;
;; RUNNING RECIPES
;;
;; The recipes of a job are run in order ('continue-job!').  A job
;; whose recipe is a command in the background is set aside until
;; that command has finished ('command-finished!').
;; - When a recipe fails, the node is FAIL and the rest of the
;;   recipes are not run.
;; - When a recipe made by ~- fails, or any recipe fails while errors
;;   are being ignored, the failure is forgotten.  The rest of the
;;   recipes are run and they decide the status of the node.
;; - When a recipe made by ~k fails, the rest of the recipes are run,
;;   and then the node is FAIL.
;; - With --no-execution, only the recipes made by ~+ are run.  A
;;   recipe that is skipped counts as having passed.
;;
;; FAILURES
;;
;; What happens after a node is FAIL depends on the mode.
;; - Normally, a TARGET node is done with its children as soon as one
;;   of them is FAIL, so the failure goes straight up to the root.
;;   Once the root is decided, nothing more is requested or started.
;;   The jobs that are already running are left to finish, recipes
;;   and all, and then 'execute' doesn't start on the next top-level
;;   target.
;; - With --continue-on-error, question A changes: a TARGET node, and
;;   the extra children of a SUFFIX node, are not done until every
;;   child is PASS or FAIL.  Every node that can be built is built,
;;   although each node above the failure is FAIL.  'execute' goes on
;;   to the next top-level target, and reports failure at the end.
;; - With --ignore-errors, the failures of recipes are forgotten as
;;   they happen, so a node is only FAIL when it is a file that
;;   doesn't exist and that no rule can make, or when a child is FAIL.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; LET'S GO!

(define* (initialize-rules targets builtins? ignore-errors? continue-on-error? no-execution? verbosity ascii?
                           #:optional (jobs 1))
  (set! %target-rules '())
  (set! %suffix-rules '())
  (set! %top-level-targets targets)
  (set! %ignore-errors? ignore-errors?)
  (set! %continue-on-error? continue-on-error?)
  (set! %no-execution? no-execution?)
  (set! %jobs jobs)
  (set! %verbosity verbosity)
  (set! %ascii? ascii?)
  (when builtins?
    (add-builtins)))

(define (unbuildable? node)
  "True if there is no way to make this node: its file doesn't exist
and no rule applies to it."
  (and (using-default-rule? node)
       (not (node-get-mtime node))))

(define (circular-dependency name path)
  "Signals that the target NAME depends on itself.  PATH is the list
of names of the targets that lead to NAME, innermost first."
  (let* ((members (let loop ((path path))
                    (cond
                     ((null? path) '())
                     ((string=? name (car path)) (list name))
                     (else (cons (car path) (loop (cdr path)))))))
         (cycle (append (reverse members) (list name)))
         (text (fold (lambda (elem prev)
                       (string-append prev " -> " elem))
                     (car cycle)
                     (cdr cycle))))
    (scm-error 'misc-error "create-node"
               "Circular dependency: ~A" (list text) #f)))

(define* (create-node name nodes #:optional (suffix-chain '()) (path '()))
  "Returns the node for the target NAME, constructing it and the nodes
of all its prerequisites if necessary.

NODES is a hash table from target names to nodes.  There is exactly
one node per target name, so when several targets share a
prerequisite, they share its node, and the result is a directed
acyclic graph.  While a node is under construction, its entry in NODES
is the symbol 'in-progress.  Meeting such an entry again means that a
target depends on itself, which is an error.

SUFFIX-CHAIN is the list of suffix rules that have been applied, one
after the other, to get from an ancestor to this node.  PATH is the
list of names of the targets that led to this one, innermost first."
  (let ((existing (hash-ref nodes name)))
    (cond
     ((eq? existing 'in-progress)
      (circular-dependency name path))
     (existing
      existing)
     (else
      (hash-set! nodes name 'in-progress)
      (let ((node (construct-node name nodes suffix-chain path)))
        (hash-set! nodes name node)
        node)))))

(define (construct-node name nodes suffix-chain path)
  "Does the work of create-node for a target that has no node yet."
  (let ((node (make-node name 'undetermined))
        (path (cons name path)))
    (node-set-children! node '())
    (node-set-extras! node '())
    (node-set-rules! node '())
    (node-set-rule-type! node 'default)

    ;; Try to the file's modification time.
    (when (file-exists? name)
      (when (not (regular-file? name))
        (not-a-regular-file "create-node" name))
      (when (not (access? name R_OK))
        (no-read-access-to-file "create-node" name))
      (node-set-mtime! node (compute-mtime name)))

    ;; Search for matching target rules.  There may be several: at
    ;; most one that has recipes, and any number that only add
    ;; prerequisites.
    ;; N.B: here we assume target rule names are exclusively strings.
    (let* ((has-recipes? (lambda (rule)
                           (not (null? (target-rule-get-recipes rule)))))
           ;; In the order they appear in the script.
           (target-rules (filter (lambda (rule)
                                   (string=? name (target-rule-get-name rule)))
                                 (reverse %target-rules)))
           (recipe-rules (filter has-recipes? target-rules))
           ;; If more than one rule has recipes, the last one wins.
           (recipe-rule (if (null? recipe-rules) #f (last recipe-rules)))
           ;; The prerequisites of the rule that has the recipes come
           ;; first, so that the primary prerequisite is one of its
           ;; own.  The rest are in script order.
           (prereqs (delete-duplicates
                     (append (if recipe-rule
                                 (target-rule-get-prerequisites recipe-rule)
                                 '())
                             (append-map target-rule-get-prerequisites
                                         target-rules))))
           ;; Oooh, recursion!
           (create-prerequisites
            (lambda ()
              (map (lambda (prereq)
                     (create-node prereq nodes '() path))
                   prereqs)))
           (set-target-rule!
            (lambda (recipes)
              ;; The node gets a rule of its own, which has all of the
              ;; prerequisites.
              (node-set-rules! node (list (make-target-rule name prereqs
                                                            recipes 1)))
              (node-set-rule-type! node 'target)
              (node-set-children! node (create-prerequisites)))))

      (when recipe-rule
        (set-target-rule! (target-rule-get-recipes recipe-rule)))

      ;; If no recipes found so far, search for suffix rules.
      (unless recipe-rule
        (for-each
         (lambda (rule)
           (let* ((targ (suffix-rule-get-target rule))
                  (src (suffix-rule-get-source rule))
                  ;; For suffix rules, there will be exactly one child
                  ;; per rule and the name of the child is constructed
                  ;; from a suffix and the parent's name.
                  (prereq (and (string-suffix? targ name)
                               (string-append
                                (string-drop-right name (string-length targ))
                                src))))
             (cond
              ((not prereq)
               ;; This rule is for some other suffix.
               #f)
              ((or
                ;; A given suffix rule is used only once in a chain of
                ;; suffix rules.  Otherwise a rule with an empty target
                ;; suffix, which matches every name, would recurse
                ;; forever.
                (memq rule suffix-chain)
                ;; Nor may a suffix rule lead back to a target that is
                ;; still under construction, such as when there are
                ;; both ".a" -> ".b" and ".b" -> ".a" rules.
                (eq? 'in-progress (hash-ref nodes prereq)))
               ;; Such a rule just doesn't apply here.  It might, if
               ;; this node were reached some other way.
               (node-set-pruned! node #t))
              (else
               (let* ((fresh? (not (hash-ref nodes prereq)))
                      ;; Note the recursion here.
                      (child (create-node prereq nodes
                                          (cons rule suffix-chain)
                                          path)))
                 ;; A suffix rule only applies if its source exists or
                 ;; can be made.  This is what lets a hand-written
                 ;; "foo.c" be used when there is also a ".y" -> ".c"
                 ;; rule, but no "foo.y".
                 (cond
                  ((not (unbuildable? child))
                   (node-set-rules! node (cons rule (node-get-rules node)))
                   (node-set-rule-type! node 'suffix)
                   (node-set-children! node
                                       (cons child
                                             (node-get-children node))))
                  ((and fresh? (node-pruned? child))
                   ;; The source was only looked at to see if it could
                   ;; be made, and the answer was no, but only because
                   ;; of where it was looked at from.  Nothing refers
                   ;; to its node.  Forget the node, so that the
                   ;; question is asked afresh if the source is wanted
                   ;; in its own right.
                   (hash-remove! nodes prereq))))))))
         (suffix-rules-in-order))

        ;; The matching suffix rules were accumulated in reverse order.
        ;; As in POSIX make, the rule that was defined first has the
        ;; highest priority.
        (node-set-rules! node (reverse (node-get-rules node)))
        (node-set-children! node (reverse (node-get-children node)))

        (cond
         ((using-suffix-rules? node)
          ;; The recipes come from a suffix rule, and the target rules,
          ;; if any, add to its prerequisites.
          (node-set-extras! node (create-prerequisites)))
         ((not (null? target-rules))
          ;; There are no recipes anywhere.  The target passes as soon
          ;; as its prerequisites have.
          (set-target-rule! (list (cons 'default #t))))))

      ;;(out "matching suffix rules ~S~%~!" (node-get-rules node))
      ;;(out "matching children rules ~S~%~!" (node-get-children node))

      ;; And node is ready to go
      node)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SIGNALS
;;
;; As in POSIX make, when a build is interrupted by SIGHUP, SIGINT,
;; SIGQUIT or SIGTERM, the targets that were being built are removed,
;; since they are probably incomplete but would look up to date to the
;; next build.  Then the signal takes its usual course, which is to
;; end the process.
;;
;; The signal is first passed on to the commands that are running, and
;; they are waited for, so that none is left behind, still writing the
;; file that has just been removed.  That goes for the commands
;; themselves, which are shells.  A program that a shell had started
;; is not sent the signal by us, although it gets one all the same
;; when the signal comes from the terminal, as with Control-C, which
;; goes to every process in the foreground.

;; SIGUSR2 is not one of POSIX make's.  It is treated like the others
;; only if the environment variable POTATO_MAKE_SIGUSR2 is set, so
;; that there is a signal to test this with: shells start background
;; processes with SIGINT and SIGQUIT ignored, for one.
;;
;; It has to be asked for because SIGUSR2 is not ours to take
;; everywhere.  On FreeBSD and on the Hurd, Guile's garbage collector
;; uses it to restart the threads that it has stopped.
(define (interrupting-signals)
  "The signals that interrupt a build."
  (append (list SIGHUP SIGINT SIGQUIT SIGTERM)
          (let ((wanted (getenv "POTATO_MAKE_SIGUSR2")))
            (if (and (defined? 'SIGUSR2)
                     wanted
                     (not (string-null? wanted)))
                (list SIGUSR2)
                '()))))

;; The signal that has interrupted the build, or #f.
(define %interrupted #f)

(define (signal-commands! signum)
  "Send the signal SIGNUM to the commands that are running."
  (for-each (lambda (entry)
              (false-if-exception (kill (cdr entry) signum)))
            %running-commands))

(define (handle-signal signum)
  "This is called in the controlling thread, in the middle of whatever
it was doing, when a signal arrives."
  (signal-commands! signum)
  ;; A second signal only goes to the commands, in case they need
  ;; telling twice.  The build is being wound up already.
  (unless %interrupted
    (set! %interrupted signum)
    (throw 'potato-make-interrupted signum)))

(define (call-with-signal-handlers thunk)
  "Call THUNK with the handlers for the signals that interrupt a build
in place.  A signal that is being ignored is left that way."
  (let ((saved '()))
    (dynamic-wind
      (lambda ()
        (set! %interrupted #f)
        (set! saved
          (filter-map
           (lambda (signum)
             (let ((old (sigaction signum)))
               (and (not (eqv? SIG_IGN (car old)))
                    (begin
                      (sigaction signum handle-signal)
                      (cons signum old)))))
           (interrupting-signals))))
      thunk
      (lambda ()
        (for-each (lambda (entry)
                    (sigaction (car entry) (cadr entry) (cddr entry)))
                  saved)))))

(define (remove-interrupted-targets!)
  "Remove the files of the nodes whose recipes were being run, if the
recipes had got as far as writing them."
  (unless %no-execution?
    (for-each
     (lambda (node)
       (let ((name (node-get-name node)))
         (when (and (file-exists? name)
                    (regular-file? name)
                    ;; The mtime of the node is from before its
                    ;; recipes were run.  A file that they haven't
                    ;; touched is as good as it ever was.
                    (not (eqv? (compute-mtime name) (node-get-mtime node))))
           (enqueue-output! 'err (format #f "Deleting file ~s~%" name))
           (false-if-exception (delete-file name)))))
     %running-nodes))
  (flush-output!))

(define (die-of-signal signum)
  "Let the signal SIGNUM take its usual course."
  (sigaction signum SIG_DFL)
  (kill (getpid) signum)
  ;; The signal is on its way.
  (let loop ()
    (sleep 1)
    (loop)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; THE SCHEDULER

;; The number of the current build.
(define %epoch 0)
;; Nodes to look at again because a node they requested has been
;; decided.  Newest first.
(define %wake '())
;; Nodes to look at again once a job has finished, because they had
;; something to start when every job slot was taken.  Newest first.
(define %starved '())

(define (starve! node)
  (unless (memq node %starved)
    (set! %starved (cons node %starved))))

(define (indent node)
  (depth-string (or (node-get-depth node) 0)))

(define (say node spec . args)
  "Print a message about NODE, if the output is verbose.  SPEC has a
~A for the quoted name of the node."
  (when (>= %verbosity 3)
    (apply out (string-append "~A" spec "~%~!")
           (indent node)
           (string-append (lquo) (node-get-name node) (rquo))
           args)))

(define (request! node parent)
  "PARENT, a node, or #f for a top-level target, needs NODE to be
decided.  Returns true if NODE has been set in motion: that is, unless
NODE had been requested before, or every job slot is taken."
  (cond
   ((eqv? %epoch (node-get-epoch node))
    ;; Somebody else asked first.  Just get in line.
    (when (and parent (not (memq parent (node-get-waiters node))))
      (node-set-waiters! node (cons parent (node-get-waiters node))))
    #f)
   ((not (slot-available?))
    #f)
   (else
    (node-set-epoch! node %epoch)
    (node-set-waiters! node (if parent (list parent) '()))
    (node-set-running! node #f)
    (node-set-depth! node (if parent (1+ (node-get-depth parent)) 0))
    (advance! node)
    #t)))

(define (advance! node)
  "Make what progress can be made on NODE.  Request the children that
it needs, and once its children are done, decide it."
  (let loop ()
    (cond
     ((not (undetermined? node))
      #t)
     ((node-running? node)
      #t)
     ((children-complete? node)
      (decide! node))
     (else
      ;; Request the needed children, in order.  A child that is
      ;; requested for the first time is advanced there and then, all
      ;; the way down, which may well decide it, and so the needs of
      ;; this node are worked out afresh after each one.  With a
      ;; single job slot, this amounts to a depth-first walk.
      (let try ((children (needed-children node)))
        (cond
         ((null? children)
          ;; Everything needed is under way.  Wait to be woken up.
          #t)
         ((request! (car children) node)
          (loop))
         ((not (eqv? %epoch (node-get-epoch (car children))))
          ;; That child has to wait for a job slot, and so do we.
          (say node "Target file ~A is waiting for a job slot.")
          (starve! node))
         (else
          (try (cdr children)))))))))

(define (decide! node)
  "The children of NODE are done.  Decide whether it is PASS or FAIL,
running its recipes if need be."
  (when (has-children? node)
    (say node "Finished prerequisites of target file ~A."))
  (cond
   ((not (children-passed? node))
    (say node "The prerequisites of target file ~A have failed.")
    (set-fail! node)
    (finish! node))
   ((up-to-date? node)
    (say node "Target file ~A is up to date.")
    (set-pass! node)
    (finish! node))
   ((using-default-rule? node)
    (say node "Target file ~A is using the default rule.")
    (run-default-rule! node)
    (finish! node))
   ((not (slot-available?))
    (say node "Target file ~A is waiting for a job slot.")
    (starve! node))
   ((must-wait-its-turn? node)
    ;; Another job is running, and when it finishes, the starved nodes
    ;; are looked at again.
    (say node "Target file ~A is waiting for another serial target.")
    (starve! node))
   (else
    (say node "Target file ~A is not up to date.")
    (if (using-target-rule? node)
        (say node "Target file ~A has a target rule.")
        (say node "Target file ~A has a suffix rule."))
    (start-job! node finish!))))

(define (finish! node)
  "NODE is PASS or FAIL.  Tell the nodes that are waiting for it."
  (when (>= %verbosity 2)
    (out "~A~a~A~a: ~A~A~A~%~!"
         (indent node) (lquo) (node-get-name node) (rquo)
         (if (passed? node) (green) (red))
         (if (passed? node) "PASS" "FAIL")
         (default)))
  (set! %wake (append (node-get-waiters node) %wake))
  (node-set-waiters! node '()))

(define (pump! root)
  "Look again at the nodes that have reason to be looked at: first
those that were waiting for a node that has since been decided, and
then those that were waiting for a job slot, each in the order in
which they started to wait.

Stop as soon as ROOT, the top-level target, is decided.  That may
happen part of the way through, when a failure reaches it, and nothing
more is to be started after that."
  (let loop ()
    (let ((nodes (append (reverse %wake) (reverse %starved))))
      (set! %wake '())
      (set! %starved '())
      (for-each (lambda (node)
                  (when (undetermined? root)
                    (advance! node)))
                nodes)
      ;; Advancing a node only ever uses up job slots, so the starved
      ;; ones can wait for the next job to finish.
      (unless (null? %wake)
        (loop)))))

(define %build-active? #f)

(define* (probe-build root #:optional (changed-files '()))
  "Build ROOT as a probe, regardless of dry-run and global ignore-errors.
Whatever is made from CHANGED-FILES is made again."
  (when %build-active?
    (error "probe-build cannot run inside a recipe"))
  (let ((no-execution? %no-execution?)
        (ignore-errors? %ignore-errors?))
    (dynamic-wind
      (lambda ()
        (set! %no-execution? #f)
        (set! %ignore-errors? #f)
        (set! %changed-files changed-files)
        (hash-clear! %changed-nodes))
      (lambda () (build root))
      (lambda ()
        (set! %no-execution? no-execution?)
        (set! %ignore-errors? ignore-errors?)
        (set! %changed-files '())
        (hash-clear! %changed-nodes)))))

(define* (build root #:optional (nodes (make-hash-table)))
  (let ((was-active? %build-active?))
    (dynamic-wind
      (lambda () (set! %build-active? #t))
      (lambda () (build-internal root nodes))
      (lambda () (set! %build-active? was-active?)))))

(define (build-internal root nodes)
  "Constructs the graph of <node> for the target ROOT, and executes
the recipes therein.  This is where the magic happens.

NODES is a hash table from target names to nodes.  When several
targets are built one after the other, passing the same table to each
call lets them share the nodes they have in common, so that nothing is
built twice."
  (let ((tree (create-node root nodes)))
    (set! %epoch (1+ %epoch))
    (set! %wake '())
    (set! %starved '())
    (set! %running-jobs 0)
    (set! %pending-commands 0)
    (set! %running-commands '())
    (set! %running-nodes '())
    (set! %event-backlog '())
    (when (>= %verbosity 3)
      (out "Begin building target ~a~A~a.~%~!" (lquo) root (rquo)))
    (call-with-signal-handlers
     (lambda ()
    (catch #t
      (lambda ()
        (when (undetermined? tree)
          (request! tree #f))
        (let loop ()
          ;; Once the top-level target is decided, nothing more is
          ;; started.  The jobs that are running are left to finish.
          (when (undetermined? tree)
            (pump! tree))
          (cond
           ((> %running-jobs 0)
            (let ((event (next-event!)))
              (command-finished! (car event) (cdr event) finish!))
            (loop))
           ((undetermined? tree)
            (scm-error 'misc-error "build"
                       "Cannot make progress on target ~S" (list root) #f)))))
      (lambda (key . args)
        ;; Something went badly wrong: most likely, a recipe that is
        ;; a procedure raised an error, or called 'exit'.  The build
        ;; is over, but the commands that are running in the
        ;; background aren't.  Wait for them, so that they don't
        ;; outlive the build, and so that the news of their finishing
        ;; doesn't turn up in the middle of some later build.
        (when (eq? key 'potato-make-interrupted)
          ;; The commands have been sent the signal.  Wait for each
          ;; of them here, and not by way of its helper thread, which
          ;; would go on waiting for the output of any process that
          ;; the command has left behind.
          (for-each (lambda (entry)
                      (false-if-exception (waitpid (cdr entry))))
                    %running-commands)
          (flush-output!)
          (remove-interrupted-targets!)
          (die-of-signal (car args)))
        (let drain ()
          (when (> %pending-commands 0)
            (next-event!)
            (set! %pending-commands (1- %pending-commands))
            (drain)))
        (flush-output!)
        (apply throw key args)))))
    (flush-output!)
    (when (>= %verbosity 1)
      (out "~a~A~a: ~ACOMPLETE~A~%~!"
           (lquo) root (rquo)
           (if (passed? tree) (green) (red))
           (default)))
    ;; Return the command output of the root node
    (passed? tree)))
