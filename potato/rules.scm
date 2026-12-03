(define-module (potato rules)
  #:use-module (ice-9 format)
  #:use-module (ice-9 optargs)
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
           string-compose         ~
           silent-compose         ~@
           always-execute-compose ~+
           continue-on-error-compose ~k
           ignore-error-compose   ~-
           ))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; GLOBALS

(define %ignore-errors? #f)
(define %continue-on-error? #f)
(define %no-execution? #f)
(define %verbosity 2)
(define %ascii? #f)
(define %top-level-targets '())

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
        (format #t "Target rule: ~a~A~a~%~!" (lquo) name (rquo))
        (format #t "Target rule: ~a~A~a ~A ~A~%~!" (lquo) name (rquo) (left-arrow) prerequisites)))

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
          (format #t "Suffix rule: ~a~A~a ~A ~a~A~a~%~!"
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

(define (first-undetermined nodes)
  (find undetermined? nodes))

(define (get-next-child node)
  "Return the next child node to visit: one that is not yet PASS or
FAIL.  For a suffix node, the sources of the suffix rules come before
the extra prerequisites."
  (if (and (eq? 'suffix (node-get-rule-type node))
           (suffix-sources-complete? node))
      (first-undetermined (node-get-extras node))
      (first-undetermined (node-get-children node))))

(define (has-children? node)
  (if (null? (node-get-children node))
      #f
      #t))

(define (up-to-date? node)
  "Checks if node is up to date:
- it has children
- it has an mtime
- all its children, and extra children, have mtimes
- none of its children, or extra children, has a later mtime than its own

Of the children of a suffix node, only the selected source counts."
  (let ((children (if (using-suffix-rules? node)
                      (let ((source (selected-suffix-source node)))
                        (if source
                            (cons source (node-get-extras node))
                            '()))
                      (node-get-children node)))
        (parent-mtime (node-get-mtime node)))
    (if (or (null? children) (not (integer? parent-mtime)))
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

(define (run-target-rule! node)
  "Runs the (singular) target rule associated with this node."
  (unless (node? node)
    (scm-error 'wrong-type-arg "run-target-rule!" "Not a node: ~S" (list node) #f))

  (let ((rules (node-get-rules node)))
    (when (null? rules)
      (scm-error 'misc-error "run-target-rule!" "Node ~S has no target rules"
                 (list (node-get-name node)) #f))
    (unless (= 1 (length rules))
      (scm-error 'misc-error "run-target-rule!" "Node ~S has ~A target rules"
                 (list (node-get-name node) (length rules)) #f))
    (unless (or (leaf-node? node) (every-child-has-passed? node))
      (scm-error 'misc-error "run-target-rule!" "Node ~S: not all children have passed"
                 (list (node-get-name node)) #f))

    (let ((rule (car rules)))
      (target-rule-prep-automatic-variables node rule)
      (run-recipes! node (target-rule-get-recipes rule))
      (let ((status (node-get-status node)))
        status))))

(define (run-suffix-rules! node)
  "Runs the suffix rule of this node that belongs to its selected
source."
  (unless (node? node)
    (scm-error 'wrong-type-arg "run-suffix-rules!" "Not a node: ~S" (list node) #f))

  (let ((rules (node-get-rules node))
        (children (node-get-children node)))
    (when (null? rules)
      (scm-error 'misc-error "run-suffix-rules!" "Node ~S has no rules"
                 (list (node-get-name node)) #f))
    (when (null? children)
      (scm-error 'misc-error "run-suffix-rule!" "Node ~S has no children"
                 (list (node-get-name node)) #f))
    (unless (selected-suffix-source node)
      (scm-error 'misc-error "run-suffix-rule!" "Node ~S: no child has passed"
                 (list (node-get-name node)) #f))
    (unless (= (length rules) (length children))
      (scm-error 'misc-error "run-suffix-rule!" "Node ~S: must have as many children as rules"
                 (list (node-get-name node)) #f))

    ;; There is one rule per child, in the same order.
    (let* ((source (selected-suffix-source node))
           (rule (list-ref rules (list-index (lambda (child)
                                               (eq? child source))
                                             children))))
      (when (>= %verbosity 3)
        (format #t "~A: attempting to make using ~a~A~a ~a ~a~A~a rule "
                (node-get-name node)
                (lquo) (suffix-rule-get-source rule) (rquo)
                (right-arrow)
                (lquo) (suffix-rule-get-target rule) (rquo)))
      (suffix-rule-prep-automatic-variables node rule)
      (run-recipes! node (suffix-rule-get-recipes rule)))

    (when (>= %verbosity 3)
      (if (passed? node)
          (format #t "PASS: ~a~%~!" (node-get-name node))
          (format #t "FAIL: ~a~%~!" (node-get-name node))))
    (node-get-status node)))

(define (run-recipes! node recipes)
  "Runs the recipes on this node, one by one.  Recipes are either
strings, procedures that return strings, or generic procedures.  If a
failure condition happens, mark the node as having failed.

A failed recipe normally ends the run.  The failure of a recipe tagged
'ignore-error is forgotten.  The failure of a recipe tagged
'continue-on-error is remembered: the remaining recipes are still run,
but the node has failed."
  (unless (node? node)
    (scm-error 'wrong-type-arg "run-recipes!" "Not a node: ~S" (list node) #f))
  ;;(unless (and (list? recipes) (not (null? recipes)))
  ;;  (scm-error 'wrong-type-arg "run-recipes!" "Not a non-null list: ~S" (list recipes) #f))

  (let ((i 0)
        (len (length recipes))
        ;; True once a 'continue-on-error recipe has failed.
        (deferred-failure? #f))
    (while (< i len)
      (let* ((opt/recipe (list-ref recipes i))
             (opt (car opt/recipe))
             (recipe (cdr opt/recipe)))
        (when (and %no-execution?
                   (not (eq? 'always-execute opt)))
          ;; In no-execution mode, recipes are skipped unless they are
          ;; explicitly marked always-execute.
          ;; Print the commands that would have been run.  Arbitrary
          ;; procedures can't be called to see if they'd return a
          ;; command, since they may have side effects.
          (when (or (and (= %verbosity 2) (not (eq? 'silent opt)))
                    (= %verbosity 3))
            (cond
             ((string? recipe)
              (format #t "~A~%~!" recipe))
             ((compose-procedure? recipe)
              (format #t "~A~%~!" (recipe)))))
          (set-pass! node)
          (set! i (1+ i))
          (continue))

        ;; Recipes are either
        ;; - strings to pass to system
        ;; - procedures that return a string which is passed
        ;;   to system
        ;; - procedures (that don't return a string) that are executed
        ;;   that pass unless they return #f
        ;; OPT is one of 'default, 'ignore-error, 'continue-on-error,
        ;; 'silent, 'always-execute

        (cond
         ((eq? recipe #t)
          (set-pass! node))

         ((eq? recipe #f)
          (set-fail! node))

         ((string? recipe)
          (when (= %verbosity 1)
            (format #t "~a~%~!" (node-get-name node)))
          (when (or (and (= %verbosity 2) (not (eq? 'silent opt)))
                    (= %verbosity 3))
            (format #t "~A~%~!" recipe))
          (let ((retval (%system-proc recipe)))
            (if (zero? retval)
                (set-pass! node)
                (set-fail! node))))

         ((procedure? recipe)
          (let ((retval (recipe)))
            (cond
             ;; If a procedure returns a string, that string gets
             ;; processed by system.
             ((string? retval)
              (when (= %verbosity 1)
                (format #t "~a~%~!" (node-get-name node)))
              (when (or (and (= %verbosity 2) (not (eq? 'silent opt)))
                        (= %verbosity 3))
                (format #t "~A~%~!" retval))
              (let ((retval2 (%system-proc retval)))
                (if (zero? retval2)
                    (set-pass! node)
                    (set-fail! node))))

             ;; A scheme procedure recipe that returns false.
             ((eqv? retval #f)
              (set-fail! node))

             ;; A scheme procedure recipe that returns an integer,
             ;; which is treated like an exit status.
             ((and (integer? retval) (not (zero? retval)))
              (set-fail! node))

             (else
              ;; Otherwise, this was a procedure that didn't return
              ;; #f, a non-zero integer, or a string, so it gets a pass.
              (set-pass! node)))))

         (else
          ;; Can't be converted to a viable string or procedure
          (scm-error 'misc-error "run-recipes!" "bad recipe: ~S" (list recipe) #f)))

        (when (failed? node)
          (cond
           ((or %ignore-errors?
                (eq? 'ignore-error opt))
            ;; Ignore this recipe failure and keep going.
            (set-pass! node))
           ((eq? 'continue-on-error opt)
            ;; Keep going, but don't forget this recipe failure.
            (set! deferred-failure? #t)
            (set-pass! node))))

        (when (failed? node) (break))
        (set! i (1+ i))))

    (when deferred-failure?
      (set-fail! node))

    (when (passed? node)
      (let ((name (node-get-name node)))
        (when (and (file-exists? name)
                   (regular-file? name))
          (node-set-mtime! node (compute-mtime name)))))))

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
;; PHASE 2: WALKING THE GRAPH
;;
;; The walk is depth-first and iterative.  It starts at the root, and
;; keeps a stack of the nodes between the root and the current node,
;; because a node may have several parents.
;;
;; If the current node is PASS or FAIL, go back up to the node on top
;; of the stack.  If the stack is empty, this is the root, and its
;; status is the result of the build.  Since nodes are shared, a node
;; that was decided on behalf of one parent is never visited again on
;; behalf of another.
;;
;; If the current node is UNDETERMINED, ask three questions in turn.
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
;; If not, go down to the next child that is UNDETERMINED, and start
;; over from there.  The children are visited in order.  For a SUFFIX
;; node, the extra children come after the children.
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
;; If the node is not up to date, its rules are run, and they decide
;; whether it is PASS or FAIL.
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
;; RUNNING RECIPES
;;
;; The recipes of a rule are run in order ('run-recipes!').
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
;;   of them is FAIL, so the failure goes straight up to the root, and
;;   'execute' doesn't start on the next top-level target.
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

(define (initialize-rules targets builtins? ignore-errors? continue-on-error? no-execution? verbosity ascii?)
  (set! %target-rules '())
  (set! %suffix-rules '())
  (set! %top-level-targets targets)
  (set! %ignore-errors? ignore-errors?)
  (set! %continue-on-error? continue-on-error?)
  (set! %no-execution? no-execution?)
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
           (let ((targ (suffix-rule-get-target rule)))
             ;; A given suffix rule is used only once in a chain of
             ;; suffix rules.  Otherwise a rule with an empty target
             ;; suffix, which matches every name, would recurse forever.
             (when (and (string-suffix? targ name)
                        (not (memq rule suffix-chain))
                        ;; Nor may a suffix rule lead back to a target
                        ;; that is still under construction, such as
                        ;; when there are both ".a" -> ".b" and ".b" ->
                        ;; ".a" rules.  Such a rule just doesn't apply.
                        (not (eq? 'in-progress
                                  (hash-ref nodes
                                            (string-append
                                             (string-drop-right
                                              name (string-length targ))
                                             (suffix-rule-get-source rule))))))
               ;; For suffix rules, there will be exactly one child per
               ;; rule and the name of the child is constructed from a
               ;; suffix and the parent's name.
               (let* ((src (suffix-rule-get-source rule))
                      (targ-len (string-length targ))
                      (prereq
                       (string-append
                        (string-drop-right name targ-len)
                        src))
                      ;; Note the recursion here.
                      (child (create-node prereq nodes
                                          (cons rule suffix-chain)
                                          path)))
                 ;; A suffix rule only applies if its source exists or
                 ;; can be made.  This is what lets a hand-written
                 ;; "foo.c" be used when there is also a ".y" -> ".c"
                 ;; rule, but no "foo.y".
                 (unless (unbuildable? child)
                   (node-set-rules! node (cons rule (node-get-rules node)))
                   (node-set-rule-type! node 'suffix)
                   (node-set-children! node
                                       (cons child
                                             (node-get-children node))))))))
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

      ;;(format #t "matching suffix rules ~S~%~!" (node-get-rules node))
      ;;(format #t "matching children rules ~S~%~!" (node-get-children node))

      ;; And node is ready to go
      node)))

(define* (build root #:optional (nodes (make-hash-table)))
  "Constructs the graph of <node> for the target ROOT, and executes
the recipes therein.  This is where the magic happens.

NODES is a hash table from target names to nodes.  When several
targets are built one after the other, passing the same table to each
call lets them share the nodes they have in common, so that nothing is
built twice."
  (let* ((tree (create-node root nodes))
         (node tree)
         ;; The nodes between the root and the current node, innermost
         ;; first.  Since a node may have many parents, this is how we
         ;; find our way back up.
         (stack '()))
    (let ((indent (lambda () (depth-string (length stack)))))
      (when (>= %verbosity 3)
        (format #t "~ABegin building target ~a~A~a.~%~!"
                (indent) (lquo) (node-get-name node) (rquo)))
      (while #t
        (when (>= %verbosity 3)
          (format #t "~AConsidering target ~a~A~a.~%~!"
                  (indent) (lquo) (node-get-name node) (rquo)))
        (if (undetermined? node)
            (begin
              (when (>= %verbosity 3)
                (format #t "~ATarget file ~a~A~a is undetermined.~%~!"
                        (indent) (lquo) (node-get-name node) (rquo))
                (unless (node-get-mtime node)
                  (format #t "~AFile ~a~A~a does not exist.~%~!"
                          (indent) (lquo) (node-get-name node) (rquo))))
              (if (children-complete? node)
                  (begin
                    (when (and (>= %verbosity 3) (has-children? node))
                      (format #t "~AFinished prerequisites of target file ~a~A~a.~%~!"
                              (indent) (lquo) (node-get-name node) (rquo)))
                    (if (children-passed? node)
                        (begin
                          (when (and (>= %verbosity 3) (has-children? node))
                            (format #t "~AThe prerequisites of target file ~a~A~a have passed.~%~!"
                                    (indent) (lquo) (node-get-name node) (rquo)))
                          (if (up-to-date? node)
                            (begin
                              (when (node-get-mtime node)
                                (when (>= %verbosity 3)
                                  (format #t "~ATarget file ~a~A~a is up to date.~%~!"
                                          (indent)
                                          (lquo) (node-get-name node) (rquo))))
                              (set-pass! node))
                            ;; else, not up to date
                            (begin
                              (when (>= %verbosity 3)
                                (format #t "~ATarget file ~a~A~a is not up to date.~%~!"
                                        (indent)
                                        (lquo) (node-get-name node) (rquo)))
                              (cond
                               ((using-target-rule? node)
                                (when (>= %verbosity 3)
                                  (format #t "~ATarget file ~a~A~a has a target rule.~%~!"
                                          (indent)
                                          (lquo) (node-get-name node) (rquo)))
                                (run-target-rule! node))
                               ((using-suffix-rules? node)
                                (when (>= %verbosity 3)
                                  (format #t "~ATarget file ~a~A~a has a suffix rule.~%~!"
                                          (indent)
                                          (lquo) (node-get-name node) (rquo)))
                                (run-suffix-rules! node))
                               ((using-default-rule? node)
                                (when (>= %verbosity 3)
                                  (format #t "~ATarget file ~a~A~a is using the default rule.~%~!"
                                          (indent)
                                          (lquo) (node-get-name node) (rquo)))
                                (run-default-rule! node))
                               (else
                                (error "bad rules")))

                              (if (passed? node)
                                  (when (>= %verbosity 3)
                                    (format #t "~ATarget file ~a~A~a has passed.~%~!"
                                            (indent)
                                            (lquo) (node-get-name node) (rquo)))
                                  (when (>= %verbosity 3)
                                    (format #t "~ATarget file ~a~A~a has failed.~%~!"
                                            (indent)
                                            (lquo) (node-get-name node) (rquo)))))))
                        ;; else, children have failed
                        (begin
                          (when (>= %verbosity 3)
                            (format #t "~AThe prerequisites of target file ~a~A~a have failed.~%~!"
                                    (indent) (lquo) (node-get-name node) (rquo)))
                          (set-fail! node))))
                  ;; else, children aren't complete
                  (begin
                    (when (>= %verbosity 3)
                      (format #t "~AThe prerequisites of target file ~a~A~a are incomplete.~%~!"
                              (indent) (lquo) (node-get-name node) (rquo)))
                    (let ((next (get-next-child node)))
                      (when (>= %verbosity 3)
                        (format #t "~ADescending node ~a~A~a ~a ~a~A~a.~%~!"
                                (indent)
                                (lquo) (node-get-name node) (rquo)
                                (right-arrow)
                                (lquo) (node-get-name next) (rquo)))
                      (set! stack (cons node stack))
                      (set! node next)))))
            ;; else, this node is determined
            (begin
              (if (passed? node)
                  (when (>= %verbosity 2)
                    (format #t "~A~a~A~a: ~APASS~A~%~!"
                            (indent) (lquo) (node-get-name node) (rquo)
                            (green) (default)))
                  (when (>= %verbosity 2)
                    (format #t "~A~a~A~a: ~AFAIL~A~%~!"
                            (indent) (lquo) (node-get-name node) (rquo)
                            (red) (default))))
              (if (not (null? stack))
                  (begin
                    (when (>= %verbosity 3)
                      (format #t "~AAscending node ~a~A~a ~a ~a~A~a.~%~!"
                              (indent)
                              (lquo) (node-get-name node) (rquo)
                              (right-arrow)
                              (lquo) (node-get-name (car stack)) (rquo)))

                    (set! node (car stack))
                    (set! stack (cdr stack)))
                  ;; else, there is no parent to this node
                  (begin
                    (when (>= %verbosity 3)
                      (format #t "~ATarget file ~a~A~a has no parent.~%~!"
                              (indent)
                              (lquo) (node-get-name node) (rquo)))
                    (if (passed? node)
                        (when (>= %verbosity 1)
                          (format #t "~A~a~A~a: ~ACOMPLETE~A~%~!"
                                  (indent)
                                  (lquo) (node-get-name node) (rquo)
                                  (green) (default)))
                        (when (>= %verbosity 1)
                          (format #t "~A~a~A~a: ~ACOMPLETE~A~%~!"
                                  (indent)
                                  (lquo) (node-get-name node) (rquo)
                                  (red) (default))))
                    (break)))))))
    ;; Return the command output of the root node
    (passed? tree)))
