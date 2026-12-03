(define-module (potato make)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 optargs)
  #:use-module (ice-9 getopt-long)
  #:use-module (ice-9 receive)
  #:use-module (potato exceptions)
  #:use-module (potato makevars)
  #:use-module (potato rules)
  #:use-module (potato text)
  #:export (initialize
            execute
            register-extension!)
  #:re-export (%suffix-rules
               lazy-assign    ?=
               assign         :=
               reference      $    Q
               reference-func $$
               target-rule    :
               suffix-rule    ->
               target-name          $@
               target-basename      $*
               newer-prerequisites  $? $$?
               prerequisites        $^ $$^
               primary-prerequisite $<
               string-compose       ~
               silent-compose       ~@
               always-execute-compose ~+
               continue-on-error-compose ~k
               ignore-error-compose ~-
               install-alternate-system-driver
                              ))

(define %version "1.0.2")
(define %registered-extension-ids '())
(define %extension-option-spec '())
(define %extension-help-lines '())
(define %extension-init-hooks '())

;; Asynchronous events.
;; SIGHUP, SIGTERM, SIGINT and SIGQUIT remove the current target
;; unless that target is a directory or the target is a prerequisite
;; of .PRECIOUS or the -n, -q, or -p option was specified.  This
;; deletion shall be reported to the error port, then the default for
;; that action will continue.

;; .SILENT
;; The utility shall write all commands to the standard output unless
;; the -s option was specified, the command is prefixed with +, or
;; .SILENT has the current target as a prerequisite or has no pre
;; requisites.

;; Nothing to be done
;; If make was invoked but found no work to do, it shall write a
;; message to standard output that no action was taken

;; File Touched
;; If the -t option was specified, make shall write to standard
;; output a message for each file that was touched.

;; Verbosity is 0 = silent, 1 = terse, 2 = default, 3 = verbose
(define %verbosity 2)
(define %opt-continue-on-error #f)
(define %targets '())
(define %initialized #f)

(define (critical spec . args)
  (apply format (append (list #t spec) args)))
(define (print spec . args)
  (when (>= %verbosity 2)
    (apply format (append (list #t spec) args))))
(define (debug spec . args)
  (when (>= %verbosity 3)
    (apply format (append (list #t spec) args))))

(define option-spec
  '((help              (single-char #\h) (value #f))
    (version           (single-char #\v) (value #f))
    (verbosity         (single-char #\V) (value #t))
    (environment       (single-char #\e) (value #f))
    (elevate-environment (single-char #\E) (value #f))
    (builtins          (single-char #\b) (value #f))
    (ignore-errors                       (value #f))
    (continue-on-error (single-char #\k) (value #f))
    (no-execution      (single-char #\n) (value #f))
    (jobs              (single-char #\j) (value #t))
    (ascii             (single-char #\A) (value #f))
    (color                               (value #t))
    (strict            (single-char #\S) (value #f))
    ))

(define* (register-extension! #:key
                              id
                              (option-spec '())
                              (help-lines '())
                              (init-hook #f))
  "Register an optional initialize/help extension.
ID must be unique; duplicate IDs are ignored."
  (when (not (member id %registered-extension-ids))
    (set! %registered-extension-ids
      (cons id %registered-extension-ids))
    (set! %extension-option-spec
      (append %extension-option-spec option-spec))
    (set! %extension-help-lines
      (append %extension-help-lines help-lines))
    (when (procedure? init-hook)
      (set! %extension-init-hooks
        (append %extension-init-hooks (list init-hook))))))

(define (all-option-spec)
  (append option-spec %extension-option-spec))

(define (display-help-and-exit argv0)
  (format #t "~A [-hvVeEbknAS] [-j N] [KEY=VALUE ...] [targets ...]~%" argv0)
  (format #t "    -h, --help                     print help and exit~%")
  (format #t "    -v, --version               print version and exit~%")
  (format #t "    -V 0..3, --verbosity=0..3~%")
  (format #t "           set output level from 0=silent to 3=verbose~%")
  (format #t "    -e, --environment        use environment variables~%")
  (format #t "    -E, --elevate-environment~%")
  (format #t "                     use environment variables and let~%")
  (format #t "                        them override script variables~%")
  (format #t "    -b, --builtins~%")
  (format #t "        include some common variables and suffix rules~%")
  (format #t "    --ignore-errors~%")
  (format #t "                                     ignore all errors~%")
  (format #t "    -k, --continue-on-error~%")
  (format #t "           after an error, keep building other targets~%")
  (format #t "    -j N, --jobs=N~%")
  (format #t "         run the recipes of up to N targets at once~%")
  (format #t "    -n, --no-execution~%")
  (format #t "         only execute rules marked as 'always execute'~%")
  (format #t "    -A, --ascii~%")
  (format #t "                       ASCII only output and no colors~%")
  (format #t "    --color=always|never|auto~%")
  (format #t "       use colors: by default, only on a terminal~%")
  (format #t "    -S, --strict~%")
  (format #t "                causes some behaviours to throw errors~%")
  (for-each
   (lambda (line)
     (format #t "~a~%" line))
   %extension-help-lines)
  (exit 0))

(define (display-version-and-exit argv0)
  (format #t "~a~%" argv0)
  (format #t "  using potato make ~a~%" %version)
  (exit 0))

(define (parse-macros lst)
  "Search the list for strings of the form KEY=VAL and return a list
of pairs of KEY VAL.  The string is split at the first equals sign,
so VAL may itself contain equals signs, as in CFLAGS=-DDEBUG=1."
  (filter-map
   (lambda (str)
     (let ((idx (string-index str #\=)))
       (cond
        ((not idx)
         #f)
        ((zero? idx)
         ;; There is no key.
         (invalid-macro "parse-macros" str))
        (else
         (cons (substring str 0 idx)
               (substring str (1+ idx)))))))
   lst))

(define (parse-targets lst)
  "Search the list for strings that don't have equals signs, and
return them in a list."
  (filter-map
   (lambda (str)
     (if (string-index str #\=)
         #f
         str))
   lst))

(define (parse-jobs str)
  "Returns the number of jobs that STR asks for.  If it isn't a
positive integer, prints a warning and returns #f."
  (let ((jobs (string->number str)))
    (if (and jobs (exact-integer? jobs) (positive? jobs))
        jobs
        (begin
          (format (current-error-port)
                  "Warning: ignoring invalid number of jobs ~s.~%" str)
          #f))))

(define (parse-color str)
  "Returns the color setting that STR asks for, as a symbol.  If it
isn't one, prints a warning and returns #f."
  (if (member str '("always" "never" "auto"))
      (string->symbol str)
      (begin
        (format (current-error-port)
                "Warning: ignoring invalid color setting ~s.~%" str)
        #f)))

(define (token-value tokens key)
  "Returns the value of the last of TOKENS that has the form
KEY=VALUE, or #f if there is none."
  (let ((prefix (string-append key "=")))
    (any (lambda (token)
           (and (string-prefix? prefix token)
                (substring token (string-length prefix))))
         (reverse tokens))))

(define* (initialize #:optional
                     (arguments #f))
  "Set up the options, rules, and makevars. If ARGUMENTS
is not set, it will use options, makevars, and targets as
specified by the command line.  If it is set, it is
expected to be a list of strings that are command-line
arguments."

  ;; Each call starts from the default settings, no matter what an
  ;; earlier call to this procedure may have set.
  (set! %verbosity 2)
  (set! %opt-continue-on-error #f)
  (set! %targets '())

  ;; If left unset, assume user want all the command line arguments.
  (when (not arguments)
    (set! arguments (command-line)))
  ;; If the user has set it to '(), expecting a null environment, add
  ;; back in a filename, which is required.
  (when (null? arguments)
    (set! arguments (list (car (program-arguments)))))

  ;; We start of with the --help and --version command-line arguments.
  (let ((options (getopt-long arguments (all-option-spec)))
        (%opt-builtins #f)
        (%opt-environment #f)
        (%opt-elevate-environment #f)
        (%opt-ignore-errors #f)
        (opt-continue-on-error #f)
        (%opt-no-execution #f)
        (%opt-jobs 1)
        (%opt-ascii #f)
        (%opt-color 'auto)
        (%opt-strict #f))
    (when (option-ref options 'help #f)
      (display-help-and-exit (car arguments)))
    (when (option-ref options 'version #f)
      (display-version-and-exit (car arguments)))

    ;; Then, we do --environment and --elevate-environment, because we
    ;; need to know that before we start parsing MAKEFLAGS
    (set! %opt-environment
      (option-ref options 'environment #f))
    (set! %opt-elevate-environment
      (option-ref options 'elevate-environment #f))

    ;; Parse MAKEFLAGS before the command-line, because we want
    ;; command-line options to override MAKEFLAGS options.
    (when (or %opt-environment %opt-elevate-environment)
      (let ((mf (getenv "MAKEFLAGS")))
        (when mf
          (let ((tokens (string-tokenize mf)))
            (when (member "silent" tokens)
              (set! %verbosity 0))
            (when (member "terse" tokens)
              (set! %verbosity 1))
            (when (member "verbose" tokens)
              (set! %verbosity 3))
            (when (member "builtins" tokens)
              (set! %opt-builtins #t))
            (when (member "ascii" tokens)
              (set! %opt-ascii #t))
            (when (member "ignore-errors" tokens)
              (set! %opt-ignore-errors #t))
            (when (member "continue-on-error" tokens)
              (set! opt-continue-on-error #t))
            (when (member "strict" tokens)
              (set! %opt-strict #t))
            (when (member "no-execution" tokens)
              (set! %opt-no-execution #t))
            (let ((jobs (token-value tokens "jobs")))
              (when jobs
                (set! %opt-jobs (or (parse-jobs jobs) %opt-jobs))))
            (let ((color (token-value tokens "color")))
              (when color
                (set! %opt-color (or (parse-color color) %opt-color))))))))

    ;; Now the bulk of the command-line options.
    (when (option-ref options 'verbosity #f)
      (let ((verbosity (string->number (option-ref options 'verbosity #f))))
        (when verbosity
          (set! %verbosity verbosity))))
    (when (option-ref options 'builtins #f)
      (set! %opt-builtins #t))
    (when (option-ref options 'ignore-errors #f)
      (set! %opt-ignore-errors #t))
    (when (option-ref options 'continue-on-error #f)
      (set! opt-continue-on-error #t))
    (when (option-ref options 'no-execution #f)
      (set! %opt-no-execution #t))
    (when (option-ref options 'jobs #f)
      (set! %opt-jobs (or (parse-jobs (option-ref options 'jobs #f))
                          %opt-jobs)))
    (when (option-ref options 'ascii #f)
      (set! %opt-ascii #t))
    (when (option-ref options 'color #f)
      (set! %opt-color (or (parse-color (option-ref options 'color #f))
                           %opt-color)))
    (when (option-ref options 'strict #f)
      (set! %opt-strict #t))

    ;; Now that all the options are set, we can set up
    ;; the build environment.
    (let ((extra (option-ref options '() '())))
      ;; This is the moment to find out what the standard output and
      ;; the standard error are connected to, each on its own, before
      ;; any command is run.
      (initialize-text %opt-ascii %opt-color 'auto)
      (initialize-makevars (parse-macros extra)
                           %opt-environment
                           %opt-elevate-environment
                           %opt-builtins
                           %opt-strict
                           %verbosity
                           %opt-ascii)
      (for-each
       (lambda (hook)
         (hook options))
       %extension-init-hooks)
      ;; The remaining command-line words are the build targets that
      ;; we're going to tackle.
      (set! %targets (parse-targets extra))
      (initialize-rules %targets
                        %opt-builtins
                        %opt-ignore-errors
                        opt-continue-on-error
                        %opt-no-execution
                        %verbosity
                        %opt-ascii
                        %opt-jobs)
      (set! %opt-continue-on-error opt-continue-on-error)
      (set! %initialized #t)
      %targets
      )))

(define* (execute #:key (targets '()) (exit? #t))
  "This function runs build actions.  TARGETS, if provided, is a list
of target names to be executed.  If TARGETS is not provided, the
targets listed on the parsed command-line are used.

When the build is over, this procedure exits, with a status of 0 if
every target was built and of 1 otherwise, so that whatever ran the
script learns whether the build succeeded.  If EXIT? is false, it
returns instead: #t if every target was built, and #f otherwise."
  (let ((passed? (execute-targets targets)))
    (if exit?
        (exit (if passed? 0 1))
        passed?)))

(define (execute-targets targets)
  "Builds TARGETS, or the default targets.  Returns #t if every target
was built, and #f otherwise."

  ;; First, let's figure out what targets we're building.
  (unless %initialized
    (critical "The initialize procedure was not called in this build script.~%")
    (critical "Using an empty environment.~%"))
  (when (null? targets)
    (set! targets %targets))
  (when (null? targets)
    (debug "No build target was explicitely specified.~%")
    (let ((rule (first-target-rule-name)))
      (if rule
          (begin
            (debug "Using first rule ~a~A~a as the build target.~%" (lquo) rule (rquo))
            (set! targets (list rule)))
          ;; else
          (debug "There are no target rules in the recipe.~%"))))

  ;; Build each target in order.
  (if (null? targets)
      #t
      ;; The targets share one table of nodes, so that what they have
      ;; in common is built only once.
      (let loop ((target (car targets))
                 (rest (cdr targets))
                 (all-passed? #t)
                 (nodes (make-hash-table)))
        (if (build target nodes)
            (begin
              (print "The recipe ~a~A~a finished successfully.~%"
                     (lquo) target (rquo))
              (if (null? rest)
                  all-passed?
                  (loop (car rest) (cdr rest) all-passed? nodes)))

            ;; else, this target has failed
            (begin
              (print "The recipe for ~a~A~a has failed.~%"
                     (lquo) target (rquo))
              (if (and %opt-continue-on-error (not (null? rest)))
                  (loop (car rest) (cdr rest) #f nodes)
                  #f))))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

