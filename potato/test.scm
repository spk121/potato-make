;;; test.scm -- compilation tests, written with SRFI-64.
;;;
;;; This module joins three things together: the rules of Potato Make,
;;; the probes of (potato try-compile), and the assertions of SRFI-64.
;;;
;;; - Assertions, such as test-compile, that run a probe and keep what
;;;   it wrote with the test's result.
;;; - Suites, made by define-test-suite, and a SRFI-64 test runner that
;;;   shows what the compiler wrote when a test fails.
;;; - Rules, made by test-rule, that run suites as part of a build.
;;;
;;; A probe is a build of its own, so it can't be run from a recipe.
;;; That is why the recipe of a test rule runs the suites in another
;;; Guile process.

(define-module (potato test)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64)
  #:use-module (potato make)
  #:use-module (potato makevars)
  #:use-module (potato rules)
  #:use-module (potato text)
  #:use-module (potato try-compile)
  #:export (test-compile
            test-compile-error
            test-run
            test-run-equal
            test-run-match
            output-matches
            define-test-suite
            execute-tests
            run-test-module
            potato-test-runner
            test-rule)
  #:re-export (try-compile try-run if-try-compile if-try-run))

;; A module of tests only needs to import this module and not SRFI-64
;; as well.
(module-use! (module-public-interface (current-module))
             (resolve-interface '(srfi srfi-64)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; PROBES

;; Calls a thunk, and then a receiver with all that was written to the
;; standard output and the standard error in the meantime.
(define with-captured-output
  (@@ (potato try-compile) with-captured-output))

;; Restores all makevars once a thunk returns.
(define with-makevars
  (@@ (potato try-compile) with-makevars))

(define (note! key value)
  "Keep VALUE with the result of the current test, for the test runner
to report."
  (test-result-set! (test-runner-current) key value))

(define (option options key default)
  "The value of the keyword KEY in the keyword argument list OPTIONS."
  (let ((tail (memq key options)))
    (if (and tail (pair? (cdr tail)))
        (cadr tail)
        default)))

(define (without-options options keys)
  "The keyword argument list OPTIONS, less the KEYS and their values."
  (let loop ((options options))
    (cond
     ((or (null? options) (null? (cdr options))) options)
     ((memq (car options) keys) (loop (cddr options)))
     (else (cons* (car options) (cadr options) (loop (cddr options)))))))

(define (remove-stale-target target options)
  "Delete the file TARGET, if it is to be made afresh.  Otherwise, a
test could pass because of a file that an earlier run left behind.
By default, that is only done for a target that has a source which the
probe itself writes: any other target may be a real part of the build."
  (let ((source (option options #:source #f))
        (st (stat target #f)))
    (when (and (option options #:fresh?
                       (and source
                            (or (option options #:contents #f)
                                (option options #:copy-from #f))
                            #t))
               (not (equal? source target))
               st
               (eq? 'regular (stat:type st)))
      (delete-file target))))

(define (probe try target options)
  "Call TRY, which is try-compile or try-run, on TARGET.  What the
recipes write is noted with the result of the current test and, apart
from it, so are the messages about the build.  Those show the commands,
which may well contain the very text that a diagnostic is to match."
  (remove-stale-target target options)
  (let ((messages '()))
    (parameterize ((message-receiver
                    (lambda (text)
                      (set! messages (cons text messages))
                      (note! 'build-messages
                             (string-concatenate-reverse messages)))))
      (apply try target
             #:output (lambda (text) (note! 'build-output text))
             (without-options options '(#:output #:fresh?))))))

(define (call-with-receiver options thunk)
  "Call THUNK, which runs a probe.  When it is over, and nothing is
being captured any more, pass the output of the build to the receiver
among the OPTIONS, if any."
  (let ((receiver (option options #:output #f)))
    (dynamic-wind
      (const #t)
      thunk
      (lambda ()
        (let ((text (test-result-ref (test-runner-current) 'build-output)))
          (when (and receiver text)
            (receiver text)))))))

(define (compiles? target . options)
  (call-with-receiver options
    (lambda () (probe try-compile target options))))

(define (fails-to-compile? target . options)
  "True if a recipe failed when building TARGET and, if there is a
#:diagnostic among the OPTIONS, the output matches that regular
expression."
  (let ((diagnostic (option options #:diagnostic #f))
        (failures (recipe-failure-count)))
    (cond
     ((apply compiles? target (without-options options '(#:diagnostic)))
      (note! 'reason "The build succeeded.")
      #f)
     ((= failures (recipe-failure-count))
      ;; There is no rule for the target, say, or a prerequisite is
      ;; missing.  That says nothing about the source.
      (note! 'reason "The build failed before any recipe did.")
      #f)
     ((and diagnostic
           (not (string-match diagnostic
                              (test-result-ref (test-runner-current)
                                               'build-output ""))))
      (note! 'reason
             (format #f "The build output doesn't match ~s." diagnostic))
      #f)
     (else #t))))

(define (program-output target . options)
  "Build and run TARGET.  Returns what the program wrote, or #f if the
build failed or the program did."
  (let* ((output "")
         (passed?
          ;; The output of the build is captured separately, inside of
          ;; this, so what is left is that of the program.
          (call-with-receiver options
            (lambda ()
              (with-captured-output
               (lambda (text)
                 (set! output text)
                 (note! 'program-output text))
               (lambda ()
                 (probe try-run target options)))))))
    (and passed? output)))

(define (runs? target . options)
  (and (apply program-output target options) #t))

(define (output-lines output)
  "The lines of the string OUTPUT, without their newlines."
  (if (string-null? output)
      '()
      (string-split (if (string-suffix? "\n" output)
                        (string-drop-right output 1)
                        output)
                    #\newline)))

(define (output-matches regexp)
  "Returns a predicate for use in the patterns of test-run-match.  It
is true of a line that matches the regular expression REGEXP, and of a
list of lines if any of them does."
  (let ((rx (make-regexp regexp)))
    (lambda (obj)
      (cond
       ((string? obj) (->bool (regexp-exec rx obj)))
       ((list? obj) (any (lambda (line) (->bool (regexp-exec rx line))) obj))
       (else #f)))))

(define (output-satisfies? matches? pattern target . options)
  "True if TARGET can be built and run, and MATCHES? is true of the
lines that it writes.  PATTERN is only for the report."
  (let ((output (apply program-output target options)))
    (and output
         (or (matches? (output-lines output))
             (begin
               (note! 'reason
                      (format #f "The program output doesn't match ~s."
                              pattern))
               #f)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ASSERTIONS

(define (note-location! file line)
  ;; SRFI-64 has noted the location of the form it was given, which is
  ;; in this file.
  (when file (note! 'source-file file))
  (when line (note! 'source-line line)))

(define-syntax at-location-of
  ;; Evaluate the expression after noting where FORM is.
  (lambda (stx)
    (syntax-case stx ()
      ((_ form expr)
       (let ((source (or (syntax-source #'form) '())))
         (with-syntax ((file (datum->syntax #'here
                                            (assq-ref source 'filename)))
                       (line (datum->syntax #'here
                                            (and=> (assq-ref source 'line)
                                                   1+))))
           #'(begin (note-location! file line) expr)))))))

(define-syntax define-probe-assertion
  (syntax-rules ()
    ((_ name predicate)
     (define-syntax name
       (lambda (stx)
         (syntax-case stx ()
           ((_ test-name target option (... ...))
            (with-syntax ((form stx))
              #'(test-assert test-name
                  (at-location-of form
                    (predicate target option (... ...))))))))))))

;; (test-compile NAME TARGET OPTION ...): TARGET can be built.
(define-probe-assertion test-compile compiles?)

;; (test-compile-error NAME TARGET OPTION ...): a recipe fails when
;; TARGET is built.
(define-probe-assertion test-compile-error fails-to-compile?)

;; (test-run NAME TARGET OPTION ...): TARGET can be built, and then
;; runs and exits with a status of zero.
(define-probe-assertion test-run runs?)

;; (test-run-equal NAME EXPECTED TARGET OPTION ...): like test-run, and
;; the program writes the string EXPECTED.
(define-syntax test-run-equal
  (lambda (stx)
    (syntax-case stx ()
      ((_ test-name expected target option ...)
       (with-syntax ((form stx))
         #'(test-equal test-name expected
             (at-location-of form
               (program-output target option ...))))))))

;; (test-run-match NAME PATTERN TARGET OPTION ...): like test-run, and
;; the list of the lines that the program writes matches PATTERN, which
;; is a pattern of (ice-9 match).
(define-syntax test-run-match
  (lambda (stx)
    (syntax-case stx ()
      ((_ test-name pattern target option ...)
       (with-syntax ((form stx))
         #'(test-assert test-name
             (at-location-of form
               (output-satisfies? (lambda (lines)
                                    (match lines
                                      (pattern #t)
                                      (_ #f)))
                                  'pattern
                                  target option ...))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TEST RUNNER

(define (print-indented text)
  (for-each (lambda (line) (format #t "    ~a~%" line))
            (string-split (string-trim-right text #\newline) #\newline)))

(define (print-details runner)
  "Print what is known about a test that failed."
  (let ((alist (test-result-alist runner)))
    (define (when-noted key proc)
      (let ((entry (assq key alist)))
        (when entry
          (proc (cdr entry)))))
    (define (print-output title)
      (lambda (text)
        (unless (string-null? text)
          (format #t "  ~a:~%" title)
          (print-indented text))))
    (when-noted 'source-file
                (lambda (file)
                  (format #t "  at ~a:~a~%" file
                          (or (assq-ref alist 'source-line) "?"))))
    (when-noted 'reason (lambda (reason) (format #t "  ~a~%" reason)))
    (when-noted 'expected-value
                (lambda (value) (format #t "  expected: ~s~%" value)))
    (cond
     ((assq 'actual-error alist)
      => (lambda (entry) (format #t "  error: ~s~%" (cdr entry))))
     ((assq 'expected-value alist)
      (when-noted 'actual-value
                  (lambda (value) (format #t "  actual: ~s~%" value)))))
    (when-noted 'build-messages (print-output "build"))
    (when-noted 'build-output (print-output "build output"))
    (when-noted 'program-output (print-output "program output"))))

(define (report-test runner)
  (let* ((kind (test-result-kind runner))
         (bad? (memq kind '(fail xpass))))
    (when (or bad? (>= (current-verbosity) 1))
      (format #t "~a~a~a: ~a~%"
              (cond (bad? (red))
                    ((eq? kind 'pass) (green))
                    (else ""))
              (string-upcase (symbol->string kind))
              (if (or bad? (eq? kind 'pass)) (default) "")
              (string-join (append (test-runner-group-path runner)
                                   (list (test-runner-test-name runner)))
                           ": ")))
    (when bad?
      (print-details runner))
    (force-output)))

(define (runner-passed? runner)
  (and (zero? (test-runner-fail-count runner))
       (zero? (test-runner-xpass-count runner))))

(define (report-summary runner)
  (when (or (not (runner-passed? runner)) (>= (current-verbosity) 1))
    (format #t "~a passed, ~a failed"
            (test-runner-pass-count runner)
            (test-runner-fail-count runner))
    (for-each (lambda (count title)
                (unless (zero? count)
                  (format #t ", ~a ~a" count title)))
              (list (test-runner-xfail-count runner)
                    (test-runner-xpass-count runner)
                    (test-runner-skip-count runner))
              '("failed as expected" "passed unexpectedly" "skipped"))
    (newline)
    (force-output)))

(define (potato-test-runner)
  "Returns a new SRFI-64 test runner that writes in the manner of
Potato Make, according to the verbosity and the colors that were chosen
by 'initialize'.  When a test fails, the output of its build and of its
program is shown.  No log file is written."
  (let ((runner (test-runner-null)))
    (test-runner-on-test-end! runner report-test)
    (test-runner-on-bad-count! runner test-on-bad-count-simple)
    (test-runner-on-bad-end-name! runner test-on-bad-end-name-simple)
    (test-runner-on-final! runner report-summary)
    runner))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SUITES

(define %runner-factory (make-parameter potato-test-runner))

;; Suites are numbered, so that those of a module can be run in the
;; order they were defined.
(define %suite-count 0)

(define (make-test-suite name thunk)
  "Returns a procedure that runs the tests in THUNK as a group called
NAME, and returns #t if none failed."
  (define (run runner)
    (let ((failures (lambda ()
                      (+ (test-runner-fail-count runner)
                         (test-runner-xpass-count runner)))))
      (let ((before (failures)))
        ;; What a suite sets up is its own.  Otherwise, a rule of one
        ;; suite would add to a rule for the same target in the next.
        (call-with-local-rules
         (lambda ()
           (with-makevars '()
             (lambda ()
               (test-group name (thunk))))))
        (= before (failures)))))
  (define (suite)
    (let ((current (test-runner-current)))
      (if current
          (run current)
          (let ((runner ((%runner-factory))))
            (test-with-runner runner (run runner))))))
  (set! %suite-count (1+ %suite-count))
  (set-procedure-property! suite 'potato-test-suite %suite-count)
  suite)

(define (test-suite? obj)
  (and (procedure? obj)
       (procedure-property obj 'potato-test-suite)
       #t))

(define-syntax-rule (define-test-suite id name body ...)
  (define id (make-test-suite name (lambda () body ...))))

(define* (execute-tests suites #:key (exit? #t)
                        (runner-factory potato-test-runner))
  "Runs SUITES, which is a test suite or a list of them, one after the
other.  Each has a test runner of its own, made by RUNNER-FACTORY.

Then, like 'execute', this procedure exits, with a status of 0 if no
test failed and of 1 otherwise.  If EXIT? is false, it returns #t or #f
instead."
  (let* ((suites (if (list? suites) suites (list suites)))
         (passed?
          (parameterize ((%runner-factory runner-factory))
            (fold (lambda (suite passed?)
                    (unless (test-suite? suite)
                      (scm-error 'wrong-type-arg "execute-tests"
                                 "Not a test suite: ~S" (list suite) #f))
                    ;; Even if a runner is active, this one gets its own.
                    (and (test-with-runner #f (suite)) passed?))
                  #t
                  suites))))
    (if exit?
        (exit (if passed? 0 1))
        passed?)))

(define* (run-test-module name #:optional (arguments #f))
  "Imports the module NAME, initializes Potato Make with ARGUMENTS or
with the command line, runs all test suites that the module exports,
and exits."
  (let ((suites (sort (filter test-suite?
                              (module-map (lambda (name variable)
                                            (and (variable-bound? variable)
                                                 (variable-ref variable)))
                                          (resolve-interface name)))
                      (lambda (a b)
                        (< (procedure-property a 'potato-test-suite)
                           (procedure-property b 'potato-test-suite))))))
    (when (null? suites)
      (scm-error 'misc-error "run-test-module"
                 "The module ~S exports no test suites" (list name) #f))
    (initialize arguments)
    (execute-tests suites)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TEST RULES

(define (shell-quote str)
  "STR as a single word for the shell."
  (if (and (not (string-null? str))
           (string-every (char-set-union
                          (char-set-intersection char-set:letter+digit
                                                 char-set:ascii)
                          (string->char-set "-_=./:,+@%"))
                         str))
      str
      (string-append "'"
                     (string-join (string-split str #\') "'\\''")
                     "'")))

(define (added-directories path variable defaults)
  "The directories that have to be put in front of the search path of
another Guile, which consists of those in the environment VARIABLE and
then of DEFAULTS, for it to search the same directories as PATH in the
same order."
  (let ((base (append (parse-path (or (getenv variable) ""))
                      (filter string? defaults)))
        (path (delete-duplicates path)))
    (let loop ((count 0))
      (let ((added (take path count)))
        (if (or (= count (length path))
                (equal? path (delete-duplicates (append added base))))
            added
            (loop (1+ count)))))))

(define (guile-command)
  "The words that start another Guile that finds the same modules as
this one."
  (append
   (list (or (and=> (reference-func "GUILE") (lambda (value) (value)))
             (getenv "GUILE")
             "guile"))
   (if %load-should-auto-compile '() '("--no-auto-compile"))
   (append-map (lambda (dir) (list "-L" dir))
               (added-directories %load-path "GUILE_LOAD_PATH"
                                  (list (%library-dir) (%site-dir)
                                        (%global-site-dir)
                                        (%package-data-dir))))
   (append-map (lambda (dir) (list "-C" dir))
               (added-directories %load-compiled-path
                                  "GUILE_LOAD_COMPILED_PATH"
                                  (list (assq-ref %guile-build-info 'ccachedir)
                                        (%site-ccache-dir))))))

(define (forwarded-makevars makevars)
  "A list of KEY=VALUE strings: the makevars that were set on the
command line, as POSIX make would pass them on, and then MAKEVARS.
Each of MAKEVARS is the name of a makevar or a pair of a name and a
value.  The value of a makevar is the one that it has in this build,
even if the script has overridden the command line."
  (define (name entry)
    (if (pair? entry) (car entry) entry))
  (let ((listed (map name makevars)))
    (map (lambda (entry)
           (string-append (name entry) "="
                          (if (pair? entry)
                              (cdr entry)
                              (reference entry #f))))
         (append (sort (remove (lambda (key) (member key listed))
                               (command-line-makevars))
                       string<?)
                 makevars))))

(define (test-command suite makevars arguments)
  "The shell command that runs SUITE in another Guile."
  (string-join
   ;; With 'exec', a signal sent to the shell reaches Guile.
   (cons "exec"
         (map shell-quote
              (append
               (guile-command)
               (if (string? suite)
                   (list "-s" suite)
                   (list "-c" (format #f "((@ (potato test) run-test-module) '~s)"
                                      suite)))
               ;; The output passes through this process, so the other
               ;; one can't tell what will become of it.
               (list (format #f "--verbosity=~a" (current-verbosity))
                     (if (color? 'out) "--color=always" "--color=never"))
               (if (or (color? 'out) (unicode? 'out)) '() '("--ascii"))
               arguments
               (list "--")
               (forwarded-makevars makevars))))
   " "))

(define* (test-rule target prerequisites suite
                    #:key (makevars '()) (arguments '()))
  "Register a target rule that runs tests when TARGET is built, once
PREREQUISITES have been.  TARGET fails if any test does.  Test rules
never run at the same time as each other, however many jobs there are.

SUITE is the name of a module that exports test suites, such as
'(build compile-tests), or the file name of a script that calls
'initialize' and 'execute-tests'.  It is run in another Guile, which is
given the makevars that were set on the command line and MAKEVARS, each
of which is either the name of a makevar or a pair of a name and a
value.  ARGUMENTS is a list of further command-line options for it."
  (unless (or (string? suite)
              (and (pair? suite) (list? suite) (every symbol? suite)))
    (scm-error 'wrong-type-arg "test-rule"
               "Not a script or a module name: ~S" (list suite) #f))
  (target-rule target prerequisites
               ;; The probes of different suites may well use the same
               ;; files, so only one test rule may run at a time.
               ;; There may be a file called "check", but that doesn't
               ;; mean that the tests have been run.
               (phony-recipe
                (serial-recipe
                 (string-compose
                  (lambda () (test-command suite makevars arguments)))))))
