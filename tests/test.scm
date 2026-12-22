;;; test.scm -- part of the Potato Make test suite.
;;;
;;; Tests of the (potato test) module.  Suites are run with a test
;;; runner of their own, inside of the tests here.

(use-modules (potato make)
             (potato test)
             (ice-9 popen)
             (ice-9 rdelim)
             (tests common))

(test-begin "test")

(define (init . arguments)
  (initialize (cons* "test" "--ascii" arguments)))

(define (run suite)
  "Run SUITE apart from the tests of this file.  Returns whether it
passed and its output."
  (let* ((passed? #f)
         (output (with-output-to-string
                   (lambda ()
                     (set! passed? (execute-tests suite #:exit? #f))))))
    (list passed? output)))

(define-syntax-rule (run-tests body ...)
  (let ()
    (define-test-suite suite "inner" body ...)
    (run suite)))

(define passed? car)
(define (output-has? result . texts)
  (and-map (lambda (text) (string-contains (cadr result) text)) texts))

(define script "printf '#!/bin/sh\\n%s\\n' \"$(cat probe.in)\" > probe; chmod +x probe")

;;;;;;;;;;;;;;;;
;; Assertions

(test-assert "test-compile passes when the target is built."
  (in-temp-dir
   (init)
   (: "probe" '() #t)
   (let ((result (run-tests (test-compile "builds" "probe"))))
     (and (passed? result)
          (output-has? result "PASS: inner: builds" "1 passed, 0 failed")))))

(test-assert "A failed test-compile shows its location and the output."
  (in-temp-dir
   (init)
   (: "probe" '() "echo diagnostics >&2; false")
   (let ((result (run-tests (test-compile "builds" "probe"))))
     (and (not (passed? result))
          (output-has? result "FAIL: inner: builds" "tests/test.scm:"
                       "    diagnostics" "0 passed, 1 failed")))))

(test-assert "At verbosity 0, only failures are reported."
  (in-temp-dir
   (init "--verbosity=0")
   (: "good" '() #t)
   (: "bad" '() #f)
   (and (string-null? (cadr (run-tests (test-compile "good" "good"))))
        (output-has? (run-tests (test-compile "bad" "bad")) "FAIL:"))))

(test-assert "An exception in a recipe is a failed test."
  (in-temp-dir
   (init)
   (: "probe" '() (lambda () (error "oh dear")))
   (let ((result (run-tests (test-compile "builds" "probe")
                            (test-compile-error "fails" "probe"))))
     (and (not (passed? result))
          (output-has? result "oh dear" "0 passed, 2 failed")))))

(test-equal "The output receiver is still called."
  "hello\n"
  (in-temp-dir
   (init "--verbosity=0")
   (let ((output #f))
     (: "probe" '() "echo hello")
     (run-tests (test-compile "builds" "probe"
                              #:output (lambda (text) (set! output text))))
     output)))

(test-assert "test-compile-error passes when a recipe fails."
  (in-temp-dir
   (init)
   (: "probe" '("object") #t)
   (: "object" '() "echo syntax error; false")
   (passed? (run-tests
             (test-compile-error "fails" "probe")
             (test-compile-error "says why" "probe"
                                 #:diagnostic "syntax +error")))))

(test-assert "test-compile-error fails when the build succeeds."
  (in-temp-dir
   (init)
   (: "probe" '() #t)
   (let ((result (run-tests (test-compile-error "fails" "probe"))))
     (and (not (passed? result))
          (output-has? result "The build succeeded.")))))

(test-assert "test-compile-error fails on another diagnostic."
  (in-temp-dir
   (init)
   (: "probe" '() "echo no such header; false")
   (let ((result (run-tests (test-compile-error "fails" "probe"
                                                #:diagnostic "syntax"))))
     (and (not (passed? result))
          (output-has? result "doesn't match" "no such header")))))

(test-assert "A diagnostic isn't looked for in the command."
  (in-temp-dir
   (init "--verbosity=3")
   (:= FLAG "-Werror=vla")
   (: "probe" '() (~ "echo other trouble; : " (lambda () ($ FLAG)) "; false"))
   (let ((result (run-tests (test-compile-error "fails" "probe"
                                                #:diagnostic "vla"))))
     (and (not (passed? result))
          ;; The command is still in the report.
          (output-has? result "doesn't match" "-Werror=vla")))))

(test-assert "test-compile-error isn't satisfied by a missing rule or file."
  (in-temp-dir
   (init)
   (: "probe" '("missing.c") "false")
   (let ((result (run-tests (test-compile-error "no file" "probe")
                            (test-compile-error "no rule" "nothing"))))
     (output-has? result "0 passed, 2 failed" "before any recipe did"))))

(test-assert "test-run passes on the arguments and environment."
  (in-temp-dir
   (init)
   (: "probe" '("probe.in") script)
   (passed? (run-tests
             (test-run "runs" "probe" #:source "probe.in"
                       #:contents "test \"$1$V\" = ab"
                       #:arguments '("a") #:environment '(("V" . "b")))))))

(test-assert "A failed test-run shows the output of the program."
  (in-temp-dir
   (init)
   (: "probe" '("probe.in") script)
   (let ((result (run-tests
                  (test-run "runs" "probe" #:source "probe.in"
                            #:contents "echo so long; exit 3"))))
     (and (not (passed? result))
          (output-has? result "program output:\n    so long")))))

(test-assert "test-run-equal compares only the output of the program."
  (in-temp-dir
   (init)
   (: "probe" '("probe.in") "echo building" script)
   (let ((good (run-tests
                (test-run-equal "says" "hi\n" "probe" #:source "probe.in"
                                #:contents "echo hi")))
         (bad (run-tests
               (test-run-equal "says" "hi\n" "probe" #:source "probe.in"
                               #:contents "echo bye"))))
     (and (passed? good)
          (not (passed? bad))
          (output-has? bad "expected: \"hi\\n\"" "actual: \"bye\\n\"")))))

(define-syntax-rule (match-run pattern contents)
  ;; Match the output of a shell script against PATTERN.
  (in-temp-dir
   (init)
   (: "probe" '("probe.in") "echo building" script)
   (run-tests (test-run-match "says" pattern "probe" #:source "probe.in"
                              #:contents contents))))

(test-assert "test-run-match matches the lines of the output."
  (and-map passed?
           (list (match-run ("one" "two") "echo one; echo two")
                 (match-run ("one" "two") "echo one; printf two")
                 (match-run ("one" _ ...) "echo one; echo two; echo three")
                 (match-run (_ ... "three") "echo one; echo two; echo three")
                 (match-run ("" "one") "echo; echo one")
                 (match-run () ":")
                 (match-run (or ("a") ("b")) "echo b")
                 (match-run ((= string->number (? even?))) "echo 42"))))

(test-assert "output-matches is for a line or for any of the lines."
  (and (passed? (match-run ("name" (? (output-matches "^v[0-9.]+$")))
                           "echo name; echo v1.2"))
       (passed? (match-run (? (output-matches "^v[0-9.]+$"))
                           "echo name; echo v1.2; echo more"))
       (not (passed? (match-run (? (output-matches "^v")) "echo name")))
       (not (passed? (match-run (? (output-matches "^v")) ":")))))

(test-assert "A failed test-run-match shows the pattern and the output."
  (let ((result (match-run ("one" _) "echo one")))
    (and (not (passed? result))
         (output-has? result "tests/test.scm:" "doesn't match (\"one\" _)"
                      "program output:\n    one"))))

(test-assert "test-run-match fails if the program does."
  (not (passed? (match-run ("one") "echo one; exit 1"))))

(test-equal "A receiver that prints doesn't add to the output of the program."
  '(#t #t)
  (in-temp-dir
   (init "--verbosity=0")
   (: "probe" '("probe.in") "echo building" script)
   (let ((result (run-tests
                  (test-run-equal "says" "hi\n" "probe" #:source "probe.in"
                                  #:contents "echo hi" #:output display))))
     (list (passed? result) (string=? (cadr result) "building\n")))))

;;;;;;;;;;;;;;;;
;; Stale targets

(test-equal "A target whose source is generated is made afresh."
  '(#f #f)
  (in-temp-dir
   (init)
   ;; By its time stamp, this one is up to date.
   (touch "probe" 4000000000)
   (: "probe" '("probe.in") "false")
   (list (passed? (run-tests (test-compile "builds" "probe"
                                           #:source "probe.in"
                                           #:contents "")))
         (file-exists? "probe"))))

(test-equal "Any other target is only made afresh on request."
  '(#t #f)
  (in-temp-dir
   (init)
   (touch "input" 1000)
   (touch "probe" 2000)
   (: "probe" '("input") "false")
   (let* ((kept (passed? (run-tests (test-compile "builds" "probe"))))
          (fresh (passed? (run-tests (test-compile "builds" "probe"
                                                   #:fresh? #t)))))
     (list kept fresh))))

;;;;;;;;;;;;;;;;
;; Suites

(test-assert "The features of SRFI-64 work in a suite."
  (in-temp-dir
   (init)
   (: "bad" '() #f)
   (let ((result (run-tests
                  (test-skip "skipped")
                  (test-compile "skipped" "bad")
                  (test-expect-fail "expected")
                  (test-compile "expected" "bad")
                  (test-group "group" (test-eqv "plain" 1 1)))))
     (and (passed? result)
          (output-has? result "SKIP: inner: skipped" "XFAIL: inner: expected"
                       "PASS: inner: group: plain"
                       "1 failed as expected, 1 skipped")))))

(test-assert "An unexpected pass is a failure."
  (in-temp-dir
   (init)
   (not (passed? (run-tests (test-expect-fail 1) (test-assert "pass" #t))))))

(test-assert "A suite that is called from another is a group in it."
  (let ()
    (define-test-suite inner "inside" (test-assert "a" #f))
    (define-test-suite outer "outside" (inner))
    (init)
    (let ((result (run outer)))
      (and (not (passed? result))
           (output-has? result "FAIL: outside: inside: a")))))

(test-assert "All suites are run, even after one fails."
  (let ()
    (define-test-suite one "one" (test-assert "a" #f))
    (define-test-suite two "two" (test-assert "b" #t))
    (init)
    (let ((result (run (list one two))))
      (and (not (passed? result))
           (output-has? result "FAIL: one: a" "PASS: two: b")))))

(test-assert "The rules and makevars of a suite are its own."
  (in-temp-dir
   (init)
   (:= WORD "before")
   (: "common" '() #t)
   (let ()
     (define-test-suite one "one"
       (:= WORD "during")
       (: "probe" '("common" "first.in") #t)
       (test-compile "builds" "probe" #:source "first.in" #:contents "")
       (delete-file "first.in"))
     (define-test-suite two "two"
       (test-equal "word" "before" ($ WORD))
       (: "probe" '("common") #t)
       (test-compile "builds" "probe"))
     (passed? (run (list one two))))))

(test-equal "execute-tests always uses runners of its own."
  '(#f 1 0)
  (let ((outer (test-runner-null))
        (made 0)
        (result #t))
    (define-test-suite bad "bad" (test-assert #f))
    (init "--verbosity=0")
    (with-output-to-string
      (lambda ()
        (test-with-runner outer
          (set! result
            (execute-tests bad #:exit? #f
                           #:runner-factory
                           (lambda ()
                             (set! made (1+ made))
                             (potato-test-runner)))))))
    (list result made (test-runner-fail-count outer))))

(test-equal "execute-tests exits by default."
  '(0 1)
  (let ()
    (define-test-suite good "good" (test-assert #t))
    (define-test-suite bad "bad" (test-assert #f))
    (define (status suite)
      (catch 'quit
        (lambda ()
          (with-output-to-string
            (lambda () (execute-tests suite))))
        (lambda (key status) status)))
    (init "--verbosity=0")
    (list (status good) (status bad))))

(test-error "execute-tests rejects what isn't a suite." 'wrong-type-arg
  (execute-tests car #:exit? #f))

;;;;;;;;;;;;;;;;
;; Test rules

(define guile (or (getenv "GUILE") "guile"))

(define (run-script . args)
  "Run makefile.scm.  Returns its exit status and its output."
  (let* ((port (apply open-pipe* OPEN_READ guile "--no-auto-compile"
                      "-s" "makefile.scm" args))
         (output (read-string port)))
    (list (status:exit-val (close-pipe port)) output)))

(define (write-project)
  (mkdir "build tools")
  (touch "makefile.scm" #f "
(add-to-load-path (string-append (getcwd) \"/build tools\"))
(use-modules (potato make) (potato test))
(initialize)
(:= WORD \"it's a word\")
(: \"all\" '() #t)
(: \"library\" '() \"touch library\")
(test-rule \"check\" '(\"library\") '(my compile-tests)
           #:makevars '(\"WORD\" (\"EXTRA\" . \"more\")))
(test-rule \"check-script\" '() \"script tests.scm\")
(: \"checks\" '(\"check\" \"check-script\") #t)
(execute)
")
  (mkdir "build tools/my")
  (touch "build tools/my/compile-tests.scm" #f "
(define-module (my compile-tests)
  #:use-module (potato make)
  #:use-module (potato test)
  #:export (first-suite second-suite))
(define-test-suite first-suite \"first\"
  (: \"probe\" '(\"library\")
     (~ \"test\" (lambda () (Q MODE)) \"= good\"))
  (test-compile \"mode\" \"probe\"))
(define-test-suite second-suite \"second\"
  (test-equal \"word\" \"it's a word\" ($ WORD))
  (test-equal \"extra\" \"more\" ($ EXTRA)))
")
  (touch "script tests.scm" #f "
(use-modules (potato make) (potato test))
(initialize)
(define-test-suite suite \"script\" (test-assert \"runs\" #t))
(execute-tests suite)
"))

(test-assert "A test rule runs the suites of a module, in order."
  (in-temp-dir
   (write-project)
   (let* ((result (run-script "check" "MODE=good"))
          (output (cadr result)))
     (and (eqv? 0 (car result))
          (output-has? result "PASS: first: mode" "PASS: second: word"
                       "PASS: second: extra")
          (< (string-contains output "first: mode")
             (string-contains output "second: word"))))))

(test-assert "A target fails when its tests do."
  (in-temp-dir
   (write-project)
   (let ((result (run-script "check" "MODE=bad")))
     (and (eqv? 1 (car result))
          (output-has? result "FAIL: first: mode" "PASS: second: word")))))

(test-assert "A test rule runs a script."
  (in-temp-dir
   (write-project)
   (let ((result (run-script "check-script")))
     (and (eqv? 0 (car result))
          (output-has? result "PASS: script: runs")))))

(test-assert "A test rule runs even if there is a file with its name."
  (in-temp-dir
   (write-project)
   (touch "library" 1000)
   (touch "check" 4000000000)
   (output-has? (run-script "check" "MODE=good") "PASS: first: mode")))

(test-equal "A makevar from the command line has the value of the build."
  "A=1 B=script C=listed"
  (begin
    (init "A=1" "B=2" "C=3")
    (:= B "script")
    (string-join ((@@ (potato test) forwarded-makevars) '(("C" . "listed"))))))

(test-equal "The order of the load path is kept."
  '(("/new") ("/b") () ("/b" "/x"))
  (begin
    (setenv "POTATO_TEST_PATH" "/a:/b")
    (let ((result
           (map (lambda (path)
                  ((@@ (potato test) added-directories)
                   path "POTATO_TEST_PATH" '("/x")))
                '(("/new" "/a" "/b" "/x") ("/b" "/a" "/x") ("/a" "/b" "/x")
                  ("/b" "/x" "/a")))))
      (unsetenv "POTATO_TEST_PATH")
      result)))

(test-assert "The verbosity is passed on."
  (in-temp-dir
   (write-project)
   (equal? '(0 "") (run-script "--verbosity=0" "check-script"))))

(test-assert "Test rules run one at a time, whatever the number of jobs."
  (in-temp-dir
   (touch "makefile.scm" #f "
(use-modules (potato make) (potato test))
(initialize)
(: \"checks\" '(\"one\" \"two\") #t)
(test-rule \"one\" '() \"tests.scm\")
(test-rule \"two\" '() \"tests.scm\")
(execute)
")
   (touch "tests.scm" #f "
(use-modules (potato make) (potato test))
(initialize)
(define-test-suite suite \"alone\"
  (test-assert \"nobody else is here\"
    (begin (mkdir \"busy\") (usleep 500000) (rmdir \"busy\") #t)))
(execute-tests suite)
")
   (eqv? 0 (car (run-script "--jobs=2" "checks")))))

(test-assert "Tests can be part of a parallel build, or not run at all."
  (in-temp-dir
   (write-project)
   (and (eqv? 0 (car (run-script "--jobs=2" "checks" "MODE=good")))
        (let ((result (run-script "--no-execution" "check-script")))
          (and (eqv? 0 (car result))
               (output-has? result "script tests.scm")
               (not (output-has? result "PASS: script")))))))

(test-error "test-rule rejects a bad suite." 'wrong-type-arg
  (test-rule "check" '() 'symbol))

;;;;;;;;;;;;;;;;
;; An actual compiler

(when (zero? (system "command -v cc >/dev/null 2>&1"))
  (test-assert "C programs, built by a suffix rule."
    (in-temp-dir
     (init "CC=cc")
     (-> ".c" ".o" (~ ($ CC) (lambda () ($ CFLAGS)) "-c" "-o" $@ $<))
     (: "probe" '("probe.o") (~ ($ CC) "-o" $@ $<))
     (let ((result
            (run-tests
             (test-compile "compiles" "probe.o" #:source "probe.c"
                           #:contents "int x;\n")
             (test-compile-error "rejects" "probe.o" #:source "probe.c"
                                 #:contents "#error unsupported\n"
                                 #:diagnostic "unsupported")
             (test-run-equal "runs" "42" "probe" #:source "probe.c"
                             #:makevars '(("CFLAGS" . "-DN=42"))
                             #:contents "#include <stdio.h>
int main(void) { printf(\"%d\", N); return 0; }\n"))))
       (or (passed? result)
           (begin (display (cadr result)) #f))))))

(test-exit "test")
