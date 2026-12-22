;;; try-compile.scm -- part of the Potato Make test suite.

(use-modules (potato make)
             (potato try-compile)
             (ice-9 rdelim)
             (srfi srfi-64)
             (tests common))

(test-begin "try-compile")

(define quiet '("test" "--verbosity=0"))

(test-equal "Makevar overrides are local and both output streams are captured."
  '(#t "override" "original" #t #t)
  (in-temp-dir
   (initialize (append quiet '("VALUE=original" "--elevate-environment")))
   (let ((seen #f) (output #f))
     (: "probe" '()
        (lambda ()
          (set! seen (reference "VALUE" #f))
          "printf stdout; printf stderr >&2"))
     (let ((result (try-compile "probe"
                                #:makevars '(("VALUE" . "override"))
                                #:output (lambda (text) (set! output text)))))
       (list result seen (reference "VALUE" #f)
             (and (string-contains output "stdout") #t)
             (and (string-contains output "stderr") #t))))))

(test-equal "Generated source from a thunk exists before the recipe."
  '(#t "generated")
  (in-temp-dir
   (initialize quiet)
   (: "probe" '("probe.c") "cp probe.c result")
   (let ((ok (try-compile "probe" #:source "probe.c"
                          #:contents (lambda () "generated"))))
     (list ok (call-with-input-file "result" read-string)))))

(test-assert "A project file can be copied into the build directory."
  (in-temp-dir
   (mkdir "src")
   (mkdir "build")
   (touch "src/probe.c" #f "copied")
   (initialize quiet)
   (: "build/probe" '("build/probe.c") "cp build/probe.c build/result")
   (and (try-compile "build/probe" #:source "build/probe.c"
                     #:copy-from "src/probe.c")
        (string=? "copied" (call-with-input-file "build/result" read-string)))))

(test-equal "Source file errors fail the probe and capture a diagnostic."
  '(#f #t #f)
  (in-temp-dir
   (initialize quiet)
   (let ((output #f) (ran? #f))
     (: "probe" '() (lambda () (set! ran? #t) #t))
     (let ((result (try-compile "probe" #:source "missing/probe.c"
                                #:contents "text"
                                #:output (lambda (text) (set! output text)))))
       (list result (and (string-contains output "try-compile:") #t) ran?)))))

(test-assert "Copy failures select the failure branch."
  (in-temp-dir
   (initialize quiet)
   (: "probe" '() #t)
   (if-try-compile ("probe" #:source "probe.c" #:copy-from "missing.c")
                   #f #t)))

(test-equal "Dry-run and global ignore-errors cannot make a failing probe pass."
  '(failed #f)
  (in-temp-dir
   (initialize (append quiet '("--no-execution" "--ignore-errors")))
   (: "probe" '() "touch ran; false")
   (let ((branch (if-try-compile ("probe") 'passed 'failed)))
     (list branch (not (file-exists? "ran"))))))

(test-equal "Overrides are restored when a recipe throws."
  '("original" "")
  (in-temp-dir
   (initialize quiet)
   (assign "VALUE" "original")
   (: "probe" '() (lambda () (error "recipe failed")))
   (catch #t
     (lambda () (try-compile "probe"
                             #:makevars '(("VALUE" . "temporary")
                                          ("NEW" . "value"))))
     (lambda args #f))
   (list (reference "VALUE" #f) (reference "NEW" #f))))

(test-equal "Lazy makevars do not retain values from a probe."
  '("temporary" "original")
  (in-temp-dir
   (initialize quiet)
   (assign "MODE" "original")
   (lazy-assign "FLAGS" (lambda () (reference "MODE" #f)))
   (let ((seen #f))
     (: "probe" '() (lambda () (set! seen (reference "FLAGS" #f)) #t))
     (try-compile "probe" #:makevars '(("MODE" . "temporary")))
     (list seen (reference "FLAGS" #f)))))

(test-equal "Lazy makevars are restored when a probe throws."
  '("temporary" "original")
  (in-temp-dir
   (initialize quiet)
   (assign "MODE" "original")
   (lazy-assign "FLAGS" (lambda () (reference "MODE" #f)))
   (let ((seen #f))
     (: "probe" '() (lambda ()
                      (set! seen (reference "FLAGS" #f))
                      (error "recipe failed")))
     (catch #t
       (lambda () (try-compile "probe" #:makevars '(("MODE" . "temporary"))))
       (lambda args #f))
     (list seen (reference "FLAGS" #f)))))

(test-assert "Output is delivered and redirection restored when a recipe throws."
  (in-temp-dir
   (initialize quiet)
   (let ((output #f))
     (: "probe" '() (lambda () (display "before error") (error "recipe failed")))
     (catch #t
       (lambda () (try-compile "probe" #:output (lambda (text) (set! output text))))
       (lambda args #f))
     (: "next" '() #t)
     (and (string-contains output "before error")
          (try-compile "next")))))

(test-assert "Output descriptors are restored when capture flushing fails."
  (let* ((module (resolve-module '(potato try-compile)))
         (force-output-variable (module-variable module 'force-output))
         (original-force-output (variable-ref force-output-variable))
         (stdout (stat 1))
         (stderr (stat 2))
         (calls 0))
    (dynamic-wind
      (lambda ()
        (variable-set! force-output-variable
          (lambda (port)
            (set! calls (+ calls 1))
            (if (= calls 3)
                (error "capture flush failed")
                (original-force-output port)))))
      (lambda ()
        (and (catch 'misc-error
               (lambda ()
                 ((@@ (potato try-compile) with-captured-output)
                  (lambda (text) #t) (lambda () #t))
                 #f)
               (lambda args #t))
             (= calls 3)
             (= (stat:dev stdout) (stat:dev (stat 1)))
             (= (stat:ino stdout) (stat:ino (stat 1)))
             (= (stat:dev stderr) (stat:dev (stat 2)))
             (= (stat:ino stderr) (stat:ino (stat 2)))))
      (lambda () (variable-set! force-output-variable original-force-output)))))

(test-assert "A probe cannot be started from a running recipe."
  (in-temp-dir
   (initialize quiet)
   (: "outer" '() (lambda () (try-compile "inner")))
   (: "inner" '() #t)
   (catch 'misc-error
     (lambda () (try-compile "outer") #f)
     (lambda args #t))))

(test-assert "A successful program sees its temporary environment."
  (in-temp-dir
   (initialize quiet)
   (setenv "POTATO_PROBE_TEST" "before")
   (: "probe" '() "printf '#!/bin/sh\\ntest \"$POTATO_PROBE_TEST\" = expected\\n' > probe; chmod +x probe")
   (let ((result (if-try-run ("probe"
                              #:environment '(("POTATO_PROBE_TEST" . "expected")))
                             #t #f)))
     (and result (string=? (getenv "POTATO_PROBE_TEST") "before")
          (begin (unsetenv "POTATO_PROBE_TEST") #t)))))

(test-assert "A failing executable selects the failure branch."
  (in-temp-dir
   (initialize quiet)
   (: "probe" '() "printf '#!/bin/sh\\nexit 3\\n' > probe; chmod +x probe")
   (if-try-run ("probe") #f #t)))

(test-assert "A failed build never runs the executable."
  (in-temp-dir
   (initialize quiet)
   (: "probe" '() "false")
   (and (not (try-run "probe" #:program "/bin/touch" #:arguments '("ran")))
        (not (file-exists? "ran")))))

(test-assert "A missing executable is a failed run."
  (in-temp-dir
   (initialize quiet)
   (: "probe" '() #t)
   (not (try-run "probe" #:program "./missing"))))

(test-assert "Arguments are passed and previously absent environment is restored."
  (in-temp-dir
   (initialize quiet)
   (unsetenv "POTATO_PROBE_TEST")
   (: "probe" '() #t)
   (and (try-run "probe" #:program "/bin/sh"
                 #:arguments '("-c" "test \"$1\" = 'two words' && test \"$POTATO_PROBE_TEST\" = yes" "sh" "two words")
                 #:environment '(("POTATO_PROBE_TEST" . "yes")))
        (not (getenv "POTATO_PROBE_TEST")))))

(test-assert "Invalid environment entries do not leak earlier overrides."
  (in-temp-dir
   (initialize quiet)
   (unsetenv "POTATO_PROBE_TEST")
   (: "probe" '() #t)
   (and (catch #t
          (lambda ()
            (try-run "probe" #:program "/bin/true"
                     #:environment '(("POTATO_PROBE_TEST" . "yes")
                                     ("INVALID=NAME" . "value")))
            #f)
          (lambda args #t))
        (not (getenv "POTATO_PROBE_TEST")))))

(test-equal "Whatever is made from a source that was just written is made again."
  "new"
  (in-temp-dir
   (initialize quiet)
   ;; By their time stamps, these are up to date.
   (touch "probe.o" 4000000000 "old")
   (touch "probe" 4000000001 "old")
   (-> ".c" ".o" (~ "cp" $< $@))
   (: "probe" '("probe.o") (~ "cp" $< $@))
   (try-compile "probe" #:source "./probe.c" #:contents "new")
   (call-with-input-file "probe" read-string)))

(when (zero? (system "command -v cc >/dev/null 2>&1"))
  (test-assert "Compile and run an actual C program."
    (in-temp-dir
     (initialize quiet)
     (: "probe" '("probe.c") (~ (lambda () ($ CC)) "-o" $@ $<))
     (try-run "probe" #:source "probe.c"
              #:makevars '(("CC" . "cc"))
              #:contents "int main(void) { return 0; }\n")))
  (test-assert "Invalid C fails compilation and captures compiler diagnostics."
    (in-temp-dir
     (initialize quiet)
     (: "probe" '("probe.c") "cc -o probe probe.c")
     (let ((output #f))
       (and (not (try-compile "probe" #:source "probe.c"
                              #:contents "not valid C\n"
                              #:output (lambda (text) (set! output text))))
            (> (string-length output) 0))))))

(test-exit "try-compile")
