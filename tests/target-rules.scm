;;; target-rules.scm -- part of the Potato Make test suite.

(use-modules (potato make)
             (srfi srfi-1)
             (srfi srfi-64)
             (tests common))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TARGET RULES

(test-begin "target-rules")

;; These stubs override the driver that calls
;; 'system' so we can instead just investigate
;; what string it was passed.
(define %cmd #f)
(define (stub-system-pass cmd)
  (format #t "stub-system-pass receive command ~S~%" cmd)
  (set! %cmd cmd)
  0)
(define (stub-system-fail cmd)
  (set! %cmd cmd)
  1)

(define (stub-system-pass-quiet cmd)
  (set! %cmd cmd)
  0)


(test-assert "Install alternate system driver."
  (false-if-exception (install-alternate-system-driver stub-system-pass)))

(test-equal "A string target rule is sent to system driver."
  "cc -o foo.exe foo.c"
  (begin
    (initialize)
    (: "foo.exe" '("foo.c")
       "cc -o foo.exe foo.c")
    (: "foo.c" '() #t)
    (execute #:exit? #f)
    %cmd))

(test-assert "target rule is a procedure"
  (begin
    (let ((tmpvar #f))
      (initialize '("test" "foo.exe"))
      (: "foo.exe" '("foo.c")
         (lambda ()
           (set! tmpvar #t)))
      (: "foo.c" '() #t)
      (execute #:exit? #f)
      tmpvar)))

(test-equal "target rule is a procedure returning a string"
  "cc -o foo.exe foo.c"
  (begin
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (lambda ()
         "cc -o foo.exe foo.c"))
    (: "foo.c" '() #t)
    (set! %cmd #f)
    (execute #:exit? #f)
    %cmd))

(test-equal "target rule using string-compose on a string"
  "cc -o foo.exe foo.c"
  (begin
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~ "cc -o foo.exe foo.c"))
    (: "foo.c" '() #t)
    (set! %cmd #f)
    (execute #:exit? #f)
    %cmd))

(test-assert "default recipe echoes command at default verbosity"
  (let ((out (open-output-string)))
    (install-alternate-system-driver stub-system-pass-quiet)
    (set! %cmd #f)
    (parameterize ((current-output-port out))
      (initialize '("test" "foo.exe"))
      (: "foo.exe" '("foo.c")
         (~ "cc -o" $@ $<))
      (: "foo.c" '() #t)
      (execute #:exit? #f))
    (and (string=? %cmd "cc -o foo.exe foo.c")
         (string-contains (get-output-string out) "cc -o foo.exe foo.c"))))

(test-assert "silent recipe (~@) suppresses echoed command at default verbosity"
  (let ((out (open-output-string)))
    (install-alternate-system-driver stub-system-pass-quiet)
    (set! %cmd #f)
    (parameterize ((current-output-port out))
      (initialize '("test" "foo.exe"))
      (: "foo.exe" '("foo.c")
         (~@ "cc -o" $@ $<))
      (: "foo.c" '() #t)
      (execute #:exit? #f))
    (and (string=? %cmd "cc -o foo.exe foo.c")
         (not (string-contains (get-output-string out)
                               "cc -o foo.exe foo.c")))))

(test-equal "target rule using string-compose on special variables"
  "cc -o foo.exe foo.c"
  (begin
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~ "cc -o" $@ $<))
    (: "foo.c" '() #t)
    (set! %cmd #f)
    (execute #:exit? #f)
    %cmd))

(test-equal "target rule check success"
  #t
  (begin
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~ "cc -o" $@ $<))
    (: "foo.c" '() #t)
    (execute #:exit? #f)))

(test-assert "install failing alternate system driver"
  (false-if-exception (install-alternate-system-driver stub-system-fail)))

;; Non-nominal: with a failing system driver and no ignore option,
;; execute should fail the target.
(test-equal "target rule check failure of system call"
  '(#f "cc -o foo.exe foo.c")
  (begin
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~ "cc -o" $@ $<))
    (: "foo.c" '() #t)
    (set! %cmd #f)
    (list (execute #:exit? #f) %cmd)))

;; Non-nominal: a recipe procedure that returns #f is treated as failure.
(test-equal "target rule check failure of scheme procedure"
  '(#f #t)
  (let ((ran? #f))
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (lambda ()
         (set! ran? #t)
         #f))
    (: "foo.c" '() #t)
    (list (execute #:exit? #f) ran?)))

;; Non-nominal: first recipe fails, but per-recipe ignore (~-) should
;; allow the next recipe to run and the overall target to pass.
(test-assert "ignore-error recipe option is honored and execution continues"
  (let ((continued? #f))
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~- "cc -o" $@ $<)
       (lambda ()
         (set! continued? #t)
         #t))
    (: "foo.c" '() #t)
    (and (execute #:exit? #f)
         continued?)))

;; Non-nominal: global --ignore-errors should have the same effect even
;; when the failing recipe does not use the per-recipe ignore marker.
(test-assert "--ignore-errors is honored and execution continues"
  (let ((continued? #f))
    (initialize '("test" "--ignore-errors" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~ "cc -o" $@ $<)
       (lambda ()
         (set! continued? #t)
         #t))
    (: "foo.c" '() #t)
    (and (execute #:exit? #f)
         continued?)))

;; Non-nominal: local continue-on-error (~k) should continue to the
;; next recipe after a failing command, but the target has failed.
(test-assert "local continue-on-error is honored and execution continues"
  (let ((continued? #f))
    (install-alternate-system-driver stub-system-fail)
    (initialize '("test" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~k "cc -o" $@ $<)
       (lambda ()
         (set! continued? #t)
         #t))
    (: "foo.c" '() #t)
    (and (not (execute #:exit? #f))
         continued?)))

;; Non-nominal: global --continue-on-error should keep building later
;; top-level targets even when an earlier one fails.
(test-assert "--continue-on-error keeps building later targets"
  (begin
    (install-alternate-system-driver stub-system-fail)
    (initialize '("test" "--continue-on-error" "bad.exe" "good.exe"))
    (: "bad.exe" '("bad.c")
       (~ "cc -o" $@ $<))
    (: "bad.c" '() #t)
    (: "good.exe" '("good.c")
       (~ "cc -o" $@ $<))
    (: "good.c" '() #t)
    (and (not (execute #:exit? #f))
         (string=? %cmd "cc -o good.exe good.c"))))

;; Non-nominal: --no-execution should skip ordinary recipes.
(test-assert "--no-execution skips default recipes"
  (begin
    (install-alternate-system-driver stub-system-pass)
    (set! %cmd #f)
    (initialize '("test" "--no-execution" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~ "cc -o" $@ $<))
    (: "foo.c" '() #t)
    (and (execute #:exit? #f)
         (not %cmd))))

;; Non-nominal: --no-execution still runs recipes marked always-execute (~+).
(test-assert "--no-execution still runs always-execute recipes"
  (begin
    (install-alternate-system-driver stub-system-pass)
    (set! %cmd #f)
    (initialize '("test" "--no-execution" "foo.exe"))
    (: "foo.exe" '("foo.c")
       (~+ "cc -o" $@ $<))
    (: "foo.c" '() #t)
    (and (execute #:exit? #f)
         (string=? %cmd "cc -o foo.exe foo.c"))))

(test-exit "target-rules")
