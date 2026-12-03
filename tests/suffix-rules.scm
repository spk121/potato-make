;;; suffix-rules.scm -- part of the Potato Make test suite.

(use-modules (potato make)
             (srfi srfi-1)
             (srfi srfi-64)
             (tests common))

(test-begin "suffix-rules")

;; These stubs override the driver that calls
;; 'system' so we can instead just investigate
;; what string it was passed.
(define %cmd #f)
(define (stub-system-pass cmd)
  (set! %cmd cmd)
  0)
(define (stub-system-fail cmd)
  (set! %cmd cmd)
  1)

(test-assert "install alternate system driver"
  (false-if-exception (install-alternate-system-driver stub-system-pass)))
(test-equal "Suffix rule using recipe helper and automatic variable."
  "cc -c foo.c"
  (begin
    (initialize '("test" "foo.o"))
    (-> ".c" ".o"
        (~ "cc -c" $<))
    (: "foo.c" '() #t)
    (execute #:exit? #f)
    %cmd))

(test-equal "Suffix rule using procedure returning #t."
  #t
  (begin
    (initialize '("test" "foo.o"))
    (-> ".c" ".o"
        (lambda ()
          #t))
    (: "foo.c" '() #t)
    (execute #:exit? #f)))

(test-equal "Suffix rule using procedure returning #f."
  #f
  (begin
    (initialize '("test" "foo.o"))
    (-> ".c" ".o"
        (lambda ()
          #f))
    (: "foo.c" '() #t)
    (execute #:exit? #f)))

(test-equal "Suffix rule using procedure returning string."
  "cc -o foo.o foo.c"
  (begin
    (initialize '("test" "foo.o"))
    (-> ".c" ".o"
        (lambda ()
          "cc -o foo.o foo.c"))
    (: "foo.c" '() #t)
    (execute #:exit? #f)
    %cmd))

(test-equal "Multiple possible suffix rules using procedure returning string."
  "dc -o foo.o foo.d"
  (begin
    (initialize '("test"))
    (: "all" '("foo.o"))

    (-> ".e" ".o"
        (lambda ()
          "ec -o foo.o foo.e"))
    (-> ".d" ".o"
        (lambda ()
          "dc -o foo.o foo.d"))
    (-> ".c" ".o"
        (lambda ()
          "cc -o foo.o foo.c"))
    (: "foo.c" '() #f)
    (: "foo.d" '() #t)
    (: "foo.e" '() #f)
    (execute #:exit? #f)
    %cmd))

(test-equal "Suffix rule maps different suffix lengths correctly."
  "guild compile foo.scm"
  (begin
    (initialize '("test" "foo.go"))
    (-> ".scm" ".go"
        (~ "guild compile" $<))
    (: "foo.scm" '() #t)
    (execute #:exit? #f)
    %cmd))

(test-equal "Suffix rule works when source has no extension."
  "cc -c foo"
  (begin
    (initialize '("test" "foo.o"))
    (-> "" ".o"
        (~ "cc -c" $<))
    (: "foo" '() #t)
    (execute #:exit? #f)
    %cmd))

(test-equal "Suffix rule works when target has no extension."
  "cc -o foo foo.c"
  (begin
    (initialize '("test" "foo"))
    (-> ".c" ""
        (~ "cc -o" $@ $<))
    (: "foo.c" '() #t)
    (execute #:exit? #f)
    %cmd))

(test-assert "Invalid suffix rule with same extension is ignored and warns."
  (let ((err (open-output-string)))
    (parameterize ((current-error-port err))
      (initialize '("test" "foo.c"))
      (-> ".c" ".c"
          (~ "SHOULD-NOT-RUN" $<))
      (set! %cmd #f)
      (: "foo.c" '() #t)
      (execute #:exit? #f)
      (and (null? %suffix-rules)
           (not %cmd)
           (string-contains
            (get-output-string err)
            "ignoring invalid suffix rule")))))

(test-assert "Invalid empty suffix rule is ignored and warns."
  (let ((err (open-output-string)))
    (parameterize ((current-error-port err))
      (initialize '("test" "foo"))
      (-> "" ""
          (~ "SHOULD-NOT-RUN" $<))
      (set! %cmd #f)
      (: "foo" '() #t)
      (execute #:exit? #f)
      (and (null? %suffix-rules)
           (not %cmd)
           (string-contains
            (get-output-string err)
            "ignoring invalid suffix rule")))))

(test-exit "suffix-rules")
