;;; build.scm -- part of the Potato Make test suite.
;;;
;;; These tests run builds against real files in a scratch directory,
;;; to exercise the timestamp logic and the dependency tree.

(use-modules (potato make)
             ((potato rules) #:select (serial-recipe))
             (ice-9 rdelim)
             (srfi srfi-1)
             (srfi srfi-64)
             (tests common))

(test-begin "build")

(define quiet '("test" "--verbosity=0"))

(define %real-system (install-alternate-system-driver stub-system-pass))

(define (use-real-system!)
  (install-alternate-system-driver %real-system))

(define (use-stub-system!)
  (reset-commands!)
  (install-alternate-system-driver stub-system-pass))

;; Timestamps, in seconds since the epoch.
(define old 1000000000)
(define mid 1500000000)
(define new 1700000000)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Real shell commands

(use-real-system!)

(test-assert "A shell command recipe that succeeds passes."
  (begin
    (initialize quiet)
    (: "all" '() "true")
    (execute #:exit? #f)))

(test-assert "A shell command recipe that fails makes the target fail."
  (begin
    (initialize quiet)
    (: "all" '() "false")
    (not (execute #:exit? #f))))

(test-assert "A shell command recipe creates its target file."
  (in-temp-dir
   (touch "in.txt" old "hello")
   (initialize quiet)
   (: "out.txt" '("in.txt")
      (~ "cp" $< $@))
   (and (execute #:exit? #f)
        (file-exists? "out.txt"))))

(test-equal "Recipes stop at the first failing command."
  '(#f #f)
  (in-temp-dir
   (initialize quiet)
   (: "all" '()
      "false"
      "touch should-not-exist")
   (let ((result (execute #:exit? #f)))
     (list result (file-exists? "should-not-exist")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Timestamps

(use-stub-system!)

(test-equal "A target that does not exist is built."
  '(#t ("build out"))
  (in-temp-dir
   (use-stub-system!)
   (touch "in" old)
   (initialize quiet)
   (: "out" '("in") "build out")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A target newer than its prerequisites is not rebuilt."
  '(#t ())
  (in-temp-dir
   (use-stub-system!)
   (touch "in" old)
   (touch "out" new)
   (initialize quiet)
   (: "out" '("in") "build out")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A target older than a prerequisite is rebuilt."
  '(#t ("build out"))
  (in-temp-dir
   (use-stub-system!)
   (touch "in" new)
   (touch "out" old)
   (initialize quiet)
   (: "out" '("in") "build out")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A target older than any one of its prerequisites is rebuilt."
  '(#t ("build out"))
  (in-temp-dir
   (use-stub-system!)
   (touch "in1" old)
   (touch "in2" new)
   (touch "out" mid)
   (initialize quiet)
   (: "out" '("in1" "in2") "build out")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A target with no prerequisites is always built."
  '(#t ("build out"))
  (in-temp-dir
   (use-stub-system!)
   (touch "out" new)
   (initialize quiet)
   (: "out" '() "build out")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A missing prerequisite without a rule fails the target."
  '(#f ())
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (: "out" '("missing") "build out")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "$? lists only the prerequisites newer than the target."
  '("in2" ("in2"))
  (in-temp-dir
   (touch "in1" old)
   (touch "in2" new)
   (touch "out" mid)
   (initialize quiet)
   (let ((seen #f))
     (: "out" '("in1" "in2")
        (lambda ()
          (set! seen (list ($?) ($$?)))
          #t))
     (execute #:exit? #f)
     seen)))

(test-equal "Prerequisites are built before the target, in order."
  '("build a.o" "build b.o" "link prog")
  (in-temp-dir
   (use-stub-system!)
   (touch "a.c" old)
   (touch "b.c" old)
   (initialize quiet)
   (: "prog" '("a.o" "b.o") "link prog")
   (: "a.o" '("a.c") "build a.o")
   (: "b.o" '("b.c") "build b.o")
   (execute #:exit? #f)
   (commands)))

(test-equal "Only the out-of-date branch of the tree is rebuilt."
  '("build b.o" "link prog")
  (in-temp-dir
   (use-stub-system!)
   (touch "a.c" old)
   (touch "a.o" mid)
   (touch "b.c" new)
   (touch "b.o" mid)
   (touch "prog" mid)
   (initialize quiet)
   (: "prog" '("a.o" "b.o") "link prog")
   (: "a.o" '("a.c") "build a.o")
   (: "b.o" '("b.c") "build b.o")
   ;; Simulate the effect of the compile step.
   (install-alternate-system-driver
    (lambda (cmd)
      (when (string=? cmd "build b.o")
        (touch "b.o" (+ new 10)))
      (stub-system-pass cmd)))
   (execute #:exit? #f)
   (commands)))

(test-equal "A failed prerequisite stops the target from being built."
  '(#f ("build a.o"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver stub-system-fail)
   (touch "a.c" old)
   (initialize quiet)
   (: "prog" '("a.o") "link prog")
   (: "a.o" '("a.c") "build a.o")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-error "A circular dependency raises an error."
  #t
  (begin
    (initialize quiet)
    (: "a" '("b") #t)
    (: "b" '("a") #t)
    (execute #:exit? #f)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Scheme procedure recipes

(test-assert "A procedure recipe returning zero passes."
  (begin
    (initialize quiet)
    (: "all" '() (lambda () 0))
    (execute #:exit? #f)))

(test-assert "A procedure recipe returning a non-zero integer fails."
  (begin
    (initialize quiet)
    (: "all" '() (lambda () 2))
    (not (execute #:exit? #f))))

(test-assert "A procedure recipe returning an unspecified value passes."
  (begin
    (initialize quiet)
    (: "all" '() (lambda () (if #f #f)))
    (execute #:exit? #f)))

(test-assert "A recipe of #f always fails."
  (begin
    (initialize quiet)
    (: "all" '() #f)
    (not (execute #:exit? #f))))

(test-equal "Recipes run in order."
  '(1 2 3)
  (let ((seen '()))
    (initialize quiet)
    (: "all" '()
       (lambda () (set! seen (cons 1 seen)))
       (lambda () (set! seen (cons 2 seen)))
       (lambda () (set! seen (cons 3 seen))))
    (execute #:exit? #f)
    (reverse seen)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Suffix rules against real files

(test-equal "A suffix rule builds from an existing source file."
  '(#t ("cc -c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (initialize quiet)
   (: "all" '("foo.o"))
   (-> ".c" ".o" (~ "cc -c" $<))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A suffix rule does not rebuild an up-to-date target."
  '(#t ())
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.o" new)
   (initialize quiet)
   (: "all" '("foo.o"))
   (-> ".c" ".o" (~ "cc -c" $<))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A suffix rule rebuilds a target older than its source."
  '(#t ("cc -c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" new)
   (touch "foo.o" old)
   (initialize quiet)
   (: "all" '("foo.o"))
   (-> ".c" ".o" (~ "cc -c" $<))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A suffix rule fails when there is no source file."
  '(#f ())
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (: "all" '("foo.o"))
   (-> ".c" ".o" (~ "cc -c" $<))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "Suffix rules work when there are no target rules at all."
  '(#t ("cc -c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "cc -c" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "Suffix rules chain through an intermediate file."
  '(#t ("yacc foo.y" "cc -c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.y" old)
   (initialize quiet)
   (: "all" '("foo.o"))
   (-> ".y" ".c" (~ "yacc" $<))
   (-> ".c" ".o" (~ "cc -c" $<))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "An existing file is usable even if a suffix rule could, in
principle, make it from a source that does not exist."
  '(#t ("cc -c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   ;; foo.c is hand-written: there is no foo.y to generate it from.
   (touch "foo.c" old)
   (initialize quiet)
   (: "all" '("foo.o"))
   (-> ".y" ".c" (~ "yacc" $<))
   (-> ".c" ".o" (~ "cc -c" $<))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "The built-in rules compile a C file."
  '(#t ("cc -g -O2 -c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (initialize '("test" "--verbosity=0" "--builtins"))
   (: "all" '("foo.o"))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "The built-in rules compile a Fortran file."
  '(#t ("gfortran -O1 -c foo.f"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.f" old)
   (initialize '("test" "--verbosity=0" "--builtins"))
   (: "all" '("foo.o"))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "The built-in rules turn a lex file into C using LFLAGS."
  '(#t ("lex -X foo.l" "mv lex.yy.c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.l" old)
   (initialize '("test" "--verbosity=0" "--builtins"
                 "LFLAGS=-X" "LDFLAGS=-WRONG"))
   (: "all" '("foo.c"))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A script-defined makevar overrides a built-in in a built-in rule."
  '("clang -g -O2 -c foo.c")
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (initialize '("test" "--verbosity=0" "--builtins"))
   (:= CC "clang")
   (: "all" '("foo.o"))
   (execute #:exit? #f)
   (commands)))

(test-equal "A suffix rule with a multi-part target suffix defines $<, $* and $@."
  '("a.tar" "a" "a.tar.gz")
  (in-temp-dir
   (touch "a.tar" old)
   (initialize quiet)
   (let ((seen #f))
     (: "all" '("a.tar.gz"))
     (-> ".tar" ".tar.gz"
         (lambda ()
           (set! seen (list ($<) ($*) ($@)))
           #t))
     (execute #:exit? #f)
     seen)))

(test-equal "A suffix rule with an empty target suffix keeps dots in the name."
  '("my.prog.sh" "my.prog" "my.prog")
  (in-temp-dir
   (touch "my.prog.sh" old)
   (initialize quiet)
   (let ((seen #f))
     (: "all" '("my.prog"))
     (-> ".sh" ""
         (lambda ()
           (set! seen (list ($<) ($*) ($@)))
           #t))
     (execute #:exit? #f)
     seen)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The dependency graph

(define (circular-dependency-message thunk)
  "Call THUNK, and return the message of the error it raises, or #f
if it doesn't raise one."
  (catch 'misc-error
    (lambda () (thunk) #f)
    (lambda (key subr message args . rest)
      (apply format #f message args))))

(test-equal "A prerequisite shared by two targets is built only once."
  '(#t ("build gen" "build a" "build b"))
  (in-temp-dir
   (use-stub-system!)
   (touch "in" old)
   (initialize quiet)
   (: "all" '("a" "b"))
   (: "a" '("gen") "build a")
   (: "b" '("gen") "build b")
   (: "gen" '("in") "build gen")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A build with a shared prerequisite is up to date after one run."
  '(#t #t ())
  (in-temp-dir
   (use-real-system!)
   (touch "in" old "hello")
   (let* ((rules (lambda ()
                   (initialize quiet)
                   (: "all" '("a" "b"))
                   (: "a" '("gen") (~ "cp" $< $@))
                   (: "b" '("gen") (~ "cp" $< $@))
                   (: "gen" '("in") (~ "cp" $< $@))))
          (first (begin (rules) (execute #:exit? #f)))
          (second (begin (use-stub-system!) (rules) (execute #:exit? #f))))
     (list first second (commands)))))

(test-equal "A shared prerequisite that fails is tried only once."
  '(#f ("build gen"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver stub-system-fail)
   (touch "in" old)
   (initialize '("test" "--verbosity=0" "--continue-on-error"))
   (: "a" '("gen") "build a")
   (: "b" '("gen") "build b")
   (: "gen" '("in") "build gen")
   (let ((result (execute #:exit? #f #:targets '("a" "b"))))
     (list result (commands)))))

(test-assert "A target that depends on itself is an error."
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (: "a" '("a") "build a")
   (let ((message (circular-dependency-message
                   (lambda () (execute #:exit? #f)))))
     (and message
          (string-contains message "Circular dependency: a -> a")
          (null? (commands))))))

(test-assert "A cycle of targets is an error that names the cycle."
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (: "all" '("a") "build all")
   (: "a" '("b") "build a")
   (: "b" '("c") "build b")
   (: "c" '("a") "build c")
   (let ((message (circular-dependency-message
                   (lambda () (execute #:exit? #f)))))
     (and message
          (string-contains message "Circular dependency: a -> b -> c -> a")
          (null? (commands))))))

(test-equal "A long chain of prerequisites can be built."
  '(#t 100 "build t99" "build t0")
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (let ((name (lambda (i) (string-append "t" (number->string i)))))
     (for-each (lambda (i)
                 (: (name i)
                    (if (= i 99) '() (list (name (1+ i))))
                    (string-append "build " (name i))))
               (iota 100)))
   (let ((result (execute #:exit? #f)))
     (list result (length (commands)) (first (commands)) (last-command)))))

(test-equal "A graph with a great many paths is built in reasonable time."
  ;; Forty layers of two targets, each of which requires both targets
  ;; of the next layer.  There are 2^40 paths from the top to the
  ;; bottom, but only 81 targets.
  '(#t 81)
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (let ((name (lambda (side i) (string-append side (number->string i)))))
     (: "all" (list (name "l" 0) (name "r" 0)) "build all")
     (for-each (lambda (i)
                 (let ((prereqs (if (= i 39)
                                    '()
                                    (list (name "l" (1+ i))
                                          (name "r" (1+ i))))))
                   (: (name "l" i) prereqs (string-append "build " (name "l" i)))
                   (: (name "r" i) prereqs (string-append "build " (name "r" i)))))
               (iota 40)))
   (let ((result (execute #:exit? #f)))
     (list result (length (commands))))))

(test-equal "A source that was passed over as a suffix source can still be a target."
  ;; While "foo.a" is being looked at, "foo.b" is considered as a way
  ;; to make it, and found wanting, since "foo.b" could only come from
  ;; "foo.a" itself.  That mustn't count against "foo.b" later.
  '(#t ("a-to-b foo.a"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.a" old)
   (initialize quiet)
   (-> ".a" ".b" (~ "a-to-b" $<))
   (-> ".b" ".a" (~ "b-to-a" $<))
   (: "all" '("foo.a" "foo.b"))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "Suffix rules that are each other's inverse don't form a cycle."
  '(#t ("a-to-b foo.a"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.a" old)
   (initialize quiet)
   (-> ".a" ".b" (~ "a-to-b" $<))
   (-> ".b" ".a" (~ "b-to-a" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.b"))))
     (list result (commands)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The order of suffix rules

(test-equal "Suffix rules are tried in the order they were defined."
  '(#t ("from-c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.f" old)
   (touch "foo.s" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "from-c" $<))
   (-> ".f" ".o" (~ "from-f" $<))
   (-> ".s" ".o" (~ "from-s" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "A suffix rule whose source is missing is passed over."
  '(#t ("from-f foo.f"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.f" old)
   (touch "foo.s" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "from-c" $<))
   (-> ".f" ".o" (~ "from-f" $<))
   (-> ".s" ".o" (~ "from-s" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "The first of two suffix rules for the same suffixes is used."
  '(#t ("first foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "first" $<))
   (-> ".c" ".o" (~ "second" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "A suffix rule of the script is tried before the built-in rules."
  ;; There is a built-in rule for ".c" to ".o", and built-in rules are
  ;; defined before any rule of the script.
  '(#t ("from-f foo.f"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.f" old)
   (initialize '("test" "--verbosity=0" "--builtins"))
   (-> ".f" ".o" (~ "from-f" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "A suffix rule of the script replaces the built-in rule for the same suffixes."
  '(#t ("mine foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (initialize '("test" "--verbosity=0" "--builtins"))
   (-> ".c" ".o" (~ "mine" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(define (parser-rules)
  "A grammar that can become an object file directly, or by way of a
C file, which is the route that has priority."
  (-> ".c" ".o" (~ "compile" $<))
  (-> ".y" ".o" (~ "yacc-and-compile" $<))
  (-> ".y" ".c" (~ "yacc" $<))
  (: "tags" '("parser.y") (~ "ctags" $^))
  (: "prog" '("parser.o") (~ "link" $^)))

(test-equal "The suffix rule with priority is used..."
  '(#t ("yacc parser.y" "compile parser.c" "link parser.o"))
  (in-temp-dir
   (use-stub-system!)
   (touch "parser.y" old)
   (initialize quiet)
   (parser-rules)
   (let ((result (execute #:exit? #f #:targets '("prog"))))
     (list result (commands)))))

(test-equal "... even if another target has had a lesser source built."
  '(#t ("ctags parser.y" "yacc parser.y" "compile parser.c" "link parser.o"))
  (in-temp-dir
   (use-stub-system!)
   (touch "parser.y" old)
   (initialize quiet)
   (parser-rules)
   (: "all" '("tags" "prog"))
   (let ((result (execute #:exit? #f #:targets '("all"))))
     (list result (commands)))))

(test-equal "... or if that target was an earlier top-level target."
  '(#t ("ctags parser.y" "yacc parser.y" "compile parser.c" "link parser.o"))
  (in-temp-dir
   (use-stub-system!)
   (touch "parser.y" old)
   (initialize quiet)
   (parser-rules)
   (let ((result (execute #:exit? #f #:targets '("tags" "prog"))))
     (list result (commands)))))

(test-equal "When the source with priority can't be built, the next one is used."
  '(#t ("yacc parser.y" "yacc-and-compile parser.y"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver
    (lambda (cmd)
      (stub-system-pass cmd)
      (if (string=? cmd "yacc parser.y") 1 0)))
   (touch "parser.y" old)
   (initialize quiet)
   (parser-rules)
   (let ((result (execute #:exit? #f #:targets '("parser.o"))))
     (list result (commands)))))

(test-equal "When the recipes of the selected suffix rule fail, no other is tried."
  '(#f ("from-c foo.c"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver stub-system-fail)
   (touch "foo.c" old)
   (touch "foo.f" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "from-c" $<))
   (-> ".f" ".o" (~ "from-f" $<))
   (: "listing" '("foo.f") #t)
   (let ((result (execute #:exit? #f #:targets '("listing" "foo.o"))))
     (list result (commands)))))

(test-equal "A newer source of a suffix rule that isn't used doesn't cause a rebuild."
  '(#t ())
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.o" mid)
   (touch "foo.f" new)
   (initialize quiet)
   (-> ".c" ".o" (~ "from-c" $<))
   (-> ".f" ".o" (~ "from-f" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Target rules that have no recipes

(test-equal "A rule with no recipes adds prerequisites to a suffix rule."
  '(#t ("compile foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.o" mid)
   (touch "foo.h" new)
   (initialize quiet)
   (-> ".c" ".o" (~ "compile" $<))
   (: "foo.o" '("foo.h"))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "The added prerequisites may come before the suffix rule."
  '(#t ("compile foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.o" mid)
   (touch "foo.h" new)
   (initialize quiet)
   (: "foo.o" '("foo.h"))
   (-> ".c" ".o" (~ "compile" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "A suffix target newer than its added prerequisites is up to date."
  '(#t ())
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.h" mid)
   (touch "foo.o" new)
   (initialize quiet)
   (-> ".c" ".o" (~ "compile" $<))
   (: "foo.o" '("foo.h"))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "Added prerequisites are built after the suffix source."
  '(#t ("generate foo.c" "generate foo.h" "compile foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.y" old)
   (touch "foo.h.in" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "compile" $<))
   (-> ".y" ".c" (~ "generate" $@))
   (: "foo.o" '("foo.h"))
   (: "foo.h" '("foo.h.in") (~ "generate" $@))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "A missing added prerequisite fails a suffix target."
  '(#f ())
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "compile" $<))
   (: "foo.o" '("foo.h"))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "With -k, the added prerequisites are built though the source failed."
  '(#f ("generate foo.c" "generate foo.h"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver
    (lambda (cmd)
      (stub-system-pass cmd)
      (if (string=? cmd "generate foo.c") 1 0)))
   (touch "foo.y" old)
   (initialize '("test" "--verbosity=0" "--continue-on-error"))
   (-> ".c" ".o" (~ "compile" $<))
   (-> ".y" ".c" (~ "generate" $@))
   (: "foo.o" '("foo.h"))
   (: "foo.h" '() (~ "generate" $@))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "Automatic variables of a suffix rule with added prerequisites."
  '(#t ("foo.o|foo|foo.c|foo.c foo.h bar.h|foo.c bar.h"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.h" old)
   (touch "foo.o" mid)
   (touch "foo.c" new)
   (touch "bar.h" new)
   (initialize quiet)
   (-> ".c" ".o"
       (lambda ()
         (string-append ($@) "|" ($*) "|" ($<) "|" ($^) "|" ($?))))
   ;; Naming the source again doesn't make it appear twice.
   (: "foo.o" '("foo.h" "foo.c"))
   (: "foo.o" '("bar.h" "foo.h"))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "Rules with no recipes add prerequisites to a rule with recipes."
  '(#t ("link main.o a.o b.o first main.o"))
  (in-temp-dir
   (use-stub-system!)
   (for-each (lambda (name) (touch name old))
             '("main.o" "a.o" "b.o"))
   (initialize quiet)
   (: "prog" '("a.o"))
   (: "prog" '("main.o") (~ "link" $^ "first" $<))
   (: "prog" '("b.o" "a.o"))
   (let ((result (execute #:exit? #f #:targets '("prog"))))
     (list result (commands)))))

(test-equal "A rule with recipes is preferred to a suffix rule."
  '(#t ("by-hand foo.o"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.h" old)
   (initialize quiet)
   (-> ".c" ".o" (~ "compile" $<))
   (: "foo.o" '("foo.h") (~ "by-hand" $@))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "With no recipes anywhere, a target passes after its prerequisites."
  '(#t ("build a" "build b"))
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (-> ".c" ".o" (~ "compile" $<))
   (: "all" '("a"))
   (: "all" '("b"))
   (: "a" '() "build a")
   (: "b" '() "build b")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "With no recipes anywhere, a failed prerequisite fails the target."
  '(#f ())
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (: "all" '("missing"))
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A suffix rule applies to a target whose rules have no recipes."
  '(#t ("build dep" "link all.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "all.c" old)
   (initialize quiet)
   (-> ".c" "" (~ "link" $<))
   (: "all" '("dep"))
   (: "dep" '() "build dep")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "The recipe #t keeps suffix rules away from a target."
  '(#t ("build dep"))
  (in-temp-dir
   (use-stub-system!)
   (touch "all.c" old)
   (initialize quiet)
   (-> ".c" "" (~ "link" $<))
   (: "all" '("dep") #t)
   (: "dep" '() "build dep")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "Two rules with recipes: a warning, and the later recipes are used."
  '(#t ("second b a") #t)
  (in-temp-dir
   (use-stub-system!)
   (touch "a" old)
   (touch "b" old)
   (initialize quiet)
   (let* ((warning (with-error-to-string
                     (lambda ()
                       (: "out" '("a") (~ "first" $^))
                       (: "out" '("b") (~ "second" $^)))))
          (result (execute #:exit? #f #:targets '("out"))))
     (list result
           (commands)
           (and (string-contains warning "Warning") #t)))))

(test-equal "A rule with no recipes doesn't cause a warning."
  ""
  (in-temp-dir
   (initialize quiet)
   (with-error-to-string
     (lambda ()
       (: "out" '("a") "build out")
       (: "out" '("b"))
       (: "out" '("c"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Continuing after an error

(define keep-going '("test" "--verbosity=0" "--continue-on-error"))

(define (failing-recipe name)
  "A recipe that records that it was run, like a command would, and
then fails."
  (lambda ()
    (stub-system-pass (string-append "build " name))
    #f))

(test-equal "Without -k, a failed prerequisite stops its siblings."
  '(#f ("build bad"))
  (in-temp-dir
   (use-stub-system!)
   (initialize quiet)
   (: "all" '("bad" "good") "build all")
   (: "bad" '() (failing-recipe "bad"))
   (: "good" '() "build good")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "With -k, the siblings of a failed prerequisite are built."
  '(#f ("build bad" "build good"))
  (in-temp-dir
   (use-stub-system!)
   (initialize keep-going)
   (: "all" '("bad" "good") "build all")
   (: "bad" '() (failing-recipe "bad"))
   (: "good" '() "build good")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "With -k, the build keeps going at every level of the graph."
  '(#f ("build bad" "build x" "build y" "build z"))
  (in-temp-dir
   (use-stub-system!)
   (initialize keep-going)
   (: "all" '("left" "z") "build all")
   (: "left" '("mid" "y") "build left")
   (: "mid" '("bad" "x") "build mid")
   (: "bad" '() (failing-recipe "bad"))
   (: "x" '() "build x")
   (: "y" '() "build y")
   (: "z" '() "build z")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "With -k, a missing prerequisite doesn't stop its siblings."
  '(#f ("build good"))
  (in-temp-dir
   (use-stub-system!)
   (initialize keep-going)
   (: "all" '("missing" "good") "build all")
   (: "good" '() "build good")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "With -k, a build with no failures is unaffected."
  '(#t ("build a" "build b" "build all"))
  (in-temp-dir
   (use-stub-system!)
   (initialize keep-going)
   (: "all" '("a" "b") "build all")
   (: "a" '() "build a")
   (: "b" '() "build b")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "With -k, a suffix rule still stops at the first usable source."
  ;; The suffix rule that was defined first is tried first.
  '(#t ("from-c foo.c"))
  (in-temp-dir
   (use-stub-system!)
   (touch "foo.c" old)
   (touch "foo.f" old)
   (initialize keep-going)
   (-> ".c" ".o" (~ "from-c" $<))
   (-> ".f" ".o" (~ "from-f" $<))
   (let ((result (execute #:exit? #f #:targets '("foo.o"))))
     (list result (commands)))))

(test-equal "A failed ~k recipe lets the rest run, but the target fails."
  '(#f ("first" "second" "third"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver
    (lambda (cmd)
      (stub-system-pass cmd)
      (if (string=? cmd "second") 1 0)))
   (initialize quiet)
   (: "all" '("part") "build all")
   (: "part" '() "first" (~k "second") "third")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "A failed ~- recipe lets the rest run, and the target passes."
  '(#t ("first" "second" "third" "build all"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver
    (lambda (cmd)
      (stub-system-pass cmd)
      (if (string=? cmd "second") 1 0)))
   (initialize quiet)
   (: "all" '("part") "build all")
   (: "part" '() "first" (~- "second") "third")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "After a failed ~k recipe, an ordinary failure still stops the rule."
  '(#f ("first" "second"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver stub-system-fail)
   (initialize quiet)
   (: "all" '() (~k "first") "second" "third")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-equal "With --ignore-errors, a failed ~k recipe is ignored."
  '(#t ("first" "second"))
  (in-temp-dir
   (reset-commands!)
   (install-alternate-system-driver stub-system-fail)
   (initialize '("test" "--verbosity=0" "--ignore-errors"))
   (: "all" '() (~k "first") "second")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Parallel jobs
;;
;; Running commands in the background, collecting their output and
;; passing signals on to them all need Guile 3.0.9 or later, with
;; threads.  Without that, each command is run to completion before
;; anything else is done, and the tests in this group and the next,
;; which are about what happens while commands are running, are
;; skipped.

(define background-commands?
  (begin
    (use-real-system!)
    ((@@ (potato rules) asynchronous-commands?))))

(test-begin "background commands")
(unless background-commands?
  (test-skip (lambda (runner) #t)))

(define (jobs n)
  (list "test" "--verbosity=0" (string-append "--jobs=" (number->string n))))

(define (rendezvous me other)
  "A command that succeeds only if the command for OTHER is running at
the same time as it is."
  (string-append
   "touch " me ".started; "
   "n=0; while [ ! -f " other ".started ]; do "
   "n=$((n+1)); [ $n -gt 40 ] && exit 1; sleep 0.05; done"))

(test-assert "With two jobs, two targets are built at the same time."
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (: "all" '("a" "b"))
   (: "a" '() (rendezvous "a" "b"))
   (: "b" '() (rendezvous "b" "a"))
   (execute #:exit? #f)))

(test-assert "Serial recipes never run at the same time."
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 3))
   (let ((alone "mkdir busy && sleep 0.2 && rmdir busy"))
     (: "all" '("a" "b" "c"))
     (: "a" '() (serial-recipe (~ alone)))
     (: "b" '() (serial-recipe (~ alone)))
     (: "c" '() (serial-recipe (~ alone))))
   (execute #:exit? #f)))

(test-assert "Serial recipes of a suffix rule don't, either."
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (touch "a.in")
   (touch "b.in")
   (: "all" '("a.out" "b.out"))
   (-> ".in" ".out"
       (serial-recipe (~ "mkdir busy && sleep 0.2 && rmdir busy")))
   (execute #:exit? #f)))

(test-assert "Other recipes do run at the same time as a serial one."
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (: "all" '("a" "b" "c"))
   (: "a" '() (serial-recipe (~ (rendezvous "a" "c"))))
   (: "b" '() (serial-recipe (~ "true")))
   (: "c" '() (rendezvous "c" "a"))
   (execute #:exit? #f)))

(test-assert "With one job, they are not."
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 1))
   (: "all" '("a" "b"))
   (: "a" '() (rendezvous "a" "b"))
   (: "b" '() (rendezvous "b" "a"))
   (not (execute #:exit? #f))))

(test-assert "No more targets are built at once than there are jobs."
  ;; Three targets could run together, but only two may.
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (let ((crowded
          (lambda (me)
            (string-append
             "touch " me ".running; sleep 0.2; "
             "[ $(ls *.running | wc -l) -le 2 ] || touch crowded; "
             "rm " me ".running"))))
     (: "all" '("a" "b" "c"))
     (: "a" '() (crowded "a"))
     (: "b" '() (crowded "b"))
     (: "c" '() (crowded "c")))
   (and (execute #:exit? #f)
        (not (file-exists? "crowded")))))

(test-equal "With many jobs, a target still waits for its prerequisites."
  '(#t "gen\nlib\napp\n")
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 8))
   (: "all" '("app" "lib"))
   (: "app" '("lib" "gen") "sleep 0.05; echo app >> log")
   (: "lib" '("gen") "sleep 0.1; echo lib >> log")
   (: "gen" '() "sleep 0.1; echo gen >> log")
   (let ((result (execute #:exit? #f)))
     (list result (call-with-input-file "log" read-string)))))

(test-equal "With many jobs, a failure lets running jobs finish and starts no more."
  '(#f #t #f)
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 4))
   (: "all" '("bad" "slow") "touch all.done")
   (: "bad" '() "false")
   (: "slow" '() "sleep 0.3; touch slow.done")
   (let ((result (execute #:exit? #f)))
     (list result (file-exists? "slow.done") (file-exists? "all.done")))))

(test-equal "After a failure, a target that was waiting for a job slot isn't started."
  ;; "extra" is waiting for a slot when "bad" fails and frees one.
  '(#f #t #f)
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (: "all" '("bad" "branch") "touch all.done")
   (: "branch" '("slow" "extra") "touch branch.done")
   (: "bad" '() "sleep 0.1; false")
   (: "slow" '() "sleep 0.4; touch slow.done")
   (: "extra" '() "touch extra.done")
   (let ((result (execute #:exit? #f)))
     (list result
           (file-exists? "slow.done")
           (or (file-exists? "extra.done")
               (file-exists? "branch.done")
               (file-exists? "all.done"))))))

(test-equal "With many jobs and -k, everything that can be built is built."
  '(#f #t #t #f)
  (in-temp-dir
   (use-real-system!)
   (initialize '("test" "--verbosity=0" "--jobs=4" "--continue-on-error"))
   (: "all" '("left" "right") "touch all.done")
   (: "left" '("bad" "x") "touch left.done")
   (: "right" '("y") "touch right.done")
   (: "bad" '() "sleep 0.1; false")
   (: "x" '() "sleep 0.2; touch x.done")
   (: "y" '() "sleep 0.2; touch y.done")
   (let ((result (execute #:exit? #f)))
     (list result
           (file-exists? "x.done")
           (file-exists? "right.done")
           (or (file-exists? "left.done") (file-exists? "all.done"))))))

(test-equal "With many jobs, each recipe sees its own automatic variables."
  '(#t ("a:a.in" "b:b.in" "c:c.in"))
  (in-temp-dir
   (use-real-system!)
   (for-each (lambda (name) (touch name old)) '("a.in" "b.in" "c.in"))
   (initialize (jobs 3))
   (let* ((seen '())
          (note (lambda ()
                  (set! seen (cons (string-append ($@) ":" ($<)) seen))
                  #t)))
     (: "all" '("a" "b" "c"))
     (: "a" '("a.in") "sleep 0.3" note)
     (: "b" '("b.in") "sleep 0.1" note)
     (: "c" '("c.in") "sleep 0.2" note)
     (let ((result (execute #:exit? #f)))
       (list result (sort seen string<?))))))

(test-equal "The output of a command is written by the build itself."
  '(#t "hello\nworld\n")
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (: "all" '() "echo hello; echo world")
   (let* ((result #f)
          (output (output-of (set! result (execute #:exit? #f)))))
     (list result output))))

(test-equal "The error output of a command goes to the error port."
  '(#t "" "oops\n")
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (: "all" '() "echo oops >&2")
   (let* ((result #f)
          (output #f)
          (errors (with-error-to-string
                    (lambda ()
                      (set! output (output-of (set! result (execute #:exit? #f))))))))
     (list result output errors))))

(test-equal "The lines of commands that run together are never mixed up."
  '(#t #t)
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 4))
   (let ((chatter
          (lambda (word)
            (string-append "for i in 1 2 3 4 5 6 7 8 9 10; do echo "
                           word word word word "; done"))))
     (: "all" '("a" "b" "c" "d"))
     (: "a" '() (chatter "alpha"))
     (: "b" '() (chatter "bravo"))
     (: "c" '() (chatter "charlie"))
     (: "d" '() (chatter "delta")))
   (let* ((result #f)
          (output (output-of (set! result (execute #:exit? #f))))
          (lines (filter (lambda (line) (not (string-null? line)))
                         (string-split output #\newline))))
     (list result
           (and (= 40 (length lines))
                (every (lambda (line)
                         (member line '("alphaalphaalphaalpha"
                                        "bravobravobravobravo"
                                        "charliecharliecharliecharlie"
                                        "deltadeltadeltadelta")))
                       lines)
                #t)))))

(test-equal "An error in a procedure recipe waits for the running commands."
  '(kaboom #t #t ("p" "q"))
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 2))
   (: "all" '("slow" "boom"))
   (: "slow" '() "sleep 0.3; touch slow.done")
   (: "boom" '() (lambda () (throw 'kaboom)))
   (let* ((thrown (catch 'kaboom
                    (lambda () (execute #:exit? #f) #f)
                    (lambda (key . args) key)))
          ;; The command had finished by the time the error got out.
          (finished? (file-exists? "slow.done")))
     ;; And a later build is none the worse for it.
     (initialize (jobs 2))
     (: "all" '("p" "q"))
     (: "p" '() "sleep 0.2; touch p")
     (: "q" '() "sleep 0.2; touch q")
     (let ((result (execute #:exit? #f)))
       (list thrown finished? result
             (filter file-exists? '("p" "q" "boom")))))))

(test-equal "An error doesn't lose track of commands that finished together."
  ;; The commands of "a" and "b" both finish while the procedure of
  ;; "c" keeps the build busy, so the news of both arrives at once.
  ;; Then the next recipe of "a" raises an error.
  '(kaboom #t)
  (in-temp-dir
   (use-real-system!)
   (initialize (jobs 3))
   (: "all" '("a" "b" "c"))
   (: "a" '() "sleep 0.1" (lambda () (throw 'kaboom)))
   (: "b" '() "sleep 0.1; touch b.done")
   (: "c" '() (lambda () (usleep 400000) #t))
   (let ((thrown (catch 'kaboom
                   (lambda () (execute #:exit? #f) #f)
                   (lambda (key . args) key))))
     (list thrown (file-exists? "b.done")))))

(test-equal "A stand-in for the system procedure is called by the build itself."
  '(#t ("build a" "build b" "build all"))
  (in-temp-dir
   (use-stub-system!)
   (initialize (jobs 4))
   (: "all" '("a" "b") "build all")
   (: "a" '() "build a")
   (: "b" '() "build b")
   (let ((result (execute #:exit? #f)))
     (list result (commands)))))

(test-assert "An invalid number of jobs is ignored, with a warning."
  (in-temp-dir
   (use-stub-system!)
   (let ((warning (with-error-to-string
                    (lambda ()
                      (initialize '("test" "--verbosity=0" "--jobs=lots"))))))
     (: "all" '() "build all")
     (and (string-contains warning "Warning")
          (execute #:exit? #f)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Signals
;;
;; A signal ends the process, so these builds are run by another
;; Guile, which is sent the signal once its build is under way.

(define* (interrupt-a-build signal jobs #:optional (environment ""))
  "Run a build script in the current directory, send it SIGNAL once
its first command has started, and return its exit status.  What it
wrote to the error port is left in the file 'errors'.  ENVIRONMENT is
a string of shell variable assignments for the build."
  (call-with-output-file "makefile.scm"
    (lambda (port)
      (for-each
       (lambda (form) (write form port) (newline port))
       `((use-modules (potato make))
         (initialize (list "test" "--verbosity=0" ,jobs))
         (: "all" '("out.txt" "kept.txt"))
         (: "out.txt" '()
            "echo partial > out.txt; touch started; sleep 20; touch after")
         (: "kept.txt" '("kept.in")
            "sleep 20")
         (execute)))))
  (touch "kept.in" old)
  (touch "kept.txt" mid "keep")
  (call-with-output-file "run.sh"
    (lambda (port)
      (format port "~a ~a --no-auto-compile -L ~s -s makefile.scm 2> errors &~%"
              environment
              (or (getenv "GUILE") "guile")
              (getenv "abs_top_srcdir"))
      (display "pid=$!
n=0
while [ ! -f started ]; do
  n=$((n+1)); [ $n -gt 600 ] && exit 99; sleep 0.1
done
" port)
      (format port "kill -~a $pid~%wait $pid~%" signal)))
  (status:exit-val (system "sh run.sh")))

(test-equal "SIGTERM ends the build, and removes the target that was being built."
  ;; 143 is how a shell reports death by signal 15.
  '(143 #f #f #t "keep")
  (in-temp-dir
   (let ((status (interrupt-a-build "TERM" "--jobs=1")))
     (list status
           (file-exists? "out.txt")
           ;; The command was stopped too.
           (file-exists? "after")
           (and (string-contains (call-with-input-file "errors" read-string)
                                 "Deleting file \"out.txt\"")
                #t)
           ;; A target whose recipes hadn't touched it is left alone.
           (call-with-input-file "kept.txt" read-string)))))

(test-equal "SIGUSR2 is left alone by default."
  ;; So it just ends the process, with nothing tidied up.
  '(#t #t "")
  (in-temp-dir
   (let ((status (interrupt-a-build "USR2" "--jobs=1"
                                    "POTATO_MAKE_SIGUSR2=")))
     (list (= status (+ 128 SIGUSR2))
           (file-exists? "out.txt")
           (call-with-input-file "errors" read-string)))))

(test-equal "SIGUSR2 does the same as SIGTERM if POTATO_MAKE_SIGUSR2 is set."
  '(#t #f #f #t "keep")
  (in-temp-dir
   (let ((status (interrupt-a-build "USR2" "--jobs=1"
                                    "POTATO_MAKE_SIGUSR2=1")))
     (list (= status (+ 128 SIGUSR2))
           (file-exists? "out.txt")
           (file-exists? "after")
           (and (string-contains (call-with-input-file "errors" read-string)
                                 "Deleting file \"out.txt\"")
                #t)
           (call-with-input-file "kept.txt" read-string)))))

(test-equal "SIGHUP does the same, with several jobs running."
  '(129 #f #f "keep")
  (in-temp-dir
   (let ((status (interrupt-a-build "HUP" "--jobs=2")))
     (list status
           (file-exists? "out.txt")
           (file-exists? "after")
           (call-with-input-file "kept.txt" read-string)))))

(test-end "background commands")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Output

(define (build-with-arguments . args)
  "Run a tiny build with the given command-line arguments and return
what it printed."
  (use-stub-system!)
  (output-of
   (initialize (cons "test" args))
   (?= LAZY (lambda () "lazy value"))
   (:= EAGER "eager value")
   (: "all" '("part"))
   (: "part" '()
      (~ "echo" ($ EAGER) ($ LAZY))
      (~@ "echo silent"))
   (execute #:exit? #f)))

(test-equal "Verbosity 0 prints nothing."
  ""
  (build-with-arguments "--verbosity=0"))

(test-assert "Verbosity 1 prints the target but not the commands."
  (let ((out (build-with-arguments "--verbosity=1")))
    (and (string-contains out "part")
         (not (string-contains out "echo")))))

(test-assert "Verbosity 2 prints commands, except silent ones."
  (let ((out (build-with-arguments "--verbosity=2")))
    (and (string-contains out "echo eager value lazy value")
         (not (string-contains out "echo silent")))))

(test-assert "Verbosity 3 prints everything, including silent commands."
  (let ((out (build-with-arguments "--verbosity=3")))
    (and (string-contains out "echo eager value lazy value")
         (string-contains out "echo silent")
         (string-contains out "Target rule")
         (string-contains out "LAZY"))))

(test-assert "ASCII mode output contains only ASCII characters."
  (let ((out (build-with-arguments "--verbosity=3" "--ascii")))
    (string-every (lambda (c)
                    (or (char=? c #\newline)
                        (and (char>=? c #\space) (char<? c #\delete))))
                  out)))

(test-assert "--no-execution prints the commands that would have been run."
  (let ((out (build-with-arguments "--no-execution")))
    (and (null? (commands))
         (string-contains out "echo eager value lazy value")
         (not (string-contains out "echo silent")))))

(define escape (string #\escape))

(test-assert "By default, output that doesn't go to a terminal has no colors."
  (let ((out (build-with-arguments "--verbosity=2")))
    (and (string-contains out "PASS")
         (not (string-contains out escape)))))

(test-assert "--color=always uses colors anyway."
  (let ((out (build-with-arguments "--verbosity=2" "--color=always")))
    (and (string-contains out "PASS")
         (string-contains out escape)
         #t)))

(test-assert "--color=never doesn't, and --ascii overrides --color=always."
  (not (or (string-contains (build-with-arguments "--verbosity=2"
                                                  "--color=never")
                            escape)
           (string-contains (build-with-arguments "--verbosity=2"
                                                  "--color=always" "--ascii")
                            escape))))

(test-assert "An invalid --color setting is ignored, with a warning."
  (string-contains
   (with-error-to-string
     (lambda ()
       (initialize '("test" "--verbosity=0" "--color=sometimes"))))
   "Warning"))

(test-exit "build")
