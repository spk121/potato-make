(define-module (potato try-compile)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (potato makevars)
  #:use-module (potato rules)
  #:export (try-compile try-run if-try-compile if-try-run))

(define (with-makevars overrides thunk)
  (let ((saved (hash-map->list cons %makevars)))
    (dynamic-wind
      (lambda ()
        (for-each (lambda (entry)
                    (hash-set! %makevars (car entry) (cons (cdr entry) 1)))
                  overrides))
      thunk
      (lambda ()
        (hash-clear! %makevars)
        (for-each (lambda (entry)
                    (hash-set! %makevars (car entry) (cdr entry)))
                  saved)))))

(define (with-captured-output receiver thunk)
  (if (not receiver)
      (thunk)
      (let ((port (tmpfile))
            (stdout (dup 1))
            (stderr (dup 2))
            (result #f)
            (failure #f))
        (dynamic-wind
          (lambda () #t)
          (lambda ()
            (dynamic-wind
              (lambda ()
                (force-output (current-output-port))
                (force-output (current-error-port))
                (dup2 (fileno port) 1)
                (dup2 (fileno port) 2))
              (lambda ()
                (catch #t
                  (lambda ()
                    (set! result
                          (with-output-to-port port
                            (lambda ()
                              (with-error-to-port port thunk)))))
                  (lambda (key . args)
                    (set! failure (cons key args)))))
              (lambda ()
                (dynamic-wind
                  (lambda () #t)
                  (lambda () (force-output port))
                  (lambda ()
                    (dup2 stdout 1)
                    (dup2 stderr 2)))))
            (seek port 0 SEEK_SET)
            (receiver (read-string port))
            (when failure
              (apply throw (car failure) (cdr failure)))
            result)
          (lambda ()
            (close stdout)
            (close stderr)
            (close-port port))))))

(define (prepare-source source contents copy-from)
  (when (and contents copy-from)
    (error "try-compile: specify either contents or copy-from"))
  (when (and (or contents copy-from) (not source))
    (error "try-compile: source is required"))
  (cond
   (contents
    (let ((text (if (procedure? contents) (contents) contents)))
      (unless (string? text)
        (error "try-compile: contents must be a string" text))
      (call-with-output-file source
        (lambda (port) (display text port)))))
   (copy-from (copy-file copy-from source))))

(define* (try-compile target #:key source contents copy-from
                      (makevars '()) (output #f))
  "Build TARGET with optional temporary makevars and prepared source."
  (with-captured-output
   output
   (lambda ()
     (and (catch 'system-error
            (lambda () (prepare-source source contents copy-from) #t)
            (lambda (key . args)
              (format (current-error-port) "try-compile: ~a~%" args)
              #f))
          (with-makevars
           makevars
           (lambda ()
             (probe-build target
                          (if (or contents copy-from) (list source) '()))))))))

(define (with-environment variables thunk)
  (for-each
   (lambda (entry)
     (unless (and (pair? entry)
                  (string? (car entry))
                  (not (string-null? (car entry)))
                  (not (string-index (car entry) #\=))
                  (not (string-index (car entry) #\nul))
                  (string? (cdr entry))
                  (not (string-index (cdr entry) #\nul)))
       (error "try-run: invalid environment entry" entry)))
   variables)
  (let ((saved (map (lambda (entry) (cons (car entry) (getenv (car entry))))
                    variables)))
    (dynamic-wind
      (lambda ()
        (for-each (lambda (entry) (setenv (car entry) (cdr entry))) variables))
      thunk
      (lambda ()
        (for-each (lambda (entry)
                    (if (cdr entry)
                        (setenv (car entry) (cdr entry))
                        (unsetenv (car entry))))
                  saved)))))

(define* (try-run target #:key source contents copy-from
                  (makevars '()) (output #f) (environment '())
                  (program target) (arguments '()))
  "Build TARGET, then run PROGRAM and return whether it exits successfully."
  (and (try-compile target #:source source #:contents contents
                    #:copy-from copy-from #:makevars makevars #:output output)
       (with-environment
        environment
        (lambda ()
          (let* ((path (if (string-index program #\/)
                           program
                           (string-append "./" program)))
                 (status (apply system* path arguments)))
            (and (status:exit-val status)
                 (zero? (status:exit-val status))))))))

(define-syntax-rule (if-try-compile (target option ...) consequent alternate)
  (if (try-compile target option ...) consequent alternate))

(define-syntax-rule (if-try-run (target option ...) consequent alternate)
  (if (try-run target option ...) consequent alternate))
