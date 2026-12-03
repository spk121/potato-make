;;; text.scm -- part of the Potato Make test suite.

(use-modules (potato text)
             (srfi srfi-1)
             (srfi srfi-64)
             (tests common))

(test-begin "text")

(define (ascii-string? str)
  (string-every (lambda (c) (and (char>=? c #\space) (char<? c #\delete)))
                str))

;;;;;;;;;;;;;;;;
;; ASCII mode

(initialize-text #t)

(test-equal "ASCII mode: color and style codes are empty strings."
  '("" "" "" "")
  (list (default) (underline) (red) (green)))

(test-equal "ASCII mode: arrows." '("->" "<-") (list (right-arrow) (left-arrow)))
(test-equal "ASCII mode: ellipses." "..." (ellipses))
(test-equal "ASCII mode: quotes." '("\"" "\"") (list (lquo) (rquo)))
(test-equal "ASCII mode: NUL control character name." "<NUL>" (C0 #\nul))
(test-equal "ASCII mode: tab control character name." "<HT>" (C0 #\tab))
(test-equal "ASCII mode: newline control character name." "<LF>" (C0 #\newline))
(test-equal "ASCII mode: US control character name." "<US>" (C0 (integer->char 31)))

(test-assert "ASCII mode: every helper returns plain ASCII."
  (every ascii-string?
         (list (default) (underline) (red) (green) (right-arrow)
               (left-arrow) (ellipses) (lquo) (rquo) (C0 #\tab))))

;;;;;;;;;;;;;;;;
;; Fancy mode

(initialize-text #f)

(test-equal "Fancy mode: default is the ANSI reset sequence."
  (string-append (string #\escape) "[0m") (default))
(test-equal "Fancy mode: underline." (string-append (string #\escape) "[4m") (underline))
(test-equal "Fancy mode: red." (string-append (string #\escape) "[31m") (red))
(test-equal "Fancy mode: green." (string-append (string #\escape) "[32m") (green))
(test-equal "Fancy mode: arrows." '("→" "←") (list (right-arrow) (left-arrow)))
(test-equal "Fancy mode: ellipses." "…" (ellipses))
(test-equal "Fancy mode: quotes." '("“" "”") (list (lquo) (rquo)))
(test-equal "Fancy mode: tab is shown as a control picture."
  "␉" (C0 #\tab))
(test-equal "Fancy mode: newline is shown as a control picture."
  "␊" (C0 #\newline))

;;;;;;;;;;;;;;;;
;; Each stream is examined on its own

(define (with-ports out-encoding err-encoding thunk)
  "Call THUNK with the current output port and the current error port
being string ports that have the given encodings."
  (call-with-output-string
    (lambda (out)
      (call-with-output-string
        (lambda (err)
          (set-port-encoding! out out-encoding)
          (set-port-encoding! err err-encoding)
          (with-output-to-port out
            (lambda ()
              (with-error-to-port err thunk))))))))

(define (styles)
  (list (color? 'out) (unicode? 'out) (color? 'err) (unicode? 'err)))

(test-equal "Auto: a port that isn't a terminal gets no colors."
  '(#f #t #f #t)
  (let ((result #f))
    (with-ports "UTF-8" "UTF-8"
      (lambda ()
        (initialize-text #f 'auto 'auto)
        (set! result (styles))))
    result))

(test-equal "Auto: only a port with a Unicode encoding gets Unicode (output)."
  '(#f #f #f #t)
  (let ((result #f))
    (with-ports "ISO-8859-1" "UTF-8"
      (lambda ()
        (initialize-text #f 'auto 'auto)
        (set! result (styles))))
    result))

(test-equal "Auto: only a port with a Unicode encoding gets Unicode (error)."
  '(#f #t #f #f)
  (let ((result #f))
    (with-ports "UTF-8" "ISO-8859-1"
      (lambda ()
        (initialize-text #f 'auto 'auto)
        (set! result (styles))))
    result))

(test-equal "The helpers style each stream as was decided for it."
  '("->" "→" "\"" "“")
  (let ((result #f))
    (with-ports "ISO-8859-1" "UTF-8"
      (lambda ()
        (initialize-text #f 'auto 'auto)
        (set! result (list (right-arrow) (right-arrow 'err)
                           (lquo 'out) (lquo 'err)))))
    result))

(test-equal "The decision is made once, and outlasts the ports."
  '(#f #f #f #t)
  (begin
    (with-ports "ISO-8859-1" "UTF-8"
      (lambda ()
        (initialize-text #f 'auto 'auto)))
    (styles)))

(test-equal "Colors can be forced on, whatever the ports are."
  '(#t #t #t #f)
  (let ((result #f))
    (with-ports "UTF-8" "ISO-8859-1"
      (lambda ()
        (initialize-text #f 'always 'auto)
        (set! result (styles))))
    result))

(test-equal "Colors can be forced off."
  '(#f #t #f #t)
  (begin
    (initialize-text #f 'never 'always)
    (styles)))

(test-equal "ASCII mode overrides everything."
  '(#f #f #f #f)
  (begin
    (initialize-text #t 'always 'always)
    (styles)))

(test-exit "text")
