(define-module (potato text)
  #:export (underline
            default
            right-arrow
            left-arrow
            ellipses
            C0
            red green
            lquo
            rquo
            color?
            unicode?
            initialize-text
            message-receiver))

;; If this is a procedure, it is called with the text of each message
;; about the progress of a build, such as a command that is about to be
;; run, instead of the message being written to the standard output.
;; This tells messages apart from the output of the recipes.
(define message-receiver (make-parameter #f))

;; Whether to use colors, and whether to use characters outside of
;; ASCII, is decided separately for the standard output and for the
;; standard error, which are known here as the streams 'out and 'err.
;; They often lead to different places: one to a terminal, say, and
;; the other to a log file.
;;
;; It is decided once, by 'initialize-text', before a build starts.
;; During a build, the commands that are run write to pipes and not to
;; the terminal, and their output is written out by a single thread,
;; so that would be no time to go asking what kind of device is at the
;; other end.

(define %color-out #t)
(define %color-err #t)
(define %unicode-out #t)
(define %unicode-err #t)

(define (color? stream)
  "True if color escape sequences are to be used on STREAM, which is
'out or 'err."
  (if (eq? stream 'err) %color-err %color-out))

(define (unicode? stream)
  "True if characters outside of ASCII are to be used on STREAM, which
is 'out or 'err."
  (if (eq? stream 'err) %unicode-err %unicode-out))

(define (terminal? port)
  (and (file-port? port)
       (isatty? port)))

(define (detect-color port)
  "True if PORT is a terminal that can be expected to understand color
escape sequences, and the user hasn't asked to be spared them."
  (let ((no-color (getenv "NO_COLOR"))
        (term (getenv "TERM")))
    (and (terminal? port)
         ;; See https://no-color.org
         (not (and no-color (not (string-null? no-color))))
         term
         (not (string-null? term))
         (not (string=? term "dumb")))))

(define (detect-unicode port)
  "True if the encoding of PORT can represent any character."
  (let ((encoding (port-encoding port)))
    (and (string? encoding)
         (string-prefix-ci? "UTF" encoding))))

(define* (initialize-text ascii #:optional (color 'always) (unicode 'always))
  "Decide how text is to be styled on each of the two streams.

If ASCII is true, there are no colors and no characters outside of
ASCII on either stream.

Otherwise, COLOR and UNICODE are each one of the symbols 'always,
'never, or 'auto.  With 'auto, the current output port and the current
error port are examined, each on its own: colors are used on a port
that is a terminal, unless the environment variable NO_COLOR is set or
TERM is 'dumb', and characters outside of ASCII are used on a port
whose encoding is a Unicode one."
  (let ((decide (lambda (mode detect port)
                  (and (not ascii)
                       (case mode
                         ((always) #t)
                         ((never) #f)
                         (else (detect port)))))))
    (set! %color-out (decide color detect-color (current-output-port)))
    (set! %color-err (decide color detect-color (current-error-port)))
    (set! %unicode-out (decide unicode detect-unicode (current-output-port)))
    (set! %unicode-err (decide unicode detect-unicode (current-error-port)))))

(define* (default #:optional (stream 'out))
  (if (color? stream)
      (string #\escape #\[ #\0 #\m)
      ""))

(define* (bold #:optional (stream 'out))
  (if (color? stream)
      (string #\escape #\[ #\1 #\m)
      ""))

(define* (underline #:optional (stream 'out))
  (if (color? stream)
      (string #\escape #\[ #\4 #\m)
      ""))

(define* (red #:optional (stream 'out))
  (if (color? stream)
      (string #\escape #\[ #\3 #\1 #\m)
      ""))

(define* (green #:optional (stream 'out))
  (if (color? stream)
      (string #\escape #\[ #\3 #\2 #\m)
      ""))

(define* (blue #:optional (stream 'out))
  (if (color? stream)
      (string #\escape #\[ #\3 #\4 #\m)
      ""))

(define* (important #:optional (stream 'out))
  (if (unicode? stream)
      "⚠"                               ; U+26A0 WARNING SIGN
      "!!!"))

(define* (stop #:optional (stream 'out))
  (if (unicode? stream)
      "🛑"                               ; U+26A0 WARNING SIGN
      "XXX"))

(define* (right-arrow #:optional (stream 'out))
  (if (unicode? stream)
      "→" "->"))

(define* (left-arrow #:optional (stream 'out))
  (if (unicode? stream)
      "←" "<-"))

(define* (ellipses #:optional (stream 'out))
  (if (unicode? stream) "…" "..."))

(define* (QED #:optional (stream 'out))
  (if (unicode? stream) "∎" "QED"))                ; U+220E END OF PROOF

(define* (C0 c #:optional (stream 'out))
  (if (unicode? stream)
      ;; Replace control codes with control pictures
      (string (integer->char (+ #x2400 (char->integer c))))
      (list-ref '("<NUL>" "<SOH>" "<STX>" "<ETX>" "<EOT>" "<ENQ>"
                  "<ACK>" "<BEL>" "<BS>"  "<HT>"  "<LF>"
                  "<VT>" "<FF>" "<CR>" "<SO>" "<SI>"
                  "<DLE>" "<DC1>" "<DC2>" "<DC3>" "<DC4>"
                  "<NAK>" "<SYN>" "<ETB>" "<CAN>" "<EM>"
                  "<SUB>" "<ESC>" "<FS>" "<GS>" "<RS>"
                  "<US>")
                (char->integer c))))

(define* (lquo #:optional (stream 'out))
  (if (unicode? stream) (string #\“) (string #\")))

(define* (rquo #:optional (stream 'out))
  (if (unicode? stream) (string #\”) (string #\")))

(define* (BOL #:optional (stream 'out))
  "go to beginning of line"
  (if (color? stream) (string #\escape #\[ #\G) "\n"))

#|
in quiet mode it is just
☐ target -> parent (when building)
☒ target -> parent   (on pass)
⚠ target -> parent   (on fail but continue)
🛑 target -> parent  (on stop)
∎                    (on successful completion)

in normal mode it is
?  target -> parent
☐ recipe truncated to 70 cols, using C0 control pics
  etc
then
☒ target -> parent   (on pass)
|#
