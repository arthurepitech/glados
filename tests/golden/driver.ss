;; Runs a program with Chez Scheme under the subject's rules, for the golden tests of part 1.
;; It reads every form of the standard input with Chez's reader, evaluates it in the
;; interaction environment and writes each value but void with write, as the REPL shows a
;; result. At the first error it stops: Chez's own message, as display-condition words it, goes
;; to the error output in the subject's format ("Exception in car: 1 is not a pair" becomes
;; "*** ERROR in car : 1 is not a pair."), and the exit status is 84.
(define (subject-format text)
  (let* ([n (string-length text)]
         [colon (let find ([i 0]) (cond [(>= (+ i 1) n) #f]
                                        [(and (char=? (string-ref text i) #\:) (char=? (string-ref text (+ i 1)) #\space)) i]
                                        [else (find (+ i 1))]))]
         [prefix (if colon (substring text 0 colon) text)]
         [message (if colon (substring text (+ colon 2) n) "")]
         [who (if (and (> (string-length prefix) 13) (string=? (substring prefix 0 13) "Exception in "))
                  (string-append " in " (substring prefix 13 (string-length prefix)))
                  "")])
    (string-append "*** ERROR" who " : " message ".")))
(guard (c [#t (flush-output-port (current-output-port))
              (display (subject-format (call-with-string-output-port (lambda (p) (display-condition c p))))
                       (current-error-port))
              (newline (current-error-port))
              (exit 84)])
  (let loop ()
    (let ([form (read)])
      (unless (eof-object? form)
        (call-with-values (lambda () (eval form))
          (lambda values
            (for-each (lambda (v) (unless (eq? v (void)) (write v) (newline))) values)))
        (loop)))))
(exit 0)
