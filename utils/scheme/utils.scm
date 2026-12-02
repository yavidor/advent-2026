#!/usr/bin/env scheme-script

(import (chezscheme))

;Gets the content of a file as a list
;Each entry in the list is a line
;input:
;  fn - File Name
(define read-file
  (lambda (fn)
    (call-with-port
      (open-file-input-port fn
        (file-options)
        (buffer-mode block)
        (native-transcoder))
      (lambda (p)
        (letrec ((lp (lambda (line)
                      (if (eof-object? line)
                        '()
                        (cons line (lp (get-line p)))))))
          (lp (get-line p)))))))

(define get-example
  (lambda ()
    (read-file "../example.txt")))

(define get-input
  (lambda ()
    (read-file "../input.txt")))

(define with (lambda (l f) (apply f l)))
