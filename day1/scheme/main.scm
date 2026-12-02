#!/usr/bin/env -S scheme --script

(load "../../utils/scheme/utils.scm")

(define delete
  (letrec
    ((d
        (lambda (l v)
          (if (null? l)
            l
            (with l (lambda (a . s)
                     (if (eq? v a)
                       s
                       (cons a (d s v)))))))))
    d))

(define list-string->number
  (letrec
    ((lsn (lambda (l)
           (if (null? l)
             l
             (cons (string->number (car l)) (lsn (cdr l)))))))
    lsn))

(define insert
  (letrec
    ((in (lambda (l el)
          (if (null? l)
            (cons (cons el 1) '())
            (if (= el (caar l))
              (cons (cons el (+ (cdar l) 1)) (cdr l))
              (cons (car l) (in (cdr l) el)))))))
    in))

(define extract-f
  (letrec
    ((em (lambda (l m f)
          (if (null? l)
            m
            (with l (lambda (a . s)
                     (if (= (f (cdr a) (cdr m)) (cdr m))
                       (em s m f)
                       (em s a f))))))))
    em))

(define create-list-of-occ
  (lambda (l ol)
    (if (null? l)
      ol
      (create-list-of-occ (cdr l) (insert ol (car l))))))

(define mult-n-f
  (letrec
    ((mnm (lambda (l n f)
           (if (zero? n)
             1
             (* (car (extract-f l (car l) f)) (mnm (delete l (extract-f l (car l) f)) (- n 1) f))))))
    mnm))

(define part-one
  (lambda ()
    (mult-n-f (create-list-of-occ (list-string->number (get-input)) '()) 3 max)))
(define part-two
  (lambda ()
    (mult-n-f (create-list-of-occ (list-string->number (get-input)) '()) 3 min)))

(pretty-print (part-one))
(pretty-print (part-two))
