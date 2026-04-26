(cl:in-package :cl-user)
(defpackage :coalton-cont
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-cont/vm)
  (:export
   #:Cont
   #:call-cc
   #:run-cont
   #:eval-cont))
(in-package :coalton-cont)

(cl:declaim (cl:optimize (cl:speed 1) (cl:debug 3) (cl:safety 3)))
;; (cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (repr :native instruction)
  (define-type (Cont :r :a))

  (inline)
  (declare run-cont (Cont :r :a * (:a -> :r) -> :r))
  (define (run-cont cont final-cont)
    (final-cont
     (lisp (-> :a) (cont)
       (cont-run cont))))

  (inline)
  (declare eval-cont (Cont :a :a -> :a))
  (define (eval-cont cont)
    (lisp (-> :a) (cont)
      (cont-run cont)))

  (define-instance (Functor (Cont :r))
    (inline)
    (define (map f cont)
      (lisp (-> Cont :r :b) (f cont)
        (cont-map% f cont))))

  (inline)
  (declare flatmap-cont (Cont :r :a * (:a -> Cont :r :b) -> Cont :r :b))
  (define (flatmap-cont cont k)
    (lisp (-> Cont :r :b) (cont k)
      (cont-bind% cont k)))

  (inline)
  (declare call-cc (((:a -> Cont :r :b) -> Cont :r :a) -> Cont :r :a))
  (define (call-cc thunk)
    (lisp (-> Cont :r :a) (thunk)
      (cont-callcc% thunk)))

  (define-instance (Applicative (Cont :r))
    (inline)
    (define (pure x)
      (lisp (-> Cont :r :a) (x)
        (cont-pure% x)))
    (inline)
    (define (liftA2 fa->b->c cont-a cont-b)
      (lisp (-> Cont :r :a) (fa->b->c cont-a cont-b)
        (cont-lifta2% fa->b->c cont-a cont-b))))

  (define-instance (Monad (Cont :r))
    (inline)
    (define (>>= cont k)
      (flatmap-cont cont k)))
  )
