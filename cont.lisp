(cl:in-package :cl-user)
(defpackage :coalton-cont
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-cont/vm)
  (:export
   #:Cont
   #:call-cc
   #:run-cont))
(in-package :coalton-cont)

(cl:declaim (cl:optimize (cl:speed 1) (cl:debug 3) (cl:safety 3)))
;; (cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (repr :native cont-bytecode)
  (define-type (Cont :a))

  (inline)
  (declare run-cont (Cont :a -> :a))
  (define (run-cont cont)
    (lisp (-> :a) (cont)
      (cont-run cont)))

  (define-instance (Functor Cont)
    (inline)
    (define (map f cont)
      (lisp (-> Cont :b) (f cont)
        (cont-map% f cont))))

  (inline)
  (declare flatmap-cont (Cont :a * (:a -> Cont :b) -> Cont :b))
  (define (flatmap-cont cont k)
    (lisp (-> Cont :b) (cont k)
      (cont-bind% cont k)))

  ;; (inline)
  ;; (declare call-cc (((:a -> Cont :b) -> Cont :a) -> Cont :a))

  (define-instance (Applicative Cont)
    (inline)
    (define (pure x)
      (lisp (-> Cont :a) (x)
        (cont-pure% x)))
    (inline)
    (define (liftA2 fa->b->c cont-a cont-b)
      (lisp (-> Cont :a) (fa->b->c cont-a cont-b)
        (cont-lifta2% fa->b->c cont-a cont-b))))

  (define-instance (Monad Cont)
    (inline)
    (define (>>= cont k)
      (flatmap-cont cont k)))
  )
