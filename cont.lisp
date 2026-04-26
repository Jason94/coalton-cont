(cl:in-package :cl-user)
(defpackage :coalton-cont
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-cont/vm)
  (:export
   #:Cont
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
      (cont-run! cont)))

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

  (define-instance (Applicative Cont)
    (inline)
    (define (pure x)
      (lisp (-> Cont :a) (x)
        (cont-pure% x)))
    ;; TODO: This could be optimized by adding an opcode for liftA2/<*>
    (inline)
    (define (liftA2 fa->b->c cont-a cont-b)
      (flatmap-cont
       cont-a
       (fn (a)
         (flatmap-cont
          cont-b
          (fn (b)
            (let value = (fa->b->c a b))
            (lisp (-> Cont :b) (value)
              (cont-pure% value))))))))

  (define-instance (Monad Cont)
    (inline)
    (define (>>= cont k)
      (flatmap-cont cont k)))
  )
