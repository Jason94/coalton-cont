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
  (define (run-cont io)
    (lisp :a (io)
      (cont-run! io)))

  (define-instance (Functor IO)
    (inline)
    (define (map f io)
      (lisp (IO :b) (f io)
        (cont-map% f io))))

  (inline)
  (declare flatmap-io (IO :a -> (:a -> IO :b) -> IO :b))
  (define (flatmap-io io k)
    (lisp (IO :b) (io k)
      (cont-bind% io k)))

  (define-instance (Applicative IO)
    (inline)
    (define (pure x)
      (lisp (IO :a) (x)
        (cont-pure% x)))
    ;; TODO: This could be optimized by adding an opcode for liftA2/<*>
    (inline)
    (define (liftA2 fa->b->c cont-a cont-b)
      (flatmap-io
       cont-a
       (fn (a)
         (flatmap-io
          cont-b
          (fn (b)
            (let value = (fa->b->c a b))
            (lisp (IO :b) (value)
              (cont-pure% value))))))))

  (define-instance (Monad IO)
    (inline)
    (define (>>= io k)
      (flatmap-io io k)))
  )
