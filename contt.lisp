(cl:in-package :cl-user)
(defpackage :coalton-contT
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton/types
   #:coalton-cont/vm)
  (:export
   #:Cont
   #:call-cc
   #:run-contT
   #:eval-contT))
(in-package :coalton-contT)

(cl:declaim (cl:optimize (cl:speed 1) (cl:debug 3) (cl:safety 3)))
;; (cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (repr :native instruction)
  (define-type (ContT-Rep :r :mr :a))

  (repr :transparent)
  (define-type (ContT :r :m :a)
    (ContT% (ContT-Rep :r (:m :r) :a)))

  (inline)
  (declare run-contT (ContT :r :m :a * (:a -> :m :r) -> :m :r))
  (define (run-contT cont final-cont)
    (lisp (-> :a) (cont final-cont)
      (cont-run cont :final-cont final-cont)))

  (inline)
  (declare eval-contT (Applicative :m => ContT :a :m :a -> :m :a))
  (define (eval-contT cont)
    (let result-proxy = Proxy)
    (let f = (fn (val)
               (as-proxy-of
                (pure val)
                result-proxy)))
    (as-proxy-of
     (lisp (-> :m :a) (cont f)
       (cont-run cont :final-cont f))
     result-proxy))

  (define-instance (Functor (ContT :r :m))
    (inline)
    (define (map f cont)
      (lisp (-> ContT :r :m :b) (f cont)
        (cont-map% f cont))))

  (inline)
  (declare flatmap-contT (ContT :r :m :a * (:a -> ContT :r :m :b) -> ContT :r :m :b))
  (define (flatmap-contT cont k)
    (lisp (-> ContT :r :m :b) (cont k)
      (cont-bind% cont k)))

  (inline)
  (declare call-cc (((:a -> ContT :r :m :b) -> ContT :r :m :a) -> ContT :r :m :a))
  (define (call-cc thunk)
    (lisp (-> ContT :r :m :a) (thunk)
      (cont-callcc% thunk)))

  (define-instance (Applicative (ContT :r :m))
    (inline)
    (define (pure x)
      (lisp (-> ContT :r :m :a) (x)
        (cont-pure% x)))
    (inline)
    (define (liftA2 fa->b->c cont-a cont-b)
      (lisp (-> ContT :r :m :a) (fa->b->c cont-a cont-b)
        (cont-lifta2% fa->b->c cont-a cont-b))))

  (define-instance (Monad (ContT :r :m))
    (inline)
    (define (>>= cont k)
      (flatmap-contT cont k)))

  (inline)
  (declare lift-contT (Monad :m => :m :a -> ContT :r :m :a))
  (define (lift-contT ma)
    (let f = (fn (resume-fn)
               (>>= ma resume-fn)))
    (lisp (-> ContT :r :m :a) (f)
      (cont-lift% f)))

  (define-instance (MonadTransformer (ContT :r))
    (inline)
    (define (lift ma)
      (lift-contT ma)))
  )
