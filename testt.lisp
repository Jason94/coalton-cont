(cl:in-package :cl-user)
(defpackage :coalton-cont/testT
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-contT
   #:io/simple-io
   #:io/term))
(in-package :coalton-cont/testT)

(cl:declaim (cl:optimize (cl:speed 1) (cl:debug 3) (cl:safety 3)))
;; (cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(named-readtables:in-readtable coalton:coalton)

(coalton
 (run-io!
  (eval-contT
   (do
    (pure 10)
    (a <- (pure 100))
     (b <- (pure 10))
     (lift (write-line a))
     (call-cc (fn (k)
                (pure -100)))
     ;; (k 1000)))
     (pure (+ a b))))))
