(cl:in-package :cl-user)
(defpackage :coalton-cont/test
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-cont))
(in-package :coalton-cont/test)

(cl:declaim (cl:optimize (cl:speed 1) (cl:debug 3) (cl:safety 3)))
;; (cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))

(named-readtables:in-readtable coalton:coalton)

(coalton
 (run-cont
  (do
   (pure 10)
   (a <- (pure 100))
   (b <- (pure 10))
   (pure (+ a b)))))
