(cl:in-package :cl-user)
(defpackage :coalton-cont/vm
  (:use :cl)
  (:import-from #:coalton
   #:coalton
   #:lisp
   #:fn
   #:call-coalton-function)
  (:export
   #:instruction
   #:cont-pure%
   #:cont-map%
   #:cont-lifta2%
   #:cont-bind%
   #:cont-callcc%
   #:cont-lift%
   #:cont-run
   ))
(in-package :coalton-cont/vm)

;; (cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))
(cl:declaim (cl:optimize (cl:speed 0) (cl:debug 3) (cl:safety 3)))

(deftype u32 () '(unsigned-byte 32))
(deftype u24 () '(unsigned-byte 24))
(deftype op8 () '(unsigned-byte 8))

;; -------------------------------- ;;
;;      Instruction Definition      ;;
;; -------------------------------- ;;

(defconstant +op-pure+        0)
(defconstant +op-map+         1)
(defconstant +op-lifta2+      2)
(defconstant +op-bind+        3)
(defconstant +op-callcc+      4)
(defconstant +op-invoke-cont+ 5)
(defconstant +op-lift+        6)
(defconstant +op-halt+        7)

(defstruct instruction
  (operation (error "operation required") :type u32)
  const1
  const2
  const3)

(declaim (inline instruction-operation instruction-const))

;; -------------------------------- ;;
;;         Cont Instructions        ;;
;; -------------------------------- ;;

(defstruct continuation
  (frame-codes (error "frame-codes required") :type (simple-array u32 (*)))
  (frame-args1 (error "frame-args1 required") :type simple-vector)
  (frame-args2 (error "frame-args2 required") :type simple-vector)
  (frame-ptr 0 :type fixnum))

(defun cont-pure% (x)
  (declare (values instruction))
  (make-instruction :operation +op-pure+
                    :const1 x))

(defun cont-map% (thunk cont)
  (declare (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 thunk)
           (type instruction cont)
           (values instruction))
  (make-instruction :operation +op-map+
                    :const1 thunk
                    :const2 cont))

(defun cont-lifta2% (thunk cont1 cont2)
  (declare (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 thunk)
           (type instruction cont1)
           (type instruction cont2)
           (values instruction))
  (make-instruction :operation +op-lifta2+
                    :const1 thunk
                    :const2 cont1
                    :const3 cont2))

(defun cont-bind% (cont thunk)
  (declare (type instruction cont)
           (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 thunk)
           (values instruction))
  (make-instruction :operation +op-bind+
                    :const1 cont
                    :const2 thunk))

(defun cont-callcc% (thunk)
  (declare (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 thunk)
           (values instruction))
  (make-instruction :operation +op-callcc+
                    :const1 thunk))

(defun cont-lift% (ma-bind->cont)
  (declare (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 ma-bind->cont)
           (values instruction))
  (make-instruction :operation +op-lift+
                    :const1 ma-bind->cont))
        
(declaim (inline cont-pure% cont-map% cont-lifta2% cont-bind% cont-callcc% cont-lift%))

;; -------------------------------- ;;
;;         Frame Definition         ;;
;; -------------------------------- ;;

(defconstant +frame-map+          0)
(defconstant +frame-lifta2-left+  1)
(defconstant +frame-lifta2-right+ 2)
(defconstant +frame-bind+         3)

;; -------------------------------- ;;
;;             IO Runner            ;;
;; -------------------------------- ;;

(declaim (inline ensure-stack-capacity%))

(defun ensure-stack-capacity% (frame-codes frame-args1 frame-args2 frame-ptr)
  "Grows frame stacks if needed. The runner keeps and reuses them across nested RUNs within
a single top-level run."
  (declare (type (simple-array u32) frame-codes)
           (type simple-array frame-args1 frame-args2)
           (type fixnum frame-ptr)
           (values (simple-array u32) simple-array simple-array))
  (let ((old-length (length frame-codes)))
    (if (< frame-ptr old-length)
        (values frame-codes frame-args1 frame-args2)
        (let* ((new-length (the fixnum (* 2 old-length)))
               (new-frame-codes (make-array new-length :element-type 'u32))
               (new-frame-args1  (make-array new-length))
               (new-frame-args2  (make-array new-length)))
          (replace new-frame-codes frame-codes)
          (replace new-frame-args1 frame-args1)
          (replace new-frame-args2 frame-args2)
          (values new-frame-codes new-frame-args1 new-frame-args2)))))

(defun cont-run (;; Instruction register
                 instruction
                 &key
                 ;; Deferred frames stack
                 (frame-codes (make-array 8 :element-type 'u32))
                 (frame-args1 (make-array 8))
                 (frame-args2 (make-array 8))
                 (frame-ptr 0)
                 ;; Result register
                 (result nil)
                 ;; Final continuation
                 (final-cont nil))
  (declare (type instruction instruction)
           (type fixnum frame-ptr)
           (type (or null
                     function
                     coalton-impl/runtime/function-entry:function-entry)
                 final-cont))
  (labels ((push-frame (next-frame-code next-frame-arg1 next-frame-arg2)
             (multiple-value-setq (frame-codes frame-args1 frame-args2)
               (ensure-stack-capacity% frame-codes frame-args1 frame-args2
                                       frame-ptr))
             (setf (aref frame-codes frame-ptr) next-frame-code)
             (setf (svref frame-args1 frame-ptr) next-frame-arg1)
             (setf (svref frame-args2 frame-ptr) next-frame-arg2)
             (incf frame-ptr))
           (pop-frame ()
             (decf frame-ptr)
             (values (aref frame-codes frame-ptr)
                     (svref frame-args1 frame-ptr)
                     (svref frame-args2 frame-ptr)))
           (capture-continuation ()
             (let* ((size (max 8 frame-ptr))
                    (new-frame-codes (make-array size :element-type 'u32))
                    (new-frame-args1 (make-array size))
                    (new-frame-args2 (make-array size)))
               (replace new-frame-codes frame-codes :end2 frame-ptr)
               (replace new-frame-args1 frame-args1 :end2 frame-ptr)
               (replace new-frame-args2 frame-args2 :end2 frame-ptr)
               (make-continuation
                :frame-codes new-frame-codes
                :frame-args1 new-frame-args1
                :frame-args2 new-frame-args2
                :frame-ptr frame-ptr)))
           (restore-continuation (k)
             (declare (type continuation k))
             ;; Copy on restore so the captured continuation is multi-shot.
             ;; Calling the same continuation twice does not mutate the saved copy.
             (let* ((saved-ptr (continuation-frame-ptr k))
                    (size (max 8 saved-ptr))
                    (new-frame-codes (make-array size :element-type 'u32))
                    (new-frame-args1 (make-array size))
                    (new-frame-args2 (make-array size)))
               (replace new-frame-codes
                        (continuation-frame-codes k)
                        :end2 saved-ptr)
               (replace new-frame-args1
                        (continuation-frame-args1 k)
                        :end2 saved-ptr)
               (replace new-frame-args2
                        (continuation-frame-args2 k)
                        :end2 saved-ptr)
               (setf frame-codes new-frame-codes
                     frame-args1 new-frame-args1
                     frame-args2 new-frame-args2
                     frame-ptr saved-ptr)))
           (continue-with-result ()
             (loop
               (when (zerop frame-ptr)
                 (return-from cont-run
                   (if final-cont
                       (call-coalton-function final-cont result)
                       result)))

               (multiple-value-bind (frame-code frame-arg1 frame-arg2)
                   (pop-frame)
                 (ecase frame-code
                   (#.+frame-map+
                    ;; arg1 = f
                    (setf result
                          (call-coalton-function frame-arg1 result)))
                   (#.+frame-lifta2-left+
                    ;; arg1 = f
                    ;; arg2 = cont2
                    ;; result = a
                    ;; Run cont2, but remember f & a
                    (push-frame +frame-lifta2-right+
                                frame-arg1
                                result)
                    (setf instruction (the instruction frame-arg2))
                    (return))
                   (#.+frame-lifta2-right+
                    ;; arg1 = f
                    ;; arg2 = a
                    ;; result = b
                    (setf result
                          (call-coalton-function frame-arg1 frame-arg2 result)))
                   (#.+frame-bind+
                    ;; arg1 = f
                    ;; result = a
                    (setf instruction (the instruction
                                           (call-coalton-function frame-arg1 result)))
                    (return)))))))
    (declare (inline push-frame pop-frame continue-with-result))
    (loop
      (ecase (instruction-operation instruction)
        (#.+op-halt+
         (continue-with-result))
        (#.+op-pure+
         (setf result (instruction-const1 instruction))
         (continue-with-result))
        (#.+op-map+
         ;; map f cont:
         ;;   run cont, then apply f
         (push-frame +frame-map+
                     (instruction-const1 instruction)
                     nil)
         (setf instruction
               (the instruction
                    (instruction-const2 instruction))))
        (#.+op-lifta2+
         ;; lifta2 f cont1 cont2
         ;;   run cont1,
         ;;   then run cont2,
         ;;   then apply f to both results
         (push-frame +frame-lifta2-left+
                     (instruction-const1 instruction)
                     (instruction-const3 instruction))
         (setf instruction
               (the instruction
                    (instruction-const2 instruction))))
        (#.+op-bind+
         ;; bind cont f
         ;;   run cont
         ;;   then apply f to the result
         ;;   then run the result
         (push-frame +frame-bind+
                     (instruction-const2 instruction)
                     nil)
         (setf instruction (the instruction
                                (instruction-const1 instruction))))
        (#.+op-callcc+
         ;; call-cc f:
         ;;   capture current continuation as invoke-fn
         ;;   call f with invoke-fn
         ;;   run the computation returned by f
         (let* ((continuation (capture-continuation))
                (invoke-fn (coalton
                            (fn (value)
                              (lisp (-> :a) (value)
                                (make-instruction :operation +op-invoke-cont+
                                                  :const1 continuation
                                                  :const2 value))))))
           (setf instruction
                 (the instruction
                      (call-coalton-function
                       (instruction-const1 instruction)
                       invoke-fn)))))
        (#.+op-invoke-cont+
         ;; invoke-continuation cont val
         (restore-continuation
          (the continuation (instruction-const1 instruction)))
         (setf result (instruction-const2 instruction))
         (continue-with-result))
        (#.+op-lift+
         ;; lift ma
         ;;   ma is a coalton function (resume -> :m :r)
         ;;
         ;; The current VM run stops here. The base monad receives
         ;; the resume function. If/when it calls resume with an :a
         ;; value, that starts a new VM run with a copy of the current
         ;; stack state.
         (let ((resume-fn
                 (coalton
                  (fn (value)
                    (lisp (-> :mr) (value)
                      (cont-run (make-instruction :operation +op-halt+)
                                :frame-codes
                                (copy-seq frame-codes)
                                :frame-args1
                                (copy-seq frame-args1)
                                :frame-args2
                                (copy-seq frame-args2)
                                :frame-ptr
                                frame-ptr
                                :result
                                value
                                :final-cont
                                final-cont))))))
           (return-from cont-run
             (call-coalton-function
              (instruction-const1 instruction)
              resume-fn))))
        ))))
