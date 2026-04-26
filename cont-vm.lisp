(cl:in-package :cl-user)
(defpackage :coalton-cont/vm
  (:use :cl)
  (:import-from #:coalton
   #:call-coalton-function)
  (:export
   #:cont-bytecode
   #:cont-pure%
   #:cont-delay%
   #:cont-map%
   #:cont-bind%
   #:cont-run!))
(in-package :coalton-cont/vm)

;; (cl:declaim (cl:optimize (cl:speed 3) (cl:debug 0) (cl:safety 0)))
(cl:declaim (cl:optimize (cl:speed 0) (cl:debug 3) (cl:safety 3)))

;; -------------------------------- ;;
;;        Bytecode Definition       ;;
;; -------------------------------- ;;

(deftype u32 () '(unsigned-byte 32))
(deftype u24 () '(unsigned-byte 24))
(deftype op8 () '(unsigned-byte 8))

(declaim (inline instruction% op% arg%))
(defun instruction% (op arg)
  (declare (type op8 op)
           (type u24 arg)
           (values u32))
  (logior (the u32 (ash (the u32 op) 24))
          (the u32 (logand (the u32 arg) #xFFFFFF))))

(defun op% (instruction)
  (declare (type u32 instruction)
           (values op8))
  (ldb (byte 8 24) instruction))

(defun arg% (instruction)
  (declare (type u32 instruction)
           (values u24))
  (logand instruction #xFFFFFF))

(defconstant +op-const+ 0)
(defconstant +op-thunk+ 1)
(defconstant +op-run+   2)
(defconstant +op-map+   3)
(defconstant +op-bind+  4)
(defconstant +op-halt+  5)

(defun instruction-to-string% (instruction)
  "Convert an instruction to a human readable format. Mostly used for debugging."
  (declare (type u32 instruction))
  (let* ((op-str (ecase (op% instruction)
                  (0 "op-const")
                  (1 "op-thunk")
                  (2 "op-run")
                  (3 "op-map")
                  (4 "op-bind")
                  (5 "op-halt")))
         (arg (arg% instruction))
         (arg-str (if (eql 0 arg)
                      ""
                      (format nil " (~a)" arg))))
    (concatenate 'string op-str arg-str)))

(defstruct cont-bytecode
  (instructions (error "instructions required") :type (simple-array u32 (*)))
  (consts (error "consts required") :type simple-vector))

(declaim (inline cont-bytecode-code cont-bytecode-consts))

;; -------------------------------- ;;
;;           IO Operations          ;;
;; -------------------------------- ;;

(defparameter *code-pure*
  (let ((v (make-array 2 :element-type 'u32)))
    (setf (aref v 0) (instruction% +op-const+ 0))
    (setf (aref v 1) (instruction% +op-halt+ 0))
    v))

(defparameter *code-delay*
  (let ((v (make-array 2 :element-type 'u32)))
    (setf (aref v 0) (instruction% +op-thunk+ 0))
    (setf (aref v 1) (instruction% +op-halt+ 0))
    v))
(type-of *code-delay*)
(defparameter *code-map*
  (let ((v (make-array 3 :element-type 'u32)))
    (setf (aref v 0) (instruction% +op-run+ 0))
    (setf (aref v 1) (instruction% +op-map+ 1))
    (setf (aref v 2) (instruction% +op-halt+ 0))
    v))

(defparameter *code-bind*
  (let ((v (make-array 2 :element-type 'u32)))
    (setf (aref v 0) (instruction% +op-run+ 0))
    (setf (aref v 1) (instruction% +op-bind+ 1))
    v))

(declaim (inline cont-pure% cont-delay% cont-map% cont-bind%))

(defun cont-pure% (x)
  (declare (values cont-bytecode))
  (make-cont-bytecode :instructions *code-pure*
                    :consts (vector x)))

(defun cont-delay% (thunk)
  (declare (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 thunk)
           (values cont-bytecode))
  (make-cont-bytecode :instructions *code-delay*
                    :consts (vector thunk)))

(defun cont-map% (f io)
  (declare (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 f)
           (type cont-bytecode io)
           (values cont-bytecode))
  (make-cont-bytecode :instructions *code-map*
                    :consts (vector io f)))

(defun cont-bind% (io k)
  (declare (type cont-bytecode io)
           (type (or function
                     coalton-impl/runtime/function-entry:function-entry)
                 k)
           (values cont-bytecode))
  (make-cont-bytecode :instructions *code-bind*
                    :consts (vector io k)))
        
;; -------------------------------- ;;
;;             IO Runner            ;;
;; -------------------------------- ;;

(declaim (inline ensure-stack-capacity%))

(defun ensure-stack-capacity% (instrss constss pcs top)
  "Grows stacks if needed. The runner keeps and reuses them across nested RUNs within
a single top-level run."
  (declare (type simple-vector instrss constss)
           (type (simple-array fixnum (*)) pcs)
           (type fixnum top)
           (values simple-vector simple-vector (simple-array fixnum (*))))
  (let ((old-length (length instrss)))
    (if (< top old-length)
        (values instrss constss pcs)
        (let* ((new-length (the fixnum (max 16 (* 2 old-length))))
               (new-instrss (make-array new-length))
               (new-constss (make-array new-length))
               (new-pcs    (make-array new-length :element-type 'fixnum)))
          (replace new-instrss instrss)
          (replace new-constss constss)
          (replace new-pcs pcs)
          (values new-instrss new-constss new-pcs)))))

(defun cont-run! (io)
  (declare (type cont-bytecode io))
  (let* ((instrs (cont-bytecode-instructions io))
         (consts (cont-bytecode-consts io))
         (stack-ptr 0)
         (register nil)
         ;; Continuation stacks for nested RUNs
         (instrs-stack (make-array 32))
         (consts-stack (make-array 32))
         (stack-ptr-stack (make-array 32 :element-type 'fixnum))
         (top 0))
    (declare (type fixnum stack-ptr top))
    (labels ((push-cont (next-stack-ptr next-instrs next-consts)
               (multiple-value-setq (instrs-stack consts-stack stack-ptr-stack)
                 (ensure-stack-capacity% instrs-stack consts-stack stack-ptr-stack
                                         top))
               (setf (svref instrs-stack top) next-instrs)
               (setf (svref consts-stack top) next-consts)
               (setf (aref stack-ptr-stack top) next-stack-ptr)
               (incf top))
             (pop-cont ()
               (decf top)
               (values (aref stack-ptr-stack top)
                       (svref instrs-stack top)
                       (svref consts-stack top))))
      (declare (inline push-cont pop-cont))
      (loop
        (let* ((inst (aref instrs stack-ptr))
               (op   (op% inst))
               (arg  (arg% inst)))
          (declare (type u32 inst)
                   (type op8 op)
                   (type u24 arg))
          (case op
            (#.+op-const+
             (setf register (svref consts arg))
             (incf stack-ptr))
            (#.+op-thunk+
             (setf register (call-coalton-function (the (or function
                                                            coalton-impl/runtime/function-entry:function-entry)
                                                        (svref consts arg))))
             (incf stack-ptr))
            (#.+op-run+
             ;; Enter nested IO, but resume after this instruction
             (let ((sub (the cont-bytecode (svref consts arg))))
               (push-cont (the fixnum (1+ stack-ptr)) instrs consts)
               (setf instrs (cont-bytecode-instructions sub)
                     consts (cont-bytecode-consts sub)
                     stack-ptr 0)))
            (#.+op-map+
             (setf register (call-coalton-function (the (or function
                                                            coalton-impl/runtime/function-entry:function-entry)
                                                        (svref consts arg))
                                                   register))
             (incf stack-ptr))
            (#.+op-bind+
             ;; Tail-enter the next IO produced by k(register)
             (let* ((k (the (or function
                                coalton-impl/runtime/function-entry:function-entry)
                            (svref consts arg)))
                     (next (the cont-bytecode (call-coalton-function k register))))
               (setf instrs (cont-bytecode-instructions next)
                     consts (cont-bytecode-consts next)
                     stack-ptr 0)))
            (#.+op-halt+
             (if (zerop top)
                 (return register)
                 (multiple-value-setq (stack-ptr instrs consts)
                   (pop-cont))))
            (t
             (error "Unknown opcode ~D" op))))))))
