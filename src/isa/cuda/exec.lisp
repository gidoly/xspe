;;;; exec.lisp - CUDA/PTX core:definsn registration, 32-bit normalised decoder and executor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bridges the 115 PTX instructions registered in grammar.lisp and defined via
;;;; DEFCUDA (int.lisp, flt.lisp, mem.lisp) onto core's DEFISA / DEFINSN /
;;;; DEFINE-DECODER / DEFINE-EXECUTOR machinery over a 32-bit normalised word:
;;;;
;;;;   op:8 rd:6 ra:6 rb:6 rc:6
;;;;
;;;; Opcodes 0..114 correspond to (CUDA-INST-LIST) in sorted name order;
;;;; opcodes 115..255 are illegal (-1 from CUDA-DECODE, refused by CUDA-EXECUTE).

(in-package :isa.cuda)

(defisa cuda :width 32 :endian :little :state cuda-state
  :doc "CUDA/PTX 9.5 virtual shader and compute ISA")

(defstruct (cuda-state (:conc-name cuda-))
  (r (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (p (make-array 64 :element-type '(unsigned-byte 1) :initial-element 0)
   :type (simple-array (unsigned-byte 1) (64)))
  (exc 0 :type (unsigned-byte 32)))

(defregs cuda
  (gpr :count 64 :width 64 :role :gpr :slot cuda-r)
  (pred :count 64 :width 1 :slot cuda-p))

(defun cuda-opcode (name)
  "Return the 8-bit opcode (0..N-1) of CUDA/PTX instruction NAME in CUDA-INST-LIST order."
  (let ((k (cuda-norm-name name)))
    (or (position k (cuda-inst-list) :key #'cudi-name :test #'string=)
        (error "unknown CUDA/PTX instruction ~S" name))))

(defun cuda-encode-word (op &optional (rd 0) (ra 0) (rb 0) (rc 0))
  "Pack a 32-bit normalised CUDA/PTX word: op:8 rd:6 ra:6 rb:6 rc:6."
  (declare (type (unsigned-byte 8) op)
           (type (unsigned-byte 6) rd ra rb rc))
  (logior (ash (logand op #xFF) 24)
          (ash (logand rd #x3F) 18)
          (ash (logand ra #x3F) 12)
          (ash (logand rb #x3F) 6)
          (logand rc #x3F)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cuda-definsn-types (inst)
    "Return (values rtype ops) for canonical 32-bit scalar instantiation of INST, or NIL for mem/sync."
    (let* ((name (cudi-name inst))
           (cls (cudi-class inst))
           (rclass (cudi-result-class inst))
           (sem (cudi-sem inst))
           (n (length (cuds-params sem))))
      (cond
        ((member cls '("Memory" "Atomic" "Sync") :test #'string=) nil)
        ((string= name "selp") (values 'i32 '(i32 i32 bool)))
        ((string= name "mov.b") (values 'i32 '(i32)))
        ((string= name "cvt.rn.f.f") (values 'f64 '(f32)))
        ((or (string= name "cvt.rn.f.u") (string= name "cvt.rn.f.s")) (values 'f32 '(i32)))
        ((or (string= name "cvt.rzi.u.f") (string= name "cvt.rzi.s.f")) (values 'i32 '(f32)))
        ((or (string= name "cvt.u") (string= name "cvt.s")) (values 'i32 '(i32)))
        (t
         (let ((ck (caar (cuds-clauses sem))))
           (ecase ck
             (:bool (values 'bool (make-list n :initial-element 'bool)))
             (:float (values (if (eq rclass :bool) 'bool 'f32)
                             (make-list n :initial-element 'f32)))
             (:int (values (if (eq rclass :bool) 'bool 'i32)
                           (make-list n :initial-element 'i32)))))))))

  (defun cuda-definsn-body (inst)
    "Build the DEFINSN semantics body for INST on CUDA-STATE."
    (let ((cls (cudi-class inst)))
      (cond
        ((string= cls "Sync") '(0))
        ((member cls '("Memory" "Atomic") :test #'string=)
         '((setf (cuda-exc cpu) 1) 0))
        (t
         (multiple-value-bind (rtype ops) (cuda-definsn-types inst)
           (let* ((lam (cuda-sem-lambda (cudi-name inst) rtype :ops ops))
                  (params (second lam))
                  (decls (third lam))
                  (expr (fourth lam))
                  (n (length params))
                  (srcs (if (= n 4) '(rd ra rb rc) (subseq '(ra rb rc) 0 n)))
                  (bindings
                    (loop for p in params
                          for s in srcs
                          for ty in ops
                          collect (if (eq ty 'bool)
                                      `(,p (aref (cuda-p cpu) ,s))
                                      `(,p (logand (aref (cuda-r cpu) ,s) #xFFFFFFFF)))))
                  (store (if (eq rtype 'bool)
                             `(setf (aref (cuda-p cpu) rd) (logand ,expr 1))
                             `(setf (aref (cuda-r cpu) rd) ,expr))))
             `((let ,bindings
                 ,decls
                 ,store)
               0))))))))

(defmacro define-cuda-definsns ()
  `(progn
     ,@(loop for inst in (cuda-inst-list)
             for op from 0
             for sym = (intern (string-upcase (cudi-name inst)) :isa.cuda)
             for enc = (format nil "~8,'0B rd:6 ra:6 rb:6 rc:6" op)
             for doc = (or (and (cudi-sem inst) (cuds-doc (cudi-sem inst))) (cudi-name inst))
             collect `(definsn cuda ,sym ,enc
                        (:asm ,(cudi-ptx-fmt inst) rd ra rb rc)
                        (:doc ,doc)
                        ,@(cuda-definsn-body inst)))))

(define-cuda-definsns)

(defun cuda-illegal (cpu insn)
  (declare (type cuda-state cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (setf (cuda-exc cpu) 1)
  0)

(define-decoder cuda-decode cuda)
(define-executor cuda-execute cuda :illegal cuda-illegal)
