;;;; sass128-state.lisp - Unified 128-bit NVSASS lane/warp state and scheduling control bits (sm75..sm121f).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Replaces duplicate sm86-state.lisp and sm89-state.lisp definitions across
;;;; all 128-bit NVSASS models (sm75..sm121f; SM53 remains untouched 64-bit).
;;;; Each lane holds R0-R254/RZ, PR (P0-P6 + PT=1 at bit 7), local memory, AIN,
;;;; AOUT, SV, and pc/npc/exc. Each warp shares UR0-UR62/URZ, UP0-UP6/UPT,
;;;; constant buffers (*<ISA>-CB*), shared memory, ISBE staging, and collective
;;;; pre-step snapshots.

(in-package :isa.nvsass)

(defconstant +warp+ 32)
(defconstant +cb-words+ 16384)          ; 64 KiB a bank, 32 banks (5-bit bank field)
(defconstant +shared-words+ 25600)      ; 100 KiB
(defconstant +local-words+ 4096)        ; 16 KiB a lane
(defconstant +attr-words+ 256)          ; attribute space: addresses 0x000-0x3FC
(defconstant +isbe-words+ 4096)         ; 16 KiB per ISBE half (input and output staging buffers)

(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-refused+ 2)

;;; Predicate n of PR or UPR: bit n; PT and UPT (7) are bit 7, always 1.
(defmacro pred-of (file n)
  (cond ((eql n 7) 1)
        ((integerp n) `(reg-field ,file p ,n))
        (t (let ((g (gensym "N"))) `(let ((,g ,n)) (if (= ,g 7) 1 (reg-field ,file p ,g)))))))

(defmacro set-pred-of (file n v)
  (cond ((eql n 7) nil)
        ((integerp n) `(set-reg-field ,file (p ,n) ,v))
        (t `(unless (= ,n 7) (set-reg-field ,file (p ,n) ,v)))))

(defmacro pred (n) `(pred-of pr ,n))
(defmacro set-pred (n v) `(set-pred-of pr ,n ,v))
(defmacro upred (n) `(pred-of upr ,n))
(defmacro set-upred (n v) `(set-pred-of upr ,n ,v))

;;; Scheduling control-code bitfields in bits 105..125 ([DOCUMENTSASS]).
(defun sass128-ctrl-stall (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 105 4))

(defun sass128-ctrl-yield (word)
  (declare (type (unsigned-byte 128) word))
  (bit-at word 109))

(defun sass128-ctrl-wr-bar (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 110 3))

(defun sass128-ctrl-rd-bar (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 113 3))

(defun sass128-ctrl-wait-mask (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 116 6))

(defun sass128-ctrl-reuse (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 122 4))

(defun sass128-ctrl-pack (stall yield wr-bar rd-bar wait-mask reuse)
  (declare (type (unsigned-byte 4) stall reuse)
           (type (unsigned-byte 1) yield)
           (type (unsigned-byte 3) wr-bar rd-bar)
           (type (unsigned-byte 6) wait-mask))
  (logior (ash stall 105)
          (ash yield 109)
          (ash wr-bar 110)
          (ash rd-bar 113)
          (ash wait-mask 116)
          (ash reuse 122)))

;;; Compatibility aliases preserved for existing SM89 callers/tests.
(defun sm89-ctrl-stall (word)
  (declare (type (unsigned-byte 128) word))
  (sass128-ctrl-stall word))

(defun sm89-ctrl-yield (word)
  (declare (type (unsigned-byte 128) word))
  (sass128-ctrl-yield word))

(defun sm89-ctrl-wr-bar (word)
  (declare (type (unsigned-byte 128) word))
  (sass128-ctrl-wr-bar word))

(defun sm89-ctrl-rd-bar (word)
  (declare (type (unsigned-byte 128) word))
  (sass128-ctrl-rd-bar word))

(defun sm89-ctrl-wait-mask (word)
  (declare (type (unsigned-byte 128) word))
  (sass128-ctrl-wait-mask word))

(defun sm89-ctrl-reuse (word)
  (declare (type (unsigned-byte 128) word))
  (sass128-ctrl-reuse word))

(defun sm89-ctrl-pack (stall yield wr-bar rd-bar wait-mask reuse)
  (declare (type (unsigned-byte 4) stall reuse)
           (type (unsigned-byte 1) yield)
           (type (unsigned-byte 3) wr-bar rd-bar)
           (type (unsigned-byte 6) wait-mask))
  (sass128-ctrl-pack stall yield wr-bar rd-bar wait-mask reuse))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %sass128-sym (&rest parts)
    "Intern uppercase symbol formed by concatenating PARTS into :ISA.NVSASS."
    (intern (apply #'concatenate 'string
                   (mapcar (lambda (p) (string-upcase (if (symbolp p) (symbol-name p) p))) parts))
            :isa.nvsass))
  (defun nvsass-sem-isa (&optional (model (nvsass-model)))
    "The instruction set whose names and bodies MODEL runs: Blackwell GeForce (SM120, SM121) runs SM89's, at its
own places (retarget.lisp); another model, its own."
    (let ((name (symbol-name model)))
      (if (and (>= (length name) 4) (or (string= "SM12" name :end2 4)))
          (intern "SM89" :isa.nvsass)
          model)))

  (defun %sass128-gvar (isa suffix)
    "Intern *<ISA><SUFFIX>* special variable symbol into :ISA.NVSASS."
    (%sass128-sym "*" isa suffix "*")))

(defmacro define-sass128-state (isa &key doc)
  "Define 128-bit lane/warp structs, shared globals, register files, and memory for ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (conc (%sass128-sym isa-sym "-"))
         (make-lane (%sass128-sym "MAKE-" isa-sym))
         (warp-name (%sass128-sym isa-sym "-WARP"))
         (warp-conc (%sass128-sym isa-sym "-WARP-"))
         (r-slot (%sass128-sym isa-sym "-R"))
         (pr-slot (%sass128-sym isa-sym "-PR"))
         (local-slot (%sass128-sym isa-sym "-LOCAL"))
         (pc-slot (%sass128-sym isa-sym "-PC"))
         (npc-slot (%sass128-sym isa-sym "-NPC"))
         (done-slot (%sass128-sym isa-sym "-DONE"))
         (killed-slot (%sass128-sym isa-sym "-KILLED"))
         (exc-slot (%sass128-sym isa-sym "-EXC"))
         (lane-slot (%sass128-sym isa-sym "-LANE"))
         (ain-slot (%sass128-sym isa-sym "-AIN"))
         (aout-slot (%sass128-sym isa-sym "-AOUT"))
         (sv-slot (%sass128-sym isa-sym "-SV"))
         (ur-slot (%sass128-sym isa-sym "-UR"))
         (up-slot (%sass128-sym isa-sym "-UP"))
         (ur (%sass128-gvar isa-sym "-UR"))
         (up (%sass128-gvar isa-sym "-UP"))
         (cb (%sass128-gvar isa-sym "-CB"))
         (shared (%sass128-gvar isa-sym "-SHARED"))
         (isbe (%sass128-gvar isa-sym "-ISBE"))
         (wact (%sass128-gvar isa-sym "-WARP-ACTIVE"))
         (wp0 (%sass128-gvar isa-sym "-WARP-P0"))
         (wr0 (%sass128-gvar isa-sym "-WARP-R0"))
         (wr1 (%sass128-gvar isa-sym "-WARP-R1"))
         (wr2 (%sass128-gvar isa-sym "-WARP-R2"))
         (wr3 (%sass128-gvar isa-sym "-WARP-R3"))
         (wb0 (%sass128-gvar isa-sym "-WARP-B0"))
         (wb1 (%sass128-gvar isa-sym "-WARP-B1"))
         (doc-str (or doc (concatenate 'string "NVIDIA SASS 128-bit (" (symbol-name isa-sym) ") shaders"))))
    `(progn
       (defisa ,isa-sym :width 128 :endian :little :state ,isa-sym :doc ,doc-str)

       (defstruct (,isa-sym (:conc-name ,conc))
         (r (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
          :type (simple-array (unsigned-byte 32) (256)))
         (pr #x80 :type (unsigned-byte 8))
         (local (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
          :type (simple-array (unsigned-byte 32) (4096)))
         (lane 0 :type (unsigned-byte 5))
         (pc 0 :type (unsigned-byte 64))
         (npc 0 :type (unsigned-byte 64))
         (done 0 :type (unsigned-byte 1))
         (killed 0 :type (unsigned-byte 1))
         (exc 0 :type (unsigned-byte 8))
         (ain (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
          :type (simple-array (unsigned-byte 32) (256)))
         (aout (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
          :type (simple-array (unsigned-byte 32) (256)))
         (sv (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
          :type (simple-array (unsigned-byte 32) (256)))
         (gs-emits 0 :type (unsigned-byte 32))
         (gs-cuts 0 :type (unsigned-byte 32))
         (gs-stream 0 :type (unsigned-byte 32))
         (stub-active 0 :type (unsigned-byte 1)))

       (defstruct (,warp-name (:conc-name ,warp-conc))
         (lanes (let ((v (make-array 32)))
                  (dotimes (i 32 v) (setf (aref v i) (,make-lane :lane i))))
          :type (simple-array ,isa-sym (32)))
         (mask #xFFFFFFFF :type (unsigned-byte 32))
         (pc 0 :type (unsigned-byte 64))
         (exc 0 :type (unsigned-byte 8))
         (diverged 0 :type (unsigned-byte 1))
         (started 0 :type (unsigned-byte 1)))

       (declaim (type (simple-array (unsigned-byte 32) (64)) ,ur)
                (type (unsigned-byte 8) ,up)
                (type (simple-array (unsigned-byte 32) (524288)) ,cb)
                ,@(when (eq isa-sym 'sm89)
                    `((type (simple-array (unsigned-byte 32) (25600)) ,shared)))
                (type (simple-array (unsigned-byte 32) (8192)) ,isbe)
                (type (unsigned-byte 32) ,wact ,wp0)
                (type (simple-array (unsigned-byte 32) (32)) ,wr0 ,wr1 ,wr2 ,wr3 ,wb0 ,wb1))
       (defvar ,ur (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
       (defvar ,up #x80)
       (defvar ,cb (make-array (* 32 16384) :element-type '(unsigned-byte 32) :initial-element 0))
       ,@(if (eq isa-sym 'sm89)
             `((defvar ,shared (make-array 25600 :element-type '(unsigned-byte 32) :initial-element 0)))
             `((setq core:*shade-shared-words* +shared-words+)
               (core:define-shade-global-ea)))
       (defvar ,isbe (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
       (defvar ,wact 0)
       (defvar ,wp0 0)
       (defvar ,wr0 (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
       (defvar ,wr1 (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
       (defvar ,wr2 (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
       (defvar ,wr3 (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
       (defvar ,wb0 (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
       (defvar ,wb1 (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))

       (defmacro ,ur-slot (cpu) (declare (ignore cpu)) ',ur)
       (defmacro ,up-slot (cpu) (declare (ignore cpu)) ',up)

       (defregs ,isa-sym
         (gpr :count 256 :width 32 :zero 255 :role :gpr :slot ,r-slot)
         (pr :width 8 :slot ,pr-slot :fields ((p 0 1 :count 8)))
         (ugpr :count 64 :width 32 :zero 63 :slot ,ur-slot :uniform t)
         (upr :width 8 :slot ,up-slot :fields ((p 0 1 :count 8)) :uniform t)
         (done :width 1 :role :end :slot ,done-slot)
         (lane :width 5 :role :lane :slot ,lane-slot)
         ,@(unless (eq isa-sym 'sm89)
             `((killed :width 1 :role :discard :slot ,killed-slot)
               (ain :count 256 :width 32 :slot ,ain-slot)
               (aout :count 256 :width 32 :slot ,aout-slot)
               (sv :count 256 :width 32 :slot ,sv-slot))))

       (defexceptions ,isa-sym :place (,exc-slot cpu)
         :kinds ((:illegal +exc-illegal+) (:not-described +exc-refused+)))

       (defcontrol ,isa-sym :pc (,pc-slot cpu) :npc (,npc-slot cpu) :addr-width 64 :insn-bytes 16 :rel-base :next)
       (defmem ,isa-sym :order :le :addr-width 64)

       (defmacro cbuf (bank offset)
         `(aref ,',cb (+ (* ,bank +cb-words+) (wrap 14 (ash ,offset -2)))))

       (defmacro shared-word (i)
         `(aref ,',(if (eq isa-sym 'sm89) shared 'core:*shade-shared*) (mod ,i ,',(if (eq isa-sym 'sm89) '+shared-words+ 'core:*shade-shared-words*))))

       (defmacro local-word (i)
         `(aref (,',local-slot cpu) (wrap 12 ,i))))))

(defmacro define-sass128-state-for-model ()
  `(define-sass128-state ,(%sass128-sym (nvsass-sem-isa))))

(define-sass128-state-for-model)
