;;;; vec.lisp - 128-bit values in recompiled code: XMM registers and the block's constant pool.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Run-time code (the static subset), beside emit.lisp: what the emitters
;;;; gen.lisp makes call for a plan's 128-bit operands (isel's kind :v128).
;;;;
;;;;   - A 128-bit guest register lives in the state; a form reads it into an
;;;;     XMM temporary (rec-vec-in: MOVDQU from the state) and a write stores
;;;;     the result there (rec-vec-out). The temporaries are the register
;;;;     map's :vec-scratch, dead at the end of each guest instruction, as
;;;;     the general scratch registers are; a register the block names twice
;;;;     or more is kept in a vector alias (the map's :vec-alias: the SPU's
;;;;     xmm16..xmm31 on a host with AVX-512VL, which only an EVEX form names:
;;;;     rec-vlow, rec-vlow-want).
;;;;   - A static 128-bit value (an immediate splatted over the lanes) is
;;;;     data of the block: rec-vconst-in loads it rip-relative from a pool
;;;;     that rec-pool-flush writes after the block's last instruction, where
;;;;     it also sets each load's displacement. A value used twice is there
;;;;     once.

(in-package :rec)

(defmacro define-vec-tables ()
  ;; a host with no XMM register in its map (IA-32) or no extra vector aliases (SSE/AVX2) has no entry;
  ;; its table still has one slot, 255 (no register), never read: C has no array of no elements
  (let* ((scratch (mapcar #'host-reg-number (regmap-opt :vec-scratch)))
         (slots (or scratch '(255)))
         (aliases (remove-duplicates
                   (loop for m in *rec-regmaps*
                         append (mapcar #'host-reg-number (cdr (assoc :vec-alias (cdr m)))))
                   :from-end t))
         (aliases (remove-if (lambda (r) (member r scratch)) aliases))
         (alias-slots (or aliases '(255))))
    `(progn
       (defconstant +rec-nvscratch+ ,(length scratch))
       (defconstant +rec-nvalias-extra+ ,(length aliases))
       (declaim (type (simple-array u8 (,(length slots))) *rec-vscratch*)
                (type (simple-array u8 (,(length alias-slots))) *rec-valias-extra*))
       (defparameter *rec-vscratch*
         (make-array ,(length slots) :element-type '(unsigned-byte 8) :initial-contents ',slots)
         "the XMM temporaries, in the order they are taken")
       (defparameter *rec-valias-extra*
         (make-array ,(length alias-slots) :element-type '(unsigned-byte 8) :initial-contents ',alias-slots)
         "extra XMM registers reserved for block-hot vector aliases (EVEX xmm16..xmm31)"))))

(define-vec-tables)

(defmacro rec-vform (name)
  "the index of the x86-64 vector form NAME; on IA-32 0: its map has no XMM
   register, so no vector alias or temporary exists and no plan holds a
   128-bit value (src/isel/spui386.lisp), and the code that would write the
   form never runs"
  (if (rec-i386-p)
      (progn name 0)
      `(x86-form-index ',name)))

(defparameter *rec-vmove-forms*
  ;; unmasked, VMOVDQU64 loads the same 128 bits as VMOVDQU32, whose load form
  ;; the generated AVX-512 table lacks
  '((:evex (:load . vmovdqu64.xmm.xmm/m128) (:store . vmovdqu32.xmm/m128.xmm) (:mov . vmovdqa32.xmm.xmm/m128))
    (:vex (:load . vmovdqu.xmm.xmm/m128) (:store . vmovdqu.xmm/m128.xmm) (:mov . vmovdqa.xmm.xmm/m128))
    (:sse (:load . movdqu.xmm.xmm/m128) (:store . movdqu.xmm/m128.xmm) (:mov . movdqa.xmm.xmm/m128)))
  "the x86-64 128-bit move forms, best first: EVEX (reaches xmm16..xmm31),
   VEX, legacy SSE; a build takes the first tier whose forms its CPU runs")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-vmove-form-name (kind)
    "the name of the x86-64 128-bit move form for KIND (:load, :store, or :mov) on the build's host: of the
     first tier of *REC-VMOVE-FORMS* whose forms the build loaded (a build without avx512vl.lisp has no EVEX
     moves) and its CPU runs, each form's own :cpuid features (X86-FORM-HOST-P)"
    (let* ((tier (find-if (lambda (row)
                            (every (lambda (k) (let ((f (isa.x86::x86-form-named (cdr k))))
                                                 (and f (isa.x86::x86-form-host-p f))))
                                   (cdr row)))
                          *rec-vmove-forms*))
           (name (cdr (assoc kind (cdr tier)))))
      (unless tier (error "rec-vmove-form: the build CPU runs none of *REC-VMOVE-FORMS*' tiers"))
      (unless name (error "rec-vmove-form: ~S is not :load, :store or :mov" kind))
      name)))

(defmacro rec-vmove-form (kind)
  "the index of the x86-64 128-bit move form for KIND (:load, :store, or :mov)
   on the build's host (*REC-VMOVE-FORMS*, REC-VMOVE-FORM-NAME; 0 on IA-32)"
  (if (rec-i386-p)
      (progn kind 0)
      `(x86-form-index ',(rec-vmove-form-name kind))))

;; an instruction's share of the pool: a block of +rec-max-insns+ never fills it
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +rec-pool-insn+ 32 "the static 128-bit values one guest instruction's plans may read (gen.lisp's variant-fits-p)")
  (defconstant +rec-pool-insn-loads+ 256 "the reads of them one guest instruction's code may hold")
  (defconstant +rec-pool-max+ 512 "the pool's values (it keeps a value once): a block ends before an instruction that might pass it")
  (defconstant +rec-pool-loads+ 16384 "the reads of them in a block: +rec-pool-insn-loads+ for each of its 64 instructions"))

(declaim (type u32 *rec-vfree* *rec-npool* *rec-nfix* *rec-insn-index*
               *rec-valias-slots* *rec-valias-mask* *rec-vdirty*
               *rec-vpark-mask* *rec-vpark-dirty*)
         (type u8 *rec-vtemps-max* *rec-valias-n* *rec-kfree* *rec-kpinned*)
         (type (simple-array u8 (128)) *rec-vuses* *rec-vfirst* *rec-valias* *rec-valias-slot* *rec-vpark*)
         (type (simple-array u8 (32)) *rec-valias-gpr* *rec-valias-xmm* *rec-vpark-gpr*)
         (type (simple-array u64 (1024)) *rec-pool*)
         (type (simple-array u32 (32768)) *rec-pool-fix*))
(defparameter *rec-vfree* 0 "a bit per XMM temporary (by its index in *rec-vscratch*) that is free")
(defparameter *rec-kfree* #xFE "bitmask of opmask registers k1..k7 that are free (k0 reserved for unmasked)")
(defparameter *rec-kpinned* 0 "bitmask of opmask registers k1..k7 pinned by shared values")
(defparameter *rec-vtemps-max* 0 "the most XMM scratch registers an instruction of the block may take")
(defparameter *rec-vuses* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
  "guest 128-bit GPR -> uses by the block's native instructions")
(defparameter *rec-vfirst* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
  "guest 128-bit GPR -> first native access in pass 1: 0 unseen, 1 read first, 2 unconditionally written first")
(defparameter *rec-valias* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 255)
  "guest 128-bit GPR -> its host XMM alias in this block, or 255")
(defparameter *rec-valias-slot* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
  "guest 128-bit GPR -> its slot index in *rec-valias-gpr* / *rec-vdirty*")
(defparameter *rec-valias-gpr* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
  "active vector alias slot -> guest 128-bit GPR")
(defparameter *rec-valias-xmm* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
  "active vector alias slot -> host XMM register")
(defparameter *rec-valias-n* 0 "active vector aliases in this block")
(defparameter *rec-valias-slots* 0 "bitmask of *rec-vscratch* indices reserved for vector aliases")
(defparameter *rec-valias-mask* 0 "bitmask of host XMM register numbers reserved for vector aliases")
(defparameter *rec-vdirty* 0 "bitmask of active vector alias slots written since last flush")
(defparameter *rec-vpark* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 255)
  "guest 128-bit GPR -> host ymm unit K (parked in ymmhK), or 255")
(defparameter *rec-vpark-gpr* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
  "host ymmhK -> parked guest 128-bit GPR")
(defparameter *rec-vpark-mask* 0 "bitmask of host ymm units K whose upper lane ymmhK holds a parked guest register")
(defparameter *rec-vpark-dirty* 0 "bitmask of host ymm units K whose parked upper lane was written since last flush")
(defparameter *rec-pool* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0)
  "the block's 128-bit constants: low half, high half")
(defparameter *rec-npool* 0)
(defparameter *rec-pool-fix* (make-array 32768 :element-type '(unsigned-byte 32) :initial-element 0)
  "each load of one: where its displacement is in the block, and which constant")
(defparameter *rec-nfix* 0)
(defparameter *rec-insn-index* 0 "which instruction of its block is being translated (the translator sets it)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-x86-lane-form-spec (kind)
    "compile-time proved (form-name . imm) for 256-bit lane KIND (:extract-hi, :insert-hi, :preserve-lo, :mov256, :pool256),
     from isel:lane-price / lane-preserve-price when loaded, else host-available x86 forms; nil when unavailable"
    (when (not (rec-i386-p))
      (let* ((isel-pkg (find-package :isel))
             (host-fn (and isel-pkg (find-symbol "ISEL-HOST" isel-pkg)))
             (entry-fn (and isel-pkg (find-symbol "HOST-ENTRY" isel-pkg)))
             (lp-fn (and isel-pkg (find-symbol "LANE-PRICE" isel-pkg)))
             (lpr-fn (and isel-pkg (find-symbol "LANE-PRESERVE-PRICE" isel-pkg)))
             (host (and host-fn (fboundp host-fn) (funcall host-fn :x86)))
             (has-lanes (and host entry-fn (fboundp entry-fn) (funcall entry-fn host :lane-forms nil))))
        (flet ((pick-first (names imm)
                 (dolist (n names)
                   (let ((f (isa.x86::x86-form-named n)))
                     (when (and f (isa.x86::x86-form-host-p f))
                       (return (cons n imm)))))))
          (case kind
            (:extract-hi
             (or (when (and has-lanes lp-fn (fboundp lp-fn))
                   (let ((g (funcall lp-fn host 256 128 128 0)))
                     (when g (cons (second g) (or (third g) 0)))))
                 (pick-first '(isa.x86::vextracti128.xmm/m128.ymm.imm8
                               isa.x86::vextractf128.xmm/m128.ymm.imm8
                               isa.x86::vextracti32x4.xmm/m128.ymm.imm8)
                             1)))
            (:insert-hi
             (or (when (and has-lanes lp-fn (fboundp lp-fn))
                   (let ((p (nth-value 1 (funcall lp-fn host 256 128 128 0))))
                     (when p (cons (second p) (or (third p) 0)))))
                 (pick-first '(isa.x86::vinserti128.ymm.ymm.xmm/m128.imm8
                               isa.x86::vinsertf128.ymm.ymm.xmm/m128.imm8
                               isa.x86::vinserti32x4.ymm.ymm.xmm/m128.imm8)
                             1)))
            (:preserve-lo
             (or (when (and has-lanes lpr-fn (fboundp lpr-fn))
                   (let ((p (funcall lpr-fn host 256 128 0)))
                     (when p (cons (second p) (or (third p) 0)))))
                 (or (pick-first '(isa.x86::vpblendd.ymm.ymm.ymm/m256.imm8
                                   isa.x86::vblendps.ymm.ymm.ymm/m256.imm8
                                   isa.x86::vblendpd.ymm.ymm.ymm/m256.imm8)
                                 15)
                     (pick-first '(isa.x86::vinserti128.ymm.ymm.xmm/m128.imm8
                                   isa.x86::vinsertf128.ymm.ymm.xmm/m128.imm8
                                   isa.x86::vinserti32x4.ymm.ymm.xmm/m128.imm8)
                                 0))))
            (:mov256
             (pick-first '(isa.x86::vmovdqa.ymm.ymm/m256 isa.x86::vmovdqu.ymm.ymm/m256) 0))
            (:pool256
             (pick-first '(isa.x86::vmovdqu.ymm.ymm/m256) 0))))))))

(defmacro rec-vextract-hi (dst ymm)
  "extract bits 128..255 of YMM into XMM register DST using HOST's proved lane :get form"
  (let ((spec (rec-x86-lane-form-spec :extract-hi)))
    (if spec
        `(rec-x86 (x86-form-index ',(car spec)) ,ymm ,dst 0 ,(cdr spec))
        `(progn ,dst ,ymm nil))))

(defmacro rec-vinsert-hi (ymm src)
  "insert 128-bit XMM register SRC into bits 128..255 of YMM using HOST's proved lane :put form"
  (let ((spec (rec-x86-lane-form-spec :insert-hi)))
    (if spec
        `(rec-x86 (x86-form-index ',(car spec)) ,ymm ,src ,ymm ,(cdr spec))
        `(progn ,ymm ,src nil))))

(defmacro rec-vlane0-preserve (ymm src)
  "write 128-bit XMM register SRC into lane 0 of YMM while preserving bits 128..255 using HOST's proved preserve form"
  (let ((spec (rec-x86-lane-form-spec :preserve-lo)))
    (if spec
        `(rec-x86 (x86-form-index ',(car spec)) ,ymm ,src ,ymm ,(cdr spec))
        `(progn ,ymm ,src nil))))

(defmacro rec-vmov256 (dst src)
  "move 256-bit YMM register SRC to DST"
  (let ((spec (rec-x86-lane-form-spec :mov256)))
    (if spec
        `(unless (= ,dst ,src)
           (rec-x86 (x86-form-index ',(car spec)) ,dst ,src 0 0))
        `(progn ,dst ,src nil))))

(defmacro rec-vpool256-load-form ()
  (let ((spec (rec-x86-lane-form-spec :pool256)))
    (if spec `(x86-form-index ',(car spec)) 0)))

(defun rec-vbegin-block ()
  "reset per-block 128-bit register use counts and XMM scratch peak"
  (setq *rec-vtemps-max* 0)
  (when (= *rec-gpr-bytes* 16)
    (dotimes (g (min *rec-vgprs* 128))
      (setf (aref *rec-vuses* g) 0
            (aref *rec-vfirst* g) 0)))
  nil)

(defun rec-vcount (g)
  "record a use of 128-bit guest GPR G during pass 1"
  (declare (type u8 g))
  (when (and (= *rec-counting* 1) (< g 128) (< (aref *rec-vuses* g) 255))
    (setf (aref *rec-vuses* g) (+ (aref *rec-vuses* g) 1)))
  nil)

(defun rec-vread (g)
  "record a read of 128-bit guest GPR G during pass 1"
  (declare (type u8 g))
  (when (and (= *rec-counting* 1) (< g 128) (= (aref *rec-vfirst* g) 0))
    (setf (aref *rec-vfirst* g) 1))
  nil)

(defun rec-vwrite (g)
  "record an unconditional full write of 128-bit guest GPR G during pass 1"
  (declare (type u8 g))
  (when (and (= *rec-counting* 1) (< g 128) (= (aref *rec-vfirst* g) 0))
    (setf (aref *rec-vfirst* g) 2))
  nil)

(defun rec-need-vtemps (n)
  "an instruction of the block may take N XMM scratch registers at once"
  (declare (type u8 n))
  (when (and (= *rec-counting* 1) (> n *rec-vtemps-max*)) (setq *rec-vtemps-max* (min n +rec-nvscratch+)))
  nil)

(defun rec-choose-vhot ()
  "assign EVEX alias registers and XMM scratch left free by this block's scratch peak to the hottest 128-bit guest GPRs"
  (dotimes (k *rec-valias-n*)
    (setf (aref *rec-valias* (aref *rec-valias-gpr* k)) +no-reg+))
  (dotimes (k 32)
    (when (logbitp k *rec-vpark-mask*)
      (setf (aref *rec-vpark* (aref *rec-vpark-gpr* k)) +no-reg+)))
  (setq *rec-valias-n* 0 *rec-valias-slots* 0 *rec-valias-mask* 0 *rec-vdirty* 0
        *rec-vpark-mask* 0 *rec-vpark-dirty* 0)
  (when (= *rec-gpr-bytes* 16)
    (let* ((savail (if (< *rec-vtemps-max* +rec-nvscratch+) (- +rec-nvscratch+ *rec-vtemps-max*) 0))
           (avail (min 32 (+ +rec-nvalias-extra+ savail)))
           (ng (min *rec-vgprs* 128)))
      (declare (type u8 savail avail ng))
      (dotimes (k avail)
        (let ((best ng) (most 1))
          (dotimes (g ng)
            (when (and (> (aref *rec-vuses* g) most) (= (aref *rec-valias* g) +no-reg+))
              (setq best g most (aref *rec-vuses* g))))
          (when (< best ng)
            ;; Prefer low XMM scratch left free by this block's scratch peak before EVEX-only
            ;; xmm16..xmm31 so VEX/SSE forms avoid rec-vlow bounces and shorter encodings apply.
            (let* ((extra (>= k savail))
                   (idx (if extra (- k savail) (- (- +rec-nvscratch+ 1) k)))
                   (xmm (if extra (aref *rec-valias-extra* idx) (aref *rec-vscratch* idx))))
              (declare (type u8 idx xmm))
              (setf (aref *rec-valias* best) xmm
                    (aref *rec-valias-slot* best) *rec-valias-n*
                    (aref *rec-valias-gpr* *rec-valias-n*) best
                    (aref *rec-valias-xmm* *rec-valias-n*) xmm)
              (unless extra
                (setq *rec-valias-slots* (logior *rec-valias-slots* (ash 1 idx))))
              (setq *rec-valias-mask* (logior *rec-valias-mask* (ash 1 xmm))
                    *rec-valias-n* (+ *rec-valias-n* 1))))))))
  nil)

(defun rec-vplace-reset ()
  "clear all vector alias and upper-lane park assignments for the current block"
  (dotimes (k *rec-valias-n*)
    (setf (aref *rec-valias* (aref *rec-valias-gpr* k)) +no-reg+))
  (dotimes (k 32)
    (when (logbitp k *rec-vpark-mask*)
      (setf (aref *rec-vpark* (aref *rec-vpark-gpr* k)) +no-reg+)))
  (setq *rec-valias-n* 0 *rec-valias-slots* 0 *rec-valias-mask* 0 *rec-vdirty* 0
        *rec-vpark-mask* 0 *rec-vpark-dirty* 0)
  nil)

(defun rec-vreserve-xmm (xmm)
  "reserve host XMM/YMM unit XMM so scratch temps do not clobber it"
  (declare (type u8 xmm))
  (setq *rec-valias-mask* (logior *rec-valias-mask* (ash 1 xmm)))
  (dotimes (i +rec-nvscratch+)
    (when (= (aref *rec-vscratch* i) xmm)
      (setq *rec-valias-slots* (logior *rec-valias-slots* (ash 1 i)))))
  nil)

(defun rec-vplace-vec (g xmm)
  "assign 128-bit guest GPR G to host XMM register XMM (:vec or :wide)"
  (declare (type u8 g xmm))
  (when (and (< g 128) (< *rec-valias-n* 32))
    (setf (aref *rec-valias* g) xmm
          (aref *rec-valias-slot* g) *rec-valias-n*
          (aref *rec-valias-gpr* *rec-valias-n*) g
          (aref *rec-valias-xmm* *rec-valias-n*) xmm)
    (setq *rec-valias-n* (+ *rec-valias-n* 1))
    (rec-vreserve-xmm xmm))
  nil)

(defun rec-vplace-park (g xmm)
  "assign 128-bit guest GPR G to upper lane ymmh<XMM> (:park)"
  (declare (type u8 g xmm))
  (when (and (< g 128) (< xmm 32))
    (setf (aref *rec-vpark* g) xmm
          (aref *rec-vpark-gpr* xmm) g)
    (setq *rec-vpark-mask* (logior *rec-vpark-mask* (ash 1 xmm)))
    (rec-vreserve-xmm xmm))
  nil)

(defun rec-vload-hot ()
  "load active 128-bit vector aliases and parked upper lanes from the guest state"
  (dotimes (k *rec-valias-n*)
    (rec-x86-ctx (rec-vmove-form :load) (aref *rec-valias-xmm* k)
                 (rec-gpr-off (aref *rec-valias-gpr* k))))
  (when (/= *rec-vpark-mask* 0)
    (setq *rec-vfree* (logand (- (ash 1 +rec-nvscratch+) 1) (lognot *rec-valias-slots*)))
    (let ((tmp (rec-vtemp)))
      (declare (type u8 tmp))
      (dotimes (k 32)
        (when (logbitp k *rec-vpark-mask*)
          (rec-x86-ctx (rec-vmove-form :load) tmp (rec-gpr-off (aref *rec-vpark-gpr* k)))
          (rec-vinsert-hi k tmp)))
      (rec-vtemp-free tmp +no-reg+)))
  (setq *rec-vdirty* 0 *rec-vpark-dirty* 0)
  nil)

(defun rec-vload-entry ()
  "load active 128-bit vector aliases and parked upper lanes at block entry, skipping aliases killed before any read"
  (dotimes (k *rec-valias-n*)
    (let ((g (aref *rec-valias-gpr* k)))
      (unless (= (aref *rec-vfirst* g) 2)
        (rec-x86-ctx (rec-vmove-form :load) (aref *rec-valias-xmm* k)
                     (rec-gpr-off g)))))
  (when (/= *rec-vpark-mask* 0)
    (setq *rec-vfree* (logand (- (ash 1 +rec-nvscratch+) 1) (lognot *rec-valias-slots*)))
    (let ((tmp (rec-vtemp)))
      (declare (type u8 tmp))
      (dotimes (k 32)
        (when (logbitp k *rec-vpark-mask*)
          (let ((g (aref *rec-vpark-gpr* k)))
            (unless (= (aref *rec-vfirst* g) 2)
              (rec-x86-ctx (rec-vmove-form :load) tmp (rec-gpr-off g))
              (rec-vinsert-hi k tmp)))))
      (rec-vtemp-free tmp +no-reg+)))
  (setq *rec-vdirty* 0 *rec-vpark-dirty* 0)
  nil)

(defun rec-vflush-dirty ()
  "store dirty 128-bit vector aliases and parked upper lanes back to the guest state"
  (dotimes (k *rec-valias-n*)
    (when (logbitp k *rec-vdirty*)
      (rec-x86-ctx (rec-vmove-form :store) (aref *rec-valias-xmm* k)
                   (rec-gpr-off (aref *rec-valias-gpr* k)))))
  (when (/= *rec-vpark-dirty* 0)
    (setq *rec-vfree* (logand (- (ash 1 +rec-nvscratch+) 1) (lognot *rec-valias-slots*)))
    (let ((tmp (rec-vtemp)))
      (declare (type u8 tmp))
      (dotimes (k 32)
        (when (logbitp k *rec-vpark-dirty*)
          (rec-vextract-hi tmp k)
          (rec-x86-ctx (rec-vmove-form :store) tmp (rec-gpr-off (aref *rec-vpark-gpr* k)))))
      (rec-vtemp-free tmp +no-reg+)))
  (setq *rec-vdirty* 0 *rec-vpark-dirty* 0)
  nil)

(defun rec-vtemp-p (r)
  "is XMM register R a temporary (not a vector alias of this block)?"
  (declare (type u8 r))
  (and (< r 32) (not (logbitp r *rec-valias-mask*))))

(defun rec-vec-want (g)
  "where a 128-bit result for guest GPR G is best computed: its XMM alias when no parked upper lane
   shares that YMM unit (else +no-reg+ so unfused writes preserve ymmh via REC-VEC-OUT), or +no-reg+"
  (declare (type u8 g))
  (let ((a (if (< g 128) (aref *rec-valias* g) +no-reg+)))
    (declare (type u8 a))
    (if (and (/= a +no-reg+) (not (logbitp a *rec-vpark-mask*))) a +no-reg+)))

(defun rec-vtemp ()
  "an XMM temporary for the current guest instruction: the first free one
   (gen.lisp's variant-fits-p keeps an instruction within them)"
  (let ((i 0))
    (declare (type u8 i))
    (loop (when (or (logbitp i *rec-vfree*) (>= i +rec-nvscratch+)) (return)) (setq i (+ i 1)))
    (when (>= i +rec-nvscratch+) (rec-scratch-exhausted 1))
    (setq *rec-vfree* (logand *rec-vfree* (lognot (ash 1 i))))
    (when (>= i *rec-nvtemp*) (setq *rec-nvtemp* (+ i 1)))
    (aref *rec-vscratch* i)))

(defun rec-vtemp-free (r keep)
  "XMM register R, read by a form whose result is KEEP, holds nothing now"
  (declare (type u8 r keep))
  (when (and (/= r keep) (not (rec-vpinned-p r)) (rec-vtemp-p r))
    (dotimes (i +rec-nvscratch+)
      (when (and (= (aref *rec-vscratch* i) r) (not (logbitp i *rec-valias-slots*)))
        (setq *rec-vfree* (logior *rec-vfree* (ash 1 i))))))
  nil)

(defun rec-vpin (r)
  "as REC-PIN for an XMM register"
  (declare (type u8 r))
  (when (< r 32) (setq *rec-vpinned* (logior *rec-vpinned* (ash 1 r))))
  nil)

(defun rec-vunpin (r)
  (declare (type u8 r))
  (when (< r 32) (setq *rec-vpinned* (logand *rec-vpinned* (lognot (ash 1 r)))))
  nil)

(defun rec-vpinned-p (r)
  (declare (type u8 r))
  (and (< r 32) (logbitp r *rec-vpinned*)))

(defun rec-vmov (dst src)
  (declare (type u8 dst src))
  (unless (= dst src)
    (rec-x86 (rec-vmove-form :mov) dst src 0 0)))

(defun rec-vlow (r)
  "if XMM register R is 16-31 (EVEX-only), copy it into a fresh < 16 XMM temporary;
   otherwise return R unchanged"
  (declare (type u8 r))
  (if (< r 16)
      r
      (let ((low (rec-vtemp)))
        (rec-vmov low r)
        low)))

(defun rec-vlow-want (want)
  "where a form with no EVEX encoding may make the result REC-VDEST is asked to put in WANT: WANT when it
   is below xmm16, else +no-reg+ (a temporary)"
  (declare (type u8 want))
  (if (< want 16) want +no-reg+))

(defun rec-kpin (r)
  (declare (type u8 r))
  (when (< r 8) (setq *rec-kpinned* (logior *rec-kpinned* (ash 1 r))))
  nil)

(defun rec-kunpin (r)
  (declare (type u8 r))
  (when (< r 8) (setq *rec-kpinned* (logand *rec-kpinned* (lognot (ash 1 r)))))
  nil)

(defun rec-kpinned-p (r)
  (declare (type u8 r))
  (and (< r 8) (logbitp r *rec-kpinned*)))

(defun rec-ktemp ()
  "an opmask temporary k1..k7 for the current guest instruction"
  (let ((i 1))
    (declare (type u8 i))
    (loop (when (or (logbitp i *rec-kfree*) (>= i 7)) (return)) (setq i (+ i 1)))
    (setq *rec-kfree* (logand *rec-kfree* (lognot (ash 1 i))))
    i))

(defun rec-ktemp-free (r keep)
  (declare (type u8 r keep))
  (when (and (> r 0) (< r 8) (/= r keep) (not (rec-kpinned-p r)))
    (setq *rec-kfree* (logior *rec-kfree* (ash 1 r))))
  nil)

(defun rec-kdest (want rwin o1 o2)
  (declare (type u8 want rwin o1 o2))
  (let ((r (cond ((and (/= want +no-reg+)
                       (or (= rwin +no-reg+) (= rwin want) (and (/= o1 want) (/= o2 want))))
                  want)
                 ((and (/= rwin +no-reg+) (not (rec-kpinned-p rwin)) (/= rwin o1) (/= rwin o2)) rwin)
                 (t (rec-ktemp)))))
    (when (and (/= rwin +no-reg+) (/= r rwin))
      (rec-x86 (rec-vform kmovw.k.k/m16) r rwin 0 0))
    r))

(defun rec-vstate-in (off)
  "an XMM temporary loaded with the 128 bits of the state at OFF"
  (declare (type u32 off))
  (let ((r (rec-vtemp)))
    (rec-x86-ctx (rec-vmove-form :load) r off)
    r))

(defun rec-vstate-out (off r)
  "the 128 bits of the state at OFF = XMM register R"
  (declare (type u32 off) (type u8 r))
  (rec-x86-ctx (rec-vmove-form :store) r off)
  nil)

(defun rec-vec-in (g)
  "an XMM register holding the 128-bit guest register G: its alias, extracted from its parked upper lane,
   or a temporary loaded from state"
  (declare (type u8 g))
  (let ((a (if (< g 128) (aref *rec-valias* g) +no-reg+))
        (p (if (< g 128) (aref *rec-vpark* g) +no-reg+)))
    (declare (type u8 a p))
    (cond ((/= a +no-reg+) a)
          ((/= p +no-reg+)
           (let ((tmp (rec-vtemp)))
             (declare (type u8 tmp))
             (rec-vextract-hi tmp p)
             tmp))
          (t (rec-vstate-in (rec-gpr-off g))))))

(defun rec-vec-out (g r)
  "the 128-bit guest register G = XMM register R (preserving any parked upper lane sharing G's YMM unit)"
  (declare (type u8 g r))
  (let ((a (if (< g 128) (aref *rec-valias* g) +no-reg+))
        (p (if (< g 128) (aref *rec-vpark* g) +no-reg+)))
    (declare (type u8 a p))
    (cond ((/= a +no-reg+)
           (if (logbitp a *rec-vpark-mask*)
               (unless (= a r) (rec-vlane0-preserve a r))
               (rec-vmov a r))
           (setq *rec-vdirty* (logior *rec-vdirty* (ash 1 (aref *rec-valias-slot* g)))))
          ((/= p +no-reg+)
           (rec-vinsert-hi p r)
           (setq *rec-vpark-dirty* (logior *rec-vpark-dirty* (ash 1 p))))
          (t (rec-vstate-out (rec-gpr-off g) r))))
  nil)

(defun rec-vpair-want (g0 g1)
  "host YMM unit if G0 is in lane 0 (:vec) and G1 in lane 1 (:park) of the same YMM, else +no-reg+"
  (declare (type u8 g0 g1))
  (let ((a (if (< g0 128) (aref *rec-valias* g0) +no-reg+))
        (p (if (< g1 128) (aref *rec-vpark* g1) +no-reg+)))
    (declare (type u8 a p))
    (if (and (/= a +no-reg+) (= a p)) a +no-reg+)))

(defun rec-vpair-in (g0 g1)
  "a YMM register holding G0 in bits 0..127 and G1 in bits 128..255"
  (declare (type u8 g0 g1))
  (let ((a0 (if (< g0 128) (aref *rec-valias* g0) +no-reg+))
        (p1 (if (< g1 128) (aref *rec-vpark* g1) +no-reg+)))
    (declare (type u8 a0 p1))
    (if (and (/= a0 +no-reg+) (= a0 p1))
        a0
        (let ((r (rec-vtemp)) (t1 0))
          (declare (type u8 r t1))
          (let ((in0 (rec-vec-in g0)))
            (declare (type u8 in0))
            (rec-vmov r in0)
            (rec-vtemp-free in0 r))
          (setq t1 (rec-vec-in g1))
          (if (>= t1 16)
              (let ((low (rec-vlow t1)))
                (declare (type u8 low))
                (rec-vinsert-hi r low)
                (rec-vtemp-free low +no-reg+))
              (rec-vinsert-hi r t1))
          (rec-vtemp-free t1 r)
          r))))

(defun rec-vpair-out (d0 d1 r)
  "write bits 0..127 of YMM register R to guest D0 and bits 128..255 to guest D1"
  (declare (type u8 d0 d1 r))
  (let ((a0 (if (< d0 128) (aref *rec-valias* d0) +no-reg+))
        (p1 (if (< d1 128) (aref *rec-vpark* d1) +no-reg+)))
    (declare (type u8 a0 p1))
    (if (and (/= a0 +no-reg+) (= a0 p1))
        (progn (rec-vmov256 a0 r)
               (setq *rec-vdirty* (logior *rec-vdirty* (ash 1 (aref *rec-valias-slot* d0)))
                     *rec-vpark-dirty* (logior *rec-vpark-dirty* (ash 1 a0))))
        (let ((hi (rec-vtemp)))
          (declare (type u8 hi))
          (rec-vec-out d0 r)
          (rec-vextract-hi hi r)
          (rec-vec-out d1 hi)
          (rec-vtemp-free hi +no-reg+))))
  nil)

(defun rec-vdest256 (want rwin o1 o2)
  "the YMM register a 256-bit form writes its result to, as REC-VDEST"
  (declare (type u8 want rwin o1 o2))
  (let ((r (cond ((and (/= want +no-reg+)
                       (or (= rwin +no-reg+) (= rwin want) (and (/= o1 want) (/= o2 want))))
                  want)
                 ((and (/= rwin +no-reg+) (rec-vtemp-p rwin) (not (rec-vpinned-p rwin)) (/= rwin o1) (/= rwin o2)) rwin)
                 (t (rec-vtemp)))))
    (when (/= rwin +no-reg+) (rec-vmov256 r rwin))
    r))

;; A 128-bit register of a DEFREGS :join view (isel's (:rf VIEW g), gen.lisp's GEN-JOIN: the R5900's gprq): its
;; low 64 bits GPR G (a host register's alias or the state) and its high 64 bits the state at OFF (gprhi's register
;; G). In: VMOVQ from the GPR, VPINSRQ of the high half; out: VMOVQ to the GPR, VPEXTRQ to the state. No general
;; temporary.
(defun rec-vjoin-in (g off)
  "an XMM temporary holding the 128-bit register whose low 64 bits are guest GPR G and high 64 the state at OFF"
  (declare (type u16 g) (type u32 off))
  (let ((r (rec-vtemp)) (a (aref *rec-alias* g)))
    (declare (type u8 r a))
    (if (/= a +no-reg+)
        (rec-x86 (rec-vform vmovq.xmm.r64/m64) r a 0 0)
        (rec-x86-ctx (rec-vform vmovq.xmm.r64/m64) r (rec-gpr-off g)))
    (rec-emit-m (rec-vform vpinsrq.xmm.xmm.r/m64.imm8) r (rec-reg :context) (rec-no-index) 1 off r 1)
    r))

(defun rec-vjoin-out (g off r)
  "the 128-bit register whose low 64 bits are guest GPR G and high 64 the state at OFF = XMM register R"
  (declare (type u16 g) (type u32 off) (type u8 r))
  (let ((a (aref *rec-alias* g)))
    (declare (type u8 a))
    (if (/= a +no-reg+)
        (progn (rec-x86 (rec-vform vmovq.r64/m64.xmm) r a 0 0)
               (setq *rec-dirty* (logior *rec-dirty* (ash 1 (rec-alias-slot a)))))
        (rec-x86-ctx (rec-vform vmovq.r64/m64.xmm) r (rec-gpr-off g)))
    (rec-emit-m (rec-vform vpextrq.r64/m64.xmm.imm8) r (rec-reg :context) (rec-no-index) 1 off 0 1))
  nil)

(defun rec-vdest (want rwin o1 o2)
  "the XMM register a form writes its result to, as REC-DEST: WANT preferred
   when it does not clobber another input, else RWIN when it is a free temporary,
   else a fresh temporary"
  (declare (type u8 want rwin o1 o2))
  (let ((r (cond ((and (/= want +no-reg+)
                       (or (= rwin +no-reg+) (= rwin want) (and (/= o1 want) (/= o2 want))))
                  want)
                 ((and (/= rwin +no-reg+) (rec-vtemp-p rwin) (not (rec-vpinned-p rwin)) (/= rwin o1) (/= rwin o2)) rwin)
                 (t (rec-vtemp)))))
    (when (/= rwin +no-reg+) (rec-vmov r rwin))
    r))

(defun rec-pool-full ()
  "say that the block's pool is full, with its counts, and stop the run (an
   index past the pool's end: lowered code has no other error)"
  (host-write-string "rec: the block's constant pool is full: ")
  (host-write-udec *rec-npool*) (host-write-string " values of ")
  (host-write-udec +rec-pool-max+) (host-write-string " and ")
  (host-write-udec *rec-nfix*) (host-write-string " reads of ")
  (host-write-udec +rec-pool-loads+) (host-write-string "; an instruction may add ")
  (host-write-udec +rec-pool-insn+) (host-write-string " and ")
  (host-write-udec +rec-pool-insn-loads+)
  (host-newline)
  (setf (aref *rec-pool* (+ (* 2 +rec-pool-max+) *rec-npool*)) 0)
  nil)

(defun rec-pool-read (hi lo)
  "the code's last four bytes are a rip-relative displacement to the
   128-bit constant HI:LO in the block's pool, set by REC-POOL-FLUSH"
  (declare (type u64 hi lo))
  (let ((k 0))
    (declare (type u32 k))
    (loop
      (when (or (>= k *rec-npool*)
                (and (= (aref *rec-pool* (* 2 k)) lo) (= (aref *rec-pool* (+ (* 2 k) 1)) hi)))
        (return))
      (setq k (+ k 1)))
    ;; a full pool is the translator's fault (a block ends before an instruction that
    ;; might not fit): said, and the run stops, rather than a read of a slot never filled
    (when (or (and (= k *rec-npool*) (>= k +rec-pool-max+)) (>= *rec-nfix* +rec-pool-loads+))
      (rec-pool-full))
    (when (= k *rec-npool*)
      (setf (aref *rec-pool* (* 2 k)) lo
            (aref *rec-pool* (+ (* 2 k) 1)) hi)
      (setq *rec-npool* (+ *rec-npool* 1)))
    (setf (aref *rec-pool-fix* (* 2 *rec-nfix*)) (- *rec-pos* 4)
          (aref *rec-pool-fix* (+ (* 2 *rec-nfix*) 1)) k)
    (setq *rec-nfix* (+ *rec-nfix* 1))
    nil))

(defun rec-x86-pool (form reg hi lo vvvv)
  "form FORM (no immediate) with the memory operand the 128-bit constant
   HI:LO in the block's pool, which lies 16-aligned: [rip + d]"
  (declare (type u32 form) (type u8 reg vvvv) (type u64 hi lo))
  ;; IA-32 has no rip-relative operand, and no plan of its reads the pool (rec-vform)
  (rec-host-case
    :x86-64 ((setq *rec-pos* (x86-emit-mem *rec-code* *rec-pos* form reg 16 16 1 0 vvvv 0))))
  (rec-pool-read hi lo))

(defun rec-vconst-in (hi lo)
  "an XMM temporary holding the 128-bit constant HI:LO, loaded from the
   block's pool: VMOVDQU32/VMOVDQU/MOVDQU xmm, [rip + d]"
  (declare (type u64 hi lo))
  (let ((r (rec-vtemp)))
    (rec-x86-pool (rec-vmove-form :load) r hi lo 0)
    r))

(defun rec-pool256-read (hi1 lo1 hi0 lo0)
  "the code's last four bytes are a rip-relative displacement to the
   256-bit constant HI1:LO1:HI0:LO0 in two consecutive 16-byte slots of the block's pool"
  (declare (type u64 hi1 lo1 hi0 lo0))
  (let ((k 0))
    (declare (type u32 k))
    (loop
      (when (or (>= (+ k 1) *rec-npool*)
                (and (= (aref *rec-pool* (* 2 k)) lo0)
                     (= (aref *rec-pool* (+ (* 2 k) 1)) hi0)
                     (= (aref *rec-pool* (* 2 (+ k 1))) lo1)
                     (= (aref *rec-pool* (+ (* 2 (+ k 1)) 1)) hi1)))
        (return))
      (setq k (+ k 1)))
    (when (and (>= (+ k 1) *rec-npool*) (= k (- *rec-npool* 1)))
      (setq k *rec-npool*))
    (when (or (and (= k *rec-npool*) (> (+ k 2) +rec-pool-max+)) (>= *rec-nfix* +rec-pool-loads+))
      (rec-pool-full))
    (when (= k *rec-npool*)
      (setf (aref *rec-pool* (* 2 k)) lo0
            (aref *rec-pool* (+ (* 2 k) 1)) hi0
            (aref *rec-pool* (* 2 (+ k 1))) lo1
            (aref *rec-pool* (+ (* 2 (+ k 1)) 1)) hi1)
      (setq *rec-npool* (+ *rec-npool* 2)))
    (setf (aref *rec-pool-fix* (* 2 *rec-nfix*)) (- *rec-pos* 4)
          (aref *rec-pool-fix* (+ (* 2 *rec-nfix*) 1)) k)
    (setq *rec-nfix* (+ *rec-nfix* 1))
    nil))

(defun rec-x86-pool256 (form reg hi1 lo1 hi0 lo0 vvvv)
  "form FORM (no immediate) with the 256-bit memory operand HI1:LO1:HI0:LO0 in the block's pool: [rip + d]"
  (declare (type u32 form) (type u8 reg vvvv) (type u64 hi1 lo1 hi0 lo0))
  (rec-host-case
    :x86-64 ((setq *rec-pos* (x86-emit-mem *rec-code* *rec-pos* form reg 16 16 1 0 vvvv 0))))
  (rec-pool256-read hi1 lo1 hi0 lo0))

(defun rec-vconst256-in (hi1 lo1 hi0 lo0)
  "a YMM temporary holding the 256-bit constant HI1:LO1:HI0:LO0, loaded from the block's pool"
  (declare (type u64 hi1 lo1 hi0 lo0))
  (let ((r (rec-vtemp)))
    (rec-x86-pool256 (rec-vpool256-load-form) r hi1 lo1 hi0 lo0 0)
    r))

(defun rec-pool-flush ()
  "the block's pool, after its last instruction: each constant's 16 bytes
   (16-aligned in the block), then every load's displacement to its own"
  (when (> *rec-nfix* 0)
    (loop
      (when (= (logand *rec-pos* 15) 0) (return))
      (setf (aref *rec-code* *rec-pos*) #xCC)
      (setq *rec-pos* (+ *rec-pos* 1)))
    (let ((base *rec-pos*))
      (declare (type u32 base))
      (dotimes (k (* 2 *rec-npool*))
        (dotimes (b 8)
          (setf (aref *rec-code* (+ base (* 8 k) b)) (ldb (byte 8 (* 8 b)) (aref *rec-pool* k)))))
      (setq *rec-pos* (+ base (* 16 *rec-npool*)))
      (dotimes (f *rec-nfix*)
        (let* ((at (aref *rec-pool-fix* (* 2 f)))
               (d (wrap 32 (- (+ base (* 16 (aref *rec-pool-fix* (+ (* 2 f) 1)))) (+ at 4)))))
          (declare (type u32 at d))
          (dotimes (b 4)
            (setf (aref *rec-code* (+ at b)) (ldb (byte 8 (* 8 b)) d)))))))
  (setq *rec-npool* 0 *rec-nfix* 0)
  nil)

;;; ---- the spill area ---------------------------------------------------------------------
;;;
;;; A variant whose plans hold more values at once than the map's scratch registers, or read the
;;; pool more often than an instruction's share, keeps values in its state's spill area instead
;;; (gen.lisp, VARIANT-SPILL): 16-byte slots from *REC-SPILL-BASE*, the state's REC-SPILL, dead at
;;; the end of the instruction. Each static 128-bit value its plans read is copied there first, read
;;; once from the pool; each subplan they read again is stored there by its first reader and loaded
;;; back for the others. KIND is 0 for a general register's 64 bits, 1 for an XMM register's 128.

(defun rec-spill-off (slot)
  "the offset in the state of spill slot SLOT"
  (declare (type u32 slot))
  (+ *rec-spill-base* (* 16 slot)))

(defun rec-spill-out (slot kind r)
  "spill slot SLOT = register R, a value of KIND"
  (declare (type u32 slot) (type u8 kind r))
  (if (= kind 1)
      (rec-vstate-out (rec-spill-off slot) r)
      (rec-x86-ctx (rec-glue :store 64) r (rec-spill-off slot)))
  nil)

(defun rec-spill-in (slot kind)
  "a temporary loaded with spill slot SLOT, a value of KIND"
  (declare (type u32 slot) (type u8 kind))
  (if (= kind 1)
      (rec-vstate-in (rec-spill-off slot))
      (let ((r (rec-temp)))
        (declare (type u8 r))
        (rec-x86-ctx (rec-glue :load 64) r (rec-spill-off slot))
        r)))

(defun rec-x86-spill (form reg slot vvvv)
  "form FORM (no immediate) with the memory operand spill slot SLOT, where a pool value lies once
   REC-SPILL-CONST copied it"
  (declare (type u32 form slot) (type u8 reg vvvv))
  (rec-emit-m form reg (rec-reg :context) (rec-no-index) 1 (rec-spill-off slot) vvvv 0)
  nil)

(defun rec-spill-const (slot hi lo)
  "spill slot SLOT = the 128-bit constant HI:LO, read once from the block's pool through an XMM temporary"
  (declare (type u32 slot) (type u64 hi lo))
  (let ((r (rec-vconst-in hi lo)))
    (declare (type u8 r))
    (rec-vstate-out (rec-spill-off slot) r)
    (rec-vtemp-free r +no-reg+))
  nil)
