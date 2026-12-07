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
;;;;     the general scratch registers are; no guest register is kept in an
;;;;     XMM register across instructions yet (the map's :vec-alias).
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

(defmacro rec-vmove-form (kind)
  "the index of the x86-64 128-bit move form for KIND (:load, :store, or :mov):
   EVEX (vmovdqu32/vmovdqa32) when AVX-512VL is present (reaches xmm16..xmm31),
   VEX (vmovdqu/vmovdqa) when AVX is present, else legacy SSE (0 on IA-32)."
  (if (rec-i386-p)
      (progn kind 0)
      (let ((name (cond ((isa.x86:model-has-all 'isa.x86::host '(:avx512f :avx512vl))
                         (ecase kind
                           (:load 'vmovdqu32.xmm.xmm/m128)
                           (:store 'vmovdqu32.xmm/m128.xmm)
                           (:mov 'vmovdqa32.xmm.xmm/m128)))
                        ((isa.x86:model-has-all 'isa.x86::host '(:avx))
                         (ecase kind
                           (:load 'vmovdqu.xmm.xmm/m128)
                           (:store 'vmovdqu.xmm/m128.xmm)
                           (:mov 'vmovdqa.xmm.xmm/m128)))
                        (t
                         (ecase kind
                           (:load 'movdqu.xmm.xmm/m128)
                           (:store 'movdqu.xmm/m128.xmm)
                           (:mov 'movdqa.xmm.xmm/m128))))))
        `(x86-form-index ',name))))

;; an instruction's share of the pool: a block of +rec-max-insns+ never fills it
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +rec-pool-insn+ 32 "the static 128-bit values one guest instruction's plans may read (gen.lisp's variant-fits-p)")
  (defconstant +rec-pool-insn-loads+ 96 "the reads of them one guest instruction's code may hold")
  (defconstant +rec-pool-max+ 512 "the pool's values (it keeps a value once): a block ends before an instruction that might pass it")
  (defconstant +rec-pool-loads+ 6144 "the reads of them in a block: +rec-pool-insn-loads+ for each of its 64 instructions"))

(declaim (type u32 *rec-vfree* *rec-npool* *rec-nfix* *rec-insn-index*
               *rec-valias-slots* *rec-valias-mask* *rec-vdirty*)
         (type u8 *rec-vtemps-max* *rec-valias-n*)
         (type (simple-array u8 (128)) *rec-vuses* *rec-valias* *rec-valias-slot*)
         (type (simple-array u8 (32)) *rec-valias-gpr* *rec-valias-xmm*)
         (type (simple-array u64 (1024)) *rec-pool*)
         (type (simple-array u32 (12288)) *rec-pool-fix*))
(defparameter *rec-vfree* 0 "a bit per XMM temporary (by its index in *rec-vscratch*) that is free")
(defparameter *rec-vtemps-max* 0 "the most XMM scratch registers an instruction of the block may take")
(defparameter *rec-vuses* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
  "guest 128-bit GPR -> uses by the block's native instructions")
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
(defparameter *rec-pool* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0)
  "the block's 128-bit constants: low half, high half")
(defparameter *rec-npool* 0)
(defparameter *rec-pool-fix* (make-array 12288 :element-type '(unsigned-byte 32) :initial-element 0)
  "each load of one: where its displacement is in the block, and which constant")
(defparameter *rec-nfix* 0)
(defparameter *rec-insn-index* 0 "which instruction of its block is being translated (the translator sets it)")

(defun rec-vbegin-block ()
  "reset per-block 128-bit register use counts and XMM scratch peak"
  (setq *rec-vtemps-max* 0)
  (when (= *rec-gpr-bytes* 16)
    (dotimes (g (min *rec-vgprs* 128)) (setf (aref *rec-vuses* g) 0)))
  nil)

(defun rec-vcount (g)
  "record a use of 128-bit guest GPR G during pass 1"
  (declare (type u8 g))
  (when (and (< g 128) (< (aref *rec-vuses* g) 255))
    (setf (aref *rec-vuses* g) (+ (aref *rec-vuses* g) 1)))
  nil)

(defun rec-need-vtemps (n)
  "an instruction of the block may take N XMM scratch registers at once"
  (declare (type u8 n))
  (when (> n *rec-vtemps-max*) (setq *rec-vtemps-max* (min n +rec-nvscratch+)))
  nil)

(defun rec-choose-vhot ()
  "assign EVEX alias registers and XMM scratch left free by this block's scratch peak to the hottest 128-bit guest GPRs"
  (dotimes (k *rec-valias-n*)
    (setf (aref *rec-valias* (aref *rec-valias-gpr* k)) +no-reg+))
  (setq *rec-valias-n* 0 *rec-valias-slots* 0 *rec-valias-mask* 0 *rec-vdirty* 0)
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
            (let* ((extra (< k +rec-nvalias-extra+))
                   (idx (if extra k (- (- +rec-nvscratch+ 1) (- k +rec-nvalias-extra+))))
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

(defun rec-vload-hot ()
  "load active 128-bit vector aliases from the guest state"
  (dotimes (k *rec-valias-n*)
    (rec-x86-ctx (rec-vmove-form :load) (aref *rec-valias-xmm* k)
                 (rec-gpr-off (aref *rec-valias-gpr* k))))
  (setq *rec-vdirty* 0)
  nil)

(defun rec-vflush-dirty ()
  "store dirty 128-bit vector aliases back to the guest state"
  (dotimes (k *rec-valias-n*)
    (when (logbitp k *rec-vdirty*)
      (rec-x86-ctx (rec-vmove-form :store) (aref *rec-valias-xmm* k)
                   (rec-gpr-off (aref *rec-valias-gpr* k)))))
  (setq *rec-vdirty* 0)
  nil)

(defun rec-vtemp-p (r)
  "is XMM register R a temporary (not a vector alias of this block)?"
  (declare (type u8 r))
  (and (< r 32) (not (logbitp r *rec-valias-mask*))))

(defun rec-vec-want (g)
  "where a 128-bit result for guest GPR G is best computed: its XMM alias, or +no-reg+"
  (declare (type u8 g))
  (if (< g 128) (aref *rec-valias* g) +no-reg+))

(defun rec-vtemp ()
  "an XMM temporary for the current guest instruction: the first free one
   (gen.lisp's variant-fits-p keeps an instruction within them)"
  (let ((i 0))
    (declare (type u8 i))
    (loop (when (or (logbitp i *rec-vfree*) (>= (+ i 1) +rec-nvscratch+)) (return)) (setq i (+ i 1)))
    (setq *rec-vfree* (logand *rec-vfree* (lognot (ash 1 i))))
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
  "an XMM register holding the 128-bit guest register G: its alias, or a temporary loaded from state"
  (declare (type u8 g))
  (let ((a (if (< g 128) (aref *rec-valias* g) +no-reg+)))
    (declare (type u8 a))
    (if (/= a +no-reg+) a (rec-vstate-in (rec-gpr-off g)))))

(defun rec-vec-out (g r)
  "the 128-bit guest register G = XMM register R"
  (declare (type u8 g r))
  (let ((a (if (< g 128) (aref *rec-valias* g) +no-reg+)))
    (declare (type u8 a))
    (if (/= a +no-reg+)
        (progn (rec-vmov a r)
               (setq *rec-vdirty* (logior *rec-vdirty* (ash 1 (aref *rec-valias-slot* g)))))
        (rec-vstate-out (rec-gpr-off g) r)))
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
