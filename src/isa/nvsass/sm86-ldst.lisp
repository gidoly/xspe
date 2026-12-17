;;;; ldst.lisp - SM86 global, shared, and local memory loads, stores, atomics, and barriers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fields ([SCARLETNX] sm86_translate.c, sm86_eval.c, sm86.sail;
;;;; tools/sailscaf/sm86.names):
;;;;
;;;;   LDG, STG, and -NOU: global memory at 64-bit address Ra (.E: bit 90 for
;;;;     LDG/STG, bit 72 for -NOU) + UR (.E: bit 72, absent on -NOU) + signed
;;;;     24-bit offset. Kind (73:3): 0 u8, 1 s8, 2 u16, 3 s16, 4 u32, 5 u64,
;;;;     6 u128; multi-word registers clamp at RZ (255).
;;;;   LDS, STS, LDL, STL: shared (*sm86-shared*) and local (sm86-local) at
;;;;     32-bit byte address (Ra << {0, 2, 3, 4} from stride 78:2) + signed
;;;;     24-bit offset + UR (when b91 = 1: UR at 32 for LDS/LDL, 64 for STS/STL).
;;;;   ATOMG, ATOMG.NOU, RED: global 32-bit atomic/reduction at 4-byte aligned
;;;;     64-bit address. Integer (kind 0 u32, 1 s32) ops how: 0 ADD, 1 MIN,
;;;;     2 MAX, 5 AND, 6 OR, 7 XOR, 8 EXCH (ATOMG only; RED has 3-bit how).
;;;;     Float (kind 3 f32, how 0 ADD): F32 ADD with RNE and FTZ.
;;;;   ATOMS, ATOMS.NOU: shared 32-bit integer atomic at stack address (UR at 64
;;;;     when b91 = 1); unsupported kinds/ops raise :not-described.
;;;;   ATOMS.POPC.INC: adds 1 to the shared word at stack address (URZ).
;;;;   MEMBAR, BAR: memory barrier and workgroup barrier (BAR.SYNC 0 only;
;;;;     non-zero mode/bar-hi/bar-lo raises :not-described).
;;;;
;;;; HYPOTHESIS (no hardware test or full-warp model fixes them here):
;;;; * Global, shared, and local atomics run sequentially per lane; multi-lane
;;;;   ATOMS.POPC.INC reduces active lanes by running each lane in turn.
;;;; * Shared word indices wrap modulo +shared-words+; local indices wrap to
;;;;   12 bits (+local-words+); multi-word accesses drop the low 2 address bits.
;;;; * MEMBAR is a no-op in sequential single-lane execution.

(in-package :isa.nvsass)

;;; ---- Helpers --------------------------------------------------------------------

(defmacro mem-kind-words (kind)
  "Register/word count for NAK MemType KIND (0..6)."
  `(case ,kind (5 2) (6 4) (t 1)))

(defmacro gpr-at (r k)
  "Register index R + K clamped to RZ (255), never wrapping past RZ."
  `(if (>= (+ ,r ,k) 255) 255 (+ ,r ,k)))

(defmacro shared-word (i)
  `(aref *sm86-shared* (mod ,i +shared-words+)))

(defmacro local-word (i)
  `(aref (sm86-local cpu) (wrap 12 ,i)))

(defmacro subword-read (word a kind)
  "Extract zero- or sign-extended byte (kind 0,1) or halfword (kind 2,3) of WORD at byte address A."
  `(case ,kind
     (0 (bit-field ,word (* 8 (logand ,a 3)) 8))
     (1 (wrap 32 (sext 8 (bit-field ,word (* 8 (logand ,a 3)) 8))))
     (2 (bit-field ,word (* 8 (logand ,a 2)) 16))
     (t (wrap 32 (sext 16 (bit-field ,word (* 8 (logand ,a 2)) 16))))))

(defmacro subword-write (word a kind v)
  "Insert the low byte (kind 0,1) or halfword (kind 2,3) of V into WORD at byte address A."
  `(if (< ,kind 2)
       (dpb ,v (byte 8 (* 8 (logand ,a 3))) ,word)
       (dpb ,v (byte 16 (* 8 (logand ,a 2))) ,word)))

;;; ---- Addressing -----------------------------------------------------------------

(defmacro global-address (e-form ur-form ue-form)
  "Effective 64-bit global byte address: Ra(.E) + optional UR(.E) + sext24(offset)."
  `(wrap 64 (+ (logior (reg gpr ra)
                       (if (and (= ,e-form 1) (< ra 255)) (ash (reg gpr (+ ra 1)) 32) 0))
               ,(if ur-form
                    `(let ((u ,ur-form))
                       (if (< u 63)
                           (logior (reg ugpr u)
                                   (if (and (= ,ue-form 1) (< u 62)) (ash (reg ugpr (+ u 1)) 32) 0))
                           0))
                    0)
               (sext 24 offset))))

(defmacro stack-address (has-ur ur-expr)
  "Effective 32-bit shared/local byte address: (Ra << stride_shift) + sext24(offset) + optional UR."
  `(let ((shift (case stride (0 0) (1 2) (2 3) (t 4))))
     (wrap 32 (+ (wrap 32 (ash (reg gpr ra) shift))
                 (sext 24 offset)
                 ,(if has-ur `(if (and (= ,has-ur 1) (< ,ur-expr 63)) (reg ugpr ,ur-expr) 0) 0)))))

;;; ---- Global Loads and Stores (LDG, STG, LDG.NOU, STG.NOU) -----------------------

(defmacro global-load (ea-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((ea ,ea-form))
         (case kind
           (0 (set-reg gpr rd (mem 8 ea)))
           (1 (set-reg gpr rd (wrap 32 (sext 8 (mem 8 ea)))))
           (2 (set-reg gpr rd (mem 16 (logand ea (lognot 1)))))
           (3 (set-reg gpr rd (wrap 32 (sext 16 (mem 16 (logand ea (lognot 1)))))))
           (t (let ((base (logand ea (lognot 3))))
                (dotimes (k (mem-kind-words kind))
                  (set-reg gpr (gpr-at rd k) (mem 32 (wrap 64 (+ base (* 4 k))))))))))))

(defmacro global-store (ea-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((ea ,ea-form))
         (cond ((< kind 2) (set-mem 8 ea (wrap 8 (reg gpr data))))
               ((< kind 4) (set-mem 16 (logand ea (lognot 1)) (wrap 16 (reg gpr data))))
               (t (let ((base (logand ea (lognot 3))))
                    (dotimes (k (mem-kind-words kind))
                      (set-mem 32 (wrap 64 (+ base (* 4 k))) (reg gpr (gpr-at data k))))))))))

(defsm86 ldg (:doc "LDG: load global memory")
  (global-load (global-address e ur ue)))

(defsm86 ldg-nou (:doc "LDG.NOU: load global memory without uniform register")
  (global-load (global-address e nil 0)))

(defsm86 stg (:doc "STG: store global memory")
  (global-store (global-address e ur ue)))

(defsm86 stg-nou (:doc "STG.NOU: store global memory without uniform register")
  (global-store (global-address e nil 0)))

;;; ---- Shared and Local Loads and Stores (LDS, STS, LDL, STL) ---------------------

(defmacro stack-load (word-place a-form)
  `(if (> kind 6)
       (raise :not-described)
       (let* ((a ,a-form)
              (widx (ash a -2)))
         (if (< kind 4)
             (set-reg gpr rd (subword-read (,word-place widx) a kind))
             (dotimes (k (mem-kind-words kind))
               (set-reg gpr (gpr-at rd k) (,word-place (wrap 32 (+ widx k)))))))))

(defmacro stack-store (word-place a-form)
  `(if (> kind 6)
       (raise :not-described)
       (let* ((a ,a-form)
              (widx (ash a -2)))
         (if (< kind 4)
             (setf (,word-place widx) (subword-write (,word-place widx) a kind (reg gpr data)))
             (dotimes (k (mem-kind-words kind))
               (setf (,word-place (wrap 32 (+ widx k))) (reg gpr (gpr-at data k))))))))

(defsm86 lds (:doc "LDS: load shared memory")
  (stack-load shared-word (stack-address b91 ur)))

(defsm86 sts (:doc "STS: store shared memory")
  (stack-store shared-word (stack-address b91 ur)))

(defsm86 sts-nou (:doc "STS.NOU: store shared memory without uniform form")
  (stack-store shared-word (stack-address b91 ur)))

(defsm86 ldl (:doc "LDL: load local memory")
  (stack-load local-word (stack-address b91 ur)))

(defsm86 stl (:doc "STL: store local memory")
  (stack-store local-word (stack-address b91 ur)))

(defsm86 stl-nou (:doc "STL.NOU: store local memory without uniform form")
  (stack-store local-word (stack-address b91 ur)))

;;; ---- Global and Shared Atomics (ATOMG, RED, ATOMS, ATOMS.POPC.INC) --------------

(defmacro atomic-int-ok-p (kind how)
  `(and (or (= ,kind 0) (= ,kind 1))
        (case ,how ((0 1 2 5 6 7 8) t) (t nil))))

(defmacro atomic-int-step (how kind old v)
  `(case ,how
     (0 (rmw-op :add 32 ,old ,v))
     (1 (if (= ,kind 1) (rmw-op :smin 32 ,old ,v) (rmw-op :umin 32 ,old ,v)))
     (2 (if (= ,kind 1) (rmw-op :smax 32 ,old ,v) (rmw-op :umax 32 ,old ,v)))
     (5 (rmw-op :and 32 ,old ,v))
     (6 (rmw-op :or 32 ,old ,v))
     (7 (rmw-op :xor 32 ,old ,v))
     (t ,v)))

(defmacro global-atomic (ea-form write-old-p)
  `(let ((fadd-p (and (= kind 3) (= how 0))))
     (if (not (or fadd-p (atomic-int-ok-p kind how)))
         (raise :not-described)
         (let* ((a (logand ,ea-form (lognot 3)))
                (v (reg gpr data))
                (old (mem 32 a))
                (new (if fadd-p
                         (canon :f32 (ftz32 (fadd :f32 :rne (daz32 old 1) (daz32 v 1)) 1))
                         (atomic-int-step how kind old v))))
           (set-mem 32 a new)
           ,@(when write-old-p `((set-reg gpr rd old)))))))

(defsm86 atomg (:doc "ATOMG: global memory atomic")
  (global-atomic (global-address e ur e) t))

(defsm86 atomg-nou (:doc "ATOMG.NOU: global memory atomic without uniform register")
  (global-atomic (global-address e nil 0) t))

(defsm86 red (:doc "RED: global memory atomic reduction")
  (global-atomic (global-address e (if (= b91 1) ur 63) e) nil))

(defmacro shared-atomic (a-form)
  `(if (not (atomic-int-ok-p kind how))
       (raise :not-described)
       (let* ((idx (ash ,a-form -2))
              (v (reg gpr data))
              (old (shared-word idx))
              (new (atomic-int-step how kind old v)))
         (setf (shared-word idx) new)
         (set-reg gpr rd old))))

(defsm86 atoms (:doc "ATOMS: shared memory atomic")
  (shared-atomic (stack-address b91 ur)))

(defsm86 atoms-nou (:doc "ATOMS.NOU: shared memory atomic without uniform form")
  (shared-atomic (stack-address b91 ur)))

(defsm86 atoms-popc-inc (:doc "ATOMS.POPC.INC: shared memory warp population count increment")
  (let* ((idx (ash (stack-address nil 63) -2))
         (old (shared-word idx)))
    (setf (shared-word idx) (wrap 32 (+ old 1)))))

;;; ---- Barriers (MEMBAR, BAR) -----------------------------------------------------

(defsm86 membar (:doc "MEMBAR: device memory ordering barrier") nil)

(defsm86 bar (:doc "BAR: workgroup barrier (BAR.SYNC 0 only)")
  (if (and (= mode 0) (= bar-hi 0) (= bar-lo 0))
      nil
      (raise :not-described)))
