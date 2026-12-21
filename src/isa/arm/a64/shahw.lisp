;;;; shahw.lisp - emit native AArch64 SHA-256 and SHA-1 kernels from core:sha256-block-plan / sha1-block-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Given a plan returned by (core:sha256-block-plan 'isa.a64::a64 model) or
;;;; (core:sha1-block-plan 'isa.a64::a64 model), emits an AAPCS64 kernel callable via
;;;; host-code-run-mem:
;;;;
;;;;   void kernel(uint8_t *msg, uint32_t blocks16, uint8_t *state, uint8_t *aux)
;;;;     x0: msg       (contiguous 64-byte SHA blocks; advances by 64 per block)
;;;;     x1: blocks16  (zero-extended from w1; 4 * nblocks so blocks16 << 4 = 64 * nblocks)
;;;;     x2: state     (SHA-256: 8 LE u32s = 32 bytes; SHA-1: 5 LE u32s = 20 bytes; updated in place)
;;;;     x3: aux       (unused 16-byte buffer from host-code-run-mem signature)
;;;;
;;;; Every emitted 32-bit instruction is encoded exclusively via core:isa-encode using the
;;;; exact DEFINSN forms discovered by core:sha-round-tiles (SHA256H/H2/SU0/SU1 and
;;;; SHA1C/P/M/H/SU0/SU1). Read-only constant pools are appended after RET and addressed via
;;;; PC-relative ADR. All registers used (x4, v0-v7, v16-v21) are AAPCS64 caller-saved.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a64-sha-plan-req a64-emit-sha256 a64-emit-sha1))

  (defun a64-sha-plan-req (plan)
    "Required runtime AT_HWCAP feature mask for PLAN: bit 0 = HWCAP_SHA1, bit 1 = HWCAP_SHA2, or 0."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy)))
           (kind (and (consp strat) (getf strat :kind))))
      (cond ((eq kind :sha1-4s) 1)
            ((eq kind :sha256-4r) 2)
            (t 0))))

  (defun a64-words-to-bytes (words n)
    (let* ((len (* 4 n))
           (out (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (i n out)
        (let ((w (aref words i)))
          (setf (aref out (* 4 i)) (ldb (byte 8 0) w)
                (aref out (+ (* 4 i) 1)) (ldb (byte 8 8) w)
                (aref out (+ (* 4 i) 2)) (ldb (byte 8 16) w)
                (aref out (+ (* 4 i) 3)) (ldb (byte 8 24) w))))))

  (defun a64-emit-sha256 (plan)
    "Emit an AAPCS64 ARMv8 SHA-256 kernel for PLAN -> (values bytes total-len req code-len pad),
     or (values nil 0 0 0 0) when PLAN selects :software or an unsupported strategy."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (unless (and (consp strat) (eq (getf strat :kind) :sha256-4r)
                   (getf strat :h1) (getf strat :h2) (getf strat :su0) (getf strat :su1))
        (return-from a64-emit-sha256 (values nil 0 0 0 0)))
      (let* ((op-h1  (getf strat :h1))
             (op-h2  (getf strat :h2))
             (op-su0 (getf strat :su0))
             (op-su1 (getf strat :su1))
             (req (a64-sha-plan-req plan))
             (pad-words (floor (max 0 (getf plan :pad 0)) 4))
             (words (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
             (n 0)
             (msgs #(4 5 6 7))
             (blo-done 0) (adr-at 0) (code-words 0))
        (labels ((emit (w)
                   (setf (aref words n) (wrap 32 w))
                   (setq n (+ n 1)))
                 (enc (name &rest fields)
                   (apply #'core:isa-encode 'isa.a64::a64 name fields))
                 (patch-bcond (at target cond)
                   (setf (aref words at)
                         (enc 'b-cond :imm19 (ldb (byte 19 0) (- target at)) :cond cond)))
                 (patch-adr (at target-word rd)
                   (let ((byte-off (* 4 (- target-word at))))
                     (setf (aref words at)
                           (enc 'adr :rd rd
                                :immlo (ldb (byte 2 0) byte-off)
                                :immhi (ldb (byte 19 2) byte-off))))))
          ;; Prologue: zero-extend u32 blocks16 (w1 -> x1), skip if < 4
          (emit (enc 'add-addsub-imm-32 :rd 1 :rn 1 :imm12 0 :sh 0))
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
          (setq blo-done n)
          (emit 0) ; patched to B.LO (cond 3) -> done
          ;; x4 = PC-relative address of embedded K[0..63] constant table
          (setq adr-at n)
          (emit 0) ; patched to ADR x4, k_table
          ;; Load H[0..3] -> v0, H[4..7] -> v1
          (emit (enc 'ldr-v-q-uimm :rt 0 :rn 2 :imm12 0 :size 0))
          (emit (enc 'ldr-v-q-uimm :rt 1 :rn 2 :imm12 1 :size 0))
          ;; Optional loop-entry alignment padding
          (dotimes (p pad-words) (declare (ignore p)) (emit (enc 'hint :crm 0 :op2 0)))
          ;; Main 64-byte block loop
          (let ((block-loop n))
            ;; Save initial state v2=v0, v3=v1
            (emit (enc 'orr-advsimd-reg :q 1 :rm 0 :rn 0 :rd 2))
            (emit (enc 'orr-advsimd-reg :q 1 :rm 1 :rn 1 :rd 3))
            ;; Load and byte-swap 64-byte message block into v4..v7
            (dotimes (i 4)
              (let ((vi (aref msgs i)))
                (emit (enc 'ldr-v-q-uimm :rt vi :rn 0 :imm12 i :size 0))
                (emit (enc 'rev32-advsimd :q 1 :size 0 :rn vi :rd vi))))
            ;; 16 groups x 4 rounds = 64 rounds
            (dotimes (g 16)
              (let ((m0 (aref msgs (mod g 4)))
                    (m1 (aref msgs (mod (+ g 1) 4)))
                    (m2 (aref msgs (mod (+ g 2) 4)))
                    (m3 (aref msgs (mod (+ g 3) 4))))
                ;; v17 = K[4g..4g+3], v16 = W[4g..4g+3] + K[4g..4g+3]
                (emit (enc 'ldr-v-q-uimm :rt 17 :rn 4 :imm12 g :size 0))
                (emit (enc 'add-advsimd-single-simd :q 1 :size 2 :rm 17 :rn m0 :rd 16))
                ;; v18 = snapshot of state0 (a..d) for sha256h2
                (emit (enc 'orr-advsimd-reg :q 1 :rm 0 :rn 0 :rd 18))
                (emit (enc op-h1 :rd 0 :rn 1 :rm 16))
                (emit (enc op-h2 :rd 1 :rn 18 :rm 16))
                ;; Update message schedule W[4g+16..4g+19] into m0 while g < 12
                (when (< g 12)
                  (emit (enc op-su0 :rd m0 :rn m1))
                  (emit (enc op-su1 :rd m0 :rn m2 :rm m3)))))
            ;; Accumulate block state
            (emit (enc 'add-advsimd-single-simd :q 1 :size 2 :rm 2 :rn 0 :rd 0))
            (emit (enc 'add-advsimd-single-simd :q 1 :size 2 :rm 3 :rn 1 :rd 1))
            ;; Advance msg += 64, blocks16 -= 4, loop while blocks16 >= 4
            (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 64 :sh 0))
            (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 4 :sh 0))
            (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
            (let ((bpos n))
              (emit 0)
              (patch-bcond bpos block-loop 2))) ; B.HS (cond 2)
          ;; Store updated H[0..7] back to [x2]
          (emit (enc 'str-v-q-uimm :rt 0 :rn 2 :imm12 0 :size 0))
          (emit (enc 'str-v-q-uimm :rt 1 :rn 2 :imm12 1 :size 0))
          ;; Done exit
          (patch-bcond blo-done n 3) ; B.LO (cond 3)
          (emit (enc 'ret :rn 30))
          (setq code-words n)
          ;; Align K-table to 16-byte boundary (4 words)
          (loop while (/= (mod n 4) 0) do (emit 0))
          (patch-adr adr-at n 4)
          (dolist (k (core:sha256-k-constants)) (emit k)))
        (values (a64-words-to-bytes words n) (* 4 n) req (* 4 code-words) (* 4 pad-words)))))

  (defun a64-emit-sha1 (plan)
    "Emit an AAPCS64 ARMv8 SHA-1 kernel for PLAN -> (values bytes total-len req code-len pad),
     or (values nil 0 0 0 0) when PLAN selects :software or an unsupported strategy."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (unless (and (consp strat) (eq (getf strat :kind) :sha1-4s)
                   (getf strat :c) (getf strat :p) (getf strat :m)
                   (getf strat :h) (getf strat :su0) (getf strat :su1))
        (return-from a64-emit-sha1 (values nil 0 0 0 0)))
      (let* ((op-c   (getf strat :c))
             (op-p   (getf strat :p))
             (op-m   (getf strat :m))
             (op-h   (getf strat :h))
             (op-su0 (getf strat :su0))
             (op-su1 (getf strat :su1))
             (req (a64-sha-plan-req plan))
             (pad-words (floor (max 0 (getf plan :pad 0)) 4))
             (words (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
             (n 0)
             (msgs #(4 5 6 7))
             (blo-done 0) (adr-at 0) (code-words 0))
        (labels ((emit (w)
                   (setf (aref words n) (wrap 32 w))
                   (setq n (+ n 1)))
                 (enc (name &rest fields)
                   (apply #'core:isa-encode 'isa.a64::a64 name fields))
                 (patch-bcond (at target cond)
                   (setf (aref words at)
                         (enc 'b-cond :imm19 (ldb (byte 19 0) (- target at)) :cond cond)))
                 (patch-adr (at target-word rd)
                   (let ((byte-off (* 4 (- target-word at))))
                     (setf (aref words at)
                           (enc 'adr :rd rd
                                :immlo (ldb (byte 2 0) byte-off)
                                :immhi (ldb (byte 19 2) byte-off))))))
          ;; Prologue: zero-extend u32 blocks16 (w1 -> x1), skip if < 4
          (emit (enc 'add-addsub-imm-32 :rd 1 :rn 1 :imm12 0 :sh 0))
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
          (setq blo-done n)
          (emit 0) ; patched to B.LO (cond 3) -> done
          ;; x4 = PC-relative address of 4x16-byte SHA-1 round constant vectors (K0..K3)
          (setq adr-at n)
          (emit 0) ; patched to ADR x4, k_table
          (dotimes (i 4)
            (emit (enc 'ldr-v-q-uimm :rt (+ 18 i) :rn 4 :imm12 i :size 0)))
          ;; Load H[0..3] -> v0, H[4] -> s1 (zero-extended into v1)
          (emit (enc 'ldr-v-q-uimm :rt 0 :rn 2 :imm12 0 :size 0))
          (emit (enc 'ldr-v-bhsd-uimm :rt 1 :rn 2 :imm12 4 :size 2))
          ;; Optional loop-entry alignment padding
          (dotimes (p pad-words) (declare (ignore p)) (emit (enc 'hint :crm 0 :op2 0)))
          ;; Main 64-byte block loop
          (let ((block-loop n))
            (emit (enc 'orr-advsimd-reg :q 1 :rm 0 :rn 0 :rd 2))
            (emit (enc 'orr-advsimd-reg :q 1 :rm 1 :rn 1 :rd 3))
            ;; Load and byte-swap 64-byte message block into v4..v7
            (dotimes (i 4)
              (let ((vi (aref msgs i)))
                (emit (enc 'ldr-v-q-uimm :rt vi :rn 0 :imm12 i :size 0))
                (emit (enc 'rev32-advsimd :q 1 :size 0 :rn vi :rd vi))))
            ;; 20 groups x 4 rounds = 80 rounds
            (dotimes (g 20)
              (let* ((m0 (aref msgs (mod g 4)))
                     (m1 (aref msgs (mod (+ g 1) 4)))
                     (m2 (aref msgs (mod (+ g 2) 4)))
                     (m3 (aref msgs (mod (+ g 3) 4)))
                     (ecur (if (evenp g) 1 16))
                     (enxt (if (evenp g) 16 1))
                     (band (floor g 5))
                     (kreg (+ 18 band))
                     (op (case band (0 op-c) (1 op-p) (2 op-m) (t op-p))))
                ;; v17 = W[4g..4g+3] + K_band
                (emit (enc 'add-advsimd-single-simd :q 1 :size 2 :rm kreg :rn m0 :rd 17))
                ;; Save rotl(a, 30) into s_enxt before op overwrites q0
                (emit (enc op-h :rd enxt :rn 0))
                (emit (enc op :rd 0 :rn ecur :rm 17))
                ;; Update message schedule W[4g+16..4g+19] into m0 while g < 16
                (when (< g 16)
                  (emit (enc op-su0 :rd m0 :rn m1 :rm m2))
                  (emit (enc op-su1 :rd m0 :rn m3)))))
            ;; Accumulate block state (after g=19, enxt=1 so v1 holds E_80)
            (emit (enc 'add-advsimd-single-simd :q 1 :size 2 :rm 2 :rn 0 :rd 0))
            (emit (enc 'add-advsimd-single-simd :q 1 :size 2 :rm 3 :rn 1 :rd 1))
            ;; Advance msg += 64, blocks16 -= 4, loop while blocks16 >= 4
            (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 64 :sh 0))
            (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 4 :sh 0))
            (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
            (let ((bpos n))
              (emit 0)
              (patch-bcond bpos block-loop 2))) ; B.HS (cond 2)
          ;; Store updated H[0..3] and H[4] back to [x2+0], [x2+16]
          (emit (enc 'str-v-q-uimm :rt 0 :rn 2 :imm12 0 :size 0))
          (emit (enc 'str-v-bhsd-uimm :rt 1 :rn 2 :imm12 4 :size 2))
          ;; Done exit
          (patch-bcond blo-done n 3) ; B.LO (cond 3)
          (emit (enc 'ret :rn 30))
          (setq code-words n)
          ;; Align K-table to 16-byte boundary (4 words)
          (loop while (/= (mod n 4) 0) do (emit 0))
          (patch-adr adr-at n 4)
          (dolist (k (core:sha1-k-constants))
            (dotimes (lane 4) (declare (ignore lane)) (emit k))))
        (values (a64-words-to-bytes words n) (* 4 n) req (* 4 code-words) (* 4 pad-words))))))
