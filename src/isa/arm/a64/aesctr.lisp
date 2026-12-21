;;;; aesctr.lisp - emit native AArch64 AES-CTR kernels from core:aes-counter-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Given a plan returned by (core:aes-counter-plan 'isa.a64::a64 model :rounds nr),
;;;; emits an AAPCS64 kernel:
;;;;
;;;;   void kernel(uint8_t *buf, uint32_t blocks, const uint8_t *rk, uint8_t *iv)
;;;;     x0: buf     (advances by 16 * k per main iteration, 16 per tail block)
;;;;     x1: blocks  (zero-extended from w1)
;;;;     x2: rk      (16 * (Nr + 1) expanded round key bytes)
;;;;     x3: iv      (16-byte big-endian 128-bit counter, updated in place)
;;;;
;;;; Every emitted 32-bit word is encoded via core:isa-encode from the exact
;;;; DEFINSN forms discovered by core:aes-counter-plan (AESE + AESMC, key-xor
;;;; :after), the chosen unroll width k, and the chosen backedge padding pad.
;;;; All registers used (x4-x7, v0-v7, v16-v25) are AAPCS64 caller-saved.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a64-aes-ctr-plan-req a64-emit-aes-ctr a64-emit-aes-cbc-dec a64-emit-aes-xts))

  (defparameter *a64-aes-ctr-vregs*
    #(0 1 2 3 4 5 6 7 16 17 18 19 20 21 22 23)
    "16 AAPCS64 caller-saved 128-bit vector registers for block states (v8..v15 untouched).")

  (defun a64-aes-ctr-plan-req (plan)
    "Required runtime AT_HWCAP feature mask for PLAN: bit 0 = HWCAP_AES, or 0 for :table."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (if (and (consp strat) (getf strat :round) (getf strat :last)) 1 0)))

  (defun a64-emit-aes-ctr (plan)
    "Emit an AAPCS64 AES-CTR kernel for PLAN -> (values bytes len req width pad),
     or (values nil 0 0 0 0) when PLAN selects :table or an unsupported strategy.
     Uses k <= 8 states (v0..v7) with register-resident round keys (v16..v27), pure-NEON
     REV64+ADD counter generation (v28 counter, v29 +1 increment, out-of-line exact 128-bit
     carry stub), off-critical-path rk[Nr]^plaintext XOR, and paired LDP/STP memory ops.
     All registers used (x4-x7, v0-v7, v16-v31) are AAPCS64 caller-saved."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (unless (and (consp strat)
                   (eq (getf strat :key-xor) :after)
                   (= (length (getf strat :round)) 2)
                   (= (length (getf strat :last)) 1))
        (return-from a64-emit-aes-ctr (values nil 0 0 0 0)))
      (let* ((aese-name (first (getf strat :round)))
             (aesmc-name (second (getf strat :round)))
             (last-name (first (getf strat :last)))
             (req (a64-aes-ctr-plan-req plan))
             (nr (getf plan :rounds 10))
             ;; Keep k <= 8 states (v0..v7, 4-pipe aligned), rk[0..10] resident in v16..v26,
             ;; rk[Nr] ALWAYS resident in v26 (nr=10) or v27 (nr>10) for off-critical-path XOR,
             ;; v28 = NEON LE counter, v29 = [0, 1] increment, v30..v31 = paired LDP scratch.
             (k (min 8 (max 1 (getf plan :width 1))))
             (pad-words (floor (max 0 (getf plan :pad 0)) 4))
             (rk-cached (min (+ nr 1) 11))
             (rk-last-reg (if (= nr 10) 26 27))
             (bcs-carry 0)
             (after-ctr 0)
             (words (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
             (n 0))
        (labels ((emit (w)
                   (setf (aref words n) (wrap 32 w))
                   (setq n (+ n 1)))
                 (enc (name &rest fields)
                   (apply #'core:isa-encode 'isa.a64::a64 name fields))
                 (patch-bcond (at target cond)
                   (setf (aref words at)
                         (enc 'b-cond :imm19 (ldb (byte 19 0) (- target at)) :cond cond)))
                 (patch-b (at target)
                   (setf (aref words at)
                         (enc 'b-uncond :imm26 (ldb (byte 26 0) (- target at)))))
                 (emit-ldq (vt rn slot)
                   (emit (enc 'ldr-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
                 (emit-ldp-q (vt1 vt2 rn slot)
                   (emit (enc 'ldp-fpsimd-simdfp-offset :opc 2 :imm7 (ldb (byte 7 0) slot)
                              :rn rn :rt vt1 :rt2 vt2)))
                 (emit-stp-q (vt1 vt2 rn slot)
                   (emit (enc 'stp-fpsimd-simdfp-offset :opc 2 :imm7 (ldb (byte 7 0) slot)
                              :rn rn :rt vt1 :rt2 vt2)))
                 (emit-rev64-gp (rd rn)
                   ;; REV Xd, Xn has opc=11 (bit 10 set on top of rev-64's encoding)
                   (emit (logior (enc 'rev-64 :rd rd :rn rn) (ash 1 10))))
                 (emit-counter-block (vj)
                   ;; Exact 128-bit big-endian counter pack from (x4:hi, x5:lo) -> VJ, then increment (x5, x4)
                   (emit-rev64-gp 6 4)
                   (emit-rev64-gp 7 5)
                   (emit (enc 'ins-advsimd-gen :rd vj :rn 6 :imm5 #b01000))
                   (emit (enc 'ins-advsimd-gen :rd vj :rn 7 :imm5 #b11000))
                   (emit (enc 'adds-addsub-imm-64 :rd 5 :rn 5 :imm12 1 :sh 0))
                   (emit (enc 'adc-64 :rd 4 :rn 4 :rm 31)))
                 (emit-round-k (rreg kcnt)
                   (dotimes (j kcnt)
                     (emit (enc aese-name :rd j :rn rreg))
                     (emit (enc aesmc-name :rd j :rn j))))
                 (emit-all-rounds (kcnt)
                   ;; Rounds 0 .. nr-2 using preloaded v16..v26 plus latency-hidden LDP for r >= 11
                   (cond
                     ((= nr 10)
                      (dotimes (r 9) (emit-round-k (+ 16 r) kcnt))
                      (dotimes (j kcnt) (emit (enc last-name :rd j :rn 25))))
                     ((= nr 12)
                      (dotimes (r 9) (emit-round-k (+ 16 r) kcnt))
                      (emit-ldq 30 2 11) ; hoist rk[11] before round 9
                      (emit-round-k 25 kcnt)
                      (emit-round-k 26 kcnt)
                      (dotimes (j kcnt) (emit (enc last-name :rd j :rn 30))))
                     (t
                      ;; nr = 14 (AES-256): hoist rk[11..12] -> v30..v31 before round 9, rk[13] -> v30 before round 12
                      (dotimes (r 9) (emit-round-k (+ 16 r) kcnt))
                      (emit-ldp-q 30 31 2 11)
                      (emit-round-k 25 kcnt)
                      (emit-round-k 26 kcnt)
                      (emit-round-k 30 kcnt)
                      (emit-ldq 30 2 13)
                      (emit-round-k 31 kcnt)
                      (dotimes (j kcnt) (emit (enc last-name :rd j :rn 30)))))))
          ;; Prologue: zero-extend u32 blocks (w1 -> x1), load big-endian 128-bit IV into (x4:hi, x5:lo)
          (emit (enc 'add-addsub-imm-32 :rd 1 :rn 1 :imm12 0 :sh 0))
          (emit (enc 'ldr-64-uimm :rt 4 :rn 3 :imm12 0))
          (emit-rev64-gp 4 4)
          (emit (enc 'ldr-64-uimm :rt 5 :rn 3 :imm12 1))
          (emit-rev64-gp 5 5)
          ;; Preload rk[0..10] -> v16..v26 via paired LDP, plus rk[nr] -> v27 when nr > 10
          (let ((r 0))
            (loop while (< r rk-cached) do
              (if (<= (+ r 2) rk-cached)
                  (progn (emit-ldp-q (+ 16 r) (+ 17 r) 2 r) (setq r (+ r 2)))
                  (progn (emit-ldq (+ 16 r) 2 r) (setq r (+ r 1))))))
          (when (> nr 10)
            (emit-ldq 27 2 nr))
          ;; Wide k-block loop when k > 1
          (let ((blo-tail 0))
            (when (> k 1)
              (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 k :sh 0))
              (setq blo-tail n)
              (emit 0) ; patched to B.LO (cond 3) -> tail-check
              ;; Initialize NEON counter v28=[x4, x5] and increment v29=[0, 1]
              (emit (enc 'ins-advsimd-gen :rd 28 :rn 4 :imm5 #b01000))
              (emit (enc 'ins-advsimd-gen :rd 28 :rn 5 :imm5 #b11000))
              (emit (enc 'movi-advsimd :q 1 :op 0 :cmode 0 :a 0 :b 0 :c 0 :d 0 :e 0 :f 0 :g 0 :h 0 :rd 29))
              (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 6))
              (emit (enc 'ins-advsimd-gen :rd 29 :rn 6 :imm5 #b11000))
              ;; Align main-loop entry to 16-byte boundary for clean frontend fetch
              (loop while (/= (mod n 4) 0) do (emit (enc 'hint :crm 0 :op2 0)))
              (let ((main-loop n))
                ;; Fast pure-NEON log2-tree counter generation when lo_le + k does not carry out of 64 bits
                (emit (enc 'adds-addsub-imm-64 :rd 6 :rn 5 :imm12 k :sh 0))
                (setq bcs-carry n)
                (emit 0) ; patched to B.CS (cond 2) -> carry-stub
                (emit (enc 'add-addsub-imm-64 :rd 5 :rn 6 :imm12 0 :sh 0))
                (cond
                  ((= k 8)
                   (emit (enc 'orr-advsimd-reg :q 1 :rd 0 :rn 28 :rm 28))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 1 :rn 28 :rm 29))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 30 :rn 29 :rm 29)) ; +2
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 2 :rn 0 :rm 30))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 3 :rn 1 :rm 30))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 31 :rn 30 :rm 30)) ; +4
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 4 :rn 0 :rm 31))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 5 :rn 1 :rm 31))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 6 :rn 2 :rm 31))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 7 :rn 3 :rm 31))
                   (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 28 :rn 4 :rm 31)) ; +8
                   (dotimes (j 8)
                     (emit (enc 'rev64-advsimd :q 1 :size 0 :rd j :rn j))))
                  (t
                   (dotimes (j k)
                     (emit (enc 'rev64-advsimd :q 1 :size 0 :rd j :rn 28))
                     (emit (enc 'add-advsimd-single-simd :q 1 :size 3 :rd 28 :rn 28 :rm 29)))))
                (setq after-ctr n)
                ;; Rounds 0 .. Nr-1
                (emit-all-rounds k)
                ;; Paired LDP plaintext, off-critical-path XOR with resident rk[Nr], XOR keystream, paired STP
                (let ((j 0))
                  (loop while (< j k) do
                    (if (<= (+ j 2) k)
                        (progn
                          (emit-ldp-q 30 31 0 j)
                          (emit (enc 'eor-advsimd :q 1 :rd 30 :rn 30 :rm rk-last-reg))
                          (emit (enc 'eor-advsimd :q 1 :rd 31 :rn 31 :rm rk-last-reg))
                          (emit (enc 'eor-advsimd :q 1 :rd j :rn j :rm 30))
                          (emit (enc 'eor-advsimd :q 1 :rd (+ j 1) :rn (+ j 1) :rm 31))
                          (emit-stp-q j (+ j 1) 0 j)
                          (setq j (+ j 2)))
                        (progn
                          (emit-ldq 30 0 j)
                          (emit (enc 'eor-advsimd :q 1 :rd 30 :rn 30 :rm rk-last-reg))
                          (emit (enc 'eor-advsimd :q 1 :rd j :rn j :rm 30))
                          (emit (enc 'str-v-q-uimm :rt j :rn 0 :imm12 j :size 0))
                          (setq j (+ j 1))))))
                ;; Advance buf += 16*k, blocks -= k
                (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 (* 16 k) :sh 0))
                (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 k :sh 0))
                (dotimes (p pad-words) (declare (ignore p)) (emit (enc 'hint :crm 0 :op2 0)))
                (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 k :sh 0))
                (let ((bpos n))
                  (emit 0)
                  (patch-bcond bpos main-loop 2))) ; B.HS (cond 2)
              (patch-bcond blo-tail n 3)))         ; B.LO (cond 3)
          ;; Scalar tail loop (0 .. k-1 remaining blocks)
          (let ((cbz-done n))
            (emit 0) ; patched to CBZ x1 -> epilogue
            (let ((tail-loop n))
              (emit-counter-block 0)
              (emit-all-rounds 1)
              (emit-ldq 30 0 0)
              (emit (enc 'eor-advsimd :q 1 :rd 30 :rn 30 :rm rk-last-reg))
              (emit (enc 'eor-advsimd :q 1 :rd 0 :rn 0 :rm 30))
              (emit (enc 'str-v-q-uimm :rt 0 :rn 0 :imm12 0 :size 0))
              (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 16 :sh 0))
              (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0))
              (let ((bpos n))
                (emit 0)
                (patch-bcond bpos tail-loop 1))) ; B.NE (cond 1)
            (setf (aref words cbz-done)
                  (enc 'cbz-64 :rt 1 :imm19 (ldb (byte 19 0) (- n cbz-done)))))
          ;; Epilogue: write updated big-endian 128-bit IV back to [x3] and return
          (emit-rev64-gp 6 4)
          (emit (enc 'str-64-uimm :rt 6 :rn 3 :imm12 0))
          (emit-rev64-gp 7 5)
          (emit (enc 'str-64-uimm :rt 7 :rn 3 :imm12 1))
          (emit (enc 'ret :rn 30))
          ;; Out-of-line exact 128-bit carry stub for the wide k-block loop
          (when (> k 1)
            (patch-bcond bcs-carry n 2) ; B.CS (cond 2)
            (dotimes (j k) (emit-counter-block j))
            (emit (enc 'ins-advsimd-gen :rd 28 :rn 4 :imm5 #b01000))
            (emit (enc 'ins-advsimd-gen :rd 28 :rn 5 :imm5 #b11000))
            (let ((bpos n))
              (emit 0)
              (patch-b bpos after-ctr))))
        (let* ((len (* 4 n))
               (out (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
          (dotimes (i n)
            (let ((w (aref words i)))
              (setf (aref out (* 4 i)) (ldb (byte 8 0) w)
                    (aref out (+ (* 4 i) 1)) (ldb (byte 8 8) w)
                    (aref out (+ (* 4 i) 2)) (ldb (byte 8 16) w)
                    (aref out (+ (* 4 i) 3)) (ldb (byte 8 24) w))))
          (values out len req k (* 4 pad-words))))))

  (defun a64-emit-aes-cbc-dec (plan)
    "Emit an AAPCS64 AES-CBC decrypt kernel for inverse PLAN -> (values bytes len req width pad).
     ABI: void kernel(uint8_t *buf, uint32_t blocks, const uint8_t *drk, uint8_t *iv)
     Uses k <= 8 states (v0..v7) with register-resident drk[0..10] (v16..v26) + drk[Nr] (v26/v27),
     live IV in v28, saved C[k-1] in v29, paired LDP/STP memory ops, and off-critical-path
     prior_C^drk[Nr] XOR. All registers used (v0-v7, v16-v31) are AAPCS64 caller-saved."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (unless (and (consp strat)
                   (eq (getf strat :key-xor) :after)
                   (= (length (getf strat :round)) 2)
                   (= (length (getf strat :last)) 1))
        (return-from a64-emit-aes-cbc-dec (values nil 0 0 0 0)))
      (let* ((aesd-name (first (getf strat :round)))
             (aesimc-name (second (getf strat :round)))
             (last-name (first (getf strat :last)))
             (req (a64-aes-ctr-plan-req plan))
             (nr (getf plan :rounds 10))
             ;; nr=10 (11 keys): k <= 8 (v0..v7), ALL 11 drk[0..10] resident in v16..v26 (zero drk loads!),
             ;;   v28=IV, v29=saved C[k-1], v30..v31=paired LDP/STP scratch.
             ;; nr>10 (13/15 keys): k <= 16 (v0..v7, v16..v23) for full 4-pipe AES saturation,
             ;;   v29..v31=preloaded drk[0..2], v28=preloaded drk[Nr], v26=IV, v27=saved C[k-1],
             ;;   v24..v25=paired LDP for drk[3..Nr-1] (hoisted!) and paired LDP/STP for prior C!
             (wide16-p (> nr 10))
             (k (min (if wide16-p 16 8) (max 1 (getf plan :width 1))))
             (pad-words (floor (max 0 (getf plan :pad 0)) 4))
             (rk-last-reg (if wide16-p 28 26))
             (iv-reg (if wide16-p 26 28))
             (save-reg (if wide16-p 27 29))
             (s0-reg (if wide16-p 24 30))
             (s1-reg (if wide16-p 25 31))
             (words (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
             (n 0))
        (labels ((emit (w)
                   (setf (aref words n) (wrap 32 w))
                   (setq n (+ n 1)))
                 (enc (name &rest fields)
                   (apply #'core:isa-encode 'isa.a64::a64 name fields))
                 (vreg-of (j) (aref *a64-aes-ctr-vregs* j))
                 (patch-bcond (at target cond)
                   (setf (aref words at)
                         (enc 'b-cond :imm19 (ldb (byte 19 0) (- target at)) :cond cond)))
                 (emit-ldq (vt rn slot)
                   (emit (enc 'ldr-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
                 (emit-ldp-q (vt1 vt2 rn slot)
                   (emit (enc 'ldp-fpsimd-simdfp-offset :opc 2 :imm7 (ldb (byte 7 0) slot)
                              :rn rn :rt vt1 :rt2 vt2)))
                 (emit-stp-q (vt1 vt2 rn slot)
                   (emit (enc 'stp-fpsimd-simdfp-offset :opc 2 :imm7 (ldb (byte 7 0) slot)
                              :rn rn :rt vt1 :rt2 vt2)))
                 (emit-round-k (rreg kcnt)
                   (dotimes (j kcnt)
                     (let ((vj (vreg-of j)))
                       (emit (enc aesd-name :rd vj :rn rreg))
                       (emit (enc aesimc-name :rd vj :rn vj)))))
                 (emit-all-rounds (kcnt)
                   (if wide16-p
                       ;; drk[0..2] resident in v29..v31; paired LDP of drk[3..Nr-1] into v24..v25 (hoisted!)
                       (progn
                         (emit-round-k 29 kcnt)
                         (emit-ldp-q 24 25 2 3) ; hoist drk[3..4] during round 1
                         (emit-round-k 30 kcnt)
                         (emit-round-k 31 kcnt)
                         (let ((r 3))
                           (loop while (< r (- nr 1)) do
                             (cond
                               ((<= (+ r 2) (- nr 1))
                                (unless (= r 3) (emit-ldp-q 24 25 2 r))
                                (emit-round-k 24 kcnt)
                                (when (< (+ r 2) nr)
                                  (emit-ldq 24 2 (+ r 2))) ; hoist next key while round r+1 uses v25
                                (emit-round-k 25 kcnt)
                                (setq r (+ r 2)))
                               (t
                                ;; r = nr-2 already in v24; hoist drk[nr-1] into v25
                                (emit-ldq 25 2 (- nr 1))
                                (emit-round-k 24 kcnt)
                                (setq r (+ r 1))))))
                         ;; Final round nr-1: for nr=12 (r=3,4;5,6;7,8;9,10 -> hoisted 11 in v24),
                         ;; for nr=14 (r=3,4;5,6;7,8;9,10;11,12 -> hoisted 13 in v24).
                         (dotimes (j kcnt)
                           (emit (enc last-name :rd (vreg-of j) :rn 24))))
                       (progn
                         (dotimes (r (- nr 1))
                           (emit-round-k (+ 16 r) kcnt))
                         (dotimes (j kcnt)
                           (emit (enc last-name :rd (vreg-of j) :rn (+ 16 (- nr 1)))))))))
          ;; Prologue: zero-extend u32 blocks (w1 -> x1), load IV -> iv-reg, preload drk
          (emit (enc 'add-addsub-imm-32 :rd 1 :rn 1 :imm12 0 :sh 0))
          (emit-ldq iv-reg 3 0)
          (if wide16-p
              (progn
                (emit-ldp-q 29 30 2 0)
                (emit-ldq 31 2 2)
                (emit-ldq 28 2 nr))
              (let ((r 0))
                (loop while (< r (+ nr 1)) do
                  (if (<= (+ r 2) (+ nr 1))
                      (progn (emit-ldp-q (+ 16 r) (+ 17 r) 2 r) (setq r (+ r 2)))
                      (progn (emit-ldq (+ 16 r) 2 r) (setq r (+ r 1)))))))
          ;; Wide k-block loop when k > 1
          (let ((blo-tail 0))
            (when (> k 1)
              (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 k :sh 0))
              (setq blo-tail n)
              (emit 0)
              (loop while (/= (mod n 4) 0) do (emit (enc 'hint :crm 0 :op2 0)))
              (let ((main-loop n))
                ;; Load k ciphertext blocks via paired LDP and save C[k-1] in save-reg
                (let ((j 0))
                  (loop while (< j k) do
                    (if (<= (+ j 2) k)
                        (progn (emit-ldp-q (vreg-of j) (vreg-of (+ j 1)) 0 j) (setq j (+ j 2)))
                        (progn (emit-ldq (vreg-of j) 0 j) (setq j (+ j 1))))))
                (emit (enc 'orr-advsimd-reg :q 1 :rd save-reg :rn (vreg-of (- k 1)) :rm (vreg-of (- k 1))))
                ;; Rounds 0 .. Nr-1
                (emit-all-rounds k)
                ;; Forward paired LDP of prior ciphertexts + off-critical-path XOR with drk[Nr] + paired STP
                (let ((j 0))
                  (loop while (< j k) do
                    (let ((vj (vreg-of j)))
                      (cond
                        ((< (+ j 2) k)
                         (let ((vj1 (vreg-of (+ j 1))))
                           (emit-ldp-q s0-reg s1-reg 0 j)
                           (emit (enc 'eor-advsimd :q 1 :rd iv-reg :rn iv-reg :rm rk-last-reg))
                           (emit (enc 'eor-advsimd :q 1 :rd s0-reg :rn s0-reg :rm rk-last-reg))
                           (emit (enc 'eor-advsimd :q 1 :rd vj :rn vj :rm iv-reg))
                           (emit (enc 'eor-advsimd :q 1 :rd vj1 :rn vj1 :rm s0-reg))
                           (emit-stp-q vj vj1 0 j)
                           (emit (enc 'orr-advsimd-reg :q 1 :rd iv-reg :rn s1-reg :rm s1-reg))
                           (setq j (+ j 2))))
                        ((= (+ j 2) k)
                         (let ((vj1 (vreg-of (+ j 1))))
                           (emit-ldq s0-reg 0 j)
                           (emit (enc 'eor-advsimd :q 1 :rd iv-reg :rn iv-reg :rm rk-last-reg))
                           (emit (enc 'eor-advsimd :q 1 :rd s0-reg :rn s0-reg :rm rk-last-reg))
                           (emit (enc 'eor-advsimd :q 1 :rd vj :rn vj :rm iv-reg))
                           (emit (enc 'eor-advsimd :q 1 :rd vj1 :rn vj1 :rm s0-reg))
                           (emit-stp-q vj vj1 0 j)
                           (setq j (+ j 2))))
                        (t
                         (emit (enc 'eor-advsimd :q 1 :rd iv-reg :rn iv-reg :rm rk-last-reg))
                         (emit (enc 'eor-advsimd :q 1 :rd vj :rn vj :rm iv-reg))
                         (emit (enc 'str-v-q-uimm :rt vj :rn 0 :imm12 j :size 0))
                         (setq j (+ j 1)))))))
                ;; Live IV = saved C[k-1]
                (emit (enc 'orr-advsimd-reg :q 1 :rd iv-reg :rn save-reg :rm save-reg))
                ;; Advance buf += 16*k, blocks -= k
                (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 (* 16 k) :sh 0))
                (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 k :sh 0))
                (dotimes (p pad-words) (declare (ignore p)) (emit (enc 'hint :crm 0 :op2 0)))
                (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 k :sh 0))
                (let ((bpos n))
                  (emit 0)
                  (patch-bcond bpos main-loop 2)))
              (patch-bcond blo-tail n 3)))
          ;; Scalar 1-block tail loop
          (let ((cbz-done n))
            (emit 0)
            (let ((tail-loop n))
              (emit-ldq save-reg 0 0)
              (emit (enc 'orr-advsimd-reg :q 1 :rd 0 :rn save-reg :rm save-reg))
              (emit-all-rounds 1)
              (emit (enc 'eor-advsimd :q 1 :rd iv-reg :rn iv-reg :rm rk-last-reg))
              (emit (enc 'eor-advsimd :q 1 :rd 0 :rn 0 :rm iv-reg))
              (emit (enc 'str-v-q-uimm :rt 0 :rn 0 :imm12 0 :size 0))
              (emit (enc 'orr-advsimd-reg :q 1 :rd iv-reg :rn save-reg :rm save-reg))
              (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 16 :sh 0))
              (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0))
              (let ((bpos n))
                (emit 0)
                (patch-bcond bpos tail-loop 1)))
            (setf (aref words cbz-done)
                  (enc 'cbz-64 :rt 1 :imm19 (ldb (byte 19 0) (- n cbz-done)))))
          ;; Epilogue: write final IV back to [x3] and return
          (emit (enc 'str-v-q-uimm :rt iv-reg :rn 3 :imm12 0 :size 0))
          (emit (enc 'ret :rn 30)))
        (let* ((len (* 4 n))
               (out (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
          (dotimes (i n)
            (let ((w (aref words i)))
              (setf (aref out (* 4 i)) (ldb (byte 8 0) w)
                    (aref out (+ (* 4 i) 1)) (ldb (byte 8 8) w)
                    (aref out (+ (* 4 i) 2)) (ldb (byte 8 16) w)
                    (aref out (+ (* 4 i) 3)) (ldb (byte 8 24) w))))
          (values out len req k (* 4 pad-words))))))

  (defun a64-emit-aes-xts (plan)
    "Emit an AAPCS64 AES-XTS encrypt or decrypt kernel from PLAN -> (values bytes len req width pad).
     ABI: void kernel(uint8_t *buf, uint32_t blocks, const uint8_t *rk_or_drk, uint8_t *tweak)
     Uses k <= 8 states (v0..v7), 8 live tweaks (v16..v23), preloaded rk[0..4] (v24..v28) and
     rk[Nr] (v29), paired LDP for middle round keys and data loads, off-critical-path
     tweak^rk[Nr] XOR, and paired STP stores. All registers used (x4-x8, v0-v7, v16-v31)
     are AAPCS64 caller-saved."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (unless (and (consp strat)
                   (eq (getf strat :key-xor) :after)
                   (= (length (getf strat :round)) 2)
                   (= (length (getf strat :last)) 1))
        (return-from a64-emit-aes-xts (values nil 0 0 0 0)))
      (let* ((r0-name (first (getf strat :round)))
             (r1-name (second (getf strat :round)))
             (last-name (first (getf strat :last)))
             (req (a64-aes-ctr-plan-req plan))
             (nr (getf plan :rounds 10))
             (k (min 8 (max 1 (getf plan :width 1))))
             (pad-words (floor (max 0 (getf plan :pad 0)) 4))
             (rk-cached 5) ; rk[0..4] resident in v24..v28; rk[nr] resident in v29
             (words (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
             (n 0))
        (labels ((emit (w)
                   (setf (aref words n) (wrap 32 w))
                   (setq n (+ n 1)))
                 (enc (name &rest fields)
                   (apply #'core:isa-encode 'isa.a64::a64 name fields))
                 (patch-bcond (at target cond)
                   (setf (aref words at)
                         (enc 'b-cond :imm19 (ldb (byte 19 0) (- target at)) :cond cond)))
                 (emit-ldq (vt rn slot)
                   (emit (enc 'ldr-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
                 (emit-ldp-q (vt1 vt2 rn slot)
                   (emit (enc 'ldp-fpsimd-simdfp-offset :opc 2 :imm7 (ldb (byte 7 0) slot)
                              :rn rn :rt vt1 :rt2 vt2)))
                 (emit-stp-q (vt1 vt2 rn slot)
                   (emit (enc 'stp-fpsimd-simdfp-offset :opc 2 :imm7 (ldb (byte 7 0) slot)
                              :rn rn :rt vt1 :rt2 vt2)))
                 (emit-gf-double ()
                   ;; 4-instruction GF(2^128) doubling on (x4:lo, x5:hi) with x8=#x87
                   (emit (enc 'and-log-shift-64 :shift 2 :imm6 63 :rm 5 :rn 8 :rd 6))
                   (emit (enc 'orr-log-shift-64 :shift 0 :imm6 1 :rm 5 :rn 31 :rd 5))
                   (emit (enc 'orr-log-shift-64 :shift 1 :imm6 63 :rm 4 :rn 5 :rd 5))
                   (emit (enc 'eor-log-shift-64 :shift 0 :imm6 1 :rm 4 :rn 6 :rd 4)))
                 (emit-round-k (rreg kcnt)
                   (dotimes (j kcnt)
                     (emit (enc r0-name :rd j :rn rreg))
                     (emit (enc r1-name :rd j :rn j))))
                 (emit-all-rounds (kcnt)
                   (let ((r 0) (prefetched-5 nil))
                     (loop while (< r (- nr 1)) do
                       (cond
                         ((< r rk-cached)
                          ;; Hoist LDP of rk[5..6] during round 3 so it completes with zero stall
                          (when (and (= r 3) (> (- nr 1) rk-cached) (not prefetched-5))
                            (setq prefetched-5 t)
                            (emit-ldp-q 30 31 2 rk-cached))
                          (emit-round-k (+ 24 r) kcnt)
                          (setq r (+ r 1)))
                         ((<= (+ r 2) (- nr 1))
                          (unless (and (= r rk-cached) prefetched-5)
                            (emit-ldp-q 30 31 2 r))
                          (emit-round-k 30 kcnt)
                          ;; Hoist next key rk[r+2] into v30 while round r+1 uses v31
                          (when (< (+ r 2) nr)
                            (emit-ldq 30 2 (+ r 2)))
                          (emit-round-k 31 kcnt)
                          (setq r (+ r 2)))
                         (t
                          ;; r = nr-2 was already hoisted into v30 during round r-1
                          (emit-round-k 30 kcnt)
                          (emit-ldq 30 2 (- nr 1))
                          (setq r (+ r 1))))))
                   ;; Final round nr-1: when nr is even (10,12,14), nr-1 is odd:
                   ;; nr=10 -> r=5,6 -> r=7,8 (hoisted r=9 into v30!) -> ready!
                   ;; nr=12 -> r=5,6 -> r=7,8 -> r=9,10 (hoisted r=11 into v30!) -> ready!
                   ;; nr=14 -> r=5,6 -> r=7,8 -> r=9,10 -> r=11,12 (hoisted r=13 into v30!) -> ready!
                   (dotimes (j kcnt)
                     (emit (enc last-name :rd j :rn 30)))))
          ;; Prologue: zero-extend u32 blocks, load 128-bit LE tweak (x4:lo, x5:hi), x8 = #x87
          (emit (enc 'add-addsub-imm-32 :rd 1 :rn 1 :imm12 0 :sh 0))
          (emit (enc 'ldr-64-uimm :rt 4 :rn 3 :imm12 0))
          (emit (enc 'ldr-64-uimm :rt 5 :rn 3 :imm12 1))
          (emit (enc 'movz-64 :hw 0 :imm16 #x87 :rd 8))
          ;; Preload rk[0..4] -> v24..v28 and rk[nr] -> v29
          (emit-ldp-q 24 25 2 0)
          (emit-ldp-q 26 27 2 2)
          (emit-ldq 28 2 4)
          (emit-ldq 29 2 nr)
          ;; Wide k-block loop when k > 1
          (let ((blo-tail 0))
            (when (> k 1)
              (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 k :sh 0))
              (setq blo-tail n)
              (emit 0)
              (let ((main-loop n))
                ;; Load k data blocks via paired LDP, materialize k tweaks in v16..v(16+k-1), XOR-in
                (let ((j 0))
                  (loop while (< j k) do
                    (if (<= (+ j 2) k)
                        (progn
                          (emit-ldp-q j (+ j 1) 0 j)
                          (emit (enc 'ins-advsimd-gen :rd (+ 16 j) :rn 4 :imm5 #b01000))
                          (emit (enc 'ins-advsimd-gen :rd (+ 16 j) :rn 5 :imm5 #b11000))
                          (emit-gf-double)
                          (emit (enc 'eor-advsimd :q 1 :rd j :rn j :rm (+ 16 j)))
                          (emit (enc 'ins-advsimd-gen :rd (+ 17 j) :rn 4 :imm5 #b01000))
                          (emit (enc 'ins-advsimd-gen :rd (+ 17 j) :rn 5 :imm5 #b11000))
                          (emit-gf-double)
                          (emit (enc 'eor-advsimd :q 1 :rd (+ j 1) :rn (+ j 1) :rm (+ 17 j)))
                          (setq j (+ j 2)))
                        (progn
                          (emit-ldq j 0 j)
                          (emit (enc 'ins-advsimd-gen :rd (+ 16 j) :rn 4 :imm5 #b01000))
                          (emit (enc 'ins-advsimd-gen :rd (+ 16 j) :rn 5 :imm5 #b11000))
                          (emit-gf-double)
                          (emit (enc 'eor-advsimd :q 1 :rd j :rn j :rm (+ 16 j)))
                          (setq j (+ j 1))))))
                ;; Rounds 0 .. Nr-1
                (emit-all-rounds k)
                ;; Off-critical-path tweak ^ rk[Nr], XOR-out into states, and paired STP stores
                (dotimes (j k)
                  (emit (enc 'eor-advsimd :q 1 :rd (+ 16 j) :rn (+ 16 j) :rm 29)))
                (let ((j 0))
                  (loop while (< j k) do
                    (if (<= (+ j 2) k)
                        (progn
                          (emit (enc 'eor-advsimd :q 1 :rd j :rn j :rm (+ 16 j)))
                          (emit (enc 'eor-advsimd :q 1 :rd (+ j 1) :rn (+ j 1) :rm (+ 17 j)))
                          (emit-stp-q j (+ j 1) 0 j)
                          (setq j (+ j 2)))
                        (progn
                          (emit (enc 'eor-advsimd :q 1 :rd j :rn j :rm (+ 16 j)))
                          (emit (enc 'str-v-q-uimm :rt j :rn 0 :imm12 j :size 0))
                          (setq j (+ j 1))))))
                ;; Advance buf += 16*k, blocks -= k
                (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 (* 16 k) :sh 0))
                (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 k :sh 0))
                (dotimes (p pad-words) (declare (ignore p)) (emit (enc 'hint :crm 0 :op2 0)))
                (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 k :sh 0))
                (let ((bpos n))
                  (emit 0)
                  (patch-bcond bpos main-loop 2)))
              (patch-bcond blo-tail n 3)))
          ;; Scalar 1-block tail loop
          (let ((cbz-done n))
            (emit 0)
            (let ((tail-loop n))
              (emit (enc 'ins-advsimd-gen :rd 16 :rn 4 :imm5 #b01000))
              (emit (enc 'ins-advsimd-gen :rd 16 :rn 5 :imm5 #b11000))
              (emit-gf-double)
              (emit-ldq 0 0 0)
              (emit (enc 'eor-advsimd :q 1 :rd 0 :rn 0 :rm 16))
              (emit-all-rounds 1)
              (emit (enc 'eor-advsimd :q 1 :rd 16 :rn 16 :rm 29))
              (emit (enc 'eor-advsimd :q 1 :rd 0 :rn 0 :rm 16))
              (emit (enc 'str-v-q-uimm :rt 0 :rn 0 :imm12 0 :size 0))
              (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 16 :sh 0))
              (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0))
              (let ((bpos n))
                (emit 0)
                (patch-bcond bpos tail-loop 1)))
            (setf (aref words cbz-done)
                  (enc 'cbz-64 :rt 1 :imm19 (ldb (byte 19 0) (- n cbz-done)))))
          ;; Epilogue: write updated tweak back to [x3] and return
          (emit (enc 'str-64-uimm :rt 4 :rn 3 :imm12 0))
          (emit (enc 'str-64-uimm :rt 5 :rn 3 :imm12 1))
          (emit (enc 'ret :rn 30)))
        (let* ((len (* 4 n))
               (out (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
          (dotimes (i n)
            (let ((w (aref words i)))
              (setf (aref out (* 4 i)) (ldb (byte 8 0) w)
                    (aref out (+ (* 4 i) 1)) (ldb (byte 8 8) w)
                    (aref out (+ (* 4 i) 2)) (ldb (byte 8 16) w)
                    (aref out (+ (* 4 i) 3)) (ldb (byte 8 24) w))))
          (values out len req k (* 4 pad-words)))))))
