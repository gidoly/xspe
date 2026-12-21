;;;; aesgcm.lisp - emit native AArch64 stitched single-pass AES-GCM kernels from core:aes-gcm-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AAPCS64 ABI (callable through host-code-run-mem with zero C changes):
;;;;   void kernel(uint8_t *buf [x0], uint32_t blocks [w1], const uint8_t *rk [x2], uint8_t *iv [x3])
;;;;     buf    : 16 * blocks contiguous bytes, encrypted (:encrypt t) or decrypted (:encrypt nil) in place
;;;;     blocks : full 16-byte block count
;;;;     rk     : 16 * (Nr + 1) expanded AES round keys (176B AES-128, 240B AES-256)
;;;;     iv     : on entry, 16-byte big-endian initial counter inc_32(J0);
;;;;              on exit, 16-byte big-endian GHASH(H, C_0 || ... || C_{blocks-1}) from Y=0
;;;;              where H = AES_K(0^128) is derived inside the kernel prologue.
;;;;
;;;; Every emitted 32-bit word is encoded exclusively via core:isa-encode using the exact
;;;; DEFINSN forms discovered by core:aes-gcm-plan (AESE + AESMC + PMULL/PMULL2).
;;;; All registers used (x0-x10, v0-v7, v16-v28) are AAPCS64 caller-saved (v8-v15 untouched).

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a64-aes-gcm-plan-req a64-emit-aes-gcm))

  ;; Runtime AT_HWCAP feature mask bits for stitched AES-GCM (kind=2):
  ;;   bit 0 (1): HWCAP_AES   (AT_HWCAP[3])
  ;;   bit 1 (2): HWCAP_PMULL (AT_HWCAP[4])
  (defun a64-aes-gcm-plan-req (plan)
    "Required runtime AT_HWCAP bitmask for PLAN, or 0 for software :table."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (if (and (consp strat) (eq (getf strat :kind) :stitched)
               (getf strat :round) (getf strat :last) (getf strat :clmul))
          3 0)))

  (defun a64-gcm-words-to-bytes (words n)
    (let* ((len (* 4 n))
           (out (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (i n (values out len))
        (let ((w (aref words i)))
          (setf (aref out (* 4 i)) (ldb (byte 8 0) w)
                (aref out (+ (* 4 i) 1)) (ldb (byte 8 8) w)
                (aref out (+ (* 4 i) 2)) (ldb (byte 8 16) w)
                (aref out (+ (* 4 i) 3)) (ldb (byte 8 24) w))))))

  (defun a64-emit-aes-gcm (plan &key (encrypt t))
    "Emit an AAPCS64 stitched single-pass AES-GCM kernel (4-block interleaved AESE+AESMC+PMULL
     main loop + 1-block stitched tail) -> (values bytes len req width pad),
     or (values nil 0 0 0 0) for software :table."
    (let* ((kernel (getf plan :kernel))
           (strat (and kernel (getf kernel :strategy))))
      (unless (and (consp strat)
                   (eq (getf strat :kind) :stitched)
                   (eq (getf strat :key-xor) :after)
                   (= (length (getf strat :round)) 2)
                   (= (length (getf strat :last)) 1)
                   (getf strat :clmul))
        (return-from a64-emit-aes-gcm (values nil 0 0 0 0)))
      (let* ((aese-name (first (getf strat :round)))
             (aesmc-name (second (getf strat :round)))
             (last-name (first (getf strat :last)))
             (pmull-name (getf strat :clmul))
             (req (a64-aes-gcm-plan-req plan))
             (nr (getf plan :rounds 10))
             (pad-words (floor (max 0 (getf plan :pad 0)) 4))
             (words (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
             (n 0))
        (labels ((emit (w)
                   (setf (aref words n) (wrap 32 w))
                   (setq n (+ n 1)))
                 (enc (name &rest fields)
                   (apply #'core:isa-encode 'isa.a64::a64 name fields))
                 (patch-bcond (at target cond)
                   (setf (aref words at)
                         (enc 'b-cond :imm19 (ldb (byte 19 0) (- target at)) :cond cond)))
                 (emit-pmull (q rd rn rm)
                   (emit (enc pmull-name :q q :size 3 :rd rd :rn rn :rm rm)))
                 (emit-eor (rd rn rm)
                   (emit (enc 'eor-advsimd :q 1 :rd rd :rn rn :rm rm)))
                 (emit-ext (rd rn rm imm4)
                   (emit (enc 'ext-advsimd :q 1 :rd rd :rn rn :rm rm :imm4 imm4)))
                 (emit-bswap128 (vd vs)
                   (emit (enc 'rev64-advsimd :q 1 :size 0 :rd vd :rn vs))
                   (emit-ext vd vd vd 8))
                 (emit-ldq (vt rn slot)
                   (emit (enc 'ldr-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
                 (emit-stq (vt rn slot)
                   (emit (enc 'str-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
                 (emit-counter-block (vj)
                   ;; Pack wire-order IV (x4=bytes[0..7], x5=bytes[8..11], rev32(w6)=bytes[12..15])
                   ;; into 128-bit vector VJ, then inc_32(w6) mod 2^32.
                   (emit (enc 'rev-32 :rd 7 :rn 6))
                   (emit (enc 'orr-log-shift-64 :shift 0 :imm6 32 :rn 5 :rm 7 :rd 7))
                   (emit (enc 'ins-advsimd-gen :rd vj :rn 4 :imm5 #b01000))
                   (emit (enc 'ins-advsimd-gen :rd vj :rn 7 :imm5 #b11000))
                   (emit (enc 'add-addsub-imm-32 :rd 6 :rn 6 :imm12 1 :sh 0)))
                 (emit-schoolbook-acc (first-p xreg hreg)
                   ;; 128x128 carryless multiply XREG * HREG into (lo=v23, mid=v24, hi=v25), scratch v26,v27.
                   (emit-ext 26 hreg hreg 8)
                   (if first-p
                       (progn
                         (emit-pmull 0 23 xreg hreg)
                         (emit-pmull 1 25 xreg hreg)
                         (emit-pmull 0 24 xreg 26)
                         (emit-pmull 1 27 xreg 26)
                         (emit-eor 24 24 27))
                       (progn
                         (emit-pmull 0 27 xreg hreg) (emit-eor 23 23 27)
                         (emit-pmull 1 27 xreg hreg) (emit-eor 25 25 27)
                         (emit-pmull 0 27 xreg 26)   (emit-eor 24 24 27)
                         (emit-pmull 1 27 xreg 26)   (emit-eor 24 24 27))))
                 (emit-reduce (dst)
                   ;; Gueron 2-PMULL reduction: (lo=v23, mid=v24, hi=v25, zero=v17, poly=v18) -> DST
                   (emit-ext 26 17 24 8)
                   (emit-ext 27 24 17 8)
                   (emit-eor 23 23 26)
                   (emit-eor 25 25 27)
                   (emit-pmull 0 26 23 18)
                   (emit-ext 23 23 23 8)
                   (emit-eor 23 23 26)
                   (emit-pmull 0 26 23 18)
                   (emit-ext 23 23 23 8)
                   (emit-eor dst 23 26)
                   (emit-eor dst dst 25))
                 (emit-gf-mul (dst a b)
                   (emit-schoolbook-acc t a b)
                   (emit-reduce dst))
                 (emit-ghash-4-stage (stage keep-ct-p)
                   ;; Staged 4-block GHASH of v4..v7 with H^4..H^1 (v22..v19) into v16 (Y).
                   ;; When KEEP-CT-P is true (decrypt), bswap into v28 so v4..v7 stay in wire order.
                   (case stage
                     (0
                      (emit-bswap128 28 4)
                      (emit-eor 28 28 16)
                      (emit-schoolbook-acc t 28 22))
                     (1
                      (emit-bswap128 (if keep-ct-p 28 5) 5)
                      (emit-schoolbook-acc nil (if keep-ct-p 28 5) 21))
                     (2
                      (emit-bswap128 (if keep-ct-p 28 6) 6)
                      (emit-schoolbook-acc nil (if keep-ct-p 28 6) 20))
                     (3
                      (emit-bswap128 (if keep-ct-p 28 7) 7)
                      (emit-schoolbook-acc nil (if keep-ct-p 28 7) 19))
                     (4
                      (emit-reduce 16)))))
          ;; Prologue: zero-extend blocks (w1 -> x1), v16 = Y = 0, v17 = 0
          (emit (enc 'add-addsub-imm-32 :rd 1 :rn 1 :imm12 0 :sh 0))
          (emit (enc 'movi-advsimd :q 1 :op 0 :cmode 0 :a 0 :b 0 :c 0 :d 0 :e 0 :f 0 :g 0 :h 0 :rd 16))
          (emit (enc 'movi-advsimd :q 1 :op 0 :cmode 0 :a 0 :b 0 :c 0 :d 0 :e 0 :f 0 :g 0 :h 0 :rd 17))
          (let ((cbz-zero n))
            (emit 0) ; patched to CBZ x1 -> epilogue-store
            ;; Build v18 = POLY_RED [#xC200000000000000, #xC200000000000000]
            (emit (enc 'movz-64 :hw 3 :imm16 #xC200 :rd 7))
            (emit (enc 'ins-advsimd-gen :rd 18 :rn 7 :imm5 #b01000))
            (emit (enc 'ins-advsimd-gen :rd 18 :rn 7 :imm5 #b11000))
            ;; Compute H = AES_K(0^128) into v0
            (emit (enc 'movi-advsimd :q 1 :op 0 :cmode 0 :a 0 :b 0 :c 0 :d 0 :e 0 :f 0 :g 0 :h 0 :rd 0))
            (dotimes (r (- nr 1))
              (emit-ldq 23 2 r)
              (emit (enc aese-name :rd 0 :rn 23))
              (emit (enc aesmc-name :rd 0 :rn 0)))
            (emit-ldq 23 2 (- nr 1))
            (emit (enc last-name :rd 0 :rn 23))
            (emit-ldq 23 2 nr)
            (emit-eor 0 0 23)
            ;; Convert H -> mul_x_ref(H) in v19 (x7 still holds #xC200000000000000)
            (emit-bswap128 0 0)
            (emit (enc 'umov-advsimd :q 1 :rd 8 :rn 0 :imm5 #b01000)) ; x8 = lo
            (emit (enc 'umov-advsimd :q 1 :rd 9 :rn 0 :imm5 #b11000)) ; x9 = hi
            (emit (enc 'ubfm-64 :n 1 :immr 63 :imms 63 :rn 8 :rd 10)) ; x10 = lo >> 63
            (emit (enc 'orr-log-shift-64 :shift 0 :imm6 1 :rn 10 :rm 9 :rd 10)) ; x10 = (hi<<1)|(lo>>63)
            (emit (enc 'orr-log-shift-64 :shift 0 :imm6 1 :rn 31 :rm 8 :rd 8))  ; x8 = lo << 1
            (emit (enc 'tbz :b5 1 :b40 31 :rt 9 :imm14 4)) ; skip 3 insns if bit 63 of x9 == 0
            (emit (enc 'eor-log-shift-64 :shift 0 :imm6 0 :rn 10 :rm 7 :rd 10)) ; x10 ^= #xC200...
            (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 9))
            (emit (enc 'eor-log-shift-64 :shift 0 :imm6 0 :rn 8 :rm 9 :rd 8))   ; x8 ^= 1
            (emit (enc 'ins-advsimd-gen :rd 19 :rn 8 :imm5 #b01000))
            (emit (enc 'ins-advsimd-gen :rd 19 :rn 10 :imm5 #b11000))
            ;; Unpack initial 16-byte big-endian counter from [x3]:
            ;;   x4 = bytes[0..7] (wire), x5 = bytes[8..11] (wire, zero-ext), w6 = BE counter
            (emit (enc 'ldr-64-uimm :rt 4 :rn 3 :imm12 0))
            (emit (enc 'ldr-64-uimm :rt 5 :rn 3 :imm12 1))
            (emit (enc 'ubfm-64 :n 1 :immr 32 :imms 63 :rn 5 :rd 6))
            (emit (enc 'rev-32 :rd 6 :rn 6))
            (emit (enc 'add-addsub-imm-32 :rd 5 :rn 5 :imm12 0 :sh 0))
            ;; Main 4-block stitched path when blocks >= 4
            (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
            (let ((blo-tail n))
              (emit 0) ; patched to B.LO -> tail-check
              ;; Derive H^2, H^3, H^4 in v20, v21, v22
              (emit-gf-mul 20 19 19)
              (emit-gf-mul 21 20 19)
              (emit-gf-mul 22 20 20)
              (if encrypt
                  (progn
                    ;; ENCRYPT PRIME: first 4 blocks -> store & keep ciphertext in v4..v7
                    (dotimes (j 4) (emit-counter-block j))
                    (dotimes (r (- nr 1))
                      (emit-ldq 23 2 r)
                      (dotimes (j 4)
                        (emit (enc aese-name :rd j :rn 23))
                        (emit (enc aesmc-name :rd j :rn j))))
                    (emit-ldq 23 2 (- nr 1))
                    (dotimes (j 4) (emit (enc last-name :rd j :rn 23)))
                    (emit-ldq 23 2 nr)
                    (dotimes (j 4)
                      (emit-eor j j 23)
                      (emit-ldq (+ 4 j) 0 j)
                      (emit-eor (+ 4 j) (+ 4 j) j)
                      (emit-stq (+ 4 j) 0 j))
                    (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 64 :sh 0))
                    (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 4 :sh 0))
                    ;; Stitched encrypt loop: AES(next 4 in v0..v3) interleaved with GHASH(prev 4 in v4..v7)
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
                    (let ((blo-drain n))
                      (emit 0) ; B.LO -> drain
                      (let ((stitched-loop n))
                        (dotimes (j 4) (emit-counter-block j))
                        (dotimes (r (- nr 1))
                          ;; Note: emit-ghash-4-stage uses v23..v25 across stages 0..4,
                          ;; so load round key into v27 during rounds 0..4 and v23 after!
                          (let ((rk-v (if (<= r 4) 27 23)))
                            (emit-ldq rk-v 2 r)
                            (dotimes (j 4)
                              (emit (enc aese-name :rd j :rn rk-v))
                              (emit (enc aesmc-name :rd j :rn j)))
                            (when (<= r 4) (emit-ghash-4-stage r nil))))
                        (emit-ldq 23 2 (- nr 1))
                        (dotimes (j 4) (emit (enc last-name :rd j :rn 23)))
                        (emit-ldq 23 2 nr)
                        (dotimes (j 4)
                          (emit-eor j j 23)
                          (emit-ldq (+ 4 j) 0 j)
                          (emit-eor (+ 4 j) (+ 4 j) j)
                          (emit-stq (+ 4 j) 0 j))
                        (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 64 :sh 0))
                        (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 4 :sh 0))
                        (dotimes (p pad-words) (declare (ignore p)) (emit (enc 'hint :crm 0 :op2 0)))
                        (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
                        (let ((bpos n))
                          (emit 0)
                          (patch-bcond bpos stitched-loop 2))) ; B.HS
                      (patch-bcond blo-drain n 3))             ; B.LO
                    ;; ENCRYPT DRAIN: GHASH final 4 ciphertext blocks in v4..v7
                    (dotimes (st 5) (emit-ghash-4-stage st nil)))
                  ;; DECRYPT STITCHED LOOP: zero prime/drain, keep wire-order CT in v4..v7
                  (let ((stitched-loop n))
                    (dotimes (j 4) (emit-ldq (+ 4 j) 0 j))
                    (dotimes (j 4) (emit-counter-block j))
                    (dotimes (r (- nr 1))
                      (let ((rk-v (if (<= r 4) 27 23)))
                        (emit-ldq rk-v 2 r)
                        (dotimes (j 4)
                          (emit (enc aese-name :rd j :rn rk-v))
                          (emit (enc aesmc-name :rd j :rn j)))
                        (when (<= r 4) (emit-ghash-4-stage r t))))
                    (emit-ldq 23 2 (- nr 1))
                    (dotimes (j 4) (emit (enc last-name :rd j :rn 23)))
                    (emit-ldq 23 2 nr)
                    (dotimes (j 4)
                      (emit-eor j j 23)
                      (emit-eor j j (+ 4 j))
                      (emit-stq j 0 j))
                    (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 64 :sh 0))
                    (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 4 :sh 0))
                    (dotimes (p pad-words) (declare (ignore p)) (emit (enc 'hint :crm 0 :op2 0)))
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 1 :imm12 4 :sh 0))
                    (let ((bpos n))
                      (emit 0)
                      (patch-bcond bpos stitched-loop 2)))) ; B.HS
              (patch-bcond blo-tail n 3))                   ; B.LO
            ;; 1-block stitched tail loop (0..3 blocks)
            (let ((cbz-done n))
              (emit 0) ; CBZ x1 -> bswap-store
              (let ((tail-loop n))
                (emit-counter-block 0)
                (dotimes (r (- nr 1))
                  (emit-ldq 23 2 r)
                  (emit (enc aese-name :rd 0 :rn 23))
                  (emit (enc aesmc-name :rd 0 :rn 0)))
                (emit-ldq 23 2 (- nr 1))
                (emit (enc last-name :rd 0 :rn 23))
                (emit-ldq 23 2 nr)
                (emit-eor 0 0 23)
                (emit-ldq 4 0 0)
                (if encrypt
                    (progn (emit-eor 4 4 0) (emit-stq 4 0 0))
                    (progn (emit-eor 0 0 4) (emit-stq 0 0 0)))
                ;; GHASH 1 ciphertext block in v4 into v16 using v19 = H^1
                (emit-bswap128 4 4)
                (emit-eor 4 4 16)
                (emit-gf-mul 16 4 19)
                (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 16 :sh 0))
                (emit (enc 'subs-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0))
                (let ((bpos n))
                  (emit 0)
                  (patch-bcond bpos tail-loop 1))) ; B.NE
              (setf (aref words cbz-done)
                    (enc 'cbz-64 :rt 1 :imm19 (ldb (byte 19 0) (- n cbz-done)))))
            ;; Byte-swap Y (v16) back to big-endian
            (emit-bswap128 16 16)
            (setf (aref words cbz-zero)
                  (enc 'cbz-64 :rt 1 :imm19 (ldb (byte 19 0) (- n cbz-zero)))))
          ;; Epilogue: store 16-byte big-endian Y into [x3] and return
          (emit-stq 16 3 0)
          (emit (enc 'ret :rn 30)))
        (multiple-value-bind (bytes len) (a64-gcm-words-to-bytes words n)
          (values bytes len req 4 (* 4 pad-words)))))))
