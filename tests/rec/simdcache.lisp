;;;; simdcache.lisp - Host-neutral block-level 128-bit/64-bit vector & FP register cache tests:
;;;;   1. Bit-identical parity vs interpreter on back-to-back 128-bit SIMD chains (load/add/mul/sub/eor/store)
;;;;   2. Measurable host vector memory load/store reduction (*rec-vc-on* = 1 vs 0) + cache hit verification
;;;;   3. Back-to-back 64-bit & 32-bit scalar FP & FMA chains (FADD/FMUL/FMADD/FSUB, upper-lane zeroing)
;;;;   4. Mixed 128-bit / 64-bit sub-width & scalar lane extract/insert (UMOV/INS) coherence
;;;;   5. Heavy vector register pressure (12 distinct V regs -> LRU dirty eviction parity)
;;;;   6. FastMem mid-block fault precision with 8 dirty vector registers across fault boundary
;;;;   7. Diamond if/else/join with live dirty vector registers on both fall-through and taken arms
;;;;   8. Self-loop SIMD accumulation parity across 16 iterations
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +sc-org+  #x8000000 "code base")
  (defconstant +sc-data+ #x9000000 "mapped data base")
  (defconstant +sc-oob+  #x0080000009000000 "out-of-range FastMem fault address"))
(defconstant +sc-none+ #xFFFFFFFFFFFFFFFF "no stop address")

(defmacro define-sc-progs ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let (;; Prog 1: High-pressure 128-bit SIMD chain across 20 distinct vector registers (V0..V19).
          ;; V0..V13 fill the static alias slots (<= 14 on 16-vscratch hosts), while V14..V19 are
          ;; used back-to-back in pairs so they exercise dynamic LRU cache hits, write-first
          ;; allocation, and measurable host vector load/store reduction on every host ABI.
          (p1 (list
                (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 0 :rn 1 :imm12 0)
                (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 1 :rn 1 :imm12 1)
                (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 2 :rn 1 :imm12 2)
                (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 3 :rn 1 :imm12 3)
                ;; Make V0..V13 hot (>= 3 touches each) so they claim static alias slots
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 4 :rn 0 :rm 1)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 5 :rn 1 :rm 2)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 6 :rn 2 :rm 3)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 7 :rn 3 :rm 4)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 8 :rn 4 :rm 5)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 9 :rn 5 :rm 6)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 10 :rn 6 :rm 7)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 11 :rn 7 :rm 8)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 12 :rn 8 :rm 9)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 13 :rn 9 :rm 10)
                (w 'isa.a64::eor-advsimd :q 1 :rd 10 :rn 10 :rm 11)
                (w 'isa.a64::eor-advsimd :q 1 :rd 11 :rn 11 :rm 12)
                (w 'isa.a64::eor-advsimd :q 1 :rd 12 :rn 12 :rm 13)
                (w 'isa.a64::eor-advsimd :q 1 :rd 13 :rn 13 :rm 4)
                ;; Back-to-back chains on V14..V19 (beyond static alias budget -> dynamic LRU cache!)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 0 :rm 1)
                (w 'isa.a64::mul-advsimd-vec :q 1 :size 2 :rd 14 :rn 14 :rm 2)
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 15 :rn 14 :rm 3)
                (w 'isa.a64::eor-advsimd :q 1 :rd 15 :rn 15 :rm 14)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 16 :rn 15 :rm 4)
                (w 'isa.a64::mul-advsimd-vec :q 1 :size 2 :rd 16 :rn 16 :rm 5)
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 17 :rn 16 :rm 6)
                (w 'isa.a64::eor-advsimd :q 1 :rd 17 :rn 17 :rm 16)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 18 :rn 17 :rm 7)
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 19 :rn 18 :rm 8)
                (w 'isa.a64::eor-advsimd :q 1 :rd 0 :rn 18 :rm 19)
                (w 'isa.a64::str-v-q-uimm :size 0 :rt 0 :rn 2 :imm12 0)
                (w 'isa.a64::str-v-q-uimm :size 0 :rt 19 :rn 2 :imm12 1)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 2: Back-to-back 64-bit & 32-bit scalar FP & FMA chains (verifies upper-lane zeroing)
          (p2 (list
                (w 'isa.a64::fadd-float :ftype 1 :rd 4 :rn 0 :rm 1)
                (w 'isa.a64::fmul-float :ftype 1 :rd 5 :rn 4 :rm 2)
                (w 'isa.a64::fmadd-float :ftype 1 :rd 6 :rn 5 :rm 3 :ra 4)
                (w 'isa.a64::fsub-float :ftype 1 :rd 7 :rn 6 :rm 1)
                (w 'isa.a64::fmadd-float :ftype 1 :rd 4 :rn 7 :rm 2 :ra 5)
                (w 'isa.a64::fadd-float :ftype 0 :rd 8 :rn 0 :rm 1)
                (w 'isa.a64::fmul-float :ftype 0 :rd 9 :rn 8 :rm 2)
                (w 'isa.a64::fmadd-float :ftype 0 :rd 10 :rn 9 :rm 3 :ra 8)
                (w 'isa.a64::fsub-float :ftype 0 :rd 11 :rn 10 :rm 9)
                (w 'isa.a64::fadd-advsimd :q 1 :sz 0 :rd 12 :rn 0 :rm 1)
                (w 'isa.a64::fmul-advsimd-vec :q 1 :sz 0 :rd 13 :rn 12 :rm 2)
                (w 'isa.a64::fadd-advsimd :q 1 :sz 1 :rd 14 :rn 4 :rm 6)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 3: Mixed 128-bit, 64-bit sub-width (Q=0), and scalar lane extract/insert (UMOV/INS)
          ;; with > 14 vector regs (V0..V13 static aliases, V14..V17 dynamic LRU cache)
          (p3 (list
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 4 :rn 0 :rm 1)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 5 :rn 1 :rm 2)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 6 :rn 2 :rm 3)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 7 :rn 3 :rm 4)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 8 :rn 4 :rm 5)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 9 :rn 5 :rm 6)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 10 :rn 6 :rm 7)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 11 :rn 7 :rm 8)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 12 :rn 8 :rm 9)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 13 :rn 9 :rm 10)
                (w 'isa.a64::eor-advsimd :q 1 :rd 10 :rn 10 :rm 11)
                (w 'isa.a64::eor-advsimd :q 1 :rd 11 :rn 11 :rm 12)
                (w 'isa.a64::eor-advsimd :q 1 :rd 12 :rn 12 :rm 13)
                (w 'isa.a64::eor-advsimd :q 1 :rd 13 :rn 13 :rm 0)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 0 :rm 1) ; 128b write V14 (dynamic)
                (w 'isa.a64::umov-advsimd :q 1 :imm5 #b11000 :rd 4 :rn 14)            ; X4 = V14.D[1]
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 #x123 :sh 0)
                (w 'isa.a64::ins-advsimd-gen :imm5 #b01100 :rd 14 :rn 4)              ; V14.S[1] = W4
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 16 :rn 14 :rm 3) ; 128b read V14
                (w 'isa.a64::add-advsimd-single-simd :q 0 :size 2 :rd 15 :rn 16 :rm 3) ; 64b write V15 (clears upper 64b)
                (w 'isa.a64::eor-advsimd :q 1 :rd 17 :rn 15 :rm 16)                    ; 128b read V15
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 4: Heavy LRU eviction pressure across 22 distinct vector registers (V0..V21)
          (p4 (list
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 4 :rn 0 :rm 1)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 5 :rn 1 :rm 2)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 6 :rn 2 :rm 3)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 7 :rn 3 :rm 4)
                (w 'isa.a64::eor-advsimd :q 1 :rd 8 :rn 4 :rm 5)
                (w 'isa.a64::eor-advsimd :q 1 :rd 9 :rn 5 :rm 6)
                (w 'isa.a64::eor-advsimd :q 1 :rd 10 :rn 6 :rm 7)
                (w 'isa.a64::eor-advsimd :q 1 :rd 11 :rn 7 :rm 8)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 12 :rn 8 :rm 9)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 13 :rn 9 :rm 10)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 10 :rm 11)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 15 :rn 11 :rm 12)
                (w 'isa.a64::eor-advsimd :q 1 :rd 16 :rn 12 :rm 13)
                (w 'isa.a64::eor-advsimd :q 1 :rd 17 :rn 13 :rm 14)
                (w 'isa.a64::eor-advsimd :q 1 :rd 18 :rn 14 :rm 15)
                (w 'isa.a64::eor-advsimd :q 1 :rd 19 :rn 15 :rm 16)
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 20 :rn 16 :rm 17)
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 21 :rn 18 :rm 19)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 16 :rn 16 :rm 20)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 17 :rn 17 :rm 21)
                (w 'isa.a64::eor-advsimd :q 1 :rd 18 :rn 18 :rm 16)
                (w 'isa.a64::eor-advsimd :q 1 :rd 19 :rn 19 :rm 17)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 20 :rn 20 :rm 18)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 21 :rn 21 :rm 19)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 5: FastMem mid-block fault with > 14 dirty vector registers (V0..V13 static + V14..V17 dynamic)
          (p5 (list
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 4 :rn 0 :rm 1)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 5 :rn 1 :rm 2)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 6 :rn 2 :rm 3)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 7 :rn 3 :rm 4)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 8 :rn 4 :rm 5)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 9 :rn 5 :rm 6)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 10 :rn 6 :rm 7)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 11 :rn 7 :rm 8)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 12 :rn 8 :rm 9)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 13 :rn 9 :rm 10)
                (w 'isa.a64::eor-advsimd :q 1 :rd 10 :rn 10 :rm 11)
                (w 'isa.a64::eor-advsimd :q 1 :rd 11 :rn 11 :rm 12)
                (w 'isa.a64::eor-advsimd :q 1 :rd 12 :rn 12 :rm 13)
                (w 'isa.a64::eor-advsimd :q 1 :rd 13 :rn 13 :rm 0)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 0 :rm 2)
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 15 :rn 1 :rm 3)
                (w 'isa.a64::eor-advsimd :q 1 :rd 16 :rn 14 :rm 15)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 17 :rn 16 :rm 3)
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 2)                       ; FAULT: [x1 + 16]
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 0 :rn 14 :rm 17)
                (w 'isa.a64::eor-advsimd :q 1 :rd 4 :rn 15 :rm 16)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 6: Diamond if/else/join with > 14 dirty vector registers (V0..V13 static + V14..V17 dynamic)
          (p6 (list
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 4 :rn 0 :rm 1)   ; 0 Head
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 5 :rn 1 :rm 2)   ; 1
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 6 :rn 2 :rm 3)   ; 2
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 7 :rn 3 :rm 4)   ; 3
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 8 :rn 4 :rm 5)   ; 4
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 9 :rn 5 :rm 6)   ; 5
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 10 :rn 6 :rm 7)  ; 6
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 11 :rn 7 :rm 8)  ; 7
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 12 :rn 8 :rm 9)  ; 8
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 13 :rn 9 :rm 10) ; 9
                (w 'isa.a64::eor-advsimd :q 1 :rd 10 :rn 10 :rm 11)                    ; 10
                (w 'isa.a64::eor-advsimd :q 1 :rd 11 :rn 11 :rm 12)                    ; 11
                (w 'isa.a64::eor-advsimd :q 1 :rd 12 :rn 12 :rm 13)                    ; 12
                (w 'isa.a64::eor-advsimd :q 1 :rd 13 :rn 13 :rm 0)                     ; 13
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 0 :rm 1)  ; 14 Head dynamic V14
                (w 'isa.a64::eor-advsimd :q 1 :rd 15 :rn 2 :rm 3)                      ; 15 Head dynamic V15
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 16 :rn 14 :rm 15); 16 Head dynamic V16
                (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 17 21 19))                       ; 17 if x0 != 0 -> Else (21)
                ;; Arm [18..20]
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 14 :rm 16); 18
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 17 :rn 15 :rm 0) ; 19
                (w 'isa.a64::b-uncond :imm26 (rel 20 23 26))                            ; 20 -> Join (23)
                ;; Else [21..22]
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 14 :rm 15); 21
                (w 'isa.a64::eor-advsimd :q 1 :rd 17 :rn 16 :rm 1)                     ; 22
                ;; Join [23..25]
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 0 :rn 14 :rm 17) ; 23
                (w 'isa.a64::eor-advsimd :q 1 :rd 1 :rn 0 :rm 16)                      ; 24
                (w 'isa.a64::brk :imm16 0)))                                           ; 25
          ;; Prog 7: Self-loop with 18-register SIMD accumulation (V0..V13 static + V14..V17 dynamic, 16 iterations)
          (p7 (list
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 4 :rn 4 :rm 0)   ; 0 loop
                (w 'isa.a64::eor-advsimd :q 1 :rd 5 :rn 5 :rm 4)                       ; 1
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 6 :rn 6 :rm 5)   ; 2
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 7 :rn 7 :rm 6)   ; 3
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 8 :rn 8 :rm 7)   ; 4
                (w 'isa.a64::eor-advsimd :q 1 :rd 9 :rn 9 :rm 8)                       ; 5
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 10 :rn 10 :rm 9) ; 6
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 11 :rn 11 :rm 10); 7
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 12 :rn 12 :rm 11); 8
                (w 'isa.a64::eor-advsimd :q 1 :rd 13 :rn 13 :rm 12)                    ; 9
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 14 :rm 13); 10 dynamic V14
                (w 'isa.a64::eor-advsimd :q 1 :rd 15 :rn 15 :rm 14)                    ; 11 dynamic V15
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 16 :rn 16 :rm 15); 12 dynamic V16
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 17 :rn 17 :rm 16); 13 dynamic V17
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 0 :rn 0 :rm 1)   ; 14
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 2 :rn 2 :rm 3)   ; 15
                (w 'isa.a64::eor-advsimd :q 1 :rd 1 :rn 1 :rm 2)                       ; 16
                (w 'isa.a64::eor-advsimd :q 1 :rd 3 :rn 3 :rm 0)                       ; 17
                (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)             ; 18
                (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 19 0 19))                       ; 19
                (w 'isa.a64::brk :imm16 0)))                                           ; 20
          ;; Prog 8: Regression test for rec-vslot-want eviction + adopt-p pinned dynamic slot
          ;; (V0..V13 fill static aliases; 3-input MLA/FMLA/FMADD overwrite cached dynamic V14..V19)
          (p8 (list
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 4 :rn 0 :rm 1)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 5 :rn 1 :rm 2)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 6 :rn 2 :rm 3)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 7 :rn 3 :rm 4)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 8 :rn 4 :rm 5)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 9 :rn 5 :rm 6)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 10 :rn 6 :rm 7)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 11 :rn 7 :rm 8)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 12 :rn 8 :rm 9)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 13 :rn 9 :rm 10)
                (w 'isa.a64::eor-advsimd :q 1 :rd 10 :rn 10 :rm 11)
                (w 'isa.a64::eor-advsimd :q 1 :rd 11 :rn 11 :rm 12)
                (w 'isa.a64::eor-advsimd :q 1 :rd 12 :rn 12 :rm 13)
                (w 'isa.a64::eor-advsimd :q 1 :rd 13 :rn 13 :rm 0)
                ;; Seed dynamic V14, V15 then overwrite via 3-input ops reading uncached V16..V19
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 0 :rm 1)
                (w 'isa.a64::sub-advsimd-single-simd :q 1 :size 2 :rd 15 :rn 2 :rm 3)
                (w 'isa.a64::mla-advsimd-vec :q 1 :size 2 :rd 14 :rn 16 :rm 17)
                (w 'isa.a64::mla-advsimd-vec :q 1 :size 2 :rd 15 :rn 18 :rm 19)
                (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rd 14 :rn 18 :rm 19)
                (w 'isa.a64::fmla-advsimd-vec :q 1 :sz 0 :rd 15 :rn 16 :rm 17)
                (w 'isa.a64::fmadd-float :ftype 1 :rd 14 :rn 16 :rm 17 :ra 18)
                (w 'isa.a64::eor-advsimd :q 1 :rd 15 :rn 14 :rm 19)
                (w 'isa.a64::brk :imm16 0))))
      `(progn
         ,@(loop for (sym lst) in (list (list '*sc-p1* p1) (list '*sc-p2* p2) (list '*sc-p3* p3)
                                        (list '*sc-p4* p4) (list '*sc-p5* p5) (list '*sc-p6* p6)
                                        (list '*sc-p7* p7) (list '*sc-p8* p8))
                 append `((declaim (type (simple-array u32 (,(length lst))) ,sym))
                          (defparameter ,sym
                            (make-array ,(length lst) :element-type 'u32 :initial-contents ',lst))))))))

(define-sc-progs)

(declaim (type a64 *sc-a* *sc-b*))
(defparameter *sc-a* (make-a64))
(defparameter *sc-b* (make-a64))

(defun sc-seed-cpu (cpu pc)
  (declare (type a64 cpu) (type u64 pc))
  (dotimes (i 32)
    (setf (aref (a64-x cpu) i) (wrap 64 (+ #x1000 (* i #x1111)))
          (aref (a64-v cpu) i)
          (logior (the (unsigned-byte 128) (wrap 64 (+ #x3FF0000000000000 (* i #x0008000000000001))))
                  (ash (the (unsigned-byte 128) (wrap 64 (+ #x4000000000000000 (* i #x0004000000000003)))) 64))))
  ;; Seed V0..V3 with clean finite IEEE f64/f32 bit patterns in low lanes and non-zero upper lanes
  (setf (aref (a64-v cpu) 0) (logior #x3FF8000000000000 (ash #xDEADBEEFCAFEBABE 64))  ; 1.5
        (aref (a64-v cpu) 1) (logior #x4004000000000000 (ash #x1122334455667788 64))  ; 2.5
        (aref (a64-v cpu) 2) (logior #x400C000000000000 (ash #x99AABBCCDDEEFF00 64))  ; 3.5
        (aref (a64-v cpu) 3) (logior #x3FE0000000000000 (ash #x0123456789ABCDEF 64))  ; 0.5
        (a64-pc cpu) pc
        (a64-npc cpu) pc
        (a64-nzcv cpu) 0
        (a64-fpcr cpu) 0
        (a64-fpsr cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun sc-same-p (a b)
  (declare (type a64 a b))
  (let ((ok 1))
    (declare (type u8 ok))
    (dotimes (i 32)
      (when (or (/= (aref (a64-x a) i) (aref (a64-x b) i))
                (/= (aref (a64-v a) i) (aref (a64-v b) i)))
        (setq ok 0)))
    (when (or (/= (a64-pc a) (a64-pc b))
              (/= (a64-nzcv a) (a64-nzcv b))
              (/= (a64-exc a) (a64-exc b)))
      (setq ok 0))
    (= ok 1)))

(defmacro sc-load-prog (base words)
  `(dotimes (i (length ,words))
     (host-wmem-write32 (+ ,base (* i 4)) (aref ,words i))))

(defun sc-report (label ok)
  (host-write-string "simdcache: ")
  (host-write-string label)
  (host-write-string (if ok " PASS" " FAIL"))
  (host-newline)
  nil)

(define-entry rec-simdcache-main "main" ()
  (host-wmem-reserve 39)
  ;; Seed data page
  (dotimes (k 16)
    (host-wmem-write64 (+ +sc-data+ (* k 8)) (wrap 64 (+ #x0102030405060708 (* k #x1111111111111111)))))

  ;; Test 1: 128-bit SIMD chain parity + spill reduction (*rec-vc-on* = 1 vs 0)
  (let ((pc +sc-org+) (off-io 0) (on-io 0) (on-hits 0) (ok-parity nil))
    (declare (type u64 pc off-io on-io on-hits))
    (sc-load-prog pc *sc-p1*)
    ;; Interpreter reference
    (sc-seed-cpu *sc-a* pc)
    (setf (aref (a64-x *sc-a*) 1) +sc-data+ (aref (a64-x *sc-a*) 2) (+ +sc-data+ #x100))
    (let ((na (a64-run *sc-a* +sc-none+ 200))
          (ma0 (host-wmem-read64 (+ +sc-data+ #x100)))
          (ma1 (host-wmem-read64 (+ +sc-data+ #x108)))
          (ma2 (host-wmem-read64 (+ +sc-data+ #x110)))
          (ma3 (host-wmem-read64 (+ +sc-data+ #x118))))
      ;; Measure baseline with dynamic vector cache OFF
      (setq *rec-vc-on* 0 *rec-vctx-loads* 0 *rec-vctx-stores* 0 *rec-vc-hits* 0)
      (rec-reset)
      (sc-seed-cpu *sc-b* pc)
      (setf (aref (a64-x *sc-b*) 1) +sc-data+ (aref (a64-x *sc-b*) 2) (+ +sc-data+ #x100))
      (rec-run *sc-b* +sc-none+ 200)
      (setq off-io (+ *rec-vctx-loads* *rec-vctx-stores*))
      ;; Measure with dynamic vector cache ON
      (setq *rec-vc-on* 1 *rec-vctx-loads* 0 *rec-vctx-stores* 0 *rec-vc-hits* 0)
      (rec-reset)
      (host-wmem-write64 (+ +sc-data+ #x100) 0)
      (host-wmem-write64 (+ +sc-data+ #x108) 0)
      (host-wmem-write64 (+ +sc-data+ #x110) 0)
      (host-wmem-write64 (+ +sc-data+ #x118) 0)
      (sc-seed-cpu *sc-b* pc)
      (setf (aref (a64-x *sc-b*) 1) +sc-data+ (aref (a64-x *sc-b*) 2) (+ +sc-data+ #x100))
      (let ((nb (rec-run *sc-b* +sc-none+ 200))
            (mb0 (host-wmem-read64 (+ +sc-data+ #x100)))
            (mb1 (host-wmem-read64 (+ +sc-data+ #x108)))
            (mb2 (host-wmem-read64 (+ +sc-data+ #x110)))
            (mb3 (host-wmem-read64 (+ +sc-data+ #x118))))
        (setq on-io (+ *rec-vctx-loads* *rec-vctx-stores*)
              on-hits *rec-vc-hits*
              ok-parity (and (= na nb) (sc-same-p *sc-a* *sc-b*)
                             (= ma0 mb0) (= ma1 mb1) (= ma2 mb2) (= ma3 mb3)))))
    (sc-report "v128-chain-parity" ok-parity)
    (sc-report "v128-spill-reduction" (and (< on-io off-io) (> on-hits 0))))

  ;; Test 2: 64-bit & 32-bit scalar FP & FMA chain parity
  (let ((pc (+ +sc-org+ #x100)))
    (declare (type u64 pc))
    (sc-load-prog pc *sc-p2*)
    (rec-reset)
    (sc-seed-cpu *sc-a* pc)
    (sc-seed-cpu *sc-b* pc)
    (let ((na (a64-run *sc-a* +sc-none+ 200))
          (nb (rec-run *sc-b* +sc-none+ 200)))
      (sc-report "fp64-fp32-fma-parity" (and (= na nb) (sc-same-p *sc-a* *sc-b*)))))

  ;; Test 3: Mixed 128-bit / 64-bit sub-width & scalar lane extract/insert (UMOV/INS)
  (let ((pc (+ +sc-org+ #x200)))
    (declare (type u64 pc))
    (sc-load-prog pc *sc-p3*)
    (rec-reset)
    (sc-seed-cpu *sc-a* pc)
    (sc-seed-cpu *sc-b* pc)
    (let ((na (a64-run *sc-a* +sc-none+ 200))
          (nb (rec-run *sc-b* +sc-none+ 200)))
      (sc-report "subwidth-lane-coherence" (and (= na nb) (sc-same-p *sc-a* *sc-b*)))))

  ;; Test 4: Heavy LRU eviction pressure across 12 distinct vector registers
  (let ((pc (+ +sc-org+ #x300)) (off-io 0) (on-io 0) (ev 0) (ok-p nil))
    (declare (type u64 pc off-io on-io ev))
    (sc-load-prog pc *sc-p4*)
    (sc-seed-cpu *sc-a* pc)
    (let ((na (a64-run *sc-a* +sc-none+ 200)))
      (setq *rec-vc-on* 0 *rec-vctx-loads* 0 *rec-vctx-stores* 0 *rec-vc-evicts* 0)
      (rec-reset)
      (sc-seed-cpu *sc-b* pc)
      (rec-run *sc-b* +sc-none+ 200)
      (setq off-io (+ *rec-vctx-loads* *rec-vctx-stores*))
      (setq *rec-vc-on* 1 *rec-vctx-loads* 0 *rec-vctx-stores* 0 *rec-vc-evicts* 0)
      (rec-reset)
      (sc-seed-cpu *sc-b* pc)
      (let ((nb (rec-run *sc-b* +sc-none+ 200)))
        (setq on-io (+ *rec-vctx-loads* *rec-vctx-stores*)
              ev *rec-vc-evicts*
              ok-p (and (= na nb) (sc-same-p *sc-a* *sc-b*)))))
    (sc-report "lru-eviction-parity" (and ok-p (< on-io off-io))))

  ;; Test 5: FastMem mid-block fault with 8 dirty vector registers live
  (let ((pc (+ +sc-org+ #x400)) (f0 *rec-fastmem-faults*))
    (declare (type u64 pc f0))
    (sc-load-prog pc *sc-p5*)
    (rec-reset)
    (sc-seed-cpu *sc-a* pc)
    (setf (aref (a64-x *sc-a*) 1) +sc-oob+)
    (sc-seed-cpu *sc-b* pc)
    (setf (aref (a64-x *sc-b*) 1) +sc-oob+)
    (let ((na (a64-run *sc-a* +sc-none+ 200))
          (nb (rec-run *sc-b* +sc-none+ 200)))
      (sc-report "fastmem-dirty-vcache-fault"
                 (and (= na nb) (sc-same-p *sc-a* *sc-b*) (> *rec-fastmem-faults* f0)))))

  ;; Test 6: Diamond if/else/join with dirty vector registers (both arms)
  (let ((pc (+ +sc-org+ #x500)) (ok-ft nil) (ok-tk nil))
    (declare (type u64 pc))
    (sc-load-prog pc *sc-p6*)
    (rec-reset)
    ;; Fall-through arm (X0 = 0)
    (sc-seed-cpu *sc-a* pc)
    (setf (aref (a64-x *sc-a*) 0) 0)
    (sc-seed-cpu *sc-b* pc)
    (setf (aref (a64-x *sc-b*) 0) 0)
    (let ((na (a64-run *sc-a* +sc-none+ 200))
          (nb (rec-run *sc-b* +sc-none+ 200)))
      (setq ok-ft (and (= na nb) (sc-same-p *sc-a* *sc-b*))))
    ;; Taken arm (X0 = 1)
    (sc-seed-cpu *sc-a* pc)
    (setf (aref (a64-x *sc-a*) 0) 1)
    (sc-seed-cpu *sc-b* pc)
    (setf (aref (a64-x *sc-b*) 0) 1)
    (let ((na (a64-run *sc-a* +sc-none+ 200))
          (nb (rec-run *sc-b* +sc-none+ 200)))
      (setq ok-tk (and (= na nb) (sc-same-p *sc-a* *sc-b*))))
    (sc-report "diamond-both-arms" (and ok-ft ok-tk)))

  ;; Test 7: Self-loop 8-register SIMD accumulation (16 iterations)
  (let ((pc (+ +sc-org+ #x600)))
    (declare (type u64 pc))
    (sc-load-prog pc *sc-p7*)
    (rec-reset)
    (sc-seed-cpu *sc-a* pc)
    (setf (aref (a64-x *sc-a*) 0) 16)
    (sc-seed-cpu *sc-b* pc)
    (setf (aref (a64-x *sc-b*) 0) 16)
    (let ((na (a64-run *sc-a* +sc-none+ 500))
          (nb (rec-run *sc-b* +sc-none+ 500)))
      (sc-report "self-loop-simd-accum" (and (= na nb) (sc-same-p *sc-a* *sc-b*)))))

  ;; Test 8: Regression test for rec-vslot-want eviction + adopt-p pinned dynamic slot
  (let ((pc (+ +sc-org+ #x700)))
    (declare (type u64 pc))
    (sc-load-prog pc *sc-p8*)
    (rec-reset)
    (sc-seed-cpu *sc-a* pc)
    (sc-seed-cpu *sc-b* pc)
    (let ((na (a64-run *sc-a* +sc-none+ 200))
          (nb (rec-run *sc-b* +sc-none+ 200)))
      (sc-report "dynamic-want-adopt-parity" (and (= na nb) (sc-same-p *sc-a* *sc-b*)))))
  0)
