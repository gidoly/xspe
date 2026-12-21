;; The a9 model (src/isa/a32/model/a9.lisp): what the Cortex-A9's ARMv7-A
;; does not have is UNDEFINED, decoding as no instruction (the words
;; llvm-mc gave with --triple=armv8a, as the program would hold them), and
;; what it has runs as on the a57; tdefs.lisp says how the cases are made.
(in-package :isa.a32)

;;; ---- the integer set and CP15
(setr 1 7) (setr 2 2) (setr 0 #x55)
;; sdiv r0, r1, r2: no hardware divide
(run #xE710F211 nil)
(want "sdiv r0, r1, r2: undefined" (exc) +exc-illegal+)
(want "  r0 kept" (rr 0) #x55)
;; udiv r0, r1, r2 (T32)
(run-t '(#xFBB1 #xF0F2) nil)
(want "udiv r0, r1, r2 (T32): undefined" (exc) +exc-illegal+)
;; sevl: ARMv7's unallocated hint, a NOP
(run #xE320F005 'sevl-a1)
(want "sevl: a NOP" (exc) 0)
;; lda r0, [r1] (ARMv8)
(setr 1 #x2000)
(run #xE1910C9F nil)
(want "lda r0, [r1]: undefined" (exc) +exc-illegal+)
;; ldaex r0, [r1] (ARMv8)
(run #xE1910E9F nil)
(want "ldaex r0, [r1]: undefined" (exc) +exc-illegal+)
;; ldrex r0, [r1]; strex r2, r3, [r1]: ARMv7's
(wmem #x2000 7) (setr 3 9)
(run #xE1910F9F 'ldrex-a1)
(run #xE1812F93 'strex-a1)
(want "ldrex; strex r2, r3, [r1]: r2 = 0" (rr 2) 0)
(want "  the word" (rmem #x2000) 9)
;; mrc p15, 0, r0, c14, c0, 0: CNTFRQ, no generic timer
(run #xEE1E0F10 'mrc-a1)
(want "mrc p15, 0, r0, c14, c0, 0: undefined" (exc) +exc-illegal+)
;; mrrc p15, 1, r0, r1, c14: CNTVCT
(run #xEC510F1E 'mrrc-a1)
(want "mrrc p15, 1, r0, r1, c14: undefined" (exc) +exc-illegal+)
;; mrc p15, 0, r0, c13, c0, 3: TPIDRURO, as on the a57
(setf (arm-tpidruro *cpu*) #x81000000)
(run #xEE1D0F70 'mrc-a1)
(want "mrc p15, 0, r0, c13, c0, 3: TPIDRURO" (rr 0) #x81000000)

;;; ---- the VFP: VFPv3 with the half-precision conversions
(setf (arm-fpscr *cpu*) 0) (sets 1 #x3FC00000) (sets 2 #x40100000)
;; vadd.f32 s0, s1, s2
(run #xEE300A81 'vadd-f-a2)
(want "vadd.f32 s0, s1, s2: 3.75" (ss 0) #x40700000)
;; vfma.f32 s0, s1, s2: VFPv4
(run #xEEA00A81 nil)
(want "vfma.f32 s0, s1, s2: undefined" (exc) +exc-illegal+)
;; vcvtb.f32.f16 s0, s1: the half-precision extension
(sets 1 #x3C00)
(run #xEEB20A60 'vcvtb-a1)
(want "vcvtb.f32.f16 s0, s1: 1.0" (ss 0) #x3F800000)
;; vcvtb.f64.f16 d0, s1: ARMv8
(run #xEEB20B60 'vcvtb-a1)
(want "vcvtb.f64.f16 d0, s1: undefined" (exc) +exc-illegal+)
;; vseleq.f32 s0, s1, s2, vrintm.f32 s0, s1, vmaxnm.f32 s0, s1, s2: ARMv8,
;; whose words are VMLA's, VCVT's with cond 1111 here
(run #xFE000A81 :any)
(want "vseleq.f32 s0, s1, s2: undefined" (exc) +exc-illegal+)
(run #xFEBB0A60 :any)
(want "vrintm.f32 s0, s1: undefined" (exc) +exc-illegal+)
(run #xFE800A81 :any)
(want "vmaxnm.f32 s0, s1, s2: undefined" (exc) +exc-illegal+)

;; vmsr fpscr, r0: Len and Stride kept, then the short vectors' instructions UNDEFINED
(setr 0 #xFFFFFFFF)
(run #xEEE10A10 'vmsr-a1)
(want "vmsr fpscr, r0: the a9's bits" (fpscr) #xFFF7009F)
(run #xEE300A81 'vadd-f-a2)
(want "vadd.f32 s0, s1, s2 with Len 7: undefined" (exc) +exc-illegal+)
(setr 0 0)
(run #xEEE10A10 'vmsr-a1)
(run #xEE300A81 'vadd-f-a2)
(want "vadd.f32 s0, s1, s2 with Len 0" (exc) 0)

;;; ---- Advanced SIMD and the optional features
(setf (arm-fpscr *cpu*) 0)
;; vrecps.f32 d0, d1, d2 of (1 + 2^-12)^2: ARMv7 rounds the product to 1 + 2^-11, then 2 - p
(setd 1 #x3F8008003F800800) (setd 2 #x3F8008003F800800)
(run #xF2010F12 'vrecps-a1)
(want "vrecps.f32 d0, d1, d2: the product rounded" (dd 0) #x3F7FE0003F7FE000)
;; vfma.f32 d0, d1, d2 (Advanced SIMD): VFPv4
(run #xF2010C12 nil)
(want "vfma.f32 d0, d1, d2: undefined" (exc) +exc-illegal+)
;; vmaxnm.f32 d0, d1, d2: ARMv8
(run #xF3010F12 :any)
(want "vmaxnm.f32 d0, d1, d2: undefined" (exc) +exc-illegal+)
;; crc32b r0, r1, r2; aese.8 q0, q1; vmull.p64 q0, d2, d3: no CRC32, no crypto
(run #xE1010042 :any)
(want "crc32b r0, r1, r2: undefined" (exc) +exc-illegal+)
(run #xF3B00302 :any)
(want "aese.8 q0, q1: undefined" (exc) +exc-illegal+)
(run #xF2A20E03 'vmul-i-a2)
(want "vmull.p64 q0, d2, d3: undefined" (exc) +exc-illegal+)

(finish)
