;;;; decomphw.lisp - emit native x86-64 SIMD decompression kernels from core:decomp-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4380): decompression on one host. Wanted: one body for every host, its blocks independent.
;;;;
;;;; Emits System V x86-64 ABI kernels (also callable via sysv_abi on Win64 through
;;;; host-code-run-spans):
;;;;
;;;;   void kernel(const uint8_t *src, uint8_t *dst, const uint8_t *aux,
;;;;               const uint8_t *tbl, uint64_t *state)
;;;;     rdi (7): src    (contiguous compressed input span)
;;;;     rsi (6): dst    (contiguous output span)
;;;;     rdx (2): aux    (optional 3rd span, unused by Inflate)
;;;;     rcx (1): tbl    (8192-byte read-only lookup & shuffle-mask table)
;;;;     r8  (8): state  (16 x u64 in/out cursor & status block)
;;;;
;;;; Every instruction is emitted exclusively through x86-emit / x86-emit-mem using
;;;; DEFINSN forms discovered by core:decomp-plan (VEX AVX/BMI2 or baseline SSSE3).

(in-package :isa.x86)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(x86-decomp-plan-req x86-emit-decomp-inflate))

  ;; Runtime capability bitmask checked by lib:decomp-hw-probe-caps (kind=1):
  ;;   bit 0 (1): SSSE3 (CPUID.1:ECX[9])
  ;;   bit 1 (2): AVX + OSXSAVE + XCR0[2:1]=11b
  ;;   bit 2 (4): BMI2  (CPUID.7.0:EBX[8])
  (defun x86-decomp-plan-req (plan)
    "Compute required runtime CPUID feature bitmask for PLAN."
    (let* ((strat (getf plan :strategy))
           (use-vex (and (consp strat) (getf strat :use-vex)))
           (use-bmi2 (and (consp strat) (getf strat :use-bmi2))))
      (logior 1
              (if use-vex 2 0)
              (if use-bmi2 4 0))))

  (defun x86-decomp-put-rel32 (buf fixup-pos target-pos)
    (let ((rel (wrap 32 (- target-pos (+ fixup-pos 4)))))
      (setf (aref buf fixup-pos)       (ldb (byte 8 0) rel)
            (aref buf (+ fixup-pos 1)) (ldb (byte 8 8) rel)
            (aref buf (+ fixup-pos 2)) (ldb (byte 8 16) rel)
            (aref buf (+ fixup-pos 3)) (ldb (byte 8 24) rel))))

  (defun x86-decomp-put-rel8 (buf fixup-pos target-pos)
    (let ((rel (- target-pos (+ fixup-pos 1))))
      (unless (and (>= rel -128) (<= rel 127))
        (error "x86-decomp-put-rel8 out of range: ~D (from ~D to ~D)" rel fixup-pos target-pos))
      (setf (aref buf fixup-pos) (ldb (byte 8 0) rel))))

  ;;; ---- Inflate fast interior kernel (2-level 9b/8b LUT + branchless refill + BZHI + PSHUFB) ---
  ;;;
  ;;; tbl (8192 B):
  ;;;   [   0..2047]: lfast[512]  x u32 LE (pre-packed 9-bit root litlen LUT):
  ;;;                 lit:   bit31=1 | (sym<<8) | clen
  ;;;                 match: bit30=1 | (lbase<<16) | (clen<<8) | (clen+lex)
  ;;;                 eob:   bit29=1 | clen;  invalid: bit28=1
  ;;;                 sub:   bit27=1 | (sub_word_off<<16) | sub_bits;  unassigned: 0
  ;;;   [2048..3071]: dfast[256]  x u32 LE (pre-packed 8-bit root dist LUT):
  ;;;                 valid: (dbase<<16) | (dclen<<8) | (dclen+dex)  (bit31=0)
  ;;;                 sub:   #xC0000000 | (sub_word_off<<16) | sub_bits
  ;;;                 invalid: #x80000000;  unassigned: 0
  ;;;   [3072..4607]: lsub[384]   x u32 LE (in-kernel 2nd-level litlen subtables)
  ;;;   [4608..6143]: dsub[384]   x u32 LE (in-kernel 2nd-level dist subtables)
  ;;;   [6144..6399]: shuf[16][16] PSHUFB masks for off=1..15
  ;;;   [6400..6415]: step[16] x u8 (9..16)
  ;;;   [6416..6671]: bitmask[32] x u64 LE ((1 << k) - 1, non-BMI2 fallback)
  ;;;
  ;;; state[0]=in_off(in/out), state[1]=in_end_off(in), state[2]=out_off(in/out),
  ;;; state[3]=out_end_off(in), state[4]=bits(in/out), state[5]=nbits(in/out),
  ;;; state[6]=status(out: 0=slow/tail, 1=EOB, 2=invalid stream).
  ;;;
  ;;; 100% zero-overrun exact-length match copies: never writes a single byte past dst + out + len!
  (defun x86-emit-decomp-inflate (plan)
    "Emit a System V x86-64 Inflate fast-interior kernel from PLAN -> (values bytes len req pad)."
    (let* ((strat (getf plan :strategy))
           (use-vex (and (consp strat) (getf strat :use-vex)))
           (use-bmi2 (and (consp strat) (getf strat :use-bmi2)))
           (shuf-name (and (consp strat) (getf strat :shuf-form)))
           (ld16-name (and (consp strat) (getf strat :ld16-form)))
           (st16-name (and (consp strat) (getf strat :st16-form)))
           (ld32-name (and (consp strat) (getf strat :ld32-form)))
           (st32-name (and (consp strat) (getf strat :st32-form)))
           (use-ymm (and use-vex ld32-name st32-name t))
           (shl64-name (and (consp strat) (getf strat :shl64-form)))
           (shr64-name (and (consp strat) (getf strat :shr64-form)))
           (bzhi64-name (and (consp strat) (getf strat :bzhi64-form)))
           (lalign (or (getf plan :loop-align) 32))
           (pad (or (getf plan :pad) 0))
           (req (x86-decomp-plan-req plan))
           (f-shuf (and shuf-name (x86f-index (x86-form-named shuf-name))))
           ;; Always select guaranteed-unaligned MOVDQU / VMOVDQU forms for the chosen vector tier
           (f-ld16 (and ld16-name
                        (x86f-index (x86-form-named
                                      (if use-vex 'vmovdqu.xmm.xmm/m128 'movdqu.xmm.xmm/m128)))))
           (f-st16 (and st16-name
                        (x86f-index (x86-form-named
                                      (if use-vex 'vmovdqu.xmm/m128.xmm 'movdqu.xmm/m128.xmm)))))
           (f-ld32 (and use-ymm (x86f-index (x86-form-named 'vmovdqu.ymm.ymm/m256))))
           (f-st32 (and use-ymm (x86f-index (x86-form-named 'vmovdqu.ymm/m256.ymm))))
           (f-shlx64 (and use-bmi2 shl64-name (x86f-index (x86-form-named shl64-name))))
           (f-shrx64 (and use-bmi2 shr64-name (x86f-index (x86-form-named shr64-name))))
           (f-bzhi64 (and use-bmi2 bzhi64-name (x86f-index (x86-form-named bzhi64-name))))
           (f-vzeroupper (and use-vex (x86f-index (x86-form-named 'vzeroupper))))
           (f-push64 (x86f-index (x86-form-named 'push.r64)))
           (f-pop64 (x86f-index (x86-form-named 'pop.r64)))
           (f-mov64-rr (x86f-index (x86-form-named 'mov.r64.r/m64)))
           (f-mov64-st (x86f-index (x86-form-named 'mov.r/m64.r64)))
           (f-mov64-i32 (x86f-index (x86-form-named 'mov.r/m64.imm32)))
           (f-mov32-rr (x86f-index (x86-form-named 'mov.r32.r/m32)))
           (f-mov32-st (x86f-index (x86-form-named 'mov.r/m32.r32)))
           (f-mov32-i32 (x86f-index (x86-form-named 'mov.r32.imm32)))
           (f-mov16-st (x86f-index (x86-form-named 'mov.r/m16.r16)))
           (f-mov8-st (x86f-index (x86-form-named 'mov.r/m8.r8)))
           (f-movzx8 (x86f-index (x86-form-named 'movzx.r32.r/m8)))
           (f-movzx16 (x86f-index (x86-form-named 'movzx.r32.r/m16)))
           (f-lea64 (x86f-index (x86-form-named 'lea.r64.m)))
           (f-add64-rr (x86f-index (x86-form-named 'add.r64.r/m64)))
           (f-add64-i8 (x86f-index (x86-form-named 'add.r/m64.imm8)))
           (f-sub64-rr (x86f-index (x86-form-named 'sub.r64.r/m64)))
           (f-sub64-i8 (x86f-index (x86-form-named 'sub.r/m64.imm8)))
           (f-sub64-i32 (x86f-index (x86-form-named 'sub.r/m64.imm32)))
           (f-add32-rr (x86f-index (x86-form-named 'add.r32.r/m32)))
           (f-sub32-rr (x86f-index (x86-form-named 'sub.r32.r/m32)))
           (f-sub8-rr (x86f-index (x86-form-named 'sub.r8.r/m8)))
           (f-sub32-i8 (x86f-index (x86-form-named 'sub.r/m32.imm8)))
           (f-and32-i8 (x86f-index (x86-form-named 'and.r/m32.imm8)))
           (f-and32-i32 (x86f-index (x86-form-named 'and.r/m32.imm32)))
           (f-and64-rr (x86f-index (x86-form-named 'and.r64.r/m64)))
           (f-or64-rr (x86f-index (x86-form-named 'or.r64.r/m64)))
           (f-or32-i8 (x86f-index (x86-form-named 'or.r/m32.imm8)))
           (f-shl32-i8 (x86f-index (x86-form-named 'shl.r/m32.imm8)))
           (f-shr32-i8 (x86f-index (x86-form-named 'shr.r/m32.imm8)))
           (f-shr64-i8 (x86f-index (x86-form-named 'shr.r/m64.imm8)))
           (f-shl64-cl (x86f-index (x86-form-named 'shl.r/m64.cl)))
           (f-shr64-cl (x86f-index (x86-form-named 'shr.r/m64.cl)))
           (f-cmp64-rr (x86f-index (x86-form-named 'cmp.r64.r/m64)))
           (f-cmp32-i8 (x86f-index (x86-form-named 'cmp.r/m32.imm8)))
           (f-test32 (x86f-index (x86-form-named 'test.r/m32.r32)))
           (f-test32-i32 (x86f-index (x86-form-named 'test.r/m32.imm32)))
           (f-jmp32 (x86f-index (x86-form-named 'jmp.rel32)))
           (f-jmp8 (x86f-index (x86-form-named 'jmp.rel8)))
           (f-je32 (x86f-index (x86-form-named 'jz.rel32)))
           (f-jne32 (x86f-index (x86-form-named 'jnz.rel32)))
           (f-jne8 (x86f-index (x86-form-named 'jne.rel8)))
           (f-jb32 (x86f-index (x86-form-named 'jb.rel32)))
           (f-jb8 (x86f-index (x86-form-named 'jb.rel8)))
           (f-jbe32 (x86f-index (x86-form-named 'jbe.rel32)))
           (f-jbe8 (x86f-index (x86-form-named 'jbe.rel8)))
           (f-jae32 (x86f-index (x86-form-named 'jnb.rel32)))
           (f-ja32 (x86f-index (x86-form-named 'jnbe.rel32)))
           (f-ja8 (x86f-index (x86-form-named 'ja.rel8)))
           (f-jns32 (x86f-index (x86-form-named 'jns.rel32)))
           (f-jns8 (x86f-index (x86-form-named 'jns.rel8)))
           (f-jle32 (x86f-index (x86-form-named 'jle.rel32)))
           (f-nop (x86f-index (x86-form-named 'nop)))
           (f-ret (x86f-index (x86-form-named 'ret)))
           (buf (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
           (pos 0))
      (unless (and f-shuf f-ld16 f-st16)
        (return-from x86-emit-decomp-inflate (values nil 0 0 0)))
      (labels ((em (form reg rm &optional (vvvv 0) (imm 0))
                 (setq pos (x86-emit buf pos form reg rm vvvv imm)))
               (em-m (form reg base disp &optional (idx 16) (scale 1) (vvvv 0) (imm 0))
                 (setq pos (x86-emit-mem buf pos form reg base idx scale disp vvvv imm)))
               (j-fwd (form)
                 (em form 0 0 0 0)
                 (- pos 4))
               (j-fwd8 (form)
                 (em form 0 0 0 0)
                 (- pos 1))
               (j-back (form tgt)
                 (let ((fx (j-fwd form)))
                   (x86-decomp-put-rel32 buf fx tgt)))
               (j-back8 (form tgt)
                 (let ((fx (j-fwd8 form)))
                   (x86-decomp-put-rel8 buf fx tgt)))
               (patch (fx &optional (tgt pos))
                 (x86-decomp-put-rel32 buf fx tgt))
               (patch8 (fx &optional (tgt pos))
                 (x86-decomp-put-rel8 buf fx tgt))
               ;; dst = src << cnt-reg (may clobber rcx if non-BMI2 and cnt-reg != 1)
               (em-shl64-3 (dst src cnt-reg)
                 (if f-shlx64
                     (em f-shlx64 dst src cnt-reg 0)
                     (progn
                       (unless (= cnt-reg 1) (em f-mov32-rr 1 cnt-reg))
                       (unless (= dst src) (em f-mov64-rr dst src))
                       (em f-shl64-cl 0 dst))))
               ;; dst = src >> cnt-reg (may clobber rcx if non-BMI2 and cnt-reg != 1)
               (em-shr64-3 (dst src cnt-reg)
                 (if f-shrx64
                     (em f-shrx64 dst src cnt-reg 0)
                     (progn
                       (unless (= cnt-reg 1) (em f-mov32-rr 1 cnt-reg))
                       (unless (= dst src) (em f-mov64-rr dst src))
                       (em f-shr64-cl 0 dst))))
               ;; dst = src & ((1 << (cnt-reg & 31)) - 1) (clobbers rcx if non-BMI2 and cnt-reg != 1)
               (em-bzhi64 (dst src cnt-reg)
                 (if f-bzhi64
                     (em f-bzhi64 dst src cnt-reg 0)
                     (progn
                       (em f-movzx8 1 cnt-reg)
                       (unless (= dst src) (em f-mov64-rr dst src))
                       (em-m f-and64-rr dst 13 6416 1 8))))
               ;; 9-bit root lfast index: dst = src & 511 (r15 = 9)
               (em-lidx (dst src)
                 (if f-bzhi64
                     (em f-bzhi64 dst src 15 0)
                     (progn
                       (unless (= dst src) (em f-mov32-rr dst src))
                       (em f-and32-i32 0 dst 0 511))))
               ;; 8-bit root dfast index: dst = src & 255 (1-insn movzx r32, r8; frees rbp for &dfast[0]!)
               (em-didx (dst src)
                 (em f-movzx8 dst src))
               ;; Unconditional branchless 64-bit refill (clobbers rdx, and rcx if non-BMI2; preserves rax)
               (em-refill ()
                 (em-m f-mov64-rr 2 6 0)       ; rdx = *(u64*)cur_src
                 (em-shl64-3 2 2 12)           ; rdx <<= nbits
                 (em f-or64-rr 3 2)            ; bits |= rdx
                 (em f-mov32-i32 0 2 0 63)     ; edx = 63
                 (em f-sub32-rr 2 12)          ; edx = 63 - nbits
                 (em f-shr32-i8 0 2 0 3)       ; edx = (63 - nbits) >> 3
                 (em f-add64-rr 6 2)           ; cur_src += bytes
                 (em f-or32-i8 0 12 0 56))     ; nbits |= 56 (now 56..63!)
               ;; Exact zero-overrun short copy for 0 <= len <= 15 from src-reg to r7 (cur_dst),
               ;; len in rax (0). Clobbers rax, rcx, rdx, r10. Advances r7 += len!
               (emit-short-exact-copy (src-reg)
                 (em f-cmp32-i8 0 0 0 8)
                 (let ((j-lt8 (j-fwd f-jb32)))
                   (em-m f-mov64-rr 2 src-reg 0)
                   (em-m f-mov64-rr 10 src-reg -8 0 1)
                   (em-m f-mov64-st 2 7 0)
                   (em-m f-mov64-st 10 7 -8 0 1)
                   (em f-add64-rr 7 0)
                   (let ((j-s1 (j-fwd f-jmp32)))
                     (patch j-lt8)
                     (em f-cmp32-i8 0 0 0 4)
                     (let ((j-lt4 (j-fwd f-jb32)))
                       (em-m f-mov32-rr 2 src-reg 0)
                       (em-m f-mov32-rr 10 src-reg -4 0 1)
                       (em-m f-mov32-st 2 7 0)
                       (em-m f-mov32-st 10 7 -4 0 1)
                       (em f-add64-rr 7 0)
                       (let ((j-s2 (j-fwd f-jmp32)))
                         (patch j-lt4)
                         (em f-cmp32-i8 0 0 0 2)
                         (let ((j-lt2 (j-fwd f-jb32)))
                           (em-m f-movzx16 2 src-reg 0)
                           (em-m f-movzx8 10 src-reg -1 0 1)
                           (em-m f-mov16-st 2 7 0)
                           (em-m f-mov8-st 10 7 -1 0 1)
                           (em f-add64-rr 7 0)
                           (let ((j-s3 (j-fwd f-jmp32)))
                             (patch j-lt2)
                             (em f-test32 0 0)
                             (let ((j-z (j-fwd f-je32)))
                               (em-m f-movzx8 2 src-reg 0)
                               (em-m f-mov8-st 2 7 0)
                               (em f-add64-i8 0 7 0 1)
                               (patch j-z))
                             (patch j-s3)))
                         (patch j-s2)))
                     (patch j-s1)))))
        ;; ---- Prologue ----
        ;; Saved callee-saved regs (6 pushes + 8 ret + 40 sub = 96 = 16B aligned):
        ;;   [rsp+0..15] = 16B PSHUFB tail scratch, [rsp+16] = src_start, [rsp+24] = state, [rsp+32] = scratch
        ;;   r3(rbx)=bits, r5(rbp)=8(droot), r6(rsi)=cur_src, r7(rdi)=cur_dst, r8=src_safe, r9=dst_safe
        ;;   r12=nbits, r13=tbl, r14=dst_start, r15=9(lroot)
        (dolist (r '(3 5 12 13 14 15)) (em f-push64 0 r))
        (em f-sub64-i8 0 4 0 40)
        (em-m f-mov64-st 7 4 16) ; [rsp+16] = src_start (arg0 rdi)
        (em-m f-mov64-st 8 4 24) ; [rsp+24] = state     (arg4 r8)
        (em f-mov64-rr 5 7)      ; rbp = src_start (temp)
        (em f-mov64-rr 14 6)     ; r14 = dst_start (arg1 rsi)
        (em f-mov64-rr 13 1)     ; r13 = tbl       (arg3 rcx)
        (em f-mov64-rr 15 8)     ; r15 = state     (temp)

        ;; Load cursors & bounds from state[0..5]
        (em-m f-mov64-rr 6 15 0)    ; r6 = in_off
        (em f-add64-rr 6 5)         ; r6 = cur_src = src_start + in_off
        (em-m f-mov64-rr 8 15 8)    ; r8 = in_end_off
        (em f-add64-rr 8 5)         ; r8 = src_end
        (em-m f-mov64-rr 7 15 16)   ; r7 = out_off
        (em f-add64-rr 7 14)        ; r7 = cur_dst = dst_start + out_off
        (em-m f-mov64-rr 9 15 24)   ; r9 = out_end_off
        (em f-add64-rr 9 14)        ; r9 = dst_end
        (em-m f-mov64-rr 3 15 32)   ; rbx = bits
        (em-m f-mov64-rr 12 15 40)  ; r12 = nbits

        ;; Compute safe limits: src_safe = src_end - 32 (covers up to 4 refills/iter), dst_safe = dst_end - 264
        (let ((done-slow-fixups nil)
              (done-eob-fixups nil)
              (done-err-fixups nil)
              (non-lit-fixups nil)
              (non-lit1-fixups nil)
              (non-lit-ref2-fixups nil)
              (non-lit-ref3-fixups nil)
              (non-lit-ref4-fixups nil)
              (loop-next-fixups nil))
          (em f-cmp32-i8 0 12 0 64)
          (push (j-fwd f-jae32) done-slow-fixups)
          (em f-mov64-rr 0 8)
          (em f-sub64-rr 0 6) ; src_end - cur_src
          (em f-cmp32-i8 0 0 0 32)
          (push (j-fwd f-jb32) done-slow-fixups)
          (em f-mov64-rr 0 9)
          (em f-sub64-rr 0 7) ; dst_end - cur_dst
          (em f-sub64-i32 0 9 0 264) ; r9 = dst_safe = dst_end - 264
          (em f-sub64-i32 0 0 0 264)
          (push (j-fwd f-jb32) done-slow-fixups)
          (em f-sub64-i8 0 8 0 32)   ; r8 = src_safe = src_end - 32

          ;; Load lroot = 9 into r15 (for 1-uop BZHI) and &dfast[0] = tbl + 2048 into rbp (compact disp0 load!)
          (em f-mov32-i32 0 15 0 9)
          (em-m f-lea64 5 13 2048)

          ;; Initial one-time refill so nbits >= 56 >= 9 before entering overlapped loop_top!
          (em-refill)

          ;; ---- Main hot loop (32B aligned on VEX/BMI2 for uop-cache) ----
          (setq pos (x86-align-loop-header buf pos (if use-vex (max lalign 32) lalign)))
          (dotimes (p pad) (declare (ignore p)) (em f-nop 0 0))
          (let ((loop-top pos))
            ;; 1. OVERLAPPED Symbol #1 lfast[bits & 511] load + unconditional branchless 64-bit refill!
            ;;    Invariant: nbits >= 11 >= 9 at loop_top!
            (em-lidx 0 3)
            (em-m f-mov32-rr 0 13 0 0 4)  ; eax = lfast[bits & 511] (overlaps with refill!)
            (em-refill)                   ; nbits now 56..63!

            ;; 2. Dispatch Symbol #1 (nbits >= 56 -> direct match leaves >= 21 >= 9 bits!)
            (em f-test32 0 0)
            (push (j-fwd f-jns32) non-lit-fixups)
            (em-shr64-3 3 3 0)            ; bits >>= clen (1 cyc -> unlocks Lit #2 immediately!)
            (em f-sub8-rr 12 0)           ; nbits -= clen (r12b in 56..63, al in 1..9 -> no borrow!)
            (em f-shr32-i8 0 0 0 8)
            (em-m f-mov8-st 0 7 0)        ; cur_dst[0] = sym

            ;; 3. Symbol #2 (nbits >= 47 -> direct match leaves >= 12 >= 9 bits!)
            (em-lidx 0 3)
            (em-m f-mov32-rr 0 13 0 0 4)
            (em f-test32 0 0)
            (push (j-fwd f-jns32) non-lit1-fixups)
            (em-shr64-3 3 3 0)
            (em f-sub8-rr 12 0)           ; nbits >= 38
            (em f-shr32-i8 0 0 0 8)
            (em-m f-mov8-st 0 7 1)        ; cur_dst[1] = sym

            ;; 4. Speculative Literals #3, #4, #5 (5 literals/refill -> nbits >= 11 >= 9 at loop_top!)
            (em-lidx 0 3)
            (em-m f-mov32-rr 0 13 0 0 4)
            (em f-test32 0 0)
            (push (j-fwd8 f-jns8) non-lit-ref2-fixups)
            (em-shr64-3 3 3 0)
            (em f-sub8-rr 12 0)           ; nbits >= 29
            (em f-shr32-i8 0 0 0 8)
            (em-m f-mov8-st 0 7 2)        ; cur_dst[2] = sym

            (em-lidx 0 3)
            (em-m f-mov32-rr 0 13 0 0 4)
            (em f-test32 0 0)
            (push (j-fwd8 f-jns8) non-lit-ref3-fixups)
            (em-shr64-3 3 3 0)
            (em f-sub8-rr 12 0)           ; nbits >= 20
            (em f-shr32-i8 0 0 0 8)
            (em-m f-mov8-st 0 7 3)        ; cur_dst[3] = sym

            (em-lidx 0 3)
            (em-m f-mov32-rr 0 13 0 0 4)
            (em f-test32 0 0)
            (push (j-fwd8 f-jns8) non-lit-ref4-fixups)
            (em-shr64-3 3 3 0)
            (em f-sub8-rr 12 0)           ; nbits >= 11 >= 9!
            (em f-shr32-i8 0 0 0 8)
            (em-m f-mov8-st 0 7 4)        ; cur_dst[4] = sym
            (em f-add64-i8 0 7 0 5)       ; ONE cur_dst += 5 for all 5 literals!
            ;; Inlined interior bounds check for literal bursts (avoids jmp bounce!)
            (em f-cmp64-rr 6 8)
            (push (j-fwd f-jae32) done-slow-fixups)
            (em f-cmp64-rr 7 9)
            (j-back f-jb32 loop-top)
            (push (j-fwd f-jmp32) done-slow-fixups)

            ;; ---- Literal-burst non_lit transition stubs (commit cur_dst += 2..4 + refill -> jmp non_lit) ----
            (dolist (fx non-lit-ref4-fixups) (patch8 fx))
            (em f-add64-i8 0 7 0 4)
            (let ((j-to-ref (j-fwd8 f-jmp8)))
              (dolist (fx non-lit-ref3-fixups) (patch8 fx))
              (em f-add64-i8 0 7 0 3)
              (let ((j-to-ref2 (j-fwd8 f-jmp8)))
                (dolist (fx non-lit-ref2-fixups) (patch8 fx))
                (em f-add64-i8 0 7 0 2)
                (patch8 j-to-ref)
                (patch8 j-to-ref2)
                (em-refill)))
            (let ((j-ref-to-nl (j-fwd8 f-jmp8)))
              ;; ---- non_lit1 (86% of matches: 1 literal -> match): falls straight into non_lit! ----
              (setq pos (x86-align-loop-header buf pos 16))
              (dolist (fx non-lit1-fixups) (patch fx))
              (em f-add64-i8 0 7 0 1)

              ;; ---- non_lit: eax = lfast entry (bit 31 = 0), cur_dst exact, rbx & r12 unmodified ----
              (let ((non-lit-pos pos))
                (patch8 j-ref-to-nl non-lit-pos)
                (dolist (fx non-lit-fixups) (patch fx non-lit-pos))
              (em f-test32-i32 0 0 0 #x40000000) ; match?
              (let ((j-not-match (j-fwd f-je32)))
                ;; ---- Match decode: 7-insn BZHI+SHRX hidden behind dfast load! ----
                (em-shr64-3 10 3 0)               ; r10 = bits >> tot1 (low 6b of eax = tot1!)
                (em-didx 11 10)                   ; r11 = r10 & 255 (movzx r11d, r10b)
                (em-m f-mov32-rr 11 5 0 11 4)     ; r11d = dfast[r10 & 255] via rbp=&dfast[0] (no disp32!)
                ;; Decode len -> eax (3..258) & tot1 -> ecx (1..20) in parallel with dfast load!
                ;; rbx & r12 remain UNMODIFIED until dfast check passes!
                (em-bzhi64 2 3 0)                 ; rdx = bits & ((1 << tot1) - 1)
                (em f-movzx8 1 0)                 ; ecx = tot1 (1..20)
                (em f-shr32-i8 0 0 0 8)           ; al = clen, bits 8..16 = lbase
                (if f-shrx64
                    (em f-shrx64 2 2 0 0)         ; rdx = len_extra!
                    (progn
                      (em-m f-mov64-st 1 4 32)    ; save tot1 around cl shift
                      (em f-mov32-rr 1 0)
                      (em f-shr64-cl 0 2)
                      (em-m f-mov64-rr 1 4 32)))
                (em f-shr32-i8 0 0 0 8)
                (em f-and32-i32 0 0 0 511)        ; eax = lbase (3..258)
                (em f-add32-rr 0 2)               ; rax = len (3..258)!
                ;; Now check dfast entry (r11d > 0 = direct valid; <= 0 = subtable/invalid/unassigned)
                (em f-test32 11 11)
                (let ((j-dist-special (j-fwd f-jle32)))
                  ;; Commit tot1 & decode dist -> r11 (1..32768) in 7 instructions!
                  (em f-sub32-rr 12 1)            ; nbits -= tot1
                  (let ((dist-commit-pos pos))
                    (em-shr64-3 3 10 11)          ; rbx = r10 >> tot2 (committed!)
                    (em-bzhi64 2 10 11)           ; rdx = r10 & ((1 << tot2) - 1)
                    (em f-sub8-rr 12 11)          ; nbits -= tot2 (r12b >= 33, r11b <= 28 -> no borrow!)
                    (em f-shr32-i8 0 11 0 8)      ; r11b = dclen, bits 8..22 = dbase
                    (em-shr64-3 2 2 11)           ; rdx = dist_extra!
                    (em f-shr32-i8 0 11 0 8)      ; r11d = dbase (1..24577)
                    (em f-add32-rr 11 2)          ; r11d = dist (1..32768)!

                    ;; Bounds check: dist <= cur_dst - dst_start (parallel with dist decode!); rcx = msrc
                    (em f-mov64-rr 10 7)
                    (em f-sub64-rr 10 14)         ; r10 = out (ready before dist!)
                    (em f-cmp64-rr 11 10)
                    (push (j-fwd f-ja32) done-err-fixups)
                    (em f-mov64-rr 1 7)
                    (em f-sub64-rr 1 11)          ; rcx = msrc

                    ;; ---- Exact zero-overrun match copy: r1=msrc, r7=cur_dst, rax=len, r11=dist ----
                    (em f-cmp32-i8 0 11 0 16)
                    (let ((j-small-dist (j-fwd f-jb32)))
                      ;; dist >= 16: check len == 3 FIRST (65% of matches!) — 1 load, exact 3-byte write!
                      (em f-cmp32-i8 0 0 0 3)
                      (let ((j-not-len3 (j-fwd8 f-jne8)))
                        (em-m f-mov32-rr 2 1 0)   ; edx = *(u32*)msrc (dist >= 16 >= 4 -> 100% in-bounds!)
                        (em-m f-mov16-st 2 7 0)   ; cur_dst[0..1]
                        (em f-shr32-i8 0 2 0 16)
                        (em-m f-mov8-st 2 7 2)    ; cur_dst[2] (strict zero-overrun!)
                        (em f-add64-i8 0 7 0 3)
                        ;; Direct loop-back check (no jmp bounce!)
                        (em f-cmp64-rr 6 8)
                        (push (j-fwd f-jae32) done-slow-fixups)
                        (em f-cmp64-rr 7 9)
                        (j-back f-jb32 loop-top)
                        (push (j-fwd f-jmp32) done-slow-fixups)

                        (patch8 j-not-len3)
                        (em f-cmp32-i8 0 0 0 16)
                        (let ((j-long16 (j-fwd8 f-ja8)))
                          ;; 4 <= len <= 16: check 8..16 first (10.3% vs 0.1% for 4..7)
                          (em f-cmp32-i8 0 0 0 8)
                          (let ((j-lt8 (j-fwd8 f-jb8)))
                            (em-m f-mov64-rr 2 1 0)
                            (em-m f-mov64-rr 10 1 -8 0 1)
                            (em-m f-mov64-st 2 7 0)
                            (em-m f-mov64-st 10 7 -8 0 1)
                            (em f-add64-rr 7 0)
                            (push (j-fwd f-jmp32) loop-next-fixups)
                            (patch8 j-lt8))
                          ;; 4..7 bytes
                          (em-m f-mov32-rr 2 1 0)
                          (em-m f-mov32-rr 10 1 -4 0 1)
                          (em-m f-mov32-st 2 7 0)
                          (em-m f-mov32-st 10 7 -4 0 1)
                          (em f-add64-rr 7 0)
                          (push (j-fwd f-jmp32) loop-next-fixups)

                          ;; dist >= 16, len > 16: 32B YMM loop + single exact 32B tail (when dist >= 32 & len > 32),
                          ;; fast 2x16B XMM for 17..32, or 16B loop + exact 16B tail (when 16 <= dist < 32)
                          (patch8 j-long16)
                          (em f-mov64-rr 2 1)     ; rdx = msrc_base
                          (em f-mov64-rr 10 7)    ; r10 = dst_base
                          (when (and f-ld32 f-st32)
                            (em f-cmp32-i8 0 11 0 32)
                            (let ((j-no-ymm (j-fwd8 f-jb8)))
                              (em f-cmp32-i8 0 0 0 32)
                              (let ((j-le32 (j-fwd8 f-jbe8)))
                                (em f-mov64-rr 11 0)
                                (let ((cp32-top pos))
                                  (em-m f-ld32 0 1 0)
                                  (em-m f-st32 0 7 0)
                                  (em f-add64-i8 0 1 0 32)
                                  (em f-add64-i8 0 7 0 32)
                                  (em f-sub32-i8 0 11 0 32)
                                  (em f-cmp32-i8 0 11 0 32)
                                  (j-back8 f-ja8 cp32-top))
                                (em-m f-ld32 0 2 -32 0 1)
                                (em-m f-st32 0 10 -32 0 1)
                                (em-m f-lea64 7 10 0 0 1)
                                (push (j-fwd f-jmp32) loop-next-fixups)
                                (patch8 j-le32))
                              ;; 17 <= len <= 32, dist >= 32: 2x16B XMM exact overlapped copy (zero loop!)
                              (em-m f-ld16 0 1 0)
                              (em-m f-st16 0 7 0)
                              (em-m f-ld16 0 2 -16 0 1)
                              (em-m f-st16 0 10 -16 0 1)
                              (em-m f-lea64 7 10 0 0 1)
                              (push (j-fwd f-jmp32) loop-next-fixups)
                              (patch8 j-no-ymm)))
                          (em f-mov64-rr 11 0)
                          (let ((cp16-top pos))
                            (em-m f-ld16 0 1 0)
                            (em-m f-st16 0 7 0)
                            (em f-add64-i8 0 1 0 16)
                            (em f-add64-i8 0 7 0 16)
                            (em f-sub32-i8 0 11 0 16)
                            (em f-cmp32-i8 0 11 0 16)
                            (j-back8 f-ja8 cp16-top))
                          (em-m f-ld16 0 2 -16 0 1)
                          (em-m f-st16 0 10 -16 0 1)
                          (em-m f-lea64 7 10 0 0 1)
                          (push (j-fwd f-jmp32) loop-next-fixups)))

                      ;; ---- small_dist (1 <= dist < 16): PSHUFB 16B broadcast + exact zero-overrun copy ----
                      (patch j-small-dist)
                      (em-m f-ld16 0 1 0)
                      (em f-mov32-rr 2 11)
                      (em f-shl32-i8 0 2 0 4)
                      (if use-vex
                          (em-m f-shuf 0 13 6144 2 1 0)
                          (em-m f-shuf 0 13 6144 2 1))
                      (em-m f-st16 0 4 0)
                      (em f-cmp32-i8 0 0 0 16)
                      (let ((j-sm-short (j-fwd f-jb32)))
                        (em-m f-movzx8 1 13 6400 11 1)
                        (let ((sm-top pos))
                          (em-m f-st16 0 7 0)
                          (em f-add64-rr 7 1)
                          (em f-sub32-rr 0 1)
                          (em f-cmp32-i8 0 0 0 16)
                          (j-back f-jae32 sm-top))
                        (patch j-sm-short))
                      (emit-short-exact-copy 4)
                      (push (j-fwd f-jmp32) loop-next-fixups))

                    ;; ---- dist_special: r11d <= 0 (0=unassigned, bit30=1 -> dsub, bit30=0 -> invalid) ----
                    ;; Invariant: eax=len, ecx=tot1, rbx & r12 UNMODIFIED for this match!
                    (patch j-dist-special)
                    (em f-test32 11 11)
                    (push (j-fwd f-je32) done-slow-fixups)
                    (em f-test32-i32 0 11 0 #x40000000) ; dsub?
                    (push (j-fwd f-je32) done-err-fixups)
                    ;; In-kernel 2nd-level dist subtable lookup (zero Lisp exit!)
                    ;; Refill rbx/r12 preserving eax=len, ecx=tot1, r11=sub_ptr
                    (unless f-shlx64 (em-m f-mov64-st 1 4 32))
                    (em-refill)                   ; nbits now 56..63 >= 48!
                    (unless f-shlx64 (em-m f-mov64-rr 1 4 32))
                    (em-shr64-3 10 3 1)           ; r10 = refilled_bits >> tot1 (has >= 36 >= 28 valid bits!)
                    ;; idx = (r10 >> 8) & ((1 << sub_bits) - 1); sub_w = (r11d >> 16) & #x7FF
                    (em f-mov64-rr 2 10)
                    (em f-shr64-i8 0 2 0 8)       ; rdx = r10 >> 8
                    (unless f-bzhi64 (em-m f-mov64-st 1 4 32))
                    (em-bzhi64 2 2 11)            ; rdx = suffix idx (r11b = sub_bits in 1..7!)
                    (unless f-bzhi64 (em-m f-mov64-rr 1 4 32))
                    (em f-shr32-i8 0 11 0 16)
                    (em f-and32-i32 0 11 0 #x7FF) ; r11d = sub_word_off (1152..1535)
                    (em f-add32-rr 11 2)
                    (em-m f-mov32-rr 11 13 0 11 4) ; r11d = dsub entry!
                    (em f-test32 11 11)
                    (let ((j-dsub-bad (j-fwd f-jle32)))
                      ;; Valid dsub entry! Commit tot1 AND refill once so after tot2 (<=28) nbits >= 28 >= 9!
                      (em f-mov64-rr 3 10)        ; rbx = r10 (post-tot1 bits)
                      (em f-sub32-rr 12 1)        ; nbits -= tot1 (now >= 36)
                      (em-refill)                 ; nbits now 56..63!
                      (em f-mov64-rr 10 3)        ; r10 = refilled post-tot1 bits!
                      (j-back f-jmp32 dist-commit-pos)
                      (patch j-dsub-bad)
                      (em f-test32 11 11)
                      (push (j-fwd f-je32) done-slow-fixups)
                      (push (j-fwd f-jmp32) done-err-fixups))))

                ;; ---- not_match: sub (bit 27), EOB (bit 29), invalid (bit 28), or unassigned (0) ----
                (patch j-not-match)
                (em f-test32-i32 0 0 0 #x08000000) ; litlen 2nd-level subtable?
                (let ((j-not-sub (j-fwd f-je32)))
                  ;; In-kernel 2nd-level litlen subtable lookup (zero Lisp exit!)
                  (em-refill)                     ; nbits now 56..63 >= 48!
                  (em f-mov64-rr 2 3)
                  (em f-shr64-i8 0 2 0 9)         ; rdx = bits >> 9
                  (em-bzhi64 2 2 0)               ; rdx = suffix idx (al = sub_bits in 1..6!)
                  (em f-shr32-i8 0 0 0 16)
                  (em f-and32-i32 0 0 0 #x7FF)    ; eax = sub_word_off (768..1151)
                  (em f-add32-rr 0 2)
                  (em-m f-mov32-rr 0 13 0 0 4)    ; eax = lsub entry!
                  (em f-test32 0 0)
                  (j-back f-jns32 non-lit-pos)    ; match / EOB / invalid / unassigned -> reuse non_lit!
                  ;; Deep literal (10..15 bits): consume & store!
                  (em-shr64-3 3 3 0)
                  (em f-sub8-rr 12 0)             ; nbits >= 41 >= 9!
                  (em f-shr32-i8 0 0 0 8)
                  (em-m f-mov8-st 0 7 0)
                  (em f-add64-i8 0 7 0 1)
                  (push (j-fwd f-jmp32) loop-next-fixups)

                  (patch j-not-sub)
                  (em f-test32 0 0)
                  (push (j-fwd f-je32) done-slow-fixups)
                  (em f-test32-i32 0 0 0 #x20000000) ; EOB?
                  (push (j-fwd f-je32) done-err-fixups)
                  ;; EOB: consume clen bits and exit with status = 1
                  (em-shr64-3 3 3 0)
                  (em f-sub8-rr 12 0)
                  (push (j-fwd f-jmp32) done-eob-fixups)))))

            ;; ---- loop_next: check interior safe bounds and loop ----
            (dolist (fx loop-next-fixups) (patch fx))
            (em f-cmp64-rr 6 8)
            (push (j-fwd f-jae32) done-slow-fixups)
            (em f-cmp64-rr 7 9)
            (j-back f-jb32 loop-top))

          ;; ---- Exit paths ----
          (dolist (fx done-slow-fixups) (patch fx))
          (em-m f-mov64-rr 15 4 24) ; restore state -> r15
          (em-m f-mov64-i32 0 15 48 16 1 0 0) ; status = 0 (slow/tail)
          (let ((j-ex1 (j-fwd f-jmp32)))
            (dolist (fx done-eob-fixups) (patch fx))
            (em-m f-mov64-rr 15 4 24)
            (em-m f-mov64-i32 0 15 48 16 1 0 1) ; status = 1 (EOB)
            (let ((j-ex2 (j-fwd f-jmp32)))
              (dolist (fx done-err-fixups) (patch fx))
              (em-m f-mov64-rr 15 4 24)
              (em-m f-mov64-i32 0 15 48 16 1 0 2) ; status = 2 (invalid)
              (patch j-ex1)
              (patch j-ex2)
              ;; Mask upper bits of rbx above r12d so returned BITS has strict zero upper bits!
              (em f-cmp32-i8 0 12 0 64)
              (let ((j-full64 (j-fwd f-jae32)))
                (em f-test32 12 12)
                (let ((j-zero-bits (j-fwd f-je32)))
                  (em f-mov32-i32 0 1 0 64) ; ecx = 64
                  (em f-sub32-rr 1 12)      ; ecx = 64 - nbits (1..63)
                  (em f-shl64-cl 0 3)
                  (em f-shr64-cl 0 3)
                  (let ((j-bits-ok (j-fwd f-jmp32)))
                    (patch j-zero-bits)
                    (em f-mov64-i32 0 3 0 0)
                    (patch j-bits-ok)))
                (patch j-full64))
              ;; Store updated in_off, out_off, bits, nbits back into state
              (em-m f-mov64-rr 5 4 16) ; restore src_start -> rbp
              (em f-sub64-rr 6 5)      ; cur_src - src_start
              (em f-sub64-rr 7 14)     ; cur_dst - dst_start
              (em-m f-mov64-st 6 15 0)
              (em-m f-mov64-st 7 15 16)
              (em-m f-mov64-st 3 15 32)
              (em-m f-mov64-st 12 15 40)
              (when f-vzeroupper (em f-vzeroupper 0 0))
              (em f-add64-i8 0 4 0 40)
              (dolist (r '(15 14 13 12 5 3)) (em f-pop64 0 r))
              (em f-ret 0 0)))))
      (let ((out (make-array pos :element-type '(unsigned-byte 8) :initial-element 0)))
        (dotimes (i pos (values out pos req pad))
          (setf (aref out i) (aref buf i)))))))
