;;;; zstdhw.lisp - emit native AArch64 Zstd (XXH64, 4-stream Huffman, FSE sequence) kernels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Emits AAPCS64 kernels (callable through host-code-run-spans):
;;;;   void kernel(const uint8_t *src, uint8_t *dst, const uint8_t *aux,
;;;;               const uint8_t *tbl, uint64_t *state)
;;;;     x0: src, x1: dst, x2: aux, x3: tbl, x4: state
;;;;
;;;; Every 32-bit word is encoded exclusively via core:isa-encode using baseline ARMv8.0-A
;;;; AdvSIMD (req = 0) and only caller-saved registers (x0..x17, v0..v1); zero callee spills.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a64-emit-decomp-xxh64 a64-emit-decomp-zst-huf4x a64-emit-decomp-zst-seq))

  ;;; ---- 1. AArch64 XXH64 (seed 0) kernel (2x unrolled 4-lane stripe, req=0) ------------------
  (defun a64-emit-decomp-xxh64 (plan)
    "Emit an AAPCS64 XXH64 seed-0 kernel from PLAN -> (values bytes len req pad)."
    (let ((pad (or (getf plan :pad) 0))
          (words (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
          (n 0))
      (labels ((emit (w) (setf (aref words n) (wrap 32 w)) (setq n (+ n 1)))
               (enc (name &rest fields) (apply #'core:isa-encode 'isa.a64::a64 name fields))
               (b-fwd () (let ((at n)) (emit 0) at))
               (patch-b (at &optional (tgt n))
                 (setf (aref words at) (enc 'b-uncond :imm26 (ldb (byte 26 0) (- tgt at)))))
               (patch-bcond (at cond &optional (tgt n))
                 (setf (aref words at) (enc 'b-cond :imm19 (ldb (byte 19 0) (- tgt at)) :cond cond)))
               (patch-cbz (at rt &optional (tgt n))
                 (setf (aref words at) (enc 'cbz-64 :imm19 (ldb (byte 19 0) (- tgt at)) :rt rt)))
               (emit-bcond (cond tgt) (emit (enc 'b-cond :imm19 (ldb (byte 19 0) (- tgt n)) :cond cond)))
               (emit-cbnz (rt tgt) (emit (enc 'cbnz-64 :imm19 (ldb (byte 19 0) (- tgt n)) :rt rt)))
               (emit-rotl (rd rn k)
                 (emit (enc 'extr-64 :n 1 :rd rd :rn rn :rm rn :imms (- 64 k))))
               ;; 4-lane stripe at [x0 + slot*8 .. (slot+3)*8]; v1..v4=x9..x12, p1=x7, p2=x8
               (emit-stripe (slot)
                 (emit (enc 'ldr-64-uimm :rt 13 :rn 0 :imm12 slot))
                 (emit (enc 'ldr-64-uimm :rt 14 :rn 0 :imm12 (+ slot 1)))
                 (emit (enc 'ldr-64-uimm :rt 15 :rn 0 :imm12 (+ slot 2)))
                 (emit (enc 'ldr-64-uimm :rt 16 :rn 0 :imm12 (+ slot 3)))
                 (emit (enc 'madd-64 :rd 9  :rn 13 :rm 8 :ra 9))
                 (emit (enc 'madd-64 :rd 10 :rn 14 :rm 8 :ra 10))
                 (emit (enc 'madd-64 :rd 11 :rn 15 :rm 8 :ra 11))
                 (emit (enc 'madd-64 :rd 12 :rn 16 :rm 8 :ra 12))
                 (emit-rotl 9  9  31)
                 (emit-rotl 10 10 31)
                 (emit-rotl 11 11 31)
                 (emit-rotl 12 12 31)
                 (emit (enc 'madd-64 :rd 9  :rn 9  :rm 7 :ra 31))
                 (emit (enc 'madd-64 :rd 10 :rn 10 :rm 7 :ra 31))
                 (emit (enc 'madd-64 :rd 11 :rn 11 :rm 7 :ra 31))
                 (emit (enc 'madd-64 :rd 12 :rn 12 :rm 7 :ra 31)))
               ;; h(x13) = ((h ^ (rotl(v*p2, 31) * p1)) * p1) + p4(x15)
               (emit-merge (vreg)
                 (emit (enc 'madd-64 :rd 16 :rn vreg :rm 8 :ra 31))
                 (emit-rotl 16 16 31)
                 (emit (enc 'madd-64 :rd 16 :rn 16 :rm 7 :ra 31))
                 (emit (enc 'eor-log-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 16))
                 (emit (enc 'madd-64 :rd 13 :rn 13 :rm 7 :ra 15))))
        ;; x0=p, x3=tbl([p1..p5]), x4=state, x5=n, x6=rem, x7=p1, x8=p2
        (emit (enc 'ldr-64-uimm :rt 5 :rn 4 :imm12 0))
        (emit (enc 'add-addsub-imm-64 :rd 6 :rn 5 :imm12 0 :sh 0))
        (emit (enc 'ldr-64-uimm :rt 7 :rn 3 :imm12 0)) ; p1
        (emit (enc 'ldr-64-uimm :rt 8 :rn 3 :imm12 1)) ; p2

        (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 6 :imm12 32 :sh 0))
        (let ((b-lt32 (b-fwd)))
          ;; v1=p1+p2, v2=p2, v3=0, v4=-p1
          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 9 :rn 7 :rm 8))
          (emit (enc 'add-addsub-imm-64 :rd 10 :rn 8 :imm12 0 :sh 0))
          (emit (enc 'movz-64 :hw 0 :imm16 0 :rd 11))
          (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 12 :rn 31 :rm 7))

          ;; 2x unrolled 64-byte loop
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 6 :imm12 64 :sh 0))
          (let ((b-lt64 (b-fwd)))
            (let ((l64-top n))
              (emit-stripe 0)
              (emit-stripe 4)
              (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 64 :sh 0))
              (emit (enc 'sub-addsub-imm-64 :rd 6 :rn 6 :imm12 64 :sh 0))
              (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 6 :imm12 64 :sh 0))
              (emit-bcond 2 l64-top)) ; B.HS
            (patch-bcond b-lt64 3))

          ;; Remaining 32-byte stripe
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 6 :imm12 32 :sh 0))
          (let ((b-no32 (b-fwd)))
            (emit-stripe 0)
            (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 32 :sh 0))
            (emit (enc 'sub-addsub-imm-64 :rd 6 :rn 6 :imm12 32 :sh 0))
            (patch-bcond b-no32 3))

          ;; Merge 4 lanes -> h in x13
          (emit-rotl 13 9 1)
          (emit-rotl 14 10 7)  (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 14))
          (emit-rotl 14 11 12) (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 14))
          (emit-rotl 14 12 18) (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 14))
          (emit (enc 'ldr-64-uimm :rt 15 :rn 3 :imm12 3)) ; p4
          (emit-merge 9)
          (emit-merge 10)
          (emit-merge 11)
          (emit-merge 12)
          (let ((b-have-h (b-fwd)))
            (patch-bcond b-lt32 3)
            (emit (enc 'ldr-64-uimm :rt 13 :rn 3 :imm12 4)) ; h = p5
            (patch-b b-have-h)))

        ;; h += n
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 5))
        (emit (enc 'ldr-64-uimm :rt 14 :rn 3 :imm12 2)) ; p3
        (emit (enc 'ldr-64-uimm :rt 15 :rn 3 :imm12 3)) ; p4
        (emit (enc 'ldr-64-uimm :rt 17 :rn 3 :imm12 4)) ; p5

        ;; 8-byte tail loop
        (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 6 :imm12 8 :sh 0))
        (let ((b-no8 (b-fwd)))
          (let ((t8-top n))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 0 :imm12 0))
            (emit (enc 'madd-64 :rd 16 :rn 16 :rm 8 :ra 31))
            (emit-rotl 16 16 31)
            (emit (enc 'madd-64 :rd 16 :rn 16 :rm 7 :ra 31))
            (emit (enc 'eor-log-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 16))
            (emit-rotl 13 13 27)
            (emit (enc 'madd-64 :rd 13 :rn 13 :rm 7 :ra 15)) ; * p1 + p4
            (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 8 :sh 0))
            (emit (enc 'sub-addsub-imm-64 :rd 6 :rn 6 :imm12 8 :sh 0))
            (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 6 :imm12 8 :sh 0))
            (emit-bcond 2 t8-top))
          (patch-bcond b-no8 3))

        ;; 4-byte tail
        (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 6 :imm12 4 :sh 0))
        (let ((b-no4 (b-fwd)))
          (emit (enc 'ldr-32-uimm :rt 16 :rn 0 :imm12 0))
          (emit (enc 'madd-64 :rd 16 :rn 16 :rm 7 :ra 31))
          (emit (enc 'eor-log-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 16))
          (emit-rotl 13 13 23)
          (emit (enc 'madd-64 :rd 13 :rn 13 :rm 8 :ra 14)) ; * p2 + p3
          (emit (enc 'add-addsub-imm-64 :rd 0 :rn 0 :imm12 4 :sh 0))
          (emit (enc 'sub-addsub-imm-64 :rd 6 :rn 6 :imm12 4 :sh 0))
          (patch-bcond b-no4 3))

        ;; 1-byte tail loop
        (let ((b-no1 (b-fwd)))
          (let ((t1-top n))
            (emit (enc 'ldrb-post :rt 16 :rn 0 :imm9 1))
            (emit (enc 'madd-64 :rd 16 :rn 16 :rm 17 :ra 31)) ; * p5
            (emit (enc 'eor-log-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 16))
            (emit-rotl 13 13 11)
            (emit (enc 'madd-64 :rd 13 :rn 13 :rm 7 :ra 31))  ; * p1
            (emit (enc 'subs-addsub-imm-64 :rd 6 :rn 6 :imm12 1 :sh 0))
            (emit-cbnz 6 t1-top))
          (patch-cbz b-no1 6))

        ;; Final avalanche
        (emit (enc 'eor-log-shift-64 :shift 1 :imm6 33 :rd 13 :rn 13 :rm 13))
        (emit (enc 'madd-64 :rd 13 :rn 13 :rm 8 :ra 31))  ; * p2
        (emit (enc 'eor-log-shift-64 :shift 1 :imm6 29 :rd 13 :rn 13 :rm 13))
        (emit (enc 'madd-64 :rd 13 :rn 13 :rm 14 :ra 31)) ; * p3
        (emit (enc 'eor-log-shift-64 :shift 1 :imm6 32 :rd 13 :rn 13 :rm 13))

        (emit (enc 'str-64-uimm :rt 13 :rn 4 :imm12 1))
        (emit (enc 'ret :rn 30)))
      (multiple-value-bind (bytes len) (a64-decomp-words-to-bytes words n)
        (values bytes len 0 pad))))

  ;;; ---- 2. AArch64 4-stream interleaved Zstd Huffman decoder (16B/iter, req=0) ---------------
  (defun a64-emit-decomp-zst-huf4x (plan)
    "Emit an AAPCS64 4-stream interleaved Zstd Huffman kernel -> (values bytes len req pad)."
    (let ((pad (or (getf plan :pad) 0))
          (words (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
          (n 0))
      (labels ((emit (w) (setf (aref words n) (wrap 32 w)) (setq n (+ n 1)))
               (enc (name &rest fields) (apply #'core:isa-encode 'isa.a64::a64 name fields))
               (b-fwd () (let ((at n)) (emit 0) at))
               (patch-bcond (at cond &optional (tgt n))
                 (setf (aref words at) (enc 'b-cond :imm19 (ldb (byte 19 0) (- tgt at)) :cond cond)))
               (emit-b (tgt) (emit (enc 'b-uncond :imm26 (ldb (byte 26 0) (- tgt n))))))
        ;; Stack frame (sp -= 112):
        ;;   [sp+0..31]  = p0..p3 (pointers), [sp+32..63] = cons0..3,
        ;;   [sp+64..95] = stop0..3, [sp+96] = dst0_limit
        ;; Live regs: x0=src_all, x1=dst_lit, x3=tbl, x4=state,
        ;;   x5..x8 = w0..w3, x9..x12 = dst0..dst3, x13 = rshift, x14..x17 = scratch
        (emit (enc 'sub-addsub-imm-64 :rd 31 :rn 31 :imm12 112 :sh 0))
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 14)) ; rshift
        (emit (enc 'ldr-64-uimm :rt 14 :rn 4 :imm12 13)) ; limit
        ;; Initialize dst0 = dst_lit before early exit check so done_i = dst0 - dst_lit = 0!
        (emit (enc 'add-addsub-imm-64 :rd 9 :rn 1 :imm12 0 :sh 0))
        (let ((done-blo nil) (done-bhs nil))
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 14 :imm12 4 :sh 0))
          (push (b-fwd) done-blo)
          (emit (enc 'sub-addsub-imm-64 :rd 14 :rn 14 :imm12 3 :sh 0))
          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 1 :rm 14))
          (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 12)) ; [sp+96] = dst0_limit
          (emit (enc 'ldr-64-uimm :rt 15 :rn 4 :imm12 12))  ; q
          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 10 :rn 9  :rm 15))
          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 10 :rm 15))
          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 12 :rn 11 :rm 15))

          ;; Init p0..3, cons0..3, stop0..3 on stack
          (dotimes (k 4)
            (emit (enc 'ldr-64-uimm :rt 14 :rn 4 :imm12 k))
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 0 :rm 14))
            (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 k))
            (emit (enc 'ldr-64-uimm :rt 14 :rn 4 :imm12 (+ 4 k)))
            (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 (+ 4 k)))
            (emit (enc 'ldr-64-uimm :rt 14 :rn 4 :imm12 (+ 8 k)))
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 0 :rm 14))
            (emit (enc 'add-addsub-imm-64 :rd 14 :rn 14 :imm12 16 :sh 0))
            (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 (+ 8 k))))

          ;; ---- Main 4-stream interleaved loop ----
          (let ((loop-top n)
                (wregs '(5 6 7 8))
                (dregs '(9 10 11 12)))
            (emit (enc 'ldr-64-uimm :rt 14 :rn 31 :imm12 12))
            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 9 :rm 14))
            (push (b-fwd) done-bhs)
            (dotimes (k 4)
              (emit (enc 'ldr-64-uimm :rt 14 :rn 31 :imm12 k))
              (emit (enc 'ldr-64-uimm :rt 15 :rn 31 :imm12 (+ 8 k)))
              (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 14 :rm 15))
              (push (b-fwd) done-blo))

            ;; Load & shift all 4 64-bit backward bit windows
            (dotimes (k 4)
              (let ((wr (nth k wregs)))
                (emit (enc 'ldr-64-uimm :rt 14 :rn 31 :imm12 k))
                (emit (enc 'sub-addsub-imm-64 :rd 14 :rn 14 :imm12 8 :sh 0))
                (emit (enc 'ldr-64-uimm :rt wr :rn 14 :imm12 0))
                (emit (enc 'ldr-64-uimm :rt 15 :rn 31 :imm12 (+ 4 k)))
                (emit (enc 'lslv-64 :rd wr :rn wr :rm 15))))

            ;; 4 interleaved rounds x 4 streams = 16 decoded bytes!
            (dotimes (j 4)
              (dotimes (k 4)
                (let ((wr (nth k wregs))
                      (dr (nth k dregs)))
                  (emit (enc 'lsrv-64 :rd 14 :rn wr :rm 13))
                  (emit (enc 'ldrh-reg :rt 14 :rn 3 :rm 14 :option 3 :s 1))
                  (emit (enc 'strb-uimm :rt 14 :rn dr :imm12 j))
                  (emit (enc 'ubfm-64 :n 1 :immr 8 :imms 15 :rn 14 :rd 14)) ; nb
                  (when (< j 3) (emit (enc 'lslv-64 :rd wr :rn wr :rm 14)))
                  (emit (enc 'ldr-64-uimm :rt 15 :rn 31 :imm12 (+ 4 k)))
                  (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 15 :rn 15 :rm 14))
                  (emit (enc 'str-64-uimm :rt 15 :rn 31 :imm12 (+ 4 k))))))

            ;; Update p0..3, cons0..3, dst0..3
            (dotimes (k 4)
              (emit (enc 'ldr-64-uimm :rt 15 :rn 31 :imm12 (+ 4 k)))
              (emit (enc 'ubfm-64 :n 1 :immr 3 :imms 63 :rn 15 :rd 16))
              (emit (enc 'ldr-64-uimm :rt 14 :rn 31 :imm12 k))
              (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 14 :rm 16))
              (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 k))
              (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 2 :rn 15 :rd 15))
              (emit (enc 'str-64-uimm :rt 15 :rn 31 :imm12 (+ 4 k))))
            (dolist (dr dregs)
              (emit (enc 'add-addsub-imm-64 :rd dr :rn dr :imm12 4 :sh 0)))
            (emit-b loop-top))

          ;; Exit: write back bptr0..3, cons0..3, done_i
          (dolist (at done-blo) (patch-bcond at 3))
          (dolist (at done-bhs) (patch-bcond at 2))
          ;; Note: if early-exit happened before init (limit < 4), p0..3 weren't stored on stack!
          ;; Guard writeback on dst0 != dst_lit so limit < 4 leaves state[0..7] untouched!
          (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 9 :rm 1)) ; done_i
          (emit (enc 'str-64-uimm :rt 14 :rn 4 :imm12 15))
          (let ((b-no-wb (b-fwd)))
            (dotimes (k 4)
              (emit (enc 'ldr-64-uimm :rt 15 :rn 31 :imm12 k))
              (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 15 :rn 15 :rm 0))
              (emit (enc 'str-64-uimm :rt 15 :rn 4 :imm12 k))
              (emit (enc 'ldr-64-uimm :rt 15 :rn 31 :imm12 (+ 4 k)))
              (emit (enc 'str-64-uimm :rt 15 :rn 4 :imm12 (+ 4 k))))
            (setf (aref words b-no-wb)
                  (enc 'cbz-64 :imm19 (ldb (byte 19 0) (- n b-no-wb)) :rt 14)))
          (emit (enc 'add-addsub-imm-64 :rd 31 :rn 31 :imm12 112 :sh 0))
          (emit (enc 'ret :rn 30))))
      (multiple-value-bind (bytes len) (a64-decomp-words-to-bytes words n)
        (values bytes len 0 pad))))

  ;;; ---- 3. AArch64 Zstd fast FSE sequence runner (3-span, wild 16B + TBL, req=0) -------------
  (defun a64-emit-decomp-zst-seq (plan)
    "Emit an AAPCS64 Zstd FSE sequence kernel from PLAN -> (values bytes len req pad)."
    (let* ((strat (getf plan :strategy))
           (shuf-name (and (consp strat) (getf strat :shuf-form)))
           (pad (or (getf plan :pad) 0))
           (words (make-array 768 :element-type '(unsigned-byte 32) :initial-element 0))
           (n 0))
      (unless shuf-name
        (return-from a64-emit-decomp-zst-seq (values nil 0 0 0)))
      (labels ((emit (w) (setf (aref words n) (wrap 32 w)) (setq n (+ n 1)))
               (enc (name &rest fields) (apply #'core:isa-encode 'isa.a64::a64 name fields))
               (b-fwd () (let ((at n)) (emit 0) at))
               (patch-b (at &optional (tgt n))
                 (setf (aref words at) (enc 'b-uncond :imm26 (ldb (byte 26 0) (- tgt at)))))
               (patch-bcond (at cond &optional (tgt n))
                 (setf (aref words at) (enc 'b-cond :imm19 (ldb (byte 19 0) (- tgt at)) :cond cond)))
               (patch-cbz (at rt &optional (tgt n))
                 (setf (aref words at) (enc 'cbz-64 :imm19 (ldb (byte 19 0) (- tgt at)) :rt rt)))
               (patch-cbnz (at rt &optional (tgt n))
                 (setf (aref words at) (enc 'cbnz-64 :imm19 (ldb (byte 19 0) (- tgt at)) :rt rt)))
               (emit-b (tgt) (emit (enc 'b-uncond :imm26 (ldb (byte 26 0) (- tgt n)))))
               (emit-bcond (cond tgt) (emit (enc 'b-cond :imm19 (ldb (byte 19 0) (- tgt n)) :cond cond)))
               (emit-cbnz (rt tgt) (emit (enc 'cbnz-64 :imm19 (ldb (byte 19 0) (- tgt n)) :rt rt)))
               (emit-ldq (vt rn &optional (slot 0))
                 (emit (enc 'ldr-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
               (emit-stq (vt rn &optional (slot 0))
                 (emit (enc 'str-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
               (emit-tbl (vd vn vm)
                 (emit (enc shuf-name :q 1 :len 0 :rd vd :rn vn :rm vm)))
               (emit-add-off (rd rn off)
                 (let ((hi (ash off -12)) (lo (logand off #xFFF)))
                   (cond ((and (> hi 0) (> lo 0))
                          (emit (enc 'add-addsub-imm-64 :rd rd :rn rn :imm12 hi :sh 1))
                          (emit (enc 'add-addsub-imm-64 :rd rd :rn rd :imm12 lo :sh 0)))
                         ((> hi 0)
                          (emit (enc 'add-addsub-imm-64 :rd rd :rn rn :imm12 hi :sh 1)))
                         (t
                          (emit (enc 'add-addsub-imm-64 :rd rd :rn rn :imm12 lo :sh 0))))))
               ;; Branchless read of nb (0..31) MSB bits from w-reg -> res-reg;
               ;; clobbers x17; advances w-reg <<= nb and x6 (cons) += nb.
               (emit-read-msb (res-reg w-reg nb-reg &optional (adv-w t))
                 (emit (enc 'ubfm-64 :n 1 :immr 1 :imms 63 :rn w-reg :rd res-reg)) ; w >> 1
                 (emit (enc 'movz-64 :hw 0 :imm16 63 :rd 17))
                 (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 17 :rn 17 :rm nb-reg))
                 (emit (enc 'lsrv-64 :rd res-reg :rn res-reg :rm 17))
                 (when adv-w (emit (enc 'lslv-64 :rd w-reg :rn w-reg :rm nb-reg)))
                 (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm nb-reg))))
        ;; Stack frame (sp -= 128, slots 0..15):
        ;;   0:dst_end, 1:dst_safe, 2:lit_end, 3:lit_safe, 4:k, 5:safe_last_k,
        ;;   6:ll_state, 7:of_state, 8:ml_state, 9:rep1, 10:rep2, 11:rep3,
        ;;   12:ll_e, 13:ml_e, 14:of_e
        ;; Live regs: x0=seq_src, x1=dst_start, x2=lit_base, x3=tbl, x4=state,
        ;;   x5=bptr, x6=cons, x7=cur_dst, x8=cur_lit, x9..x17=scratch
        (emit (enc 'sub-addsub-imm-64 :rd 31 :rn 31 :imm12 128 :sh 0))
        (emit (enc 'ldr-64-uimm :rt 5 :rn 4 :imm12 0))  ; bptr
        (emit (enc 'ldr-64-uimm :rt 6 :rn 4 :imm12 1))  ; cons
        (emit (enc 'ldr-64-uimm :rt 9 :rn 4 :imm12 2))  ; out_off
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 1 :rm 9)) ; cur_dst
        (emit (enc 'ldr-64-uimm :rt 10 :rn 4 :imm12 3)) ; dst_len
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 9 :rn 1 :rm 10)) ; dst_end
        (emit (enc 'str-64-uimm :rt 9 :rn 31 :imm12 0))
        (emit (enc 'ldr-64-uimm :rt 11 :rn 4 :imm12 4)) ; lit_at
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 8 :rn 2 :rm 11)) ; cur_lit
        (emit (enc 'ldr-64-uimm :rt 12 :rn 4 :imm12 5)) ; nlit
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 2 :rm 12)) ; lit_end
        (emit (enc 'str-64-uimm :rt 11 :rn 31 :imm12 2))
        ;; Copy k, ll_state, of_state, ml_state, rep1..3 -> stack slots 4, 6..11
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 6))  (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 4))
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 8))  (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 6))
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 9))  (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 7))
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 10)) (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 8))
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 11)) (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 9))
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 12)) (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 10))
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 13)) (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 11))

        (let ((done-bls nil) (done-blo nil) (done-bhs nil) (done-b nil)
              (err-bhi nil) (err-cbz nil))
          ;; Compute safe_last_k, dst_safe, lit_safe; store last_k in slot 15
          (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 7)) ; last_k
          (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 15)) ; slot 15 = last_k
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 13 :imm12 6 :sh 0))
          (let ((b-slk-gt6 (b-fwd)))
            (emit (enc 'movz-64 :hw 0 :imm16 0 :rd 13))
            (let ((b-slk-set (b-fwd)))
              (patch-bcond b-slk-gt6 8) ; B.HI
              (emit (enc 'sub-addsub-imm-64 :rd 13 :rn 13 :imm12 6 :sh 0))
              (patch-b b-slk-set)))
          (emit (enc 'str-64-uimm :rt 13 :rn 31 :imm12 5)) ; safe_last_k
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 10 :imm12 48 :sh 0))
          (let ((b-dl-ge48 (b-fwd)))
            (emit (enc 'add-addsub-imm-64 :rd 9 :rn 1 :imm12 0 :sh 0)) ; dst_safe = dst_start
            (let ((b-ds-set (b-fwd)))
              (patch-bcond b-dl-ge48 2) ; B.HS
              (emit (enc 'sub-addsub-imm-64 :rd 9 :rn 9 :imm12 48 :sh 0))
              (patch-b b-ds-set)))
          (emit (enc 'str-64-uimm :rt 9 :rn 31 :imm12 1)) ; dst_safe
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 12 :imm12 16 :sh 0))
          (let ((b-nlit-ge16 (b-fwd)))
            (emit (enc 'add-addsub-imm-64 :rd 11 :rn 2 :imm12 0 :sh 0)) ; lit_safe = lit_base
            (let ((b-ls-set (b-fwd)))
              (patch-bcond b-nlit-ge16 2) ; B.HS
              (emit (enc 'sub-addsub-imm-64 :rd 11 :rn 11 :imm12 16 :sh 0)) ; lit_safe = lit_end - 16
              (patch-b b-ls-set)))
          (emit (enc 'str-64-uimm :rt 11 :rn 31 :imm12 3)) ; lit_safe

          ;; ---- Main sequence loop ----
          (let ((loop-top n))
            (emit (enc 'ldr-64-uimm :rt 9 :rn 31 :imm12 4))   ; k
            (emit (enc 'ldr-64-uimm :rt 10 :rn 31 :imm12 15)) ; last_k
            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 9 :rm 10))
            (push (b-fwd) done-bhs)
            (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 5 :imm12 14 :sh 0))
            (push (b-fwd) done-blo)

            ;; 1. Load LL_fse, ML_fse, OF_fse entries
            (emit (enc 'ldr-64-uimm :rt 9 :rn 31 :imm12 6))
            (emit (enc 'ldr-32-reg :rt 9 :rn 3 :rm 9 :option 3 :s 1))     ; x9 = ll_e
            (emit (enc 'str-64-uimm :rt 9 :rn 31 :imm12 12))
            (emit (enc 'ldr-64-uimm :rt 10 :rn 31 :imm12 8))
            (emit-add-off 16 3 2048)
            (emit (enc 'ldr-32-reg :rt 10 :rn 16 :rm 10 :option 3 :s 1))  ; x10 = ml_e
            (emit (enc 'str-64-uimm :rt 10 :rn 31 :imm12 13))
            (emit (enc 'ldr-64-uimm :rt 11 :rn 31 :imm12 7))
            (emit-add-off 16 3 4096)
            (emit (enc 'ldr-32-reg :rt 11 :rn 16 :rm 11 :option 3 :s 1))  ; x11 = of_e
            (emit (enc 'str-64-uimm :rt 11 :rn 31 :imm12 14))

            ;; Extract symbols (guaranteed valid by seq-table)
            (emit (enc 'ubfm-64 :n 1 :immr 12 :imms 17 :rn 11 :rd 12)) ; x12 = of_sym
            (emit (enc 'ubfm-64 :n 1 :immr 18 :imms 23 :rn 10 :rd 13)) ; x13 = ml_sym
            (emit (enc 'ubfm-64 :n 1 :immr 18 :imms 23 :rn 9 :rd 14))  ; x14 = ll_sym

            ;; 2. Reload 1: w (x15) = *(u64*)(seq_src + bptr - 8) << cons
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 0 :rm 5))
            (emit (enc 'sub-addsub-imm-64 :rd 16 :rn 16 :imm12 8 :sh 0))
            (emit (enc 'ldr-64-uimm :rt 15 :rn 16 :imm12 0))
            (emit (enc 'lslv-64 :rd 15 :rn 15 :rm 6))

            ;; Decode ofv -> x9 (branchless!)
            (emit-read-msb 9 15 12 t)
            (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 16))
            (emit (enc 'lslv-64 :rd 16 :rn 16 :rm 12))
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 9 :rn 9 :rm 16)) ; x9 = ofv!

            ;; Decode ml -> x11 (branchless!)
            (emit (enc 'ubfm-64 :n 1 :immr 13 :imms 17 :rn 10 :rd 12)) ; x12 = mlx
            (emit-read-msb 11 15 12 nil)
            (emit-add-off 16 3 5536)
            (emit (enc 'ldr-32-reg :rt 16 :rn 16 :rm 13 :option 3 :s 1))
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 11 :rm 16)) ; x11 = ml!

            ;; bptr -= cons >> 3; cons &= 7
            (emit (enc 'ubfm-64 :n 1 :immr 3 :imms 63 :rn 6 :rd 16))
            (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 5 :rm 16))
            (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 2 :rn 6 :rd 6))

            ;; 3. Reload 2: w (x15) = *(u64*)(seq_src + bptr - 8) << cons
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 0 :rm 5))
            (emit (enc 'sub-addsub-imm-64 :rd 16 :rn 16 :imm12 8 :sh 0))
            (emit (enc 'ldr-64-uimm :rt 15 :rn 16 :imm12 0))
            (emit (enc 'lslv-64 :rd 15 :rn 15 :rm 6))

            ;; Decode ll -> x10 (branchless! x14 still = ll_sym!)
            (emit (enc 'ldr-64-uimm :rt 13 :rn 31 :imm12 12))          ; ll_e
            (emit (enc 'ubfm-64 :n 1 :immr 13 :imms 17 :rn 13 :rd 12)) ; x12 = llx
            (emit-read-msb 10 15 12 t)
            (emit-add-off 16 3 5392)
            (emit (enc 'ldr-32-reg :rt 16 :rn 16 :rm 14 :option 3 :s 1))
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 10 :rn 10 :rm 16)) ; x10 = ll!

            ;; Update ll_state, ml_state, of_state (branchless!)
            (emit (enc 'ubfm-64 :n 1 :immr 9 :imms 12 :rn 13 :rd 12))  ; ll_nb
            (emit-read-msb 14 15 12 t)
            (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 8 :rn 13 :rd 16))   ; ll_base
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 14 :rm 16))
            (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 6))

            (emit (enc 'ldr-64-uimm :rt 13 :rn 31 :imm12 13))          ; ml_e
            (emit (enc 'ubfm-64 :n 1 :immr 9 :imms 12 :rn 13 :rd 12))  ; ml_nb
            (emit-read-msb 14 15 12 t)
            (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 8 :rn 13 :rd 16))   ; ml_base
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 14 :rm 16))
            (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 8))

            (emit (enc 'ldr-64-uimm :rt 13 :rn 31 :imm12 14))          ; of_e
            (emit (enc 'ubfm-64 :n 1 :immr 8 :imms 11 :rn 13 :rd 12))  ; of_nb
            (emit-read-msb 14 15 12 nil)
            (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 7 :rn 13 :rd 16))   ; of_base
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 14 :rm 16))
            (emit (enc 'str-64-uimm :rt 14 :rn 31 :imm12 7))

            ;; bptr -= cons >> 3; cons &= 7  (live: x9=ofv, x10=ll, x11=ml!)
            (emit (enc 'ubfm-64 :n 1 :immr 3 :imms 63 :rn 6 :rd 16))
            (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 5 :rm 16))
            (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 2 :rn 6 :rd 6))

            ;; 4. Repeated offsets: x9=ofv -> x9=offset
            (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 9 :imm12 3 :sh 0))
            (let ((b-rep (b-fwd)))
              (emit (enc 'sub-addsub-imm-64 :rd 9 :rn 9 :imm12 3 :sh 0))
              (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 10)) (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 11))
              (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 9))  (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 10))
              (emit (enc 'str-64-uimm :rt 9  :rn 31 :imm12 9))
              (let ((b-have-off (b-fwd)))
                (patch-bcond b-rep 9) ; B.LS
                (let ((b-ri-ok (b-fwd)))
                  (emit (enc 'add-addsub-imm-64 :rd 9 :rn 9 :imm12 1 :sh 0))
                  (patch-cbnz b-ri-ok 10))
                (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 9 :imm12 1 :sh 0))
                (let ((b-ri1 (b-fwd)))
                  (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 9 :imm12 2 :sh 0))
                  (let ((b-ri2 (b-fwd)))
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 9 :imm12 3 :sh 0))
                    (let ((b-ri3 (b-fwd)))
                      ;; ri == 4
                      (emit (enc 'ldr-64-uimm :rt 9 :rn 31 :imm12 9))
                      (emit (enc 'sub-addsub-imm-64 :rd 9 :rn 9 :imm12 1 :sh 0))
                      (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 10)) (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 11))
                      (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 9))  (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 10))
                      (emit (enc 'str-64-uimm :rt 9  :rn 31 :imm12 9))
                      (let ((b-r4 (b-fwd)))
                        (patch-bcond b-ri1 0)
                        (emit (enc 'ldr-64-uimm :rt 9 :rn 31 :imm12 9))
                        (let ((b-r1 (b-fwd)))
                          (patch-bcond b-ri2 0)
                          (emit (enc 'ldr-64-uimm :rt 9 :rn 31 :imm12 10))
                          (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 9)) (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 10))
                          (emit (enc 'str-64-uimm :rt 9  :rn 31 :imm12 9))
                          (let ((b-r2 (b-fwd)))
                            (patch-bcond b-ri3 0)
                            (emit (enc 'ldr-64-uimm :rt 9 :rn 31 :imm12 11))
                            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 10)) (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 11))
                            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 9))  (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 10))
                            (emit (enc 'str-64-uimm :rt 9  :rn 31 :imm12 9))
                            (patch-b b-r2))
                          (patch-b b-r1))
                        (patch-b b-r4))))
                  (patch-b b-have-off))))

            ;; Refuse offset == 0
            (push (b-fwd) err-cbz)

            ;; 5. Bounds & canary-safe wild-copy check (x9=off, x10=ll, x11=ml)
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 12 :rn 8 :rm 10)) ; cur_lit + ll
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 2))                      ; lit_end
            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 12 :rm 16))
            (push (b-fwd) err-bhi)
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 7 :rm 10))
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 11)) ; cur_dst + ll + ml
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 0))                       ; dst_end
            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 13 :rm 16))
            (push (b-fwd) err-bhi)

            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 1)) ; dst_safe
            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 13 :rm 16))
            (let ((b-ex1 (b-fwd)))
              (emit (enc 'ldr-64-uimm :rt 13 :rn 31 :imm12 4)) ; k
              (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 5)) ; safe_last_k
              (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 13 :rm 16))
              (let ((b-ex2 (b-fwd)))
                ;; 6. Fast interior literal copy (skip if ll==0; exact byte copy if cur_lit+ll > lit_safe!)
              (let ((b-lit-zero (b-fwd)))
                (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 3)) ; lit_safe
                (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 12 :rm 16))
                (let ((b-lit-exact (b-fwd)))
                  (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 10 :imm12 16 :sh 0))
                  (let ((b-lit-long (b-fwd)))
                    (emit-ldq 0 8 0)
                    (emit-stq 0 7 0)
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 8 :rn 8 :rm 10))
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 7 :rm 10))
                    (let ((b-lit-done (b-fwd)))
                      (patch-bcond b-lit-long 8) ; B.HI
                      (emit (enc 'add-addsub-imm-64 :rd 14 :rn 8 :imm12 0 :sh 0))
                      (emit (enc 'add-addsub-imm-64 :rd 15 :rn 7 :imm12 0 :sh 0))
                      (emit (enc 'add-addsub-imm-64 :rd 16 :rn 10 :imm12 0 :sh 0))
                      (let ((ll16-top n))
                        (emit-ldq 0 14 0)
                        (emit-stq 0 15 0)
                        (emit (enc 'add-addsub-imm-64 :rd 14 :rn 14 :imm12 16 :sh 0))
                        (emit (enc 'add-addsub-imm-64 :rd 15 :rn 15 :imm12 16 :sh 0))
                        (emit (enc 'subs-addsub-imm-64 :rd 16 :rn 16 :imm12 16 :sh 0))
                        (emit-bcond 12 ll16-top)) ; B.GT
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 8 :rn 8 :rm 10))
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 7 :rm 10))
                      (let ((b-lit-done2 (b-fwd)))
                        (patch-bcond b-lit-exact 8) ; B.HI
                        (let ((el-top n))
                          (emit (enc 'ldrb-post :rt 16 :rn 8 :imm9 1))
                          (emit (enc 'strb-post :rt 16 :rn 7 :imm9 1))
                          (emit (enc 'subs-addsub-imm-64 :rd 10 :rn 10 :imm12 1 :sh 0))
                          (emit-cbnz 10 el-top))
                        (patch-b b-lit-done2))
                      (patch-b b-lit-done))))
                (patch-cbz b-lit-zero 10))

                ;; 7. Check offset <= cur_dst - dst_start
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 7 :rm 1))
                (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 9 :rm 16))
                (push (b-fwd) err-bhi)

                ;; 8. Fast interior wild 16B + TBL match copy
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 7 :rm 9)) ; msrc
                (let ((seq-next-b nil))
                  (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 9 :imm12 16 :sh 0))
                  (let ((b-sm-off (b-fwd)))
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
                    (let ((b-ml-gt16 (b-fwd)))
                      (emit-ldq 0 14 0)
                      (emit-stq 0 7 0)
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 7 :rm 11))
                      (push (b-fwd) seq-next-b)
                      (patch-bcond b-ml-gt16 8))
                    (emit (enc 'add-addsub-imm-64 :rd 15 :rn 7 :imm12 0 :sh 0))
                    (emit (enc 'add-addsub-imm-64 :rd 16 :rn 11 :imm12 0 :sh 0))
                    (let ((ml16-top n))
                      (emit-ldq 0 14 0)
                      (emit-stq 0 15 0)
                      (emit (enc 'add-addsub-imm-64 :rd 14 :rn 14 :imm12 16 :sh 0))
                      (emit (enc 'add-addsub-imm-64 :rd 15 :rn 15 :imm12 16 :sh 0))
                      (emit (enc 'subs-addsub-imm-64 :rd 16 :rn 16 :imm12 16 :sh 0))
                      (emit-bcond 12 ml16-top))
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 7 :rm 11))
                    (push (b-fwd) seq-next-b)

                    ;; small_off (1 <= offset < 16): TBL 16B wild broadcast
                    (patch-bcond b-sm-off 3)
                    (emit-ldq 0 14 0)
                    (emit-add-off 16 3 5120)
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 4 :rd 16 :rn 16 :rm 9))
                    (emit-ldq 1 16 0)
                    (emit-tbl 0 0 1)
                    (emit-stq 0 7 0)
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
                    (let ((b-sm-done (b-fwd)))
                      (emit-add-off 16 3 5376)
                      (emit (enc 'ldrb-reg :rt 14 :rn 16 :rm 9 :option 3 :s 0)) ; step
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 15 :rn 7 :rm 14))
                      (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 11 :rm 14))
                      (let ((sm-top n))
                        (emit-stq 0 15 0)
                        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 15 :rn 15 :rm 14))
                        (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 16 :rm 14))
                        (emit-bcond 12 sm-top))
                      (patch-bcond b-sm-done 9)) ; B.LS
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 7 :rm 11)))

                  ;; seq_next: k += 1; loop
                  (dolist (at seq-next-b) (patch-b at))
                  (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 4))
                  (emit (enc 'add-addsub-imm-64 :rd 16 :rn 16 :imm12 1 :sh 0))
                  (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 4))
                  (emit-b loop-top))

                ;; ---- exact_copy: exact 16B SIMD + TBL + <16B byte tail (ZERO overrun!), k += 1, loop! ----
                (patch-bcond b-ex1 8)
                (patch-bcond b-ex2 2) ; B.HS (k >= safe_last_k)
                (let ((ex-l16-top n))
                  (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 10 :imm12 16 :sh 0))
                  (let ((b-ex-l16-end (b-fwd)))
                    (emit-ldq 0 8 0)
                    (emit-stq 0 7 0)
                    (emit (enc 'add-addsub-imm-64 :rd 8 :rn 8 :imm12 16 :sh 0))
                    (emit (enc 'add-addsub-imm-64 :rd 7 :rn 7 :imm12 16 :sh 0))
                    (emit (enc 'sub-addsub-imm-64 :rd 10 :rn 10 :imm12 16 :sh 0))
                    (emit-b ex-l16-top)
                    (patch-bcond b-ex-l16-end 3))) ; B.LO
                (let ((b-ex-lit-done (b-fwd)))
                  (let ((ex-l-top n))
                    (emit (enc 'ldrb-post :rt 16 :rn 8 :imm9 1))
                    (emit (enc 'strb-post :rt 16 :rn 7 :imm9 1))
                    (emit (enc 'subs-addsub-imm-64 :rd 10 :rn 10 :imm12 1 :sh 0))
                    (emit-cbnz 10 ex-l-top))
                  (patch-cbz b-ex-lit-done 10))
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 7 :rm 1))
                (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 9 :rm 16))
                (push (b-fwd) err-bhi)
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 7 :rm 9))
                (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 9 :imm12 16 :sh 0))
                (let ((b-ex-m-sm (b-fwd)))
                  (let ((ex-m16-top n))
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
                    (let ((b-ex-m16-end (b-fwd)))
                      (emit-ldq 0 14 0)
                      (emit-stq 0 7 0)
                      (emit (enc 'add-addsub-imm-64 :rd 14 :rn 14 :imm12 16 :sh 0))
                      (emit (enc 'add-addsub-imm-64 :rd 7 :rn 7 :imm12 16 :sh 0))
                      (emit (enc 'sub-addsub-imm-64 :rd 11 :rn 11 :imm12 16 :sh 0))
                      (emit-b ex-m16-top)
                      (patch-bcond b-ex-m16-end 3))) ; B.LO
                  (let ((b-ex-m-tail (b-fwd)))
                    (patch-bcond b-ex-m-sm 3) ; B.LO (off < 16)
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
                    (let ((b-ex-sm-lt16 (b-fwd)))
                      (emit-ldq 0 14 0)
                      (emit-add-off 16 3 5120)
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 4 :rd 16 :rn 16 :rm 9))
                      (emit-ldq 1 16 0)
                      (emit-tbl 0 0 1)
                      (emit-add-off 16 3 5376)
                      (emit (enc 'ldrb-reg :rt 15 :rn 16 :rm 9 :option 3 :s 0)) ; step
                      (let ((ex-sm-top n))
                        (emit-stq 0 7 0)
                        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 7 :rm 15))
                        (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 11 :rm 15))
                        (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
                        (emit-bcond 2 ex-sm-top)) ; B.HS
                      (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 7 :rm 9))
                      (patch-bcond b-ex-sm-lt16 3)) ; B.LO
                    (patch-b b-ex-m-tail)))
                (let ((b-ex-m-done (b-fwd)))
                  (let ((ex-m-top n))
                    (emit (enc 'ldrb-post :rt 16 :rn 14 :imm9 1))
                    (emit (enc 'strb-post :rt 16 :rn 7 :imm9 1))
                    (emit (enc 'subs-addsub-imm-64 :rd 11 :rn 11 :imm12 1 :sh 0))
                    (emit-cbnz 11 ex-m-top))
                  (patch-cbz b-ex-m-done 11))
                (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 4))
                (emit (enc 'add-addsub-imm-64 :rd 16 :rn 16 :imm12 1 :sh 0))
                (emit (enc 'str-64-uimm :rt 16 :rn 31 :imm12 4))
                (emit-b loop-top))))

          ;; ---- Exit paths ----
          (dolist (at done-bls) (patch-bcond at 9))
          (dolist (at done-blo) (patch-bcond at 3))
          (dolist (at done-bhs) (patch-bcond at 2))
          (dolist (at done-b) (patch-b at))
          (emit (enc 'str-64-uimm :rt 31 :rn 4 :imm12 14)) ; err = 0
          (let ((b-ex (b-fwd)))
            (dolist (at err-bhi) (patch-bcond at 8))
            (dolist (at err-cbz) (patch-cbz at 9))
            (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 16))
            (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 14)) ; err = 1
            (patch-b b-ex)
            ;; Write back state[0..13]
            (emit (enc 'str-64-uimm :rt 5 :rn 4 :imm12 0))
            (emit (enc 'str-64-uimm :rt 6 :rn 4 :imm12 1))
            (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 7 :rm 1))
            (emit (enc 'str-64-uimm :rt 7 :rn 4 :imm12 2))
            (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 8 :rn 8 :rm 2))
            (emit (enc 'str-64-uimm :rt 8 :rn 4 :imm12 4))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 4))  (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 6))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 6))  (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 8))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 7))  (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 9))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 8))  (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 10))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 9))  (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 11))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 10)) (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 12))
            (emit (enc 'ldr-64-uimm :rt 16 :rn 31 :imm12 11)) (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 13))
            (emit (enc 'add-addsub-imm-64 :rd 31 :rn 31 :imm12 128 :sh 0))
            (emit (enc 'ret :rn 30)))))
      (multiple-value-bind (bytes len) (a64-decomp-words-to-bytes words n)
        (values bytes len 0 pad)))))
