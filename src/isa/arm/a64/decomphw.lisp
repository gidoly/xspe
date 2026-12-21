;;;; decomphw.lisp - emit native AArch64 SIMD decompression kernels from core:decomp-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Emits AAPCS64 kernels (callable through host-code-run-spans):
;;;;
;;;;   void kernel(const uint8_t *src, uint8_t *dst, const uint8_t *aux,
;;;;               const uint8_t *tbl, uint64_t *state)
;;;;     x0: src    (contiguous compressed input span)
;;;;     x1: dst    (contiguous output span)
;;;;     x2: aux    (optional 3rd span, unused by LZ4 / Inflate)
;;;;     x3: tbl    (8192-byte read-only lookup & shuffle-mask table)
;;;;     x4: state  (16 x u64 in/out cursor & status block)
;;;;
;;;; Every 32-bit instruction word is encoded exclusively via core:isa-encode using
;;;; baseline ARMv8.0-A AdvSIMD (mandatory on all AArch64 CPUs, req = 0), including
;;;; the TBL form discovered by core:decomp-plan. Uses only AAPCS64 caller-saved
;;;; registers (x0..x17, v0..v3); zero callee-saved spills.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a64-decomp-plan-req a64-emit-decomp-lz4 a64-emit-decomp-inflate))

  (defun a64-decomp-plan-req (plan)
    "Baseline ARMv8.0-A AdvSIMD TBL is mandatory on all AArch64 hosts (req = 0)."
    (declare (ignore plan))
    0)

  (defun a64-decomp-words-to-bytes (words n)
    (let* ((len (* 4 n))
           (out (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (i n)
        (let ((w (aref words i)))
          (setf (aref out (* 4 i))       (ldb (byte 8 0) w)
                (aref out (+ (* 4 i) 1)) (ldb (byte 8 8) w)
                (aref out (+ (* 4 i) 2)) (ldb (byte 8 16) w)
                (aref out (+ (* 4 i) 3)) (ldb (byte 8 24) w))))
      (values out len)))

  ;;; ---- AArch64 LZ4 fast interior kernel (16B AdvSIMD + TBL small-offset) --------------------
  ;;;
  ;;; state[0]=src_len(in), state[1]=dst_len(in),
  ;;; state[2]=in_done(out), state[3]=out_done(out), state[4]=err(out: 0=ok, 1=corrupt).
  (defun a64-emit-decomp-lz4 (plan)
    "Emit an AAPCS64 LZ4 fast-interior kernel from PLAN -> (values bytes len req pad)."
    (let* ((strat (getf plan :strategy))
           (shuf-name (and (consp strat) (getf strat :shuf-form)))
           (pad (or (getf plan :pad) 0))
           (words (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
           (n 0))
      (unless shuf-name
        (return-from a64-emit-decomp-lz4 (values nil 0 0 0)))
      (labels ((emit (w)
                 (setf (aref words n) (wrap 32 w))
                 (setq n (+ n 1)))
               (enc (name &rest fields)
                 (apply #'core:isa-encode 'isa.a64::a64 name fields))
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
               (emit-ldq (vt rn &optional (slot 0))
                 (emit (enc 'ldr-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
               (emit-stq (vt rn &optional (slot 0))
                 (emit (enc 'str-v-q-uimm :rt vt :rn rn :imm12 slot :size 0)))
               (emit-tbl (vd vn vm)
                 (emit (enc shuf-name :q 1 :len 0 :rd vd :rn vn :rm vm))))
        ;; x0=src_start, x1=dst_start, x3=tbl, x4=state
        ;; x5=cur_src, x6=cur_dst
        (emit (enc 'add-addsub-imm-64 :rd 5 :rn 0 :imm12 0 :sh 0))
        (emit (enc 'add-addsub-imm-64 :rd 6 :rn 1 :imm12 0 :sh 0))
        ;; x11 = src_len, x12 = dst_len; early-out if src_len < 48 or dst_len < 64
        (emit (enc 'ldr-64-uimm :rt 11 :rn 4 :imm12 0))
        (emit (enc 'ldr-64-uimm :rt 12 :rn 4 :imm12 1))
        (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 48 :sh 0))
        (let ((b-short1 (b-fwd)))
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 12 :imm12 64 :sh 0))
          (let ((b-short2 (b-fwd)))
            ;; x7=src_end, x8=src_safe(x7-40), x9=dst_end, x10=dst_safe(x9-48)
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 0 :rm 11))
            (emit (enc 'sub-addsub-imm-64 :rd 8 :rn 7 :imm12 40 :sh 0))
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 9 :rn 1 :rm 12))
            (emit (enc 'sub-addsub-imm-64 :rd 10 :rn 9 :imm12 48 :sh 0))

            (let ((loop-top n)
                  (done-bhi nil)
                  (done-b nil)
                  (bad-cbz nil)
                  (bad-blo nil)
                  (bad-bhs nil)
                  (bad-bhi nil))
              ;; Check cur_src <= src_safe && cur_dst <= dst_safe
              (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 5 :rm 8))
              (push (b-fwd) done-bhi)
              (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 6 :rm 10))
              (push (b-fwd) done-bhi)

              ;; Read token: x11 = ml_nib (low 4b), x12 = lits (high 4b), x5++
              (emit (enc 'ldrb-post :rt 11 :rn 5 :imm9 1)) ; post-idx [x5], #1
              (emit (enc 'ubfm-64 :n 1 :immr 4 :imms 7 :rn 11 :rd 12)) ; lits = token >> 4
              (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 3 :rn 11 :rd 11)) ; ml_nib = token & 15
              (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 12 :imm12 15 :sh 0))
              (let ((b-slow-lit (b-fwd)))
                ;; Fast literal copy (lits < 15): wild 16B load/store
                (emit-ldq 0 5 0)
                (emit-stq 0 6 0)
                (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 5 :rm 12))
                (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 12))

                (let ((after-lit n))
                  ;; Match offset (u16 LE) -> x13; x5 += 2
                  (emit (enc 'ldrh-post :rt 13 :rn 5 :imm9 2)) ; post-idx [x5], #2
                  (push (cons (b-fwd) 13) bad-cbz)
                  (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 6 :rm 13)) ; x14 = match_src
                  (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 14 :rm 1))
                  (push (b-fwd) bad-blo)

                  ;; Match length: if ml_nib == 15 -> slow_ml, else ml = ml_nib + 4
                  (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 15 :sh 0))
                  (let ((b-slow-ml (b-fwd)))
                    (emit (enc 'add-addsub-imm-64 :rd 11 :rn 11 :imm12 4 :sh 0))
                    (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 13 :imm12 16 :sh 0))
                    (let ((b-small-off (b-fwd)))
                      ;; off >= 16, 4 <= ml <= 18
                      (emit-ldq 0 14 0)
                      (emit-stq 0 6 0)
                      (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
                      (let ((b-adv1 (b-fwd)))
                        (emit-ldq 0 14 1)
                        (emit-stq 0 6 1)
                        (patch-bcond b-adv1 9)) ; B.LS (<= 16)
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 11))
                      (emit-b loop-top)

                      ;; 1 <= off < 16, 4 <= ml <= 18: branchless TBL 16B expand
                      (patch-bcond b-small-off 3) ; B.LO
                      (emit-ldq 0 14 0)
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 4 :rd 15 :rn 3 :rm 13)) ; tbl + off*16
                      (emit-ldq 1 15 0)
                      (emit-tbl 2 0 1)
                      (emit-stq 2 6 0)
                      (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
                      (let ((b-adv2 (b-fwd)))
                        ;; ml = 17..18: store 2nd 16B at cur_dst + step[off]
                        (emit (enc 'add-addsub-imm-64 :rd 15 :rn 3 :imm12 256 :sh 0))
                        (emit (enc 'ldrb-reg :rt 15 :rn 15 :rm 13 :option 3 :s 0)) ; step
                        (emit-ldq 0 6 0)
                        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 6 :rm 15))
                        (emit-stq 0 16 0)
                        (patch-bcond b-adv2 9)) ; B.LS
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 11))
                      (emit-b loop-top))

                    ;; ---- slow_lit (lits == 15) ----
                    (patch-bcond b-slow-lit 0) ; B.EQ
                    (emit (enc 'sub-addsub-imm-64 :rd 15 :rn 5 :imm12 1 :sh 0)) ; x15 = seq_src_start
                    (let ((lit-ext n))
                      (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 5 :rm 7))
                      (push (b-fwd) bad-bhs)
                      (emit (enc 'ldrb-post :rt 16 :rn 5 :imm9 1))
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 12 :rn 12 :rm 16))
                      (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 16 :imm12 255 :sh 0))
                      (emit-bcond 0 lit-ext)) ; B.EQ
                    ;; Check cur_src + lits + 24 <= src_end && cur_dst + lits + 48 <= dst_end
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 5 :rm 12))
                    (emit (enc 'add-addsub-imm-64 :rd 16 :rn 16 :imm12 24 :sh 0))
                    (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 16 :rm 7))
                    (let ((b-rb1 (b-fwd)))
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 6 :rm 12))
                      (emit (enc 'add-addsub-imm-64 :rd 16 :rn 16 :imm12 48 :sh 0))
                      (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 16 :rm 9))
                      (let ((b-rb2 (b-fwd)))
                        ;; 16B wild literal copy loop
                        (emit (enc 'add-addsub-imm-64 :rd 16 :rn 5 :imm12 0 :sh 0)) ; s
                        (emit (enc 'add-addsub-imm-64 :rd 17 :rn 6 :imm12 0 :sh 0)) ; d
                        (emit (enc 'add-addsub-imm-64 :rd 2 :rn 12 :imm12 0 :sh 0)) ; rem
                        (let ((xlit-top n))
                          (emit-ldq 0 16 0)
                          (emit-stq 0 17 0)
                          (emit (enc 'add-addsub-imm-64 :rd 16 :rn 16 :imm12 16 :sh 0))
                          (emit (enc 'add-addsub-imm-64 :rd 17 :rn 17 :imm12 16 :sh 0))
                          (emit (enc 'subs-addsub-imm-64 :rd 2 :rn 2 :imm12 16 :sh 0))
                          (emit-bcond 12 xlit-top)) ; B.GT (signed > 0)
                        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 5 :rm 12))
                        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 12))
                        (emit-b after-lit)
                        ;; Rollback cur_src -> x15 and exit cleanly
                        (patch-bcond b-rb1 8) ; B.HI
                        (patch-bcond b-rb2 8)
                        (emit (enc 'add-addsub-imm-64 :rd 5 :rn 15 :imm12 0 :sh 0))
                        (push (b-fwd) done-b)))

                    ;; ---- slow_ml (ml_nib == 15, ml >= 19) ----
                    (patch-bcond b-slow-ml 0) ; B.EQ
                    (emit (enc 'add-addsub-imm-64 :rd 11 :rn 11 :imm12 4 :sh 0))
                    (let ((ml-ext n))
                      (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 5 :rm 7))
                      (push (b-fwd) bad-bhs)
                      (emit (enc 'ldrb-post :rt 16 :rn 5 :imm9 1))
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 11 :rm 16))
                      (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 16 :imm12 255 :sh 0))
                      (emit-bcond 0 ml-ext))
                    ;; Check cur_dst + ml <= dst_end
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 6 :rm 11))
                    (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 16 :rm 9))
                    (push (b-fwd) bad-bhi)
                    ;; If within 32B of dst_end or 24B of src_end -> exact byte copy and exit
                    (emit (enc 'add-addsub-imm-64 :rd 16 :rn 16 :imm12 32 :sh 0))
                    (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 16 :rm 9))
                    (let ((b-ex1 (b-fwd)))
                      (emit (enc 'add-addsub-imm-64 :rd 16 :rn 5 :imm12 24 :sh 0))
                      (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 16 :rm 7))
                      (let ((b-ex2 (b-fwd)))
                        (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 13 :imm12 16 :sh 0))
                        (let ((b-lsm (b-fwd)))
                          ;; off >= 16: 16B wild match loop
                          (emit (enc 'add-addsub-imm-64 :rd 17 :rn 6 :imm12 0 :sh 0))
                          (emit (enc 'add-addsub-imm-64 :rd 2 :rn 11 :imm12 0 :sh 0))
                          (let ((xm-top n))
                            (emit-ldq 0 14 0)
                            (emit-stq 0 17 0)
                            (emit (enc 'add-addsub-imm-64 :rd 14 :rn 14 :imm12 16 :sh 0))
                            (emit (enc 'add-addsub-imm-64 :rd 17 :rn 17 :imm12 16 :sh 0))
                            (emit (enc 'subs-addsub-imm-64 :rd 2 :rn 2 :imm12 16 :sh 0))
                            (emit-bcond 12 xm-top)) ; B.GT
                          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 11))
                          (emit-b loop-top)

                          ;; 1 <= off < 16: TBL 16B expand + step loop
                          (patch-bcond b-lsm 3) ; B.LO
                          (emit-ldq 0 14 0)
                          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 4 :rd 15 :rn 3 :rm 13))
                          (emit-ldq 1 15 0)
                          (emit-tbl 2 0 1)
                          (emit-stq 2 6 0)
                          (emit (enc 'add-addsub-imm-64 :rd 15 :rn 3 :imm12 256 :sh 0))
                          (emit (enc 'ldrb-reg :rt 15 :rn 15 :rm 13 :option 3 :s 0)) ; step
                          (emit (enc 'add-addsub-imm-64 :rd 14 :rn 6 :imm12 0 :sh 0)) ; src = old dst
                          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 17 :rn 6 :rm 15)) ; dst + step
                          (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 2 :rn 11 :rm 15)) ; rem = ml - step
                          (let ((sm-top n))
                            (emit-ldq 0 14 0)
                            (emit-stq 0 17 0)
                            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 14 :rm 15))
                            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 17 :rn 17 :rm 15))
                            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 2 :rn 2 :rm 15))
                            (emit-bcond 12 sm-top)) ; B.GT
                          (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 11))
                          (emit-b loop-top))

                        ;; Exact byte-copy match on exit
                        (patch-bcond b-ex1 8) ; B.HI
                        (patch-bcond b-ex2 8)
                        (let ((ex-top n))
                          (emit (enc 'ldrb-post :rt 16 :rn 14 :imm9 1))
                          (emit (enc 'strb-post :rt 16 :rn 6 :imm9 1))
                          (emit (enc 'subs-addsub-imm-64 :rd 11 :rn 11 :imm12 1 :sh 0))
                          (emit-bcond 1 ex-top)) ; B.NE
                        (push (b-fwd) done-b))))

                  ;; ---- done ----
                  (patch-bcond b-short1 3) ; B.LO
                  (patch-bcond b-short2 3)
                  (dolist (at done-bhi) (patch-bcond at 8))
                  (dolist (at done-b) (patch-b at))
                  (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 5 :rm 0))
                  (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 1))
                  (emit (enc 'str-64-uimm :rt 5 :rn 4 :imm12 2))
                  (emit (enc 'str-64-uimm :rt 6 :rn 4 :imm12 3))
                  (emit (enc 'str-64-uimm :rt 31 :rn 4 :imm12 4)) ; err = 0 (xzr)
                  (let ((b-ret (b-fwd)))
                    ;; ---- bad ----
                    (dolist (pair bad-cbz) (patch-cbz (car pair) (cdr pair)))
                    (dolist (at bad-blo) (patch-bcond at 3))
                    (dolist (at bad-bhs) (patch-bcond at 2))
                    (dolist (at bad-bhi) (patch-bcond at 8))
                    (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 16))
                    (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 4))
                    (patch-b b-ret)
                    (emit (enc 'ret :rn 30))))))))
      (multiple-value-bind (bytes len) (a64-decomp-words-to-bytes words n)
        (values bytes len 0 pad)))))

  ;;; ---- AArch64 Inflate fast interior kernel (2-level 9b/8b LUT + branchless refill + TBL) ---
  (defun a64-emit-decomp-inflate (plan)
    "Emit an AAPCS64 Inflate fast-interior kernel from PLAN -> (values bytes len req pad)."
    (let* ((strat (getf plan :strategy))
           (shuf-name (and (consp strat) (getf strat :shuf-form)))
           (pad (or (getf plan :pad) 0))
           (words (make-array 768 :element-type '(unsigned-byte 32) :initial-element 0))
           (n 0))
      (unless shuf-name
        (return-from a64-emit-decomp-inflate (values nil 0 0 0)))
      (labels ((emit (w)
                 (setf (aref words n) (wrap 32 w))
                 (setq n (+ n 1)))
               (enc (name &rest fields)
                 (apply #'core:isa-encode 'isa.a64::a64 name fields))
               (b-fwd () (let ((at n)) (emit 0) at))
               (patch-b (at &optional (tgt n))
                 (setf (aref words at) (enc 'b-uncond :imm26 (ldb (byte 26 0) (- tgt at)))))
               (patch-bcond (at cond &optional (tgt n))
                 (setf (aref words at) (enc 'b-cond :imm19 (ldb (byte 19 0) (- tgt at)) :cond cond)))
               (patch-cbz (at rt &optional (tgt n))
                 (setf (aref words at) (enc 'cbz-64 :imm19 (ldb (byte 19 0) (- tgt at)) :rt rt)))
               (patch-tbz (at rt bit &optional (tgt n))
                 (setf (aref words at)
                       (enc 'tbz :b5 (ash bit -5) :b40 (logand bit 31)
                                 :imm14 (ldb (byte 14 0) (- tgt at)) :rt rt)))
               (patch-tbnz (at rt bit &optional (tgt n))
                 (setf (aref words at)
                       (enc 'tbnz :b5 (ash bit -5) :b40 (logand bit 31)
                                  :imm14 (ldb (byte 14 0) (- tgt at)) :rt rt)))
               (emit-b (tgt) (emit (enc 'b-uncond :imm26 (ldb (byte 26 0) (- tgt n)))))
               (emit-bcond (cond tgt) (emit (enc 'b-cond :imm19 (ldb (byte 19 0) (- tgt n)) :cond cond)))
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
               ;; Exact zero-overrun short copy (0..15 bytes) from srcr -> x6 (cur_out), len in x15.
               ;; Clobbers x16, x17; advances x6 += x15!
               (emit-short-copy (srcr)
                 (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 15 :imm12 8 :sh 0))
                 (let ((b-lt8 (b-fwd)))
                   (emit (enc 'ldr-64-uimm :rt 16 :rn srcr :imm12 0))
                   (emit (enc 'str-64-uimm :rt 16 :rn 6 :imm12 0))
                   (emit (enc 'sub-addsub-imm-64 :rd 17 :rn 15 :imm12 8 :sh 0))
                   (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn srcr :rm 17))
                   (emit (enc 'ldr-64-uimm :rt 16 :rn 16 :imm12 0))
                   (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 17 :rn 6 :rm 17))
                   (emit (enc 'str-64-uimm :rt 16 :rn 17 :imm12 0))
                   (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 15))
                   (let ((b-s1 (b-fwd)))
                     (patch-bcond b-lt8 3)
                     (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 15 :imm12 4 :sh 0))
                     (let ((b-lt4 (b-fwd)))
                       (emit (enc 'ldr-32-uimm :rt 16 :rn srcr :imm12 0))
                       (emit (enc 'str-32-uimm :rt 16 :rn 6 :imm12 0))
                       (emit (enc 'sub-addsub-imm-64 :rd 17 :rn 15 :imm12 4 :sh 0))
                       (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn srcr :rm 17))
                       (emit (enc 'ldr-32-uimm :rt 16 :rn 16 :imm12 0))
                       (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 17 :rn 6 :rm 17))
                       (emit (enc 'str-32-uimm :rt 16 :rn 17 :imm12 0))
                       (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 15))
                       (let ((b-s2 (b-fwd)))
                         (patch-bcond b-lt4 3)
                         (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 15 :imm12 2 :sh 0))
                         (let ((b-lt2 (b-fwd)))
                           (emit (enc 'ldrh-uimm :rt 16 :rn srcr :imm12 0))
                           (emit (enc 'strh-uimm :rt 16 :rn 6 :imm12 0))
                           (emit (enc 'sub-addsub-imm-64 :rd 17 :rn 15 :imm12 1 :sh 0))
                           (emit (enc 'ldrb-reg :rt 16 :rn srcr :rm 17 :option 3 :s 0))
                           (emit (enc 'strb-reg :rt 16 :rn 6 :rm 17 :option 3 :s 0))
                           (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 15))
                           (let ((b-s3 (b-fwd)))
                             (patch-bcond b-lt2 3)
                             (let ((b-zero (b-fwd)))
                               (emit (enc 'ldrb-uimm :rt 16 :rn srcr :imm12 0))
                               (emit (enc 'strb-post :rt 16 :rn 6 :imm9 1))
                               (patch-cbz b-zero 15))
                             (patch-b b-s3)))
                         (patch-b b-s2)))
                     (patch-b b-s1)))))
        ;; Register map (all AAPCS64 caller-saved, 0 callee spills; sp-16 = 16B TBL scratch):
        ;;   x0=src_start, x1=dst_start, x2=dfast_base(tbl+2048), x3=tbl, x4=state
        ;;   x5=cur_in, x6=cur_out, x7=in_safe, x8=out_safe
        ;;   x9=bits, x10=nbits, x11..x17=scratch
        (emit (enc 'sub-addsub-imm-64 :rd 31 :rn 31 :imm12 16 :sh 0)) ; sp -= 16
        (emit-add-off 2 3 2048) ; x2 = tbl + 2048 (dfast base!)
        (emit (enc 'ldr-64-uimm :rt 13 :rn 4 :imm12 0)) ; in_off
        (emit (enc 'ldr-64-uimm :rt 14 :rn 4 :imm12 1)) ; in_end_off
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 0 :rm 13))
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 7 :rn 0 :rm 14))
        (emit (enc 'ldr-64-uimm :rt 15 :rn 4 :imm12 2)) ; out_off
        (emit (enc 'ldr-64-uimm :rt 16 :rn 4 :imm12 3)) ; out_end_off
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 1 :rm 15))
        (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 8 :rn 1 :rm 16))
        (emit (enc 'ldr-64-uimm :rt 9 :rn 4 :imm12 4))  ; bits
        (emit (enc 'ldr-64-uimm :rt 10 :rn 4 :imm12 5)) ; nbits

        (let ((slow-blo nil) (slow-bhs nil) (slow-cbz nil) (slow-b nil)
              (eob-b nil) (err-bhi nil) (err-b nil)
              (non-lit-tbz nil) (loop-next-tbz nil) (loop-next-b nil))
          ;; Guard nbits >= 64, in_end - cur_in < 16, out_end - cur_out < 260
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 10 :imm12 64 :sh 0))
          (push (b-fwd) slow-bhs)
          (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 7 :rm 5))
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 16 :sh 0))
          (push (b-fwd) slow-blo)
          (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 8 :rm 6))
          (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 11 :imm12 260 :sh 0))
          (push (b-fwd) slow-blo)
          (emit (enc 'sub-addsub-imm-64 :rd 7 :rn 7 :imm12 16 :sh 0))  ; in_safe = in_end - 16
          (emit (enc 'sub-addsub-imm-64 :rd 8 :rn 8 :imm12 260 :sh 0)) ; out_safe = out_end - 260

          ;; ---- Main hot loop ----
          (let ((loop-top n))
            ;; 1. Unconditional branchless 64-bit refill (nbits 0..63 -> 56..63)
            (emit (enc 'ldr-64-uimm :rt 13 :rn 5 :imm12 0))
            (emit (enc 'lslv-64 :rd 13 :rn 13 :rm 10))
            (emit (enc 'orr-log-shift-64 :shift 0 :imm6 0 :rd 9 :rn 9 :rm 13))
            (emit (enc 'movz-64 :hw 0 :imm16 63 :rd 13))
            (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 10))
            (emit (enc 'ubfm-64 :n 1 :immr 3 :imms 63 :rn 13 :rd 13)) ; (63 - nbits) >> 3
            (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 5 :rm 13))
            (emit (enc 'movz-64 :hw 0 :imm16 56 :rd 13))
            (emit (enc 'orr-log-shift-64 :shift 0 :imm6 0 :rd 10 :rn 10 :rm 13)) ; nbits |= 56

            ;; 2. Symbol #1 & #2 (nbits >= 47 >= 35: non-lit goes straight to non_lit!)
            (dotimes (_k 2)
              (declare (ignore _k))
              (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 8 :rn 9 :rd 13)) ; bits & 511
              (emit (enc 'ldr-32-reg :rt 13 :rn 3 :rm 13 :option 3 :s 1))
              (push (b-fwd) non-lit-tbz) ; TBZ x13, #31 -> non_lit
              (emit (enc 'ubfm-64 :n 1 :immr 8 :imms 15 :rn 13 :rd 14))
              (emit (enc 'strb-post :rt 14 :rn 6 :imm9 1))
              (emit (enc 'lsrv-64 :rd 9 :rn 9 :rm 13))
              (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 7 :rn 13 :rd 14))
              (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 10 :rn 10 :rm 14)))

            ;; 3. Speculative Literals #3..#5 (non-lit -> loop-next to refill!)
            (dotimes (_k 3)
              (declare (ignore _k))
              (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 8 :rn 9 :rd 13)) ; bits & 511
              (emit (enc 'ldr-32-reg :rt 13 :rn 3 :rm 13 :option 3 :s 1))
              (push (b-fwd) loop-next-tbz) ; TBZ x13, #31 -> loop_next
              (emit (enc 'ubfm-64 :n 1 :immr 8 :imms 15 :rn 13 :rd 14))
              (emit (enc 'strb-post :rt 14 :rn 6 :imm9 1))
              (emit (enc 'lsrv-64 :rd 9 :rn 9 :rm 13))
              (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 7 :rn 13 :rd 14))
              (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 10 :rn 10 :rm 14)))
            (push (b-fwd) loop-next-b)

            ;; ---- non_lit: x13 = lfast entry (bit 31 = 0), x9 & x10 unmodified ----
            (dolist (at non-lit-tbz) (patch-tbz at 13 31))
            (let ((b-not-match (b-fwd)))
              ;; Match decode: tot1 is low 8b of x13; x11 = bits >> tot1; x12 = dfast[x11 & 255]
              (emit (enc 'lsrv-64 :rd 11 :rn 9 :rm 13))
              (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 7 :rn 11 :rd 12)) ; x11 & 255
              (emit (enc 'ldr-32-reg :rt 12 :rn 2 :rm 12 :option 3 :s 1)) ; x12 = dfast entry
              ;; If x12 == 0 -> slow; if bit 31 set -> dsub (bit30=1 -> slow) or err (bit30=0)!
              (push (b-fwd) slow-cbz)  ; CBZ x12 -> slow
              (let ((b-dist-hi (b-fwd)))
                ;; Commit litlen+lex -> x15 = len (3..258)
                (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 7 :rn 13 :rd 14))               ; x14 = tot1 (1..20)
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 10 :rn 10 :rm 14)) ; nbits -= tot1
                (emit (enc 'ubfm-64 :n 1 :immr 8 :imms 15 :rn 13 :rd 16))             ; x16 = clen (1..15)
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 14 :rm 16)) ; x14 = lex = tot1 - clen
                (emit (enc 'lsrv-64 :rd 16 :rn 9 :rm 16))                             ; x16 = old_bits >> clen
                (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 17))
                (emit (enc 'lslv-64 :rd 17 :rn 17 :rm 14))
                (emit (enc 'sub-addsub-imm-64 :rd 17 :rn 17 :imm12 1 :sh 0))          ; x17 = (1<<lex)-1
                (emit (enc 'and-log-shift-64 :shift 0 :imm6 0 :rd 16 :rn 16 :rm 17))  ; x16 = len_extra
                (emit (enc 'ubfm-64 :n 1 :immr 16 :imms 24 :rn 13 :rd 15))            ; x15 = len_base
                (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 15 :rn 15 :rm 16)); x15 = len!

                ;; Commit dist -> x13 = dist (1..32768), x9 = x11 >> tot2, x10 -= tot2
                (emit (enc 'lsrv-64 :rd 9 :rn 11 :rm 12))                             ; x9 = new bits!
                (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 7 :rn 12 :rd 14))              ; x14 = tot2 (1..28)
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 10 :rn 10 :rm 14)); nbits -= tot2!
                (emit (enc 'ubfm-64 :n 1 :immr 8 :imms 15 :rn 12 :rd 16))             ; x16 = dclen (1..15)
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 14 :rm 16)) ; x14 = dex = tot2 - dclen
                (emit (enc 'lsrv-64 :rd 16 :rn 11 :rm 16))                            ; x16 = x11 >> dclen
                (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 17))
                (emit (enc 'lslv-64 :rd 17 :rn 17 :rm 14))
                (emit (enc 'sub-addsub-imm-64 :rd 17 :rn 17 :imm12 1 :sh 0))          ; x17 = (1<<dex)-1
                (emit (enc 'and-log-shift-64 :shift 0 :imm6 0 :rd 16 :rn 16 :rm 17))  ; x16 = dist_extra
                (emit (enc 'ubfm-64 :n 1 :immr 16 :imms 30 :rn 12 :rd 13))            ; x13 = dist_base
                (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 13 :rn 13 :rm 16)); x13 = dist!

                ;; Bounds check: dist <= cur_out - dst_start
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 6 :rm 1))
                (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 13 :rm 16))
                (push (b-fwd) err-bhi)

                ;; x14 = msrc = cur_out - dist
                (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 14 :rn 6 :rm 13))

                ;; Exact zero-overrun match copy: x14=msrc, x6=cur_out, x15=len, x13=dist
                (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 13 :imm12 16 :sh 0))
                (let ((b-small (b-fwd)))
                  (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 15 :imm12 16 :sh 0))
                  (let ((b-short16 (b-fwd)))
                    ;; dist >= 16, len >= 16: 16B loop + overlapping-end 16B tail
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 11 :rn 14 :rm 15))
                    (emit (enc 'sub-addsub-imm-64 :rd 11 :rn 11 :imm12 16 :sh 0))
                    (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 12 :rn 6 :rm 15))
                    (emit (enc 'sub-addsub-imm-64 :rd 12 :rn 12 :imm12 16 :sh 0))
                    (let ((cp16-top n))
                      (emit-ldq 0 14 0)
                      (emit-stq 0 6 0)
                      (emit (enc 'add-addsub-imm-64 :rd 14 :rn 14 :imm12 16 :sh 0))
                      (emit (enc 'add-addsub-imm-64 :rd 6 :rn 6 :imm12 16 :sh 0))
                      (emit (enc 'subs-addsub-imm-64 :rd 15 :rn 15 :imm12 16 :sh 0))
                      (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 15 :imm12 16 :sh 0))
                      (emit-bcond 8 cp16-top)) ; B.HI
                    (emit-ldq 0 11 0)
                    (emit-stq 0 12 0)
                    (emit (enc 'add-addsub-imm-64 :rd 6 :rn 12 :imm12 16 :sh 0))
                    (push (b-fwd) loop-next-b)
                    ;; dist >= 16, 3 <= len < 16
                    (patch-bcond b-short16 3)
                    (emit-short-copy 14)
                    (push (b-fwd) loop-next-b))

                  ;; small_dist (1 <= dist < 16): TBL 16B broadcast -> [sp] + step loop + exact tail
                  (patch-bcond b-small 3)
                  (emit-ldq 0 14 0)
                  (emit-add-off 16 3 6144)
                  (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 4 :rd 16 :rn 16 :rm 13))
                  (emit-ldq 1 16 0)
                  (emit-tbl 0 0 1)
                  (emit-stq 0 31 0) ; [sp+0..15]
                  (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 15 :imm12 16 :sh 0))
                  (let ((b-sm-short (b-fwd)))
                    (emit-add-off 16 3 6400)
                    (emit (enc 'ldrb-reg :rt 14 :rn 16 :rm 13 :option 3 :s 0)) ; step (9..16)
                    (let ((sm-top n))
                      (emit-stq 0 6 0)
                      (emit (enc 'add-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 14))
                      (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 15 :rn 15 :rm 14))
                      (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 15 :imm12 16 :sh 0))
                      (emit-bcond 2 sm-top)) ; B.HS
                    (patch-bcond b-sm-short 3))
                  (emit (enc 'add-addsub-imm-64 :rd 14 :rn 31 :imm12 0 :sh 0)) ; x14 = sp
                  (emit-short-copy 14)
                  (push (b-fwd) loop-next-b))

                ;; dist_hi (bit 31 set): bit 30 = 1 -> dsub (fall back to slow); bit 30 = 0 -> invalid!
                (patch-tbnz b-dist-hi 12 31)
                (let ((b-dist-err (b-fwd)))
                  (push (b-fwd) slow-b)
                  (patch-tbz b-dist-err 12 30)
                  (push (b-fwd) err-b)))

              ;; ---- not_match: EOB (bit 29), invalid (bit 28), sub (bit 27 -> slow), or unassigned (0) ----
              (patch-tbz b-not-match 13 30)
              (let ((b-slow-lit (b-fwd)))
                (let ((b-sub-lit (b-fwd)))
                  (let ((b-not-eob (b-fwd)))
                    ;; EOB: consume clen bits and exit with status = 1
                    (emit (enc 'lsrv-64 :rd 9 :rn 9 :rm 13))
                    (emit (enc 'ubfm-64 :n 1 :immr 0 :imms 7 :rn 13 :rd 14))
                    (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 10 :rn 10 :rm 14))
                    (push (b-fwd) eob-b)
                    (patch-tbz b-not-eob 13 29)
                    (push (b-fwd) err-b))
                  (patch-tbnz b-sub-lit 13 27)
                  (push (b-fwd) slow-b))
                (patch-cbz b-slow-lit 13)
                (push (b-fwd) slow-b)))

            ;; ---- loop_next: check interior bounds and loop ----
            (dolist (at loop-next-tbz) (patch-tbz at 13 31))
            (dolist (at loop-next-b) (patch-b at))
            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 5 :rm 7))
            (push (b-fwd) slow-bhs)
            (emit (enc 'subs-addsub-shift-64 :shift 0 :imm6 0 :rd 31 :rn 6 :rm 8))
            (emit-bcond 3 loop-top)) ; B.LO

          ;; ---- Exit paths ----
          (dolist (at slow-blo) (patch-bcond at 3))
          (dolist (at slow-bhs) (patch-bcond at 2))
          (dolist (at slow-cbz) (patch-cbz at 12))
          (dolist (at slow-b) (patch-b at))
          (emit (enc 'str-64-uimm :rt 31 :rn 4 :imm12 6)) ; status = 0
          (let ((b-ex1 (b-fwd)))
            (dolist (at eob-b) (patch-b at))
            (emit (enc 'movz-64 :hw 0 :imm16 1 :rd 16))
            (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 6)) ; status = 1
            (let ((b-ex2 (b-fwd)))
              (dolist (at err-bhi) (patch-bcond at 8))
              (dolist (at err-b) (patch-b at))
              (emit (enc 'movz-64 :hw 0 :imm16 2 :rd 16))
              (emit (enc 'str-64-uimm :rt 16 :rn 4 :imm12 6)) ; status = 2
              (patch-b b-ex1)
              (patch-b b-ex2)
              ;; Mask upper bits of x9 above x10 so returned BITS has strict zero upper bits
              (emit (enc 'subs-addsub-imm-64 :rd 31 :rn 10 :imm12 64 :sh 0))
              (let ((b-full64 (b-fwd)))
                (let ((b-zero-bits (b-fwd)))
                  (emit (enc 'movz-64 :hw 0 :imm16 64 :rd 16))
                  (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 16 :rn 16 :rm 10))
                  (emit (enc 'lslv-64 :rd 9 :rn 9 :rm 16))
                  (emit (enc 'lsrv-64 :rd 9 :rn 9 :rm 16))
                  (let ((b-bits-ok (b-fwd)))
                    (patch-cbz b-zero-bits 10)
                    (emit (enc 'movz-64 :hw 0 :imm16 0 :rd 9))
                    (patch-b b-bits-ok)))
                (patch-bcond b-full64 2)) ; B.HS
              ;; Store updated in_off, out_off, bits, nbits back into state
              (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 5 :rn 5 :rm 0))
              (emit (enc 'sub-addsub-shift-64 :shift 0 :imm6 0 :rd 6 :rn 6 :rm 1))
              (emit (enc 'str-64-uimm :rt 5 :rn 4 :imm12 0))
              (emit (enc 'str-64-uimm :rt 6 :rn 4 :imm12 2))
              (emit (enc 'str-64-uimm :rt 9 :rn 4 :imm12 4))
              (emit (enc 'str-64-uimm :rt 10 :rn 4 :imm12 5))
              (emit (enc 'add-addsub-imm-64 :rd 31 :rn 31 :imm12 16 :sh 0))
              (emit (enc 'ret :rn 30))))))
      (multiple-value-bind (bytes len) (a64-decomp-words-to-bytes words n)
        (values bytes len 0 pad)))))
