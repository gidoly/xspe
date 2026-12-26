;;;; emitidiom.lisp - declarative host-neutral JIT loop-idiom fast-path emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Single host-neutral code generator for src/rec/idiom.lisp's verified self-loop idioms
;;;; (copy, fill). Host registers, vector tiers, feature gates, and DEFINSN encodings live in
;;;; one declarative descriptor table (*JID-HOST-SPECS*); alias/loop widths, single-vector
;;;; step ladders, feature-tier selection, chunk emitters, and bulk loops are derived at
;;;; compile time for the active CPU host (other hosts compile a no-op stub).

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *jid-host-specs*
    '((:x86-64
       :pkg :isa.x86
       :form-fn "X86-FORM-NAMED"
       :feature-var "*REC-X86-FEATURE-BITS*"
       :feature-fn "REC-X86-FEATURE-BIT"
       :regs (:budget 0 :cnt 2 :lim 11 :save 11 :dst 8 :src 1 :val 0 :rem 2)
       :post-inc nil
       :byte (:load movzx.r32.r/m8 :store mov.r/m8.r8)
       :tiers
       ((:id 2 :vec 64
         :features (:avx :avx2 :avx512f :avx512bw)
         :check-forms ("VMOVDQU64.ZMM.ZMM/M512" "VPBROADCASTB.ZMM.R32"
                       "VPCMPEQB.K.ZMM.ZMM/M512" "KMOVQ.R64.K")
         :load vmovdqu64.zmm.zmm/m512 :store vmovdqu64.zmm/m512.zmm
         :splat (vpbroadcastb.zmm.r32) :epilogue vzeroupper)
        (:id 1 :vec 32
         :features (:avx :avx2)
         :load vmovdqu.ymm.ymm/m256 :store vmovdqu.ymm/m256.ymm
         :splat (movd.xmm.r/m32 vpbroadcastb.ymm.xmm/m8) :epilogue vzeroupper)
        (:id 0 :vec 16
         :load movdqu.xmm.xmm/m128 :store movdqu.xmm/m128.xmm
         :splat (movd.xmm.r/m32 punpcklbw.xmm.xmm/m128
                 punpcklwd.xmm.xmm/m128 pshufd.xmm.xmm/m128.imm8))))
      (:a64
       :pkg :isa.a64
       :regs (:budget 0 :cnt 1 :lim 5 :save 7 :dst 3 :src 4 :val 6 :rem 5)
       :post-inc t
       :byte (:load (ldrb-post :rt :val :rn :src :imm9 1)
              :store (strb-post :rt :val :rn :dst :imm9 1))
       :tiers
       ((:id 0 :vec 16
         :pair-load (ldp-fpsimd :opc 2 :rt 0 :rt2 1 :rn :src :imm7 2)
         :pair-store (stp-fpsimd :opc 2 :rt 0 :rt2 1 :rn :dst :imm7 2)
         :pair-fill (stp-fpsimd :opc 2 :rt 0 :rt2 0 :rn :dst :imm7 2)
         :load (ldr-v-q-post :size 0 :rt 0 :rn :src :imm9 16)
         :store (str-v-q-post :size 0 :rt 0 :rn :dst :imm9 16)
         :splat ((dup-advsimd-gen :q 1 :imm5 1 :rn :val :rd 0)))))))

  (defun jid-active-host ()
    (let* ((hk (and (fboundp 'rec-host-key) (rec-host-key)))
           (entry (and hk (assoc hk *jid-host-specs*))))
      (when (and entry (find-package (getf (cdr entry) :pkg)))
        (values hk (cdr entry)))))

  (defun jid-feature-var-bound-p (spec)
    (let* ((vname (getf spec :feature-var))
           (sym (and vname (find-symbol vname :rec))))
      (or (null vname) (and sym (boundp sym)))))

  (defun jid-tier-available-p (spec tier)
    (let ((checks (getf tier :check-forms)))
      (if (null checks)
          t
          (let* ((pkg (find-package (getf spec :pkg)))
                 (fname (getf spec :form-fn))
                 (fn (and pkg fname (find-symbol fname pkg))))
            (and fn (fboundp fn) (jid-feature-var-bound-p spec)
                 (every (lambda (name) (funcall fn (intern name pkg))) checks))))))

  (defun jid-tier-mask (spec tier)
    (let* ((feats (getf tier :features))
           (fname (getf spec :feature-fn))
           (fn (and feats fname (find-symbol fname :rec))))
      (if (and fn (fboundp fn) (jid-feature-var-bound-p spec))
          (reduce #'logior feats
                  :key (lambda (kw) (ash 1 (funcall fn kw)))
                  :initial-value 0)
          0)))

  (defun jid-active-tiers (spec)
    (remove-if-not (lambda (tr) (jid-tier-available-p spec tr))
                   (getf spec :tiers)))

  (defun jid-a64-insn (template regs)
    `(rec-a64 (a64w ,(first template)
                    ,@(loop for (k v) on (rest template) by #'cddr
                            collect k
                            collect (if (and (keywordp v) (getf regs v)) (getf regs v) v)))))

  (defun jid-x86-imm (imm8 imm32 reg imm)
    (if (integerp imm)
        `(rec-x86 (rec-form ,(if (< imm 128) imm8 imm32)) 0 ,reg 0 ,imm)
        `(if (< ,imm 128)
             (rec-x86 (rec-form ,imm8) 0 ,reg 0 ,imm)
             (rec-x86 (rec-form ,imm32) 0 ,reg 0 ,imm))))

  (defun jid-x86-jback (form target)
    `(let ((rel (wrap 32 (- ,target (+ *rec-pos* 6)))))
       (declare (type u32 rel))
       (rec-x86 (rec-form ,form) 0 0 0 rel)))

  (defun jid-a64-bback (cond-code target)
    `(rec-a64 (a64w b-cond :cond ,cond-code
                    :imm19 (ldb (byte 19 2) (wrap 64 (- ,target *rec-pos*))))))

  (defun jid-op (host op &optional a b c)
    "Expand one host-native scalar, branch, or chain primitive at compile time."
    (ecase host
      (:x86-64
       (ecase op
         ((:add-imm :sub-imm)
          (if (eq op :add-imm)
              (jid-x86-imm 'add.r/m64.imm8 'add.r/m64.imm32 a b)
              (jid-x86-imm 'sub.r/m64.imm8 'sub.r/m64.imm32 a b)))
         ((:add-reg :sub-reg)
          `(rec-x86 (rec-form ,(if (eq op :add-reg) 'add.r/m64.r64 'sub.r/m64.r64)) ,b ,a 0 0))
         (:br-lt-imm `(progn ,(jid-x86-imm 'cmp.r/m64.imm8 'cmp.r/m64.imm32 a b)
                             (rec-x86 (rec-form jb.rel32) 0 0 0 0) *rec-pos*))
         ((:br-gt-reg :br-le-reg)
          `(progn (rec-x86 (rec-form cmp.r/m64.r64) ,b ,a 0 0)
                  (rec-x86 (rec-form ,(if (eq op :br-gt-reg) 'ja.rel32 'jbe.rel32)) 0 0 0 0) *rec-pos*))
         ((:br-z :br-nz)
          `(progn (rec-x86 (rec-form test.r/m64.r64) ,a ,a 0 0)
                  (rec-x86 (rec-form ,(if (eq op :br-z) 'je.rel32 'jne.rel32)) 0 0 0 0) *rec-pos*))
         (:jmp '(progn (rec-x86 (rec-form jmp.rel32) 0 0 0 0) *rec-pos*))
         (:loop-ge-imm `(progn ,(jid-x86-imm 'cmp.r/m64.imm8 'cmp.r/m64.imm32 a b)
                               ,(jid-x86-jback 'jae.rel32 c)))
         (:dec-loop-nz `(progn (rec-x86 (rec-form sub.r/m64.imm8) 0 ,a 0 1)
                               ,(jid-x86-jback 'jne.rel32 b)))
         (:load-u8-disp `(jid-x86-m (rec-form movzx.r32.r/m8) ,a ,b ,c))
         (:budget-iters
          `(progn
             (rec-x86-at (rec-glue :load 64) 1 4 (rec-chain-arg) 0)
             (rec-x86-at (rec-glue :load 32) 0 1 4 0)
             (cond ((= ,a 1) nil)
                   ((= ,a 2) (rec-x86 (rec-form shr.r/m64.imm8) 0 0 0 1))
                   ((= ,a 4) (rec-x86 (rec-form shr.r/m64.imm8) 0 0 0 2))
                   ((= ,a 8) (rec-x86 (rec-form shr.r/m64.imm8) 0 0 0 3))
                   (t (rec-x86 (rec-form mov.r64.imm64) 0 2 0 (jid-recip64 ,a))
                      (rec-x86 (rec-form mul.r/m64) 0 2 0 0)
                      (rec-mov 0 2)))))
         (:debit-chain
          `(progn
             (rec-x86 (rec-form imul.r64.r/m64.imm32) 8 ,a 0 ,b)
             (rec-x86-at (rec-glue :load 64) 1 4 (rec-chain-arg) 0)
             (rec-x86-at (rec-form add.r/m32.r32) 8 1 0 0)
             (rec-x86-at (rec-form sub.r/m32.r32) 8 1 4 0)
             (rec-x86-at (rec-form add.r/m32.r32) 8 1 16 0)))
         (:finish-chain
          `(progn
             (rec-x86 (rec-form imul.r64.r/m64.imm32) 8 ,a 0 ,b)
             (rec-x86-at (rec-glue :load 64) 1 4 (rec-chain-arg) 0)
             (rec-x86-at (rec-form sub.r/m32.r32) 8 1 4 0)
             (rec-x86-at (rec-form add.r/m32.r32) 8 1 16 0)
             (rec-x86-at (rec-form mov.r/m64.imm32) 0 1 8 0)
             (rec-mov 0 8)
             (let ((rel (wrap 32 (- *rec-exit* (+ *rec-pos* 5)))))
               (declare (type u32 rel))
               (rec-x86 (rec-form jmp.rel32) 0 0 0 rel))))))
      (:a64
       (ecase op
         ((:add-imm :sub-imm)
          `(rec-a64 (a64w ,(if (eq op :add-imm) 'add-addsub-imm-64 'sub-addsub-imm-64) :rd ,a :rn ,a :imm12 ,b :sh 0)))
         ((:add-reg :sub-reg)
          `(rec-a64 (a64w ,(if (eq op :add-reg) 'add-addsub-shift-64 'sub-addsub-shift-64) :rd ,a :rn ,a :rm ,b :shift 0 :imm6 0)))
         (:br-lt-imm `(progn (rec-a64 (a64w subs-addsub-imm-64 :rd +a64-zr+ :rn ,a :imm12 ,b :sh 0))
                             (rec-a64-bcond 3)))
         (:br-gt-reg `(progn (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn ,b :rm ,a :shift 0 :imm6 0))
                             (rec-a64-bcond 3)))
         (:br-le-reg `(progn (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn ,a :rm ,b :shift 0 :imm6 0))
                             (rec-a64-bcond 9)))
         ((:br-z :br-nz)
          `(progn (rec-a64 (a64w ,(if (eq op :br-z) 'cbz-64 'cbnz-64) :rt ,a :imm19 0)) *rec-pos*))
         (:jmp '(progn (rec-a64 (a64w b-uncond :imm26 0)) *rec-pos*))
         (:loop-ge-imm `(progn (rec-a64 (a64w subs-addsub-imm-64 :rd +a64-zr+ :rn ,a :imm12 ,b :sh 0))
                               ,(jid-a64-bback 2 c)))
         (:dec-loop-nz `(progn (rec-a64 (a64w subs-addsub-imm-64 :rd ,a :rn ,a :imm12 1 :sh 0))
                               ,(jid-a64-bback 1 b)))
         (:load-u8-disp `(rec-a64 (a64w ldrb-unscaled :rt ,a :rn ,b :imm9 (ldb (byte 9 0) ,c))))
         (:budget-iters
          `(progn
             (rec-a64 (a64w ldr-64-uimm :rt 2 :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
             (rec-a64 (a64w ldr-32-uimm :rt 0 :rn 2 :imm12 1))
             (unless (= ,a 1)
               (rec-mov-imm 3 (jid-recip64 ,a))
               (rec-a64 (a64w umulh :rd 0 :rn 0 :rm 3)))))
         (:debit-chain
          `(progn
             (rec-mov-imm 6 ,b)
             (rec-a64 (a64w madd-64 :rd 0 :rn ,a :rm 6 :ra +a64-zr+))
             (rec-a64 (a64w ldr-64-uimm :rt 2 :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
             (rec-a64 (a64w ldr-32-uimm :rt 3 :rn 2 :imm12 0))
             (rec-a64 (a64w add-addsub-shift-32 :rd 3 :rn 3 :rm 0 :shift 0 :imm6 0))
             (rec-a64 (a64w str-32-uimm :rt 3 :rn 2 :imm12 0))
             (rec-a64 (a64w ldr-32-uimm :rt 3 :rn 2 :imm12 1))
             (rec-a64 (a64w sub-addsub-shift-32 :rd 3 :rn 3 :rm 0 :shift 0 :imm6 0))
             (rec-a64 (a64w str-32-uimm :rt 3 :rn 2 :imm12 1))
             (rec-a64 (a64w ldr-32-uimm :rt 3 :rn 2 :imm12 4))
             (rec-a64 (a64w add-addsub-shift-32 :rd 3 :rn 3 :rm 0 :shift 0 :imm6 0))
             (rec-a64 (a64w str-32-uimm :rt 3 :rn 2 :imm12 4))))
         (:finish-chain
          `(progn
             (rec-mov-imm 6 ,b)
             (rec-a64 (a64w madd-64 :rd 0 :rn ,a :rm 6 :ra +a64-zr+))
             (rec-a64 (a64w ldr-64-uimm :rt 2 :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
             (rec-a64 (a64w ldr-32-uimm :rt 3 :rn 2 :imm12 1))
             (rec-a64 (a64w sub-addsub-shift-32 :rd 3 :rn 3 :rm 0 :shift 0 :imm6 0))
             (rec-a64 (a64w str-32-uimm :rt 3 :rn 2 :imm12 1))
             (rec-a64 (a64w ldr-32-uimm :rt 3 :rn 2 :imm12 4))
             (rec-a64 (a64w add-addsub-shift-32 :rd 3 :rn 3 :rm 0 :shift 0 :imm6 0))
             (rec-a64 (a64w str-32-uimm :rt 3 :rn 2 :imm12 4))
             (rec-a64 (a64w str-64-uimm :rt +a64-zr+ :rn 2 :imm12 1))
             (rec-a64 (a64w b-uncond :imm26 (ldb (byte 26 2) (wrap 64 (- *rec-exit* *rec-pos*)))))))))))

  (defun jid-chunk-forms (host spec tiers tier-entry is-copy width)
    "Derive copy or fill chunk emission for WIDTH bytes from the host tier table."
    (let* ((regs (getf spec :regs))
           (r-dst (getf regs :dst)) (r-src (getf regs :src)) (r-val (getf regs :val))
           (vec (getf tier-entry :vec))
           (single (find width tiers :key (lambda (tr) (getf tr :vec))))
           (byte-ops (getf spec :byte))
           (insns
             (ecase host
               (:x86-64
                (cond
                  ((= width 1)
                   `(,@(when is-copy `((jid-x86-m (rec-form ,(getf byte-ops :load)) ,r-val ,r-src 0)))
                     (jid-x86-m (rec-form ,(getf byte-ops :store)) ,r-val ,r-dst 0)))
                  ((= width (* 2 vec))
                   (let ((ld (getf tier-entry :load)) (st (getf tier-entry :store)))
                     `(,@(when is-copy
                           `((jid-x86-m (rec-form ,ld) 0 ,r-src 0)
                             (jid-x86-m (rec-form ,ld) 1 ,r-src ,vec)))
                       (jid-x86-m (rec-form ,st) 0 ,r-dst 0)
                       (jid-x86-m (rec-form ,st) ,(if is-copy 1 0) ,r-dst ,vec))))
                  (t
                   `(,@(when is-copy `((jid-x86-m (rec-form ,(getf single :load)) 0 ,r-src 0)))
                     (jid-x86-m (rec-form ,(getf single :store)) 0 ,r-dst 0)))))
               (:a64
                (cond
                  ((= width 1)
                   (append (when is-copy (list (jid-a64-insn (getf byte-ops :load) regs)))
                           (list (jid-a64-insn (getf byte-ops :store) regs))))
                  ((= width (* 2 vec))
                   (if is-copy
                       (list (jid-a64-insn (getf tier-entry :pair-load) regs)
                             (jid-a64-insn (getf tier-entry :pair-store) regs))
                       (list (jid-a64-insn (getf tier-entry :pair-fill) regs))))
                  (t
                   (append (when is-copy (list (jid-a64-insn (getf single :load) regs)))
                           (list (jid-a64-insn (getf single :store) regs)))))))))
      (if (getf spec :post-inc)
          insns
          (append insns
                  (when is-copy (list (jid-op host :add-imm r-src width)))
                  (list (jid-op host :add-imm r-dst width))))))

  (defun jid-splat-forms (host spec tier-entry)
    (let ((regs (getf spec :regs)))
      (ecase host
        (:x86-64 (loop for mn in (getf tier-entry :splat)
                       collect `(rec-x86 (rec-form ,mn) 0 0 0 0)))
        (:a64    (loop for tmpl in (getf tier-entry :splat)
                       collect (jid-a64-insn tmpl regs))))))

  (defun jid-emit-bulk-forms (host spec tiers is-copy)
    "Build the compile-time specialized bulk copy or fill emitter body from TIERS."
    (let* ((r-cnt (getf (getf spec :regs) :cnt))
           (base-tier (car (last tiers)))
           (min-vec (getf base-tier :vec))
           (tier-branches
             (loop for tr in tiers
                   for tid = (getf tr :id)
                   for vec = (getf tr :vec)
                   for loop-w = (* 2 vec)
                   for pre-singles = (loop for s in tiers
                                           for sw = (getf s :vec)
                                           when (and (<= sw vec) (> sw min-vec))
                                           collect sw)
                   for epi = (getf tr :epilogue)
                   collect `((= tier ,tid)
                             ,@(unless is-copy (jid-splat-forms host spec tr))
                             (setq skip-loop ,(jid-op host :br-lt-imm r-cnt loop-w))
                             (setq lbl-loop *rec-pos*)
                             ,@(jid-chunk-forms host spec tiers tr is-copy loop-w)
                             ,(jid-op host :sub-imm r-cnt loop-w)
                             ,(jid-op host :loop-ge-imm r-cnt loop-w 'lbl-loop)
                             (rec-patch-rel32 skip-loop)
                             ,@(loop for sw in pre-singles
                                     append `((setq skip-s ,(jid-op host :br-lt-imm r-cnt sw))
                                              ,@(jid-chunk-forms host spec tiers tr is-copy sw)
                                              ,(jid-op host :sub-imm r-cnt sw)
                                              (rec-patch-rel32 skip-s)))
                             ,@(when epi `((rec-x86 (rec-form ,epi) 0 0 0 0)))))))
      `(let ((lbl-loop 0) (skip-loop 0) (skip-s 0) (lbl-tail 0) (skip-tail 0))
         (declare (type u32 lbl-loop skip-loop skip-s lbl-tail skip-tail) (ignorable skip-s))
         ,(if (= (length tier-branches) 1)
              `(progn ,@(cdar tier-branches))
              `(cond ,@(butlast tier-branches) (t ,@(cdr (car (last tier-branches))))))
         (setq skip-s ,(jid-op host :br-lt-imm r-cnt min-vec))
         ,@(jid-chunk-forms host spec tiers base-tier is-copy min-vec)
         ,(jid-op host :sub-imm r-cnt min-vec)
         (rec-patch-rel32 skip-s)
         (setq skip-tail ,(jid-op host :br-z r-cnt))
         (setq lbl-tail *rec-pos*)
         ,@(jid-chunk-forms host spec tiers base-tier is-copy 1)
         ,(jid-op host :dec-loop-nz r-cnt 'lbl-tail)
         (rec-patch-rel32 skip-tail)
         nil))))

(defmacro define-rec-jit-idiom ()
  (multiple-value-bind (host spec) (jid-active-host)
    (if host
        (let* ((regs (getf spec :regs))
               (r-budget (getf regs :budget)) (r-cnt (getf regs :cnt))
               (r-lim (getf regs :lim))       (r-save (getf regs :save))
               (r-dst (getf regs :dst))       (r-src (getf regs :src))
               (r-val (getf regs :val))       (r-rem (getf regs :rem))
               (tiers (jid-active-tiers spec))
               (tier-conds (loop for tr in (butlast tiers)
                                 for mask = (jid-tier-mask spec tr)
                                 collect `((and (/= ,mask 0)
                                                (= (logand *rec-host-features* ,mask) ,mask))
                                           ,(getf tr :id))))
               (alias-conds (loop for tr in (butlast tiers)
                                  collect `((= tier ,(getf tr :id)) ,(* 2 (getf tr :vec)))))
               (base-alias (* 2 (getf (car (last tiers)) :vec))))
          `(progn
             ,@(when (eq host :x86-64)
                 `((defun jid-x86-m (form reg base disp)
                     (declare (type u32 form) (type u8 reg base) (type (signed-byte 32) disp))
                     (rec-emit-m form reg base (rec-no-index) 1 disp 0 0)
                     nil)))

             (defun jid-host-tier ()
               "Active host vector tier derived from *JID-HOST-SPECS* gated on *REC-HOST-FEATURES*."
               ,(if (null tier-conds)
                    (getf (car (last tiers)) :id)
                    `(cond ,@tier-conds (t ,(getf (car (last tiers)) :id)))))

             (defun jid-alias-width (tier)
               "Minimum safe non-aliasing forward distance (dst - src) for host vector TIER."
               (declare (type u8 tier) (ignorable tier))
               ,(if (null alias-conds) base-alias `(cond ,@alias-conds (t ,base-alias))))

             (defun jid-emit-copy-bulk (tier)
               "Copy :cnt bytes from [:src] to [:dst] (non-aliasing, :cnt >= 16). Advances :src/:dst, zeroes :cnt."
               (declare (type u8 tier) (ignorable tier))
               ,(jid-emit-bulk-forms host spec tiers t))

             (defun jid-emit-fill-bulk (tier)
               "Fill :cnt bytes at [:dst] with low byte of :val (:cnt >= 16). Advances :dst, zeroes :cnt."
               (declare (type u8 tier) (ignorable tier))
               ,(jid-emit-bulk-forms host spec tiers nil))

             (defun rec-jit-emit-idiom-fastpath ()
               "Emit guarded host-native vector fast-path prefix for the matched JIT self-loop."
               (when (or (/= *rec-chain* 1) (= *rec-aot* 1) (= *jid-op* +jid-none+)
                         (= *rec-idiom-ram-limit* 0)
                         ,(and (boundp 'core:*code-watches*) core:*code-watches* t))
                 (return-from rec-jit-emit-idiom-fastpath nil))
               (unless (or (= *jid-op* +jid-copy+) (= *jid-op* +jid-fill+))
                 (return-from rec-jit-emit-idiom-fastpath nil))
               (let* ((tier (jid-host-tier))
                      (vec-w (jid-alias-width tier))
                      (ram-lim *rec-idiom-ram-limit*)
                      (insns *jid-insns*)
                      (peel (= *jid-flags-written* 1))
                      (min-k (if peel 17 16))
                      (fb1 0) (fb2 0) (fb3 0) (fb4 0) (fb5 0) (fb6 0))
                 (declare (type u8 tier) (type u32 vec-w insns min-k fb1 fb2 fb3 fb4 fb5 fb6)
                          (type u64 ram-lim))
                 ;; 1. Exact budget iterations: r-budget = floor(chain->left / insns) >= min-k (17 when peeling 1)
                 ,(jid-op host :budget-iters 'insns)
                 (setq fb1 ,(jid-op host :br-lt-imm r-budget 'min-k))
                 ;; 2. k = min(guest_cnt, r-budget) >= min-k (unsigned: cnt=0 or cnt<min-k falls through to scalar)
                 (rec-load-gpr ,r-cnt *jid-cnt*)
                 (let ((keep ,(jid-op host :br-le-reg r-cnt r-budget)))
                   (declare (type u32 keep))
                   (rec-mov ,r-cnt ,r-budget)
                   (rec-patch-rel32 keep))
                 (setq fb2 ,(jid-op host :br-lt-imm r-cnt 'min-k))
                 ;; When the loop sets architectural flags, peel 1 final iteration (k_vec = k - 1 >= 16)
                 ;; so the unmodified scalar block executes the final step and commits exact flags.
                 (when peel
                   ,(jid-op host :sub-imm r-cnt 1))
                 ;; 3. Flat-RAM bounds & no-wraparound: k <= ram-lim, dst_eff <= ram-lim - k
                 (rec-mov-imm ,r-lim ram-lim)
                 (setq fb3 ,(jid-op host :br-gt-reg r-cnt r-lim))
                 ,(jid-op host :sub-reg r-lim r-cnt)
                 (rec-load-gpr ,r-dst *jid-dst*)
                 (when (= *jid-pre-dst* 1) ,(jid-op host :add-imm r-dst 1))
                 (setq fb4 ,(jid-op host :br-gt-reg r-dst r-lim))
                 ;; 4. Copy-only source bounds & forward-overlap alias guard: (u64)(dst - src) >= vec-w
                 (when (= *jid-op* +jid-copy+)
                   (rec-load-gpr ,r-src *jid-src*)
                   (when (= *jid-pre-src* 1) ,(jid-op host :add-imm r-src 1))
                   (setq fb5 ,(jid-op host :br-gt-reg r-src r-lim))
                   (rec-mov ,r-val ,r-dst)
                   ,(jid-op host :sub-reg r-val r-src)
                   (setq fb6 ,(jid-op host :br-lt-imm r-val 'vec-w)))
                 ;; 5. Save k and run host vector bulk kernel
                 (rec-mov ,r-save ,r-cnt)
                 ,(jid-op host :add-reg r-dst '(rec-reg :membase))
                 (if (= *jid-op* +jid-copy+)
                     (progn
                       ,(jid-op host :add-reg r-src '(rec-reg :membase))
                       (jid-emit-copy-bulk tier)
                       (when (= *jid-has-tmp* 1)
                         ,(jid-op host :load-u8-disp r-val r-src -1)
                         (rec-store-gpr *jid-tmp* ,r-val))
                       (rec-load-gpr ,r-val *jid-src*)
                       ,(jid-op host :add-reg r-val r-save)
                       (rec-store-gpr *jid-src* ,r-val))
                     (progn
                       (rec-load-gpr ,r-val *jid-val*)
                       (jid-emit-fill-bulk tier)))
                 ;; 6. Commit exact guest dst, cnt, and next PC/NPC
                 (rec-load-gpr ,r-val *jid-dst*)
                 ,(jid-op host :add-reg r-val r-save)
                 (rec-store-gpr *jid-dst* ,r-val)
                 (rec-load-gpr ,r-rem *jid-cnt*)
                 ,(jid-op host :sub-reg r-rem r-save)
                 (rec-store-gpr *jid-cnt* ,r-rem)
                 (if peel
                     ;; 7a. Flag-writing loop: debit k_vec * insns from chain and fall through to scalar
                     ;;     for the final 1 iteration (which sets exact architectural flags and exits).
                     ,(jid-op host :debit-chain r-save 'insns)
                     (progn
                       ;; 7b. Flag-free loop: commit next PC/NPC, debit k * insns, and jump to block exit.
                       (let ((j-notdone ,(jid-op host :br-nz r-rem))
                             (j-after 0))
                         (declare (type u32 j-notdone j-after))
                         (rec-store-pc (rec-pc-off) *jid-exit-pc*)
                         (rec-store-pc (rec-npc-off) *jid-exit-pc*)
                         (setq j-after ,(jid-op host :jmp))
                         (rec-patch-rel32 j-notdone)
                         (rec-store-pc (rec-pc-off) *jid-loop-pc*)
                         (rec-store-pc (rec-npc-off) *jid-loop-pc*)
                         (rec-patch-rel32 j-after))
                       ,(jid-op host :finish-chain r-save 'insns)))
                 ;; 8. Fallback landing: reload hot aliases and fall through to unmodified scalar block
                 (rec-patch-rel32 fb1)
                 (rec-patch-rel32 fb2)
                 (rec-patch-rel32 fb3)
                 (rec-patch-rel32 fb4)
                 (when (= *jid-op* +jid-copy+)
                   (rec-patch-rel32 fb5)
                   (rec-patch-rel32 fb6))
                 (rec-load-hot)
                 t))))
        `(defun rec-jit-emit-idiom-fastpath () nil))))

(define-rec-jit-idiom)
