;;;; cudasm89.lisp - CUDA/PTX -> SM89 SAT-matched instruction selection and 128-bit emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(print-cudasm89-tilings)

(multiple-value-bind (proved total) (cudasm89-prove-all)
  (unless (= total 48)
    (error "isel_cudasm89 FAILED: expected 48 CUDA scalar ops, got ~D" total))
  (unless (= proved 44)
    (error "isel_cudasm89 FAILED: expected 44 SAT-proved ops, got ~D" proved)))

(multiple-value-bind (fmatched ftotal) (cudasm89-prove-float)
  (unless (= ftotal 40)
    (error "isel_cudasm89 FAILED: expected 40 CUDA FP32 scalar ops, got ~D" ftotal))
  (unless (= fmatched 40)
    (error "isel_cudasm89 FAILED: expected 40 matched FP32 ops, got ~D" fmatched)))

;; End-to-end 128-bit binary emission, bits 105-125 scheduling, and SM89-LANE-STEP execution vs CUDA-EVAL
(let* ((a #x12345678) (b #x000F0004) (c #x00000105) (f #xABCD) (pos 8) (len 12)
       (ops '((t0  "add"       :u32  (:u32 :u32)           (x y))
              (t1  "sub"       :u32  (:u32 :u32)           (t0 z))
              (t2  "mad.lo"    :u32  (:u32 :u32 :u32)      (t1 y z))
              (t3  "clz"       :u32  (:u32)                (t2))
              (t4  "bfe.u"     :u32  (:u32 :u32 :u32)      (t0 pos len))
              (t5  "bfe.s"     :u32  (:u32 :u32 :u32)      (t0 pos len))
              (t6  "bfi"       :u32  (:u32 :u32 :u32 :u32) (f t5 pos len))
              (p0  "setp.lt.u" :bool (:u32 :u32)           (t3 len))
              (p1  "setp.ne"   :bool (:u32 :u32)           (t4 0))
              (p2  "and.pred"  :bool (:bool :bool)         (p0 p1))
              (res "selp"      :u32  (:u32 :u32 :bool)     (t6 t4 p2))))
       (init-regs '((x . 0) (y . 1) (z . 2) (f . 3) (pos . 4) (len . 5))))
  (multiple-value-bind (mod env) (cuda->sm89-translate ops :init-regs init-regs)
    (let* ((words (isa.sm89:sm89-module-words mod))
           (buf (make-array (* 16 (length words)) :element-type '(unsigned-byte 8) :initial-element 0))
           (nbytes (isa.sm89:sm89-module-bytes mod buf))
           (cpu (isa.sm89:make-sm89 :lane 0))
           (saw-bar nil)
           (saw-wait nil))
      (setf (aref (isa.sm89:sm89-r cpu) 0) a
            (aref (isa.sm89:sm89-r cpu) 1) b
            (aref (isa.sm89:sm89-r cpu) 2) c
            (aref (isa.sm89:sm89-r cpu) 3) f
            (aref (isa.sm89:sm89-r cpu) 4) pos
            (aref (isa.sm89:sm89-r cpu) 5) len)
      (dotimes (i (length words))
        (let ((w (aref words i)))
          (when (< (isa.sm89:sm89-ctrl-wr-bar w) 6) (setq saw-bar t))
          (when (/= (isa.sm89:sm89-ctrl-wait-mask w) 0) (setq saw-wait t))
          (isa.sm89:sm89-lane-step cpu w #x1000)))
      (let* ((got (aref (isa.sm89:sm89-r cpu) (cdr (assoc 'res env))))
             (wt0 (isa.cuda:cuda-eval (isa.cuda::add isa.cuda::i32) a b))
             (wt1 (isa.cuda:cuda-eval (isa.cuda::sub isa.cuda::i32) wt0 c))
             (wt2 (isa.cuda:cuda-eval (isa.cuda::mad.lo isa.cuda::i32) wt1 b c))
             (wt3 (isa.cuda:cuda-eval (isa.cuda::clz isa.cuda::i32) wt2))
             (wt4 (isa.cuda:cuda-eval (isa.cuda::bfe.u isa.cuda::i32) wt0 pos len))
             (wt5 (isa.cuda:cuda-eval (isa.cuda::bfe.s isa.cuda::i32) wt0 pos len))
             (wt6 (isa.cuda:cuda-eval (isa.cuda::bfi isa.cuda::i32) f wt5 pos len))
             (wp0 (isa.cuda:cuda-eval (isa.cuda::setp.lt.u isa.cuda::bool :ops (isa.cuda::i32 isa.cuda::i32)) wt3 len))
             (wp1 (isa.cuda:cuda-eval (isa.cuda::setp.ne isa.cuda::bool :ops (isa.cuda::i32 isa.cuda::i32)) wt4 0))
             (wp2 (isa.cuda:cuda-eval (isa.cuda::and.pred isa.cuda::bool :ops (isa.cuda::bool isa.cuda::bool)) wp0 wp1))
             (want (isa.cuda:cuda-eval (isa.cuda::selp isa.cuda::i32 :ops (isa.cuda::i32 isa.cuda::i32 isa.cuda::bool)) wt6 wt4 wp2)))
        (unless (and (= nbytes (* 16 (length words))) (= got want) saw-bar saw-wait)
          (error "isel_cudasm89 FAILED: got=~S want=~S saw-bar=~S saw-wait=~S" got want saw-bar saw-wait))
        (format t "cuda->sm89 translate: ok (~D bytes, ~D words, result #x~X)~%"
                nbytes (length words) got)))))

;; End-to-end FP32 128-bit emission, MIO barrier scheduling, and SM89-LANE-STEP execution vs CUDA-EVAL
(let* ((fa #x40200000) ; 2.5f
       (fb #xBFA00000) ; -1.25f
       (fc #x3F400000) ; 0.75f
       (iu 7)
       (is #xFFFFFFFB) ; -5
       (ops '((t0  "cvt.rn.f.s"    :f32  (:u32)           (is))
              (t1  "cvt.rn.f.u"    :f32  (:u32)           (iu))
              (t2  "add.f"         :f32  (:f32 :f32)      (fa fb))
              (t3  "sub.f"         :f32  (:f32 :f32)      (t2 fc))
              (t4  "mul.f"         :f32  (:f32 :f32)      (t3 t1))
              (t5  "fma.rn.f"      :f32  (:f32 :f32 :f32) (t2 t4 t0))
              (t6  "neg.f"         :f32  (:f32)           (t5))
              (t7  "abs.f"         :f32  (:f32)           (t6))
              (t8  "min.f"         :f32  (:f32 :f32)      (t7 t1))
              (t9  "max.f"         :f32  (:f32 :f32)      (t8 fc))
              (t10 "sqrt.approx.f" :f32  (:f32)           (t9))
              (t11 "rcp.approx.f"  :f32  (:f32)           (t10))
              (t12 "cvt.rni.f"     :f32  (:f32)           (t11))
              (p0  "setp.lt.f"     :bool (:f32 :f32)      (t2 t1))
              (t13 "selp"          :f32  (:f32 :f32 :bool)(t7 t12 p0))
              (res "cvt.rzi.s.f"   :u32  (:f32)           (t13))))
       (init-regs '((fa . 0) (fb . 1) (fc . 2) (iu . 3) (is . 4))))
  (multiple-value-bind (mod env) (cuda->sm89-translate ops :init-regs init-regs)
    (let* ((words (isa.sm89:sm89-module-words mod))
           (buf (make-array (* 16 (length words)) :element-type '(unsigned-byte 8) :initial-element 0))
           (nbytes (isa.sm89:sm89-module-bytes mod buf))
           (cpu (isa.sm89:make-sm89 :lane 0))
           (saw-bar nil)
           (saw-wait nil))
      (setf (aref (isa.sm89:sm89-r cpu) 0) fa
            (aref (isa.sm89:sm89-r cpu) 1) fb
            (aref (isa.sm89:sm89-r cpu) 2) fc
            (aref (isa.sm89:sm89-r cpu) 3) iu
            (aref (isa.sm89:sm89-r cpu) 4) is)
      (dotimes (i (length words))
        (let ((w (aref words i)))
          (when (< (isa.sm89:sm89-ctrl-wr-bar w) 6) (setq saw-bar t))
          (when (/= (isa.sm89:sm89-ctrl-wait-mask w) 0) (setq saw-wait t))
          (isa.sm89:sm89-lane-step cpu w #x1000)))
      (let* ((got (aref (isa.sm89:sm89-r cpu) (cdr (assoc 'res env))))
             (wt0 (isa.cuda:cuda-eval (isa.cuda::cvt.rn.f.s isa.cuda::f32 :ops (isa.cuda::u32)) is))
             (wt1 (isa.cuda:cuda-eval (isa.cuda::cvt.rn.f.u isa.cuda::f32 :ops (isa.cuda::u32)) iu))
             (wt2 (isa.cuda:cuda-eval (isa.cuda::add.f isa.cuda::f32) fa fb))
             (wt3 (isa.cuda:cuda-eval (isa.cuda::sub.f isa.cuda::f32) wt2 fc))
             (wt4 (isa.cuda:cuda-eval (isa.cuda::mul.f isa.cuda::f32) wt3 wt1))
             (wt5 (isa.cuda:cuda-eval (isa.cuda::fma.rn.f isa.cuda::f32) wt2 wt4 wt0))
             (wt6 (isa.cuda:cuda-eval (isa.cuda::neg.f isa.cuda::f32) wt5))
             (wt7 (isa.cuda:cuda-eval (isa.cuda::abs.f isa.cuda::f32) wt6))
             (wt8 (isa.cuda:cuda-eval (isa.cuda::min.f isa.cuda::f32) wt7 wt1))
             (wt9 (isa.cuda:cuda-eval (isa.cuda::max.f isa.cuda::f32) wt8 fc))
             (wt10 (isa.cuda:cuda-eval (isa.cuda::sqrt.approx.f isa.cuda::f32) wt9))
             (wt11 (isa.cuda:cuda-eval (isa.cuda::rcp.approx.f isa.cuda::f32) wt10))
             (wt12 (isa.cuda:cuda-eval (isa.cuda::cvt.rni.f isa.cuda::f32) wt11))
             (wp0 (isa.cuda:cuda-eval (isa.cuda::setp.lt.f isa.cuda::bool :ops (isa.cuda::f32 isa.cuda::f32)) wt2 wt1))
             (wt13 (isa.cuda:cuda-eval (isa.cuda::selp isa.cuda::f32 :ops (isa.cuda::f32 isa.cuda::f32 isa.cuda::bool)) wt7 wt12 wp0))
             (want (isa.cuda:cuda-eval (isa.cuda::cvt.rzi.s.f isa.cuda::u32 :ops (isa.cuda::f32)) wt13)))
        (unless (and (= nbytes (* 16 (length words))) (= got want) saw-bar saw-wait)
          (error "isel_cudasm89 FP32 FAILED: got=~S want=~S saw-bar=~S saw-wait=~S" got want saw-bar saw-wait))
        (format t "cuda->sm89 float: ok (40/40 matched, ~D bytes, ~D words, result #x~X)~%"
                nbytes (length words) got)))))
