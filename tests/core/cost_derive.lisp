;;;; cost_derive.lisp - unit tests for automatic DEFINSN-derived CPU cost classification (core_cost_derive).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun check-eq (label got want)
  (unless (eq got want)
    (error "FAILED ~A: got ~S, want ~S" label got want)))

(defun check-true (label ok)
  (unless ok
    (error "FAILED ~A" label)))

;; 1. Synthetic ISA with scalar + 128-bit + 256-bit register files and zero hand-typed opcode tables
(defisa synth-cpu :width 32 :endian :little :state synth-state)
(defregs synth-state
  (gpr :count 16 :width 64 :role :gpr)
  (fpr :count 16 :width 64)
  (vr  :count 16 :width 128)
  (yr  :count 16 :width 256))

(defcostkinds :synth-cpu
  :widths ((:x 128 "simd") (:y 256 "simd2"))
  :vector-files (vr yr)
  :rows ((:alu :valu 32) (:shift :vshift 32) (:mul :vmul 32)
         (:load :vload 32) (:store :vstore 32)
         (:fadd :vfadd 32) (:fma :vfma 32)))

;; 2. Microarchitecture profile expanded via DERIVE-CPU-COST-ROWS (explicit overrides always win)
(let ((rows (derive-cpu-cost-rows
             '((:alu      (:x 1   0.5  1 "ALU"  :meas))
               (:shift    (:x 1   0.5  1 "ALU"  :meas))
               (:mul      (:x 3   1.0  1 "MAC"  :meas))
               (:mulh     (:x 5   2.0  1 "MAC"  :meas)) ; explicit override beats :mul inheritance
               (:div32    (:x 12  6.0  1 "DIV"  :meas))
               (:div64    (:x 20  12.0 1 "DIV"  :meas))
               (:load     (:x 4   0.5  1 "LSU"  :meas))
               (:store    (:x 1   0.5  1 "LSU"  :meas))
               (:atomic   (:x 25  20.0 2 "LSU"  :meas))
               (:branch   (:x 1   1.0  1 "BRU"  :meas))
               (:syscall  (:x 500 500  1 "SYS"  :meas))
               (:fence    (:x 15  15.0 1 "SYS"  :meas))
               (:fadd     (:x 3   0.5  1 "FPU"  :meas))
               (:fmul     (:x 4   0.5  1 "FPU"  :meas))
               (:fma      (:x 5   0.5  1 "FPU"  :meas))
               (:fdiv32   (:x 11  4.0  1 "FDIV" :meas))
               (:fdiv64   (:x 16  8.0  1 "FDIV" :meas))
               (:valu     (:x 2   0.5  1 "VEC"  :meas) (:y 2 1.0 1 "VEC" :meas))
               (:vshift   (:x 2   0.5  1 "VEC"  :meas))
               (:vmul     (:x 4   1.0  1 "VEC"  :meas))
               (:vshuf    (:x 2   1.0  1 "VEC"  :meas))
               (:vfadd    (:x 4   0.5  1 "VEC"  :meas))
               (:vfma     (:x 5   0.5  1 "VEC"  :meas))
               (:vload    (:x 5   0.5  1 "LSU"  :meas) (:y 6 1.0 1 "LSU" :meas))
               (:vstore   (:x 2   1.0  1 "LSU"  :meas))))))
  (let ((saved *cost-cpu*))
    (register-cost-model 'synth-core :synth-cpu :cpu :cycle "Synthetic CPU profile"
                         '(:features ("simd" "simd2")) rows)
    (setq *cost-cpu* saved)))

;; Verify DERIVE-CPU-COST-ROWS inherited siblings and respected explicit override
(check-true "mulh explicit override kept" (= (cost-lat (cost-class-entry 'synth-core :mulh)) 5))
(check-true "fsqrt32 inherited from fdiv32" (= (cost-lat (cost-class-entry 'synth-core :fsqrt32)) 11))
(check-true "fsqrt64 inherited from fdiv64" (= (cost-lat (cost-class-entry 'synth-core :fsqrt64)) 16))
(check-true "vperm inherited from vshuf" (= (cost-lat (cost-class-entry 'synth-core :vperm)) 2))
(check-true "bitcnt inherited from shift" (= (cost-lat (cost-class-entry 'synth-core :bitcnt)) 1))
(check-true "fcmp inherited from fadd" (= (cost-lat (cost-class-entry 'synth-core :fcmp)) 3))

;; 3. Synthetic DEFINSNs covering every semantic category — no manual opcode table anywhere
(dolist (spec
         '((synth-add     :alu     :x nil ((set-reg gpr rd (wrap 64 (+ (reg gpr ra) (reg gpr rb))))))
           (synth-shl     :shift   :x nil ((set-reg gpr rd (wrap 64 (ash (reg gpr ra) (wrap 6 (reg gpr rb)))))))
           (synth-popcnt  :bitcnt  :x nil ((set-reg gpr rd (popcnt 64 (reg gpr ra)))))
           (synth-mul     :mul     :x nil ((set-reg gpr rd (wrap 64 (* (reg gpr ra) (reg gpr rb))))))
           (synth-mulh    :mulh    :x nil ((set-reg gpr rd (mulh 64 (reg gpr ra) (reg gpr rb) :signed))))
           (synth-div32   :div32   :x nil ((set-reg gpr rd (wrap 32 (truncate (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb)))))))
           (synth-div32v  :div32   :x nil ((let ((a (wrap 32 (reg gpr ra))) (b (wrap 32 (reg gpr rb))))
                                             (set-reg gpr rd (truncate a b)))))
           (synth-div64   :div64   :x nil ((set-reg gpr rd (wrap 64 (truncate (reg gpr ra) (reg gpr rb))))))
           (synth-fadd    :fadd    :x nil ((set-reg fpr rd (fadd :f64 :rne (reg fpr ra) (reg fpr rb)))))
           (synth-fmul    :fmul    :x nil ((set-reg fpr rd (fmul :f64 :rne (reg fpr ra) (reg fpr rb)))))
           (synth-fma     :fma     :x nil ((set-reg fpr rd (ffma :f64 :rne (reg fpr ra) (reg fpr rb) (reg fpr rc)))))
           (synth-fdiv32  :fdiv32  :x nil ((set-reg fpr rd (fdiv :f32 :rne (reg fpr ra) (reg fpr rb)))))
           (synth-fdiv64  :fdiv64  :x nil ((set-reg fpr rd (fdiv :f64 :rne (reg fpr ra) (reg fpr rb)))))
           (synth-fdivs   :fdiv32  :x nil ((let ((sgl 1))
                                             (set-reg fpr rd
                                                      (if (= sgl 1)
                                                          (fcvt :f32 :f64 :rne (fdiv :f64 :rtz (reg fpr ra) (reg fpr rb)))
                                                          (fdiv :f64 :rne (reg fpr ra) (reg fpr rb)))))))
           (synth-fsqrt32 :fsqrt32 :x nil ((set-reg fpr rd (fsqrt :f32 :rne (reg fpr ra)))))
           (synth-fsqrt64 :fsqrt64 :x nil ((set-reg fpr rd (fsqrt :f64 :rne (reg fpr ra)))))
           (synth-ld      :load    :x nil ((set-reg gpr rd (mem 64 (+ (reg gpr ra) 8)))))
           (synth-st      :store   :x nil ((set-mem 64 (+ (reg gpr ra) 8) (reg gpr rb))))
           (synth-ldaq    :load    :x (:atomic (:op :load :width 64 :order :acquire))
                                          ((set-reg gpr rd (mem 64 (reg gpr ra)))))
           (synth-cas     :atomic  :x (:atomic (:op :cas :width 64 :order :acq-rel))
                                          ((set-mem 64 (reg gpr ra) (reg gpr rb))))
           (synth-br      :branch  :x nil ((when (/= (reg gpr ra) 0) (branch-to (+ (reg gpr rb) 4)))))
           (synth-svc     :syscall :x nil ((raise :syscall)))
           (synth-fence   :fence   :x nil ((host-barrier 15)))
           (synth-vadd    :valu    :x nil ((set-reg vr rd (vmap 32 (lambda (x y) (wrap 32 (+ x y)))
                                                                (:rf vr ra) (:rf vr rb)))))
           (synth-vadd-l  :valu    :x nil ((set-reg vr rd (vlanes-le 32 4 (e)
                                                                     (wrap 32 (+ (lane-le 32 (reg vr ra) e)
                                                                                 (lane-le 32 (reg vr rb) e)))))))
           (synth-vmul    :vmul    :x nil ((set-reg vr rd (vmap 32 (lambda (x y) (wrap 32 (* x y)))
                                                                (:rf vr ra) (:rf vr rb)))))
           (synth-vfma    :vfma    :x nil ((set-reg vr rd (vmap 32 (lambda (x y z) (ffma :f32 :rne x y z))
                                                                (:rf vr ra) (:rf vr rb) (:rf vr rc)))))
           (synth-vperm   :vperm   :x nil ((set-reg vr rd (vlanes-be 8 (i) (lane-be 8 (reg vr ra) (bit-field (lane-be 8 (reg vr rb) i) 0 4))))))
           (synth-vld     :vload   :x nil ((set-reg vr rd (mem 128 (reg gpr ra)))))
           (synth-vst     :vstore  :x nil ((let ((v (reg vr ra))) (set-mem 128 (reg gpr rb) v))))
           (synth-yld     :vload   :y nil ((set-reg yr rd (mem 256 (reg gpr ra)))))))
  (destructuring-bind (name want-cls want-w props body) spec
    (let ((insn (register-insn 'synth-cpu name "00000000000000000000 rd:4 ra:4 rb:4" nil nil body nil props)))
      (multiple-value-bind (cls w) (derive-insn-cost-class insn 'synth-core :isa 'synth-cpu)
        (check-eq (format nil "~A class" name) cls want-cls)
        (check-eq (format nil "~A width" name) w want-w)
        (multiple-value-bind (e ecls) (derive-insn-cost insn 'synth-core :isa 'synth-cpu)
          (check-eq (format nil "~A entry class" name) ecls want-cls)
          (check-true (format nil "~A entry units" name) (and e (> (cost-units e) 0)))
          (format t "~14A -> ~8A (~A) lat=~A rtp=~A units=~D~%"
                  name cls w (cost-lat e) (cost-rtp e) (cost-units e)))))))

;; 4. Microarchitectural exception overrides only the named instruction
(check-eq "exception override"
          (derive-insn-cost-class 'synth-mul 'synth-core :isa 'synth-cpu :exceptions '((synth-mul . :mulh)))
          :mulh)
(check-eq "non-exception untouched"
          (derive-insn-cost-class 'synth-add 'synth-core :isa 'synth-cpu :exceptions '((synth-mul . :mulh)))
          :alu)

;; 5. Regression checks: negative permute bodies, bare let shadowing, setq widening,
;;    unary/static truncate, pow2 multiply folding, nil insn guard, ISA syscall params,
;;    fp-files fallback, and fixed-point extra-aliases expansion
(check-eq "nil insn returns nil"
          (derive-insn-cost-class nil 'synth-core :isa 'synth-cpu)
          nil)
(check-eq "vlanes lane-data max is :valu not :vperm"
          (derive-body-cost-class
           '((set-reg vr rd (vlanes-le 32 4 (e)
                              (let ((x (lane-le 32 (reg vr ra) e))
                                    (y (lane-le 32 (reg vr rb) e)))
                                (if (> x y) x y)))))
           'synth-core :isa 'synth-cpu)
          :valu)
(check-eq "vlanes lane-data ReLU clamp is :valu not :vperm"
          (derive-body-cost-class
           '((set-reg vr rd (vlanes-le 32 4 (e)
                              (let ((x (lane-le 32 (reg vr ra) e)))
                                (if (> x 0) x 0)))))
           'synth-core :isa 'synth-cpu)
          :valu)
(check-eq "vlanes masked compare with const-bound mask is :valu not :vperm"
          (derive-body-cost-class
           '((set-reg vr rd (vlanes-le 32 4 (e)
                              (let ((a (lane-le 32 (reg vr ra) e))
                                    (b (lane-le 32 (reg vr rb) e))
                                    (m #xFFFFFFFF))
                                (if (= a b) m 0)))))
           'synth-core :isa 'synth-cpu)
          :valu)
(check-eq "vlanes control-lane table lookup stays :vperm"
          (derive-body-cost-class
           '((set-reg vr rd (vlanes-be 8 (i)
                              (let ((k (lane-be 8 (reg vr rb) i)))
                                (if (logbitp 4 k)
                                    (lane-be 8 (reg vr ra) (bit-field k 0 4))
                                    0)))))
           'synth-core :isa 'synth-cpu)
          :vperm)
(check-eq "bare let shadows const binding"
          (derive-body-cost-class
           '((let ((sgl 1))
               (let (sgl)
                 (set-reg fpr rd
                          (if (= sgl 1)
                              (fdiv :f32 :rne (reg fpr ra) (reg fpr rb))
                              (fdiv :f64 :rne (reg fpr ra) (reg fpr rb)))))))
           'synth-core :isa 'synth-cpu)
          :fdiv64)
(check-eq "setq to wider value invalidates <=32 width in wenv"
          (derive-body-cost-class
           '((let ((a (wrap 32 (reg gpr ra)))
                   (b (wrap 32 (reg gpr rb))))
               (setq a (reg gpr ra))
               (set-reg gpr rd (truncate a b))))
           'synth-core :isa 'synth-cpu)
          :div64)
(check-eq "unary/static truncate does not suppress :div32"
          (derive-body-cost-class
           '((let ((a (wrap 32 (reg gpr ra)))
                   (b (wrap 32 (reg gpr rb)))
                   (c (truncate 100 3)))
               (set-reg gpr rd (+ c (truncate a b)))))
           'synth-core :isa 'synth-cpu)
          :div32)
(check-eq "constant pow2 multiply folds to :shift"
          (derive-body-cost-class
           '((set-reg gpr rd (wrap 64 (* 8 (reg gpr ra)))))
           'synth-core :isa 'synth-cpu)
          :shift)
(check-eq "caller-supplied :syscall-ops detected"
          (derive-body-cost-class '((custom-sys-trap)) 'synth-core :isa 'synth-cpu
                                  :syscall-ops '("CUSTOM-SYS-TRAP"))
          :syscall)
(check-eq "unregistered syscall name stays :alu"
          (derive-body-cost-class '((custom-sys-trap)) 'synth-core :isa 'synth-cpu)
          :alu)
(check-eq "caller-supplied :syscall-exc-keys detected"
          (derive-body-cost-class '((raise :custom-ecall)) 'synth-core :isa 'synth-cpu
                                  :syscall-exc-keys '(:custom-ecall))
          :syscall)
(check-eq ":fp-files classifies bare fpr write as :fcvt"
          (derive-body-cost-class '((set-reg fpr rd (reg fpr ra))) 'synth-core :isa 'synth-cpu
                                  :fp-files '(fpr))
          :fcvt)
(let ((rows (derive-cpu-cost-rows '((:alu (:x 2 1.0 1 "ALU" :meas)))
                                  :extra-aliases '((:alu :shift)))))
  (check-true "extra-aliases feeds defaults to fixed point (:bitmanip)"
              (not (null (assoc :bitmanip rows)))))

(format t "core_cost_derive: ok~%")
