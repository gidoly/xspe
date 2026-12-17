;;;; regclass.lisp - unit and golden tests for multi-file guest-register placement (Gaps 9 & 10)
;;;;                 and per-instruction register classes with zero-cost renaming (Gap 13).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *print-pretty* nil)

  (defun assert-rc (cond msg &rest args)
    (unless cond
      (error "isel_regclass FAILED: ~?" msg args)))

  (defun placement-file-of (res name)
    (getf (find name (getf res :assignments) :key (lambda (a) (getf a :name))) :file))

  (defun placement-home-of (res name)
    (getf (find name (getf res :assignments) :key (lambda (a) (getf a :name))) :home))

  (defun print-placement (label base opt)
    (format t "~A:~%" label)
    (format t "  baseline (~(~A~)): cost=~D moves=~D spills=~D usage=~S~%"
            (getf base :method) (getf base :total-cost) (getf base :cross-moves)
            (getf base :spills) (getf base :file-usage))
    (format t "  solver   (~(~A~), ~D nodes): cost=~D moves=~D spills=~D usage=~S~%"
            (getf opt :method) (getf opt :nodes-explored) (getf opt :total-cost)
            (getf opt :cross-moves) (getf opt :spills) (getf opt :file-usage))
    (format t "  assignments:")
    (dolist (a (getf opt :assignments))
      (format t " ~A->~A(~A)" (getf a :name) (getf a :file) (getf a :home)))
    (format t "~%"))

  ;;; ============================================================================
  ;;; 1. DEFREGS introspection via DERIVE-HOST-FILE-MODEL (CDC 6600, PPU, A64)
  ;;; ============================================================================

  (let* ((c60-model
           (derive-host-file-model
            'isa.cdc60::cdc6600
            :name :cdc6600
            :include-files '(:gpr :breg)
            :prefixes '((:gpr . "X") (:breg . "B"))
            :reserved '((:gpr :x0)) ; X0 reserved for pinned byte mask 377B
            :roles '((:gpr  (:load-dst . 3) (:store-src . 3) (:alu . 3) (:alu-write . 3)
                            (:logic . 3) (:logic-write . 3) (:shift . 3) (:shift-write . 3)
                            (:cmp . 3) (:branch-cmp . 9))
                     (:breg (:index . 0) (:inc . 3) (:carry-in . 0) (:loop-cmp . 8)
                            (:const-small . 3) (:flag-write . 3)))
            :subclasses '((:gpr (:load-dst :x1 :x2 :x3 :x4 :x5)
                                (:store-src :x6 :x7)))
            :moves '((:gpr :breg 3) (:breg :gpr 3))
            :pair-costs '((:add-carry :gpr :breg 3)  ; SXi Xj+Bk (increment unit)
                          (:add-carry :gpr :gpr 4)   ; IXi Xj+Xk (contends on single long adder)
                          (:add-carry :breg :breg 9))
            :spill-cost 14
            :same-file-copy-cost 3))
         (ppu-model
           (derive-host-file-model
            'isa.ppc::ppu
            :name :ppu
            :include-files '(:gpr :fpr :vr :cr)
            :prefixes '((:gpr . "R") (:fpr . "F") (:vr . "V") (:cr . "CR"))
            :reserved '((:gpr :r1 :r2 :r13)) ; ABI stack/TOC/TLS reserved
            :roles '((:gpr (:load-dst . 4) (:store-src . 1) (:addr-base . 0) (:index . 0)
                           (:alu . 1) (:alu-write . 1) (:inc . 1) (:logic . 1) (:shift . 1)
                           (:cmp . 1))
                     (:fpr (:fp . 4) (:fp-write . 4))
                     (:vr  (:vec . 2) (:vec-write . 2))
                     (:cr  (:flag . 0) (:flag-write . 1) (:branch-cmp . 1)))
            :subclasses '((:gpr (:addr-base :r3 :r4 :r5 :r6 :r7 :r8 :r9 :r10 :r11 :r12
                                            :r14 :r15 :r16 :r17 :r18 :r19 :r20 :r21 :r22
                                            :r23 :r24 :r25 :r26 :r27 :r28 :r29 :r30 :r31)))
            :moves '((:gpr :cr 3) (:cr :gpr 3) (:gpr :fpr 10) (:fpr :gpr 10)
                     (:gpr :vr 10) (:vr :gpr 10))
            :spill-cost 12))
         (a64-model
           (derive-host-file-model
            'isa.a64::a64
            :name :a64
            :include-files '(:gpr :vreg :nzcv)
            :prefixes '((:gpr . "X") (:vreg . "V") (:nzcv . "NZCV"))
            :reserved '((:gpr :x18 :x29 :x30 :x31))
            :roles '((:gpr  (:load-dst . 4) (:store-src . 1) (:addr-base . 0) (:index . 0)
                            (:alu . 1) (:alu-write . 1) (:inc . 1) (:logic . 1) (:shift . 1))
                     (:vreg (:fp . 2) (:fp-write . 2) (:vec . 2) (:vec-write . 2))
                     (:nzcv (:flag . 0) (:flag-write . 1) (:branch-cmp . 1)))
            :moves '((:gpr :vreg 2) (:vreg :gpr 2) (:gpr :nzcv 2) (:nzcv :gpr 2))
            :spill-cost 10))
         (x86-model
           (make-host-file-model
            :name :x86-64
            :files (list
                    (make-regfile-spec
                     :name :gpr :width 64
                     :regs '(:rax :rcx :rdx :rbx :rsi :rdi :rbp :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15)
                     :reserved '(:rbp)
                     :roles '((:load-dst . 4) (:store-src . 1) (:addr-base . 0) (:index . 0)
                              (:alu . 1) (:alu-write . 1) (:inc . 1) (:logic . 1) (:shift . 1)))
                    (make-regfile-spec
                     :name :xmm :width 128
                     :regs '(:xmm0 :xmm1 :xmm2 :xmm3 :xmm4 :xmm5 :xmm6 :xmm7
                             :xmm8 :xmm9 :xmm10 :xmm11 :xmm12 :xmm13 :xmm14 :xmm15)
                     :roles '((:fp . 2) (:fp-write . 2) (:vec . 1) (:vec-write . 1)))
                    (make-regfile-spec
                     :name :flags :width 1
                     :regs '(:rflags)
                     :roles '((:flag . 0) (:flag-write . 1) (:branch-cmp . 1))))
            :moves '((:gpr :xmm 2) (:xmm :gpr 2) (:gpr :flags 3) (:flags :gpr 3))
            :spill-cost 10)))

    (format t "=== Gap 9/10: DEFREGS-derived capacities ===~%")
    (format t "cdc6600: gpr(60b)=~D breg(18b, zero=B0)=~D~%"
            (host-file-capacity c60-model :gpr) (host-file-capacity c60-model :breg))
    (format t "ppu:     gpr(64b)=~D fpr(64b)=~D vr(128b)=~D cr(32b)=~D~%"
            (host-file-capacity ppu-model :gpr) (host-file-capacity ppu-model :fpr)
            (host-file-capacity ppu-model :vr) (host-file-capacity ppu-model :cr))
    (format t "a64:     gpr(64b)=~D vreg(128b)=~D nzcv(4b)=~D~%"
            (host-file-capacity a64-model :gpr) (host-file-capacity a64-model :vreg)
            (host-file-capacity a64-model :nzcv))
    (assert-rc (= (host-file-capacity c60-model :gpr) 7) "cdc6600 usable X != 7")
    (assert-rc (= (host-file-capacity c60-model :breg) 7) "cdc6600 usable B (excl B0) != 7")
    (assert-rc (not (member :b0 (host-file-usable-regs c60-model :breg))) "B0 must be excluded")

    ;;; 2. 6502 -> CDC 6600 (LDA abs,X; ADC zp; STA abs; DEX; INX+BNE; PHA/PLA)
    (format t "~%=== Gap 9/10: Multi-file guest-register placement ===~%")
    (let* ((m65-profs
             (list (make-guest-reg-profile :name :a :width 8
                                           :uses '((:load-dst . 2) (:store-src . 2)
                                                   (:alu-write . 2) (:logic-write . 2)))
                   (make-guest-reg-profile :name :x :width 8
                                           :uses '((:index . 4) (:inc . 2) (:loop-cmp . 1)))
                   (make-guest-reg-profile :name :y :width 8
                                           :uses '((:index . 3) (:inc . 1)))
                   (make-guest-reg-profile :name :s :width 8
                                           :uses '((:index . 2) (:inc . 2)))
                   (make-guest-reg-profile :name :c :width 1
                                           :uses '((:carry-in . 2) (:const-small . 1) (:flag-write . 1)))))
           (m65-pairs '((:add-carry :a :c 2)))
           (base (evaluate-single-file-placement c60-model m65-profs :gpr
                                                 :pair-ops m65-pairs :reserve-temps '((:gpr . 1))))
           (opt  (solve-register-placement c60-model m65-profs
                                           :pair-ops m65-pairs :reserve-temps '((:gpr . 1)))))
      (print-placement "6502 -> CDC 6600 (hot A/X/Y/S/C)" base opt)
      (assert-rc (eq (placement-file-of opt :a) :gpr) "A must go to X (:gpr)")
      (assert-rc (member (placement-home-of opt :a) '(:x6 :x7)) "A must prefer store-capable X6/X7")
      (assert-rc (eq (placement-file-of opt :x) :breg) "X must go to B (:breg)")
      (assert-rc (eq (placement-file-of opt :y) :breg) "Y must go to B (:breg)")
      (assert-rc (eq (placement-file-of opt :s) :breg) "S must go to B (:breg)")
      (assert-rc (eq (placement-file-of opt :c) :breg) "C must go to B (:breg)")
      (assert-rc (< (getf opt :total-cost) (getf base :total-cost)) "solver must beat single-file baseline")
      (assert-rc (= (getf opt :spills) 0) "solver must have 0 spills"))

    ;;; 3. Gap 10 register-pressure stress test: all 10 6502 state values (A,X,Y,S + 6 flags)
    (let* ((m65-all10
             (list (make-guest-reg-profile :name :a :width 8 :uses '((:load-dst . 2) (:store-src . 2) (:alu-write . 2)))
                   (make-guest-reg-profile :name :x :width 8 :uses '((:index . 3) (:inc . 2) (:loop-cmp . 1)))
                   (make-guest-reg-profile :name :y :width 8 :uses '((:index . 2) (:inc . 1)))
                   (make-guest-reg-profile :name :s :width 8 :uses '((:index . 2) (:inc . 2)))
                   (make-guest-reg-profile :name :c :width 1 :uses '((:carry-in . 2) (:flag-write . 1)))
                   (make-guest-reg-profile :name :z :width 1 :uses '((:branch-cmp . 1) (:alu-write . 1)))
                   (make-guest-reg-profile :name :n :width 1 :uses '((:branch-cmp . 1) (:alu-write . 1)))
                   (make-guest-reg-profile :name :v :width 1 :uses '((:flag-write . 1) (:const-small . 1)))
                   (make-guest-reg-profile :name :i :width 1 :uses '((:const-small . 1)))
                   (make-guest-reg-profile :name :d :width 1 :uses '((:const-small . 1)))))
           (base10 (evaluate-single-file-placement c60-model m65-all10 :gpr :reserve-temps '((:gpr . 1))))
           (opt10  (solve-register-placement c60-model m65-all10 :reserve-temps '((:gpr . 1)))))
      (print-placement "6502 -> CDC 6600 (all 10 regs, Gap 10 pressure)" base10 opt10)
      (assert-rc (= (getf base10 :spills) 4) "single-file 6-reg X must spill 4 of 10")
      (assert-rc (= (getf opt10 :spills) 0) "multi-file 6X+7B must fit all 10 with 0 spills")
      (assert-rc (< (getf opt10 :total-cost) (getf base10 :total-cost)) "multi-file must cut cost under pressure"))

    ;;; 4. x86-64: GPR vs XMM vs FLAGS separation (same solver!)
    (let* ((x86-profs
             (list (make-guest-reg-profile :name :ptr  :width 64  :uses '((:addr-base . 4) (:inc . 2)))
                   (make-guest-reg-profile :name :idx  :width 64  :uses '((:index . 3) (:alu-write . 2)))
                   (make-guest-reg-profile :name :v0   :width 128 :uses '((:vec . 4) (:vec-write . 2)))
                   (make-guest-reg-profile :name :v1   :width 128 :uses '((:vec . 3) (:fp . 2)))
                   (make-guest-reg-profile :name :cc   :width 1   :uses '((:flag . 2) (:flag-write . 1) (:branch-cmp . 2)))))
           (base (evaluate-single-file-placement x86-model x86-profs :gpr))
           (opt  (solve-register-placement x86-model x86-profs)))
      (print-placement "Mixed scalar+SIMD+flags -> x86-64" base opt)
      (assert-rc (eq (placement-file-of opt :ptr) :gpr) "x86 ptr -> :gpr")
      (assert-rc (eq (placement-file-of opt :idx) :gpr) "x86 idx -> :gpr")
      (assert-rc (eq (placement-file-of opt :v0) :xmm) "x86 v0 -> :xmm")
      (assert-rc (eq (placement-file-of opt :v1) :xmm) "x86 v1 -> :xmm")
      (assert-rc (eq (placement-file-of opt :cc) :flags) "x86 cc -> :flags")
      (assert-rc (= (getf base :spills) 2) "x86 single-file :gpr cannot hold 128b vectors")
      (assert-rc (= (getf opt :spills) 0) "x86 multi-file has 0 spills"))

    ;;; 5. PowerPC / Cell PPU: GPR (non-R0 base) vs FPR vs VR vs CR separation
    (let* ((ppu-profs
             (list (make-guest-reg-profile :name :base :width 64  :uses '((:addr-base . 4) (:alu . 1)))
                   (make-guest-reg-profile :name :cnt  :width 64  :uses '((:inc . 3) (:cmp . 2)))
                   (make-guest-reg-profile :name :fp0  :width 64  :uses '((:fp . 3) (:fp-write . 2)))
                   (make-guest-reg-profile :name :vec0 :width 128 :uses '((:vec . 4) (:vec-write . 2)))
                   (make-guest-reg-profile :name :cond :width 4   :uses '((:flag . 2) (:flag-write . 1) (:branch-cmp . 2)))))
           (base (evaluate-single-file-placement ppu-model ppu-profs :gpr))
           (opt  (solve-register-placement ppu-model ppu-profs)))
      (print-placement "Mixed scalar+FP+VMX+CR -> PowerPC PPU" base opt)
      (assert-rc (eq (placement-file-of opt :base) :gpr) "PPU base -> :gpr")
      (assert-rc (not (eq (placement-home-of opt :base) :r0)) "PPU :addr-base home must avoid R0")
      (assert-rc (eq (placement-file-of opt :fp0) :fpr) "PPU fp0 -> :fpr")
      (assert-rc (eq (placement-file-of opt :vec0) :vr) "PPU vec0 -> :vr")
      (assert-rc (eq (placement-file-of opt :cond) :cr) "PPU cond -> :cr")
      (assert-rc (= (getf opt :spills) 0) "PPU multi-file 0 spills"))

    ;;; 6. A64: GPR vs V vs NZCV separation
    (let* ((a64-profs
             (list (make-guest-reg-profile :name :addr :width 64  :uses '((:addr-base . 3) (:alu . 2)))
                   (make-guest-reg-profile :name :simd :width 128 :uses '((:vec . 4) (:vec-write . 2)))
                   (make-guest-reg-profile :name :fval :width 64  :uses '((:fp . 3) (:fp-write . 1)))
                   (make-guest-reg-profile :name :nzcv :width 4   :uses '((:flag . 1) (:flag-write . 1) (:branch-cmp . 2)))))
           (base (evaluate-single-file-placement a64-model a64-profs :gpr))
           (opt  (solve-register-placement a64-model a64-profs)))
      (print-placement "Mixed scalar+SIMD+FP+NZCV -> A64" base opt)
      (assert-rc (eq (placement-file-of opt :addr) :gpr) "A64 addr -> :gpr")
      (assert-rc (eq (placement-file-of opt :simd) :vreg) "A64 simd -> :vreg")
      (assert-rc (eq (placement-file-of opt :fval) :vreg) "A64 fval -> :vreg")
      (assert-rc (eq (placement-file-of opt :nzcv) :nzcv) "A64 nzcv -> :nzcv")
      (assert-rc (= (getf opt :spills) 0) "A64 multi-file 0 spills"))

    ;;; 7. Large-block unified B&B (20 registers: no N<=16 cutoff cliff, proves :exact)
    (let* ((big-profs
             (loop for i from 0 below 20
                   collect (if (evenp i)
                               (make-guest-reg-profile :name (intern (format nil "G~D" i) :keyword)
                                                       :width 64 :uses '((:alu . 2) (:addr-base . 1)))
                               (make-guest-reg-profile :name (intern (format nil "V~D" i) :keyword)
                                                       :width 128 :uses '((:vec . 3) (:vec-write . 1))))))
           (opt-big (solve-register-placement x86-model big-profs :exact-limit 16))
           (greedy-big (solve-regret-greedy x86-model big-profs))
           (ambient-big (with-effort (0) (solve-register-placement x86-model big-profs)))
           (bounded-big (solve-register-placement x86-model big-profs :effort 0)))
      (format t "Large block (20 regs -> x86-64): method=~(~A~) cost=~D spills=~D usage=~S~%"
              (getf opt-big :method) (getf opt-big :total-cost) (getf opt-big :spills)
              (getf opt-big :file-usage))
      (assert-rc (eq (getf opt-big :method) :exact) "unified B&B must prove exact optimality without N<=16 cutoff")
      (assert-rc (= (getf opt-big :spills) 0) "20 regs (10 GPR + 10 XMM) must fit with 0 spills")
      (assert-rc (and (eq (getf greedy-big :method) :greedy) (= (getf greedy-big :total-cost) 60))
                 "regret-greedy must solve 20-reg block to cost 60")
      (assert-rc (and (eq (getf ambient-big :method) :heuristic) (= (getf ambient-big :total-cost) 60))
                 "ambient (with-effort (0) ...) must govern B&B and polish to :heuristic")
      (assert-rc (and (eq (getf bounded-big :method) :heuristic) (= (getf bounded-big :total-cost) 60))
                 "effort=0 exhaustion must polish and return :heuristic")))

  ;;; ============================================================================
  ;;; 8. Gap 13: Per-Instruction Register Classes & Zero-Cost Renaming
  ;;; ============================================================================

  (format t "~%=== Gap 13: Per-instruction register classes & zero-cost renaming ===~%")

  (flet ((run-rc-case (label rc-model insns &key live-in live-out)
           (let* ((fixed (allocate-regclasses rc-model insns :live-in live-in :live-out live-out :rename-p nil))
                  (ren   (allocate-regclasses rc-model insns :live-in live-in :live-out live-out :rename-p t)))
             (multiple-value-bind (ok-f err-f)
                 (verify-regclass-allocation rc-model insns fixed :live-in live-in :live-out live-out)
               (assert-rc ok-f "~A fixed-home failed verification: ~A" label err-f))
             (multiple-value-bind (ok-r err-r)
                 (verify-regclass-allocation rc-model insns ren :live-in live-in :live-out live-out)
               (assert-rc ok-r "~A renamed failed verification: ~A" label err-r))
             (format t "~A:~%" label)
             (format t "  fixed-home: copies=~D (cost ~D) spills=~D reloads=~D overhead=~D~%"
                     (getf fixed :copies) (getf fixed :copy-cost)
                     (getf fixed :spills) (getf fixed :reloads) (getf fixed :total-overhead))
             (format t "  renamed:    copies=~D (cost ~D) spills=~D reloads=~D renames=~D overhead=~D verified=OK~%"
                     (getf ren :copies) (getf ren :copy-cost)
                     (getf ren :spills) (getf ren :reloads)
                     (getf ren :renames) (getf ren :total-overhead))
             (values fixed ren))))

    ;; 8a. CDC 6600: loads write ONLY X1..X5 (:x-load), stores read ONLY X6..X7 (:x-store)
    (let ((c60-rc (make-regclass-model
                   :name :cdc6600
                   :classes '((:x-all   :x1 :x2 :x3 :x4 :x5 :x6 :x7)
                              (:x-load  :x1 :x2 :x3 :x4 :x5)
                              (:x-store :x6 :x7))
                   :same-file-copy-cost 3
                   :spill-cost 8
                   :reload-cost 8)))

      ;; Case 1: LDA $12; ADC #$12 (SX + BX); STA $34
      ;; Fixed-home (A=X6): SA1 writes X1 -> mandatory BX6 X1 copy (3 cyc).
      ;; Zero-cost rename + lookahead: SA1 renames A->X1 (0 cyc), SX reads X1, BX targets X6 directly -> 0 copies!
      (let ((insns (list (make-rc-insn :op 'sa1-load :dst :a :writes-class :x-load :cost 3)
                         (make-rc-insn :op 'sx-add   :dst :t1 :writes-class :x-all :srcs '(:a) :reads-class '(:x-all) :cost 3)
                         (make-rc-insn :op 'bx-mask  :dst :a :writes-class :x-all :srcs '(:t1) :reads-class '(:x-all) :cost 3)
                         (make-rc-insn :op 'sa6-store :srcs '(:a) :reads-class '(:x-store) :cost 3))))
        (multiple-value-bind (fixed ren)
            (run-rc-case "CDC 6600: LDA $12; ADC #$12; STA $34" c60-rc insns
                         :live-in '((:a . :x6)) :live-out '((:a . :x6)))
          (assert-rc (= (getf fixed :copies) 1) "fixed-home must emit 1 copy after LDA")
          (assert-rc (= (getf fixed :copy-cost) 3) "fixed-home copy cost must be 3")
          (assert-rc (= (getf ren :copies) 0) "zero-cost rename + lookahead must emit 0 copies")
          (assert-rc (>= (getf ren :renames) 1) "must record zero-cost rename A -> X1")))

      ;; Case 2: LDA $12; STA $34 (direct load-to-store: unavoidable 1 copy X1 -> X6)
      (let ((insns (list (make-rc-insn :op 'sa1-load  :dst :a :writes-class :x-load :cost 3)
                         (make-rc-insn :op 'sa6-store :srcs '(:a) :reads-class '(:x-store) :cost 3))))
        (multiple-value-bind (fixed ren)
            (run-rc-case "CDC 6600: LDA $12; STA $34 (direct load->store)" c60-rc insns
                         :live-in '((:a . :x6)) :live-out '((:a . :any)))
          (declare (ignore fixed))
          (assert-rc (= (getf ren :copies) 1) "direct load->store must pay exact 1 copy (X1->X6)")
          (assert-rc (= (getf ren :copy-cost) 3) "copy cost must be 3")))

      ;; Case 3: Multi-insn 6502 block: LDA; ADC; STA; LDA; AND; STA
      (let ((insns (list (make-rc-insn :op 'sa1-load  :dst :a :writes-class :x-load :cost 3)
                         (make-rc-insn :op 'sx-adc    :dst :a :writes-class :x-all :srcs '(:a) :reads-class '(:x-all) :cost 3)
                         (make-rc-insn :op 'sa6-store :srcs '(:a) :reads-class '(:x-store) :cost 3)
                         (make-rc-insn :op 'sa1-load  :dst :a :writes-class :x-load :cost 3)
                         (make-rc-insn :op 'bx-and    :dst :a :writes-class :x-all :srcs '(:a) :reads-class '(:x-all) :cost 3)
                         (make-rc-insn :op 'sa6-store :srcs '(:a) :reads-class '(:x-store) :cost 3))))
        (multiple-value-bind (fixed ren)
            (run-rc-case "CDC 6600: LDA; ADC; STA; LDA; AND; STA" c60-rc insns
                         :live-in '((:a . :x6)) :live-out '((:a . :x6)))
          (assert-rc (= (getf fixed :copies) 2) "fixed-home must emit 2 copies (cost 6)")
          (assert-rc (= (getf ren :copies) 0) "renaming + lookahead eliminates both copies (0)"))))

    ;; 8b. x86-64: fixed RAX/RDX for MUL + fixed RCX for variable SHL + two-address tied-src
    (let ((x86-rc (make-regclass-model
                   :name :x86-64
                   ;; Non-fixed GPRs listed first so fixed-home picks R8/R9, proving lookahead genuinely targets RAX/RCX
                   :classes '((:gpr :r8 :r9 :rsi :rdi :rbx :rax :rcx :rdx)
                              (:rax :rax)
                              (:rdx :rdx)
                              (:rcx :rcx))
                   :same-file-copy-cost 1
                   :spill-cost 4
                   :reload-cost 4)))
      (let ((insns (list ;; Compute multiplicand and shift count in general regs: lookahead targets RAX and RCX!
                         (make-rc-insn :op 'mov-imm :dst :lhs :writes-class :gpr :cost 1)
                         (make-rc-insn :op 'mov-imm :dst :cnt :writes-class :gpr :cost 1)
                         ;; MUL rhs: reads :lhs in RAX, :rhs in GPR; writes (:lo :hi) in (:rax :rdx)
                         (make-rc-insn :op 'mul64 :dsts '(:lo :hi) :writes-class '(:rax :rdx)
                                       :srcs '(:lhs :rhs) :reads-class '(:rax :gpr) :cost 3)
                         ;; SHL lo, cnt: reads :lo in GPR (tied), :cnt in RCX; writes :res in GPR
                         (make-rc-insn :op 'shl64 :dst :res :writes-class :gpr
                                       :srcs '(:lo :cnt) :reads-class '(:gpr :rcx) :tied-src 0 :cost 1)
                         ;; ADD res, hi
                         (make-rc-insn :op 'add64 :dst :out :writes-class :gpr
                                       :srcs '(:res :hi) :reads-class '(:gpr :gpr) :tied-src 0 :cost 1))))
        (multiple-value-bind (fixed ren)
            (run-rc-case "x86-64: MUL (RAX/RDX) + SHL (RCX) + ADD" x86-rc insns
                         :live-in '((:rhs . :rbx)) :live-out '((:out . :any)))
          (assert-rc (< (getf ren :copies) (getf fixed :copies)) "x86 lookahead must cut fixed-reg copies")
          (assert-rc (= (getf ren :copies) 0) "x86 lookahead targets RAX and RCX with 0 copies"))))

    ;; 8c. PowerPC / Cell PPU: LWZ/STW base register forbids R0 (:gpr-base)
    (let ((ppc-rc (make-regclass-model
                   :name :ppu
                   :classes '((:gpr      :r0 :r3 :r4 :r5 :r6 :r7)
                              (:gpr-base :r3 :r4 :r5 :r6 :r7))
                   :same-file-copy-cost 1
                   :spill-cost 4
                   :reload-cost 4)))
      ;; Subcase 1: base computed inside block -> lookahead avoids R0 completely (0 copies!)
      (let ((insns (list (make-rc-insn :op 'add :dst :base :writes-class :gpr
                                       :srcs '(:a :b) :reads-class '(:gpr :gpr) :cost 1)
                         (make-rc-insn :op 'lwz :dst :val :writes-class :gpr
                                       :srcs '(:base) :reads-class '(:gpr-base) :cost 4)
                         (make-rc-insn :op 'stw :srcs '(:val :base) :reads-class '(:gpr :gpr-base) :cost 1))))
        (multiple-value-bind (fixed ren)
            (run-rc-case "PowerPC PPU: ADD + LWZ + STW (lookahead avoids R0)" ppc-rc insns
                         :live-in '((:a . :r0) (:b . :r4)) :live-out '((:val . :any)))
          (assert-rc (= (getf fixed :copies) 2) "fixed-home pins :base in R0 -> needs 2 copies (LWZ + STW)")
          (assert-rc (= (getf ren :copies) 0) "lookahead avoids R0 -> 0 copies")))

      ;; Subcase 2: live-in base already in R0 -> must emit 1 copy R0 -> non-R0 before LWZ
      (let ((insns (list (make-rc-insn :op 'lwz :dst :val :writes-class :gpr
                                       :srcs '(:ptr) :reads-class '(:gpr-base) :cost 4)
                         (make-rc-insn :op 'addi :dst :val2 :writes-class :gpr
                                       :srcs '(:val) :reads-class '(:gpr-base) :cost 1))))
        (multiple-value-bind (fixed ren)
            (run-rc-case "PowerPC PPU: live-in R0 used as LWZ base" ppc-rc insns
                         :live-in '((:ptr . :r0)) :live-out '((:val2 . :any)))
          (declare (ignore fixed))
          (assert-rc (= (getf ren :copies) 1) "live-in R0 as base must trigger 1 legalising copy"))))

    ;; 8d. Register-pressure spill & reload under tiny 2-register class
    (let* ((tiny-rc (make-regclass-model
                     :name :tiny2
                     :classes '((:r :r1 :r2))
                     :same-file-copy-cost 1
                     :spill-cost 5
                     :reload-cost 5))
           (insns (list (make-rc-insn :op 'def-a :dst :a :writes-class :r :cost 1)
                        (make-rc-insn :op 'def-b :dst :b :writes-class :r :cost 1)
                        (make-rc-insn :op 'def-c :dst :c :writes-class :r :cost 1) ; forces spill of farthest-next-use (:a)
                        (make-rc-insn :op 'use-bc :dst :d :writes-class :r :srcs '(:b :c) :reads-class '(:r :r) :cost 1)
                        (make-rc-insn :op 'use-ad :dst :e :writes-class :r :srcs '(:a :d) :reads-class '(:r :r) :cost 1))))
      (multiple-value-bind (fixed ren)
          (run-rc-case "Tiny 2-reg class: 3 live values (Belady spill+reload)" tiny-rc insns
                       :live-in nil :live-out '((:e . :any)))
        (declare (ignore fixed))
        (assert-rc (= (getf ren :spills) 1) "must spill exactly 1 register (farthest use :a)")
        (assert-rc (= (getf ren :reloads) 1) "must reload spilled :a exactly once")
        (assert-rc (= (getf ren :total-overhead) 10) "spill(5) + reload(5) = 10"))))

  (format t "ALL REGCLASS CHECKS PASSED~%"))
