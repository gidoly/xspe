;;;; definsn.lisp - independent oracle comparison of RDNA core:definsn against rdna-exec-step.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rdna)

;; 1. Structural invariants across every registered RDNA core:definsn
(let* ((isa (find-isa 'rdna))
       (insns (and isa (isa-insn-list 'rdna)))
       (encs (rdna-encodings))
       (sourced 0)
       (no-body 0)
       (unsourced 0))
  (unless (and isa (= (length insns) (length encs)))
    (error "core:definsn rdna count mismatch: got ~D, want ~D"
           (if insns (length insns) 0) (length encs)))
  (dolist (i insns)
    (let ((b (insn-body i)))
      (unless (and (consp b) (consp (car b)))
        (error "core:definsn rdna ~A has bare nil or empty body: ~S" (insn-name i) b))
      (cond
        ((and (= (length b) 1) (eq (caar b) 'unsourced) (stringp (cadar b)))
         (incf unsourced))
        ((and (= (length b) 1) (eq (caar b) 'no-core-body) (stringp (cadar b)))
         (incf no-body))
        (t
         (incf sourced)))))
  (unless (and (= unsourced 0) (> sourced 500) (> no-body 500))
    (error "unexpected RDNA body split: sourced=~D no-core-body=~D unsourced=~D"
           sourced no-body unsourced)))

;; 2. Verify RDNA-DECODE fast table is intact
(multiple-value-bind (w n) (rdna-encode 's_add_u32 :sdst 2 :ssrc0 0 :ssrc1 1)
  (declare (ignore n))
  (let ((idx (rdna-decode (ldb (byte 32 0) w) 0)))
    (unless (and (>= idx 0) (eq (first (nth idx (rdna-encodings))) 's_add_u32))
      (error "rdna-decode failed for s_add_u32: got idx=~D" idx))))
(multiple-value-bind (w n) (rdna-encode 'v_add_nc_u32 :vdst 3 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (declare (ignore n))
  (let ((idx (rdna-decode (ldb (byte 32 0) w) 0)))
    (unless (and (>= idx 0) (eq (first (nth idx (rdna-encodings))) 'v_add_nc_u32))
      (error "rdna-decode failed for v_add_nc_u32: got idx=~D" idx))))
(multiple-value-bind (w n) (rdna-encode 's_endpgm)
  (declare (ignore n))
  (let ((idx (rdna-decode (ldb (byte 32 0) w) 0)))
    (unless (and (>= idx 0) (eq (first (nth idx (rdna-encodings))) 's_endpgm))
      (error "rdna-decode failed for s_endpgm: got idx=~D" idx))))

;; 3. Independent oracle harness comparing core:definsn against main's rdna-exec-step
(defvar *rdna-oracle-checks* 0)

(defun f32b (x) (f32-bits (float x 1.0)))

(defun rdna-waves-equal-check (label a b vgprs-to-check)
  "Verify every SGPR, SCC, NPC, and checked VGPR (all 64 lanes) match between wave A and wave B."
  (unless (= (rdna-scc a) (rdna-scc b))
    (error "~A: SCC mismatch definsn=~D vs rdna-exec-step=~D" label (rdna-scc a) (rdna-scc b)))
  (unless (= (rdna-npc a) (rdna-npc b))
    (error "~A: NPC mismatch definsn=~X vs rdna-exec-step=~X" label (rdna-npc a) (rdna-npc b)))
  (dotimes (s 128)
    (let ((ga (aref (rdna-sgpr a) s)) (gb (aref (rdna-sgpr b) s)))
      (unless (= ga gb)
        (error "~A: SGPR[~D] mismatch definsn=~X vs rdna-exec-step=~X" label s ga gb))))
  (dolist (v vgprs-to-check)
    (dotimes (l 64)
      (let ((ga (rdna-vgpr-get32 a v l)) (gb (rdna-vgpr-get32 b v l)))
        (unless (= ga gb)
          (error "~A: VGPR[~D][lane ~D] mismatch definsn=~X vs rdna-exec-step=~X" label v l ga gb))))))

(defun check-vs-exec (label fn word dwords setup &key (vgprs '(0 1 2 3 4 5 6 7)) (verify nil))
  "Run FN (core:definsn) and RDNA-EXEC-STEP on identical wave states and assert bit-exact equality."
  (let ((w-def (make-rdna))
        (w-exe (make-rdna)))
    (funcall setup w-def)
    (funcall setup w-exe)
    (let* ((pc (rdna-pc w-exe))
           (widx (ash pc -2))
           (ndw (length dwords)))
      ;; Load dwords for rdna-exec-step at PC
      (dotimes (i (+ widx ndw)) (rdna-exec-prog-put i 0))
      (loop for dw in dwords for k from 0 do (rdna-exec-prog-put (+ widx k) dw))
      (rdna-exec-set-nprog (+ widx ndw))
      (let ((st (rdna-exec-step w-exe)))
        (unless (= st +rdna-exec-running+)
          (error "~A: rdna-exec-step returned status ~D (bad-op ~D)" label st *rdna-exec-bad-op*)))
      ;; Run core:definsn with standard pre-step NPC = PC + 4 * ndw
      (setf (rdna-npc w-def) (wrap 64 (+ pc (* 4 ndw))))
      (funcall fn w-def word)
      (rdna-waves-equal-check label w-def w-exe vgprs)
      (when verify (funcall verify w-def))
      (incf *rdna-oracle-checks*))))

(defun enc-dwords (word ndw &optional lit)
  "Pack encoded WORD (NDW dwords) plus optional trailing 32-bit LIT into (values word64 dwords)."
  (cond
    ((and (= ndw 1) lit)
     (let ((lo (ldb (byte 32 0) word))
           (hi (ldb (byte 32 0) lit)))
       (values (logior lo (ash hi 32)) (list lo hi))))
    ((= ndw 1)
     (let ((lo (ldb (byte 32 0) word)))
       (values lo (list lo))))
    (t
     (let ((lo (ldb (byte 32 0) word))
           (hi (ldb (byte 32 32) word)))
       (values word (list lo hi))))))

;; --- All 8 bug cases from #3549 review + carry-out + V_FMAAK/V_MADAK + wave32/wave64 ---

;; Case 1: Inline float constant (v_add_f32 v5, 1.0, v2 with v2 = 2.0 -> 3.0)
(multiple-value-bind (w n) (rdna-encode 'v_add_f32 :vdst 5 :src0 242 :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_add_f32 inline 1.0" #'rdna/v_add_f32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xF 0)
                     (dotimes (l 4) (rdna-vgpr-set32 wave 2 l (f32b 2.0))))
                   :verify (lambda (wave)
                             (unless (= (rdna-vgpr-get32 wave 5 0) (f32b 3.0))
                               (error "v_add_f32 inline 1.0 got ~X, want 40400000"
                                      (rdna-vgpr-get32 wave 5 0)))))))

;; Case 2: 32-bit literal constant (s_add_u32 s4, s1, 0x12345678)
(multiple-value-bind (w n) (rdna-encode 's_add_u32 :sdst 4 :ssrc0 1 :ssrc1 +src-literal+)
  (multiple-value-bind (w64 dws) (enc-dwords w n #x12345678)
    (check-vs-exec "s_add_u32 literal 0x12345678" #'rdna/s_add_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (rdna-sgpr-set32 wave 1 #x00000002))
                   :verify (lambda (wave)
                             (unless (= (rdna-sgpr-get32 wave 4) #x1234567A)
                               (error "s_add_u32 literal got ~X, want 1234567A"
                                      (rdna-sgpr-get32 wave 4)))))))

;; Case 3a: VOP3 NEG modifier (v_fma_f32 v5, -v1, v2, v3)
(multiple-value-bind (w n) (rdna-encode 'v_fma_f32 :vdst 5
                                        :src0 (rdna-vgpr-operand 1)
                                        :src1 (rdna-vgpr-operand 2)
                                        :src2 (rdna-vgpr-operand 3)
                                        :neg 1)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_fma_f32 neg src0" #'rdna/v_fma_f32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x5 0)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l (f32b 2.0))
                       (rdna-vgpr-set32 wave 2 l (f32b 3.0))
                       (rdna-vgpr-set32 wave 3 l (f32b 10.0))))
                   :verify (lambda (wave)
                             (unless (= (rdna-vgpr-get32 wave 5 0) (f32b 4.0))
                               (error "v_fma_f32 -v1*v2+v3 got ~X, want 40800000 (4.0)"
                                      (rdna-vgpr-get32 wave 5 0)))))))

;; Case 3b: VOP3 ABS + OMOD (*2) + CLMP ([0, 1]) modifiers
(multiple-value-bind (w n) (rdna-encode 'v_fma_f32 :vdst 5
                                        :src0 (rdna-vgpr-operand 1)
                                        :src1 (rdna-vgpr-operand 2)
                                        :src2 (rdna-vgpr-operand 3)
                                        :abs 1 :omod 1 :clmp 1)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_fma_f32 abs+omod+clmp" #'rdna/v_fma_f32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x3 0)
                     (rdna-vgpr-set32 wave 1 0 (f32b -0.25))
                     (rdna-vgpr-set32 wave 2 0 (f32b 1.0))
                     (rdna-vgpr-set32 wave 3 0 (f32b 0.125))
                     (rdna-vgpr-set32 wave 1 1 (f32b -2.0))
                     (rdna-vgpr-set32 wave 2 1 (f32b 1.0))
                     (rdna-vgpr-set32 wave 3 1 (f32b 0.0)))
                   :verify (lambda (wave)
                             (unless (and (= (rdna-vgpr-get32 wave 5 0) (f32b 0.75))
                                          (= (rdna-vgpr-get32 wave 5 1) (f32b 1.0)))
                               (error "v_fma_f32 abs+omod+clmp mismatch: l0=~X l1=~X"
                                      (rdna-vgpr-get32 wave 5 0) (rdna-vgpr-get32 wave 5 1)))))))

;; Case 4: Vector instruction with EXEC = 0 must leave v5 unchanged
(multiple-value-bind (w n) (rdna-encode 'v_add_nc_u32 :vdst 5 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_add_nc_u32 EXEC=0" #'rdna/v_add_nc_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave 0 0)
                     (rdna-vgpr-set32 wave 1 0 111)
                     (rdna-vgpr-set32 wave 2 0 222)
                     (rdna-vgpr-set32 wave 5 0 #xCAFEBABE))
                   :verify (lambda (wave)
                             (unless (= (rdna-vgpr-get32 wave 5 0) #xCAFEBABE)
                               (error "v_add_nc_u32 with EXEC=0 overwrote v5: ~X"
                                      (rdna-vgpr-get32 wave 5 0)))))))

;; Case 5: s_branch +4 at 0x100 -> 0x114 (next PC + 4*4), plus s_cbranch_scc1 taken/not-taken
(multiple-value-bind (w n) (rdna-encode 's_branch :simm16 4)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_branch +4 at 0x100" #'rdna/s_branch w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (setf (rdna-pc wave) #x100))
                   :verify (lambda (wave)
                             (unless (= (rdna-npc wave) #x114)
                               (error "s_branch +4 at 0x100 got ~X, want 114" (rdna-npc wave)))))))
(multiple-value-bind (w n) (rdna-encode 's_cbranch_scc1 :simm16 #xFFFC)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_cbranch_scc1 taken" #'rdna/s_cbranch_scc1 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (setf (rdna-pc wave) #x100 (rdna-scc wave) 1))
                   :verify (lambda (wave)
                             (unless (= (rdna-npc wave) #xF4)
                               (error "s_cbranch_scc1 taken got ~X, want F4" (rdna-npc wave)))))
    (check-vs-exec "s_cbranch_scc1 not-taken" #'rdna/s_cbranch_scc1 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (setf (rdna-pc wave) #x100 (rdna-scc wave) 0))
                   :verify (lambda (wave)
                             (unless (= (rdna-npc wave) #x104)
                               (error "s_cbranch_scc1 not-taken got ~X, want 104" (rdna-npc wave)))))))

;; Case 6: v_div_fmas_f32 with VCC = 1 (and VCC = 0) reads actual VCC, not S2
(multiple-value-bind (w n) (rdna-encode 'v_div_fmas_f32 :vdst 5
                                        :src0 (rdna-vgpr-operand 1)
                                        :src1 (rdna-vgpr-operand 2)
                                        :src2 (rdna-vgpr-operand 3))
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_div_fmas_f32 VCC=1 vs VCC=0" #'rdna/v_div_fmas_f32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x3 0)
                     ;; lane 0: VCC=1, lane 1: VCC=0; S2 has bit 0 = 0 (f32 1.0 = 0x3F800000)
                     (rdna-set-vcc-mask wave #x1)
                     (dotimes (l 2)
                       (rdna-vgpr-set32 wave 1 l (f32b 2.0))
                       (rdna-vgpr-set32 wave 2 l (f32b 3.0))
                       (rdna-vgpr-set32 wave 3 l (f32b 1.0)))))))

;; Case 7: s_cbranch_vccz in wave32 with VCC_LO = 0, VCC_HI = 5 -> taken; in wave64 -> not taken
(multiple-value-bind (w n) (rdna-encode 's_cbranch_vccz :simm16 4)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_cbranch_vccz wave32 VCC_HI ignored" #'rdna/s_cbranch_vccz w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (setf (rdna-pc wave) #x100)
                     (rdna-sgpr-set32 wave +src-vcc-lo+ 0)
                     (rdna-sgpr-set32 wave +src-vcc-hi+ 5))
                   :verify (lambda (wave)
                             (unless (= (rdna-npc wave) #x114)
                               (error "s_cbranch_vccz wave32 got ~X, want 114" (rdna-npc wave)))))
    (check-vs-exec "s_cbranch_vccz wave64 VCC_HI seen" #'rdna/s_cbranch_vccz w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFFFFFFFFFF 1)
                     (setf (rdna-pc wave) #x100)
                     (rdna-sgpr-set32 wave +src-vcc-lo+ 0)
                     (rdna-sgpr-set32 wave +src-vcc-hi+ 5))
                   :verify (lambda (wave)
                             (unless (= (rdna-npc wave) #x104)
                               (error "s_cbranch_vccz wave64 got ~X, want 104" (rdna-npc wave)))))))

;; Case 8: s_and_saveexec_b32 in wave32 must keep EXEC_HI unchanged
(multiple-value-bind (w n) (rdna-encode 's_and_saveexec_b32 :sdst 4 :ssrc0 1)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_and_saveexec_b32 wave32 keeps EXEC_HI" #'rdna/s_and_saveexec_b32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x000000FF 0)
                     (rdna-sgpr-set32 wave +src-exec-hi+ #x12345678)
                     (rdna-sgpr-set32 wave 1 #x0000000F))
                   :verify (lambda (wave)
                             (unless (and (= (rdna-sgpr-get32 wave +src-exec-hi+) #x12345678)
                                          (= (rdna-sgpr-get32 wave +src-exec-lo+) #x0000000F)
                                          (= (rdna-sgpr-get32 wave 4) #x000000FF))
                               (error "s_and_saveexec_b32 wave32 EXEC_HI clobbered: hi=~X lo=~X s4=~X"
                                      (rdna-sgpr-get32 wave +src-exec-hi+)
                                      (rdna-sgpr-get32 wave +src-exec-lo+)
                                      (rdna-sgpr-get32 wave 4)))))))

;; Case 9: All carry-out / div_scale instructions across multiple active+inactive lanes (wave32 & wave64)
(multiple-value-bind (w n) (rdna-encode 'v_add_co_u32 :vdst 5 :sdst 10
                                        :src0 (rdna-vgpr-operand 1) :src1 (rdna-vgpr-operand 2))
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_add_co_u32 wave32 multi-lane" #'rdna/v_add_co_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b101101 0)
                     (rdna-sgpr-set32 wave 10 #xFFFFFFFF)
                     (dotimes (l 6)
                       (rdna-vgpr-set32 wave 1 l (if (evenp l) #xFFFFFFFF 10))
                       (rdna-vgpr-set32 wave 2 l 5))))
    (check-vs-exec "v_add_co_u32 wave64 multi-lane" #'rdna/v_add_co_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x000000050000000B 1)
                     (rdna-sgpr-set64 wave 10 #xFFFFFFFFFFFFFFFF)
                     (dolist (l '(0 1 3 32 34))
                       (rdna-vgpr-set32 wave 1 l (if (evenp l) #xFFFFFFFF 7))
                       (rdna-vgpr-set32 wave 2 l 9))))))

(multiple-value-bind (w n) (rdna-encode 'v_sub_co_u32 :vdst 5 :sdst 10
                                        :src0 (rdna-vgpr-operand 1) :src1 (rdna-vgpr-operand 2))
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_sub_co_u32 wave32 multi-lane" #'rdna/v_sub_co_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b1111 0)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l (if (evenp l) 2 10))
                       (rdna-vgpr-set32 wave 2 l 5))))))

(multiple-value-bind (w n) (rdna-encode 'v_subrev_co_u32 :vdst 5 :sdst 10
                                        :src0 (rdna-vgpr-operand 1) :src1 (rdna-vgpr-operand 2))
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_subrev_co_u32 wave32 multi-lane" #'rdna/v_subrev_co_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b1111 0)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l 5)
                       (rdna-vgpr-set32 wave 2 l (if (evenp l) 2 10)))))))

(multiple-value-bind (w n) (rdna-encode 'v_add_co_ci_u32 :vdst 5 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_add_co_ci_u32 wave32 multi-lane" #'rdna/v_add_co_ci_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b1111 0)
                     (rdna-set-vcc-mask wave #b0101)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l #xFFFFFFFF)
                       (rdna-vgpr-set32 wave 2 l 0))))
    (check-vs-exec "v_add_co_ci_u32 wave64 multi-lane" #'rdna/v_add_co_ci_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x0000000300000003 1)
                     (rdna-set-vcc-mask wave #x0000000100000002)
                     (dolist (l '(0 1 32 33))
                       (rdna-vgpr-set32 wave 1 l #xFFFFFFFF)
                       (rdna-vgpr-set32 wave 2 l 0))))))

(multiple-value-bind (w n) (rdna-encode 'v_sub_co_ci_u32 :vdst 5 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_sub_co_ci_u32 wave32 multi-lane" #'rdna/v_sub_co_ci_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b1111 0)
                     (rdna-set-vcc-mask wave #b1010)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l 5)
                       (rdna-vgpr-set32 wave 2 l 5))))))

(multiple-value-bind (w n) (rdna-encode 'v_subrev_co_ci_u32 :vdst 5 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_subrev_co_ci_u32 wave32 multi-lane" #'rdna/v_subrev_co_ci_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b1111 0)
                     (rdna-set-vcc-mask wave #b0110)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l 5)
                       (rdna-vgpr-set32 wave 2 l 5))))))

(multiple-value-bind (w n) (rdna-encode 'v_div_scale_f32 :vdst 5 :sdst 10
                                        :src0 (rdna-vgpr-operand 1)
                                        :src1 (rdna-vgpr-operand 2)
                                        :src2 (rdna-vgpr-operand 3))
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_div_scale_f32 wave32 multi-lane" #'rdna/v_div_scale_f32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b11 0)
                     (dotimes (l 2)
                       (rdna-vgpr-set32 wave 1 l (f32b 1.0))
                       (rdna-vgpr-set32 wave 2 l (if (= l 0) #x00800000 (f32b 2.0)))
                       (rdna-vgpr-set32 wave 3 l (f32b 1.0)))))))

;; Case 10: V_FMAAK_F32 & V_MADAK_F32 (literal K is bits 63..32 of the same 64-bit word)
(multiple-value-bind (w n) (rdna-encode 'v_fmaak_f32 :vdst 5 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n (f32b 4.0))
    (check-vs-exec "v_fmaak_f32 literal K" #'rdna/v_fmaak_f32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x3 0)
                     (dotimes (l 2)
                       (rdna-vgpr-set32 wave 1 l (f32b 2.0))
                       (rdna-vgpr-set32 wave 2 l (f32b 3.0))))
                   :verify (lambda (wave)
                             (unless (= (rdna-vgpr-get32 wave 5 0) (f32b 10.0))
                               (error "v_fmaak_f32 got ~X, want 41200000 (10.0)"
                                      (rdna-vgpr-get32 wave 5 0)))))))

;; Case 11: SALU 32/64, SOPK, SOPC, VOP1, VOP2, VOPC, V_CMPX wave32 & wave64
(multiple-value-bind (w n) (rdna-encode 's_sub_i32 :sdst 4 :ssrc0 1 :ssrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_sub_i32 overflow" #'rdna/s_sub_i32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (rdna-sgpr-set32 wave 1 #x80000000)
                     (rdna-sgpr-set32 wave 2 1)))))

(multiple-value-bind (w n) (rdna-encode 's_and_b64 :sdst 6 :ssrc0 2 :ssrc1 4)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_and_b64" #'rdna/s_and_b64 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (rdna-sgpr-set64 wave 2 #xF0F0F0F012345678)
                     (rdna-sgpr-set64 wave 4 #x0FF00FF0FFFFFFFF)))))

(multiple-value-bind (w n) (rdna-encode 's_movk_i32 :sdst 3 :simm16 #xFFF0)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_movk_i32" #'rdna/s_movk_i32 w64 dws
                   (lambda (wave) (rdna-exec-init wave #xFFFFFFFF 0)))))

(multiple-value-bind (w n) (rdna-encode 's_cmp_lt_i32 :ssrc0 1 :ssrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "s_cmp_lt_i32" #'rdna/s_cmp_lt_i32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #xFFFFFFFF 0)
                     (rdna-sgpr-set32 wave 1 #xFFFFFFFB)
                     (rdna-sgpr-set32 wave 2 3)))))

(multiple-value-bind (w n) (rdna-encode 'v_bfrev_b32 :vdst 5 :src0 (rdna-vgpr-operand 1))
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_bfrev_b32" #'rdna/v_bfrev_b32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x5 0)
                     (rdna-vgpr-set32 wave 1 0 #x12345678)
                     (rdna-vgpr-set32 wave 1 2 #x89ABCDEF)))))

(multiple-value-bind (w n) (rdna-encode 'v_cmp_lt_f32 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_cmp_lt_f32 multi-lane" #'rdna/v_cmp_lt_f32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b1111 0)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l (f32b (if (evenp l) 1.0 3.0)))
                       (rdna-vgpr-set32 wave 2 l (f32b 2.0)))))))

(multiple-value-bind (w n) (rdna-encode 'v_cmpx_eq_u32 :src0 (rdna-vgpr-operand 1) :vsrc1 2)
  (multiple-value-bind (w64 dws) (enc-dwords w n)
    (check-vs-exec "v_cmpx_eq_u32 wave32 keeps EXEC_HI" #'rdna/v_cmpx_eq_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #b1111 0)
                     (rdna-sgpr-set32 wave +src-exec-hi+ #xABCDEF01)
                     (dotimes (l 4)
                       (rdna-vgpr-set32 wave 1 l (if (evenp l) 42 7))
                       (rdna-vgpr-set32 wave 2 l 42))))
    (check-vs-exec "v_cmpx_eq_u32 wave64" #'rdna/v_cmpx_eq_u32 w64 dws
                   (lambda (wave)
                     (rdna-exec-init wave #x0000000300000003 1)
                     (dolist (l '(0 1 32 33))
                       (rdna-vgpr-set32 wave 1 l (if (evenp l) 42 7))
                       (rdna-vgpr-set32 wave 2 l 42))))))

;; Case 12: VOP3 (_e64) form of VOP1/VOP2/VOPC opcodes must refuse by name without writing v5/s4/vcc
(defun check-vop3-e64-refused (op fn vop3-word)
  (let* ((lo (ldb (byte 32 0) vop3-word))
         (hi (ldb (byte 32 32) vop3-word))
         (idx (rdna-decode lo hi))
         (wave (make-rdna)))
    (unless (and (>= idx 0) (eq (first (nth idx (rdna-encodings))) op))
      (error "rdna-decode did not map ~A_e64 to ~A (got idx=~D)" op op idx))
    (rdna-exec-init wave #xF 0)
    (dotimes (l 4)
      (rdna-vgpr-set32 wave 1 l (f32b 1.0))
      (rdna-vgpr-set32 wave 2 l (f32b 2.0))
      (rdna-vgpr-set32 wave 5 l #xCAFEBABE))
    (rdna-sgpr-set32 wave 4 #xDEADBEEF)
    (rdna-set-vcc-mask wave #xA5A5A5A5)
    (let* ((orig (symbol-function 'core:host-write-string))
           (msg (unwind-protect
                     (progn
                       (setf (symbol-function 'core:host-write-string)
                             (lambda (s) (host-console-error 0) (throw 'rdna-refused s)))
                       (catch 'rdna-refused
                         (funcall fn wave vop3-word)
                         nil))
                  (setf (symbol-function 'core:host-write-string) orig)))
           (want-prefix (format nil "~(~A~): no-core-body:" op)))
      (unless (and (stringp msg)
                   (search want-prefix msg)
                   (search "VOP3 form of VOP1/VOP2/VOPC" msg))
        (error "~A_e64 was not refused by name via no-core-body: got ~S" op msg))
      (unless (and (= (rdna-vgpr-get32 wave 5 0) #xCAFEBABE)
                   (= (rdna-sgpr-get32 wave 4) #xDEADBEEF)
                   (= (rdna-vcc-mask wave) #xA5A5A5A5))
        (error "~A_e64 wrote state before refusing: v5=~X s4=~X vcc=~X"
               op (rdna-vgpr-get32 wave 5 0) (rdna-sgpr-get32 wave 4) (rdna-vcc-mask wave)))
      (incf *rdna-oracle-checks*))))

(multiple-value-bind (w n) (rdna-encode-vop3 'v_add_f32 :vdst 5 :src0 (rdna-vgpr-operand 1) :src1 (rdna-vgpr-operand 2))
  (declare (ignore n))
  (check-vop3-e64-refused 'v_add_f32 #'rdna/v_add_f32 w))
(multiple-value-bind (w n) (rdna-encode-vop3 'v_cmp_lt_f32 :vdst 4 :src0 (rdna-vgpr-operand 1) :src1 (rdna-vgpr-operand 2))
  (declare (ignore n))
  (check-vop3-e64-refused 'v_cmp_lt_f32 #'rdna/v_cmp_lt_f32 w))
(multiple-value-bind (w n) (rdna-encode-vop3 'v_mov_b32 :vdst 5 :src0 (rdna-vgpr-operand 1))
  (declare (ignore n))
  (check-vop3-e64-refused 'v_mov_b32 #'rdna/v_mov_b32 w))

(format t "rdna_definsn: ~D oracle checks passed~%" *rdna-oracle-checks*)
