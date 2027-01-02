;;;; r700grv.lisp - tests for AMD R700 -> core:grv -> SPIR-V lifting (src/sys/wiiu/r700grv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.r700grv
  (:use :cl :core :isa.r700 :r700grv))

(in-package :test.r700grv)

(defvar *fail* 0)

(defun chk (name got want)
  (unless (eql got want)
    (format t "FAIL ~A: got ~S want ~S~%" name got want)
    (incf *fail*)))

(defun chk-true (name cond)
  (unless cond
    (format t "FAIL ~A: expected true~%" name)
    (incf *fail*)))

(defun put-qword (arr q w0 w1)
  (setf (aref arr (* q 2)) w0
        (aref arr (+ (* q 2) 1)) w1))

(defun compile-to-spv (stage)
  (shade-iface-copy isel:*gs-iface* *r700grv-iface*)
  (isel:grvspv-compile-iface stage :sb-set 1 :sb-base 2 :sb-readonly 1))

(defun run-r700grv-tests ()
  (let ((p (make-r700-prog)))
    ;; 1. Vertex shader: CALL_FS (VTX_INST_SEMANTIC FLOAT_32_32_32) -> KCache UBO DOT4/MULADD -> POS0 + PARAM0
    (r700grv-reset-prog p 0)
    (setf (r7p-nsem p) 2
          (aref (r7p-sem-map p) 0) 0 ; sem 0 -> R1
          (aref (r7p-sem-map p) 1) 1 ; sem 1 -> R2
          (r7p-nvs-out p) 1
          (aref (r7p-vs-out-id p) 0) #x00000000) ; PARAM0 -> semantic 0
    ;; Fetch shader: CF_INST_VTX (addr=2, count=1 -> 2 fetches), CF_INST_RETURN (eop=1)
    (let ((fs (r7p-fs-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_vtx :count 1)
        (put-qword fs 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_return :end-of-program 1)
        (put-qword fs 1 w0 w1))
      ;; Fetch 0: sem 0 (R1), buf 0, off 0, FMT_32_32_32_FLOAT (48), SCALED(2), ENDIAN_8IN32(2)
      (setf (aref fs 4) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id 0 :src_gpr 0 :src_sel_x 0)
            (aref fs 5) (r700-word vtx_word1_sem :semantic_id 0 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 5
                                   :data_format 48 :num_format_all 2 :format_comp_all 0)
            (aref fs 6) (r700-word vtx_word2 :offset 0 :endian_swap 2)
            (aref fs 7) 0)
      ;; Fetch 1: sem 1 (R2), buf 1, off 4, FMT_32_32_FLOAT (30), SCALED(2), ENDIAN_8IN32(2)
      (setf (aref fs 8) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id 1 :src_gpr 0 :src_sel_x 0)
            (aref fs 9) (r700-word vtx_word1_sem :semantic_id 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 4 :dst_sel_w 5
                                   :data_format 30 :num_format_all 2 :format_comp_all 0)
            (aref fs 10) (r700-word vtx_word2 :offset 4 :endian_swap 2)
            (aref fs 11) 0)
      (setf (r7p-fs-nwords p) 12))
    ;; Main VS CF: q0=CALL_FS, q1=ALU(addr=4, cnt=4, KC0 bank=0 mode=1), q2=EXPORT POS0(R3), q3=EXPORT_DONE PARAM0(R2)
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_call_fs)
        (put-qword w 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 4 4 :kcache-bank0 0 :kcache-mode0 1 :kcache-addr0 0)
        (put-qword w 1 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 3 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 2 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 0 2 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 3 w0 w1))
      ;; ALU group at q4..q7: R3.x = DOT4(R1, KC0[0]), then q8: R3.y = MULADD(R1.y, 1.0f, KC0[1].y), R3.zw = R1.zw
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 0 1 0 :src1-sel 128 :src1-chan 0 :last 0)
        (put-qword w 4 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 1 1 1 :src1-sel 128 :src1-chan 1 :write-mask 0 :last 0)
        (put-qword w 5 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 2 1 2 :src1-sel 128 :src1-chan 2 :write-mask 0 :last 0)
        (put-qword w 6 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_dot4 3 3 1 3 :src1-sel 128 :src1-chan 3 :write-mask 0 :last 1)
        (put-qword w 7 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op3 'op3_inst_muladd 3 1 1 1 249 0 129 1 :last 1)
        (put-qword w 8 w0 w1))
      (setf (r7p-nwords p) 18))
    (chk "vs-translate" (r700grv-translate p) 1)
    (chk "vs-vbuf-mask" (r7p-vbuf-mask p) 3)
    (chk "vs-ubo-mask" (r7p-ubo-mask p) 1)
    (let ((nw (compile-to-spv (gfx-code shade-stage vertex))))
      (chk-true "vs-spv-ok" (> nw 20))
      (chk "vs-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "vs-spv-why" isel::*grvspv-why* 0))

    ;; 2. Pixel shader: varying R0 + FragCoord R1 -> TEX_INST_SAMPLE(unit 0) -> ALU_PUSH_BEFORE PRED_SETGT -> ELSE -> POP -> PIX0
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0        ; R0 = semantic 0
          (r7p-ps-in0 p) (logior 1 (ash 1 8) (ash 1 10)) ; NUM_INTERP=1, POSITION_ENA=1, POSITION_ADDR=1
          (aref (r7p-tex-dim p) 0) 1)       ; 2D texture on unit 0
    (let ((w (r7p-words p)))
      ;; q0: TEX clause at q6, count=0 (1 fetch)
      (multiple-value-bind (w0 w1) (r700-enc-cf 6 'cf_inst_tex :count 0)
        (put-qword w 0 w0 w1))
      ;; q1: ALU_PUSH_BEFORE at q8, count=0: PRED_SETGT(R0.x, 0.5f) update_exec=1
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 8 0 :cf-inst 'cf_inst_alu_push_before)
        (put-qword w 1 w0 w1))
      ;; q2: ALU at q9, count=0: R2.x = ADD(R2.x, C0.x) [then branch]
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 9 0 :cf-inst 'cf_inst_alu)
        (put-qword w 2 w0 w1))
      ;; q3: ELSE
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_else)
        (put-qword w 3 w0 w1))
      ;; q4: ALU_POP_AFTER at q10, count=0: R2.x = MUL_IEEE(R2.x, 0.5f) [else branch]
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 10 0 :cf-inst 'cf_inst_alu_pop_after)
        (put-qword w 4 w0 w1))
      ;; q5: EXPORT_DONE PIX0 from R2 (EOP=1)
      (multiple-value-bind (w0 w1) (r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 5 w0 w1))
      ;; q6..q7: TEX_INST_SAMPLE(16) res=0 src=R0 dst=R2
      (setf (aref w 12) (r700-word tex_word0 :tex_inst 16 :resource_id 0 :src_gpr 0)
            (aref w 13) (r700-word tex_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                   :coord_type_x 1 :coord_type_y 1)
            (aref w 14) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 4 :src_sel_w 5)
            (aref w 15) 0)
      ;; q8: PRED_SETGT(R0.x, 0.5f) update_exec=1
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_pred_setgt 0 0 0 0 :src1-sel 252 :update-exec 1 :write-mask 0 :last 1)
        (put-qword w 8 w0 w1))
      ;; q9: R2.x = ADD(R2.x, C0.x)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_add 2 0 2 0 :src1-sel 256 :src1-chan 0 :clamp 1 :last 1)
        (put-qword w 9 w0 w1))
      ;; q10: R2.x = MUL_IEEE(R2.x, 0.5f)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mul_ieee 2 0 2 0 :src1-sel 252 :last 1)
        (put-qword w 10 w0 w1))
      (setf (r7p-nwords p) 22))
    (chk "ps-translate" (r700grv-translate p) 1)
    (chk "ps-tex-mask" (r7p-tex-mask p) 1)
    (chk "ps-uses-ureg" (r7p-uses-ureg p) 1)
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "ps-spv-ok" (> nw 20))
      (chk "ps-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "ps-spv-why" isel::*grvspv-why* 0))

    ;; 3. R700 vector shifts (LSHL_INT) paired with Trans-only FLT_TO_INT in one VLIW5 group:
    ;;    LSHL_INT must take vector slot X (PV.x) so FLT_TO_INT on Trans (PS) does not overwrite it.
    (r700grv-reset-prog p 0)
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 2 3 :cf-inst 'cf_inst_alu)
        (put-qword w 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 1 w0 w1))
      ;; q2: solo FLT_TO_INT -> PS
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_flt_to_int 0 0 0 0 :write-mask 0 :last 1)
        (put-qword w 2 w0 w1))
      ;; q3 + q4 (same group): LSHL_INT(PS, 1) -> PV.x AND FLT_TO_INT(R0.w) -> PS
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_lshl_int 0 0 255 0 :src1-sel 250 :write-mask 0 :last 0)
        (put-qword w 3 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_flt_to_int 0 0 0 3 :write-mask 0 :last 1)
        (put-qword w 4 w0 w1))
      ;; q5: R1.x = ADD_INT(PV.x, PS)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_add_int 1 0 254 0 :src1-sel 255 :last 1)
        (put-qword w 5 w0 w1))
      (setf (r7p-nwords p) 12))
    (chk "vshift-translate" (r700grv-translate p) 1)
    ;; PV.x (add_int arg 0) must differ from PS (add_int arg 1) and be a shift, not f2i
    (let ((rx (aref r700grv::*r7g-gpr* 4)))
      (chk-true "vshift-distinct-pv-ps" (/= (core:grv-arg-of rx 0) (core:grv-arg-of rx 1))))
    (let ((nw (compile-to-spv (gfx-code shade-stage vertex))))
      (chk-true "vshift-spv-ok" (> nw 20))
      (chk "vshift-spv-why" isel::*grvspv-why* 0))

    ;; 4. Multi-group ALU_PUSH_BEFORE + ELSE(pop_count=1) + ALU_POP_AFTER + structured LOOP_START/END
    ;;    Plus unmatched PS semantic DEFAULT_VAL=(1,1,1,1) and TEX_INST_GET_GRADIENTS_H/V (7/8).
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 2
          (aref (r7p-ps-cntl p) 0) 0                 ; R0 = sem 0
          (aref (r7p-ps-cntl p) 1) (logior #xFF #x300) ; R1 = unmatched sem -> DEFAULT_VAL 3 = (1,1,1,1)
          (aref (r7p-loop-val p) 0) #x01000004)      ; step=1, init=0, count=4
    (let ((w (r7p-words p)))
      ;; q0: TEX GET_GRADIENTS_H(7) at q10
      (multiple-value-bind (w0 w1) (r700-enc-cf 10 'cf_inst_tex :count 0)
        (put-qword w 0 w0 w1))
      ;; q1: ALU_PUSH_BEFORE at q12, count=1 (2 groups: MOV first, PRED_SETGT second)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 12 1 :cf-inst 'cf_inst_alu_push_before)
        (put-qword w 1 w0 w1))
      ;; q2: ALU at q14 (then: R2.x = 1.0)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 14 0 :cf-inst 'cf_inst_alu)
        (put-qword w 2 w0 w1))
      ;; q3: ELSE with pop_count=1 (must NOT pop when falling through into else!)
      (multiple-value-bind (w0 w1) (r700-enc-cf 5 'cf_inst_else :pop-count 1)
        (put-qword w 3 w0 w1))
      ;; q4: ALU_POP_AFTER at q15 (else: R2.x = 0.5)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 15 0 :cf-inst 'cf_inst_alu_pop_after)
        (put-qword w 4 w0 w1))
      ;; q5: LOOP_START -> end=q8 (body q6..q7), cf_const=0
      (multiple-value-bind (w0 w1) (r700-enc-cf 8 'cf_inst_loop_start)
        (put-qword w 5 w0 w1))
      ;; q6: ALU at q16: R2.x = ADD(R2.x, R1.x)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 16 0 :cf-inst 'cf_inst_alu)
        (put-qword w 6 w0 w1))
      ;; q7: LOOP_END
      (multiple-value-bind (w0 w1) (r700-enc-cf 5 'cf_inst_loop_end)
        (put-qword w 7 w0 w1))
      ;; q8: EXPORT_DONE PIX0 from R2
      (multiple-value-bind (w0 w1) (r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 8 w0 w1))
      ;; q10..q11: TEX_INST_GET_GRADIENTS_H(7) src=R0 dst=R3
      (setf (aref w 20) (r700-word tex_word0 :tex_inst 7 :resource_id 0 :src_gpr 0)
            (aref w 21) (r700-word tex_word1 :dst_gpr 3 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3)
            (aref w 22) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 4 :src_sel_w 5)
            (aref w 23) 0)
      ;; q12 (group 0 of ALU_PUSH_BEFORE): R2.y = MOV(R3.x)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 2 1 3 0 :last 1)
        (put-qword w 12 w0 w1))
      ;; q13 (group 1 of ALU_PUSH_BEFORE): PRED_SETGT(R0.x, 0.5) update_exec=1
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_pred_setgt 0 0 0 0 :src1-sel 252 :update-exec 1 :write-mask 0 :last 1)
        (put-qword w 13 w0 w1))
      ;; q14 (then): R2.x = MOV(1.0)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 2 0 249 0 :last 1)
        (put-qword w 14 w0 w1))
      ;; q15 (else): R2.x = MOV(0.5)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 2 0 252 0 :last 1)
        (put-qword w 15 w0 w1))
      ;; q16 (loop body): R2.z = ADD(R2.z, R1.x)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_add 2 2 2 2 :src1-sel 1 :src1-chan 0 :last 1)
        (put-qword w 16 w0 w1))
      (setf (r7p-nwords p) 34))
    (chk "cf-loop-translate" (r700grv-translate p) 1)
    ;; R2.x must carry both 1.0f (#x3F800000) and 0.5f (#x3F000000) across its select branches
    ;; (proves multi-group ALU_PUSH_BEFORE + ELSE(pop_count=1) keeps the ELSE branch live)
    (let* ((r2x (aref r700grv::*r7g-gpr* 8))
           (b1 (core:grv-imm-of (core:grv-arg-of r2x 1)))
           (b2 (core:grv-imm-of (core:grv-arg-of r2x 2))))
      (chk-true "else-live-0.5" (or (= b1 #x3F000000) (= b2 #x3F000000))))
    ;; R1 (unmatched sem) must hold DEFAULT_VAL 3 -> 1.0f (#x3F800000) in all 4 channels
    (chk "defval-r1x" (core:grv-imm-of (aref r700grv::*r7g-gpr* 4)) #x3F800000)
    (chk "defval-r1w" (core:grv-imm-of (aref r700grv::*r7g-gpr* 7)) #x3F800000)
    ;; Derivatives flag must be set by TEX_INST_GET_GRADIENTS_H(7)
    (chk "ddx-flag" (sif-derivatives *r700grv-iface*) 1)
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "cf-loop-spv-ok" (> nw 20))
      (chk "cf-loop-spv-why" isel::*grvspv-why* 0))

    ;; 5. ALU_ELSE_AFTER (pushes before, runs PRED_SETGT, inverts after; matches isa.r700 cf.lisp)
    ;;    + PUSH_ELSE (cond=0 keeps active mask; cond=1 deactivates until ELSE).
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 1 (aref (r7p-ps-cntl p) 0) 0)
    (let ((w (r7p-words p)))
      ;; q0: ALU_ELSE_AFTER @ q6: PRED_SETGT(R0.x, 0.5) update_exec=1 -> flips to !(R0.x > 0.5)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 6 0 :cf-inst 'cf_inst_alu_else_after)
        (put-qword w 0 w0 w1))
      ;; q1: ALU_POP_AFTER @ q7: R2.x = 0.5 under inverted mask, then pops stack -> sp=0
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 7 0 :cf-inst 'cf_inst_alu_pop_after)
        (put-qword w 1 w0 w1))
      ;; q2: PUSH_ELSE (cond=0 ACTIVE): pushes active mask and stays active
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_push_else)
        (put-qword w 2 w0 w1))
      ;; q3: ALU_POP_AFTER @ q8: R2.y = 1.0 (must remain live under PUSH_ELSE cond=0), pops stack
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 8 0 :cf-inst 'cf_inst_alu_pop_after)
        (put-qword w 3 w0 w1))
      ;; q4: EXPORT_DONE PIX0 from R2
      (multiple-value-bind (w0 w1) (r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 4 w0 w1))
      ;; q6: PRED_SETGT(R0.x, 0.5) update_exec=1
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_pred_setgt 0 0 0 0 :src1-sel 252 :update-exec 1 :write-mask 0 :last 1)
        (put-qword w 6 w0 w1))
      ;; q7: R2.x = MOV(0.5)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 2 0 252 0 :last 1)
        (put-qword w 7 w0 w1))
      ;; q8: R2.y = MOV(1.0)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 2 1 249 0 :last 1)
        (put-qword w 8 w0 w1))
      (setf (r7p-nwords p) 18))
    (chk "else-after-translate" (r700grv-translate p) 1)
    (chk "else-after-sp-balanced" r700grv::*r7g-sp* 0)
    ;; R2.x must select 0.5f (#x3F000000) under inverted predicate, R2.y must be live 1.0f (#x3F800000)
    (let ((r2x (aref r700grv::*r7g-gpr* 8))
          (r2y (aref r700grv::*r7g-gpr* 9)))
      (chk-true "else-after-r2x-live"
                (or (= (core:grv-imm-of (core:grv-arg-of r2x 1)) #x3F000000)
                    (= (core:grv-imm-of (core:grv-arg-of r2x 2)) #x3F000000)))
      (chk "push-else-r2y-live" (core:grv-imm-of r2y) #x3F800000))
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "else-after-spv-ok" (> nw 20))
      (chk "else-after-spv-why" isel::*grvspv-why* 0))

    ;; 6. Explicit refusal on unmodelled CF opcode (CF_INST_EMIT_VERTEX = 21)
    (r700grv-reset-prog p 0)
    (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_emit_vertex :end-of-program 1)
      (put-qword (r7p-words p) 0 w0 w1))
    (setf (r7p-nwords p) 2)
    (chk "refuse-cf-ret" (r700grv-translate p) 0)
    (chk-true "refuse-cf-why" (> (r7p-why p) 0))
    (chk-true "refuse-cf-op" (>= (r7p-failed-op p) 0))

    ;; 7. TEX_INST_VTX_FETCH inside CF_INST_TEX: GX2 UBO buffer_id #x82 -> R0 (use_const_fields=1)
    ;;    and GX2 vertex attribute buffer_id #xA3 -> R1; scan-tex-mask must stay 0.
    (r700grv-reset-prog p 0)
    (let ((w (r7p-words p)))
      ;; q0: CF_INST_TEX at q2, count=1 (2 VTX_FETCH entries)
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_tex :count 1)
        (put-qword w 0 w0 w1))
      ;; q1: EXPORT_DONE POS0 from R0 (EOP=1)
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 0 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 1 w0 w1))
      ;; q2..q3: TEX_INST_VTX_FETCH(0) UBO #x82 -> dst_gpr=0 (R0), use_const_fields=1
      (setf (aref w 4) (r700-word vtx_word0 :vtx_inst 0 :fetch_type 0 :buffer_id #x82 :src_gpr 0 :src_sel_x 0)
            (aref w 5) (r700-word vtx_word1_gpr :dst_gpr 0 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                  :use_const_fields 1 :data_format 0)
            (aref w 6) (r700-word vtx_word2 :offset 0 :endian_swap 0)
            (aref w 7) 0)
      ;; q4..q5: TEX_INST_VTX_FETCH(0) vbuf #xA3 -> dst_gpr=1 (R1), FMT_32_32_32_32_FLOAT (35)
      (setf (aref w 8) (r700-word vtx_word0 :vtx_inst 0 :fetch_type 0 :buffer_id #xA3 :src_gpr 0 :src_sel_x 0)
            (aref w 9) (r700-word vtx_word1_gpr :dst_gpr 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                  :data_format 35 :num_format_all 2 :format_comp_all 0)
            (aref w 10) (r700-word vtx_word2 :offset 0 :endian_swap 2)
            (aref w 11) 0)
      (setf (r7p-nwords p) 12))
    (chk "vfetch-tex-scan" (r700grv-scan-tex-mask p) 0)
    (chk "vfetch-tex-translate" (r700grv-translate p) 1)
    (chk "vfetch-ubo-mask" (r7p-ubo-mask p) (ash 1 2))
    (chk "vfetch-vbuf-mask" (r7p-vbuf-mask p) (ash 1 3))
    ;; R0.x must have been overwritten by the UBO fetch (no longer the initial vertex_id add)
    (chk-true "vfetch-r0-written" (/= (aref r700grv::*r7g-gpr* 0) 0))
    (let ((nw (compile-to-spv (gfx-code shade-stage vertex))))
      (chk-true "vfetch-spv-ok" (> nw 20))
      (chk "vfetch-spv-why" isel::*grvspv-why* 0))

    ;; 8. TEX_INST_GET_TEXTURE_RESINFO(4) + TEX_INST_SET_CUBEMAP_INDEX(14) + TEX_INST_FETCH4(15)
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0
          (aref (r7p-tex-dim p) 0) 1 ; 2D on unit 0
          (aref (r7p-tex-dim p) 1) 1) ; 2D on unit 1
    (let ((w (r7p-words p)))
      ;; q0: CF_INST_TEX at q2, count=2 (RESINFO, SET_CUBEMAP_INDEX, FETCH4)
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_tex :count 2)
        (put-qword w 0 w0 w1))
      ;; q1: EXPORT_DONE PIX0 from R2 (EOP=1)
      (multiple-value-bind (w0 w1) (r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 1 w0 w1))
      ;; q2..q3: TEX_INST_GET_TEXTURE_RESINFO(4) res=1 src=R0.w -> R1 (sel_w=5 -> integer 1)
      (setf (aref w 4) (r700-word tex_word0 :tex_inst 4 :resource_id 1 :src_gpr 0)
            (aref w 5) (r700-word tex_word1 :dst_gpr 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 3 :dst_sel_w 5)
            (aref w 6) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 2 :src_sel_w 4)
            (aref w 7) 0)
      ;; q4..q5: TEX_INST_SET_CUBEMAP_INDEX(14) src=R0.z
      (setf (aref w 8) (r700-word tex_word0 :tex_inst 14 :resource_id 0 :src_gpr 0)
            (aref w 9) (r700-word tex_word1 :dst_gpr 0 :dst_sel_x 7 :dst_sel_y 7 :dst_sel_z 7 :dst_sel_w 7)
            (aref w 10) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 2 :src_sel_w 4)
            (aref w 11) 0)
      ;; q6..q7: TEX_INST_FETCH4(15) res=0 src=R0.xy -> R2
      (setf (aref w 12) (r700-word tex_word0 :tex_inst 15 :resource_id 0 :src_gpr 0)
            (aref w 13) (r700-word tex_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                  :coord_type_x 1 :coord_type_y 1)
            (aref w 14) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 4 :src_sel_w 5)
            (aref w 15) 0)
      (setf (r7p-nwords p) 16))
    (chk "resinfo-fetch4-scan" (r700grv-scan-tex-mask p) 3)
    (chk "resinfo-fetch4-translate" (r700grv-translate p) 1)
    (chk "resinfo-fetch4-tmask" (r7p-tex-mask p) 3)
    ;; RESINFO dst_sel_w=SEL_1 must write integer 1, not 1.0f (#x3F800000)
    (chk "resinfo-sel1-int" (core:grv-imm-of (aref r700grv::*r7g-gpr* 7)) 1)
    ;; FETCH4 permutes OpImageGather (0,1,2,3) -> R700 (2,0,1,3)
    (chk "fetch4-perm-x" (core:grv-imm-of (aref r700grv::*r7g-gpr* 8)) 2)
    (chk "fetch4-perm-y" (core:grv-imm-of (aref r700grv::*r7g-gpr* 9)) 0)
    (chk "fetch4-perm-z" (core:grv-imm-of (aref r700grv::*r7g-gpr* 10)) 1)
    (chk "fetch4-perm-w" (core:grv-imm-of (aref r700grv::*r7g-gpr* 11)) 3)
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "resinfo-fetch4-spv-ok" (> nw 20))
      (chk "resinfo-fetch4-spv-why" isel::*grvspv-why* 0))

    ;; FETCH4 on 1D texture must refuse explicitly
    (setf (aref (r7p-tex-dim p) 0) 0) ; 1D
    (chk "fetch4-1d-refuse" (r700grv-translate p) 0)
    (chk "fetch4-1d-why" (r7p-why p) r700grv::+r7g-why-tex-op+)

    ;; 9. GX2_PRIMITIVE_MODE_RECTS (r7p-rect-p = 1): 3-corner synthesis with PARAM0 exported before POS0
    (r700grv-reset-prog p 0)
    (setf (r7p-rect-p p) 1
          (r7p-nsem p) 2
          (aref (r7p-sem-map p) 0) 0
          (aref (r7p-sem-map p) 1) 1
          (r7p-nvs-out p) 1
          (aref (r7p-vs-out-id p) 0) #x00000000)
    (let ((fs (r7p-fs-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_vtx :count 1)
        (put-qword fs 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_return :end-of-program 1)
        (put-qword fs 1 w0 w1))
      (setf (aref fs 4) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id #xA0 :src_gpr 0 :src_sel_x 0)
            (aref fs 5) (r700-word vtx_word1_sem :semantic_id 0 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 5
                                   :data_format 48 :num_format_all 2 :format_comp_all 0)
            (aref fs 6) (r700-word vtx_word2 :offset 0 :endian_swap 2)
            (aref fs 7) 0
            (aref fs 8) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id #xA0 :src_gpr 0 :src_sel_x 0)
            (aref fs 9) (r700-word vtx_word1_sem :semantic_id 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 4 :dst_sel_w 5
                                   :data_format 30 :num_format_all 2 :format_comp_all 0)
            (aref fs 10) (r700-word vtx_word2 :offset 12 :endian_swap 2)
            (aref fs 11) 0
            (r7p-fs-nwords p) 12))
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_call_fs)
        (put-qword w 0 w0 w1))
      ;; Export PARAM0 before POS0 to verify non-zero *r7g-rect-pos-slot* tracking
      (multiple-value-bind (w0 w1) (r700-enc-export 0 2 2 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 1 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 2 w0 w1))
      (setf (r7p-nwords p) 6))
    (chk "rect-translate" (r700grv-translate p) 1)
    (chk "rect-pos-slot" r700grv::*r7g-rect-pos-slot* 1)
    (chk "rect-used-slots" r700grv::*r7g-rect-used* 3)
    (chk "rect-vbuf-mask" (r7p-vbuf-mask p) 1)
    (let ((nw (compile-to-spv (gfx-code shade-stage vertex))))
      (chk-true "rect-spv-ok" (> nw 40))
      (chk "rect-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "rect-spv-why" isel::*grvspv-why* 0))

    ;; 10. Native LE UBO (be-ubo=0), KCache LOCK_LOOP_INDEX (mode=3), unnormalized TEX, and SAMPLE_C Dref in W
    (r700grv-reset-prog p 1)
    (chk "le-ubo-default" (r7p-be-ubo p) 0)
    (setf (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0
          (aref (r7p-tex-dim p) 0) 1 ; 2D unnormalized
          (aref (r7p-tex-dim p) 1) 5) ; 2D_ARRAY shadow
    (let ((w (r7p-words p)))
      ;; q0: CF_ALU(addr=4, cnt=0, KC0 bank=2 mode=3 LOCK_LOOP_INDEX addr=1)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 4 0 :kcache-bank0 2 :kcache-mode0 3 :kcache-addr0 1)
        (put-qword w 0 w0 w1))
      ;; q1: CF_INST_TEX(addr=6, cnt=1) -> 2 TEX ops
      (multiple-value-bind (w0 w1) (r700-enc-cf 6 'cf_inst_tex :count 1)
        (put-qword w 1 w0 w1))
      ;; q2: EXPORT_DONE PIX0(R2)
      (multiple-value-bind (w0 w1) (r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 2 w0 w1))
      ;; q4: R1.x = MOV KC0[0].x (raw LE load, no bswap, offset uses AL)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 1 0 128 0 :last 1)
        (put-qword w 4 w0 w1))
      ;; q6..7: TEX_INST_SAMPLE(16) unit 0 with coord_type_x=0 (unnormalized) -> R2
      (setf (aref w 12) (r700-word tex_word0 :tex_inst 16 :resource_id 0 :src_gpr 0)
            (aref w 13) (r700-word tex_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                   :coord_type_x 0 :coord_type_y 0 :coord_type_z 1 :coord_type_w 1)
            (aref w 14) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 2 :src_sel_w 3)
            (aref w 15) 0)
      ;; q8..9: TEX_INST_SAMPLE_C(24) unit 1 (2D_ARRAY) -> R3 (Dref comes from W=src_sel_w, not Z)
      (setf (aref w 16) (r700-word tex_word0 :tex_inst 24 :resource_id 1 :src_gpr 0)
            (aref w 17) (r700-word tex_word1 :dst_gpr 3 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                   :coord_type_x 1 :coord_type_y 1 :coord_type_z 1 :coord_type_w 1)
            (aref w 18) (r700-word tex_word2 :sampler_id 1 :src_sel_x 0 :src_sel_y 1 :src_sel_z 2 :src_sel_w 3)
            (aref w 19) 0)
      (setf (r7p-nwords p) 20))
    (chk "le-kcache-tex-xl" (r700grv-translate p) 1)
    (chk "le-kcache-ubo-mask" (r7p-ubo-mask p) (ash 1 2))
    ;; R1.x must be a direct grv "load" node (not bswap "or") when be-ubo = 0
    (chk "le-kcache-no-bswap" (aref core:*grv-kind* (aref r700grv::*r7g-gpr* 4)) (core:grv-kind "load"))
    ;; Unit 0 must have +shade-sample-texels+ set from coord_type_x=0
    (chk-true "unnorm-texels-flag" (/= (logand (aref (core:sif-sampler-flags r700grv:*r700grv-iface*) 0)
                                               core:+shade-sample-texels+) 0))
    ;; Unit 1 must have shadow + array flags set and compile cleanly to SPIR-V
    (chk-true "shadow-arr-flags"
              (= (logand (aref (core:sif-sampler-flags r700grv:*r700grv-iface*) 1)
                         (logior core:+shade-sample-shadow+ core:+shade-sample-array+))
                 (logior core:+shade-sample-shadow+ core:+shade-sample-array+)))
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "le-kcache-tex-spv-ok" (> nw 20))
      (chk "le-kcache-tex-spv-why" isel::*grvspv-why* 0))

    ;; 11. Relative KCache indexing (rel=1 via AR) and DimCube R700 (S, T, FaceID) -> 3D cube direction
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0
          (aref (r7p-tex-dim p) 0) 3) ; GX2_SURFACE_DIM_TEXTURE_CUBE
    (let ((w (r7p-words p)))
      ;; q0: CF_ALU(addr=4, cnt=1, KC0 bank=1 mode=1 addr=0)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 4 1 :kcache-bank0 1 :kcache-mode0 1 :kcache-addr0 0)
        (put-qword w 0 w0 w1))
      ;; q1: CF_INST_TEX(addr=6, cnt=0) -> 1 Cube sample on unit 0
      (multiple-value-bind (w0 w1) (r700-enc-cf 6 'cf_inst_tex :count 0)
        (put-qword w 1 w0 w1))
      ;; q2: EXPORT_DONE PIX0(R2)
      (multiple-value-bind (w0 w1) (r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 2 w0 w1))
      ;; q4: MOVA_INT AR.x = R0.x
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mova_int 0 0 0 0 :write-mask 0 :last 1)
        (put-qword w 4 w0 w1))
      ;; q5: R1.x = MOV KC0[0 + AR.x].x (src0-rel=1, index-mode=0)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 1 0 128 0 :src0-rel 1 :index-mode 0 :last 1)
        (put-qword w 5 w0 w1))
      ;; q6..7: TEX_INST_SAMPLE(16) unit 0 (DimCube, coord_type_x=0 must NOT set +shade-sample-texels+) -> R2
      (setf (aref w 12) (r700-word tex_word0 :tex_inst 16 :resource_id 0 :src_gpr 0)
            (aref w 13) (r700-word tex_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                   :coord_type_x 0 :coord_type_y 0 :coord_type_z 0 :coord_type_w 1)
            (aref w 14) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 2 :src_sel_w 3)
            (aref w 15) 0)
      (setf (r7p-nwords p) 16))
    (chk "cube-kcache-rel-xl" (r700grv-translate p) 1)
    (chk "cube-kcache-ubo-mask" (r7p-ubo-mask p) (ash 1 1))
    (chk "cube-dim" (aref (core:sif-sampler-dim r700grv:*r700grv-iface*) 0) (gfx-code shade-dim dim-cube))
    (chk "cube-not-texels" (logand (aref (core:sif-sampler-flags r700grv:*r700grv-iface*) 0)
                                   core:+shade-sample-texels+) 0)
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "cube-kcache-rel-spv-ok" (> nw 30))
      (chk "cube-kcache-rel-spv-why" isel::*grvspv-why* 0))

    ;; 12. R700 CF_INST_MEM_STREAM0 (ci=32) vertex shader stream-out -> core:grv -> SPIR-V
    ;;     (including dummy EXPORT_POS when VS has no position export, and refusal on rw_rel=1)
    (r700grv-reset-prog p 0)
    (let ((w (r7p-words p)))
      ;; q0: CF_ALU(addr=2, cnt=1) -> R1.x = 1.0f, R1.y = 0.5f, R1.z = 0.0f
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 2 1)
        (put-qword w 0 w0 w1))
      ;; q1: CF_INST_MEM_STREAM0 (ci=32), type=0, array_base=0, rw_gpr=1, elem_size=2 (3 dwords),
      ;;     comp_mask=#x7 (XYZ), burst_count=0 (1 burst), EOP=1
      (setf (aref w 2) (r700-word cf_alloc_export_word0 :array_base 0 :type 0 :rw_gpr 1 :rw_rel 0 :elem_size 2)
            (aref w 3) (logior (r700-word cf_alloc_export_word1_buf :comp_mask #x7)
                               (r700-word cf_alloc_export_word1 :burst_count 0 :end_of_program 1 :cf_inst 32)))
      ;; q2..3: R1.x = MOV(1.0), R1.y = MOV(0.5), R1.z = MOV(0.0)
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 1 0 249 0 :last 0)
        (put-qword w 2 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 1 1 252 0 :last 1)
        (put-qword w 3 w0 w1))
      (setf (r7p-nwords p) 8))
    (chk "so-translate-ok" (r700grv-translate p) 1)
    (chk "so-mask" (r7p-so-mask p) 1)
    (chk "so-dwords0" (aref (r7p-so-dwords p) 0) 3)
    (chk "so-slot0-idx" (aref (r7p-so-slot-idx p) 0) 0)
    (chk "so-slot0-comp" (aref (r7p-so-slot-comp p) 0) 0)
    (chk "so-slot2-idx" (aref (r7p-so-slot-idx p) 2) 0)
    (chk "so-slot2-comp" (aref (r7p-so-slot-comp p) 2) 2)
    ;; Dummy EXPORT_POS must be added when VS has stream-out and no explicit POS0 export,
    ;; and MEM_STREAM0 must NOT emit synthetic rasterizer varying outputs (VUID-06672).
    (let ((has-pos 0) (n-var 0)
          (used (core:sif-out-used *r700grv-iface*)))
      (dotimes (i 32)
        (when (/= (logand used (ash 1 i)) 0)
          (when (= (aref (core:sif-out-kind *r700grv-iface*) i) (gfx-code shade-slot position))
            (setq has-pos 1))
          (when (= (aref (core:sif-out-kind *r700grv-iface*) i) (gfx-code shade-slot varying))
            (setq n-var (+ n-var 1)))))
      (chk "so-dummy-pos" has-pos 1)
      (chk "so-no-synth-varying" n-var 0))
    ;; Arm Set 2 routing for bindings 8..12 and compile direct MEM_STREAM0 SSBO stores to SPIR-V
    (let ((g (make-gfx)))
      (setf (gfx-ref g stream-out enable) 1
            (gfx-ref g stream-out-buffer 0 stride) 12
            (gfx-ref g stream-out-buffer 0 comp-count) 3)
      (core::grv-so-load-from-gfx g *r700grv-iface*)
      (setq core::*grv-so-applied* 1)
      (let ((nw (compile-to-spv (gfx-code shade-stage vertex))))
        (core::grv-so-clear)
        (chk-true "so-spv-ok" (> nw 30))
        (chk "so-spv-why" isel::*grvspv-why* 0)
        ;; Verify SPIR-V has Set 2 + Binding 8 + Binding 12 and zero Location >= 32 (VUID-06672)
        (let ((i 5) (bad-loc 0) (has-set2 0) (has-b8 0) (has-b12 0))
          (loop while (< i nw) do
            (let* ((hdr (aref isel:*gs-words* i))
                   (op (logand hdr #xFFFF))
                   (wc (ash hdr -16)))
              (when (= wc 0) (return))
              (when (and (= op 71) (>= wc 4)) ; OpDecorate
                (let ((dec (aref isel:*gs-words* (+ i 2)))
                      (val (aref isel:*gs-words* (+ i 3))))
                  (when (and (= dec 30) (>= val 32)) (setq bad-loc (+ bad-loc 1))) ; Location
                  (when (and (= dec 34) (= val 2)) (setq has-set2 1))              ; DescriptorSet 2
                  (when (and (= dec 33) (= val 8)) (setq has-b8 1))                ; Binding 8
                  (when (and (= dec 33) (= val 12)) (setq has-b12 1))))            ; Binding 12
              (setq i (+ i wc))))
          (chk "so-spv-no-bad-loc" bad-loc 0)
          (chk "so-spv-set2" has-set2 1)
          (chk "so-spv-bind8" has-b8 1)
          (chk "so-spv-bind12" has-b12 1))))
    ;; Refusal check: rw_rel=1 on CF_INST_MEM_STREAM0 must refuse explicitly
    (setf (aref (r7p-words p) 2) (r700-word cf_alloc_export_word0 :array_base 0 :type 0 :rw_gpr 1 :rw_rel 1 :elem_size 2))
    (chk "so-rel-refuse" (r700grv-translate p) 0)
    (chk-true "so-rel-why" (> (r7p-why p) 0))

    ;; 13. r700grv-scan-ureg-p and r700grv-scan-resources detect vbuf/ubo/tex/ureg/nonvtx/pad without full lifting
    (chk "scan-ureg-off" (r700grv-scan-ureg-p p) 0)
    (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 1 0 256 0 :last 1)
      (put-qword (r7p-words p) 3 w0 w1))
    (chk "scan-ureg-on" (r700grv-scan-ureg-p p) 1)
    ;; Build a VS with CALL_FS (pure vertex fetch on VB0 off=12, instanced fetch on VB1 off=4) + KCache UBO2
    (r700grv-reset-prog p 0)
    (setf (r7p-nsem p) 2 (aref (r7p-sem-map p) 0) 0 (aref (r7p-sem-map p) 1) 1)
    (let ((fs (r7p-fs-words p)) (w (r7p-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_vtx :count 1)
        (put-qword fs 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_return :end-of-program 1)
        (put-qword fs 1 w0 w1))
      ;; VB0: pure vertex fetch (ftype=0, sgpr=0, ssel=0, off=12) -> vtx-only, pad >= 28
      (setf (aref fs 4) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id #xA0 :src_gpr 0 :src_sel_x 0)
            (aref fs 5) (r700-word vtx_word1_sem :semantic_id 0 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                   :data_format 35 :num_format_all 2 :format_comp_all 0)
            (aref fs 6) (r700-word vtx_word2 :offset 12 :endian_swap 2)
            (aref fs 7) 0
            ;; VB1: instanced fetch (ftype=1, sgpr=0, ssel=3, off=4) -> marked in *r7g-vbuf-nonvtx*
            (aref fs 8) (r700-word vtx_word0 :vtx_inst 1 :fetch_type 1 :buffer_id #xA1 :src_gpr 0 :src_sel_x 3)
            (aref fs 9) (r700-word vtx_word1_sem :semantic_id 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                   :data_format 35 :num_format_all 2 :format_comp_all 0)
            (aref fs 10) (r700-word vtx_word2 :offset 4 :endian_swap 2)
            (aref fs 11) 0
            (r7p-fs-nwords p) 12)
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_call_fs)
        (put-qword w 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 4 0 :kcache-bank0 2 :kcache-mode0 1 :kcache-addr0 0)
        (put-qword w 1 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 2 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mov 1 0 128 0 :last 1)
        (put-qword w 4 w0 w1))
      (setf (r7p-nwords p) 10))
    (r700grv-scan-resources p)
    (chk "scan-res-vbuf" (r7p-vbuf-mask p) 3)
    (chk "scan-res-ubo" (r7p-ubo-mask p) 4)
    (chk "scan-res-ureg0" (r7p-uses-ureg p) 0)
    (chk "scan-res-nonvtx" r700grv:*r7g-vbuf-nonvtx* 2)
    (chk "scan-res-pad" r700grv:*r7g-vbuf-pad* 28)
    ;; TEX_INST_VTX_FETCH inside a CF_INST_TEX clause must always mark buffer as non-vtx (fs-p = 0)
    (r700grv-reset-prog p 0)
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_tex :count 0)
        (put-qword w 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 1 w0 w1))
      (setf (aref w 4) (r700-word vtx_word0 :vtx_inst 0 :fetch_type 0 :buffer_id #xA3 :src_gpr 0 :src_sel_x 0)
            (aref w 5) (r700-word vtx_word1_gpr :dst_gpr 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                  :data_format 35 :num_format_all 2 :format_comp_all 0)
            (aref w 6) (r700-word vtx_word2 :offset 0 :endian_swap 2)
            (aref w 7) 0
            (r7p-nwords p) 8))
    (r700grv-scan-resources p)
    (chk "scan-tex-vtx-vbuf" (r7p-vbuf-mask p) 8)
    (chk "scan-tex-vtx-nonvtx" r700grv:*r7g-vbuf-nonvtx* 8)

    ;; 14. Compacted EXPORT_PIXEL PIX0..7 remapping through CB_SHADER_MASK (sparse MRT slots)
    (r700grv-reset-prog p 1)
    (setf (r7p-cb-mask p) #x00F0F0FF ; enabled MRTs: 0, 1, 3, 5 (gaps at 2 and 4)
          (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0)
    (let ((w (r7p-words p)))
      ;; q0: EXPORT_DONE PIX0 burst_count=3 (4 compacted exports R0..R3 -> MRT 0, 1, 3, 5)
      (multiple-value-bind (w0 w1)
          (r700-enc-export 0 0 0 :burst-count 3 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 0 w0 w1))
      (setf (r7p-nwords p) 2))
    (chk "cbm-sparse-xl" (r700grv-translate p) 1)
    (let ((f r700grv:*r700grv-iface*))
      (chk "cbm-sparse-nout" r700grv::*r7g-out-count* 4)
      (chk "cbm-sparse-used" (core:sif-out-used f) #xF)
      (chk "cbm-sparse-rt0" (aref (core:sif-out-index f) 0) 0)
      (chk "cbm-sparse-rt1" (aref (core:sif-out-index f) 1) 1)
      (chk "cbm-sparse-rt3" (aref (core:sif-out-index f) 2) 3)
      (chk "cbm-sparse-rt5" (aref (core:sif-out-index f) 3) 5))
    ;; Single high MRT (slot 5 only): PIX0 -> MRT 5
    (r700grv-reset-prog p 1)
    (setf (r7p-cb-mask p) #x00F00000
          (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0)
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1)
          (r700-enc-export 0 0 0 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 0 w0 w1))
      (setf (r7p-nwords p) 2))
    (chk "cbm-single5-xl" (r700grv-translate p) 1)
    (chk "cbm-single5-rt" (aref (core:sif-out-index r700grv:*r700grv-iface*) 0) 5)

    ;; 15. SAMPLE_C_L (25) non-array 2D reads Dref from Z and explicit LOD from W [R700ISA]
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 1
          (aref (r7p-ps-cntl p) 0) 0
          (aref (r7p-tex-dim p) 0) 1) ; 2D non-array
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1) (r700-enc-cf 2 'cf_inst_tex :count 0)
        (put-qword w 0 w0 w1))
      (multiple-value-bind (w0 w1)
          (r700-enc-export 0 0 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 1 w0 w1))
      ;; q2..3: TEX_INST_SAMPLE_C_L(25) unit 0: src=(R0.x, R0.y, R0.z=Dref, R0.w=LOD) -> R1
      (setf (aref w 4) (r700-word tex_word0 :tex_inst 25 :resource_id 0 :src_gpr 0)
            (aref w 5) (r700-word tex_word1 :dst_gpr 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                  :coord_type_x 1 :coord_type_y 1 :coord_type_z 1 :coord_type_w 1)
            (aref w 6) (r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 2 :src_sel_w 3)
            (aref w 7) 0
            (r7p-nwords p) 8))
    (chk "sample-cl-xl" (r700grv-translate p) 1)
    ;; Sample node operand 2 (Dref) and operand 4 (LOD) must be distinct (R0.z /= R0.w)
    (let* ((r1x (aref r700grv::*r7g-gpr* 4))
           (snode (core:grv-arg-of r1x 0))
           (dref-id (core:grv-arg-of snode 2))
           (lod-id (core:grv-arg-of snode 4)))
      (chk "sample-cl-dref-is-z" dref-id (aref r700grv::*r7g-gpr* 2))
      (chk "sample-cl-lod-is-w" lod-id (aref r700grv::*r7g-gpr* 3))
      (chk-true "sample-cl-distinct" (/= dref-id lod-id)))
    (let ((nw (compile-to-spv (gfx-code shade-stage fragment))))
      (chk-true "sample-cl-spv-ok" (> nw 20))
      (chk "sample-cl-spv-why" isel::*grvspv-why* 0))

    ;; 16. FRONT_FACE_ENA with FRONT_FACE_ALL_BITS=0 (float) vs FRONT_FACE_ALL_BITS=1 (integer 1/0)
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 0
          (r7p-ps-in1 p) #x00000100) ; FRONT_FACE_ENA=1, CHAN=0, ALL_BITS=0, ADDR=0
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1)
          (r700-enc-export 0 0 0 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 0 w0 w1))
      (setf (r7p-nwords p) 2))
    (chk "ff-float-xl" (r700grv-translate p) 1)
    (chk "ff-float-kind" (aref core:*grv-kind* (aref r700grv::*r7g-gpr* 0)) (core:grv-kind "input"))
    (r700grv-reset-prog p 1)
    (setf (r7p-nps-in p) 0
          (r7p-ps-in1 p) #x00000900) ; FRONT_FACE_ENA=1, CHAN=0, ALL_BITS=1, ADDR=0
    (let ((w (r7p-words p)))
      (multiple-value-bind (w0 w1)
          (r700-enc-export 0 0 0 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 0 w0 w1))
      (setf (r7p-nwords p) 2))
    (chk "ff-int-xl" (r700grv-translate p) 1)
    (chk "ff-int-kind" (aref core:*grv-kind* (aref r700grv::*r7g-gpr* 0)) (core:grv-kind "select"))

    ;; 17. Geometry shader (stage 2): input-v triangle vertices -> POS0 + PARAM0 -> EMIT_VERTEX + EMIT_CUT_VERTEX -> SPIR-V
    (r700grv-reset-prog p +r7g-stage-gs+)
    (setf (r7p-gs-in-prim p) (gfx-code topology triangle-list)
          (r7p-gs-out-prim p) (gfx-code topology triangle-strip)
          (r7p-gs-max-verts p) 3
          (r7p-gs-invocations p) 1
          (r7p-gs-in-verts p) 3
          (r7p-gs-in-params p) 1
          (r7p-nvs-out p) 1
          (aref (r7p-vs-out-id p) 0) 0)
    (let ((w (r7p-words p)))
      ;; Emit vertex 0 (R1=pos0, R4=param0), then EMIT_VERTEX, then vertex 1 (R2=pos1, R5=param1), then EMIT_CUT_VERTEX
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 1 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 0 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 0 2 4 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 1 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_emit_vertex :end-of-program 0)
        (put-qword w 2 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 2 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 3 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-export 0 2 5 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 4 w0 w1))
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_emit_cut_vertex :end-of-program 1)
        (put-qword w 5 w0 w1))
      (setf (r7p-nwords p) 12))
    (chk "gs-translate" (r700grv-translate p) 1)
    (chk "gs-iface-stage" (core:sif-stage *r700grv-iface*) (gfx-code shade-stage geometry))
    (chk "gs-iface-maxv" (core:sif-gs-max-verts *r700grv-iface*) 3)
    (let ((nw (compile-to-spv (gfx-code shade-stage geometry))))
      (chk-true "gs-spv-ok" (> nw 20))
      (chk "gs-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "gs-spv-why" isel::*grvspv-why* 0))

    ;; 18. Hull / Tessellation Control shader (stage 3): input-v -> POS0 + tess-level-outer/inner + WAIT_ACK barrier -> SPIR-V
    (r700grv-reset-prog p +r7g-stage-hs+)
    (setf (r7p-tess-domain p) (gfx-code tess-domain tri)
          (r7p-tess-spacing p) (gfx-code tess-spacing equal)
          (r7p-tess-winding p) (gfx-code tess-winding ccw)
          (r7p-tess-patch-verts p) 3
          (r7p-tess-patch-attrs p) 1)
    (let ((w (r7p-words p)))
      ;; q0: EXPORT POS0 (R1) -> control-point position
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 1 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 0 w0 w1))
      ;; q1: WAIT_ACK -> tess-barrier
      (multiple-value-bind (w0 w1) (r700-enc-cf 0 'cf_inst_wait_ack :end-of-program 0)
        (put-qword w 1 w0 w1))
      ;; q2: EXPORT tess-level-outer (etype=1, idx=62, R1)
      (multiple-value-bind (w0 w1) (r700-enc-export 62 1 1 :cf-inst 'cf_inst_export :end-of-program 0)
        (put-qword w 2 w0 w1))
      ;; q3: EXPORT_DONE tess-level-inner (etype=1, idx=63, R1)
      (multiple-value-bind (w0 w1) (r700-enc-export 63 1 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 3 w0 w1))
      (setf (r7p-nwords p) 8))
    (chk "hs-translate" (r700grv-translate p) 1)
    (chk "hs-iface-stage" (core:sif-stage *r700grv-iface*) (gfx-code shade-stage tess-control))
    (chk "hs-iface-verts" (core:sif-tess-patch-verts *r700grv-iface*) 3)
    (let ((nw (compile-to-spv (gfx-code shade-stage tess-control))))
      (chk-true "hs-spv-ok" (> nw 20))
      (chk "hs-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "hs-spv-why" isel::*grvspv-why* 0))

    ;; 19. Domain / Tessellation Evaluation shader (stage 4): tess-coord R0 + cp R3 + patch-varying R6 -> ALU -> POS0 -> SPIR-V
    (r700grv-reset-prog p +r7g-stage-ds+)
    (setf (r7p-tess-domain p) (gfx-code tess-domain tri)
          (r7p-tess-spacing p) (gfx-code tess-spacing equal)
          (r7p-tess-winding p) (gfx-code tess-winding ccw)
          (r7p-tess-patch-verts p) 3
          (r7p-tess-patch-attrs p) 1)
    (let ((w (r7p-words p)))
      ;; q0: ALU at q2, cnt=0: R7.x = MUL(R3.x, R0.x)
      (multiple-value-bind (w0 w1) (r700-enc-cf-alu 2 0)
        (put-qword w 0 w0 w1))
      ;; q1: EXPORT_DONE POS0 from R7
      (multiple-value-bind (w0 w1) (r700-enc-export 60 1 7 :cf-inst 'cf_inst_export_done :end-of-program 1)
        (put-qword w 1 w0 w1))
      ;; q2: MUL R7.x = R3.x * R0.x
      (multiple-value-bind (w0 w1) (r700-enc-alu-op2 'op2_inst_mul 7 0 3 0 :src1-sel 0 :src1-chan 0 :last 1)
        (put-qword w 2 w0 w1))
      (setf (r7p-nwords p) 6))
    (chk "ds-translate" (r700grv-translate p) 1)
    (chk "ds-iface-stage" (core:sif-stage *r700grv-iface*) (gfx-code shade-stage tess-eval))
    (chk "ds-iface-domain" (core:sif-tess-domain *r700grv-iface*) (gfx-code tess-domain tri))
    (let ((nw (compile-to-spv (gfx-code shade-stage tess-eval))))
      (chk-true "ds-spv-ok" (> nw 20))
      (chk "ds-spv-magic" (aref isel:*gs-words* 0) #x07230203)
      (chk "ds-spv-why" isel::*grvspv-why* 0)))

  (format t "wiiu_r700grv: ~D failures~%" *fail*))

(run-r700grv-tests)
