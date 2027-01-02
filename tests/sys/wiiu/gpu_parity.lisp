;;;; gpu_parity.lisp - Wii U r700grv -> core:grv -> DXIL lowering & core:gfx DX12/VK parity tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that Wii U Latte R700 VS/PS shaders lower cleanly through r700grv -> core:grv ->
;;;; grvdxil (DXBC/DXIL) and that host-neutral core:gfx clear/target/texture/scanout derivation
;;;; and gpugen.lisp shader caching work on Direct3D 12 (Metal runtime is UNVERIFIED on Windows).

(in-package :sys.wiiu)

(let ((ok 0) (bad 0))
  (labels ((chk (name got want)
             (if (eql got want)
                 (incf ok)
                 (progn
                   (incf bad)
                   (format t "FAIL ~A: got=~A want=~A~%" name got want))))
           (chk-true (name cond)
             (if cond
                 (incf ok)
                 (progn
                   (incf bad)
                   (format t "FAIL ~A: expected true~%" name))))
           (chkf (name got want)
             (if (< (abs (- got want)) 0.001)
                 (incf ok)
                 (progn
                   (incf bad)
                   (format t "FAIL ~A: got=~A want=~A~%" name got want))))
           (put-qword (arr q w0 w1)
             (setf (aref arr (* q 2)) w0
                   (aref arr (+ (* q 2) 1)) w1)))
    (wiiu-reset)

    ;; 1. R700 VS (CALL_FS + KCache UBO DOT4/MULADD + POS0/PARAM0) -> core:grv -> DXIL
    (let ((p (r700grv:make-r700-prog)))
      (r700grv:r700grv-reset-prog p 0)
      (setf (r700grv:r7p-nsem p) 2
            (aref (r700grv:r7p-sem-map p) 0) 0
            (aref (r700grv:r7p-sem-map p) 1) 1
            (r700grv:r7p-nvs-out p) 1
            (aref (r700grv:r7p-vs-out-id p) 0) #x00000000)
      (let ((fs (r700grv:r7p-fs-words p)))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 2 'cf_inst_vtx :count 1)
          (put-qword fs 0 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 0 'cf_inst_return :end-of-program 1)
          (put-qword fs 1 w0 w1))
        (setf (aref fs 4) (isa.r700:r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id 0 :src_gpr 0 :src_sel_x 0)
              (aref fs 5) (isa.r700:r700-word vtx_word1_sem :semantic_id 0 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 5
                                              :data_format 48 :num_format_all 2 :format_comp_all 0)
              (aref fs 6) (isa.r700:r700-word vtx_word2 :offset 0 :endian_swap 2)
              (aref fs 7) 0)
        (setf (aref fs 8) (isa.r700:r700-word vtx_word0 :vtx_inst 1 :fetch_type 0 :buffer_id 1 :src_gpr 0 :src_sel_x 0)
              (aref fs 9) (isa.r700:r700-word vtx_word1_sem :semantic_id 1 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 4 :dst_sel_w 5
                                              :data_format 30 :num_format_all 2 :format_comp_all 0)
              (aref fs 10) (isa.r700:r700-word vtx_word2 :offset 4 :endian_swap 2)
              (aref fs 11) 0)
        (setf (r700grv:r7p-fs-nwords p) 12))
      (let ((w (r700grv:r7p-words p)))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 0 'cf_inst_call_fs)
          (put-qword w 0 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf-alu 4 4 :kcache-bank0 0 :kcache-mode0 1 :kcache-addr0 0)
          (put-qword w 1 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 60 1 3 :cf-inst 'cf_inst_export :end-of-program 0)
          (put-qword w 2 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 0 2 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
          (put-qword w 3 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op2 'op2_inst_dot4 3 0 1 0 :src1-sel 128 :src1-chan 0 :last 0)
          (put-qword w 4 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op2 'op2_inst_dot4 3 1 1 1 :src1-sel 128 :src1-chan 1 :write-mask 0 :last 0)
          (put-qword w 5 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op2 'op2_inst_dot4 3 2 1 2 :src1-sel 128 :src1-chan 2 :write-mask 0 :last 0)
          (put-qword w 6 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op2 'op2_inst_dot4 3 3 1 3 :src1-sel 128 :src1-chan 3 :write-mask 0 :last 1)
          (put-qword w 7 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op3 'op3_inst_muladd 3 1 1 1 249 0 129 1 :last 1)
          (put-qword w 8 w0 w1))
        (setf (r700grv:r7p-nwords p) 18))
      (chk "dx12-ssbo-binding" (wiiu-gen-dx12-ssbo-binding) 1)
      (setq r700grv:*r7g-ssbo-binding* (wiiu-gen-dx12-ssbo-binding))
      (chk "dx12-vs-translate" (r700grv:r700grv-translate p) 1)
      (chk "dx12-vs-vbuf-mask" (r700grv:r7p-vbuf-mask p) 3)
      (chk "dx12-vs-ubo-mask" (r700grv:r7p-ubo-mask p) 1)
      (let* ((nb (isel:grvdxil-compile-iface isa.dxil:+dxil-stage-vs+ r700grv:*r700grv-iface*
                                             0 0 0 0 65536 0 0 (wiiu-gen-dx12-depth-neg-one 0)))
             (out (isa.dxil:dxm-out isel:*gd-m*)))
        (chk "dx12-vs-depth-neg-one" (wiiu-gen-dx12-depth-neg-one 0) 1)
        (chk "dx12-ps-depth-neg-one" (wiiu-gen-dx12-depth-neg-one 1) 0)
        (chk "dx12-vs-uav-u0-unused" (aref isel::*gd-uav-used* 0) 0)
        (chk "dx12-vs-uav-u1-used" (aref isel::*gd-uav-used* 1) 1)
        (chk-true "dx12-vs-bytes" (> nb 64))
        (chk "dx12-vs-why" isel:*grvdxil-why* 0)
        (chk "dx12-vs-magic-0" (aref out 0) (char-code #\D))
        (chk "dx12-vs-magic-1" (aref out 1) (char-code #\X))
        (chk "dx12-vs-magic-2" (aref out 2) (char-code #\B))
        (chk "dx12-vs-magic-3" (aref out 3) (char-code #\C)))

      ;; 2. R700 PS (varying + 2D TEX_INST_SAMPLE + PRED_SETGT/ELSE/POP + PIX0) -> core:grv -> DXIL
      (r700grv:r700grv-reset-prog p 1)
      (setf (r700grv:r7p-nps-in p) 1
            (aref (r700grv:r7p-ps-cntl p) 0) 0
            (r700grv:r7p-ps-in0 p) (logior 1 (ash 1 8) (ash 1 10))
            (aref (r700grv:r7p-tex-dim p) 0) 1)
      (let ((w (r700grv:r7p-words p)))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 6 'cf_inst_tex :count 0)
          (put-qword w 0 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf-alu 8 0 :cf-inst 'cf_inst_alu_push_before)
          (put-qword w 1 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf-alu 9 0 :cf-inst 'cf_inst_alu)
          (put-qword w 2 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 0 'cf_inst_else)
          (put-qword w 3 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf-alu 10 0 :cf-inst 'cf_inst_alu_pop_after)
          (put-qword w 4 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
          (put-qword w 5 w0 w1))
        (setf (aref w 12) (isa.r700:r700-word tex_word0 :tex_inst 16 :resource_id 0 :src_gpr 0)
              (aref w 13) (isa.r700:r700-word tex_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3
                                              :coord_type_x 1 :coord_type_y 1)
              (aref w 14) (isa.r700:r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 4 :src_sel_w 5)
              (aref w 15) 0)
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op2 'op2_inst_pred_setgt 0 0 0 0 :src1-sel 252 :update-exec 1 :write-mask 0 :last 1)
          (put-qword w 8 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op2 'op2_inst_add 2 0 2 0 :src1-sel 256 :src1-chan 0 :last 1)
          (put-qword w 9 w0 w1))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-alu-op2 'op2_inst_mul_ieee 2 0 2 0 :src1-sel 252 :last 1)
          (put-qword w 10 w0 w1))
        (setf (r700grv:r7p-nwords p) 22))
      (chk "dx12-ps-translate" (r700grv:r700grv-translate p) 1)
      (chk "dx12-ps-tex-mask" (r700grv:r7p-tex-mask p) 1)
      (let* ((nb (isel:grvdxil-compile-iface isa.dxil:+dxil-stage-ps+ r700grv:*r700grv-iface* 0 0 0 0 65536))
             (out (isa.dxil:dxm-out isel:*gd-m*)))
        (chk-true "dx12-ps-bytes" (> nb 64))
        (chk "dx12-ps-why" isel:*grvdxil-why* 0)
        (chk "dx12-ps-magic-0" (aref out 0) (char-code #\D))
        (chk "dx12-ps-magic-1" (aref out 1) (char-code #\X))
        (chk "dx12-ps-magic-2" (aref out 2) (char-code #\B))
        (chk "dx12-ps-magic-3" (aref out 3) (char-code #\C))))

    ;; 3. Host-neutral core:gfx clear/target/scanbuf derivation & gpugen shader cache parity
    (let ((g *wiiu-gfx*)
          (cb #x10303000)
          (db #x10303200)
          (cb-img #x10500000)
          (db-img #x10600000))
      (dotimes (i 40)
        (wiiu-write32 (+ cb (* i 4)) 0)
        (wiiu-write32 (+ db (* i 4)) 0))
      ;; 1280x720 RGBA8 colour buffer (format #x1A, linear tileMode 1)
      (wiiu-write32 (+ cb #x00) 1)
      (wiiu-write32 (+ cb #x04) 1280)
      (wiiu-write32 (+ cb #x08) 720)
      (wiiu-write32 (+ cb #x0C) 1)
      (wiiu-write32 (+ cb #x10) 1)
      (wiiu-write32 (+ cb #x14) #x1A)
      (wiiu-write32 (+ cb #x24) cb-img)
      (wiiu-write32 (+ cb #x30) 1)
      (wiiu-write32 (+ cb #x3C) 1280)
      (cafe-gx2-latch-clr-surf cb 0 0)
      (chk "clr-color-ok" (wiiu-derive-clear-color g cb #x3F800000 #x3F000000 #x3E800000 #x3F800000) 1)
      (chk "clr-color-aspects" (gfx-ref g clear aspects) 1)
      (chk "clr-color-w" (gfx-ref g clear width) 1280)
      (chk "clr-color-h" (gfx-ref g clear height) 720)
      (chk "clr-color-mask" (gfx-ref g clear write-mask) #xF)
      (chkf "clr-color-r" (gfx-ref g clear r) 1.0)
      (chkf "clr-color-g" (gfx-ref g clear g) 0.5)
      (chkf "clr-color-b" (gfx-ref g clear b) 0.25)

      ;; 1280x720 D24S8 depth buffer (format #x11, linear tileMode 1)
      (wiiu-write32 (+ db #x00) 1)
      (wiiu-write32 (+ db #x04) 1280)
      (wiiu-write32 (+ db #x08) 720)
      (wiiu-write32 (+ db #x0C) 1)
      (wiiu-write32 (+ db #x10) 1)
      (wiiu-write32 (+ db #x14) #x11)
      (wiiu-write32 (+ db #x24) db-img)
      (wiiu-write32 (+ db #x30) 1)
      (wiiu-write32 (+ db #x3C) 1280)
      (cafe-gx2-latch-clr-surf db 0 0)
      (chk "clr-depth-ok" (wiiu-derive-clear-depth g db #x3F800000 #x5A 3) 1)
      (chk "clr-depth-aspects" (gfx-ref g clear aspects) 6)
      (chkf "clr-depth-val" (gfx-ref g clear depth) 1.0)
      (chk "clr-depth-stencil" (gfx-ref g clear stencil) #x5A)
      (chk "clr-depth-smask" (gfx-ref g clear stencil-mask) #xFF)

      ;; TV scan-out buffer tracking
      (chk "scanbuf-tv" (cafe-hw-gx2-copy-scanbuf cb 1) 1)
      (chk "scanbuf-addr" *wiiu-gpu-tv-addr* (ram-backing-addr cb-img))
      (chk "scanbuf-w" *wiiu-gpu-tv-w* 1280)
      (chk "scanbuf-h" *wiiu-gpu-tv-h* 720)
      (chk "scanbuf-active" *wiiu-gpu-active* 1)

      ;; gpugen shader cache store/find/reset
      (wiiu-gen-prog-store #x1122334455667788 0 #xABCD0001)
      (wiiu-gen-prog-store #x1122334455667788 1 #xABCD0002)
      (multiple-value-bind (f0 h0) (wiiu-gen-prog-find #x1122334455667788 0)
        (chk "gen-cache-vs-hit" f0 1)
        (chk "gen-cache-vs-hdl" h0 #xABCD0001))
      (multiple-value-bind (f1 h1) (wiiu-gen-prog-find #x1122334455667788 1)
        (chk "gen-cache-ps-hit" f1 1)
        (chk "gen-cache-ps-hdl" h1 #xABCD0002))
      (wiiu-gpu-reset)
      (multiple-value-bind (f2 h2) (wiiu-gen-prog-find #x1122334455667788 0)
        (chk "gen-cache-reset-hit" f2 0)
        (chk "gen-cache-reset-hdl" h2 0)))

    ;; 4. Metal cbank-words sizing, non-null IB / non-indexed guard, and r700grv data-buffer staging
    (chk-true "mtl-cbank-words-ge-2048" (>= (wiiu-gen-mtl-cbank-words) 2048))
    (chk "mtl-cbank-words-table" (wiiu-gen-mtl-cbank-words) r700grv:+r7g-table-dwords+)
    (chk "mtl-guard-null-ib" (wiiu-gen-mtl-draw-indexed-p t 0 0 0) 0)
    (chk "mtl-guard-zero-len" (wiiu-gen-mtl-draw-indexed-p t 0 #x10000 0) 0)
    (chk "mtl-guard-non-indexed" (wiiu-gen-mtl-draw-indexed-p nil 0 #x10000 12) 0)
    (chk "mtl-guard-rect" (wiiu-gen-mtl-draw-indexed-p t 1 #x10000 12) 0)
    (chk "mtl-guard-valid-ib" (wiiu-gen-mtl-draw-indexed-p t 0 #x10000 12) 1)
    (chk "mtl-idx-bytes-0" (wiiu-gen-mtl-index-bytes 0) 0)
    (chk "mtl-idx-bytes-3" (wiiu-gen-mtl-index-bytes 3) 12)
    (chk "mtl-idx-bytes-wrap-40000000" (wiiu-gen-mtl-index-bytes #x40000000) 0)
    (chk "mtl-idx-bytes-wrap-3fffff00" (wiiu-gen-mtl-index-bytes #x3FFFFF00) 0)
    (chk "mtl-idx-bytes-wrap-ffffffff" (wiiu-gen-mtl-index-bytes #xFFFFFFFF) 0)

    (let ((vb-va #x10310000)
          (vubo-va #x10311000)
          (pubo-va #x10312000)
          (idx-va #x10313000))
      (wiiu-write32 vb-va #x11223344)
      (wiiu-write32 vubo-va #x55667788)
      (wiiu-write32 pubo-va #x99AABBCC)
      ;; BE u16 indices: 0, 2, 1
      (wiiu-write32 idx-va #x00000002)
      (wiiu-write32 (+ idx-va 4) #x00010000)
      (setf (aref *gx2-vbuf-addr* 0) vb-va
            (aref *gx2-vbuf-size* 0) 64
            (aref *gx2-vbuf-stride* 0) 16
            (aref *gx2-vs-ubo* 0) vubo-va
            (aref *gx2-vs-ubo-size* 0) 64
            (aref *gx2-ps-ubo* 0) pubo-va
            (aref *gx2-ps-ubo-size* 0) 32
            (aref *gx2-vs-ureg* 0) #x3F800000)
      (setq *wiiu-gpu-vs-vbuf* 1
            *wiiu-gpu-vs-ubo* 1
            *wiiu-gpu-ps-ubo* 1
            *wiiu-gpu-vs-ureg* 1
            *wiiu-gpu-draw-base* 0
            *wiiu-gpu-draw-inst* 3
            *wiiu-gpu-idx-type* 4
            *wiiu-gpu-idx-va* idx-va)
      (let ((tot (wiiu-gen-plan-data 3 nil 0 +r7-gen-data-cap+)))
        (chk-true "r700-plan-total" (>= tot (+ (* 4 r700grv:+r7g-data-buffers+) 160)))
        (chk "r700-plan-vb0-off" (aref (r7s-table *wiiu-vs-st*) 0) (* 4 r700grv:+r7g-data-buffers+))
        (chk-true "r700-plan-vubo0-off" (>= (aref (r7s-table *wiiu-vs-st*) 32) (* 4 r700grv:+r7g-data-buffers+)))
        (chk-true "r700-plan-pubo0-off" (>= (aref (r7s-table *wiiu-ps-st*) 32) (* 4 r700grv:+r7g-data-buffers+)))
        (chk "r700-plan-ureg0" (aref (r7s-table *wiiu-vs-st*) 64) #x3F800000)
        (chk "r700-plan-base-vtx" (aref (r7s-table *wiiu-vs-st*) 1088) 0)
        (chk "r700-plan-base-inst" (aref (r7s-table *wiiu-vs-st*) 1089) 3)
        (setf (present::pr-dyn-rt-valid present:*present*) 1)
        (chk "r700-stage-dx12-ok" (wiiu-dx12-stage-r700-data present:*present* 3 nil 0) 1)
        (chk "r700-stage-dx12-rt-invalidated" (present::pr-dyn-rt-valid present:*present*) 0)
        (chk "r700-stage-dx12-bytes" *wiiu-gen-data-bytes* tot))
      ;; DX12 indexed draw LE u32 staging via present-guest-get
      (chk "r700-idx-get-ok" (present::present-guest-get +r7-gen-dx12-idx-va+ 12) 1)
      (chk "r700-idx-get-0" (aref present::*present-guest-scratch* 0) 0)
      (chk "r700-idx-get-1" (aref present::*present-guest-scratch* 4) 2)
      (chk "r700-idx-get-2" (aref present::*present-guest-scratch* 8) 1))

    (format t "wiiu_gpu_dx12: ~D passed, ~D failed~%" ok bad)
    (unless (= bad 0) (error "wiiu_gpu_dx12 failed"))))
