;;;; qmd5.lisp - the 384-byte QMD 05_00 of Blackwell compute (0xCEC0), as a description of its fields.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bit ranges: [OPENGPUDOC] classes/compute/clcec0qmd.h (NVCEC0_QMDV05_00_*). The values that the header does not
;;;; give (QMD_GROUP_ID 0x1F, the SM_CONFIG codes) are those of Mesa NAK's qmd.rs [MESAGB20X].
;;;; Against version 3: the addresses of the program and of constant buffers are shifted, the release bits are
;;;; grouped at 288 + 16i, and there are 96 words, not 64.

(in-package :hostisa.nvrm)

(defnvrm-qmd :v5 5 0 "classes/compute/clcec0qmd.h" "NVCEC0_QMDV05_00_"
  (:qmd-group-id 149 144)
  (:qmd-type 153 151)
  (:release-enable 288 288 16)
  (:release-structure-size 290 289 16)
  (:release-membar-type 291 291 16)
  (:api-visible-call-limit 456 456)
  (:sampler-index 457 457)
  (:qmd-minor-version 467 464)
  (:qmd-major-version 471 468)
  (:invalidate-instruction-cache 476 476)
  (:invalidate-shader-constant-cache 477 477)
  (:release-semaphore0-addr-lower 511 480)
  (:release-semaphore0-addr-upper 536 512)
  (:release-semaphore0-payload-lower 575 544)
  (:cwd-membar-type 625 624)
  (:program-address-lower-shifted4 1055 1024)
  (:program-address-upper-shifted4 1076 1056)
  (:cta-thread-dimension0 1103 1088)
  (:cta-thread-dimension1 1119 1104)
  (:cta-thread-dimension2 1127 1120)
  (:register-count 1136 1128)
  (:barrier-count 1141 1137)
  (:shared-memory-size-shifted7 1162 1152)
  (:constant-buffer-addr-lower-shifted6 1375 1344 64)
  (:constant-buffer-addr-upper-shifted6 1394 1376 64)
  (:constant-buffer-size-shifted4 1407 1395 64)
  (:constant-buffer-valid 1856 1856 4)
  (:constant-buffer-invalidate 1859 1859 4)
  (:min-sm-config-shared-mem-size 1168 1163)
  (:max-sm-config-shared-mem-size 1174 1169)
  (:target-sm-config-shared-mem-size 1180 1175)
  (:grid-width 1279 1248)
  (:grid-height 1295 1280)
  (:grid-depth 1327 1312))

(defmacro nvrm-qmd5-init-body (get32 set32 arg-off prog-gpu-va gx gy gz bx by bz gpr-count)
  "A QMD 05_00 at byte offset ARG-OFF: a grid of GX GY GZ groups of BX BY BZ threads (BZ below 256), GPR-COUNT
registers, no shared memory -> 384."
  (let ((off (gensym "OFF")) (pva (gensym "PVA")) (vgx (gensym "GX")) (vgy (gensym "GY")) (vgz (gensym "GZ"))
        (vbx (gensym "BX")) (vby (gensym "BY")) (vbz (gensym "BZ")) (regs (gensym "REGS")) (i (gensym "I")))
    `(let ((,off ,arg-off) (,pva ,prog-gpu-va) (,vgx ,gx) (,vgy ,gy) (,vgz ,gz)
           (,vbx ,bx) (,vby ,by) (,vbz ,bz) (,regs (nvrm-qmd3-round-gpr-count ,gpr-count)) (,i 0))
       (declare (type u32 ,off ,vgx ,vgy ,vgz ,vbx ,vby ,vbz ,regs ,i) (type u64 ,pva))
       (loop while (< ,i 96) do
         (,set32 (+ ,off (* ,i 4)) 0)
         (incf ,i))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :qmd-major-version 5)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :qmd-minor-version 0)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :qmd-type 2)                        ; GRID_CTA
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :qmd-group-id #x1F)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :api-visible-call-limit 1)          ; NO_CHECK
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :invalidate-instruction-cache 1)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :invalidate-shader-constant-cache 1)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :cwd-membar-type 1)                 ; L1_SYSMEMBAR
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :program-address-lower-shifted4 (wrap 64 (wrap 32 (ash ,pva -4))))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :program-address-upper-shifted4 (logand (ash ,pva -36) #x1FFFFF))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :grid-width (wrap 64 ,vgx))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :grid-height (wrap 64 ,vgy))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :grid-depth (wrap 64 ,vgz))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :cta-thread-dimension0 (wrap 64 ,vbx))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :cta-thread-dimension1 (wrap 64 ,vby))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :cta-thread-dimension2 (wrap 64 ,vbz))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :register-count (wrap 64 ,regs))
       ;; a carveout of K KiB is the code K/4 + 1: none, and the 100 KiB that an SM120 SM has at most
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :min-sm-config-shared-mem-size 1)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :max-sm-config-shared-mem-size 26)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :target-sm-config-shared-mem-size 1)
       384)))

(defmacro nvrm-qmd5-set-cbuf-body (get32 set32 arg-off slot cb-gpu-va cb-bytes)
  "Constant buffer SLOT (0..7) of the QMD 05_00 at ARG-OFF: CB-BYTES at CB-GPU-VA, a multiple of 64."
  (let ((off (gensym "OFF")) (s (gensym "SLOT")) (va (gensym "VA")) (sz4 (gensym "SZ4")))
    `(let ((,off ,arg-off) (,s ,slot) (,va ,cb-gpu-va) (,sz4 (logand (ash (+ ,cb-bytes 15) -4) #x1FFF)))
       (declare (type u32 ,off ,s ,sz4) (type u64 ,va))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :constant-buffer-valid 1 ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :constant-buffer-addr-lower-shifted6 (wrap 64 (wrap 32 (ash ,va -6))) ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :constant-buffer-addr-upper-shifted6 (logand (ash ,va -38) #x7FFFF) ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :constant-buffer-size-shifted4 (wrap 64 ,sz4) ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :constant-buffer-invalidate 1 ,s)
       nil)))

(defmacro nvrm-qmd5-set-shared-body (get32 set32 arg-off shared-bytes barriers)
  "SHARED-BYTES of shared memory a CTA, rounded up to 128, and BARRIERS of the QMD 05_00 at ARG-OFF."
  (let ((off (gensym "OFF")) (n (gensym "BYTES")) (b (gensym "BARRIERS")))
    `(let ((,off ,arg-off) (,n ,shared-bytes) (,b ,barriers))
       (declare (type u32 ,off ,n ,b))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :shared-memory-size-shifted7 (wrap 64 (wrap 32 (ash (+ ,n 127) -7))))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :barrier-count (wrap 64 ,b))
       nil)))

(defmacro nvrm-qmd5-set-release-body (get32 set32 arg-off sem-gpu-va payload)
  "RELEASE0 of the QMD 05_00 at ARG-OFF: the 32-bit PAYLOAD at SEM-GPU-VA after the grid, behind a SYSMEMBAR."
  (let ((off (gensym "OFF")) (va (gensym "VA")) (pay (gensym "PAY")))
    `(let ((,off ,arg-off) (,va ,sem-gpu-va) (,pay ,payload))
       (declare (type u32 ,off ,pay) (type u64 ,va))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :release-enable 1)
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :release-structure-size 1)          ; ONE_WORD
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :release-membar-type 1)             ; FE_SYSMEMBAR
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :release-semaphore0-addr-lower (wrap 64 (wrap 32 ,va)))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :release-semaphore0-addr-upper (logand (ash ,va -32) #x1FFFFFF))
       (nvrm-qmd-put ,get32 ,set32 ,off :v5 :release-semaphore0-payload-lower (wrap 64 ,pay))
       nil)))

;;; ---- the compute state and the release of a Blackwell channel ------------------------------------------

(defmacro nvrm-pb-emit-compute-init-class-body (set32 arg-off class-id)
  "The state of subchannel 1 that a launch of CLASS-ID needs, at byte offset ARG-OFF -> its bytes. Blackwell binds
its object and has the shared window at 1 << 32 and the local one at 0xFF << 24 ([OPENGPUDOC] clcec0.h)."
  (let ((off (gensym "OFF")) (cls (gensym "CLS")) (subch (gensym "SUBCH")) (inc (gensym "INC")))
    `(let ((,off ,arg-off) (,cls ,class-id))
       (declare (type u32 ,off ,cls))
       (if (/= (nvrm-qmd-major-for-class ,cls) 5)
           (nvrm-pb-emit-compute-init-body ,set32 ,off)
           (let ((,subch (nvrm-const "NVRM_COMPUTE_SUBCH"))
                 (,inc (nvrm-const "NV_PB_MODE_INCREMENT")))
             (declare (type u32 ,subch ,inc))
             (,set32 ,off (nvrm-pb-header ,inc (nvrm-const "NVRM_COMP_SET_OBJECT") ,subch 1))
             (,set32 (+ ,off 4) ,cls)
             (,set32 (+ ,off 8) (nvrm-pb-header ,inc (nvrm-const "NVRM_SET_SHADER_SHARED_MEMORY_WINDOW_A") ,subch 2))
             (,set32 (+ ,off 12) 1)
             (,set32 (+ ,off 16) 0)
             (,set32 (+ ,off 20) (nvrm-pb-header ,inc (nvrm-const "NVRM_SET_SHADER_LOCAL_MEMORY_WINDOW_A") ,subch 2))
             (,set32 (+ ,off 24) 0)
             (,set32 (+ ,off 28) #xFF000000)
             32)))))

(defmacro nvrm-pb-emit-sem-release-class-body (set32 arg-off gpu-va payload class-id)
  "The channel's release of the 32-bit PAYLOAD at GPU-VA after its work, on CLASS-ID's channel -> its bytes."
  `(if (= (nvrm-qmd-major-for-class ,class-id) 5)
       (nvrm-pb-emit-sem-execute-body ,set32 ,arg-off ,gpu-va ,payload)
       (nvrm-pb-emit-sem-release-body ,set32 ,arg-off ,gpu-va ,payload)))
