;;;; qmd2.lisp - OS-independent QMD v2.03 builders for Turing 0xC5C0 (sm75), and the dispatch of a
;;;; compute class to its QMD version (v2.01 qmd1.lisp, v2.03 here, v3.00 qmd3.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The layout is [OPENGPUDOC] classes/compute/clc5c0qmd.h (TURING_COMPUTE_A's QMD, "Queue Meta Data,
;;;; Version 02_03", commit 9fdf5c4062007929d9f4e6cbad9c9771fe61b880, file SHA-256
;;;; 542956ce8e7570d8f671cbae8e4dfdb885aaee240e4644818d47cec1cbc7f149, MIT). Against QMD v3.00 (qmd3.lisp)
;;;; the shared fields keep their bits (qmd.lisp writes them for both), but v2.03:
;;;;   - has the release structures at 736 + 96*i, with their enable bits SEMAPHORE_RELEASE_ENABLE0/1 at 138/139
;;;;     and one RELEASE_MEMBAR_TYPE at 366 for both (v3: 768 + 128*i, each with its own enable and membar);
;;;;   - has BARRIER_COUNT at 959:955 and SASS_VERSION at 1023:1016 (v3: 767:763, 1663:1656);
;;;;   - has no SHARED_ALLOCATION_ENABLE (bit 663 is the top of TARGET_SM_CONFIG_SHARED_MEM_SIZE), no
;;;;     DEPENDENCE_COUNTER and no DEPENDENT_QMD0_ACTION: this file builds no dependent QMD.
;;;; [MESATU] (nak/qmd.rs) launches Volta and Turing with the v2.02 layout of clc3c0qmd.h, which has the same
;;;; bits for every field below; it leaves SASS_VERSION 0 and prefetches nothing, as this file does.

(in-package :hostisa.nvrm)

(defnvrm-qmd :v2 2 3 "classes/compute/clc5c0qmd.h" "NVC5C0_QMDV02_03_"
  (:qmd-group-id 133 128)
  (:sm-global-caching-enable 134 134)
  (:semaphore-release-enable 138 138 1)
  (:invalidate-texture-header-cache 186 186)
  (:invalidate-texture-sampler-cache 187 187)
  (:invalidate-texture-data-cache 188 188)
  (:invalidate-shader-data-cache 189 189)
  (:invalidate-instruction-cache 190 190)
  (:invalidate-shader-constant-cache 191 191)
  (:release-membar-type 366 366)
  (:cwd-membar-type 369 368)
  (:api-visible-call-limit 378 378)
  (:sampler-index 382 382)
  (:cta-raster-width 415 384)
  (:cta-raster-height 431 416)
  (:cta-raster-depth 463 448)
  (:shared-memory-size 561 544)
  (:min-sm-config-shared-mem-size 568 562)
  (:max-sm-config-shared-mem-size 575 569)
  (:qmd-version 579 576)
  (:qmd-major-version 583 580)
  (:cta-thread-dimension0 607 592)
  (:cta-thread-dimension1 623 608)
  (:cta-thread-dimension2 639 624)
  (:constant-buffer-valid 640 640 1)
  (:register-count-v 656 648)
  (:target-sm-config-shared-mem-size 663 657)
  (:release-address-lower 767 736 96)
  (:release-address-upper 775 768 96)
  (:release-structure-size 799 799 96)
  (:release-payload 831 800 96)
  (:barrier-count 959 955)
  (:constant-buffer-addr-lower 1055 1024 64)
  (:constant-buffer-addr-upper 1072 1056 64)
  (:constant-buffer-invalidate 1074 1074 64)
  (:constant-buffer-size-shifted4 1087 1075 64)
  (:program-address-lower 1567 1536)
  (:program-address-upper 1584 1568))

(defmacro nvrm-qmd2-init-body (get32 set32 arg-off class-id prog-gpu-va gx gy gz bx by bz gpr-count)
  "Populate a 256-byte QMD v2.03 descriptor for CLASS-ID (0xC5C0 Turing) -> 256."
  (let ((off (gensym "OFF")) (pva (gensym "PVA"))
        (vgx (gensym "GX")) (vgy (gensym "GY")) (vgz (gensym "GZ"))
        (vbx (gensym "BX")) (vby (gensym "BY")) (vbz (gensym "BZ"))
        (i (gensym "I")) (regs (gensym "REGS")) (smem (gensym "SMEM")))
    `(let ((,off ,arg-off) (,pva ,prog-gpu-va)
           (,vgx ,gx) (,vgy ,gy) (,vgz ,gz)
           (,vbx ,bx) (,vby ,by) (,vbz ,bz)
           (,regs (nvrm-qmd3-round-gpr-count ,gpr-count))
           (,smem (nvrm-smem-max-kib-for-class ,class-id))
           (,i 0))
       (declare (type u32 ,off ,vgx ,vgy ,vgz ,vbx ,vby ,vbz ,regs ,smem ,i) (type u64 ,pva))
       (loop while (< ,i 64) do
         (,set32 (+ ,off (* ,i 4)) 0)
         (incf ,i))
       (nvrm-qmd-init-common-body ,get32 ,set32 ,off :v2 ,pva ,vgx ,vgy ,vgz ,vbx ,vby ,vbz ,regs ,smem)
       (nvrm-const "NVRM_QMDV02_03_BYTES"))))

(defmacro nvrm-qmd2-set-cbuf-body (get32 set32 arg-off slot cb-gpu-va cb-bytes)
  "Configure QMD v2.03 constant buffer SLOT (0..7) at byte offset ARG-OFF."
  `(nvrm-qmd-set-cbuf-layout-body ,get32 ,set32 ,arg-off :v2 ,slot ,cb-gpu-va ,cb-bytes))

(defmacro nvrm-qmd2-set-release-body (get32 set32 arg-off slot sem-gpu-va payload)
  "Configure QMD v2.03 RELEASE slot (0 or 1): an FE_SYSMEMBAR four-word semaphore release at ARG-OFF."
  (let ((off (gensym "OFF")) (s (gensym "SLOT")) (va (gensym "VA")) (pay (gensym "PAY")))
    `(let ((,off ,arg-off)
           (,s (logand ,slot 1))
           (,va ,sem-gpu-va)
           (,pay ,payload))
       (declare (type u32 ,off ,s ,pay) (type u64 ,va))
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :release-address-lower (wrap 64 (wrap 32 ,va)) ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :release-address-upper (logand (ash ,va -32) #xFF) ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :release-structure-size
                     (wrap 64 (nvrm-const "NVRM_QMDV02_03_RELEASE_STRUCT_FOUR_WORDS")) ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :release-payload (wrap 64 ,pay) ,s)
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :release-membar-type
                     (wrap 64 (nvrm-const "NVRM_QMDV02_03_RELEASE_MEMBAR_FE_SYSMEMBAR")))
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :semaphore-release-enable 1 ,s)
       nil)))

(defmacro nvrm-qmd2-set-shared-body (get32 set32 arg-off shared-bytes barrier-count)
  "Configure QMD v2.03 CTA shared-memory byte allocation and BARRIER_COUNT at ARG-OFF."
  (let ((off (gensym "OFF")) (sh (gensym "SH")) (bc (gensym "BC")))
    `(let ((,off ,arg-off) (,sh ,shared-bytes) (,bc ,barrier-count))
       (declare (type u32 ,off ,sh ,bc))
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :shared-memory-size (wrap 64 (logand ,sh #x3FFFF)))
       (nvrm-qmd-put ,get32 ,set32 ,off :v2 :barrier-count (wrap 64 (logand ,bc #x1F)))
       nil)))

;;; ---- QMD bodies by class: the version CLASS-ID's row of the SM table names -------------------------

(defmacro nvrm-qmd-init-class-body (get32 set32 arg-off class-id prog-gpu-va gx gy gz bx by bz gpr-count)
  "Populate the QMD of CLASS-ID's version (v2.01 Pascal, v2.03 Turing, v3.00 Ampere and Ada: 256 bytes; v5.00
Blackwell: 384) -> its bytes."
  `(if (= (nvrm-qmd-major-for-class ,class-id) 5)
       (nvrm-qmd5-init-body ,get32 ,set32 ,arg-off ,prog-gpu-va ,gx ,gy ,gz ,bx ,by ,bz ,gpr-count)
       (if (= (nvrm-qmd-major-for-class ,class-id) 2)
            (nvrm-qmd2-init-body ,get32 ,set32 ,arg-off ,class-id ,prog-gpu-va ,gx ,gy ,gz ,bx ,by ,bz ,gpr-count)
            (if (= (nvrm-qmd-major-for-class ,class-id) 1)
                (nvrm-qmd1-init-body ,get32 ,set32 ,arg-off ,class-id ,prog-gpu-va ,gx ,gy ,gz ,bx ,by ,bz ,gpr-count)
                (nvrm-qmd3-init-body ,get32 ,set32 ,arg-off ,class-id ,prog-gpu-va ,gx ,gy ,gz ,bx ,by ,bz ,gpr-count)))))

(defmacro nvrm-qmd-set-cbuf-class-body (get32 set32 arg-off class-id slot cb-gpu-va cb-bytes)
  "Configure constant buffer SLOT of the QMD of CLASS-ID's version at ARG-OFF."
  `(if (= (nvrm-qmd-major-for-class ,class-id) 5)
       (nvrm-qmd5-set-cbuf-body ,get32 ,set32 ,arg-off ,slot ,cb-gpu-va ,cb-bytes)
       (if (= (nvrm-qmd-major-for-class ,class-id) 2)
            (nvrm-qmd2-set-cbuf-body ,get32 ,set32 ,arg-off ,slot ,cb-gpu-va ,cb-bytes)
            (if (= (nvrm-qmd-major-for-class ,class-id) 1)
                (nvrm-qmd1-set-cbuf-body ,get32 ,set32 ,arg-off ,slot ,cb-gpu-va ,cb-bytes)
                (nvrm-qmd3-set-cbuf-body ,get32 ,set32 ,arg-off ,slot ,cb-gpu-va ,cb-bytes)))))

(defmacro nvrm-qmd-set-release-class-body (get32 set32 arg-off class-id slot sem-gpu-va payload)
  "Configure RELEASE slot SLOT of the QMD of CLASS-ID's version at ARG-OFF -> 1, or 0 and nothing written: of v5.00
only slot 0 is described (qmd5.lisp)."
  `(if (= (nvrm-qmd-major-for-class ,class-id) 5)
       (if (= ,slot 0)
           (progn (nvrm-qmd5-set-release-body ,get32 ,set32 ,arg-off ,sem-gpu-va ,payload) 1)
           0)
       (progn
         (if (= (nvrm-qmd-major-for-class ,class-id) 2)
             (nvrm-qmd2-set-release-body ,get32 ,set32 ,arg-off ,slot ,sem-gpu-va ,payload)
             (if (= (nvrm-qmd-major-for-class ,class-id) 1)
                 (nvrm-qmd1-set-release-body ,get32 ,set32 ,arg-off ,slot ,sem-gpu-va ,payload)
                 (nvrm-qmd3-set-release-body ,get32 ,set32 ,arg-off ,slot ,sem-gpu-va ,payload)))
         1)))

(defmacro nvrm-qmd-set-shared-class-body (get32 set32 arg-off class-id shared-bytes barrier-count)
  "Configure shared memory and BARRIER_COUNT of the QMD of CLASS-ID's version at ARG-OFF."
  `(if (= (nvrm-qmd-major-for-class ,class-id) 5)
       (nvrm-qmd5-set-shared-body ,get32 ,set32 ,arg-off ,shared-bytes ,barrier-count)
       (if (= (nvrm-qmd-major-for-class ,class-id) 2)
            (nvrm-qmd2-set-shared-body ,get32 ,set32 ,arg-off ,shared-bytes ,barrier-count)
            (if (= (nvrm-qmd-major-for-class ,class-id) 1)
                (nvrm-qmd1-set-shared-body ,get32 ,set32 ,arg-off ,shared-bytes ,barrier-count)
                (nvrm-qmd3-set-shared-body ,get32 ,set32 ,arg-off ,shared-bytes ,barrier-count)))))

;;; ---- Pure word-array builders by class --------------------------------------------------------------

(defun nvrm-qmd-init (words byte-off class-id prog-gpu-va gx gy gz bx by bz gpr-count)
  "Populate the 256-byte QMD of CLASS-ID's version in WORDS at BYTE-OFF -> 256."
  (declare (type (simple-array u32 (*)) words)
           (type u32 byte-off class-id gx gy gz bx by bz gpr-count)
           (type u64 prog-gpu-va))
  (macrolet ((w-get (o) `(aref words (ash ,o -2)))
             (w-set (o v) `(setf (aref words (ash ,o -2)) ,v)))
    (nvrm-qmd-init-class-body w-get w-set byte-off class-id prog-gpu-va gx gy gz bx by bz gpr-count)))

(defun nvrm-qmd-set-cbuf (words byte-off class-id slot cb-gpu-va cb-bytes)
  "Configure constant buffer SLOT of the QMD of CLASS-ID's version in WORDS at BYTE-OFF."
  (declare (type (simple-array u32 (*)) words) (type u32 byte-off class-id slot cb-bytes) (type u64 cb-gpu-va))
  (macrolet ((w-get (o) `(aref words (ash ,o -2)))
             (w-set (o v) `(setf (aref words (ash ,o -2)) ,v)))
    (nvrm-qmd-set-cbuf-class-body w-get w-set byte-off class-id slot cb-gpu-va cb-bytes)))

(defun nvrm-qmd-set-release (words byte-off class-id slot sem-gpu-va payload)
  "Configure RELEASE slot SLOT of the QMD of CLASS-ID's version in WORDS at BYTE-OFF -> 1, or 0: no such slot there."
  (declare (type (simple-array u32 (*)) words) (type u32 byte-off class-id slot payload) (type u64 sem-gpu-va))
  (macrolet ((w-get (o) `(aref words (ash ,o -2)))
             (w-set (o v) `(setf (aref words (ash ,o -2)) ,v)))
    (nvrm-qmd-set-release-class-body w-get w-set byte-off class-id slot sem-gpu-va payload)))

(defun nvrm-qmd-set-shared (words byte-off class-id shared-bytes barrier-count)
  "Configure shared memory and BARRIER_COUNT of the QMD of CLASS-ID's version in WORDS at BYTE-OFF."
  (declare (type (simple-array u32 (*)) words) (type u32 byte-off class-id shared-bytes barrier-count))
  (macrolet ((w-get (o) `(aref words (ash ,o -2)))
             (w-set (o v) `(setf (aref words (ash ,o -2)) ,v)))
    (nvrm-qmd-set-shared-class-body w-get w-set byte-off class-id shared-bytes barrier-count)))

(defun nvrm-pb-emit-qmd-launch-class (words byte-off qmd-gpu-va class-id)
  "Emit cache invalidation, SEND_PCAS_A and CLASS-ID's signalling method into WORDS at BYTE-OFF -> 24."
  (declare (type (simple-array u32 (*)) words) (type u32 byte-off class-id) (type u64 qmd-gpu-va))
  (macrolet ((w-set (o v) `(setf (aref words (ash ,o -2)) ,v)))
    (nvrm-pb-emit-qmd-launch-class-body w-set byte-off qmd-gpu-va class-id)))
