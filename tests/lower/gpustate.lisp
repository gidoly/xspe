;;;; gpustate.lisp - Native C99 lowering test for zero-allocation Data-Oriented GPU state-shadow,
;;;; hazard-safe draw-batch ordering, and fast-clear/compression metadata state machine (src/core/gfx/gpustate.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Bake declarative hardware state & metadata profiles into static C99 initializers
(define-gpustate-rt-profile init-gs-rdna   :rdna)
(define-gpustate-rt-profile init-gs-adreno :adreno)
(define-gpustate-rt-profile init-gs-i915   :i915)
(define-gpustate-rt-profile init-gs-nv     :d3dkmt-nvidia)
(define-gpustate-rt-profile init-gs-mali   :mali)
(define-gpustate-rt-profile init-gs-rsx    :rsx)

(define-gpumeta-rt-profile init-gm-rdna   :rdna)
(define-gpumeta-rt-profile init-gm-adreno :adreno)
(define-gpumeta-rt-profile init-gm-i915   :i915)
(define-gpumeta-rt-profile init-gm-nv     :d3dkmt-nvidia)
(define-gpumeta-rt-profile init-gm-mali   :mali)
(define-gpumeta-rt-profile init-gm-rsx    :rsx)

;; Compile-time group indices from declarative profiles (zero magic numbers)
(defconstant +rdna-rt+     (gpu-state-group-index :rdna :render-target))
(defconstant +rdna-blend+  (gpu-state-group-index :rdna :blend))
(defconstant +rdna-shc+    (gpu-state-group-index :rdna :sh-constants))
(defconstant +i915-psel+   (gpu-state-group-index :i915 :pipeline-select))
(defconstant +i915-shc+    (gpu-state-group-index :i915 :sh-constants))

(defvar *pro-rdna*   (make-gpustate-profile-rt))
(defvar *pro-i915*   (make-gpustate-profile-rt))
(defvar *pro-nv*     (make-gpustate-profile-rt))
(defvar *pro-adreno* (make-gpustate-profile-rt))
(defvar *pro-mali*   (make-gpustate-profile-rt))
(defvar *pro-rsx*    (make-gpustate-profile-rt))
(defvar *shadow*     (make-gpustate-shadow))
(defvar *batch*      (make-gpustate-batch))
(defvar *gvals*      (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defvar *meta-rdna*   (make-gpumeta-profile-rt))
(defvar *meta-adreno* (make-gpumeta-profile-rt))
(defvar *meta-i915*   (make-gpumeta-profile-rt))
(defvar *meta-nv*     (make-gpumeta-profile-rt))
(defvar *meta-mali*   (make-gpumeta-profile-rt))
(defvar *meta-rsx*    (make-gpumeta-profile-rt))
(defvar *mtbl*        (make-gpumeta-table))

(declaim (type gpustate-profile-rt *pro-rdna* *pro-i915* *pro-nv* *pro-adreno* *pro-mali* *pro-rsx*)
         (type gpustate-shadow *shadow*)
         (type gpustate-batch *batch*)
         (type (simple-array (unsigned-byte 32) (8)) *gvals*)
         (type gpumeta-profile-rt *meta-rdna* *meta-adreno* *meta-i915* *meta-nv* *meta-mali* *meta-rsx*)
         (type gpumeta-table *mtbl*))

(defun show-u32 (label v)
  (declare (type string label) (type u32 v))
  (host-write-string label)
  (host-write-udec v)
  (host-newline))

(define-entry main "main" ()
  (init-gs-rdna   *pro-rdna*)
  (init-gs-adreno *pro-adreno*)
  (init-gs-i915   *pro-i915*)
  (init-gs-nv     *pro-nv*)
  (init-gs-mali   *pro-mali*)
  (init-gs-rsx    *pro-rsx*)

  (init-gm-rdna   *meta-rdna*)
  (init-gm-adreno *meta-adreno*)
  (init-gm-i915   *meta-i915*)
  (init-gm-nv     *meta-nv*)
  (init-gm-mali   *meta-mali*)
  (init-gm-rsx    *meta-rsx*)

  ;; 1. RDNA State-Shadow & Context-Roll Elimination
  (gpustate-shadow-init *shadow*)
  ;; Draw 0: cold IB -> emits RT(4) + blend(4) + sh-constants(4) = 12 writes, 1 context roll
  (setf (aref *gvals* 0) #x1000 (aref *gvals* 1) #x2000 (aref *gvals* 2) #x3000 (aref *gvals* 3) #x4000)
  (gpustate-set-group *shadow* *pro-rdna* +rdna-rt+ *gvals* 4)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-blend+ 1 2 3 4)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-shc+ 10 20 30 40)
  (show-u32 "rdna-d0-mask: " (gpustate-emit-dirty *shadow* *pro-rdna*))

  ;; Draw 1: same RT & blend, only 2 sh-constants change -> 0 context rolls (1 roll saved!), 10 writes saved
  (gpustate-set-group *shadow* *pro-rdna* +rdna-rt+ *gvals* 4)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-blend+ 1 2 3 4)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-shc+ 10 99 30 88)
  (show-u32 "rdna-d1-mask: " (gpustate-emit-dirty *shadow* *pro-rdna*))

  ;; Draw 2: identical state -> 0 dirty groups, 12 more writes saved, another roll saved!
  (gpustate-set-group *shadow* *pro-rdna* +rdna-rt+ *gvals* 4)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-blend+ 1 2 3 4)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-shc+ 10 99 30 88)
  (show-u32 "rdna-d2-mask: " (gpustate-emit-dirty *shadow* *pro-rdna*))

  ;; Clobber blend group only -> next draw re-emits blend only, triggers 1 roll
  (gpustate-clobber-mask *shadow* *pro-rdna* (ash 1 +rdna-blend+))
  (gpustate-set-group *shadow* *pro-rdna* +rdna-rt+ *gvals* 4)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-blend+ 1 2 3 4)
  (show-u32 "rdna-d3-clobber-mask: " (gpustate-emit-dirty *shadow* *pro-rdna*))

  ;; IB reset -> invalidates all clobber-on-ib groups
  (gpustate-reset-ib *shadow* *pro-rdna*)
  (gpustate-set-group4 *shadow* *pro-rdna* +rdna-blend+ 1 2 3 4)
  (show-u32 "rdna-d4-ibreset-mask: " (gpustate-emit-dirty *shadow* *pro-rdna*))
  (show-u32 "rdna-writes-emitted: " (gpustate-writes-emitted *shadow*))
  (show-u32 "rdna-writes-saved: "   (gpustate-writes-saved *shadow*))
  (show-u32 "rdna-rolls-emitted: "  (gpustate-rolls-emitted *shadow*))
  (show-u32 "rdna-rolls-saved: "    (gpustate-rolls-saved *shadow*))

  ;; 2. Intel i915: PIPELINE_SELECT dedup saves stall, push constants stay zero-roll
  (gpustate-shadow-init *shadow*)
  (gpustate-set-group2 *shadow* *pro-i915* +i915-psel+ 1 0)
  (gpustate-set-group4 *shadow* *pro-i915* +i915-shc+ 1 2 3 4)
  (gpustate-emit-dirty *shadow* *pro-i915*)
  (gpustate-set-group2 *shadow* *pro-i915* +i915-psel+ 1 0)
  (gpustate-set-group4 *shadow* *pro-i915* +i915-shc+ 5 6 7 8)
  (gpustate-emit-dirty *shadow* *pro-i915*)
  (show-u32 "i915-rolls-emitted: " (gpustate-rolls-emitted *shadow*))
  (show-u32 "i915-rolls-saved: "   (gpustate-rolls-saved *shadow*))

  ;; 3. Runtime Hazard-Safe Draw-Batch State Grouper
  ;;    Draws 0..3 alternate state keys 1,2,1,2 on disjoint targets (bits 0..3);
  ;;    Draws 4->5 have a RAW hazard on resource bit 4 (draw 4 writes bit 4, draw 5 reads bit 4)
  (gpustate-batch-reset *batch*)
  (gpustate-batch-add-draw *batch* 1 0 1 0)
  (gpustate-batch-add-draw *batch* 2 0 2 0)
  (gpustate-batch-add-draw *batch* 1 0 4 0)
  (gpustate-batch-add-draw *batch* 2 0 8 0)
  (gpustate-batch-add-draw *batch* 3 0 16 0)
  (gpustate-batch-add-draw *batch* 1 16 32 0)
  (show-u32 "batch-saved: "  (gpustate-batch-order *batch*))
  (show-u32 "batch-before: " (gsb-transitions-before *batch*))
  (show-u32 "batch-after: "  (gsb-transitions-after *batch*))
  (show-u32 "batch-o0: " (aref (gsb-order *batch*) 0))
  (show-u32 "batch-o1: " (aref (gsb-order *batch*) 1))
  (show-u32 "batch-o2: " (aref (gsb-order *batch*) 2))
  (show-u32 "batch-o3: " (aref (gsb-order *batch*) 3))
  (show-u32 "batch-o4: " (aref (gsb-order *batch*) 4))
  (show-u32 "batch-o5: " (aref (gsb-order *batch*) 5))

  ;; 4. Runtime Fast-Clear & Compression Metadata State Machine across backends
  ;; 4a. RDNA DCC & HTILE
  (gpumeta-table-init *mtbl*)
  (gpumeta-register *mtbl* 1 (logior +gm-flag-compressible+ +gm-flag-sample-comp+ +gm-flag-scanout-comp+))
  (gpumeta-register *mtbl* 2 (logior +gm-flag-depth+ +gm-flag-compressible+ +gm-flag-sample-comp+))
  (show-u32 "rdna-dcc-clear: "    (gpumeta-on-clear *mtbl* *meta-rdna* 1 #x3E800000 #x3F000000 0 #x3F800000 1))
  (show-u32 "rdna-dcc-sample1: "  (gpumeta-on-use *mtbl* *meta-rdna* 1 +gm-use-texture-sample+))
  (show-u32 "rdna-dcc-sample2: "  (gpumeta-on-use *mtbl* *meta-rdna* 1 +gm-use-texture-sample+))
  (show-u32 "rdna-dcc-scanout: "  (gpumeta-on-use *mtbl* *meta-rdna* 1 +gm-use-scanout+))
  (show-u32 "rdna-dcc-cpu: "      (gpumeta-on-use *mtbl* *meta-rdna* 1 +gm-use-cpu-readback+))
  (show-u32 "rdna-htile-1.0: "    (gpumeta-on-clear *mtbl* *meta-rdna* 2 #x3F800000 0 0 0 1))
  (show-u32 "rdna-htile-0.5: "    (gpumeta-on-clear *mtbl* *meta-rdna* 2 #x3F000000 0 0 0 1))

  ;; 4b. Intel i915 CCS_E partial resolve -> elided sample -> CPU full resolve
  (gpumeta-table-init *mtbl*)
  (gpumeta-register *mtbl* 1 (logior +gm-flag-compressible+ +gm-flag-sample-comp+ +gm-flag-scanout-comp+))
  (show-u32 "i915-ccs-clear: "    (gpumeta-on-clear *mtbl* *meta-i915* 1 #x3F000000 0 0 #x3F800000 1))
  (show-u32 "i915-ccs-sample1: "  (gpumeta-on-use *mtbl* *meta-i915* 1 +gm-use-texture-sample+))
  (show-u32 "i915-ccs-sample2: "  (gpumeta-on-use *mtbl* *meta-i915* 1 +gm-use-texture-sample+))
  (show-u32 "i915-ccs-cpu: "      (gpumeta-on-use *mtbl* *meta-i915* 1 +gm-use-cpu-readback+))

  ;; 4c. NVIDIA D3DKMT 16-entry ZBC table hit/miss + direct sample + decompress on copy-src
  (gpumeta-table-init *mtbl*)
  (gpumeta-register *mtbl* 1 (logior +gm-flag-compressible+ +gm-flag-sample-comp+ +gm-flag-scanout-comp+))
  (dotimes (i 16)
    (gpumeta-on-clear *mtbl* *meta-nv* 1 (+ #x2000 i) 0 0 #x3F800000 1))
  (show-u32 "nv-zbc-hit-act: "    (gpumeta-on-clear *mtbl* *meta-nv* 1 #x2003 0 0 #x3F800000 1))
  (show-u32 "nv-zbc-sample: "     (gpumeta-on-use *mtbl* *meta-nv* 1 +gm-use-texture-sample+))
  (show-u32 "nv-zbc-miss-act: "   (gpumeta-on-clear *mtbl* *meta-nv* 1 #x7777 0 0 #x3F800000 1))
  (show-u32 "nv-zbc-hits: "       (gmt-zbc-hits *mtbl*))
  (show-u32 "nv-zbc-misses: "     (gmt-zbc-misses *mtbl*))

  ;; 4d. Adreno UBWC, Mali AFBC, RSX ZCULL
  (gpumeta-table-init *mtbl*)
  (gpumeta-register *mtbl* 1 (logior +gm-flag-compressible+ +gm-flag-sample-comp+ +gm-flag-scanout-comp+))
  (show-u32 "adreno-ubwc-clear: " (gpumeta-on-clear *mtbl* *meta-adreno* 1 0 0 0 #x3F800000 1))
  (show-u32 "adreno-ubwc-samp: "  (gpumeta-on-use *mtbl* *meta-adreno* 1 +gm-use-texture-sample+))
  (show-u32 "adreno-ubwc-cpu: "   (gpumeta-on-use *mtbl* *meta-adreno* 1 +gm-use-cpu-readback+))

  (gpumeta-table-init *mtbl*)
  (gpumeta-register *mtbl* 1 (logior +gm-flag-compressible+ +gm-flag-sample-comp+ +gm-flag-scanout-comp+))
  (show-u32 "mali-afbc-clear: "   (gpumeta-on-clear *mtbl* *meta-mali* 1 0 0 0 #x3F800000 1))
  (show-u32 "mali-afbc-samp: "    (gpumeta-on-use *mtbl* *meta-mali* 1 +gm-use-texture-sample+))

  (gpumeta-table-init *mtbl*)
  (gpumeta-register *mtbl* 1 (logior +gm-flag-depth+ +gm-flag-compressible+ +gm-flag-sample-comp+))
  (show-u32 "rsx-zcull-clear: "   (gpumeta-on-clear *mtbl* *meta-rsx* 1 #x3F800000 0 0 0 1))
  (show-u32 "rsx-zcull-samp: "    (gpumeta-on-use *mtbl* *meta-rsx* 1 +gm-use-texture-sample+)))
