;;;; gpustate.lisp - declarative raw GPU state-shadow, context-roll elimination, batching & fast-clear metadata.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Raw GPU backends declare their hardware facts once in their own ISA/host directories rather than
;;;; hand-coding per-backend state deduplication, context-roll avoidance, draw-batch state grouping,
;;;; or fast-clear/compression resolve tables:
;;;;
;;;;   1. (define-gpu-state-profile NAME ...)
;;;;      Hardware register/method state groups: slot counts, emission class, whether mutating a group
;;;;      triggers a hardware context roll or pipeline stall, stall/write costs, contiguous register base,
;;;;      IB-reset clobber rules, and command-batching rules (max IB dwords, coalescing, inline constant
;;;;      thresholds, hazard-safe draw reordering window).
;;;;
;;;;   2. (define-gpu-meta-profile NAME ...)
;;;;      Hardware colour and depth/stencil compression & fast-clear capabilities: scheme (DCC/HTILE/CMASK,
;;;;      UBWC/LRZ, CCS_E/HiZ, ZBC, AFBC, ZCULL), clear-value restrictions (0/1-only, arbitrary clear-color
;;;;      register, bounded ZBC table, tile-local clear), and per-consumer resolve/decompress requirements
;;;;      for render-target, texture-sample, compute-read, compute-write, cpu-readback, scanout, copy-src
;;;;      and copy-dst uses.
;;;;
;;;; From those declarations, CORE provides both:
;;;;   - Compile-time planners & verifiers (GPU-STATE-DIFF, GPU-STATE-BATCH-PLAN, GPU-STATE-REORDER-DRAWS,
;;;;     GPU-STATE-VERIFY-REORDER, GPU-STATE-REPORT, GPUMETA-VERIFY); and
;;;;   - Zero-allocation, Data-Oriented static-subset runtime structures and functions lowerable directly to
;;;;     C99 by ctil (GPUSTATE-SHADOW, GPUSTATE-BATCH, GPUMETA-TABLE, baked from declarative profiles via
;;;;     DEFINE-GPUSTATE-RT-PROFILE and DEFINE-GPUMETA-RT-PROFILE). All handle/slot indices follow the
;;;;     0 = invalid/empty convention with explicit compile-time upper bounds.
;;;;
;;;; docs/gpustate.md documents the model, profiles, and lowering guarantees.

(in-package :core)

;;; ---- Compile-time declarative registries & planners -------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *gpustate-architectures* '(:imr :tbdr :hybrid))
  (defparameter *gpustate-clear-modes* '(:none :zero-one-only :arbitrary :zbc-table :tile-clear))
  (defparameter *gpustate-meta-actions* '(:none :direct :color-update :partial-resolve :full-resolve :decompress))
  (defparameter *gpustate-consumers*
    '(:render-target :texture-sample :compute-read :compute-write :cpu-readback :scanout :copy-src :copy-dst))

  (defvar *gpu-state-profiles* nil
    "((name . plist) ...): declarative hardware state-shadow & command-batching profiles")
  (defvar *gpu-meta-profiles* nil
    "((name . plist) ...): declarative hardware fast-clear & compression metadata profiles")

  (defun gpustate-lookup-pass-host (key)
    "Return registered DEFINE-PASS-HOST plist matching KEY, or NIL."
    (when (and key (boundp '*passplan-hosts*))
      (cdr (assoc key *passplan-hosts*))))

  (defun gpustate-lookup-model-props (key)
    "Return registered DEFMODEL plist matching KEY (by model name or family), or NIL."
    (when (and key (fboundp 'find-model))
      (or (funcall 'find-model key nil)
          (when (fboundp 'family-models)
            (let ((fms (or (funcall 'family-models key :gpu)
                           (funcall 'family-models key))))
              (and fms (funcall 'find-model (car fms) nil)))))))

  (defun gpustate-lookup-cost-props (key)
    "Return registered DEFCOSTMODEL plist matching KEY (by model name or GPU :isa), or NIL."
    (when (and key (boundp '*cost-models*))
      (let ((m (or (and (fboundp 'find-cost-model) (funcall 'find-cost-model key nil))
                   (find-if (lambda (cm)
                              (and (eq (funcall 'costm-role cm) :gpu)
                                   (eq (funcall 'costm-isa cm) key)))
                            *cost-models*))))
        (and m (funcall 'costm-props m)))))

  (defun gpustate-barrier-cost (pass-host domain fallback)
    "Lowest registered barrier cost covering DOMAIN in PASS-HOST, or FALLBACK."
    (or (and pass-host
             (loop for b in (getf pass-host :barriers)
                   for bp = (if (eq (car b) :name) b (cdr b))
                   for doms = (getf bp :domains)
                   for cost = (getf bp :cost)
                   when (and (integerp cost) (>= cost 0)
                             (or (member domain doms) (member :all doms)))
                     minimize cost))
        fallback))

  (defun gpustate-gfx-switch-cost (pass-host fallback)
    "Switch cost of the first pass-capable or graphics engine in PASS-HOST, or FALLBACK."
    (let ((eng (and pass-host
                    (or (find-if (lambda (e) (getf (cdr e) :pass-capable)) (getf pass-host :engines))
                        (assoc :graphics (getf pass-host :engines))
                        (first (getf pass-host :engines))))))
      (or (and eng (integerp (getf (cdr eng) :switch-cost)) (getf (cdr eng) :switch-cost))
          fallback)))

  (defun derive-gpu-state-profile (name &key host model cost-model overrides (register t))
    "Derive a declarative GPU state-shadow profile for keyword NAME from registered
     DEFINE-PASS-HOST, DEFMODEL, and DEFCOSTMODEL declarations without naming any ISA.
     Honors an explicit :gpu-state-profile plist on any of those declarations when present.
     When REGISTER is true, stores the derived profile in *GPU-STATE-PROFILES*."
    (let* ((ph (gpustate-lookup-pass-host (or host name)))
           (mp (gpustate-lookup-model-props (or model name)))
           (cp (gpustate-lookup-cost-props (or cost-model name)))
           (explicit (or (getf cp :gpu-state-profile)
                         (getf mp :gpu-state-profile)
                         (getf ph :gpu-state-profile))))
      (unless (or ph mp cp explicit overrides)
        (return-from derive-gpu-state-profile nil))
      (let ((props
              (if (and explicit (null overrides))
                  explicit
                  (let* ((raw-arch (or (getf overrides :architecture)
                                       (and explicit (getf explicit :architecture))
                                       (let ((a (and ph (getf ph :architecture))))
                                         (and (member a *gpustate-architectures*) a))
                                       (if (or (getf mp :tile-color-bytes) (getf mp :gmem-size)
                                               (getf cp :gmem-bytes))
                                           :tbdr
                                           :imr)))
                         (tbdr-p (eq raw-arch :tbdr))
                         (roll-depth (or (getf overrides :context-roll-depth)
                                         (and explicit (getf explicit :context-roll-depth))
                                         (getf cp :context-roll-depth)
                                         (getf mp :context-roll-depth)
                                         (if tbdr-p 0 4)))
                         (pc (and ph (getf ph :pass-cost)))
                         (sw-cost (gpustate-gfx-switch-cost ph (if tbdr-p 20 24)))
                         (rt-stall (max 1 (min 120 (or (and pc (getf pc :begin))
                                                       (gpustate-barrier-cost ph :color (+ sw-cost 12))))))
                         (ds-stall (if tbdr-p 0 (max 1 (min 100 (gpustate-barrier-cost ph :depth sw-cost)))))
                         (bl-stall (if tbdr-p 0 (max 1 (min 80 (gpustate-barrier-cost ph :color sw-cost)))))
                         (ra-stall (if tbdr-p 0 (max 1 (min 80 sw-cost))))
                         (vp-stall (if tbdr-p 0 (max 0 (floor ra-stall 2))))
                         (sc-stall (if tbdr-p 0 (max 0 (floor vp-stall 2))))
                         (batch-rules
                           (or (getf overrides :batch-rules)
                               (and explicit (getf explicit :batch-rules))
                               (list :max-ib-dwords (or (getf cp :max-ib-dwords) (getf mp :max-ib-dwords) 16384)
                                     :coalesce-contiguous-regs
                                     (if (member :coalesce-contiguous-regs cp)
                                         (getf cp :coalesce-contiguous-regs)
                                         (not tbdr-p))
                                     :max-draws-per-flush
                                     (or (getf cp :max-draws-per-flush) (getf mp :max-draws-per-flush)
                                         (if tbdr-p 512 256))
                                     :prefer-inline-constants-max-bytes
                                     (or (getf cp :prefer-inline-constants-max-bytes) (if tbdr-p 128 64))
                                     :reorder-window (or (getf cp :reorder-window) 16)
                                     :preserve-draw-order-on-hazard t)))
                         (groups
                           (or (getf overrides :groups)
                               (and explicit (getf explicit :groups))
                               (list
                                 (list :render-target :id 0 :slots 8 :class (if tbdr-p :tile-pass :context-reg)
                                       :rolls-context t :stall-cost rt-stall :write-cost 4 :reg-base 0
                                       :doc "Derived render-target state group")
                                 (list :depth-stencil :id 1 :slots 6 :class (if tbdr-p :draw-desc :context-reg)
                                       :rolls-context (not tbdr-p) :stall-cost ds-stall :write-cost (if tbdr-p 2 4)
                                       :reg-base 0 :doc "Derived depth-stencil state group")
                                 (list :blend         :id 2 :slots 4 :class (if tbdr-p :draw-desc :context-reg)
                                       :rolls-context (not tbdr-p) :stall-cost bl-stall :write-cost (if tbdr-p 2 3)
                                       :reg-base 0 :doc "Derived blend state group")
                                 (list :raster        :id 3 :slots 4 :class (if tbdr-p :draw-desc :context-reg)
                                       :rolls-context (not tbdr-p) :stall-cost ra-stall :write-cost (if tbdr-p 2 3)
                                       :reg-base 0 :doc "Derived rasterizer state group")
                                 (list :viewport      :id 4 :slots 6 :class (if tbdr-p :draw-desc :context-reg)
                                       :rolls-context (and (not tbdr-p) (> vp-stall 0))
                                       :stall-cost vp-stall :write-cost (if tbdr-p 2 3)
                                       :reg-base 0 :doc "Derived viewport state group")
                                 (list :scissor       :id 5 :slots 2 :class (if tbdr-p :draw-desc :context-reg)
                                       :rolls-context (and (not tbdr-p) (> sc-stall 0))
                                       :stall-cost sc-stall :write-cost (if tbdr-p 1 3)
                                       :reg-base 0 :doc "Derived scissor state group")
                                 (list :pipeline-vs   :id 6 :slots 4 :class :shader-reg
                                       :rolls-context nil :stall-cost 0 :write-cost 2 :reg-base 0
                                       :doc "Derived vertex-stage pipeline state")
                                 (list :pipeline-ps   :id 7 :slots 4 :class :shader-reg
                                       :rolls-context nil :stall-cost 0 :write-cost 2 :reg-base 0
                                       :doc "Derived fragment-stage pipeline state")
                                 (list :sh-constants  :id 8 :slots 8 :class :push-const
                                       :rolls-context nil :stall-cost 0 :write-cost 2 :reg-base 0
                                       :doc "Derived inline shader constants")
                                 (list :bindings      :id 9 :slots 8 :class :descriptor
                                       :rolls-context nil :stall-cost 0 :write-cost 2 :reg-base 0
                                       :doc "Derived resource/descriptor bindings")))))
                    (list :architecture raw-arch
                          :context-roll-depth roll-depth
                          :batch-rules batch-rules
                          :groups groups)))))
        (if register
            (progn (register-gpu-state-profile name props)
                   (cdr (assoc name *gpu-state-profiles*)))
            props))))

  (defun derive-gpu-meta-profile (name &key host model cost-model overrides (register t))
    "Derive a declarative GPU fast-clear/compression metadata profile for keyword NAME from
     registered DEFINE-PASS-HOST, DEFMODEL, and DEFCOSTMODEL declarations without naming any ISA.
     Honors an explicit :gpu-meta-profile plist when present; otherwise derives sound defaults
     from pass-cost and model capability properties."
    (let* ((ph (gpustate-lookup-pass-host (or host name)))
           (mp (gpustate-lookup-model-props (or model name)))
           (cp (gpustate-lookup-cost-props (or cost-model name)))
           (explicit (or (getf cp :gpu-meta-profile)
                         (getf mp :gpu-meta-profile)
                         (getf ph :gpu-meta-profile))))
      (unless (or ph mp cp explicit overrides)
        (return-from derive-gpu-meta-profile nil))
      (let ((props
              (if (and explicit (null overrides))
                  explicit
                  (let* ((tbdr-p (or (eq (and ph (getf ph :architecture)) :tbdr)
                                     (not (null (or (getf mp :tile-color-bytes) (getf mp :gmem-size)
                                                    (getf cp :gmem-bytes))))))
                         (pc (and ph (getf ph :pass-cost)))
                         (zbc (or (getf overrides :zbc-slots) (getf cp :zbc-slots) (getf mp :zbc-slots) 0))
                         (fast-c (max 4 (or (and pc (getf pc :load-clear)) 10)))
                         (full-c (max (* fast-c 10)
                                      (or (and pc (getf pc :store-ram) (+ (getf pc :store-ram) 120)) 300)))
                         (pres-c (max 20 (floor full-c 5)))
                         (fres-c (max 60 (floor full-c 2)))
                         (decomp-c (max fres-c (floor (* full-c 2) 3)))
                         (cc-mode (or (getf overrides :clear-color-mode)
                                      (cond ((> zbc 0) :zbc-table)
                                            (tbdr-p :tile-clear)
                                            (t :arbitrary))))
                         (dc-mode (or (getf overrides :clear-depth-mode)
                                      (cond ((> zbc 0) :zbc-table)
                                            (tbdr-p :tile-clear)
                                            (t :arbitrary))))
                         (samp-comp (or (getf cp :sample-compressed) (getf mp :sample-compressed) tbdr-p))
                         (scan-comp (or (getf cp :scanout-compressed) (getf mp :scanout-compressed) tbdr-p))
                         (color-meta
                           (or (getf overrides :color-meta)
                               (and explicit (getf explicit :color-meta))
                               (list :scheme (or (getf cp :color-scheme) (getf mp :color-scheme)
                                                 (if tbdr-p :tile-comp :compressed))
                                     :fast-clear t
                                     :clear-color-mode cc-mode
                                     :zbc-slots zbc
                                     :sample-compressed samp-comp
                                     :sample-fast-clear (if samp-comp :direct :full-resolve)
                                     :compute-read-mode (if samp-comp :direct :full-resolve)
                                     :compute-write-mode :decompress
                                     :scanout-compressed scan-comp
                                     :scanout-fast-clear (if scan-comp :direct :full-resolve)
                                     :copy-src-mode (if samp-comp :direct :full-resolve)
                                     :cpu-readback-mode :decompress
                                     :fast-clear-cost fast-c
                                     :full-clear-cost full-c
                                     :partial-resolve-cost pres-c
                                     :full-resolve-cost fres-c
                                     :decompress-cost decomp-c)))
                         (depth-meta
                           (or (getf overrides :depth-meta)
                               (and explicit (getf explicit :depth-meta))
                               (list :scheme (or (getf cp :depth-scheme) (getf mp :depth-scheme)
                                                 (if tbdr-p :tile-depth :hier-depth))
                                     :fast-clear t
                                     :clear-depth-mode dc-mode
                                     :zbc-slots zbc
                                     :sample-compressed nil
                                     :sample-fast-clear :full-resolve
                                     :compute-read-mode :full-resolve
                                     :compute-write-mode :decompress
                                     :copy-src-mode :full-resolve
                                     :cpu-readback-mode :decompress
                                     :fast-clear-cost fast-c
                                     :full-clear-cost (max (* fast-c 8) (floor (* full-c 9) 10))
                                     :partial-resolve-cost pres-c
                                     :full-resolve-cost fres-c
                                     :decompress-cost decomp-c))))
                    (list :doc (or (getf overrides :doc) (format nil "Derived metadata profile for ~(~A~)" name))
                          :color-meta color-meta
                          :depth-meta depth-meta)))))
        (if register
            (progn (register-gpu-meta-profile name props)
                   (cdr (assoc name *gpu-meta-profiles*)))
            props))))

  (defun gpu-state-profile (name)
    (or (cdr (assoc name *gpu-state-profiles*))
        (and (keywordp name) (derive-gpu-state-profile name :register t))
        (error "gpustate: unknown state profile ~S (define-gpu-state-profile)" name)))

  (defun gpu-state-profiles ()
    (mapcar #'car *gpu-state-profiles*))

  (defun gpu-meta-profile (name)
    (or (cdr (assoc name *gpu-meta-profiles*))
        (and (keywordp name) (derive-gpu-meta-profile name :register t))
        (error "gpustate: unknown metadata profile ~S (define-gpu-meta-profile)" name)))

  (defun gpu-meta-profiles ()
    (mapcar #'car *gpu-meta-profiles*))

  (defun gpu-state-batch-rules (name)
    (getf (gpu-state-profile name) :batch-rules))

  (defun gpu-state-group-spec (name group)
    (or (assoc group (getf (gpu-state-profile name) :groups))
        (error "gpustate ~S: unknown state group ~S" name group)))

  (defun gpu-state-group-index (name group)
    (getf (cdr (gpu-state-group-spec name group)) :id))

  (defun gpu-state-group-slot-base (name group)
    (getf (cdr (gpu-state-group-spec name group)) :slot-base))

  (defun gpu-state-group-slot-count (name group)
    (getf (cdr (gpu-state-group-spec name group)) :slots))

  (defun register-gpu-state-profile (name props)
    (let* ((arch (or (getf props :architecture) :imr))
           (roll-depth (or (getf props :context-roll-depth) 0))
           (batch-rules (getf props :batch-rules))
           (groups (getf props :groups))
           (norm-groups nil)
           (next-id 0)
           (next-slot 0)
           (seen-ids nil))
      (unless (keywordp name)
        (error "define-gpu-state-profile: profile name ~S must be a keyword" name))
      (unless (member arch *gpustate-architectures*)
        (error "define-gpu-state-profile ~S: :architecture ~S must be one of ~S"
               name arch *gpustate-architectures*))
      (unless (and (integerp roll-depth) (>= roll-depth 0))
        (error "define-gpu-state-profile ~S: :context-roll-depth must be non-negative integer, got ~S"
               name roll-depth))
      (unless groups
        (error "define-gpu-state-profile ~S: :groups must not be empty" name))
      (dolist (g groups)
        (let* ((gname (car g))
               (gp (cdr g))
               (gid (if (member :id gp) (getf gp :id) next-id))
               (slots (or (getf gp :slots) 1))
               (cls (or (getf gp :class) :reg))
               (rolls (not (null (getf gp :rolls-context))))
               (stall (or (getf gp :stall-cost) 0))
               (wcost (or (getf gp :write-cost) 1))
               (rbase (or (getf gp :reg-base) 0))
               (cib (if (member :clobber-on-ib gp) (not (null (getf gp :clobber-on-ib))) t))
               (vol (not (null (getf gp :volatile))))
               (doc (or (getf gp :doc) "")))
          (unless (keywordp gname)
            (error "define-gpu-state-profile ~S: group name ~S must be a keyword" name gname))
          (unless (and (integerp gid) (>= gid 0) (< gid 32))
            (error "define-gpu-state-profile ~S: group ~S :id ~S out of range 0..31" name gname gid))
          (when (member gid seen-ids)
            (error "define-gpu-state-profile ~S: duplicate group :id ~D on ~S" name gid gname))
          (unless (and (integerp slots) (>= slots 1) (<= slots 16))
            (error "define-gpu-state-profile ~S: group ~S :slots ~S must be in 1..16" name gname slots))
          (when (> (+ next-slot slots) 128)
            (error "define-gpu-state-profile ~S: total slots exceed 128 at group ~S" name gname))
          (unless (and (integerp stall) (>= stall 0))
            (error "define-gpu-state-profile ~S: group ~S :stall-cost must be >= 0" name gname))
          (unless (and (integerp wcost) (>= wcost 0))
            (error "define-gpu-state-profile ~S: group ~S :write-cost must be >= 0" name gname))
          (push gid seen-ids)
          (push (cons gname (list :id gid :slot-base next-slot :slots slots :class cls
                                  :rolls-context rolls :stall-cost stall :write-cost wcost
                                  :reg-base rbase :clobber-on-ib cib :volatile vol :doc doc))
                norm-groups)
          (setq next-slot (+ next-slot slots)
                next-id (1+ gid))))
      (setq *gpu-state-profiles*
            (cons (cons name (list :architecture arch
                                   :context-roll-depth roll-depth
                                   :batch-rules batch-rules
                                   :ngroups (length norm-groups)
                                   :nslots next-slot
                                   :groups (nreverse norm-groups)))
                  (remove name *gpu-state-profiles* :key #'car)))
      name))

  (defun validate-meta-section (prof-name sect-name sect)
    (let ((scheme (or (getf sect :scheme) :none))
          (ccmode (or (getf sect :clear-color-mode) (getf sect :clear-depth-mode) :none))
          (zbc (or (getf sect :zbc-slots) 0)))
      (unless (keywordp scheme)
        (error "define-gpu-meta-profile ~S ~S: :scheme must be keyword" prof-name sect-name))
      (unless (member ccmode *gpustate-clear-modes*)
        (error "define-gpu-meta-profile ~S ~S: clear mode ~S not in ~S"
               prof-name sect-name ccmode *gpustate-clear-modes*))
      (unless (and (integerp zbc) (>= zbc 0) (<= zbc 16))
        (error "define-gpu-meta-profile ~S ~S: :zbc-slots ~S out of range 0..16" prof-name sect-name zbc))
      (dolist (k '(:sample-fast-clear :compute-read-mode :compute-write-mode
                   :scanout-fast-clear :copy-src-mode :cpu-readback-mode))
        (let ((v (getf sect k)))
          (when (and v (not (member v *gpustate-meta-actions*)))
            (error "define-gpu-meta-profile ~S ~S: ~S value ~S not in ~S"
                   prof-name sect-name k v *gpustate-meta-actions*))))
      (list :scheme scheme
            :secondary (getf sect :secondary)
            :fast-clear (not (null (getf sect :fast-clear)))
            :clear-mode ccmode
            :zbc-slots zbc
            :sample-compressed (not (null (getf sect :sample-compressed)))
            :sample-fast-clear (or (getf sect :sample-fast-clear) :full-resolve)
            :compute-read-mode (or (getf sect :compute-read-mode) :full-resolve)
            :compute-write-mode (or (getf sect :compute-write-mode) :decompress)
            :scanout-compressed (not (null (getf sect :scanout-compressed)))
            :scanout-fast-clear (or (getf sect :scanout-fast-clear) :full-resolve)
            :copy-src-mode (or (getf sect :copy-src-mode) :full-resolve)
            :cpu-readback-mode (or (getf sect :cpu-readback-mode) :decompress)
            :fast-clear-cost (or (getf sect :fast-clear-cost) 10)
            :full-clear-cost (or (getf sect :full-clear-cost) 300)
            :partial-resolve-cost (or (getf sect :partial-resolve-cost) 60)
            :full-resolve-cost (or (getf sect :full-resolve-cost) 180)
            :decompress-cost (or (getf sect :decompress-cost) 220))))

  (defun register-gpu-meta-profile (name props)
    (unless (keywordp name)
      (error "define-gpu-meta-profile: profile name ~S must be a keyword" name))
    (let ((c (validate-meta-section name :color-meta (getf props :color-meta)))
          (d (validate-meta-section name :depth-meta (getf props :depth-meta))))
      (setq *gpu-meta-profiles*
            (cons (cons name (list :color-meta c :depth-meta d :doc (or (getf props :doc) "")))
                  (remove name *gpu-meta-profiles* :key #'car)))
      name))

  ;; ---- Compile-time state diff, batching, and hazard-safe draw reordering ---------------------------------

  (defun gpustate-count-contiguous-runs (profile group-name dirty-offsets)
    "Number of PM4/method register-write packets needed for DIRTY-OFFSETS in GROUP-NAME under PROFILE's
     :coalesce-contiguous-regs batching rule"
    (let* ((rules (gpu-state-batch-rules profile))
           (coal (getf rules :coalesce-contiguous-regs)))
      (cond ((null dirty-offsets) 0)
            ((not coal) (length dirty-offsets))
            (t (let ((sorted (sort (copy-list dirty-offsets) #'<))
                     (runs 1)
                     (prev nil))
                 (dolist (o sorted runs)
                   (when (and prev (/= o (1+ prev)))
                     (setq runs (1+ runs)))
                   (setq prev o)))))))

  (defun gpu-state-diff (profile prev-state next-state)
    "Compute the minimal state delta on PROFILE from PREV-STATE to NEXT-STATE (alists of (GROUP . (w0 ...))).
     Returns a plist: (:dirty-groups (...) :dirty-mask M :rolls-context BOOL :writes-emitted N
     :writes-naive N :writes-saved N :packets-emitted P :stall-cost S :write-cost W :total-cost T)"
    (let ((dirty-groups nil)
          (dirty-mask 0)
          (rolls nil)
          (writes-emitted 0)
          (writes-naive 0)
          (packets-emitted 0)
          (stall-cost 0)
          (write-cost 0))
      (dolist (entry next-state)
        (let* ((gname (car entry))
               (nvals (cdr entry))
               (pentry (assoc gname prev-state))
               (pvals (and pentry (cdr pentry)))
               (gmeta (cdr (gpu-state-group-spec profile gname)))
               (gid (getf gmeta :id))
               (wcost (getf gmeta :write-cost))
               (vol (getf gmeta :volatile))
               (dirty-offs nil))
          (setq writes-naive (+ writes-naive (length nvals)))
          (loop for v in nvals
                for idx from 0 do
            (let ((pv (and pvals (< idx (length pvals)) (nth idx pvals))))
              (when (or vol (null pentry) (not (eql v pv)))
                (push idx dirty-offs))))
          (when dirty-offs
            (push gname dirty-groups)
            (setq dirty-mask (logior dirty-mask (ash 1 gid)))
            (setq writes-emitted (+ writes-emitted (length dirty-offs)))
            (setq write-cost (+ write-cost (* (length dirty-offs) wcost)))
            (setq packets-emitted (+ packets-emitted
                                     (gpustate-count-contiguous-runs profile gname dirty-offs)))
            (when (getf gmeta :rolls-context)
              (setq rolls t)
              (setq stall-cost (max stall-cost (getf gmeta :stall-cost)))))))
      (list :dirty-groups (nreverse dirty-groups)
            :dirty-mask dirty-mask
            :rolls-context rolls
            :writes-emitted writes-emitted
            :writes-naive writes-naive
            :writes-saved (- writes-naive writes-emitted)
            :packets-emitted packets-emitted
            :stall-cost stall-cost
            :write-cost write-cost
            :total-cost (+ stall-cost write-cost))))

  (defun gpustate-merge-shadow (shadow next-state)
    (let ((out (mapcar (lambda (c) (cons (car c) (copy-list (cdr c)))) shadow)))
      (dolist (entry next-state out)
        (let ((cell (assoc (car entry) out)))
          (if cell
              (setf (cdr cell) (copy-list (cdr entry)))
              (push (cons (car entry) (copy-list (cdr entry))) out))))))

  (defun gpustate-apply-clobber (profile shadow clobber-groups ib-break)
    (let ((out nil))
      (dolist (entry shadow (nreverse out))
        (let* ((gname (car entry))
               (gmeta (cdr (gpu-state-group-spec profile gname)))
               (drop (or (member gname clobber-groups)
                         (and ib-break (getf gmeta :clobber-on-ib)))))
          (unless drop (push entry out))))))

  (defun gpu-state-batch-plan (profile draws)
    "Simulate a sequence of DRAWS (each a plist :id :groups :ib-break :clobber :reads :writes)
     on PROFILE, comparing naive full emission against state-shadowed emission.
     Returns a plist with exact writes/rolls/packets/costs emitted and saved."
    (let ((shadow nil)
          (writes-naive 0) (writes-emitted 0)
          (rolls-naive 0) (rolls-emitted 0)
          (packets-emitted 0)
          (cost-naive 0) (cost-emitted 0)
          (per-draw nil))
      (dolist (d draws)
        (let* ((ib (getf d :ib-break))
               (clob (getf d :clobber))
               (groups (getf d :groups)))
          (when (or ib clob)
            (setq shadow (gpustate-apply-clobber profile shadow clob ib)))
          (let ((naive-diff (gpu-state-diff profile nil groups))
                (real-diff  (gpu-state-diff profile shadow groups)))
            (setq writes-naive   (+ writes-naive (getf naive-diff :writes-emitted))
                  writes-emitted (+ writes-emitted (getf real-diff :writes-emitted))
                  rolls-naive    (+ rolls-naive (if (getf naive-diff :rolls-context) 1 0))
                  rolls-emitted  (+ rolls-emitted (if (getf real-diff :rolls-context) 1 0))
                  packets-emitted (+ packets-emitted (getf real-diff :packets-emitted))
                  cost-naive     (+ cost-naive (getf naive-diff :total-cost))
                  cost-emitted   (+ cost-emitted (getf real-diff :total-cost)))
            (push (list :id (getf d :id)
                        :dirty-groups (getf real-diff :dirty-groups)
                        :rolled (getf real-diff :rolls-context)
                        :writes (getf real-diff :writes-emitted)
                        :saved (getf real-diff :writes-saved))
                  per-draw)
            (setq shadow (gpustate-merge-shadow shadow groups)))))
      (list :profile profile
            :draws (length draws)
            :writes-naive writes-naive
            :writes-emitted writes-emitted
            :writes-saved (- writes-naive writes-emitted)
            :rolls-naive rolls-naive
            :rolls-emitted rolls-emitted
            :rolls-saved (- rolls-naive rolls-emitted)
            :packets-emitted packets-emitted
            :cost-naive cost-naive
            :cost-emitted cost-emitted
            :cost-saved (- cost-naive cost-emitted)
            :per-draw (nreverse per-draw))))

  (defun gpustate-draws-hazard-p (a b)
    "T when draw A and draw B have a RAW, WAR, or WAW hazard on any resource, or either has a fence/clobber"
    (or (getf a :ib-break) (getf b :ib-break)
        (getf a :barrier)  (getf b :barrier)
        (getf a :clobber)  (getf b :clobber)
        (let ((ra (getf a :reads)) (wa (getf a :writes))
              (rb (getf b :reads)) (wb (getf b :writes)))
          (or (intersection wa rb :test #'equal)
              (intersection wa wb :test #'equal)
              (intersection ra wb :test #'equal)))))

  (defun gpu-state-reorder-draws (profile draws)
    "Hazard-aware draw-batch state grouping: reorders independent draws within PROFILE's :reorder-window
     to minimize context-roll transitions and dirty register writes while preserving every RAW/WAR/WAW
     resource dependency and barrier/IB boundary."
    (let* ((n (length draws))
           (vec (coerce draws 'vector))
           (scheduled (make-array n :initial-element nil))
           (result nil)
           (shadow nil)
           (rules (gpu-state-batch-rules profile))
           (window (or (getf rules :reorder-window) 16)))
      (dotimes (_step n)
        (declare (ignore _step))
        ;; Find all ready draws (all earlier conflicting draws already scheduled)
        (let ((ready nil)
              (first-unsched nil))
          (dotimes (i n)
            (unless (aref scheduled i)
              (unless first-unsched (setq first-unsched i))
              (when (< (- i first-unsched) window)
                (let ((blocked nil)
                      (di (aref vec i)))
                  (dotimes (j i)
                    (when (and (not (aref scheduled j))
                               (gpustate-draws-hazard-p (aref vec j) di))
                      (setq blocked t)
                      (return)))
                  (unless blocked (push i ready))))))
          (setq ready (nreverse ready))
          ;; Pick the ready draw with minimal transition cost from current SHADOW (ties keep program order)
          (let ((best-i (car ready))
                (best-score nil))
            (dolist (idx ready)
              (let* ((d (aref vec idx))
                     (s0 (if (or (getf d :ib-break) (getf d :clobber))
                             (gpustate-apply-clobber profile shadow (getf d :clobber) (getf d :ib-break))
                             shadow))
                     (diff (gpu-state-diff profile s0 (getf d :groups)))
                     ;; Strongly prioritize avoiding context rolls, then minimizing total cost
                     (score (+ (if (getf diff :rolls-context) 100000 0)
                               (getf diff :total-cost))))
                (when (or (null best-score) (< score best-score))
                  (setq best-score score best-i idx))))
            (setf (aref scheduled best-i) t)
            (let ((chosen (aref vec best-i)))
              (push chosen result)
              (when (or (getf chosen :ib-break) (getf chosen :clobber))
                (setq shadow (gpustate-apply-clobber profile shadow
                                                     (getf chosen :clobber)
                                                     (getf chosen :ib-break))))
              (setq shadow (gpustate-merge-shadow shadow (getf chosen :groups)))))))
      (nreverse result)))

  (defun gpu-state-verify-reorder (orig reordered)
    "Independently verify that REORDERED is a permutation of ORIG preserving every RAW/WAR/WAW hazard
     and barrier/IB/clobber ordering."
    (let ((n (length orig)))
      (unless (= n (length reordered))
        (return-from gpu-state-verify-reorder (list :fail :length-mismatch n (length reordered))))
      (let ((pos-map (make-hash-table :test #'eq)))
        (loop for d in reordered for p from 0 do
          (when (gethash d pos-map)
            (return-from gpu-state-verify-reorder (list :fail :duplicate-draw (getf d :id))))
          (setf (gethash d pos-map) p))
        (dolist (d orig)
          (unless (gethash d pos-map)
            (return-from gpu-state-verify-reorder (list :fail :missing-draw (getf d :id)))))
        (let ((vec (coerce orig 'vector)))
          (dotimes (i n)
            (loop for j from (1+ i) below n do
              (let ((di (aref vec i)) (dj (aref vec j)))
                (when (gpustate-draws-hazard-p di dj)
                  (when (> (gethash di pos-map) (gethash dj pos-map))
                    (return-from gpu-state-verify-reorder
                      (list :fail :hazard-violated (getf di :id) (getf dj :id)))))))))
        (list :ok :draws n))))

  (defun gpu-state-report (profile draws)
    "Formatted multi-line summary of naive vs shadowed vs hazard-safe reordered batch plans on PROFILE."
    (let* ((base (gpu-state-batch-plan profile draws))
           (reord-draws (gpu-state-reorder-draws profile draws))
           (v (gpu-state-verify-reorder draws reord-draws))
           (reord (gpu-state-batch-plan profile reord-draws)))
      (unless (eq (car v) :ok)
        (error "gpu-state-report ~S: reorder verification failed: ~S" profile v))
      (format nil "profile ~(~A~): draws=~D naive=(writes ~D rolls ~D cost ~D) shadow=(writes ~D rolls ~D cost ~D) reordered=(writes ~D rolls ~D cost ~D)"
              profile (length draws)
              (getf base :writes-naive) (getf base :rolls-naive) (getf base :cost-naive)
              (getf base :writes-emitted) (getf base :rolls-emitted) (getf base :cost-emitted)
              (getf reord :writes-emitted) (getf reord :rolls-emitted) (getf reord :cost-emitted))))

  ;; ---- Meta profile transition encoding helpers (compile time) --------------------------------------------

  (defun gpumeta-cc-mode-code (kw)
    (ecase kw
      (:none 0)
      (:zero-one-only 1)
      (:arbitrary 2)
      (:zbc-table 3)
      (:tile-clear 4)))

  (defun gpumeta-action-code (kw)
    (ecase kw
      ((:none :direct) 0)
      (:color-update 1)
      (:partial-resolve 2)
      (:full-resolve 3)
      (:decompress 4)))

  (defun gpumeta-consumer-code (kw)
    (ecase kw
      (:render-target 0)
      (:texture-sample 1)
      (:compute-read 2)
      (:compute-write 3)
      (:cpu-readback 4)
      (:scanout 5)
      (:copy-src 6)
      (:copy-dst 7)))

  (defun gpumeta-derive-transition (sect state use)
    "Derive (values action-code next-state-code) for a compressible surface with capability flags present
     given section plist SECT, state code STATE (1..4), and consumer code USE (0..7)."
    (let ((samp-comp (getf sect :sample-compressed))
          (scan-comp (getf sect :scanout-compressed))
          (samp-fc   (gpumeta-action-code (getf sect :sample-fast-clear)))
          (crd-mode  (gpumeta-action-code (getf sect :compute-read-mode)))
          (cwr-mode  (gpumeta-action-code (getf sect :compute-write-mode)))
          (scan-fc   (gpumeta-action-code (getf sect :scanout-fast-clear)))
          (csrc-mode (gpumeta-action-code (getf sect :copy-src-mode)))
          (cpu-mode  (gpumeta-action-code (getf sect :cpu-readback-mode))))
      ;; State codes: 1=uncompressed, 2=compressed, 3=fast-cleared, 4=zbc-cleared
      (cond
        ((<= state 1)
         ;; Uncompressed (or invalid): never issue a resolve/decompress
         (values 0 state))
        ((= use 0)
         ;; :render-target -> ROP renders directly over fast-clear/ZBC/compressed; becomes compressed
         (values 0 2))
        ((= use 1)
         ;; :texture-sample
         (cond
           ((= state 2) ; :compressed
            (if samp-comp (values 0 2) (values 4 1)))
           (t ; :fast-cleared or :zbc-cleared
            (cond
              ((not samp-comp)
               (values (if (= samp-fc 3) 3 4) 1))
              ((= samp-fc 0) (values 0 state))           ; :direct (UBWC/ZBC/AFBC)
              ((= samp-fc 1) (values 1 state))           ; :color-update (RDNA DCC clear-color sync)
              ((= samp-fc 2) (values 2 2))               ; :partial-resolve (Intel CCS_E -> compressed)
              ((= samp-fc 3) (values 3 1))               ; :full-resolve -> uncompressed
              (t             (values 4 1))))))           ; :decompress -> uncompressed
        ((= use 2)
         ;; :compute-read
         (cond
           ((= state 2)
            (if (and samp-comp (member (getf sect :compute-read-mode) '(:none :direct :color-update :partial-resolve)))
                (values 0 2)
                (values (if (= crd-mode 3) 3 4) 1)))
           (t
            (case crd-mode
              (0 (values 0 state))
              (1 (values 1 state))
              (2 (values 2 2))
              (3 (values 3 1))
              (t (values 4 1))))))
        ((= use 3)
         ;; :compute-write -> unless backend explicitly supports direct compressed compute writes, decompress
         (if (= cwr-mode 0)
             (values 0 2)
             (values 4 1)))
        ((= use 4)
         ;; :cpu-readback -> always linear/uncompressed
         (values (if (= cpu-mode 3) 3 4) 1))
        ((= use 5)
         ;; :scanout
         (cond
           ((= state 2)
            (if scan-comp (values 0 2) (values 4 1)))
           (t
            (cond
              ((not scan-comp) (values (if (= scan-fc 3) 3 4) 1))
              ((= scan-fc 0) (values 0 state))
              ((= scan-fc 1) (values 1 state))
              ((= scan-fc 2) (values 2 2))
              ((= scan-fc 3) (values 3 1))
              (t             (values 4 1))))))
        ((= use 6)
         ;; :copy-src
         (cond
           ((= state 2)
            (if (member (getf sect :copy-src-mode) '(:none :direct :color-update :partial-resolve))
                (values 0 2)
                (values (if (= csrc-mode 3) 3 4) 1)))
           (t
            (case csrc-mode
              (0 (values 0 state))
              (1 (values 1 state))
              (2 (values 2 2))
              (3 (values 3 1))
              (t (values 4 1))))))
        (t
         ;; :copy-dst -> decompress prior compressed/fast-clear state before copy overwrite
         (values 4 1))))))

(defmacro define-gpu-state-profile (name &rest props)
  "Declare a raw GPU backend's hardware state groups, context-roll properties, and command-batching rules."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-gpu-state-profile ',name ',props)))

(defmacro define-gpu-meta-profile (name &rest props)
  "Declare a raw GPU backend's colour/depth compression and fast-clear metadata state-machine rules."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-gpu-meta-profile ',name ',props)))

;;; ---- Static-subset Data-Oriented runtime (C99-lowerable by ctil) ------------------------------------------

(defconstant +gs-max-groups+ 32)
(defconstant +gs-max-slots+ 128)
(defconstant +gs-max-batch-draws+ 64)

(defstruct (gpustate-profile-rt (:conc-name gsp-))
  (ngroups 0 :type u32)
  (nslots 0 :type u32)
  (roll-mask 0 :type u32)
  (clobber-ib-mask #xFFFFFFFF :type u32)
  (roll-fifo-depth 0 :type u32)
  (group-slot-base (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (group-slot-count (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (group-stall-cost (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (group-write-cost (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32))))

(defstruct (gpustate-shadow (:conc-name gss-))
  (valid-mask 0 :type u32)
  (dirty-mask 0 :type u32)
  (touched-mask 0 :type u32)
  (roll-pending 0 :type u32)
  (slot-valid (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (slot-dirty (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (hw-vals (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (pending-vals (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (writes-emitted 0 :type u32)
  (writes-saved 0 :type u32)
  (rolls-emitted 0 :type u32)
  (rolls-saved 0 :type u32)
  (draws-emitted 0 :type u32)
  (ib-resets 0 :type u32)
  (cost-emitted 0 :type u64)
  (cost-saved 0 :type u64))

(defun gpustate-shadow-init (sh)
  "Zero-allocation reset of all state-shadow masks, values, and performance counters."
  (declare (type gpustate-shadow sh))
  (setf (gss-valid-mask sh) 0
        (gss-dirty-mask sh) 0
        (gss-touched-mask sh) 0
        (gss-roll-pending sh) 0
        (gss-writes-emitted sh) 0
        (gss-writes-saved sh) 0
        (gss-rolls-emitted sh) 0
        (gss-rolls-saved sh) 0
        (gss-draws-emitted sh) 0
        (gss-ib-resets sh) 0
        (gss-cost-emitted sh) 0
        (gss-cost-saved sh) 0)
  (dotimes (w 4)
    (setf (aref (gss-slot-valid sh) w) 0
          (aref (gss-slot-dirty sh) w) 0))
  (dotimes (i 128)
    (setf (aref (gss-hw-vals sh) i) 0
          (aref (gss-pending-vals sh) i) 0))
  nil)

(defun gpustate-clobber-mask (sh pro mask)
  "Invalidate hardware shadow validity for every group bit set in MASK (e.g. external blit or compute clobber)."
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro) (type u32 mask))
  (let ((ng (gsp-ngroups pro))
        (inv (logand (lognot mask) #xFFFFFFFF)))
    (declare (type u32 ng inv))
    (setf (gss-valid-mask sh) (logand (gss-valid-mask sh) inv))
    (dotimes (g ng)
      (when (logbitp g mask)
        (let ((base (aref (gsp-group-slot-base pro) g))
              (cnt  (aref (gsp-group-slot-count pro) g)))
          (declare (type u32 base cnt))
          (dotimes (k cnt)
            (let* ((s (+ base k))
                   (w (ash s -5))
                   (b (ash 1 (logand s 31)))
                   (binv (logand (lognot b) #xFFFFFFFF)))
              (declare (type u32 s w b binv))
              (when (< s +gs-max-slots+)
                (setf (aref (gss-slot-valid sh) w)
                      (logand (aref (gss-slot-valid sh) w) binv)))))))))
  nil)

(defun gpustate-reset-ib (sh pro)
  "Reset shadowed validity at an IB / command-buffer boundary according to PRO's clobber-ib-mask."
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro))
  (gpustate-clobber-mask sh pro (gsp-clobber-ib-mask pro))
  (setf (gss-ib-resets sh) (+ (gss-ib-resets sh) 1))
  nil)

(defun gpustate-set-slot (sh pro group offset val)
  "Stage register word VAL at OFFSET inside state GROUP. Returns 1 if dirty (differs from committed hardware
   state or slot is invalid), 0 if deduplicated against the hardware shadow."
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro) (type u32 group offset val))
  (when (or (>= group +gs-max-groups+) (>= group (gsp-ngroups pro)))
    (return-from gpustate-set-slot 0))
  (let ((cnt (aref (gsp-group-slot-count pro) group)))
    (declare (type u32 cnt))
    (when (>= offset cnt)
      (return-from gpustate-set-slot 0))
    (let* ((s (+ (aref (gsp-group-slot-base pro) group) offset))
           (w (ash s -5))
           (b (ash 1 (logand s 31)))
           (gbit (ash 1 group))
           (wcost (aref (gsp-group-write-cost pro) group)))
      (declare (type u32 s w b gbit wcost))
      (when (>= s +gs-max-slots+)
        (return-from gpustate-set-slot 0))
      (setf (gss-touched-mask sh) (logior (gss-touched-mask sh) gbit))
      (setf (aref (gss-pending-vals sh) s) val)
      (if (and (/= (logand (aref (gss-slot-valid sh) w) b) 0)
               (= (aref (gss-hw-vals sh) s) val))
          (let ((binv (logand (lognot b) #xFFFFFFFF)))
            (declare (type u32 binv))
            (setf (aref (gss-slot-dirty sh) w) (logand (aref (gss-slot-dirty sh) w) binv)
                  (gss-writes-saved sh) (+ (gss-writes-saved sh) 1)
                  (gss-cost-saved sh) (+ (gss-cost-saved sh) wcost))
            0)
          (progn
            (setf (aref (gss-slot-dirty sh) w) (logior (aref (gss-slot-dirty sh) w) b)
                  (gss-dirty-mask sh) (logior (gss-dirty-mask sh) gbit))
            (when (/= (logand gbit (gsp-roll-mask pro)) 0)
              (setf (gss-roll-pending sh) 1))
            1)))))

(defun gpustate-set-group1 (sh pro group v0)
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro) (type u32 group v0))
  (gpustate-set-slot sh pro group 0 v0))

(defun gpustate-set-group2 (sh pro group v0 v1)
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro) (type u32 group v0 v1))
  (let ((d 0))
    (declare (type u32 d))
    (setq d (+ d (gpustate-set-slot sh pro group 0 v0)))
    (setq d (+ d (gpustate-set-slot sh pro group 1 v1)))
    d))

(defun gpustate-set-group4 (sh pro group v0 v1 v2 v3)
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro) (type u32 group v0 v1 v2 v3))
  (let ((d 0))
    (declare (type u32 d))
    (setq d (+ d (gpustate-set-slot sh pro group 0 v0)))
    (setq d (+ d (gpustate-set-slot sh pro group 1 v1)))
    (setq d (+ d (gpustate-set-slot sh pro group 2 v2)))
    (setq d (+ d (gpustate-set-slot sh pro group 3 v3)))
    d))

(defun gpustate-set-group (sh pro group vals count)
  "Stage COUNT words (up to 8) from VALS into state GROUP -> number of dirty words staged."
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro)
           (type u32 group count)
           (type (simple-array (unsigned-byte 32) (8)) vals))
  (let ((n (if (> count 8) 8 count))
        (dirty 0))
    (declare (type u32 n dirty))
    (dotimes (i n)
      (setq dirty (+ dirty (gpustate-set-slot sh pro group i (aref vals i)))))
    dirty))

(defun gpustate-emit-dirty (sh pro)
  "Commit all staged dirty state words to the hardware shadow, update write/roll emission and savings
   counters, clear dirty flags, and return the emitted dirty group bitmask (u32)."
  (declare (type gpustate-shadow sh) (type gpustate-profile-rt pro))
  (let ((ng (gsp-ngroups pro))
        (rmask (gsp-roll-mask pro))
        (emitted-groups 0)
        (max-emitted-stall 0)
        (max-saved-stall 0)
        (touched-roll 0))
    (declare (type u32 ng rmask emitted-groups max-emitted-stall max-saved-stall touched-roll))
    (dotimes (g ng)
      (let ((gbit (ash 1 g)))
        (declare (type u32 gbit))
        (when (/= (logand (gss-touched-mask sh) gbit) 0)
          (let ((base (aref (gsp-group-slot-base pro) g))
                (cnt  (aref (gsp-group-slot-count pro) g))
                (wcost (aref (gsp-group-write-cost pro) g))
                (scost (aref (gsp-group-stall-cost pro) g))
                (gdirty 0))
            (declare (type u32 base cnt wcost scost gdirty))
            (dotimes (k cnt)
              (let* ((s (+ base k))
                     (w (ash s -5))
                     (b (ash 1 (logand s 31))))
                (declare (type u32 s w b))
                (when (and (< s +gs-max-slots+)
                           (/= (logand (aref (gss-slot-dirty sh) w) b) 0))
                  (let ((binv (logand (lognot b) #xFFFFFFFF)))
                    (declare (type u32 binv))
                    (setf (aref (gss-hw-vals sh) s) (aref (gss-pending-vals sh) s)
                          (aref (gss-slot-valid sh) w) (logior (aref (gss-slot-valid sh) w) b)
                          (aref (gss-slot-dirty sh) w) (logand (aref (gss-slot-dirty sh) w) binv)
                          (gss-writes-emitted sh) (+ (gss-writes-emitted sh) 1)
                          (gss-cost-emitted sh) (+ (gss-cost-emitted sh) wcost))
                    (setq gdirty 1)))))
            (if (/= gdirty 0)
                (progn
                  (setq emitted-groups (logior emitted-groups gbit))
                  (setf (gss-valid-mask sh) (logior (gss-valid-mask sh) gbit))
                  (when (and (/= (logand gbit rmask) 0) (> scost max-emitted-stall))
                    (setq max-emitted-stall scost)))
                (when (/= (logand gbit rmask) 0)
                  (setq touched-roll 1)
                  (when (> scost max-saved-stall)
                    (setq max-saved-stall scost))))))))
    (if (/= (logand emitted-groups rmask) 0)
        (setf (gss-rolls-emitted sh) (+ (gss-rolls-emitted sh) 1)
              (gss-cost-emitted sh) (+ (gss-cost-emitted sh) max-emitted-stall))
        (when (/= touched-roll 0)
          (setf (gss-rolls-saved sh) (+ (gss-rolls-saved sh) 1)
                (gss-cost-saved sh) (+ (gss-cost-saved sh) max-saved-stall))))
    (setf (gss-dirty-mask sh) 0
          (gss-touched-mask sh) 0
          (gss-roll-pending sh) 0
          (gss-draws-emitted sh) (+ (gss-draws-emitted sh) 1))
    emitted-groups))

(defun gpustate-rolls-saved (sh)
  (declare (type gpustate-shadow sh))
  (gss-rolls-saved sh))

(defun gpustate-writes-saved (sh)
  (declare (type gpustate-shadow sh))
  (gss-writes-saved sh))

(defun gpustate-rolls-emitted (sh)
  (declare (type gpustate-shadow sh))
  (gss-rolls-emitted sh))

(defun gpustate-writes-emitted (sh)
  (declare (type gpustate-shadow sh))
  (gss-writes-emitted sh))

;;; ---- Runtime Data-Oriented hazard-safe draw-batch state grouper (C99-lowerable) ---------------------------

(defstruct (gpustate-batch (:conc-name gsb-))
  (ndraws 0 :type u32)
  (state-key (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (read-mask (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (write-mask (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (barrier (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (order (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (scheduled (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (transitions-before 0 :type u32)
  (transitions-after 0 :type u32))

(defun gpustate-batch-reset (b)
  (declare (type gpustate-batch b))
  (setf (gsb-ndraws b) 0
        (gsb-transitions-before b) 0
        (gsb-transitions-after b) 0)
  nil)

(defun gpustate-batch-add-draw (b state-key read-mask write-mask barrier)
  "Append a draw with rolling-state key STATE-KEY, 32-bit resource READ-MASK/WRITE-MASK, and BARRIER flag
   (1 = cannot cross). Returns 0-based draw index, or #xFFFFFFFF if full."
  (declare (type gpustate-batch b) (type u32 state-key read-mask write-mask) (type u8 barrier))
  (let ((i (gsb-ndraws b)))
    (declare (type u32 i))
    (when (>= i +gs-max-batch-draws+)
      (return-from gpustate-batch-add-draw #xFFFFFFFF))
    (setf (aref (gsb-state-key b) i) state-key
          (aref (gsb-read-mask b) i) read-mask
          (aref (gsb-write-mask b) i) write-mask
          (aref (gsb-barrier b) i) barrier
          (aref (gsb-order b) i) i
          (aref (gsb-scheduled b) i) 0
          (gsb-ndraws b) (1+ i))
    i))

(defun gpustate-batch-order (b)
  "Zero-allocation hazard-safe draw-batch state grouping: writes reordered draw indices into (gsb-order b),
   records transitions-before and transitions-after, and returns context-roll transitions saved (u32)."
  (declare (type gpustate-batch b))
  (let ((n (gsb-ndraws b))
        (t-before 0)
        (t-after 0)
        (cur-key 0)
        (has-cur 0))
    (declare (type u32 n t-before t-after cur-key) (type u8 has-cur))
    (dotimes (i n)
      (setf (aref (gsb-scheduled b) i) 0)
      (when (and (> i 0) (/= (aref (gsb-state-key b) i) (aref (gsb-state-key b) (1- i))))
        (setq t-before (1+ t-before))))
    (setf (gsb-transitions-before b) t-before)
    (dotimes (step n)
      (let ((best #xFFFFFFFF)
            (best-match 0))
        (declare (type u32 best) (type u8 best-match))
        (dotimes (i n)
          (when (= (aref (gsb-scheduled b) i) 0)
            (let ((blocked 0)
                  (ri (aref (gsb-read-mask b) i))
                  (wi (aref (gsb-write-mask b) i))
                  (bi (aref (gsb-barrier b) i)))
              (declare (type u8 blocked bi) (type u32 ri wi))
              (dotimes (j i)
                (when (= (aref (gsb-scheduled b) j) 0)
                  (let ((rj (aref (gsb-read-mask b) j))
                        (wj (aref (gsb-write-mask b) j))
                        (bj (aref (gsb-barrier b) j)))
                    (declare (type u32 rj wj) (type u8 bj))
                    (when (or (/= bi 0) (/= bj 0)
                              (/= (logand wj ri) 0)
                              (/= (logand wj wi) 0)
                              (/= (logand rj wi) 0))
                      (setq blocked 1)))))
              (when (= blocked 0)
                (let ((m (if (and (/= has-cur 0) (= (aref (gsb-state-key b) i) cur-key)) 1 0)))
                  (declare (type u8 m))
                  (when (or (= best #xFFFFFFFF) (> m best-match))
                    (setq best i best-match m)))))))
        (when (< best n)
          (setf (aref (gsb-scheduled b) best) 1
                (aref (gsb-order b) step) best)
          (when (and (/= has-cur 0) (/= (aref (gsb-state-key b) best) cur-key))
            (setq t-after (1+ t-after)))
          (setq cur-key (aref (gsb-state-key b) best)
                has-cur 1))))
    (setf (gsb-transitions-after b) t-after)
    (if (>= t-before t-after) (- t-before t-after) 0)))

(defmacro define-gpustate-rt-profile (fn-name profile)
  "Generate a static-subset C99-lowerable initializer (FN-NAME PRO) baking declarative state PROFILE
   into a GPUSTATE-PROFILE-RT struct with zero runtime dispatch."
  (let* ((p (gpu-state-profile profile))
         (groups (getf p :groups))
         (ng (getf p :ngroups))
         (ns (getf p :nslots))
         (rdepth (getf p :context-roll-depth))
         (roll-mask 0)
         (cib-mask 0)
         (forms nil))
    (dolist (g groups)
      (let* ((gm (cdr g))
             (id (getf gm :id))
             (bit (ash 1 id)))
        (when (getf gm :rolls-context)
          (setq roll-mask (logior roll-mask bit)))
        (when (getf gm :clobber-on-ib)
          (setq cib-mask (logior cib-mask bit)))
        (push `(setf (aref (gsp-group-slot-base pro) ,id) ,(getf gm :slot-base)
                     (aref (gsp-group-slot-count pro) ,id) ,(getf gm :slots)
                     (aref (gsp-group-stall-cost pro) ,id) ,(getf gm :stall-cost)
                     (aref (gsp-group-write-cost pro) ,id) ,(getf gm :write-cost))
              forms)))
    `(defun ,fn-name (pro)
       (declare (type gpustate-profile-rt pro))
       (setf (gsp-ngroups pro) ,ng
             (gsp-nslots pro) ,ns
             (gsp-roll-mask pro) ,roll-mask
             (gsp-clobber-ib-mask pro) ,cib-mask
             (gsp-roll-fifo-depth pro) ,rdepth)
       ,@(nreverse forms)
       pro)))

;;; ---- Fast-Clear & Compression Metadata State Machine (Data-Oriented, C99-lowerable) -----------------------

(defconstant +gm-max-surfaces+ 130)
(defconstant +gm-max-zbc+ 16)

;; Surface metadata state codes (0 = invalid/empty slot)
(defconstant +gm-state-invalid+ 0)
(defconstant +gm-state-uncompressed+ 1)
(defconstant +gm-state-compressed+ 2)
(defconstant +gm-state-fast-cleared+ 3)
(defconstant +gm-state-zbc-cleared+ 4)

;; Consumer use codes
(defconstant +gm-use-render-target+ 0)
(defconstant +gm-use-texture-sample+ 1)
(defconstant +gm-use-compute-read+ 2)
(defconstant +gm-use-compute-write+ 3)
(defconstant +gm-use-cpu-readback+ 4)
(defconstant +gm-use-scanout+ 5)
(defconstant +gm-use-copy-src+ 6)
(defconstant +gm-use-copy-dst+ 7)

;; Returned transition / clear decision action codes
(defconstant +gm-act-none+ 0)
(defconstant +gm-act-fast-clear-color-update+ 1)
(defconstant +gm-act-partial-resolve+ 2)
(defconstant +gm-act-full-resolve+ 3)
(defconstant +gm-act-decompress+ 4)
(defconstant +gm-act-fallback-clear+ 5)
(defconstant +gm-act-meta-fast-clear+ 6)

;; Clear-value restriction modes
(defconstant +gm-cc-none+ 0)
(defconstant +gm-cc-zero-one-only+ 1)
(defconstant +gm-cc-arbitrary+ 2)
(defconstant +gm-cc-zbc-table+ 3)
(defconstant +gm-cc-tile-clear+ 4)

;; Per-surface capability flags
(defconstant +gm-flag-depth+ #x01)
(defconstant +gm-flag-compressible+ #x02)
(defconstant +gm-flag-sample-comp+ #x04)
(defconstant +gm-flag-scanout-comp+ #x08)
(defconstant +gm-flag-linear+ #x10)

(defstruct (gpumeta-profile-rt (:conc-name gmp-))
  (color-cc-mode 0 :type u32)
  (depth-cc-mode 0 :type u32)
  (color-zbc-slots 0 :type u32)
  (depth-zbc-slots 0 :type u32)
  (color-sample-comp 0 :type u8)
  (depth-sample-comp 0 :type u8)
  (color-scanout-comp 0 :type u8)
  ;; 2 kinds (0=color, 1=depth) * 5 states (0..4) * 8 uses (0..7) = 80 entries
  (trans-action (make-array 80 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (80)))
  (trans-next (make-array 80 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (80)))
  ;; Costs per kind (0=color, 1=depth): fast-clear, full-clear; resolve costs indexed by action (0..4)
  (fast-clear-cost (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2)))
  (full-clear-cost (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2)))
  (resolve-cost (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (10))))

(defstruct (gpumeta-table (:conc-name gmt-))
  (state (make-array 130 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (130)))
  (flags (make-array 130 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (130)))
  (clear-r (make-array 130 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (130)))
  (clear-g (make-array 130 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (130)))
  (clear-b (make-array 130 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (130)))
  (clear-a (make-array 130 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (130)))
  (clear-dirty (make-array 130 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (130)))
  (zbc-idx (make-array 130 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (130)))
  ;; Global ZBC clear table (16 color entries + 16 depth entries)
  (zbc-count 0 :type u32)
  (zbc-r (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (zbc-g (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (zbc-b (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (zbc-a (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (zbc-depth-count 0 :type u32)
  (zbc-depth-val (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  ;; Telemetry counters
  (fast-clears 0 :type u32)
  (fallback-clears 0 :type u32)
  (resolves-partial 0 :type u32)
  (resolves-full 0 :type u32)
  (decompresses 0 :type u32)
  (elided-resolves 0 :type u32)
  (zbc-hits 0 :type u32)
  (zbc-misses 0 :type u32)
  (cost-emitted 0 :type u64)
  (cost-saved 0 :type u64))

(defun gpumeta-table-init (tbl)
  (declare (type gpumeta-table tbl))
  (setf (gmt-zbc-count tbl) 0
        (gmt-zbc-depth-count tbl) 0
        (gmt-fast-clears tbl) 0
        (gmt-fallback-clears tbl) 0
        (gmt-resolves-partial tbl) 0
        (gmt-resolves-full tbl) 0
        (gmt-decompresses tbl) 0
        (gmt-elided-resolves tbl) 0
        (gmt-zbc-hits tbl) 0
        (gmt-zbc-misses tbl) 0
        (gmt-cost-emitted tbl) 0
        (gmt-cost-saved tbl) 0)
  (dotimes (i +gm-max-surfaces+)
    (setf (aref (gmt-state tbl) i) +gm-state-invalid+
          (aref (gmt-flags tbl) i) 0
          (aref (gmt-clear-r tbl) i) 0
          (aref (gmt-clear-g tbl) i) 0
          (aref (gmt-clear-b tbl) i) 0
          (aref (gmt-clear-a tbl) i) 0
          (aref (gmt-clear-dirty tbl) i) 0
          (aref (gmt-zbc-idx tbl) i) 0))
  (dotimes (z 16)
    (setf (aref (gmt-zbc-r tbl) z) 0
          (aref (gmt-zbc-g tbl) z) 0
          (aref (gmt-zbc-b tbl) z) 0
          (aref (gmt-zbc-a tbl) z) 0
          (aref (gmt-zbc-depth-val tbl) z) 0))
  nil)

(defun gpumeta-register (tbl surf-id flags)
  "Register surface handle SURF-ID (1..63; 0 is invalid) with capability FLAGS.
   Returns initial metadata state (u32), or 0 if SURF-ID is out of range."
  (declare (type gpumeta-table tbl) (type u32 surf-id flags))
  (when (or (= surf-id 0) (>= surf-id +gm-max-surfaces+))
    (return-from gpumeta-register 0))
  (let ((init-st (if (and (/= (logand flags +gm-flag-compressible+) 0)
                          (= (logand flags +gm-flag-linear+) 0))
                     +gm-state-compressed+
                     +gm-state-uncompressed+)))
    (declare (type u8 init-st))
    (setf (aref (gmt-state tbl) surf-id) init-st
          (aref (gmt-flags tbl) surf-id) flags
          (aref (gmt-clear-r tbl) surf-id) 0
          (aref (gmt-clear-g tbl) surf-id) 0
          (aref (gmt-clear-b tbl) surf-id) 0
          (aref (gmt-clear-a tbl) surf-id) 0
          (aref (gmt-clear-dirty tbl) surf-id) 0
          (aref (gmt-zbc-idx tbl) surf-id) 0)
    init-st))

(defun gpumeta-unregister (tbl surf-id)
  (declare (type gpumeta-table tbl) (type u32 surf-id))
  (when (and (/= surf-id 0) (< surf-id +gm-max-surfaces+))
    (setf (aref (gmt-state tbl) surf-id) +gm-state-invalid+
          (aref (gmt-flags tbl) surf-id) 0
          (aref (gmt-clear-dirty tbl) surf-id) 0
          (aref (gmt-zbc-idx tbl) surf-id) 0))
  nil)

(defun gpumeta-state (tbl surf-id)
  (declare (type gpumeta-table tbl) (type u32 surf-id))
  (if (and (/= surf-id 0) (< surf-id +gm-max-surfaces+))
      (aref (gmt-state tbl) surf-id)
      +gm-state-invalid+))

(defun gpumeta-f32-zero-or-one-p (bits)
  "1 when IEEE 754 single-float bit pattern BITS is +0.0, -0.0, or +1.0, else 0."
  (declare (type u32 bits))
  (case bits
    ((#x00000000 #x80000000 #x3F800000) 1)
    (t 0)))

(defun gpumeta-zbc-lookup-or-alloc (tbl is-depth r g b a max-slots)
  "Look up or allocate a 1-based ZBC clear-table slot (1..MAX-SLOTS). Returns 0 when table is full (miss)."
  (declare (type gpumeta-table tbl) (type u32 is-depth r g b a max-slots))
  (let ((lim (if (> max-slots +gm-max-zbc+) +gm-max-zbc+ max-slots)))
    (declare (type u32 lim))
    (when (= lim 0)
      (return-from gpumeta-zbc-lookup-or-alloc 0))
    (if (/= is-depth 0)
        (let ((cnt (gmt-zbc-depth-count tbl)))
          (declare (type u32 cnt))
          (dotimes (i cnt)
            (when (= (aref (gmt-zbc-depth-val tbl) i) r)
              (setf (gmt-zbc-hits tbl) (+ (gmt-zbc-hits tbl) 1))
              (return-from gpumeta-zbc-lookup-or-alloc (1+ i))))
          (when (< cnt lim)
            (setf (aref (gmt-zbc-depth-val tbl) cnt) r
                  (gmt-zbc-depth-count tbl) (1+ cnt))
            (return-from gpumeta-zbc-lookup-or-alloc (1+ cnt)))
          (setf (gmt-zbc-misses tbl) (+ (gmt-zbc-misses tbl) 1))
          0)
        (let ((cnt (gmt-zbc-count tbl)))
          (declare (type u32 cnt))
          (dotimes (i cnt)
            (when (and (= (aref (gmt-zbc-r tbl) i) r)
                       (= (aref (gmt-zbc-g tbl) i) g)
                       (= (aref (gmt-zbc-b tbl) i) b)
                       (= (aref (gmt-zbc-a tbl) i) a))
              (setf (gmt-zbc-hits tbl) (+ (gmt-zbc-hits tbl) 1))
              (return-from gpumeta-zbc-lookup-or-alloc (1+ i))))
          (when (< cnt lim)
            (setf (aref (gmt-zbc-r tbl) cnt) r
                  (aref (gmt-zbc-g tbl) cnt) g
                  (aref (gmt-zbc-b tbl) cnt) b
                  (aref (gmt-zbc-a tbl) cnt) a
                  (gmt-zbc-count tbl) (1+ cnt))
            (return-from gpumeta-zbc-lookup-or-alloc (1+ cnt)))
          (setf (gmt-zbc-misses tbl) (+ (gmt-zbc-misses tbl) 1))
          0))))

(defun gpumeta-on-clear (tbl pro surf-id r g b a full-rect)
  "Decide declaratively whether clearing SURF-ID with bit values (R,G,B,A) (or depth=R) and FULL-RECT (1/0)
   is a zero-bandwidth metadata fast-clear (+GM-ACT-META-FAST-CLEAR+) or must fall back to a full shader/BLT
   clear (+GM-ACT-FALLBACK-CLEAR+). Updates surface metadata state and telemetry counters."
  (declare (type gpumeta-table tbl) (type gpumeta-profile-rt pro)
           (type u32 surf-id r g b a full-rect))
  (when (or (= surf-id 0) (>= surf-id +gm-max-surfaces+)
            (= (aref (gmt-state tbl) surf-id) +gm-state-invalid+))
    (return-from gpumeta-on-clear +gm-act-fallback-clear+))
  (let* ((flags (aref (gmt-flags tbl) surf-id))
         (is-depth (if (/= (logand flags +gm-flag-depth+) 0) 1 0))
         (comp (if (and (/= (logand flags +gm-flag-compressible+) 0)
                        (= (logand flags +gm-flag-linear+) 0))
                   1 0))
         (cc-mode (if (/= is-depth 0) (gmp-depth-cc-mode pro) (gmp-color-cc-mode pro)))
         (zbc-max (if (/= is-depth 0) (gmp-depth-zbc-slots pro) (gmp-color-zbc-slots pro)))
         (fc-cost (aref (gmp-fast-clear-cost pro) is-depth))
         (full-cost (aref (gmp-full-clear-cost pro) is-depth))
         (can-fast 0)
         (new-state +gm-state-fast-cleared+)
         (zslot 0))
    (declare (type u32 flags is-depth comp cc-mode zbc-max fc-cost full-cost zslot)
             (type u8 can-fast new-state))
    (when (and (/= full-rect 0) (/= comp 0))
      (cond
        ((= cc-mode +gm-cc-zero-one-only+)
         (if (/= is-depth 0)
             (when (/= (gpumeta-f32-zero-or-one-p r) 0)
               (setq can-fast 1))
             (when (and (/= (gpumeta-f32-zero-or-one-p r) 0)
                        (/= (gpumeta-f32-zero-or-one-p g) 0)
                        (/= (gpumeta-f32-zero-or-one-p b) 0)
                        (/= (gpumeta-f32-zero-or-one-p a) 0))
               (setq can-fast 1))))
        ((or (= cc-mode +gm-cc-arbitrary+) (= cc-mode +gm-cc-tile-clear+))
         (setq can-fast 1))
        ((= cc-mode +gm-cc-zbc-table+)
         (setq zslot (gpumeta-zbc-lookup-or-alloc tbl is-depth r g b a zbc-max))
         (when (> zslot 0)
           (setq can-fast 1 new-state +gm-state-zbc-cleared+)))))
    (if (/= can-fast 0)
        (progn
          (setf (aref (gmt-state tbl) surf-id) new-state
                (aref (gmt-clear-r tbl) surf-id) r
                (aref (gmt-clear-g tbl) surf-id) g
                (aref (gmt-clear-b tbl) surf-id) b
                (aref (gmt-clear-a tbl) surf-id) a
                (aref (gmt-clear-dirty tbl) surf-id) 1
                (aref (gmt-zbc-idx tbl) surf-id) (logand zslot #xFF)
                (gmt-fast-clears tbl) (+ (gmt-fast-clears tbl) 1)
                (gmt-cost-emitted tbl) (+ (gmt-cost-emitted tbl) fc-cost))
          (when (> full-cost fc-cost)
            (setf (gmt-cost-saved tbl) (+ (gmt-cost-saved tbl) (- full-cost fc-cost))))
          +gm-act-meta-fast-clear+)
        (let ((st (aref (gmt-state tbl) surf-id)))
          (declare (type u8 st))
          ;; Fallback clear materializes clear pixels; surface is no longer in fast-clear/ZBC state.
          (when (or (= st +gm-state-fast-cleared+) (= st +gm-state-zbc-cleared+))
            (setf (aref (gmt-state tbl) surf-id)
                  (if (/= comp 0) +gm-state-compressed+ +gm-state-uncompressed+)))
          (setf (aref (gmt-clear-dirty tbl) surf-id) 0
                (aref (gmt-zbc-idx tbl) surf-id) 0
                (gmt-fallback-clears tbl) (+ (gmt-fallback-clears tbl) 1)
                (gmt-cost-emitted tbl) (+ (gmt-cost-emitted tbl) full-cost))
          +gm-act-fallback-clear+))))

(defun gpumeta-on-use (tbl pro surf-id use)
  "Compute the minimal metadata transition action for SURF-ID before consumer USE (+GM-USE-*+).
   Returns an action code (+GM-ACT-NONE+, +GM-ACT-FAST-CLEAR-COLOR-UPDATE+, +GM-ACT-PARTIAL-RESOLVE+,
   +GM-ACT-FULL-RESOLVE+, or +GM-ACT-DECOMPRESS+) and advances the surface's metadata state."
  (declare (type gpumeta-table tbl) (type gpumeta-profile-rt pro) (type u32 surf-id use))
  (when (or (= surf-id 0) (>= surf-id +gm-max-surfaces+) (>= use 8))
    (return-from gpumeta-on-use +gm-act-none+))
  (let ((st (aref (gmt-state tbl) surf-id)))
    (declare (type u8 st))
    (when (<= st +gm-state-uncompressed+)
      (return-from gpumeta-on-use +gm-act-none+))
    (let* ((flags (aref (gmt-flags tbl) surf-id))
           (is-depth (if (/= (logand flags +gm-flag-depth+) 0) 1 0))
           (idx (+ (* is-depth 40) (* st 8) use))
           (act (aref (gmp-trans-action pro) idx))
           (nxt (aref (gmp-trans-next pro) idx))
           (cdirty (aref (gmt-clear-dirty tbl) surf-id)))
      (declare (type u32 flags is-depth idx) (type u8 act nxt cdirty))
      ;; Per-surface format/modifier capability overrides:
      ;; 1. Texture sampling a format that does NOT support compressed sampling -> decompress to uncompressed
      (when (and (= use +gm-use-texture-sample+)
                 (= (logand flags +gm-flag-sample-comp+) 0))
        (setq act +gm-act-decompress+ nxt +gm-state-uncompressed+))
      ;; 2. Scanout without a compressed display modifier (e.g. non-DCC/non-UBWC/non-CCS) -> decompress
      (when (and (= use +gm-use-scanout+)
                 (= (logand flags +gm-flag-scanout-comp+) 0))
        (setq act +gm-act-decompress+ nxt +gm-state-uncompressed+))
      ;; 3. Fast-clear color-register sync is only needed once while clear-dirty is 1
      (when (and (= act +gm-act-fast-clear-color-update+) (= cdirty 0))
        (setq act +gm-act-none+))
      ;; Advance state & clear-dirty flag
      (setf (aref (gmt-state tbl) surf-id) nxt)
      (when (or (= act +gm-act-fast-clear-color-update+)
                (= act +gm-act-partial-resolve+)
                (= act +gm-act-full-resolve+)
                (= act +gm-act-decompress+)
                (= nxt +gm-state-uncompressed+)
                (= nxt +gm-state-compressed+))
        (setf (aref (gmt-clear-dirty tbl) surf-id) 0))
      (when (= nxt +gm-state-uncompressed+)
        (setf (aref (gmt-zbc-idx tbl) surf-id) 0))
      ;; Telemetry accounting
      (let ((rcost (aref (gmp-resolve-cost pro) (+ (* is-depth 5) act)))
            (dcost (aref (gmp-resolve-cost pro) (+ (* is-depth 5) +gm-act-decompress+))))
        (declare (type u32 rcost dcost))
        (cond
          ((= act +gm-act-none+)
           (setf (gmt-elided-resolves tbl) (+ (gmt-elided-resolves tbl) 1))
           (when (/= use +gm-use-render-target+)
             (setf (gmt-cost-saved tbl) (+ (gmt-cost-saved tbl) dcost))))
          ((= act +gm-act-fast-clear-color-update+)
           (setf (gmt-cost-emitted tbl) (+ (gmt-cost-emitted tbl) rcost))
           (when (> dcost rcost)
             (setf (gmt-cost-saved tbl) (+ (gmt-cost-saved tbl) (- dcost rcost)))))
          ((= act +gm-act-partial-resolve+)
           (setf (gmt-resolves-partial tbl) (+ (gmt-resolves-partial tbl) 1)
                 (gmt-cost-emitted tbl) (+ (gmt-cost-emitted tbl) rcost))
           (when (> dcost rcost)
             (setf (gmt-cost-saved tbl) (+ (gmt-cost-saved tbl) (- dcost rcost)))))
          ((= act +gm-act-full-resolve+)
           (setf (gmt-resolves-full tbl) (+ (gmt-resolves-full tbl) 1)
                 (gmt-cost-emitted tbl) (+ (gmt-cost-emitted tbl) rcost)))
          ((= act +gm-act-decompress+)
           (setf (gmt-decompresses tbl) (+ (gmt-decompresses tbl) 1)
                 (gmt-cost-emitted tbl) (+ (gmt-cost-emitted tbl) rcost)))))
      act)))

(defmacro define-gpumeta-rt-profile (fn-name profile)
  "Generate a static-subset C99-lowerable initializer (FN-NAME PRO) baking declarative metadata PROFILE
   into a GPUMETA-PROFILE-RT lookup table."
  (let* ((p (gpu-meta-profile profile))
         (cm (getf p :color-meta))
         (dm (getf p :depth-meta))
         (forms nil))
    (push `(setf (gmp-color-cc-mode pro) ,(gpumeta-cc-mode-code (getf cm :clear-mode))
                 (gmp-depth-cc-mode pro) ,(gpumeta-cc-mode-code (getf dm :clear-mode))
                 (gmp-color-zbc-slots pro) ,(getf cm :zbc-slots)
                 (gmp-depth-zbc-slots pro) ,(getf dm :zbc-slots)
                 (gmp-color-sample-comp pro) ,(if (getf cm :sample-compressed) 1 0)
                 (gmp-depth-sample-comp pro) ,(if (getf dm :sample-compressed) 1 0)
                 (gmp-color-scanout-comp pro) ,(if (getf cm :scanout-compressed) 1 0)
                 (aref (gmp-fast-clear-cost pro) 0) ,(getf cm :fast-clear-cost)
                 (aref (gmp-fast-clear-cost pro) 1) ,(getf dm :fast-clear-cost)
                 (aref (gmp-full-clear-cost pro) 0) ,(getf cm :full-clear-cost)
                 (aref (gmp-full-clear-cost pro) 1) ,(getf dm :full-clear-cost)
                 (aref (gmp-resolve-cost pro) 0) 0
                 (aref (gmp-resolve-cost pro) 1) 8
                 (aref (gmp-resolve-cost pro) 2) ,(getf cm :partial-resolve-cost)
                 (aref (gmp-resolve-cost pro) 3) ,(getf cm :full-resolve-cost)
                 (aref (gmp-resolve-cost pro) 4) ,(getf cm :decompress-cost)
                 (aref (gmp-resolve-cost pro) 5) 0
                 (aref (gmp-resolve-cost pro) 6) 8
                 (aref (gmp-resolve-cost pro) 7) ,(getf dm :partial-resolve-cost)
                 (aref (gmp-resolve-cost pro) 8) ,(getf dm :full-resolve-cost)
                 (aref (gmp-resolve-cost pro) 9) ,(getf dm :decompress-cost))
          forms)
    (loop for kind from 0 to 1
          for sect in (list cm dm) do
      (loop for st from 0 to 4 do
        (loop for u from 0 to 7 do
          (multiple-value-bind (act nxt) (gpumeta-derive-transition sect st u)
            (let ((idx (+ (* kind 40) (* st 8) u)))
              (push `(setf (aref (gmp-trans-action pro) ,idx) ,act
                           (aref (gmp-trans-next pro) ,idx) ,nxt)
                    forms))))))
    `(defun ,fn-name (pro)
       (declare (type gpumeta-profile-rt pro))
       ,@(nreverse forms)
       pro)))

;;; ---- Compile-time Lisp metadata tracker & bounded soundness verifier --------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun gpumeta-build-rt-profile-ct (profile)
    "Instantiate a GPUMETA-PROFILE-RT in Lisp from declarative PROFILE (for compile-time verification/tools)."
    (let* ((p (gpu-meta-profile profile))
           (cm (getf p :color-meta))
           (dm (getf p :depth-meta))
           (pro (make-gpumeta-profile-rt)))
      (setf (gmp-color-cc-mode pro) (gpumeta-cc-mode-code (getf cm :clear-mode))
            (gmp-depth-cc-mode pro) (gpumeta-cc-mode-code (getf dm :clear-mode))
            (gmp-color-zbc-slots pro) (getf cm :zbc-slots)
            (gmp-depth-zbc-slots pro) (getf dm :zbc-slots)
            (gmp-color-sample-comp pro) (if (getf cm :sample-compressed) 1 0)
            (gmp-depth-sample-comp pro) (if (getf dm :sample-compressed) 1 0)
            (gmp-color-scanout-comp pro) (if (getf cm :scanout-compressed) 1 0)
            (aref (gmp-fast-clear-cost pro) 0) (getf cm :fast-clear-cost)
            (aref (gmp-fast-clear-cost pro) 1) (getf dm :fast-clear-cost)
            (aref (gmp-full-clear-cost pro) 0) (getf cm :full-clear-cost)
            (aref (gmp-full-clear-cost pro) 1) (getf dm :full-clear-cost)
            (aref (gmp-resolve-cost pro) 0) 0
            (aref (gmp-resolve-cost pro) 1) 8
            (aref (gmp-resolve-cost pro) 2) (getf cm :partial-resolve-cost)
            (aref (gmp-resolve-cost pro) 3) (getf cm :full-resolve-cost)
            (aref (gmp-resolve-cost pro) 4) (getf cm :decompress-cost)
            (aref (gmp-resolve-cost pro) 5) 0
            (aref (gmp-resolve-cost pro) 6) 8
            (aref (gmp-resolve-cost pro) 7) (getf dm :partial-resolve-cost)
            (aref (gmp-resolve-cost pro) 8) (getf dm :full-resolve-cost)
            (aref (gmp-resolve-cost pro) 9) (getf dm :decompress-cost))
      (loop for kind from 0 to 1
            for sect in (list cm dm) do
        (loop for st from 0 to 4 do
          (loop for u from 0 to 7 do
            (multiple-value-bind (act nxt) (gpumeta-derive-transition sect st u)
              (let ((idx (+ (* kind 40) (* st 8) u)))
                (setf (aref (gmp-trans-action pro) idx) act
                      (aref (gmp-trans-next pro) idx) nxt))))))
      pro))

  (defun gpu-meta-tracker (profile)
    "Create a ready-to-use Lisp-side (values gpumeta-table gpumeta-profile-rt) pair for PROFILE."
    (let ((tbl (make-gpumeta-table))
          (pro (gpumeta-build-rt-profile-ct profile)))
      (gpumeta-table-init tbl)
      (values tbl pro)))

  (defun gpumeta-consumer-safe-p (sect flags state clear-dirty use)
    "Independent hardware-contract oracle: T iff a surface in STATE/CLEAR-DIRTY with FLAGS is legal to be
     observed by consumer USE without further resolve/decompress under SECT."
    (let ((samp-comp (and (getf sect :sample-compressed)
                          (/= (logand flags +gm-flag-sample-comp+) 0)))
          (scan-comp (and (getf sect :scanout-compressed)
                          (/= (logand flags +gm-flag-scanout-comp+) 0))))
      (cond
        ((<= state +gm-state-uncompressed+) t)
        ((= use +gm-use-render-target+)
         (= state +gm-state-compressed+))
        ((= use +gm-use-cpu-readback+)
         (= state +gm-state-uncompressed+))
        ((= use +gm-use-copy-dst+)
         (= state +gm-state-uncompressed+))
        ((= use +gm-use-compute-write+)
         (if (eq (getf sect :compute-write-mode) :direct)
             (= state +gm-state-compressed+)
             (= state +gm-state-uncompressed+)))
        ((= use +gm-use-texture-sample+)
         (cond
           ((not samp-comp) (= state +gm-state-uncompressed+))
           ((= state +gm-state-compressed+) t)
           ((or (= state +gm-state-fast-cleared+) (= state +gm-state-zbc-cleared+))
            (let ((m (getf sect :sample-fast-clear)))
              (or (member m '(:direct :none))
                  (and (eq m :color-update) (= clear-dirty 0)))))
           (t nil)))
        ((= use +gm-use-scanout+)
         (cond
           ((not scan-comp) (= state +gm-state-uncompressed+))
           ((= state +gm-state-compressed+) t)
           ((or (= state +gm-state-fast-cleared+) (= state +gm-state-zbc-cleared+))
            (let ((m (getf sect :scanout-fast-clear)))
              (or (member m '(:direct :none))
                  (and (eq m :color-update) (= clear-dirty 0)))))
           (t nil)))
        ((= use +gm-use-compute-read+)
         (cond
           ((= state +gm-state-compressed+)
            (and (getf sect :sample-compressed)
                 (member (getf sect :compute-read-mode) '(:direct :none :color-update :partial-resolve))))
           ((or (= state +gm-state-fast-cleared+) (= state +gm-state-zbc-cleared+))
            (let ((m (getf sect :compute-read-mode)))
              (or (member m '(:direct :none))
                  (and (eq m :color-update) (= clear-dirty 0)))))
           (t nil)))
        ((= use +gm-use-copy-src+)
         (cond
           ((= state +gm-state-compressed+)
            (member (getf sect :copy-src-mode) '(:direct :none :color-update :partial-resolve)))
           ((or (= state +gm-state-fast-cleared+) (= state +gm-state-zbc-cleared+))
            (let ((m (getf sect :copy-src-mode)))
              (or (member m '(:direct :none))
                  (and (eq m :color-update) (= clear-dirty 0)))))
           (t nil)))
        (t nil))))

  (defun gpumeta-verify (profile &key (depth 3))
    "Bounded exhaustive soundness verifier for PROFILE: explores every combination of surface capability
     flags (color/depth, compressible/linear, sample-comp, scanout-comp) and every reachable sequence of
     clears (0/1, arbitrary, partial) and consumer uses up to DEPTH. Proves:
       1. No consumer ever reads stale, unresolved, or incompatible compressed/fast-clear metadata.
       2. No redundant resolve/decompress is ever issued on an already-uncompressed surface.
       3. Repeating any read-only consumer twice in a row always yields +GM-ACT-NONE+ on the second use.
       4. Partial clears never leave a surface falsely marked fast-cleared/ZBC-cleared."
    (let* ((p (gpu-meta-profile profile))
           (cm (getf p :color-meta))
           (dm (getf p :depth-meta))
           (pro (gpumeta-build-rt-profile-ct profile))
           (flag-configs
             (list 0
                   +gm-flag-compressible+
                   (logior +gm-flag-compressible+ +gm-flag-sample-comp+)
                   (logior +gm-flag-compressible+ +gm-flag-scanout-comp+)
                   (logior +gm-flag-compressible+ +gm-flag-sample-comp+ +gm-flag-scanout-comp+)
                   (logior +gm-flag-compressible+ +gm-flag-linear+)
                   +gm-flag-depth+
                   (logior +gm-flag-depth+ +gm-flag-compressible+)
                   (logior +gm-flag-depth+ +gm-flag-compressible+ +gm-flag-sample-comp+)))
           (ops '(:clear-01 :clear-arb :clear-partial
                  :render-target :texture-sample :compute-read :compute-write
                  :cpu-readback :scanout :copy-src :copy-dst))
           (states-checked 0)
           (transitions-checked 0))
      (dolist (flags flag-configs)
        (let* ((is-depth (/= (logand flags +gm-flag-depth+) 0))
               (sect (if is-depth dm cm))
               ;; BFS over abstract surface state (state . clear-dirty) up to DEPTH
               (visited (make-hash-table :test #'equal))
               (qhead nil)
               (qtail nil))
          (flet ((enq (item)
                   (let ((node (list item)))
                     (if qtail (setf (cdr qtail) node qtail node) (setq qhead node qtail node)))))
            (let ((tbl0 (make-gpumeta-table)))
              (gpumeta-table-init tbl0)
              (let ((s0 (gpumeta-register tbl0 1 flags)))
                (setf (gethash (cons s0 0) visited) 0)
                (enq (list s0 0 0))))
            (loop while qhead do
              (let* ((item (pop qhead))
                     (st (first item))
                     (cd (second item))
                     (d  (third item)))
                (when (null qhead) (setq qtail nil))
              (setq states-checked (1+ states-checked))
              (dolist (op ops)
                (let ((tbl (make-gpumeta-table)))
                  (gpumeta-table-init tbl)
                  (gpumeta-register tbl 1 flags)
                  (setf (aref (gmt-state tbl) 1) st
                        (aref (gmt-clear-dirty tbl) 1) cd)
                  (setq transitions-checked (1+ transitions-checked))
                  (cond
                    ((member op '(:clear-01 :clear-arb :clear-partial))
                     (let* ((r (if (eq op :clear-01) #x3F800000 #x3E800000))
                            (g (if (eq op :clear-01) #x00000000 #x3F000000))
                            (b (if (eq op :clear-01) #x00000000 #x3F400000))
                            (a #x3F800000)
                            (full (if (eq op :clear-partial) 0 1))
                            (act (gpumeta-on-clear tbl pro 1 r g b a full))
                            (ns (aref (gmt-state tbl) 1))
                            (ncd (aref (gmt-clear-dirty tbl) 1)))
                       (when (and (= full 0)
                                  (or (= ns +gm-state-fast-cleared+) (= ns +gm-state-zbc-cleared+)))
                         (return-from gpumeta-verify
                           (list :fail :partial-clear-left-fast-cleared profile flags op st ns)))
                       (when (and (= act +gm-act-meta-fast-clear+)
                                  (or (= (logand flags +gm-flag-compressible+) 0)
                                      (/= (logand flags +gm-flag-linear+) 0)))
                         (return-from gpumeta-verify
                           (list :fail :illegal-fast-clear-on-noncomp profile flags op)))
                       (when (and (< d depth) (not (gethash (cons ns ncd) visited)))
                         (setf (gethash (cons ns ncd) visited) (1+ d))
                         (enq (list ns ncd (1+ d))))))
                    (t
                     (let* ((use (gpumeta-consumer-code op))
                            (act (gpumeta-on-use tbl pro 1 use))
                            (ns (aref (gmt-state tbl) 1))
                            (ncd (aref (gmt-clear-dirty tbl) 1)))
                       ;; Invariant 1: no redundant resolve on already-uncompressed surface
                       (when (and (= st +gm-state-uncompressed+) (/= act +gm-act-none+))
                         (return-from gpumeta-verify
                           (list :fail :redundant-resolve-uncompressed profile flags op act)))
                       ;; Invariant 2: resulting state must be hardware-safe for consumer USE
                       (unless (gpumeta-consumer-safe-p sect flags ns ncd use)
                         (return-from gpumeta-verify
                           (list :fail :unsafe-consumer-state profile flags op st act ns ncd)))
                       ;; Invariant 3: repeating read-only consumer immediately must return +GM-ACT-NONE+
                       (when (member op '(:texture-sample :compute-read :cpu-readback :scanout :copy-src))
                         (let ((act2 (gpumeta-on-use tbl pro 1 use)))
                           (unless (= act2 +gm-act-none+)
                             (return-from gpumeta-verify
                               (list :fail :non-idempotent-readonly-use profile flags op st act act2)))))
                       (when (and (< d depth) (not (gethash (cons ns ncd) visited)))
                         (setf (gethash (cons ns ncd) visited) (1+ d))
                         (enq (list ns ncd (1+ d))))))))))))))
      (list :ok :profile profile :states-checked states-checked :transitions-checked transitions-checked))))
