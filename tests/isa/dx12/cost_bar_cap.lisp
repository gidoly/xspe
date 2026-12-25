;;;; cost_bar_cap.lisp - declarative BAR1 upload-ring cap derivation for Direct3D 12 pass-hosts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. NVIDIA discrete GPU cost models (ad102, ga104, sm75, gp107, gp108) declaratively
;;;;      derive a 32 MiB BAR1 upload-ring cap via DX12-DERIVE-PASS-HOST-PROPS,
;;;;      PASSPLAN-ENGINE-CAPACITY (:copy), and DX12-UPLOAD-RING-CAP-BYTES.
;;;;   2. AMD (navi22, raphael) and generic-gpu remain uncapped (nil :bar-upload-cap-bytes,
;;;;      nil :copy :local-capacity, default 256 MiB upload ring).
;;;;   3. Unified-memory (:memory :shared) suppresses the discrete BAR cap even on a capped model.
;;;;   4. PASSPLAN-ENGINES-FOR-OP enforces the 32 MiB :copy capacity on ad102 while allowing
;;;;      64 MiB copies on uncapped navi22.

(in-package :isa.dx12)

(setq *print-pretty* nil)

(let ((cap32 (* 32 1024 1024))
      (def256 (* 256 1024 1024)))
  (dolist (m '(isa.spirv::ad102 isa.spirv::ga104 isa.spirv::sm75
               isa.spirv::gp107 isa.spirv::gp108))
    (let* ((props (dx12-derive-pass-host-props :gpu-model m :memory :local))
           (copy-spec (cdr (assoc :copy (getf props :engines))))
           (gfx-spec  (cdr (assoc :graphics (getf props :engines)))))
      (assert (= (dx12-bar-upload-cap-bytes m) cap32))
      (assert (= (dx12-upload-ring-cap-bytes m) cap32))
      (assert (= (getf props :bar-upload-cap-bytes) cap32))
      (assert (= (getf copy-spec :local-capacity) cap32))
      (assert (null (getf gfx-spec :local-capacity)))
      (format t "dx12 bar-cap ~(~A~): cap=~D ring=~D copy-cap=~D~%"
              m (getf props :bar-upload-cap-bytes)
              (dx12-upload-ring-cap-bytes m) (getf copy-spec :local-capacity))))

  (dolist (m '(isa.spirv::navi22 isa.spirv::raphael isa.spirv::generic-gpu))
    (let* ((props (dx12-derive-pass-host-props :gpu-model m :memory :local))
           (copy-spec (cdr (assoc :copy (getf props :engines)))))
      (assert (null (dx12-bar-upload-cap-bytes m)))
      (assert (= (dx12-upload-ring-cap-bytes m) def256))
      (assert (null (getf props :bar-upload-cap-bytes)))
      (assert (null (getf copy-spec :local-capacity)))
      (format t "dx12 bar-cap ~(~A~): cap=nil ring=~D copy-cap=nil~%"
              m (dx12-upload-ring-cap-bytes m))))

  ;; Shared/UMA memory ignores discrete BAR1 cap
  (let* ((uma-props (dx12-derive-pass-host-props :gpu-model 'isa.spirv::ad102 :memory :shared))
         (copy-spec (cdr (assoc :copy (getf uma-props :engines)))))
    (assert (null (getf uma-props :bar-upload-cap-bytes)))
    (assert (null (getf copy-spec :local-capacity))))

  ;; Passplan capacity enforcement on calibrated :copy engine
  (dx12-register-calibrated-pass-host :dx12-bar-ad102 :gpu-model 'isa.spirv::ad102 :memory :local)
  (dx12-register-calibrated-pass-host :dx12-bar-navi22 :gpu-model 'isa.spirv::navi22 :memory :local)
  (assert (= (core::passplan-engine-capacity :dx12-bar-ad102 :copy) cap32))
  (assert (null (core::passplan-engine-capacity :dx12-bar-navi22 :copy)))
  (let ((ad-16m (core::passplan-engines-for-op :dx12-bar-ad102 :copy (* 16 1024 1024)))
        (ad-64m (core::passplan-engines-for-op :dx12-bar-ad102 :copy (* 64 1024 1024)))
        (n2-64m (core::passplan-engines-for-op :dx12-bar-navi22 :copy (* 64 1024 1024))))
    (assert (member :copy ad-16m))
    (assert (not (member :copy ad-64m)))
    (assert (member :copy n2-64m))
    (format t "dx12 passplan copy-fit: ad102-16m=~A ad102-64m=~A navi22-64m=~A~%"
            (if (member :copy ad-16m) 1 0)
            (if (member :copy ad-64m) 1 0)
            (if (member :copy n2-64m) 1 0))))
