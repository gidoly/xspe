;;;; dx12plan.lisp - the Direct3D 12 buffer plan: guest memory imported in place where UMA holds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The plan's facts are declared for core's solver (src/core/gfx/bufplan.lisp). A guest buffer
;;;; upload is by CPU copy today; where the run's :uma fact holds (the host reports guest
;;;; memory as one flat, unaliased mapping) the plan takes the import option and the pair binds the
;;;; guest memory's own Direct3D 12 GPU address. A range that is not importable falls back to the copy.

(in-package :present)

(define-buffer-host :dx12
  :memories ((:host-wc :where :host :cpu :wc :gpu :remote)
             (:device-local :where :device :cpu :none :gpu :local)
             (:system :where :host :cpu :cached :gpu :none)
             (:uma-direct :where :host :cpu :wc :gpu :local :from :system
                          :align 65536 :limit 268435456 :when :uma))
  :rates (((:cpu :read :system) nil) ((:cpu :write :host-wc) nil) ((:call :ffi) nil)
          ((:gpu :read :uma-direct) nil))
  :classes (:uma :rebar)
  :engines ((:cpu-copy) (:gpu-copy) (:gpu-compute))
  :in-flight 2)

(define-buffer :dx12 guest :memory :system :writer :cpu :ring 1 :size 268435456 :align 65536)
(define-buffer :dx12 upload :memory :host-wc :writer :cpu :ring 2 :size 67108864)
(define-buffer-copy :dx12 guest-up :from guest :to upload :bytes (1 67108864)
  :options ((:copy :engine :cpu-copy
                   :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
            (:import :engine :gpu-compute :import :src
                     :terms (((:call :ffi) :n 1))))
  :today :copy)

(defun present-dx12-set-uma (flag)
  "Set the Direct3D 12 plan's :uma fact from the host"
  (declare (type u8 flag))
  (bufplan-set-class :dx12 :uma flag)
  nil)

(defun present-dx12-set-rebar (flag)
  "Set the Direct3D 12 plan's :rebar fact from the host"
  (declare (type u8 flag))
  (bufplan-set-class :dx12 :rebar flag)
  nil)

(defun present-dx12-upload-mode (bytes)
  "The Direct3D 12 upload mode for BYTES of guest memory: 1 for :import, 0 for :copy"
  (declare (type u32 bytes))
  (let ((mode 0))
    (declare (type u32 mode))
    (bufplan-copy-case (:dx12 guest-up bytes)
      (:import (setq mode 1))
      (:copy nil))
    mode))
