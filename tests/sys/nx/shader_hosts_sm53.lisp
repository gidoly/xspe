;;;; shader_hosts_sm53.lisp - verify mx-define-spv host selection before :sm86vk is loaded.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defun test-extract-hosts (form)
  (let ((tail (member :hosts form)))
    (and tail (cadr tail))))

(defun test-extract-modes (form)
  (let ((tail (member :device-modes form)))
    (and tail (cadr tail))))

(defun test-any-host-p (hosts)
  (let ((found nil))
    (dolist (h hosts found)
      (when (search "-ANY" (symbol-name h))
        (setq found t)))))

(defun test-check-spv-hosts (tag form)
  (let ((mode (build-value :mode :hle)))
    (dolist (pair '((nil nil) (t nil) (nil t) (t t)))
      (setq isa.vk::*test-fma* (first pair) isa.vk::*test-fma64* (second pair))
      (let* ((exp (macroexpand-1 form))
             (hosts (test-extract-hosts exp))
             (modes (test-extract-modes exp))
             (has-any (test-any-host-p hosts))
             (f32 (first pair)) (f64 (second pair)))
        (when (and (not (eq mode :hle)) has-any)
          (error "~A leaked -any host in ~A (f32=~A f64=~A): ~S" tag mode f32 f64 hosts))
        (when (and (eq mode :hle) (not has-any))
          (error "~A missing -any host in :hle (f32=~A f64=~A): ~S" tag f32 f64 hosts))
        (when (not (eq (not (null (member :fma modes))) (not (null f32))))
          (error "~A :fma device-mode mismatch (f32=~A): ~S" tag f32 modes))
        (when (not (eq (not (null (member :fma64 modes))) (not (null f64))))
          (error "~A :fma64 device-mode mismatch (f64=~A): ~S" tag f64 modes))
        (format t "~A f32=~A f64=~A mode=~A hosts=~S modes=~S~%" tag f32 f64 mode hosts modes)))))

(test-check-spv-hosts "sm53-spv" '(mx-define-spv))
