;;;; dispatch.lisp - the virtual DLLs' dispatch, made once every DLL's file is read; the machine's thunks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The last file of the area (files.cmake): the HLE's state reset at a boot, then
;;;; (define-win32-dispatch) (dlls.lisp): the bodies, the keys, HLE-RESOLVE, HLE-CALL; then
;;;; THUNK-CALL, the shared CPU's hook (src/sys/x64/cpu.lisp).

(in-package :os.win32)

(defun w32-state-reset ()
  (syscall-reset)
  (obj-reset)
  (thread-reset)
  (vm-reset)
  (sy-reset)
  (file-reset)
  (pipe-reset)
  (wnd-reset)
  (msg-reset)
  (disp-reset)
  (d3-reset)
  (setq *crt-stub-said* 0 *sh32-stub-said* 0 *wgl-stub-said* 0)
  nil)

(define-win32-dispatch)

;; the machine's thunks (src/sys/x64/cpu.lisp's hook): the exit thunk, a virtual DLL's function, an unknown import
(defun thunk-call (pc)
  (declare (type u64 pc))
  (let ((k (floor (- pc +thunk-base+) 16)))
    (cond ((= pc +exit-thunk+)
           (if (= *thr-cur* 0)
               (w32-exit (wrap 32 (gpr 0)))
               (thread-exit *thr-cur* (wrap 32 (gpr 0)))))
          ((= pc +syscall-thunk+) (syscall-call))
          ((= pc +unixcall-thunk+) (unixcall-call))
          ((< k w32-function-count) (hle-call (wrap 32 k)))
          ((and (>= k +hle-max+) (< (- k +hle-max+) *unk-count*)) (unknown-call (wrap 32 (- k +hle-max+))))
          (t (say 0 "win32: a call of the unbound thunk " (hex pc 8))
             (setq *cpu-stopped* 1 *exit-code* 1)))
    (thread-switch-pending)
    nil))
