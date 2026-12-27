;;;; sm61ref.lisp - the reference GPU's Pascal: a launch's grid run by the ISA's own executor (evaluated tests).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after XSPE_NVSASS_SM61 and linux.lisp by a test that launches a Pascal kernel (nvrm_present, nvrm_present_grv).
;;;; The program is not read here: SM53-WARP-STEP (src/isa/nvsass/sm53-exec.lisp) runs its words. A group is its
;;;; threads in warps of 32; the warp whose lanes are furthest behind steps next, so that every store before a
;;;; BAR.SYNC is made before a load after it. The ISA reads and writes the core's guest memory, which here is a memory of
;;;; its own with the buffers mapped for the GPU in it, copied back at the end.

(in-package :hostisa.nvrm)

(defun nvrm-ref-pages (va buf in)
  "Copy BUF into the guest pages at its GPU address VA (IN), or back from them."
  (loop for off from 0 below (length buf) by 4096
        for page = (core::guest-page (wrap 32 (+ va off)))
        for end = (min (length buf) (+ off 4096))
        do (if in
               (replace page buf :start2 off :end2 end)
               (replace buf page :start1 off :end1 end))))

(defun nvrm-ref-warp-pc (w)
  "the pc of W's lanes that are furthest behind, or nil when all have ended"
  (let ((pc nil))
    (dotimes (lane 32 pc)
      (let ((cpu (aref (isa.nvsass:sm53-warp-lanes w) lane)))
        (when (and (logbitp lane (isa.nvsass:sm53-warp-mask w)) (= (isa.nvsass:sm53-done cpu) 0)
                   (or (null pc) (< (isa.nvsass:sm53-pc cpu) pc)))
          (setq pc (isa.nvsass:sm53-pc cpu)))))))

(defun nvrm-ref-sm61-group (prog-va cx cy cz bx by bz)
  "Run the group CX, CY, CZ of BX * BY * BZ threads."
  (fill core:*shade-shared* 0)
  (let* ((threads (* bx by bz))
         (warps (loop for first from 0 below threads by 32
                      collect (let ((w (isa.nvsass:make-sm53-warp)) (n (min 32 (- threads first))))
                                (dotimes (lane n)
                                  (let ((sv (isa.nvsass:sm53-sv (aref (isa.nvsass:sm53-warp-lanes w) lane)))
                                        (tid (+ first lane)))
                                    ;; SR_TID.X to .Z, SR_CTAID.X to .Z
                                    (setf (aref sv #x21) (mod tid bx) (aref sv #x22) (mod (floor tid bx) by)
                                          (aref sv #x23) (floor tid (* bx by))
                                          (aref sv #x25) cx (aref sv #x26) cy (aref sv #x27) cz)))
                                (isa.nvsass:sm53-warp-start w (1- (ash 1 n)) prog-va 0)
                                w))))
    (loop repeat 65536
          do (let ((next nil) (at nil))
               (dolist (w warps)
                 (let ((pc (nvrm-ref-warp-pc w)))
                   (when (and pc (or (null at) (< pc at))) (setq next w at pc))))
               (unless next (return-from nvrm-ref-sm61-group nil))
               (isa.nvsass:sm53-warp-step next)
               (unless (= (isa.nvsass:sm53-warp-exc next) 0)
                 (error "the Pascal program at #x~X stops at +#x~X with exception ~D" prog-va
                        (- (isa.nvsass:sm53-warp-pc next) prog-va) (isa.nvsass:sm53-warp-exc next)))))
    (error "the Pascal program at #x~X does not end" prog-va)))

(defun nvrm-ref-sm61-grid (read-u32 prog-va cbufs gx gy gz bx by bz shmem)
  (declare (ignore shmem))
  (let ((core::*guest-memory* (make-hash-table)))
    (dotimes (slot 8)
      (destructuring-bind (valid . va) (aref cbufs slot)
        (when valid
          (dotimes (i 1024)
            (setf (aref isa.nvsass:*sm53-cb* (+ (* slot 16384) i)) (funcall read-u32 (+ va (* 4 i))))))))
    (dolist (m *nvrm-ref-vas*) (nvrm-ref-pages (first m) (third m) t))
    (dotimes (cz gz) (dotimes (cy gy) (dotimes (cx gx) (nvrm-ref-sm61-group prog-va cx cy cz bx by bz))))
    (dolist (m *nvrm-ref-vas*) (nvrm-ref-pages (first m) (third m) nil)))
  nil)

(setq *nvrm-ref-sm61-grid* #'nvrm-ref-sm61-grid)
