;;;; host_mem_import.lisp - Unit tests for backend-neutral host memory import capability contract.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun check-true (label cond)
  (unless cond
    (error "FAIL: ~A" label)))

(defun check-eq (label expected actual)
  (unless (eql expected actual)
    (error "FAIL: ~A (expected ~S, got ~S)" label expected actual)))

;; Capability constant is non-zero
(check-true "+gfx-cap-host-mem-import+ is positive" (> +gfx-cap-host-mem-import+ 0))

;; Valid aligned cases
(check-true "aligned 4096 addr and size"
            (gfx-host-mem-import-eligible-p #x10000 4096 4096))
(check-true "aligned 4096 addr and 64K size"
            (gfx-host-mem-import-eligible-p #x100000 65536 4096))
(check-true "aligned 64-byte addr and size"
            (gfx-host-mem-import-eligible-p #x400 128 64))

;; Invalid / unaligned cases
(check-true "zero align rejected"
            (not (gfx-host-mem-import-eligible-p #x10000 4096 0)))
(check-true "non-power-of-two align rejected"
            (not (gfx-host-mem-import-eligible-p #x10000 4096 4095)))
(check-true "null addr rejected"
            (not (gfx-host-mem-import-eligible-p 0 4096 4096)))
(check-true "zero size rejected"
            (not (gfx-host-mem-import-eligible-p #x10000 0 4096)))
(check-true "unaligned addr rejected"
            (not (gfx-host-mem-import-eligible-p #x10001 4096 4096)))
(check-true "unaligned size rejected"
            (not (gfx-host-mem-import-eligible-p #x10000 4097 4096)))
(check-true "both unaligned rejected"
            (not (gfx-host-mem-import-eligible-p #x10010 4100 4096)))

;; Verify presenter reference defaults when available in :present
(let ((pkg (find-package :present)))
  (when pkg
    (let ((fn-align (find-symbol "PRESENT-HOST-MEM-IMPORT-ALIGN" pkg))
          (fn-cap (find-symbol "PRESENT-CAP-HOST-MEM-IMPORT" pkg))
          (fn-import (find-symbol "HOST-VKP-IMPORT-HOST-BUFFER" pkg))
          (fn-free (find-symbol "HOST-VKP-FREE-IMPORTED-BUFFER" pkg)))
      (when (and fn-align fn-cap fn-import fn-free)
        (let ((a (funcall fn-align))
              (c (funcall fn-cap)))
          (check-true "present-host-mem-import-align is non-negative integer" (and (integerp a) (>= a 0)))
          (check-eq "present-cap-host-mem-import matches align > 0"
                    (if (> a 0) +gfx-cap-host-mem-import+ 0)
                    c)
          (check-eq "reference import returns 0" 0 (funcall fn-import #x10000 4096))
          (funcall fn-free 0))))))

(format t "OK: host_mem_import checks passed~%")
