;;;; paged_wmem.lisp - unit tests for present-paged-put-wmem coalescing and unmapped zeroing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :present)

(defparameter *unmapped-vas* nil)

(defun test-translate (va)
  (declare (type u64 va))
  (let ((page (ash va -12)) (off (logand va #xFFF)))
    (declare (type u64 page off))
    (case page
      ;; Pages 1, 2, 3 are physically contiguous at #x100000..#x102FFF
      (1 (+ #x100000 off))
      (2 (+ #x101000 off))
      (3 (+ #x102000 off))
      ;; Page 4 is discontiguous at #x200000
      (4 (+ #x200000 off))
      ;; Page 5 is unmapped (hole)
      (5 0)
      ;; Pages 6, 7 are physically contiguous at #x300000..#x301FFF
      (6 (+ #x300000 off))
      (7 (+ #x301000 off))
      (otherwise 0))))

(defun test-unmapped (va)
  (declare (type u64 va))
  (push va *unmapped-vas*)
  nil)

(defun test-translate-run (va max-bytes)
  (declare (type u64 va max-bytes))
  (let ((pa0 (test-translate va)))
    (declare (type u64 pa0))
    (if (or (= max-bytes 0) (= pa0 0))
        (the (unsigned-byte 128) 0)
        (let ((rlen (- 4096 (logand va #xFFF))))
          (declare (type u64 rlen))
          (loop while (< rlen max-bytes)
                do (let ((next-pa (test-translate (+ va rlen))))
                     (declare (type u64 next-pa))
                     (if (and (/= next-pa 0) (= next-pa (+ pa0 rlen)))
                         (setq rlen (+ rlen 4096))
                         (return))))
          (let ((n (if (< max-bytes rlen) max-bytes rlen)))
            (declare (type u64 n))
            (the (unsigned-byte 128) (logior (ash (the (unsigned-byte 128) n) 64) pa0)))))))

(defun paged-wmem-main ()
  (setq *present-trace* t)
  ;; 1. Contiguous 3-page span coalesces into a single host-vkp-put-wmem call
  (format t "=== contiguous 3 pages ===~%")
  (setq *unmapped-vas* nil)
  (present-paged-put-wmem 256 #x1000 12288 test-translate test-unmapped 39)
  (format t "unmapped=~S~%" (reverse *unmapped-vas*))

  ;; 2. Discontiguous + unmapped hole + resumed contiguous run with unaligned start & end
  (format t "=== mixed runs ===~%")
  (setq *unmapped-vas* nil)
  (present-paged-put-wmem 512 #x2800 #x4C00 test-translate test-unmapped 39)
  (format t "unmapped=~S~%" (reverse *unmapped-vas*))

  ;; 3. 7-arg translate-run-fn: contiguous 3 pages + single-eval of at/gva/bytes
  (format t "=== run-fn contiguous 3 pages ===~%")
  (let ((evals 0))
    (declare (type u32 evals))
    (setq *unmapped-vas* nil)
    (present-paged-put-wmem (progn (incf evals) 256)
                            (progn (incf evals) #x1000)
                            (progn (incf evals) 12288)
                            test-translate test-unmapped 39 test-translate-run)
    (format t "unmapped=~S evals=~D~%" (reverse *unmapped-vas*) evals))

  ;; 4. 7-arg translate-run-fn: mixed runs with unmapped hole
  (format t "=== run-fn mixed runs ===~%")
  (setq *unmapped-vas* nil)
  (present-paged-put-wmem 512 #x2800 #x4C00 test-translate test-unmapped 39 test-translate-run)
  (format t "unmapped=~S~%" (reverse *unmapped-vas*)))

(paged-wmem-main)
