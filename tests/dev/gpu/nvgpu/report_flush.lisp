;;;; report_flush.lisp - verify REPORT_ONLY with REPORT=NONE flushes render targets before writing the semaphore.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defparameter *test-flushes* 0)
(defparameter *test-flush-before-write* 0)

(defun mx-flush-targets ()
  (when (/= *test-flush-before-write* 0)
    (unless (= (wmem-read 32 (gmmu-translate *test-flush-before-write*)) 0)
      (error "DMA signalled before writeback")))
  (setq *test-flushes* (+ *test-flushes* 1))
  nil)

(defconstant +guest+ #x1000000000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x10000 0)
(let ((ch 0)
      (one (ash 1 28)))
  (wmem-write 32 (gmmu-translate #x9000) 0)
  (wmem-write 32 (gmmu-translate #x9004) 0)
  (setq *test-flushes* 0)
  ;; RELEASE one-word: flushes once
  (mx-report-semaphore ch 0 #x9000 #x1111 one)
  (unless (and (= *test-flushes* 1) (= (wmem-read 32 (gmmu-translate #x9000)) #x1111))
    (error "RELEASE expected 1 flush and 0x1111, got flushes=~D word=0x~X"
           *test-flushes* (wmem-read 32 (gmmu-translate #x9000))))
  ;; REPORT_ONLY with REPORT=NONE one-word: must also flush before writing payload
  (mx-report-semaphore ch 0 #x9004 #x2222 (logior 2 one))
  (unless (and (= *test-flushes* 2) (= (wmem-read 32 (gmmu-translate #x9004)) #x2222))
    (error "REPORT_ONLY NONE expected 2 flushes and 0x2222, got flushes=~D word=0x~X"
           *test-flushes* (wmem-read 32 (gmmu-translate #x9004)))))

;; Release-only packets must also publish prior GPU copies before the CPU sees the payload.
(dolist (kind '(1 2))
  (setq *test-flush-before-write* #x9100 *test-flushes* 0)
  (wmem-write 32 (gmmu-translate #x9100) 0)
  (maxwell-method 0 4 #xB0B5 (mxr :dma set-semaphore-b) #x9100 1)
  (maxwell-method 0 4 #xB0B5 (mxr :dma set-semaphore-payload) #x3141 1)
  (mx-dma-release 0 kind)
  (unless (and (= *test-flushes* 1) (= (wmem-read 32 (gmmu-translate #x9100)) #x3141))
    (error "DMA release ~D did not flush before signalling" kind)))
(setq *test-flush-before-write* 0)

(format t "maxwell_report_flush: ok~%")
