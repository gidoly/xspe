;; Standalone unit test for src/dev/gpu/nvgpu (both GM20B and GA10F models, no isa.sm53).
(in-package :dev.gpu.nvgpu)

(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))

;; 1. Model metadata & GMMU address space parameters
(check "model"
       (list (nvgpu-model)
             (mx-model-case (:ga10f :ga10f) (:gm20b :gm20b))
             (nvgpu-model-has :pcas2)
             (nvgpu-model-value :gpfifo-class)
             +gmmu-pool+
             +gmmu-views+)
       (nvgpu-model-case
         (:ga10f '(ga10f :ga10f t #xC76F #x300000000 2))
         (t '(gm20b :gm20b nil #xB06F #x100000000 6))))

;; 2. GPFIFO / pushbuffer header packing
(let ((h (pb-header +pb-increasing+ 2 #x123 4))
      (gf (logior #x10000000 (ash 64 42) (ash 1 63))))
  (check "pb/gpfifo"
         (list (pb-header-mode h) (pb-header-subchannel h) (pb-header-method h) (pb-header-count h)
               (gpfifo-addr gf) (gpfifo-size gf) (gpfifo-sync gf))
         '(1 2 #x123 4 #x10000000 64 1)))

;; 3. Syncpoint allocation, increment, promise, and GVA lookup
(mx-syncpt-reset)
(let ((sp (maxwell-channel-open)))
  (maxwell-syncpt-promise sp 3)
  (maxwell-syncpt-incr sp)
  (maxwell-syncpt-set-gva sp #x20000)
  (check "syncpt"
         (list sp (maxwell-syncpt-read sp) (maxwell-syncpt-max sp)
               (maxwell-syncpt-reached-p sp 1) (maxwell-syncpt-reached-p sp 2)
               (mx-syncpt-shim-find #x20010))
         (list +syncpt-first+ 1 3 t nil +syncpt-first+))
  (maxwell-syncpt-free sp))

;; 4. Block-linear GOB offsets (GM20B vs GA10F T239 bits 5/6 swap) and surface size
(check "gob"
       (list (mx-bl-offset 16 1 0 64 8 0 0)
             (mx-bl-offset 0 2 0 64 8 0 0)
             (mx-bl-size 64 8 1 0 0))
       (nvgpu-model-case
         (:ga10f '(80 32 512))
         (t '(48 64 512))))
