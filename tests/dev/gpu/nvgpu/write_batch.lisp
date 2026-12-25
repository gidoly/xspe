;;;; write_batch.lisp - verify batched mx-wrote in nvgpu blit & upload, sync-point flushes, and reset cleanup.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defparameter *wb-count* 0)
(defparameter *wb-last-gva* 0)
(defparameter *wb-last-bytes* 0)
(defparameter *wb-read-seen-flushed* 0)

(defun mx-wrote (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (setq *wb-count* (+ *wb-count* 1)
        *wb-last-gva* gva
        *wb-last-bytes* bytes)
  nil)

(defun mx-before-read (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-i2m-flush-all)
  (setq *wb-read-seen-flushed* (if (= *mx-i2m-pending* 0) 1 0))
  nil)

(defun wb-reset-log ()
  (setq *wb-count* 0 *wb-last-gva* 0 *wb-last-bytes* 0 *wb-read-seen-flushed* 0)
  nil)

(defconstant +guest+ #x1000000000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x40000 0)

;; 1. 2D blit (16x16 RGBA8 = 1024 bytes): must issue ONE mx-wrote, not 1024 per-byte calls
(let ((ch 0)
      (src #x1000)
      (dst #x4000)
      (fmt (mxv :2d set-dst-format v a8b8g8r8))
      (pitch-layout (mxv :2d set-dst-memory-layout v pitch)))
  (dotimes (i 256)
    (wmem-write 32 (gmmu-translate (+ src (* 4 i))) (logior #xFF000000 i)))
  (setf (reg-2d ch set-src-format) fmt
        (reg-2d ch set-dst-format) fmt
        (reg-2d ch set-src-memory-layout) pitch-layout
        (reg-2d ch set-dst-memory-layout) pitch-layout
        (reg-2d ch set-src-offset-upper) 0
        (reg-2d ch set-src-offset-lower) src
        (reg-2d ch set-dst-offset-upper) 0
        (reg-2d ch set-dst-offset-lower) dst
        (reg-2d ch set-src-pitch) 64
        (reg-2d ch set-dst-pitch) 64
        (reg-2d ch set-src-width) 16
        (reg-2d ch set-src-height) 16
        (reg-2d ch set-dst-width) 16
        (reg-2d ch set-dst-height) 16
        (reg-2d ch set-pixels-from-memory-dst-x0) 0
        (reg-2d ch set-pixels-from-memory-dst-y0) 0
        (reg-2d ch set-pixels-from-memory-dst-width) 16
        (reg-2d ch set-pixels-from-memory-dst-height) 16
        (reg-2d ch set-pixels-from-memory-du-dx-int) 1
        (reg-2d ch set-pixels-from-memory-du-dx-frac) 0
        (reg-2d ch set-pixels-from-memory-dv-dy-int) 1
        (reg-2d ch set-pixels-from-memory-dv-dy-frac) 0
        (reg-2d ch set-pixels-from-memory-src-x0-int) 0
        (reg-2d ch set-pixels-from-memory-src-x0-frac) 0
        (reg-2d ch pixels-from-memory-src-y0-int) 0
        (reg-2d ch set-pixels-from-memory-src-y0-frac) 0)
  (wb-reset-log)
  (mx-blit ch)
  (unless (and (= *wb-count* 1) (= *wb-last-gva* dst) (= *wb-last-bytes* 1024))
    (error "blit expected 1 mx-wrote (0x~X, 1024), got count=~D gva=0x~X bytes=~D"
           dst *wb-count* *wb-last-gva* *wb-last-bytes*))
  (unless (and (= (wmem-read 32 (gmmu-translate dst)) #xFF000000)
               (= (wmem-read 32 (gmmu-translate (+ dst 1020))) #xFF0000FF))
    (error "blit destination pixel mismatch")))

;; 2. Complete linear I2M upload (64 bytes = 16 words): 0 mx-wrote while streaming, 1 on completion
(let ((ch 0)
      (dst #x8000)
      (linear (mxv :i2m launch-dma dst-memory-layout pitch)))
  (wb-reset-log)
  (mx-i2m-launch ch 2 64 1 0 dst 64 linear)
  (dotimes (w 15)
    (mx-i2m-data ch (+ #x1000 w)))
  (unless (and (= *wb-count* 0) (= *mx-i2m-pending* 1))
    (error "i2m mid-stream expected 0 writes & pending=1, got count=~D pending=~D" *wb-count* *mx-i2m-pending*))
  (mx-i2m-data ch #x100F)
  (unless (and (= *wb-count* 1) (= *wb-last-gva* dst) (= *wb-last-bytes* 64) (= *mx-i2m-pending* 0))
    (error "i2m completion expected 1 write (0x~X, 64) & pending=0, got count=~D gva=0x~X bytes=~D pending=~D"
           dst *wb-count* *wb-last-gva* *wb-last-bytes* *mx-i2m-pending*))
  (unless (= (wmem-read 32 (gmmu-translate (+ dst 60))) #x100F)
    (error "i2m last word mismatch")))

;; 3. Partial I2M upload flushed before mx-before-read, syncpoint incr, and launch replacement
(let ((ch 0)
      (dst #xA000)
      (linear (mxv :i2m launch-dma dst-memory-layout pitch)))
  (wb-reset-log)
  (mx-i2m-launch ch 2 64 1 0 dst 64 linear)
  (mx-i2m-data ch #xDEADBEEF)
  (unless (and (= *wb-count* 0) (= *mx-i2m-pending* 1))
    (error "partial i2m expected pending=1"))
  (mx-before-read dst 64)
  (unless (and (= *wb-count* 1) (= *wb-last-gva* dst) (= *wb-last-bytes* 4)
               (= *mx-i2m-pending* 0) (= *wb-read-seen-flushed* 1))
    (error "partial i2m before-read flush failed: count=~D gva=0x~X bytes=~D pending=~D"
           *wb-count* *wb-last-gva* *wb-last-bytes* *mx-i2m-pending*))

  ;; Partial I2M flushed before puller syncpoint increment
  (wb-reset-log)
  (mx-i2m-launch ch 2 64 1 0 (+ dst #x100) 64 linear)
  (mx-i2m-data ch #xCAFEBABE)
  (mx-puller-method ch 0 +p-syncpoint-b+ (logior (ash 1 8) 1) 0)
  (unless (and (= *wb-count* 1) (= *wb-last-gva* (+ dst #x100)) (= *wb-last-bytes* 4) (= *mx-i2m-pending* 0))
    (error "partial i2m syncpoint flush failed: count=~D pending=~D" *wb-count* *mx-i2m-pending*))

  ;; Partial I2M flushed when replaced by a new launch on same channel
  (wb-reset-log)
  (mx-i2m-launch ch 2 64 1 0 (+ dst #x200) 64 linear)
  (mx-i2m-data ch #x11223344)
  (mx-i2m-launch ch 2 64 1 0 (+ dst #x300) 64 linear)
  (unless (and (= *wb-count* 1) (= *wb-last-gva* (+ dst #x200)) (= *wb-last-bytes* 4) (= *mx-i2m-pending* 0))
    (error "partial i2m launch-replace flush failed: count=~D pending=~D" *wb-count* *mx-i2m-pending*)))

;; 4. maxwell-reset clears pending I2M state without firing stale mx-wrote after reset
(let ((ch 0)
      (linear (mxv :i2m launch-dma dst-memory-layout pitch)))
  (wb-reset-log)
  (mx-i2m-launch ch 2 64 1 0 #xC000 64 linear)
  (mx-i2m-data ch #x55667788)
  (unless (= *mx-i2m-pending* 1)
    (error "pre-reset expected pending=1"))
  (maxwell-reset)
  (unless (and (= *mx-i2m-pending* 0) (= (aref *mx-i2m-wact* ch) 0))
    (error "maxwell-reset did not clear pending i2m state"))
  (wb-reset-log)
  (mx-i2m-flush-all)
  (unless (= *wb-count* 0)
    (error "post-reset flush emitted stale mx-wrote")))

;; 5. Texture page-bloom filter: empty miss, GVA hit, unrelated miss, physical-alias hit, >16 MiB hit, reset
(maxwell-reset)
(gmmu-map 0 +guest+ #x20000 0)
(gmmu-map #x100000 +guest+ #x10000 0)
(unless (= (mx-tex-bloom-hit-p #x4000 64) 0)
  (error "tex-bloom empty expected 0"))
(mx-tex-bloom-add #x4000 4096)
(unless (= (mx-tex-bloom-hit-p #x4000 64) 1)
  (error "tex-bloom GVA hit expected 1"))
(unless (= (mx-tex-bloom-hit-p #x18000 64) 0)
  (error "tex-bloom unrelated miss expected 0"))
(unless (= (mx-tex-bloom-hit-p #x104000 64) 1)
  (error "tex-bloom physical-alias hit expected 1"))
(unless (= (mx-tex-bloom-hit-p #x18000 (* 17 1024 1024)) 1)
  (error "tex-bloom >16 MiB conservative hit expected 1"))
(mx-bloom-reset)
(unless (= (mx-tex-bloom-hit-p #x4000 64) 0)
  (error "tex-bloom post-reset expected 0"))

;; 6. Render-target page-bloom filter: hit, unrelated miss, reset
(mx-rt-bloom-note 0 #x8000 4096)
(unless (= (mx-rt-bloom-hit-p #x8100 128) 1)
  (error "rt-bloom hit expected 1"))
(unless (= (mx-rt-bloom-hit-p #x18000 128) 0)
  (error "rt-bloom unrelated miss expected 0"))
(mx-bloom-reset)
(unless (= (mx-rt-bloom-hit-p #x8100 128) 0)
  (error "rt-bloom post-reset expected 0"))

;; 7. Coalesced mx-pool-read (aligned same-page + cross-page fallback) and mx-code-hash cross-page match
(let ((buf (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
      (aligned #x2000)
      (cross #x2FF0))
  (dotimes (k 8)
    (wmem-write 32 (gmmu-translate (+ aligned (* 4 k))) (+ #xA000 k))
    (wmem-write 32 (gmmu-translate (+ cross (* 4 k))) (+ #xB000 k)))
  (mx-pool-read buf aligned 0)
  (dotimes (k 8)
    (unless (= (aref buf k) (+ #xA000 k))
      (error "mx-pool-read aligned word ~D mismatch" k)))
  (mx-pool-read buf cross 0)
  (dotimes (k 8)
    (unless (= (aref buf k) (+ #xB000 k))
      (error "mx-pool-read cross-page word ~D mismatch" k)))
  (let* ((start #x2FE0)
         (words 20)
         (ref #xCBF29CE484222325)
         (got 0))
    (dotimes (i words)
      (wmem-write 32 (gmmu-translate (+ start (* 4 i))) (logxor #x13572468 (* i #x01010101)))
      (setq ref (gfx-mix ref (mx-read32 (+ start (* 4 i))))))
    (setq got (mx-code-hash #xCBF29CE484222325 start words))
    (unless (= got ref)
      (error "mx-code-hash cross-page mismatch: got 0x~X ref 0x~X" got ref))))

;; 8. Declarative DEFISA NV2D-BLIT: ISA registration and direct row + pixel-copy/conv execution
(let ((isa (find-isa 'nv2d-blit))
      (b (make-nv2d-blit))
      (src #x5000)
      (dst #x5200))
  (unless (and isa (find-insn 'nv2d-blit 'blit-row) (find-insn 'nv2d-blit 'blit-pixel-copy) (find-insn 'nv2d-blit 'blit-pixel-conv))
    (error "nv2d-blit ISA or instructions missing"))
  (wmem-write 32 (gmmu-translate src) #x7A55300B)
  (setf (nb-sbase b) src (nb-dbase b) dst (nb-u0 b) 0 (nb-v0 b) 0 (nb-du2 b) 0 (nb-dv2 b) 0
        (nb-sw b) 1 (nb-shh b) 1 (nb-dsh b) 1 (nb-bs b) 4 (nb-bd b) 4
        (nb-sfmt b) #xD5 (nb-dfmt b) #xCF (nb-spitch b) 4 (nb-dpitch b) 4
        (nb-swb b) 4 (nb-dwb b) 4 (nb-x b) 0 (nb-y b) 0)
  (nv2d-blit-step b #b0110) ; blit-row (pitch -> pitch)
  (nv2d-blit-step b #b1111) ; blit-pixel-copy (same format)
  (unless (= (wmem-read 32 (gmmu-translate dst)) #x7A55300B)
    (error "nv2d-blit blit-pixel-copy mismatch: got 0x~X" (wmem-read 32 (gmmu-translate dst))))
  (nv2d-blit-step b #b1110) ; blit-pixel-conv (A8B8G8R8 -> A8R8G8B8)
  (unless (= (wmem-read 32 (gmmu-translate dst)) #x7A0B3055)
    (error "nv2d-blit blit-pixel-conv mismatch: got 0x~X" (wmem-read 32 (gmmu-translate dst)))))

(format t "maxwell_write_batch: ok~%")
