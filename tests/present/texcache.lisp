;; The generic texture cache (src/core/gfx/texcache.lisp) with the Switch's GPU as the writer: entries by their key,
;; hits, the GPU engines' writes (MX-WROTE, defined again by src/sys/nx/gpudraw.lisp) that make an entry invalid, a
;; write beside it that does not, two pages that share a bucket, and the bound: one entry more than
;; +TEXCACHE-ENTRIES+ takes the first over and gives its image back.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x100000 0)
(present::texcache-reset)

(defun find-tex (address format w h)
  (let ((i (present::texcache-find address format w h 1 1 10 2 (* 4 w) (* 4 w h))))
    (format t "find ~X ~Dx~D: entry ~D fresh ~D evicted ~D~%" address w h i present::*texcache-fresh*
            present::*texcache-evicted*)
    (when (= present::*texcache-fresh* 1)
      (present::texcache-set-image i (+ 100 i))
      (present::texcache-uploaded i))
    i))

;;; a 64 x 64 texture at GPU #x10000 (16 KiB: pages #x10 to #x13), then the same key again: a hit
(find-tex #x10000 #x18116 64 64)
(find-tex #x10000 #x18116 64 64)
;;; another format at the same address: another entry
(find-tex #x10000 #x18121 64 64)
;;; an engine's word at #x13FFC (the last page): both invalid; then a word at #x14000 (past it): still good
(mx-write32 #x13FFC 7)
(find-tex #x10000 #x18116 64 64)
(mx-write32 #x14000 7)
(find-tex #x10000 #x18116 64 64)
;;; a byte at #x1010000: page #x1010, the bucket of page #x10 (4096 buckets): invalid, an upload too many
(gmmu-map #x1000000 +guest+ #x100000 0)
(mx-write8 #x1010000 1)
(find-tex #x10000 #x18116 64 64)
;;; a write to an unmapped page goes to no texture
(mx-write32 #x2000000000 1)
(find-tex #x10000 #x18116 64 64)
;;; fill the remaining slots, then two textures more: entries 0 and 1 taken over, their images 100 and 101 given back
(defun small-at (k) (+ #x200000 (* k #x1000)))
(dotimes (k (- (present::+texcache-entries+) 2))
  (present::texcache-find (small-at k) #x18116 16 16 1 1 10 2 64 1024))
(find-tex (small-at (- (present::+texcache-entries+) 2)) #x18116 16 16)
(find-tex (small-at (- (present::+texcache-entries+) 1)) #x18116 16 16)
(find-tex #x10000 #x18116 64 64)
(present::texcache-say)
;;; LRU eviction on host-slot exhaustion: skips SKIP-SLOT, empty images, and pinned images;
;;; honours clock-LRU second chance, preserves hash-chain probes, and invalidates tmemo.
(present::texcache-reset)
(let* ((s0 (find-tex #x30000 #x18116 32 32))
       (s1 (find-tex #x40000 #x18116 32 32))
       (s2 (present::texcache-find #x50000 #x18116 32 32 1 1 10 2 128 4096)) ; empty image=0
       (s3 (find-tex #x60000 #x18116 32 32))
       (tmemo-hits 0))
  ;; Clear used on s1 so clock-LRU skips s0 (skip-slot), skips s2 (empty image), and evicts s1 (used=0) before s3 (used=1)
  (setf (aref (present::tcx-used present::*texcache*) s0) 1
        (aref (present::tcx-used present::*texcache*) s1) 0
        (aref (present::tcx-used present::*texcache*) s3) 1)
  (let ((orig-inv (symbol-function 'present::present-tmemo-invalidate)))
    (unwind-protect
        (progn
          (setf (symbol-function 'present::present-tmemo-invalidate)
                (lambda () (setq tmemo-hits (+ tmemo-hits 1)) (funcall orig-inv)))
          (multiple-value-bind (vs vi) (present::texcache-evict-lru s0)
            (format t "evict-lru skip ~D: slot ~D img ~D probe0 ~D probe1 ~D probe3 ~D tmemo ~D~%"
                    s0 vs vi
                    (present::texcache-probe #x30000 #x18116 32 32 1 1 10 2 128 4096)
                    (present::texcache-probe #x40000 #x18116 32 32 1 1 10 2 128 4096)
                    (present::texcache-probe #x60000 #x18116 32 32 1 1 10 2 128 4096)
                    tmemo-hits))
          ;; Pin s3's image (+ 100 s3): with s0 skipped, s2 empty, and s3 pinned, no victim can be evicted
          (present::texcache-pin-reset)
          (present::texcache-pin-image (+ 100 s3))
          (multiple-value-bind (vs vi) (present::texcache-evict-lru s0)
            (format t "evict-lru pinned ~D: slot ~D img ~D~%" (+ 100 s3) vs vi))
          ;; After pin-reset, s3 becomes evictable (clock-LRU second chance clears used=1 then evicts s3)
          (present::texcache-pin-reset)
          (multiple-value-bind (vs vi) (present::texcache-evict-lru s0)
            (format t "evict-lru unpinned: slot ~D img ~D probe0 ~D probe2 ~D~%"
                    vs vi
                    (present::texcache-probe #x30000 #x18116 32 32 1 1 10 2 128 4096)
                    (present::texcache-probe #x50000 #x18116 32 32 1 1 10 2 128 4096))))
      (setf (symbol-function 'present::present-tmemo-invalidate) orig-inv))))

;;; 192-layer x 7-mip RT overlay plan (verifies >8 layers and >128 non-RT subresources without overflow)
(present::texcache-reset)
(setq present::*texcache-all-due* 0)
(present:rtcache-reset)
(let* ((base #x8000000)
       (layers 192)
       (levels 7)
       (stride #x8000)
       (total (* layers stride))
       (mip-offs (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
       (gfx (core:make-gfx))
       (iv (present::texcache-find base #x18154 64 64 layers levels 10 2 256 total)))
  (setf (aref mip-offs 0) #x0000
        (aref mip-offs 1) #x4000
        (aref mip-offs 2) #x5000
        (aref mip-offs 3) #x5400
        (aref mip-offs 4) #x5500
        (aref mip-offs 5) #x5600
        (aref mip-offs 6) #x5700)
  (present::texcache-set-image iv 777)
  (present::texcache-uploaded iv)
  ;; Register 4 active mip RTs on high layer 191 (64x64, 32x32, 16x16, 8x8)
  (let ((lbase (+ base (* 191 stride))))
    (present::rtcache-record 0 501 1 (+ lbase #x0000) 64 64 122 #x1801E 10 256 0 #x4000 0)
    (present::rtcache-record 1 502 1 (+ lbase #x4000) 32 32 122 #x1801E 10 128 0 #x1000 0)
    (present::rtcache-record 2 503 1 (+ lbase #x5000) 16 16 122 #x1801E 10  64 0 #x0400 0)
    (present::rtcache-record 3 504 1 (+ lbase #x5400)  8  8 122 #x1801E 10  32 0 #x0100 0))
  (let ((orig-hash (symbol-function 'present:present-guest-bytes-hash)))
    (unwind-protect
        (progn
          (setf (symbol-function 'present:present-guest-bytes-hash)
                (lambda (addr len) (logxor #x9E3779B97F4A7C15 addr len)))
          (let ((seeded (present:texcache-seed-nonrt-hash iv base 122 64 64 layers levels stride total mip-offs levels)))
            (multiple-value-bind (n gh att)
                (present:texcache-rt-overlay-plan iv gfx base 122 64 64 layers levels stride total mip-offs levels 1 0)
              (format t "overlay-192 seeded=~D matched=~D att=~D sub0=#x~X sub3=#x~X gh-nz=~D~%"
                      (if (/= seeded 0) 1 0) n att
                      (aref present::*texcache-rt-ov-sub* 0)
                      (aref present::*texcache-rt-ov-sub* 3)
                      (if (/= gh 0) 1 0)))))
      (setf (symbol-function 'present:present-guest-bytes-hash) orig-hash))))
