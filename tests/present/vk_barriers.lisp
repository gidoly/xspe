;;;; vk_barriers.lisp - GPU-free test (present_vk_barriers): PR 10 Vulkan hazard-driven pipeline
;;;; barriers (:vk-pages bufplan-barrier, sx.lisp write tracking, vkr-emit-pre-barrier elision vs
;;;; execution-only :wait vs full memory :visible barriers).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vkb-fail* 0)
(defparameter *vkb-log* nil)

(defun vkb-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *vkb-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

;; Intercept host-vkp-raster-barrier so we can verify exact (kind src-stage dst-stage) triples GPU-free
(setf (symbol-function 'host-vkp-raster-barrier)
      (lambda (kind src dst)
        (push (list kind src dst) *vkb-log*)
        nil))

(defparameter *vkb-pitch-uploads* nil)
(defparameter *vkb-pitch-hashes* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 100))

(defun vkb-pitch-band-hash (bgva wb pitch brows)
  (declare (ignore wb brows))
  (let ((b (floor (- bgva #x90000000) (* pitch 256))))
    (aref *vkb-pitch-hashes* (min 7 (max 0 b)))))

(defun vkb-pitch-upload (p image gva code host-vkf dec-kind out-bpp tx-mode host-bpp bpp
                         w h base-w base-h base-d layers levels tex-flags
                         level layer d-slice y-base z-base reg-size lin-bytes dec-bytes repack-bytes
                         wb rows full-rows bl bh bd pitch srgb-astc st-off
                         has-ds-stencil can-flush gather-slice gather-band band-gy0 band-ngobs slot)
  (declare (ignore p image gva code host-vkf dec-kind out-bpp tx-mode host-bpp bpp
                   w base-w base-h base-d layers levels tex-flags
                   level layer d-slice z-base lin-bytes dec-bytes repack-bytes
                   wb rows full-rows bl bh bd pitch srgb-astc st-off
                   has-ds-stencil can-flush gather-slice gather-band band-gy0 band-ngobs slot))
  (push (list y-base h reg-size) *vkb-pitch-uploads*)
  1)

(defun vkb-dummy-hash (gva sz) (declare (ignore gva sz)) 1)
(defun vkb-dummy-row-bytes (comps w) (declare (ignore comps)) (* w 4))
(defun vkb-dummy-block-rows (comps h) (declare (ignore comps)) h)
(defun vkb-dummy-mip-bh (bh rows level) (declare (ignore bh rows level)) 0)
(defun vkb-dummy-mip-bd (bd d level) (declare (ignore bd d level)) 0)
(defun vkb-dummy-bl-size (wb rows d bh bd) (declare (ignore wb rows d bh bd)) 0)
(defun vkb-dummy-band-step (win bl has-fmt dec-kind tx-mode w h wb rows bh fmt-bh out-bpp host-bpp)
  (declare (ignore win bl has-fmt dec-kind tx-mode w h wb rows bh fmt-bh out-bpp host-bpp))
  256)
(defun vkb-dummy-gobs-x (wb) (declare (ignore wb)) 1)

(defun vkb-run-pitch-sync (p gen &optional (h 2048) (pitch 4096))
  (declare (type present p) (type u64 gen) (type u32 h pitch))
  (let* ((gva #x90000000) (code 1) (vkf 37) (host-vkf 37) (dec-kind 0) (out-bpp 4)
         (tx-mode 0) (host-bpp 4) (bpp 4) (comps 0) (fmt-bh 1)
         (is-3d nil) (layers 1) (w 1024) (d 1) (wb 4096) (rows h)
         (bl nil) (bl-flag 0) (eff-levels 1) (bh 0) (bd 0)
         (layout 0) (tile-key 0) (tex-flags 0) (srgb-astc 0) (st-off 0)
         (full-fits0 nil) (band-plan0 256) (band-fits0 t) (layer-stride 0)
         (total-bytes (* (the u64 pitch) (the u64 rows))))
    (declare (type u64 gva layer-stride total-bytes)
             (type u32 code vkf host-vkf dec-kind out-bpp tx-mode host-bpp bpp comps fmt-bh
                   layers w h d wb rows eff-levels bh bd pitch tile-key tex-flags srgb-astc st-off band-plan0)
             (type u8 bl-flag layout))
    (present-tex-cache-sync
        (p gva code vkf host-vkf dec-kind out-bpp tx-mode host-bpp bpp comps fmt-bh
         is-3d layers w h d wb rows bl bl-flag eff-levels bh bd pitch
         layout tile-key tex-flags srgb-astc st-off
         full-fits0 band-plan0 band-fits0 layer-stride total-bytes gen)
      :upload-fn vkb-pitch-upload
      :hash-fn vkb-dummy-hash
      :pitch-band-hash-fn vkb-pitch-band-hash
      :row-bytes-fn vkb-dummy-row-bytes
      :block-rows-fn vkb-dummy-block-rows
      :mip-bh-fn vkb-dummy-mip-bh
      :mip-bd-fn vkb-dummy-mip-bd
      :bl-size-fn vkb-dummy-bl-size
      :band-step-fn vkb-dummy-band-step
      :bl-gobs-x-fn vkb-dummy-gobs-x
      :on-refuse (lambda (why) (error "vkb-run-pitch-sync refused: ~D" why))
      :on-made nil)))

(defun vkb-main ()
  ;; 1. Verify declarative :vk-pages bufplan-barrier edges
  (vkb-check "vk barrier rect-copy->draws is :visible" (bufplan-barrier (:vk-pages rect-copy draws)) :visible)
  (vkb-check "vk barrier draws->draws is :visible" (bufplan-barrier (:vk-pages draws draws)) :visible)
  (vkb-check "vk barrier draws->picture is :visible" (bufplan-barrier (:vk-pages draws picture)) :visible)
  (vkb-check "vk barrier picture->pull is :none" (bufplan-barrier (:vk-pages picture pull)) :none)
  (vkb-check "vk barrier picture->draws is :wait" (bufplan-barrier (:vk-pages picture draws)) :wait)
  (vkb-check "vk barrier draws->pull is :visible" (bufplan-barrier (:vk-pages draws pull)) :visible)
  (vkb-check "vk barrier pull->draws is :wait" (bufplan-barrier (:vk-pages pull draws)) :wait)
  (vkb-check "vk barrier picture->hash is :none (hash reads wb, not show)" (bufplan-barrier (:vk-pages picture hash)) :none)
  (vkb-check "vk barrier pull->hash is :host" (bufplan-barrier (:vk-pages pull hash)) :host)

  ;; 2. Verify sx.lisp pass-classification write flags (*sx-wrote-mem* / *sx-wrote-out*)
  (setq *sx-mem-w* 64 *sx-mem-h* 64 *sx-mem-bits* 32)
  (sx-begin)
  (sx-mem-write (sx-gid 0) (sx-gid 1) (sx 1))
  (sx-end)
  (vkb-check "sx draws shader sets wrote-mem==1" *sx-wrote-mem* 1)
  (vkb-check "sx draws shader leaves wrote-out==0" *sx-wrote-out* 0)

  (sx-begin)
  (sx-out-write (sx-gid 0) (sx-gid 1) (sx 2) (sx 3) (sx 4))
  (sx-end)
  (vkb-check "sx picture shader leaves wrote-mem==0" *sx-wrote-mem* 0)
  (vkb-check "sx picture shader sets wrote-out==1" *sx-wrote-out* 1)

  ;; 3. Verify vkr-emit-pre-barrier exact sequence across a realistic frame:
  ;;    rect-copy(1) -> draws(2) -> draws(2) -> picture(3) -> pull(4) -> pull(4) -> draws(2) -> picture(3) -> draws(2)
  ;;    stage bitmask: 1 = COMPUTE_SHADER_BIT, 2 = TRANSFER_BIT, 3 = COMPUTE | TRANSFER
  ;;    Expected host-vkp-raster-barrier calls:
  ;;      - before rect-copy(1) (prev=0): NONE
  ;;      - rect-copy(1) -> draws(2):     (2 2 1) [:visible, TRANSFER -> COMPUTE]
  ;;      - draws(2)     -> draws(2):     (2 1 1) [:visible, COMPUTE  -> COMPUTE]
  ;;      - draws(2)     -> picture(3):   (2 1 1) [:visible, COMPUTE  -> COMPUTE]
  ;;      - picture(3)   -> pull(4):      (2 3 2) [:visible, COMPUTE|TRANSFER -> TRANSFER (transitive write visibility!)]
  ;;      - pull(4)      -> pull(4):      NONE    [:none, ELIDED (already visible to TRANSFER!)]
  ;;      - pull(4)      -> draws(2):     (1 3 1) [:wait, COMPUTE|TRANSFER -> COMPUTE, 0 memory barriers!]
  ;;      - draws(2)     -> picture(3):   (2 1 1) [:visible, COMPUTE  -> COMPUTE]
  ;;      - picture(3)   -> draws(2):     (1 1 1) [:wait, COMPUTE  -> COMPUTE, 0 memory barriers!]
  (setq *vkr-last-pass* 0
        *vkr-dirty-compute* 0
        *vkr-dirty-transfer* 0
        *vkr-readers* 0
        *vkr-barriers-visible* 0
        *vkr-barriers-wait* 0
        *vkr-barriers-elided* 0
        *vkb-log* nil)
  (dolist (p '(1 2 2 3 4 4 2 3 2))
    (vkr-emit-pre-barrier p))
  (let ((calls (nreverse *vkb-log*)))
    (vkb-check "vk emitted barrier triples"
               calls
               '((2 2 1) (2 1 1) (2 1 1) (2 3 2) (1 3 1) (2 1 1) (1 1 1)))
    (vkb-check "vk visible count==5" *vkr-barriers-visible* 5)
    (vkb-check "vk wait (exec-only) count==2" *vkr-barriers-wait* 2)
    (vkb-check "vk elided count==1 (pull->pull)" *vkr-barriers-elided* 1))

  ;; 4. present-draw-fit-attr-offsets fast-skip when all enabled attrs fit within max-lim
  (let ((p *present*)
        (g (make-gfx)))
    (setf (gfx-ref g vertex-binding count) 4
          (gfx-ref g vertex-attribute 0 enable) 1
          (gfx-ref g vertex-attribute 0 binding) 0
          (gfx-ref g vertex-attribute 0 offset) 16
          (gfx-ref g vertex-attribute 1 enable) 1
          (gfx-ref g vertex-attribute 1 binding) 1
          (gfx-ref g vertex-attribute 1 offset) 64)
    (unless (= (present-draw-fit-attr-offsets p g) 0)
      (error "present_vk_barriers: (4a) fit-attr-offsets failed on in-range offsets"))
    ;; Out-of-range offset with no staged buffer must still enter slow path and return 3
    (setf (gfx-ref g vertex-attribute 0 offset) #x7FFFFFFF
          (gfx-ref g vertex-buffer 0 buffer) 0
          (aref (pr-vb-staged p) 0) 0)
    (unless (= (present-draw-fit-attr-offsets p g) 3)
      (error "present_vk_barriers: (4b) fit-attr-offsets did not refuse out-of-range offset")))

  (unless (assoc "VKP_TIMELINE_STATS" core::*host-settings* :test #'string=)
    (error "present_vk_barriers: VKP_TIMELINE_STATS not registered in *host-settings*"))
  ;; 5. present-vk-tex-cwb-copy: GPU-to-GPU SSBO->texture copy gates & coherence
  (let* ((p *present*)
         (copy-calls 0)
         (last-off 0)
         (last-row 0)
         (orig-copy (symbol-function 'host-vkp-copy-ssbo-to-tex)))
    (unwind-protect
         (progn
           (present-open 64 64 2)
           (setf (symbol-function 'host-vkp-copy-ssbo-to-tex)
                 (lambda (img lv ly w h d src-off row-texels bpp)
                   (declare (ignore img lv ly w h d bpp))
                   (incf copy-calls)
                   (setq last-off src-off last-row row-texels)
                   1))
           (texcache-reset)
           (rtcache-reset)
           (gfx-win-wb-reset)
           (gfx-win-wb-record #x400000 16384 (logior #x80000000 1024))
           ;; 5a. Exact/contained pitch-linear 2D RGBA8 hit copies directly from persistent SSBO
           (let ((img (present-vk-tex-cwb-copy p #x400000 1 37 4 32 32 0 0 128 0 4096 1)))
             (unless (and (/= img 0) (= copy-calls 1) (= last-off (logior #x80000000 1024)) (= last-row 32))
               (error "present_vk_barriers: (5a) exact hit failed (img=~D calls=~D off=~X row=~D)"
                      img copy-calls last-off last-row)))
           ;; 5b. Repeated draw while CWB is live re-copies (no stale cached texture) and keeps hash=0
           (let ((img2 (present-vk-tex-cwb-copy p #x400000 1 37 4 32 32 0 0 128 0 4096 2)))
             (unless (and (/= img2 0) (= copy-calls 2))
               (error "present_vk_barriers: (5b) repeat hit did not re-copy (img=~D calls=~D)" img2 copy-calls)))
           ;; 5c. A format with depth and stencil rejected (D24S8: the copy takes one plane, so D16 and D32F are taken)
           (unless (= (present-vk-tex-cwb-copy p #x400000 1 129 4 32 32 0 0 128 0 4096 3) 0)
             (error "present_vk_barriers: (5c) depth and stencil format accepted"))
           ;; 5d. Unaligned SSBO offset bounces via aligned upload block
           ;; (VUID-VkBufferImageCopy-bufferOffset-00193)
           (gfx-win-wb-reset)
           (gfx-win-wb-record #x500000 16384 (logior #x80000000 1026))
           (let ((img (present-vk-tex-cwb-copy
                       p #x500000 1 37 4 32 32 0 0 128 0 4096 4)))
             (unless (and (/= img 0)
                          (= (logand last-off #x80000000) 0)
                          (= (logand last-off 3) 0))
               (error "present_vk_barriers: (5d) bad bounce (~D ~X)"
                      img last-off)))
           ;; 5e. Overlapping dirty RT rejected
           (gfx-win-wb-reset)
           (gfx-win-wb-record #x600000 16384 (logior #x80000000 2048))
           (rtcache-record 0 10 1 #x600000 32 32 37 1 0 128 0 4096 0)
           (rtcache-mark-dirty 10)
           (unless (= (present-vk-tex-cwb-copy p #x600000 1 37 4 32 32 0 0 128 0 4096 5) 0)
             (error "present_vk_barriers: (5e) overlapping dirty RT accepted"))
           ;; 5f. 3-byte texel alignment: sloc=4 with bpp=3 refused (VUID 07975), sloc=12 accepted
           (rtcache-reset)
           (gfx-win-wb-reset)
           (gfx-win-wb-record #x640000 4096 (logior #x80000000 4))
           (unless (= (present-vk-tex-cwb-copy p #x640000 1 23 3 4 4 0 0 12 0 48 6) 0)
             (error "present_vk_barriers: (5f) sloc=4 bpp=3 alignment accepted"))
           (gfx-win-wb-reset)
           (gfx-win-wb-record #x640000 4096 (logior #x80000000 12))
           (when (= (present-vk-tex-cwb-copy p #x640000 1 23 3 4 4 0 0 12 0 48 7) 0)
             (error "present_vk_barriers: (5f) sloc=12 bpp=3 alignment rejected"))
           ;; 5g. Pitch-band hashes dropped on CWB hit
           (let ((slot (texcache-find #x640000 1 4 4 1 1 0 0 12 48)))
             (texcache-pitch-alloc slot 4)
             (when (= (texcache-pitch-find slot) 4)
               (error "present_vk_barriers: (5g) failed to seed pitch-band slot"))
             (when (= (present-vk-tex-cwb-copy p #x640000 1 23 3 4 4 0 0 12 0 48 8) 0)
               (error "present_vk_barriers: (5g) CWB hit failed"))
             (unless (= (texcache-pitch-find slot) 4)
               (error "present_vk_barriers: (5g) pitch-band slot not dropped on CWB hit")))
           ;; 5h. Copy-failure fallback: newly allocated image must NOT be cached and MUST be freed
           (let ((free-calls 0)
                 (orig-free (symbol-function 'host-vkp-image-free)))
             (unwind-protect
                  (progn
                    (setf (symbol-function 'host-vkp-copy-ssbo-to-tex)
                          (lambda (img lv ly w h d src-off row-texels bpp)
                            (declare (ignore img lv ly w h d src-off row-texels bpp))
                            0))
                    (setf (symbol-function 'host-vkp-image-free)
                          (lambda (img)
                            (declare (ignore img))
                            (incf free-calls)
                            nil))
                    (gfx-win-wb-reset)
                    (gfx-win-wb-record #x680000 16384 (logior #x80000000 1024))
                    (unless (= (present-vk-tex-cwb-copy p #x680000 1 37 4 32 32 0 0 128 0 4096 9) 0)
                      (error "present_vk_barriers: (5h) copy failure did not return 0"))
                    (let ((slot (texcache-find #x680000 1 32 32 1 1 0 0 128 4096)))
                      (unless (and (= (texcache-image slot) 0) (= free-calls 1))
                        (error "present_vk_barriers: (5h) failed copy leaked/cached img (slot-img=~D frees=~D)"
                               (texcache-image slot) free-calls))))
               (setf (symbol-function 'host-vkp-image-free) orig-free))))
      (setf (symbol-function 'host-vkp-copy-ssbo-to-tex) orig-copy)
      (gfx-win-wb-reset)
      (rtcache-reset)
      (texcache-reset)))

  ;; 6. Pitch-band upload coalescing in present-tex-cache-sync
  (let* ((p *present*)
         (orig-win (symbol-function 'present-detile-window))
         (orig-use (symbol-function 'host-vkp-image-use))
         (orig-end (symbol-function 'present-end-pass))
         (cur-win (* 16 1024 1024)))
    (unwind-protect
         (progn
           (setf (symbol-function 'present-detile-window) (lambda () cur-win)
                 (symbol-function 'host-vkp-image-use) (lambda (img u) (declare (ignore img u)) nil)
                 (symbol-function 'present-end-pass) (lambda (pr) (declare (ignore pr)) nil))
           (texcache-reset)
           (let ((slot (texcache-find #x90000000 1 1024 2048 1 1 0 0 4096 (* 8 1024 1024))))
             (texcache-set-image slot 777)
             (texcache-uploaded slot)
             (texcache-clear-dirty slot)
             (texcache-pitch-alloc slot 8)
             ;; 6a. All 8 contiguous dirty bands coalesce into 1 bulk upload call
             (dotimes (b 8) (setf (aref *vkb-pitch-hashes* b) (+ 200 b)))
             (setq *vkb-pitch-uploads* nil)
             (vkb-run-pitch-sync p 10)
             (vkb-check "6a all-8 dirty bands coalesce to 1 upload"
                        (nreverse *vkb-pitch-uploads*)
                        (list (list 0 2048 (* 8 1024 1024))))
             ;; 6b. Unchanged bands produce 0 uploads
             (setq *vkb-pitch-uploads* nil)
             (vkb-run-pitch-sync p 20)
             (vkb-check "6b clean bands -> 0 uploads" *vkb-pitch-uploads* nil)
             ;; 6c. Disjoint dirty runs {0,1,2} and {5,6} coalesce into 2 bulk uploads
             (setf (aref *vkb-pitch-hashes* 0) 300
                   (aref *vkb-pitch-hashes* 1) 301
                   (aref *vkb-pitch-hashes* 2) 302
                   (aref *vkb-pitch-hashes* 5) 305
                   (aref *vkb-pitch-hashes* 6) 306)
             (setq *vkb-pitch-uploads* nil)
             (vkb-run-pitch-sync p 30)
             (vkb-check "6c two disjoint runs -> 2 bulk uploads"
                        (nreverse *vkb-pitch-uploads*)
                        (list (list 0 768 (* 3 1024 1024))
                              (list 1280 512 (* 2 1024 1024))))
             ;; 6d. Window cap (3 MiB + 2 KiB -> limit 3 MiB + 1 KiB) splits 8 dirty bands into 3+3+2
             (setq cur-win (+ (* 3 1024 1024) 2048))
             (dotimes (b 8) (setf (aref *vkb-pitch-hashes* b) (+ 400 b)))
             (setq *vkb-pitch-uploads* nil)
             (vkb-run-pitch-sync p 40)
             (vkb-check "6d window-capped 8 dirty bands -> 3 uploads (3+3+2)"
                        (nreverse *vkb-pitch-uploads*)
                        (list (list 0 768 (* 3 1024 1024))
                              (list 768 768 (* 3 1024 1024))
                              (list 1536 512 (* 2 1024 1024)))))
           ;; 6e. Padded pitch > wb (4352 > 4096), partial trailing band (1152 = 4*256 + 128),
           ;;     and [dlo, dhi) overlap forcing unchanged bands 3..4 dirty -> 1 coalesced upload
           (setq cur-win (* 16 1024 1024))
           (texcache-reset)
           (let* ((h-pad 1152)
                  (pitch-pad 4352)
                  (tot-pad (* pitch-pad h-pad))
                  (slot-pad (texcache-find #x90000000 1 1024 h-pad 1 1 0 0 pitch-pad tot-pad)))
             (texcache-set-image slot-pad 778)
             (texcache-uploaded slot-pad)
             (texcache-clear-dirty slot-pad)
             (let ((ps (texcache-pitch-alloc slot-pad 5)))
               (dotimes (b 5)
                 (setf (aref *vkb-pitch-hashes* b) (+ 600 b))
                 (texcache-set-pitch-hash ps b (+ 600 b))))
             ;; Overlap band 3 (rows 768..1023) and partial trailing band 4 (rows 1024..1151)
             (texcache-mark-dirty slot-pad
                                  (+ #x90000000 (* 800 pitch-pad))
                                  (+ #x90000000 (* 1100 pitch-pad)))
             (setq *vkb-pitch-uploads* nil)
             (vkb-run-pitch-sync p 45 h-pad pitch-pad)
             (vkb-check "6e pitch>wb + partial trailing band + dlo/dhi overlap -> 1 coalesced upload"
                        (nreverse *vkb-pitch-uploads*)
                        (list (list 768 384 (* 384 pitch-pad))))))
      (setf (symbol-function 'present-detile-window) orig-win
            (symbol-function 'host-vkp-image-use) orig-use
            (symbol-function 'present-end-pass) orig-end)
      (texcache-reset)))

  ;; 7. CWB copy wmem-watch preservation, same-gen flush skip, and post-flush CPU write invalidation
  (let* ((p *present*)
         (orig-copy (symbol-function 'host-vkp-copy-ssbo-to-tex))
         (orig-arm (symbol-function 'present-wpg-arm-and-now))
         (orig-clk (symbol-function 'present-wpg-hw-clock))
         (orig-span (symbol-function 'present-wpg-guest-dirty-span))
         (saved-hw (pwpg-hw *present-wpg*))
         (mock-clk 10)
         (cpu-write-tok 0))
    (unwind-protect
         (progn
           (present-open 64 64 2)
           (setf (pwpg-hw *present-wpg*) 1)
           (setf (symbol-function 'host-vkp-copy-ssbo-to-tex)
                 (lambda (img lv ly w h d src-off row-texels bpp)
                   (declare (ignore img lv ly w h d src-off row-texels bpp))
                   1)
                 (symbol-function 'present-wpg-arm-and-now)
                 (lambda (gva sz)
                   (declare (ignore gva sz))
                   (incf mock-clk)
                   mock-clk)
                 (symbol-function 'present-wpg-hw-clock)
                 (lambda () mock-clk)
                 (symbol-function 'present-wpg-guest-dirty-span)
                 (lambda (gva sz since)
                   (if (> cpu-write-tok since)
                       (values gva (+ gva sz) 1 1)
                       (values #xFFFFFFFFFFFFFFFF 0 0 1))))
           (texcache-reset)
           (rtcache-reset)
           (gfx-win-wb-reset)
           ;; 7a. CWB copy arms wmem-watch and records current gfx-win-wb-write-gen
           (gfx-win-wb-record #x700000 16384 (logior #x80000000 1024))
           (let* ((wgen (gfx-win-wb-write-gen))
                  (img (present-vk-tex-cwb-copy p #x700000 1 37 4 32 32 0 0 128 0 4096 1))
                  (slot (texcache-find #x700000 1 32 32 1 1 0 0 128 4096)))
             (vkb-check "7a cwb-copy returns non-zero img" (/= img 0) t)
             (vkb-check "7a cwb-copy arms watch-seen" (> (texcache-watch-seen slot) 0) t)
             (vkb-check "7a cwb-copy records cwb-gen" (= (texcache-cwb-gen slot) wgen) t)
             ;; 7b. Same-gen CWB flush skips dirty-mark, preserves valid=1, and re-arms wmem-watch
             (gfx-win-wb-reset)
             (incf mock-clk)
             (setq cpu-write-tok mock-clk) ; simulates present-wpg-mark-range during CWB flush
             (texcache-mark-dirty-range #x700000 16384 nil (gfx-win-wb-write-gen))
             (vkb-check "7b same-gen flush keeps texcache-valid=1" (texcache-valid slot) 1)
             (vkb-check "7b same-gen flush skips dirty-mark"
                        (>= (texcache-dirty-lo slot) (texcache-dirty-hi slot)) t)
             (vkb-check "7b same-gen flush consumes cwb-gen" (texcache-cwb-gen slot) 0)
             (vkb-check "7b same-gen flush re-arms watch-seen past flush clock"
                        (> (texcache-watch-seen slot) cpu-write-tok) t)
             (vkb-check "7b post-flush wmem-recheck returns 1 (clean, 0 re-upload)"
                        (texcache-wmem-recheck slot #x700000 4096 2) 1)
             ;; 7c. Real CPU write after CWB flush triggers WMEM watch -> dirty + invalidated
             (incf mock-clk)
             (setq cpu-write-tok mock-clk)
             (setq *texcache-fresh* 0)
             (let ((wres (texcache-wmem-recheck slot #x700000 4096 3)))
               (vkb-check "7c real CPU write after CWB flush triggers wmem-recheck dirty" (/= wres 1) t)
               (vkb-check "7c real CPU write sets *texcache-fresh*=1" *texcache-fresh* 1)
               (vkb-check "7c real CPU write marks dirty range"
                          (< (texcache-dirty-lo slot) (texcache-dirty-hi slot)) t))
             ;; 7d. Different-gen CWB flush (second compute write before flush) DOES mark dirty
             (gfx-win-wb-record #x700000 16384 (logior #x80000000 1024))
             (present-vk-tex-cwb-copy p #x700000 1 37 4 32 32 0 0 128 0 4096 4)
             (gfx-win-wb-note-dispatch 1) ; bumps gfx-win-wb-write-gen
             (gfx-win-wb-reset)
             (texcache-mark-dirty-range #x700000 16384 nil (gfx-win-wb-write-gen))
             (vkb-check "7d different-gen flush invalidates texcache-valid=0" (texcache-valid slot) 0)
             (vkb-check "7d different-gen flush marks dirty range"
                        (< (texcache-dirty-lo slot) (texcache-dirty-hi slot)) t))
           ;; 7e. 4-16 MiB pitch-linear texture with pwpg-hw=1: CWB copy drops pre-CWB pitch-hashes
           ;;     so subsequent CPU writeback of original hash still re-uploads (no stale pitch-hash hit)
           (let ((orig-win (symbol-function 'present-detile-window))
                 (orig-use (symbol-function 'host-vkp-image-use))
                 (orig-end (symbol-function 'present-end-pass)))
             (unwind-protect
                  (progn
                    (setf (symbol-function 'present-detile-window) (lambda () (* 16 1024 1024))
                          (symbol-function 'host-vkp-image-use) (lambda (img u) (declare (ignore img u)) nil)
                          (symbol-function 'present-end-pass) (lambda (pr) (declare (ignore pr)) nil))
                    (texcache-reset)
                    (gfx-win-wb-reset)
                    (let ((slot8 (texcache-find #x90000000 1 1024 2048 1 1 0 0 4096 (* 8 1024 1024))))
                      (texcache-set-image slot8 888)
                      (texcache-uploaded slot8)
                      (texcache-clear-dirty slot8)
                      (let ((ps (texcache-pitch-alloc slot8 8)))
                        (dotimes (b 8)
                          (setf (aref *vkb-pitch-hashes* b) (+ 500 b))
                          (texcache-set-pitch-hash ps b (+ 500 b))))
                      (gfx-win-wb-record #x90000000 (* 8 1024 1024) (logior #x80000000 4096))
                      (let ((img8 (present-vk-tex-cwb-copy p #x90000000 1 37 4 1024 2048 0 0 4096 0 (* 8 1024 1024) 5)))
                        (vkb-check "7e 8MiB cwb-copy succeeds with pwpg-hw=1" (/= img8 0) t)
                        (vkb-check "7e 8MiB cwb-copy arms watch-seen" (> (texcache-watch-seen slot8) 0) t)
                        (vkb-check "7e 8MiB cwb-copy drops pre-CWB pitch-band slot" (texcache-pitch-find slot8) 4))
                      ;; Same-gen flush, then CPU writes back the exact pre-CWB bytes (hashes 500..507): must re-upload!
                      (gfx-win-wb-reset)
                      (texcache-mark-dirty-range #x90000000 (* 8 1024 1024) nil (gfx-win-wb-write-gen))
                      (setq *vkb-pitch-uploads* nil)
                      (vkb-run-pitch-sync p 50)
                      (vkb-check "7e 8MiB post-CWB CPU writeback of original hash re-uploads"
                                 (length *vkb-pitch-uploads*) 1)))
               (setf (symbol-function 'present-detile-window) orig-win
                     (symbol-function 'host-vkp-image-use) orig-use
                     (symbol-function 'present-end-pass) orig-end)))
           ;; 7f. GPU-to-GPU DMA into existing gfx-win-wb window bumps write-gen and invalidates cwb-gen
           ;;     so subsequent CWB flush cannot mask the DMA overwrite
           (texcache-reset)
           (gfx-win-wb-reset)
           (gfx-win-wb-record #x700000 16384 (logior #x80000000 1024))
           (let* ((wgen1 (gfx-win-wb-write-gen))
                  (img (present-vk-tex-cwb-copy p #x700000 1 37 4 32 32 0 0 128 0 4096 6))
                  (slot (texcache-find #x700000 1 32 32 1 1 0 0 128 4096)))
             (declare (ignore img))
             ;; Simulate mx-try-gpu-dma into the same existing window (dedup path)
             (gfx-win-wb-record #x700000 4096 (logior #x80000000 1024))
             (gfx-win-wb-write-gen-bump)
             (texcache-mark-dirty-range #x700000 4096)
             (vkb-check "7f DMA into existing window bumps gfx-win-wb-write-gen"
                        (/= (gfx-win-wb-write-gen) wgen1) t)
             (vkb-check "7f DMA clears tcx-cwb-gen" (texcache-cwb-gen slot) 0)
             ;; Subsequent CWB flush must NOT skip invalidation
             (gfx-win-wb-reset)
             (texcache-mark-dirty-range #x700000 16384 nil (gfx-win-wb-write-gen))
             (vkb-check "7f post-DMA CWB flush keeps texcache-valid=0" (texcache-valid slot) 0)
             (vkb-check "7f post-DMA CWB flush keeps dirty range"
                        (< (texcache-dirty-lo slot) (texcache-dirty-hi slot)) t)))
      (setf (pwpg-hw *present-wpg*) saved-hw)
      (setf (symbol-function 'host-vkp-copy-ssbo-to-tex) orig-copy
            (symbol-function 'present-wpg-arm-and-now) orig-arm
            (symbol-function 'present-wpg-hw-clock) orig-clk
            (symbol-function 'present-wpg-guest-dirty-span) orig-span)
      (gfx-win-wb-reset)
      (rtcache-reset)
      (texcache-reset)))

  (vkb-check "total failures" *vkb-fail* 0)
  (when (/= *vkb-fail* 0)
    (error "present_vk_barriers: ~D checks failed" *vkb-fail*))

  ;; 4. Verify present-vk-compact-ssbo & present-vk-persist-win-wb: zero overlapping copy regions
  ;;    (VUID-vkCmdCopyBuffer-pRegions-00117), scratch bounce on dst < src < dst+sz, and safe leave-in-place.
  (let ((orig-copy-ssbo (symbol-function 'host-vkp-copy-ssbo))
        (orig-copy-up (symbol-function 'host-vkp-copy-up-to-ssbo))
        (orig-end-pass (symbol-function 'present-end-pass))
        (saved-sz *present-vk-ssbo-size*)
        (saved-ptr *present-vk-ssbo-ptr*)
        (copy-n 0)
        (up-n 0))
    (unwind-protect
         (let ((p (make-present)))
           (setf (pr-cb p) 1)
           (setf (symbol-function 'present-end-pass) (lambda (pr) (declare (ignore pr)) nil)
                 (symbol-function 'host-vkp-copy-up-to-ssbo)
                 (lambda (ssbo-off up-off bytes)
                   (declare (ignore up-off))
                   (when (> (+ ssbo-off bytes) *present-vk-ssbo-size*)
                     (error "vk_ssbo_compact: copy-up-to-ssbo out of bounds"))
                   (incf up-n)
                   1)
                 (symbol-function 'host-vkp-copy-ssbo)
                 (lambda (dst src bytes)
                   (let ((d (logand dst #x7FFFFFFF))
                         (s (logand src #x7FFFFFFF)))
                     (when (and (< d (+ s bytes)) (< s (+ d bytes)))
                       (error "vk_ssbo_compact: ILLEGAL overlapping copy dst=~D src=~D sz=~D" d s bytes))
                     (when (or (> (+ d bytes) *present-vk-ssbo-size*)
                               (> (+ s bytes) *present-vk-ssbo-size*))
                       (error "vk_ssbo_compact: out-of-bounds copy dst=~D src=~D sz=~D" d s bytes))
                     (incf copy-n)
                     1)))
           ;; (a) Disjoint compaction on overflow: [512,768) -> [0,256), then persist 512B upload -> [256,768)
           (gfx-win-wb-reset)
           (setq *present-vk-ssbo-size* 1024 *present-vk-ssbo-ptr* 768 copy-n 0 up-n 0)
           (gfx-win-wb-record #x10000 256 (logior #x80000000 512))
           (gfx-win-wb-record #x20000 512 64)
           (unless (and (= (present-vk-persist-win-wb p) 1)
                        (= (gfx-win-wb-off 0) (logior #x80000000 0))
                        (= (gfx-win-wb-off 1) (logior #x80000000 256))
                        (= *present-vk-ssbo-ptr* 768)
                        (= copy-n 1) (= up-n 1))
             (error "vk_ssbo_compact: (4a) disjoint compaction failed (off0=~X off1=~X ptr=~D c=~D u=~D)"
                    (gfx-win-wb-off 0) (gfx-win-wb-off 1) *present-vk-ssbo-ptr* copy-n up-n))
           ;; (b) Overlapping dst < src < dst+sz: [128,512) (384B) bounces via tail scratch [512,896) -> [0,384)
           (gfx-win-wb-reset)
           (setq *present-vk-ssbo-size* 1024 *present-vk-ssbo-ptr* 512 copy-n 0 up-n 0)
           (gfx-win-wb-record #x30000 384 (logior #x80000000 128))
           (let ((new-ptr (present-vk-compact-ssbo p)))
             (unless (and (= new-ptr 384)
                          (= (gfx-win-wb-off 0) (logior #x80000000 0))
                          (= copy-n 2))
               (error "vk_ssbo_compact: (4b) scratch bounce failed (ptr=~D off0=~X c=~D)"
                      new-ptr (gfx-win-wb-off 0) copy-n)))
           ;; (c) No tail scratch room: [128,512) in 768B buffer leaves entry safely in place with 0 copies
           (gfx-win-wb-reset)
           (setq *present-vk-ssbo-size* 768 *present-vk-ssbo-ptr* 512 copy-n 0 up-n 0)
           (gfx-win-wb-record #x40000 384 (logior #x80000000 128))
           (let ((new-ptr (present-vk-compact-ssbo p)))
             (unless (and (= new-ptr 512)
                          (= (gfx-win-wb-off 0) (logior #x80000000 128))
                          (= copy-n 0))
               (error "vk_ssbo_compact: (4c) leave-in-place failed (ptr=~D off0=~X c=~D)"
                      new-ptr (gfx-win-wb-off 0) copy-n)))
           ;; (d) Overlapping gfx-win-wb ranges refuse compaction with 0 GPU copies and 0 state mutations
           (gfx-win-wb-reset)
           (setq *present-vk-ssbo-size* 1024 *present-vk-ssbo-ptr* 640 copy-n 0 up-n 0)
           (gfx-win-wb-record #x50000 256 (logior #x80000000 256))
           (gfx-win-wb-record #x60000 256 (logior #x80000000 384))
           (let* ((gen0 (gfx-win-wb-gen))
                  (new-ptr (present-vk-compact-ssbo p)))
             (unless (and (= new-ptr 640)
                          (= *present-vk-ssbo-ptr* 640)
                          (= (gfx-win-wb-off 0) (logior #x80000000 256))
                          (= (gfx-win-wb-off 1) (logior #x80000000 384))
                          (= (gfx-win-wb-gen) gen0)
                          (= copy-n 0))
               (error "vk_ssbo_compact: (4d) overlapping ranges were not refused (ptr=~D off0=~X off1=~X c=~D)"
                      new-ptr (gfx-win-wb-off 0) (gfx-win-wb-off 1) copy-n))))
      (gfx-win-wb-reset)
      (setq *present-vk-ssbo-size* saved-sz *present-vk-ssbo-ptr* saved-ptr)
      (setf (symbol-function 'host-vkp-copy-ssbo) orig-copy-ssbo
            (symbol-function 'host-vkp-copy-up-to-ssbo) orig-copy-up
            (symbol-function 'present-end-pass) orig-end-pass)))
  nil)

(vkb-main)
