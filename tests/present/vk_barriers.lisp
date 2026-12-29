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
           ;; 5c. Depth format rejected
           (unless (= (present-vk-tex-cwb-copy p #x400000 1 126 4 32 32 0 0 128 0 4096 3) 0)
             (error "present_vk_barriers: (5c) depth format accepted"))
           ;; 5d. Unaligned SSBO offset rejected (VUID-VkBufferImageCopy-bufferOffset-00193)
           (gfx-win-wb-reset)
           (gfx-win-wb-record #x500000 16384 (logior #x80000000 1026))
           (unless (= (present-vk-tex-cwb-copy p #x500000 1 37 4 32 32 0 0 128 0 4096 4) 0)
             (error "present_vk_barriers: (5d) unaligned offset accepted"))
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
