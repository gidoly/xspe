;;;; dx12gfx.lisp - guest-agnostic core:gfx + core:grv Direct3D 12 draw and compute replay layer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared Direct3D 12 execution engine over abstract core:gfx state, isa.dx12 costed
;;;; op planners (dx12-op-case), canonical core:texfmt bridges, and core:grv -> grvdxil
;;;; compute shaders. Parameterized by guest format bridges / op lambdas with zero guest
;;;; ISA tokens so any guest API or GPU replays draws and compute on DX12 with no
;;;; per-pair file in src/isel/.

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun present-dx12gfx-plan-fields (fields)
    "Intern generic (section field) pairs into :isa.dx12 for dx12-state-change-plan."
    (mapcar (lambda (gf)
              (list (intern (symbol-name (first gf)) :isa.dx12)
                    (intern (symbol-name (second gf)) :isa.dx12)))
            fields)))

(defstruct (dx12gfx (:conc-name dgx-))
  (gfx (make-gfx) :type gfx)
  (clear-serial 0 :type u32) (draw-serial 0 :type u32) (pso-dirty 1 :type u1)
  (color-img 0 :type u32) (depth-img 0 :type u32)
  (root-sig 0 :type u64) (saved-root-sig 0 :type u64) (sync-gen 1 :type u64) (last-image 0 :type u32))

(declaim (type dx12gfx *dx12gfx*))
(defvar *dx12gfx* (make-dx12gfx))

(defun present-dx12gfx-reset (&optional (s *dx12gfx*))
  (declare (type dx12gfx s))
  (setf (dgx-clear-serial s) 0 (dgx-draw-serial s) 0 (dgx-pso-dirty s) 1
        (dgx-color-img s) 0 (dgx-depth-img s) 0 (dgx-sync-gen s) 1 (dgx-last-image s) 0) 0)

(defun present-dx12gfx-open-root-sig (p cb-banks tex-units &optional (s *dx12gfx*))
  "Reset texture cache and bind a dedicated VS/PS CBV+SRV+sampler root signature on P -> root-sig handle."
  (declare (type present p) (type u32 cb-banks tex-units) (type dx12gfx s))
  (texcache-reset)
  (setf (dgx-sync-gen s) 1 (dgx-last-image s) 0)
  (multiple-value-bind (rs saved) (present-dx12-build-gfx-root-sig p cb-banks tex-units)
    (declare (type u64 rs saved))
    (setf (dgx-root-sig s) rs (dgx-saved-root-sig s) saved) rs))

(defun present-dx12gfx-close-root-sig (p &optional (s *dx12gfx*))
  "Tear down the dedicated DX12 graphics root signature and reset cached state -> 0."
  (declare (type present p) (type dx12gfx s))
  (present-dx12-gpu-teardown p (dgx-root-sig s) (dgx-saved-root-sig s))
  (setf (dgx-sync-gen s) 1 (dgx-last-image s) 0 (dgx-root-sig s) 0 (dgx-saved-root-sig s) 0) 0)

(defun present-dx12gfx-bump-sync (&optional (s *dx12gfx*))
  (declare (type dx12gfx s))
  (setf (dgx-sync-gen s) (+ (dgx-sync-gen s) 1)))

(defun present-dx12gfx-make-shader (words len)
  (declare (type (simple-array (unsigned-byte 8) (262144)) words) (type u32 len))
  (let ((h (host-dx12p-shader-make words len)))
    (declare (type u64 h))
    (when (/= h 0) (present-register-shader h len nil)) h))

(defun present-dx12gfx-store-prog (b a stage key hash handle bank-mask extra)
  (declare (type u64 b a key hash handle extra) (type u8 stage) (type u32 bank-mask))
  (let ((idx (progs-store b a stage key hash 0 0 handle bank-mask extra)))
    (declare (type u32 idx))
    (when (and (/= *progs-evicted* 0) (/= *progs-evicted* handle))
      (present-retire-shader *present* *progs-evicted*))
    idx))

(defun present-dx12gfx-color-bytes (code) (declare (type u32 code)) (max 1 (dx12-format-host-bytes code :color)))
(defun present-dx12gfx-tex-bytes (code) (declare (type u32 code)) (dx12-format-host-bytes code :texture))
(defun present-dx12gfx-color-xfm (code) (declare (type u32 code)) (dx12-format-transform code :color))
(defun present-dx12gfx-tex-xfm (code) (declare (type u32 code)) (dx12-format-transform code :texture))
(defun present-dx12gfx-d24s8-p (dxf) (declare (type u32 dxf)) (= dxf (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")))
(defun present-dx12gfx-d32s8-p (dxf) (declare (type u32 dxf)) (= dxf (dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT")))
(defun present-dx12gfx-swizzle-mapping (sr sg sb sa) (declare (type u8 sr sg sb sa)) (dx12-shader-component-mapping sr sg sb sa))
(defun present-dx12gfx-wb-get (off bytes) (declare (type u32 off bytes)) (host-dx12p-get off bytes))
(defun present-dx12gfx-wb-read (image x y width height offset texel-bytes plane)
  (declare (type u32 image x y width height offset texel-bytes plane))
  (host-dx12p-read-image-rect image x y width height offset texel-bytes plane))

(defun present-dx12gfx-tex-dxf (code depth-kind &optional (srgb 0))
  "Resolve host DXGI texture format for CODE with DEPTH-KIND (1=d24s8 2=d32f 3=d32s8 4=d16) and SRGB."
  (declare (type u32 code) (type u8 depth-kind srgb))
  (let* ((dxf0 (case depth-kind
                 (1 (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")) (2 (dx12-value "DXGI_FORMAT_D32_FLOAT"))
                 (3 (dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT")) (4 (dx12-value "DXGI_FORMAT_D16_UNORM"))
                 (otherwise (let ((nat (dx12-format-of code :texture)))
                              (declare (type u32 nat))
                              (if (/= nat 0) nat (dx12-decode-format-of code :texture))))))
         (sdxf (if (/= srgb 0) (dx12-srgb-format dxf0) 0)))
    (declare (type u32 dxf0 sdxf))
    (if (/= sdxf 0) sdxf dxf0)))

(defmacro present-dx12gfx-tex-decode-kind (code)
  "the +TEXDEC-*+ decoder kind when guest texture format CODE uses decoded DX12 upload, else 0"
  `(case ,code
     ,@(loop for f in (dx12-guest-formats :texture)
             for p = (dx12-decode-plan f :texture)
             for k = (and p (tf-codec f) (texdec-kind-of-codec (tf-codec f)))
             when (and k (/= k 0)) collect `(,(tf-code f) ,k))
     (otherwise 0)))

(defmacro present-dx12gfx-tex-decode-bytes (code)
  "decoded texel byte size for guest texture format CODE lacking a native DXGI format, else 0"
  `(dx12-decode-host-bytes ,code :texture))

(defmacro present-dx12gfx-tex-block-w (code)
  "compressed block width in texels for decoded guest format CODE, else 1"
  `(case ,code
     ,@(loop for f in (dx12-guest-formats :texture)
             when (dx12-decode-plan f :texture) collect `(,(tf-code f) ,(first (tf-block f))))
     (otherwise 1)))

(defmacro present-dx12gfx-tex-block-h (code)
  "compressed block height in texels for decoded guest format CODE, else 1"
  `(case ,code
     ,@(loop for f in (dx12-guest-formats :texture)
             when (dx12-decode-plan f :texture) collect `(,(tf-code f) ,(second (tf-block f))))
     (otherwise 1)))

(defmacro present-dx12gfx-tex-block-bytes (code)
  "compressed block size in bytes for decoded guest format CODE, else 0"
  `(case ,code
     ,@(loop for f in (dx12-guest-formats :texture)
             when (dx12-decode-plan f :texture) collect `(,(tf-code f) ,(third (tf-block f))))
     (otherwise 0)))

(defun present-dx12gfx-decode-texel (kind bw bh srgb uoff w0 w1 w2 w3 lx ly)
  "Decode one texel (LX, LY) from compressed block W0..W3 of KIND (BW x BH, SRGB) into upload buffer at UOFF."
  (declare (type u32 kind bw bh uoff w0 w1 w2 w3 lx ly) (type u8 srgb))
  (case kind
    (#.+texdec-astc+ (present-put32 uoff (astc-texel w0 w1 w2 w3 bw bh lx ly srgb)))
    (#.+texdec-etc2-rgb+ (present-put32 uoff (etc2-rgb-texel w0 w1 lx ly)))
    (#.+texdec-etc2-rgb-a1+ (present-put32 uoff (etc2-rgb-a1-texel w0 w1 lx ly)))
    (#.+texdec-etc2-rgba+ (present-put32 uoff (etc2-rgba-texel w0 w1 w2 w3 lx ly)))
    (#.+texdec-eac-unorm+ (present-put16 uoff (eac-r11-unorm-texel w0 w1 lx ly)))
    (#.+texdec-eac-snorm+ (present-put16 uoff (eac-r11-snorm-texel w0 w1 lx ly)))
    (#.+texdec-eacx2-unorm+ (present-put32 uoff (eac-rg11-unorm-texel w0 w1 w2 w3 lx ly)))
    (#.+texdec-eacx2-snorm+ (present-put32 uoff (eac-rg11-snorm-texel w0 w1 w2 w3 lx ly)))
    (#.+texdec-e5b9g9r9+
     (let ((p64 (e5b9g9r9-texel w0)))
       (declare (type u64 p64))
       (present-put32 uoff (ldb (byte 32 0) p64))
       (present-put32 (wrap 32 (+ uoff 4)) (ldb (byte 32 32) p64))))
    (otherwise (present-put32 uoff 0)))
  nil)

(defun present-dx12gfx-tex-format-info (image host-dxf)
  (declare (type u32 image host-dxf))
  (let* ((tdxf (rtcache-host-fmt image))
         (base-dxf (if (/= tdxf 0) tdxf host-dxf)))
    (declare (type u32 tdxf base-dxf))
    (values base-dxf (dx12-depth-format-p base-dxf) (present-stencil-srv-format base-dxf))))

(defun present-dx12gfx-bind-sampled-unit (p gfx u image dxf view-type mapping levels fc int-p smp-key)
  (declare (type present p) (type gfx gfx) (type u32 u image dxf view-type mapping levels)
           (type u8 fc int-p) (type u64 smp-key))
  (let ((srv (present-srv image dxf view-type mapping levels))
        (smp (present-sampler p gfx u (if (/= int-p 0) 0 fc) smp-key)))
    (declare (type u32 srv smp))
    (if (or (= srv 0) (= smp 0)) 7 (progn (present-unit-bind u srv smp) 0))))

(defun present-dx12gfx-show (gva &optional (s *dx12gfx*))
  "Present the DX12 target at guest VA GVA (falling back to last rendered image; black when GVA = 0)."
  (declare (type u64 gva) (type dx12gfx s))
  (let ((p *present*))
    (when (or (null p) (= (pr-open p) 0)) (return-from present-dx12gfx-show 0))
    (let ((img (if (= gva 0) 0 (let ((i (rtcache-at gva))) (if (/= i 0) i (dgx-last-image s))))))
      (declare (type u32 img))
      (if (/= img 0) (progn (present-frame-end p img) 1) (progn (present-show-black) 0)))))

(defmacro present-dx12gfx-repack-texel (code role uoff copy-bpp src r8 r16 r32 r64)
  (let ((sv (gensym "SRC")) (uv (gensym "UOFF")) (cv (gensym "CBPP")))
    `(let ((,sv ,src) (,uv ,uoff) (,cv ,copy-bpp))
       (declare (type (unsigned-byte 64) ,sv) (type (unsigned-byte 32) ,uv ,cv))
       (macrolet ((rd (bytes off)
                    (list (ecase bytes (1 ',r8) (2 ',r16) (4 ',r32) (8 ',r64))
                          (list 'core:wrap 64 (list '+ ',sv off))))
                  (wr (bytes off val)
                    (if (= bytes 8)
                        `(let ((v64 ,val))
                           (when (<= (+ ,off 4) ,',cv) (present:present-put32 (core:wrap 32 (+ ,',uv ,off)) (ldb (byte 32 0) v64)))
                           (when (<= (+ ,off 8) ,',cv) (present:present-put32 (core:wrap 32 (+ ,',uv ,off 4)) (ldb (byte 32 32) v64))))
                        `(when (<= (+ ,off ,bytes) ,',cv)
                           (,(ecase bytes (1 'present:present-put8) (2 'present:present-put16) (4 'present:present-put32))
                            (core:wrap 32 (+ ,',uv ,off)) ,val)))))
         (isa.dx12:dx12-repack ,code ,role rd wr)))))

(defmacro present-dx12gfx-tex-cache-upload (p gva code w h d layers levels layout key pitch size
                                            upload-d host-dxf dim-kind has-st hash-form prep-form on-refuse
                                            &optional (s 'present:*dx12gfx*))
  "Look up/evict/recheck texcache entry, upload on miss via PREP-FORM + present-texture-upload -> (values img made)."
  (let ((iv (gensym "I")) (sg (gensym "SG")) (sz (gensym "SZ")))
    `(let* ((,sz ,size)
            (,iv (present:texcache-find ,gva ,code ,w ,h ,d ,levels ,layout ,key ,pitch ,sz))
            (,sg (present:texcache-sync-gen (present:pr-uploads ,p) (present:dgx-sync-gen ,s) 0)))
       (declare (type (unsigned-byte 32) ,iv) (type (unsigned-byte 64) ,sg ,sz))
       (unless (= present:*texcache-evicted* 0)
         (present:present-srvs-drop present:*texcache-evicted*)
         (present:host-dx12p-image-free present:*texcache-evicted*))
       (present:texcache-recheck-hash ,iv ,sz ,sg ,hash-form)
       (when (and (= present:*texcache-fresh* 1)
                  (/= (present:texcache-image ,iv) 0)
                  (>= (present:texcache-dirty-lo ,iv) (present:texcache-dirty-hi ,iv)))
         (if (<= ,sz (* 4 1024 1024))
             (if (= ,hash-form (present:texcache-hash ,iv))
                 (progn
                   (present:texcache-uploaded ,iv)
                   (present:texcache-set-check-serial ,iv ,sg)
                   (setq present:*texcache-fresh* 0))
                 (present:texcache-mark-dirty ,iv 0 #xFFFFFFFFFFFFFFFF))
             (progn
               (present:texcache-uploaded ,iv)
               (present:texcache-set-check-serial ,iv ,sg)
               (setq present:*texcache-fresh* 0))))
       (if (= present:*texcache-fresh* 1)
           (progn
             ,prep-form
             (multiple-value-bind (ok why)
                 (present:present-texture-upload ,p ,iv ,w ,h ,upload-d ,layers ,levels ,host-dxf ,dim-kind ,has-st)
               (declare (type (unsigned-byte 32) ok) (type (unsigned-byte 8) why))
               (if (= ok 0)
                   (values (,on-refuse why) 0)
                   (progn (present:texcache-clear-dirty ,iv)
                          (present:texcache-set-check-serial ,iv ,sg)
                          (present:texcache-set-hash ,iv (if (<= ,sz (* 4 1024 1024)) ,hash-form 0))
                          (values (present:texcache-image ,iv) 1)))))
           (values (present:texcache-image ,iv) 0)))))

(defmacro present-dx12gfx-bind-units (n e0 e1 resolve-call)
  "Resolve active texture units 0..N-1 across VS entry E0 and PS entry E1 -> 0 or refusal reason."
  (let ((blk (gensym "UNITS")) (v0 (gensym "E0")) (v1 (gensym "E1")))
    `(block ,blk
       (let ((,v0 ,e0) (,v1 ,e1))
         (declare (type (unsigned-byte 32) ,v0 ,v1))
         (present:present-units-unbind)
         (dotimes (u ,n 0)
           (let* ((w0 (present:progs-unit ,v0 u)) (vs-p (/= w0 #xFFFFFFFF))
                  (w (if vs-p w0 (present:progs-unit ,v1 u))))
             (declare (type (unsigned-byte 32) w0 w))
             (if (= w #xFFFFFFFF)
                 (present:present-unit-bind u 0 0)
                 (let ((why (,resolve-call (if vs-p (core:gfx-code shade-stage vertex) (core:gfx-code shade-stage fragment))
                                           (if vs-p ,v0 ,v1) u w)))
                   (declare (type (unsigned-byte 32) why))
                   (unless (= why 0) (return-from ,blk why))))))))))

(defmacro present-dx12gfx-sync-targets (p gva bytes wb-fn &optional keep-fn)
  (let ((pv (gensym "P")) (rc (gensym "RC")) (nv (gensym "N")))
    `(let ((,pv ,p) (,rc present:*rtcache*) (,nv 0))
       (declare (type (unsigned-byte 32) ,nv) (ignorable ,rc))
       (when (/= (present:pr-open ,pv) 0)
         (present:do-rtcache-overlapping (i ,gva ,bytes :dirty-only t)
           ,@(if keep-fn
                 `((when (,keep-fn (aref (present:rtc-address ,rc) i))
                     (,wb-fn ,pv i)
                     (setq ,nv (+ ,nv 1))))
                 `((,wb-fn ,pv i)
                   (setq ,nv (+ ,nv 1))))))
       ,nv)))

(defmacro present-dx12gfx-evict-target (p slot address wb-fn)
  (let ((pv (gensym "P")) (sv (gensym "SLOT")) (av (gensym "ADDR")) (rc (gensym "RC")))
    `(let ((,pv ,p) (,sv ,slot) (,av ,address) (,rc present:*rtcache*))
       (when (and (/= (aref (present:rtc-dirty ,rc) ,sv) 0) (/= (aref (present:rtc-address ,rc) ,sv) ,av))
         (,wb-fn ,pv ,sv))
       (present:present-srvs-drop (aref (present:rtc-image ,rc) ,sv)) nil)))

(defmacro present-dx12gfx-clear-gfx (p src-gfx valid-va-fn &optional (s 'present:*dx12gfx*))
  (let ((pv (gensym "P")) (pg (gensym "PG")) (im (gensym "IMG")) (st (gensym "S")))
    `(let* ((,pv ,p) (,st ,s) (,pg (present:dgx-gfx ,st)))
       (present:present-copy-gfx ,pg ,src-gfx)
       (dotimes (i 8) (unless (,valid-va-fn (core:gfx-ref ,pg attachment i address))
                        (setf (core:gfx-ref ,pg attachment i address) 0)))
       (unless (,valid-va-fn (core:gfx-ref ,pg depth-attachment address))
         (setf (core:gfx-ref ,pg depth-attachment address) 0))
       (let ((,im (present:present-clear ,pv ,pg)))
         (declare (type (unsigned-byte 32) ,im))
         (unless (= ,im 0) (setf (present:dgx-last-image ,st) ,im)) ,im))))

(defmacro present-dx12gfx-bind-constants (p g nslots cb-banks mask0 mask1 ps-base valid-va-fn clamp-fn)
  (let ((pv (gensym "P")) (gv (gensym "G")) (cb (gensym "CB")))
    `(let ((,pv ,p) (,gv ,g) (,cb ,cb-banks))
       (dotimes (e ,nslots)
         (let ((addr (core:gfx-ref ,gv constant-buffer e address)))
           (setf (core:gfx-ref ,gv constant-buffer e size)
                 (if (,valid-va-fn addr) (,clamp-fn addr (core:gfx-ref ,gv constant-buffer e size)) 0))))
       (if (and (= (present:present-bind-constants ,pv ,gv 0 ,cb ,mask0 0) 1)
                (= (present:present-bind-constants ,pv ,gv ,ps-base ,cb ,mask1 ,cb) 1)) 1 0))))

(defmacro present-dx12gfx-finish-draw (p pg vs ps on-refuse &optional (s 'present:*dx12gfx*))
  (let ((st (gensym "S")))
    `(let ((,st ,s))
       (multiple-value-bind (why img) (present:present-draw ,p ,pg ,vs ,ps)
         (declare (type (unsigned-byte 32) why img))
         (unless (= img 0) (setf (present:dgx-last-image ,st) img))
         (if (= why 1) 1 (progn (,on-refuse why) 0))))))

(defun present-dx12gfx-set-targets (color-img depth-img &optional (s *dx12gfx*))
  (declare (type u32 color-img depth-img) (type dx12gfx s))
  (setf (dgx-color-img s) color-img (dgx-depth-img s) depth-img)
  0)

(defun present-dx12gfx-dirty (&optional (s *dx12gfx*))
  (declare (type dx12gfx s))
  (setf (dgx-pso-dirty s) 1)
  0)

(defun present-dx12gfx-flush (src-gfx &optional (s *dx12gfx*))
  "Replay pending clear and draw serials from SRC-GFX using host DX12 state (dgx-gfx S) via dx12-op-case."
  (declare (type gfx src-gfx) (type dx12gfx s))
  (let ((dg (dgx-gfx s)) (cimg (dgx-color-img s)) (dimg (dgx-depth-img s)))
    (declare (type gfx dg) (type u32 cimg dimg))
    (when (/= cimg 0) (setf (gfx-ref dg attachment 0 view) (present-target-view cimg)))
    (when (/= dimg 0) (setf (gfx-depth-attachment-view dg) (present-target-view dimg)))
    (let ((cs (gfx-clear-serial src-gfx)))
      (declare (type u32 cs))
      (when (/= cs (dgx-clear-serial s))
        (setf (dgx-clear-serial s) cs)
        (let ((asp (gfx-clear-aspects src-gfx)))
          (declare (type u32 asp))
          (flet ((emit-clr (ci di r g b a ca)
                   (declare (type u32 ci di ca) (type single-float r g b a))
                   (present-clear-images ci di r g b a (gfx-clear-depth src-gfx) (gfx-clear-stencil src-gfx)
                                         (gfx-clear-x src-gfx) (gfx-clear-y src-gfx)
                                         (gfx-clear-width src-gfx) (gfx-clear-height src-gfx) ca)))
            (when (/= (logand asp 1) 0)
              (dx12-op-case clear (:aspects 1)
                (("ID3D12GraphicsCommandList" "ClearRenderTargetView")
                 (emit-clr cimg 0 (gfx-clear-r src-gfx) (gfx-clear-g src-gfx)
                           (gfx-clear-b src-gfx) (gfx-clear-a src-gfx) 1))))
            (when (/= (logand asp 6) 0)
              (dx12-op-case clear (:aspects 2)
                (("ID3D12GraphicsCommandList" "ClearDepthStencilView")
                 (emit-clr 0 dimg 0.0 0.0 0.0 1.0 (logand asp 6)))))))))
    (let ((ds (gfx-draw-serial src-gfx)))
      (declare (type u32 ds))
      (when (/= ds (dgx-draw-serial s))
        (setf (dgx-draw-serial s) ds)
        (when (= (dgx-pso-dirty s) 1)
          (present-pipeline dg)
          (setf (dgx-pso-dirty s) 0))
        (present-pass-views dg)
        (let ((direct (= (gfx-draw-kind src-gfx) (gfx-code draw-kind direct)))
              (cnt (gfx-draw-count src-gfx)) (fst (gfx-draw-first src-gfx)))
          (declare (type u32 cnt fst))
          (if (= (present-draw-call dg (if direct cnt 0) (gfx-draw-instances src-gfx)
                                    (if direct fst 0) (gfx-draw-first-instance src-gfx)
                                    (if direct 0 1) (if direct 0 cnt) (if direct 0 fst)
                                    (if direct 0 (gfx-draw-vertex-offset src-gfx)))
                 0)
              (maybe-prof-dispatch-skip 3)
              (maybe-prof-dispatch)))))
    0))

(defmacro present-dx12gfx-define-bridge (fmt-fn copy-fn step-fn guest-fmt-prefix)
  "Declare a guest-API -> DX12 core:texfmt bridge FMT-FN, core:gfx copier COPY-FN, and flush step STEP-FN."
  `(progn
     (core:define-texfmt-bridge ,fmt-fn ,guest-fmt-prefix "DXGI_FORMAT_")
     (core:define-gfx-copy-fn ,copy-fn :fmt-fn ,fmt-fn :src-first t)
     (defun ,step-fn (src-gfx dirty-p)
       (declare (type core:gfx src-gfx) (type u32 dirty-p))
       (when (/= dirty-p 0) (present-dx12gfx-dirty))
       (,copy-fn src-gfx (dgx-gfx *dx12gfx*))
       (present-dx12gfx-flush src-gfx))))

(defmacro present-dx12gfx-define-compute-shader (var-name len-name op-lambda ops)
  "Compile SSA OPS via grv-ops + OP-LAMBDA -> grvdxil-compile into static 65536-byte DXBC+DXIL array VAR-NAME."
  (let ((s-gl2 (intern "*GRV-GROUP-LOG2*" :isel)) (s-rst (intern "GRV-RESET" :isel))
        (s-ops (intern "GRV-OPS" :isel)) (s-cmp (intern "GRVDXIL-COMPILE" :isel))
        (s-why (intern "*GRVDXIL-WHY*" :isel)) (s-nb (intern "*GD-BYTES*" :isel))
        (s-gdm (intern "*GD-M*" :isel)))
    `(progn
       (declaim (type (simple-array u8 (65536)) ,var-name) (type u32 ,len-name))
       (defvar ,var-name
         (let ((a (make-array 65536 :element-type 'u8 :initial-element 0)) (,s-gl2 0))
           (,s-rst)
           (,s-ops ,ops ,op-lambda)
           (when (= (,s-cmp) 0) (error "dx12gfx: no DXIL container (~D)" ,s-why))
           (dotimes (i ,s-nb a) (setf (aref a i) (aref (isa.dxil:dxm-out ,s-gdm) i)))))
       (defconstant ,len-name ,s-nb))))
