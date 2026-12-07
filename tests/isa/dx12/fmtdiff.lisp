;; Every DXGI format plan against the format primitives' meaning
;; (src/isa/dx12/format.lisp): random guest texels through the plan's
;; transform (copy, byte swap, repack) into the DXGI host format, both read
;; as canonical values (TEXFMT-TEXEL), the host's through the plan's view
;; swizzle, must agree.

(in-package :isa.dx12)

(defvar *fd-seed* 20261207)
(defun fd-byte ()
  (setq *fd-seed* (ldb (byte 64 0) (+ (* *fd-seed* 6364136223846793005) 1442695040888963407)))
  (ldb (byte 8 40) *fd-seed*))

(defconstant +fd-guest+ #x10000)
(defconstant +fd-host+ #x20000)

(defmacro fd-read (n o) `(mem-read ,(* 8 n) (+ src ,o)))
(defmacro fd-write (n o v) `(mem-write ,(* 8 n) (+ dst ,o) ,v :le))

(defun fd-repack (code use)
  (let ((src +fd-guest+) (dst +fd-host+))
    (declare (ignorable src dst))
    (case use
      (:texture (dx12-repack code :texture fd-read fd-write))
      (:shadow (dx12-repack code :shadow fd-read fd-write))
      (:vertex (dx12-repack code :vertex fd-read fd-write))
      (:color (dx12-repack code :color fd-read fd-write))
      (t (dx12-repack code :depth fd-read fd-write)))))

(defun fd-apply (g p use)
  (let ((tr (getf p :transform)) (n (core::texfmt-block-bytes g)))
    (dotimes (i 16) (mem-write 8 (+ +fd-host+ i) 0))
    (cond ((eq tr :repack) (fd-repack (tf-code g) use))
          (t (dotimes (i n)
               (mem-write 8 (+ +fd-host+ i) (mem-read 8 (+ +fd-guest+ (core::texfmt-transform-byte tr i)))))))))

(defun fd-channel (v i) (ldb (byte 32 (* 32 (- 3 i))) v))

(defun fd-tolerance (g p ch)
  (if (not (symbolp ch))
      0.0
      (let* ((gf (core::texfmt-field g ch))
             (hname (cdr (assoc (symbol-name ch) (getf p :assignment) :key #'symbol-name :test #'string=)))
             (hf (and hname (core::texfmt-field (getf p :host) hname))))
        (if (and hf (member (symbol-name (third hf)) '("UNORM" "SNORM") :test #'string=)
                 (/= (second hf) (second gf)))
            (/ 1.0 (float (1- (ash 1 (if (string= (symbol-name (third hf)) "SNORM") (1- (second hf)) (second hf))))
                          1.0))
            0.0))))

(defun fd-agree-p (a b tol)
  (or (= a b)
      (and (fnan-p :f32 a) (fnan-p :f32 b))
      (and (not (fnan-p :f32 a)) (not (fnan-p :f32 b))
           (<= (abs (- (bits-f32 a) (bits-f32 b))) (+ tol 1e-7)))))

(defun fd-check (use g p)
  (let* ((host (getf p :host)) (sw (texfmt-swizzle g p)) (bad nil))
    (format t "~(~A ~A~) -> ~A ~(~S~): " use (tf-name g) (tf-name host) (getf p :transform))
    (cond ((tf-codec g) (format t "the same codec, copied~%"))
          ((or (= (texfmt-texel-p (tf-code g)) 0) (= (texfmt-texel-p (tf-code host)) 0))
           (format t "no canonical value (~A)~%" (if (= (texfmt-texel-p (tf-code g)) 0) "guest" "host")))
          (t
           (dotimes (k 32)
             (unless bad
               (dotimes (i (core::texfmt-block-bytes g)) (mem-write 8 (+ +fd-guest+ i) (fd-byte)))
               (fd-apply g p use)
               (let ((gv (texfmt-texel (tf-code g) +fd-guest+)) (hv (texfmt-texel (tf-code host) +fd-host+)))
                 (loop for ch in (tf-channels g) for s in sw for i from 0
                       for want = (fd-channel gv i)
                       for got = (case s (:zero 0) (:one #x3F800000) (:r (fd-channel hv 0)) (:g (fd-channel hv 1))
                                   (:b (fd-channel hv 2)) (t (fd-channel hv 3)))
                       unless (fd-agree-p want got (fd-tolerance g p ch))
                         do (setq bad (list k i want got)) (return)))))
           (if bad
               (format t "texel ~D channel ~D: guest ~8,'0X host ~8,'0X~%" (first bad) (second bad) (third bad)
                       (fourth bad))
               (format t "32 texels agree~%"))))))

(dolist (use '(:texture :shadow :vertex :color :depth))
  (dolist (g (dx12-guest-formats use))
    (let ((p (dx12-plan g use)))
      (when p (fd-check use g p)))))
(format t "d24s8 -> ~A~%" (tf-name (getf (dx12-plan (texfmt-find #x12102) :depth) :host)))
(format t "srgb(RGBA8) -> ~D~%" (dx12-srgb-format (dx12-value DXGI_FORMAT_R8G8B8A8_UNORM)))
(format t "depth-p(D24S8)=~S depth-p(RGBA8)=~S~%"
        (dx12-depth-format-p (dx12-value DXGI_FORMAT_D24_UNORM_S8_UINT))
        (dx12-depth-format-p (dx12-value DXGI_FORMAT_R8G8B8A8_UNORM)))
