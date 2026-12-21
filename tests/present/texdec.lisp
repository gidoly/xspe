;; GPU compute decode shaders (src/present/texdec.lisp): build SPIR-V modules
;; for BC1..BC7, E5B9G9R9, and ASTC via SX from lib/texfmt/bc.lisp and lib/texfmt/astc.lisp,
;; checking magic word, overflow-free word count, and writing .spv binaries
;; when *TEXDEC-OUT* is bound for spirv-val: tests/present/texdec.cmake defines
;; it, the only definition (a name has one: ctil refuses a second, 55b69c579),
;; as tests/isa/spirv/module.lisp's *SPV-OUT*.
(in-package :present)

(dolist (entry (list (cons "BC1" +texdec-bc1+)
                     (cons "BC2" +texdec-bc2+)
                     (cons "BC3" +texdec-bc3+)
                     (cons "BC4 UNORM" +texdec-bc4-unorm+)
                     (cons "BC4 SNORM" +texdec-bc4-snorm+)
                     (cons "BC5 UNORM" +texdec-bc5-unorm+)
                     (cons "BC5 SNORM" +texdec-bc5-snorm+)
                     (cons "BC6H UF16" +texdec-bc6h-uf16+)
                     (cons "BC6H SF16" +texdec-bc6h-sf16+)
                     (cons "BC7" +texdec-bc7+)
                     (cons "E5B9G9R9" +texdec-e5b9g9r9+)
                     (cons "ASTC" +texdec-astc+)
                     (cons "ETC2 RGB" +texdec-etc2-rgb+)
                     (cons "ETC2 RGB A1" +texdec-etc2-rgb-a1+)
                     (cons "ETC2 RGBA" +texdec-etc2-rgba+)
                     (cons "EAC R11 UNORM" +texdec-eac-unorm+)
                     (cons "EAC R11 SNORM" +texdec-eac-snorm+)
                     (cons "EAC RG11 UNORM" +texdec-eacx2-unorm+)
                     (cons "EAC RG11 SNORM" +texdec-eacx2-snorm+)))
  (let* ((n (texdec-build-module (cdr entry)))
         (ok (and (> n 5) (= (aref *present-spv-words* 0) #x07230203)
                  (= (isa.spirv::spvm-overflow *present-spv*) 0))))
    (when (and ok (boundp '*texdec-out*))
      (let ((path (format nil "~A/texdec_~D.spv" (symbol-value '*texdec-out*) (cdr entry))))
        (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
          (dotimes (i n)
            (let ((w (aref *present-spv-words* i)))
              (write-byte (ldb (byte 8 0) w) s)
              (write-byte (ldb (byte 8 8) w) s)
              (write-byte (ldb (byte 8 16) w) s)
              (write-byte (ldb (byte 8 24) w) s))))))
    (format t "~:[FAIL~;ok~] ~A SPIR-V (magic #x~8,'0X)~%"
            ok (car entry) (aref *present-spv-words* 0))))
