;; GPU compute decode shaders (src/present/texdec.lisp): build SPIR-V modules
;; for BC1, BC2, BC3, BC4 UNORM/SNORM, and BC5 UNORM/SNORM via SX, checking
;; the SPIR-V magic word and non-zero word count.
(in-package :present)

(dolist (entry (list (cons "BC1" +texdec-bc1+)
                     (cons "BC2" +texdec-bc2+)
                     (cons "BC3" +texdec-bc3+)
                     (cons "BC4 UNORM" +texdec-bc4-unorm+)
                     (cons "BC4 SNORM" +texdec-bc4-snorm+)
                     (cons "BC5 UNORM" +texdec-bc5-unorm+)
                     (cons "BC5 SNORM" +texdec-bc5-snorm+)))
  (let* ((n (texdec-build-module (cdr entry)))
         (ok (and (> n 5) (= (aref *present-spv-words* 0) #x07230203))))
    (format t "~:[FAIL~;ok~] ~A SPIR-V (~D words, magic #x~8,'0X)~%"
            ok (car entry) n (aref *present-spv-words* 0))))
