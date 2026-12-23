;;;; shipped_shaders.lisp - test Switch shipped-shader scanner (src/sys/nx/shipped.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx)

(defun test-put32 (buf off v)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type (unsigned-byte 32) off v))
  (setf (aref buf off) (logand v #xFF)
        (aref buf (+ off 1)) (logand (ash v -8) #xFF)
        (aref buf (+ off 2)) (logand (ash v -16) #xFF)
        (aref buf (+ off 3)) (logand (ash v -24) #xFF)))

(defun test-sph-word (sph-type shader &optional (version 3))
  (logior sph-type (ash version 5) (ash shader 10)))

(defun test-put-gfx (buf off sph-word)
  (test-put32 buf off +nx-shipped-nvn-wrap+)
  (test-put32 buf (+ off +nx-shipped-wrap-bytes+) sph-word))

(defun test-put-cs (buf off declared-bytes &optional (rsv 0))
  (test-put32 buf off +nx-shipped-nvn-compute-wrap+)
  (test-put32 buf (+ off 4) declared-bytes)
  (test-put32 buf (+ off 8) rsv)
  (test-put32 buf (+ off 12) 0))

(defun test-shipped-shaders ()
  (let ((scan (make-nx-shipped-scan))
        (hdr (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; 1. Container kind classification
    (test-put32 hdr 0 #x48534E42) ; "BNSH"
    (let ((k-bnsh (nx-shipped-kind hdr 8)))
      (test-put32 hdr 0 #x307A6159) ; "Yaz0"
      (let ((k-yaz0 (nx-shipped-kind hdr 8)))
        (test-put32 hdr 0 #xFD2FB528) ; zstd
        (let ((k-zstd (nx-shipped-kind hdr 8)))
          (test-put32 hdr 0 #xDEADBEEF) ; unknown
          (format t "kind ~D ~D ~D ~D ~D~%"
                  k-bnsh k-yaz0 k-zstd (nx-shipped-kind hdr 8)
                  (nx-shipped-kind hdr 2))))))

  ;; 2. Synthetic container with wrapped VS, FS, VertexA, GS, CS (sized + unsized),
  ;;    plus malformed wrappers & false-positive magic bytes
  (let ((scan (make-nx-shipped-scan))
        (buf (make-array #x1000 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; Valid VS at 0x000 (SPH 0x030, code 0x080, span 0x080 -> next wrap at 0x100)
    (test-put-gfx buf #x000 (test-sph-word 1 1))
    ;; Valid FS at 0x100 (SPH 0x130, code 0x180, span 0x080 -> next wrap at 0x200)
    (test-put-gfx buf #x100 (test-sph-word 2 5))
    ;; Valid VertexA at 0x200 (SPH 0x230, code 0x280, span 0x080 -> next wrap at 0x300)
    (test-put-gfx buf #x200 (test-sph-word 1 0))
    ;; Valid GS at 0x300 (SPH 0x330, code 0x380, span 0x280 -> next valid wrap at 0x600)
    (test-put-gfx buf #x300 (test-sph-word 1 4))
    ;; Malformed: pixel type (2) with vertex shader (1) -> rejected
    (test-put-gfx buf #x400 (test-sph-word 2 1))
    ;; Malformed: SPH version 2 (not Maxwell version 3) -> rejected
    (test-put-gfx buf #x500 (test-sph-word 1 1 2))
    ;; Valid sized CS at 0x600 (no SPH, code 0x630, declared 0x090)
    (test-put-cs buf #x600 #x090)
    ;; False-positive CS magic at 0x700 with non-zero reserved word -> rejected
    (test-put-cs buf #x700 #x040 #x11223344)
    ;; False-positive CS magic at 0x740 with unaligned declared size (5) -> rejected
    (test-put-cs buf #x740 5)
    ;; False-positive CS magic at 0x780 with declared size past buffer end -> rejected
    (test-put-cs buf #x780 #x2000)
    ;; Valid unaligned-to-16 FS at 0x808 (SPH 0x838, code 0x888, span 0x078 -> next at 0x900)
    (test-put-gfx buf #x808 (test-sph-word 2 5))
    ;; Valid unsized CS at 0x900 (no SPH, code 0x930, span 0x6D0 -> end of 0x1000)
    (test-put-cs buf #x900 0)
    (let ((n (nx-shipped-scan-buffer scan buf #x1000)))
      (format t "container ~D~%" n)
      (dotimes (i n)
        (format t "  ~D stage=~D wrap=#x~X sph=#x~X code=#x~X bytes=#x~X~%"
                i
                (nx-shipped-stage scan i)
                (nx-shipped-wrap-off scan i)
                (nx-shipped-sph-off scan i)
                (nx-shipped-code-off scan i)
                (nx-shipped-code-bytes scan i))))

    ;; 3. Truncated graphics wrapper (SPH runs past end) -> 0
    (let ((trunc (make-array (+ +nx-shipped-wrap-bytes+ #x40)
                             :element-type '(unsigned-byte 8)
                             :initial-element 0)))
      (test-put-gfx trunc 0 (test-sph-word 1 1))
      (format t "truncated ~D~%"
              (nx-shipped-scan-buffer scan trunc (length trunc))))

    ;; 4. Bare NVN shader file (0x19866891, SPH at 0xB50, ignores inner false wrapper at 0x400)
    (let ((bare (make-array (+ +nx-shipped-nvn-file-sph+ #x100)
                            :element-type '(unsigned-byte 8)
                            :initial-element 0)))
      (test-put32 bare 0 +nx-shipped-nvn-file+)
      (test-put-gfx bare #x400 (test-sph-word 1 1))
      (test-put32 bare +nx-shipped-nvn-file-sph+ (test-sph-word 2 5))
      (let ((n (nx-shipped-scan-buffer scan bare (length bare))))
        (format t "bare ~D stage=~D sph=#x~X code=#x~X bytes=#x~X~%"
                n
                (nx-shipped-stage scan 0)
                (nx-shipped-sph-off scan 0)
                (nx-shipped-code-off scan 0)
                (nx-shipped-code-bytes scan 0))))))

(test-shipped-shaders)
