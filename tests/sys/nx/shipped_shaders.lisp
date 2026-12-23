;;;; shipped_shaders.lisp - test Switch shipped-shader scanner (src/sys/nx/shipped.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx)

(defun test-put16 (buf off v)
  (declare (type (unsigned-byte 32) off v))
  (setf (aref buf off) (logand v #xFF)
        (aref buf (+ off 1)) (logand (ash v -8) #xFF)))

(defun test-put32 (buf off v)
  (declare (type (unsigned-byte 32) off v))
  (setf (aref buf off) (logand v #xFF)
        (aref buf (+ off 1)) (logand (ash v -8) #xFF)
        (aref buf (+ off 2)) (logand (ash v -16) #xFF)
        (aref buf (+ off 3)) (logand (ash v -24) #xFF)))

(defun test-sph-word (sph-type shader &optional (version 3))
  (logior sph-type (ash version 5) (ash shader 10)))

(defun test-put-gfx (buf off sph-word &optional (code-tag 0))
  (test-put32 buf off +nx-shipped-nvn-wrap+)
  (test-put32 buf (+ off +nx-shipped-wrap-bytes+) sph-word)
  (when (/= code-tag 0)
    (test-put32 buf (+ off +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+) code-tag)))

(defun test-put-cs (buf off declared-bytes &optional (rsv 0) (code-tag 0))
  (test-put32 buf off +nx-shipped-nvn-compute-wrap+)
  (test-put32 buf (+ off 4) declared-bytes)
  (test-put32 buf (+ off 8) rsv)
  (test-put32 buf (+ off 12) 0)
  (when (/= code-tag 0)
    (test-put32 buf (+ off +nx-shipped-wrap-bytes+) code-tag)))

(defun test-direct-gfx-hash (buf sph-off code-off code-bytes)
  (let ((acc +gfx-fnv-offset+)
        (words (ash code-bytes -2)))
    (dotimes (i 20)
      (setq acc (gfx-mix acc (nx-shipped-le32 buf (+ sph-off (ash i 2))))))
    (dotimes (i words)
      (setq acc (gfx-mix acc (nx-shipped-le32 buf (+ code-off (ash i 2))))))
    acc))

(defun test-shipped-shaders ()
  (let ((hdr (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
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
    (test-put-gfx buf #x000 (test-sph-word 1 1) #xAA01)
    ;; Valid FS at 0x100 (SPH 0x130, code 0x180, span 0x080 -> next wrap at 0x200)
    (test-put-gfx buf #x100 (test-sph-word 2 5) #xAA02)
    ;; Valid VertexA at 0x200 (SPH 0x230, code 0x280, span 0x080 -> next wrap at 0x300)
    (test-put-gfx buf #x200 (test-sph-word 1 0) #xAA03)
    ;; Valid GS at 0x300 (SPH 0x330, code 0x380, span 0x280 -> next valid wrap at 0x600)
    (test-put-gfx buf #x300 (test-sph-word 1 4) #xAA04)
    ;; Malformed: pixel type (2) with vertex shader (1) -> rejected
    (test-put-gfx buf #x400 (test-sph-word 2 1))
    ;; Malformed: SPH version 2 (not Maxwell version 3) -> rejected
    (test-put-gfx buf #x500 (test-sph-word 1 1 2))
    ;; Valid sized CS at 0x600 (no SPH, code 0x630, declared 0x090)
    (test-put-cs buf #x600 #x090 0 #xBB01)
    ;; False-positive CS magic at 0x700 with non-zero reserved word -> rejected
    (test-put-cs buf #x700 #x040 #x11223344)
    ;; False-positive CS magic at 0x740 with unaligned declared size (5) -> rejected
    (test-put-cs buf #x740 5)
    ;; False-positive CS magic at 0x780 with declared size past buffer end -> rejected
    (test-put-cs buf #x780 #x2000)
    ;; Valid unaligned-to-16 FS at 0x808 (SPH 0x838, code 0x888, span 0x078 -> next at 0x900)
    (test-put-gfx buf #x808 (test-sph-word 2 5) #xAA05)
    ;; Valid unsized CS at 0x900 (no SPH, code 0x930, span 0x6D0 -> end of 0x1000)
    (test-put-cs buf #x900 0 0 #xBB02)
    (let ((n (nx-shipped-scan-buffer scan buf #x1000)))
      (format t "container ~D dedup=~D~%" n (nx-shipped-dedup-hits scan))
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
                (nx-shipped-code-bytes scan 0))))

    ;; 5. Synthetic little-endian SARC with 2 members:
    ;;    Member 0 [0x000..0x200): VS (0x000, tag 0xCAFE0001) + FS (0x100, tag 0xCAFE0002)
    ;;    Member 1 [0x200..0x300): exact duplicate VS (0x200, tag 0xCAFE0001) -> dedup hit = 1
    (let ((sarc (make-array #x400 :element-type '(unsigned-byte 8) :initial-element 0)))
      (test-put32 sarc #x00 #x43524153) ; "SARC"
      (test-put16 sarc #x04 #x14)       ; header size
      (test-put16 sarc #x06 #xFEFF)     ; little-endian BOM
      (test-put32 sarc #x08 #x400)      ; file size
      (test-put32 sarc #x0C #x100)      ; data offset
      (test-put32 sarc #x14 #x54414653) ; "SFAT"
      (test-put16 sarc #x18 #x0C)       ; SFAT header size
      (test-put16 sarc #x1A 2)          ; 2 nodes
      ;; Node 0: [0x000, 0x200)
      (test-put32 sarc (+ #x20 8) #x000)
      (test-put32 sarc (+ #x20 12) #x200)
      ;; Node 1: [0x200, 0x300)
      (test-put32 sarc (+ #x30 8) #x200)
      (test-put32 sarc (+ #x30 12) #x300)
      ;; Member 0 shaders (abs 0x100 and 0x200)
      (test-put-gfx sarc #x100 (test-sph-word 1 1) #xCAFE0001)
      (test-put-gfx sarc #x200 (test-sph-word 2 5) #xCAFE0002)
      ;; Member 1 duplicate VS (abs 0x300, identical SPH + 0x80 bytes of code)
      (test-put-gfx sarc #x300 (test-sph-word 1 1) #xCAFE0001)
      (let* ((n (nx-shipped-scan-container scan sarc #x400))
             (expect-h0 (test-direct-gfx-hash sarc #x130 #x180 #x80))
             (expect-h1 (test-direct-gfx-hash sarc #x230 #x280 #x80)))
        (format t "sarc ~D dedup=~D hash-match=~D ~D~%"
                n
                (nx-shipped-dedup-hits scan)
                (if (= (nx-shipped-hash scan 0) expect-h0) 1 0)
                (if (= (nx-shipped-hash scan 1) expect-h1) 1 0))
        (dotimes (i n)
          (format t "  ~D stage=~D wrap=#x~X sph=#x~X code=#x~X bytes=#x~X~%"
                  i
                  (nx-shipped-stage scan i)
                  (nx-shipped-wrap-off scan i)
                  (nx-shipped-sph-off scan i)
                  (nx-shipped-code-off scan i)
                  (nx-shipped-code-bytes scan i))))

      ;; 6. Malformed SARC: OOB node-data-end > len -> 0 cleanly
      (test-put32 sarc (+ #x30 12) #x500)
      (let ((bad-node (nx-shipped-scan-container scan sarc #x400)))
        ;; OOB data-off > len -> 0 cleanly
        (test-put32 sarc #x0C #x900)
        (let ((bad-data (nx-shipped-scan-container scan sarc #x400)))
          (format t "sarc-bad ~D ~D~%" bad-node bad-data))))))

(test-shipped-shaders)
