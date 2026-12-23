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

(defun test-put-be32 (buf off v)
  (declare (type (unsigned-byte 32) off v))
  (setf (aref buf off) (logand (ash v -24) #xFF)
        (aref buf (+ off 1)) (logand (ash v -16) #xFF)
        (aref buf (+ off 2)) (logand (ash v -8) #xFF)
        (aref buf (+ off 3)) (logand v #xFF)))

(defun test-yaz0-encode (src src-len dst)
  "Simple Yaz0 encoder emitting literals, 2-byte back-refs, overlapping RLE (dist=1),
and 3-byte extended-length matches (>= 18 bytes) to exercise every decoder path."
  (test-put32 dst 0 #x307A6159) ; "Yaz0"
  (test-put-be32 dst 4 src-len)
  (test-put32 dst 8 0)
  (test-put32 dst 12 0)
  (let ((sp 0) (dp 16))
    (do () ((>= sp src-len))
      (let ((flag-pos dp)
            (flags 0)
            (bit 0))
        (setq dp (+ dp 1))
        (do () ((or (>= bit 8) (>= sp src-len)))
          (let ((best-len 0)
                (best-dist 0))
            ;; Check overlapping RLE (dist = 1) first for long zero runs (exercises 3-byte extended length)
            (when (> sp 0)
              (let ((b (aref src (- sp 1)))
                    (run 0))
                (do () ((or (>= (+ sp run) src-len) (>= run 273) (/= (aref src (+ sp run)) b)))
                  (setq run (+ run 1)))
                (when (>= run 3)
                  (setq best-len run best-dist 1))))
            ;; Also check a 2-byte match at dist = #x100 (for repeated blocks) if RLE didn't beat it
            (when (and (< best-len 16) (>= sp #x100))
              (let ((run 0))
                (do () ((or (>= (+ sp run) src-len) (>= run 17)
                            (/= (aref src (+ sp run)) (aref src (+ (- sp #x100) run)))))
                  (setq run (+ run 1)))
                (when (> run best-len)
                  (setq best-len run best-dist #x100))))
            (if (>= best-len 3)
                (let ((d (- best-dist 1)))
                  (if (>= best-len #x12)
                      (progn
                        (setf (aref dst dp) (logand (ash d -8) #x0F)
                              (aref dst (+ dp 1)) (logand d #xFF)
                              (aref dst (+ dp 2)) (- best-len #x12))
                        (setq dp (+ dp 3)))
                      (progn
                        (setf (aref dst dp) (logior (ash (- best-len 2) 4) (logand (ash d -8) #x0F))
                              (aref dst (+ dp 1)) (logand d #xFF))
                        (setq dp (+ dp 2))))
                  (setq sp (+ sp best-len)))
                (progn
                  (setq flags (logior flags (ash #x80 (- bit))))
                  (setf (aref dst dp) (aref src sp))
                  (setq sp (+ sp 1) dp (+ dp 1)))))
          (setq bit (+ bit 1)))
        (setf (aref dst flag-pos) flags)))
    dp))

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
    ;; Place sentinel padding in +0x30..+0xFF to prove compute code starts at +0x100
    (test-put32 buf (+ off #x30) #xDEADBEEF)
    (test-put32 buf (+ off +nx-shipped-compute-wrap-bytes+) code-tag)))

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
    ;; Valid sized CS at 0x600 (no SPH, code 0x700, declared 0x080)
    (test-put-cs buf #x600 #x080 0 #xBB01)
    ;; False-positive CS magic at 0x780 with non-zero reserved word -> rejected
    (test-put-cs buf #x780 #x040 #x11223344)
    ;; False-positive CS magic at 0x7A0 with unaligned declared size (5) -> rejected
    (test-put-cs buf #x7A0 5)
    ;; False-positive CS magic at 0x7C0 with declared size past buffer end -> rejected
    (test-put-cs buf #x7C0 #x2000)
    ;; Valid unaligned-to-16 (8-byte aligned) FS at 0x808 (SPH 0x838, code 0x888, span 0x078 -> next at 0x900)
    (test-put-gfx buf #x808 (test-sph-word 2 5) #xAA05)
    ;; Valid unsized CS at 0x900 (no SPH, code 0xA00, span 0x600 -> end of 0x1000)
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
                  (nx-shipped-code-bytes scan i)))

        ;; 6. Yaz0 -> SARC -> NVN pipeline: compress the valid SARC with Yaz0 (exercising
        ;;    literals, 2-byte back-refs, overlapping RLE, and 3-byte extended length)
        (let* ((comp (make-array #x600 :element-type '(unsigned-byte 8) :initial-element 0))
               (scratch (make-array #x400 :element-type '(unsigned-byte 8) :initial-element 0))
               (comp-len (test-yaz0-encode sarc #x400 comp))
               (yn (nx-shipped-scan-yaz0 scan comp comp-len scratch #x400)))
          (format t "yaz0 ~D dedup=~D hash-match=~D ~D~%"
                  yn
                  (nx-shipped-dedup-hits scan)
                  (if (= (nx-shipped-hash scan 0) expect-h0) 1 0)
                  (if (= (nx-shipped-hash scan 1) expect-h1) 1 0))
          ;; Malformed Yaz0: truncated stream, oversized uncomp-size, and OOB dist > dp
          (let ((y-trunc (nx-shipped-yaz0-decompress comp 20 scratch #x400))
                (y-over (nx-shipped-yaz0-decompress comp comp-len scratch #x100))
                (bad-dist (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0)))
            (test-put32 bad-dist 0 #x307A6159)
            (test-put-be32 bad-dist 4 16)
            (setf (aref bad-dist 16) 0  ; bit 7 = 0 (back-ref at dp = 0 -> dist >= 1 > dp)
                  (aref bad-dist 17) #x10
                  (aref bad-dist 18) #x00)
            (format t "yaz0-bad ~D ~D ~D~%"
                    y-trunc y-over
                    (nx-shipped-yaz0-decompress bad-dist 24 scratch #x400)))))

      ;; 7. Malformed SARC: OOB node-data-end > len -> 0 cleanly
      (test-put32 sarc (+ #x30 12) #x500)
      (let ((bad-node (nx-shipped-scan-container scan sarc #x400)))
        ;; OOB data-off > len -> 0 cleanly
        (test-put32 sarc #x0C #x900)
        (let ((bad-data (nx-shipped-scan-container scan sarc #x400)))
          (format t "sarc-bad ~D ~D~%" bad-node bad-data))))

    ;; 8. Misaligned graphics wrapper (at = 4 -> code-off = 0x84, mod 8 = 4) -> rejected
    (let ((mis (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0)))
      (test-put-gfx mis 4 (test-sph-word 1 1) #x1234)
      (format t "misaligned ~D~%" (nx-shipped-scan-buffer scan mis #x200)))

    ;; 9. False compute wrapper with large declared size does NOT skip a real shader behind it
    (let ((shadow (make-array #x400 :element-type '(unsigned-byte 8) :initial-element 0)))
      (test-put-cs shadow #x000 #x200 0 #xCC01)
      (test-put-gfx shadow #x180 (test-sph-word 1 1) #xCC02)
      (let ((n (nx-shipped-scan-buffer scan shadow #x400)))
        (format t "cs-no-skip ~D ovf=~D" n (nx-shipped-overflow-p scan))
        (dotimes (i n)
          (format t " [~D:#x~X:#x~X]"
                  (nx-shipped-stage scan i)
                  (nx-shipped-code-off scan i)
                  (nx-shipped-code-bytes scan i)))
        (format t "~%")))))

(test-shipped-shaders)
