;;;; shipped.lisp - Switch shipped-shader container scanner (pre-translation discovery).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Scans guest program or archive byte buffers (including SARC archives) for
;;;; NVN/Switch 0x30-byte shader wrappers + 0x50-byte Maxwell SPH headers (and
;;;; bare NVN shader files), extracting (wrap-off, sph-off, code-off, code-bytes,
;;;; stage, hash) descriptors without consing and deduplicating identical shaders
;;;; using mx-program-hash-compatible 64-bit FNV-1a (core:gfx-mix).
;;;; Host-backend neutral: Vulkan, DX12, and raw GPU translators can feed
;;;; discovered shaders into their program caches ahead of the first draw.

(in-package :sys.nx)

(export '(+nx-shipped-skip+ +nx-shipped-scan+ +nx-shipped-yaz0+ +nx-shipped-zstd+
          +nx-shipped-nvn-wrap+ +nx-shipped-nvn-compute-wrap+ +nx-shipped-nvn-file+
          +nx-shipped-wrap-bytes+ +nx-shipped-compute-wrap-bytes+
          +nx-shipped-sph-bytes+ +nx-shipped-nvn-file-sph+
          +nx-shipped-no-sph+
          +nx-shipped-stage-none+ +nx-shipped-stage-vs+ +nx-shipped-stage-tcs+
          +nx-shipped-stage-tes+ +nx-shipped-stage-gs+ +nx-shipped-stage-fs+
          +nx-shipped-stage-cs+ +nx-shipped-stage-vertex-a+
          +nx-shipped-max+
          nx-shipped-scan make-nx-shipped-scan
          nx-shipped-scan-reset nx-shipped-kind nx-shipped-sph-stage
          nx-shipped-shader-hash
          nx-shipped-scan-range nx-shipped-scan-buffer
          nx-shipped-scan-sarc nx-shipped-scan-container
          nx-shipped-yaz0-decompress nx-shipped-scan-yaz0
          nx-shipped-count nx-shipped-stage nx-shipped-wrap-off
          nx-shipped-sph-off nx-shipped-code-off nx-shipped-code-bytes
          nx-shipped-hash nx-shipped-dedup-hits nx-shipped-overflow-p
          nx-ss-hash nx-ss-dedup-hits nx-ss-overflow
          nx-shipped-stage->gfx-stage
          nx-shipped-prewarm-stats make-nx-shipped-prewarm-stats
          nx-shipped-prewarm-reset nx-shipped-prewarm
          nx-spw-scanned nx-spw-translated nx-spw-already-known
          nx-spw-skipped nx-spw-failed nx-spw-budget-stopped))

;; Container classification results
(defconstant +nx-shipped-skip+ 0)
(defconstant +nx-shipped-scan+ 1)
(defconstant +nx-shipped-yaz0+ 2)
(defconstant +nx-shipped-zstd+ 3)

;; NVN/Switch wrapper and file magics (little-endian 32-bit words).
;; [SCARLETNX] src/nx/gpu/shader/shipped.c, src/nx/gpu/vk/compute.c, docs/layers/gpu/nvn.md
(defconstant +nx-shipped-nvn-wrap+ #x12345678)         ; graphics wrapper, 0x30 bytes before SPH
(defconstant +nx-shipped-nvn-compute-wrap+ #x12345679) ; compute wrapper, 0x100 bytes before code
(defconstant +nx-shipped-nvn-file+ #x19866891)         ; bare NVN shader file, SPH at 0xB50
(defconstant +nx-shipped-wrap-bytes+ #x30)
(defconstant +nx-shipped-compute-wrap-bytes+ #x100)
(defconstant +nx-shipped-sph-bytes+ #x50)
(defconstant +nx-shipped-nvn-file-sph+ #xB50)
(defconstant +nx-shipped-no-sph+ #xFFFFFFFF)

;; Decoded shader stage codes
(defconstant +nx-shipped-stage-none+ 0)
(defconstant +nx-shipped-stage-vs+ 1)
(defconstant +nx-shipped-stage-tcs+ 2)
(defconstant +nx-shipped-stage-tes+ 3)
(defconstant +nx-shipped-stage-gs+ 4)
(defconstant +nx-shipped-stage-fs+ 5)
(defconstant +nx-shipped-stage-cs+ 6)
(defconstant +nx-shipped-stage-vertex-a+ 7)

;; Descriptor table capacity per scan
(defconstant +nx-shipped-max+ 4096)
(defconstant +nx-shipped-ht-cap+ 8192)
(defconstant +nx-shipped-ht-mask+ 8191)

(defstruct (nx-shipped-scan (:conc-name nx-ss-))
  (count 0 :type (unsigned-byte 32))
  (dedup-hits 0 :type (unsigned-byte 32))
  (overflow 0 :type (unsigned-byte 8))
  (stage (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
         :type (simple-array (unsigned-byte 8) (4096)))
  (wrap-off (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (4096)))
  (sph-off (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (4096)))
  (code-off (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (4096)))
  (code-bytes (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
              :type (simple-array (unsigned-byte 32) (4096)))
  (sized (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
         :type (simple-array (unsigned-byte 8) (4096)))
  (hash (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (4096)))
  (ht (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 4096)
      :type (simple-array (unsigned-byte 32) (8192))))

(defun nx-shipped-le16 (buf off)
  "Read a 16-bit little-endian halfword from BUF at OFF."
  (declare (type (unsigned-byte 32) off))
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)))

(defun nx-shipped-be16 (buf off)
  "Read a 16-bit big-endian halfword from BUF at OFF."
  (declare (type (unsigned-byte 32) off))
  (logior (ash (aref buf off) 8)
          (aref buf (+ off 1))))

(defun nx-shipped-le32 (buf off)
  "Read a 32-bit little-endian word from BUF at OFF."
  (declare (type (unsigned-byte 32) off))
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)
          (ash (aref buf (+ off 2)) 16)
          (ash (aref buf (+ off 3)) 24)))

(defun nx-shipped-be32 (buf off)
  "Read a 32-bit big-endian word from BUF at OFF."
  (declare (type (unsigned-byte 32) off))
  (logior (ash (aref buf off) 24)
          (ash (aref buf (+ off 1)) 16)
          (ash (aref buf (+ off 2)) 8)
          (aref buf (+ off 3))))

(defun nx-shipped-u16 (buf off be-p)
  (declare (type (unsigned-byte 32) off) (type (unsigned-byte 8) be-p))
  (if (/= be-p 0) (nx-shipped-be16 buf off) (nx-shipped-le16 buf off)))

(defun nx-shipped-u32 (buf off be-p)
  (declare (type (unsigned-byte 32) off) (type (unsigned-byte 8) be-p))
  (if (/= be-p 0) (nx-shipped-be32 buf off) (nx-shipped-le32 buf off)))

(defun nx-shipped-scan-reset (scan)
  "Reset SCAN's descriptor count, dedup hash table, dedup counter, and overflow flag to 0 without reallocating."
  (declare (type nx-shipped-scan scan))
  (let ((ht (nx-ss-ht scan)))
    (dotimes (b +nx-shipped-ht-cap+)
      (setf (aref ht b) +nx-shipped-max+)))
  (setf (nx-ss-count scan) 0
        (nx-ss-dedup-hits scan) 0
        (nx-ss-overflow scan) 0)
  0)

(defun nx-shipped-kind (buf len)
  "Classify a guest file or container header in BUF[0..LEN) for shader scanning."
  (declare (type (unsigned-byte 32) len))
  (if (< len 4)
      +nx-shipped-skip+
      (let ((w (nx-shipped-le32 buf 0)))
        (declare (type (unsigned-byte 32) w))
        (cond
          ;; "Yaz0"
          ((= w #x307A6159) +nx-shipped-yaz0+)
          ;; zstd frame magic
          ((= w #xFD2FB528) +nx-shipped-zstd+)
          ;; "BNSH" (#x48534E42), "FSHA" (#x41485346), "BAHS" (#x53484142),
          ;; "SARC" (#x43524153), NVN wrappers, or bare NVN shader file
          ((or (= w #x48534E42)
               (= w #x41485346)
               (= w #x53484142)
               (= w #x43524153)
               (= w +nx-shipped-nvn-wrap+)
               (= w +nx-shipped-nvn-compute-wrap+)
               (= w +nx-shipped-nvn-file+))
           +nx-shipped-scan+)
          (t +nx-shipped-skip+)))))

(defun nx-shipped-sph-stage (buf off)
  "Decode Maxwell SPH version-3 stage from BUF at OFF, or +NX-SHIPPED-STAGE-NONE+."
  (declare (type (unsigned-byte 32) off))
  (let* ((w (nx-shipped-le32 buf off))
         (sph-type (logand w #x1F))
         (version (logand (ash w -5) #x1F))
         (shader (logand (ash w -10) #xF)))
    (declare (type (unsigned-byte 32) w sph-type version shader))
    (cond
      ((/= version 3) +nx-shipped-stage-none+)
      ((= sph-type 2)
       (if (= shader 5) +nx-shipped-stage-fs+ +nx-shipped-stage-none+))
      ((= sph-type 1)
       (cond
         ;; [SCARLETNX] shader = 0 is observed as paired VertexA in Switch titles
         ;; (beyond the published Maxwell SPH header table).
         ((= shader 0) +nx-shipped-stage-vertex-a+)
         ((= shader 1) +nx-shipped-stage-vs+)
         ((= shader 2) +nx-shipped-stage-tcs+)
         ((= shader 3) +nx-shipped-stage-tes+)
         ((= shader 4) +nx-shipped-stage-gs+)
         (t +nx-shipped-stage-none+)))
      (t +nx-shipped-stage-none+))))

(defun nx-shipped-shader-hash (buf sph-off code-off code-bytes)
  "Compute mx-program-hash-compatible 64-bit FNV-1a hash (core:gfx-mix) over little-endian
u32 words: 20 SPH words (when SPH-OFF /= +NX-SHIPPED-NO-SPH+) followed by CODE-BYTES/4 code words."
  (declare (type (unsigned-byte 32) sph-off code-off code-bytes))
  (let ((acc +gfx-fnv-offset+)
        (words (ash code-bytes -2)))
    (declare (type (unsigned-byte 64) acc)
             (type (unsigned-byte 32) words))
    (when (/= sph-off +nx-shipped-no-sph+)
      (dotimes (i 20)
        (setq acc (gfx-mix acc (nx-shipped-le32 buf (+ sph-off (ash i 2)))))))
    (dotimes (i words)
      (setq acc (gfx-mix acc (nx-shipped-le32 buf (+ code-off (ash i 2))))))
    acc))

(defun nx-shipped-ht-bucket (stage hash)
  "0..8191 open-addressed bucket for (STAGE, HASH) dedup."
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 64) hash))
  (let ((h (logxor hash (wrap 64 (* (the (unsigned-byte 64) stage) #x9E3779B97F4A7C15)))))
    (declare (type (unsigned-byte 64) h))
    (setq h (logxor h (ash h -33)))
    (setq h (wrap 64 (* h #xFF51AFD7ED558CCD)))
    (logand (ash h -32) +nx-shipped-ht-mask+)))

(defun nx-shipped-finalize-last (scan buf start-n)
  "Validate, hash, and O(1)-dedup the last provisional descriptor (if COUNT > START-N).
Drops descriptors with zero or non-8-byte-aligned code-bytes, or matching an earlier (stage, hash)."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 32) start-n))
  (let ((n (nx-ss-count scan)))
    (declare (type (unsigned-byte 32) n))
    (when (> n start-n)
      (let* ((idx (- n 1))
             (cb (aref (nx-ss-code-bytes scan) idx)))
        (declare (type (unsigned-byte 32) idx cb))
        (if (or (= cb 0) (/= (logand cb 7) 0))
            (setf (nx-ss-count scan) idx)
            (let* ((st (aref (nx-ss-stage scan) idx))
                   (h (nx-shipped-shader-hash buf
                                              (aref (nx-ss-sph-off scan) idx)
                                              (aref (nx-ss-code-off scan) idx)
                                              cb))
                   (ht (nx-ss-ht scan))
                   (b (nx-shipped-ht-bucket st h))
                   (dup 0))
              (declare (type (unsigned-byte 32) b)
                       (type (unsigned-byte 8) st dup)
                       (type (unsigned-byte 64) h))
              (setf (aref (nx-ss-hash scan) idx) h)
              (dotimes (step +nx-shipped-ht-cap+)
                (declare (ignore step))
                (let ((k (aref ht b)))
                  (declare (type (unsigned-byte 32) k))
                  (when (= k +nx-shipped-max+)
                    (setf (aref ht b) idx)
                    (return))
                  (when (= k idx)
                    (return))
                  (when (and (= (aref (nx-ss-stage scan) k) st)
                             (= (aref (nx-ss-hash scan) k) h))
                    (setq dup 1)
                    (return)))
                (setq b (logand (+ b 1) +nx-shipped-ht-mask+)))
              (when (/= dup 0)
                (setf (nx-ss-count scan) idx
                      (nx-ss-dedup-hits scan) (+ (nx-ss-dedup-hits scan) 1))))))))
  (nx-ss-count scan))

(defun nx-shipped-push (scan buf start-n stage wrap-off sph-off code-off code-bytes sized-p)
  "Close & dedup the prior provisional descriptor in this range, then append a new descriptor
or set nx-ss-overflow = 1 if the table is full."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 8) stage sized-p)
           (type (unsigned-byte 32) start-n wrap-off sph-off code-off code-bytes))
  (let ((n (nx-ss-count scan)))
    (declare (type (unsigned-byte 32) n))
    (when (> n start-n)
      (let* ((prev (- n 1))
             (prev-code (aref (nx-ss-code-off scan) prev))
             (prev-bytes (aref (nx-ss-code-bytes scan) prev))
             (avail (if (> wrap-off prev-code) (- wrap-off prev-code) 0)))
        (declare (type (unsigned-byte 32) prev prev-code prev-bytes avail))
        (when (or (= (aref (nx-ss-sized scan) prev) 0)
                  (< avail prev-bytes))
          (setf (aref (nx-ss-code-bytes scan) prev) avail)))
      (nx-shipped-finalize-last scan buf start-n)))
  (let ((n (nx-ss-count scan)))
    (declare (type (unsigned-byte 32) n))
    (if (< n +nx-shipped-max+)
        (progn
          (setf (aref (nx-ss-stage scan) n) stage)
          (setf (aref (nx-ss-wrap-off scan) n) wrap-off)
          (setf (aref (nx-ss-sph-off scan) n) sph-off)
          (setf (aref (nx-ss-code-off scan) n) code-off)
          (setf (aref (nx-ss-code-bytes scan) n) code-bytes)
          (setf (aref (nx-ss-sized scan) n) sized-p)
          (setf (aref (nx-ss-hash scan) n) 0)
          (setf (nx-ss-count scan) (+ n 1)))
        (setf (nx-ss-overflow scan) 1))
    (nx-ss-count scan)))

(defun nx-shipped-scan-range (scan buf beg end)
  "Scan BUF[BEG..END) for Switch NVN wrapped shaders and bare NVN shader files,
appending deduplicated descriptors into SCAN without resetting existing entries."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 32) beg end))
  (when (<= end beg)
    (return-from nx-shipped-scan-range (nx-ss-count scan)))
  (let ((span (- end beg))
        (start-n (nx-ss-count scan)))
    (declare (type (unsigned-byte 32) span start-n))
    (cond
      ;; Bare NVN shader file at BEG: single graphics program with SPH at BEG + 0xB50
      ((and (>= span (+ +nx-shipped-nvn-file-sph+ +nx-shipped-sph-bytes+))
            (= (nx-shipped-le32 buf beg) +nx-shipped-nvn-file+))
       (let* ((sph-off (+ beg +nx-shipped-nvn-file-sph+))
              (stage (nx-shipped-sph-stage buf sph-off)))
         (declare (type (unsigned-byte 32) sph-off)
                  (type (unsigned-byte 8) stage))
         (when (/= stage +nx-shipped-stage-none+)
           (let ((code-off (+ sph-off +nx-shipped-sph-bytes+)))
             (declare (type (unsigned-byte 32) code-off))
             (when (= (logand code-off 7) 0)
               (nx-shipped-push scan buf start-n stage beg sph-off
                                code-off (- end code-off) 0)
               (nx-shipped-finalize-last scan buf start-n)))))
       (nx-ss-count scan))
      ;; Container / executable byte scan on 4-byte word boundaries
      ((< span +nx-shipped-wrap-bytes+)
       (nx-ss-count scan))
      (t
       (let ((at beg)
             (limit (- end +nx-shipped-wrap-bytes+)))
         (declare (type (unsigned-byte 32) at limit))
         (do ()
             ((or (> at limit) (/= (nx-ss-overflow scan) 0)))
           (let ((w (nx-shipped-le32 buf at)))
             (declare (type (unsigned-byte 32) w))
             (cond
               ;; Graphics program wrapper: 0x30-byte header + 0x50-byte Maxwell SPH;
               ;; code-off must be 8-byte aligned (SASS instruction alignment).
               ((and (= w +nx-shipped-nvn-wrap+)
                     (= (logand (+ at +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+) 7) 0)
                     (<= (+ (the (unsigned-byte 64) at) +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+)
                         (the (unsigned-byte 64) end)))
                (let* ((sph-off (+ at +nx-shipped-wrap-bytes+))
                       (stage (nx-shipped-sph-stage buf sph-off)))
                  (declare (type (unsigned-byte 32) sph-off)
                           (type (unsigned-byte 8) stage))
                  (if (/= stage +nx-shipped-stage-none+)
                      (let ((code-off (+ sph-off +nx-shipped-sph-bytes+)))
                        (declare (type (unsigned-byte 32) code-off))
                        (nx-shipped-push scan buf start-n stage at sph-off code-off
                                         (- end code-off) 0)
                        (setf at code-off))
                      (setf at (+ at 4)))))
               ;; Compute program wrapper: 0x100-byte header ([SCARLETNX] compute.c:1301),
               ;; reserved qword at +8..+15 = 0, declared code size at +4 (0 or 8-byte-aligned
               ;; <= remaining bytes), no SPH. Always advance at by 4 so a false compute magic
               ;; can never hide real shaders behind its declared size.
               ((and (= w +nx-shipped-nvn-compute-wrap+)
                     (= (logand at 7) 0)
                     (<= (+ (the (unsigned-byte 64) at) +nx-shipped-compute-wrap-bytes+)
                         (the (unsigned-byte 64) end))
                     (= (nx-shipped-le32 buf (+ at 8)) 0)
                     (= (nx-shipped-le32 buf (+ at 12)) 0))
                (let* ((code-off (+ at +nx-shipped-compute-wrap-bytes+))
                       (avail (- end code-off))
                       (declared (nx-shipped-le32 buf (+ at 4))))
                  (declare (type (unsigned-byte 32) code-off avail declared))
                  (cond
                    ((and (> declared 0)
                          (= (logand declared 7) 0)
                          (<= declared avail))
                     (nx-shipped-push scan buf start-n +nx-shipped-stage-cs+ at
                                      +nx-shipped-no-sph+ code-off declared 1))
                    ((and (= declared 0) (>= avail 16))
                     (nx-shipped-push scan buf start-n +nx-shipped-stage-cs+ at
                                      +nx-shipped-no-sph+ code-off avail 0)))
                  (setf at (+ at 4))))
               (t
                (setf at (+ at 4)))))))
       (nx-shipped-finalize-last scan buf start-n)
       (nx-ss-count scan)))))

(defun nx-shipped-scan-buffer (scan buf len)
  "Reset SCAN and scan BUF[0..LEN) for Switch NVN wrapped shaders and bare NVN shader files."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 32) len))
  (nx-shipped-scan-reset scan)
  (nx-shipped-scan-range scan buf 0 len))

(defun nx-shipped-scan-sarc (scan buf len)
  "Validate a SARC archive in BUF[0..LEN) (little- or big-endian), walk all SFAT members,
and scan each member range into SCAN with cross-member deduplication. Returns descriptor count."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 32) len))
  (nx-shipped-scan-reset scan)
  (when (< len #x20) (return-from nx-shipped-scan-sarc 0))
  (when (/= (nx-shipped-le32 buf 0) #x43524153) ; "SARC"
    (return-from nx-shipped-scan-sarc 0))
  (let* ((b6 (aref buf 6))
         (b7 (aref buf 7))
         (be-p (cond ((and (= b6 #xFF) (= b7 #xFE)) 0)
                     ((and (= b6 #xFE) (= b7 #xFF)) 1)
                     (t 2))))
    (declare (type (unsigned-byte 8) b6 b7 be-p))
    (when (= be-p 2) (return-from nx-shipped-scan-sarc 0))
    (let ((hdr-sz (nx-shipped-u16 buf 4 be-p))
          (data-off (nx-shipped-u32 buf #x0C be-p)))
      (declare (type (unsigned-byte 32) hdr-sz data-off))
      (when (or (/= hdr-sz #x14) (> data-off len))
        (return-from nx-shipped-scan-sarc 0))
      (when (/= (nx-shipped-le32 buf #x14) #x54414653) ; "SFAT"
        (return-from nx-shipped-scan-sarc 0))
      (let ((sfat-sz (nx-shipped-u16 buf #x18 be-p))
            (node-count (nx-shipped-u16 buf #x1A be-p)))
        (declare (type (unsigned-byte 32) sfat-sz node-count))
        (when (or (/= sfat-sz #x0C)
                  (> node-count 65536)
                  (> (+ #x20 (ash (the (unsigned-byte 64) node-count) 4))
                     (the (unsigned-byte 64) data-off)))
          (return-from nx-shipped-scan-sarc 0))
        ;; Pre-validate all member spans before scanning so malformed archives fail cleanly
        (dotimes (k node-count)
          (let* ((noff (+ #x20 (ash k 4)))
                 (nbeg (nx-shipped-u32 buf (+ noff 8) be-p))
                 (nend (nx-shipped-u32 buf (+ noff 12) be-p))
                 (abs-end (+ (the (unsigned-byte 64) data-off) (the (unsigned-byte 64) nend))))
            (declare (type (unsigned-byte 32) noff nbeg nend)
                     (type (unsigned-byte 64) abs-end))
            (when (or (> nbeg nend) (> abs-end (the (unsigned-byte 64) len)))
              (return-from nx-shipped-scan-sarc 0))))
        (dotimes (k node-count)
          (let* ((noff (+ #x20 (ash k 4)))
                 (nbeg (nx-shipped-u32 buf (+ noff 8) be-p))
                 (nend (nx-shipped-u32 buf (+ noff 12) be-p)))
            (declare (type (unsigned-byte 32) noff nbeg nend))
            (nx-shipped-scan-range scan buf (+ data-off nbeg) (+ data-off nend)))))))
  (nx-ss-count scan))

(defun nx-shipped-scan-container (scan buf len)
  "Top-level container dispatcher: walks SARC archives, scans BNSH/FSHA/BAHS/NVN containers,
and skips unrecognized or compressed headers cleanly."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 32) len))
  (cond
    ((and (>= len #x20) (= (nx-shipped-le32 buf 0) #x43524153))
     (nx-shipped-scan-sarc scan buf len))
    ((= (nx-shipped-kind buf len) +nx-shipped-scan+)
     (nx-shipped-scan-buffer scan buf len))
    (t
     (nx-shipped-scan-reset scan)
     0)))

(defun nx-shipped-yaz0-decompress (src src-len dst dst-cap)
  "Decompress a Yaz0 stream in SRC[0..SRC-LEN) into DST[0..DST-CAP).
Returns uncompressed byte count on success, or 0 on any malformed/truncated/oversized input."
  (declare (type (unsigned-byte 32) src-len dst-cap))
  (when (< src-len 16) (return-from nx-shipped-yaz0-decompress 0))
  (when (/= (nx-shipped-le32 src 0) #x307A6159) ; "Yaz0"
    (return-from nx-shipped-yaz0-decompress 0))
  (let ((uncomp (nx-shipped-be32 src 4)))
    (declare (type (unsigned-byte 32) uncomp))
    (when (or (= uncomp 0) (> uncomp dst-cap))
      (return-from nx-shipped-yaz0-decompress 0))
    (let ((sp 16)
          (dp 0))
      (declare (type (unsigned-byte 32) sp dp))
      (do () ((>= dp uncomp))
        (when (>= sp src-len) (return-from nx-shipped-yaz0-decompress 0))
        (let ((flags (aref src sp))
              (bit 0))
          (declare (type (unsigned-byte 8) flags)
                   (type (unsigned-byte 32) bit))
          (setq sp (+ sp 1))
          (do () ((or (>= bit 8) (>= dp uncomp)))
            (if (/= (logand flags #x80) 0)
                (progn
                  (when (>= sp src-len) (return-from nx-shipped-yaz0-decompress 0))
                  (setf (aref dst dp) (aref src sp))
                  (setq sp (+ sp 1) dp (+ dp 1)))
                (progn
                  (when (> (+ (the (unsigned-byte 64) sp) 2) (the (unsigned-byte 64) src-len))
                    (return-from nx-shipped-yaz0-decompress 0))
                  (let* ((b0 (aref src sp))
                         (b1 (aref src (+ sp 1)))
                         (dist (+ (logior (ash (logand b0 #x0F) 8) b1) 1))
                         (nib (ash b0 -4))
                         (mlen 0))
                    (declare (type (unsigned-byte 8) b0 b1)
                             (type (unsigned-byte 32) dist nib mlen))
                    (setq sp (+ sp 2))
                    (if (= nib 0)
                        (progn
                          (when (>= sp src-len) (return-from nx-shipped-yaz0-decompress 0))
                          (setq mlen (+ (aref src sp) #x12)
                                sp (+ sp 1)))
                        (setq mlen (+ nib 2)))
                    (when (or (> dist dp)
                              (> (+ (the (unsigned-byte 64) dp) (the (unsigned-byte 64) mlen))
                                 (the (unsigned-byte 64) uncomp)))
                      (return-from nx-shipped-yaz0-decompress 0))
                    (dotimes (k mlen)
                      (setf (aref dst dp) (aref dst (- dp dist)))
                      (setq dp (+ dp 1))))))
            (setq flags (logand (ash flags 1) #xFF)
                  bit (+ bit 1)))))
      uncomp)))

(defun nx-shipped-scan-yaz0 (scan src src-len scratch scratch-cap)
  "Decompress a Yaz0 container in SRC[0..SRC-LEN) into SCRATCH[0..SCRATCH-CAP) and scan
the resulting container (SARC/BNSH/FSHA/BAHS/NVN) into SCAN."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 32) src-len scratch-cap))
  (let ((out-len (nx-shipped-yaz0-decompress src src-len scratch scratch-cap)))
    (declare (type (unsigned-byte 32) out-len))
    (if (> out-len 0)
        (nx-shipped-scan-container scan scratch out-len)
        (progn
          (nx-shipped-scan-reset scan)
          0))))

(defun nx-shipped-count (scan)
  (declare (type nx-shipped-scan scan))
  (nx-ss-count scan))

(defun nx-shipped-stage (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-ss-stage scan) i))

(defun nx-shipped-wrap-off (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-ss-wrap-off scan) i))

(defun nx-shipped-sph-off (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-ss-sph-off scan) i))

(defun nx-shipped-code-off (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-ss-code-off scan) i))

(defun nx-shipped-code-bytes (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-ss-code-bytes scan) i))

(defun nx-shipped-hash (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-ss-hash scan) i))

(defun nx-shipped-dedup-hits (scan)
  (declare (type nx-shipped-scan scan))
  (nx-ss-dedup-hits scan))

(defun nx-shipped-overflow-p (scan)
  (declare (type nx-shipped-scan scan))
  (nx-ss-overflow scan))

;;;; Bounded pre-translation pass (Row 5 Slice 4: translate shipped shader modules before first draw,
;;;; never building pipelines, skipping already-cached content hashes and VertexA-only prefixes).

(defun nx-shipped-stage->gfx-stage (shipped-stage)
  "Map +NX-SHIPPED-STAGE-*+ to abstract CORE:GFX shade-stage code, or #xFF when not standalone-translatable."
  (declare (type (unsigned-byte 8) shipped-stage))
  (cond
    ((= shipped-stage +nx-shipped-stage-vs+)  (gfx-code shade-stage vertex))
    ((= shipped-stage +nx-shipped-stage-tcs+) (gfx-code shade-stage tess-control))
    ((= shipped-stage +nx-shipped-stage-tes+) (gfx-code shade-stage tess-eval))
    ((= shipped-stage +nx-shipped-stage-gs+)  (gfx-code shade-stage geometry))
    ((= shipped-stage +nx-shipped-stage-fs+)  (gfx-code shade-stage fragment))
    ((= shipped-stage +nx-shipped-stage-cs+)  (gfx-code shade-stage compute))
    (t #xFF)))

(defstruct (nx-shipped-prewarm-stats (:conc-name nx-spw-))
  (scanned 0 :type (unsigned-byte 32))
  (translated 0 :type (unsigned-byte 32))
  (already-known 0 :type (unsigned-byte 32))
  (skipped 0 :type (unsigned-byte 32))
  (failed 0 :type (unsigned-byte 32))
  (budget-stopped 0 :type (unsigned-byte 32)))

(defun nx-shipped-prewarm-reset (stats)
  "Reset all counters in STATS to 0."
  (declare (type nx-shipped-prewarm-stats stats))
  (setf (nx-spw-scanned stats) 0
        (nx-spw-translated stats) 0
        (nx-spw-already-known stats) 0
        (nx-spw-skipped stats) 0
        (nx-spw-failed stats) 0
        (nx-spw-budget-stopped stats) 0)
  0)

(defmacro nx-shipped-prewarm (scan stats budget known-fn translate-fn)
  "Walk SCAN descriptors and pre-translate novel shaders up to BUDGET (0 = unlimited).
KNOWN-FN is invoked as (KNOWN-FN gfx-stage hash) -> non-zero when already cached.
TRANSLATE-FN is invoked as (TRANSLATE-FN idx gfx-stage sph-off code-off code-bytes hash) -> non-zero on success.
Updates STATS in place and evaluates to the number of newly translated shaders."
  (let ((sc (gensym "SCAN")) (st (gensym "STATS")) (bg (gensym "BUDGET"))
        (n (gensym "N")) (i (gensym "I")) (gs (gensym "GS"))
        (h (gensym "HASH")) (so (gensym "SO")) (co (gensym "CO")) (cb (gensym "CB")))
    `(let* ((,sc ,scan)
            (,st ,stats)
            (,bg ,budget)
            (,n (nx-shipped-count ,sc)))
       (declare (type nx-shipped-scan ,sc)
                (type nx-shipped-prewarm-stats ,st)
                (type (unsigned-byte 32) ,bg ,n))
       (nx-shipped-prewarm-reset ,st)
       (dotimes (,i ,n)
         (setf (nx-spw-scanned ,st) (+ (nx-spw-scanned ,st) 1))
         (let ((,gs (nx-shipped-stage->gfx-stage (nx-shipped-stage ,sc ,i))))
           (declare (type (unsigned-byte 8) ,gs))
           (if (= ,gs #xFF)
               (setf (nx-spw-skipped ,st) (+ (nx-spw-skipped ,st) 1))
               (let ((,h (nx-shipped-hash ,sc ,i)))
                 (declare (type (unsigned-byte 64) ,h))
                 (if (/= (,known-fn ,gs ,h) 0)
                     (setf (nx-spw-already-known ,st) (+ (nx-spw-already-known ,st) 1))
                     (if (and (> ,bg 0) (>= (nx-spw-translated ,st) ,bg))
                         (progn
                           (setf (nx-spw-budget-stopped ,st) (+ (nx-spw-budget-stopped ,st) 1))
                           (return))
                         (let ((,so (nx-shipped-sph-off ,sc ,i))
                               (,co (nx-shipped-code-off ,sc ,i))
                               (,cb (nx-shipped-code-bytes ,sc ,i)))
                           (declare (type (unsigned-byte 32) ,so ,co ,cb))
                           (if (/= (,translate-fn ,i ,gs ,so ,co ,cb ,h) 0)
                               (setf (nx-spw-translated ,st) (+ (nx-spw-translated ,st) 1))
                               (setf (nx-spw-failed ,st) (+ (nx-spw-failed ,st) 1))))))))))
       (nx-spw-translated ,st))))
