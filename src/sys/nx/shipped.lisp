;;;; shipped.lisp - Switch shipped-shader container scanner (pre-translation discovery).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Scans guest program or archive byte buffers for NVN/Switch 0x30-byte
;;;; shader wrappers + 0x50-byte Maxwell SPH headers (and bare NVN shader
;;;; files), extracting (wrap-off, sph-off, code-off, code-bytes, stage)
;;;; descriptors without consing.  Host-backend neutral: Vulkan, DX12, and
;;;; raw GPU translators can feed discovered shaders into their program
;;;; caches ahead of the first draw.

(in-package :sys.nx)

(export '(+nx-shipped-skip+ +nx-shipped-scan+ +nx-shipped-yaz0+ +nx-shipped-zstd+
          +nx-shipped-nvn-wrap+ +nx-shipped-nvn-compute-wrap+ +nx-shipped-nvn-file+
          +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+ +nx-shipped-nvn-file-sph+
          +nx-shipped-stage-none+ +nx-shipped-stage-vs+ +nx-shipped-stage-tcs+
          +nx-shipped-stage-tes+ +nx-shipped-stage-gs+ +nx-shipped-stage-fs+
          +nx-shipped-stage-cs+ +nx-shipped-stage-vertex-a+
          +nx-shipped-max+
          nx-shipped-scan make-nx-shipped-scan
          nx-shipped-scan-reset nx-shipped-kind nx-shipped-sph-stage
          nx-shipped-scan-buffer
          nx-shipped-count nx-shipped-stage nx-shipped-wrap-off
          nx-shipped-sph-off nx-shipped-code-off nx-shipped-code-bytes))

;; Container classification results
(defconstant +nx-shipped-skip+ 0)
(defconstant +nx-shipped-scan+ 1)
(defconstant +nx-shipped-yaz0+ 2)
(defconstant +nx-shipped-zstd+ 3)

;; NVN/Switch wrapper and file magics (little-endian 32-bit words)
(defconstant +nx-shipped-nvn-wrap+ #x12345678)         ; graphics wrapper, 0x30 bytes before SPH
(defconstant +nx-shipped-nvn-compute-wrap+ #x12345679) ; compute wrapper, 0x30 bytes before code
(defconstant +nx-shipped-nvn-file+ #x19866891)         ; bare NVN shader file, SPH at 0xB50
(defconstant +nx-shipped-wrap-bytes+ #x30)
(defconstant +nx-shipped-sph-bytes+ #x50)
(defconstant +nx-shipped-nvn-file-sph+ #xB50)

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

(defstruct nx-shipped-scan
  (count 0 :type (unsigned-byte 32))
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
         :type (simple-array (unsigned-byte 8) (4096))))

(defun nx-shipped-le32 (buf off)
  "Read a 32-bit little-endian word from BUF at OFF."
  (declare (type (unsigned-byte 32) off))
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)
          (ash (aref buf (+ off 2)) 16)
          (ash (aref buf (+ off 3)) 24)))

(defun nx-shipped-scan-reset (scan)
  "Reset SCAN's descriptor count to 0 without reallocating."
  (declare (type nx-shipped-scan scan))
  (setf (nx-shipped-scan-count scan) 0)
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
         ((= shader 0) +nx-shipped-stage-vertex-a+)
         ((= shader 1) +nx-shipped-stage-vs+)
         ((= shader 2) +nx-shipped-stage-tcs+)
         ((= shader 3) +nx-shipped-stage-tes+)
         ((= shader 4) +nx-shipped-stage-gs+)
         (t +nx-shipped-stage-none+)))
      (t +nx-shipped-stage-none+))))

(defun nx-shipped-push (scan stage wrap-off sph-off code-off code-bytes sized-p)
  "Append one discovered shader descriptor to SCAN, closing the prior open span."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 8) stage sized-p)
           (type (unsigned-byte 32) wrap-off sph-off code-off code-bytes))
  (let ((n (nx-shipped-scan-count scan)))
    (declare (type (unsigned-byte 32) n))
    (when (> n 0)
      (let* ((prev (- n 1))
             (prev-code (aref (nx-shipped-scan-code-off scan) prev))
             (prev-bytes (aref (nx-shipped-scan-code-bytes scan) prev))
             (avail (if (> wrap-off prev-code) (- wrap-off prev-code) 0)))
        (declare (type (unsigned-byte 32) prev prev-code prev-bytes avail))
        (when (or (= (aref (nx-shipped-scan-sized scan) prev) 0)
                  (< avail prev-bytes))
          (setf (aref (nx-shipped-scan-code-bytes scan) prev) avail))))
    (when (< n +nx-shipped-max+)
      (setf (aref (nx-shipped-scan-stage scan) n) stage)
      (setf (aref (nx-shipped-scan-wrap-off scan) n) wrap-off)
      (setf (aref (nx-shipped-scan-sph-off scan) n) sph-off)
      (setf (aref (nx-shipped-scan-code-off scan) n) code-off)
      (setf (aref (nx-shipped-scan-code-bytes scan) n) code-bytes)
      (setf (aref (nx-shipped-scan-sized scan) n) sized-p)
      (setf (nx-shipped-scan-count scan) (+ n 1)))
    (nx-shipped-scan-count scan)))

(defun nx-shipped-scan-buffer (scan buf len)
  "Scan BUF[0..LEN) for Switch NVN wrapped shaders and bare NVN shader files.
Populates SCAN and returns the number of descriptors discovered."
  (declare (type nx-shipped-scan scan)
           (type (unsigned-byte 32) len))
  (nx-shipped-scan-reset scan)
  (cond
    ;; Bare NVN shader file: single graphics program with SPH at 0xB50
    ((and (>= len (+ +nx-shipped-nvn-file-sph+ +nx-shipped-sph-bytes+))
          (= (nx-shipped-le32 buf 0) +nx-shipped-nvn-file+))
     (let ((stage (nx-shipped-sph-stage buf +nx-shipped-nvn-file-sph+)))
       (declare (type (unsigned-byte 8) stage))
       (when (/= stage +nx-shipped-stage-none+)
         (let ((code-off (+ +nx-shipped-nvn-file-sph+ +nx-shipped-sph-bytes+)))
           (declare (type (unsigned-byte 32) code-off))
           (nx-shipped-push scan stage 0 +nx-shipped-nvn-file-sph+
                            code-off (- len code-off) 0))))
     (nx-shipped-scan-count scan))
    ;; Container / executable byte scan on 4-byte word boundaries
    ((< len +nx-shipped-wrap-bytes+)
     0)
    (t
     (let ((at 0)
           (limit (- len +nx-shipped-wrap-bytes+)))
       (declare (type (unsigned-byte 32) at limit))
       (do ()
           ((or (> at limit) (>= (nx-shipped-scan-count scan) +nx-shipped-max+)))
         (let ((w (nx-shipped-le32 buf at)))
           (declare (type (unsigned-byte 32) w))
           (cond
             ;; Graphics program wrapper: 0x30-byte header + 0x50-byte Maxwell SPH
             ((and (= w +nx-shipped-nvn-wrap+)
                   (<= (+ at +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+) len))
              (let* ((sph-off (+ at +nx-shipped-wrap-bytes+))
                     (stage (nx-shipped-sph-stage buf sph-off)))
                (declare (type (unsigned-byte 32) sph-off)
                         (type (unsigned-byte 8) stage))
                (if (/= stage +nx-shipped-stage-none+)
                    (let ((code-off (+ sph-off +nx-shipped-sph-bytes+)))
                      (declare (type (unsigned-byte 32) code-off))
                      (nx-shipped-push scan stage at sph-off code-off
                                       (- len code-off) 0)
                      (setf at code-off))
                    (setf at (+ at 4)))))
             ;; Compute program wrapper: 0x30-byte header, reserved qword at +8..+15 = 0,
             ;; declared code size at +4 (0 or 8-byte-aligned <= remaining bytes), no SPH
             ((and (= w +nx-shipped-nvn-compute-wrap+)
                   (= (nx-shipped-le32 buf (+ at 8)) 0)
                   (= (nx-shipped-le32 buf (+ at 12)) 0))
              (let* ((code-off (+ at +nx-shipped-wrap-bytes+))
                     (avail (- len code-off))
                     (declared (nx-shipped-le32 buf (+ at 4))))
                (declare (type (unsigned-byte 32) code-off avail declared))
                (cond
                  ((and (> declared 0)
                        (= (logand declared 7) 0)
                        (<= declared avail))
                   (nx-shipped-push scan +nx-shipped-stage-cs+ at 0 code-off
                                    declared 1)
                   (setf at (+ code-off declared)))
                  ((and (= declared 0) (>= avail 16))
                   (nx-shipped-push scan +nx-shipped-stage-cs+ at 0 code-off
                                    avail 0)
                   (setf at code-off))
                  (t
                   (setf at (+ at 4))))))
             (t
              (setf at (+ at 4)))))))
     (nx-shipped-scan-count scan))))

(defun nx-shipped-count (scan)
  (declare (type nx-shipped-scan scan))
  (nx-shipped-scan-count scan))

(defun nx-shipped-stage (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-shipped-scan-stage scan) i))

(defun nx-shipped-wrap-off (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-shipped-scan-wrap-off scan) i))

(defun nx-shipped-sph-off (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-shipped-scan-sph-off scan) i))

(defun nx-shipped-code-off (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-shipped-scan-code-off scan) i))

(defun nx-shipped-code-bytes (scan i)
  (declare (type nx-shipped-scan scan) (type (unsigned-byte 32) i))
  (aref (nx-shipped-scan-code-bytes scan) i))
