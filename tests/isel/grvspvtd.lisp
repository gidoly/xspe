;;;; grvspvtd.lisp - texdecg.lisp's 19 compressed texture decoders (+ float outputs) compiled through core:grv -> grvspv.lisp,
;;;; with lib/texfmt/{bc,astc,etc}.lisp reference images for spirv-val and texdecrun.c metrics (exact diffs, max abs, PSNR, SSIM, dE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defconstant +gtd-block+ #x100)
(defconstant +gtd-pool+ #x1000)
(defconstant +gtd-scratch+ #x10000)

(defvar *td-seed* 24680)
(defun td-rnd ()
  (declare (type u32 *td-seed*))
  (setq *td-seed* (wrap 32 (+ (* *td-seed* 1664525) 1013904223)))
  *td-seed*)

(declaim (type (simple-array u32 (16)) *td-blk*))
(defparameter *td-blk* (make-array 16 :element-type 'u32 :initial-element 0))

(defvar *gtd-cases* nil)

(defun gtd-write-u32 (s w)
  (write-byte (ldb (byte 8 0) w) s)
  (write-byte (ldb (byte 8 8) w) s)
  (write-byte (ldb (byte 8 16) w) s)
  (write-byte (ldb (byte 8 24) w) s))

(defun gtd-write-u16 (s w)
  (write-byte (ldb (byte 8 0) w) s)
  (write-byte (ldb (byte 8 8) w) s))

(defun gtd-f32-ref (snorm v)
  "IEEE f32 bits of 16-bit channel V: UNORM u2f(v)/65535, SNORM max(i2f(v)/32767, -1)"
  (declare (type u32 snorm v))
  (let ((x (if (= snorm 1)
               (let* ((s (logand v #xFFFF))
                      (sv (if (>= s #x8000) (- s #x10000) s)))
                 (max -1.0 (/ (float sv 1.0) 32767.0)))
               (/ (float (logand v #xFFFF) 1.0) 65535.0))))
    (core:f32-bits x)))

(defun gtd-want-word (kind w0 w1 w2 w3 bw bh lx ly flags)
  (cond ((= kind +texdec-bc1+) (core:bc1-texel w0 w1 lx ly))
        ((= kind +texdec-bc2+) (core:bc2-texel-words w0 w1 w2 w3 lx ly))
        ((= kind +texdec-bc3+) (core:bc3-texel-words w0 w1 w2 w3 lx ly))
        ((= kind +texdec-bc4-unorm+) (core:bc4-unorm-texel w0 w1 lx ly))
        ((= kind +texdec-bc4-snorm+) (core:bc4-snorm-texel w0 w1 lx ly))
        ((= kind +texdec-bc5-unorm+) (core:bc5-unorm-texel w0 w1 w2 w3 lx ly))
        ((= kind +texdec-bc5-snorm+) (core:bc5-snorm-texel w0 w1 w2 w3 lx ly))
        ((= kind +texdec-bc7+) (core:bc7-texel w0 w1 w2 w3 lx ly))
        ((= kind +texdec-etc2-rgb+) (core:etc2-rgb-texel w0 w1 lx ly))
        ((= kind +texdec-etc2-rgb-a1+) (core:etc2-rgb-a1-texel w0 w1 lx ly))
        ((= kind +texdec-etc2-rgba+) (core:etc2-rgba-texel w0 w1 w2 w3 lx ly))
        ((= kind +texdec-eac-unorm+) (core:eac-r11-unorm-texel w0 w1 lx ly))
        ((= kind +texdec-eac-snorm+) (core:eac-r11-snorm-texel w0 w1 lx ly))
        ((= kind +texdec-eacx2-unorm+) (core:eac-rg11-unorm-texel w0 w1 w2 w3 lx ly))
        ((= kind +texdec-eacx2-snorm+) (core:eac-rg11-snorm-texel w0 w1 w2 w3 lx ly))
        (t (core:astc-texel w0 w1 w2 w3 bw bh lx ly (logand flags 1)))))

(defun gtd-emit-case (name kind w h bw bh flags nblocks bwords out-bpp pkind)
  "compile KIND via texdecg -> grvspv and emit .spv, .u0, .buf, .want into *GRVSPVTD-DIR*"
  (let* ((fl (if (= (logand flags 2) 0) 0 1))
         (prev-local *sxg-cd-local-allow*)
         (ok (progn (setq *sxg-cd-local-allow* 1)
                    (let ((r (texdecg-body kind fl)))
                      (setq *sxg-cd-local-allow* prev-local)
                      r)))
         (texels (* w h))
         (blocks-x (floor (+ w (- bw 1)) bw))
         (invocs (if (and (= fl 0) (texdec-r16-kind-p kind)) (floor (+ texels 1) 2) texels))
         (groups (floor (+ (max 1 invocs) 15) 16))
         (frame (max 1 (texdecg-frame kind)))
         (buf-bytes (max #x40000 (+ +gtd-scratch+ (* groups frame 64))))
         (buf-words (floor buf-bytes 4))
         (n 0))
    (when (= ok 1)
      (setq isel:*gs-harness* 0 isel:*gs-use-iface* 0
            isel:*gs-sb-set* 2 isel:*gs-sb-base* 0 isel:*gs-sb-readonly* 0
            isel:*gs-local-x* 16 isel:*gs-local-y* 1 isel:*gs-local-z* 1
            isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0)
      (setq n (isel:grvspv-compile)))
    (format t "~A: words ~D why ~D~%" name n isel:*grvspv-why*)
    (when (or (= ok 0) (= n 0))
      (error "grvspvtd: ~A failed (ok=~D words=~D why=~D kind=~D)"
             name ok n isel:*grvspv-why* isel:*grvspv-why-kind*))
    (when (boundp '*grvspvtd-dir*)
      (let ((dir (symbol-value '*grvspvtd-dir*)))
        ;; .spv
        (with-open-file (s (format nil "~A/~A.spv" dir name)
                           :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
          (dotimes (i n) (gtd-write-u32 s (aref isel:*gs-words* i))))
        ;; .buf (flat SSBO: param block at +gtd-block+, src at +64, poisoned out at +256, pool at +gtd-pool+, scratch at +gtd-scratch+)
        (let ((buf (make-array buf-words :element-type 'u32 :initial-element 0))
              (pb (floor +gtd-block+ 4))
              (pl (floor +gtd-pool+ 4)))
          (setf (aref buf (+ pb 0)) texels
                (aref buf (+ pb 1)) 16
                (aref buf (+ pb 2)) 64
                (aref buf (+ pb 3)) w
                (aref buf (+ pb 4)) blocks-x
                (aref buf (+ pb 5)) (+ 16 (* nblocks bwords) -1)
                (aref buf (+ pb 6)) (* 16 groups)
                (aref buf (+ pb 7)) flags
                (aref buf (+ pb 8)) bw
                (aref buf (+ pb 9)) bh
                (aref buf (+ pb 10)) +gtd-pool+
                (aref buf (+ pb 11)) +gtd-scratch+)
          (dotimes (i (* nblocks bwords))
            (setf (aref buf (+ pb 16 i)) (aref *td-blk* i)))
          (dotimes (i (max 1 (floor (+ (* texels out-bpp) 3) 4)))
            (setf (aref buf (+ pb 64 i)) #xDEADBEEF))
          (dotimes (i +sxg-cd-pool-words+)
            (setf (aref buf (+ pl i)) (aref *sxg-cd-pool-data* i)))
          ;; .u0 (16 u32 uniform parameter words: word 0 = +gtd-block+, words 1..7 = param block words 0..6)
          (with-open-file (s (format nil "~A/~A.u0" dir name)
                             :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
            (gtd-write-u32 s +gtd-block+)
            (dotimes (k 7) (gtd-write-u32 s (aref buf (+ pb k))))
            (dotimes (i 8) (gtd-write-u32 s 0)))
          (with-open-file (s (format nil "~A/~A.buf" dir name)
                             :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
            (dotimes (i buf-words) (gtd-write-u32 s (aref buf i)))))
        ;; .want (reference output from lib/texfmt/{bc,astc,etc}.lisp)
        (with-open-file (s (format nil "~A/~A.want" dir name)
                           :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
          (dotimes (y h)
            (dotimes (x w)
              (let* ((bx (floor x bw)) (by (floor y bh))
                     (lx (mod x bw)) (ly (mod y bh))
                     (wb (* (+ bx (* by blocks-x)) bwords))
                     (w0 (aref *td-blk* wb))
                     (w1 (if (>= bwords 2) (aref *td-blk* (+ wb 1)) 0))
                     (w2 (if (>= bwords 4) (aref *td-blk* (+ wb 2)) 0))
                     (w3 (if (>= bwords 4) (aref *td-blk* (+ wb 3)) 0)))
                (cond
                  ((or (= kind +texdec-bc6h-uf16+) (= kind +texdec-bc6h-sf16+) (= kind +texdec-e5b9g9r9+))
                   (if (= kind +texdec-e5b9g9r9+)
                       (core:e5b9g9r9-texel-words w0)
                       (core:bc6h-texel-words w0 w1 w2 w3 lx ly (if (= kind +texdec-bc6h-sf16+) 1 0)))
                   (gtd-write-u32 s (logior (aref core:*bc6-px* 0) (ash (aref core:*bc6-px* 1) 16)))
                   (gtd-write-u32 s (logior (aref core:*bc6-px* 2) (ash (aref core:*bc6-px* 3) 16))))
                  ((and (= fl 1) (texdec-r16-kind-p kind))
                   (let ((v (gtd-want-word kind w0 w1 w2 w3 bw bh lx ly flags))
                         (sn (if (texdec-snorm-kind-p kind) 1 0)))
                     (gtd-write-u32 s (gtd-f32-ref sn v))))
                  ((and (= fl 1) (or (= kind +texdec-bc5-unorm+) (= kind +texdec-bc5-snorm+)))
                   (let ((rg (gtd-want-word kind w0 w1 w2 w3 bw bh lx ly flags))
                         (sn (if (texdec-snorm-kind-p kind) 1 0)))
                     (gtd-write-u32 s (gtd-f32-ref sn rg))
                     (gtd-write-u32 s (gtd-f32-ref sn (ash rg -16)))))
                  ((= out-bpp 2)
                   (gtd-write-u16 s (gtd-want-word kind w0 w1 w2 w3 bw bh lx ly flags)))
                  (t
                   (gtd-write-u32 s (gtd-want-word kind w0 w1 w2 w3 bw bh lx ly flags))))))))
        (push (format nil "~A ~D ~D ~A ~D ~D ~D" name w h pkind out-bpp (+ +gtd-block+ 256) groups)
              *gtd-cases*)))))

;; 1. BC1 (8x4)
(setf (aref *td-blk* 0) (logior #xF800 (ash #x001F 16)) (aref *td-blk* 1) #xE4E4E4E4
      (aref *td-blk* 2) (logior #x001F (ash #xF800 16)) (aref *td-blk* 3) #x1B1B1B1B)
(gtd-emit-case "BC1" +texdec-bc1+ 8 4 4 4 0 2 2 4 "rgba8")

;; 2. BC2 (8x4)
(dotimes (i 8) (setf (aref *td-blk* i) (td-rnd)))
(gtd-emit-case "BC2" +texdec-bc2+ 8 4 4 4 0 2 4 4 "rgba8")

;; 3. BC3 (8x4)
(dotimes (i 8) (setf (aref *td-blk* i) (td-rnd)))
(gtd-emit-case "BC3" +texdec-bc3+ 8 4 4 4 0 2 4 4 "rgba8")

;; 4. BC4 UNORM & SNORM (R16 packed on odd 5x3, plus R32_SFLOAT)
(setf (aref *td-blk* 0) (logior 200 (ash 100 8) #xC6880000) (aref *td-blk* 1) #x76543210
      (aref *td-blk* 2) (td-rnd) (aref *td-blk* 3) (td-rnd))
(gtd-emit-case "BC4-UNORM-R16" +texdec-bc4-unorm+ 5 3 4 4 0 2 2 2 "r16u")

(setf (aref *td-blk* 0) (logior #x80 (ash #x7F 8) (ash #x000555 16)) (aref *td-blk* 1) #x11223344
      (aref *td-blk* 2) (td-rnd) (aref *td-blk* 3) (td-rnd))
(gtd-emit-case "BC4-SNORM-R16" +texdec-bc4-snorm+ 5 3 4 4 0 2 2 2 "r16s")

(setf (aref *td-blk* 0) (logior 0 (ash 255 8) (ash #x08 16)) (aref *td-blk* 1) 0)
(gtd-emit-case "BC4-UNORM-F32" +texdec-bc4-unorm+ 4 4 4 4 2 1 2 4 "r32f")

(setf (aref *td-blk* 0) (logior #x80 (ash #x7F 8) (ash #x08 16)) (aref *td-blk* 1) 0)
(gtd-emit-case "BC4-SNORM-F32" +texdec-bc4-snorm+ 4 4 4 4 2 1 2 4 "r32f")

;; 5. BC5 UNORM & SNORM (R16G16 + R32G32_SFLOAT)
(dotimes (i 4) (setf (aref *td-blk* i) (td-rnd)))
(gtd-emit-case "BC5-UNORM" +texdec-bc5-unorm+ 4 4 4 4 0 1 4 4 "rg16u")

(dotimes (i 4) (setf (aref *td-blk* i) (td-rnd)))
(gtd-emit-case "BC5-SNORM" +texdec-bc5-snorm+ 4 4 4 4 0 1 4 4 "rg16s")

(setf (aref *td-blk* 0) (logior 0 (ash 255 8)) (aref *td-blk* 1) 0
      (aref *td-blk* 2) (logior 255 (ash 0 8)) (aref *td-blk* 3) 0)
(gtd-emit-case "BC5-UNORM-F32" +texdec-bc5-unorm+ 4 4 4 4 2 1 4 8 "rg32f")

(setf (aref *td-blk* 0) (logior #x80 (ash #x7F 8)) (aref *td-blk* 1) 0
      (aref *td-blk* 2) (logior #x7F (ash #x80 8)) (aref *td-blk* 3) 0)
(gtd-emit-case "BC5-SNORM-F32" +texdec-bc5-snorm+ 4 4 4 4 2 1 4 8 "rg32f")

;; 6. BC6H UF16 & SF16
(setf (aref *td-blk* 0) 3 (aref *td-blk* 1) (logior (ash #x3FF 3) (ash #x200 13))
      (aref *td-blk* 2) (ash 15 4) (aref *td-blk* 3) 0
      (aref *td-blk* 4) (logior (logand (td-rnd) #xFFFFFFE0) 6)
      (aref *td-blk* 5) (td-rnd) (aref *td-blk* 6) (td-rnd) (aref *td-blk* 7) (td-rnd))
(gtd-emit-case "BC6H-UF16" +texdec-bc6h-uf16+ 8 4 4 4 0 2 4 8 "rgba16f")

(setf (aref *td-blk* 0) (logior 3 (ash #x201 5)) (aref *td-blk* 1) 0 (aref *td-blk* 2) 0 (aref *td-blk* 3) 0
      (aref *td-blk* 4) (logior (logand (td-rnd) #xFFFFFFE0) 0)
      (aref *td-blk* 5) (td-rnd) (aref *td-blk* 6) (td-rnd) (aref *td-blk* 7) (td-rnd))
(gtd-emit-case "BC6H-SF16" +texdec-bc6h-sf16+ 8 4 4 4 0 2 4 8 "rgba16f")

;; 7. BC7
(setf (aref *td-blk* 0) (logior #x40 (ash 127 7) #xF0000000)
      (aref *td-blk* 1) (logior (ash 127 -4) (ash 127 10) (ash 127 17) (ash 127 24) (ash 1 31))
      (aref *td-blk* 2) (ash 15 4) (aref *td-blk* 3) 0
      (aref *td-blk* 4) (logior (logand (td-rnd) #xFFFFFF00) #x10)
      (aref *td-blk* 5) (td-rnd) (aref *td-blk* 6) (td-rnd) (aref *td-blk* 7) (td-rnd)
      (aref *td-blk* 8) 0 (aref *td-blk* 9) #xFFFFFFFF (aref *td-blk* 10) 0 (aref *td-blk* 11) 0)
(gtd-emit-case "BC7" +texdec-bc7+ 12 4 4 4 0 3 4 4 "rgba8")

;; 8. E5B9G9R9
(setf (aref *td-blk* 0) (logior 256 (ash 128 9) (ash 15 27))
      (aref *td-blk* 1) (logior 1 (ash 24 27))
      (aref *td-blk* 2) 1
      (aref *td-blk* 3) (td-rnd))
(gtd-emit-case "E5B9G9R9" +texdec-e5b9g9r9+ 4 1 1 1 0 4 1 8 "rgba16f")

;; 9. ASTC (4x4 UNORM, 4x4 sRGB, 8x8 UNORM)
(setf (aref *td-blk* 0) (logior #x42 (ash 8 13) (ash 10 17) (ash (logand 200 #x7F) 25))
      (aref *td-blk* 1) (logior (ash 200 -7) (ash 20 1) (ash 180 9) (ash 30 17) (ash (logand 160 #x7F) 25))
      (aref *td-blk* 2) (ash 160 -7) (aref *td-blk* 3) #xA55A3C3C
      (aref *td-blk* 4) (logior #x42 (ash 1 11) (ash 42 13))
      (aref *td-blk* 5) #xE0C04020 (aref *td-blk* 6) #x109030B0 (aref *td-blk* 7) #x78563412)
(gtd-emit-case "ASTC-4x4-UNORM" +texdec-astc+ 8 4 4 4 0 2 4 4 "rgba8")

(setf (aref *td-blk* 0) #xFFFFFDFC (aref *td-blk* 1) #xFFFFFFFF
      (aref *td-blk* 2) (logior #x00FF (ash #x4080 16)) (aref *td-blk* 3) (logior #xFFFF (ash #x8000 16)))
(gtd-emit-case "ASTC-4x4-SRGB" +texdec-astc+ 4 4 4 4 1 1 4 4 "rgba8_srgb")

(setf (aref *td-blk* 0) (logior #x42 (ash #x20 17) (ash (logand #xE0 #x7F) 25))
      (aref *td-blk* 1) (ash #xE0 -7) (aref *td-blk* 2) #x55AA33CC (aref *td-blk* 3) #xF0F00F0F)
(gtd-emit-case "ASTC-8x8-UNORM" +texdec-astc+ 8 8 8 8 0 1 4 4 "rgba8")

;; 10. ETC2 and EAC
(setf (aref *td-blk* 0) #x1CFF00A5 (aref *td-blk* 1) 0
      (aref *td-blk* 2) #x070800F9 (aref *td-blk* 3) #x0A000C00)
(gtd-emit-case "ETC2-RGB" +texdec-etc2-rgb+ 8 4 4 4 0 2 2 4 "rgba8")

(setf (aref *td-blk* 0) #x00000050 (aref *td-blk* 1) #x04000100)
(gtd-emit-case "ETC2-RGB-A1" +texdec-etc2-rgb-a1+ 4 4 4 4 0 1 2 4 "rgba8")

(setf (aref *td-blk* 0) #xFFFF3DC8 (aref *td-blk* 1) #xFFFFFFFF
      (aref *td-blk* 2) #x1CFF00A5 (aref *td-blk* 3) 0)
(gtd-emit-case "ETC2-RGBA" +texdec-etc2-rgba+ 4 4 4 4 0 1 4 4 "rgba8")

(setf (aref *td-blk* 0) #xFFFF2064 (aref *td-blk* 1) #xFFFFFFFF)
(gtd-emit-case "EAC-R11-UNORM" +texdec-eac-unorm+ 4 4 4 4 0 1 2 2 "r16u")

(setf (aref *td-blk* 0) #x00000D80 (aref *td-blk* 1) 0)
(gtd-emit-case "EAC-R11-SNORM" +texdec-eac-snorm+ 4 4 4 4 0 1 2 2 "r16s")

(setf (aref *td-blk* 0) #x01002064 (aref *td-blk* 1) #x00000040
      (aref *td-blk* 2) #xFFFF2064 (aref *td-blk* 3) #xFFFFFFFF)
(gtd-emit-case "EAC-RG11-UNORM" +texdec-eacx2-unorm+ 4 4 4 4 0 1 4 4 "rg16u")

(setf (aref *td-blk* 0) #x00000D80 (aref *td-blk* 1) 0
      (aref *td-blk* 2) #x00000D80 (aref *td-blk* 3) 0)
(gtd-emit-case "EAC-RG11-SNORM" +texdec-eacx2-snorm+ 4 4 4 4 0 1 4 4 "rg16s")

(when (boundp '*grvspvtd-dir*)
  (with-open-file (s (format nil "~A/cases" (symbol-value '*grvspvtd-dir*))
                     :direction :output :if-exists :supersede)
    (dolist (line (nreverse *gtd-cases*))
      (format s "~A~%" line))))
