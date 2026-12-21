;;;; nro.lisp - an NRO placed in the wide space.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An NRO (Switchbrew "NRO"): its image is the file's first bytes, text from
;;;; 0, read only data and data after it, uncompressed. The header is at 0x10
;;;; of the text (the text's first 0x10 bytes are code: a branch, then the
;;;; MOD0 offset at 4): "NRO0", the image size at 0x18, the flags at 0x1C
;;;; (bit 1: compressed, which no loader of the console reads either), each
;;;; segment's offset and size at 0x20 + 8 i, the BSS size at 0x38, the
;;;; module id at 0x40. The segments must cover the image one after another
;;;; (ScarletNX's loader.c, decode_nro). The assets after the image (icon,
;;;; NACP, RomFS) are not mapped; the RomFS among them is kept for the launch
;;;; (nro-assets), which reads it in place from the NRO's file.

(in-package :os.horizon)

(defun nro-load (f size name namelen)
  "place the NRO of SIZE bytes staged at F as the next module -> its index, or
   a negative FMT-E- code"
  (declare (type u32 f size) (type u64 name namelen))
  (if (or (< size #x80) (not (bytes= (+ f #x10) "NRO0")))
      fmt-e-format
      (let ((image (f32 f #x18))
            (text (f32 f #x20)) (text-size (f32 f #x24))
            (ro (f32 f #x28)) (ro-size (f32 f #x2C))
            (data (f32 f #x30)) (data-size (f32 f #x34)))
        (cond ((logbitp 1 (f32 f #x1C)) fmt-e-unsupported)
              ((or (< image #x80) (> image size) (/= text 0) (< text-size #x80) (/= ro text-size)
                   (/= (+ ro ro-size) data) (/= (+ data data-size) image))
               fmt-e-format)
              (t
               (let ((m (module-add +mod-nro+ name namelen image (f32 f #x38))))
                 (if (< m 0)
                     fmt-e-space
                     (let ((base (aref *mod-base* m)))
                       (dotimes (k image) (ww8 (+ base k) (mem-read 8 (+ f k))))
                       (setf (aref *mod-text* m) text (aref *mod-text-size* m) text-size
                             (aref *mod-ro* m) ro (aref *mod-ro-size* m) ro-size
                             (aref *mod-data* m) data (aref *mod-data-size* m) data-size
                             (aref *mod-build-id-0* m) (mod-f64 f #x40) (aref *mod-build-id-1* m) (mod-f64 f #x48)
                             (aref *mod-build-id-2* m) (mod-f64 f #x50) (aref *mod-build-id-3* m) (mod-f64 f #x58))
                       m))))))))

;; An NRO's assets follow its image (Switchbrew "NRO", the asset section): "ASET", its version, then the
;; icon's, the NACP's and the RomFS's offset and size, u64 each, from the section's start (0x38 bytes in
;; all). The RomFS's place in the file and the file's path are kept here; fs-launch mounts it, read in place
;; (src/os/horizon/fs/romfs.lisp, romfs-init-nro). Slot 0 of the path is unused when its length is 0: none.
(defconstant nro-path-max 512)
(declaim (type (unsigned-byte 64) *nro-romfs-off* *nro-romfs-size* *nro-nacp-off* *nro-nacp-size*)
         (type (unsigned-byte 32) *nro-path-len* *nro-sd-path-len*)
         (type (simple-array (unsigned-byte 8) (512)) *nro-path* *nro-sd-path*))
(defparameter *nro-romfs-off* 0)
(defparameter *nro-romfs-size* 0)
(defparameter *nro-nacp-off* 0)
(defparameter *nro-nacp-size* 0)
(defparameter *nro-path* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nro-path-len* 0)
(defparameter *nro-sd-path* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nro-sd-path-len* 0)

(defmacro nro-put-default-sd-path ()
  `(progn
     ,@(loop for c across "switch/app.nro" for i from 0
             collect `(setf (aref *nro-sd-path* ,i) ,(char-code c)))
     (setq *nro-sd-path-len* 14)
     nil))

(defun nro-sep-p (b)
  (declare (type (unsigned-byte 8) b))
  (or (= b 47) (= b 92)))

(defun nro-lower-ascii (b)
  (declare (type (unsigned-byte 8) b))
  (if (and (>= b 65) (<= b 90)) (+ b 32) b))

;; UNVERIFIED: derive sdmc:/switch/... virtual path from loaded host NRO path
(defun nro-derive-sd-path ()
  (let ((plen *nro-path-len*) (best #xFFFFFFFF))
    (declare (type (unsigned-byte 32) plen best))
    (when (>= plen 8)
      (let ((limit (- plen 7)))
        (declare (type (unsigned-byte 32) limit))
        (dotimes (i limit)
          (declare (type (unsigned-byte 32) i))
          (when (and (or (= i 0) (nro-sep-p (aref *nro-path* (- i 1))))
                     (= (nro-lower-ascii (aref *nro-path* i)) 115)
                     (= (nro-lower-ascii (aref *nro-path* (+ i 1))) 119)
                     (= (nro-lower-ascii (aref *nro-path* (+ i 2))) 105)
                     (= (nro-lower-ascii (aref *nro-path* (+ i 3))) 116)
                     (= (nro-lower-ascii (aref *nro-path* (+ i 4))) 99)
                     (= (nro-lower-ascii (aref *nro-path* (+ i 5))) 104)
                     (nro-sep-p (aref *nro-path* (+ i 6))))
            (setq best i)))))
    (if (and (/= best #xFFFFFFFF) (<= (- plen best) 500))
        (let ((slen (- plen best)))
          (declare (type (unsigned-byte 32) slen))
          (dotimes (k slen)
            (declare (type (unsigned-byte 32) k))
            (let ((b (aref *nro-path* (+ best k))))
              (declare (type (unsigned-byte 8) b))
              (setf (aref *nro-sd-path* k)
                    (cond ((= b 92) 47)
                          ((< k 6) (nro-lower-ascii b))
                          (t b)))))
          (setq *nro-sd-path-len* slen))
        (nro-put-default-sd-path)))
  nil)

(defun nro-f64 (f off)
  (declare (type u32 f off))
  (logior (f32 f off) (ash (f32 f (+ off 4)) 32)))

(defun nro-assets (f size name namelen)
  "the NACP and RomFS among the assets of the NRO of SIZE bytes staged at F, whose file is named by the NAMELEN bytes
   at NAME: kept for the launch, or none"
  (declare (type u32 f size) (type u64 name namelen))
  (setq *nro-romfs-off* 0 *nro-romfs-size* 0 *nro-nacp-off* 0 *nro-nacp-size* 0 *nro-path-len* 0 *nro-sd-path-len* 0)
  (when (and (> namelen 0) (<= namelen nro-path-max))
    (setq *nro-path-len* (wrap 32 namelen))
    (dotimes (k namelen) (setf (aref *nro-path* k) (mem-read 8 (+ name k)))))
  (nro-derive-sd-path)
  (let ((image (f32 f #x18)))
    (declare (type u32 image))
    (when (and (<= image size) (<= #x38 (- size image)) (bytes= (+ f image) "ASET"))
      (let ((rem (- size image)) (noff (nro-f64 f (+ image #x18))) (nlen (nro-f64 f (+ image #x20)))
            (off (nro-f64 f (+ image #x28))) (len (nro-f64 f (+ image #x30))))
        (declare (type (unsigned-byte 64) rem noff nlen off len))
        (when (and (/= nlen 0) (<= noff rem) (<= nlen (- rem noff)))
          (setq *nro-nacp-off* (+ image noff) *nro-nacp-size* nlen))
        (cond ((= len 0) nil)
              ((or (> off rem) (> len (- rem off)))
               (say 0 "nx: the NRO's RomFS, " (udec len) " bytes at " (udec off) " of its assets, passes its file ("
                    (udec size) " bytes): no RomFS"))
              ((> namelen nro-path-max)
               (say 0 "nx: the NRO's path is " (udec namelen) " bytes, past the kit's " (udec nro-path-max)
                    ": its RomFS is not mounted"))
              (t (setq *nro-romfs-off* (+ image off) *nro-romfs-size* len)))))))
