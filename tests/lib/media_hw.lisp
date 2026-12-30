;;;; media_hw.lisp - hybrid :media-hw + :media-lisp fallback dispatcher tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. H.264 HW path (handles 0..15 in eval, or runtime UNBUILT -> Lisp fallback 16..31 in lowered C)
;;;;      coexisting with VP8/VP9/JPEG/MP3/AAC/ATRAC3/ATRAC3+/ATRAC9 pure-Lisp fallback (handles 16..31).
;;;;   2. Real 16x8 JPEG decode through HOST-MEDIA-* via Lisp fallback handle (>= 16).
;;;;   3. Negative-error guard (Neon Check #1): unknown codecs, invalid config, and full Lisp slot table
;;;;      return negative HOST-MEDIA-* codes untouched (never shifted by +16 into positive handles).
;;;;   4. Handle range isolation (Neon Check #2): out-of-range handles (>= 32) are cleanly refused, and
;;;;      MEDIA-CLOSE-ALL cleanly releases both HW (0..15) and Lisp (16..31) slots.

(in-package :lib)

(declaim (type (simple-array (unsigned-byte 8) (273)) *mhw-jpg*))

(defparameter *mhw-jpg*
  (make-array 273 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #xFF #xD8 #xFF #xFE #x00 #x10 #x4C #x61 #x76 #x63 #x36 #x32 #x2E #x32 #x38 #x2E
    #x31 #x30 #x33 #x00 #xFF #xDB #x00 #x43 #x00 #x08 #x04 #x04 #x04 #x04 #x04 #x05
    #x05 #x05 #x05 #x05 #x05 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06
    #x06 #x06 #x07 #x07 #x07 #x08 #x08 #x08 #x07 #x07 #x07 #x06 #x06 #x07 #x07 #x08
    #x08 #x08 #x08 #x09 #x09 #x09 #x08 #x08 #x08 #x08 #x09 #x09 #x0A #x0A #x0A #x0C
    #x0C #x0B #x0B #x0E #x0E #x0E #x11 #x11 #x14 #xFF #xC4 #x00 #x5E #x00 #x01 #x01
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x05 #x07
    #x01 #x01 #x01 #x01 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x06 #x05 #x04 #x07 #x10 #x00 #x02 #x03 #x01 #x01 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x05 #x07 #x23 #xA2 #x32 #x42 #x11 #x00 #x02
    #x02 #x01 #x05 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x06
    #x04 #x23 #x41 #x31 #x32 #xA1 #x81 #x51 #x42 #xFF #xC0 #x00 #x11 #x08 #x00 #x08
    #x00 #x10 #x03 #x01 #x12 #x00 #x02 #x12 #x00 #x03 #x12 #x00 #xFF #xDA #x00 #x0C
    #x03 #x01 #x00 #x02 #x11 #x03 #x11 #x00 #x3F #x00 #x01 #x4C #x55 #xCD #x19 #x28
    #x4A #x7C #x94 #x66 #x38 #x6B #x67 #x21 #xA9 #x99 #x20 #xAD #xBE #xEC #xB7 #xCC
    #x84 #x16 #xFE #x3A #x03 #x53 #x15 #x73 #x46 #x4A #x12 #x9F #x26 #xF9 #x8E #x1A
    #xD9 #xC8 #x6A #x66 #x4E #xDE #xB6 #xFB #xB2 #xDF #x32 #x10 #x5B #xF8 #xE8 #xFF
    #xD9)))

(defun mhw-put-s32 (v)
  (declare (type s32 v))
  (if (< v 0)
      (progn
        (host-write-string "-")
        (host-write-udec (the u32 (- 0 v))))
      (host-write-udec (the u32 v)))
  nil)

(define-entry main "main" ()
  (media-close-all)
  (let* ((h264 (host-media-open media-h264))
         (h264-cfg (host-media-open-config media-h264 0 0 1 0 0))
         (h-vp8 (host-media-open media-vp8))
         (h-vp9 (host-media-open media-vp9))
         (h-jpg (host-media-open media-jpeg))
         (h-mp3 (host-media-open media-mp3))
         (h-aac (host-media-open media-aac))
         (h-at3 (host-media-open media-atrac3))
         (h-at3p (host-media-open media-atrac3plus))
         (h-at9 (host-media-open media-atrac9)))
    (declare (type s32 h264 h264-cfg h-vp8 h-vp9 h-jpg h-mp3 h-aac h-at3 h-at3p h-at9))
    ;; Print handle classes: H.264 open + open-config, and Lisp fallback handles
    (mhw-put-s32 h264) (host-write-string " ")
    (mhw-put-s32 h264-cfg) (host-write-string " ")
    (mhw-put-s32 h-vp8) (host-write-string " ")
    (mhw-put-s32 h-vp9) (host-write-string " ")
    (mhw-put-s32 h-jpg) (host-write-string " ")
    (mhw-put-s32 h-mp3) (host-write-string " ")
    (mhw-put-s32 h-aac) (host-write-string " ")
    (mhw-put-s32 h-at3) (host-write-string " ")
    (mhw-put-s32 h-at3p) (host-write-string " ")
    (mhw-put-s32 h-at9) (host-newline)
    ;; Decode real 16x8 JPEG via Lisp fallback handle (>= 16)
    (let ((hj (the u32 h-jpg)))
      (declare (type u32 hj))
      (dotimes (i 273)
        (host-media-put hj i (aref *mhw-jpg* i)))
      (let* ((dec (host-media-decode hj 273))
             (w (host-media-width hj))
             (ht (host-media-height hj))
             (comp (host-media-components hj))
             (col (host-media-color hj))
             (img (host-media-image hj #x1000 64 media-pixel-rgba))
             (fl (host-media-flush hj)))
        (declare (type s32 dec img fl) (type u32 w ht comp col))
        (mhw-put-s32 dec) (host-write-string " ")
        (host-write-udec w) (host-write-string " ")
        (host-write-udec ht) (host-write-string " ")
        (host-write-udec comp) (host-write-string " ")
        (host-write-udec col) (host-write-string " ")
        (mhw-put-s32 img) (host-write-string " ")
        (mhw-put-s32 fl) (host-newline)))
    ;; Neon Check #1: negative error guard (unknown codec, invalid config, full Lisp table)
    (let ((e-zero (host-media-open 0))
          (e-unk (host-media-open 99))
          (e-cfg (host-media-open-config media-aac 0 300 0 2 48000)))
      (declare (type s32 e-zero e-unk e-cfg))
      (mhw-put-s32 e-zero) (host-write-string " ")
      (mhw-put-s32 e-unk) (host-write-string " ")
      (mhw-put-s32 e-cfg) (host-newline))
    ;; Fill remaining Lisp slots up to 16, then verify next open returns -3 (host-media-full), NOT +13
    (media-close-all)
    (let ((ok-fill 1))
      (declare (type u32 ok-fill))
      (dotimes (i 16)
        (let ((h (host-media-open media-vp8)))
          (declare (type s32 h))
          (when (/= h (+ i 16))
            (setq ok-fill 0))))
      (let ((e-full1 (host-media-open media-vp8))
            (e-full2 (host-media-open-config media-aac 0 0 0 2 48000)))
        (declare (type s32 e-full1 e-full2))
        (host-write-udec ok-fill) (host-write-string " ")
        (mhw-put-s32 e-full1) (host-write-string " ")
        (mhw-put-s32 e-full2) (host-newline)))
    ;; Neon Check #2: out-of-range handle isolation (>= 32)
    (host-media-close 32)
    (host-media-put 32 0 42)
    (let ((r-in (host-media-input 32 #x100 4))
          (r-dec (host-media-decode 32 4))
          (r-fl (host-media-flush 32))
          (r-img (host-media-image 32 #x1000 64 media-pixel-rgba))
          (r-w (host-media-width 32))
          (r-h (host-media-height 63))
          (r-ch (host-media-channels 32))
          (r-s (host-media-sample 32 0 0)))
      (declare (type s32 r-in r-dec r-fl r-img r-s) (type u32 r-w r-h r-ch))
      (mhw-put-s32 r-in) (host-write-string " ")
      (mhw-put-s32 r-dec) (host-write-string " ")
      (mhw-put-s32 r-fl) (host-write-string " ")
      (mhw-put-s32 r-img) (host-write-string " ")
      (host-write-udec r-w) (host-write-string " ")
      (host-write-udec r-h) (host-write-string " ")
      (host-write-udec r-ch) (host-write-string " ")
      (mhw-put-s32 r-s) (host-newline))
    ;; Verify media-close-all releases all slots cleanly
    (media-close-all)
    (let ((h-after (host-media-open media-jpeg)))
      (declare (type s32 h-after))
      (mhw-put-s32 h-after) (host-newline)))
  nil)
