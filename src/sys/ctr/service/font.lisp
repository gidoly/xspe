;;;; font.lisp - APT's shared font: the open stand-in, expanded and relocated where the application sees it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; After ScarletNX's src/3ds/services/font.c ([SCARLETNX]), ported from
;;;; Azahar's apt.cpp (LoadSharedFont, DecompressLZ11, GetSharedFont) and
;;;; bcfnt.cpp (RelocateSharedFont) (Copyright 2015-2026 Citra Emulator
;;;; Project / Azahar Emulator Project, GPL-2.0-or-later) (unverified).
;;;;
;;;; No system title is read: the font is the stand-in Azahar carries
;;;; ([AZAHARFONT]: Montserrat and GNU Unifont), which the build fetches and
;;;; writes as a file (cmake/ctr.cmake, SHARED-FONT-PATH). It is a RomFS
;;;; (level 3) of one file, cbf_std.bcfnt.lz: LZ11, the 3DS's: #x11 and the
;;;; size in three bytes, then flag bytes whose bits take a literal (0) or a
;;;; copy (1) of 2, 3 or 4 bytes of length and distance.
;;;;
;;;; The block APT gives: #x80 bytes of header (the status, 2 loaded; the
;;;; region, 1; the font's size), then the font, its magic CFNT made CFNU and
;;;; its pointers (FINF's three, CMAP's and CWDH's next links, TGLP's sheets)
;;;; moved to where the block is: its pages' linear heap address, as Azahar
;;;; relocates it, which is also where MapMemoryBlock with address 0 maps it
;;;; (kernel/svc.lisp). The pages are FCRAM's past the application's region.

(in-package :sys.ctr.hle)

(declaim (type u32 *font-block*))
(defparameter *font-block* 0)

(defun lz11 (src size out want)
  "the LZ11 stream at SRC (SIZE bytes) expanded to WANT bytes at OUT -> 1, or 0 when it is no such stream"
  (declare (type u32 src size out want))
  (let ((at 4) (used 0) (bad 0))
    (declare (type u32 at used bad))
    (loop while (and (= bad 0) (< used want))
          do (if (>= at size)
                 (setq bad 1)
                 (let ((flags (rd8 (+ src at))) (mask #x80))
                   (declare (type u32 flags mask))
                   (setq at (+ at 1))
                   (loop while (and (= bad 0) (/= mask 0) (< used want))
                         do (cond ((>= at size) (setq bad 1))
                                  ((= (logand flags mask) 0)
                                   (wr8 (+ out used) (rd8 (+ src at)))
                                   (setq used (+ used 1) at (+ at 1)))
                                  (t
                                   (let* ((lead (rd8 (+ src at))) (kind (ash lead -4)) (length 0) (distance 0))
                                     (declare (type u32 lead kind length distance))
                                     (setq at (+ at 1))
                                     (if (< (- size at) (case kind (0 2) (1 3) (t 1)))
                                         (setq bad 1)
                                         (progn
                                           (case kind
                                             (0 (setq length (+ (logior (ash (logand lead 15) 4) (ash (rd8 (+ src at)) -4)) #x11)
                                                      distance (+ (logior (ash (logand (rd8 (+ src at)) 15) 8) (rd8 (+ src at 1))) 1)
                                                      at (+ at 2)))
                                             (1 (setq length (+ (logior (ash (logand lead 15) 12) (ash (rd8 (+ src at)) 4)
                                                                        (ash (rd8 (+ src at 1)) -4))
                                                                #x111)
                                                      distance (+ (logior (ash (logand (rd8 (+ src at 1)) 15) 8) (rd8 (+ src at 2))) 1)
                                                      at (+ at 3)))
                                             (t (setq length (+ kind 1)
                                                      distance (+ (logior (ash (logand lead 15) 8) (rd8 (+ src at))) 1)
                                                      at (+ at 1))))
                                           (if (or (> distance used) (> length (- want used)))
                                               (setq bad 1)
                                               (progn
                                                 (dotimes (i length)
                                                   (wr8 (+ out used i) (rd8 (+ out (- used distance) i))))
                                                 (setq used (+ used length)))))))))
                            (setq mask (ash mask -1))))))
    (if (= bad 0) 1 0)))

(defun cfnt-base (block size)
  "the address the CFNT at BLOCK + #x80 was built for, from its sections' places (Azahar's first pass),
   #xFFFFFFFF when its sections do not hold together within SIZE bytes"
  (declare (type u32 block size))
  (let* ((cfnt (+ block #x80)) (at (+ #x80 (rd16 (+ cfnt 6)))) (count (rd32 (+ cfnt #x10)))
         (cmap 0) (cwdh 0) (tglp 0) (fcmap 0) (fcwdh 0) (ftglp 0) (bad 0))
    (declare (type u32 cfnt at count cmap cwdh tglp fcmap fcwdh ftglp bad))
    (unless (bytes= cfnt "CFNT") (setq bad 1))
    (dotimes (i count)
      (when (= bad 0)
        (if (or (> at size) (< (- size at) 8))
            (setq bad 1)
            (let* ((s (+ block at)) (bytes (rd32 (+ s 4))))
              (declare (type u32 s bytes))
              (if (or (< bytes 8) (> bytes (- size at)))
                  (setq bad 1)
                  (progn
                    (cond ((bytes= s "FINF")
                           (setq ftglp (wrap 32 (- (rd32 (+ s #x10)) 8)) fcwdh (wrap 32 (- (rd32 (+ s #x14)) 8))
                                 fcmap (wrap 32 (- (rd32 (+ s #x18)) 8))))
                          ((bytes= s "CMAP") (when (= cmap 0) (setq cmap at)))
                          ((bytes= s "CWDH") (when (= cwdh 0) (setq cwdh at)))
                          ((bytes= s "TGLP") (when (= tglp 0) (setq tglp at))))
                    (setq at (+ at bytes))))))))
    (let ((base (wrap 32 (- fcmap cmap))))
      (if (and (= bad 0) (/= cmap 0) (/= cwdh 0) (/= tglp 0) (= base (wrap 32 (- fcwdh cwdh)))
               (= base (wrap 32 (- ftglp tglp))))
          base
          #xFFFFFFFF))))

(defun move-pointer (ea delta)
  (declare (type u32 ea delta))
  (wr32 ea (wrap 32 (+ (rd32 ea) delta)))
  nil)

(defun cfnt-relocate (block delta)
  "every pointer of the CFNT at BLOCK + #x80 moved by DELTA (Azahar's second pass)"
  (declare (type u32 block delta))
  (let* ((cfnt (+ block #x80)) (at (+ #x80 (rd16 (+ cfnt 6)))))
    (declare (type u32 cfnt at))
    (dotimes (i (rd32 (+ cfnt #x10)))
      (let ((s (+ block at)))
        (cond ((bytes= s "FINF") (move-pointer (+ s #x10) delta) (move-pointer (+ s #x14) delta)
               (move-pointer (+ s #x18) delta))
              ((bytes= s "CMAP") (unless (= (rd32 (+ s #x10)) 0) (move-pointer (+ s #x10) delta)))
              ((bytes= s "CWDH") (unless (= (rd32 (+ s #xC)) 0) (move-pointer (+ s #xC) delta)))
              ((bytes= s "TGLP") (move-pointer (+ s #x1C) delta)))
        (setq at (+ at (rd32 (+ s 4)))))))
  nil)

(defun font-load ()
  "the shared font's block made -> its object, 0 when there is none (said)"
  (let* ((p (stage-alloc 4096)) (n (shared-font-path p))
         (m (if (= n 0) -1 (host-asset-path p n p 4096)))
         (h (if (< m 0) -1 (host-file-open p (wrap 32 m)))))
    (declare (type u32 p n) (type s32 m h))
    (if (< h 0)
        (progn (if (= n 0)
                   (say 0 "ctr: APT: the shared font stand-in is not in this build (cmake/ctr.cmake could not fetch it)")
                   (say 0 "ctr: APT: ctr/shared_font.romfs was not found beside the binary, in ScarletNX's data folder or in the current folder"))
               0)
        (let* ((fsize (host-file-size h)) (f (stage-alloc (max 64 fsize))))
          (declare (type s64 fsize) (type u32 f))
          (if (or (< fsize #x60) (= f 0) (/= (host-file-read h 0 f fsize) fsize))
              (progn (host-file-close h) 0)
              (let* ((meta (+ f (rd32 (+ f #x1C)))) (at (+ f (rd32 (+ f #x24)) (rd32 (+ meta 8))))
                     (bytes (rd32 (+ meta #x10))) (want (ash (rd32 at) -8))
                     (size (* +page+ (ceiling (+ #x80 want) +page+))) (phys (fc-alloc-sys size))
                     (va (+ *linear-base* (- phys +fcram-phys+))))
                (declare (type u32 meta at bytes want size phys va))
                (host-file-close h)
                (cond ((or (/= (rd8 at) #x11) (= phys 0)) (say 0 "ctr: APT: the shared font stand-in is no LZ11 font") 0)
                      ((= (lz11 at bytes (+ va #x80) want) 0) (say 0 "ctr: APT: the shared font's LZ11 is broken") 0)
                      (t (let ((base (cfnt-base va (+ #x80 want))))
                           (if (= base #xFFFFFFFF)
                               (progn (say 0 "ctr: APT: the shared font's CFNT does not hold together") 0)
                               (let ((o (block-new va size phys 0)))
                                 (cfnt-relocate va (wrap 32 (- va base)))
                                 (put-literal (+ va #x80) "CFNU")
                                 (wr32 va 2) (wr32 (+ va 4) 1) (wr32 (+ va 8) want)
                                 (ctr-map va size +ms-shared+ +perm-r+)
                                 (unless (= o 0) (obj-ref o))
                                 (say 1 "ctr: APT: the shared font at " (hex va 8) ", " (udec want) " bytes")
                                 o)))))))))))

(defun font-reset () (setq *font-block* 0) nil)
