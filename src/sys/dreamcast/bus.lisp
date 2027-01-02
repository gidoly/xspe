;;;; bus.lisp - Dreamcast SH-4 (29-bit + P4) and AICA ARM7DI memory buses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(declaim (type (simple-array u32 (32)) *dc-unmapped-seen*)
         (type u32 *dc-unmapped-n*))
(defparameter *dc-unmapped-seen* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *dc-unmapped-n* 0)

(defun dc-note-unmapped (a rw)
  (declare (type u32 a) (type u8 rw))
  (setq *unmapped* (+ *unmapped* 1))
  (let ((seen 0))
    (declare (type u8 seen))
    (dotimes (i *dc-unmapped-n*)
      (when (= (aref *dc-unmapped-seen* i) a) (setq seen 1)))
    (when (and (= seen 0) (< *dc-unmapped-n* 32))
      (setf (aref *dc-unmapped-seen* *dc-unmapped-n*) a)
      (setq *dc-unmapped-n* (+ *dc-unmapped-n* 1))
      (if (= rw 0)
          (say 1 "dreamcast: unmapped R " (hex a 8) " pc=" (hex (sh-pc *cpu*) 8))
          (say 1 "dreamcast: unmapped W " (hex a 8) " pc=" (hex (sh-pc *cpu*) 8)))))
  nil)

(defun vram-off-32 (pa)
  "Convert a 32-bit non-interleaved VRAM address (0x04000000..0x047FFFFF) to 64-bit linear VRAM byte offset."
  (declare (type u32 pa))
  (logior (ash (logand pa #x3FFFFC) 1)
          (ash (logand pa #x400000) -20)
          (logand pa 3)))

(defun vram-off-ta (pa)
  "Convert a TA VRAM upload address (0x11000000..0x11FFFFFF) using SB_LMMODE0/1."
  (declare (type u32 pa))
  (let ((lm (if (< pa #x11800000) (logand *sb-lmmode0* 1) (logand *sb-lmmode1* 1))))
    (declare (type u32 lm))
    (if (= lm 1) (vram-off-32 pa) (logand pa #x007FFFFF))))

;;; ---- the SH-4's bus ----------------------------------------------------------------------------

(defun dc-pa (a) (declare (type u32 a)) (logand a #x1FFFFFFF))

;; the video memory's 32-bit view: the same chips with the address lines crossed (VRAM-OFF-32)
(defun vram-32-read (off bytes)
  (declare (type u32 off bytes))
  (let ((p (+ +vram+ (vram-off-32 off))))
    (declare (type u32 p))
    (case bytes
      (1 (mem-read 8 p))
      (2 (mem-read 16 p :le))
      (t (mem-read 32 p :le)))))

(defun vram-32-write (off bytes v)
  (declare (type u32 off bytes v))
  (let ((p (+ +vram+ (vram-off-32 off))))
    (declare (type u32 p))
    (case bytes
      (1 (mem-write 8 p (wrap 8 v)))
      (2 (mem-write 16 p (wrap 16 v) :le))
      (t (mem-write 32 p v :le))))
  nil)

;; 29 address bits come out of the CPU, whatever the area (P0..P3); P4 above FF000000 is the CPU's own. An access is
;; decided by where it starts. The registers answer in words (:part), and a peek of a register returns 0 with no effect
(defbusmap dc (:order :le :sizes (8 16 32) :aligned t :peek (8 16 32) :for ((isa.sh::sh-bus))
               :default (:read (progn (dc-note-unmapped (if (= bytes 4) a (logand a #xFFFFFFFC)) 0) 0)
                         :write (dc-note-unmapped a 1)))
  (ram      (:decode #x1C000000 #x0C000000) :mirror #x1000000 :ram +ram+ :after-write (dc-note-ram-write off))
  ;; the recompiler reads code in main memory alone (REC-CODE-P), so a write to the two others needs no word to it
  ;; Area 1 VRAM: 32-bit split-bank at 04000000h/06000000h and 64-bit linear at 05000000h/07000000h [KOS-PVR]
  (vram-32  (:decode #x1D000000 #x04000000)
            :read vram-32-read :write vram-32-write
            :peek vram-32-read :before (dc-pvr-sync-all))
  (vram     (:decode #x1D000000 #x05000000) :mirror #x800000 :ram +vram+ :after-write nil :before (dc-pvr-sync-all))
  ;; SH-4 P4 (0xFF000000..0xFFFFFFFF) and physical Area 7 mirror (0x1F000000..0x1FFFFFFF) [SH4HW]
  (p4       (:decode #x1F000000 #x1F000000)
            :read (p4-periph-read (logior #xFF000000 (logand a #x00FFFFFF)))
            :write (p4-periph-write (logior #xFF000000 (logand a #x00FFFFFF)) v))
  ;; the tile accelerator's inputs take words, and read as 0
  (ta-fifo  (:decode #x1F800000 #x10000000) :sizes (32) :write (ta-fifo-write32 (dc-pa a) v) :before (dc-pvr-sync-all))
  (ta-yuv   (:decode #x1F800000 #x10800000) :sizes (32) :write (ta-yuv-write32 (dc-pa a) v) :before (dc-pvr-sync-all))
  (ta-vram  (:decode #x1F000000 #x11000000) :sizes (32)
            :write (mem-write 32 (+ +vram+ (vram-off-ta (dc-pa a))) v :le) :before (dc-pvr-sync-all))
  (ta-zero  (:decode #x1F000000 #x10000000) :read 0)
  (pvr      (:decode #x1FFFE000 #x005F8000) :width 32 :part :read :read (pvr-read32 (dc-pa a)))
  (pvr-w    (:decode #x1FFFE000 #x005F8000) :sizes (16 32) :write (pvr-write32 (dc-pa a) v))
  (gdrom-b  (:decode #x1FFFFF00 #x005F7000) :sizes (8)
            :width 32 :part :read :read (gdrom-read32 (dc-pa a)))
  (gdrom    (:decode #x1FFFFF00 #x005F7000) :read (gdrom-read32 (dc-pa a)) :write (gdrom-write32 (dc-pa a) v))
  (sb-low   (:decode #x1FFFF800 #x005F6800) :width 32 :part :read :read (sb-read32 (dc-pa a)))
  (sb-high  (:decode #x1FFFF000 #x005F7000) :width 32 :part :read :read (sb-read32 (dc-pa a)))
  (sb-low-w  (:decode #x1FFFF800 #x005F6800) :sizes (16 32) :write (sb-write32 (dc-pa a) v))
  (sb-high-w (:decode #x1FFFF000 #x005F7000) :sizes (16 32) :write (sb-write32 (dc-pa a) v))
  (aica     (:decode #x1FFF0000 #x00700000)
            :width 32 :part :read :read (aica-read off) :write (aica-part-write off bytes v) :before (dc-aica-sync-all))
  (rtc      (:decode #x1FFF0000 #x00710000)
            :width 32 :part :read :read (aica-rtc-read off) :write (aica-rtc-part-write off bytes v) :before (dc-aica-sync-all))
  (aica-ram (:decode #x1FE00000 #x00800000) :mirror #x200000 :ram +aica-ram+ :after-write nil :before (dc-aica-sync-all))
  (bios     (:decode #x1FE00000 #x00000000) :mirror #x200000 :rom +bios+)
  (flash    (:decode #x1FFE0000 #x00200000) :mirror #x20000
            :read flash-read :write flash-write :peek flash-peek)
  (bios-w   (:decode #x1FE00000 #x00000000) :write :ignored))

;;; ---- the sound CPU's (ARM7DI) -------------------------------------------------------------------

(defbusmap arm7 (:order :le :width 32 :sizes (8 16 32 64) :aligned :own :open 0 :for ((isa.a32::arm-bus)))
  (ram  #x00000000 #x00800000 :mirror #x200000 :ram +aica-ram+)
  (aica #x00800000 #x00010000
        :width 32 :part :read :read (aica-read off) :write (aica-part-write off bytes v))
  (rtc  #x00810000 #x00010000
        :width 32 :part :read :read (aica-rtc-read off) :write (aica-rtc-part-write off bytes v)))
