;;;; gdrom.lisp - Sega Dreamcast GD-ROM ATA/SPI interface (005F7000h) and G1 DMA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

;;; ---------------------------------------------------------------------------
;;; State variables
;;; ---------------------------------------------------------------------------

(declaim (type (simple-array u8 (2048)) *gd-pio-buf*))
(defparameter *gd-pio-buf* (make-array 2048 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u16 (6)) *gd-pkt*))
(defparameter *gd-pkt* (make-array 6 :element-type 'u16 :initial-element 0))

(declaim (type u8 *gd-pkt-pos*))
(defparameter *gd-pkt-pos* 0)

(declaim (type u8 *gd-wait-pkt*))
(defparameter *gd-wait-pkt* 0)

(declaim (type u32 *gd-pio-len*))
(defparameter *gd-pio-len* 0)

(declaim (type u32 *gd-pio-pos*))
(defparameter *gd-pio-pos* 0)

(declaim (type u8 *gd-status*))
(defparameter *gd-status* #x50)

(declaim (type u8 *gd-ireason*))
(defparameter *gd-ireason* 0)

(declaim (type u8 *gd-error*))
(defparameter *gd-error* 0)

(declaim (type u8 *gd-features*))
(defparameter *gd-features* 0)

(declaim (type u8 *gd-sectcnt*))
(defparameter *gd-sectcnt* 0)

(declaim (type u8 *gd-sectnum*))
(defparameter *gd-sectnum* #x11)

(declaim (type u16 *gd-byctl*))
(defparameter *gd-byctl* 0)

(declaim (type u8 *gd-drvsel*))
(defparameter *gd-drvsel* #xA0)

(declaim (type u32 *gd-dma-fad*))
(defparameter *gd-dma-fad* 150)

(declaim (type u32 *gd-dma-secs*))
(defparameter *gd-dma-secs* 0)

;;; ---------------------------------------------------------------------------
;;; gdrom-reset - zero all buffers and state, restore defaults
;;; ---------------------------------------------------------------------------

(defun gdrom-reset ()
  "Reset GD-ROM controller state to power-on defaults."
  (dotimes (i 2048)
    (setf (aref *gd-pio-buf* i) 0))
  (dotimes (i 6)
    (setf (aref *gd-pkt* i) 0))
  (setf *gd-pkt-pos* 0)
  (setf *gd-wait-pkt* 0)
  (setf *gd-pio-len* 0)
  (setf *gd-pio-pos* 0)
  (setf *gd-status* #x50)
  (setf *gd-ireason* 0)
  (setf *gd-error* 0)
  (setf *gd-features* 0)
  (setf *gd-sectcnt* 0)
  (setf *gd-sectnum* #x11)
  (setf *gd-byctl* 0)
  (setf *gd-drvsel* #xA0)
  (setf *gd-dma-fad* 150)
  (setf *gd-dma-secs* 0)
  nil)

;;; ---------------------------------------------------------------------------
;;; gdrom-read-sector - load one 2048-byte sector from disc image into PIO buf
;;; ---------------------------------------------------------------------------

(defun gdrom-read-sector (fad)
  "Read a single GD-ROM sector at FAD into *gd-pio-buf*."
  (declare (type u32 fad))
  (let* ((adj-fad (if (>= fad 150) (- fad 150) fad))
         (offset (logand (* adj-fad 2048) #x007FFFFF)))
    (if (< offset *disc-size*)
        (let* ((remaining (- *disc-size* offset))
               (copy-len (if (< remaining 2048) remaining 2048)))
          (dotimes (i copy-len)
            (setf (aref *gd-pio-buf* i)
                  (mem-read 8 (+ +gd-buf+ offset i))))
          (dotimes (i (- 2048 copy-len))
            (setf (aref *gd-pio-buf* (+ copy-len i)) 0)))
      ;; Offset beyond disc image: zero-fill entire buffer
      (dotimes (i 2048)
        (setf (aref *gd-pio-buf* i) 0)))
    (setf *gd-sectors-read* (+ *gd-sectors-read* 1))
    nil))

;;; ---------------------------------------------------------------------------
;;; gdrom-start-pio - begin a PIO data transfer of nbytes
;;; ---------------------------------------------------------------------------

(defun gdrom-start-pio (nbytes)
  "Start a GD-ROM PIO transfer of NBYTES bytes."
  (declare (type u32 nbytes))
  (setf *gd-pio-len* nbytes)
  (setf *gd-pio-pos* 0)
  (setf *gd-byctl* nbytes)
  ;; IO=1, CoD=0 -> ireason = 2
  (setf *gd-ireason* 2)
  ;; DRDY | DSC | DRQ = #x50 | #x08 = #x58
  (setf *gd-status* #x58)
  (holly-raise-ext +ist-ext-gdrom+)
  nil)

;;; ---------------------------------------------------------------------------
;;; gdrom-exec-spi - decode and execute one SPI command packet
;;; ---------------------------------------------------------------------------

(defun gdrom-exec-spi ()
  "Execute the SPI command assembled in *gd-pkt*."
  (let* ((cmd-byte (logand (aref *gd-pkt* 0) #xFF))
         (cmd-high (ash (aref *gd-pkt* 0) -8)))
    (cond
      ;; TEST_UNIT_READY (0x00)
      ((= cmd-byte #x00)
       (setf *gd-status* #x50)
       (setf *gd-ireason* 3)
       (holly-raise-ext +ist-ext-gdrom+)
       nil)

      ;; REQUEST_SENSE (0x10) - return disc format info
      ((= cmd-byte #x10)
       ;; Zero first 10 bytes then fill sense data
       (dotimes (i 10)
         (setf (aref *gd-pio-buf* i) 0))
       ;; byte0 = #x01 (PAUSE), byte1 = #x10 (GD format)
       (setf (aref *gd-pio-buf* 0) #x01)
       (setf (aref *gd-pio-buf* 1) #x10)
       ;; bytes 2..4 = FAD 150 = #x96, LE: byte2=#x96 byte3=#x00 byte4=#x00
       ;; Actually spec says bytes 2..4 = #x00 #x00 #x96 (big-endian FAD)
       (setf (aref *gd-pio-buf* 2) #x00)
       (setf (aref *gd-pio-buf* 3) #x00)
       (setf (aref *gd-pio-buf* 4) #x96)
       ;; bytes 5..9 remain zero
       (gdrom-start-pio 10)
       nil)

      ;; REQUEST_MODE (0x11) - return 32-byte mode page (all zeros)
      ((= cmd-byte #x11)
       (dotimes (i 32)
         (setf (aref *gd-pio-buf* i) 0))
       (gdrom-start-pio 32)
       nil)

      ;; GET_TOC (0x14) - return 408-byte Table of Contents
      ((= cmd-byte #x14)
       ;; Zero entire 408 bytes
       (dotimes (i 408)
         (setf (aref *gd-pio-buf* i) 0))
       ;; Track 1 entry at offset 0: start FAD = 150 (#x96), ctrl=4, track#=1
       ;; LE u32 at offset 0: byte0=#x96 byte1=#x00 byte2=#x01 byte3=#x41
       (setf (aref *gd-pio-buf* 0) #x96)
       (setf (aref *gd-pio-buf* 1) #x00)
       (setf (aref *gd-pio-buf* 2) #x01)
       (setf (aref *gd-pio-buf* 3) #x41)
       ;; Lead-out track entry at offset 99*4 = 396:
       ;; start FAD = 150, ctrl=4, track#=1 -> same pattern
       (setf (aref *gd-pio-buf* (+ (* 99 4) 0)) #x96)
       (setf (aref *gd-pio-buf* (+ (* 99 4) 1)) #x00)
       (setf (aref *gd-pio-buf* (+ (* 99 4) 2)) #x01)
       (setf (aref *gd-pio-buf* (+ (* 99 4) 3)) #x41)
       ;; First/last session info at offset 99*4+4 = 400:
       ;; LE u32 = #x01010000 -> byte0=#x00 byte1=#x00 byte2=#x01 byte3=#x01
       (setf (aref *gd-pio-buf* (+ (* 99 4) 4)) #x00)
       (setf (aref *gd-pio-buf* (+ (* 99 4) 5)) #x00)
       (setf (aref *gd-pio-buf* (+ (* 99 4) 6)) #x01)
       (setf (aref *gd-pio-buf* (+ (* 99 4) 7)) #x01)
       (gdrom-start-pio 408)
       nil)

      ;; CD_READ (0x30) - read sectors via DMA or PIO
      ((= cmd-byte #x30)
       (let* ((b2 (logand (aref *gd-pkt* 1) #xFF))
              (b3 (ash (aref *gd-pkt* 1) -8))
              (b4 (logand (aref *gd-pkt* 2) #xFF))
              (fad (logior (ash b2 16) (ash b3 8) b4))
              (b8 (logand (aref *gd-pkt* 4) #xFF))
              (b9 (ash (aref *gd-pkt* 4) -8))
              (b10 (logand (aref *gd-pkt* 5) #xFF))
              (secs (logior (ash b8 16) (ash b9 8) b10)))
         (setf *gd-dma-fad* fad)
         ;; Ensure at least 1 sector
         (setf *gd-dma-secs* (if (< secs 1) 1 secs))
         ;; Check DMA mode: features bit 0 set
         (if (= (logand *gd-features* 1) 1)
             ;; DMA mode: set status, raise GD-ROM interrupt for G1 DMA
             (progn
               (setf *gd-status* #x50)
               (holly-raise-ext +ist-ext-gdrom+)
               nil)
           ;; PIO mode: read first sector and start PIO transfer
           (progn
             (gdrom-read-sector fad)
             (gdrom-start-pio 2048)
             nil))))

      ;; Sega check commands (0x70, 0x71)
      ((or (= cmd-byte #x70) (= cmd-byte #x71))
       (setf *gd-status* #x50)
       (setf *gd-ireason* 3)
       (holly-raise-ext +ist-ext-gdrom+)
       nil)

      ;; Unknown command: just set status and raise interrupt
      (t
       (setf *gd-status* #x50)
       (holly-raise-ext +ist-ext-gdrom+)
       nil))))

;;; ---------------------------------------------------------------------------
;;; gdrom-dma-start - G1 DMA transfer from GD-ROM buffer to Main RAM
;;; ---------------------------------------------------------------------------

(defun gdrom-dma-start ()
  "Perform GD-ROM G1 DMA transfer when *sb-gden* is active."
  (if (= *sb-gden* 1)
      (let* ((raw-len *sb-gdlen*)
             (len (logand raw-len #x00FFFFE0))
             (src-base +gd-buf+)
             (dst-addr (+ +ram+ (logand *sb-gdstar* #x00FFFFFF)))
             ;; Compute source offset within disc image for current FAD
             (adj-fad (if (>= *gd-dma-fad* 150) (- *gd-dma-fad* 150) *gd-dma-fad*))
             (src-offset (logand (* adj-fad 2048) #x007FFFFF)))
        ;; Copy bytes from disc image to Main RAM, wrapping within +gd-buf-size+
        (dotimes (i len)
          (let* ((cur-src (logand (+ src-offset i) (- +gd-buf-size+ 1))))
            (mem-write 8 (+ dst-addr i)
                       (mem-read 8 (+ +gd-buf+ cur-src)))))
        (let ((sectors (ash len -11)))
          (declare (type u32 sectors))
          (setf *gd-sectors-read*
                (+ *gd-sectors-read* (if (< sectors 1) 1 sectors))))
        (setf *sb-gdst* 0)
        (setf *gd-status* #x50)
        (holly-raise-nrm +ist-gdrom-dma+))
      nil))

(defun gdrom-read32 (pa)
  "Read a 32-bit value from GD-ROM registers at physical address PA."
  (declare (type u32 pa))
  (let ((reg (logand pa #xFF)))
    (declare (type u32 reg))
    (cond
      ;; Status register at offset #x18
      ((= reg #x18)
       *gd-status*)

      ;; Data port at offset #x80 - pop 16-bit LE word from PIO buffer
      ((= reg #x80)
       (let* ((pos *gd-pio-pos*)
              (lo-byte (if (< pos 2048) (aref *gd-pio-buf* pos) 0))
              (hi-byte (if (and (< (+ pos 1) *gd-pio-len*) (< (+ pos 1) 2048))
                           (aref *gd-pio-buf* (+ pos 1))
                           0)))
         (declare (type u32 pos) (type u8 lo-byte hi-byte))
         ;; Advance position by 2
         (setf *gd-pio-pos* (+ pos 2))
         ;; If we've consumed all data, signal completion
         (if (>= *gd-pio-pos* *gd-pio-len*)
             (progn
               (setf *gd-status* #x50)
               (setf *gd-ireason* 3)
               (holly-raise-ext +ist-ext-gdrom+)))
         ;; Return 16-bit LE word
         (logior lo-byte (ash hi-byte 8))))

      ;; Error register at #x84
      ((= reg #x84)
       *gd-error*)

      ;; Interrupt reason at #x88
      ((= reg #x88)
       *gd-ireason*)

      ;; Sector number at #x8C
      ((= reg #x8C)
       *gd-sectnum*)

      ;; BYCTL low byte at #x90
      ((= reg #x90)
       (logand *gd-byctl* #xFF))

      ;; BYCTL high byte at #x94
      ((= reg #x94)
       (logand (ash *gd-byctl* -8) #xFF))

      ;; Drive selector at #x98
      ((= reg #x98)
       *gd-drvsel*)

      ;; Command/status read at #x9C - clear interrupt and return status
      ((= reg #x9C)
       (progn
         (holly-clear-ext +ist-ext-gdrom+)
         *gd-status*))

      ;; Default: return 0
      (t 0))))

;;; ---------------------------------------------------------------------------
;;; gdrom-write32 - handle 32-bit writes to GD-ROM register space
;;; ---------------------------------------------------------------------------

(defun gdrom-write32 (pa v)
  "Write a 32-bit value V to GD-ROM registers at physical address PA."
  (declare (type u32 pa v))
  (let ((reg (logand pa #xFF)))
    (declare (type u32 reg))
    (cond
      ;; Device control at offset #x18 - bit 2 = SRST
      ((= reg #x18)
       (if (logbitp 2 v)
           (gdrom-reset))
       nil)

      ;; Data port write at #x80 - assemble SPI packet words
      ((= reg #x80)
       (if (= *gd-wait-pkt* 1)
           (let ((pos *gd-pkt-pos*))
             ;; Store 16-bit LE word into packet array
             (setf (aref *gd-pkt* pos) (logand v #xFFFF))
             ;; Increment packet position
             (setf *gd-pkt-pos* (+ pos 1))
             ;; When all 6 words received, execute the SPI command
             (if (= *gd-pkt-pos* 6)
                 (progn
                   (setf *gd-wait-pkt* 0)
                   (gdrom-exec-spi))))
           nil)
       nil)

      ;; Features register at #x84
      ((= reg #x84)
       (setf *gd-features* (logand v #xFF))
       nil)

      ;; Sector count at #x88
      ((= reg #x88)
       (setf *gd-sectcnt* (logand v #xFF))
       nil)

      ;; Sector number at #x8C
      ((= reg #x8C)
       (setf *gd-sectnum* (logand v #xFF))
       nil)

      ;; BYCTL low byte at #x90
      ((= reg #x90)
       (setf *gd-byctl* (logior (logand *gd-byctl* #xFF00) (logand v #xFF)))
       nil)

      ;; BYCTL high byte at #x94
      ((= reg #x94)
       (setf *gd-byctl* (logior (logand *gd-byctl* #x00FF)
                                (ash (logand v #xFF) 8)))
       nil)

      ;; Drive selector at #x98
      ((= reg #x98)
       (setf *gd-drvsel* (logand v #xFF))
       nil)

      ;; GD_COMMAND at #x9C - issue ATA-like commands
      ((= reg #x9C)
       (let ((cmd (logand v #xFF)))
         (cond
           ;; PACKET command (#xA0): begin SPI packet assembly
           ((= cmd #xA0)
            (setf *gd-wait-pkt* 1)
            (setf *gd-pkt-pos* 0)
            ;; DRDY | DSC | DRQ = #x58
            (setf *gd-status* #x58)
            ;; CoD=1, IO=0 -> ireason = 1
            (setf *gd-ireason* 1))

           ;; IDENTIFY_PACKET_DEVICE (#x08), PACKET (#xEF), STANDBY IMMEDIATE (#xEC)
           ((or (= cmd #x08) (= cmd #xEF) (= cmd #xEC))
            (setf *gd-status* #x50)
            (setf *gd-ireason* 3)
            (holly-raise-ext +ist-ext-gdrom+))

           ;; Unknown command
           (t
            (setf *gd-status* #x50)
            (holly-raise-ext +ist-ext-gdrom+))))
       nil)

      ;; Default: ignore write
      (t nil))))
