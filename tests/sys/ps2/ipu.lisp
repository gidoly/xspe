;;;; ipu.lisp - tests of the IPU's registers, input FIFO and bit stream in the machine (src/sys/ps2/ipu.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Through the registers the EE reads and writes and DMA channel 4: a
;;;; stream of known bytes at #x90000 goes to the IPU a quadword at a time
;;;; as its input FIFO asks ([PCSX2] IPU_Fifo.cpp: it asks with one
;;;; quadword or none, and after a clear, and takes until it holds 8), FDEC
;;;; skips bits and IPU_CMD reads the next 32, the first bit the most
;;;; significant ([PS2TEK] "IPU I/O Registers", "IPU Commands"); IPU_CTRL
;;;; and IPU_BP say what the unit holds, and the channel's MADR and QWC what
;;;; it has moved; a command short of data keeps the unit busy until the
;;;; stream brings it; a command's end raises INTC line 8.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun stream-byte (i) (logand (+ (* i 37) 11 (ash i -3)) #xFF))

(defun stream-bits (pos)
  "the 32 bits of the stream from bit POS, the first the most significant"
  (let ((v 0))
    (dotimes (k 5) (setq v (logior (ash v 8) (stream-byte (+ (floor pos 8) k)))))
    (ldb (byte 32 (- 8 (mod pos 8))) v)))

(defun fdec (skip)
  "FDEC with SKIP bits -> IPU_CMD's read, its busy bit"
  (io-write32 #x10002000 (logior #x40000000 skip))
  (list (io-read32 #x10002000) (ash (io-read32 #x10002004) -31)))

(defun ipu-line () (ldb (byte 1 8) *intc-stat*))
(defun line-clear () (io-write32 #x1000F000 #x100))
(defun d4 (off) (io-read32 (+ #x1000B400 off)))
(defun cis4 () (ldb (byte 1 4) (io-read32 #x1000E010)))

;; CSC's test macroblocks: SAMPLE of plane PLANE (0 Y, 1 Cb, 2 Cr) at row R, column C of each KIND
(defun csc-sample (kind plane r c)
  (case kind
    (:ramp (case plane (0 (+ (* 16 r) c)) (1 (+ (* 32 r) (* 4 c))) (t (- 255 (+ (* 32 c) (* 4 r))))))  ; every Y
    (:red (case plane (0 81) (1 90) (t 240)))
    (:black-white (case plane (0 (if (< r 8) 16 235)) (t 128)))
    (t (case plane                                    ; :bands, rows of black, grey, white and red
         (0 (cond ((< r 4) 16) ((< r 8) 128) ((< r 12) 235) (t 81)))
         (1 (if (< r 6) 128 90))
         (t (if (< r 6) 128 240))))))

(defun csc-ref (y cb cr)
  "a pixel's (R G B) as [PCSX2] yuv2rgb_reference converts it, spelt with FLOOR"
  (let ((lum (floor (* 149 (max 0 (- y 16))) 64))
        (rcr (floor (* 204 (- cr 128)) 64)) (gcr (floor (* -104 (- cr 128)) 64))
        (gcb (floor (* -50 (- cb 128)) 64)) (bcb (floor (* 258 (- cb 128)) 64)))
    (flet ((pixel (v) (max 0 (min 255 (floor (+ v 1) 2)))))
      (list (pixel (+ lum rcr)) (pixel (+ lum gcr gcb)) (pixel (+ lum bcb))))))

(defun csc-bt601 (y cb cr)
  "a pixel's (R G B) by ITU-R BT.601's equations in real numbers, rounded and kept in 0-255"
  (let ((l (* 1.164d0 (- (max y 16) 16))) (u (- cb 128)) (v (- cr 128)))
    (flet ((pixel (x) (max 0 (min 255 (round x)))))
      (list (pixel (+ l (* 1.596d0 v))) (pixel (- l (* 0.813d0 v) (* 0.391d0 u))) (pixel (+ l (* 2.018d0 u)))))))

(defun ipu-main ()
  (stage-reset)
  (ipu-reset)
  (io-write32 #x1000E000 1)                         ; D_CTRL: DMAE
  (dotimes (i 512) (mem-write 8 (+ #x90000 i) (stream-byte i)))
  (check "after the reset: IPU_CTRL, IPU_BP 0; IPU_TOP has no 32 bits" (list (io-read32 #x10002010) (io-read32 #x10002020) (io-read32 #x10002034))
         '(0 0 #x80000000))
  ;; FDEC with no stream: the unit waits
  (io-write32 #x10002000 #x40000000)
  (check "FDEC with no stream: the unit busy, IPU_CMD's result not there, no interrupt"
         (list (ash (io-read32 #x10002010) -31) (ash (io-read32 #x10002004) -31) (ipu-line)) '(1 1 0))
  ;; the channel in normal mode, 12 quadwords: the FIFO takes 8, the command its 32 bits
  (io-write32 #x1000B410 #x90000) (io-write32 #x1000B420 12) (io-write32 #x1000B400 #x101)
  (check "the channel started: the FIFO took 8 quadwords and gave the buffer one; FDEC's 32 bits, the unit free, line 8"
         (list (io-read32 #x10002000) (io-read32 #x10002004) (io-read32 #x10002010) (ipu-line))
         (list (stream-bits 0) 0 7 1))
  (check "IPU_BP: BP 0, IFC 7, FP 1" (io-read32 #x10002020) (logior 0 (ash 7 8) (ash 1 16)))
  (check "the channel waits with what is left: MADR, QWC 4, STR, no CIS" (list (d4 #x10) (d4 #x20) (ldb (byte 1 8) (d4 0)) (cis4))
         '(#x90080 4 1 0))
  (line-clear)
  (check "FDEC 8: the 32 bits from bit 8" (fdec 8) (list (stream-bits 8) 0))
  (check "it raised line 8 again" (ipu-line) 1)
  (check "IPU_TOP: the same 32 bits, there" (list (io-read32 #x10002030) (io-read32 #x10002034)) (list (stream-bits 8) 0))
  (check "FDEC 32, three times: bits 40, 72, 104 (the last across the quadword)"
         (list (first (fdec 32)) (first (fdec 32)) (first (fdec 32))) (list (stream-bits 40) (stream-bits 72) (stream-bits 104)))
  (check "IPU_BP: BP 104, IFC 6, FP 2" (io-read32 #x10002020) (logior 104 (ash 6 8) (ash 2 16)))
  (check "FDEC 32 past the quadword: bit 136, BP 8 in the next one, FP 1"
         (list (first (fdec 32)) (io-read32 #x10002020)) (list (stream-bits 136) (logior 8 (ash 6 8) (ash 1 16))))
  ;; on through the stream: with one quadword left the FIFO asks, the channel gives its last four and ends
  (let ((pos 136) (ok t))
    (dotimes (k 14)
      (setq pos (+ pos 63))
      (unless (equal (fdec 63) (list (stream-bits pos) 0)) (setq ok nil)))
    (check "14 FDECs of 63 bits: each the stream's 32 bits at its place" (list ok pos) '(t 1018))
    (check "the FIFO asked again: the channel moved its last 4 quadwords and ended (STR clear, CIS)"
           (list (d4 #x10) (d4 #x20) (ldb (byte 1 8) (d4 0)) (cis4)) '(#x900C0 0 0 1))
    (io-write32 #x1000E010 #x10)
    ;; to the stream's end: 12 quadwords are 1536 bits
    (dotimes (k 7) (setq pos (+ pos 63)) (fdec 63))
    (check "at bit 1459: FDEC 63 has 14 bits left, not 32: the unit waits, IPU_TOP too"
           (list pos (progn (io-write32 #x10002000 (logior #x40000000 63)) (ash (io-read32 #x10002010) -31))
                 (ash (io-read32 #x10002004) -31) (io-read32 #x10002034))
           '(1459 1 1 #x80000000))
    (line-clear)
    ;; the EE writes the next quadword to the FIFO itself: the command ends
    (io-write128 #x10007010 #x0807060504030201 #x100F0E0D0C0B0A09)
    (check "a quadword written to the FIFO: the command ends with the stream's last 14 bits and the quadword's first 18"
           (list (io-read32 #x10002000) (ash (io-read32 #x10002010) -31) (ipu-line))
           (list (logior (ash (ldb (byte 14 0) (stream-bits (- 1536 32))) 18) (ash #x010203 -6)) 0 1)))
  ;; BCLR
  (line-clear)
  (io-write32 #x10002000 5)
  (check "BCLR 5: the FIFO and the buffer empty, BP 5, the unit free, line 8"
         (list (io-read32 #x10002020) (ash (io-read32 #x10002010) -31) (ipu-line)) '(5 0 1))
  ;; a source chain: cnt of 2 quadwords, then end with 1; with no FDEC or VDEC, IPU_CMD reads the stream's next bits
  (mem-write 64 #xA0000 (bswap 64 (logior 2 (ash 1 28)))) (mem-write 64 #xA0008 0)
  (dotimes (i 32) (mem-write 8 (+ #xA0010 i) (stream-byte i)))
  (mem-write 64 #xA0030 (bswap 64 (logior 1 (ash 7 28)))) (mem-write 64 #xA0038 0)
  (dotimes (i 16) (mem-write 8 (+ #xA0040 i) (stream-byte (+ 32 i))))
  (io-write32 #x1000B430 #xA0000) (io-write32 #x1000B420 0) (io-write32 #x1000B400 #x105)
  (check "a chain of cnt 2 and end 1: the FIFO has its 3 quadwords, the channel ended, TADR after the end tag"
         (list (logand (io-read32 #x10002010) 15) (ldb (byte 1 8) (d4 0)) (cis4) (d4 #x30) (d4 #x10)) '(3 0 1 #xA0030 #xA0050))
  (check "no FDEC: IPU_CMD reads the stream's 32 bits at BP 5" (io-read32 #x10002000) (stream-bits 5))
  (check "FDEC 0 after it: the same bits, and on" (list (fdec 0) (first (fdec 16))) (list (list (stream-bits 5) 0) (stream-bits 21)))
  ;; IPU_CTRL: the EE's bits, IDP 3 refused for 1, RST
  (io-write32 #x10002010 #xBFA1FFFF)
  (check "IPU_CTRL keeps the bits the EE sets (those of 47F30000h; RST not written here) and not the others"
         (logand (io-read32 #x10002010) #x7FFFFFF0) #x07A10000)
  (io-write32 #x10002010 #x00030000)
  (check "IDP 3 is none: it is 1, and said" (ldb (byte 2 16) (io-read32 #x10002010)) 1)
  (line-clear)
  (io-write32 #x10002010 #x40A10000)
  (check "RST: the FIFO and the buffer empty, the bits the reset keeps, line 8"
         (list (io-read32 #x10002010) (io-read32 #x10002020) (ipu-line)) '(#x00A10000 0 1))
  ;; SETIQ: 64 bytes of the stream as a matrix; the stream short, it goes on when the rest comes
  (io-write32 #x10002000 0)
  (line-clear)
  (flet ((fifo (from)
           (let ((lo 0) (hi 0))
             (dotimes (k 8) (setq lo (logior lo (ash (stream-byte (+ from k)) (* 8 k)))
                                  hi (logior hi (ash (stream-byte (+ from 8 k)) (* 8 k)))))
             (io-write128 #x10007010 lo hi))))
    (fifo 100) (fifo 116)
    (io-write32 #x10002000 #x50000000)
    (check "SETIQ with 32 of its 64 bytes: the unit waits, the 32 taken"
           (list (ash (io-read32 #x10002010) -31) (ipu-line) *ipu-pos* (aref *ipu-iq* 0) (aref *ipu-iq* 31))
           (list 1 0 32 (stream-byte 100) (stream-byte 131)))
    (fifo 132) (fifo 148)
    (check "the rest came: the intra matrix is the stream's 64 bytes in their order, the unit free, line 8"
           (list (ash (io-read32 #x10002010) -31) (ipu-line) (loop for k below 64 always (= (aref *ipu-iq* k) (stream-byte (+ 100 k))))
                 (aref *ipu-niq* 0))
           '(0 1 t 0))
    (dotimes (q 4) (fifo (+ 200 (* 16 q))))
    (io-write32 #x10002000 #x58000004)
    (check "SETIQ with bit 27, 4 bits skipped first: the non-intra matrix, its bytes from the stream's bit 4; the intra one as it was"
           (list (aref *ipu-niq* 0) (aref *ipu-niq* 62)
                 (aref *ipu-iq* 5))
           (list (logand (logior (ash (stream-byte 200) 4) (ash (stream-byte 201) -4)) #xFF)
                 (logand (logior (ash (stream-byte 262) 4) (ash (stream-byte 263) -4)) #xFF)
                 (stream-byte 105)))
    ;; SETVQ: 32 bytes
    (io-write32 #x10002000 0)
    (fifo 300) (fifo 316)
    (io-write32 #x10002000 #x60000000)
    (check "SETVQ: the 16 colours' 32 bytes, the unit free"
           (list (ash (io-read32 #x10002010) -31) (aref *ipu-vq* 0) (aref *ipu-vq* 31)) (list 0 (stream-byte 300) (stream-byte 331))))
  ;; VDEC: a code of each table, ISO/IEC 13818-2 Annex B's; the value in bits 0-15, the bits taken in 16-31
  (flet ((feed (bits)
           "BCLR, then the stream of BITS (a string of 0 and 1, blanks left out) with zeros after it"
           (let* ((b (remove #\Space bits)) (bytes (make-list 32 :initial-element 0)))
             (dotimes (i (length b))
               (when (char= (char b i) #\1) (setf (nth (floor i 8) bytes) (logior (nth (floor i 8) bytes) (ash 1 (- 7 (mod i 8)))))))
             (io-write32 #x10002000 0)
             (dotimes (q 2)
               (let ((lo 0) (hi 0))
                 (dotimes (k 8) (setq lo (logior lo (ash (nth (+ (* 16 q) k) bytes) (* 8 k)))
                                      hi (logior hi (ash (nth (+ (* 16 q) 8 k) bytes) (* 8 k)))))
                 (io-write128 #x10007010 lo hi)))))
         (vdec (table) (io-write32 #x10002000 (logior #x30000000 (ash table 26))) (io-read32 #x10002000))
         (ecd () (ldb (byte 1 14) (io-read32 #x10002010))))
    (io-write32 #x10002010 0)
    (feed "1 011 00000011000 00000001000 00000001111 0000000")
    (check "the macroblock address increment: 1, 2, 33, the escape (35); MPEG-1's stuffing is no MPEG-2 code: 0 and ECD"
           (list (vdec 0) (vdec 0) (vdec 0) (vdec 0) (ecd) (vdec 0) (ecd)) '(#x10001 #x30002 #xB0021 #xB0023 0 0 1))
    (io-write32 #x10002010 #x00800000)
    (check "with IPU_CTRL's MP1 the stuffing is a code (34), ECD clear" (list (vdec 0) (ecd)) '(#xB0022 0))
    (io-write32 #x10002010 #x01000000)
    (feed "1 01 00")
    (check "an I picture's macroblock types: intra, intra with quant, none" (list (vdec 1) (vdec 1) (vdec 1) (ecd)) '(1 17 0 1))
    (io-write32 #x10002010 #x02000000)
    (feed "1 001 01 000001 00011")
    (check "a P picture's: motion and pattern, motion (each with frame motion), pattern, intra with quant, intra"
           (list (vdec 1) (vdec 1) (vdec 1) (vdec 1) (vdec 1)) '(138 136 2 17 1))
    (io-write32 #x10002010 #x03000000)
    (feed "10 00011 000011")
    (check "a B picture's, with the code's length: both motions, intra, forward with pattern and quant"
           (list (vdec 1) (vdec 1) (vdec 1)) '(#x2008C #x50081 #x6009A))
    (feed "1 010 011 00000011001 0000001")
    (check "motion codes: 0, +1, -1, -16; then a code of no size: 0 and ECD"
           (list (vdec 2) (vdec 2) (vdec 2) (vdec 2) (vdec 2) (ecd)) '(#x10000 #x20001 #xFFFFFFFF #xFFFFFFF0 0 1))
    (feed "0 10 11 1010 1010 1010 1010 1010 1010 1010 1010 1010")
    (check "dual prime vectors: 0, 1, -1; IPU_TOP has the 32 bits after the last"
           (list (vdec 3) (vdec 3) (vdec 3) (io-read32 #x10002030)) '(#x10000 #x20001 #xFFFFFFFF #xAAAAAAAA))
    ;; a code whose 32 bits are not there yet: the unit waits
    (io-write32 #x10002000 0)
    (io-write32 #x10002000 #x30000000)
    (check "VDEC with no stream: the unit waits" (list (ash (io-read32 #x10002010) -31) (ash (io-read32 #x10002004) -31)) '(1 1))
    (io-write128 #x10007010 #xFF #x0)
    (check "the stream came: the code read, the unit free" (list (io-read32 #x10002000) (ash (io-read32 #x10002010) -31)) '(#x10001 0)))
  ;; BDEC: a macroblock from the stream, out by DMA channel 3 as 384 16-bit samples (Y 16 x 16, Cb, Cr)
  (labels ((feed (bits)
             "BCLR, then the stream of BITS (0 and 1, blanks left out) and ones after it, 4 quadwords"
             (let* ((b (remove #\Space bits)) (bytes (make-list 64 :initial-element #xFF)))
               (dotimes (i (length b))
                 (when (char= (char b i) #\0)
                   (setf (nth (floor i 8) bytes) (logand (nth (floor i 8) bytes) (lognot (ash 1 (- 7 (mod i 8))))))))
               (io-write32 #x10002000 0)
               (dotimes (q 4)
                 (let ((lo 0) (hi 0))
                   (dotimes (k 8) (setq lo (logior lo (ash (nth (+ (* 16 q) k) bytes) (* 8 k)))
                                        hi (logior hi (ash (nth (+ (* 16 q) 8 k) bytes) (* 8 k)))))
                   (io-write128 #x10007010 lo hi)))))
           (out-start ()
             "channel 3 to #xB0000, 48 quadwords"
             (dotimes (i 768) (mem-write 8 (+ #xB0000 i) #xEE))
             (io-write32 #x1000E010 8)
             (io-write32 #x1000B010 #xB0000) (io-write32 #x1000B020 48) (io-write32 #x1000B000 #x100))
           (sample (i) (ram-read16 (+ #xB0000 (* 2 i))))
           (y (row col) (sample (+ (* 16 row) col)))
           (d3 (off) (io-read32 (+ #x1000B000 off)))
           (busy () (ash (io-read32 #x10002010) -31)))
    (io-write32 #x10002010 0)
    ;; an intra macroblock of DC differences alone: Y 128, 131, 128, 129, Cb 128, Cr 127
    (feed "100 10  01 11 10  01 00 10  00 1 10  00 10  01 0 10")
    (line-clear)
    (io-write32 #x10002000 #x2C080000)
    (check "BDEC with channel 3 not started: the unit waits, nothing decoded" (list (busy) (ipu-line) *ipu-step*) '(1 0 1))
    (out-start)
    (check "channel 3 started: the macroblock decoded and out, the unit free, line 8; the channel ended (STR clear, CIS)"
           (list (busy) (ipu-line) (ldb (byte 1 8) (d3 0)) (d3 #x20) (d3 #x10) (ldb (byte 1 3) (io-read32 #x1000E010)))
           '(0 1 0 0 #xB0300 1))
    (check "its six blocks, each its DC: Y 128, 131 (+3), 128 (-3), 129 (+1), Cb 128, Cr 127 (-1)"
           (list (y 0 0) (y 7 7) (y 0 8) (y 7 15) (y 8 0) (y 15 7) (y 8 8) (y 15 15) (sample 256) (sample 319) (sample 320) (sample 383))
           '(128 128 131 131 128 128 129 129 128 128 127 127))
    (check "IPU_CTRL: the pattern 3Fh, nothing waiting to leave, no error, no start code"
           (list (ldb (byte 6 8) (io-read32 #x10002010)) (ldb (byte 4 4) (io-read32 #x10002010)) (ldb (byte 2 14) (io-read32 #x10002010)))
           '(#x3F 0 0))
    (check "the bits after the macroblock are IPU_TOP's" (io-read32 #x10002030) #xFFFFFFFF)
    ;; a coefficient: SETIQ's matrix of 16s, quantiser step 8 (scale 16): run 0, level 1 after the DC is 16 at the
    ;; block's second place; the samples are the inverse DCT's, within 1 of the real one
    (io-write32 #x10002000 0)
    (dotimes (q 4) (io-write128 #x10007010 #x1010101010101010 #x1010101010101010))
    (io-write32 #x10002000 #x50000000)
    (dotimes (q 4) (io-write128 #x10007010 #x1010101010101010 #x1010101010101010))
    (io-write32 #x10002000 #x58000000)                 ; and the non-intra one
    (feed "100 110 10  100 10  100 10  100 10  00 10  00 10")
    (out-start)
    (io-write32 #x10002000 #x2C080000)
    (check "a DC of 1024 and a coefficient of 16: each sample within 1 of 128 + 16 / (4 sqrt 2) cos((2x + 1) pi / 16)"
           (loop for row below 8 always
             (loop for col below 8 always
               (<= (abs (- (y row col) (+ 128 (* (/ 16 (* 4 (sqrt 2d0))) (cos (/ (* (+ (* 2 col) 1) 3.141592653589793d0) 16)))))) 1)))
           t)
    (check "the row's ends (130.77 and 125.23 to the nearest), and a block with its DC alone"
           (list (y 0 0) (y 0 7) (y 3 0) (y 0 8)) '(131 125 131 128))
    ;; a coded macroblock: the pattern 32 (the first block alone), its first coefficient 1 with a sign: (2 + 1) x 16
    ;; x 16 >> 5 = 24, as signed samples; then, at a byte of zeros, a start code
    (feed "1010 1 0 10  00000000  00000000 00000000 00000001 10110101")
    (out-start)
    (io-write32 #x10002000 #x20080000)
    (check "a coded block of DC 24: its samples 3, the other blocks 0; IPU_CTRL's pattern 32"
           (list (y 0 0) (y 7 7) (y 0 8) (y 8 0) (sample 256) (sample 320) (ldb (byte 6 8) (io-read32 #x10002010)))
           '(3 3 0 0 0 0 32))
    (check "a start code after it: SCD, and IPU_TOP at it" (list (ldb (byte 2 14) (io-read32 #x10002010)) (io-read32 #x10002030))
           '(2 #x000001B5))
    (feed "1010 1 1 10  00000000  00000000 00000000 00000010 10110101")
    (out-start)
    (io-write32 #x10002000 #x20080000)
    (check "the coefficient negative: -3 as 16 bits; bits that are no start code after zeros: ECD"
           (list (y 0 0) (y 7 7) (ldb (byte 2 14) (io-read32 #x10002010))) '(#xFFFD #xFFFD 1))
    ;; field DCT (option's bit 25): the luminance blocks take every other row
    (feed "100 10  100 10  01 11 10  01 00 10  00 10  00 10")
    (out-start)
    (io-write32 #x10002000 #x2E080000)
    (check "field DCT: the third block (131) in the odd rows' left half, the first (128) in the even rows'"
           (list (y 0 0) (y 1 0) (y 2 0) (y 15 7) (y 14 7) (y 1 8) (y 15 15)) '(128 131 128 131 128 128 128))
    ;; the macroblock larger than what the channel takes: the rest waits, IPU_CTRL's OFC says it, and leaves later
    (feed "100 10  100 10  100 10  100 10  00 10  00 10")
    (dotimes (i 768) (mem-write 8 (+ #xB0000 i) #xEE))
    (io-write32 #x1000B010 #xB0000) (io-write32 #x1000B020 40) (io-write32 #x1000B000 #x100)
    (io-write32 #x10002000 #x2C080000)
    (check "a channel of 40 quadwords for the 48: it ended, 8 wait (OFC 8), the unit still busy"
           (list (ldb (byte 1 8) (d3 0)) (ldb (byte 4 4) (io-read32 #x10002010)) (busy) (sample 319) (sample 320)) '(0 8 1 128 #xEEEE))
    (io-write32 #x1000B010 #xB0280) (io-write32 #x1000B020 8) (io-write32 #x1000B000 #x100)
    (check "the channel started again: the last 8 leave, the unit free" (list (busy) (sample 320) (sample 383) (ldb (byte 4 4) (io-read32 #x10002010)))
           '(0 128 128 0)))
  ;; CSC: macroblocks of 8-bit Y, Cb and Cr (384 bytes each) from the stream by channel 4, out by channel 3 as RGB
  (labels ((mb-put (n kind)
             "macroblock N of the input at #xC0000, of KIND (CSC-SAMPLE's)"
             (let ((base (+ #xC0000 (* 384 n))))
               (dotimes (r 16) (dotimes (c 16) (mem-write 8 (+ base (* 16 r) c) (csc-sample kind 0 r c))))
               (dotimes (r 8)
                 (dotimes (c 8)
                   (mem-write 8 (+ base 256 (* 8 r) c) (csc-sample kind 1 r c))
                   (mem-write 8 (+ base 320 (* 8 r) c) (csc-sample kind 2 r c))))))
           (in-start (from n)
             "channel 4 in normal mode with N macroblocks from macroblock FROM"
             (io-write32 #x1000E010 #x10)
             (io-write32 #x1000B410 (+ #xC0000 (* 384 from))) (io-write32 #x1000B420 (* 24 n)) (io-write32 #x1000B400 #x101))
           (out-start (at qwc)
             "channel 3 to #xD0000 + AT, QWC quadwords"
             (io-write32 #x1000E010 8)
             (io-write32 #x1000B010 (+ #xD0000 at)) (io-write32 #x1000B020 qwc) (io-write32 #x1000B000 #x100))
           (fresh (n qwc)
             "BCLR, the output's memory EEh, channel 4 with N macroblocks from the first, channel 3 with QWC quadwords"
             (io-write32 #x10002000 0)
             (dotimes (i 3072) (mem-write 8 (+ #xD0000 i) #xEE))
             (in-start 0 n) (out-start 0 qwc)
             (line-clear))
           (px (n r c)
             "pixel R C of 32-bit output macroblock N: (R G B A)"
             (let ((a (+ #xD0000 (* 1024 n) (* 4 (+ (* 16 r) c)))))
               (list (ram-read8 a) (ram-read8 (+ a 1)) (ram-read8 (+ a 2)) (ram-read8 (+ a 3)))))
           (ramp (r c)
             "pixel R C of the ramp as [PCSX2] converts it, alpha 80h"
             (append (csc-ref (csc-sample :ramp 0 r c) (csc-sample :ramp 1 (ash r -1) (ash c -1))
                              (csc-sample :ramp 2 (ash r -1) (ash c -1)))
                     '(#x80)))
           (px16 (r c) "pixel R C of 16-bit output macroblock 0" (ram-read16 (+ #xD0000 (* 2 (+ (* 16 r) c)))))
           (d3 (off) (io-read32 (+ #x1000B000 off)))
           (busy () (ash (io-read32 #x10002010) -31))
           (ofc () (ldb (byte 4 4) (io-read32 #x10002010))))
    (mb-put 0 :ramp) (mb-put 1 :red) (mb-put 2 :black-white)
    (io-write32 #x10002000 #x90000000)                  ; SETTH 0, 0: no thresholds
    (fresh 3 192)
    (io-write32 #x10002000 #x70000003)
    (check "CSC of 3 macroblocks to 32-bit pixels: the unit free, line 8; channel 3 moved 192 quadwords and ended (CIS), channel 4 its 72"
           (list (busy) (ipu-line) (ldb (byte 1 8) (d3 0)) (d3 #x10) (ldb (byte 1 3) (io-read32 #x1000E010)) (d4 #x10) (d4 #x20))
           '(0 1 0 #xD0C00 1 #xC0480 0))
    (check "every pixel of the ramp is [PCSX2]'s integer conversion (spelt with FLOOR here), with the Cb and Cr of its 2 x 2, alpha 80h"
           (loop for r below 16 always (loop for c below 16 always (equal (px 0 r c) (ramp r c))))
           t)
    (check "and within 2 of ITU-R BT.601's in real numbers, a Y below 16 taken as 16"
           (loop for r below 16 always
             (loop for c below 16 always
               (every (lambda (got want) (<= (abs (- got want)) 2))
                      (px 0 r c)
                      (csc-bt601 (csc-sample :ramp 0 r c) (csc-sample :ramp 1 (ash r -1) (ash c -1))
                                 (csc-sample :ramp 2 (ash r -1) (ash c -1))))))
           t)
    (check "worked by hand: the ramp's first pixel (Y 0, Cb 0, Cr 255), red, black, white"
           (list (px 0 0 0) (px 1 5 9) (px 2 7 15) (px 2 8 0))
           '((202 0 0 #x80) (254 0 0 #x80) (0 0 0 #x80) (255 255 255 #x80)))
    ;; SETTH 16, 90h: black under TH0 is 0, alpha and all; grey 130 under TH1 has alpha 40h; white and red keep 80h
    (mb-put 0 :bands)
    (io-write32 #x10002000 #x90900010)
    (fresh 1 64)
    (io-write32 #x10002000 #x70000001)
    (check "SETTH 16, 90h: black 0, alpha and all; grey 130 alpha 40h; white and red alpha 80h"
           (list (px 0 0 0) (px 0 4 0) (px 0 8 0) (px 0 12 0)) '((0 0 0 0) (130 130 130 #x40) (255 255 255 #x80) (254 0 0 #x80)))
    ;; 16-bit pixels (option's bit 27): R, G, B to 5 bits each, bit 15 for alpha 40h
    (fresh 1 64)
    (io-write32 #x10002000 #x78000001)
    (check "16-bit pixels: 32 quadwords, the channel left with 32; black 0, grey 16 16 16 with bit 15, white 31 31 31, red 31"
           (list (busy) (d3 #x10) (d3 #x20) (px16 0 0) (px16 4 0) (px16 8 0) (px16 12 0) (px16 15 15))
           '(0 #xD0200 32 0 #xC210 #x7FFF #x001F #x001F))
    ;; dithered (bit 26): by row and column modulo 4, -4 0 -3 1 / 2 -2 3 -1 / -3 1 -4 0 / 3 -1 2 -2, kept in 0-255
    (fresh 1 64)
    (io-write32 #x10002000 #x7C000001)
    (check "dithered: grey 130 with -4 (twice) 15s, with +1 and +2 16s; white 255 + 1 kept 255; black 0 - 4 kept 0; red 254 + 2 kept 255"
           (list (px16 4 0) (px16 6 2) (px16 4 3) (px16 5 0) (px16 8 3) (px16 0 0) (px16 13 0))
           '(#xBDEF #xBDEF #xC210 #xC210 #x7FFF 0 #x001F))
    (io-write32 #x10002000 #x90000000)
    ;; short of what it needs: the output waits for channel 3, the next macroblock for the stream
    (mb-put 0 :ramp)
    (fresh 1 40)
    (io-write32 #x10002000 #x70000002)
    (check "CSC of 2 with channel 3 at 40 quadwords: it ended, 24 wait (OFC 8), the unit busy, no line 8; rows 0-9 out"
           (list (ldb (byte 1 8) (d3 0)) (ofc) (busy) (ipu-line) (equal (px 0 9 15) (ramp 9 15)) (px 0 10 0))
           '(0 8 1 0 t (#xEE #xEE #xEE #xEE)))
    (out-start #x280 88)
    (check "channel 3 again with 88: the first macroblock's last 24 leave; the second waits for the stream (channel 4 ended)"
           (list (ofc) (busy) (d3 #x20) (ldb (byte 1 8) (d4 0)) (equal (px 0 15 15) (ramp 15 15)))
           '(0 1 64 0 t))
    (in-start 1 1)
    (check "channel 4 with the next macroblock: converted and out, the unit free, line 8, channel 3 ended"
           (list (busy) (ipu-line) (ldb (byte 1 8) (d3 0)) (d3 #x20) (px 1 5 9)) '(0 1 0 0 (254 0 0 #x80)))
    (line-clear)
    (io-write32 #x10002000 #x7000F800)
    (check "CSC of 0 macroblocks (bits 11-15 set are not the count's): it ends at once, line 8" (list (busy) (ipu-line)) '(0 1)))
  ;; PACK: macroblocks of 32-bit pixels (1024 bytes each) to 16-bit ones, or to 4-bit indexes of SETVQ's 16 colours.
  ;; At #xC0000 the colours' 32 bytes, then the macroblock: pixel P has colour P mod 16, each 5-bit value times 8,
  ;; colour 9 is colour 3 again, pixel 1 has alpha 40h, pixel 255 lies between colours
  (labels ((vq (k) (let ((k (if (= k 9) 3 k))) (logior (* 2 k) (ash (- 31 (* 2 k)) 5) (ash k 10))))
           (rgb (p) "pixel P's R, G and B in 5 bits each"
             (if (= p 255) '(12 19 7) (let ((v (vq (mod p 16)))) (list (ldb (byte 5 0) v) (ldb (byte 5 5) v) (ldb (byte 5 10) v)))))
           (feed (n)
             "BCLR, then channel 4 with the colours and N quadwords of the macroblock"
             (io-write32 #x10002000 0)
             (io-write32 #x1000E010 #x10)
             (io-write32 #x1000B410 #xC0000) (io-write32 #x1000B420 (+ 2 n)) (io-write32 #x1000B400 #x101)
             (io-write32 #x10002000 #x60000000))
           (out (qwc)
             (dotimes (i 1024) (mem-write 8 (+ #xD0000 i) #xEE))
             (io-write32 #x1000E010 8)
             (io-write32 #x1000B010 #xD0000) (io-write32 #x1000B020 qwc) (io-write32 #x1000B000 #x100)
             (line-clear))
           (idx (p) "the colour pixel P is nearest to, worked by hand: the first of equal ones, colour 6 for pixel 255"
             (cond ((= p 255) 6) ((= (mod p 16) 9) 3) (t (mod p 16))))
           (busy () (ash (io-read32 #x10002010) -31))
           (d3 (off) (io-read32 (+ #x1000B000 off))))
    (dotimes (k 16) (mem-write 8 (+ #xC0000 (* 2 k)) (ldb (byte 8 0) (vq k))) (mem-write 8 (+ #xC0001 (* 2 k)) (ldb (byte 8 8) (vq k))))
    (dotimes (p 256)
      (let ((c (rgb p)) (a (+ #xC0020 (* 4 p))))
        (mem-write 8 a (* 8 (first c))) (mem-write 8 (+ a 1) (* 8 (second c))) (mem-write 8 (+ a 2) (* 8 (third c)))
        (mem-write 8 (+ a 3) (if (= p 1) #x40 #x80))))
    (feed 64) (out 64)
    (io-write32 #x10002000 #x80000001)
    (check "PACK to 4-bit indexes: 8 quadwords, the unit free, line 8; channel 4 moved the colours and the 64 of the macroblock"
           (list (busy) (ipu-line) (d3 #x10) (d3 #x20) (d4 #x20) (ram-read8 #xD0080)) '(0 1 #xD0080 56 0 #xEE))
    (check "each byte two pixels' colours, the left one's in the low bits: the colour itself, 3 for 9 (the first of equals), 6 for pixel 255"
           (loop for k below 128 always (= (ram-read8 (+ #xD0000 k)) (logior (idx (* 2 k)) (ash (idx (+ (* 2 k) 1)) 4))))
           t)
    (check "worked by hand: bytes 0, 4 (pixels 8 and 9: 8, 3) and 127 (pixels 254 and 255: 14, 6)"
           (list (ram-read8 #xD0000) (ram-read8 #xD0004) (ram-read8 #xD007F)) '(#x10 #x38 #x6E))
    (feed 64) (out 64)
    (io-write32 #x10002000 #x88000001)
    (check "PACK to 16-bit pixels (bit 27): 32 quadwords; each pixel's R, G, B, bit 15 for alpha 40h (pixel 1)"
           (list (busy) (d3 #x10)
                 (loop for p below 256 always
                   (= (ram-read16 (+ #xD0000 (* 2 p)))
                      (logior (first (rgb p)) (ash (second (rgb p)) 5) (ash (third (rgb p)) 10) (if (= p 1) #x8000 0)))))
           '(0 #xD0200 t))
    (feed 64) (out 64)
    (io-write32 #x10002000 #x8C000001)
    (check "dithered (bit 26): pixel 0's G 248 - 4 is 30, not 31; pixel 3's (colour 3: R 48, G 200, B 24) each + 1, the same 5 bits"
           (list (ram-read16 #xD0000) (ram-read16 #xD0006)) (list (ash 30 5) (vq 3)))
    (feed 40) (out 64)
    (io-write32 #x10002000 #x80000001)
    (check "PACK with 40 of the macroblock's 64 quadwords: the unit waits, nothing out" (list (busy) (ram-read8 #xD0000)) '(1 #xEE)))
  ;; a chain that ended under a command that waits: the EE holds the DMAC (D_ENABLEW bit 16), puts a tag with more
  ;; data where the chain stopped, starts the channel again (CHCR's tag field a cnt's) and channel 3 too, and lets the
  ;; DMAC go: channel 3 starts first and the IPU looks for data before the DMAC has started channel 4
  (flet ((tag (at id qwc) (mem-write 64 at (bswap 64 (logior qwc (ash id 28)))) (mem-write 64 (+ at 8) 0)))
    (tag #xE0000 1 1) (dotimes (i 16) (mem-write 8 (+ #xE0010 i) (stream-byte i)))
    (tag #xE0020 7 0)
    (io-write32 #x10002000 0)
    (io-write32 #x1000E010 #x18)
    (io-write32 #x1000B430 #xE0000) (io-write32 #x1000B420 0) (io-write32 #x1000B400 #x105)
    (check "a chain of cnt 1 and end 0: one quadword, the channel ended; FDEC 63 has its bits, the next FDEC 63 waits"
           (list (ldb (byte 1 8) (d4 0)) (d4 #x30) (fdec 63) (second (fdec 63))) (list 0 #xE0020 (list (stream-bits 63) 0) 1))
    (io-write32 #x1000E010 #x10)
    (io-write32 #x1000F590 #x10000)                    ; the DMAC held
    (tag #xE0020 1 1) (dotimes (i 16) (mem-write 8 (+ #xE0030 i) (stream-byte (+ 16 i))))
    (tag #xE0040 7 0)
    (io-write32 #x1000B400 #x10000105)
    (io-write32 #x1000B010 #xB0000) (io-write32 #x1000B020 8) (io-write32 #x1000B000 #x100)
    (check "while the DMAC is held the channel moves nothing: the FDEC waits, TADR where the chain stopped"
           (list (ash (io-read32 #x10002010) -31) (d4 #x30) (ldb (byte 1 8) (d4 0))) '(1 #xE0020 1))
    (io-write32 #x1000F590 0)
    (check "the DMAC goes again: the channel takes up the chain at the new tag, the FDEC has the bits across both quadwords"
           (list (io-read32 #x10002000) (ash (io-read32 #x10002010) -31)) (list (stream-bits 126) 0))
    (check "then it reached the end tag and ended (STR clear, CIS), MADR and TADR after its tags"
           (list (ldb (byte 1 8) (d4 0)) (cis4) (d4 #x30) (d4 #x10)) '(0 1 #xE0040 #xE0050))
    (io-write32 #x1000B000 0))
  ;; IDEC: a slice of intra macroblocks (ISO/IEC 13818-2 Annex B's codes, by hand), each to RGB by CSC's conversion,
  ;; out by channel 3; at the slice's end the start code
  (labels ((feed (bits)
             "BCLR, then the stream of BITS (0 and 1, blanks and line ends left out) and ones after it, 4 quadwords"
             (let* ((b (remove-if (lambda (c) (or (char= c #\Space) (char= c #\Newline))) bits))
                    (bytes (make-list 64 :initial-element #xFF)))
               (dotimes (i (length b))
                 (when (char= (char b i) #\0)
                   (setf (nth (floor i 8) bytes) (logand (nth (floor i 8) bytes) (lognot (ash 1 (- 7 (mod i 8))))))))
               (io-write32 #x10002000 0)
               (dotimes (q 4)
                 (let ((lo 0) (hi 0))
                   (dotimes (k 8) (setq lo (logior lo (ash (nth (+ (* 16 q) k) bytes) (* 8 k)))
                                        hi (logior hi (ash (nth (+ (* 16 q) 8 k) bytes) (* 8 k)))))
                   (io-write128 #x10007010 lo hi)))
               (line-clear)))
           (out (qwc)
             "channel 3 to #xD0000, QWC quadwords"
             (io-write32 #x1000E010 8)
             (io-write32 #x1000B010 #xD0000) (io-write32 #x1000B020 qwc) (io-write32 #x1000B000 #x100))
           (px (n r c)
             (let ((a (+ #xD0000 (* 1024 n) (* 4 (+ (* 16 r) c)))))
               (list (ram-read8 a) (ram-read8 (+ a 1)) (ram-read8 (+ a 2)) (ram-read8 (+ a 3)))))
           (ctrl () (io-read32 #x10002010))
           (d3 (off) (io-read32 (+ #x1000B000 off))))
    ;; two macroblocks: type 1 (intra), Y's DC differences 0 (100), each block's end (10), Cb and Cr 0 (00); an
    ;; increment of 1; then Y +3 (01 11) and 0s: Y 128 and 131, Cb and Cr 128; zeros to the byte, start code 000001B3h
    (feed "1 100 10 100 10 100 10 100 10 00 10 00 10  1  1 01 11 10 100 10 100 10 100 10 00 10 00 10  0000
           00000000 00000000 00000001 10110011")
    (io-write32 #x10002000 #x10000000)
    (check "IDEC with channel 3 not started: the unit waits, nothing decoded" (list (ash (ctrl) -31) (ipu-line) *ipu-step*) '(1 0 0))
    (out 128)
    (check "channel 3 started: both macroblocks out, the unit free, line 8, the channel ended; SCD, the pattern 3Fh"
           (list (ash (ctrl) -31) (ipu-line) (ldb (byte 1 8) (d3 0)) (d3 #x10) (ldb (byte 2 14) (ctrl)) (ldb (byte 6 8) (ctrl)))
           '(0 1 0 #xD0800 2 #x3F))
    (check "grey 130 (Y 128), then 134 (Y 131: the DC carried over the increment of 1); IPU_TOP at the start code"
           (list (px 0 0 0) (px 0 15 15) (px 1 0 0) (px 1 15 15) (io-read32 #x10002030))
           '((130 130 130 #x80) (130 130 130 #x80) (134 134 134 #x80) (134 134 134 #x80) #x000001B3))
    ;; type 01 with its own step: 01000 (8, a scale of 16) though the command's is 1; option's bit 24 reads the DCT
    ;; type, 1: field DCT. The first block has a coefficient (run 0, level 1: 110) on its DC; the third Y +3, the
    ;; fourth -3. Then zeros to the byte and the start code 000001B5h
    (feed "01 1 01000  100 110 10  100 10  01 11 10  01 00 10  00 10  00 10  0000000
           00000000 00000000 00000001 10110101")
    (out 64)
    (io-write32 #x10002000 #x11010000)
    (check "the macroblock's own step and field DCT: the first block's row of 131 to 125 in row 0, the third (131) in the odd rows"
           (list (ash (ctrl) -31) (px 0 0 0) (px 0 0 7) (px 0 1 0) (px 0 1 8) (px 0 0 8) (io-read32 #x10002030))
           (list 0 '(134 134 134 #x80) '(127 127 127 #x80) '(134 134 134 #x80) '(130 130 130 #x80) '(130 130 130 #x80)
                 #x000001B5))
    ;; SGN (bit 25) and 16-bit pixels (bit 27) on the first stream
    (feed "1 100 10 100 10 100 10 100 10 00 10 00 10  1  1 01 11 10 100 10 100 10 100 10 00 10 00 10  0000
           00000000 00000000 00000001 10110011")
    (out 128)
    (io-write32 #x10002000 #x12000000)
    (check "SGN: each of R, G and B less 128, alpha as it was: 2 and 6" (list (px 0 0 0) (px 1 15 15)) '((2 2 2 #x80) (6 6 6 #x80)))
    (feed "1 100 10 100 10 100 10 100 10 00 10 00 10  1  1 01 11 10 100 10 100 10 100 10 00 10 00 10  0000
           00000000 00000000 00000001 10110011")
    (out 128)
    (io-write32 #x10002000 #x18000000)
    (check "16-bit pixels: 32 quadwords a macroblock, grey 16 16 16 (130 and 134 alike)"
           (list (ash (ctrl) -31) (d3 #x10) (ram-read16 #xD0000) (ram-read16 #xD03FE)) '(0 #xD0400 #x4210 #x4210))
    (feed "00 1")
    (out 64)
    (io-write32 #x10002000 #x10000000)
    (check "no macroblock type (00): ECD, the unit free, nothing out" (list (ash (ctrl) -31) (ldb (byte 1 14) (ctrl)) (d3 #x20)) '(0 1 64)))
  ;; a code that is no command: said once, the unit stays busy
  (io-write32 #x10002000 #xA0000000)
  (io-write32 #x10002000 #xA0000001)
  (check "code 10, no command: the unit busy" (ash (io-read32 #x10002010) -31) 1)
  nil)

(ipu-main)
