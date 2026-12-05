;;;; ipu.lisp - the EE's IPU, the image processing unit at 10002000h: its registers, input FIFO and bit stream.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PS2TEK] "Image Processing Unit (IPU)" and [PCSX2] pcsx2/IPU (IPU.cpp,
;;;; IPU.h, IPU_Fifo.cpp, IPUdma.cpp). The IPU decodes MPEG-1 and MPEG-2
;;;; video for the EE, which parses the stream's headers itself and drives
;;;; the unit by commands:
;;;;   10002000h IPU_CMD   write: the command (code bits 28-31, option 0-27);
;;;;                       read: FDEC's or VDEC's result, bit 63 while it is
;;;;                       not there yet. With no such command it reads the
;;;;                       stream's next 32 bits ([PS2TEK]: games read it
;;;;                       before their first FDEC)
;;;;   10002010h IPU_CTRL  IFC 0-3 (quadwords in the input FIFO), OFC 4-7,
;;;;                       CBP 8-13, ECD 14, SCD 15, then what the EE sets:
;;;;                       IDP 16-17, AS 20, IVF 21, QST 22, MP1 23, the
;;;;                       picture type 24-26; RST 30 resets the unit, BUSY 31
;;;;   10002020h IPU_BP    BP 0-6 (the bit position in the quadword being
;;;;                       read), IFC 8-11, FP 16-17 (quadwords in the
;;;;                       unit's own buffer of two)
;;;;   10002030h IPU_TOP   the stream's next 32 bits, bit 63 while fewer
;;;;                       are there ([PS2TEK]; [PCSX2] keeps FDEC's last
;;;;                       result there instead)
;;;;   10007010h           the input FIFO, a quadword a write (the EE's own)
;;;; The stream comes by DMA channel 4 (toIPU) into the input FIFO of 8
;;;; quadwords, and from there into a buffer of two quadwords the bits are
;;;; read from, most significant bit of each byte first. The FIFO asks the
;;;; channel for data when a read finds it with one quadword or none, and
;;;; after a clear, and takes quadwords until it is full ([PCSX2]
;;;; IPU_Fifo_Input, DataRequested): so the channel moves a quadword at a
;;;; time and stops with the FIFO full, its MADR, QWC and TADR at what it
;;;; has moved, which the EE's library reads with IPU_BP to know where the
;;;; unit is in the stream. The channel moves quadwords only once the DMAC
;;;; has started it and while the DMAC runs: a write of its CHCR holds it
;;;; until the DMAC starts it (at once, or when D_ENABLEW lets the channels
;;;; go again), and its end is worked out then from its registers as they
;;;; are, so a game that suspends the DMAC, stops the channel, adds to its
;;;; chain and starts it again has it take up the chain there.
;;;;
;;;; The commands:
;;;;   0 BCLR   clears the input FIFO and the buffer, BP = option's bits 0-6
;;;;   1 IDEC   skips option's bits 0-5 of bits, then decodes a slice of an
;;;;            I picture: for each macroblock its type (with a quantiser
;;;;            step of its own or not), with option's bit 24 its DCT type,
;;;;            its six intra blocks as BDEC's, then CSC's conversion of
;;;;            them to RGB (bits 26 and 27 as CSC's, bit 25 each of R, G
;;;;            and B less 128), out by channel 3; then the next one's
;;;;            address increment, and at no code the slice's end, a start
;;;;            code looked for as after BDEC. Bits 16-20 are the first
;;;;            quantiser step
;;;;   2 BDEC   skips option's bits 0-5 of bits, then decodes one macroblock:
;;;;            an intra one (option's bit 27; its six blocks, each a DC
;;;;            difference and its coefficients) or a coded one (a coded
;;;;            block pattern, then the blocks it names). Bits 16-20 are
;;;;            the quantiser step, 26 resets the DC predictors, 25 is
;;;;            field DCT. The coefficients are dequantised with SETIQ's
;;;;            matrices, the blocks go through the inverse DCT, and the
;;;;            macroblock leaves as 384 16-bit samples (Y 16 x 16, Cb, Cr:
;;;;            48 quadwords) by DMA channel 3: an intra one's as 0-255, a
;;;;            coded one's signed. It waits for that channel to be started
;;;;            with room. After the macroblock, at a byte of zeros, it
;;;;            looks for a start code: IPU_CTRL's SCD at 000001h, ECD at
;;;;            another value
;;;;   3 VDEC   skips option's bits 0-5 of bits, then decodes one variable
;;;;            length code of the table option's bits 26-27 name: 0 the
;;;;            macroblock address increment, 1 the macroblock type (of
;;;;            IPU_CTRL's picture type), 2 a motion code, 3 a dual prime
;;;;            vector. IPU_CMD reads its value in bits 0-15 and the bits
;;;;            taken in 16-31, as [PCSX2] ipuVDEC gives them; a code of no
;;;;            table reads 0 and sets IPU_CTRL's ECD
;;;;   4 FDEC   skips option's bits 0-5 of bits, then IPU_CMD reads the next
;;;;            32 bits
;;;;   5 SETIQ  skips option's bits 0-5 of bits, then takes 64 bytes of the
;;;;            stream as a quantisation matrix: the intra one, or with
;;;;            option's bit 27 the non-intra one, in the stream's order
;;;;   6 SETVQ  takes 32 bytes of the stream as the 16 colours (16 bits
;;;;            each) PACK's 4-bit output indexes
;;;;   7 CSC    converts option's bits 0-10 of macroblocks, each 384 bytes
;;;;            of the stream (Y 16 x 16, Cb 8 x 8, Cr 8 x 8), to 256 RGB
;;;;            pixels: R, G, B and an alpha of 80h, or with SETTH's
;;;;            thresholds 0 below TH0 and 40h below TH1. They leave by DMA
;;;;            channel 3 as 32-bit pixels (64 quadwords), or with option's
;;;;            bit 27 as 16-bit ones (R 0-4, G 5-9, B 10-14, bit 15 for
;;;;            alpha 40h; 32 quadwords), dithered with bit 26
;;;;   8 PACK   converts option's bits 0-10 of macroblocks, each 1024 bytes
;;;;            of the stream (256 pixels of R, G, B, A), to 16-bit pixels
;;;;            as CSC's (bit 27; dithered with bit 26), or without bit 27
;;;;            on to 4 bits a pixel: the index of SETVQ's colour nearest
;;;;            to it, two a byte, the left pixel's in the low bits (8
;;;;            quadwords)
;;;;   9 SETTH  keeps its two thresholds (bits 0-8 and 16-24)
;;;; A command ends at once when the stream holds what it needs; else the
;;;; unit stays busy until the channel or the FIFO brings it. Its end raises
;;;; INTC line 8. A code that is no command (10 to 15) is said once, and the
;;;; unit stays busy: the run shows where it stops.
;;;; The codes' tables are ISO/IEC 13818-2 Annex B's (B.1, B.2 to B.4, B.10,
;;;; B.11), a row for a code: its length, its bits, its value; each was
;;;; checked against [PCSX2] mpeg2_vlc.h's tables (MBA, MB_I, MB_P, MB_B,
;;;; MV_4, MV_10, DMV_2).
;;;; BDEC is [PCSX2] IPU.cpp's ipuBDEC and IPU_MultiISA.cpp's mpeg2_slice,
;;;; slice_intra_DCT, slice_non_intra_DCT, get_intra_block,
;;;; get_non_intra_block, the DC differences and IDCT_Block, whose integer
;;;; steps are kept so that a block's samples are the same; as there, a
;;;; block has no mismatch control (ISO/IEC 13818-2 7.4.4), and a coded
;;;; block always goes through the whole inverse DCT. The coefficients'
;;;; tables are mpeg2_vlc.h's (DCT's, DCtable's, CBP_7 and CBP_9), a row for
;;;; each code once: they are Annex B's B.12 to B.15 and B.9.
;;;; CSC and PACK are [PCSX2] IPU_MultiISA.cpp's ipuCSC, ipuPACK, ipu_csc
;;;; and ipu_vq, yuv2rgb.cpp's yuv2rgb_reference (ITU-R BT.601 in the
;;;; integer steps PCSX2 gives as the hardware's) and IPUdither.cpp's
;;;; ipu_dither_reference.
;;;; The output goes to memory by DMA channel 3 as the channel has room
;;;; (IPU_CTRL's OFC says the quadwords waiting, 8 at the most); the EE's
;;;; own read of the output FIFO's port (10007000h) is not described.
;;;; IDEC is [PCSX2] IPU_MultiISA.cpp's mpeg2sliceIDEC with [PLAY]
;;;; IPU.cpp's CIDECCommand: the step in its option is a code, as BDEC's (as
;;;; Play! takes it; PCSX2 takes it as the scale itself), and IPU_CTRL's
;;;; picture type stays as the EE set it (PCSX2 sets it to I's).
;;;; Not described: the time a command takes.

(in-package :sys.ps2)

(defconstant +ipu-line+ 8)

(declaim (type (simple-array (unsigned-byte 8) (128)) *ipu-fifo*)
         (type (simple-array (unsigned-byte 8) (32)) *ipu-buf*)
         (type (unsigned-byte 32) *ipu-ctrl* *ipu-cmd* *ipu-data* *ipu-th* *ipu-ifc* *ipu-fifo-at* *ipu-fp* *ipu-bp*
               *ipu-busy* *ipu-wait* *ipu-request* *ipu-dma-on* *ipu-dma-end* *ipu-said*))
(defparameter *ipu-fifo* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)) ; 8 quadwords, a ring
(defparameter *ipu-buf* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))   ; the two being read
(defparameter *ipu-ctrl* 0)             ; the bits the EE sets, and ECD, SCD
(defparameter *ipu-cmd* #xFFFFFFFF)     ; the command written last; #xFFFFFFFF none
(defparameter *ipu-data* 0)             ; IPU_CMD's read
(defparameter *ipu-th* 0)               ; SETTH's thresholds
(defparameter *ipu-ifc* 0)              ; quadwords in the FIFO
(defparameter *ipu-fifo-at* 0)          ; the FIFO's oldest quadword, 0-7
(defparameter *ipu-fp* 0)               ; quadwords in the buffer, 0-2
(defparameter *ipu-bp* 0)               ; the bit position in the buffer, 0-127 between commands
(defparameter *ipu-busy* 0)             ; a command runs
(defparameter *ipu-wait* 0)             ; IPU_CMD's result is not there yet
(defparameter *ipu-request* 1)          ; the FIFO asks the channel for data
(defparameter *ipu-dma-on* 0)           ; the DMAC has started the channel since its CHCR was last written
(defparameter *ipu-dma-end* 0)          ; the channel ends with the quadwords it has left
(defparameter *ipu-said* 0)             ; the commands with no description already said, a bit a code

(declaim (type (simple-array (unsigned-byte 8) (64)) *ipu-iq* *ipu-niq*)
         (type (simple-array (unsigned-byte 8) (32)) *ipu-vq*)
         (type (unsigned-byte 32) *ipu-pos*))
(defparameter *ipu-iq* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))   ; SETIQ's intra matrix
(defparameter *ipu-niq* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))  ; and non-intra one
(defparameter *ipu-vq* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))   ; SETVQ's 16 colours
(defparameter *ipu-pos* 0)              ; how far the command that runs has got (SETIQ, SETVQ, CSC, PACK: bytes taken)

(defun ipu-reset ()
  "the unit as the machine starts it"
  (setq *ipu-ctrl* 0 *ipu-cmd* #xFFFFFFFF *ipu-data* 0 *ipu-th* 0 *ipu-ifc* 0 *ipu-fifo-at* 0 *ipu-fp* 0 *ipu-bp* 0
        *ipu-busy* 0 *ipu-wait* 0 *ipu-request* 1 *ipu-dma-on* 0 *ipu-dma-end* 0 *ipu-said* 0 *ipu-pos* 0 *ipu-index* 0
        *ipu-step* 0 *ipu-block* 0 *ipu-coef* 0 *ipu-blk-on* 0 *ipu-cbp* 0 *ipu-qs* 0 *ipu-out-n* 0 *ipu-out-at* 0)
  (dotimes (k 3) (setf (aref *ipu-dc* k) 0))
  (dotimes (k 64) (setf (aref *ipu-iq* k) 0 (aref *ipu-niq* k) 0))
  (dotimes (k 32) (setf (aref *ipu-vq* k) 0))
  nil)

;;; ---- DMA channel 4, a quadword at a time ---------------------------------------------------------

(defun ipu-dma-finish ()
  "the toIPU channel has moved all it had: STR clears, its CIS is set"
  (setq *ipu-dma-on* 0)
  (setf (d-chcr 4) (logand (d-chcr 4) (lognot #x100)))
  (setf (d-stat) (logior (d-stat) (ash 1 4)))
  (dmac-cpcond0)
  nil)

(defun ipu-dma-tag ()
  "the channel's next source chain tag, at TADR: MADR, QWC and TADR as the tag says, CHCR's TAG -> nil"
  (let* ((tadr (d-tadr 4)) (f (dma-flat tadr)) (lo (qword-lo f))
         (qwc (ldb (byte 16 0) lo)) (id (ldb (byte 3 28) lo)) (addr (ldb (byte 32 32) lo))
         (after (wrap 32 (+ tadr 16))) (asp (ldb (byte 2 4) (d-chcr 4))))
    (declare (type (unsigned-byte 32) tadr f qwc id addr after asp) (type (unsigned-byte 64) lo))
    (setf (d-chcr 4) (dpb (ldb (byte 16 16) lo) (byte 16 16) (d-chcr 4)) (d-qwc 4) qwc)
    (case id
      (0 (setf (d-madr 4) addr (d-tadr 4) after) (setq *ipu-dma-end* 1))
      (1 (setf (d-madr 4) after (d-tadr 4) after))       ; cnt: TADR follows MADR as the data goes
      (2 (setf (d-madr 4) after (d-tadr 4) addr))
      ((3 4) (setf (d-madr 4) addr (d-tadr 4) after))
      (5 (setf (d-madr 4) after)
         (if (>= asp 2)
             (setq *ipu-dma-end* 1)
             (setf (dreg 4 (+ #x40 (* #x10 asp))) (wrap 32 (+ after (* 16 qwc)))
                   (d-chcr 4) (dpb (+ asp 1) (byte 2 4) (d-chcr 4))
                   (d-tadr 4) addr)))
      (6 (setf (d-madr 4) after)
         (if (= asp 0)
             (setq *ipu-dma-end* 1)
             (setf (d-chcr 4) (dpb (- asp 1) (byte 2 4) (d-chcr 4))
                   (d-tadr 4) (dreg 4 (+ #x40 (* #x10 (- asp 1)))))))
      (t (setf (d-madr 4) after) (setq *ipu-dma-end* 1)))
    (when (and (logbitp 31 lo) (logbitp 7 (d-chcr 4)))   ; IRQ with TIE: the chain stops after this tag's data
      (setq *ipu-dma-end* 1)))
  nil)

(defun ipu-dma-qword ()
  "the channel's next quadword into the input FIFO, which has room -> 1, or 0 when the channel has none to give
   (it is not started, the DMAC has not started it yet or is held, or it has just ended)"
  (unless (and (logbitp 8 (d-chcr 4)) (= *ipu-dma-on* 1) (dma-enabled-p))
    (return-from ipu-dma-qword 0))
  (let ((tags 0))
    (declare (type (unsigned-byte 32) tags))
    (loop while (= (d-qwc 4) 0) do
      (when (or (= *ipu-dma-end* 1) (> tags 1000000))
        (ipu-dma-finish)
        (return-from ipu-dma-qword 0))
      (ipu-dma-tag)
      (setq tags (+ tags 1))))
  (let ((f (dma-flat (d-madr 4))) (to (* 16 (logand (+ *ipu-fifo-at* *ipu-ifc*) 7))))
    (declare (type (unsigned-byte 32) f to))
    (dotimes (k 16) (setf (aref *ipu-fifo* (+ to k)) (mem-read 8 (+ f k))))
    (setf (d-madr 4) (wrap 32 (+ (d-madr 4) 16)) (d-qwc 4) (- (d-qwc 4) 1))
    (when (= (ldb (byte 3 28) (d-chcr 4)) 1)             ; a cnt tag's TADR is where its data has got to
      (when (= (ldb (byte 2 2) (d-chcr 4)) 1) (setf (d-tadr 4) (d-madr 4))))
    (setq *ipu-ifc* (+ *ipu-ifc* 1) *dma-qwords* (+ *dma-qwords* 1)))
  (when (and (= (d-qwc 4) 0) (= *ipu-dma-end* 1))
    (ipu-dma-finish))
  1)

(defun ipu-fifo-fill ()
  "while the FIFO asks for data and has room: the channel's quadwords; full, it asks no more"
  (loop while (and (= *ipu-request* 1) (< *ipu-ifc* 8) (= (ipu-dma-qword) 1)))
  (when (= *ipu-ifc* 8) (setq *ipu-request* 0))
  nil)

(defun ipu-fifo-read (slot)
  "the FIFO's oldest quadword into the buffer's SLOT (0 or 1) -> 1, or 0 when the FIFO is empty. With one
   quadword or none it asks the channel for more first"
  (declare (type (unsigned-byte 32) slot))
  (when (<= *ipu-ifc* 1)
    (setq *ipu-request* 1)
    (ipu-fifo-fill)
    (when (= *ipu-ifc* 0) (return-from ipu-fifo-read 0)))
  (dotimes (k 16) (setf (aref *ipu-buf* (+ (* 16 slot) k)) (aref *ipu-fifo* (+ (* 16 *ipu-fifo-at*) k))))
  (setq *ipu-fifo-at* (logand (+ *ipu-fifo-at* 1) 7) *ipu-ifc* (- *ipu-ifc* 1))
  1)

;;; ---- the bit stream ------------------------------------------------------------------------------

(defun ipu-fill (bits)
  "the buffer holds BITS more bits from the position -> T, or NIL when the stream does not have them yet"
  (declare (type (unsigned-byte 32) bits))
  (loop while (< (* 128 *ipu-fp*) (+ *ipu-bp* bits)) do
    (when (= (ipu-fifo-read *ipu-fp*) 0) (return-from ipu-fill nil))
    (setq *ipu-fp* (+ *ipu-fp* 1)))
  t)

(defun ipu-advance (bits)
  "the position BITS bits on (up to 128): past the buffer's first quadword, the second takes its place"
  (declare (type (unsigned-byte 32) bits))
  (ipu-fill bits)
  (setq *ipu-bp* (+ *ipu-bp* bits))
  (when (>= *ipu-bp* 128)
    (setq *ipu-bp* (- *ipu-bp* 128))
    (if (= *ipu-fp* 2)
        (progn (dotimes (k 16) (setf (aref *ipu-buf* k) (aref *ipu-buf* (+ 16 k))))
               (setq *ipu-fp* 1))
        (setq *ipu-fp* (ipu-fifo-read 0))))
  nil)

(defun ipu-bits32 ()
  "the 32 bits at the position, the first the most significant; the buffer holds them (IPU-FILL 32)"
  (let* ((at (ash *ipu-bp* -3)) (shift (logand *ipu-bp* 7))
         (v (logior (ash (aref *ipu-buf* at) 32) (ash (aref *ipu-buf* (+ at 1)) 24) (ash (aref *ipu-buf* (+ at 2)) 16)
                    (ash (aref *ipu-buf* (+ at 3)) 8) (aref *ipu-buf* (logand (+ at 4) 31)))))
    (declare (type (unsigned-byte 32) at shift) (type (unsigned-byte 64) v))
    (ldb (byte 32 (- 8 shift)) v)))

(defun ipu-bits8 ()
  "the 8 bits at the position; the buffer holds them (IPU-FILL 8)"
  (let* ((at (ash *ipu-bp* -3)) (shift (logand *ipu-bp* 7)))
    (declare (type (unsigned-byte 32) at shift))
    (ldb (byte 8 (- 8 shift)) (logior (ash (aref *ipu-buf* at) 8) (aref *ipu-buf* (logand (+ at 1) 31))))))

(defun ipu-take-bytes (which n)
  "the stream's next bytes into table WHICH (0 SETIQ's intra matrix, 1 its non-intra one, 2 SETVQ's colours, 3
   CSC's macroblock, 4 PACK's pixels) until it has N of them, from *IPU-POS* on -> T, or NIL when the stream ran
   short (the command goes on from there)"
  (declare (type (unsigned-byte 32) which n))
  (loop while (< *ipu-pos* n) do
    (unless (ipu-fill 8) (return-from ipu-take-bytes nil))
    (let ((b (ipu-bits8)))
      (declare (type (unsigned-byte 8) b))
      (case which
        (0 (setf (aref *ipu-iq* *ipu-pos*) b))
        (1 (setf (aref *ipu-niq* *ipu-pos*) b))
        (2 (setf (aref *ipu-vq* *ipu-pos*) b))
        (3 (setf (aref *ipu-mb8* *ipu-pos*) b))
        (t (setf (aref *ipu-rgb* *ipu-pos*) b))))
    (ipu-advance 8)
    (setq *ipu-pos* (+ *ipu-pos* 1)))
  t)

;;; ---- VDEC's codes -------------------------------------------------------------------------------
;;; A table is rows of three: a code's length, its bits, its value.

(declaim (type (simple-array (unsigned-byte 8) (99)) *ipu-mbai*)
         (type (simple-array (unsigned-byte 8) (21)) *ipu-mb-p*)
         (type (simple-array (unsigned-byte 8) (33)) *ipu-mb-b*)
         (type (simple-array (unsigned-byte 8) (48)) *ipu-mv*))
;; B.1, the macroblock address increment, 1 to 33
(defparameter *ipu-mbai*
  (make-array 99 :element-type '(unsigned-byte 8) :initial-contents
              '(1 1 1  3 3 2  3 2 3  4 3 4  4 2 5  5 3 6  5 2 7  7 7 8  7 6 9  8 11 10  8 10 11  8 9 12  8 8 13  8 7 14
                8 6 15  10 23 16  10 22 17  10 21 18  10 20 19  10 19 20  10 18 21  11 35 22  11 34 23  11 33 24
                11 32 25  11 31 26  11 30 27  11 29 28  11 28 29  11 27 30  11 26 31  11 25 32  11 24 33)))
;; B.3, a P picture's macroblock types: the value is the modes, 1 intra, 2 pattern, 8 motion forward, 16 quant
(defparameter *ipu-mb-p*
  (make-array 21 :element-type '(unsigned-byte 8) :initial-contents
              '(1 1 10  2 1 2  3 1 8  5 3 1  5 2 26  5 1 18  6 1 17)))
;; B.4, a B picture's: 4 motion backward
(defparameter *ipu-mb-b*
  (make-array 33 :element-type '(unsigned-byte 8) :initial-contents
              '(2 2 12  2 3 14  3 2 4  3 3 6  4 2 8  4 3 10  5 3 1  5 2 30  6 3 26  6 2 22  6 1 17)))
;; B.10, a motion code's size, 1 to 16, after which its sign bit comes (the code 1 alone is 0)
(defparameter *ipu-mv*
  (make-array 48 :element-type '(unsigned-byte 8) :initial-contents
              '(2 1 1  3 1 2  4 1 3  6 3 4  7 5 5  7 4 6  7 3 7  9 11 8  9 10 9  9 9 10  10 17 11  10 16 12  10 15 13
                10 14 14  10 13 15  10 12 16)))

(defmacro ipu-vlc (table rows)
  "the row of TABLE (ROWS of them) whose code the stream's next bits are -> length + 256 * value, or 0 for none.
   The buffer holds 32 bits (IPU-FILL 32)"
  `(let ((bits (ipu-bits32)) (found 0))
     (declare (type (unsigned-byte 32) bits found))
     (dotimes (r ,rows)
       (let ((len (aref ,table (* 3 r))))
         (when (and (= found 0) (= (ldb (byte len (- 32 len)) bits) (aref ,table (+ (* 3 r) 1))))
           (setq found (logior len (ash (aref ,table (+ (* 3 r) 2)) 8))))))
     found))

(defun ipu-vdec ()
  "VDEC's code at the position, the buffer holding 32 bits -> IPU_CMD's read; the position is past the code"
  (let ((bits (ipu-bits32)) (pct (ldb (byte 3 24) *ipu-ctrl*)))
    (declare (type (unsigned-byte 32) bits pct))
    (case (ldb (byte 2 26) *ipu-cmd*)
      (0 ;; the macroblock address increment: 1 to 33 as its value, the escape 35, MPEG-1's stuffing 34
       (let ((f (ipu-vlc *ipu-mbai* 33)))
         (declare (type (unsigned-byte 32) f))
         (cond ((/= f 0) (ipu-advance (logand f 255)) (logior (ash f -8) (ash (logand f 255) 16)))
               ((= (ldb (byte 11 21) bits) 8) (ipu-advance 11) #xB0023)
               ((and (= (ldb (byte 11 21) bits) 15) (logbitp 23 *ipu-ctrl*)) (ipu-advance 11) #xB0022)
               (t 0))))
      (1 ;; the macroblock type of the picture type (0 as an I picture's): its modes, with frame motion (128) for a
         ;; type with motion; [PCSX2] GetMacroblockModes gives the code's length in bits 16-31 for a B picture's
         ;; alone, and so does this
       (case (if (= pct 0) 1 pct)
         (1 (cond ((logbitp 31 bits) (ipu-advance 1) 1)
                  ((logbitp 30 bits) (ipu-advance 2) 17)
                  (t 0)))
         (2 (let ((f (ipu-vlc *ipu-mb-p* 7)))
              (declare (type (unsigned-byte 32) f))
              (if (= f 0)
                  0
                  (let ((modes (ash f -8)))
                    (declare (type (unsigned-byte 32) modes))
                    (ipu-advance (logand f 255))
                    (if (logbitp 3 modes) (logior modes 128) modes)))))
         (3 (let ((f (ipu-vlc *ipu-mb-b* 11)))
              (declare (type (unsigned-byte 32) f))
              (if (= f 0)
                  0
                  (progn (ipu-advance (logand f 255))
                         (logior (ash f -8) 128 (ash (logand f 255) 16))))))
         (4 (ipu-advance 1) (if (logbitp 31 bits) #x10001 0))     ; a D picture's: its one bit is taken either way
         (t 0)))
      (2 ;; a motion code: 0, or its size with its sign, as a signed word, the size's length in bits 16-31
       (if (logbitp 31 bits)
           (progn (ipu-advance 1) #x10000)
           (let ((f (ipu-vlc *ipu-mv* 16)))
             (declare (type (unsigned-byte 32) f))
             (if (= f 0)
                 0
                 (let* ((len (logand f 255)) (size (ash f -8)) (negative (logbitp (- 31 len) bits)))
                   (declare (type (unsigned-byte 32) len size))
                   (ipu-advance (+ len 1))
                   (logior (if negative (wrap 32 (- size)) size) (ash len 16)))))))
      (t ;; a dual prime vector: 0, 1 or -1
       (cond ((not (logbitp 31 bits)) (ipu-advance 1) #x10000)
             ((not (logbitp 30 bits)) (ipu-advance 2) #x20001)
             (t (ipu-advance 2) #xFFFFFFFF))))))

;;; ---- BDEC: a macroblock -----------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (452)) *ipu-b14*)
         (type (simple-array (unsigned-byte 8) (492)) *ipu-b15*)
         (type (simple-array (unsigned-byte 8) (192)) *ipu-cbp-codes*)
         (type (simple-array (unsigned-byte 16) (36)) *ipu-dc-luma* *ipu-dc-chroma*)
         (type (simple-array (unsigned-byte 8) (64)) *ipu-zigzag* *ipu-alternate*)
         (type (simple-array (unsigned-byte 8) (32)) *ipu-nonlinear*)
         (type (simple-array (signed-byte 32) (64)) *ipu-blk*)
         (type (simple-array (signed-byte 32) (3)) *ipu-dc*)
         (type (simple-array (unsigned-byte 16) (384)) *ipu-mb*)
         (type (simple-array (unsigned-byte 8) (1024)) *ipu-out*)
         (type (unsigned-byte 32) *ipu-step* *ipu-block* *ipu-coef* *ipu-blk-on* *ipu-cbp* *ipu-qs* *ipu-field*
               *ipu-out-n* *ipu-out-at*))
;; B.14, the DCT coefficients' codes: length, bits, run, level; run 64 is the end of block, 65 the escape
(defparameter *ipu-b14*
  (make-array 452 :element-type '(unsigned-byte 8) :initial-contents
              '(2 2 64 0  2 3 0 1  3 3 1 1  4 4 0 2  4 5 2 1  5 5 0 3  5 6 4 1  5 7 3 1  6 1 65 0  6 4 7 1
                6 5 6 1  6 6 1 2  6 7 5 1  7 4 2 2  7 5 9 1  7 6 0 4  7 7 8 1  8 32 13 1  8 33 0 6  8 34 12 1
                8 35 11 1  8 36 3 2  8 37 1 3  8 38 0 5  8 39 10 1  10 8 16 1  10 9 5 2  10 10 0 7  10 11 2 3
                10 12 1 4  10 13 15 1  10 14 14 1  10 15 4 2  12 16 0 11  12 17 8 2  12 18 4 3  12 19 0 10
                12 20 2 4  12 21 7 2  12 22 21 1  12 23 20 1  12 24 0 9  12 25 19 1  12 26 18 1  12 27 1 5
                12 28 3 3  12 29 0 8  12 30 6 2  12 31 17 1  13 16 10 2  13 17 9 2  13 18 5 3  13 19 3 4
                13 20 2 5  13 21 1 7  13 22 1 6  13 23 0 15  13 24 0 14  13 25 0 13  13 26 0 12  13 27 26 1
                13 28 25 1  13 29 24 1  13 30 23 1  13 31 22 1  14 16 0 31  14 17 0 30  14 18 0 29  14 19 0 28
                14 20 0 27  14 21 0 26  14 22 0 25  14 23 0 24  14 24 0 23  14 25 0 22  14 26 0 21  14 27 0 20
                14 28 0 19  14 29 0 18  14 30 0 17  14 31 0 16  15 16 0 40  15 17 0 39  15 18 0 38  15 19 0 37
                15 20 0 36  15 21 0 35  15 22 0 34  15 23 0 33  15 24 0 32  15 25 1 14  15 26 1 13  15 27 1 12
                15 28 1 11  15 29 1 10  15 30 1 9  15 31 1 8  16 16 1 18  16 17 1 17  16 18 1 16  16 19 1 15
                16 20 6 3  16 21 16 2  16 22 15 2  16 23 14 2  16 24 13 2  16 25 12 2  16 26 11 2  16 27 31 1
                16 28 30 1  16 29 29 1  16 30 28 1  16 31 27 1)))
;; B.15, an intra block's with IPU_CTRL's IVF
(defparameter *ipu-b15*
  (make-array 492 :element-type '(unsigned-byte 8) :initial-contents
              '(2 2 0 1  3 2 1 1  3 6 0 2  4 6 64 0  4 7 0 3  5 5 2 1  5 6 1 2  5 7 3 1  5 28 0 4  5 29 0 5
                6 1 65 0  6 4 0 7  6 5 0 6  6 6 4 1  6 7 5 1  7 4 7 1  7 5 8 1  7 6 6 1  7 7 2 2  7 120 9 1
                7 121 1 3  7 122 10 1  7 123 0 8  7 124 0 9  8 32 1 5  8 33 11 1  8 34 0 11  8 35 0 10  8 36 13 1
                8 37 12 1  8 38 3 2  8 39 1 4  8 250 0 12  8 251 0 13  8 252 2 3  8 253 4 2  8 254 0 14
                8 255 0 15  9 4 5 2  9 5 14 1  9 7 15 1  10 12 2 4  10 13 16 1  12 16 0 11  12 17 8 2  12 18 4 3
                12 19 0 10  12 20 2 4  12 21 7 2  12 22 21 1  12 23 20 1  12 24 0 9  12 25 19 1  12 26 18 1
                12 27 1 5  12 28 3 3  12 29 0 8  12 30 6 2  12 31 17 1  13 16 10 2  13 17 9 2  13 18 5 3
                13 19 3 4  13 20 2 5  13 21 1 7  13 22 1 6  13 23 0 15  13 24 0 14  13 25 0 13  13 26 0 12
                13 27 26 1  13 28 25 1  13 29 24 1  13 30 23 1  13 31 22 1  14 16 0 31  14 17 0 30  14 18 0 29
                14 19 0 28  14 20 0 27  14 21 0 26  14 22 0 25  14 23 0 24  14 24 0 23  14 25 0 22  14 26 0 21
                14 27 0 20  14 28 0 19  14 29 0 18  14 30 0 17  14 31 0 16  15 16 0 40  15 17 0 39  15 18 0 38
                15 19 0 37  15 20 0 36  15 21 0 35  15 22 0 34  15 23 0 33  15 24 0 32  15 25 1 14  15 26 1 13
                15 27 1 12  15 28 1 11  15 29 1 10  15 30 1 9  15 31 1 8  16 16 1 18  16 17 1 17  16 18 1 16
                16 19 1 15  16 20 6 3  16 21 16 2  16 22 15 2  16 23 14 2  16 24 13 2  16 25 12 2  16 26 11 2
                16 27 31 1  16 28 30 1  16 29 29 1  16 30 28 1  16 31 27 1)))
;; B.9, the coded block pattern: length, bits, the pattern (bit 5 the first luminance block ... bit 0 Cr)
(defparameter *ipu-cbp-codes*
  (make-array 192 :element-type '(unsigned-byte 8) :initial-contents
              '(3 7 60  4 10 32  4 11 16  4 12 8  4 13 4  5 8 62  5 9 2  5 10 61  5 11 1  5 12 56  5 13 52
                5 14 44  5 15 28  5 16 40  5 17 20  5 18 48  5 19 12  6 12 63  6 13 3  6 14 36  6 15 24  7 16 34
                7 17 18  7 18 10  7 19 6  7 20 33  7 21 17  7 22 9  7 23 5  8 4 58  8 5 54  8 6 46  8 7 30  8 8 57
                8 9 53  8 10 45  8 11 29  8 12 38  8 13 26  8 14 37  8 15 25  8 16 43  8 17 23  8 18 51  8 19 15
                8 20 42  8 21 22  8 22 50  8 23 14  8 24 41  8 25 21  8 26 49  8 27 13  8 28 35  8 29 19  8 30 11
                8 31 7  9 1 0  9 2 39  9 3 27  9 4 59  9 5 55  9 6 47  9 7 31)))
;; B.12 and B.13, the size of a DC difference: length, bits, size
(defparameter *ipu-dc-luma*
  (make-array 36 :element-type '(unsigned-byte 16) :initial-contents
              '(2 0 1  2 1 2  3 4 0  3 5 3  3 6 4  4 14 5  5 30 6  6 62 7  7 126 8  8 254 9  9 510 10  9 511 11)))
(defparameter *ipu-dc-chroma*
  (make-array 36 :element-type '(unsigned-byte 16) :initial-contents
              '(2 0 0  2 1 1  2 2 2  3 6 3  4 14 4  5 30 5  6 62 6  7 126 7  8 254 8  9 510 9  10 1022 10  10 1023 11)))
;; the place in a block, row by row, of the coefficient the stream gives at each place of the scan
(defparameter *ipu-zigzag*
  (make-array 64 :element-type '(unsigned-byte 8) :initial-contents
              '(0 1 8 16 9 2 3 10 17 24 32 25 18 11 4 5 12 19 26 33 40 48 41 34 27 20 13 6 7 14 21 28
                35 42 49 56 57 50 43 36 29 22 15 23 30 37 44 51 58 59 52 45 38 31 39 46 53 60 61 54 47 55 62 63)))
(defparameter *ipu-alternate*
  (make-array 64 :element-type '(unsigned-byte 8) :initial-contents
              '(0 8 16 24 1 9 2 10 17 25 32 40 48 56 57 49 41 33 26 18 3 11 4 12 19 27 34 42 50 58 35 43
                51 59 20 28 5 13 6 14 21 29 36 44 52 60 37 45 53 61 22 30 7 15 23 31 38 46 54 62 39 47 55 63)))
;; the quantiser scale of a step with IPU_CTRL's QST (ISO/IEC 13818-2 table 7-6)
(defparameter *ipu-nonlinear*
  (make-array 32 :element-type '(unsigned-byte 8) :initial-contents
              '(0 1 2 3 4 5 6 7 8 10 12 14 16 18 20 22 24 28 32 36 40 44 48 52 56 64 72 80 88 96 104 112)))
(defparameter *ipu-blk* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))  ; a block, row by row
(defparameter *ipu-dc* (make-array 3 :element-type '(signed-byte 32) :initial-element 0))    ; the DC predictors
(defparameter *ipu-mb* (make-array 384 :element-type '(unsigned-byte 16) :initial-element 0)) ; Y 16 x 16, Cb, Cr
(defparameter *ipu-out* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)) ; the output's bytes
(defparameter *ipu-step* 0)             ; where BDEC is: 0 the stream, 1 the channel, 2 the blocks, 3 the output,
                                        ; 4 the start code, 5 IPU_TOP's bits; CSC, PACK: 0 the stream, 1 the output;
                                        ; IDEC: 0 the channel, 1 the macroblock's type, 2 the blocks, 3 the
                                        ; output, 6 the next address increment, 4 and 5 as BDEC's
(defparameter *ipu-block* 0)            ; the block it is at, 0-5; 6 after the last
(defparameter *ipu-coef* 0)             ; the place in the scan it is at
(defparameter *ipu-blk-on* 0)           ; the block is begun (its DC, or cleared): 1; a coded macroblock's pattern
                                        ; is read: bit 1
(defparameter *ipu-cbp* 0)              ; the coded block pattern
(defparameter *ipu-qs* 0)               ; the quantiser scale
(defparameter *ipu-field* 0)            ; field DCT for the macroblock: BDEC's option bit 25, IDEC's DCT type
(defparameter *ipu-out-n* 0)            ; quadwords of *IPU-OUT* still to leave
(defparameter *ipu-out-at* 0)           ; the next one

(defmacro ipu-idct-pass (b at step round shift late)
  "one pass of [PCSX2] IDCT_Block over the eight values of block B at AT, AT + STEP, ...: back in their places,
   each kept in 16 bits as there. ROUND and SHIFT are the pass's; LATE is the column pass's form of the odd part.
   A row whose values after the first are all 0 is the first times 8 (the row pass alone, SHIFT -8)"
  `(let ((x0 (aref ,b ,at)) (x1 (aref ,b (+ ,at ,step))) (x2 (aref ,b (+ ,at (* 2 ,step))))
         (x3 (aref ,b (+ ,at (* 3 ,step)))) (x4 (aref ,b (+ ,at (* 4 ,step)))) (x5 (aref ,b (+ ,at (* 5 ,step))))
         (x6 (aref ,b (+ ,at (* 6 ,step)))) (x7 (aref ,b (+ ,at (* 7 ,step)))))
     (declare (type (signed-byte 32) x0 x1 x2 x3 x4 x5 x6 x7))
     (if ,(if late nil '(= (logior x1 x2 x3 x4 x5 x6 x7) 0))
         (dotimes (k 8) (setf (aref ,b (+ ,at (* k ,step))) (sext 16 (wrap 16 (ash x0 3)))))
         (let* ((d0 (+ (ash x0 11) ,round)) (d2 (ash x4 11))
                (t0 (+ d0 d2)) (t1 (- d0 d2))
                (m (* 1108 (+ x6 x2))) (t2 (+ m (* (- 2676 1108) x2))) (t3 (- m (* (+ 2676 1108) x6)))
                (a0 (+ t0 t2)) (a1 (+ t1 t3)) (a2 (- t1 t3)) (a3 (- t0 t2))
                (n (* 565 (+ x7 x1))) (u0 (+ n (* (- 2841 565) x1))) (u1 (- n (* (+ 2841 565) x7)))
                (o (* 2408 (+ x3 x5))) (u2 (+ o (* (- 1609 2408) x5))) (u3 (- o (* (+ 1609 2408) x3)))
                (b0 (+ u0 u2)) (b3 (+ u1 u3))
                (v0 ,(if late '(ash (- u0 u2) -8) '(- u0 u2))) (v1 ,(if late '(ash (- u1 u3) -8) '(- u1 u3)))
                (b1 ,(if late '(* (+ v0 v1) 181) '(ash (* (+ v0 v1) 181) -8)))
                (b2 ,(if late '(* (- v0 v1) 181) '(ash (* (- v0 v1) 181) -8))))
           (declare (type (signed-byte 64) d0 d2 t0 t1 m t2 t3 a0 a1 a2 a3 n u0 u1 o u2 u3 b0 b3 v0 v1 b1 b2))
           (setf (aref ,b ,at) (sext 16 (wrap 16 (ash (+ a0 b0) ,shift)))
                 (aref ,b (+ ,at ,step)) (sext 16 (wrap 16 (ash (+ a1 b1) ,shift)))
                 (aref ,b (+ ,at (* 2 ,step))) (sext 16 (wrap 16 (ash (+ a2 b2) ,shift)))
                 (aref ,b (+ ,at (* 3 ,step))) (sext 16 (wrap 16 (ash (+ a3 b3) ,shift)))
                 (aref ,b (+ ,at (* 4 ,step))) (sext 16 (wrap 16 (ash (- a3 b3) ,shift)))
                 (aref ,b (+ ,at (* 5 ,step))) (sext 16 (wrap 16 (ash (- a2 b2) ,shift)))
                 (aref ,b (+ ,at (* 6 ,step))) (sext 16 (wrap 16 (ash (- a1 b1) ,shift)))
                 (aref ,b (+ ,at (* 7 ,step))) (sext 16 (wrap 16 (ash (- a0 b0) ,shift))))))))

(defun ipu-idct ()
  "the inverse DCT of *IPU-BLK* in place, [PCSX2] IDCT_Block's steps: its rows, then its columns"
  (dotimes (r 8) (ipu-idct-pass *ipu-blk* (* 8 r) 1 128 -8 nil))
  (dotimes (c 8) (ipu-idct-pass *ipu-blk* c 8 65536 -17 t))
  nil)

(defun ipu-block-out (intra)
  "the block decoded, through the inverse DCT, into its place of the macroblock: block 0-3 a quarter of Y (with
   field DCT every other row), 4 Cb, 5 Cr; an intra block's samples kept in 0-255"
  (declare (type (unsigned-byte 32) intra))
  (ipu-idct)
  (let* ((k *ipu-block*) (field *ipu-field*)
         (base (cond ((= k 4) 256) ((= k 5) 320)
                     ((= field 1) (+ (* 16 (ash k -1)) (* 8 (logand k 1))))
                     (t (+ (* 128 (ash k -1)) (* 8 (logand k 1))))))
         (stride (cond ((>= k 4) 8) ((= field 1) 32) (t 16))))
    (declare (type (unsigned-byte 32) k field base stride))
    (dotimes (y 8)
      (dotimes (x 8)
        (let ((v (aref *ipu-blk* (+ (* 8 y) x))))
          (declare (type (signed-byte 32) v))
          (setf (aref *ipu-mb* (+ base (* stride y) x))
                (if (= intra 1) (max 0 (min 255 v)) (wrap 16 v)))))))
  nil)

(defun ipu-dc-diff (chroma)
  "a DC difference at the position (32 bits in the buffer): its size's code, then its bits"
  (declare (type (unsigned-byte 32) chroma))
  (let ((bits (ipu-bits32)) (size 0) (len 0))
    (declare (type (unsigned-byte 32) bits size len))
    (dotimes (r 12)
      (let ((l (if (= chroma 1) (aref *ipu-dc-chroma* (* 3 r)) (aref *ipu-dc-luma* (* 3 r))))
            (c (if (= chroma 1) (aref *ipu-dc-chroma* (+ (* 3 r) 1)) (aref *ipu-dc-luma* (+ (* 3 r) 1)))))
        (declare (type (unsigned-byte 32) l c))
        (when (and (= len 0) (= (ldb (byte l (- 32 l)) bits) c))
          (setq len l size (if (= chroma 1) (aref *ipu-dc-chroma* (+ (* 3 r) 2)) (aref *ipu-dc-luma* (+ (* 3 r) 2)))))))
    (ipu-advance len)
    (if (= size 0)
        0
        (let ((v (ldb (byte size (- 32 len size)) bits)))
          (declare (type (unsigned-byte 32) v))
          (ipu-advance size)
          (if (logbitp (- size 1) v) v (- v (- (ash 1 size) 1)))))))

(defun ipu-coefficient (intra)
  "the block's next coefficient from the stream, which holds 32 bits -> 1 when the block has ended, else 0 with
   the coefficient dequantised and saturated in its place"
  (declare (type (unsigned-byte 32) intra))
  (let* ((bits (ipu-bits32)) (mp1 (ldb (byte 1 23) *ipu-ctrl*))
         (b15 (if (and (= intra 1) (logbitp 21 *ipu-ctrl*) (= mp1 0)) 1 0))
         (len 0) (run 0) (level 0))
    (declare (type (unsigned-byte 32) bits mp1 b15 len run level))
    (if (and (= intra 0) (= *ipu-coef* 0) (logbitp 31 bits))
        (setq len 1 run 0 level 1)        ; a coded block's first coefficient: 1 is run 0, level 1 (B.14's note)
        (dotimes (r (if (= b15 1) 123 113))
          (let ((l (if (= b15 1) (aref *ipu-b15* (* 4 r)) (aref *ipu-b14* (* 4 r))))
                (c (if (= b15 1) (aref *ipu-b15* (+ (* 4 r) 1)) (aref *ipu-b14* (+ (* 4 r) 1)))))
            (declare (type (unsigned-byte 32) l c))
            (when (and (= len 0) (= (ldb (byte l (- 32 l)) bits) c))
              (setq len l
                    run (if (= b15 1) (aref *ipu-b15* (+ (* 4 r) 2)) (aref *ipu-b14* (+ (* 4 r) 2)))
                    level (if (= b15 1) (aref *ipu-b15* (+ (* 4 r) 3)) (aref *ipu-b14* (+ (* 4 r) 3))))))))
    (when (or (= len 0) (= run 64))       ; no code of the table, or the end of block
      (ipu-advance len)
      (return-from ipu-coefficient 1))
    (let* ((escape (if (= run 65) 1 0)) (after (if (= escape 1) (+ len 6) len))
           (i (+ *ipu-coef* (if (= escape 1) (ldb (byte 6 (- 26 len)) bits) run))))
      (declare (type (unsigned-byte 32) escape after i))
      (when (>= i 64)
        (ipu-advance after)
        (return-from ipu-coefficient 1))
      (let* ((q (* *ipu-qs* (if (= intra 1) (aref *ipu-iq* i) (aref *ipu-niq* i)))) (val 0) (used 0))
        (declare (type (signed-byte 64) q val) (type (unsigned-byte 32) used))
        (cond ((and (= escape 1) (= mp1 0))
               (let ((lv (sext 12 (ldb (byte 12 (- 20 after)) bits))))
                 (declare (type (signed-byte 32) lv))
                 (setq used 12
                       val (if (= intra 1)
                               (ash (* lv q) -4)
                               (ash (* (+ (* 2 (+ lv (if (< lv 0) -1 0))) 1) q) -5)))))
              ((= escape 1)
               (let ((lv (sext 8 (ldb (byte 8 (- 24 after)) bits))))
                 (declare (type (signed-byte 32) lv))
                 (setq used 8)
                 (when (= (logand lv #x7F) 0)
                   (setq lv (+ (ldb (byte 8 (- 16 after)) bits) (* 2 lv)) used 16))
                 (setq val (if (= intra 1)
                               (ash (* lv q) -4)
                               (let ((w (* (+ (* 2 (+ lv (if (< lv 0) -1 0))) 1) q)))       ; / 32, toward 0
                                 (declare (type (signed-byte 64) w))
                                 (if (< w 0) (- (ash (- w) -5)) (ash w -5)))))
                 (setq val (logior (+ val (if (< val 0) 0 -1)) 1))))
              (t
               (setq used 1
                     val (if (= intra 1) (ash (* level q) -4) (ash (* (+ (* 2 level) 1) q) -5)))
               (when (and (= intra 1) (= mp1 1)) (setq val (logior (- val 1) 1)))
               (when (logbitp (- 31 after) bits) (setq val (- val)))))
        (ipu-advance (+ after used))
        (setf (aref *ipu-blk* (if (logbitp 20 *ipu-ctrl*) (aref *ipu-alternate* i) (aref *ipu-zigzag* i)))
              (max -2048 (min 2047 val)))
        (setq *ipu-coef* (+ i 1)))))
  0)

(defun ipu-out-drain ()
  "the output's quadwords that wait, to memory by DMA channel 3 while it is started and has room; with its last
   quadword the channel ends"
  (loop while (and (> *ipu-out-n* 0) (logbitp 8 (d-chcr 3)) (> (d-qwc 3) 0)) do
    (let ((f (dma-flat (d-madr 3))))
      (declare (type (unsigned-byte 32) f))
      (dotimes (k 16)
        (mem-write 8 (+ f k) (aref *ipu-out* (+ (* 16 *ipu-out-at*) k))))
      (setf (d-madr 3) (wrap 32 (+ (d-madr 3) 16)) (d-qwc 3) (- (d-qwc 3) 1))
      (setq *ipu-out-at* (+ *ipu-out-at* 1) *ipu-out-n* (- *ipu-out-n* 1) *dma-qwords* (+ *dma-qwords* 1))))
  (when (and (logbitp 8 (d-chcr 3)) (= (d-qwc 3) 0))
    (setf (d-chcr 3) (logand (d-chcr 3) (lognot #x100)))
    (setf (d-stat) (logior (d-stat) (ash 1 3)))
    (dmac-cpcond0))
  nil)

(defun ipu-qscale (code)
  "the quantiser scale of step CODE: IPU_CTRL's QST takes table 7-6's, else twice the code"
  (declare (type (unsigned-byte 32) code))
  (if (logbitp 22 *ipu-ctrl*) (aref *ipu-nonlinear* code) (* 2 code)))

(defun ipu-dc-reset ()
  "the DC predictors to 128 at IPU_CTRL's intra DC precision"
  (dotimes (k 3) (setf (aref *ipu-dc* k) (ash 128 (ldb (byte 2 16) *ipu-ctrl*))))
  nil)

(defun ipu-blocks (intra)
  "the macroblock's blocks that *IPU-CBP* names, from the stream into *IPU-MB*, on from the block it is at -> T
   when the six are done, NIL while the stream is short"
  (declare (type (unsigned-byte 32) intra))
  (loop while (< *ipu-block* 6) do
    (when (logbitp (- 5 *ipu-block*) *ipu-cbp*)
      (when (= (logand *ipu-blk-on* 1) 0)
        (dotimes (k 64) (setf (aref *ipu-blk* k) 0))
        (if (= intra 1)
            (let ((cc (if (< *ipu-block* 4) 0 (- *ipu-block* 3))))
              (declare (type (unsigned-byte 32) cc))
              (unless (ipu-fill 32) (return-from ipu-blocks nil))
              (setf (aref *ipu-dc* cc) (+ (aref *ipu-dc* cc) (ipu-dc-diff (if (= cc 0) 0 1))))
              (setf (aref *ipu-blk* 0) (ash (aref *ipu-dc* cc) (- 3 (ldb (byte 2 16) *ipu-ctrl*))))
              (setq *ipu-coef* 1))
            (setq *ipu-coef* 0))
        (setq *ipu-blk-on* (logior *ipu-blk-on* 1)))
      (loop
        (unless (ipu-fill 32) (return-from ipu-blocks nil))
        (when (= (ipu-coefficient intra) 1) (return)))
      (ipu-block-out intra))
    (setq *ipu-block* (+ *ipu-block* 1) *ipu-blk-on* (logand *ipu-blk-on* 2)))
  t)

(defun ipu-slice-end ()
  "after the last macroblock (*IPU-STEP* 4): at a byte of zeros, to the next byte's start, then on a byte at a
   time to bits that are not 0: a start code (000001h) is SCD, another value ECD; then (*IPU-STEP* 5) the bits
   after are IPU_TOP's -> T, NIL while the stream is short"
  (when (= *ipu-step* 4)
    (unless (ipu-fill 8) (return-from ipu-slice-end nil))
    (when (= (ipu-bits8) 0)
      (ipu-advance (logand (- 8 (logand *ipu-bp* 7)) 7))
      (loop
        (unless (ipu-fill 32) (return-from ipu-slice-end nil))
        (let ((v (ash (ipu-bits32) -8)))
          (declare (type (unsigned-byte 32) v))
          (unless (= v 0)
            (setq *ipu-ctrl* (logior *ipu-ctrl* (if (= v 1) #x8000 #x4000)))
            (return)))
        (ipu-advance 8)))
    (setq *ipu-step* 5))
  (ipu-fill 32))

(defun ipu-bdec ()
  "BDEC goes on from where it is -> T at its end, NIL while it waits (for the stream, or for channel 3)"
  (let ((intra (ldb (byte 1 27) *ipu-cmd*)))
    (declare (type (unsigned-byte 32) intra))
    (when (= *ipu-step* 0)
      (unless (ipu-fill 32) (return-from ipu-bdec nil))
      (setq *ipu-step* 1))
    (when (= *ipu-step* 1)
      ;; the macroblock is decoded once channel 3 can take it: started, with room, nothing of the last one waiting
      (unless (and (logbitp 8 (d-chcr 3)) (> (d-qwc 3) 0) (= *ipu-out-n* 0)) (return-from ipu-bdec nil))
      (setq *ipu-step* 2))
    (when (= *ipu-step* 2)
      (when (and (= intra 0) (not (logbitp 1 *ipu-blk-on*)))
        ;; a coded macroblock's pattern
        (unless (ipu-fill 32) (return-from ipu-bdec nil))
        (let ((bits (ipu-bits32)) (len 0))
          (declare (type (unsigned-byte 32) bits len))
          (dotimes (r 64)
            (let ((l (aref *ipu-cbp-codes* (* 3 r))))
              (declare (type (unsigned-byte 32) l))
              (when (and (= len 0) (= (ldb (byte l (- 32 l)) bits) (aref *ipu-cbp-codes* (+ (* 3 r) 1))))
                (setq len l *ipu-cbp* (aref *ipu-cbp-codes* (+ (* 3 r) 2))))))
          (ipu-advance len))
        (setq *ipu-blk-on* 2))
      (unless (ipu-blocks intra) (return-from ipu-bdec nil))
      ;; the macroblock leaves, its samples in little-endian order: SCD clear, the pattern in IPU_CTRL's CBP
      (dotimes (k 384)
        (setf (aref *ipu-out* (* 2 k)) (ldb (byte 8 0) (aref *ipu-mb* k))
              (aref *ipu-out* (+ (* 2 k) 1)) (ldb (byte 8 8) (aref *ipu-mb* k))))
      (setq *ipu-ctrl* (logand *ipu-ctrl* (lognot #x8000)) *ipu-out-n* 48 *ipu-out-at* 0 *ipu-step* 3))
    (when (= *ipu-step* 3)
      (ipu-out-drain)
      (unless (= *ipu-out-n* 0) (return-from ipu-bdec nil))
      (setq *ipu-step* 4)))
  (ipu-slice-end))

;;; ---- CSC and PACK: macroblocks of 8-bit YCbCr to RGB, of RGB to fewer bits ------------------------

(declaim (type (simple-array (unsigned-byte 8) (384)) *ipu-mb8*)
         (type (simple-array (unsigned-byte 8) (1024)) *ipu-rgb*)
         (type (simple-array (signed-byte 32) (16)) *ipu-dither*)
         (type (unsigned-byte 32) *ipu-index*))
(defparameter *ipu-mb8* (make-array 384 :element-type '(unsigned-byte 8) :initial-element 0)) ; Y 16 x 16, Cb, Cr
(defparameter *ipu-rgb* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)) ; R G B A, row by row
                                        ; (CSC's output, PACK's input)
;; what the dither adds to a pixel's R, G and B by its row and column, each modulo 4
(defparameter *ipu-dither*
  (make-array 16 :element-type '(signed-byte 32) :initial-contents '(-4 0 -3 1  2 -2 3 -1  -3 1 -4 0  3 -1 2 -2)))
(defparameter *ipu-index* 0)            ; the macroblocks CSC or PACK has done

(defun ipu-csc-mb ()
  "*IPU-MB8* to *IPU-RGB*, a chroma sample for each 2 x 2 pixels, alpha 80h; then SETTH's thresholds: a pixel
   whose R, G and B are all below TH0 is 0, alpha and all, and one whose are all below TH1 has alpha 40h"
  (let ((th0 (ldb (byte 9 0) *ipu-th*)) (th1 (ldb (byte 9 16) *ipu-th*)))
    (declare (type (signed-byte 32) th0 th1))
    (dotimes (y 16)
      (dotimes (x 16)
        (let* ((c (+ (* 8 (ash y -1)) (ash x -1)))
               (cb (- (aref *ipu-mb8* (+ 256 c)) 128))
               (cr (- (aref *ipu-mb8* (+ 320 c)) 128))
               (lum (ash (* 149 (max 0 (- (aref *ipu-mb8* (+ (* 16 y) x)) 16))) -6))
               (r (max 0 (min 255 (ash (+ lum (ash (* 204 cr) -6) 1) -1))))
               (g (max 0 (min 255 (ash (+ lum (ash (* -104 cr) -6) (ash (* -50 cb) -6) 1) -1))))
               (b (max 0 (min 255 (ash (+ lum (ash (* 258 cb) -6) 1) -1))))
               (a #x80)
               (at (* 4 (+ (* 16 y) x))))
          (declare (type (signed-byte 32) c cb cr lum r g b a at))
          (cond ((and (< r th0) (< g th0) (< b th0)) (setq r 0 g 0 b 0 a 0))
                ((and (< r th1) (< g th1) (< b th1)) (setq a #x40)))
          (setf (aref *ipu-rgb* at) r (aref *ipu-rgb* (+ at 1)) g (aref *ipu-rgb* (+ at 2)) b
                (aref *ipu-rgb* (+ at 3)) a)))))
  nil)

(defun ipu-rgb16-out (dte)
  "*IPU-RGB*'s pixels as 16 bits each into *IPU-OUT*, little-endian: R 0-4, G 5-9, B 10-14, bit 15 for alpha 40h;
   with DTE 1 each R, G and B has the dither added first, kept in 0-255"
  (declare (type (unsigned-byte 32) dte))
  (dotimes (i 16)
    (dotimes (j 16)
      (let* ((at (* 4 (+ (* 16 i) j)))
             (d (if (= dte 1) (aref *ipu-dither* (+ (* 4 (logand i 3)) (logand j 3))) 0))
             (r (max 0 (min 255 (+ (aref *ipu-rgb* at) d))))
             (g (max 0 (min 255 (+ (aref *ipu-rgb* (+ at 1)) d))))
             (b (max 0 (min 255 (+ (aref *ipu-rgb* (+ at 2)) d))))
             (v (logior (ash r -3) (ash (ash g -3) 5) (ash (ash b -3) 10)
                        (if (= (aref *ipu-rgb* (+ at 3)) #x40) #x8000 0))))
        (declare (type (signed-byte 32) at d r g b v))
        (setf (aref *ipu-out* (ash at -1)) (ldb (byte 8 0) v)
              (aref *ipu-out* (+ (ash at -1) 1)) (ldb (byte 8 8) v)))))
  nil)

(defun ipu-pixels-out ()
  "*IPU-RGB*'s pixels into *IPU-OUT* as the command's option bit 27 asks: 16 bits each (dithered with bit 26), or
   32 -> the quadwords they are"
  (if (logbitp 27 *ipu-cmd*)
      (progn (ipu-rgb16-out (ldb (byte 1 26) *ipu-cmd*))
             32)
      (progn (dotimes (k 1024) (setf (aref *ipu-out* k) (aref *ipu-rgb* k)))
             64)))

(defun ipu-indx4-out ()
  "*IPU-OUT*'s 16-bit pixels (IPU-RGB16-OUT's) as the index of SETVQ's colour nearest to each, by the sum of the
   squares of R's, G's and B's differences, the first of equal ones: 4 bits a pixel, two a byte, the left pixel's
   in the low bits, into *IPU-OUT*'s first 128 bytes. Byte K takes pixels 2K and 2K + 1, bytes 4K to 4K + 3,
   which no byte before it has been written over"
  (dotimes (k 128)
    (let ((two 0))
      (declare (type (unsigned-byte 32) two))
      (dotimes (h 2)
        (let* ((p (+ (* 2 k) h))
               (v (logior (aref *ipu-out* (* 2 p)) (ash (aref *ipu-out* (+ (* 2 p) 1)) 8)))
               (best 0) (least #x7FFFFFFF))
          (declare (type (unsigned-byte 32) p v best least))
          (dotimes (c 16)
            (let* ((w (logior (aref *ipu-vq* (* 2 c)) (ash (aref *ipu-vq* (+ (* 2 c) 1)) 8)))
                   (dr (- (ldb (byte 5 0) v) (ldb (byte 5 0) w)))
                   (dg (- (ldb (byte 5 5) v) (ldb (byte 5 5) w)))
                   (db (- (ldb (byte 5 10) v) (ldb (byte 5 10) w)))
                   (d (+ (* dr dr) (* dg dg) (* db db))))
              (declare (type (unsigned-byte 32) w) (type (signed-byte 32) dr dg db d))
              (when (< d least) (setq best c least d))))
          (setq two (logior two (ash best (* 4 h))))))
      (setf (aref *ipu-out* k) two)))
  nil)

(defun ipu-csc ()
  "CSC or PACK goes on from where it is -> T at its end, NIL while it waits (for the stream, or for channel 3)"
  (let ((pack (if (= (ldb (byte 4 28) *ipu-cmd*) 8) 1 0)))
    (declare (type (unsigned-byte 32) pack))
    (loop while (< *ipu-index* (ldb (byte 11 0) *ipu-cmd*)) do
      (when (= *ipu-step* 0)
        (if (= pack 1)
            (unless (ipu-take-bytes 4 1024) (return-from ipu-csc nil))
            (progn (unless (ipu-take-bytes 3 384) (return-from ipu-csc nil))
                   (ipu-csc-mb)))
        (setq *ipu-out-n* (if (and (= pack 1) (not (logbitp 27 *ipu-cmd*)))
                              (progn (ipu-rgb16-out (ldb (byte 1 26) *ipu-cmd*))
                                     (ipu-indx4-out)
                                     8)
                              (ipu-pixels-out))
              *ipu-out-at* 0 *ipu-step* 1))
      (ipu-out-drain)
      (unless (= *ipu-out-n* 0) (return-from ipu-csc nil))
      (setq *ipu-index* (+ *ipu-index* 1) *ipu-step* 0 *ipu-pos* 0)))
  t)

;;; ---- IDEC: a slice of intra macroblocks to RGB ---------------------------------------------------

(defun ipu-idec ()
  "IDEC goes on from where it is -> T at its end, NIL while it waits (for the stream, or for channel 3)"
  (loop
    (case *ipu-step*
      (0 ;; a macroblock is decoded once channel 3 can take it, as BDEC's
       (unless (and (logbitp 8 (d-chcr 3)) (> (d-qwc 3) 0) (= *ipu-out-n* 0)) (return-from ipu-idec nil))
       (setq *ipu-step* 1))
      (1 ;; its type (B.2: 1 intra, 01 intra with a quantiser step), with option's bit 24 a bit of its DCT type (1
         ;; field DCT), then with the type's step 5 bits of it
       (unless (ipu-fill 32) (return-from ipu-idec nil))
       (let* ((bits (ipu-bits32))
              (len (cond ((logbitp 31 bits) 1) ((logbitp 30 bits) 2) (t 0)))
              (dt (ldb (byte 1 24) *ipu-cmd*)))
         (declare (type (unsigned-byte 32) bits len dt))
         (when (= len 0)
           ;; no macroblock type of an I picture: ECD, and the command ends there
           (setq *ipu-ctrl* (logior *ipu-ctrl* #x4000))
           (return-from ipu-idec t))
         (setq *ipu-field* (if (= dt 1) (ldb (byte 1 (- 31 len)) bits) 0))
         (when (= len 2) (setq *ipu-qs* (ipu-qscale (ldb (byte 5 (- 27 len dt)) bits))))
         (ipu-advance (+ len dt (if (= len 2) 5 0)))
         (setq *ipu-block* 0 *ipu-blk-on* 0 *ipu-step* 2)))
      (2 ;; its blocks, as 8-bit samples to RGB; SGN, option's bit 25, takes 128 from each R, G and B, modulo 256
       (unless (ipu-blocks 1) (return-from ipu-idec nil))
       (dotimes (k 384) (setf (aref *ipu-mb8* k) (aref *ipu-mb* k)))
       (ipu-csc-mb)
       (when (logbitp 25 *ipu-cmd*)
         (dotimes (k 256)
           (dotimes (c 3) (setf (aref *ipu-rgb* (+ (* 4 k) c)) (logxor (aref *ipu-rgb* (+ (* 4 k) c)) #x80)))))
       (setq *ipu-out-n* (ipu-pixels-out) *ipu-out-at* 0 *ipu-step* 3))
      (3 (ipu-out-drain)
         (unless (= *ipu-out-n* 0) (return-from ipu-idec nil))
         (setq *ipu-step* 6))
      (6 ;; the next macroblock's address increment: on to it, the DC predictors reset when it skips any; at a code of
         ;; none the slice ends
       (unless (ipu-fill 32) (return-from ipu-idec nil))
       (let ((f (ipu-vlc *ipu-mbai* 33)) (code (ldb (byte 11 21) (ipu-bits32))))
         (declare (type (unsigned-byte 32) f code))
         (cond ((/= f 0)
                (ipu-advance (logand f 255))
                (when (> (ash f -8) 1) (ipu-dc-reset))
                (setq *ipu-step* 0))
               ((= code 8) (ipu-advance 11) (ipu-dc-reset))        ; the escape, 33 more
               ((= code 15) (ipu-advance 11))                      ; MPEG-1's stuffing
               (t (setq *ipu-step* 4)))))
      (t (return-from ipu-idec (ipu-slice-end))))))

;;; ---- commands --------------------------------------------------------------------------------------

(defun ipu-work ()
  "the command that runs goes on with what the stream holds: at its end the unit is free and INTC line 8 is
   raised; short of data it waits"
  (when (= *ipu-busy* 0) (return-from ipu-work nil))
  (let ((code (ldb (byte 4 28) *ipu-cmd*)))
    (declare (type (unsigned-byte 32) code))
    (case code
      (1 (unless (ipu-idec) (return-from ipu-work nil)))
      (2 (unless (ipu-bdec) (return-from ipu-work nil)))
      (3 ;; the code needs 32 bits in the buffer, and after it IPU_TOP's 32 ([PCSX2] ipuVDEC)
         (when (= *ipu-pos* 0)
           (unless (ipu-fill 32) (return-from ipu-work nil))
           (setq *ipu-data* (ipu-vdec) *ipu-pos* 1)
           (when (= *ipu-data* 0) (setq *ipu-ctrl* (logior *ipu-ctrl* #x4000))))    ; ECD
         (unless (ipu-fill 32) (return-from ipu-work nil))
         (setq *ipu-wait* 0))
      (4 (unless (ipu-fill 32) (return-from ipu-work nil))
         (setq *ipu-data* (ipu-bits32) *ipu-wait* 0))
      (5 (unless (ipu-take-bytes (ldb (byte 1 27) *ipu-cmd*) 64) (return-from ipu-work nil)))
      (6 (unless (ipu-take-bytes 2 32) (return-from ipu-work nil)))
      ((7 8) (unless (ipu-csc) (return-from ipu-work nil)))
      (t (unless (logbitp code *ipu-said*)
           (setq *ipu-said* (logior *ipu-said* (ash 1 code)))
           (say 0 "ipu: IPU_CMD " (hex *ipu-cmd* 8) " has code " (udec code) ", which is no command (they are 0 to 9): "
                "the unit stays busy (said once for this code)"))
         (return-from ipu-work nil))))
  (setq *ipu-busy* 0)
  (intc-raise +ipu-line+)
  nil)

(defun ipu-cmd-write (v)
  "a write of IPU_CMD"
  (declare (type (unsigned-byte 32) v))
  (let ((code (ldb (byte 4 28) v)))
    (declare (type (unsigned-byte 32) code))
    (setq *ipu-ctrl* (logand *ipu-ctrl* (lognot #xC000)) *ipu-cmd* v *ipu-wait* 0 *ipu-pos* 0)   ; ECD and SCD clear
    (case code
      (0 (setq *ipu-ifc* 0 *ipu-fifo-at* 0 *ipu-fp* 0 *ipu-bp* (logand v #x7F) *ipu-busy* 0 *ipu-request* 1)
         (ipu-fifo-fill)
         (intc-raise +ipu-line+))
      (9 (setq *ipu-th* (logand v #x01FF01FF) *ipu-busy* 0)
         (intc-raise +ipu-line+))
      (t (when (<= code 5) (ipu-advance (logand v #x3F)))
         (when (or (= code 3) (= code 4)) (setq *ipu-wait* 1))
         (when (= code 2)
           ;; BDEC: the quantiser scale of its step, the DC predictors with its bit 26, an empty macroblock; an
           ;; intra one has its six blocks
           (setq *ipu-qs* (ipu-qscale (ldb (byte 5 16) v)) *ipu-field* (ldb (byte 1 25) v)
                 *ipu-step* 0 *ipu-block* 0 *ipu-coef* 0 *ipu-blk-on* 0 *ipu-cbp* (if (logbitp 27 v) #x3F 0))
           (setq *ipu-ctrl* (logand *ipu-ctrl* (lognot #x4000)))
           (when (logbitp 26 v) (ipu-dc-reset))
           (dotimes (k 384) (setf (aref *ipu-mb* k) 0)))
         (when (= code 1)
           ;; IDEC: the first quantiser step, the DC predictors reset, every macroblock's six blocks
           (setq *ipu-qs* (ipu-qscale (ldb (byte 5 16) v)) *ipu-step* 0 *ipu-cbp* #x3F)
           (ipu-dc-reset))
         (when (or (= code 7) (= code 8)) (setq *ipu-step* 0 *ipu-index* 0))
         (setq *ipu-busy* 1)
         (ipu-work))))
  nil)

(defun ipu-soft-reset ()
  "IPU_CTRL's RST: the FIFO, the buffer and the command gone, the EE's bits of IPU_CTRL kept as [PCSX2] keeps
   them (and 07F33F00h); INTC line 8 is raised"
  (setq *ipu-ifc* 0 *ipu-fifo-at* 0 *ipu-fp* 0 *ipu-bp* 0 *ipu-request* 1 *ipu-th* 0
        *ipu-ctrl* (logand *ipu-ctrl* #x07F33F00) *ipu-cmd* #xFFFFFFFF *ipu-data* 0 *ipu-busy* 0 *ipu-wait* 0
        *ipu-cbp* 0 *ipu-out-n* 0 *ipu-out-at* 0 *ipu-step* 0)
  (intc-raise +ipu-line+)
  nil)

;;; ---- the registers ----------------------------------------------------------------------------------

(defun ipu-read32 (p)
  "a 32-bit read at physical P, 10002000h-100020FFh"
  (declare (type (unsigned-byte 32) p))
  (case (logand p #xFF)
    (#x00 (let ((code (ldb (byte 4 28) *ipu-cmd*)))
            ;; no FDEC or VDEC: the stream's next 32 bits, when it has them
            (when (and (or (= *ipu-cmd* #xFFFFFFFF) (and (/= code 3) (/= code 4))) (ipu-fill 32))
              (setq *ipu-data* (ipu-bits32))))
          *ipu-data*)
    (#x04 (ash *ipu-wait* 31))
    (#x10 (logior (logand *ipu-ctrl* #x47F3C000) *ipu-ifc* (ash (min *ipu-out-n* 8) 4) (ash *ipu-cbp* 8)
                  (ash *ipu-busy* 31)))
    (#x20 (logior (logand *ipu-bp* #x7F) (ash *ipu-ifc* 8) (ash *ipu-fp* 16)))
    (#x30 (if (ipu-fill 32) (ipu-bits32) 0))
    (#x34 (if (ipu-fill 32) 0 #x80000000))
    (t 0)))

(defun ipu-write32 (p v)
  "a 32-bit write at physical P, 10002000h-100020FFh"
  (declare (type (unsigned-byte 32) p v))
  (case (logand p #xFF)
    (#x00 (ipu-cmd-write v))
    (#x10 (setq *ipu-ctrl* (logior (logand v #x47F30000) (logand *ipu-ctrl* #xC000)))
          (when (= (ldb (byte 2 16) *ipu-ctrl*) 3)
            (say 0 "ipu: IPU_CTRL's IDP 3 is no intra DC precision: it is 1 (9 bits), and 3 was given")
            (setq *ipu-ctrl* (dpb 1 (byte 2 16) *ipu-ctrl*)))
          (when (logbitp 30 v) (ipu-soft-reset)))
    (t nil))
  nil)

(defun ipu-fifo-write (lo hi)
  "the EE's write of a quadword to the input FIFO (10007010h): dropped when the FIFO is full"
  (declare (type (unsigned-byte 64) lo hi))
  (when (< *ipu-ifc* 8)
    (let ((to (* 16 (logand (+ *ipu-fifo-at* *ipu-ifc*) 7))))
      (declare (type (unsigned-byte 32) to))
      (dotimes (k 8)
        (setf (aref *ipu-fifo* (+ to k)) (ldb (byte 8 (* 8 k)) lo)
              (aref *ipu-fifo* (+ to 8 k)) (ldb (byte 8 (* 8 k)) hi))))
    (setq *ipu-ifc* (+ *ipu-ifc* 1))
    (when (= *ipu-ifc* 8) (setq *ipu-request* 0))
    (ipu-work))
  nil)

(defun ipu-dma-out-start ()
  "the fromIPU channel was started: what waits leaves, and a command that waited for it goes on"
  (ipu-out-drain)
  (ipu-work)
  nil)

(defun ipu-dma-start ()
  "the toIPU channel was started (its STR written, or the DMAC let it go): in normal mode, or in a chain taken up
   again at a tag that ends it, it ends with the quadwords it has; the FIFO takes what it asks for, and a command
   that waited goes on"
  (let ((chcr (d-chcr 4)))
    (declare (type (unsigned-byte 32) chcr))
    (setq *ipu-dma-end*
          (cond ((/= (ldb (byte 2 2) chcr) 1) 1)
                ((= (d-qwc 4) 0) 0)
                ((or (= (ldb (byte 3 28) chcr) 0) (= (ldb (byte 3 28) chcr) 7)) 1)
                ((and (logbitp 31 chcr) (logbitp 7 chcr)) 1)
                (t 0))
          *ipu-dma-on* 1))
  (ipu-fifo-fill)
  (ipu-work)
  nil)

(defun ipu-dma-chcr-write ()
  "the EE wrote the toIPU channel's CHCR: the channel moves nothing until the DMAC starts it"
  (setq *ipu-dma-on* 0)
  nil)
