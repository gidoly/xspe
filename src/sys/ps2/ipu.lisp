;;;; ipu.lisp - the EE's IPU, the image processing unit at 10002000h: registers, input FIFO, bit stream and MPEG-1/2 decode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PS2TEK] "Image Processing Unit (IPU)" and [PCSX2] pcsx2/IPU (IPU.cpp, IPU.h, IPU_Fifo.cpp, IPUdma.cpp).
;;;; Registers:
;;;;   10002000h IPU_CMD   write: command (code 28-31, option 0-27); read: FDEC/VDEC result (bit 63 while
;;;;                       waiting), or next 32 stream bits with no FDEC/VDEC ([PS2TEK])
;;;;   10002010h IPU_CTRL  IFC 0-3, OFC 4-7, CBP 8-13, ECD 14, SCD 15, IDP 16-17, AS 20, IVF 21, QST 22,
;;;;                       MP1 23, PCT 24-26, RST 30 (soft reset), BUSY 31
;;;;   10002020h IPU_BP    BP 0-6 (bit offset in quadword), IFC 8-11, FP 16-17 (quadwords in 2-qw buffer)
;;;;   10002030h IPU_TOP   next 32 stream bits, bit 63 while fewer are buffered
;;;;   10007010h           input FIFO (8 quadwords), fed by EE writes or DMA channel 4 (toIPU)
;;;; Channel 4 moves a quadword at a time once started by the DMAC and stops when the FIFO fills (keeping MADR,
;;;; QWC and TADR at what moved, for IPU_BP). A CHCR write holds the channel until the DMAC starts it, and its
;;;; end condition is recomputed then from the channel's live registers.
;;;;
;;;; Commands (0 BCLR, 1 IDEC, 2 BDEC, 3 VDEC, 4 FDEC, 5 SETIQ, 6 SETVQ, 7 CSC, 8 PACK, 9 SETTH) are
;;;; DEFCOMMANDS instructions whose helpers are DEFUN-IN-PLACE so tools read their semantics whole. A command
;;;; ends at once when the stream holds what it needs, else stays busy until channel 4 or the FIFO brings it,
;;;; raising INTC line 8 at its end. Codes 10-15 are logged once and keep the unit busy.
;;;;
;;;; ISO/IEC 13818-2 Annex B VLC tables (B.1, B.3, B.4, B.9, B.10, B.12-B.15; checked against [PCSX2]
;;;; mpeg2_vlc.h) compile at build time into prefix-free-verified O(1) 1- or 2-level lookup tables. Zigzag
;;;; scan (Fig. 7-2), non-linear quantiser scale (Table 7-6) and 4x4 Bayer dither ([PCSX2] IPUdither.cpp) are
;;;; derived at build time. BDEC follows [PCSX2] IPU.cpp/IPU_MultiISA.cpp (no mismatch control, 7.4.4); CSC
;;;; and PACK follow [PCSX2] yuv2rgb_reference (BT.601 integer steps) and ipu_dither_reference; IDEC follows
;;;; [PCSX2] mpeg2sliceIDEC with [PLAY] CIDECCommand (step code as BDEC's, PCT kept as set). Output goes by
;;;; DMA channel 3 (OFC capped at 8); EE reads of 10007000h and command timing are not described.

(in-package :sys.ps2)

(defconstant +ipu-line+ 8)

(declaim (type (simple-array (unsigned-byte 8) (128)) *ipu-fifo*)
         (type (simple-array (unsigned-byte 8) (32)) *ipu-buf*)
         (type (simple-array (unsigned-byte 8) (64)) *ipu-iq* *ipu-niq*)
         (type (simple-array (unsigned-byte 8) (32)) *ipu-vq*)
         (type (simple-array (signed-byte 32) (64)) *ipu-blk*)
         (type (simple-array (signed-byte 32) (3)) *ipu-dc*)
         (type (simple-array (unsigned-byte 16) (384)) *ipu-mb*)
         (type (simple-array (unsigned-byte 8) (384)) *ipu-mb8*)
         (type (simple-array (unsigned-byte 8) (1024)) *ipu-rgb* *ipu-out*)
         (type (unsigned-byte 32) *ipu-cmd* *ipu-data* *ipu-th* *ipu-ifc* *ipu-fifo-at* *ipu-fp* *ipu-bp*
               *ipu-busy* *ipu-wait* *ipu-request* *ipu-dma-on* *ipu-dma-end* *ipu-said* *ipu-pos* *ipu-index*
               *ipu-step* *ipu-block* *ipu-coef* *ipu-blk-on* *ipu-cbp* *ipu-qs* *ipu-field*
               *ipu-out-n* *ipu-out-at*))
(defparameter *ipu-fifo* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)) ; 8 quadwords, a ring
(defparameter *ipu-buf* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))   ; the two being read
(defparameter *ipu-iq* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))    ; SETIQ's intra matrix
(defparameter *ipu-niq* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))   ; and non-intra one
(defparameter *ipu-vq* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))    ; SETVQ's 16 colours
(defparameter *ipu-blk* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))    ; a block, row by row
(defparameter *ipu-dc* (make-array 3 :element-type '(signed-byte 32) :initial-element 0))      ; the DC predictors
(defparameter *ipu-mb* (make-array 384 :element-type '(unsigned-byte 16) :initial-element 0))  ; Y 16 x 16, Cb, Cr
(defparameter *ipu-mb8* (make-array 384 :element-type '(unsigned-byte 8) :initial-element 0))  ; 8-bit Y, Cb, Cr (CSC)
(defparameter *ipu-rgb* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)) ; R G B A, row by row
(defparameter *ipu-out* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)) ; the output's bytes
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
(defparameter *ipu-pos* 0)              ; bytes taken so far (SETIQ, SETVQ, CSC, PACK)
(defparameter *ipu-index* 0)            ; macroblocks CSC or PACK has done
(defparameter *ipu-step* 0)             ; BDEC: 0 stream, 1 ch3, 2 blocks, 3 out, 4 start code, 5 TOP;
                                        ; CSC/PACK: 0 stream, 1 out; IDEC: 0 ch3, 1 type, 2 blocks, 3 out, 6 mbai, 4..5
(defparameter *ipu-block* 0)            ; the block it is at, 0-5; 6 after the last
(defparameter *ipu-coef* 0)             ; the place in the scan it is at
(defparameter *ipu-blk-on* 0)           ; bit 0: block begun (DC/cleared); bit 1: coded macroblock CBP read
(defparameter *ipu-cbp* 0)              ; the coded block pattern
(defparameter *ipu-qs* 0)               ; the quantiser scale
(defparameter *ipu-field* 0)            ; field DCT for the macroblock: BDEC bit 25, IDEC DCT type
(defparameter *ipu-out-n* 0)            ; quadwords of *IPU-OUT* still to leave
(defparameter *ipu-out-at* 0)           ; the next one

(defdevice ipu :size #x100)
(defdevreg ipu cmd      #x00 :place *ipu-cmd* :read (ipu-cmd-read) :read-acts t :write ((ipu-cmd-write v)))
(defdevreg ipu cmd-busy #x04 :access :ro :read (ash *ipu-wait* 31))
;; what the EE sets, ECD and SCD (device-only), RST (:act), and the unit's live counts/busy (:is)
(defdevreg ipu ctrl     #x10 :var *ipu-ctrl*
  :fields ((ifc 0 4 :is *ipu-ifc*) (ofc 4 4 :is (min *ipu-out-n* 8)) (cbp 8 6 :is *ipu-cbp*)
           (ecd 14 1 :ro) (scd 15 1 :ro) (idp 16 2) (as 20) (ivf 21) (qst 22) (mp1 23) (pct 24 3)
           (rst 30 1 :act ((ipu-soft-reset))) (busy 31 1 :is *ipu-busy*))
  :write ((when (= (devfield ipu ctrl idp) 3)
            (say 0 "ipu: IPU_CTRL's IDP 3 is no intra DC precision: it is 1 (9 bits), and 3 was given")
            (set-devfield ipu ctrl idp 1))))
(defdevreg ipu bp       #x20 :access :ro
  :fields ((bp 0 7 :is (logand *ipu-bp* #x7F)) (ifc 8 4 :is *ipu-ifc*) (fp 16 2 :is *ipu-fp*)))
(defdevreg ipu top      #x30 :access :ro :read (if (ipu-fill 32) (ipu-bits32) 0) :read-acts t)
(defdevreg ipu top-busy #x34 :access :ro :read (if (ipu-fill 32) 0 #x80000000) :read-acts t)
(define-device-access ipu :read ipu-read32 :write ipu-write32)

(defun ipu-reset ()
  "the unit as the machine starts it"
  (setq *ipu-ctrl* 0 *ipu-cmd* #xFFFFFFFF *ipu-data* 0 *ipu-th* 0 *ipu-ifc* 0 *ipu-fifo-at* 0 *ipu-fp* 0 *ipu-bp* 0
        *ipu-busy* 0 *ipu-wait* 0 *ipu-request* 1 *ipu-dma-on* 0 *ipu-dma-end* 0 *ipu-said* 0 *ipu-pos* 0 *ipu-index* 0
        *ipu-step* 0 *ipu-block* 0 *ipu-coef* 0 *ipu-blk-on* 0 *ipu-cbp* 0 *ipu-qs* 0 *ipu-field* 0
        *ipu-out-n* 0 *ipu-out-at* 0)
  (dotimes (k 3) (setf (aref *ipu-dc* k) 0))
  (dotimes (k 64) (setf (aref *ipu-iq* k) 0 (aref *ipu-niq* k) 0))
  (dotimes (k 32) (setf (aref *ipu-vq* k) 0))
  nil)

;;; ---- build-time table compilers (VLC prefix LUTs, scan orders, quantiser scale, Bayer dither) ------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ipu-vlc-expand (spec)
    "Expand VLC rows: (len code val), (len code run lvl), (:down len hi lo n),
     (:down-lvl len hi run hi-lvl n), or (:down-run len hi hi-run lvl n)."
    (loop for r in spec
          append (case (first r)
                   (:down (destructuring-bind (l hi lo n) (rest r)
                            (loop for k below n collect (list l (- hi k) (+ lo k)))))
                   (:down-lvl (destructuring-bind (l hi run hi-lvl n) (rest r)
                                (loop for k below n collect (list l (+ (- hi n -1) k) (logior (- hi-lvl k) (ash run 8))))))
                   (:down-run (destructuring-bind (l hi hi-run lvl n) (rest r)
                                (loop for k below n collect (list l (+ (- hi n -1) k) (logior lvl (ash (- hi-run k) 8))))))
                   (t (list (if (= (length r) 4)
                                (list (first r) (second r) (logior (fourth r) (ash (third r) 8)))
                                r))))))

  (defun ipu-vlc-compile (name rows pbits)
    "Compile prefix-free VLC ROWS ((len code payload) ...) into a 1- or 2-level O(1) u32 LUT.
     Entry: 0 = miss; bit 31 = 0 -> len(0..4)|payload(8..30); bit 31 = 1 -> sbits(0..4)|sub-base(8..30)."
    (let ((pri (make-array (ash 1 pbits) :initial-element 0)) (buckets (make-hash-table :test 'eql)) (sub nil))
      (flet ((fill-span (arr code len width entry)
               (let ((lo (ash code (- width len))))
                 (dotimes (j (ash 1 (- width len)))
                   (when (/= (aref arr (+ lo j)) 0) (error "ipu-vlc ~S: prefix conflict" name))
                   (setf (aref arr (+ lo j)) entry)))))
        (dolist (r rows)
          (destructuring-bind (len code val) r
            (unless (and (<= 1 len 16) (<= 0 code (1- (ash 1 len)))) (error "ipu-vlc ~S: bad ~S" name r))
            (let ((entry (logior len (ash val 8))))
              (if (<= len pbits)
                  (fill-span pri code len pbits entry)
                  (let* ((rest (- len pbits)) (pref (ash code (- rest))))
                    (when (and (/= (aref pri pref) 0) (not (logbitp 31 (aref pri pref))))
                      (error "ipu-vlc ~S: short/long prefix conflict at ~S" name r))
                    (push (list rest (ldb (byte rest 0) code) entry) (gethash pref buckets)))))))
        (dolist (pref (sort (loop for k being the hash-keys of buckets collect k) #'<))
          (let* ((items (gethash pref buckets)) (sb (reduce #'max items :key #'first))
                 (blk (make-array (ash 1 sb) :initial-element 0)))
            (dolist (it items) (fill-span blk (second it) (first it) sb (third it)))
            (setf (aref pri pref) (logior #x80000000 sb (ash (length sub) 8))
                  sub (nconc sub (coerce blk 'list))))))
      (values (coerce pri 'list) sub)))

  (defun ipu-dc-spec (chroma-p)
    "ISO/IEC 13818-2 Annex B.12 (luma) / B.13 (chroma) DC difference size codes."
    (if chroma-p
        (append '((2 0 0) (2 1 1) (2 2 2)) (loop for k from 3 to 10 collect (list k (- (ash 1 k) 2) k)) '((10 1023 11)))
        (append '((2 0 1) (2 1 2) (3 4 0) (3 5 3) (3 6 4))
                (loop for k from 4 to 9 collect (list k (- (ash 1 k) 2) (+ k 1))) '((9 511 11)))))

  ;; ISO/IEC 13818-2 Annex B.14 / B.15 shared length 12..16 tail (68 identical entries)
  (defparameter *ipu-dct-tail-spec*
    '((12 16 0 11) (12 17 8 2) (12 18 4 3) (12 19 0 10) (12 20 2 4) (12 21 7 2) (12 22 21 1) (12 23 20 1)
      (12 24 0 9) (12 25 19 1) (12 26 18 1) (12 27 1 5) (12 28 3 3) (12 29 0 8) (12 30 6 2) (12 31 17 1)
      (13 16 10 2) (13 17 9 2) (13 18 5 3) (13 19 3 4) (13 20 2 5) (13 21 1 7) (13 22 1 6)
      (:down-lvl 13 26 0 15 4) (:down-run 13 31 26 1 5) (:down-lvl 14 31 0 31 16)
      (:down-lvl 15 24 0 40 9) (:down-lvl 15 31 1 14 7)
      (:down-lvl 16 19 1 18 4) (16 20 6 3) (:down-run 16 26 16 2 6) (:down-run 16 31 31 1 5))))

(defmacro define-ipu-vlc (name pbits spec-form doc)
  "Compile MPEG-2 VLC SPEC-FORM into a static 1- or 2-level O(1) LUT + DEFUN-IN-PLACE decoder."
  (let ((pri-sym (intern (format nil "*~A-PRI*" (symbol-name name))))
        (sub-sym (intern (format nil "*~A-SUB*" (symbol-name name)))))
    (multiple-value-bind (pri sub) (ipu-vlc-compile name (ipu-vlc-expand (eval spec-form)) pbits)
      `(progn
         (declaim (type (simple-array (unsigned-byte 32) (,(length pri))) ,pri-sym)
                  ,@(when sub `((type (simple-array (unsigned-byte 32) (,(length sub))) ,sub-sym))))
         (defparameter ,pri-sym (make-array ,(length pri) :element-type '(unsigned-byte 32) :initial-contents ',pri))
         ,@(when sub `((defparameter ,sub-sym
                         (make-array ,(length sub) :element-type '(unsigned-byte 32) :initial-contents ',sub))))
         (defun-in-place ,name (bits) ,doc (declare (type (unsigned-byte 32) bits))
           ,(if sub
                `(let ((e (aref ,pri-sym (ldb (byte ,pbits ,(- 32 pbits)) bits))))
                   (declare (type (unsigned-byte 32) e))
                   (if (logbitp 31 e)
                       (let ((sb (ldb (byte 5 0) e)) (base (ldb (byte 23 8) e)))
                         (declare (type (unsigned-byte 32) sb base))
                         (aref ,sub-sym (+ base (ldb (byte sb (- ,(- 32 pbits) sb)) bits))))
                       e))
                `(aref ,pri-sym (ldb (byte ,pbits ,(- 32 pbits)) bits))))))))

(defmacro define-ipu-const-array (name elem-type form doc)
  "Evaluate FORM at compile time into a static array NAME."
  (let ((vals (eval form)))
    `(progn (declaim (type (simple-array ,elem-type (,(length vals))) ,name))
            (defparameter ,name (make-array ,(length vals) :element-type ',elem-type :initial-contents ',vals) ,doc))))

;;; ---- DMA channel 4, a quadword at a time ---------------------------------------------------------

(defun-in-place ipu-dma-finish ()
  "the toIPU channel has moved all it had: STR clears, its CIS is set"
  (declare)
  (setq *ipu-dma-on* 0)
  (setf (d-chcr 4) (logand (d-chcr 4) (lognot #x100)))
  (setf (d-stat) (logior (d-stat) (ash 1 4)))
  (dmac-cpcond0)
  nil)

;;; the toIPU channel's source chain tags, by ID
(defcommands ipu-tag :width 32 :with ((addr u32) (after u32) (qwc u32) (asp u32))
  :doc "a DMA source chain tag's ID, bits 28 to 30 of its first word")
(definsn ipu-tag refe "- 000 ----------------------------" (:doc "the data at ADDR, and the chain ends")
  (setf (d-madr 4) addr (d-tadr 4) after)
  (setq *ipu-dma-end* 1))
(definsn ipu-tag cnt "- 001 ----------------------------" (:doc "the data after the tag; TADR follows MADR as the data goes")
  (setf (d-madr 4) after (d-tadr 4) after))
(definsn ipu-tag next "- 010 ----------------------------" (:doc "the data after the tag, the next tag at ADDR")
  (setf (d-madr 4) after (d-tadr 4) addr))
(definsn ipu-tag ref "- 011 ----------------------------" (:doc "the data at ADDR, the next tag after this one")
  (setf (d-madr 4) addr (d-tadr 4) after))
(definsn ipu-tag refs "- 100 ----------------------------" (:doc "as REF")
  (setf (d-madr 4) addr (d-tadr 4) after))
(definsn ipu-tag call "- 101 ----------------------------" (:doc "the data after the tag, then the chain at ADDR, the place kept")
  (setf (d-madr 4) after)
  (if (>= asp 2)
      (setq *ipu-dma-end* 1)
      (setf (dreg 4 (+ #x40 (* #x10 asp))) (wrap 32 (+ after (* 16 qwc)))
            (d-chcr 4) (dpb (+ asp 1) (byte 2 4) (d-chcr 4))
            (d-tadr 4) addr)))
(definsn ipu-tag ret "- 110 ----------------------------" (:doc "the data after the tag, then back to the kept place")
  (setf (d-madr 4) after)
  (if (= asp 0)
      (setq *ipu-dma-end* 1)
      (setf (d-chcr 4) (dpb (- asp 1) (byte 2 4) (d-chcr 4))
            (d-tadr 4) (dreg 4 (+ #x40 (* #x10 (- asp 1)))))))
(definsn ipu-tag end "- 111 ----------------------------" (:doc "the data after the tag, and the chain ends")
  (setf (d-madr 4) after)
  (setq *ipu-dma-end* 1))
(define-commands ipu-tag :run ipu-tag-command)

(defun-in-place ipu-dma-tag ()
  "the channel's next source chain tag, at TADR: MADR, QWC and TADR as the tag says, CHCR's TAG -> nil"
  (declare)
  (let* ((tadr (d-tadr 4)) (f (dma-flat tadr)) (lo (qword-lo f))
         (qwc (ldb (byte 16 0) lo)) (addr (ldb (byte 32 32) lo))
         (after (wrap 32 (+ tadr 16))) (asp (ldb (byte 2 4) (d-chcr 4))))
    (declare (type (unsigned-byte 32) tadr f qwc addr after asp) (type (unsigned-byte 64) lo))
    (setf (d-chcr 4) (dpb (ldb (byte 16 16) lo) (byte 16 16) (d-chcr 4)) (d-qwc 4) qwc)
    (ipu-tag-command addr after qwc asp (ldb (byte 32 0) lo))
    (when (and (logbitp 31 lo) (logbitp 7 (d-chcr 4)))   ; IRQ with TIE: the chain stops after this tag's data
      (setq *ipu-dma-end* 1)))
  nil)

(defun-in-place ipu-dma-qword ()
  "the channel's next quadword into the input FIFO, which has room -> 1, or 0 when the channel has none to give"
  (declare)
  (block ipu-dma-qword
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
      (when (and (= (ldb (byte 3 28) (d-chcr 4)) 1) (= (ldb (byte 2 2) (d-chcr 4)) 1))
        (setf (d-tadr 4) (d-madr 4)))                   ; a cnt tag's TADR follows where its data has got to
      (setq *ipu-ifc* (+ *ipu-ifc* 1) *dma-qwords* (+ *dma-qwords* 1)))
    (when (and (= (d-qwc 4) 0) (= *ipu-dma-end* 1))
      (ipu-dma-finish))
    1))

(defun-in-place ipu-fifo-fill ()
  "while the FIFO asks for data and has room: the channel's quadwords; full, it asks no more"
  (declare)
  (loop while (and (= *ipu-request* 1) (< *ipu-ifc* 8) (= (ipu-dma-qword) 1)))
  (when (= *ipu-ifc* 8) (setq *ipu-request* 0))
  nil)

(defun-in-place ipu-fifo-read (slot)
  "the FIFO's oldest quadword into the buffer's SLOT (0 or 1) -> 1, or 0 when the FIFO is empty. With one
   quadword or none it asks the channel for more first"
  (declare (type (unsigned-byte 32) slot))
  (block ipu-fifo-read
    (when (<= *ipu-ifc* 1)
      (setq *ipu-request* 1)
      (ipu-fifo-fill)
      (when (= *ipu-ifc* 0) (return-from ipu-fifo-read 0)))
    (dotimes (k 16) (setf (aref *ipu-buf* (+ (* 16 slot) k)) (aref *ipu-fifo* (+ (* 16 *ipu-fifo-at*) k))))
    (setq *ipu-fifo-at* (logand (+ *ipu-fifo-at* 1) 7) *ipu-ifc* (- *ipu-ifc* 1))
    1))

;;; ---- the bit stream ------------------------------------------------------------------------------

(defun-in-place ipu-fill (bits)
  "the buffer holds BITS more bits from the position -> T, or NIL when the stream does not have them yet"
  (declare (type (unsigned-byte 32) bits))
  (block ipu-fill
    (loop while (< (* 128 *ipu-fp*) (+ *ipu-bp* bits)) do
      (when (= (ipu-fifo-read *ipu-fp*) 0) (return-from ipu-fill nil))
      (setq *ipu-fp* (+ *ipu-fp* 1)))
    t))

(defun-in-place ipu-advance (bits)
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

(defun-in-place ipu-bits32 ()
  "the 32 bits at the position, the first the most significant; the buffer holds them (IPU-FILL 32)"
  (declare)
  (let* ((at (ash *ipu-bp* -3)) (shift (logand *ipu-bp* 7))
         (v (logior (ash (aref *ipu-buf* at) 32) (ash (aref *ipu-buf* (+ at 1)) 24) (ash (aref *ipu-buf* (+ at 2)) 16)
                    (ash (aref *ipu-buf* (+ at 3)) 8) (aref *ipu-buf* (logand (+ at 4) 31)))))
    (declare (type (unsigned-byte 32) at shift) (type (unsigned-byte 64) v))
    (ldb (byte 32 (- 8 shift)) v)))

(defun-in-place ipu-bits8 ()
  "the 8 bits at the position; the buffer holds them (IPU-FILL 8)"
  (declare)
  (let* ((at (ash *ipu-bp* -3)) (shift (logand *ipu-bp* 7)))
    (declare (type (unsigned-byte 32) at shift))
    (ldb (byte 8 (- 8 shift)) (logior (ash (aref *ipu-buf* at) 8) (aref *ipu-buf* (logand (+ at 1) 31))))))

(defmacro ipu-take-bytes (dst n)
  "Take bytes from the stream into array DST until *IPU-POS* reaches N -> T, or NIL if the stream ran short."
  `(block ipu-take-bytes
     (loop while (< *ipu-pos* ,n) do
       (unless (ipu-fill 8) (return-from ipu-take-bytes nil))
       (setf (aref ,dst *ipu-pos*) (ipu-bits8))
       (ipu-advance 8)
       (setq *ipu-pos* (+ *ipu-pos* 1)))
     t))

;;; ---- VDEC's codes (ISO/IEC 13818-2 Annex B.1, B.3, B.4, B.10) ------------------------------------

(define-ipu-vlc ipu-vlc-mbai 8
  '((1 1 1) (3 3 2) (3 2 3) (4 3 4) (4 2 5) (5 3 6) (5 2 7) (7 7 8) (7 6 9)
    (:down 8 11 10 6) (:down 10 23 16 6) (:down 11 35 22 12))
  "ISO/IEC 13818-2 B.1: macroblock address increment (1..33).")

(define-ipu-vlc ipu-vlc-mb-p 6
  '((1 1 10) (2 1 2) (3 1 8) (5 3 1) (5 2 26) (5 1 18) (6 1 17))
  "ISO/IEC 13818-2 B.3: P-picture macroblock types (1 intra, 2 pattern, 8 fwd, 16 quant).")

(define-ipu-vlc ipu-vlc-mb-b 6
  '((2 2 12) (2 3 14) (3 2 4) (3 3 6) (4 2 8) (4 3 10) (5 3 1) (5 2 30) (6 3 26) (6 2 22) (6 1 17))
  "ISO/IEC 13818-2 B.4: B-picture macroblock types (4 bwd).")

(define-ipu-vlc ipu-vlc-mv 7
  '((2 1 1) (3 1 2) (4 1 3) (6 3 4) (:down 7 5 5 3) (:down 9 11 8 3) (:down 10 17 11 6))
  "ISO/IEC 13818-2 B.10: motion code magnitudes (1..16).")

;; VDEC's four tables -> IPU_CMD's read; the position is past the code, the buffer holding 32 bits
(defun-in-place ipu-vdec-increment ()
  "the macroblock address increment: 1 to 33 as its value, the escape 35, MPEG-1's stuffing 34"
  (declare)
  (let* ((bits (ipu-bits32)) (f (ipu-vlc-mbai bits)))
    (declare (type (unsigned-byte 32) bits f))
    (cond ((/= f 0)
           (let ((len (ldb (byte 5 0) f)))
             (declare (type (unsigned-byte 32) len))
             (ipu-advance len)
             (logior (ldb (byte 8 8) f) (ash len 16))))
          ((= (ldb (byte 11 21) bits) 8) (ipu-advance 11) #xB0023)
          ((and (= (ldb (byte 11 21) bits) 15) (= (devfield ipu ctrl mp1) 1)) (ipu-advance 11) #xB0022)
          (t 0))))

(defun-in-place ipu-vdec-type ()
  "the macroblock type of the picture type (0 as an I picture's): its modes, with frame motion (128) for a type
   with motion; [PCSX2] GetMacroblockModes gives the code's length in bits 16-31 for a B picture's alone, and so
   does this"
  (declare)
  (let ((bits (ipu-bits32)) (pct (devfield ipu ctrl pct)))
    (declare (type (unsigned-byte 32) bits pct))
    (case (if (= pct 0) 1 pct)
      (1 (cond ((logbitp 31 bits) (ipu-advance 1) 1)
               ((logbitp 30 bits) (ipu-advance 2) 17)
               (t 0)))
      (2 (let ((f (ipu-vlc-mb-p bits)))
           (declare (type (unsigned-byte 32) f))
           (if (= f 0)
               0
               (let ((modes (ldb (byte 8 8) f)))
                 (declare (type (unsigned-byte 32) modes))
                 (ipu-advance (ldb (byte 5 0) f))
                 (if (logbitp 3 modes) (logior modes 128) modes)))))
      (3 (let ((f (ipu-vlc-mb-b bits)))
           (declare (type (unsigned-byte 32) f))
           (if (= f 0)
               0
               (let ((len (ldb (byte 5 0) f)))
                 (declare (type (unsigned-byte 32) len))
                 (ipu-advance len)
                 (logior (ldb (byte 8 8) f) 128 (ash len 16))))))
      (4 (ipu-advance 1) (if (logbitp 31 bits) #x10001 0))     ; a D picture's: its one bit is taken either way
      (t 0))))

(defun-in-place ipu-vdec-motion ()
  "a motion code: 0, or its size with its sign, as a signed word, the size's length in bits 16-31"
  (declare)
  (let ((bits (ipu-bits32)))
    (declare (type (unsigned-byte 32) bits))
    (if (logbitp 31 bits)
        (progn (ipu-advance 1) #x10000)
        (let ((f (ipu-vlc-mv bits)))
          (declare (type (unsigned-byte 32) f))
          (if (= f 0)
              0
              (let* ((len (ldb (byte 5 0) f)) (size (ldb (byte 8 8) f)) (negative (logbitp (- 31 len) bits)))
                (declare (type (unsigned-byte 32) len size))
                (ipu-advance (+ len 1))
                (logior (if negative (wrap 32 (- size)) size) (ash len 16))))))))

(defun-in-place ipu-vdec-dmvector ()
  "a dual prime vector: 0, 1 or -1"
  (declare)
  (let ((bits (ipu-bits32)))
    (declare (type (unsigned-byte 32) bits))
    (cond ((not (logbitp 31 bits)) (ipu-advance 1) #x10000)
          ((not (logbitp 30 bits)) (ipu-advance 2) #x20001)
          (t (ipu-advance 2) #xFFFFFFFF))))

(defmacro ipu-vdec (table)
  "VDEC goes on: TABLE's code at the position into IPU_CMD's read, once -> 1 at its end, 0 while it waits"
  `(if (and (= *ipu-pos* 0) (not (ipu-fill 32)))
       0
       (progn (when (= *ipu-pos* 0)
                (setq *ipu-data* (,table) *ipu-pos* 1)
                (when (= *ipu-data* 0) (set-devfield ipu ctrl ecd 1)))
              ;; after the code IPU_TOP's 32 bits ([PCSX2] ipuVDEC)
              (if (ipu-fill 32) (progn (setq *ipu-wait* 0) 1) 0))))

;;; ---- BDEC: DCT tables, inverse DCT, and macroblock decode ----------------------------------------

;; ISO/IEC 13818-2 Annex B.14 (run 64 = EOB, run 65 = ESCAPE) and B.15 (intra with IPU_CTRL.IVF)
(define-ipu-vlc ipu-vlc-b14 8
  (append '((2 2 64 0) (2 3 0 1) (3 3 1 1) (4 4 0 2) (4 5 2 1) (5 5 0 3) (5 6 4 1) (5 7 3 1)
            (6 1 65 0) (6 4 7 1) (6 5 6 1) (6 6 1 2) (6 7 5 1) (7 4 2 2) (7 5 9 1) (7 6 0 4) (7 7 8 1)
            (8 32 13 1) (8 33 0 6) (8 34 12 1) (8 35 11 1) (8 36 3 2) (8 37 1 3) (8 38 0 5) (8 39 10 1)
            (10 8 16 1) (10 9 5 2) (10 10 0 7) (10 11 2 3) (10 12 1 4) (10 13 15 1) (10 14 14 1) (10 15 4 2))
          *ipu-dct-tail-spec*)
  "ISO/IEC 13818-2 B.14: DCT coefficient table 0 (EOB run=64, ESCAPE run=65).")

(define-ipu-vlc ipu-vlc-b15 8
  (append '((2 2 0 1) (3 2 1 1) (3 6 0 2) (4 6 64 0) (4 7 0 3) (5 5 2 1) (5 6 1 2) (5 7 3 1) (5 28 0 4) (5 29 0 5)
            (6 1 65 0) (6 4 0 7) (6 5 0 6) (6 6 4 1) (6 7 5 1) (7 4 7 1) (7 5 8 1) (7 6 6 1) (7 7 2 2)
            (7 120 9 1) (7 121 1 3) (7 122 10 1) (7 123 0 8) (7 124 0 9)
            (8 32 1 5) (8 33 11 1) (8 34 0 11) (8 35 0 10) (8 36 13 1) (8 37 12 1) (8 38 3 2) (8 39 1 4)
            (8 250 0 12) (8 251 0 13) (8 252 2 3) (8 253 4 2) (8 254 0 14) (8 255 0 15)
            (9 4 5 2) (9 5 14 1) (9 7 15 1) (10 12 2 4) (10 13 16 1))
          *ipu-dct-tail-spec*)
  "ISO/IEC 13818-2 B.15: DCT coefficient table 1 for intra blocks with IVF.")

(define-ipu-vlc ipu-vlc-cbp 8
  '((3 7 60) (4 10 32) (4 11 16) (4 12 8) (4 13 4)
    (5 8 62) (5 9 2) (5 10 61) (5 11 1) (5 12 56) (5 13 52) (5 14 44) (5 15 28) (5 16 40) (5 17 20) (5 18 48) (5 19 12)
    (6 12 63) (6 13 3) (6 14 36) (6 15 24)
    (7 16 34) (7 17 18) (7 18 10) (7 19 6) (7 20 33) (7 21 17) (7 22 9) (7 23 5)
    (8 4 58) (8 5 54) (8 6 46) (8 7 30) (8 8 57) (8 9 53) (8 10 45) (8 11 29)
    (8 12 38) (8 13 26) (8 14 37) (8 15 25) (8 16 43) (8 17 23) (8 18 51) (8 19 15)
    (8 20 42) (8 21 22) (8 22 50) (8 23 14) (8 24 41) (8 25 21) (8 26 49) (8 27 13)
    (8 28 35) (8 29 19) (8 30 11) (8 31 7)
    (9 1 0) (9 2 39) (9 3 27) (9 4 59) (9 5 55) (9 6 47) (9 7 31))
  "ISO/IEC 13818-2 B.9: coded block pattern (bit 5 Y0 .. bit 0 Cr).")

(define-ipu-vlc ipu-vlc-dc-luma 6 (ipu-dc-spec nil) "ISO/IEC 13818-2 B.12: luminance DC difference size.")
(define-ipu-vlc ipu-vlc-dc-chroma 6 (ipu-dc-spec t) "ISO/IEC 13818-2 B.13: chrominance DC difference size.")

(define-ipu-const-array *ipu-zigzag* (unsigned-byte 8)
  (loop for s from 0 to 14
        append (if (evenp s)
                   (loop for c from (max 0 (- s 7)) to (min 7 s) collect (+ (* (- s c) 8) c))
                   (loop for r from (max 0 (- s 7)) to (min 7 s) collect (+ (* r 8) (- s r)))))
  "ISO/IEC 13818-2 Fig. 7-2: 8x8 zigzag scan order.")
;; ISO/IEC 13818-2 Fig. 7-3: alternate scan order
(declaim (type (simple-array (unsigned-byte 8) (64)) *ipu-alternate*))
(defparameter *ipu-alternate*
  (make-array 64 :element-type '(unsigned-byte 8) :initial-contents
              '(0 8 16 24 1 9 2 10 17 25 32 40 48 56 57 49 41 33 26 18 3 11 4 12 19 27 34 42 50 58 35 43
                51 59 20 28 5 13 6 14 21 29 36 44 52 60 37 45 53 61 22 30 7 15 23 31 38 46 54 62 39 47 55 63)))
(define-ipu-const-array *ipu-nonlinear* (unsigned-byte 8)
  (loop for i below 32
        collect (cond ((<= i 8) i) ((<= i 16) (* 2 (- i 4))) ((<= i 24) (* 4 (- i 10))) (t (* 8 (- i 17)))))
  "ISO/IEC 13818-2 Table 7-6: non-linear quantiser scale (4 octaves of 8 steps).")
(define-ipu-const-array *ipu-dither* (signed-byte 32)
  (loop for y below 4
        append (loop for x below 4
                     for b4 = (logior (ash (logand (logxor y x) 1) 3) (ash (logand y 1) 2)
                                      (ash (logand (ash (logxor y x) -1) 1) 1) (logand (ash y -1) 1))
                     collect (- (ash b4 -1) 4)))
  "4x4 Bayer dither matrix ([PCSX2] IPUdither.cpp): floor(bayer4(y,x)/2) - 4.")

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

(defun-in-place ipu-idct ()
  "the inverse DCT of *IPU-BLK* in place, [PCSX2] IDCT_Block's steps: its rows, then its columns"
  (declare)
  (dotimes (r 8) (ipu-idct-pass *ipu-blk* (* 8 r) 1 128 -8 nil))
  (dotimes (c 8) (ipu-idct-pass *ipu-blk* c 8 65536 -17 t))
  nil)

(defun-in-place ipu-block-out (intra)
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

(defun-in-place ipu-dc-diff (chroma)
  "a DC difference at the position (32 bits in the buffer): its size's code, then its bits"
  (declare (type (unsigned-byte 32) chroma))
  (let* ((bits (ipu-bits32))
         (e (if (= chroma 1) (ipu-vlc-dc-chroma bits) (ipu-vlc-dc-luma bits)))
         (len (ldb (byte 5 0) e)) (size (ldb (byte 8 8) e)))
    (declare (type (unsigned-byte 32) bits e len size))
    (ipu-advance len)
    (if (= size 0)
        0
        (let ((v (ldb (byte size (- 32 len size)) bits)))
          (declare (type (unsigned-byte 32) v))
          (ipu-advance size)
          (if (logbitp (- size 1) v) v (- v (- (ash 1 size) 1)))))))

(defun-in-place ipu-coefficient (intra)
  "the block's next coefficient from the stream, which holds 32 bits -> 1 when the block has ended, else 0 with
   the coefficient dequantised and saturated in its place"
  (declare (type (unsigned-byte 32) intra))
  (block ipu-coefficient
    (let* ((bits (ipu-bits32)) (mp1 (devfield ipu ctrl mp1))
           (b15 (if (and (= intra 1) (= (devfield ipu ctrl ivf) 1) (= mp1 0)) 1 0))
           ;; coded block's first coefficient: leading 1 is run 0, level 1 (B.14's note)
           (e (cond ((and (= intra 0) (= *ipu-coef* 0) (logbitp 31 bits)) #x00000101)
                    ((= b15 1) (ipu-vlc-b15 bits))
                    (t (ipu-vlc-b14 bits))))
           (len (ldb (byte 5 0) e)) (level (ldb (byte 8 8) e)) (run (ldb (byte 8 16) e)))
      (declare (type (unsigned-byte 32) bits mp1 b15 e len level run))
      (when (or (= len 0) (= run 64))       ; no code of the table, or end of block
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
          (setf (aref *ipu-blk* (if (= (devfield ipu ctrl as) 1) (aref *ipu-alternate* i) (aref *ipu-zigzag* i)))
                (max -2048 (min 2047 val)))
          (setq *ipu-coef* (+ i 1)))))
    0))

(defun-in-place ipu-out-drain ()
  "the output's quadwords that wait, to memory by DMA channel 3 while it is started and has room; with its last
   quadword the channel ends"
  (declare)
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

(defun-in-place ipu-qscale (code)
  "the quantiser scale of step CODE: IPU_CTRL's QST takes table 7-6's, else twice the code"
  (declare (type (unsigned-byte 32) code))
  (if (= (devfield ipu ctrl qst) 1) (aref *ipu-nonlinear* code) (* 2 code)))

(defun-in-place ipu-dc-reset ()
  "the DC predictors to 128 at IPU_CTRL's intra DC precision"
  (declare)
  (let ((v (ash 128 (devfield ipu ctrl idp))))
    (declare (type (signed-byte 32) v))
    (dotimes (k 3) (setf (aref *ipu-dc* k) v)))
  nil)

(defun-in-place ipu-blocks (intra)
  "the macroblock's blocks that *IPU-CBP* names, from the stream into *IPU-MB*, on from the block it is at -> T
   when the six are done, NIL while the stream is short"
  (declare (type (unsigned-byte 32) intra))
  (block ipu-blocks
    (loop while (< *ipu-block* 6) do
      (when (logbitp (- 5 *ipu-block*) *ipu-cbp*)
        (when (= (logand *ipu-blk-on* 1) 0)
          (dotimes (k 64) (setf (aref *ipu-blk* k) 0))
          (if (= intra 1)
              (let ((cc (if (< *ipu-block* 4) 0 (- *ipu-block* 3))))
                (declare (type (unsigned-byte 32) cc))
                (unless (ipu-fill 32) (return-from ipu-blocks nil))
                (setf (aref *ipu-dc* cc) (+ (aref *ipu-dc* cc) (ipu-dc-diff (if (= cc 0) 0 1))))
                (setf (aref *ipu-blk* 0) (ash (aref *ipu-dc* cc) (- 3 (devfield ipu ctrl idp))))
                (setq *ipu-coef* 1))
              (setq *ipu-coef* 0))
          (setq *ipu-blk-on* (logior *ipu-blk-on* 1)))
        (loop
          (unless (ipu-fill 32) (return-from ipu-blocks nil))
          (when (= (ipu-coefficient intra) 1) (return)))
        (ipu-block-out intra))
      (setq *ipu-block* (+ *ipu-block* 1) *ipu-blk-on* (logand *ipu-blk-on* 2)))
    t))

(defun-in-place ipu-slice-end ()
  "after the last macroblock (*IPU-STEP* 4): at a byte of zeros, to the next byte's start, then on a byte at a
   time to bits that are not 0: a start code (000001h) is SCD, another value ECD; then (*IPU-STEP* 5) the bits
   after are IPU_TOP's -> T, NIL while the stream is short"
  (declare)
  (block ipu-slice-end
    (when (= *ipu-step* 4)
      (unless (ipu-fill 8) (return-from ipu-slice-end nil))
      (when (= (ipu-bits8) 0)
        (ipu-advance (logand (- 8 (logand *ipu-bp* 7)) 7))
        (loop
          (unless (ipu-fill 32) (return-from ipu-slice-end nil))
          (let ((v (ash (ipu-bits32) -8)))
            (declare (type (unsigned-byte 32) v))
            (unless (= v 0)
              (if (= v 1) (set-devfield ipu ctrl scd 1) (set-devfield ipu ctrl ecd 1))
              (return)))
          (ipu-advance 8)))
      (setq *ipu-step* 5))
    (ipu-fill 32)))

(defun-in-place ipu-bdec (intra)
  "BDEC goes on from where it is -> T at its end, NIL while it waits (for the stream, or for channel 3)"
  (declare (type (unsigned-byte 32) intra))
  (block ipu-bdec
    (when (= *ipu-step* 0)
      (unless (ipu-fill 32) (return-from ipu-bdec nil))
      (setq *ipu-step* 1))
    (when (= *ipu-step* 1)
      ;; the macroblock is decoded once channel 3 can take it: started, with room, nothing of the last one waiting
      (unless (and (logbitp 8 (d-chcr 3)) (> (d-qwc 3) 0) (= *ipu-out-n* 0)) (return-from ipu-bdec nil))
      (setq *ipu-step* 2))
    (when (= *ipu-step* 2)
      (when (and (= intra 0) (not (logbitp 1 *ipu-blk-on*)))
        (unless (ipu-fill 32) (return-from ipu-bdec nil))
        (let ((e (ipu-vlc-cbp (ipu-bits32))))
          (declare (type (unsigned-byte 32) e))
          (setq *ipu-cbp* (ldb (byte 8 8) e))
          (ipu-advance (ldb (byte 5 0) e)))
        (setq *ipu-blk-on* 2))
      (unless (ipu-blocks intra) (return-from ipu-bdec nil))
      ;; the macroblock leaves, its samples in little-endian order: SCD clear, the pattern in IPU_CTRL's CBP
      (dotimes (k 384)
        (setf (aref *ipu-out* (* 2 k)) (ldb (byte 8 0) (aref *ipu-mb* k))
              (aref *ipu-out* (+ (* 2 k) 1)) (ldb (byte 8 8) (aref *ipu-mb* k))))
      (set-devfield ipu ctrl scd 0)
      (setq *ipu-out-n* 48 *ipu-out-at* 0 *ipu-step* 3))
    (when (= *ipu-step* 3)
      (ipu-out-drain)
      (unless (= *ipu-out-n* 0) (return-from ipu-bdec nil))
      (setq *ipu-step* 4))
    (ipu-slice-end)))

;;; ---- CSC and PACK: macroblocks of 8-bit YCbCr to RGB, of RGB to fewer bits ------------------------

(defun-in-place ipu-csc-mb ()
  "*IPU-MB8* to *IPU-RGB*, a chroma sample for each 2 x 2 pixels, alpha 80h; then SETTH's thresholds: a pixel
   whose R, G and B are all below TH0 is 0, alpha and all, and one whose are all below TH1 has alpha 40h"
  (declare)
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

(defun-in-place ipu-rgb16-out (dte)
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

(defun-in-place ipu-pixels-out (ofm dte)
  "*IPU-RGB*'s pixels into *IPU-OUT* as OFM asks: 16 bits each (dithered with DTE), or 32 -> the
   quadwords they are"
  (declare (type (unsigned-byte 32) ofm dte))
  (if (= ofm 1)
      (progn (ipu-rgb16-out dte)
             32)
      (progn (dotimes (k 1024) (setf (aref *ipu-out* k) (aref *ipu-rgb* k)))
             64)))

(defun-in-place ipu-indx4-out ()
  "*IPU-OUT*'s 16-bit pixels (IPU-RGB16-OUT's) as the index of SETVQ's colour nearest to each, by the sum of the
   squares of R's, G's and B's differences, the first of equal ones: 4 bits a pixel, two a byte, the left pixel's
   in the low bits, into *IPU-OUT*'s first 128 bytes"
  (declare)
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

(defun-in-place ipu-csc (pack ofm dte mbc)
  "CSC (PACK 0) or PACK (1) of MBC macroblocks goes on from where it is -> T at its end, NIL while it waits (for the
   stream, or for channel 3)"
  (declare (type (unsigned-byte 32) pack ofm dte mbc))
  (block ipu-csc
    (loop while (< *ipu-index* mbc) do
      (when (= *ipu-step* 0)
        (if (= pack 1)
            (unless (ipu-take-bytes *ipu-rgb* 1024) (return-from ipu-csc nil))
            (progn (unless (ipu-take-bytes *ipu-mb8* 384) (return-from ipu-csc nil))
                   (ipu-csc-mb)))
        (setq *ipu-out-n* (if (and (= pack 1) (= ofm 0))
                              (progn (ipu-rgb16-out dte)
                                     (ipu-indx4-out)
                                     8)
                              (ipu-pixels-out ofm dte))
              *ipu-out-at* 0 *ipu-step* 1))
      (ipu-out-drain)
      (unless (= *ipu-out-n* 0) (return-from ipu-csc nil))
      (setq *ipu-index* (+ *ipu-index* 1) *ipu-step* 0 *ipu-pos* 0))
    t))

;;; ---- IDEC: a slice of intra macroblocks to RGB ---------------------------------------------------

(defun-in-place ipu-idec (ofm dte sgn dt)
  "IDEC goes on from where it is -> T at its end, NIL while it waits (for the stream, or for channel 3)"
  (declare (type (unsigned-byte 32) ofm dte sgn dt))
  (block ipu-idec
    (loop
      (case *ipu-step*
        (0 ;; a macroblock is decoded once channel 3 can take it, as BDEC's
         (unless (and (logbitp 8 (d-chcr 3)) (> (d-qwc 3) 0) (= *ipu-out-n* 0)) (return-from ipu-idec nil))
         (setq *ipu-step* 1))
        (1 ;; its type (B.2: 1 intra, 01 intra with a quantiser step), with option's bit 24 a bit of its DCT type (1
           ;; field DCT), then with the type's step 5 bits of it
         (unless (ipu-fill 32) (return-from ipu-idec nil))
         (let* ((bits (ipu-bits32))
                (len (cond ((logbitp 31 bits) 1) ((logbitp 30 bits) 2) (t 0))))
           (declare (type (unsigned-byte 32) bits len))
           (when (= len 0)
             ;; no macroblock type of an I picture: ECD, and the command ends there
             (set-devfield ipu ctrl ecd 1)
             (return-from ipu-idec t))
           (setq *ipu-field* (if (= dt 1) (ldb (byte 1 (- 31 len)) bits) 0))
           (when (= len 2) (setq *ipu-qs* (ipu-qscale (ldb (byte 5 (- 27 len dt)) bits))))
           (ipu-advance (+ len dt (if (= len 2) 5 0)))
           (setq *ipu-block* 0 *ipu-blk-on* 0 *ipu-step* 2)))
        (2 ;; its blocks, as 8-bit samples to RGB; SGN, option's bit 25, takes 128 from each R, G and B, modulo 256
         (unless (ipu-blocks 1) (return-from ipu-idec nil))
         (dotimes (k 384) (setf (aref *ipu-mb8* k) (aref *ipu-mb* k)))
         (ipu-csc-mb)
         (when (= sgn 1)
           (dotimes (k 256)
             (dotimes (c 3) (setf (aref *ipu-rgb* (+ (* 4 k) c)) (logxor (aref *ipu-rgb* (+ (* 4 k) c)) #x80)))))
         (setq *ipu-out-n* (ipu-pixels-out ofm dte) *ipu-out-at* 0 *ipu-step* 3))
        (3 (ipu-out-drain)
           (unless (= *ipu-out-n* 0) (return-from ipu-idec nil))
           (setq *ipu-step* 6))
        (6 ;; the next macroblock's address increment: on to it, the DC predictors reset when it skips any; at a code of
           ;; none the slice ends
         (unless (ipu-fill 32) (return-from ipu-idec nil))
         (let* ((bits (ipu-bits32)) (f (ipu-vlc-mbai bits)) (code (ldb (byte 11 21) bits)))
           (declare (type (unsigned-byte 32) bits f code))
           (cond ((/= f 0)
                  (ipu-advance (ldb (byte 5 0) f))
                  (when (> (ldb (byte 8 8) f) 1) (ipu-dc-reset))
                  (setq *ipu-step* 0))
                 ((= code 8) (ipu-advance 11) (ipu-dc-reset))        ; the escape, 33 more
                 ((= code 15) (ipu-advance 11))                      ; MPEG-1's stuffing
                 (t (setq *ipu-step* 4)))))
        (t (return-from ipu-idec (ipu-slice-end)))))))

;;; ---- commands --------------------------------------------------------------------------------------

;;; The command that runs goes on with what the stream holds: -> 1 at its end, 0 while it waits for data. One set, the
;;; command word as IPU_CMD was written

(defcommands ipu-go :width 32 :answers u32
  :unknown ((let ((code (ldb (byte 4 28) *ipu-cmd*)))
              (declare (type (unsigned-byte 32) code))
              (unless (logbitp code *ipu-said*)
                (setq *ipu-said* (logior *ipu-said* (ash 1 code)))
                (say 0 "ipu: IPU_CMD " (hex *ipu-cmd* 8) " has code " (udec code) ", which is no command (they are 0 to 9): "
                     "the unit stays busy (said once for this code)"))
              0))
  :doc "IPU_CMD's running command, by its code")

(definsn ipu-go idec "0001 ofm:1 dte:1 sgn:1 dt:1 ------------------------"
  (:doc "a slice of intra macroblocks to RGB")
  (if (ipu-idec ofm dte sgn dt) 1 0))
(definsn ipu-go bdec "0010 mbi:1 ---------------------------" (:doc "a macroblock, intra with MBI")
  (if (ipu-bdec mbi) 1 0))
(definsn ipu-go vdec-increment "0011 00 --------------------------" (:doc "a macroblock address increment")
  (ipu-vdec ipu-vdec-increment))
(definsn ipu-go vdec-type "0011 01 --------------------------" (:doc "a macroblock type")
  (ipu-vdec ipu-vdec-type))
(definsn ipu-go vdec-motion "0011 10 --------------------------" (:doc "a motion code")
  (ipu-vdec ipu-vdec-motion))
(definsn ipu-go vdec-dmvector "0011 11 --------------------------" (:doc "a dual prime vector")
  (ipu-vdec ipu-vdec-dmvector))
(definsn ipu-go fdec "0100 ----------------------------" (:doc "the stream's next 32 bits")
  (if (ipu-fill 32) (progn (setq *ipu-data* (ipu-bits32) *ipu-wait* 0) 1) 0))
(definsn ipu-go setiq "0101 iqm:1 ---------------------------" (:doc "a quantiser matrix, the non-intra one with IQM")
  (if (if (= iqm 1) (ipu-take-bytes *ipu-niq* 64) (ipu-take-bytes *ipu-iq* 64)) 1 0))
(definsn ipu-go setvq "0110 ----------------------------" (:doc "the 16 colours of INDX4")
  (if (ipu-take-bytes *ipu-vq* 32) 1 0))
(definsn ipu-go csc "0111 ofm:1 dte:1 --------------- mbc:11" (:doc "MBC macroblocks of YCbCr to RGB")
  (if (ipu-csc 0 ofm dte mbc) 1 0))
(definsn ipu-go pack "1000 ofm:1 dte:1 --------------- mbc:11" (:doc "MBC macroblocks of RGB to 16 or 4 bits")
  (if (ipu-csc 1 ofm dte mbc) 1 0))
(define-commands ipu-go :run ipu-go-command)

(defun-in-place ipu-work ()
  "the command that runs goes on with what the stream holds: at its end the unit is free and INTC line 8 is
   raised; short of data it waits"
  (declare)
  (when (and (/= *ipu-busy* 0) (= (ipu-go-command *ipu-cmd*) 1))
    (setq *ipu-busy* 0)
    (intc-raise +ipu-line+))
  nil)

;;; What a write of IPU_CMD begins

(defun-in-place ipu-begin ()
  "the command just written runs"
  (declare)
  (setq *ipu-busy* 1)
  (ipu-work))

(defcommands ipu-start :width 32 :unknown ((ipu-begin)) :doc "IPU_CMD's write, by its code; FB bits of the stream are passed")

(definsn ipu-start bclr "0000 --------------------- bp:7" (:doc "the FIFO and the buffer emptied, the position BP")
  (setq *ipu-ifc* 0 *ipu-fifo-at* 0 *ipu-fp* 0 *ipu-bp* bp *ipu-busy* 0 *ipu-request* 1)
  (ipu-fifo-fill)
  (intc-raise +ipu-line+))
(definsn ipu-start idec "0001 ------- qsc:5 ---------- fb:6"
  (:doc "IDEC: the first quantiser step, the DC predictors reset, every macroblock's six blocks")
  (ipu-advance fb)
  (setq *ipu-qs* (ipu-qscale qsc) *ipu-step* 0 *ipu-cbp* #x3F)
  (ipu-dc-reset)
  (ipu-begin))
(definsn ipu-start bdec "0010 mbi:1 dcr:1 dt:1 ---- qsc:5 ---------- fb:6"
  (:doc "BDEC: the quantiser scale of its step, the DC predictors with DCR, an empty macroblock; an intra one has its six
blocks")
  (ipu-advance fb)
  (setq *ipu-qs* (ipu-qscale qsc) *ipu-field* dt
        *ipu-step* 0 *ipu-block* 0 *ipu-coef* 0 *ipu-blk-on* 0 *ipu-cbp* (if (= mbi 1) #x3F 0))
  (set-devfield ipu ctrl ecd 0)
  (when (= dcr 1) (ipu-dc-reset))
  (dotimes (k 384) (setf (aref *ipu-mb* k) 0))
  (ipu-begin))
(definsn ipu-start vdec "0011 ---------------------- fb:6"
  (ipu-advance fb)
  (setq *ipu-wait* 1)
  (ipu-begin))
(definsn ipu-start fdec "0100 ---------------------- fb:6"
  (ipu-advance fb)
  (setq *ipu-wait* 1)
  (ipu-begin))
(definsn ipu-start setiq "0101 ---------------------- fb:6"
  (ipu-advance fb)
  (ipu-begin))
(definsn ipu-start setvq "0110 ----------------------------"
  (ipu-begin))
(definsn ipu-start csc "0111 ----------------------------"
  (setq *ipu-step* 0 *ipu-index* 0)
  (ipu-begin))
(definsn ipu-start pack "1000 ----------------------------"
  (setq *ipu-step* 0 *ipu-index* 0)
  (ipu-begin))
(definsn ipu-start setth "1001 --- th1:9 ------- th0:9" (:doc "the two thresholds of CSC's alpha")
  (setq *ipu-th* (logior th0 (ash th1 16)) *ipu-busy* 0)
  (intc-raise +ipu-line+))
(define-commands ipu-start :run ipu-start-command)

(defun ipu-cmd-write (v)
  "a write of IPU_CMD"
  (declare (type (unsigned-byte 32) v))
  (with-time-bucket-void (:media)
    (set-devfield ipu ctrl ecd 0)
    (set-devfield ipu ctrl scd 0)
    (setq *ipu-cmd* v *ipu-wait* 0 *ipu-pos* 0)
    (ipu-start-command v))
  nil)

(defun ipu-soft-reset ()
  "IPU_CTRL's RST: the FIFO, the buffer and the command gone, the EE's bits of IPU_CTRL kept; INTC line 8 is raised"
  (set-devfield ipu ctrl ecd 0)
  (set-devfield ipu ctrl scd 0)
  (setq *ipu-ifc* 0 *ipu-fifo-at* 0 *ipu-fp* 0 *ipu-bp* 0 *ipu-request* 1 *ipu-th* 0
        *ipu-cmd* #xFFFFFFFF *ipu-data* 0 *ipu-busy* 0 *ipu-wait* 0
        *ipu-cbp* 0 *ipu-out-n* 0 *ipu-out-at* 0 *ipu-step* 0)
  (intc-raise +ipu-line+)
  nil)

;;; ---- the registers & DMA hooks ---------------------------------------------------------------------

(defun ipu-cmd-read ()
  "IPU_CMD's read: with no FDEC or VDEC, the stream's next 32 bits, when it has them"
  (when (and (command-case ipu-start *ipu-cmd* ((vdec fdec) nil) (t t)) (ipu-fill 32))
    (setq *ipu-data* (ipu-bits32)))
  *ipu-data*)

(defun ipu-fifo-write (lo hi)
  "the EE's write of a quadword to the input FIFO (10007010h): dropped when the FIFO is full"
  (declare (type (unsigned-byte 64) lo hi))
  (with-time-bucket-void (:media)
    (when (< *ipu-ifc* 8)
      (let ((to (* 16 (logand (+ *ipu-fifo-at* *ipu-ifc*) 7))))
        (declare (type (unsigned-byte 32) to))
        (dotimes (k 8)
          (setf (aref *ipu-fifo* (+ to k)) (ldb (byte 8 (* 8 k)) lo)
                (aref *ipu-fifo* (+ to 8 k)) (ldb (byte 8 (* 8 k)) hi))))
      (setq *ipu-ifc* (+ *ipu-ifc* 1))
      (when (= *ipu-ifc* 8) (setq *ipu-request* 0))
      (ipu-work)))
  nil)

(defun ipu-dma-out-start ()
  "the fromIPU channel was started: what waits leaves, and a command that waited for it goes on"
  (with-time-bucket-void (:media)
    (ipu-out-drain)
    (ipu-work))
  nil)

(defun ipu-dma-start ()
  "the toIPU channel was started (its STR written, or the DMAC let it go): in normal mode, or in a chain taken up
   again at a tag that ends it, it ends with the quadwords it has; the FIFO takes what it asks for, and a command
   that waited goes on"
  (with-time-bucket-void (:media)
    (let ((chcr (d-chcr 4)))
      (declare (type (unsigned-byte 32) chcr))
      (setq *ipu-dma-end*
            (cond ((/= (ldb (byte 2 2) chcr) 1) 1)
                  ((= (d-qwc 4) 0) 0)
                  ((and (logbitp 31 chcr) (logbitp 7 chcr)) 1)
                  (t (command-case ipu-tag chcr ((refe end) 1) (t 0))))
            *ipu-dma-on* 1))
    (ipu-fifo-fill)
    (ipu-work))
  nil)

(defun ipu-dma-chcr-write ()
  "the EE wrote the toIPU channel's CHCR: the channel moves nothing until the DMAC starts it"
  (setq *ipu-dma-on* 0)
  nil)
