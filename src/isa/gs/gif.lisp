;;;; gif.lisp - GIF packets: GIFtags and their PACKED, REGLIST and IMAGE data, as the GS's command stream.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [GSUM] "GIF" / [EEUM] "GIF": the GS is fed 128-bit quadwords through
;;;; the GIF; a packet is a GIFtag and its data. Both are instructions here:
;;;;
;;;; GIF: a tag, a quadword, writes the GIF's own registers: NLOOP loops (0:
;;;; no data) of a list of NREG registers (0 means 16), REGS their
;;;; descriptors, 4 bits each, the first lowest; EOP the packet's last tag;
;;;; PRE: PRIM's field goes to the GS's PRIM first (PACKED, REGLIST). FLG
;;;; tells how the data come: PACKED, REGLIST, IMAGE (3 is IMAGE too).
;;;;
;;;; GIF-PACKED: a quadword of PACKED data under its descriptor, the word's
;;;; top 8 bits: each writes a general register, its fields from their places
;;;; in the quadword (GS-PUT). RGBAQ takes Q from the last ST, whose third
;;;; word it is; ADC (XYZF2, XYZ2) is no drawing kick, the write of XYZF3 or
;;;; XYZ3; A+D writes DATA to the register at ADDR. Descriptor 11 is reserved:
;;;; no instruction, its quadword passed over.
;;;;
;;;; REGLIST: 64-bit values for the descriptors in turn, two a quadword (the
;;;; last half is padding when NLOOP * NREG is odd); A+D is not allowed there.
;;;; IMAGE: NLOOP quadwords for HWREG. The Q of a PACKED ST is 1.0 again at
;;;; each tag (PCSX2's GSState [PCSX2]: m_q at a GIFtag).

(in-package :isa.gs)

(defstruct (gif (:conc-name gif-))
  (active 0 :type (unsigned-byte 1))      ; 1: the tag's data are being received
  (nloop 0 :type (unsigned-byte 32))
  (flg 0 :type (unsigned-byte 8))
  (nreg 16 :type (unsigned-byte 8))
  (regs 0 :type (unsigned-byte 64))
  (ri 0 :type (unsigned-byte 8))          ; the next descriptor
  (eop 1 :type (unsigned-byte 1))         ; the last tag's EOP; 1 after a reset, no packet is open then
  (pre 0 :type (unsigned-byte 1))         ; 1: the current tag writes PRIM first
  (prim 0 :type (unsigned-byte 16))
  (tags 0 :type (unsigned-byte 64))       ; tags seen
  (qwords 0 :type (unsigned-byte 64)))    ; quadwords seen

(defun gif-reset (f)
  (declare (type gif f))
  (setf (gif-active f) 0 (gif-nloop f) 0 (gif-ri f) 0 (gif-eop f) 1)
  nil)

(defun gif-idle-p (f)
  "between packets: no tag's data pending and the last tag had EOP"
  (declare (type gif f))
  (and (= (gif-active f) 0) (= (gif-eop f) 1)))

;;; ---- the tag -------------------------------------------------------------------------------------

(defisa gif :width 64 :word 128 :endian :little :state gif
  :doc "GIFtags, [GSUM] \"GIF\", [EEUM] \"GIF\"")

(defregs gif
  (active :width 1) (nloop :width 15 :storage 32) (flg :width 2 :storage 8) (nreg :width 5 :storage 8)
  (regs :width 64) (ri :width 4 :storage 8) (eop :width 1) (pre :width 1) (prim :width 11 :storage 16)
  (tags :width 64))

(defsemantics gif gif-tag-taken ((n (unsigned-byte 15)) (last (unsigned-byte 1)) (format (unsigned-byte 2))
                                 (count (unsigned-byte 4)) (list (unsigned-byte 64)))
  "a tag's N loops of the COUNT registers of LIST in FORMAT begin; LAST, its EOP"
  (set-reg tags (wrap 64 (+ (reg tags) 1)))
  (set-reg eop last)
  (set-reg flg format)
  (set-reg nreg (if (= count 0) 16 count))
  (set-reg regs list)
  (set-reg ri 0)
  (set-reg nloop n)
  (set-reg active (if (= n 0) 0 1))
  nil)

(definsn gif packed "regs:64 nreg:4 00 prim:11 pre:1 ------------------------------ eop:1 nloop:15"
  (:doc "PACKED: a quadword a register")
  (set-reg pre pre)
  (set-reg prim prim)
  (gif-tag-taken cpu nloop eop 0 nreg regs))

(definsn gif reglist "regs:64 nreg:4 01 prim:11 pre:1 ------------------------------ eop:1 nloop:15"
  (:doc "REGLIST: 64 bits a register")
  (set-reg pre pre)
  (set-reg prim prim)
  (gif-tag-taken cpu nloop eop 1 nreg regs))

(definsn gif image "regs:64 nreg:4 1- ------------------------------------------ eop:1 nloop:15"
  (:doc "IMAGE: quadwords for HWREG; PRE is not read")
  (set-reg pre 0)
  (gif-tag-taken cpu nloop eop 2 nreg regs))

(define-executor gif-take-tag gif :parts ((hi 64) (lo 64)))

;;; ---- PACKED data ---------------------------------------------------------------------------------

(defisa gif-packed :width 8 :word 136 :endian :little :state gsm
  :doc "PACKED quadwords under their descriptors, [GSUM] \"PACKED Mode\"")

(defmacro defpacked (name descriptor fields doc &body body)
  `(definsn gif-packed ,name ,(format nil "~8,'0B ~A" descriptor (fields-encoding 128 fields)) (:doc ,doc) ,@body))

(defpacked prim 0 ((prim 0 11)) "PRIM"
  (gs-write cpu #x00 prim))
(defpacked rgbaq 1 ((r 0 8) (gg 32 8) (b 64 8) (a 96 8)) "RGBAQ, Q the last ST's"
  (gs-put RGBAQ r r gg gg b b a a q (f32-bits (reg packed-q))))
(defpacked st 2 ((s 0 32) (tt 32 32) (q 64 32)) "ST, and the Q of the next RGBAQ"
  (set-reg packed-q (gs-float q))
  (gs-put ST s s tt tt))
(defpacked uv 3 ((u 0 14) (v 32 14)) "UV"
  (gs-put UV u u v v))
(defpacked xyzf2 4 ((x 0 16) (y 32 16) (z 68 24) (f 100 8) (adc 111 1)) "XYZF2; with ADC XYZF3"
  (if (= adc 1) (gs-put XYZF3 x x y y z z f f) (gs-put XYZF2 x x y y z z f f)))
(defpacked xyz2 5 ((x 0 16) (y 32 16) (z 64 32) (adc 111 1)) "XYZ2; with ADC XYZ3"
  (if (= adc 1) (gs-put XYZ3 x x y y z z) (gs-put XYZ2 x x y y z z)))
(defpacked tex0_1 6 ((data 0 64)) "TEX0_1" (gs-write cpu #x06 data))
(defpacked tex0_2 7 ((data 0 64)) "TEX0_2" (gs-write cpu #x07 data))
(defpacked clamp_1 8 ((data 0 64)) "CLAMP_1" (gs-write cpu #x08 data))
(defpacked clamp_2 9 ((data 0 64)) "CLAMP_2" (gs-write cpu #x09 data))
(defpacked fog 10 ((f 100 8)) "FOG"
  (gs-put FOG f f))
(defpacked xyzf3 12 ((x 0 16) (y 32 16) (z 68 24) (f 100 8)) "XYZF3"
  (gs-put XYZF3 x x y y z z f f))
(defpacked xyz3 13 ((x 0 16) (y 32 16) (z 64 32)) "XYZ3"
  (gs-put XYZ3 x x y y z z))
(defpacked a+d 14 ((data 0 64) (addr 64 8)) "A+D: the register at ADDR"
  (gs-write cpu addr data))
(defpacked nop 15 () "NOP: no output [GSUM]"
  nil)

(define-executor gif-packed gif-packed :parts ((reg 8) (hi 64) (lo 64)))

;;; ---- the stream ----------------------------------------------------------------------------------

(defun gif-reglist (g reg v)
  "one REGLIST value for descriptor REG"
  (declare (type gsm g) (type (unsigned-byte 8) reg) (type (unsigned-byte 64) v))
  (when (<= reg 13)
    (gs-write g reg v))
  nil)

(defun gif-advance (f)
  "the next descriptor; the next loop after the last; the tag ends after the last loop"
  (declare (type gif f))
  (setf (gif-ri f) (+ (gif-ri f) 1))
  (when (>= (gif-ri f) (gif-nreg f))
    (setf (gif-ri f) 0 (gif-nloop f) (- (gif-nloop f) 1))
    (when (= (gif-nloop f) 0)
      (setf (gif-active f) 0)))
  nil)

(defun gif-qword (f g lo hi)
  "the next quadword of the stream (LO the low 64 bits): a tag or its data"
  (declare (type gif f) (type gsm g) (type (unsigned-byte 64) lo hi))
  (setf (gif-qwords f) (wrap 64 (+ (gif-qwords f) 1)))
  (if (= (gif-active f) 0)
      (progn
        (gif-take-tag f hi lo)
        (setf (gsm-packed-q g) 1.0)
        (when (= (gif-pre f) 1)
          (gs-write g #x00 (gif-prim f))))
      (case (gif-flg f)
        (0 (let ((d (ldb (byte 4 (ash (gif-ri f) 2)) (gif-regs f))))
             (declare (type (unsigned-byte 8) d))
             (cond ((= d 14) (gs-write g (ldb (byte 8 0) hi) lo))
                   ((or (= d 15) (= d 11)) nil)
                   (t (gif-packed g d hi lo))))
           (gif-advance f))
        (1 (gif-reglist g (ldb (byte 4 (ash (gif-ri f) 2)) (gif-regs f)) lo)
           (gif-advance f)
           (when (= (gif-active f) 1)
             (gif-reglist g (ldb (byte 4 (ash (gif-ri f) 2)) (gif-regs f)) hi)
             (gif-advance f)))
        (t (gs-hwreg g lo)
           (gs-hwreg g hi)
           (setf (gif-nloop f) (- (gif-nloop f) 1))
           (when (= (gif-nloop f) 0)
             (setf (gif-active f) 0)))))
  nil)

(defun gif-qwords-bulk (f g ea qwc stop-on-idle)
  "Feed up to QWC contiguous little-endian quadwords from flat address EA into F/G across tags, PACKED,
   REGLIST and IMAGE data. When STOP-ON-IDLE is 1, stop at the first packet boundary (GIF-IDLE-P) after
   consuming at least one quadword -> quadwords consumed"
  (declare (type gif f) (type gsm g) (type (unsigned-byte 64) ea) (type (unsigned-byte 32) qwc)
           (type (unsigned-byte 1) stop-on-idle))
  (let ((cur ea) (done 0))
    (declare (type (unsigned-byte 64) cur) (type (unsigned-byte 32) done))
    (loop while (< done qwc) do
      (if (= (gif-active f) 0)
          (progn
            (when (and (= stop-on-idle 1) (= (gif-eop f) 1) (> done 0))
              (return done))
            (let ((lo (bswap 64 (mem-read 64 cur)))
                  (hi (bswap 64 (mem-read 64 (+ cur 8)))))
              (declare (type (unsigned-byte 64) lo hi))
              (setq cur (+ cur 16) done (+ done 1))
              (setf (gif-qwords f) (wrap 64 (+ (gif-qwords f) 1)))
              (gif-take-tag f hi lo)
              (setf (gsm-packed-q g) 1.0)
              (when (= (gif-pre f) 1)
                (gs-write g #x00 (gif-prim f)))))
          (let ((rem (- qwc done)) (flg (gif-flg f)))
            (declare (type (unsigned-byte 32) rem) (type (unsigned-byte 8) flg))
            (case flg
              (0 ;; PACKED: hoist nreg, regs, ri, nloop; fast-path single-register A+D and NOP
               (let ((nreg (gif-nreg f)) (regs (gif-regs f)) (ri (gif-ri f)) (nloop (gif-nloop f)))
                 (declare (type (unsigned-byte 8) nreg ri) (type (unsigned-byte 64) regs)
                          (type (unsigned-byte 32) nloop))
                 (if (= nreg 1)
                     (let ((d (logand regs #xF)) (k (min rem nloop)))
                       (declare (type (unsigned-byte 8) d) (type (unsigned-byte 32) k))
                       (cond ((= d 14)
                              (dotimes (i k)
                                (let ((lo (bswap 64 (mem-read 64 cur)))
                                      (hi (bswap 64 (mem-read 64 (+ cur 8)))))
                                  (declare (type (unsigned-byte 64) lo hi))
                                  (setq cur (+ cur 16))
                                  (gs-write g (ldb (byte 8 0) hi) lo))))
                             ((or (= d 15) (= d 11))
                              (setq cur (+ cur (ash k 4))))
                             (t
                              (dotimes (i k)
                                (let ((lo (bswap 64 (mem-read 64 cur)))
                                      (hi (bswap 64 (mem-read 64 (+ cur 8)))))
                                  (declare (type (unsigned-byte 64) lo hi))
                                  (setq cur (+ cur 16))
                                  (gif-packed g d hi lo)))))
                       (setq done (+ done k) nloop (- nloop k))
                       (setf (gif-qwords f) (wrap 64 (+ (gif-qwords f) k))
                             (gif-nloop f) nloop)
                       (when (= nloop 0) (setf (gif-active f) 0)))
                     (let* ((avail (+ (* (- nloop 1) nreg) (- nreg ri)))
                            (k (min rem avail)))
                       (declare (type (unsigned-byte 32) avail k))
                       (dotimes (i k)
                         (let ((d (ldb (byte 4 (ash ri 2)) regs))
                               (lo (bswap 64 (mem-read 64 cur)))
                               (hi (bswap 64 (mem-read 64 (+ cur 8)))))
                           (declare (type (unsigned-byte 8) d) (type (unsigned-byte 64) lo hi))
                           (setq cur (+ cur 16))
                           (cond ((= d 14) (gs-write g (ldb (byte 8 0) hi) lo))
                                 ((or (= d 15) (= d 11)) nil)
                                 (t (gif-packed g d hi lo))))
                         (setq ri (+ ri 1))
                         (when (= ri nreg)
                           (setq ri 0 nloop (- nloop 1))))
                       (setq done (+ done k))
                       (setf (gif-qwords f) (wrap 64 (+ (gif-qwords f) k))
                             (gif-ri f) ri (gif-nloop f) nloop)
                       (when (= nloop 0) (setf (gif-active f) 0))))))
              (1 ;; REGLIST: 2 register writes per qword, hoisted nreg/regs/ri/nloop
               (let* ((nreg (gif-nreg f)) (regs (gif-regs f)) (ri (gif-ri f)) (nloop (gif-nloop f))
                      (rem-writes (+ (* (- nloop 1) nreg) (- nreg ri)))
                      (k (min rem (ash (+ rem-writes 1) -1))))
                 (declare (type (unsigned-byte 8) nreg ri) (type (unsigned-byte 64) regs)
                          (type (unsigned-byte 32) nloop rem-writes k))
                 (dotimes (i k)
                   (let ((lo (bswap 64 (mem-read 64 cur)))
                         (hi (bswap 64 (mem-read 64 (+ cur 8))))
                         (d0 (ldb (byte 4 (ash ri 2)) regs)))
                     (declare (type (unsigned-byte 64) lo hi) (type (unsigned-byte 8) d0))
                     (setq cur (+ cur 16))
                     (when (<= d0 13) (gs-write g d0 lo))
                     (setq ri (+ ri 1))
                     (when (= ri nreg) (setq ri 0 nloop (- nloop 1)))
                     (when (> nloop 0)
                       (let ((d1 (ldb (byte 4 (ash ri 2)) regs)))
                         (declare (type (unsigned-byte 8) d1))
                         (when (<= d1 13) (gs-write g d1 hi))
                         (setq ri (+ ri 1))
                         (when (= ri nreg) (setq ri 0 nloop (- nloop 1)))))))
                 (setq done (+ done k))
                 (setf (gif-qwords f) (wrap 64 (+ (gif-qwords f) k))
                       (gif-ri f) ri (gif-nloop f) nloop)
                 (when (= nloop 0) (setf (gif-active f) 0))))
              (t ;; IMAGE: bulk HWREG transfer
               (let ((k (min rem (gif-nloop f))))
                 (declare (type (unsigned-byte 32) k))
                 (gs-hwreg-bulk g cur (ash k 1))
                 (setq cur (+ cur (ash k 4)) done (+ done k))
                 (setf (gif-qwords f) (wrap 64 (+ (gif-qwords f) k))
                       (gif-nloop f) (- (gif-nloop f) k))
                 (when (= (gif-nloop f) 0) (setf (gif-active f) 0))))))))
    done))

(defun gif-image-bulk (f g ea qwc)
  "When F is active in IMAGE mode, feed up to QWC contiguous little-endian quadwords from flat address EA
   directly into G's HWREG in bulk -> quadwords consumed (0 if F is not active in IMAGE mode)"
  (declare (type gif f) (type gsm g) (type (unsigned-byte 64) ea) (type (unsigned-byte 32) qwc))
  (if (and (= (gif-active f) 1) (= (gif-flg f) 2) (> qwc 0))
      (let ((k (min qwc (gif-nloop f))))
        (declare (type (unsigned-byte 32) k))
        (gs-hwreg-bulk g ea (ash k 1))
        (setf (gif-qwords f) (wrap 64 (+ (gif-qwords f) k))
              (gif-nloop f) (- (gif-nloop f) k))
        (when (= (gif-nloop f) 0)
          (setf (gif-active f) 0))
        k)
      0))
