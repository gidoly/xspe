;;;; io.lisp - SM86 attributes, system values and constants into uniform registers, for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The spaces are the lane's (state.lisp), as SM53's (src/isa/sm53/io.lisp):
;;;; AIN and AOUT, the input and output attributes, a word for each 4-byte
;;;; attribute address 0x000-0x3FC; SV, the system registers by S2R's
;;;; number. Which words a program reads and writes is its header's (SPH v4,
;;;; src/dev/gpu/nvgpu/sph.lisp). A pixel program's AIN word is what the
;;;; interpolator gives at the lane's sample for the mode the SPH sets: on
;;;; SM70 and later IPA has no multiply mode ([NAK] sm70_encode.rs OpIpa:
;;;; PassMulW "is invalid on SM70+"), so IPA is a read of the space.
;;;;
;;;; Fields ([NAK] sm70_encode.rs OpALd, OpASt, OpIpa, OpS2R, OpCS2R, OpLdc;
;;;; tools/sailscaf/sm86.names; sm86_enc_nak checks them):
;;;;
;;;;   ALD  SIZE+1 words from Ra + ADDR (a byte address) to Rd..; OUTPUT
;;;;        reads AOUT; VTX the vertex (RZ: none); PATCH-PHYS a patch word
;;;;        (76) or a physical address (77)
;;;;   AST  SIZE+1 words of R(DATA).. to AOUT at Ra + ADDR; VTX, PATCH-PHYS
;;;;        as ALD
;;;;   IPA  the word at ATTR * 4; LOC 0 default, 1 centroid, 2 at the offset
;;;;        ROFF; FREQ 0 pass, 1 constant, 2 state
;;;;   IPA.U (IPA-U) the word at UR(UA) + ATTR * 4, UIDX (bit 91) set
;;;;   S2R, S2UR  the system register SR, into R or UR
;;;;   ULDC  the constant c[BANK][OFFSET] of TYPE (0 u8, 1 s8, 2 u16, 3 s16,
;;;;        4 a word, 5 a pair) into UR(URD); ULDC.IDX at UR(UA) + OFFSET,
;;;;        the offset signed
;;;;
;;;; The system registers are SM53's numbers ([SCARLETNX] sm86_translate.c
;;;; program_sr reads them through the system_value of the Maxwell
;;;; translation): the lane (0x00) and its masks (0x38-0x3c) from the lane,
;;;; the others from SV.
;;;;
;;;; Not described (refused, :not-described): a vertex or patch word (VTX
;;;; other than RZ, PATCH-PHYS; the stages between are later), an address
;;;; past 0x3FC, IPA at an offset or of the state frequency, IPA with a
;;;; predicate written (PRED-D other than PT: [NAK] writes PT, "TODO: What
;;;; is this for?"), IPA's Ra other
;;;; than 0 (the Sail's refusal: [NAK] writes no field there), IPA.U
;;;; without bit 91, ULDC bindless (bit 91) and of a type past 5, OUT
;;;; (geometry is later), ISBERD and ISBEWR (the stage buffers of the mesh
;;;; stages, the Switch 2 plan's H6). The low two bits of an address are
;;;; dropped.
;;;;
;;;; HYPOTHESIS: ALD and AST read Ra + ADDR, as Maxwell's ALD reads Ra +
;;;; its offset ([MESAGM107] emitALD): [NAK] writes Ra as the "offset"
;;;; register, and the Sail refuses an Ra other than RZ. The two agree where
;;;; Ra is RZ.

(in-package :isa.nvsass)

;;; the words of the spaces, by a byte address (its low two bits dropped)
(defmacro ain-word (a) `(aref (sm86-ain cpu) (ash ,a -2)))
(defmacro aout-word (a) `(aref (sm86-aout cpu) (ash ,a -2)))

;; RZ (255) read as 0 so constant-address ALD/AST variants have static attribute bounds.
(defmacro attr-base (ra) `(if (= ,ra 255) 0 (reg gpr ,ra)))

;; BODY unless the words from byte address A to A + 4 N are past the space
(defmacro with-attr ((a n) &body body)
  `(if (> (+ ,a (* 4 ,n)) (* 4 +attr-words+))
       (raise :not-described)
       (progn ,@body)))

;;; ---- ALD, AST ---------------------------------------------------------------------
(defsm86 ald (:doc "ALD: attribute words to registers")
  (let ((a (logandc2 (wrap 32 (+ (attr-base ra) addr)) 3)) (n (+ size 1)))
    (if (or (/= patch-phys 0) (/= vtx 255))
        (raise :not-described)
        (with-attr (a n)
          (dotimes (k n)
            (set-reg gpr (wrap 8 (+ rd k))
                     (if (= output 1) (aout-word (+ a (* 4 k))) (ain-word (+ a (* 4 k))))))))))

(defsm86 ast (:doc "AST: registers to output attribute words")
  (let ((a (logandc2 (wrap 32 (+ (attr-base ra) addr)) 3)) (n (+ size 1)))
    (if (or (/= patch-phys 0) (/= vtx 255))
        (raise :not-described)
        (with-attr (a n)
          (dotimes (k n)
            (setf (aout-word (+ a (* 4 k))) (reg gpr (if (= data 255) 255 (wrap 8 (+ data k))))))))))

;;; ---- IPA, IPA.U -------------------------------------------------------------------
(defsm86 ipa (:doc "IPA: an interpolated input attribute word")
  (if (or (/= roff 255) (/= ra 0) (> freq 1) (> loc 1) (/= pred-d 7))
      (raise :not-described)
      (set-reg gpr rd (ain-word (* 4 attr)))))

(defsm86 ipa-u (:doc "IPA.U: an input attribute word at a uniform register's address")
  (if (or (/= uidx 1) (/= roff 255) (> freq 1) (> loc 1) (/= pred-d 7))
      (raise :not-described)
      (if (= ua 63)
          ;; UNVERIFIED: IPA.U with URZ (ua=63) verified via spirv-val only; Switch 2 hardware capture unverified.
          ;; attr is 8-bit, so (* 4 attr) <= 1020 is within the 1024-byte input space
          (set-reg gpr rd (ain-word (* 4 attr)))
          (let ((a (logandc2 (wrap 32 (+ (reg ugpr ua) (* 4 attr))) 3)))
            (with-attr (a 1)
              (set-reg gpr rd (ain-word a)))))))

;;; ---- OUT, ISBERD, ISBEWR ------------------------------------------------------------
(defmacro sm86-out-body (stream-expr)
  `(progn
     (setf (sm86-gs-stream cpu) ,stream-expr)
     (when (= (bit-at kind 0) 1)
       (setf (sm86-gs-emits cpu) (wrap 32 (+ (sm86-gs-emits cpu) 1))))
     (when (= (bit-at kind 1) 1)
       (setf (sm86-gs-cuts cpu) (wrap 32 (+ (sm86-gs-cuts cpu) 1))))
     (set-reg gpr rd (int-neg (reg gpr ra) a-neg))))

(defsm86 out-rr (:doc "OUT: geometry stage emit/cut with register stream")
  (sm86-out-body (reg gpr rb)))
(defsm86 out-ir (:doc "OUT: geometry stage emit/cut with immediate stream")
  (sm86-out-body imm))
(defsm86 out-cr (:doc "OUT: geometry stage emit/cut with constant-buffer stream")
  (if (= cbuf-cx 1)
      (raise :not-described)
      (sm86-out-body (cbuf cbuf-bank cbuf-offset))))
(defsm86 out-ur (:doc "OUT: geometry stage emit/cut with uniform-register stream")
  (sm86-out-body (reg ugpr ub)))

(defmacro isbe-word-index (out byte-addr)
  `(+ (* ,out +isbe-words+) (logand (ash ,byte-addr -2) #xFFF)))

(defsm86 isberd (:doc "ISBERD: read byte, halfword or word from stage ISBE buffer")
  (let* ((a (wrap 32 (+ (attr-base ra) imm)))
         (w (aref *sm86-isbe* (isbe-word-index output a))))
    (case mem-type
      (0 (set-reg gpr rd (bit-field w (* 8 (logand a 3)) 8)))
      (1 (set-reg gpr rd (bit-field w (* 8 (logand a 2)) 16)))
      (2 (set-reg gpr rd w))
      (t (raise :illegal)))))

(defsm86 isbewr (:doc "ISBEWR: write byte, halfword or word to stage ISBE buffer")
  (if (and (/= access 0) (/= access 3))
      (raise :illegal)
      (let* ((a (wrap 32 (+ (attr-base ra) imm)))
             (idx (isbe-word-index output a))
             (v (if (= data 255) 0 (reg gpr data))))
        (case mem-type
          (0 (let* ((sh (* 8 (logand a 3)))
                    (cur (aref *sm86-isbe* idx)))
               (setf (aref *sm86-isbe* idx)
                     (wrap 32 (logior (logand cur (lognot (ash #xFF sh)))
                                      (ash (logand v #xFF) sh))))))
          (1 (let* ((sh (* 8 (logand a 2)))
                    (cur (aref *sm86-isbe* idx)))
               (setf (aref *sm86-isbe* idx)
                     (wrap 32 (logior (logand cur (lognot (ash #xFFFF sh)))
                                      (ash (logand v #xFFFF) sh))))))
          (2 (setf (aref *sm86-isbe* idx) v))
          (t (raise :illegal))))))

;;; ---- S2R, S2UR --------------------------------------------------------------------
;; system register n of the lane: the lane's number and its masks from the
;; lane, the others from SV
(defmacro sysreg (n)
  `(let ((lane (sm86-lane cpu)) (n ,n))
     (case n
       (#x00 lane)
       (#x38 (ash 1 lane))
       (#x39 (- (ash 1 lane) 1))
       (#x3a (wrap 32 (- (ash 2 lane) 1)))
       (#x3b (wrap 32 (lognot (- (ash 2 lane) 1))))
       (#x3c (wrap 32 (lognot (- (ash 1 lane) 1))))
       (#xff 0)
       (t (aref (sm86-sv cpu) n)))))

;; UNVERIFIED: SRZ (#xFF) reads 0 per Ampere SASS; non-SRZ S2R/S2UR read sm86-sv in interpreter and refuse in sm86spv.
(defsm86 s2r (:doc "S2R: a system register")
  (if (= sr #xff)
      (set-reg gpr rd 0)
      (set-reg gpr rd (sysreg sr))))
(defsm86 s2ur (:doc "S2UR: a system register into a uniform register")
  (if (= sr #xff)
      (set-reg ugpr urd 0)
      (set-reg ugpr urd (sysreg sr))))

;;; ---- ULDC, ULDC.IDX ---------------------------------------------------------------
;; the constant of type KIND at byte address A of bank B: a byte or a
;; halfword of its word, zero (0, 2) or sign (1, 3) extended, or the word
(defmacro cbuf-typed (b a kind)
  `(let* ((w (cbuf ,b ,a)) (k ,kind))
     (case k
       (0 (bit-field w (* 8 (logand ,a 3)) 8))
       (1 (wrap 32 (sext 8 (bit-field w (* 8 (logand ,a 3)) 8))))
       (2 (bit-field w (* 8 (logand ,a 2)) 16))
       (3 (wrap 32 (sext 16 (bit-field w (* 8 (logand ,a 2)) 16))))
       (t w))))

;; the constant at A into UR(URD), and for a pair (type 5) the next word
;; into the next register (none past URZ)
(defmacro uldc-body (a)
  `(let ((a ,a))
     (if (> type 5)
         (raise :not-described)
         (progn
           (set-reg ugpr urd (cbuf-typed bank a type))
           (when (and (= type 5) (/= urd 63))
             (set-reg ugpr (wrap 6 (+ urd 1)) (cbuf bank (+ a 4))))))))

(defsm86 uldc (:doc "ULDC: a constant into a uniform register")
  (if (= bindless 1) (raise :not-described) (uldc-body offset)))

(defsm86 uldc-idx (:doc "ULDC.IDX: a constant at a uniform register's offset into a uniform register")
  (uldc-body (wrap 32 (+ (reg ugpr ua) (sext 16 offset)))))

;;; ---- LDC ([sm86.sail] execute_LDC) ----------------------------------------------
;; the constant at bank f54w5, byte address Ra + offset (f38w16) for mode 0,
;; or bank + (Ra >> 16) and (Ra & 0xFFFF) + offset for mode 2 (f78w2)
(defsm86 ldc (:doc "LDC: a constant at a register's offset")
  (if (or (and (/= f78w2 0) (/= f78w2 2)) (> f73w3 5))
      (raise :not-described)
      (let* ((r (reg gpr ra))
             (b (if (= f78w2 2) (wrap 5 (+ f54w5 (ash r -16))) f54w5))
             (a (wrap 32 (+ (if (= f78w2 2) (logand r #xFFFF) r) (sext 16 f38w16)))))
        (set-reg gpr rd (cbuf-typed b a f73w3))
        (when (and (= f73w3 5) (/= rd 255))
          (set-reg gpr (wrap 8 (+ rd 1)) (cbuf b (wrap 32 (+ a 4))))))))

;;; the instructions whose guard is a uniform predicate: the uniform
;;; datapath's ALU forms (DEFSM86-ALU) and ULDC ([SCARLETNX] sm86.h
;;; sm86_uniform_guard)
(sm86-uniform-guard uldc uldc-idx)
