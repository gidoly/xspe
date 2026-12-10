;;;; io.lisp - SM53 attributes and system values: ALD, AST, IPA, OUT, S2R and PIXLD, for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The spaces are the lane's (state.lisp): AIN and AOUT, the input and
;;;; output attributes, a word for each 4-byte attribute address 0x000-0x3FC
;;;; ([SCARLETNX] sm53_io.sail's header: 0x60 the primitive's number, 0x64
;;;; the layer, 0x68 the viewport, 0x6c the point size, 0x70 the position,
;;;; 0x80-0x27f the generics, 0x2c0 the clip distances, 0x2f8 the instance,
;;;; 0x2fc the vertex); SV, the system registers by S2R's number; PIX, the
;;;; pixel values by PIXLD's. Which words a program reads and writes is its
;;;; header's (the SPH's IMAP and OMAP, src/isa/sm53/sph.lisp).
;;;;
;;;; A pixel program's AIN word is what the interpolator gives for that word
;;;; at the lane's sample, for the mode the SPH sets: the value itself for a
;;;; constant or screen-linear word, the value over w for a perspective one,
;;;; which IPA's multiply mode then multiplies by Rb (the program's 1/(1/w),
;;;; [MESAGM107] emitIPA: NV50_IR_INTERP_PERSPECTIVE is mode 1). So IPA is a
;;;; read of the space and one product, and the interpolation itself is the
;;;; draw's.
;;;;
;;;; Fields ([MESAGM107] emitALD ... emitS2R, [ENVYGM107] gm107.c;
;;;; tools/sailscaf/sm53.names; sm53_witness checks them):
;;;;
;;;;   ALD  SIZE+1 words from Ra + OFFSET (a byte address) to Rd..; OUTPUT
;;;;        reads AOUT (a control program's own outputs); RC the vertex of
;;;;        a stage between the vertex and pixel stages; PATCH a patch word
;;;;   AST  SIZE+1 words of Rd.. to AOUT at Ra + OFFSET; RC and PATCH as ALD
;;;;   IPA  the word at ATTR (IDX: Ra + ATTR), MODE 0 pass, 1 multiply, 2
;;;;        constant, 3 sc; SAMPLE 0 default, 1 centroid, 2 offset (Rc);
;;;;        SAT; PRED-D a predicate it writes
;;;;   OUT  emits (EMIT) or cuts (CUT) a geometry program's vertex
;;;;   S2R  the system register SR
;;;;   PIXLD  the value MODE (1 the coverage mask, 2 covered, 3 the offset,
;;;;        4 the centroid's offset, 5 the sample's index) at Ra + OFFSET,
;;;;        PRED-D a predicate it writes
;;;;
;;;; Not described (refused, :not-described): a vertex or patch word (RC
;;;; other than RZ, PATCH; the stages between are later), an address past
;;;; 0x3FC, IPA's sc mode and its offset sample mode, a predicate written
;;;; (PRED-D other than PT, which Mesa always writes), OUT (geometry is
;;;; later), PIXLD's value 0 and an address other than RZ + 0. The low two
;;;; bits of an address are dropped, as ScarletNX's translator drops them.
;;;;
;;;; HYPOTHESIS: IPA's IDX form reads Ra + ATTR, as Mesa's emitter writes
;;;; both; envytools prints only Ra for it, and ScarletNX reads Ra alone.
;;;; The two agree where ATTR is 0. The centroid sample mode reads AIN as
;;;; the default does: where the sample lies is the interpolator's, so the
;;;; draw gives AIN for it.

(in-package :isa.sm53)

;;; the system registers ([ENVYGM107] sys_sr, [MESAGM107] emitSYS)
(defconstant +sr-laneid+ #x00)
(defconstant +sr-clock+ #x01)
(defconstant +sr-vertex-count+ #x10)
(defconstant +sr-invocation-id+ #x11)
(defconstant +sr-y-direction+ #x12)
(defconstant +sr-thread-kill+ #x13)
(defconstant +sr-invocation-info+ #x1d)
(defconstant +sr-tid+ #x20)
(defconstant +sr-tid-x+ #x21)
(defconstant +sr-tid-y+ #x22)
(defconstant +sr-tid-z+ #x23)
(defconstant +sr-ctaid-x+ #x25)
(defconstant +sr-ctaid-y+ #x26)
(defconstant +sr-ctaid-z+ #x27)
(defconstant +sr-eqmask+ #x38)
(defconstant +sr-ltmask+ #x39)
(defconstant +sr-lemask+ #x3a)
(defconstant +sr-gtmask+ #x3b)
(defconstant +sr-gemask+ #x3c)
(defconstant +sr-clocklo+ #x50)
(defconstant +sr-clockhi+ #x51)

;;; the words of the spaces, by a byte address (its low two bits dropped)
(defmacro ain-word (a) `(aref (sm53-ain cpu) (ash ,a -2)))
(defmacro aout-word (a) `(aref (sm53-aout cpu) (ash ,a -2)))

;; the address register RA, RZ (255) read as 0 in the description: the GPR file's slot 255 is 0
;; already (:zero), but the test on the field gives the variant with a constant address that a
;; translator maps onto its stage's interface. Only the address of ALD, AST and IPA has it: as a
;; :zero-reads of the file it gave every instruction a variant for each register field (the
;; step 9f question on RZ)
(defmacro attr-base (ra) `(if (= ,ra 255) 0 (reg gpr ,ra)))

;; BODY unless the words from byte address A to A + 4 N are past the space
(defmacro with-attr ((a n) &body body)
  `(if (> (+ ,a (* 4 ,n)) (* 4 +attr-words+))
       (raise :not-described)
       (progn ,@body)))

;;; ---- ALD, AST ([SCARLETNX] execute_ALD, execute_AST) ---------------------------
(defsm53 ald (:doc "ALD: attribute words to registers")
  (let ((a (logandc2 (wrap 32 (+ (attr-base ra) offset)) 3)) (n (+ size 1)))
    (if (or (= patch 1) (/= rc 255))
        (raise :not-described)
        (with-attr (a n)
          (dotimes (k n)
            (set-reg gpr (wrap 8 (+ rd k))
                     (if (= output 1) (aout-word (+ a (* 4 k))) (ain-word (+ a (* 4 k))))))))))

(defsm53 ast (:doc "AST: registers to output attribute words")
  (let ((a (logandc2 (wrap 32 (+ (attr-base ra) offset)) 3)) (n (+ size 1)))
    (if (or (= patch 1) (/= rc 255))
        (raise :not-described)
        (with-attr (a n)
          (dotimes (k n)
            (setf (aout-word (+ a (* 4 k))) (reg gpr (wrap 8 (+ rd k)))))))))

;;; ---- IPA ([SCARLETNX] execute_IPA) ---------------------------------------------
(defsm53 ipa (:doc "IPA: an interpolated input attribute word")
  (let ((a (logandc2 (if (= idx 1) (wrap 32 (+ (attr-base ra) attr)) attr) 3)))
    (if (or (= mode 3) (>= sample 2) (/= pred-d 7))
        (raise :not-described)
        (with-attr (a 1)
          (let ((v (ain-word a)))
            (set-reg gpr rd (gpu-sat :f32 (if (= mode 1) (fmul :f32 :rne v (reg gpr rb)) v) sat)))))))

;;; ---- OUT ([SCARLETNX] execute_OUT): a geometry program's, not described yet ----
(defsm53 out-r (:doc "OUT: a geometry program's emit or cut") (raise :not-described))
(defsm53 out-c (:doc "OUT: a geometry program's emit or cut") (raise :not-described))
(defsm53 out-i (:doc "OUT: a geometry program's emit or cut") (raise :not-described))

;;; ---- ISBERD ([SCARLETNX] execute_ISBERD) ---------------------------------------
;;; HYPOTHESIS: derived from [SCARLETNX] sm53_io.sail (unverified against GM20B hardware capture).
(defsm53 isberd (:doc "ISBERD: read from vertex stage buffer") (set-reg gpr rd (reg gpr ra)))

;;; ---- S2R ([SCARLETNX] execute_S2R) ---------------------------------------------
;; the lane's number and its masks from the lane; the others from SV
(defsm53 s2r (:doc "S2R: a system register")
  (let ((lane (sm53-lane cpu)))
    (set-reg gpr rd
             (case sr
               (#x00 lane)
               (#x38 (ash 1 lane))
               (#x39 (- (ash 1 lane) 1))
               (#x3a (wrap 32 (- (ash 2 lane) 1)))
               (#x3b (wrap 32 (lognot (- (ash 2 lane) 1))))
               (#x3c (wrap 32 (lognot (- (ash 1 lane) 1))))
               (t (aref (sm53-sv cpu) sr))))))

;;; ---- PIXLD ([SCARLETNX] execute_PIXLD) -----------------------------------------
(defsm53 pixld (:doc "PIXLD: a pixel value")
  (cond ((>= mode 6) (raise :illegal))
        ((or (= mode 0) (/= ra 255) (/= offset 0) (/= pred-d 7)) (raise :not-described))
        (t (set-reg gpr rd (aref (sm53-pix cpu) mode)))))
