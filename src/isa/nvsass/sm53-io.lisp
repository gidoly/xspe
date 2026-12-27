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
;;;; header's (the SPH's IMAP and OMAP, src/dev/gpu/nvgpu/sph.lisp).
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
;;;; Not described (refused, :not-described): a patch word with non-RZ vertex
;;;; index RC, an address past 0x3FC, IPA's sc mode and its reserved sample
;;;; mode 3, a predicate written (PRED-D other than PT, which Mesa always
;;;; writes), PIXLD's value 0 and an address other than RZ + 0. The low two
;;;; bits of an address are dropped, as ScarletNX's translator drops them.
;;;;
;;;; HYPOTHESIS: IPA's IDX form reads Ra + ATTR, as Mesa's emitter writes
;;;; both; envytools prints only Ra for it, and ScarletNX reads Ra alone.
;;;; The two agree where ATTR is 0. Both the centroid (1) and offset (2)
;;;; sample modes read AIN as the default does (matching ScarletNX): where
;;;; the sample lies is the interpolator's, so the draw gives AIN for it.

(in-package :isa.nvsass)

;;; the system registers ([ENVYGM107] sys_sr, [MESAGM107] emitSYS)
(defconstant +sr-laneid+ #x00)
(defconstant +sr-clock+ #x01)
(defconstant +sr-vertex-count+ #x10)
(defconstant +sr-invocation-id+ #x11)
(defconstant +sr-y-direction+ #x12)
(defconstant +sr-thread-kill+ #x13)
(defconstant +sr-invocation-info+ #x1d)
(defconstant +sr-wscalefactor-xy+ #x1e)
(defconstant +sr-wscalefactor-z+ #x1f)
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
    (if (and (/= rc 255) (or (= patch 1) (= output 1)))
        (raise :not-described)
        (with-attr (a n)
          (let ((v (if (/= rc 255) (reg gpr rc) 0)))
            (declare (type (unsigned-byte 32) v))
            (set-reg gpr rd
                     (cond ((= output 1) (aout-word a))
                           ((/= rc 255) (shade-input-v (ash a -2) v))
                           (t (ain-word a))))
            (when (>= size 1)
              (set-reg gpr (wrap 8 (+ rd 1))
                       (cond ((= output 1) (aout-word (+ a 4)))
                             ((/= rc 255) (shade-input-v (ash (+ a 4) -2) v))
                             (t (ain-word (+ a 4))))))
            (when (>= size 2)
              (set-reg gpr (wrap 8 (+ rd 2))
                       (cond ((= output 1) (aout-word (+ a 8)))
                             ((/= rc 255) (shade-input-v (ash (+ a 8) -2) v))
                             (t (ain-word (+ a 8))))))
            (when (>= size 3)
              (set-reg gpr (wrap 8 (+ rd 3))
                       (cond ((= output 1) (aout-word (+ a 12)))
                             ((/= rc 255) (shade-input-v (ash (+ a 12) -2) v))
                             (t (ain-word (+ a 12)))))))))))

(defsm53 ast (:doc "AST: registers to output attribute words")
  (let ((a (logandc2 (wrap 32 (+ (attr-base ra) offset)) 3)) (n (+ size 1)))
    (if (and (= patch 1) (/= rc 255))
        (raise :not-described)
        (with-attr (a n)
          (if (/= rc 255)
              (let ((v (reg gpr rc)))
                (shade-mesh-out-store (ash a -2) v (reg gpr rd))
                (when (>= size 1) (shade-mesh-out-store (ash (+ a 4) -2) v (reg gpr (wrap 8 (+ rd 1)))))
                (when (>= size 2) (shade-mesh-out-store (ash (+ a 8) -2) v (reg gpr (wrap 8 (+ rd 2)))))
                (when (>= size 3) (shade-mesh-out-store (ash (+ a 12) -2) v (reg gpr (wrap 8 (+ rd 3))))))
              (progn
                (setf (aout-word a) (reg gpr rd))
                (when (>= size 1) (setf (aout-word (+ a 4)) (reg gpr (wrap 8 (+ rd 1)))))
                (when (>= size 2) (setf (aout-word (+ a 8)) (reg gpr (wrap 8 (+ rd 2)))))
                (when (>= size 3) (setf (aout-word (+ a 12)) (reg gpr (wrap 8 (+ rd 3)))))))))))

;;; ---- IPA ([SCARLETNX] execute_IPA) ---------------------------------------------
(defsm53 ipa (:doc "IPA: an interpolated input attribute word")
  (let ((a (logandc2 (if (= idx 1) (wrap 32 (+ (attr-base ra) attr)) attr) 3)))
    (if (or (= mode 3) (= sample 3) (/= pred-d 7))
        (raise :not-described)
        (with-attr (a 1)
          (let ((v (ain-word a)))
            (set-reg gpr rd (gpu-sat :f32 (if (= mode 1) (fmul :f32 :rne v (reg gpr rb)) v) sat)))))))

;;; ---- OUT ([SCARLETNX] execute_OUT, envytools gm107.c:1875,:1907): geometry stage vertex emit and primitive cut
(defmacro sm53-out (stream)
  `(progn
     (smem-write nil 2 32 (wrap 32 ,stream) (wrap 32 (logior emit (ash cut 1))) :barrier)
     (set-reg gpr rd 0)))
(defsm53 out-r (:doc "OUT: a geometry program's emit or cut (register stream)") (sm53-out (reg gpr rb)))
(defsm53 out-c (:doc "OUT: a geometry program's emit or cut (cbuf stream)") (sm53-out (b-cbuf)))
(defsm53 out-i (:doc "OUT: a geometry program's emit or cut (immediate stream)") (sm53-out f20w2))

;;; ---- ISBERD ([SCARLETNX] execute_ISBERD) ---------------------------------------
;;; HYPOTHESIS: derived from [SCARLETNX] sm53_io.sail (unverified against GM20B hardware capture).
(defsm53 isberd (:doc "ISBERD: read from vertex stage buffer") (set-reg gpr rd (reg gpr ra)))

;;; ---- S2R ([SCARLETNX] execute_S2R) ---------------------------------------------
;; the lane's number and its masks from the lane; the others from SV
(defsm53 s2r (:doc "S2R: a system register")
  (cond ((or (= sr #xff) (= sr #x13)) (set-reg gpr rd 0))
        ((= sr #x11) (set-reg gpr rd (ain-word #x3f4)))
        ((= sr #x12) (set-reg gpr rd (ain-word #x3f8)))
        ((or (= sr #x1e) (= sr #x1f)) (set-reg gpr rd #x3f800000))
        (t (let ((lane (reg lane)))
             (set-reg gpr rd
                      (case sr
                        (#x00 lane)
                        (#x38 (wrap 32 (ash 1 lane)))
                        (#x39 (wrap 32 (- (ash 1 lane) 1)))
                        (#x3a (logior (wrap 32 (ash 1 lane)) (wrap 32 (- (ash 1 lane) 1))))
                        (#x3b (wrap 32 (lognot (logior (wrap 32 (ash 1 lane)) (wrap 32 (- (ash 1 lane) 1))))))
                        (#x3c (wrap 32 (lognot (wrap 32 (- (ash 1 lane) 1)))))
                        (t (reg sv sr))))))))

;;; ---- PIXLD ([SCARLETNX] execute_PIXLD) -----------------------------------------
(defsm53 pixld (:doc "PIXLD: a pixel value")
  (cond ((>= mode 6) (raise :illegal))
        ((or (= mode 0) (/= ra 255) (/= offset 0) (/= pred-d 7)) (raise :not-described))
        ((= mode 5) (set-reg gpr rd (ain-word #x3f4)))
        (t (set-reg gpr rd (aref (sm53-pix cpu) mode)))))

;;; ---- VOTE, SHFL, BAR, CS2R, MEMBAR ([SCARLETNX] sm53_thread.sail) ---------

;; VOTE: warp predicate vote ([SCARLETNX] sm53_thread.sail). Mode f48w2: 0=ALL,
;; 1=ANY, 2=EQ, 3=refused; source predicate f39w3 negated by b42; writes 32-bit
;; ballot mask to Rd and vote result predicate to f45w3. Expressed via the
;; host-neutral 32-lane sub-warp ballot primitives so ALL/ANY/EQ stay exact on
;; Wave64 hosts and in multi-lane warp execution (sm53-vote-view, sm53-exec.lisp).
(defsm53 vote (:doc "VOTE: warp predicate vote")
  (if (= f48w2 3)
      (raise :not-described)
      (let* ((val (pred-neg f39w3 b42))
             (mask (shade-warp-ballot val))
             (active (shade-warp-active))
             (res (case f48w2
                    (0 (if (= mask active) 1 0))
                    (1 (if (/= mask 0) 1 0))
                    (t (if (or (= mask 0) (= mask active)) 1 0)))))
        (set-pred f45w3 res)
        (set-reg gpr rd mask))))

;; SHFL: single-lane shuffle ([SCARLETNX] sm53_thread.sail LaneModel()); index
;; is rb (bits 20-27) or 5-bit immediate (b28 = 1), clamp/seg mask is register
;; bits 39-46 or 13-bit immediate f34w13 (b29 = 1). Writes valid predicate to
;; f48w3 and the source lane's Ra to Rd, or this lane's own where the source is
;; not valid or does not run the instruction. A lane stepped with no warp reads
;; its own ([SCARLETNX] sm53_thread.sail); the warp step gives the others'
;; (*SM53-SHFL-RA*, exec.lisp). SHFL.BFLY across a warp: a GTX 1050 (nvrm_sm61_hw)
(defsm53 shfl (:doc "SHFL: warp lane shuffle")
  (if (and (= b28 1) (= b29 1) (= (logand (ash f34w13 -8) #x1F) #x1C) (= (logand f34w13 3) 3)
           (or (= f30w2 0) (and (= f30w2 3) (<= (bit-field rb 0 5) 3))))
      (progn
        (set-pred f48w3 1)
        (set-reg gpr rd
                 (if (= f30w2 0)
                     (case (bit-field rb 0 2)
                       (0 (shade-quad-bcast (reg gpr ra) 0))
                       (1 (shade-quad-bcast (reg gpr ra) 1))
                       (2 (shade-quad-bcast (reg gpr ra) 2))
                       (t (shade-quad-bcast (reg gpr ra) 3)))
                     (case (bit-field rb 0 5)
                       (1 (shade-quad-swap (reg gpr ra) 0))
                       (2 (shade-quad-swap (reg gpr ra) 1))
                       (3 (shade-quad-swap (reg gpr ra) 2))
                       (t (reg gpr ra))))))
      (let* ((index (if (= b28 1) (bit-field rb 0 5) (logand (reg gpr (logand rb 255)) #x1F)))
             (mask (if (= b29 1) f34w13 (reg gpr (bit-field f34w13 5 8))))
             (lane (logand (reg lane) 31))
             (seg (logand (ash mask -8) #x1F))
             (min-lane (logand lane seg))
             (max-lane (logior min-lane (logand mask (logxor seg #x1F))))
             (src (cond ((= f30w2 0) (logior min-lane (logand index (logxor seg #x1F))))
                        ((= f30w2 1) (wrap 32 (- lane index)))
                        ((= f30w2 2) (wrap 32 (+ lane index)))
                        ((= f30w2 3) (logxor lane index))
                        (t 0)))
             (valid (if (= f30w2 1)
                        (if (and (>= lane max-lane) (>= (- lane max-lane) index)) 1 0)
                        (if (<= (wrap 32 src) (wrap 32 max-lane)) 1 0)))
             (val (reg gpr ra))
             (got (shade-warp-shfl val (logand src #x1F))))
        (set-pred f48w3 valid)
        (set-reg gpr rd (if (= valid 1) got val)))))

;; BAR: barrier synchronization across the workgroup ([SCARLETNX] forms.c).
;; BAR.SYNC 0: bop-hi=0, bop-lo=0, rop=0, barrier 0 imm or RZ, thread count 0 imm or RZ.
;; BAR.RED.{POPC,AND,OR} 0: bop-hi=1, bop-lo=0, rop in {0 POPC, 1 AND, 2 OR},
;; source predicate pa inverted by b42; POPC writes Rd, AND/OR write Pd. Discarded targets
;; (Rd = RZ / Pd = PT) reduce to BAR.SYNC 0.
(defsm53enc bar "1111000010101... pd:3 count-imm:1 bar-imm:1 b42:1 pa:3 .. rop:2 . bop-hi:1 bop-lo:1 count:12 pred-not:1 pred:3 ra:8 rd:8"
  :sail "execute_BAR" :form 0)
(defsm53 bar (:doc "BAR: barrier synchronization and reduction")
  (cond ((and (= bop-hi 0) (= bop-lo 0) (= rop 0)
              (= ra (* (- 1 bar-imm) 255))
              (= count (* (- 1 count-imm) 255)))
         (smem-write nil 1 32 0 0 :barrier))
        ((and (= bop-hi 1) (= bop-lo 0) (< rop 3)
              (= ra (* (- 1 bar-imm) 255))
              (= count (* (- 1 count-imm) 255)))
         (let ((val (pred-neg pa b42)))
           (cond ((= rop 0)
                  (if (= rd 255)
                      (smem-write nil 1 32 0 0 :barrier)
                      (set-reg gpr rd (shade-bar-red 0 val))))
                 ((= pd 7) (smem-write nil 1 32 0 0 :barrier))
                 ((= rop 1) (set-pred pd (if (/= (shade-bar-red 1 val) 0) 1 0)))
                 (t (set-pred pd (if (/= (shade-bar-red 2 val) 0) 1 0))))))
        (t (raise :not-described))))

;; CS2R: 64-bit system register pair into Rd and Rd + 1 (or zero pair for
;; SRZ = 255); +sr-clocklo+ #x50 reads #x50/#x51, +sr-globaltimerlo+ #x52
;; reads #x52/#x53. HYPOTHESIS: 64-bit system values read from consecutive SV
;; slots rb and rb + 1
(defconstant +sr-globaltimerlo+ #x52)
(defconstant +sr-globaltimerhi+ #x53)
(defsm53 cs2r (:doc "CS2R: 64-bit system register read")
  (let ((lo (if (= rb 255) 0 (aref (sm53-sv cpu) rb)))
        (hi (if (= rb 255) 0 (aref (sm53-sv cpu) (+ rb 1)))))
    (set-reg gpr rd lo)
    (when (< rd 254) (set-reg gpr (+ rd 1) hi))))

;; MEMBAR: memory ordering fence (f8w2: 0 CTA, 1 GL, 2 SYS). HYPOTHESIS: memory
;; reads and writes in the single-lane model complete in order, so a fence has
;; no effect on lane state
(defsm53 membar (:doc "MEMBAR: memory ordering barrier") nil)
