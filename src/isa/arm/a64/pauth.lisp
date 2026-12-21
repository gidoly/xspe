;;;; pauth.lisp - A64's pointer authentication (FEAT_PAuth, FEAT_PAuth2) at EL0, with the keys an HLE system gives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The execute functions of a64.sail ([SCARLETNX], from [SAILARM]):
;;;; execute_aarch64_instrs_integer_pac_*, _pac_strip_*, _pac_pacga_dp_2src,
;;;; _branch_unconditional_register (BRAA .. RETAB) and
;;;; _memory_single_general_immediate_signed_pac (LDRAA, LDRAB); the hints
;;;; PACIA1716 .. AUTIBSP are sys.lisp's HINT. An instruction of the model
;;;; feature :pauth (ARMv8.3's FEAT_PAuth): the a78c model has it; in el0 and
;;;; a57 (ARMv8.0) the encodings outside the hint space are undefined, and the
;;;; hints (PACIASP, AUTIASP, XPACLRI ...) are NOPs, as they are on an
;;;; ARMv8.0 core.
;;;;
;;;; The keys. The architecture keeps them in APIAKeyHi_EL1 .. APGAKeyLo_EL1,
;;;; and SCTLR_EL1's EnIA, EnIB, EnDA and EnDB enable the four of AddPAC and
;;;; Auth (PACGA has no enable bit). EL1's system code writes them, so who
;;;; gives them depends on the mode (Maty's rule of 2026-12-06):
;;;;
;;;;   * mle and hle: the HLE system is EL1. It gives the values that its
;;;;     EL1 code wrote on the console, before EL0 runs, and EL0 cannot change
;;;;     them. They are constants of the build (the build model's
;;;;     :a64-pac-keys and :a64-pac-enable, cmake/switch.cmake's
;;;;     XSPE_A64_PAC_KEYS and XSPE_A64_PAC_ENABLE), and these macros fold
;;;;     them: a key that is disabled leaves no code, an enabled key is a
;;;;     literal in the code. No run-time read of a key register remains
;;;;     (tests/isa/a64/tests.cmake, lower_a64pac_*).
;;;;   * lle: the guest's own EL1 code writes the registers with MSR, and
;;;;     the a57-type models keep them in A64-SR. No model has both :el3 and
;;;;     :pauth yet, so that path is not described: PAC-KEY refuses it.
;;;;
;;;; With no keys (the default, and a build model without them) the result
;;;; is as before (Maty's answer (a) to Q4 of the Switch 2's plan, as
;;;; ScarletNX's nx.sail runs EL0): AddPAC and Auth return the pointer, and
;;;; PACGA is ScarletNX's fixed mix of Xn and Xm|SP (nx.sail, AddPACGA). No
;;;; source says which keys Horizon on the Switch 2 gives: xspe does not
;;;; invent them, the user gives them.
;;;;
;;;; With keys, the code is ComputePAC with QARMA5 ([SAILARM] v8_base.sail,
;;;; ComputePACQARMA with isqarma3 false; [QARMA]), and AddPAC and Auth are
;;;; FEAT_PAuth2's ([SAILARM] AddPAC and Auth when HaveEnhancedPAC2()): the
;;;; code is XORed into the bits above the address, and an Auth of a wrong
;;;; code gives a pointer that is not canonical, with no fault (no FEAT_FPAC).
;;;; The a78c model has these: ID_AA64ISAR1_EL1 #x01200031, APA 3 (PAuth2
;;;; with QARMA5), GPA 1 (QARMA5 for PACGA) (model/a78c.lisp). A model with
;;;; :pauth but not :pauth2 and :qarma5 refuses keys (PAC-KEY).
;;;;
;;;; The pointer has no top-byte ignore and no MTE, and the address has
;;;; :va-bits bits in both halves of the space (model/a78c.lisp: 39,
;;;; Horizon's), so CalculateBottomPACBit is :va-bits. HYPOTHESIS: the same
;;;; as ScarletNX's Strip; no source says what TCR_EL1 Horizon on the Switch 2
;;;; sets. AddPAC's selbit is bit 63 (TBI0 and TBI1 clear), Auth's and
;;;; Strip's is bit 55.
;;;;
;;;; XPAC strips the code whatever the keys' state (Strip): the bits above
;;;; the address get bit 55, the half of the address space. With no top-byte
;;;; ignore and :va-bits 39 that is bits 63 .. 39.

(in-package :isa.a64)

;;; ---- the keys of the build -------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pac-build (key) (getf (find-model 'build nil) key))

  ;; KEY's (hi lo): APxxKeyHi_EL1 and APxxKeyLo_EL1, or nil when the system
  ;; gives no keys. KEY is :ia :ib :da :db or :ga
  (defun pac-key (key)
    (let ((keys (pac-build :a64-pac-keys)))
      (when keys
        (unless (a64-has :pauth)
          (error "a64: the build gives PAC keys (:a64-pac-keys), and the A64 model has no :pauth"))
        (when (a64-has :el3)
          (error "a64: not described yet: PAC keys of the build in a model with EL1 (the MSR path of APIAKeyLo_EL1 ..)"))
        (unless (a64-has :pauth2 :qarma5)
          (error "a64: not described yet: PAC keys in a model without :pauth2 and :qarma5 (ARMv8.3's AddPAC, QARMA3)"))
        (unless (and (= (length keys) 10) (every (lambda (k) (typep k '(unsigned-byte 64))) keys))
          (error "a64: :a64-pac-keys ~S: ten 64-bit values, APIAKeyHi_EL1 .. APGAKeyLo_EL1" keys))
        (let ((i (ecase key (:ia 0) (:ib 2) (:da 4) (:db 6) (:ga 8))))
          (list (nth i keys) (nth (+ i 1) keys))))))

  ;; is KEY (:ia :ib :da :db) enabled? SCTLR_EL1.EnIA .. EnDB as the system set them
  (defun pac-enabled-p (key)
    (let ((en (pac-build :a64-pac-enable)))
      (dolist (e en)
        (unless (member e '(:ia :ib :da :db))
          (error "a64: :a64-pac-enable ~S: of :ia :ib :da :db (SCTLR_EL1.EnIA .. EnDB)" en)))
      (and (pac-key key) (member key en) t)))

  ;; the bits of the code: 63 .. 56 and 54 .. :va-bits
  (defun pac-code-mask ()
    (let ((va (model-prop (isa-model 'a64) :va-bits)))
      (logior (- (ash 1 64) (ash 1 56)) (- (ash 1 55) (ash 1 va)))))
  (defun pac-addr-mask () (- (ash 1 (model-prop (isa-model 'a64) :va-bits)) 1))

  ;; QARMA's permutations of the 16 cells (4 bits each, cell 0 the low): cell
  ;; I of the result is cell (NTH I perm) of the input ([SAILARM]
  ;; PACCellShuffle, PACCellInvShuffle, TweakShuffle, TweakInvShuffle); the
  ;; tweak's cells in ROT also get TweakCellRot (TweakCellInvRot)
  (defparameter *pac-cell-shuffle* '(13 6 11 0 7 12 1 10 8 3 14 5 2 9 4 15))
  (defparameter *pac-cell-inv-shuffle* '(3 6 12 9 14 11 1 4 8 13 7 2 5 0 10 15))
  (defparameter *pac-tweak-shuffle* '(4 5 6 7 11 2 3 8 12 13 14 15 0 1 10 9))
  (defparameter *pac-tweak-rot* '(2 4 7 11 12 14 15))
  (defparameter *pac-tweak-inv-shuffle* '(12 13 5 6 0 1 2 3 7 15 14 4 8 9 10 11))
  (defparameter *pac-tweak-inv-rot* '(0 6 8 9 10 11 15))
  ;; the round constants RC[0] .. RC[4] and Alpha (ComputePACQARMA)
  (defparameter *pac-rc* '(0 #x13198A2E03707344 #xA4093822299F31D0 #x082EFA98EC4E6C89 #x452821E638D01377))
  (defconstant +pac-alpha+ #xC0AC29B7C97C50DD))

;; the masks of the model's pointer: :addr bits va-bits - 1 .. 0, :top the
;; bits above them, :code the bits of the code
(defmacro pac-mask (what)
  (ecase what
    (:addr (pac-addr-mask))
    (:top (- (ash 1 64) 1 (pac-addr-mask)))
    (:code (pac-code-mask))))

;; (when-pac-keys form...): FORMS, top-level, only in a build whose system
;; gives keys: a build with none has no QARMA in it
(defmacro when-pac-keys (&body forms)
  (if (pac-build :a64-pac-keys) `(progn ,@forms) nil))

;; PACSub and PACInvSub: one cell through the S-box, as a table
(when-pac-keys
  (declaim (type (simple-array (unsigned-byte 8) (16)) *pac-sbox* *pac-inv-sbox*))
  (defvar *pac-sbox*
    (make-array 16 :element-type '(unsigned-byte 8)
                   :initial-contents '(11 6 8 15 12 0 9 14 3 7 4 5 13 2 1 10)))
  (defvar *pac-inv-sbox*
    (make-array 16 :element-type '(unsigned-byte 8)
                   :initial-contents '(5 14 13 8 10 11 1 9 2 6 15 0 4 12 7 3))))

;; (pac-cells v (c i) form): the 64 bits whose cell I is FORM, C the 4-bit
;; field of V there; unrolled at transpile time
(defmacro pac-cells (v (c i) form)
  `(logior ,@(loop for k below 16
                   collect `(ash ,(subst k i (subst `(bit-field ,v ,(* 4 k) 4) c form)) ,(* 4 k)))))

;; TweakCellRot and TweakCellInvRot of a cell C
(defmacro pac-tweak-rot (c inv)
  (let ((v (gensym "C")))
    `(let ((,v ,c))
       ,(if inv
            `(logior (ash (bit-at ,v 2) 3) (ash (bit-at ,v 1) 2) (ash (bit-at ,v 0) 1)
                     (logxor (bit-at ,v 0) (bit-at ,v 3)))
            `(logior (ash (logxor (bit-at ,v 0) (bit-at ,v 1)) 3) (ash (bit-at ,v 3) 2)
                     (ash (bit-at ,v 2) 1) (bit-at ,v 1))))))

(defmacro pac-permute (v perm &optional rot inv)
  `(logior ,@(loop for k below 16
                   for cell = `(bit-field ,v ,(* 4 (nth k (symbol-value perm))) 4)
                   collect `(ash ,(if (member k (and rot (symbol-value rot))) `(pac-tweak-rot ,cell ,inv) cell)
                                 ,(* 4 k)))))

(when-pac-keys
  (defun pac-sub (x)
    (declare (type (unsigned-byte 64) x))
    (pac-cells x (c i) (aref *pac-sbox* c)))
  (defun pac-inv-sub (x)
    (declare (type (unsigned-byte 64) x))
    (pac-cells x (c i) (aref *pac-inv-sbox* c)))
  (defun pac-cell-shuffle (x)
    (declare (type (unsigned-byte 64) x))
    (pac-permute x *pac-cell-shuffle*))
  (defun pac-cell-inv-shuffle (x)
    (declare (type (unsigned-byte 64) x))
    (pac-permute x *pac-cell-inv-shuffle*))
  (defun pac-tweak-shuffle (x)
    (declare (type (unsigned-byte 64) x))
    (pac-permute x *pac-tweak-shuffle* *pac-tweak-rot* nil))
  (defun pac-tweak-inv-shuffle (x)
    (declare (type (unsigned-byte 64) x))
    (pac-permute x *pac-tweak-inv-shuffle* *pac-tweak-inv-rot* t))

  ;; PACMult: each column (cells i, i+4, i+8, i+12) times QARMA's matrix
  ;; circ(0, rho, rho^2, rho), rho a left rotation of the cell (RotCell)
  (defmacro pac-rot (c n)
    (let ((v (gensym "C")))
      `(let ((,v ,c)) (logand (logior (ash ,v ,n) (ash ,v ,(- n 4))) 15))))
  (defmacro pac-mult-body (s)
    (flet ((cell (k) `(bit-field ,s ,(* 4 k) 4)))
      `(logior
        ,@(loop for i below 4
                append
                `((ash (logxor (pac-rot ,(cell (+ i 12)) 1) (pac-rot ,(cell (+ i 8)) 2) (pac-rot ,(cell (+ i 4)) 1))
                       ,(* 4 i))
                  (ash (logxor (pac-rot ,(cell (+ i 12)) 2) (pac-rot ,(cell (+ i 8)) 1) (pac-rot ,(cell i) 1))
                       ,(* 4 (+ i 4)))
                  (ash (logxor (pac-rot ,(cell (+ i 12)) 1) (pac-rot ,(cell (+ i 4)) 1) (pac-rot ,(cell i) 2))
                       ,(* 4 (+ i 8)))
                  (ash (logxor (pac-rot ,(cell (+ i 8)) 1) (pac-rot ,(cell (+ i 4)) 2) (pac-rot ,(cell i) 1))
                       ,(* 4 (+ i 12))))))))
  (defun pac-mult (x)
    (declare (type (unsigned-byte 64) x))
    (pac-mult-body x))

  ;; ComputePAC(DATA, MODIFIER, KEY0, KEY1) with QARMA5: ComputePACQARMA with
  ;; isqarma3 false, 4 iterations (5 rounds each way), the Sail's loops
  ;; unrolled. KEY0 is the key's Hi register, KEY1 its Lo
  (defmacro pac-qarma5 (data modifier key0 key1)
    (let ((it 4))
      `(let* ((modk0 (logior (ash (bit-at ,key0 0) 63) (ash (bit-field ,key0 2 62) 1)
                             (logxor (bit-at ,key0 63) (bit-at ,key0 1))))
              (rmod ,modifier)
              (w (logxor ,data ,key0)))
         ,@(loop for i from 0 to it
                 collect `(setq w (logxor w ,key1 rmod ,(nth i *pac-rc*)))
                 when (> i 0) collect `(setq w (pac-mult (pac-cell-shuffle w)))
                 collect `(setq w (pac-sub w) rmod (pac-tweak-shuffle rmod)))
         (setq w (logxor w modk0 rmod))
         (setq w (pac-sub (pac-mult (pac-cell-shuffle w))))
         (setq w (logxor ,key1 (pac-mult (pac-cell-shuffle w))))
         (setq w (pac-cell-inv-shuffle (pac-mult (pac-inv-sub (pac-cell-inv-shuffle w)))))
         (setq w (logxor w ,key0 rmod))
         ,@(loop for i from 0 to it
                 collect `(setq w (pac-inv-sub w))
                 when (< i it) collect `(setq w (pac-cell-inv-shuffle (pac-mult w)))
                 collect `(setq rmod (pac-tweak-inv-shuffle rmod))
                 collect `(setq w (logxor w ,(nth (- it i) *pac-rc*) ,key1 rmod +pac-alpha+)))
         (logxor w modk0))))
  (defun compute-pac (data modifier key0 key1)
    (declare (type (unsigned-byte 64) data modifier key0 key1))
    (pac-qarma5 data modifier key0 key1))

  ;; FEAT_PAuth2's AddPAC (no TBI, no MTX): the code of the pointer with its
  ;; top bits all selbit (bit 63), XORed into bits 63 .. 56 and 54 .. va-bits;
  ;; bit 55 is selbit
  (defun pac-add-key (ptr modifier key0 key1)
    (declare (type (unsigned-byte 64) ptr modifier key0 key1))
    (let* ((sel (bit-at ptr 63))
           (ext (logior (logand ptr (pac-mask :addr)) (if (= sel 1) (pac-mask :top) 0)))
           (pac (compute-pac ext modifier key0 key1)))
      (logior (logand ptr (pac-mask :addr)) (ash sel 55) (logand (logxor ptr pac) (pac-mask :code)))))

  ;; FEAT_PAuth2's Auth (no TBI, no MTX, no FPAC): the code of the pointer with
  ;; its top bits all bit 55, XORed into the pointer's code bits; a right code
  ;; gives the pointer back, a wrong one a pointer that is not canonical
  (defun pac-auth-key (ptr modifier key0 key1)
    (declare (type (unsigned-byte 64) ptr modifier key0 key1))
    (let* ((orig (logior (logand ptr (pac-mask :addr))
                         (if (= (bit-at ptr 55) 1) (pac-mask :top) 0)))
           (pac (compute-pac orig modifier key0 key1)))
      (logxor ptr (logand pac (pac-mask :code))))))

;; AddPAC<KEY>(X, MODIFIER): X when the system gives no keys or KEY is disabled (KEY :ia :ib :da :db)
(defmacro pac-add (key x modifier)
  (if (pac-enabled-p key) `(pac-add-key ,x ,modifier ,@(pac-key key)) x))
;; Auth<KEY>(X, MODIFIER): X when the system gives no keys or KEY is disabled; no failure.
;; KEY is a keyword, or (if TEST KEY-1 KEY-0) to choose between two at run time
(defmacro pac-auth (key x modifier)
  (if (keywordp key)
      (if (pac-enabled-p key) `(pac-auth-key ,x ,modifier ,@(pac-key key)) x)
      (destructuring-bind (if-sym test k1 k0) key
        (declare (ignore if-sym))
        (if (or (pac-enabled-p k1) (pac-enabled-p k0))
            (let ((v (gensym "X")) (m (gensym "M")))
              `(let ((,v ,x) (,m ,modifier))
                 (if ,test (pac-auth ,k1 ,v ,m) (pac-auth ,k0 ,v ,m))))
            x))))

;; Strip(X): bits 63 .. va-bits all bit 55 of X, the address below kept
(defmacro pac-strip (x)
  (let ((v (gensym "X")) (va (model-prop (isa-model 'a64) :va-bits)))
    `(let ((,v ,x))
       (logior (logand ,v ,(- (ash 1 va) 1))
               (if (= (bit-at ,v 55) 1) ,(- (ash 1 64) (ash 1 va)) 0)))))

;; AddPACGA(X, Y): with the system's keys, ComputePAC under APGAKey_EL1, its
;; top half; with none, ScarletNX's mix (above), its multipliers 2^64 / phi
;; and SplitMix64's second, the top half of the result. The low half 0
(defmacro pac-generic (x y)
  (if (pac-key :ga)
      `(logand (compute-pac ,x ,y ,@(pac-key :ga)) #xFFFFFFFF00000000)
      (let ((t1 (gensym "T")) (t2 (gensym "T")) (t3 (gensym "T")))
        `(let* ((,t1 (logxor ,x (wrap 64 (* ,y #x9E3779B97F4A7C15))))
                (,t2 (logxor ,t1 (ash ,t1 -29)))
                (,t3 (wrap 64 (* ,t2 #xBF58476D1CE4E5B9))))
           (ash (bit-field (logxor ,t3 (ash ,t3 -32)) 32 32) 32)))))

;;; ---- PACIA1716 .. AUTIBSP: the hints (sys.lisp's HINT) ---------------------------------
;; HINT's CRm:op2 of the PAuth hints ([SAILARM] decode_pacia_.._hint ..): the
;; key, sign (1) or authenticate (0), the register, and the modifier: X16,
;; SP or 0. With no key enabled a hint is a NOP, as before, and leaves no code
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *pac-hints*
    '((#b0001000 :ia 1 17 :x16) (#b0001010 :ib 1 17 :x16) (#b0001100 :ia 0 17 :x16) (#b0001110 :ib 0 17 :x16)
      (#b0011000 :ia 1 30 :zero) (#b0011001 :ia 1 30 :sp) (#b0011010 :ib 1 30 :zero) (#b0011011 :ib 1 30 :sp)
      (#b0011100 :ia 0 30 :zero) (#b0011101 :ia 0 30 :sp) (#b0011110 :ib 0 30 :zero) (#b0011111 :ib 0 30 :sp))))
(defmacro pac-hint (crm op2)
  (let ((clauses (loop for (code key sign d m) in *pac-hints*
                       when (pac-enabled-p key)
                         collect `(,code (set-x ,d 64 (,(if (= sign 1) 'pac-add 'pac-auth) ,key (xreg ,d 64)
                                                       ,(ecase m (:x16 '(xreg 16 64)) (:sp '(xreg-sp 31 64)) (:zero 0))))))))
    (and clauses `(case (logior (ash ,crm 3) ,op2) ,@clauses))))

(defmacro pac-hint-op (key sign dst mod)
  (when (pac-enabled-p key)
    `(set-x ,dst 64 (,(if (= sign 1) 'pac-add 'pac-auth) ,key (xreg ,dst 64)
                     ,(ecase mod (:x16 '(xreg 16 64)) (:sp '(xreg-sp 31 64)) (:zero 0))))))

;; Explicit hint-space PAC/AUT encodings (under :pauth, matching xpac-strip-hint):
;; bit 9 selects CRm 0001 (17/16) vs 0011 (30/zero or sp); bit 5 selects op2<0>.
(defa64x pacia1716 pacia-pacia-hint ((9 0) (5 0)) (:doc "pacia1716") (:feature :pauth) (pac-hint-op :ia 1 17 :x16))
(defa64x paciaz pacia-pacia-hint ((9 1) (5 0)) (:doc "paciaz") (:feature :pauth) (pac-hint-op :ia 1 30 :zero))
(defa64x paciasp pacia-pacia-hint ((9 1) (5 1)) (:doc "paciasp") (:feature :pauth) (pac-hint-op :ia 1 30 :sp))
(defa64x pacib1716 pacib-pacib-hint ((9 0) (5 0)) (:doc "pacib1716") (:feature :pauth) (pac-hint-op :ib 1 17 :x16))
(defa64x pacibz pacib-pacib-hint ((9 1) (5 0)) (:doc "pacibz") (:feature :pauth) (pac-hint-op :ib 1 30 :zero))
(defa64x pacibsp pacib-pacib-hint ((9 1) (5 1)) (:doc "pacibsp") (:feature :pauth) (pac-hint-op :ib 1 30 :sp))
(defa64x autia1716 autia-autia-hint ((9 0) (5 0)) (:doc "autia1716") (:feature :pauth) (pac-hint-op :ia 0 17 :x16))
(defa64x autiaz autia-autia-hint ((9 1) (5 0)) (:doc "autiaz") (:feature :pauth) (pac-hint-op :ia 0 30 :zero))
(defa64x autiasp autia-autia-hint ((9 1) (5 1)) (:doc "autiasp") (:feature :pauth) (pac-hint-op :ia 0 30 :sp))
(defa64x autib1716 autib-autib-hint ((9 0) (5 0)) (:doc "autib1716") (:feature :pauth) (pac-hint-op :ib 0 17 :x16))
(defa64x autibz autib-autib-hint ((9 1) (5 0)) (:doc "autibz") (:feature :pauth) (pac-hint-op :ib 0 30 :zero))
(defa64x autibsp autib-autib-hint ((9 1) (5 1)) (:doc "autibsp") (:feature :pauth) (pac-hint-op :ib 0 30 :sp))

;;; ---- PACIA .. AUTDB: Xd signed or authenticated ----------------------------------------
;; the modifier Xn|SP (Z 0), or 0 (Z 1: PACIZA .. AUTDZB, where Rn must be 31)
(defmacro pac-1src (op key)
  `(if (and (= z 1) (/= rn 31))
       (raise :illegal)
       (set-x rd 64 (,op ,key (xreg rd 64) (if (= z 1) 0 (xreg-sp rn 64))))))
(defa64 pacia (:doc "pacia, paciza") (:feature :pauth) (pac-1src pac-add :ia))
(defa64 pacib (:doc "pacib, pacizb") (:feature :pauth) (pac-1src pac-add :ib))
(defa64 pacda (:doc "pacda, pacdza") (:feature :pauth) (pac-1src pac-add :da))
(defa64 pacdb (:doc "pacdb, pacdzb") (:feature :pauth) (pac-1src pac-add :db))
(defa64 autia (:doc "autia, autiza") (:feature :pauth) (pac-1src pac-auth :ia))
(defa64 autib (:doc "autib, autizb") (:feature :pauth) (pac-1src pac-auth :ib))
(defa64 autda (:doc "autda, autdza") (:feature :pauth) (pac-1src pac-auth :da))
(defa64 autdb (:doc "autdb, autdzb") (:feature :pauth) (pac-1src pac-auth :db))

;;; ---- XPACI, XPACD, XPACLRI: the code stripped ----------------------------------------
(defa64 xpac (:doc "xpaci, xpacd") (:feature :pauth) (set-x rd 64 (pac-strip (xreg rd 64))))
(defa64 xpac-strip-hint (:doc "xpaclri") (:feature :pauth) (set-x 30 64 (pac-strip (xreg 30 64))))

;;; ---- PACGA: the generic code of Xn with the modifier Xm|SP ----------------------------
(defa64 pacga (:doc "pacga") (:feature :pauth) (set-x rd 64 (pac-generic (xreg rn 64) (xreg-sp rm 64))))

;;; ---- BRAA .. BLRABZ, RETAA, RETAB: a branch to an authenticated address ---------------
;; Xn authenticated with the modifier Xm|SP (Z 1), or 0 (Z 0, where Rm must
;; be 31: BRAAZ, BLRAAZ ...); M 1 is key B
(defmacro pac-target ()
  `(pac-auth (if (= m 1) :ib :ia) (xreg rn 64) (if (= z 1) (xreg-sp rm 64) 0)))
(defa64 bra (:doc "braa, brab, braaz, brabz") (:feature :pauth)
  (if (and (= z 0) (/= rm 31))
      (raise :illegal)
      (branch-to (pac-target))))
(defa64 blra (:doc "blraa, blrab, blraaz, blrabz") (:feature :pauth)
  (if (and (= z 0) (/= rm 31))
      (raise :illegal)
      (let ((target (pac-target)))
        (set-reg gpr 30 (wrap 64 (link-address)))
        (branch-to target))))
;; X30 authenticated with the modifier SP
(defa64 reta (:doc "retaa, retab") (:feature :pauth)
  (branch-to (pac-auth (if (= m 1) :ib :ia) (xreg 30 64) (xreg-sp 31 64))))

;;; ---- LDRAA, LDRAB: a doubleword at an authenticated address --------------------------
;; Xn|SP authenticated with the modifier 0 (M 1 is key B), + S:imm9 * 8;
;; W 1 writes the address back after the load (Rn = Rt, Rn not 31, runs as
;; the Sail writes it, as ldst.lisp's write-backs do: the address wins)
(defa64 ldra (:doc "ldraa, ldrab") (:feature :pauth)
  (let* ((base (progn (sp-align-check) (pac-auth (if (= m 1) :db :da) (xreg-sp rn 64) 0)))
         (addr (wrap 64 (+ base (ash (sext 10 (logior (ash s 9) imm9)) 3)))))
    (set-x rt 64 (mem 64 addr))
    (when (= w 1) (set-x-sp rn 64 addr))))
