;;;; emitcore.lisp - shared host-neutral emitter builders for fixed-width RISC hosts (#3674 Step 1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Factors the duplicated fixed-width encoder, DEFABI frame/entry-offset layout, fixed-frame
;;;; prologue/epilogue, fixed-imm64 cell repatch, open-addressed Fibonacci table probe stub,
;;;; scalar checks and call-arg helpers, delay-slot/link guards, shared AOT indirect-jump stubs,
;;;; and vector-host glue out of emita64.lisp, emitppc.lisp, and emitrv64.lisp into one
;;;; host-neutral layer. Each host supplies only its thin single-instruction primitives and
;;;; emits bit-for-bit identical machine words.

(in-package :rec)

;;; ---- fixed-width 32-bit instruction encoder and NOP fill (endianness from DEFISA) ------------------

(defmacro define-rec-word-encoder (isa-sym enc-fn word-macro emit-fn &key nop-word pool-pad)
  "define ENC-FN, WORD-MACRO (packing DEFINSN match+fields), EMIT-FN (appending one 32-bit word to
   *rec-code* in ISA-SYM's declared byte order), and optionally REC-AOT-NOP-BYTES / REC-POOL-PAD
   derived from NOP-WORD (with no hardcoded opcode hex literals)."
  (let* ((isa-sym (if (consp isa-sym) (eval isa-sym) isa-sym))
         (pkg-name (package-name (symbol-package isa-sym)))
         (be-p (eq (core::isa-endian (core::find-isa isa-sym)) :big))
         (store-word (if be-p
                         '(setf (aref *rec-code* *rec-pos*)       (ldb (byte 8 24) w)
                                (aref *rec-code* (+ *rec-pos* 1)) (ldb (byte 8 16) w)
                                (aref *rec-code* (+ *rec-pos* 2)) (ldb (byte 8 8)  w)
                                (aref *rec-code* (+ *rec-pos* 3)) (ldb (byte 8 0)  w))
                         '(dotimes (k 4)
                            (setf (aref *rec-code* (+ *rec-pos* k)) (ldb (byte 8 (* 8 k)) w)))))
         (store-nop (if be-p
                        '(setf (aref *rec-code* i)       (ldb (byte 8 24) w)
                               (aref *rec-code* (+ i 1)) (ldb (byte 8 16) w)
                               (aref *rec-code* (+ i 2)) (ldb (byte 8 8)  w)
                               (aref *rec-code* (+ i 3)) (ldb (byte 8 0)  w))
                        '(setf (aref *rec-code* i)       (ldb (byte 8 0)  w)
                               (aref *rec-code* (+ i 1)) (ldb (byte 8 8)  w)
                               (aref *rec-code* (+ i 2)) (ldb (byte 8 16) w)
                               (aref *rec-code* (+ i 3)) (ldb (byte 8 24) w)))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (defun ,enc-fn (name)
           (find-insn ',isa-sym (intern (symbol-name name) ,pkg-name))))

       (defmacro ,word-macro (name &rest fields)
         "32-bit instruction word of NAME with FIELDS (:field value ...) filled from DEFINSN"
         (let* ((i (,enc-fn name)) (parts nil))
           (loop for (k v) on fields by #'cddr
                 do (let ((f (find (symbol-name k) (insn-fields i)
                                   :key (lambda (f) (symbol-name (first f))) :test #'string=)))
                      (unless f
                        (error "~A: ~S has no field ~S (its fields: ~S)"
                               ',word-macro name k (mapcar #'first (insn-fields i))))
                      (push `(ash (logand ,v ,(1- (ash 1 (third f)))) ,(second f)) parts)))
           `(logior ,(insn-match i) ,@(nreverse parts))))

       (defun ,emit-fn (w)
         "append the 32-bit instruction word W in the ISA's declared byte order"
         (declare (type u64 w))
         ,store-word
         (setq *rec-pos* (+ *rec-pos* 4))
         nil)

       ,@(when nop-word
           `((defun rec-aot-nop-bytes (n)
               "fill *rec-code*[0..N-1] with host NOP words derived from DEFINSN -> N"
               (declare (type u32 n))
               (let ((w ,nop-word) (i 0))
                 (declare (type u64 w) (type u32 i))
                 (loop while (< i n) do
                   ,store-nop
                   (setq i (+ i 4)))
                 (setq *rec-pos* n)
                 n))))

       ,@(when (and nop-word pool-pad)
           `((defun rec-pool-pad ()
               "pad *REC-CODE* with host NOP words up to a 16-byte boundary before the literal pool"
               (loop
                 (when (= (logand *rec-pos* 15) 0) (return))
                 (,emit-fn ,nop-word))
               nil))))))

;;; ---- DEFABI calling-convention layout and post-prologue chain-entry offset -------------------------

(defmacro define-rec-abi-layout (host-key abi-fn frame-fn cframe-fn val-macro chain-off-macro
                                 &key (extra-slots 1) (call-args 5) (chain-fixed-words 0)
                                      save-pair-p host-call-fn)
  "derive calling-convention register/frame accessors and post-prologue chain-entry offset from DEFABI"
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (defun ,abi-fn () (abi-of-host ,host-key))
       (defun ,frame-fn () (abi-frame-layout (,abi-fn) :extra-slots ,extra-slots))
       (defun ,cframe-fn () (abi-call-frame-layout (,abi-fn) ,call-args))
       ,@(when host-call-fn
           `((defun ,host-call-fn (key) (getf (abi (,abi-fn) :host-call) key)))))

     (defmacro ,val-macro (kind &optional arg)
       (ecase kind
         (:reg           (abi-reg-number (,abi-fn) (abi (,abi-fn) arg)))
         (:reserved      (abi-reg-number (,abi-fn) (abi-reserved (,abi-fn) arg)))
         (:arg           (nth arg (abi-arg-numbers (,abi-fn))))
         (:result        (nth arg (abi-result-numbers (,abi-fn))))
         (:frame         (getf (,frame-fn) arg))
         (:frame-slots   (ash (getf (,frame-fn) :size) -3))
         (:chain-idx     (ash (getf (,frame-fn) :extra-base) -3))
         (:frame-neg-ds  (logand (ash (- (getf (,frame-fn) :size)) -2) #x3FFF))
         (:lr-ds         (ash (getf (,frame-fn) :lr-off) -2))
         (:cframe        (getf (,cframe-fn) arg))
         (:cframe-idx    (ash (getf (,cframe-fn) :save-base) -3))
         (:cframe-neg-ds (logand (ash (- (getf (,cframe-fn) :size)) -2) #x3FFF))))

     (defmacro ,chain-off-macro ()
       "exact byte offset from a chained block's C entry to its post-prologue chain entry"
       (let* ((abi (,abi-fn))
              (args (abi-arg-numbers abi))
              (nsave (length (getf (,frame-fn) :save-regs)))
              (nwords (+ ,chain-fixed-words ,(if save-pair-p '(ceiling nsave 2) 'nsave)))
              (ctx (first (regmap-numbers :context)))
              (mem (first (regmap-numbers-opt :membase))))
         (+ (* 4 nwords)
            (if (eql ctx (first args)) 0 4)
            (if (or (null mem) (eql mem (second args))) 0 4))))))

;;; ---- fixed-frame prologue, epilogue, and fixed-imm64 cell repatch ----------------------------------

(defmacro define-rec-fixed-frame (&key a0 a1 save-frame after-save-k
                                       chain-epilogue fp-epilogue ret-insn
                                       pre-prologue alt-epilogue alt-prologue)
  "define REC-EMIT-EPILOGUE and REC-EMIT-PROLOGUE for fixed-frame RISC hosts"
  `(progn
     (defun rec-emit-epilogue ()
       ,(if alt-epilogue
            alt-epilogue
            `(progn
               (when (= *rec-chain* 1)
                 ,chain-epilogue)
               ,@(when fp-epilogue (list fp-epilogue))
               (rec-emit-pops)
               ,ret-insn))
       nil)

     (defun rec-emit-prologue ()
       "-> the entry offset. Exit epilogue is placed at offset 0 so early exits jump to *rec-exit*."
       ,@(when pre-prologue (list pre-prologue))
       (setq *rec-npool* 0 *rec-nfix* 0)
       (when (= *rec-aot-internal* 1)
         (let ((entry (rec-prologue-begin)))
           (declare (type u32 entry))
           (setq *rec-aot-inner* entry *rec-dirty* (1- (ash 1 (+ *rec-nalias* *rec-aot-extra-n*))))
           (return-from rec-emit-prologue entry)))
       (let ((entry (rec-prologue-begin)))
         (declare (type u32 entry))
         ,(if alt-prologue
              alt-prologue
              `(progn
                 ,save-frame
                 (rec-mov (rec-reg :context) ,a0)
                 (rec-mov (rec-reg :membase) ,a1)))
         (when (= *rec-aot* 1)
           (setq *rec-aot-save-k* (- *rec-pos* entry)))
         ,@(when after-save-k (list after-save-k))
         (rec-prologue-finish entry)))))

(defmacro define-rec-derived-frame (host-key &key extra-slots a0 a1 a2 sp lr mem-fn signed-mem-fn add-sp-fn
                                             chain-epilogue fp-epilogue ret-insn after-save-k)
  "define TLS frame state, selective DEFABI-derived REC-CHOOSE-SAVED (uniform full frame for chained/AOT
   blocks per #3674 Decision D; only touched callee-saved regs and optional leaf frame omission for
   standalone blocks), REC-EMIT-POPS, REC-EMIT-EPILOGUE, and REC-EMIT-PROLOGUE"
  (let* ((abi-name (abi-of-host host-key))
         (lay (abi-frame-layout abi-name :extra-slots (or extra-slots 1)))
         (slot-bytes (getf lay :slot-bytes))
         (align (getf lay :align))
         (red-zone (getf lay :red-zone))
         (call-area (getf lay :call-area))
         (full-size (getf lay :size))
         (full-save-base (getf lay :save-base))
         (lr-caller (getf lay :lr-caller-off))
         (back-chain (abi-frame abi-name :back-chain))
         (fp-pair (abi-frame abi-name :fp-pair))
         (link-kind (abi abi-name :link))
         (lr-off (or (getf lay :lr-off) 0))
         (lr-bytes (if (or lr-caller (null link-kind) (eq link-kind :stack)) 0 slot-bytes))
         (chain-slot (getf lay :extra-base))
         (use-rz-p (and (> red-zone 0) signed-mem-fn)))
    (when back-chain
      (error "define-rec-derived-frame: ABI ~S requires :back-chain frame linkage (not supported)" abi-name))
    (when fp-pair
      (error "define-rec-derived-frame: ABI ~S requires :fp-pair frame saves (not supported)" abi-name))
    (unless (stringp link-kind)
      (error "define-rec-derived-frame: ABI ~S link ~S is not a GPR (not supported)" abi-name link-kind))
    (when (and (abi abi-name :fp) (not (abi abi-name :fp-optional)))
      (error "define-rec-derived-frame: ABI ~S requires a non-optional frame pointer (not supported)" abi-name))
    (unless (eq (getf lay :save-order) :ascending)
      (error "define-rec-derived-frame: ABI ~S uses :save-order ~S (only :ascending is supported)"
             abi-name (getf lay :save-order)))
    (when (and (> red-zone 0) (null signed-mem-fn))
      (error "define-rec-derived-frame: ABI ~S has :red-zone ~D; pass :signed-mem-fn for negative SP offsets"
             abi-name red-zone))
    (let ((lr-off-expr (if lr-caller `(the u32 (+ *rec-frame-size* ,lr-caller)) lr-off))
          (save-load (if use-rz-p
                         `(,signed-mem-fn ,slot-bytes 1 (aref *rec-frame-regs* i) ,sp
                                          (the (signed-byte 32) (+ *rec-frame-save-base* (* ,slot-bytes i))))
                         `(,mem-fn ,slot-bytes 1 (aref *rec-frame-regs* i) ,sp
                                   (the u32 (+ *rec-frame-save-base* (* ,slot-bytes i))))))
          (save-store (if use-rz-p
                          `(,signed-mem-fn ,slot-bytes 0 (aref *rec-frame-regs* i) ,sp
                                           (the (signed-byte 32) (+ *rec-frame-save-base* (* ,slot-bytes i))))
                          `(,mem-fn ,slot-bytes 0 (aref *rec-frame-regs* i) ,sp
                                    (the u32 (+ *rec-frame-save-base* (* ,slot-bytes i)))))))
      `(progn
         (declaim (type (simple-array u8 (32)) *rec-frame-regs*)
                  (type u8 *rec-frame-nregs* *rec-frame-save-lr* *rec-leaf*)
                  (type u32 *rec-frame-size*)
                  (type ,(if use-rz-p '(signed-byte 32) 'u32) *rec-frame-save-base*))
         (define-tls *rec-frame-regs* *rec-frame-nregs* *rec-frame-save-lr*
                     *rec-frame-size* *rec-frame-save-base* *rec-leaf*)
         (defparameter *rec-frame-regs* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
           "callee-saved host registers saved by the active block")
         (defparameter *rec-frame-nregs* 0 "number of callee-saved host registers saved by the active block")
         (defparameter *rec-frame-save-lr* 1 "1 when the active block saves/restores the link register")
         (defparameter *rec-frame-size* ,full-size "aligned stack frame size in bytes for the active block")
         (defparameter *rec-frame-save-base* ,full-save-base "SP offset of saved register 0")
         (defparameter *rec-leaf* 0 "1 when the block is a leaf (may omit link save and use red zone / frameless path)")

         (defun rec-choose-saved ()
           "choose callee-saved registers and frame size from DEFABI: uniform full frame for chained/AOT
            blocks, minimal touched registers (with leaf frame/link omission) for standalone blocks"
           (setq *rec-npush* 0 *rec-frame-nregs* 0)
           (let ((uniform (or (= *rec-aot* 1) (= *rec-aot-frame* 1) (= *rec-chain* 1))))
             (dotimes (i (length *rec-saved*))
               (let ((r (aref *rec-saved* i)))
                 (declare (type u8 r))
                 (when (or uniform (rec-reg-used-p r))
                   (setf (aref *rec-frame-regs* *rec-frame-nregs*) r)
                   (setq *rec-frame-nregs* (+ *rec-frame-nregs* 1)))))
             (if uniform
                 (setq *rec-frame-save-lr* 1
                       *rec-frame-save-base* ,full-save-base
                       *rec-frame-size* ,full-size)
                 (let* ((leaf (= *rec-leaf* 1))
                        (save-lr (if leaf 0 1))
                        (carea (if leaf 0 ,call-area))
                        (sbase (+ carea (if (= save-lr 1) ,lr-bytes 0)))
                        (raw (+ sbase (* ,slot-bytes *rec-frame-nregs*))))
                   (declare (type u8 save-lr) (type u32 carea sbase raw))
                   (setq *rec-frame-save-lr* save-lr)
                   (cond
                     ((= raw 0)
                      (setq *rec-frame-save-base* 0 *rec-frame-size* 0))
                     ,@(when use-rz-p
                         `(((and leaf (<= raw ,red-zone))
                            (setq *rec-frame-save-base* (- (the (signed-byte 32) raw))
                                  *rec-frame-size* 0))))
                     (t
                      (setq *rec-frame-save-base* ,(if use-rz-p '(the (signed-byte 32) sbase) 'sbase)
                            *rec-frame-size* (logand (+ raw ,(- align 1)) ,(lognot (- align 1)))))))))
           nil)

         (defun rec-emit-pops ()
           "restore link and active callee-saved registers and release the derived ABI frame"
           (when (= *rec-frame-save-lr* 1)
             (,mem-fn ,slot-bytes 1 ,lr ,sp ,lr-off-expr))
           (dotimes (i *rec-frame-nregs*)
             ,save-load)
           (when (> *rec-frame-size* 0)
             (,add-sp-fn (the (signed-byte 32) *rec-frame-size*)))
           nil)

         (define-rec-fixed-frame
           :a0 ,a0 :a1 ,a1
           :chain-epilogue ,chain-epilogue
           ,@(when fp-epilogue (list :fp-epilogue fp-epilogue))
           :ret-insn ,ret-insn
           ,@(when after-save-k (list :after-save-k after-save-k))
           :save-frame (progn
                         (when (> *rec-frame-size* 0)
                           (,add-sp-fn (- (the (signed-byte 32) *rec-frame-size*))))
                         (when (= *rec-frame-save-lr* 1)
                           (,mem-fn ,slot-bytes 0 ,lr ,sp ,lr-off-expr))
                         (dotimes (i *rec-frame-nregs*)
                           ,save-store)
                         (when (= *rec-chain* 1)
                           (,mem-fn ,slot-bytes 0 ,a2 ,sp ,chain-slot))))))))

(defmacro define-rec-cell-repatch (imm64-bytes cell-reg imm64-fixed)
  "define REC-CELL-IMM-BYTES and REC-CELL-REPATCH-AT by rewinding *rec-pos* over IMM64-BYTES
   and re-emitting IMM64-FIXED"
  `(progn
     (defun rec-cell-imm-bytes ()
       "byte width of the fixed imm64 sequence rewritten by rec-cell-repatch-at"
       ,imm64-bytes)
     (defun rec-cell-repatch-at (imm-pos cell)
       "rewrite the fixed imm64 sequence ending at IMM-POS in *rec-code* to CELL's host address"
       (declare (type u32 imm-pos cell))
       (let ((saved *rec-pos*))
         (declare (type u32 saved))
         (setq *rec-pos* (- imm-pos ,imm64-bytes))
         (,imm64-fixed ,cell-reg (host-code-link-at cell))
         (setq *rec-pos* saved))
       nil)))

;;; ---- open-addressed Fibonacci hash table probe stub (#3674 Decision E) -----------------------------

(defmacro define-rec-probe-stub (&key ctx key tbl shr-key mul shr-slot add1-key
                                      load-tag-acq beq-tag bez-tag next-slot jmp
                                      load-u8 bnz-u8 sub1-u32 load-left bgeu-u32
                                      load-entry add-base inc-probed zero-ret ret-insn
                                      ibtc-probe ibtc-fill)
  "define REC-PROBE-STUB-WRITE-AT: one host-neutral open-addressed Fibonacci hash table probe
   over block.lisp's table with optional L1 IBTC fast path (:ibtc-probe / :ibtc-fill), acquire
   tag ordering, hook/budget checks, and chain->probed count."
  `(defun rec-probe-stub-write-at (tags entries lens hooks base shift bits &optional (ibtc 0))
     "table probe stub in *rec-code* from 0 -> its length: tags (u64), entries (u32), lens and
      hooks (u8) at host addresses TAGS/ENTRIES/LENS/HOOKS, entry offset from BASE, key hashed
      from bit SHIFT into 2^BITS slots (optional IBTC u64[2048] at host address IBTC)"
     (declare (type u64 tags entries lens hooks base ibtc) (type u8 shift bits) (ignorable ibtc))
     (setq *rec-pos* 0)
     (let ((loop 0) (found 0) (empty 0) (hooked 0) (unfit 0))
       (declare (type u32 loop found empty hooked unfit))
       (,ctx (if (= *rec-pc-bytes* 8) 8 4) 1 ,key (rec-pc-off))
       (setq *rec-probe-stub-keyed-off* *rec-pos*)
       ,@(when ibtc-probe `((when (/= ibtc 0) ,ibtc-probe)))
       ,shr-key
       (rec-mov-imm ,tbl #x9E3779B97F4A7C15)
       ,mul
       ,shr-slot
       ,add1-key
       (rec-mov-imm ,tbl tags)
       (setq loop *rec-pos*)
       ,load-tag-acq
       (setq found ,beq-tag)
       (setq empty ,bez-tag)
       ,next-slot
       ,jmp
       (rec-patch-rel32 found)
       (rec-mov-imm ,tbl hooks)
       ,load-u8
       (setq hooked ,bnz-u8)
       (rec-mov-imm ,tbl lens)
       ,load-u8
       ,sub1-u32
       ,load-left
       (setq unfit ,bgeu-u32)
       (rec-mov-imm ,tbl entries)
       ,load-entry
       ,@(when ibtc-fill `((when (/= ibtc 0) ,ibtc-fill)))
       (rec-mov-imm ,tbl base)
       ,add-base
       ,inc-probed
       ,ret-insn
       (rec-patch-rel32 empty)
       (rec-patch-rel32 hooked)
       (rec-patch-rel32 unfit)
       ,zero-ret
       ,ret-insn)
     *rec-pos*))

;;; ---- scalar checks, slot updates, and call-argument / chain-position helpers -----------------------

(defmacro define-rec-scalar-ops (&key ctx ip0 ip1 and32 or32 seed-zero seed-nonzero)
  "define REC-SEED-CHECK and REC-SLOT-MASK-UPDATE from host 32-bit AND/OR/branch primitives"
  `(progn
     (defun rec-seed-check (off mask expect)
       "test ((u32 at [context + OFF]) & MASK) == EXPECT, else branch to slow path -> patch pos"
       (declare (type u32 off mask expect))
       (,ctx 4 1 ,ip1 off)
       (rec-mov-imm ,ip0 mask)
       (if (= expect 0)
           ,seed-zero
           ,seed-nonzero))

     (defun rec-slot-mask-update (off clear-mask or-val)
       "update 32-bit state slot at OFF: clear CLEAR-MASK and OR in OR-VAL"
       (declare (type u32 off clear-mask or-val))
       (,ctx 4 1 ,ip1 off)
       (rec-mov-imm ,ip0 (wrap 32 (lognot clear-mask)))
       ,and32
       (when (/= or-val 0)
         (rec-mov-imm ,ip0 or-val)
         ,or32)
       (,ctx 4 0 ,ip1 off)
       nil)))

(defmacro define-rec-call-helpers (&key ctx ip0 ip1
                                        save-args-fn restore-args-fn mask-clear-fn chain-pos-fn
                                        sp-sub-arg sp-add-arg save-arg-k load-arg-k
                                        mask-clear-branch
                                        load-chain-r load-chain-u32 add-chain-imm
                                        chain-add-native)
  "define REC-EMIT-CHAIN-ADD-NATIVE and the host save/restore/mask-clear/chain-pos call helpers"
  `(progn
     (defun rec-emit-chain-add-native (delta)
       "credit DELTA native instructions to the chain record on an early exit"
       (declare (type u32 delta))
       ,chain-add-native)

     (defun ,save-args-fn (nargs a0 a1 a2 a3 a4)
       (declare (type u8 nargs a0 a1 a2 a3 a4))
       ,sp-sub-arg
       (dotimes (k nargs)
         (let ((r (rec-call-arg-reg k a0 a1 a2 a3 a4)))
           (declare (type u8 r))
           ,save-arg-k))
       nil)

     (defun ,restore-args-fn (nargs)
       (declare (type u8 nargs))
       (dotimes (k nargs)
         ,load-arg-k)
       ,sp-add-arg
       nil)

     (defun ,mask-clear-fn (exit-off exit-mask)
       (declare (type u32 exit-off exit-mask))
       (,ctx 4 1 ,ip1 exit-off)
       (rec-mov-imm ,ip0 exit-mask)
       ,mask-clear-branch)

     (defun ,chain-pos-fn (r i)
       (declare (type u8 r) (type u32 i))
       ,load-chain-r
       ,load-chain-u32
       (unless (= i 0) ,add-chain-imm)
       nil)))

;;; ---- delay-slot guest guards, code-line checks, and link-guard accumulator -------------------------

(defmacro define-rec-guest-guards (&key ctx ip0 acc tmp a0 a1
                                        sub-imm32-in-place sub-imm32-copy sub-imm32-gpr
                                        add-base-u32
                                        code-line-sub code-line-shr code-line-load-bnz
                                        stack-sub64 stack-shr64 stack-load-bnz
                                        xor64 xor3 or64 guard-finish
                                        save-cell-chain cell-index-shift restore-cell-chain
                                        fp-wrap-p guard-call-bnz)
  "define shared guest range/window/stack/code-line guards and link-guard accumulator primitives"
  `(progn
     (defun rec-emit-branch-taken (r off indirect)
       "R = whether the branch is taken: slot at OFF, or 1 for a register jump (INDIRECT 1)"
       (declare (type u8 r indirect) (type u32 off))
       (if (= indirect 1)
           (rec-mov-imm r 1)
           (,ctx 4 1 r off)))

     (defun rec-emit-stack-init (h base sp mask)
       "H = BASE + (guest SP & MASK)"
       (declare (type u8 h base) (type u16 sp) (type u32 mask))
       (rec-load-gpr ,ip0 sp)
       (rec-emit-mask-u32 ,ip0 ,ip0 mask)
       ,add-base-u32
       nil)

     (defun rec-emit-range-guard (dst src mask base limit inclusive)
       "DST = (SRC & MASK) - BASE in 32 bits; branch out unless DST < LIMIT (INCLUSIVE 1: <= LIMIT)"
       (declare (type u8 dst src inclusive) (type u32 mask base limit))
       (rec-emit-mask-u32 dst src mask)
       ,sub-imm32-in-place
       (rec-emit-cmp-u32-branch dst limit (if (= inclusive 1) 2 1)))

     (defun rec-emit-window-guard (dst src base size)
       "DST = (u32)(SRC - BASE); branch to window when DST < SIZE (unsigned)"
       (declare (type u8 dst src) (type u32 base size))
       ,sub-imm32-copy
       (rec-emit-cmp-u32-branch dst size 0))

     (defun rec-emit-sub-u32-imm (dst base)
       "DST = (u32)(DST - BASE)"
       (declare (type u8 dst) (type u32 base))
       ,sub-imm32-in-place
       nil)

     (defun rec-emit-code-line-check (addr base shift lines-addr k l)
       "branch out when code-watch byte at LINES-ADDR[((ADDR - BASE) >> SHIFT)] is nonzero"
       (declare (type u8 addr shift k l) (type u32 base) (type u64 lines-addr))
       (setq *rec-blk-host-addr* (+ *rec-blk-host-addr* 1))
       (if (= base 0) (rec-mov-u32 k addr) ,code-line-sub)
       ,code-line-shr
       (rec-mov-imm l lines-addr)
       ,code-line-load-bnz)

     (defun rec-emit-code-line-check-range (addr base bytes shift lines-addr k l)
       "branch out when ADDR is in [BASE, BASE+BYTES) and code-watch byte at LINES-ADDR[((ADDR - BASE) >> SHIFT)] is nonzero"
       (declare (type u8 addr shift k l) (type u32 base bytes) (type u64 lines-addr))
       (setq *rec-blk-host-addr* (+ *rec-blk-host-addr* 1))
       (if (= base 0) (rec-mov-u32 k addr) ,code-line-sub)
       (let ((skip (rec-emit-cmp-u32-branch k bytes 1))
             (slow 0))
         (declare (type u32 skip slow))
         ,code-line-shr
         (rec-mov-imm l lines-addr)
         (setq slow ,code-line-load-bnz)
         (rec-patch-rel32 skip)
         slow))

     (defun rec-emit-stack-code-line-check (h membase off shift lines-addr k l)
       "branch out when code-watch byte for direct-stack store at H + OFF is nonzero"
       (declare (type u8 h membase shift k l) (type (signed-byte 32) off) (type u64 lines-addr))
       (setq *rec-blk-host-addr* (+ *rec-blk-host-addr* 1))
       ,stack-sub64
       (unless (= off 0) (rec-emit-stack-add k (wrap 32 off)))
       ,stack-shr64
       (rec-mov-imm l lines-addr)
       ,stack-load-bnz)

     (defun rec-guard-scratch-mask ()
       "link-guard primitives use volatile scratch registers only; no extra callee-saved registers"
       0)

     (defun rec-guard-begin-zero ()
       "start a link guard with the accumulator zeroed"
       (rec-mov-imm ,acc 0)
       nil)

     (defun rec-guard-begin-diff64 (off-a off-b)
       "start a link guard: nonzero unless the 64-bit state slots at OFF-A and OFF-B are equal"
       (declare (type u32 off-a off-b))
       (,ctx 8 1 ,acc off-a)
       (,ctx 8 1 ,tmp off-b)
       ,xor64
       nil)

     (defun rec-guard-or-slot8 (off)
       "OR the zero-extended 8-bit state slot at OFF into the link-guard accumulator"
       (declare (type u32 off))
       (,ctx 1 1 ,tmp off)
       ,or64
       nil)

     (defun rec-guard-begin-slot32-xor-mask (off expected mask)
       "start a link guard with ((slot32[OFF] ^ EXPECTED) & MASK) in the accumulator"
       (declare (type u32 off expected mask))
       (,ctx 4 1 ,acc off)
       (unless (= expected 0)
         (rec-mov-imm ,tmp expected)
         ,xor64)
       (rec-emit-mask-u32 ,acc ,acc mask)
       nil)

     (defun rec-guard-or-slot32-mask (off mask)
       "OR (slot32[OFF] & MASK) into the link-guard accumulator"
       (declare (type u32 off mask))
       (,ctx 4 1 ,tmp off)
       (rec-emit-mask-u32 ,tmp ,tmp mask)
       ,or64
       nil)

     (defun rec-guard-or-gpr-sub-mask (gpr base mask)
       "OR (((u32)GPR - BASE) & MASK) into the link-guard accumulator"
       (declare (type u16 gpr) (type u32 base mask))
       (rec-load-gpr ,tmp gpr)
       ,sub-imm32-gpr
       (rec-emit-mask-u32 ,tmp ,tmp mask)
       ,or64
       nil)

     (defun rec-guard-finish ()
       "finish a link guard: branch out when the accumulator is nonzero -> patch pos"
       ,guard-finish)

     (defun rec-emit-reg-diff-mask-nz (dst a b mask)
       "DST = (u32)(A ^ B); branch out when (DST & MASK) != 0; preserves A and B"
       (declare (type u8 dst a b) (type u32 mask))
       ,xor3
       (rec-emit-test-u32-nz dst mask))

     (defun rec-emit-link-guard-call (fn-addr)
       "call C link-guard predicate FN-ADDR(context, cell-index), preserving cell and chain record,
        and branch out when the returned C bool is nonzero -> patch pos"
       (declare (type u64 fn-addr))
       (setq *rec-blk-host-addr* (+ *rec-blk-host-addr* 1))
       ,save-cell-chain
       (rec-mov-imm ,ip0 (host-code-link-at 0))
       ,cell-index-shift
       (rec-mov ,a0 (rec-reg :context))
       ,@(when fp-wrap-p '((rec-fp-for-c)))
       (rec-emit-entry-call fn-addr 0)
       ,@(when fp-wrap-p '((rec-fp-after-c-to *rec-fp-chain-word*)))
       ,restore-cell-chain
       ,guard-call-bnz)))

;;; ---- shared cold AOT indirect-jump / miss / epilogue stubs -----------------------------------------

(defmacro define-rec-aot-indirect-stubs (&key ctx ip1 a0 range-check load-entry-zero
                                              compute-target jump-target)
  "define REC-AOT-EMIT-INDIRECT-STUBS (ind_jump, indmiss, epilogue) from host dense-table steps"
  `(defun rec-aot-emit-indirect-stubs (base ncode table-sym text-sym save-k)
     "emit the single shared cold AOT stubs (ind_jump, indmiss, epilogue) into *rec-code*"
     (declare (type u64 base ncode) (type u32 table-sym text-sym save-k))
     (rec-prologue-begin)
     (setq *rec-aot-stub-slowret* *rec-pos* *rec-aot-stub-indjump* *rec-pos*)
     (let ((past ,range-check) (none 0))
       (declare (type u32 past none))
       (setq none ,load-entry-zero)
       ,compute-target
       ,jump-target
       (rec-patch-rel32 past)
       (rec-patch-rel32 none))
     (setq *rec-aot-stub-indmiss* *rec-pos*)
     (,ctx 8 0 ,ip1 (rec-pc-off))
     (,ctx 8 0 ,ip1 (rec-npc-off))
     (rec-mov-imm ,a0 1)
     (setq *rec-aot-stub-epilogue* *rec-pos*)
     (rec-emit-epilogue)
     nil))

(defmacro define-rec-aot-dense-indirect (&key ctx ip1 a0 range-check load-entry-zero
                                              compute-target-inline compute-target-stub jump-target)
  "define both REC-AOT-EMIT-INDIRECT-LINK and REC-AOT-EMIT-INDIRECT-STUBS from one shared dense-table spec"
  `(progn
     (defun rec-aot-emit-indirect-link (base ncode table-sym text-sym ctx-arg mem-arg)
       "emit inline dense-table tail-jump on the stored next pc"
       (declare (type u64 base ncode) (type u32 table-sym text-sym) (type u8 ctx-arg mem-arg))
       (emit-rec-aot-indirect-link ctx-arg mem-arg
         :range-check ,range-check
         :load-entry-zero ,load-entry-zero
         :compute-target ,compute-target-inline
         :jump-target ,jump-target)
       nil)

     (define-rec-aot-indirect-stubs
       :ctx ,ctx :ip1 ,ip1 :a0 ,a0
       :range-check ,range-check
       :load-entry-zero ,load-entry-zero
       :compute-target ,compute-target-stub
       :jump-target ,jump-target)))

;;; ---- shared 128-bit vector host table and move/ctx glue --------------------------------------------

(defmacro define-rec-vec-host (host-key vctx-fn vmov-form &key (pool-insn-loads 96) (prefer-extra t))
  "define vec.lisp's host register-split hooks plus REC-VCTX-LOAD, REC-VCTX-STORE, and REC-VMOV"
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (defun rec-vec-host-tables ()
         "host vector register split: (values scratch-list extra-alias-list) from HOST-VECTOR-SPLIT"
         (multiple-value-bind (scratch wide alias) (host-vector-split ,host-key)
           (declare (ignore wide))
           (unless scratch (error "define-rec-vec-host: no vector registers for ~S" ,host-key))
           (values scratch alias)))

       (defun rec-vec-pool-insn-loads () ,pool-insn-loads)
       (defun rec-vec-prefer-extra-p () ,prefer-extra))

     (defun rec-vctx-load (r off)
       "load 128-bit vector register R from [context + OFF]"
       (declare (type u8 r) (type u32 off))
       (,vctx-fn 1 r off))

     (defun rec-vctx-store (r off)
       "store 128-bit vector register R to [context + OFF]"
       (declare (type u8 r) (type u32 off))
       (,vctx-fn 0 r off))

     (defun rec-vmov (dst src)
       "128-bit vector register copy Vdst = Vsrc"
       (declare (type u8 dst src))
       (unless (= dst src)
         ,vmov-form)
       nil)))
