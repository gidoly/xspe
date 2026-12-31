;;;; emitcore.lisp - shared host-neutral emitter builders (#3674).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Factors the duplicated fixed-width encoder, DEFABI-RELOCS NOP fill, DEFABI frame/entry-offset
;;;; layout, fixed-frame and derived prologue/epilogue, fixed-imm64 cell repatch, open-addressed
;;;; Fibonacci and local-code table probe stubs, scalar checks and call-arg helpers, delay-slot/link
;;;; guards, shared AOT indirect-jump stubs, hcall FP marshalling, and vector-host glue out of
;;;; emitx86.lisp, emita64.lisp, emitppc.lisp, and emitrv64.lisp into one host-neutral layer. Each
;;;; host supplies only its thin single-instruction primitives and emits bit-for-bit identical code.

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

(defmacro define-rec-nop-bytes (&key (abi '(host-abi)))
  "define REC-AOT-NOP-BYTES by greedy longest-first fill from DEFABI-RELOCS :nop-bytes"
  (let* ((a (if (consp abi) (eval abi) abi))
         (nops (core:abi-reloc-elf a :nop-bytes)))
    (unless (and (consp nops) (every #'consp nops))
      (error "define-rec-nop-bytes: ABI ~S has no :nop-bytes list in DEFABI-RELOCS" a))
    (let ((sorted (sort (copy-list nops) #'> :key #'length)))
      `(defun rec-aot-nop-bytes (n)
         "fill *rec-code*[0..N-1] with host NOPs derived from DEFABI-RELOCS :nop-bytes -> N"
         (declare (type u32 n))
         (let ((i 0))
           (declare (type u32 i))
           (loop while (< i n) do
             ,(if (= (length sorted) 1)
                  (let ((seq (first sorted)))
                    `(progn
                       ,@(loop for b in seq for k from 0
                               collect `(setf (aref *rec-code* (+ i ,k)) ,b))
                       (setq i (+ i ,(length seq)))))
                  `(let ((rem (- n i)))
                     (declare (type u32 rem))
                     (cond
                       ,@(loop for seq in (butlast sorted)
                               collect `((>= rem ,(length seq))
                                         ,@(loop for b in seq for k from 0
                                                 collect `(setf (aref *rec-code* (+ i ,k)) ,b))
                                         (setq i (+ i ,(length seq)))))
                       (t
                        ,@(let ((last-seq (car (last sorted))))
                            `(,@(loop for b in last-seq for k from 0
                                      collect `(setf (aref *rec-code* (+ i ,k)) ,b))
                              (setq i (+ i ,(length last-seq))))))))))
           (setq *rec-pos* n)
           n)))))

(defmacro define-rec-shift-bitops (narrow-name insert-name &key word-bits ip1 mov-fn and-fn or-fn shli-fn shri-fn)
  "define shift-and-mask NARROW-NAME (zero-extend low WIDTH bits) and INSERT-NAME (insert low WIDTH bits at POS)"
  (let ((wb (if (consp word-bits) (eval word-bits) word-bits)))
    `(progn
       (defmacro ,narrow-name (dst src width)
         "zero-extend SRC's low WIDTH bits into DST"
         (let ((vd (gensym "D")) (vs (gensym "S")) (vw (gensym "W")))
           `(let ((,vd ,dst) (,vs ,src) (,vw ,width))
              (declare (type u8 ,vd ,vs ,vw))
              (if (>= ,vw ,,wb)
                  (,',mov-fn ,vd ,vs)
                  (progn (,',shli-fn ,vd ,vs (- ,,wb ,vw))
                         (,',shri-fn ,vd ,vd (- ,,wb ,vw)))))))

       (defmacro ,insert-name (dst src pos width)
         "insert SRC's low WIDTH bits into DST starting at bit POS"
         (let ((vd (gensym "D")) (vs (gensym "S")) (vp (gensym "P")) (vw (gensym "W")))
           `(let* ((,vd ,dst) (,vs ,src) (,vp ,pos) (,vw ,width)
                   (mask (ash (1- (ash 1 ,vw)) ,vp)))
              (declare (type u8 ,vd ,vs ,vp ,vw) (type u64 mask))
              (rec-mov-imm ,',ip1 (wrap ,,wb (lognot mask)))
              (,',and-fn ,vd ,vd ,',ip1)
              (,',shli-fn ,',ip1 ,vs (- ,,wb ,vw))
              (,',shri-fn ,',ip1 ,',ip1 (- ,,wb ,vw ,vp))
              (,',or-fn ,vd ,vd ,',ip1)))))))

(defun rec-lowbit32 (m)
  "lowest set bit of nonzero u32 M"
  (declare (type u32 m))
  (logand m (wrap 32 (- m))))

(defun rec-contig32-p (m)
  "true when nonzero u32 M is a single contiguous run of 1-bits"
  (declare (type u32 m))
  (and (/= m 0)
       (= (logand (wrap 32 (+ m (rec-lowbit32 m))) m) 0)))

;;; ---- DEFABI calling-convention layout and post-prologue chain-entry offset -------------------------

(defmacro define-rec-abi-layout (host-key abi-fn frame-fn cframe-fn val-macro chain-off-macro
                                 &key (extra-slots 1) (call-args 5) (chain-fixed-words 0)
                                      save-pair-p host-call-fn const-prefix)
  "derive calling-convention register/frame accessors and post-prologue chain-entry offset from DEFABI"
  (let ((hkey-expr (or host-key '(rec-host-key))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (defun ,abi-fn () ,(if host-key `(abi-of-host ,host-key) '(host-abi)))
         (defun ,frame-fn () (abi-frame-layout (,abi-fn) :extra-slots ,extra-slots))
         (defun ,cframe-fn () (abi-call-frame-layout (,abi-fn) ,call-args))
         ,@(when host-call-fn
             `((defun ,host-call-fn (key) (getf (abi (,abi-fn) :host-call) key)))))

       (defmacro ,val-macro (kind &optional arg idx)
         (ecase kind
           (:reg           (abi-reg-number (,abi-fn) (abi (,abi-fn) arg)))
           (:reserved      (let ((matches (loop for (r reg) in (abi (,abi-fn) :reserved)
                                                when (eq r arg) collect reg)))
                             (abi-reg-number (,abi-fn) (nth (or idx 0) matches))))
           (:own           (abi-reg-number (,abi-fn) (nth (or arg 0) (host-layer ,hkey-expr :own))))
           (:arg           (let* ((a (,abi-fn)) (regs (abi-arg-numbers a)))
                             (cond ((null regs) 0)
                                   ((and (>= arg 0) (< arg (length regs))) (nth arg regs))
                                   (t (error "rec-abi ~A: no :arg register at index ~A" a arg)))))
           (:result        (let* ((a (,abi-fn)) (regs (abi-result-numbers a)))
                             (if (and (>= arg 0) (< arg (length regs)))
                                 (nth arg regs)
                                 (error "rec-abi ~A: no :result register at index ~A" a arg))))
           (:saved         (let* ((a (,abi-fn)) (regs (getf (,frame-fn) :save-regs)))
                             (if (and (>= arg 0) (< arg (length regs)))
                                 (nth arg regs)
                                 (error "rec-abi ~A: no :saved register at index ~A" a arg))))
           (:volatile      (let* ((a (,abi-fn))
                                  (saved (abi a :callee-saved))
                                  (vols (remove-if (lambda (r) (member r saved :test #'string=))
                                                   (regmap-allocatable ,hkey-expr)))
                                  (n (length vols))
                                  (i (if (< arg 0) (+ n arg) arg)))
                             (cond ((and (>= i 0) (< i n)) (abi-reg-number a (nth i vols)))
                                   ((null (abi-args a :int)) 0)
                                   (t (error "rec-abi ~A: no :volatile register at index ~A" a arg)))))
           (:temp          (let* ((a (,abi-fn))
                                  (skip (append (abi a :callee-saved) (abi-args a :int)))
                                  (temps (remove-if (lambda (r) (member r skip :test #'string=))
                                                    (regmap-allocatable ,hkey-expr)))
                                  (n (length temps))
                                  (i (if (< arg 0) (+ n arg) arg)))
                             (if (and (>= i 0) (< i n))
                                 (abi-reg-number a (nth i temps))
                                 (error "rec-abi ~A: no :temp register at index ~A" a arg))))
           (:float-arg     (abi-float-reg-number (nth (or arg 0) (abi-args (,abi-fn) :float))))
           (:float-result  (abi-float-reg-number (nth (or arg 0) (abi-results (,abi-fn) :float))))
           (:frame         (getf (,frame-fn) arg))
           (:frame-slots   (ash (getf (,frame-fn) :size) -3))
           (:chain-idx     (ash (getf (,frame-fn) :extra-base) -3))
           (:frame-neg-ds  (logand (ash (- (getf (,frame-fn) :size)) -2) #x3FFF))
           (:lr-ds         (ash (getf (,frame-fn) :lr-off) -2))
           (:cframe        (getf (,cframe-fn) arg))
           (:cframe-idx    (ash (getf (,cframe-fn) :save-base) -3))
           (:cframe-neg-ds (logand (ash (- (getf (,cframe-fn) :size)) -2) #x3FFF))
           (:rel32-bytes   (- (core:abi-reloc-elf (,abi-fn) :call-addend)))
           (:ngprs         (length (host-gpr-names)))
           (:byte-reg-limit (length (host-layer ,hkey-expr :byte-regs)))
           (:has-reg-args-p (if (abi-args (,abi-fn) :int) t nil))
           (:isa-reg       (if (abi-args (,abi-fn) :int) (abi-reg-number (,abi-fn) arg) 0))))

       ,@(when const-prefix
           (let ((mk (lambda (s) (intern (format nil "+~A-~A+" const-prefix s) *package*))))
             (loop for (name form) in
                   `(("SP"             (,val-macro :reg :sp))
                     ("FP"             (,val-macro :reg :fp))
                     ("RET0"           (,val-macro :result 0))
                     ("RET1"           (,val-macro :result 1))
                     ("A0"             (,val-macro :arg 0))
                     ("A1"             (,val-macro :arg 1))
                     ("A2"             (,val-macro :arg 2))
                     ("V1"             (,val-macro :volatile 1))
                     ("V2"             (,val-macro :volatile 2))
                     ("V3"             (,val-macro :volatile -4))
                     ("V4"             (,val-macro :volatile -3))
                     ("T0"             (,val-macro :temp 1))
                     ("T1"             (,val-macro :temp 2))
                     ("S0"             (,val-macro :saved 0))
                     ("S1"             (,val-macro :saved 1))
                     ("S2"             (,val-macro :saved 2))
                     ("ALIGN"          (,val-macro :frame :align))
                     ("SLOT-BYTES"     (,val-macro :frame :slot-bytes))
                     ("ENTRY-MISALIGN" (,val-macro :frame :entry-sp-misalign))
                     ("CALL-AREA"      (,val-macro :frame :call-area))
                     ("RED-ZONE"       (,val-macro :frame :red-zone))
                     ("REL32-BYTES"    (,val-macro :rel32-bytes))
                     ("NGPRS"          (,val-macro :ngprs)))
                   collect `(defconstant ,(funcall mk name) ,form))))

       ,@(when chain-off-macro
           `((defmacro ,chain-off-macro ()
               "exact byte offset from a chained block's C entry to its post-prologue chain entry"
               (let* ((abi (,abi-fn))
                      (args (abi-arg-numbers abi))
                      (nsave (length (getf (,frame-fn) :save-regs)))
                      (nwords (+ ,chain-fixed-words ,(if save-pair-p '(ceiling nsave 2) 'nsave)))
                      (ctx (first (regmap-numbers :context)))
                      (mem (first (regmap-numbers-opt :membase))))
                 (+ (* 4 nwords)
                    (if (eql ctx (first args)) 0 4)
                    (if (or (null mem) (eql mem (second args))) 0 4)))))))))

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
                 (when (or (= *rec-chain* 1) (= *rec-mem-flat* 0))
                   (rec-mov (rec-reg :membase) ,a1))))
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

(defmacro define-rec-probe-stub (&key ctx key tbl (mul-reg tbl) (load-imm 'rec-mov-imm)
                                      wrap prelude load-key
                                      shr-key mul shr-slot add1-key
                                      load-tag-acq beq-tag bez-tag next-slot jmp
                                      load-u8 (load-hook load-u8) (load-len load-u8)
                                      bnz-u8 sub1-u32 load-left bgeu-u32
                                      load-entry add-base inc-probed zero-ret ret-insn
                                      ibtc-probe-align ibtc-probe-tag ibtc-probe-budget
                                      ibtc-probe-entry ibtc-hit-base
                                      ibtc-fill-range ibtc-fill-align ibtc-fill-tag ibtc-fill-store)
  "define REC-PROBE-STUB-WRITE-AT: one host-neutral open-addressed Fibonacci hash table probe
   over block.lisp's table with optional L1 IBTC fast path, acquire tag ordering, hook/budget
   checks, and chain->probed count."
  (let ((body
          `(progn
             ,@(when prelude (list prelude))
             (setq *rec-pos* 0)
             (let ((loop 0) (found 0) (empty 0) (hooked 0) (unfit 0))
               (declare (type u32 loop found empty hooked unfit))
               ,(or load-key `(,ctx (if (= *rec-pc-bytes* 8) 8 4) 1 ,key (rec-pc-off)))
               (setq *rec-probe-stub-keyed-off* *rec-pos*)
               ,@(when ibtc-probe-tag
                   `((when (/= ibtc 0)
                       (let ((ibtc-miss0 0) (ibtc-miss1 0) (ibtc-miss2 0))
                         (declare (type u32 ibtc-miss0 ibtc-miss1 ibtc-miss2))
                         ,@(when ibtc-probe-align
                             `((when (> shift 0)
                                 (setq ibtc-miss0 ,ibtc-probe-align))))
                         (setq ibtc-miss1 ,ibtc-probe-tag)
                         (setq ibtc-miss2 ,ibtc-probe-budget)
                         ,ibtc-probe-entry
                         ,(or ibtc-hit-base `(progn (,load-imm ,tbl base) ,add-base))
                         ,inc-probed
                         ,ret-insn
                         (unless (= ibtc-miss0 0) (rec-patch-rel32 ibtc-miss0))
                         (rec-patch-rel32 ibtc-miss1)
                         (rec-patch-rel32 ibtc-miss2)))))
               ,shr-key
               (,load-imm ,mul-reg #x9E3779B97F4A7C15)
               ,mul
               ,shr-slot
               ,add1-key
               (,load-imm ,tbl tags)
               (setq loop *rec-pos*)
               ,load-tag-acq
               (setq found ,beq-tag)
               (setq empty ,bez-tag)
               ,next-slot
               ,jmp
               (rec-patch-rel32 found)
               (,load-imm ,tbl hooks)
               ,load-hook
               (setq hooked ,bnz-u8)
               (,load-imm ,tbl lens)
               ,load-len
               ,sub1-u32
               ,@(when load-left (list load-left))
               (setq unfit ,bgeu-u32)
               (,load-imm ,tbl entries)
               ,load-entry
               ,@(when ibtc-fill-store
                   `((when (/= ibtc 0)
                       (let ((skip-fill0 0) (skip-fill1 0) (skip-fill2 0))
                         (declare (type u32 skip-fill0 skip-fill1 skip-fill2))
                         (setq skip-fill1 ,ibtc-fill-range)
                         ,@(when ibtc-fill-align
                             `((when (> shift 0)
                                 (setq skip-fill0 ,ibtc-fill-align))))
                         (setq skip-fill2 ,ibtc-fill-tag)
                         ,ibtc-fill-store
                         (unless (= skip-fill0 0) (rec-patch-rel32 skip-fill0))
                         (rec-patch-rel32 skip-fill1)
                         (rec-patch-rel32 skip-fill2)))))
               (,load-imm ,tbl base)
               ,add-base
               ,inc-probed
               ,ret-insn
               (rec-patch-rel32 empty)
               (rec-patch-rel32 hooked)
               (rec-patch-rel32 unfit)
               ,zero-ret
               ,ret-insn)
             *rec-pos*)))
    `(defun rec-probe-stub-write-at (tags entries lens hooks base shift bits &optional (ibtc 0))
       "table probe stub in *rec-code* from 0 -> its length: tags (u64), entries (u32), lens and
        hooks (u8) at host addresses TAGS/ENTRIES/LENS/HOOKS, entry offset from BASE, key hashed
        from bit SHIFT into 2^BITS slots (optional IBTC u64[2048] at host address IBTC)"
       (declare (type u64 tags entries lens hooks base ibtc) (type u8 shift bits)
                (ignorable ,@(if wrap '(tags entries lens hooks base shift bits ibtc) '(ibtc))))
       ,(if wrap `(,wrap ,body) body))))

(defmacro define-rec-link-probe (&key ctx key ip0 (load-imm 'rec-mov-imm) or-key
                                      load-pc lcode-p after-stub-addr call-stub bnz-hit)
  "define REC-EMIT-LINK-PROBE: load keyed/unkeyed probe stub address (supporting lcode fast-table
   stub when LCODE-P is true), call it, and branch to HIT when the returned entry is nonzero"
  (let ((key-cond (if lcode-p
                      '(and (= *rec-cell-per-inst* 0) (/= *rec-blk-key-hi* 0))
                      '(/= *rec-blk-key-hi* 0)))
        (stub-addr (if lcode-p
                       '(if (= *rec-cell-per-inst* 1) *rec-lcode-probe-stub* *rec-probe-stub*)
                       '*rec-probe-stub*)))
    `(defun rec-emit-link-probe (hit)
       "call host table probe stub; branch to HIT if returned entry is nonzero"
       (declare (type u32 hit))
       (let ((past 0))
         (declare (type u32 past))
         (if ,key-cond
             (progn
               ;; an address past 32 bits meets the mode's bits: no block with a mode is there (REC-KEY-IN-MODE)
               (when (and (= *rec-pc-bytes* 8) (= *rec-blk-key-past* 1))
                 (setq past (rec-seed-check (if (rec-host-be-p) (rec-pc-off) (+ (rec-pc-off) 4)) #xFFFFFFFF 0)))
               ,(or load-pc `(,ctx (if (= *rec-pc-bytes* 8) 8 4) 1 ,key (rec-pc-off)))
               (,load-imm ,ip0 *rec-blk-key-hi*)
               ,or-key
               (,load-imm ,ip0 (+ *rec-probe-stub* *rec-probe-stub-keyed-off*)))
             (,load-imm ,ip0 ,stub-addr))
         ,@(when after-stub-addr (list after-stub-addr))
         ,call-stub
         ,bnz-hit
         (when (/= past 0) (rec-patch-rel32 past)))
       nil)))

(defmacro define-rec-no-fp-mode (&key mode-load)
  "define host FP-mode hooks for hosts with fixed reset FP state (no per-block FP mode switching)"
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (defun rec-host-fp-reset-word () 0)
       (defun rec-host-fp-mode-entry-bytes () 0))
     (defun rec-fp-reset-word () 0)
     ,@(when mode-load
         '((defun rec-fp-mode-load (word) (declare (type u32 word) (ignore word)) nil)))))

(defmacro define-rec-slot8-guards (&key (wrap 'progn) slot8-nz load-neg8 and-mask load-stat or-imm test-nz)
  "define REC-GUARD-SLOT8 and REC-GUARD-SLOT8-MASK-OR-IMM link-guard helpers"
  `(progn
     (defun rec-guard-slot8 (off)
       "link guard that branches out when the 8-bit slot at OFF is nonzero -> where that branch ends"
       (declare (type u32 off) (ignorable off))
       (,wrap ,slot8-nz))

     (defun rec-guard-slot8-mask-or-imm (off8 off-mask off-stat imm)
       "link guard that branches out when the boolean (0/1) 8-bit slot at OFF8 is nonzero AND
        (slot32[OFF-MASK] & (slot32[OFF-STAT] | IMM)) != 0 -> where that branch ends"
       (declare (type u32 off8 off-mask off-stat imm) (ignorable off8 off-mask off-stat imm))
       (,wrap ,load-neg8
              ,and-mask
              ,load-stat
              (when (/= imm 0) ,or-imm)
              ,test-nz))))

(defmacro define-rec-lcode-probe-stub (&key tbl (load-imm 'rec-mov-imm) wrap prelude
                                            load-pc-masked compute-f check-ftag
                                            load-fepoch load-fslot check-noprobe check-len
                                            compute-pages check-stamps-prep check-stale0 check-stale1
                                            check-stamps-done load-entry add-base inc-probed
                                            ret-insn stale-cleanup zero-ret)
  "define REC-LCODE-PROBE-STUB-WRITE-AT: host-neutral local-code fast-table probe stub (lcode.lisp)
   checking ftag == pc + 1, noprobe[slot] == 0, 0 < len <= left, and page stamps <= fepoch."
  (let ((body
          `(progn
             ,@(when prelude (list prelude))
             (setq *rec-pos* 0)
             (let ((tag-miss 0) (noprobe-miss 0) (unfit 0) (stale0 0) (stale1 0))
               (declare (type u32 tag-miss noprobe-miss unfit stale0 stale1))
               ,load-pc-masked
               ,compute-f
               (,load-imm ,tbl ftags)
               (setq tag-miss ,check-ftag)
               (,load-imm ,tbl fepochs)
               ,load-fepoch
               (,load-imm ,tbl fslots)
               ,load-fslot
               (,load-imm ,tbl noprobes)
               (setq noprobe-miss ,check-noprobe)
               (,load-imm ,tbl lens)
               (setq unfit ,check-len)
               ,compute-pages
               ,@(when check-stamps-prep (list check-stamps-prep))
               (setq stale0 ,check-stale0)
               (setq stale1 ,check-stale1)
               ,@(when check-stamps-done (list check-stamps-done))
               (,load-imm ,tbl entries)
               ,load-entry
               (,load-imm ,tbl base)
               ,add-base
               ,inc-probed
               ,ret-insn
               ,@(when stale-cleanup
                   `((rec-patch-rel32 stale0)
                     (rec-patch-rel32 stale1)
                     ,stale-cleanup))
               (rec-patch-rel32 tag-miss)
               (rec-patch-rel32 noprobe-miss)
               (rec-patch-rel32 unfit)
               ,@(unless stale-cleanup
                   `((rec-patch-rel32 stale0)
                     (rec-patch-rel32 stale1)))
               ,zero-ret
               ,ret-insn)
             *rec-pos*)))
    `(defun rec-lcode-probe-stub-write-at (ftags fepochs fslots entries lens noprobes base
                                           fast-bits word-shift addr-mask page-shift insn-bytes)
       "local-code fast-table probe stub (lcode.lisp) in *rec-code* from 0 -> its length"
       (declare (type u64 ftags fepochs fslots entries lens noprobes base)
                (type u32 addr-mask insn-bytes)
                (type u8 fast-bits word-shift page-shift)
                ,@(when wrap
                    '((ignorable ftags fepochs fslots entries lens noprobes base
                                 fast-bits word-shift addr-mask page-shift insn-bytes))))
       ,(if wrap `(,wrap ,body) body))))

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
                                        load-addr-fn
                                        mask-stack mask-range
                                        sub-imm32-in-place sub-imm32-copy sub-imm32-gpr
                                        add-base-u32
                                        code-line-sub code-line-shr code-line-load-bnz
                                        stack-sub64 stack-sub64-off stack-shr64 stack-load-bnz
                                        (scratch-mask 0) zero-acc begin-diff64
                                        xor64 xor-imm32-acc mask-acc mask-tmp
                                        xor3 or64 guard-finish
                                        save-cell-chain cell-index-shift restore-cell-chain
                                        fp-wrap-p guard-call-bnz guard-call-wrap call-fn-addr)
  "define shared guest range/window/stack/code-line guards and link-guard accumulator primitives"
  (labels ((emit-addr (reg val)
             (if load-addr-fn
                 `(,load-addr-fn ,reg ,val)
                 `(progn (setq *rec-blk-host-addr* (+ *rec-blk-host-addr* 1))
                         (rec-mov-imm ,reg ,val)))))
    (let ((guard-call-body
            `(progn
               ,save-cell-chain
               ,(emit-addr ip0 '(host-code-link-at 0))
               ,cell-index-shift
               (rec-mov ,a0 (rec-reg :context))
               ,@(when fp-wrap-p '((rec-fp-for-c)))
               ,(or call-fn-addr '(rec-emit-entry-call fn-addr 0))
               ,@(when fp-wrap-p '((rec-fp-after-c-to *rec-fp-chain-word*)))
               ,restore-cell-chain
               ,guard-call-bnz)))
      `(progn
         (defun rec-emit-branch-taken (r off indirect)
           "R = whether the branch is taken: slot at OFF, or 1 for a register jump (INDIRECT 1)"
           (declare (type u8 r indirect) (type u32 off))
           (if (= indirect 1)
               (rec-mov-imm r 1)
               (,ctx 4 1 r off)))

         (defun rec-emit-stack-init (h base sp mask)
           "H = BASE + (guest SP & MASK), or (guest SP & MASK) when *rec-mem-flat* = 1"
           (declare (type u8 h base) (type u16 sp) (type u32 mask))
           (rec-load-gpr ,ip0 sp)
           ,(or mask-stack `(rec-emit-mask-u32 ,ip0 ,ip0 mask))
           (if (= *rec-mem-flat* 1)
               (rec-mov h ,ip0)
               ,add-base-u32)
           nil)

         (defun rec-emit-range-guard (dst src mask base limit inclusive)
           "DST = (SRC & MASK) - BASE in 32 bits; branch out unless DST < LIMIT (INCLUSIVE 1: <= LIMIT)"
           (declare (type u8 dst src inclusive) (type u32 mask base limit))
           ,(or mask-range '(rec-emit-mask-u32 dst src mask))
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
           (if (= base 0) (rec-mov-u32 k addr) ,code-line-sub)
           ,code-line-shr
           ,(emit-addr 'l 'lines-addr)
           ,code-line-load-bnz)

         (defun rec-emit-code-line-check-range (addr base bytes shift lines-addr k l)
           "branch out when ADDR is in [BASE, BASE+BYTES) and code-watch byte at LINES-ADDR[((ADDR - BASE) >> SHIFT)] is nonzero"
           (declare (type u8 addr shift k l) (type u32 base bytes) (type u64 lines-addr))
           (if (= base 0) (rec-mov-u32 k addr) ,code-line-sub)
           (let ((skip (rec-emit-cmp-u32-branch k bytes 1))
                 (slow 0))
             (declare (type u32 skip slow))
             ,code-line-shr
             ,(emit-addr 'l 'lines-addr)
             (setq slow ,code-line-load-bnz)
             (rec-patch-rel32 skip)
             slow))

         (defun rec-emit-stack-code-line-check (h membase off shift lines-addr k l)
           "branch out when code-watch byte for direct-stack store at H + OFF is nonzero"
           (declare (type u8 h membase shift k l) (type (signed-byte 32) off) (type u64 lines-addr))
           (if (= *rec-mem-flat* 1)
               (progn
                 (rec-mov k h)
                 (unless (= off 0) (rec-emit-stack-add k (wrap 32 off))))
               ,(or stack-sub64-off
                    `(progn ,stack-sub64
                            (unless (= off 0) (rec-emit-stack-add k (wrap 32 off))))))
           ,stack-shr64
           ,(emit-addr 'l 'lines-addr)
           ,stack-load-bnz)

         (defun rec-guard-scratch-mask ()
           "host registers (a bit each) written by the link-guard primitives besides the primary accumulator"
           ,scratch-mask)

         (defun rec-guard-begin-zero ()
           "start a link guard with the accumulator zeroed"
           ,(or zero-acc `(rec-mov-imm ,acc 0))
           nil)

         (defun rec-guard-begin-diff64 (off-a off-b)
           "start a link guard: nonzero unless the 64-bit state slots at OFF-A and OFF-B are equal"
           (declare (type u32 off-a off-b))
           ,(or begin-diff64
                `(progn (,ctx 8 1 ,acc off-a)
                        (,ctx 8 1 ,tmp off-b)
                        ,xor64))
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
             ,(or xor-imm32-acc `(progn (rec-mov-imm ,tmp expected) ,xor64)))
           ,(or mask-acc `(rec-emit-mask-u32 ,acc ,acc mask))
           nil)

         (defun rec-guard-or-slot32-mask (off mask)
           "OR (slot32[OFF] & MASK) into the link-guard accumulator"
           (declare (type u32 off mask))
           (,ctx 4 1 ,tmp off)
           ,(or mask-tmp `(rec-emit-mask-u32 ,tmp ,tmp mask))
           ,or64
           nil)

         (defun rec-guard-or-gpr-sub-mask (gpr base mask)
           "OR (((u32)GPR - BASE) & MASK) into the link-guard accumulator"
           (declare (type u16 gpr) (type u32 base mask))
           (rec-load-gpr ,tmp gpr)
           ,sub-imm32-gpr
           ,(or mask-tmp `(rec-emit-mask-u32 ,tmp ,tmp mask))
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
           (declare (type u64 fn-addr) ,@(when guard-call-wrap '((ignorable fn-addr))))
           ,(if guard-call-wrap `(,guard-call-wrap ,guard-call-body) guard-call-body))))))

(defmacro define-rec-zero-wait-note (&key load-addr inc-count chain-pos-fn pos-reg store-pos)
  "define REC-EMIT-ZERO-WAIT-NOTE: record a zero-wait load at block index POS in u32[2] at ADDR"
  `(defun rec-emit-zero-wait-note (addr pos scratch)
     "record a zero-wait load at block index POS in the u32[2] at ADDR: z[0] += 1, z[1] = chain->total + POS + 1"
     (declare (type u64 addr) (type u32 pos) (type u8 scratch))
     ,(or load-addr '(rec-mov-imm scratch addr))
     ,inc-count
     (,chain-pos-fn ,pos-reg (+ pos 1))
     ,store-pos
     nil))

(defmacro define-rec-aot-hcall-fp (&optional host-key &key abi fp-load-form fp-store-double-form fp-ret-single-form)
  "derive REC-AOT-HCALL-FP-ARG and REC-AOT-HCALL-RET-FP from DEFABI :args :float and :results :float
   (emits no-op stubs when the host ABI has no floating-point argument registers)"
  (let* ((a (cond (abi (if (consp abi) (eval abi) abi))
                  (host-key (abi-of-host host-key))
                  (t (host-abi))))
         (fregs (mapcar #'abi-float-reg-number (abi-args a :float)))
         (ri (abi-reg-number a (first (abi-results a :int))))
         (rf (and (abi-results a :float) (abi-float-reg-number (first (abi-results a :float))))))
    (declare (ignorable ri rf))
    (if (null fregs)
        '(progn
           (defun rec-aot-hcall-fp-arg (double v g)
             (declare (type u8 double v) (type u16 g) (ignore double v g))
             nil)
           (defun rec-aot-hcall-ret-fp (double g)
             (declare (type u8 double) (type u16 g) (ignore double g))
             nil))
        `(progn
           (defun rec-aot-hcall-fp-arg (double v g)
             "load float (DOUBLE 0) or double (DOUBLE 1) argument V from guest register G's slot (DEFABI)"
             (declare (type u8 double v) (type u16 g))
             (let ((hw (case v
                         ,@(loop for r in (butlast fregs) for i from 0 collect `(,i ,r))
                         (t ,(car (last fregs))))))
               (declare (type u8 hw))
               ,fp-load-form))

           (defun rec-aot-hcall-ret-fp (double g)
             "store float (DOUBLE 0) or double (DOUBLE 1) return value into guest register G (DEFABI)"
             (declare (type u8 double) (type u16 g))
             (if (= double 1)
                 ,(subst rf :rf fp-store-double-form)
                 ,(subst ri :ri (subst rf :rf fp-ret-single-form)))
             nil)))))

(defmacro define-rec-aot-thunk (&optional host-key &key abi (max-int 6) (max-float 8)
                                          (save-base :abi) align-stack-link
                                          prologue save-int save-int-pair
                                          save-float save-float-pair
                                          load-desc load-args call
                                          return-float epilogue)
  "derive REC-AOT-EMIT-THUNK from DEFABI via core:plan-thunk-frame across host architectures"
  (let* ((a (cond (abi (if (consp abi) (eval abi) abi))
                  (host-key (abi-of-host host-key))
                  (t (host-abi))))
         (sb (if (eq save-base :call-area)
                 (+ (or (abi-frame a :linkage) 0) (or (abi-frame a :param-save) 0))
                 save-base))
         (tf (plan-thunk-frame a :max-int max-int :max-float max-float
                               :save-base sb :align-stack-link align-stack-link))
         (fb (getf tf :frame-bytes))
         (sbase (getf tf :save-base))
         (lr-caller (abi-frame a :lr-caller-off))
         (env (list (cons :tf-sp (getf tf :sp))
                    (cons :tf-fp (getf tf :fp))
                    (cons :tf-link (getf tf :link))
                    (cons :tf-fb fb)
                    (cons :tf-neg-fb (- fb))
                    (cons :tf-neg-fb4-14 (logand (ash (- fb) -2) #x3FFF))
                    (cons :tf-fwords (ash fb -3))
                    (cons :tf-neg-fwords (- (ash fb -3)))
                    (cons :tf-sbase sbase)
                    (cons :tf-sbase4 (ash sbase -2))
                    (cons :tf-lr-off4 (and lr-caller (ash lr-caller -2)))
                    (cons :tf-a0 (getf tf :call-arg0))
                    (cons :tf-a1 (getf tf :call-arg1))
                    (cons :tf-ri (getf tf :ret-int))
                    (cons :tf-rf (getf tf :ret-float)))))
    (labels ((inst (form &rest extra)
               (sublis (append extra env) form))
             (emit-saves (pairs-key slots-key pair-tpl single-tpl)
               (if pair-tpl
                   (loop for (r1 r2 off) in (getf tf pairs-key)
                         collect (if r2
                                     (inst pair-tpl (cons :tf-r1 r1) (cons :tf-r2 r2)
                                           (cons :tf-off off) (cons :tf-off8 (ash off -3)))
                                     (inst single-tpl (cons :tf-r r1)
                                           (cons :tf-off off) (cons :tf-off8 (ash off -3)))))
                   (loop for (r . off) in (getf tf slots-key)
                         collect (inst single-tpl (cons :tf-r r)
                                       (cons :tf-off off) (cons :tf-off4 (ash off -2))
                                       (cons :tf-off8 (ash off -3)))))))
      `(defun rec-aot-emit-thunk ()
         "emit the C-to-CBC thunk into *rec-code* derived from core:plan-thunk-frame"
         (setq *rec-pos* 0 *rec-aot-nrel* 0)
         ,(inst prologue)
         ,@(emit-saves :int-pairs :int-slots save-int-pair save-int)
         ,@(emit-saves :float-pairs :float-slots save-float-pair save-float)
         ,(inst load-desc)
         ,(inst load-args)
         ,(inst call)
         ,(inst return-float)
         ,(inst epilogue)
         nil))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-wide-space-mask-bits (space)
    "when the build narrows the guest's wide address space below SPACE (:guest-space-bits,
     cmake/guestspace.cmake), return that bit count so recompiled blocks mask into the
     reserved wide space; else nil"
    (let ((gb (build-value :guest-space-bits nil)))
      (and (integerp gb) (integerp space) (< 0 gb space) gb))))

(defmacro define-rec-simple-wide-space (space-fn mem-fn &key narrow-fn ip1)
  "define DEFINE-REC-WIDE-SPACE for scalar hosts without a declared-space write hook"
  `(defmacro define-rec-wide-space (state)
     "STATE's memory, the wide space, for recompiled code (DEFMEM :space with no :slot)"
     (let* ((m (core::find-mem state))
            (space (getf m :space))
            (mask-bits (rec-wide-space-mask-bits space)))
       (unless (and space (null (getf m :slot)))
         (error "define-rec-wide-space: ~S's memory is not the wide space (DEFMEM :space with no :slot): ~S"
                state m))
       `(progn
          (defun ,',space-fn (load width r addr)
            (declare (type u8 load width r addr))
            ,(if (and mask-bits ',narrow-fn ',ip1)
                 `(progn
                    (,',narrow-fn ,',ip1 addr ,mask-bits)
                    (,',mem-fn load width r ,',ip1))
                 `(,',mem-fn load width r addr)))
          (defun rec-space-stored (addr nbytes)
            (declare (type u8 addr nbytes) (ignore addr nbytes)) nil)
          (defun rec-space-store-check () nil)))))

;;; ---- shared cold AOT indirect-jump / miss / epilogue stubs -----------------------------------------

(defmacro define-rec-aot-indirect-stubs (&key ctx ip1 a0 range-check align-check load-entry-zero
                                              compute-target jump-target)
  "define REC-AOT-EMIT-INDIRECT-STUBS (ind_jump, indmiss, epilogue) from host dense-table steps"
  `(defun rec-aot-emit-indirect-stubs (base ncode table-sym text-sym save-k)
     "emit the single shared cold AOT stubs (ind_jump, indmiss, epilogue) into *rec-code*"
     (declare (type u64 base ncode) (type u32 table-sym text-sym save-k))
     (rec-prologue-begin)
     (setq *rec-aot-stub-slowret* *rec-pos* *rec-aot-stub-indjump* *rec-pos*)
     (let ((past ,range-check) ,@(when align-check '((odd 0))) (none 0))
       (declare (type u32 past ,@(when align-check '(odd)) none))
       ,@(when align-check `((setq odd ,align-check)))
       (setq none ,load-entry-zero)
       ,compute-target
       ,jump-target
       (rec-patch-rel32 past)
       ,@(when align-check '((rec-patch-rel32 odd)))
       (rec-patch-rel32 none))
     (setq *rec-aot-stub-indmiss* *rec-pos*)
     (,ctx 8 0 ,ip1 (rec-pc-off))
     (,ctx 8 0 ,ip1 (rec-npc-off))
     (rec-mov-imm ,a0 1)
     (setq *rec-aot-stub-epilogue* *rec-pos*)
     (rec-emit-epilogue)
     nil))

(defmacro define-rec-aot-dense-indirect (&key ctx ip1 a0 range-check align-check load-entry-zero
                                              compute-target-inline compute-target-stub jump-target)
  "define both REC-AOT-EMIT-INDIRECT-LINK and REC-AOT-EMIT-INDIRECT-STUBS from one shared dense-table spec"
  `(progn
     (defun rec-aot-emit-indirect-link (base ncode table-sym text-sym ctx-arg mem-arg)
       "emit inline dense-table tail-jump on the stored next pc"
       (declare (type u64 base ncode) (type u32 table-sym text-sym) (type u8 ctx-arg mem-arg))
       (emit-rec-aot-indirect-link ctx-arg mem-arg
         :range-check ,range-check
         ,@(when align-check `(:align-check ,align-check))
         :load-entry-zero ,load-entry-zero
         :compute-target ,compute-target-inline
         :jump-target ,jump-target)
       nil)

     (define-rec-aot-indirect-stubs
       :ctx ,ctx :ip1 ,ip1 :a0 ,a0
       :range-check ,range-check
       ,@(when align-check `(:align-check ,align-check))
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
