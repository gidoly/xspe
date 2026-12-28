;;;; emitisa.lisp - generic DEFINSN + DEFABI + DEFABI-RELOCS recompiler host emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derives the entire scalar recompiler host layer and AOT instruction hooks for any
;;;; DEFINSN host ISA directly from its DEFISA, DEFABI, and DEFABI-RELOCS declarations.
;;;; No opcode bit pattern is written by hand: every emitted instruction word is packed
;;;; from core:insn-match and core:insn-fields of the host ISA's DEFINSN table.

(in-package :rec)

;;; ---- host ISA, ABI and DEFINSN encoder derivation ---------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Ensure rec-host-isa-sym and isel host registration are active (defined in emitsolv.lisp)
  (rec-ensure-isel-host)

  (defun isa-emit-fact (key &optional default)
    "declarative :emit override from DEFABI-RELOCS, else automatically derived from DEFINSN via emitsolv.lisp"
    (let ((v (or (core:abi-reloc-emit (host-abi) key)
                 (and (fboundp 'isa-solved) (isa-solved key)))))
      (if v v default)))

  (defun isa-host-info () (find-isa (rec-host-isa-sym)))
  (defun isa-word-bytes () (floor (isa-word-bits (isa-host-info)) 8))
  (defun isa-be-p () (eq (isa-endian (isa-host-info)) :big))
  (defun isa-patch-bytes () (or (core:abi-reloc-elf (host-abi) :patch-bytes) 4))
  (defun isa-abi-word-bytes () (floor (or (abi (host-abi) :word-bits) 32) 8))

  (defun isa-find-insn (name)
    "find DEFINSN NAME in the active host ISA (package-independent)"
    (core::reloc-find-insn (rec-host-isa-sym) name))

  (defun rec-isa-pack-form (name &rest fields)
    "compile-time form packing DEFINSN NAME of the host ISA with keyword FIELDS (:field expr ...)"
    (let* ((i (isa-find-insn name))
           (parts nil))
      (loop for (k v) on fields by #'cddr
            do (let ((f (find (symbol-name k) (insn-fields i)
                              :key (lambda (f) (symbol-name (first f))) :test #'string-equal)))
                 (unless f
                   (error "emitisa: ~S has no field ~S (fields: ~S)"
                          name k (mapcar #'first (insn-fields i))))
                 (push `(ash (logand ,v ,(1- (ash 1 (third f)))) ,(second f)) parts)))
      (if parts
          `(logior ,(insn-match i) ,@(nreverse parts))
          (insn-match i))))

  (defun isa-frame () (abi-frame-layout (host-abi) :extra-slots 0))
  (defun isa-call-frame () (abi-call-frame-layout (host-abi) 5))
  (defun isa-reg-args-p () (not (null (abi-args (host-abi) :int))))

  (defun isa-emit-step (step)
    "compile one declarative :emit template step into static-subset Lisp code"
    (cond
      ((null step) nil)
      ((not (consp step)) step)
      ((member (car step) '(progn if when unless let let* cond case setq dotimes))
       (case (car step)
         ((progn when unless)
          `(,(car step) ,@(when (member (car step) '(when unless)) (list (second step)))
            ,@(mapcar #'isa-emit-step (if (eq (car step) 'progn) (cdr step) (cddr step)))))
         (if `(if ,(second step) ,(isa-emit-step (third step)) ,(isa-emit-step (fourth step))))
         ((let let*) `(,(car step) ,(second step)
                       ,@(loop for form in (cddr step)
                               collect (if (and (consp form) (eq (car form) 'declare))
                                           form
                                           (isa-emit-step form)))))
         (cond `(cond ,@(loop for clause in (cdr step)
                              collect (cons (car clause) (mapcar #'isa-emit-step (cdr clause))))))
         (case `(case ,(second step)
                  ,@(loop for clause in (cddr step)
                          collect (cons (car clause) (mapcar #'isa-emit-step (cdr clause))))))
         (dotimes `(dotimes ,(second step)
                     ,@(mapcar #'isa-emit-step (cddr step))))
         (t step)))
      ((eq (car step) :word) `(rec-isa-word ,(second step)))
      ((eq (car step) :ext16) `(rec-isa-u16 ,(second step)))
      ((eq (car step) :ext32) `(rec-isa-u32 ,(second step)))
      ((eq (car step) :delay) '(rec-isa-nop))
      ((eq (car step) :mark) `(setq ,(second step) *rec-pos*))
      ((eq (car step) :note)
       (if (fourth step)
           `(rec-aot-note-at ,(fourth step) ,(second step) ,(third step))
           `(rec-aot-note ,(second step) ,(third step))))
      ((eq (car step) :lit-load)
       ;; PC-relative 32-bit inline literal pool load (e.g. SH-4 mov.l @(disp,pc), r)
       (destructuring-bind (reg val &optional note-addr note-kind) (cdr step)
         `(rec-isa-lit-load ,reg ,val ,(or note-addr 0) ,(or note-kind 255))))
      ((eq (car step) :imm) `(rec-mov-imm ,(second step) ,(third step)))
      ((eq (car step) :mov) `(rec-mov ,(second step) ,(third step)))
      ((eq (car step) :add) `(rec-isa-add ,(second step) ,(third step) ,(fourth step)))
      ((eq (car step) :sub) `(rec-isa-sub ,(second step) ,(third step) ,(fourth step)))
      ((eq (car step) :and) `(rec-isa-and ,(second step) ,(third step) ,(fourth step)))
      ((eq (car step) :or)  `(rec-isa-or  ,(second step) ,(third step) ,(fourth step)))
      ((eq (car step) :add-sp) `(rec-isa-add-sp ,(second step)))
      ((eq (car step) :load-mem) `(rec-isa-base-mem ,(second step) 1 ,(third step) ,(fourth step) ,(fifth step)))
      ((eq (car step) :store-mem) `(rec-isa-base-mem ,(second step) 0 ,(third step) ,(fourth step) ,(fifth step)))
      ((eq (car step) 'isa-narrow) step)
      ((and (symbolp (car step)) (not (keywordp (car step))))
       `(rec-isa-word ,(apply #'rec-isa-pack-form (car step) (cdr step))))
      (t (error "emitisa: unknown template step ~S" step))))

  (defun isa-intern-rec (form)
    "re-intern ISA-package symbols in a declarative :emit template into :rec while keeping CL/CORE/keywords"
    (cond
      ((null form) nil)
      ((symbolp form)
       (let ((p (symbol-package form)))
         (if (or (keywordp form) (eq p (find-package :cl)) (eq p (find-package :core)))
             form
             (intern (symbol-name form) :rec))))
      ((consp form) (cons (isa-intern-rec (car form)) (isa-intern-rec (cdr form))))
      (t form)))

  (defun isa-emit-template (key &optional (required t))
    "expand declarative :emit template KEY into a PROGN of compiled steps"
    (let ((tpl (isa-emit-fact key)))
      (unless tpl
        (if required
            (error "emitisa: ABI ~S DEFABI-RELOCS :emit is missing ~S" (host-abi) key)
            (return-from isa-emit-template nil)))
      `(progn ,@(mapcar #'isa-emit-step (isa-intern-rec tpl))))))

;;; ---- low-level word writers and derived constants ---------------------------------------------------

(defmacro isa-defconst-from-abi ()
  (let* ((a (host-abi))
         (args (abi-arg-numbers a :int))
         (res (abi-result-numbers a :int))
         (sp (abi-reg-number a (abi a :sp)))
         (lk (and (stringp (abi a :link)) (abi-reg-number a (abi a :link))))
         (ip0 (isa-emit-fact :ip0))
         (ip1 (isa-emit-fact :ip1))
         (ip2 (or (isa-emit-fact :ip2) ip0))
         (lay (isa-frame))
         (clay (isa-call-frame)))
    `(progn
       (defconstant +isa-sp+ ,sp)
       (defconstant +isa-lr+ ,(or lk 0))
       (defconstant +isa-ip0+ ,ip0)
       (defconstant +isa-ip1+ ,ip1)
       (defconstant +isa-ip2+ ,ip2)
       (defconstant +isa-ret0+ ,(first res))
       (defconstant +isa-ret1+ ,(or (second res) (first res)))
       (defconstant +isa-a0+ ,(or (first args) (first res)))
       (defconstant +isa-a1+ ,(or (second args) (first res)))
       (defconstant +isa-a2+ ,(or (third args) (first res)))
       (defconstant +isa-a3+ ,(or (fourth args) (first res)))
       (defconstant +isa-frame-size+ ,(getf lay :size))
       (defconstant +isa-lr-off+ ,(or (getf lay :lr-off) 0))
       (defconstant +isa-lr-caller-off+ ,(or (getf lay :lr-caller-off) 0))
       (defconstant +isa-arg-frame-size+ ,(getf clay :size))
       (defconstant +isa-arg-save-base+ ,(getf clay :save-base)))))
(isa-defconst-from-abi)

(defmacro define-isa-writers ()
  (let ((wb (or (isa-emit-fact :insn-bytes) (isa-word-bytes)))
        (sh (or (isa-emit-fact :insn-shift) 0))
        (be (isa-be-p))
        (nop (first (or (core:abi-reloc-elf (host-abi) :nop-bytes) '((0 0 0 0))))))
    `(progn
       (defun rec-isa-u16 (w)
         "append a 16-bit word in host ISA byte order"
         (declare (type u64 w))
         ,(if be
              '(setf (aref *rec-code* *rec-pos*)       (ldb (byte 8 8) w)
                     (aref *rec-code* (+ *rec-pos* 1)) (ldb (byte 8 0) w))
              '(setf (aref *rec-code* *rec-pos*)       (ldb (byte 8 0) w)
                     (aref *rec-code* (+ *rec-pos* 1)) (ldb (byte 8 8) w)))
         (setq *rec-pos* (+ *rec-pos* 2))
         nil)

       (defun rec-isa-u32 (w)
         "append a 32-bit word in host ISA byte order"
         (declare (type u64 w))
         ,(if be
              '(setf (aref *rec-code* *rec-pos*)       (ldb (byte 8 24) w)
                     (aref *rec-code* (+ *rec-pos* 1)) (ldb (byte 8 16) w)
                     (aref *rec-code* (+ *rec-pos* 2)) (ldb (byte 8 8)  w)
                     (aref *rec-code* (+ *rec-pos* 3)) (ldb (byte 8 0)  w))
              '(dotimes (k 4)
                 (setf (aref *rec-code* (+ *rec-pos* k)) (ldb (byte 8 (* 8 k)) w))))
         (setq *rec-pos* (+ *rec-pos* 4))
         nil)

       (defun rec-isa-word (w)
         "append one host instruction word in host ISA byte order"
         (declare (type u64 w))
         ,(let ((val (if (= sh 0) 'w `(ash w ,(- sh)))))
            (if (= wb 2) `(rec-isa-u16 ,val) `(rec-isa-u32 ,val))))

       (defun rec-isa-nop ()
         "append one host NOP instruction (derived from DEFABI-RELOCS :nop-bytes)"
         ,@(loop for b in nop for k from 0
                 collect `(setf (aref *rec-code* (+ *rec-pos* ,k)) ,b))
         (setq *rec-pos* (+ *rec-pos* ,(length nop)))
         nil)

       (defun rec-aot-nop-bytes (n)
         "fill *rec-code*[0..N-1] with host NOP instructions -> N"
         (declare (type u32 n))
         (let ((i 0))
           (declare (type u32 i))
           (loop while (< i n) do
             ,@(loop for b in nop for k from 0
                     collect `(setf (aref *rec-code* (+ i ,k)) ,b))
             (setq i (+ i ,(length nop))))
           (setq *rec-pos* n)
           n)))))
(define-isa-writers)

;;; ---- optional inline PC-relative 32-bit literal pool load (SH-4) ------------------------------------

(defmacro define-isa-lit-load ()
  (let ((lit (isa-emit-fact :lit-pool)))
    (if lit
        (destructuring-bind (&key load-insn reg-field disp-field bra-insn bra-field) lit
          `(progn
             (defun rec-aot-text-align () 4)
             (defun rec-isa-lit-load (r val note-addr note-kind)
               "load 32-bit constant or symbol address into R via inline PC-relative literal pool"
               (declare (type u8 r note-kind) (type u64 val note-addr))
               (let ((aligned (= (logand *rec-pos* 2) 0)))
                 (rec-isa-word ,(rec-isa-pack-form load-insn reg-field 'r disp-field 1))
                 (rec-isa-word ,(rec-isa-pack-form bra-insn bra-field '(if aligned 3 2)))
                 (rec-isa-nop)
                 (when aligned (rec-isa-nop))
                 (let ((lpos *rec-pos*))
                   (declare (type u32 lpos))
                   (rec-isa-u32 val)
                   (when (/= note-kind 255)
                     (rec-aot-note-at lpos note-addr note-kind))))
               nil)))
        '(defun rec-isa-lit-load (r val note-addr note-kind)
           (declare (type u8 r note-kind) (type u64 val note-addr) (ignore r val note-addr note-kind))
           nil))))
(define-isa-lit-load)

;;; ---- scalar arithmetic, moves, immediates and memory (compiled from DEFABI-RELOCS :emit) ------------

(defmacro define-isa-primitives ()
  `(progn
     (defun rec-mov (dst src)
       "host register DST = SRC"
       (declare (type u8 dst src))
       (unless (= dst src)
         ,(isa-emit-template :mov))
       nil)

     (defun rec-mov-imm (r v)
       "materialize constant V into host register R without clobbering other registers"
       (declare (type u8 r) (type u64 v))
       ,(isa-emit-template :imm)
       nil)

     (defun rec-isa-add (dst a b)
       (declare (type u8 dst a b))
       ,(isa-emit-template :add)
       nil)

     (defun rec-isa-sub (dst a b)
       (declare (type u8 dst a b))
       ,(isa-emit-template :sub)
       nil)

     (defun rec-isa-and (dst a b)
       (declare (type u8 dst a b))
       ,(isa-emit-template :and)
       nil)

     (defun rec-isa-or (dst a b)
       (declare (type u8 dst a b))
       ,(isa-emit-template :or)
       nil)

     (defun rec-isa-shli (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(isa-emit-template :shli))
       nil)

     (defun rec-isa-shri (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(isa-emit-template :shri))
       nil)

     (defun rec-isa-srai (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(isa-emit-template :srai))
       nil)

     (defun rec-isa-add-sp (delta)
       "adjust stack pointer by signed byte DELTA"
       (declare (type (signed-byte 32) delta))
       (unless (= delta 0)
         ,(isa-emit-template :add-sp))
       nil)

     (defun rec-isa-base-mem (size load r base off)
       "load (LOAD 1, zero-extended) or store SIZE bytes (1/2/4/8) of R at [BASE + OFF]"
       (declare (type u8 size load r base) (type u32 off))
       (if (= load 1)
           ,(isa-emit-template :load-mem)
           ,(isa-emit-template :store-mem))
       nil)

     (defun rec-isa-aot-addr (r sym)
       "load address of ELF symbol SYM into register R (noted kind 4)"
       (declare (type u8 r) (type u32 sym))
       ,(isa-emit-template :addr-aot)
       nil)

     (defun rec-isa-jump-reg (r)
       "indirect jump to host address in register R"
       (declare (type u8 r))
       ,(isa-emit-template :jump-reg)
       nil)))
(define-isa-primitives)

;;; ---- state and guest memory accesses (32-bit/64-bit, LE/BE derived from DEFABI/DEFISA) --------------

(defun rec-isa-ctx (size load r off)
  "load or store SIZE bytes (1/2/4/8) of register R at [context + OFF]; on 32-bit hosts an 8-byte
   access reads/writes the low 32-bit word (at +4 on BE) and zeroes the high 32-bit word on store"
  (declare (type u8 size load r) (type u32 off))
  (if (and (= size 8) (= (rec-word-bytes) 4))
      (let ((lo-off (if (rec-host-be-p) (+ off 4) off))
            (hi-off (if (rec-host-be-p) off (+ off 4))))
        (declare (type u32 lo-off hi-off))
        (if (= load 1)
            (rec-isa-base-mem 4 1 r (rec-reg :context) lo-off)
            (let ((z (if (= r +isa-ip0+) +isa-ip1+ +isa-ip0+)))
              (declare (type u8 z))
              (rec-isa-base-mem 4 0 r (rec-reg :context) lo-off)
              (rec-mov-imm z 0)
              (rec-isa-base-mem 4 0 z (rec-reg :context) hi-off))))
      (rec-isa-base-mem size load r (rec-reg :context) off))
  nil)

(defmacro isa-narrow (dst src width)
  (let ((vd (gensym "D")) (vs (gensym "S")) (vw (gensym "W"))
        (wb (* 8 (isa-abi-word-bytes))))
    `(let ((,vd ,dst) (,vs ,src) (,vw ,width))
       (declare (type u8 ,vd ,vs ,vw))
       (if (>= ,vw ,wb)
           (rec-mov ,vd ,vs)
           (progn
             (rec-isa-shli ,vd ,vs (- ,wb ,vw))
             (rec-isa-shri ,vd ,vd (- ,wb ,vw)))))))

(defmacro isa-insert (dst src pos width)
  (let ((vd (gensym "D")) (vs (gensym "S")) (vp (gensym "P")) (vw (gensym "W"))
        (wb (* 8 (isa-abi-word-bytes))))
    `(let* ((,vd ,dst) (,vs ,src) (,vp ,pos) (,vw ,width)
            (mask (ash (1- (ash 1 ,vw)) ,vp)))
       (declare (type u8 ,vd ,vs ,vp ,vw) (type u64 mask))
       (rec-mov-imm +isa-ip0+ (wrap ,wb (lognot mask)))
       (rec-isa-and ,vd ,vd +isa-ip0+)
       (rec-isa-shli +isa-ip0+ ,vs (- ,wb ,vw))
       (rec-isa-shri +isa-ip0+ +isa-ip0+ (- ,wb ,vw ,vp))
       (rec-isa-or ,vd ,vd +isa-ip0+))))

(define-rec-state rec-isa-ctx isa-narrow isa-insert +isa-ip0+ +isa-ip1+ :custom-u64 t)

(defun rec-store-u64 (off v)
  "[context + OFF] = V (64 bits, endian-aware on 32-bit hosts)"
  (declare (type u32 off) (type u64 v))
  (if (= (rec-word-bytes) 8)
      (progn (rec-mov-imm +isa-ip0+ v)
             (rec-isa-base-mem 8 0 +isa-ip0+ (rec-reg :context) off))
      (let ((lo-off (if (rec-host-be-p) (+ off 4) off))
            (hi-off (if (rec-host-be-p) off (+ off 4))))
        (declare (type u32 lo-off hi-off))
        (rec-mov-imm +isa-ip0+ (ldb (byte 32 0) v))
        (rec-isa-base-mem 4 0 +isa-ip0+ (rec-reg :context) lo-off)
        (rec-mov-imm +isa-ip0+ (ldb (byte 32 32) v))
        (rec-isa-base-mem 4 0 +isa-ip0+ (rec-reg :context) hi-off)))
  nil)

(defmacro rec-host-membase-p ()
  "compile-time predicate: true when the active host layer keeps a membase register"
  (and (host-layer (rec-host-key) :membase) t))

(defun rec-isa-mem (load width r addr)
  "load (LOAD 1, zero-extended) or store WIDTH bits (8/16/32/64) of R at guest address ADDR"
  (declare (type u8 load width r addr))
  (let ((sz (case width (8 1) (16 2) (32 4) (t (rec-word-bytes)))))
    (declare (type u8 sz))
    (if (rec-host-membase-p)
        (progn
          (rec-isa-add +isa-ip0+ (rec-reg :membase) addr)
          (rec-isa-base-mem sz load r +isa-ip0+ 0))
        (rec-isa-base-mem sz load r addr 0)))
  nil)

(defmacro define-rec-wide-space (state)
  (let ((m (core::find-mem state)))
    (unless (and (getf m :space) (null (getf m :slot)))
      (error "define-rec-wide-space: ~S's memory is not the wide space: ~S" state m))
    '(progn
       (defun rec-isa-space (load width r addr)
         (declare (type u8 load width r addr))
         (rec-isa-mem load width r addr))
       (defun rec-space-stored (addr nbytes)
         (declare (type u8 addr nbytes) (ignore addr nbytes)) nil)
       (defun rec-space-store-check () nil))))

;;; ---- branches and DEFABI-RELOCS derived patcher -----------------------------------------------------

(defun rec-isa-branch-overflow (p target w)
  "refuse an out-of-range intra-block branch instead of silently writing 0"
  (declare (type u32 p target) (type u64 w))
  (host-write-string "rec: host branch (word ")
  (host-write-hex w 8)
  (host-write-string ") at ")
  (host-write-hex p 8)
  (host-write-string " to ")
  (host-write-hex target 8)
  (host-write-string " is out of range")
  (host-newline)
  (setf (aref *rec-code* (+ (length *rec-code*) 1)) 0)
  nil)

(defmacro define-isa-branches ()
  `(progn
     (define-rec-reloc-patcher ,(rec-host-key) ,(rec-host-isa-sym)
       :entries ,(or (core:abi-relocs (host-abi)) (isa-solved :entries))
       :on-overflow (rec-isa-branch-overflow p target w))

     (defun rec-isa-emit-jump-raw (d)
       "emit unconditional PC-relative jump by signed byte offset D -> patch end pos"
       (declare (type u64 d))
       (let ((mark 0))
         (declare (type u32 mark))
         ,(isa-emit-template :jump)
         mark))

     (defun rec-emit-jmp (target)
       (declare (type u32 target))
       (rec-isa-emit-jump-raw (wrap 64 (- target *rec-pos*)))
       nil)

     (defun rec-isa-branch-eq (a b)
       (declare (type u8 a b))
       (let ((mark 0))
         (declare (type u32 mark))
         ,(isa-emit-template :branch-eq)
         mark))

     (defun rec-isa-branch-ne (a b)
       (declare (type u8 a b))
       (let ((mark 0))
         (declare (type u32 mark))
         ,(isa-emit-template :branch-ne)
         mark))

     (defun rec-isa-branch-geu (a b)
       (declare (type u8 a b))
       (let ((mark 0))
         (declare (type u32 mark))
         ,(isa-emit-template :branch-geu)
         mark))

     (defun rec-aot-emit-branch-z-skip (r nz)
       "branch when R /= 0 (NZ 1) or R = 0 (NZ 0) -> patch end pos"
       (declare (type u8 r nz))
       (let ((mark 0))
         (declare (type u32 mark))
         ,(isa-emit-template :branch-z)
         mark))))
(define-isa-branches)

(defmacro isa-skip () '(rec-isa-emit-jump-raw 0))

;;; ---- frame prologue and epilogue derived from DEFABI ------------------------------------------------

(defmacro define-isa-frame ()
  (let* ((a (host-abi))
         (lay (isa-frame))
         (wb (getf lay :slot-bytes))
         (size (getf lay :size))
         (base (getf lay :save-base))
         (regs (getf lay :save-regs))
         (lr-caller (getf lay :lr-caller-off))
         (lr-off (getf lay :lr-off))
         (link (abi a :link))
         (has-reg-args (isa-reg-args-p))
         (has-membase (host-layer (rec-host-key) :membase))
         (save-link (isa-emit-fact :save-link))
         (restore-link (isa-emit-fact :restore-link))
         (back-chain (and lr-caller (= wb 4) (>= (or (abi-frame a :linkage) 0) 8))))
    `(progn
       (defun rec-emit-pops ()
         "restore callee-saved registers, link register and release the ABI frame"
         ,@(loop for r in regs for off from base by wb
                 collect `(rec-isa-base-mem ,wb 1 ,r +isa-sp+ ,off))
         ,@(cond
             (restore-link `((let ((off ,lr-off)) (declare (type u32 off) (ignorable off))
                               ,(isa-emit-template :restore-link))))
             ((stringp link) `((rec-isa-base-mem ,wb 1 +isa-lr+ +isa-sp+ ,lr-off)))
             (t nil))
         (rec-isa-add-sp ,size)
         nil)

       (defun rec-emit-epilogue ()
         (rec-emit-pops)
         ,(isa-emit-template :ret)
         nil)

       (defun rec-emit-prologue ()
         (setq *rec-npool* 0 *rec-nfix* 0)
         (when (= *rec-aot-internal* 1)
           (let ((entry (rec-prologue-begin)))
             (declare (type u32 entry))
             (setq *rec-aot-inner* entry *rec-dirty* (1- (ash 1 (+ *rec-nalias* *rec-aot-extra-n*))))
             (return-from rec-emit-prologue entry)))
         (let ((entry (rec-prologue-begin)))
           (declare (type u32 entry))
           ,@(when (and lr-caller save-link)
               `((let ((off ,lr-caller)) (declare (type u32 off) (ignorable off))
                   ,(isa-emit-template :save-link))))
           ,@(if back-chain
                 `((rec-mov +isa-ip0+ +isa-sp+)
                   (rec-isa-add-sp ,(- size))
                   (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ 0))
                 `((rec-isa-add-sp ,(- size))))
           ,@(when (and (not lr-caller) lr-off)
               (if save-link
                   `((let ((off ,lr-off)) (declare (type u32 off) (ignorable off))
                       ,(isa-emit-template :save-link)))
                   (when (stringp link)
                     `((rec-isa-base-mem ,wb 0 +isa-lr+ +isa-sp+ ,lr-off)))))
           ,@(loop for r in regs for off from base by wb
                   collect `(rec-isa-base-mem ,wb 0 ,r +isa-sp+ ,off))
           ,@(if has-reg-args
                 `((rec-mov (rec-reg :context) +isa-a0+)
                   ,@(when has-membase '((rec-mov (rec-reg :membase) +isa-a1+))))
                 ;; Stack-arg ABI (e.g. m68k-sysv): arg0 (cpu) sits at [sp + size + wb]
                 `((rec-isa-base-mem ,wb 1 (rec-reg :context) +isa-sp+ ,(+ size wb))
                   ,@(when has-membase
                       `((rec-isa-base-mem ,wb 1 (rec-reg :membase) +isa-sp+ ,(+ size (* 2 wb)))))))
           (when (= *rec-aot* 1)
             (setq *rec-aot-save-k* (- *rec-pos* entry)))
           (rec-prologue-finish entry))))))
(define-isa-frame)

;;; ---- JIT chaining stubs (not used in AOT mode) ------------------------------------------------------

(defun rec-emit-link (n cost) (declare (type u32 n cost) (ignore n cost)) nil)
(defun rec-emit-chain-add-native (delta) (declare (type u32 delta) (ignore delta)) nil)
(defun rec-cell-repatch (cell) (declare (type u32 cell) (ignore cell)) nil)
(defun rec-cell-repatch-at (imm-pos cell) (declare (type u32 imm-pos cell) (ignore imm-pos cell)) nil)
(defun rec-probe-stub-ensure () nil)
(defun rec-probe-stub-ensure-locked () nil)

;;; ---- scalar host protocol, exits, traps, seeds and calls --------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-host-fp-reset-word () 0)
  (defun rec-host-fp-mode-entry-bytes () 0))
(defun rec-fp-reset-word () 0)

(define-rec-scalar-host)
(define-rec-block-exit +isa-ret0+ isa-skip)

(defun rec-seed-check (off mask expect)
  (declare (type u32 off mask expect))
  (rec-isa-ctx 4 1 +isa-ip1+ off)
  (rec-mov-imm +isa-ip0+ mask)
  (rec-isa-and +isa-ip1+ +isa-ip1+ +isa-ip0+)
  (if (= expect 0)
      (rec-aot-emit-branch-z-skip +isa-ip1+ 1)
      (progn (when (/= expect mask) (rec-mov-imm +isa-ip0+ expect))
             (rec-isa-branch-ne +isa-ip1+ +isa-ip0+))))

(defun rec-trap-check (r)
  (declare (type u8 r))
  (rec-aot-emit-branch-z-skip r 1))

(defun rec-cond-skip (r)
  (declare (type u8 r))
  (rec-aot-emit-branch-z-skip r 0))

(defun rec-slot-mask-update (off clear-mask or-val)
  (declare (type u32 off clear-mask or-val))
  (rec-isa-ctx 4 1 +isa-ip1+ off)
  (rec-mov-imm +isa-ip0+ (wrap 32 (lognot clear-mask)))
  (rec-isa-and +isa-ip1+ +isa-ip1+ +isa-ip0+)
  (when (/= or-val 0)
    (rec-mov-imm +isa-ip0+ or-val)
    (rec-isa-or +isa-ip1+ +isa-ip1+ +isa-ip0+))
  (rec-isa-ctx 4 0 +isa-ip1+ off)
  nil)

(defmacro define-isa-calls ()
  (let* ((a (host-abi))
         (wb (isa-abi-word-bytes))
         (be (isa-be-p))
         (reg-args (isa-reg-args-p))
         (u64-align (abi a :u64-arg-align))
         (align (or (abi a :align) wb))
         (param-save (or (abi-frame a :param-save) 0))
         (step-stack (core::abi-align-up (* 3 wb) align))
         (arg-regs (abi-arg-numbers a :int))
         (rest-regs (rest arg-regs))
         (n-rest-regs (length rest-regs))
         (need-reg-spill (and reg-args (< n-rest-regs 5))))
    `(progn
       (defun rec-emit-entry-call (addr kind)
         "call external/runtime symbol ADDR noted as KIND"
         (declare (type u64 addr) (type u8 kind))
         ,(isa-emit-template :call-aot)
         nil)

       (defun rec-isa-save-args (nargs a0 a1 a2 a3 a4)
         (declare (type u8 nargs a0 a1 a2 a3 a4))
         (rec-isa-add-sp (- +isa-arg-frame-size+))
         (dotimes (k nargs)
           (rec-isa-base-mem ,wb 0 (rec-call-arg-reg k a0 a1 a2 a3 a4)
                             +isa-sp+ (+ +isa-arg-save-base+ (* ,wb k))))
         nil)

       (defun rec-isa-restore-args (nargs)
         (declare (type u8 nargs))
         ,@(when (and reg-args (not need-reg-spill))
             `((dotimes (k nargs)
                 (let ((dst (case k
                              ,@(loop for r in rest-regs for i from 0 collect `(,i ,r))
                              (t +isa-a1+))))
                   (declare (type u8 dst))
                   (rec-isa-base-mem ,wb 1 dst +isa-sp+ (+ +isa-arg-save-base+ (* ,wb k)))))))
         (rec-isa-add-sp +isa-arg-frame-size+)
         nil)

       ,@(when need-reg-spill
           `((defun rec-isa-call-invoke (addr nargs)
               "marshal NARGS saved args into register + stack slots for 4-arg-register ABIs, then call ADDR"
               (declare (type u64 addr) (type u8 nargs))
               (if (<= nargs ,n-rest-regs)
                   (progn
                     (dotimes (k nargs)
                       (let ((dst (case k
                                    ,@(loop for r in rest-regs for i from 0 collect `(,i ,r))
                                    (t +isa-a1+))))
                         (declare (type u8 dst))
                         (rec-isa-base-mem ,wb 1 dst +isa-sp+ (+ +isa-arg-save-base+ (* ,wb k)))))
                     (rec-isa-add-sp +isa-arg-frame-size+)
                     (rec-mov +isa-a0+ (rec-reg :context))
                     (rec-emit-entry-call addr 1))
                   (let* ((extra-n (- nargs ,n-rest-regs))
                          (fsize (wrap 32 (* ,align (ceiling (+ ,param-save (* ,wb extra-n)) ,align)))))
                     (declare (type u32 extra-n fsize))
                     (rec-isa-add-sp (- (the (signed-byte 32) fsize)))
                     (dotimes (k extra-n)
                       (rec-isa-base-mem ,wb 1 +isa-ip0+ +isa-sp+
                                         (+ fsize +isa-arg-save-base+ (* ,wb (+ ,n-rest-regs k))))
                       (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ (+ ,param-save (* ,wb k))))
                     (dotimes (k ,n-rest-regs)
                       (let ((dst (case k
                                    ,@(loop for r in rest-regs for i from 0 collect `(,i ,r))
                                    (t +isa-a1+))))
                         (declare (type u8 dst))
                         (rec-isa-base-mem ,wb 1 dst +isa-sp+ (+ fsize +isa-arg-save-base+ (* ,wb k)))))
                     (rec-mov +isa-a0+ (rec-reg :context))
                     (rec-emit-entry-call addr 1)
                     (rec-isa-add-sp (+ (the (signed-byte 32) fsize) +isa-arg-frame-size+))))
               nil)))

       (defun rec-isa-step-continues ()
         "branch past early exit if C bool return in +isa-ret0+ (low byte) is 0 -> patch pos"
         (rec-mov-imm +isa-ip0+ #xFF)
         (rec-isa-and +isa-ip0+ +isa-ret0+ +isa-ip0+)
         (rec-aot-emit-branch-z-skip +isa-ip0+ 0))

       (defun rec-isa-mask-clear (exit-off exit-mask)
         (declare (type u32 exit-off exit-mask))
         (rec-isa-ctx 4 1 +isa-ip1+ exit-off)
         (rec-mov-imm +isa-ip0+ exit-mask)
         (rec-isa-and +isa-ip1+ +isa-ip1+ +isa-ip0+)
         (rec-aot-emit-branch-z-skip +isa-ip1+ 0))

       (defun rec-isa-fallback-call (i insn step)
         "marshal (cpu, u64 insn) per DEFABI (:args :int, :u64-arg-align, endianness) and call STEP"
         (declare (type u32 i) (type u64 insn step) (ignore i))
         ,(cond
            ((= wb 8)
             `(progn
                (rec-mov +isa-a0+ (rec-reg :context))
                (rec-mov-imm +isa-a1+ insn)
                (rec-emit-entry-call step 0)))
            (reg-args
             (let* ((lo-idx (if u64-align 2 1))
                    (hi-idx (1+ lo-idx))
                    (first-reg (nth lo-idx arg-regs))
                    (second-reg (nth hi-idx arg-regs)))
               `(progn
                  (rec-mov +isa-a0+ (rec-reg :context))
                  (rec-mov-imm ,(if be second-reg first-reg) (ldb (byte 32 0) insn))
                  (rec-mov-imm ,(if be first-reg second-reg) (ldb (byte 32 32) insn))
                  (rec-emit-entry-call step 0))))
            (t
             `(progn
                (rec-isa-add-sp ,(- step-stack))
                (rec-isa-base-mem 4 0 (rec-reg :context) +isa-sp+ 0)
                (rec-mov-imm +isa-ip0+ (ldb (byte 32 ,(if be 32 0)) insn))
                (rec-isa-base-mem 4 0 +isa-ip0+ +isa-sp+ 4)
                (rec-mov-imm +isa-ip0+ (ldb (byte 32 ,(if be 0 32)) insn))
                (rec-isa-base-mem 4 0 +isa-ip0+ +isa-sp+ 8)
                (rec-emit-entry-call step 0)
                (rec-isa-add-sp ,step-stack))))
         nil)

       ,@(unless reg-args
           `((defun rec-isa-call-invoke (addr nargs)
               (declare (type u64 addr) (type u8 nargs))
               (let ((fsize (wrap 32 (* ,align (ceiling (* ,wb (+ nargs 1)) ,align)))))
                 (declare (type u32 fsize))
                 (rec-isa-add-sp (- (the (signed-byte 32) fsize)))
                 (rec-isa-base-mem ,wb 0 (rec-reg :context) +isa-sp+ 0)
                 (dotimes (k nargs)
                   (rec-isa-base-mem ,wb 1 +isa-ip0+ +isa-sp+ (+ fsize +isa-arg-save-base+ (* ,wb k)))
                   (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ (* ,wb (+ k 1))))
                 (rec-emit-entry-call addr 1)
                 (rec-isa-add-sp (+ (the (signed-byte 32) fsize) +isa-arg-frame-size+)))
               nil)

             (defun rec-aot-stack-arg-pad (count)
               "align stack before pushing COUNT word-sized stack arguments"
               (declare (type u32 count))
               (when (> count 0)
                 (let* ((bytes (* ,wb count))
                        (aligned (wrap 32 (* ,align (ceiling bytes ,align))))
                        (pad (- aligned bytes)))
                   (declare (type u32 bytes aligned pad))
                   (when (> pad 0)
                     (rec-isa-add-sp (- (the (signed-byte 32) pad))))))
               nil)

             (defun rec-aot-stack-arg-push (g indirect deref-bytes wide)
               "push guest arg G onto the stack (WIDE=1 pushes both 32-bit halves in host endian order)"
               (declare (type u16 g deref-bytes) (type u8 indirect wide) (ignore indirect deref-bytes))
               ,(if (and (= wb 4) be)
                    ;; 32-bit big-endian: high word sits at [sp + 0], low word at [sp + 4];
                    ;; push low first then high so decrementing SP places high at lower address
                    `(progn
                       (rec-load-gpr +isa-ip0+ g)
                       (rec-isa-add-sp ,(- wb))
                       (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ 0)
                       (when (= wide 1)
                         (rec-load-gpr +isa-ip0+ (+ g *rec-gpr-count*))
                         (rec-isa-add-sp ,(- wb))
                         (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ 0)))
                    `(progn
                       (when (= wide 1)
                         (rec-load-gpr +isa-ip0+ (+ g *rec-gpr-count*))
                         (rec-isa-add-sp ,(- wb))
                         (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ 0))
                       (rec-load-gpr +isa-ip0+ g)
                       (rec-isa-add-sp ,(- wb))
                       (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ 0)))
               nil)

             (defun rec-aot-drop-args (count)
               (declare (type u32 count))
               (when (> count 0)
                 (rec-isa-add-sp (the (signed-byte 32) (* ,align (ceiling (* ,wb count) ,align)))))
               nil)))

       (define-rec-scalar-calls +isa-a0+ +isa-a1+ +isa-a2+ +isa-ret0+
         rec-isa-save-args rec-isa-restore-args rec-isa-step-continues rec-isa-mask-clear
         :fallback-call rec-isa-fallback-call
         ,@(when (or (not reg-args) need-reg-spill) '(:call-invoke rec-isa-call-invoke))))))
(define-isa-calls)

;;; ---- ahead-of-time host hooks (aot.lisp) ------------------------------------------------------------

(defun rec-aot-or-reg (dst src)
  (declare (type u8 dst src))
  (rec-isa-or dst dst src))

(defmacro isa-patch-bytes-rt () (isa-patch-bytes))

(defun rec-aot-store-ret-hi (mode)
  "on 32-bit hosts, store the upper 32 bits of guest r0 after an hcall return:
   MODE 0=zero-extend, 1=sign-extend +isa-ret0+, 2=64-bit integer return (+isa-ret0+/+isa-ret1+, endian-aware)"
  (declare (type u8 mode))
  (when (= (rec-word-bytes) 4)
    (let ((hi-off (rec-gpr-off *rec-gpr-count*)))
      (declare (type u32 hi-off))
      (cond
        ((= mode 2)
         (if (rec-host-be-p)
             ;; 32-bit BE 64-bit return: ret0 holds high 32 bits, ret1 holds low 32 bits
             (progn
               (rec-isa-base-mem 4 0 +isa-ret0+ (rec-reg :context) hi-off)
               (rec-isa-base-mem 4 0 +isa-ret1+ (rec-reg :context) (rec-gpr-off 0)))
             ;; 32-bit LE 64-bit return: ret0 holds low 32 bits (already stored), ret1 holds high 32 bits
             (rec-isa-base-mem 4 0 +isa-ret1+ (rec-reg :context) hi-off)))
        ((= mode 1)
         (rec-isa-srai +isa-ip0+ +isa-ret0+ 31)
         (rec-isa-base-mem 4 0 +isa-ip0+ (rec-reg :context) hi-off))
        (t
         (rec-mov-imm +isa-ip0+ 0)
         (rec-isa-base-mem 4 0 +isa-ip0+ (rec-reg :context) hi-off)))))
  nil)

(defmacro define-isa-aot-jump ()
  (if (isa-emit-fact :jump-aot)
      `(defun rec-aot-emit-jump (pc kind)
         "emit a full-range inter-block jump to PC noted as KIND"
         (declare (type u64 pc) (type u8 kind))
         ,(isa-emit-template :jump-aot)
         nil)
      `(defun rec-aot-emit-jump (pc kind)
         "emit an unconditional PC-relative jump to PC noted as KIND"
         (declare (type u64 pc) (type u8 kind))
         (let ((mark (rec-isa-emit-jump-raw 0)))
           (declare (type u32 mark))
           (rec-aot-note-at (- mark (isa-patch-bytes-rt)) pc kind))
         nil)))
(define-isa-aot-jump)

(defun rec-aot-cmp-npc-jne (pc)
  "compare stored next pc (+isa-ip1+) with PC; branch if not equal -> patch pos"
  (declare (type u64 pc))
  (rec-mov-imm +isa-ip0+ pc)
  (rec-isa-branch-ne +isa-ip1+ +isa-ip0+))

(defun rec-aot-emit-branch-z (reg nz target kind)
  "branch directly to TARGET (noted as KIND) when REG /= 0 (NZ 1) or REG = 0 (NZ 0)"
  (declare (type u8 reg nz kind) (type u64 target))
  (let ((over (rec-aot-emit-branch-z-skip reg (- 1 nz))))
    (declare (type u32 over))
    (rec-aot-emit-jump target kind)
    (rec-patch-rel32 over))
  nil)

(defun rec-aot-emit-indirect-link (base ncode table-sym text-sym ctx-arg mem-arg)
  "emit inline dense-table tail-jump on the stored next pc (+isa-ip1+)"
  (declare (type u64 base ncode) (type u32 table-sym text-sym) (type u8 ctx-arg mem-arg))
  (emit-rec-aot-indirect-link ctx-arg mem-arg
    :range-check (progn
                   (rec-mov-imm +isa-ip2+ base)
                   (rec-isa-sub +isa-ip0+ +isa-ip1+ +isa-ip2+)
                   (rec-mov-imm +isa-ip2+ (* 8 ncode))
                   (rec-isa-branch-geu +isa-ip0+ +isa-ip2+))
    :align-check (progn
                   (rec-mov-imm +isa-ip2+ 7)
                   (rec-isa-and +isa-ip2+ +isa-ip0+ +isa-ip2+)
                   (rec-aot-emit-branch-z-skip +isa-ip2+ 1))
    :load-entry-zero (progn
                       (rec-isa-shri +isa-ip0+ +isa-ip0+ 3)
                       (rec-isa-shli +isa-ip0+ +isa-ip0+ 2)
                       (rec-isa-aot-addr +isa-ip2+ table-sym)
                       (rec-isa-add +isa-ip2+ +isa-ip2+ +isa-ip0+)
                       (rec-isa-base-mem 4 1 +isa-ip2+ +isa-ip2+ 0)
                       (rec-aot-emit-branch-z-skip +isa-ip2+ 0))
    :compute-target (progn
                      (rec-isa-aot-addr +isa-ip0+ text-sym)
                      (rec-isa-add +isa-ip0+ +isa-ip0+ +isa-ip2+)
                      (rec-mov-imm +isa-ip2+ 1)
                      (rec-isa-sub +isa-ip0+ +isa-ip0+ +isa-ip2+))
    :jump-target (rec-isa-jump-reg +isa-ip0+))
  nil)

(defmacro define-isa-jump-len ()
  `(defun rec-aot-jump-len () ,(or (isa-emit-fact :jump-len) 4)))
(define-isa-jump-len)

(defmacro define-isa-fixed-frame ()
  `(define-rec-fixed-frame-aot +isa-ip1+ :custom-stack-args ,(not (isa-reg-args-p))))
(define-isa-fixed-frame)

(defun rec-aot-emit-indirect-stubs (base ncode table-sym text-sym save-k)
  "emit the shared cold AOT stubs (ind_jump, indmiss, epilogue) into *rec-code*"
  (declare (type u64 base ncode) (type u32 table-sym text-sym save-k))
  (rec-prologue-begin)
  (setq *rec-aot-stub-slowret* *rec-pos* *rec-aot-stub-indjump* *rec-pos*)
  (rec-mov-imm +isa-ip2+ base)
  (rec-isa-sub +isa-ip0+ +isa-ip1+ +isa-ip2+)
  (rec-mov-imm +isa-ip2+ (* 8 ncode))
  (let ((past (rec-isa-branch-geu +isa-ip0+ +isa-ip2+)) (odd 0) (none 0))
    (declare (type u32 past odd none))
    (rec-mov-imm +isa-ip2+ 7)
    (rec-isa-and +isa-ip2+ +isa-ip0+ +isa-ip2+)
    (setq odd (rec-aot-emit-branch-z-skip +isa-ip2+ 1))
    (rec-isa-shri +isa-ip0+ +isa-ip0+ 3)
    (rec-isa-shli +isa-ip0+ +isa-ip0+ 2)
    (rec-isa-aot-addr +isa-ip2+ table-sym)
    (rec-isa-add +isa-ip2+ +isa-ip2+ +isa-ip0+)
    (rec-isa-base-mem 4 1 +isa-ip2+ +isa-ip2+ 0)
    (setq none (rec-aot-emit-branch-z-skip +isa-ip2+ 0))
    (rec-isa-aot-addr +isa-ip0+ text-sym)
    (rec-isa-add +isa-ip0+ +isa-ip0+ +isa-ip2+)
    (rec-mov-imm +isa-ip2+
                 (if (= (rec-word-bytes) 8)
                     (wrap 64 (- (the (signed-byte 64) save-k) 1))
                     (wrap 32 (- (the (signed-byte 32) save-k) 1))))
    (rec-isa-add +isa-ip0+ +isa-ip0+ +isa-ip2+)
    (rec-isa-jump-reg +isa-ip0+)
    (rec-patch-rel32 past)
    (rec-patch-rel32 odd)
    (rec-patch-rel32 none))
  (setq *rec-aot-stub-indmiss* *rec-pos*)
  (rec-isa-ctx 8 0 +isa-ip1+ (rec-pc-off))
  (rec-isa-ctx 8 0 +isa-ip1+ (rec-npc-off))
  (rec-mov-imm +isa-ret0+ 1)
  (setq *rec-aot-stub-epilogue* *rec-pos*)
  (rec-emit-epilogue)
  nil)

(define-rec-order :keeps (:ll :ls :ss :sl))

(defun rec-aot-atomic-p (op wc)
  "fences (#x2A) handled inline; CAS/AMO refused by name until derived natively on generic hosts"
  (declare (type u8 op wc) (ignore wc))
  (= op #x2A))

(defun rec-aot-emit-atomic (op wc rd ra rb)
  (declare (type u8 op wc rd ra rb) (ignore op wc rd ra rb))
  nil)

(defun rec-aot-hcall-fp-arg (double v g)
  (declare (type u8 double v) (type u16 g) (ignore double v g))
  nil)

(defun rec-aot-hcall-ret-fp (double g)
  (declare (type u8 double) (type u16 g) (ignore double g))
  nil)

(defun rec-aot-extend-ret (kind)
  "extend narrow integer return in +isa-ret0+: KIND 0=s8 1=u8 2=s16 3=u16 4=s32 5=u32"
  (declare (type u8 kind))
  (let ((wb (* 8 (rec-word-bytes))))
    (declare (type u8 wb))
    (case kind
      (0 (rec-isa-shli +isa-ret0+ +isa-ret0+ (- wb 8))
         (rec-isa-srai +isa-ret0+ +isa-ret0+ (- wb 8)))
      (1 (rec-isa-shli +isa-ret0+ +isa-ret0+ (- wb 8))
         (rec-isa-shri +isa-ret0+ +isa-ret0+ (- wb 8)))
      (2 (rec-isa-shli +isa-ret0+ +isa-ret0+ (- wb 16))
         (rec-isa-srai +isa-ret0+ +isa-ret0+ (- wb 16)))
      (3 (rec-isa-shli +isa-ret0+ +isa-ret0+ (- wb 16))
         (rec-isa-shri +isa-ret0+ +isa-ret0+ (- wb 16)))
      (4 (when (= wb 64)
           (rec-isa-shli +isa-ret0+ +isa-ret0+ 32)
           (rec-isa-srai +isa-ret0+ +isa-ret0+ 32)))
      (5 (when (= wb 64)
           (rec-isa-shli +isa-ret0+ +isa-ret0+ 32)
           (rec-isa-shri +isa-ret0+ +isa-ret0+ 32)))))
  nil)

(defmacro define-isa-aot-thunk ()
  "derive REC-AOT-EMIT-THUNK from DEFABI for C-to-CBC thunks (calls cbc_aot_call(desc, u64_args[]))"
  (let* ((a (host-abi))
         (wb (isa-abi-word-bytes))
         (be (isa-be-p))
         (align (or (abi a :align) wb))
         (call-area (+ (or (abi-frame a :linkage) 0) (or (abi-frame a :param-save) 0)))
         (lr-caller (abi-frame a :lr-caller-off))
         (link (abi a :link))
         (has-link (and link (not (eq link :stack))))
         (reg-args (isa-reg-args-p))
         (arg-regs (abi-arg-numbers a :int))
         (n-int (min 6 (if reg-args (length arg-regs) 6)))
         (lr-slot (and has-link (not lr-caller) call-area))
         (save-base (core::abi-align-up (+ call-area (if lr-slot wb 0)) 8))
         (frame-bytes (core::abi-align-up (+ save-base (* 8 6)) align))
         (lr-restore (if lr-caller (+ frame-bytes lr-caller) lr-slot))
         (save-link (isa-emit-fact :save-link))
         (restore-link (isa-emit-fact :restore-link))
         (back-chain (and lr-caller (= wb 4) (>= (or (abi-frame a :linkage) 0) 8)))
         (lo-delta (if (and (= wb 4) be) 4 0))
         (hi-delta (if (and (= wb 4) be) 0 4)))
    `(defun rec-aot-emit-thunk ()
       "emit the C-to-CBC thunk into *rec-code* derived from DEFABI"
       (setq *rec-pos* 0 *rec-aot-nrel* 0)
       ,@(when (and lr-caller save-link)
           `((let ((off ,lr-caller)) (declare (type u32 off) (ignorable off))
               ,(isa-emit-template :save-link))))
       ,@(if back-chain
             `((rec-mov +isa-ip0+ +isa-sp+)
               (rec-isa-add-sp ,(- frame-bytes))
               (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ 0))
             `((rec-isa-add-sp ,(- frame-bytes))))
       ,@(when lr-slot
           (if save-link
               `((let ((off ,lr-slot)) (declare (type u32 off) (ignorable off))
                   ,(isa-emit-template :save-link)))
               (when (stringp link)
                 `((rec-isa-base-mem ,wb 0 +isa-lr+ +isa-sp+ ,lr-slot)))))
       ,@(if (= wb 8)
             (loop for i below n-int
                   collect `(rec-isa-base-mem 8 0 ,(nth i arg-regs) +isa-sp+ ,(+ save-base (* 8 i))))
             `((rec-mov-imm +isa-ip0+ 0)
               ,@(if reg-args
                     (loop for i below n-int
                           append `((rec-isa-base-mem 4 0 ,(nth i arg-regs) +isa-sp+ ,(+ save-base (* 8 i) lo-delta))
                                    (rec-isa-base-mem 4 0 +isa-ip0+ +isa-sp+ ,(+ save-base (* 8 i) hi-delta))))
                     (loop for i below n-int
                           append `((rec-isa-base-mem 4 1 +isa-ip1+ +isa-sp+ ,(+ frame-bytes wb (* 4 i)))
                                    (rec-isa-base-mem 4 0 +isa-ip1+ +isa-sp+ ,(+ save-base (* 8 i) lo-delta))
                                    (rec-isa-base-mem 4 0 +isa-ip0+ +isa-sp+ ,(+ save-base (* 8 i) hi-delta)))))))
       ,@(if reg-args
             `((rec-isa-aot-addr ,(first arg-regs) 0)
               (rec-mov-imm +isa-ip0+ ,save-base)
               (rec-isa-add ,(second arg-regs) +isa-sp+ +isa-ip0+)
               (rec-emit-entry-call 0 0))
             (let ((push-bytes (core::abi-align-up (* 2 wb) align)))
               `((rec-mov-imm +isa-ip0+ ,save-base)
                 (rec-isa-add +isa-ip1+ +isa-sp+ +isa-ip0+)
                 (rec-isa-aot-addr +isa-ip0+ 0)
                 (rec-isa-add-sp ,(- push-bytes))
                 (rec-isa-base-mem ,wb 0 +isa-ip0+ +isa-sp+ 0)
                 (rec-isa-base-mem ,wb 0 +isa-ip1+ +isa-sp+ ,wb)
                 (rec-emit-entry-call 0 0)
                 (rec-isa-add-sp ,push-bytes))))
       ,@(when has-link
           (if restore-link
               `((let ((off ,lr-restore)) (declare (type u32 off) (ignorable off))
                   ,(isa-emit-template :restore-link)))
               (when (stringp link)
                 `((rec-isa-base-mem ,wb 1 +isa-lr+ +isa-sp+ ,lr-restore)))))
       (rec-isa-add-sp ,frame-bytes)
       ,(isa-emit-template :ret)
       nil)))
(define-isa-aot-thunk)
