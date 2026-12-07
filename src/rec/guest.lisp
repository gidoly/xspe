;;;; guest.lisp - a guest of the recompiler: its interface made from its declarations, one form a guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Several guests share a build (the PS3's PPU and SPU). Each declares its
;;;; register map (define-regmap, before emit.lisp) and then, in its pair
;;;; glue, itself:
;;;;
;;;;   (define-rec-guest :ppu :isa ppu :prefix rec :decode ppu-decode
;;;;     :fetch rec-fetch :plans (ppu-x86-tilings) :ends-block-p ppu-ends-block-p
;;;;     :hook-p ppu-hook-p :step ppu-step-body :step-default rec-step)
;;;;
;;;; which makes, named from PREFIX (rec-native for the prefix rec):
;;;;
;;;;   (P-begin)              the emitter's guest context (emit.lisp): its
;;;;                          GPR file, FPR file, pc and npc where its state
;;;;                          has them (DEFREGS, DEFCONTROL), its aliases
;;;;   (P-native insn emit)   its emitters, from PLANS (gen.lisp), their
;;;;                          state slots its own (rec-state-off and
;;;;                          rec-state-width resolved against its state)
;;;;   (P-ends-block-p insn) (P-hook-p insn)
;;;;                          from the compile-time predicates ENDS-BLOCK-P
;;;;                          and HOOK-P on its instructions
;;;;   P-step/NAME            an interpreter entry per instruction (C name
;;;;                          P_step_<index>): STEP, a macro of the
;;;;                          instruction's function, is its body
;;;;   (P-step-address insn)  that entry's address for a word; STEP-DEFAULT's
;;;;                          for a word with no instruction
;;;;   (P-translate pc) (P-lookup pc)
;;;;                          its blocks in block.lisp's table (keyed by
;;;;                          address: code that does not change once run),
;;;;                          FETCH reading its words
;;;;
;;;; With :chain t its blocks' normal exits link (hosts.lisp): each block
;;;; gets a cell, and its run loop runs them with host-code-run-chain and
;;;; fills the cells. A local table's block gets a cell per instance, each
;;;; with the epoch it was filled in, which its exit compares with the
;;;; instance's (hosts.lisp, emit.lisp's rec-emit-link): a link made before a
;;;; write to the instance's code is not followed after it.
;;;;
;;;; Its run loops and its HOST-CODE-RUN (whose state type is its own) stay
;;;; in its glue: what "run until" means is the guest's (docs/rec.md).
;;;; (define-rec-emitters guest :isa :prefix :decode :plans) makes P-begin,
;;;; P-native and the emitters alone, for a test that writes its blocks.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-address-guest* nil "the guest whose blocks block.lisp's table keeps")

  (defun rec-guest-name (prefix suffix)
    (intern (concatenate 'string (symbol-name prefix) "-" suffix) :rec))

  (defun rec-guest-slots (form state)
    "FORM, an emitter gen.lisp made, with its state slots STATE's: each
     (rec-state-off SLOT) the slot's offset, each (rec-state-width SLOT) its
     bits (isel's GUEST-SLOTS, from DEFREGS and DEFCONTROL)"
    (cond ((atom form) form)
          ((and (eq (car form) 'rec-state-off) (symbolp (second form)))
           `(slot-offset ,state ,(intern (symbol-name (second form)) (symbol-package state))))
          ((and (eq (car form) 'rec-state-width) (symbolp (second form)))
           (or (cdr (assoc (symbol-name (second form)) (isel::guest-slots state)
                           :key #'symbol-name :test #'string=))
               (error "~S has no state slot ~S (DEFREGS, DEFCONTROL)" state (second form))))
          ;; a register of a file (isel's (:rf FILE n)): its offset, the file's start and N elements in, and bits
          ((and (member (car form) '(rec-file-off rec-file-width)) (symbolp (second form)))
           (let ((f (or (find (symbol-name (second form)) (find-regs state)
                              :key (lambda (r) (symbol-name (rf-name r))) :test #'string=)
                        (error "~S has no register file ~S (DEFREGS)" state (second form)))))
             (unless (and (integerp (rf-width f)) (member (rf-width f) '(32 64 128)))
               (error "the file ~S of ~S is ~S bits wide: the emitter moves 32, 64 or 128" (second form) state
                      (rf-width f)))
             (if (eq (car form) 'rec-file-width)
                 (rf-width f)
                 `(+ (slot-offset ,state ,(state-slot state (rf-slot f)))
                     (* ,(floor (rf-width f) 8) ,(rec-guest-slots (third form) state))))))
          (t (let ((head nil) (tail nil) (cur form))
               (loop while (and (consp cur)
                                (not (and (member (car cur) '(rec-state-off rec-state-width rec-file-off rec-file-width))
                                          (symbolp (second cur)))))
                     do (let ((cell (list (rec-guest-slots (car cur) state))))
                          (if tail (rplacd tail cell) (setq head cell))
                          (setq tail cell))
                        (setq cur (cdr cur)))
               (when cur
                 ;; a tail that is itself a state reference is translated as one form; any other atom tail is kept
                  (let ((rest (if (consp cur) (rec-guest-slots cur state) cur)))
                   (if tail (rplacd tail rest) (setq head rest))))
               head))))

  (defun rec-guest-emitters (guest isa prefix plans)
    "GUEST's emitters from PLANS ((name variant...) ...): (values the
     definitions, the native dispatch's cases, the names covered)"
    (let ((state (getf (guest-context guest) :state)) (defs nil) (cases nil) (names nil))
      (dolist (x plans)
        (destructuring-bind (name &rest variants) x
          ;; one that isel covers and the map cannot hold says so, with the numbers
          (when (rec-say-unfit (find-insn isa name) variants)
            (let ((insn (find-insn isa name))
                  (fn (rec-guest-name prefix (format nil "NATIVE/~A" (symbol-name name)))))
              (push (rec-guest-slots (gen-emitter fn insn variants) state) defs)
              (push `(,(insn-index insn) (,fn insn emit)) cases)
              (push name names)))))
      (values (nreverse defs) (sort cases #'< :key #'car) (reverse names)))))

(defun rec-room-p ()
  "is there room in *rec-code* (up to *rec-code-limit*) and in the block's
   pool for one more instruction and then the block's end? The end: the
   dirty aliases stored, pc and npc, the count, the exit sequence (at most
   *rec-nalias* + 16 forms of 15 bytes) and the pool, 16-aligned, with the
   values the next instruction may add"
  (and (<= (+ *rec-pos* +rec-insn-max-bytes+ (* 15 (+ *rec-nalias* 32)) 15 (* 16 (+ *rec-npool* +rec-pool-insn+)))
           *rec-code-limit*)
       (<= (+ *rec-npool* +rec-pool-insn+) +rec-pool-max+)
       (<= (+ *rec-nfix* +rec-pool-insn+) +rec-pool-max+)))

(defmacro define-rec-emitters (guest &key isa prefix decode plans)
  "GUEST's emitter context and emitters alone (P-begin, P-native,
   P-native/NAME, P-covered-names; the file's header): what a test that
   writes its blocks itself needs"
  (let* ((c (guest-context guest))
         (state (getf c :state))
         (aliases (getf c :aliases)))
    (when (> (length aliases) (length (remove-duplicates aliases)))
      (error "define-rec-guest: ~S names an alias register twice" guest))
    (multiple-value-bind (defs cases names) (rec-guest-emitters guest isa prefix (eval plans))
      `(progn
         (defun ,(rec-guest-name prefix "BEGIN") ()
           "the emitter's guest context: this guest's"
           (setq *rec-gprs* ,(getf c :gprs)
                 *rec-vgprs* ,(getf c :vgprs)
                 *rec-gpr-bytes* ,(getf c :gpr-bytes)
                 *rec-gpr-base* (slot-offset ,state ,(getf c :gpr-slot))
                 *rec-fpr-base* ,(if (getf c :fpr-slot) `(slot-offset ,state ,(getf c :fpr-slot)) 0)
                 *rec-pc-at* (slot-offset ,state ,(getf c :pc-slot))
                 *rec-npc-at* (slot-offset ,state ,(getf c :npc-slot))
                 *rec-pc-bytes* ,(getf c :pc-bytes)
                 *rec-insn-bytes* ,(getf c :insn-bytes)
                 *rec-nalias* ,(length aliases)
                 *rec-call-hook* 0
                 *rec-call-hook-on* 0
                 *rec-chain* 0)                 ; a linking guest's translator sets it after
           ,@(loop for r in aliases for k from 0 collect `(setf (aref *rec-alias-regs* ,k) ,r))
           nil)
         ,@defs
         (defun ,(rec-guest-name prefix "NATIVE") (insn emit)
           "INSN's native emitter (EMIT: write its code, else count its
            registers) -> t, or nil: no plan or a guard fails"
           (declare (type u32 insn))
           (case (,decode insn)
             ,@cases
             (t nil)))
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (defun ,(rec-guest-name prefix "COVERED-NAMES") () ',names))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-guest-translator (table chain begin translate lookup fetch hook native ends step-address ib
                               &optional (guard -1) call-hook call-hook-if)
    "a guest's translator and lookup: in block.lisp's table (TABLE :address,
     PC a guest address), or in its local code table (:local, lcode.lisp:
     INST its instance, MEM its memory, PC an address in it, wrapping); with
     CHAIN, each block of the address table gets a link cell (hosts.lisp)"
    (let* ((local (eq table :local))
           (args (if local '(inst mem pc) '(pc)))
           (decl (if local `(declare (type u32 inst pc) (type ,*lcode-mem-type* mem)) '(declare (type u64 pc))))
           (at (lambda (k) (if local `(logand (+ pc (* ,ib ,k)) +lcode-addr-mask+) `(wrap 64 (+ pc (* ,ib ,k))))))
           (word (lambda (a) (if local `(,fetch mem ,a) `(,fetch ,a)))))
      `((defun ,translate ,args
          "translate the block at PC -> its slot"
          ,decl
          (,begin)
          (setq *rec-chain* ,(if chain 1 0) *rec-cell-per-inst* ,(if (and chain local) 1 0)
                *rec-chain-guard* ,guard
                *rec-call-hook-on* ,(if call-hook
                                        (if call-hook-if `(if ,call-hook-if 1 0) 1)
                                        0)
                *rec-call-hook* ,(if call-hook
                                     (if call-hook-if
                                         `(if ,call-hook-if (entry-address ,call-hook) 0)
                                         `(entry-address ,call-hook))
                                     0))
          (let ((n 0) (end nil))
            (declare (type u32 n))
            ;; pass 1: the block's extent and its register uses
            (dotimes (g *rec-gprs*) (setf (aref *rec-uses* g) 0))
            (setq *rec-temps-max* 0)
            (rec-vbegin-block)
            (loop
              (when (or end (>= n +rec-max-insns+)) (return))
              (let ((insn ,(funcall word (funcall at 'n))))
                (if (and (> n 0) (,hook insn))
                    (setq end t)                ; a hook starts its own block
                    (progn
                      (setq *rec-insn-pc* ,(funcall at 'n))
                      (,native insn nil)
                      (setq end (,ends insn))
                      (setq n (+ n 1))))))
            (rec-choose-hot)
            ;; pass 2: the code, ending the block before an instruction
            ;; that might not fit (rec-room-p)
            (let ((entry (rec-emit-prologue)) (mask 0) (i 0))
              (declare (type u64 mask) (type u32 i))
              (loop
                (when (or (>= i n) (and (> i 0) (not (rec-room-p)))) (return))
                (let* ((at ,(funcall at 'i)) (insn ,(funcall word 'at)))
                  (rec-begin-insn)
                  (setq *rec-insn-pc* at *rec-insn-index* i *rec-insn-word* insn)
                  (setq *rec-native-before* (logcount mask))
                  ;; block.lisp's counts are the address guest's (the PPU's
                  ;; summary line); a local table counts its runs (lcode-count-run)
                  (if (,native insn t)
                      ,(if local
                           '(setq mask (logior mask (ash 1 i)))
                           '(setq *rec-native* (+ *rec-native* 1) mask (logior mask (ash 1 i))))
                      (progn (rec-emit-fallback at i insn (,step-address insn))
                             ,@(unless local '((setq *rec-fallback* (+ *rec-fallback* 1)))))))
                (setq i (+ i 1)))
              (setq n i)
              ,@(if local
                    `((let ((cell ,(if chain '(rec-new-cells +lcode-instances+) 0)))
                        (setq *rec-cell-now* cell *rec-native-before* (logcount mask))
                        (rec-emit-end ,(funcall at 'n) n nil)
                        (lcode-commit inst mem pc n entry mask cell)))
                    `((let ((cell ,(if chain '(rec-new-cell) 0)))
                        (setq *rec-cell-now* cell *rec-native-before* (logcount mask))
                        (rec-emit-end ,(funcall at 'n) n nil)
                        (rec-commit-block pc n entry mask cell)))))))
        ,(if local
             `(defun ,lookup (inst mem pc)
                "the slot of INST's block at PC of its memory MEM, translated if
                 need be: by one thread at a time, which looks again first"
                (declare (type u32 inst pc) (type ,*lcode-mem-type* mem))
                (let ((slot (lcode-find inst mem pc)))
                  (if (= slot +lcode-none+)
                      (loop
                        (rec-lock)
                        (let* ((s (lcode-find inst mem pc))
                               (r (if (= s +lcode-none+) (,translate inst mem pc) s))
                               (gen *rec-gen*) (cause *rec-room-cause*))
                          (declare (type u32 s r gen) (type u8 cause))
                          (host-rec-unlock)
                          (if (= r +rec-no-room+) (rec-room gen cause) (return r))))
                      slot)))
             `(defun ,lookup (pc)
                "the slot of the block at PC, translated if need be: by one thread
                 at a time, which looks again first (block.lisp)"
                (declare (type u64 pc))
                (let ((slot (rec-slot pc)) (key (wrap 64 (+ pc 1))))
                  (if (= (host-rec-tag *rec-tag* slot) key)
                      slot
                      (loop
                        (rec-lock)
                        (let* ((s (rec-slot pc))
                               (r (if (= (host-rec-tag *rec-tag* s) key) s (,translate pc)))
                               (gen *rec-gen*) (cause *rec-room-cause*))
                          (declare (type u32 s r gen) (type u8 cause))
                          (host-rec-unlock)
                          (if (= r +rec-no-room+) (rec-room gen cause) (return r))))))))))))

(defmacro define-rec-guest (guest &key isa prefix decode fetch plans ends-block-p hook-p step step-default
                                       (table :address) chain chain-guard call-hook call-hook-if)
  "GUEST's interface for the recompiler (the file's header)"
  (unless (member table '(:address :local))
    (error "define-rec-guest: ~S's :table is ~S, not :address or :local" guest table))
  (when (eq table :address)
    (when (and *rec-address-guest* (not (eq *rec-address-guest* guest)))
      (error "define-rec-guest: ~S and ~S would share block.lisp's table, which keys blocks by address only"
             *rec-address-guest* guest))
    (setq *rec-address-guest* guest))
  (let* ((c (guest-context guest))
         (state (getf c :state))
         (n (lambda (s) (rec-guest-name prefix s)))
         (begin (funcall n "BEGIN"))
         (native (funcall n "NATIVE"))
         (ends (funcall n "ENDS-BLOCK-P"))
         (hook (funcall n "HOOK-P"))
         (step-address (funcall n "STEP-ADDRESS"))
         (translate (funcall n "TRANSLATE"))
         (lookup (funcall n "LOOKUP"))
         (cprefix (string-downcase (substitute #\_ #\- (symbol-name prefix))))
         (insns (isa-insn-list isa))
         (ib (getf c :insn-bytes)))
    (unless (integerp ib)
      (error "define-rec-guest: ~S's instructions have no fixed size (DEFCONTROL :insn-bytes ~S)" guest ib))
    (flet ((step-name (i) (rec-guest-name prefix (format nil "STEP/~A" (symbol-name (insn-name i))))))
      `(progn
         (define-rec-emitters ,guest :isa ,isa :prefix ,prefix :decode ,decode :plans ,plans)
         (defun ,ends (insn)
           (declare (type u32 insn))
           (case (,decode insn)
             (,(loop for i in insns when (funcall ends-block-p i) collect (insn-index i)) t)
             (t nil)))
         (defun ,hook (insn)
           (declare (type u32 insn))
           (case (,decode insn)
             (,(loop for i in insns when (funcall hook-p i) collect (insn-index i)) t)
             (t nil)))
         ,@(loop for i in insns
                 collect `(define-entry ,(step-name i) ,(format nil "~A_step_~D" cprefix (insn-index i)) (cpu insn)
                            (declare (type ,state cpu) (type u32 insn))
                            (,step ,(insn-fn i))))
         (defun ,step-address (insn)
           "the interpreter entry for INSN: (cpu insn) -> true to leave the block"
           (declare (type u32 insn))
           (case (,decode insn)
             ,@(loop for i in insns collect `(,(insn-index i) (entry-address ,(step-name i))))
             (t (entry-address ,step-default))))
         ,@(rec-guest-translator table chain begin translate lookup fetch hook native ends step-address ib
                                 ;; a byte of the state that must be 0 for an exit to follow its link
                                 (if chain-guard `(slot-offset ,state ,chain-guard) -1)
                                 call-hook call-hook-if)))))
