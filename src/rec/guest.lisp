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
;;;; With :stop-p F (a function of a guest address), a block ends before
;;;; an address where F is true (the GameCube's: code no block may hold).
;;;; With a devirtualisation fold for the guest (DEFINE-REC-GUEST-DEVIRT,
;;;; below), its translator's first pass runs the fold over the block, and a
;;;; block that ends in a call through a slot it decided (devirt.lisp) gets a
;;;; guarded call where the host's cost model prices it below the plain exit.
;;;; With :chain t its blocks' normal exits link (hosts.lisp): each block
;;;; gets a cell, and its run loop runs them with host-code-run-chain and
;;;; fills the cells. A local table's block gets a cell per instance, each
;;;; with the epoch it was filled in, which its exit compares with the
;;;; instance's (hosts.lisp, emit.lisp's rec-emit-link): a link made before a
;;;; write to the instance's code is not followed after it.
;;;;
;;;; Its run loops and its HOST-CODE-RUN (whose state type is its own) stay
;;;; in its glue: what "run until" means is the guest's (docs/rec.md). The
;;;; address-keyed run loops can come from DEFINE-REC-RUN-LOOPS (the end of
;;;; this file), from the guest's declared facts.
;;;; (define-rec-emitters guest :isa :prefix :decode :plans :step) makes P-begin,
;;;; P-native and the emitters alone, for a test that writes its blocks. :step is
;;;; a form on INSN, the entry of the guest's own interpreter for it.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-address-guest* nil "the guest whose blocks block.lisp's table keeps")
  (defvar *rec-guest-hooked* nil
    "((guest . t-or-nil) ...): does one of GUEST's instructions call the HLE's hooks (DEFINE-REC-GUEST's
     :hook-p)? A fact of its ISA, which DEFINE-REC-RUN-LOOPS reads")
  (defvar *rec-guest-weak-call* nil
    "((guest . fn-or-nil) ...): optional host-neutral :syscall weak-call callback (DEFINE-REC-GUEST's
     :weak-call), which DEFINE-REC-RUN-LOOPS invokes from REC-RUN on :syscall without exiting to OS-STEP")

  (defun rec-guest-name (prefix suffix)
    (intern (concatenate 'string (symbol-name prefix) "-" suffix) :rec))

  (defun rec-guest-slot-limb (slot state &optional (limb-bits (rec-limb-bits (rec-host-key))))
    "when SLOT names an upper limb (-HI or -L<k>, WIDE-HI-NAME) of a wider slot in STATE,
     return (values base-sym k limb-width)"
    (let* ((name (symbol-name slot))
           (n (length name))
           (slots (isel::guest-slots state))
           (hit-for (lambda (base k)
                      (let ((hit (assoc base slots :key #'symbol-name :test #'string=)))
                        (when (and hit (> (cdr hit) (* k limb-bits)))
                          (values (car hit) k (min limb-bits (- (cdr hit) (* k limb-bits)))))))))
      (cond ((and (> n 3) (string= "-HI" (subseq name (- n 3))))
             (funcall hit-for (subseq name 0 (- n 3)) 1))
            (t (let ((at (search "-L" name :from-end t)))
                 (when (and at (> (- n at) 2) (every #'digit-char-p (subseq name (+ at 2))))
                   (funcall hit-for (subseq name 0 at) (parse-integer name :start (+ at 2)))))))))

  (defun rec-guest-slots (form state)
    "FORM, an emitter gen.lisp made, with its state slots STATE's: each
     (rec-state-off SLOT) the slot's offset, each (rec-state-width SLOT) its
     bits (isel's GUEST-SLOTS, from DEFREGS and DEFCONTROL, or a wide slot's limb)"
    (cond ((atom form) form)
          ;; the recompiler's scratch word: the spill area's last slot (REC-SCRATCH-OFF-FORM)
          ((and (eq (car form) 'rec-state-off) (symbolp (second form))
                (string= (symbol-name (second form)) "REC-SCRATCH"))
           (rec-scratch-off-form state))
          ((and (eq (car form) 'rec-state-off) (symbolp (second form)))
           (let* ((slot (second form))
                  (direct (assoc (symbol-name slot) (isel::guest-slots state) :key #'symbol-name :test #'string=)))
             (if direct
                 ;; a register DEFREGS keeps in a struct slot of another name (the VU's P: :slot vu-preg),
                 ;; or DEFCONTROL's :npc under its own struct slot name (e.g. NEIP)
                 (let ((f (let ((r (regs-file state slot nil))) (and r (rf-slot r) r)))
                       (ctrl (and (string= (symbol-name slot) "NPC") (find-control state nil))))
                   `(slot-offset ,state ,(cond (f (state-slot state (rf-slot f)))
                                               ((and ctrl (getf ctrl :npc))
                                                (state-slot state (car (getf ctrl :npc))))
                                               (t (intern (symbol-name slot) (symbol-package state))))))
                 ;; a plain field of the state (a control place: REC-PLANS-CONTROL-IN-STATE's nnpc), else a
                 ;; wide slot's limb
                 (if (find (symbol-name slot) (core::struct-slot-specs state)
                           :key (lambda (s) (symbol-name (first s))) :test #'string=)
                     `(slot-offset ,state ,(intern (symbol-name slot) (symbol-package state)))
                 (let ((limb-bits (rec-limb-bits (rec-host-key))))
                   (multiple-value-bind (base k) (rec-guest-slot-limb slot state limb-bits)
                     (if base
                         `(+ (slot-offset ,state ,(intern (symbol-name base) (symbol-package state)))
                             ,(* k (floor limb-bits 8)))
                         `(slot-offset ,state ,(intern (symbol-name slot) (symbol-package state))))))))))
          ((and (eq (car form) 'rec-state-width) (symbolp (second form)))
           (let ((slot (second form)))
             (or (cdr (assoc (symbol-name slot) (isel::guest-slots state)
                             :key #'symbol-name :test #'string=))
                 (multiple-value-bind (base k lw) (rec-guest-slot-limb slot state)
                   (declare (ignore base k))
                   lw)
                 (error "~S has no state slot ~S (DEFREGS, DEFCONTROL)" state slot))))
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

  (defun rec-insn-order (insn)
    "when all INSN does is order its thread's accesses (core's ORDER-ACCESSES), under tests of its own word at most: its
     body, each of these the host layer's barriers for its pairs (REC-EMIT-ORDER), or nothing in a build whose guest
     threads never run at once, as ORDER-ACCESSES is there; else nil"
    (let ((found nil))
      (labels ((walk (x)
                 (cond ((null x) nil)
                       ((atom x) (return-from rec-insn-order nil))
                       ((eq (car x) 'order-accesses)
                        (setq found t)
                        (and (build-has :threads-host) (list 'rec-emit-order (order-mask (cdr x)))))
                       ((eq (car x) 'progn) (cons 'progn (mapcar #'walk (cdr x))))
                       ((eq (car x) 'case)
                        (list* 'case (second x) (mapcar (lambda (c) (cons (car c) (mapcar #'walk (cdr c)))) (cddr x))))
                       (t (return-from rec-insn-order nil)))))
        (let ((body (walk (cons 'progn (isel::insn-canon insn)))))
          (and found body)))))

  (defun rec-emitter-variants (isa name variants fits-p)
    "VARIANTS of ISA's instruction NAME as its emitter is written from them (FITS-P: FITS-ON's)"
    ;; the guards of a variant that has very many, as the few cases they leave out
    (let ((fields (insn-fields (find-insn isa name))))
      (setq variants (mapcar (lambda (v) (list* (first v) (guards-worked-out (second v) fields) (cddr v))) variants)))
    ;; one that does not fit in parts that may, and one that fits through the spill area alone where its parts need none
    (let ((isel::*prove-isa* isa)) (variants-split-spilled (variants-fitted variants fits-p))))

  (defun rec-post-baseline-names (guest isa plans)
    "the instructions of PLANS whose fitting variants all require post-baseline CPU features"
    (let* ((context (guest-context guest))
           (*rec-gen-spill-slots* (rec-spill-slots (getf context :state)))
           (*rec-gen-vec-files* (getf context :vec-files))
           (*writes-order-memo* (make-hash-table :test 'eq))
           (*writes-pool-memo* (make-hash-table :test 'eq))
           (*variant-share-base-memo* (make-hash-table :test 'eq))
           (fits-p (fits-on isa)))
      (loop for (name . variants) in plans
            for fit = (and variants (not (rec-insn-order (find-insn isa name)))
                           (remove-if-not fits-p (rec-emitter-variants isa name variants fits-p)))
            when (and fit (every (lambda (v) (/= (gen-variant-feature-mask v) 0)) fit))
              collect name)))

  (defun rec-emitters-inputs (guest isa plans)
    "what the expansion of DEFINE-REC-EMITTERS follows from beside its arguments and the files: (PLANS baseline
     variable...). The baseline: ((name variant...) ...), an AOT build's proved variants for a CPU without the features
     that PLANS need. Their search is not the cached body's (DEFMACRO-CACHED); which instructions need one is kept"
    (let ((inputs (list plans *rec-statics* *rec-note-slots* *rec-note-slot-masks* *rec-weakening-tests*
                        *rec-gen-store-watch* *rec-gen-held-temps* *rec-mode-p*)))
      (when (rec-heat-p) (setq inputs (append inputs '(:heat))))
      (list* plans
             (when (and (member :cbc-native (core::build-features))
                        (fboundp 'host-baseline-variants))
               (loop for name in (first (core:cached-input-eval
                                         (core::worker-print (list "rec-post-baseline:v1" guest isa inputs))
                                         (lambda () (list (rec-post-baseline-names guest isa plans)))))
                     collect (cons name (host-baseline-variants isa name))))
             (rest inputs))))

  (defun rec-guest-emitters (guest isa prefix plans &optional native-p step baseline)
    "GUEST's emitters from PLANS ((name variant...) ...), BASELINE's (REC-EMITTERS-INPUTS) after them: (values the
     definitions, the native dispatch's cases, the names covered, with
     NATIVE-P the cases of the guards' test, the cold-exact fallback cases,
     and the guest's chain FP mode word). STEP: *REC-GEN-STEP*. The definitions begin with what the build is told
     (an instruction no variant of which fits, the weakenings taken), so that a kept expansion tells it too"
    (let* ((state (getf (guest-context guest) :state)) (defs nil) (cases nil) (names nil) (tests nil)
           (told nil) (core::*weakenings-noted* nil) (cold-cases nil) (mode-counts nil)
           (*rec-fit-tally* (list 0 0 0))
           (*rec-gen-vknown* (some (lambda (x) (some (lambda (v) (and (consp v) (some #'register-test-p (third v)))) (rest x)))
                                   plans))
           (contract-slots
             (let ((out nil))
               (dolist (x plans out)
                 (dolist (v (cdr x))
                   (dolist (g (second v))
                     (when (and (isel::contract-guard-p g) (eq (car g) 'isel::dead-fields))
                       (pushnew (second g) out)))))))
           (*rec-note-slots* (union *rec-note-slots* contract-slots))
           (*rec-gen-word-type* (rec-word-type guest (getf (guest-context guest) :insn-bytes)))
           (*rec-gen-field-readers* (getf (getf (find-control state nil) :decoded) :fields))
           (*rec-gen-step* step)
           (*rec-gen-spill-slots* (rec-spill-slots (getf (guest-context guest) :state)))
           (*rec-gen-vec-files* (getf (guest-context guest) :vec-files))
           (*writes-order-memo* (make-hash-table :test 'eq))
           (*writes-pool-memo* (make-hash-table :test 'eq))
           (*variant-share-base-memo* (make-hash-table :test 'eq))
           ;; asked of the guest: the answer, the plan with its registers counted, is kept (*WRITES-ORDER-MEMO*)
           ;; and is what the emitter is written from
           (fits-p (fits-on isa)))
      (dolist (x (remove-if (lambda (x) (rec-insn-order (find-insn isa (first x)))) plans))
        (destructuring-bind (name &rest variants) x
          (setq variants (rec-emitter-variants isa name variants fits-p))
          ;; an AOT build's proved fallbacks, where the fitting variants all require post-baseline CPU features
          (let ((fb (remove-if-not (lambda (v) (and (funcall fits-p v) (= (gen-variant-feature-mask v) 0)))
                                   (cdr (assoc name baseline)))))
            (when fb (setq variants (append variants fb))))
          ;; tally non-reset host FP modes named by fitting variants (chain mode = most common)
          (dolist (v variants)
            (when (funcall fits-p v)
              (let ((w (rec-host-mode-word (variant-host-mode-spec (second v)))))
                (when (and (integerp w) (/= w (rec-host-fp-reset-word)))
                  (let ((e (assoc w mode-counts)))
                    (if e (incf (cdr e)) (push (cons w 1) mode-counts)))))))
          ;; one that isel covers and the map cannot hold, whole or in part, says so, with the numbers
          (when (rec-say-unfit (find-insn isa name) variants
                               (lambda (line) (push `(format t "~A~%" ,line) told)))
            (let ((*rec-gen-raises* (some (lambda (v) (core:writes-exceptions-p (third v) isa)) variants))
                  (insn (find-insn isa name))
                  (fn (rec-guest-name prefix (format nil "NATIVE/~A" (symbol-name name)))))
              (push (rec-guest-slots (gen-emitter fn insn variants) state) defs)
              (push `(,(insn-index insn) (,fn insn emit)) cases)
              (when (variants-have-cold-exact-p insn variants)
                (let ((cfn (rec-guest-name prefix (format nil "COLD/~A" (symbol-name name)))))
                  (push (rec-guest-slots (gen-cold-emitter cfn insn variants) state) defs)
                  (push `(,(insn-index insn) (,cfn insn past)) cold-cases)))
              (when native-p
                (let ((test (rec-guest-name prefix (format nil "NATIVE-P/~A" (symbol-name name)))))
                  (push (rec-guest-slots (gen-native-test test insn variants) state) defs)
                  (push `(,(insn-index insn) (,test insn)) tests)))
              (push name names)))))
      (let ((line (rec-fit-summary isa)))
        (when line (push `(format t "~A~%" ,line) told)))
      ;; a barrier has no plan (it writes nothing isel could compare): the host layer's own barriers, by what it orders
      (dolist (insn (isa-insn-list isa))
        (let ((body (rec-insn-order insn)))
          (when body
            (let ((fn (rec-guest-name prefix (format nil "NATIVE/~A" (symbol-name (insn-name insn)))))
                  (word (rec-word-type guest (getf (guest-context guest) :insn-bytes)))
                  ;; the fields its tests read
                  (fields (remove-if-not (lambda (f) (isel::mentions-p body (list (first f)))) (insn-fields insn))))
              (push `(defun ,fn (insn emit)
                       (declare (type ,word insn) (ignorable insn))
                       (when emit
                         ,(if fields
                              `(let ,(mapcar (lambda (f) `(,(first f) ,(rec-gen-field-expr f))) fields) ,body)
                              body))
                       t)
                    defs)
              (push `(,(insn-index insn) (,fn insn emit)) cases)
              (when native-p (push `(,(insn-index insn) t) tests))
              (push (insn-name insn) names)))))
      (let ((chain-fp-word +rec-fp-reset+))
        (when mode-counts
          (setq chain-fp-word (car (first (sort mode-counts #'> :key #'cdr)))))
        (dolist (name core::*weakenings-noted*) (push `(core::note-weakening ',name) told))
        (setq defs (nreverse defs))
        (when told (push `(eval-when (:compile-toplevel :load-toplevel :execute) ,@(reverse told)) defs))
        (values defs (sort cases #'< :key #'car) (reverse names)
                (sort tests #'< :key #'car) (sort cold-cases #'< :key #'car) chain-fp-word))))

  (defun rec-flush-tcold-defun (fn cold-exact ib)
    "shared generator for a guest's deferred cold trap stub flusher: tries COLD-EXACT when room permits,
     else falls back to the interpreter's step that the emitter queued, preserving per-instruction metadata around the
     stubs. A next case written here queues what it leaves behind the others (its kind has how many have left, from bit 3
     on, and bit 2 where the case was written with the block's vector aliases away: they are stored then, and loaded where
     the stub goes back to)"
    (let ((cword-form (if (eql ib 8) 'c-insn '(wrap 32 c-insn))))
      `(defun ,fn ()
         "emit this guest's deferred cold trap stubs (exact unconditional variant when available, else interpreter)"
         (when (> *rec-tcold-n* 0)
           (let ((k 0)
                 (prev-on *rec-tcold-on*)
                 (saved-pc *rec-insn-pc*) (saved-idx *rec-insn-index*)
                 (saved-word *rec-insn-word*) (saved-nb *rec-native-before*))
             (declare (type u32 k saved-idx saved-nb) (type u8 prev-on) (type u64 saved-pc saved-word))
             (setq *rec-tcold-on* 0)
             (rec-seed-clear)
             (rec-clear-const-gpr)
             (loop
               (when (>= k *rec-tcold-n*) (return))
               (rec-patch-rel32 (aref *rec-tcold-jmp* k))
               (setq *rec-dirty* (if (= *rec-blk-self-loop* 1)
                                     (logior (aref *rec-tcold-dirty* k) *rec-blk-loop-dirty*)
                                     (aref *rec-tcold-dirty* k))
                     *rec-vdirty* (cond ((logbitp 2 (aref *rec-tcold-kind* k)) 0)
                                        ((= *rec-blk-self-loop* 1)
                                         (logior (aref *rec-tcold-vdirty* k) *rec-blk-loop-vdirty*))
                                        (t (aref *rec-tcold-vdirty* k)))
                     *rec-fp-cur-word* (aref *rec-tcold-pre-fp* k)
                     *rec-insn-pc* (aref *rec-tcold-pc* k)
                     *rec-insn-index* (aref *rec-tcold-idx* k)
                     *rec-native-before* (aref *rec-tcold-nbefore* k)
                     *rec-insn-word* (aref *rec-tcold-insn* k))
               (let ((c-insn (aref *rec-tcold-insn* k)) (past (ash (aref *rec-tcold-kind* k) -3)))
                 (declare (type u64 c-insn) (type u8 past))
                 (if (and (logbitp 0 (aref *rec-tcold-kind* k))
                          (rec-tcold-room-p (+ (- *rec-tcold-n* k 1) +rec-insn-tcolds+))
                          (with-rec-undo (progn)
                            (if (logbitp 2 (aref *rec-tcold-kind* k))
                                (with-rec-valiases-away (,cold-exact ,cword-form past) 1)
                                (or (,cold-exact ,cword-form past)
                                    ;; a case that needs more vector registers than the block's aliases leave
                                    (let ((queued *rec-tcold-n*) (written (with-rec-valiases-away (,cold-exact ,cword-form past))))
                                      (declare (type u32 queued))
                                      (loop
                                        (when (>= queued *rec-tcold-n*) (return))
                                        (setf (aref *rec-tcold-kind* queued) (logior (aref *rec-tcold-kind* queued) 4))
                                        (setq queued (+ queued 1)))
                                      written)))))
                     (progn
                       (rec-flush-dirty-mask (logand *rec-dirty* (lognot (aref *rec-tcold-post-dirty* k)))
                                             (logand *rec-vdirty* (lognot (aref *rec-tcold-post-vdirty* k))))
                       (rec-fp-ensure (aref *rec-tcold-post-fp* k))
                       (rec-emit-jmp (aref *rec-tcold-ret* k)))
                     (if (= (aref *rec-tcold-kind* k) 2)
                         (rec-emit-fallback (aref *rec-tcold-pc* k) (aref *rec-tcold-idx* k) c-insn
                                            (aref *rec-tcold-step* k) 1)
                         (progn
                           (rec-emit-fallback (aref *rec-tcold-pc* k) (aref *rec-tcold-idx* k) c-insn
                                              (aref *rec-tcold-step* k))
                           (rec-fp-ensure (aref *rec-tcold-post-fp* k))
                           (rec-emit-jmp (aref *rec-tcold-ret* k))))))
               (setq k (+ k 1)))
             (setq *rec-dirty* 0 *rec-vdirty* 0 *rec-tcold-n* 0 *rec-tcold-on* prev-on
                   *rec-insn-pc* saved-pc *rec-insn-index* saved-idx
                   *rec-insn-word* saved-word *rec-native-before* saved-nb)))
         nil))))

(defun rec-tcold-room-p (left)
  "does *REC-CODE* and the constant pool have room for one cold-end exact variant, with the block's vector aliases stored
   and loaded around it, plus the LEFT trap stubs behind it, space stubs and pool?"
  (declare (type u32 left))
  (and (<= (+ *rec-pos* +rec-insn-max-bytes+ (* 32 *rec-valias-n*) (* +rec-tcold-bytes+ left) (* 96 (+ *rec-scold-n* 1))
              15 (* 16 (+ *rec-npool* (rec-pool-insn-room))))
           (length *rec-code*))
       (<= (+ *rec-npool* (rec-pool-insn-room)) +rec-pool-max+)
       (<= (+ *rec-nfix* +rec-pool-insn-loads+) +rec-pool-loads+)))

(defun rec-room-p ()
  "is there room in *rec-code* (up to *rec-code-limit*) and in the block's
   pool for one more instruction and then the block's end? The end: the
   dirty aliases stored, pc and npc, the count, the exit sequence (at most
   *rec-nalias* + 16 forms of 15 bytes, 2 more for the table probe's call where the block may end in one),
   pending space and trap cold stubs, and the pool, 16-aligned, with the
   values and reads the next instruction may add"
  (and (<= (+ *rec-pos* +rec-insn-max-bytes+ (* 15 (+ *rec-nalias* +rec-nscratch+ 32 (* 2 *rec-probe-room*)))
              (* 96 (+ *rec-scold-n* 1))
              (if (= *rec-entry-guard-n* 0) 0 64)
              (* +rec-tcold-bytes+ (+ *rec-tcold-n* +rec-insn-tcolds+))
              15 (* 16 (+ *rec-npool* (rec-pool-insn-room)))
              ;; and the stubs of the block's prefix exits, the next instruction's too (block.lisp)
              (* (rec-prefix-stub-bytes) (+ *rec-prefix-n* *rec-prefix-exit*)))
           *rec-code-limit*)
       (<= (+ *rec-npool* (rec-pool-insn-room)) +rec-pool-max+)
       (<= (+ *rec-nfix* +rec-pool-insn-loads+) +rec-pool-loads+)))

  (defun rec-predicate-emitters (isa state prefix &key (emit-vars t) (shared prefix) (part :all) (carries t)
                                                       cond-var refuse
                                                       (decode (find-symbol (format nil "~A-DECODE" (symbol-name isa))
                                                                            (symbol-package isa))))
    "definitions for ISA's DEFPREDICATE on STATE under PREFIX: condition plans,
     predicate field position/own-cond tables, carried-state tracking, and
     P-GUARDED-NATIVE. For one of several sets on STATE (DEFINE-REC-SETS-GUEST): what depends on the state alone
     is named from SHARED and made with PART :shared, what depends on the set with PART :own; CARRIES nil: a set
     with no carried state; COND-VAR is set to each instruction's condition; REFUSE (a macro of the condition and
     INSN): true where the instruction is the interpreter's whatever its plan; DECODE: the function of the word that
     gives its index"
    (let* ((pred (core:find-predicate isa))
           (ih (host-layer (rec-host-key) :isel-host))
           (state-part (not (eq part :own))) (set-part (not (eq part :shared)))
           (cplans (and state-part (isel::guest-predicate-plans isa (isel::isel-host ih))))
           (unconds (isel::guest-predicate-uncond-codes isa))
           (pfield (getf pred :field))
           (pwidth (or (getf pred :width) 4))
           (puncond (or (getf pred :uncond) 14))
           (carried (and carries (getf pred :carried)))
           (insns (isa-insn-list isa))
           (native (rec-guest-name prefix "NATIVE"))
           (refused (rec-guest-name prefix "REFUSED"))
           (cond-val (rec-guest-name shared "COND-VALUE"))
           (cond-uncond (rec-guest-name shared "COND-UNCOND-P"))
           (pred-pos (rec-guest-name prefix "PRED-POS"))
           (pred-own (rec-guest-name prefix "PRED-OWN-P"))
           (pred-state (rec-guest-name shared "PRED-STATE"))
           (pred-now (rec-guest-name shared "PRED-NOW"))
           (pred-slot (rec-guest-name shared "PRED-SLOT"))
           (carried-written (rec-guest-name prefix "CARRIED-WRITTEN"))
           (carried-read (rec-guest-name shared "CARRIED-READ"))
           (carried-write (rec-guest-name shared "CARRIED-WRITE"))
           (carried-sync (rec-guest-name shared "CARRIED-SYNC"))
           (carried-done (rec-guest-name prefix "CARRIED-DONE"))
           (guarded-native (rec-guest-name prefix "GUARDED-NATIVE"))
           (ib (or (isel::guest-insn-bytes isa) 4))
           (cdefs nil)
           (ccases nil))
      (dolist (c cplans)
        (when (third c)
          (let ((fn (rec-guest-name shared (format nil "COND/~D" (first c)))))
            (push (rec-guest-slots (gen-value-emitter fn (third c)) state) cdefs)
            (push `(,(first c) (,fn emit)) ccases))))
      (let* ((pos-groups
               (when pfield
                 (let ((by nil))
                   (dolist (i insns by)
                     (let ((f (find pfield (insn-fields i) :key #'first :test #'core::same-name-p)))
                       (when f
                         (let ((e (assoc (second f) by)))
                           (if e (push (insn-index i) (cdr e)) (push (list (second f) (insn-index i)) by)))))))))
             (own-indices
               (when pfield
                 (loop for i in insns
                       when (and (find pfield (insn-fields i) :key #'first :test #'core::same-name-p)
                                 (getf (insn-props i) :own-cond))
                         collect (insn-index i))))
             (cfields (and carried (getf carried :fields)))
             (active-mask (and carried (getf carried :active-mask)))
             (cond-shift (and carried (getf carried :cond-shift)))
             (cond-width (and carried (or (getf carried :cond-width) pwidth)))
             (advance (and carried (getf carried :advance)))
             (written-cases
               (when carried
                 (loop for i in insns
                       for expr = (isel::guest-predicate-carried-written isa i)
                       when expr
                         collect `(,(insn-index i)
                                   (let ,(mapcar (lambda (f) `(,(first f) (ldb (byte ,(third f) ,(second f)) insn)))
                                                 (insn-fields i))
                                     (declare (ignorable ,@(mapcar #'first (insn-fields i))))
                                     (wrap ,(getf carried :width) ,expr))))))
             (sync-forms
               (when carried
                 (let ((by-slot nil))
                   (dolist (cf cfields)
                     (let ((e (assoc (first cf) by-slot :test #'core::same-name-p)))
                       (if e (push cf (cdr e)) (push (list (first cf) cf) by-slot))))
                   (loop for (sl . cfs) in (nreverse by-slot)
                         for rf = (core::regs-file state sl)
                         for sl-sym = (if rf (state-slot state (core::rf-slot rf))
                                          (intern (symbol-name sl) (symbol-package state)))
                         for cmask = (loop for cf in cfs
                                           for (w pos) = (multiple-value-list
                                                          (isel::field-position isa (list :flag sl (second cf))))
                                           when (and (integerp w) (integerp pos))
                                             sum (ash (- (ash 1 w) 1) pos))
                         for or-terms = (loop for cf in cfs
                                              for (w pos) = (multiple-value-list
                                                             (isel::field-position isa (list :flag sl (second cf))))
                                              when (and (integerp w) (integerp pos))
                                                collect `(ash (ldb (byte ,w ,(third cf)) ,pred-now) ,pos))
                         when or-terms
                           collect `(rec-slot-mask-update (slot-offset ,state ,sl-sym) ,cmask
                                                          (logior ,@or-terms))))))
             (write-forms
               (when carried
                 (let ((by-slot nil))
                   (dolist (cf cfields)
                     (let ((e (assoc (first cf) by-slot :test #'core::same-name-p)))
                       (if e (push cf (cdr e)) (push (list (first cf) cf) by-slot))))
                   (loop for (sl . cfs) in (nreverse by-slot)
                         for rf = (core::regs-file state sl)
                         for acc = (if rf (core::rf-slot rf)
                                       (intern (format nil "~A-~A" (symbol-name state) (symbol-name sl))
                                               (symbol-package state)))
                         collect `(setf (,acc cpu)
                                        ,(reduce (lambda (form cf)
                                                   (multiple-value-bind (w pos)
                                                       (isel::field-position isa (list :flag sl (second cf)))
                                                     (if (and (integerp w) (integerp pos))
                                                         `(dpb (ldb (byte ,w ,(third cf)) v) (byte ,w ,pos) ,form)
                                                         form)))
                                                 cfs :initial-value `(,acc cpu)))))))
             (read-terms
               (when carried
                 (loop for cf in cfields
                       for rf = (core::regs-file state (first cf))
                       for acc = (if rf (core::rf-slot rf)
                                     (intern (format nil "~A-~A" (symbol-name state) (symbol-name (first cf)))
                                             (symbol-package state)))
                       for (w pos) = (multiple-value-list
                                      (isel::field-position isa (list :flag (first cf) (second cf))))
                       when (and (integerp w) (integerp pos))
                         collect `(ash (ldb (byte ,w ,pos) (,acc cpu)) ,(third cf)))))
             (wt (rec-word-type state (or (isel::guest-insn-bytes isa) 4))))
        `(,@(when emit-vars
              `((declaim (type u32 ,pred-state ,pred-now ,pred-slot))
                (define-tls ,pred-state ,pred-now ,pred-slot)
                (defparameter ,pred-state 0)
                (defparameter ,pred-now 0)
                (defparameter ,pred-slot 0)))
          ,@(nreverse cdefs)
          ,@(when state-part
              `((defun ,cond-val (c emit)
                  (declare (type u32 c) ,@(unless ccases '((ignore c emit))))
                  (case c ,@(nreverse ccases) (t 255)))
                (defun ,cond-uncond (c)
                  (declare (type u32 c) ,@(unless unconds '((ignore c))))
                  ,(if unconds `(case c (,unconds t) (t nil)) nil))))
          ,@(when set-part
              `((defun ,pred-pos (insn)
                  (declare (type ,wt insn) ,@(unless pos-groups '((ignore insn))))
                  ,(if pos-groups
                       `(case (,decode insn)
                          ,@(mapcar (lambda (e) `(,(sort (cdr e) #'<) ,(car e))) pos-groups)
                          (t 255))
                       255))
                (defun ,pred-own (insn)
                  (declare (type ,wt insn) ,@(unless own-indices '((ignore insn))))
                  ,(if own-indices `(case (,decode insn) (,(sort own-indices #'<) t) (t nil)) nil))))
          ,@(when (and carried set-part)
              `((defun ,carried-written (insn)
                  (declare (type ,wt insn) ,@(unless written-cases '((ignore insn))))
                  ,(if written-cases `(case (,decode insn) ,@written-cases (t #x100)) #x100))))
          ,@(when (and carried state-part)
              `((defun ,carried-read (cpu)
                  (declare (type ,state cpu))
                  (logior ,@read-terms))
                (defun ,carried-write (cpu v)
                  (declare (type ,state cpu) (type u32 v))
                  ,@write-forms
                  nil)
                (defun ,carried-sync ()
                  (when (/= ,pred-now ,pred-slot)
                    ,@sync-forms
                    (setq ,pred-slot ,pred-now))
                  nil)))
          ,@(when (and carried set-part)
              `((defun ,carried-done (insn fallback)
                  (declare (type ,wt insn) (type u8 fallback))
                  (let* ((w (,carried-written insn))
                         (cur ,pred-now)
                         (new (cond ((/= w #x100) w)
                                    ((/= (logand cur ,active-mask) 0) (,advance cur))
                                    (t cur))))
                    (when (or (= fallback 1) (/= w #x100))
                      (setq ,pred-slot new))
                    (when (and (= fallback 0) (= *rec-two-ways* 1) (/= (logand cur ,active-mask) 0))
                      (setq ,pred-slot #x100))
                    (setq ,pred-now new))
                  nil)))
          ,@(when set-part
              `((defun ,guarded-native (at insn emit)
                  "emit or count INSN at AT under its declared predicate (DEFPREDICATE)"
                  (declare (type u64 at) (type ,wt insn) (ignorable at))
                  (let* ((pos (,pred-pos insn))
                         ,@(when carried
                             `((in-carried (/= (logand ,pred-now ,active-mask) 0))))
                         (c (cond ,@(when pfield `(((/= pos 255) (ldb (byte ,pwidth pos) insn))))
                                  ,@(when carried `((in-carried (ldb (byte ,cond-width ,cond-shift) ,pred-now))))
                                  (t ,puncond)))
                         (word ,(if pfield
                                    `(if (and (/= pos 255) (not (,pred-own insn)))
                                         (dpb ,puncond (byte ,pwidth pos) insn)
                                         insn)
                                    'insn)))
                    (declare (type u32 c) (type ,wt word) (type u8 pos) ,@(unless pfield '((ignorable pos))))
                    ,@(when carried
                        `((setq ,pred-state (if in-carried (logior (ash ,puncond ,cond-shift) (logand ,pred-now ,active-mask)) 0))))
                    (setq *rec-writes-npc* 0 *rec-two-ways* 0
                          *rec-pred-uncond* (if (,cond-uncond c) 1 0)
                          ,@(when cond-var `(,cond-var c)))
                    (let ((ok (cond ,@(when refuse `(((,refuse c insn) nil)))
                                    ((not (,native word nil)) nil)
                                    ((and (not (,cond-uncond c)) (= (,cond-val c nil) 255)) nil)
                                    ((not emit)
                                     (unless (,cond-uncond c) (rec-need-temps (,cond-val c nil)))
                                     t)
                                    (t
                                     (let (,@(when carried `((slot ,pred-slot))))
                                       ,@(when carried '((declare (type u32 slot))))
                                       (or (with-rec-undo (,refused (wrap 32 (,decode insn)))
                                             (let ((patch 0) (pre-fp *rec-fp-cur-word*))
                                               (declare (type u32 patch pre-fp))
                                               ,@(when carried
                                                   `((when (= *rec-two-ways* 1) (,carried-sync))))
                                               (unless (,cond-uncond c)
                                                 (when (= *rec-writes-npc* 1)
                                                   (rec-store-pc (rec-npc-off) (wrap 64 (+ at ,ib))))
                                                 (let ((r (,cond-val c t)))
                                                   (declare (type u8 r))
                                                   (setq patch (rec-cond-skip r))
                                                   (rec-temp-free r 255)))
                                               (,native word t)
                                               (when (/= patch 0)
                                                 (rec-clear-const-gpr)
                                                 (rec-fp-ensure pre-fp)
                                                 (rec-patch-rel32 patch)
                                                 (when (= *rec-writes-npc* 1)
                                                   (if (= *rec-exit-ntargets* 1)
                                                       (rec-note-exit-2 *rec-exit-target0* (wrap 64 (+ at ,ib)))
                                                       (setq *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0))))
                                               t))
                                           ;; taken back, its write of the carried state is too
                                           (progn ,@(when carried `((setq ,pred-slot slot))) nil)))))))
                      (setq *rec-pred-uncond* 1)
                      ok)))))))))

  (defun rec-regfile-field-mask (isa rf names)
    "bitmask of field NAMES (t: full width <= 32, integer: mask, list of field names: OR of declared DEFREGS fields in bits 0..31) on RF"
    (let* ((core::*isa-context* isa)
           (w (core::static-value (core::rf-width rf) nil))
           (full (if (and (integerp w) (> w 0) (<= w 32)) (1- (ash 1 w)) 0))
           (full32 (if (and (integerp w) (> w 0)) (1- (ash 1 (min w 32))) 0)))
      (cond ((eq names t) full)
            ((integerp names) (logand names full32))
            ((or (consp names) (symbolp names))
             (let ((m 0))
               (dolist (fn (if (consp names) names (list names)) m)
                 (cond ((integerp fn) (setq m (logior m (logand fn full32))))
                       ((eq fn t) (setq m (logior m full)))
                       (t (let ((fd (find (symbol-name fn) (core::rf-fields rf)
                                          :key (lambda (x) (symbol-name (first x))) :test #'string=)))
                            (when fd
                              (let* ((lsb (second fd))
                                     (fw (or (third fd) 1))
                                     (cnt (or (fourth fd) 1))
                                     (str (or (fifth fd) fw)))
                                (dotimes (k cnt)
                                  (let ((pos (+ lsb (* k str))))
                                    (when (and (>= pos 0) (< pos 32))
                                      (setq m (logior m (logand (ash (1- (ash 1 fw)) pos) full32))))))))))))))
            (t 0))))

  (defun rec-guest-flag-tracks (isa state plans &optional live-flags)
    "list of (slot-sym state-slot mask stale-mask) entries tracked across a DEFINE-REC-GUEST block, up to +REC-TRACK-MAX+.
     Derived declaratively from explicit LIVE-FLAGS ((slot field...) ...), (dead-fields SLOT MASK) contracts in PLANS,
     and pure condition-code registers (DEFREGS :role :flags :codes), attaching :stale-at-fault masks from DEFFLOAT-MODE."
    (let ((entries nil)
          (stale-alist (core:float-mode-stale-at-fault isa)))
      (flet ((add-slot (slot mask)
               (when (and slot (/= mask 0))
                 (let ((e (assoc slot entries :test #'eq)))
                   (if e
                       (setf (third e) (logior (third e) mask))
                       (let* ((f (find (symbol-name slot) (find-regs isa nil)
                                       :key (lambda (r) (symbol-name (core::rf-name r))) :test #'string=))
                              (st-slot (if (and f (core::rf-slot f))
                                           (state-slot state (core::rf-slot f))
                                           (intern (symbol-name slot) (symbol-package state))))
                              (stale (or (cdr (find (symbol-name slot) stale-alist
                                                    :key (lambda (p) (symbol-name (car p))) :test #'string=))
                                         0)))
                         (when (< (length entries) +rec-track-max+)
                           (push (list slot st-slot mask stale) entries))))))))
        (dolist (spec live-flags)
          (let* ((sname (first spec))
                 (rf (find (symbol-name sname) (find-regs isa nil)
                           :key (lambda (r) (symbol-name (core::rf-name r))) :test #'string=)))
            (when rf
              (let ((m (if (= (length spec) 2)
                           (rec-regfile-field-mask isa rf (second spec))
                           (rec-regfile-field-mask isa rf (rest spec)))))
                (add-slot (isel::guest-slot-sym (core::rf-name rf)) m)))))
        (dolist (x plans)
          (dolist (v (cdr x))
            (dolist (g (second v))
              (when (and (isel::contract-guard-p g) (eq (car g) 'isel::dead-fields))
                (add-slot (second g) (third g))))))
        (when (null entries)
          (let ((core::*isa-context* isa))
            (dolist (r (find-regs isa nil))
              (when (and (null (core::rf-count r))
                         (not (core::rf-scratch r))
                         (eq (core::rf-role r) :flags)
                         (core::rf-codes r))
                (let ((w (core::static-value (core::rf-width r) nil)))
                  (when (and (integerp w) (> w 0) (<= w 32))
                    (add-slot (isel::guest-slot-sym (core::rf-name r))
                              (rec-regfile-field-mask isa r (core::rf-codes r))))))))))
      (loop for (sl st m stale) in (nreverse entries)
            collect (list sl st m (logand stale m)))))

  (core:defmacro-cached define-rec-emitters "rec-emitters:v1"
      (guest &key isa prefix decode plans step native-p of mode note-slots note-slot-masks)
    "GUEST's emitter context and emitters alone (P-begin, P-native,
     P-native/NAME, P-covered-names; the file's header): what a test that
     writes its blocks itself needs. With NATIVE-P, also P-native-p: (P-native-p
     insn), true when P-native would take INSN, with nothing emitted or
     counted (a guest whose plans have guards on a mode, the 68000's: its
     block ends at an instruction no plan takes). STEP: the form on INSN, the
     word, that gives the entry of GUEST's own interpreter for it, which a
     failed check calls (*REC-GEN-STEP*); a guest whose plans have no check
     needs none. OF: ISA is one of several
     sets on the state (DEFINE-REC-SETS-GUEST, which gives the plist). MODE:
     the blocks' keys hold the guest's mode (merge.lisp); without it the plans
     are the start mode's alone"
    (:keyed (inputs (let ((*rec-mode-p* mode))
                      (rec-emitters-inputs guest isa (if mode (eval plans) (start-mode-plans isa (eval plans)))))))
    (let* ((c (guest-context guest))
           (*rec-mode-p* mode)
           (state (getf c :state))
           (mem-info (core::find-mem state nil))
           (wide-space-p (if (and mem-info (getf mem-info :space) (null (getf mem-info :slot))) 1 0))
           (aliases (getf c :aliases))
           (pred (core:find-predicate isa))
           (carried (and pred (getf pred :carried)))
           (csym (and carried (isel::guest-predicate-carried-sym pred)))
           (shared (or (getf of :shared) prefix))
           (pred-state (rec-guest-name shared "PRED-STATE"))
           (pred-now (rec-guest-name shared "PRED-NOW"))
           (pred-slot (rec-guest-name shared "PRED-SLOT"))
           (ib (or (and (integerp (getf c :insn-bytes)) (getf c :insn-bytes))
                   (isel::guest-insn-bytes isa))))
      (when (> (length aliases) (length (remove-duplicates aliases)))
        (error "define-rec-guest: ~S names an alias register twice" guest))
      (let ((*rec-statics* (if (and csym (not (assoc csym *rec-statics*)))
                               (cons (list csym pred-state) *rec-statics*)
                               *rec-statics*))
            (*rec-note-slots* (union note-slots (union (getf of :note-slots) *rec-note-slots*)))
            (*rec-note-slot-masks* (append note-slot-masks *rec-note-slot-masks*)))
        (multiple-value-bind (defs cases names tests cold-cases chain-fp-word)
            (rec-guest-emitters guest isa prefix (first inputs) native-p step (second inputs))
          `(progn
             ,@(when (and pred (null of))
                 `((declaim (type u32 ,pred-state ,pred-now ,pred-slot))
                   (define-tls ,pred-state ,pred-now ,pred-slot)
                   (defparameter ,pred-state 0)
                   (defparameter ,pred-now 0)
                   (defparameter ,pred-slot 0)))
             (define-rec-entry-group ,(rec-guest-name prefix "CALL-ENTRIES")
               ,@(mapcar #'core:call-name
                         (sort (remove-if-not (lambda (k) (eq (core:call-state-type k) state))
                                              (copy-list (core:all-calls)))
                               #'string< :key #'core:call-c-name)))
             (defun ,(rec-guest-name prefix "BEGIN") ()
               "the emitter's guest context: this guest's"
               (rec-begin-identity ,wide-space-p)
               (setq *rec-gprs* ,(getf c :gprs)
                     *rec-gpr-count* ,(getf c :gpr-count)
                     *rec-gprs-held* ,(getf c :held)
                     *rec-vgprs* ,(getf c :vgprs)
                     *rec-gpr-bytes* ,(getf c :gpr-bytes)
                     *rec-gpr-stride* ,(getf c :gpr-slot-bytes)
                     *rec-gpr-base* ,(if (getf c :gpr-slot) `(slot-offset ,state ,(getf c :gpr-slot)) 0)
                     *rec-fpr-base* ,(if (getf c :fpr-slot) `(slot-offset ,state ,(getf c :fpr-slot)) 0)
                     *rec-spill-base* ,(if (> (rec-spill-slots state) 0) `(slot-offset ,state ,(rec-spill-slot state)) 0)
                     *rec-entries-off* ,(if (> (rec-spill-slots state) 0) `(+ ,(rec-scratch-off-form state) 8) -1)
                     *rec-pc-at* (slot-offset ,state ,(getf c :pc-slot))
                     *rec-npc-at* (slot-offset ,state ,(getf c :npc-slot))
                     *rec-pc-bytes* ,(getf c :pc-bytes)
                     *rec-insn-bytes* ,(or ib 0)
                     *rec-nalias* ,(length aliases)
                     *rec-call-hook* 0
                     *rec-call-hook-on* 0
                     *rec-chain* 0                  ; a linking guest's translator sets it after
                     *rec-prefix-exit* 0            ; block.lisp's translator sets it after
                     *rec-step-pos* 0
                     *rec-tcold-n* 0
                     *rec-scold-n* 0
                     *rec-seed-ok-n* 0
                     *rec-fp-chain-word* ,chain-fp-word)
               ,@(loop for r in aliases for k from 0 collect `(setf (aref *rec-alias-regs* ,k) ,r))
               ,@(when (and aliases (regmap-numbers-opt :membase) (host-layer (rec-host-key) :flat-mem))
                   `((when (= *rec-mem-flat* 1)
                       (setf (aref *rec-alias-regs* ,(length aliases)) (rec-reg :membase))
                       (setq *rec-nalias* ,(+ (length aliases) 1)))))
               (,(rec-guest-name prefix "CALL-ENTRIES"))
               nil)
             ,@defs
             (defun ,(rec-guest-name prefix "NATIVE-CASE") (insn emit)
               "P-NATIVE's dispatch: INSN's emitter"
               (declare (type ,(rec-word-type guest (getf c :insn-bytes)) insn))
               (case (,decode insn)
                 ,@cases
                 (t nil)))
             (defun ,(rec-guest-name prefix "COLD-EXACT") (insn past)
               "P-COLD-EXACT: emit in the block's cold end INSN's variant for what another one leaves -> t or nil; PAST as
                GEN-COLD-EMITTER's"
               (declare (type ,(rec-word-type guest (getf c :insn-bytes)) insn) (type u8 past)
                        ,@(unless cold-cases '((ignore insn past))))
               ,(if cold-cases
                    `(case (,decode insn)
                       ,@cold-cases
                       (t nil))
                    nil))
             ,(rec-flush-tcold-defun (rec-guest-name prefix "FLUSH-TCOLD")
                                     (rec-guest-name prefix "COLD-EXACT") ib)
             (define-rec-refused ,(rec-guest-name prefix "REFUSED") ,isa)
             (defun ,(rec-guest-name prefix "NATIVE") (insn emit)
               "INSN's native emitter (EMIT: write its code, else count its
                registers) -> t, or nil: no plan, a guard fails, or its code was taken back (gen.lisp, WITH-REC-UNDO)"
               (declare (type ,(rec-word-type guest (getf c :insn-bytes)) insn))
               (if emit
                   (with-rec-undo (,(rec-guest-name prefix "REFUSED") (wrap 32 (,decode insn)))
                     (,(rec-guest-name prefix "NATIVE-CASE") insn t))
                   (,(rec-guest-name prefix "NATIVE-CASE") insn nil)))
             ,@(when native-p
                 `((defun ,(rec-guest-name prefix "NATIVE-P") (insn)
                     "true when INSN has a native plan whose guards hold (P-NATIVE's test, nothing emitted)"
                     (declare (type ,(rec-word-type guest (getf c :insn-bytes)) insn))
                     (case (,decode insn)
                       ,@tests
                       (t nil)))))
             ,@(when pred
                 (if of
                     (rec-predicate-emitters isa state prefix :emit-vars nil :shared shared :part :own :decode decode
                                             :carries (getf of :carries) :cond-var (getf of :cond-var)
                                             :refuse (getf of :refuse))
                     (rec-predicate-emitters isa state prefix :emit-vars nil)))
             (eval-when (:compile-toplevel :load-toplevel :execute)
               (defun ,(rec-guest-name prefix "COVERED-NAMES") () ',names)))))))

;;; ---- the guarded call: a call through a slot made direct where the fold knows its target ----------------
;;; A guest's devirtualisation fold (devirt.lisp's DEFINE-REC-DEVIRT, made from its description) and the RTTI
;;; reader whose decisions it gives (core's DEFINE-RTTI, the machine's, fed by its loader) are declared for the
;;; guest before its DEFINE-REC-GUEST:
;;;
;;;   (define-rec-guest-devirt GUEST FOLD RTTI)
;;;
;;; Its translator (an address table's) then runs the fold in its first pass: (FOLD-begin) at the block's start,
;;; (FOLD-step insn pc) for each instruction. A block whose last instruction is an indirect branch through a slot
;;; the fold decided (RTTI-devirt's 1 to 3, the target in RTTI-target), written natively (it wrote npc), ends in
;;; two exits: npc compared with the target, the direct exit where they are equal (pc the target, linked through
;;; a cell of its own, which names only the block there: no key test), the block's plain exit where not (pc =
;;; npc, its own cells). That cell is pc-unique: it is given out the first time since the last drop (*rec-cells*
;;; below +code-links+), no block that takes a cell again goes in until the next drop (*rec-cells-once*,
;;; block.lisp's rec-full-cause 4: every block is dropped and cells start from 0), and the run loop fills it only
;;; with the block at the pc the exit left (rec-link-pending: the pending pc and generation); a drop of every block
;;; (code gone, the region or the table full) takes the exit's block with it, and the new block at the pc is
;;; translated with a new cell. The compare is of the word the branch goes to, the slot's: exact for each decision
;;; with nothing loaded again (the vptr's register is most often the slot's by then), and kept for a decision the
;;; fold proved, as one compare keeps the exit exact whatever the fold's facts missed. Both exits count the block's
;;; instructions and take its cost from the budget as the plain end does (rec-emit-end, in JIT and ahead of time
;;; alike). The host's emitter prices the two exits by its cost model (REC-EXIT-PC-UNITS, emitx86.lisp's): on a
;;; host with no price, or whose guarded exit does not cost less than its plain one, the translator keeps the
;;; plain exit for speculation. Proven single targets use REC-NOTE-EXIT-1 on every host.
;;; *REC-DEVIRT-EXITS* counts the guarded exits written.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-guest-devirt* nil "((guest fold rtti) ...): DEFINE-REC-GUEST-DEVIRT's, read by DEFINE-REC-GUEST"))

(defmacro define-rec-guest-devirt (guest fold rtti)
  "GUEST's translator runs the fold FOLD (a DEFINE-REC-DEVIRT prefix), whose decisions are the RTTI reader RTTI's
   (a DEFINE-RTTI prefix): before GUEST's DEFINE-REC-GUEST (the section's header)"
  (when (assoc guest *rec-guest-hooked*)
    (error "define-rec-guest-devirt: ~S's DEFINE-REC-GUEST came before it, so its translator would not run ~S"
           guest fold))
  (setq *rec-guest-devirt* (cons (list guest fold rtti) (remove guest *rec-guest-devirt* :key #'first)))
  '(progn))

(declaim (type u64 *rec-devirt-exits*))
(defparameter *rec-devirt-exits* 0 "blocks written with a guarded call's two exits (the section's header)")

;;; ---- a guest whose code changes its float mode (DEFINE-REC-GUEST :mode) ------------------------------
;;; A plan holds at its seeds' values, and a block tests them as it runs (gen.lisp, SEEDED-EMIT): one that finds another
;;; interprets the instruction. The registers in DEFFLOAT-MODE's :depends have a plan at each value (isel's
;;; EVERY-SEED-VALUE), and which one a block takes is decided when it is translated, by the mode its key holds
;;; (block.lisp, REC-KEY-IN-MODE): the values its thread had, against the start's. So a program that never leaves the start's
;;; mode has the blocks it had, one that does has blocks of its mode, and one that goes to and fro has both. An instruction
;;; that may change a field of the mode ends its block, with no link: the run loop then finds the next one's key. So does
;;; one that calls the machine's own code (:hook-p), whose writes no description has. A block's code then has no test of its
;;; own for what the key holds, and *REC-MODE-CHECK* asks at each block's entry whether that is so.
;;;   What of the registers the key holds is what :depends has for the build's mode, in the form that REC-MODE-FORM finds
;;; (merge.lisp).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-guest-mode* nil "((guest . key-fn) ...): the guests whose blocks' keys hold a mode, and what reads it")

  (defun rec-const-value (x)
    "the number that X is: one, a named one, or a sum of them; else nil"
    (cond ((integerp x) x)
          ((atom x) (and x (symbolp x) (constantp x) (boundp x) (integerp (symbol-value x)) (symbol-value x)))
          ((member (car x) '(+ - * ash))
           (let ((args (mapcar #'rec-const-value (cdr x)))) (and (every #'integerp args) (apply (symbol-function (car x)) args))))))

  (defun rec-byte-apart-p (x field)
    "is X a (byte WIDTH POS) outside FIELD, (slot pos width)?"
    (let ((width (and (consp x) (eq (car x) 'byte) (rec-const-value (second x)))) (pos (and (consp x) (rec-const-value (third x)))))
      (and width pos (or (<= (+ width pos) (second field)) (<= (+ (second field) (third field)) pos)))))

  (defun rec-field-kept-p (x field &optional env)
    "has the value X (its variables' forms in ENV) FIELD's bits, (slot pos width), as the register has them?"
    (let ((mask (ash (1- (ash 1 (third field))) (second field))))
      (flet ((kept-p (y) (rec-field-kept-p y field env)))
        ;; one operand keeps the field, and every other is a number that leaves it alone
        (flet ((one-kept-p (operands leaves-p)
                 (some (lambda (y) (and (kept-p y)
                                        (every (lambda (o) (or (eq o y) (let ((k (rec-const-value o))) (and k (funcall leaves-p k)))))
                                               operands)))
                       operands)))
          (cond ((and (symbolp x) (assoc x env))
                 (rec-field-kept-p (cdr (assoc x env)) field (cdr (member (assoc x env) env))))
                ((atom x) nil)
                (t (case (car x)
                     ((:rf :slot) (core::same-name-p (second x) (first field)))
                     (wrap (let ((width (rec-const-value (second x))))
                             (and width (>= width (+ (second field) (third field))) (kept-p (third x)))))
                     (dpb (and (rec-byte-apart-p (third x) field) (kept-p (fourth x))))
                     (if (and (kept-p (third x)) (kept-p (fourth x))))
                     ((let let*)
                      (rec-field-kept-p (car (last x)) field
                                        (let ((inner env)) (dolist (b (second x) inner) (when (consp b) (push (cons (first b) (second b)) inner))))))
                     (logior (one-kept-p (rest x) (lambda (k) (= (logand k mask) 0))))
                     (logand (one-kept-p (rest x) (lambda (k) (= (logandc2 mask k) 0))))
                     (t nil))))))))

  (defun rec-mode-writer-p (insn fields)
    "may INSN change one of FIELDS, ((slot pos width) ...)? No when each value it writes to a field's register is the
     register's own with other bits put in"
    (flet ((field-apart-p (place f)     ; a named field of the register, at a place that is known
             (multiple-value-bind (width pos) (core:field-position (insn-isa insn) place)
               (and (integerp width) (integerp pos) (rec-byte-apart-p (list 'byte width pos) f)))))
      (let ((found nil))
        (isel::seed-walk (cons 'progn (isel::insn-canon insn)) nil
                         (lambda (x env)
                           (when (eq (car x) 'setf)
                             (loop for (place v) on (cdr x) by #'cddr
                                   do (dolist (f fields)
                                        (when (and (consp place) (member (car place) '(:rf :slot :flag))
                                                   (core::same-name-p (second place) (first f))
                                                   (if (eq (car place) :flag)
                                                       (not (field-apart-p place f))
                                                       (not (rec-field-kept-p v f env))))
                                          (setq found t)))))))
        found))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-devirt-plan (devirt local explore)
    "An address translator can use proven targets on every host. Only generate
     the second exit if the host prices the guarded path below plain dispatch."
    (when (and devirt (not local) (not explore))
      (destructuring-bind (fold rtti pc-bytes) devirt
        (let* ((priced (and rtti (fboundp 'rec-exit-pc-units)))
               (plain (and priced (rec-exit-pc-units :npc pc-bytes)))
               (guarded (and priced (rec-exit-pc-units :guarded pc-bytes))))
          (flet ((name (suffix) (intern (format nil "~A-~A" (symbol-name fold) suffix) :rec)))
            (list (name "BEGIN-DEFERRED") (name "STEP") (name "TARGET") (name "FLUSH-COUNTS")
                  (and plain guarded (< guarded plain)) (name "IMAGE-READ") (name "MODE")))))))

  (defun rec-trace-strip-wrap (e)
    (loop while (and (consp e) (eq (car e) 'wrap) (= (length e) 3)) do (setq e (third e)))
    e)

  (defun rec-trace-has-if-p (e)
    (cond ((not (consp e)) nil)
          ((eq (car e) 'if) t)
          (t (or (rec-trace-has-if-p (car e)) (rec-trace-has-if-p (cdr e))))))

  (defun rec-trace-reads-reg-p (e)
    (and (consp e) (or (eq (car e) :reg) (some #'rec-trace-reads-reg-p (rest e)))))

  (defun rec-trace-ret-addr-p (e pc-form ib)
    (let ((x (rec-trace-strip-wrap e)))
      (and (consp x) (symbolp (car x)) (string= (symbol-name (car x)) "+") (= (length x) 3)
           (or (and (equal (second x) pc-form) (eql (third x) ib))
               (and (equal (third x) pc-form) (eql (second x) ib))))))

  (defun rec-trace-ret-reg (e link-num)
    "If E reads a GPR (possibly guarded against a zero-reg /= LINK-NUM), return the GPR index or field symbol."
    (let ((x (rec-trace-strip-wrap e)))
      (loop
        (cond
          ((and (consp x) (eq (car x) 'logand) (= (length x) 3) (integerp (third x)))
           (setq x (rec-trace-strip-wrap (second x))))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4)
                (consp (second x)) (eq (car (second x)) '=) (= (length (second x)) 3)
                (symbolp (second (second x))) (integerp (third (second x)))
                (/= (third (second x)) link-num) (eql (third x) 0))
           (setq x (rec-trace-strip-wrap (fourth x))))
          (t (return))))
      (when (and (consp x) (eq (car x) :reg) (= (length x) 2))
        (second x))))

  (defun rec-trace-jump-guards (insn npc-form)
    "the tests on INSN's fields, a form each, under any of which it is a direct jump and nothing else, where its fields
     alone say so (PowerPC's b with LK = 0): what it writes is the next pc, with no choice and no register in it"
    (flet ((writes (i a) (isel::guest-writes i a)))
      (loop for a in (isel::guest-variant-assumptions insn)
            for w = (ignore-errors (writes insn a))
            when (and w (null (rest w)) (equal (car (first w)) (list :place npc-form))
                      (not (rec-trace-has-if-p (cdr (first w)))) (not (rec-trace-reads-reg-p (cdr (first w)))))
              collect `(and ,@(sublis (loop for f in (core:insn-fields insn)
                                            collect (cons (first f) `(ldb (byte ,(third f) ,(second f)) insn)))
                                      (isel::guest-guards insn #'writes a))))))

  (defun rec-trace-classify-info (isa state ib ends-block-p)
    "Derive compile-time (LINK-NUM . CASES) for same-page direct-jump / leaf-call trace extension
     from DEFINSN + DEFABI alone (zero guest ISA names)."
    (let* ((ctrl (or (core:find-control isa nil) (core:find-control state nil)))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (abi-e (find (symbol-name isa) core::*abis*
                        :key (lambda (e) (let ((x (getf (cdr e) :isa))) (and x (symbol-name x))))
                        :test #'string=))
           (abi-name (car abi-e))
           (link-name (and abi-name (core:abi abi-name :link)))
           (link-num (and link-name (ignore-errors (core:abi-reg-number abi-name link-name))))
           (cases nil))
      (when (and pc-form npc-form)
        (dolist (i (core:isa-insn-list isa))
          (when (funcall ends-block-p i)
            (let* ((isel::*pure-fns* (isel::guest-readers isa))
                   (isel::*field-widths* (isel::guest-field-widths isa i))
                   (isel::*static-split-depth* 8)
                   (raw (ignore-errors (isel::guest-writes i nil)))
                   (fields (core:insn-fields i))
                   (npc (and raw (find (list :place npc-form) raw :key #'car :test #'equal))))
              (when npc
                (let ((nrhs (cdr npc)))
                  (cond
                    ;; 1: pure unconditional direct jump (writes NPC only, no IF, no reg read)
                    ((and (= (length raw) 1) (not (rec-trace-has-if-p nrhs))
                          (not (rec-trace-ret-reg nrhs (or link-num -1))))
                     (push `(,(core:insn-index i) 1) cases))
                    ;; 3: pure direct return via ABI link GPR (writes NPC only from link GPR)
                    ((and (= (length raw) 1) (integerp link-num))
                     (let ((rr (rec-trace-ret-reg nrhs link-num)))
                       (cond
                         ((eql rr link-num)
                          (push `(,(core:insn-index i) 3) cases))
                         ((symbolp rr)
                          (let ((fld (assoc rr fields)))
                            (when fld
                              (push `(,(core:insn-index i)
                                      (if (= (ldb (byte ,(third fld) ,(second fld)) insn) ,link-num) 3 0))
                                    cases)))))))
                    ;; 2: direct call writing NPC (unconditional) + ABI link GPR = pc + ib
                    ((and (= (length raw) 2) (integerp link-num) (not (rec-trace-has-if-p nrhs)))
                     (let ((lw (find (list :reg link-num) raw :key #'car :test #'equal)))
                       (when (and lw (not (rec-trace-has-if-p (cdr lw)))
                                  (rec-trace-ret-addr-p (cdr lw) pc-form ib))
                         (push `(,(core:insn-index i) 2) cases))))
                    ;; 1 where the instruction's fields say it
                    (t (let ((guards (rec-trace-jump-guards i npc-form)))
                         (when guards
                           (push `(,(core:insn-index i) (if (or ,@guards) 1 0)) cases)))))))))))
      (values (or link-num 255) (nreverse cases))))

  (defun rec-ret-addr-expr-p (e pc-form ib)
    "true when E evaluates to (+ pc ib) (up to WRAP and width-mode IFs)"
    (let ((x (rec-trace-strip-wrap e)))
      (cond ((rec-trace-ret-addr-p x pc-form ib) t)
            ((and (consp x) (eq (car x) 'if) (= (length x) 4))
             (and (rec-ret-addr-expr-p (third x) pc-form ib)
                  (rec-ret-addr-expr-p (fourth x) pc-form ib)))
            (t nil))))

  (defun rec-field-only-expr-p (e fnames)
    "true when E depends only on integer literals, FNAMES, and pure integer/boolean ops"
    (cond ((integerp e) t)
          ((symbolp e) (and (member e fnames :test #'eq) t))
          ((consp e)
           (and (symbolp (car e))
                (member (symbol-name (car e))
                        '("=" "/=" "EQL" "<" ">" "<=" ">=" "AND" "OR" "NOT"
                          "+" "-" "*" "ASH" "LOGAND" "LOGANDC2" "LOGIOR" "LOGXOR" "LOGNOT"
                          "LOGBITP" "LDB" "BYTE" "BIT-FIELD" "BIT-AT" "WRAP" "SEXT" "ZEXT")
                        :test #'string=)
                (every (lambda (a) (rec-field-only-expr-p a fnames)) (cdr e))))
          (t nil)))

  (defun rec-call-write-cond (rhs pc-form ib fnames)
    "nil if RHS never writes (+ pc ib), t if unconditionally (or under a dynamic test),
     or a field-only predicate form under which RHS writes (+ pc ib)"
    (cond ((rec-ret-addr-expr-p rhs pc-form ib) t)
          ((and (consp rhs) (eq (car rhs) 'if) (= (length rhs) 4))
           (let ((c (second rhs))
                 (a (rec-call-write-cond (third rhs) pc-form ib fnames))
                 (b (rec-call-write-cond (fourth rhs) pc-form ib fnames)))
             (cond ((and (null a) (null b)) nil)
                   ((and (eq a t) (eq b t)) t)
                   ((not (rec-field-only-expr-p c fnames)) t)
                   ((and a b) `(if ,c ,a ,b))
                   (a (if (eq a t) c `(and ,c ,a)))
                   (t (if (eq b t) `(not ,c) `(and (not ,c) ,b))))))
          (t nil)))

  (defun rec-call-classify-cases (isa state ib ends-block-p)
    "Derive compile-time (values ALWAYS-INDICES GUARDED-CASES) identifying call instructions
     (block-ending instructions that write (+ pc ib) to a non-NPC register/slot) from DEFINSN alone."
    (let* ((ctrl (or (core:find-control isa nil) (core:find-control state nil)))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (always nil)
           (guarded nil))
      (when (and pc-form npc-form)
        (dolist (i (core:isa-insn-list isa))
          (when (funcall ends-block-p i)
            (let* ((isel::*pure-fns* (isel::guest-readers isa))
                   (isel::*field-widths* (isel::guest-field-widths isa i))
                   (isel::*static-split-depth* 8)
                   (raw (ignore-errors (isel::guest-writes i nil)))
                   (fields (core:insn-fields i))
                   (fnames (mapcar #'first fields))
                   (conds nil)
                   (uncond nil))
              (dolist (w raw)
                (unless (equal (car w) (list :place npc-form))
                  (let ((c (rec-call-write-cond (cdr w) pc-form ib fnames)))
                    (cond ((eq c t) (setq uncond t))
                          (c (push c conds))))))
              (cond (uncond (push (core:insn-index i) always))
                    (conds
                     (let* ((subs (loop for f in fields
                                        collect (cons (first f) `(ldb (byte ,(third f) ,(second f)) insn))))
                            (expr (if (null (rest conds)) (first conds) `(or ,@(nreverse conds)))))
                       (push `(,(core:insn-index i) ,(sublis subs expr)) guarded))))))))
      (values (nreverse always) (nreverse guarded))))

  (defun rec-guest-translator (table chain prefix begin translate lookup fetch hook native ends step-address ib
                               &optional (guard -1) call-hook call-hook-if stop-p explore no-chain devirt pred-hooks idiom
                                 probe keyed step-pos (link-ctx -1) emit-mem no-probe-in prelink-attach trace-info
                                 mode mode-past flag-track heat emit-stack stack-after-native flag-branch
                                 entry-guard kept)
    "a guest's translator and lookup: in block.lisp's table (TABLE :address,
     PC a guest address), or in its local code table (:local, lcode.lisp:
     INST its instance, MEM its memory, PC an address in it, wrapping); with
     CHAIN, each block of the address table gets a link cell (hosts.lisp).
     With EXPLORE (explore.lisp, an address table's): the translator alone, its
     words the explorer's (REC-EXPLORE-FETCH, to REC-EXPLORE-STOP-P), each
     instruction's start marked, the block written and not committed. With
     DEVIRT, the guarded call (the section's header; REC-DEVIRT-PLAN). With
     PROBE (an address table's, CHAIN), an exit after a native branch whose
     cells name other blocks looks its pc up in the table (hosts.lisp, the
     table probe) on a 64-bit host"
    (when explore
      (setq fetch 'rec-explore-fetch stop-p 'rec-explore-stop-p))
    (let* ((local (eq table :local))
           (p-guarded (getf pred-hooks :guarded-native))
           (p-now (getf pred-hooks :pred-now))
           (p-slot (getf pred-hooks :pred-slot))
           (p-done (getf pred-hooks :carried-done))
           (p-sync (getf pred-hooks :carried-sync))
           (p-cwidth (getf pred-hooks :carried-width))
           (p-abits (or (getf pred-hooks :addr-bits) 32))
           (args (if local '(inst mem pc) '(pc)))
           (decl (if local `(declare (type u32 inst pc) (type ,*lcode-mem-type* mem)) '(declare (type u64 pc))))
           (base-pc (cond (mode '(rec-key-pc pc))
                          ((and (not local) p-cwidth) `(ldb (byte ,p-abits 0) pc))
                          (t 'pc)))
           (at (lambda (k) (if local `(logand (+ pc (* ,ib ,k)) +lcode-addr-mask+) `(wrap 64 (+ ,base-pc (* ,ib ,k))))))
           (word (lambda (a) (if local `(,fetch mem ,a) `(,fetch ,a))))
           (dv (rec-devirt-plan devirt local explore))
           (dv-exit (and (fifth dv) (intern (format nil "~A-DEVIRT-EXIT" (symbol-name translate)) :rec)))
           (compile (and (not explore) (intern (format nil "~A-COMPILE" (symbol-name translate)) :rec)))
           (commit (and (not explore) (intern (format nil "~A-COMMIT" (symbol-name translate)) :rec)))
           (lookup-as (and (not explore) (not local) keyed (intern (format nil "~A-AS" (symbol-name lookup)) :rec)))
           ;; a kit that counts instructions runs each as its own plan: no idiom's loop, no diamond of two ways
           (heat (and (not explore) heat))
           (id-emit (and idiom (not local) (not explore) (not heat)
                         (intern (format nil "~A-TRY-EMIT" (symbol-name idiom)) :rec)))
           (tr-fn (and trace-info (not explore) (not local) (first trace-info)))
           (tr-link (if (and trace-info (not explore) (not local)) (second trace-info) 255))
           (tr-wt (if (and trace-info (not explore) (not local)) (third trace-info) 'u32))
           (fl-state (and flag-track (first flag-track)))
           (fl-entries (and flag-track (second flag-track)))
           (fl-words (and flag-track (third flag-track)))
           (fl-pcs (and flag-track (fourth flag-track)))
           (fl-skip (and flag-track (fifth flag-track)))
           (fb-match (and flag-branch (not explore) (not local) (getf flag-branch :match-pair)))
           (fb-count (and flag-branch (not explore) (not local) (getf flag-branch :count-pair)))
           (fb-emit (and flag-branch (not explore) (not local) (getf flag-branch :emit-pair)))
           (flush-tcold (intern (format nil "~A-FLUSH-TCOLD" (symbol-name prefix)) :rec))
           (try-nat (lambda (pc-arg idx-arg insn-arg step-arg emit-p)
                      (let ((nform `(,native ,insn-arg ,emit-p))
                            (sform (and emit-stack `(,emit-stack ,pc-arg ,idx-arg ,insn-arg ,step-arg ,emit-p)))
                            (mform (and emit-mem `(,emit-mem ,pc-arg ,idx-arg ,insn-arg ,step-arg ,emit-p))))
                        (cond ((and sform mform)
                               (if stack-after-native `(or ,nform ,sform ,mform) `(or ,sform ,nform ,mform)))
                              (sform
                               (if stack-after-native `(or ,nform ,sform) `(or ,sform ,nform)))
                              (mform `(or ,nform ,mform))
                              (t nform))))))
      `(,@(when dv-exit
            `((defun ,dv-exit (target n cell)
                "the guarded call's direct exit, before the block's plain one (the section's header): the aliases
                 stored, npc compared with TARGET, pc TARGET and N run through placeholder CELL (repatched to its
                 own cell under rec-lock at commit); where npc differs the compare's jump lands after it"
                (declare (type u64 target) (type u32 n cell))
                (rec-flush-dirty)
                (rec-fp-restore-chain)
                (let ((other (rec-emit-pc-guard target)) (plain *rec-cell-now*))
                  (declare (type u32 other plain))
                  (setq *rec-npc-set* 0 *rec-cell-now* cell *rec-link-known* 1)
                  (rec-emit-end-exit target n t)
                  (setq *rec-dv-cell-imm* *rec-cell-imm*
                        *rec-npc-set* 1 *rec-cell-now* plain *rec-link-known* 0)
                  (rec-patch-rel32 other))
                nil)))
        (defun ,(if explore translate compile) ,args
          ,(if explore
               "translate the block at PC for the explorer"
               "compile the block at PC into thread-local *rec-code* without holding rec-lock")
          ,decl
          (,(rec-guest-name prefix "STEP-ENTRIES"))
          (,begin)
          (rec-results-reset)
          ;; an ahead-of-time block (aot.lisp) returns at each exit: no link cells in an object
          (setq *rec-chain* ,(if chain '(if (= *rec-aot* 1) 0 1) 0) *rec-cell-per-inst* ,(if (and chain local) 1 0)
                *rec-link-probe* ,(if (and chain probe (not (rec-i386-p))) 1 0)
                *rec-probe-room* 0
                *rec-link-ways* ,(if (and chain (not (rec-i386-p))) '(if (= *rec-aot* 1) 1 2) 1)
                *rec-space-cold-on* ,(if (and local (not (rec-i386-p))) 1 0)
                *rec-chain-guard* ,guard
                *rec-link-ctx-off* ,link-ctx
                *rec-step-pos* ,(if step-pos 1 0)
                *rec-call-hook-on* ,(if call-hook
                                        (if call-hook-if `(if ,call-hook-if 1 0) 1)
                                        0)
                *rec-call-hook* ,(if call-hook
                                     (if call-hook-if
                                         `(if ,call-hook-if (entry-address ,call-hook) 0)
                                         `(entry-address ,call-hook))
                                     0)
                *rec-blk-key-hi* ,(if mode `(logxor pc ,base-pc) 0)
                *rec-blk-key-past* ,(if mode-past 1 0)
                *rec-blk-inline-flush* 0 *rec-blk-cfg-epoch0* *rec-cfg-epoch* *rec-reg-secondary* 0)
          ,@(when (and kept compile)
              `((when (rec-kept-take pc ,kept) (return-from ,compile nil))))
          ,@(when p-cwidth
              `((setq ,p-now (ldb (byte ,p-cwidth ,p-abits) pc)
                      ,p-slot ,p-now)))
          (let ((n 0) (first-hook 0) (end nil) (end-branch 0)
                (reg-on 0) (reg-br 0) (reg-join 0) (reg-skip 0) (reg-else 0) (reg-taken 0)
                ,@(when fb-match '((fb-ok 0)))
                ,@(when flag-track '((fl-exn 0) (fl-ext0 0) (fl-ext1 0)))
                ,@(when tr-fn `((tr-on 0) (tr-hops 0) (tr-cur ,(if local 'pc base-pc)) (tr-end-pc 0)))
                ,@(when dv '((dvk 0) (dvt 0) (dvw 0))))
            (declare (type u32 n reg-br reg-join reg-skip reg-else) (type u8 first-hook end-branch reg-on ,@(when fb-match '(fb-ok))) (type u64 reg-taken)
                     (ignorable end-branch reg-on reg-br reg-join reg-skip reg-else reg-taken)
                     ,@(when flag-track '((type u8 fl-exn) (type u64 fl-ext0 fl-ext1) (ignorable fl-exn fl-ext0 fl-ext1)))
                     ,@(when tr-fn '((type u8 tr-on tr-hops) (type u64 tr-cur tr-end-pc)))
                     ,@(when dv '((type u8 dvk dvw) (type u64 dvt))))
            ;; pass 1: the block's extent and its register uses
            (dotimes (g *rec-gprs-held*) (setf (aref *rec-uses* g) 0 (aref *rec-gpr-first* g) 0))
            (setq *rec-temps-max* 0 *rec-blk-feats* 0 *rec-blk-start-pc* ,(if local 'pc base-pc)
                  *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0)
            (rec-vbegin-block)
            ;; the devirtualisation fold over the same instructions: the decision at the last one, its target
            ,@(when dv `((setq *rec-fold-no-sample* *rec-prelink-defer*)
                         (,(first dv))))
            (loop
              (when (or end (>= n +rec-max-insns+)) (return))
              (let* ((cpc ,(if tr-fn 'tr-cur (funcall at 'n)))
                     (insn ,(funcall word 'cpc)))
                (when (and (= n 0) (,hook insn))
                  (setq first-hook 1))
                (if (and (> n 0) (,hook insn))
                    ;; a hook starts its own block; clear any exit targets left by an earlier folded hop
                    (setq end t end-branch 0
                          *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0)
                    (progn
                      (setq *rec-insn-pc* cpc end-branch 0
                            *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0)
                      ,@(when tr-fn
                          '((setf (aref *rec-tr-pc* n) cpc
                                  (aref *rec-tr-word* n) (the u64 insn)
                                  (aref *rec-tr-kind* n) 0)))
                      ,@(when id-emit '((when (< n 8) (setf (aref *rjid-words* n) insn))))
                      ,(if p-guarded
                           `(progn
                              (unless (,p-guarded *rec-insn-pc* insn nil)
                                (rec-note-feat +rec-feat-fallback+))
                              ,@(when dv
                                  `((setq dvk (,(second dv) insn *rec-insn-pc*) dvt (if (= dvk 0) 0 ,(third dv)))))
                              (setq end (,ends insn) end-branch (if end 1 0)))
                           `(let ((nat-ok ,(funcall try-nat '*rec-insn-pc* 'n 'insn 0 nil)))
                              (unless nat-ok
                                (rec-note-feat +rec-feat-fallback+))
                              ,@(when dv
                                  `((setq dvk (,(second dv) insn *rec-insn-pc*) dvt (if (= dvk 0) 0 ,(third dv)))))
                              (setq end (,ends insn) end-branch (if end 1 0))
                              ,@(when tr-fn
                                  `((let ((nxt (wrap 64 (+ cpc ,ib))))
                                      (declare (type u64 nxt))
                                      (setq n (+ n 1))
                                      (if (and end nat-ok (= *rec-aot* 0) (= first-hook 0)
                                               (rec-link-pc-only-p) (not (rec-prefix-exit-p))
                                               (= *rec-exit-ntargets* 1) (< tr-hops 16)
                                               (< n (- +rec-max-insns+ 1)))
                                          (let ((tk (,tr-fn insn))
                                                (tgt *rec-exit-target0*)
                                                (pg0 (ash *rec-blk-start-pc* -12)))
                                            (declare (type u8 tk) (type u64 tgt pg0))
                                            (cond
                                              ;; Same-page unconditional direct jump folding
                                              ((and (= tk 1) (= (ash tgt -12) pg0) (= (ash cpc -12) pg0)
                                                    (/= tgt *rec-blk-start-pc*) (/= tgt cpc)
                                                    ,@(when stop-p `((not (,stop-p tgt)))))
                                               (setf (aref *rec-tr-kind* (- n 1)) 1)
                                               (setq tr-cur tgt end nil end-branch 0 tr-on 1 tr-hops (+ tr-hops 1)
                                                     *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0))
                                              ;; Same-page leaf direct call (BL .. RET) inlining
                                              ,@(when (< tr-link 64)
                                                  `(((and (= tk 2) (= (ash tgt -12) pg0)
                                                          (= (ash nxt -12) pg0)
                                                          (/= tgt *rec-blk-start-pc*) (/= tgt cpc)
                                                          (< (+ n 2) +rec-max-insns+)
                                                          ,@(when stop-p `((not (,stop-p tgt)) (not (,stop-p nxt)))))
                                                     (let ((maxc (min 16 (- +rec-max-insns+ n 1)))
                                                           (clen 0) (cok 0) (ret-pc 0) (ret-w 0))
                                                       (declare (type u32 maxc clen) (type u8 cok) (type u64 ret-pc ret-w))
                                                       ;; Step 1: read-only structural scan for straight-line leaf ending in RET
                                                       (loop while (< clen maxc) do
                                                         (let* ((kpc (wrap 64 (+ tgt (* (the u64 clen) ,ib))))
                                                                (kw ,(funcall word 'kpc)))
                                                           (when (or (/= (ash kpc -12) pg0) (,hook kw)
                                                                     ,@(when stop-p `((,stop-p kpc))))
                                                             (return))
                                                           (when (= (,tr-fn kw) 3)
                                                             (setq cok 1 ret-pc kpc ret-w (the u64 kw))
                                                             (return))
                                                           (when (,ends kw) (return))
                                                           (setq clen (+ clen 1))))
                                                       ;; Step 2: verify all body insns are native and do not touch ABI :link GPR
                                                       (when (= cok 1)
                                                         (let ((tm0 *rec-temps-max*) (bf0 *rec-blk-feats*)
                                                               (l0 (aref *rec-uses* ,tr-link)) (gh (min *rec-gprs-held* 64)))
                                                           (declare (type u32 bf0 l0 gh) (type u8 tm0))
                                                           (dotimes (g gh)
                                                             (setf (aref *rec-tr-uses-snap* g) (aref *rec-uses* g)
                                                                   (aref *rec-tr-first-snap* g) (aref *rec-gpr-first* g)))
                                                           (dotimes (c clen)
                                                             (let* ((kpc (wrap 64 (+ tgt (* (the u64 c) ,ib))))
                                                                    (kw ,(funcall word 'kpc)))
                                                               (setq *rec-insn-pc* kpc)
                                                               (unless (and ,(funcall try-nat 'kpc '(+ n c) 'kw 0 nil)
                                                                            (= (aref *rec-uses* ,tr-link) l0))
                                                                 (setq cok 0) (return))))
                                                           (if (= cok 1)
                                                               (progn
                                                                 (setf (aref *rec-tr-kind* (- n 1)) 2)
                                                                 (dotimes (c clen)
                                                                   (let* ((kpc (wrap 64 (+ tgt (* (the u64 c) ,ib))))
                                                                          (kw ,(funcall word 'kpc)))
                                                                     (setf (aref *rec-tr-pc* (+ n c)) kpc
                                                                           (aref *rec-tr-word* (+ n c)) (the u64 kw)
                                                                           (aref *rec-tr-kind* (+ n c)) 0)))
                                                                 (setf (aref *rec-tr-pc* (+ n clen)) ret-pc
                                                                       (aref *rec-tr-word* (+ n clen)) ret-w
                                                                       (aref *rec-tr-kind* (+ n clen)) 1)
                                                                 (setq n (+ n clen 1) tr-cur nxt end nil end-branch 0 tr-on 1 tr-hops (+ tr-hops 1)
                                                                       *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0))
                                                               (progn
                                                                 (dotimes (g gh)
                                                                   (setf (aref *rec-uses* g) (aref *rec-tr-uses-snap* g)
                                                                         (aref *rec-gpr-first* g) (aref *rec-tr-first-snap* g)))
                                                                 (setq *rec-temps-max* tm0 *rec-blk-feats* bf0 tr-cur nxt)
                                                                 (rec-vmark-all-read)))))
                                                       (when (= cok 0) (setq tr-cur nxt))))))
                                              (t (setq tr-cur nxt))))
                                          (setq tr-cur nxt)))))))
                      ,@(when p-done `((,p-done insn 0)))
                      ,@(unless tr-fn '((setq n (+ n 1))))
                      ;; STOP-P (a guest's, of an address): no block holds the code there
                      ,@(when stop-p
                          `((when (and (not end) (,stop-p ,(if tr-fn 'tr-cur (funcall at 'n))))
                              (setq end t end-branch 0
                                    *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0))))
                      ;; a trace is known by its span, bytes of the page it starts in (*REC-TR-SPAN*): it ends where the
                      ;; code goes on into the next one
                      ,@(when tr-fn
                          `((when (and (not end) (= tr-on 1) (/= (ash tr-cur -12) (ash *rec-blk-start-pc* -12)))
                              (setq end t end-branch 0
                                    *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0))))
                      ;; Clean AOT zero-temp split boundary (bit 6 of +aot-mark+) for >64-word straight-line blocks
                      (when (and (not end) (= *rec-aot* 1) (rec-aot-split-p ,(if tr-fn 'tr-cur (funcall at 'n))))
                        (setq end t end-branch 0
                              *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0))))))
            ;; Invariant: *rec-exit-ntargets* may be nonzero after Pass 1 only when the final instruction ended the block.
            (when (and (= end-branch 0) (/= *rec-exit-ntargets* 0))
              (host-console-error 1)
              (host-write-string "rec: stale exit targets after non-branch end at ")
              (host-write-hex *rec-blk-start-pc* 8) (host-newline)
              (host-console-error 0)
              (host-exit-status 3))
            ,@(when tr-fn
                `((setq tr-end-pc tr-cur *rec-blk-trace* tr-on *rec-blk-tr-span* 0)
                  (when (and (= tr-on 1) (> n 0))
                    (let ((lo #xFFF) (hi 0))
                      (declare (type u32 lo hi))
                      (dotimes (k n)
                        (let ((off (the u32 (logand (aref *rec-tr-pc* k) #xFFF))))
                          (declare (type u32 off))
                          (when (< off lo) (setq lo off))
                          (when (> (+ off ,ib) hi) (setq hi (+ off ,ib)))))
                      (setq *rec-blk-tr-span* (logior lo (ash hi 12)))))))
            ,@(when flag-track
                `((setq fl-exn (if end (if (= end-branch 1) *rec-exit-ntargets* 0) 1)
                        fl-ext0 (if end (if (= end-branch 1) *rec-exit-target0* 0)
                                    ,(if tr-fn `(if (= tr-on 1) tr-end-pc ,(funcall at 'n)) (funcall at 'n)))
                        fl-ext1 (if end (if (= end-branch 1) *rec-exit-target1* 0) 0))))
            ;; Host-neutral forward-skip & two-way if/else/join diamond region probe (same 4 KiB page, span <= 64)
            ,@(when (and chain (not local) (not explore) (not heat) (not (rec-i386-p)) (not p-guarded) (not p-cwidth))
                `((when (and end (= end-branch 1) (= *rec-aot* 0) (= first-hook 0) (= *rec-blk-trace* 0) (rec-diamond-host-p) (rec-link-pc-only-p)
                             (not (rec-prefix-exit-p)) (= *rec-exit-ntargets* 2) (< n ,(- +rec-max-insns+ 2)))
                    (let* ((ft ,(funcall at 'n))
                           (t0 *rec-exit-target0*)
                           (t1 *rec-exit-target1*)
                           (tk (cond ((= t0 ft) t1) ((= t1 ft) t0) (t 0)))
                           (pg0 (ash *rec-blk-start-pc* -12)))
                      (declare (type u64 ft t0 t1 tk pg0))
                      (when (and (> tk ft) (< (wrap 32 ft) (wrap 32 tk))
                                 (= (ash tk -12) pg0)
                                 (= (logand (- tk ft) ,(1- ib)) 0))
                        (let ((sk (the u32 (ash (- tk ft) ,(- (integer-length (1- ib)))))))
                          (declare (type u32 sk))
                          (when (and (>= sk 1) (<= sk 8) (< (+ n sk) +rec-max-insns+))
                            (let ((seen-pre 0) (wf-pre 0) (ok 1) (el 0) (jm 0) (jend nil))
                              (declare (type u64 seen-pre wf-pre) (type u32 el jm) (type u8 ok))
                              (dotimes (g (min *rec-gprs-held* 64))
                                (let ((gf (aref *rec-gpr-first* g)))
                                  (declare (type u8 gf))
                                  (when (/= gf 0) (setq seen-pre (logior seen-pre (ash 1 g))))
                                  (when (= gf 2) (setq wf-pre (logior wf-pre (ash 1 g))))))
                              ;; Probe Arm [n .. n + sk - 1]: pure-native straight-line; last insn may be pure B Join (two-way if/else/join)
                              (dotimes (a sk)
                                (let* ((idx (+ n a))
                                       (apc ,(funcall at 'idx))
                                       (ainsn ,(funcall word 'apc)))
                                  (declare (type u32 idx))
                                  (when (or (/= (ash apc -12) pg0) (,hook ainsn)
                                            ,@(when stop-p `((,stop-p apc))))
                                    (setq ok 0) (return))
                                  (setq *rec-insn-pc* apc *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0)
                                  (unless ,(funcall try-nat 'apc 'idx 'ainsn 0 nil)
                                    (setq ok 0) (return))
                                  (when (,ends ainsn)
                                    ,(if tr-fn
                                         `(if (and (= (+ a 1) sk) (= (,tr-fn ainsn) 1) (= *rec-exit-ntargets* 1))
                                              (let ((jpc0 *rec-exit-target0*))
                                                (declare (type u64 jpc0))
                                                (if (and (> jpc0 tk) (< (wrap 32 tk) (wrap 32 jpc0))
                                                         (= (ash jpc0 -12) pg0)
                                                         (= (logand (- jpc0 tk) ,(1- ib)) 0))
                                                    (let ((ec (the u32 (ash (- jpc0 tk) ,(- (integer-length (1- ib)))))))
                                                      (declare (type u32 ec))
                                                      (if (and (>= ec 1) (<= ec 8) (< (+ n sk ec) +rec-max-insns+))
                                                          (setq el ec)
                                                          (progn (setq ok 0) (return))))
                                                    (progn (setq ok 0) (return))))
                                              (progn (setq ok 0) (return)))
                                         '(progn (setq ok 0) (return))))))
                              ;; Probe Else [n + sk .. n + sk + el - 1] (when two-way if/else/join)
                              (when (and (= ok 1) (> el 0))
                                (dotimes (e el)
                                  (let* ((idx (+ n sk e))
                                         (epc ,(funcall at 'idx))
                                         (einsn ,(funcall word 'epc)))
                                    (declare (type u32 idx))
                                    (when (or (/= (ash epc -12) pg0) (,hook einsn) (,ends einsn)
                                              ,@(when stop-p `((,stop-p epc))))
                                      (setq ok 0) (return))
                                    (setq *rec-insn-pc* epc)
                                    (unless ,(funcall try-nat 'epc 'idx 'einsn 0 nil)
                                      (setq ok 0) (return)))))
                              ;; Probe Join [n + sk + el .. n + sk + el + jm - 1]: 1..8 pure-native insns, no hooks
                              (when (= ok 1)
                                (loop while (and (not jend) (< jm 8) (< (+ n sk el jm) +rec-max-insns+)) do
                                  (let* ((idx (+ n sk el jm))
                                         (jpc ,(funcall at 'idx))
                                         (jinsn ,(funcall word 'jpc)))
                                    (declare (type u32 idx))
                                    (when (or (/= (ash jpc -12) pg0) (,hook jinsn)
                                              ,@(when stop-p `((,stop-p jpc))))
                                      (return))
                                    (setq *rec-insn-pc* jpc)
                                    (unless ,(funcall try-nat 'jpc 'idx 'jinsn 0 nil)
                                      (setq ok 0) (return))
                                    (setq jend (,ends jinsn)
                                          jm (+ jm 1)))))
                              (if (and (= ok 1) (>= jm 1))
                                  (progn
                                    ;; Any GPR first-written only in Arm/Else/Join must be read-first (not write-first)
                                    (dotimes (g (min *rec-gprs-held* 64))
                                      (when (and (= (aref *rec-gpr-first* g) 2) (not (logbitp g wf-pre)))
                                        (setf (aref *rec-gpr-first* g) 1)))
                                    (rec-vmark-all-read)
                                    (setq reg-on 1 reg-br n reg-skip sk reg-else el reg-join (+ n sk el) reg-taken tk
                                          n (+ n sk el jm)))
                                  (progn
                                    (dotimes (g (min *rec-gprs-held* 64))
                                      (setf (aref *rec-gpr-first* g)
                                            (cond ((not (logbitp g seen-pre)) 0)
                                                  ((logbitp g wf-pre) 2)
                                                  (t 1))))
                                    (rec-vmark-all-read)))))))))))
            ,@(when fb-match
                `((when (and (= *rec-aot* 0) (= first-hook 0)
                             (or (= reg-on 1) (and end (= end-branch 1))))
                    (let ((fb-n (if (= reg-on 1) reg-br n)))
                      (declare (type u32 fb-n))
                      (when (>= fb-n 2)
                        (let* ((pi (- fb-n 2)) (bi (- fb-n 1))
                               (ppc ,(if tr-fn `(if (= tr-on 1) (aref *rec-tr-pc* pi) ,(funcall at 'pi)) (funcall at 'pi)))
                               (pw ,(if tr-fn `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* pi)) ,(funcall word 'ppc)) (funcall word 'ppc)))
                               (ptk ,(if tr-fn '(if (= tr-on 1) (aref *rec-tr-kind* pi) 0) 0))
                               (bpc ,(if tr-fn `(if (= tr-on 1) (aref *rec-tr-pc* bi) ,(funcall at 'bi)) (funcall at 'bi)))
                               (bw ,(if tr-fn `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* bi)) ,(funcall word 'bpc)) (funcall word 'bpc)))
                               (btk ,(if tr-fn '(if (= tr-on 1) (aref *rec-tr-kind* bi) 0) 0)))
                          (declare (type u32 pi bi) (type u8 ptk btk) (ignorable ptk btk))
                          (when (and (= ptk 0) (= btk 0) (= (,fb-match pw ppc bw bpc) 1))
                            (setq fb-ok 1)
                            (,fb-count pw))))))))
            ,@(when flag-track
                `((when (= *rec-aot* 0)
                    (let ((fl-n (if (= reg-on 1) reg-br n)))
                      (declare (type u32 fl-n))
                      (rec-track-clear)
                      ,@(loop for (sl st-sl mk st-mk) in fl-entries
                              for idx from 0
                              collect `(progn
                                         (rec-track-add (slot-offset ,fl-state ,st-sl) ,mk ,st-mk)
                                         (setf (aref *rec-fields-exit-live* ,idx) ,mk)))
                      (dotimes (k fl-n)
                        (let* ((kpc ,(if tr-fn `(if (= tr-on 1) (aref *rec-tr-pc* k) ,(funcall at 'k)) (funcall at 'k)))
                               (kw ,(if tr-fn `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* k)) ,(funcall word 'kpc))
                                        (funcall word 'kpc)))
                               (ks ,(if tr-fn '(if (and (= tr-on 1) (= (aref *rec-tr-kind* k) 1)) 1 0) 0)))
                          (declare (type u8 ks))
                          (setf (aref ,fl-pcs k) kpc
                                (aref ,fl-words k) kw
                                (aref ,fl-skip k) ks)))
                      ,@(when (and (not local) (not keyed) (not explore) (not step-pos) (eql guard -1)
                                   (eql (getf (find-control (first flag-track)) :delay 0) 0))
                          (let ((cfg-query (rec-guest-name prefix "CFG-LIVENESS-QUERY"))
                                (call-p (rec-guest-name prefix "CALL-P")))
                            `((setq *rec-blk-cfg-dep-n* 0 *rec-blk-cfg-epoch0* *rec-cfg-epoch*)
                              (when (and (= *rec-cfg-liveness* 1) (= *rec-gone-all* 0) (= first-hook 0)
                                         (rec-link-pc-only-p) (> fl-n 0)
                                         (/= (logand *rec-blk-feats* +rec-feat-flag-write+) 0)
                                         (or (= fl-exn 1) (= fl-exn 2))
                                         (not (and end (,call-p (aref ,fl-words (- fl-n 1)))))
                                         ,@(when no-chain `((not (and end (,no-chain (aref ,fl-words (- fl-n 1))))))))
                                (let ((cfg-mode (if (= *rec-blk-key-hi* 0) 0 (the u32 (ash *rec-blk-key-hi* -32))))
                                      (s-rpc *rec-cfg-root-pc*)
                                      (dep-n 0) (dep-ok 1) (any-less 0))
                                  (declare (type u32 cfg-mode) (type u64 s-rpc) (type u8 dep-n dep-ok any-less))
                                  (setq *rec-cfg-root-pc* *rec-blk-start-pc*)
                                  (dotimes (s *rec-track-n*) (setf (aref *rec-fields-exit-live* s) 0))
                                  (dotimes (ti fl-exn)
                                    (let ((all-live 1))
                                      (declare (type u8 all-live))
                                      (dotimes (s *rec-track-n*)
                                        (when (/= (aref *rec-fields-exit-live* s) (aref *rec-track-masks* s))
                                          (setq all-live 0)))
                                      (when (= all-live 1) (return)))
                                    (let ((tpc (if (= ti 0) fl-ext0 fl-ext1)))
                                      (declare (type u64 tpc))
                                      (,cfg-query tpc cfg-mode (rec-fm-active-p))
                                      (dotimes (s *rec-track-n*)
                                        (setf (aref *rec-fields-exit-live* s)
                                              (logior (aref *rec-fields-exit-live* s) (aref *rec-cfg-out-live* s))))
                                      (dotimes (k *rec-cfg-out-pgn*)
                                        (let ((pg (aref *rec-cfg-out-pg* k)) (found 0))
                                          (declare (type u64 pg) (type u8 found))
                                          (dotimes (j dep-n)
                                            (when (= (aref *rec-blk-cfg-dep-pg* j) pg)
                                              (setq found 1) (return)))
                                          (when (= found 0)
                                            (if (< dep-n +rec-cfg-max-pages+)
                                                (progn (setf (aref *rec-blk-cfg-dep-pg* dep-n) pg)
                                                       (setq dep-n (+ dep-n 1)))
                                                (setq dep-ok 0)))))))
                                  (setq *rec-cfg-root-pc* s-rpc)
                                  (when (= dep-ok 0)
                                    (dotimes (s *rec-track-n*)
                                      (setf (aref *rec-fields-exit-live* s) (aref *rec-track-masks* s))))
                                  (dotimes (s *rec-track-n*)
                                    (when (/= (aref *rec-fields-exit-live* s) (aref *rec-track-masks* s))
                                      (setq any-less 1)))
                                  ;; Mid-block SMC (e.g. cmp; str [S]; dc; ic ivau [S]; isb; b.cond S) stays sound across
                                  ;; same-page and cross-page successors: any icache invalidation (native defcall or
                                  ;; fallback) fences backward flag liveness before it and exits the running block when
                                  ;; rec-code-line-gone hits rec-dep-hits-p for any page recorded in *rec-blk-cfg-dep-pg*.
                                  (when (= any-less 1)
                                    (setq *rec-blk-cfg-dep-n* dep-n)))))))
                      ,@(when fb-match
                          `((when (= fb-ok 1)
                              (setf (aref ,fl-skip (- fl-n 1)) 1))))
                      (rec-fields-backward fl-n (aref *rec-fields-exit-live* 0))
                      (rec-dead-clear)))))
            (rec-choose-hot)
            ;; a block whose first pass ended at a branch may end in an exit with the table probe: room for its
            ;; call, and its stub written while *rec-code* is free
            (when (= *rec-link-probe* 1)
              (setq *rec-probe-room* (if end 1 0))
              (if (= (host-rec-shared-tls) 1)
                  ,(if local '(rec-lcode-probe-stub-ensure-locked) '(rec-probe-stub-ensure-locked))
                  ,(if local '(rec-lcode-probe-stub-ensure) '(rec-probe-stub-ensure))))
            ,@(when p-cwidth
                `((setq ,p-now (ldb (byte ,p-cwidth ,p-abits) pc)
                        ,p-slot ,p-now)))
            ;; pass 2: the code, ending the block before an instruction
            ;; that might not fit (rec-room-p)
            (when (= *rec-aot* 1)
              (setq *rec-aot-block-n* n *rec-aot-fused* 0)
              (rec-aot-fp-reset-local))
            (setq *rec-blk-start-pc* ,(if local 'pc base-pc) *rec-loop-body* 0)
            (let ((entry 0) (mask 0) (i 0) (bnat 0) (bfall 0))
              (declare (type u64 mask) (type u32 entry i bnat bfall))
              (let ((taken-jmp 0) (d0 0) (vd0 0) (fp0 0) (reg-ok 0) (end-limit (if (= reg-on 1) reg-br n))
                    ,@(when flag-track '((fl-try 0))))
                (declare (type u32 taken-jmp vd0 fp0 end-limit) (type u64 d0) (type u8 reg-ok ,@(when flag-track '(fl-try)))
                         (ignorable taken-jmp d0 vd0 fp0 reg-ok))
              ,@(when heat '((when (= *rec-aot* 0) (rec-heat-begin (host-rec-shared-tls)))))
              (loop
                (setq *rec-vdirty* 0 *rec-blk-idiom* 0
                      entry (rec-emit-prologue) mask 0 i 0 bnat 0 bfall 0)
                ,@(when entry-guard
                    ;; instructions that invariant guest bits may forbid: asked once per guard, for the whole block
                    (loop for (pred off mask exp) in entry-guard
                          collect `(dotimes (k n)
                                     (when (= (,pred ,(if tr-fn
                                                          `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* k))
                                                               ,(funcall word (funcall at 'k)))
                                                          (funcall word (funcall at 'k))))
                                              1)
                                       (rec-entry-guard ,off ,mask ,exp)
                                       (return)))))
                ,@(when mode
                    `((when (and (= *rec-mode-check* 1) (= *rec-aot* 0) (= (ash ,base-pc -32) 0))
                        (rec-emit-fallback ,base-pc 0 (ash *rec-blk-key-hi* -32) (entry-address ,mode)))))
                ,@(when heat
                    `((when (= *rec-aot* 0)
                        (rec-emit-fallback ,(if local 'pc base-pc) 0 *rec-heat-id* (entry-address ,(first heat))))))
                ,@(when id-emit `((when (and (= *rec-blk-trace* 0) (,id-emit ,(if mode base-pc 'pc) n))
                                    (setq *rec-blk-idiom* 1))))
                (loop
                  (when (or (>= i end-limit) (and (> i 0) (not (rec-room-p)))) (return))
                  (let* ((at ,(if tr-fn `(if (= tr-on 1) (aref *rec-tr-pc* i) ,(funcall at 'i)) (funcall at 'i)))
                         (insn ,(if tr-fn `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* i)) ,(funcall word 'at)) (funcall word 'at)))
                         (tk ,(if tr-fn '(if (= tr-on 1) (aref *rec-tr-kind* i) 0) 0)))
                    (declare (type u8 tk) (ignorable tk))
                    ,@(when explore '((rec-explore-mark i)))
                    (rec-begin-insn)
                    (setq *rec-insn-pc* at *rec-insn-index* i *rec-insn-word* insn)
                    (unless (= tk 1)
                      (rec-fm-mark i *rec-pos* at))
                    (when (and (= *rec-aot* 1) (< i 64)) (setf (aref *rec-aot-ipos* i) *rec-pos*))
                    (when (= *rec-aot* 1)
                      (setq *rec-aot-fused* 0)
                      (rec-aot-pre-insn insn))
                    (setq *rec-native-before* (logcount mask))
                    ,@(when flag-track
                        `((if (and (= *rec-aot* 0) (< i +rec-max-insns+))
                              (progn
                                (dotimes (s *rec-track-n*)
                                  (setf (aref *rec-dead-fields-v* s)
                                        (aref *rec-dead-fields-at-v* (+ (* s ,+rec-max-insns+) i))))
                                (setq *rec-dead-fields* (aref *rec-dead-fields-at* i)))
                              (rec-dead-clear))))
                    ,@(when heat '((setq *rec-heat-price* (if (= tk 1) 1 0)))) ; a jump the trace took away is free
                    ;; block.lisp's counts are the address guest's (the PPU's
                    ;; summary line); a local table counts its runs (lcode-count-run)
                    ;; an ahead-of-time block writes some instructions itself (rec-aot-own-p), through the fallback
                    (if (= tk 1)
                        ,(if local
                             '(progn (rec-vknown-pass) (setq mask (logior mask (ash 1 i))))
                             '(setq bnat (+ bnat 1) mask (logior mask (ash 1 i))))
                        ,(let ((emit-one
                                `(if (and (not (and (= *rec-aot* 1) (rec-aot-own-p insn)))
                                          ,(if p-guarded
                                               `(,p-guarded at insn t)
                                               (funcall try-nat 'at 'i 'insn `(,step-address insn) t)))
                                     (progn
                                       ,(if local
                                            '(setq mask (logior mask (ash 1 i)))
                                            '(setq bnat (+ bnat 1) mask (logior mask (ash 1 i))))
                                       ,@(when tr-fn
                                           '((when (= tk 2)
                                               (setq *rec-npc-set* 0 *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0))))
                                       ,@(when p-done `((,p-done insn 0))))
                                     (progn (rec-fm-pop)
                                            ,@(when flag-track '((rec-dead-clear)))
                                            ,@(when p-sync `((,p-sync)))
                                            (rec-emit-fallback at i insn (,step-address insn))
                                            ,@(unless local '((setq bfall (+ bfall 1))))
                                            ,@(when p-done `((,p-done insn 1)))))))
                           (if fb-emit
                               `(if (and (= fb-ok 1) (= *rec-aot* 0) (= *rec-blk-idiom* 0) (= i (- end-limit 2))
                                         (let* ((bi (+ i 1))
                                                (bat ,(if tr-fn `(if (= tr-on 1) (aref *rec-tr-pc* bi) ,(funcall at 'bi)) (funcall at 'bi)))
                                                (bw ,(if tr-fn `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* bi)) ,(funcall word 'bat)) (funcall word 'bat))))
                                           (declare (type u32 bi))
                                           (= (,fb-match insn at bw bat) 1))
                                         (let* ((bi (+ i 1))
                                                (bat ,(if tr-fn `(if (= tr-on 1) (aref *rec-tr-pc* bi) ,(funcall at 'bi)) (funcall at 'bi)))
                                                (bw ,(if tr-fn `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* bi)) ,(funcall word 'bat)) (funcall word 'bat)))
                                                (dm ,(if flag-track
                                                         `(let ((d 0))
                                                            (declare (type u32 d))
                                                            (dotimes (s *rec-track-n* d)
                                                              (when (= (aref *rec-track-offs* s) *rec-fb-slot-off*)
                                                                (setq d (aref *rec-dead-fields-at-v* (+ (* s ,+rec-max-insns+) i)))
                                                                (return d))))
                                                         0)))
                                           (declare (type u32 bi dm))
                                           (with-rec-undo (progn) (,fb-emit insn at bw bat dm))))
                                    (let* ((bi (+ i 1))
                                           (bat ,(if tr-fn `(if (= tr-on 1) (aref *rec-tr-pc* bi) ,(funcall at 'bi)) (funcall at 'bi)))
                                           (bw ,(if tr-fn `(if (= tr-on 1) (the ,tr-wt (aref *rec-tr-word* bi)) ,(funcall word 'bat)) (funcall word 'bat))))
                                      (declare (type u32 bi))
                                      (rec-fm-quiet)
                                      (setq bnat (+ bnat 2)
                                            mask (logior mask (ash 1 i) (ash 1 bi)))
                                      ,@(when heat `((,(second heat) i insn 1)))
                                      (setq i bi insn bw)
                                      (setq *rec-insn-pc* bat *rec-insn-index* bi *rec-insn-word* bw))
                                    (progn
                                      ,@(when flag-track
                                          '((when (and (= fb-ok 1) (= i (- end-limit 2)))
                                              (rec-dead-clear))))
                                      ,emit-one))
                               emit-one)))
                    ,@(when flag-track '((rec-dead-clear)))
                    ,@(when heat `((,(second heat) i insn (if (logbitp i mask) 1 0))))
                    (when (= *rec-aot* 1)
                      (rec-aot-post-insn insn)
                      (when (> *rec-aot-fused* 0)
                        (setq i (+ i *rec-aot-fused*) *rec-aot-fused* 0))))
                  (setq i (+ i 1)))
                ,(if flag-track
                     `(if (and (= fl-try 0) (= *rec-aot* 0) (< i end-limit)
                               (let ((any 0))
                                 (declare (type u8 any))
                                 (dotimes (s *rec-track-n*)
                                   (dotimes (k i)
                                     (when (/= (aref *rec-dead-fields-at-v* (+ (* s ,+rec-max-insns+) k)) 0)
                                       (setq any 1))))
                                 (= any 1)))
                          ;; Early buffer truncation: re-emit once with all tracked flags live so the truncated exit is exact
                          (progn
                            (dotimes (s *rec-track-n*)
                              (dotimes (k end-limit)
                                (setf (aref *rec-dead-fields-at-v* (+ (* s ,+rec-max-insns+) k)) 0)))
                            (dotimes (k end-limit) (setf (aref *rec-dead-fields-at* k) 0))
                            ,@(when fb-match '((setq fb-ok 0)))
                            (setq fl-try 1 *rec-blk-cfg-dep-n* 0))
                          (return))
                     '(return)))
              (when (and (= *rec-aot* 1) (= *rec-aot-ended* 0))
                (rec-aot-fp-flush-local))
              ,@(when (and chain (not local) (not explore) (not (rec-i386-p)) (not p-guarded) (not p-cwidth))
                  `((when (and (= reg-on 1) (= i reg-br) (= *rec-npc-set* 1) (= *rec-exit-ntargets* 2)
                               (or (= *rec-exit-target0* reg-taken) (= *rec-exit-target1* reg-taken))
                               (rec-room-p) (< *rec-pos* (ash *rec-code-limit* -1)))
                      (rec-vc-barrier)
                      (setq *rec-npc-set* 0 *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0
                            taken-jmp (if (or (= *rec-fused-mode* 1) (= *rec-fused-mode* 4))
                                          (let ((p (rec-emit-fused-jcc (if (= reg-taken *rec-fused-taken*) 0 1))))
                                            (declare (type u32 p))
                                            (setq *rec-fused-mode* 0)
                                            p)
                                          (rec-emit-npc-ge-u32 (wrap 32 reg-taken)))
                            d0 *rec-dirty* vd0 *rec-vdirty* fp0 *rec-fp-cur-word*
                            reg-ok 1)
                      ;; Emit Arm [reg-br .. reg-br + reg-skip - 1] then Join [reg-join .. n - 1] on fall-through path
                      (let ((arm-end (+ reg-br reg-skip)) (ft-i reg-br))
                        (declare (type u32 arm-end ft-i))
                        (loop while (< i arm-end) do
                          (let* ((at ,(funcall at 'i)) (insn ,(funcall word 'at)))
                            (rec-begin-insn)
                            (setq *rec-insn-pc* at *rec-insn-index* ft-i *rec-insn-word* insn
                                  *rec-native-before* (logcount mask))
                            (if (and (> reg-else 0) (= (+ i 1) arm-end))
                                (setq bnat (+ bnat 1) mask (logior mask (ash 1 i)))
                                (progn
                                  (rec-fm-mark ft-i *rec-pos* at)
                                  (if ,(funcall try-nat 'at 'ft-i 'insn `(,step-address insn) t)
                                      (setq bnat (+ bnat 1) mask (logior mask (ash 1 i)))
                                      (progn (rec-fm-pop)
                                             (rec-emit-fallback at ft-i insn (,step-address insn))
                                             (setq bfall (+ bfall 1)))))))
                          (setq i (+ i 1) ft-i (+ ft-i 1)))
                        (setq i reg-join)
                        (loop while (< i n) do
                          (let* ((at ,(funcall at 'i)) (insn ,(funcall word 'at)))
                            (rec-begin-insn)
                            (setq *rec-insn-pc* at *rec-insn-index* ft-i *rec-insn-word* insn
                                  *rec-native-before* (logcount mask))
                            (rec-fm-mark ft-i *rec-pos* at)
                            (if ,(funcall try-nat 'at 'ft-i 'insn `(,step-address insn) t)
                                (setq bnat (+ bnat 1) mask (logior mask (ash 1 i)))
                                (progn (rec-fm-pop)
                                       (rec-emit-fallback at ft-i insn (,step-address insn))
                                       (setq bfall (+ bfall 1)))))
                          (setq i (+ i 1) ft-i (+ ft-i 1)))))))
              ,@(when p-sync `((,p-sync)))
              ,@(when dv '((setq dvw (if (= i n) 1 0))))
              ,@(when tr-fn '((when (= tr-on 1) (when (< i n) (setq tr-end-pc (aref *rec-tr-pc* i))))))
              (setq n i)
              ,@(let ((no-link (cond ((not (and chain no-chain)) nil)
                                     ;; every mode has the block past 32 bits (REC-KEY-IN-MODE), and its next one is of one
                                     (mode `(or (/= (ash ,base-pc -32) 0) (and (> n 0) (,no-chain *rec-insn-word*))))
                                     (t `(and (> n 0) (,no-chain *rec-insn-word*))))))
                  (if explore
                      `((rec-explore-mark n)
                        (let ((cell ,(if chain
                                         `(if ,no-link +code-full+ ,(if (rec-i386-p) '(rec-new-cell) '(rec-new-cell-pair)))
                                         0))
                              (npool *rec-npool*))
                          (declare (type u32 cell npool))
                          (setq *rec-cell-now* cell *rec-native-before* (logcount mask)
                                *rec-blk-hook* ,(if (and local no-probe-in)
                                                    `(if (and (> n 0) (,no-probe-in *rec-insn-word*)) 1 0)
                                                    'first-hook))
                          (rec-emit-end-exit ,(if tr-fn `(if (= tr-on 1) tr-end-pc ,(funcall at 'n)) (funcall at 'n)) n nil)
                          (,flush-tcold)
                          (rec-emit-end-tail)
                          ,@(when flag-track '((rec-track-clear)))
                          (rec-explore-block n entry mask npool)))
                      `((let ((need-cell ,(if chain
                                              (if local
                                                  `(if ,no-link 0 1)
                                                  `(if (or ,no-link (= *rec-aot* 1)) 0 1))
                                              0)))
                          (declare (type u8 need-cell))
                          (setq *rec-blk-need-cell* need-cell
                                *rec-blk-hook* ,(if (and local no-probe-in)
                                                    `(if (and (> n 0) (,no-probe-in *rec-insn-word*)) 1 0)
                                                    'first-hook)
                                *rec-cell-now* ,(if chain '(if (= need-cell 1) 0 +code-full+) 0)
                                *rec-native-before* (logcount mask))
                          ;; Only a complete straight-line block ending in the native branch we analysed.
                          ;; Trace extension can splice instructions the fold did not see.
                          ,@(when dv
                              `((when (and (= reg-ok 0) (/= dvk 0) (= dvw 1) (> n 0) (logbitp (- n 1) mask)
                                           (= *rec-npc-set* 1) (= *rec-aot-frame* 0) (rec-room-p)
                                           (dv-exit-context-p ,(if tr-fn 'tr-on 0) first-hook ,(if p-guarded 1 0)
                                                              *rec-exit-ntargets*))
                                  (cond ((= dvk 4)
                                         (when (dv-direct-p (rec-link-pc-only-p) ,(seventh dv))
                                           (rec-note-exit-1 dvt)
                                           (setq *rec-blk-image* ,(sixth dv))))
                                        ,@(when dv-exit
                                            `((t (,dv-exit dvt n (if (and (= *rec-chain* 1) (= need-cell 1))
                                                                     0 +code-full+))
                                                 (setq *rec-blk-devirt* 1))))))))
                          ;; each way of a diamond counts what it ran, and takes the block's whole length from what is
                          ;; left: a run that may go no further than its first block (REC-CHAIN-ROOM) has nothing left
                          (let ((ft-n (if (= reg-ok 1) (- n reg-else) n))
                                (tk-n (if (= reg-ok 1) (- n reg-skip) n)))
                            (declare (type u32 ft-n tk-n) (ignorable ft-n tk-n))
                            (when (= reg-ok 1)
                              (setq *rec-sl-reg* 1 *rec-sl-max-cost* (max ft-n tk-n)))
                            (rec-emit-end-exit ,(if tr-fn `(if (= tr-on 1) tr-end-pc ,(funcall at 'n)) (funcall at 'n)) ft-n nil n)
                            (when (= reg-ok 1)
                              (setq *rec-sl-reg* 0 *rec-sl-max-cost* 0)))
                          ,@(when (and chain (not local) (not (rec-i386-p)) (not p-guarded) (not p-cwidth))
                              `((when (= reg-ok 1)
                                  (let ((p-cimm *rec-cell-imm*) (p-known *rec-blk-known*)
                                        (p-exn *rec-blk-exit-n*) (p-ext0 *rec-blk-exit-t0*) (p-ext1 *rec-blk-exit-t1*)
                                        (p-djmp *rec-blk-direct-jmp*) (p-dmiss *rec-blk-direct-miss*) (p-dcmp *rec-blk-direct-cmp*)
                                        (ft-n (- n reg-else))
                                        (tn (- n reg-skip))
                                        (j (+ reg-br reg-skip)))
                                    (declare (type u32 p-cimm p-djmp p-dmiss p-dcmp ft-n tn j)
                                             (type u8 p-known p-exn) (type u64 p-ext0 p-ext1))
                                    (rec-patch-rel32 taken-jmp)
                                    (rec-seed-clear)
                                    (rec-clear-const-gpr)
                                    (rec-vc-invalidate-all)
                                    (setq *rec-dirty* d0 *rec-vdirty* vd0 *rec-fp-cur-word* fp0
                                          *rec-npc-set* 0 *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0
                                          *rec-link-known* 0 *rec-blk-known* 0 *rec-cell-imm* 0
                                          *rec-blk-direct-jmp* +code-full+ *rec-blk-direct-miss* 0 *rec-blk-direct-cmp* +code-full+
                                          *rec-reg-secondary* 1)
                                    (loop while (< j n) do
                                      (let* ((at ,(funcall at 'j)) (insn ,(funcall word 'at))
                                             (tj (- j reg-skip)))
                                        (declare (type u32 tj))
                                        (rec-begin-insn)
                                        (setq *rec-insn-pc* at *rec-insn-index* tj *rec-insn-word* insn
                                              *rec-native-before* tj)
                                        (rec-fm-mark tj *rec-pos* at)
                                        (if ,(funcall try-nat 'at 'tj 'insn `(,step-address insn) t)
                                            nil
                                            (progn (rec-fm-pop)
                                                   (rec-emit-fallback at tj insn (,step-address insn)))))
                                      (setq j (+ j 1)))
                                    (setq *rec-cell-now* (if (= need-cell 1) 0 +code-full+)
                                          *rec-native-before* (+ (logcount (logand mask (- (ash 1 reg-br) 1)))
                                                                 (- n (+ reg-br reg-skip)))
                                          *rec-sl-reg* 1 *rec-sl-max-cost* (max ft-n tn))
                                    (rec-emit-end-exit ,(funcall at 'n) tn nil n)
                                    (setq *rec-sl-reg* 0 *rec-sl-max-cost* 0
                                          *rec-reg-secondary* 0
                                          *rec-blk-region* 1
                                          *rec-reg-cell-imm* *rec-cell-imm*
                                          *rec-reg-exit-n* *rec-blk-exit-n*
                                          *rec-reg-exit-t0* *rec-blk-exit-t0*
                                          *rec-reg-exit-t1* *rec-blk-exit-t1*
                                          *rec-cell-imm* p-cimm *rec-blk-known* p-known
                                          *rec-blk-exit-n* p-exn *rec-blk-exit-t0* p-ext0 *rec-blk-exit-t1* p-ext1
                                          *rec-blk-direct-jmp* p-djmp *rec-blk-direct-miss* p-dmiss *rec-blk-direct-cmp* p-dcmp)))))
                          (,flush-tcold)
                          (rec-emit-end-tail)
                          ,@(when flag-track '((rec-track-clear)))
                          (setq *rec-blk-n* n *rec-blk-entry* entry *rec-blk-mask* mask
                                *rec-comp-native* bnat *rec-comp-fallback* bfall)
                          nil))))))))
        ,@(unless explore
            `((defun ,commit ,args
                "allocate link cells, repatch *rec-code*, and publish the compiled block under rec-lock -> slot"
                ,decl
                ,@(when kept '((rec-kept-note)))
                (let ((cell ,(if chain
                                 (if local
                                     `(if (= *rec-blk-need-cell* 1)
                                          ,(if (rec-i386-p)
                                               '(rec-new-cells +lcode-instances+)
                                               '(rec-new-cells (if (= *rec-blk-known* 1) +lcode-instances+ (* 2 +lcode-instances+))))
                                          +code-full+)
                                     `(if (= *rec-blk-need-cell* 1)
                                          ,(if (rec-i386-p)
                                               '(rec-new-cell)
                                               '(if (= *rec-blk-known* 1) (rec-new-cell) (rec-new-cell-pair)))
                                          +code-full+))
                                 0))
                      ,@(when dv-exit '((dv-cell +code-full+)))
                      ,@(when (and chain (not local) (not (rec-i386-p))) '((reg-cell +code-full+))))
                  (declare (type u32 cell ,@(when dv-exit '(dv-cell))
                                 ,@(when (and chain (not local) (not (rec-i386-p))) '(reg-cell))))
                  ,@(when (and chain (not (rec-i386-p)))
                      '((when (and (= *rec-blk-need-cell* 1)
                                   (or (= *rec-blk-known* 1) (= *rec-blk-dual-direct* 1)))
                          (setq *rec-cells-once* 1))))
                  ,@(when dv-exit
                      `((when (= *rec-blk-devirt* 1)
                          (when (and (= *rec-chain* 1) (= *rec-blk-need-cell* 1))
                            (setq dv-cell (rec-new-cell)
                                  *rec-cells-once* 1)))))
                  ,@(when dv `((,(fourth dv))))
                  (when (= *rec-blk-need-cell* 1)
                    (when (/= cell +code-full+)
                      (rec-cell-repatch cell)
                      ,@(when (or (not local) probe) '((host-code-link-probe-set cell *rec-exit-probes*))))
                    ,@(when dv-exit
                        '((when (and (= *rec-blk-devirt* 1) (= *rec-chain* 1) (/= dv-cell +code-full+))
                            (rec-cell-repatch-at *rec-dv-cell-imm* dv-cell))))
                    ,@(when (and chain (not local) (not (rec-i386-p)))
                        `((when (and (= *rec-blk-region* 1) (= *rec-chain* 1) (> *rec-reg-cell-imm* 0))
                            (setq reg-cell (rec-new-cell-pair))
                            (when (= reg-cell +code-full+)
                              (return-from ,commit +rec-no-room+))
                            (rec-cell-repatch-at *rec-reg-cell-imm* reg-cell)
                            (host-code-link-probe-set reg-cell *rec-exit-probes*)))))
                  ,@(when (and chain (not local) (not emit-mem) (not heat) (null *rec-gen-store-watch*))
                      '((when (and (= *rec-aot-cache-rec* 1) (= *rec-aot* 0) (= *rec-blk-region* 0)
                                   (= *rec-blk-trace* 0) (= *rec-blk-tr-span* 0) (rec-aot-cfg-deps-ok-p)
                                   (= *rec-blk-host-addr* 0) (= *rec-blk-place-n* 0) (= *rec-blk-guard* 0)
                                   (= *rec-comp-fallback* 0) (= *rec-tcold-n* 0)
                                   (= *rec-exit-probes* 0) (= *rec-space-cold-on* 0)
                                   (= *rec-blk-devirt* 0) (= *rec-blk-image* 0) (= *rec-blk-idiom* 0)
                                   (= *rec-blk-dual-direct* 0)
                                   (= *rec-call-hook-on* 0) (= *rec-mode-check* 0) (= *rec-blk-key-hi* 0)
                                   (rec-link-pc-only-p))
                          (rec-aot-cache-record pc *rec-blk-n* *rec-blk-entry* *rec-blk-mask*
                                                *rec-blk-hook* *rec-blk-need-cell* *rec-blk-known*
                                                *rec-blk-exit-n* *rec-blk-exit-t0* *rec-blk-exit-t1*
                                                *rec-cell-imm* *rec-blk-direct-jmp*
                                                *rec-blk-direct-miss* *rec-blk-direct-cmp*))))
                  (let ((slot ,(if local
                                   '(lcode-commit inst mem pc *rec-blk-n* *rec-blk-entry* *rec-blk-mask* cell *rec-blk-hook*)
                                   '(rec-commit-block pc *rec-blk-n* *rec-blk-entry* *rec-blk-mask* cell *rec-blk-hook*))))
                    (declare (type u32 slot))
                    ,@(when heat '((when (/= slot +rec-no-room+) (rec-heat-keep *rec-blk-n*))))
                    ,@(when mode
                        '((when (and (/= slot +rec-no-room+) (/= *rec-blk-key-hi* 0))
                            (rec-key-mode-seen (ash *rec-blk-key-hi* -32)))))
                    ,@(unless local
                        '((setq *rec-native* (+ *rec-native* *rec-comp-native*)
                                *rec-fallback* (+ *rec-fallback* *rec-comp-fallback*))))
                    ,@(when (and chain probe (not local))
                        `((when (and (/= slot +rec-no-room+) (= *rec-blk-need-cell* 1) (> *rec-blk-exit-n* 0)
                                     (not (rec-link-ctx-p)))
                            (rec-prelink-static cell *rec-blk-exit-n* *rec-blk-exit-t0* *rec-blk-exit-t1*
                                                ,(if (rec-i386-p) 1 '(if (= *rec-blk-known* 1) 1 2))
                                                ,(if prelink-attach 1 0) ,(if mode '*rec-blk-key-hi* 0) *rec-blk-dual-direct*))
                          ,@(unless (rec-i386-p)
                              `((when (and (/= slot +rec-no-room+) (= *rec-blk-region* 1) (/= reg-cell +code-full+) (> *rec-reg-exit-n* 0))
                                  (rec-prelink-static reg-cell *rec-reg-exit-n* *rec-reg-exit-t0* *rec-reg-exit-t1*
                                                      2 ,(if prelink-attach 1 0) ,@(and mode '(*rec-blk-key-hi*))))))))
                    ,@(when (and chain (not local) (not (rec-i386-p)))
                        '((when (and (/= slot +rec-no-room+) (= *rec-blk-region* 1))
                            (setq *rec-regions* (+ *rec-regions* 1)))))
                    ,@(when dv-exit
                        '((when (and (/= slot +rec-no-room+) (= *rec-blk-devirt* 1))
                            (setq *rec-devirt-exits* (+ *rec-devirt-exits* 1)))))
                    ,@(when id-emit
                        '((when (and (/= slot +rec-no-room+) (= *rec-blk-idiom* 1))
                            (setq *rec-idiom-blocks* (+ *rec-idiom-blocks* 1)))))
                    (when (and (/= slot +rec-no-room+) (= *rec-blk-self-loop* 1))
                      (setq *rec-self-loops* (+ *rec-self-loops* 1)))
                    (when (and (/= slot +rec-no-room+) (= *rec-blk-trace* 1))
                      (setq *rec-traces* (+ *rec-traces* 1)))
                    (when (and (/= slot +rec-no-room+) (= *rec-blk-dual-direct* 1))
                      (setq *rec-dual-directs* (+ *rec-dual-directs* 1)))
                    slot)))
              (defun ,translate ,args
                "translate the block at PC -> its slot"
                ,decl
                (,compile ,@args)
                ,(if local
                     `(,commit inst mem pc)
                     `(if (= *rec-aot* 1)
                          (rec-aot-commit pc *rec-blk-n* *rec-blk-entry* *rec-blk-mask*)
                          (,commit pc))))))
        ,@(cond
           (explore nil)
           (local
             `((defun ,lookup (inst mem pc)
                "the slot of INST's block at PC of its memory MEM: compiled lock-free in
                 parallel outside rec-lock (or serialized under rec-lock when translator TLS is shared),
                 then deduplicated and published under rec-lock"
                (declare (type u32 inst pc) (type ,*lcode-mem-type* mem))
                (rec-region-following)
                (let ((slot (lcode-find inst mem pc)))
                  (if (= slot +lcode-none+)
                      (loop
                        (if (= (host-rec-shared-tls) 1)
                            (progn
                              (rec-lock)
                              (let* ((s (lcode-find inst mem pc))
                                     (r (if (/= s +lcode-none+)
                                            s
                                            (progn (,compile inst mem pc) (,commit inst mem pc))))
                                     (gen *rec-gen*) (cause *rec-room-cause*))
                                (declare (type u32 s r gen) (type u8 cause))
                                (host-rec-unlock)
                                (if (= r +rec-no-room+) (rec-room gen cause) (return r))))
                            (let ((gen0 (host-code-resets)))
                              (declare (type u32 gen0))
                              (,compile inst mem pc)
                              (rec-lock)
                              (let* ((stale (/= (host-code-resets) gen0))
                                     (s (if stale +lcode-none+ (lcode-find inst mem pc)))
                                     (r (cond (stale +rec-no-room+)
                                              ((/= s +lcode-none+) (rec-twice +rec-by-content+) s)
                                              (t (,commit inst mem pc))))
                                     (gen *rec-gen*) (cause *rec-room-cause*))
                                (declare (type u32 s r gen) (type u8 cause))
                                (host-rec-unlock)
                                (cond (stale nil)
                                      ((= r +rec-no-room+) (rec-room gen cause))
                                      (t (return r)))))))
                      slot)))))
           ((and (not local) keyed)
             `((defun ,lookup-as (pc key)
                "the slot of the block at virtual PC stored under KEY: compiled lock-free outside rec-lock
                 (or serialized under rec-lock when translator TLS is shared)"
                (declare (type u64 pc key))
                (rec-region-following)
                (let ((slot (rec-slot key)) (tag (wrap 64 (+ key 1))))
                  (if (= (host-rec-tag *rec-tag* slot) tag)
                      slot
                      (loop
                        (if (= (host-rec-shared-tls) 1)
                            (progn
                              (rec-lock)
                              (let* ((s (rec-slot key))
                                     (r (if (= (host-rec-tag *rec-tag* s) tag)
                                            s
                                            (progn (,compile pc) (,commit key))))
                                     (gen *rec-gen*) (cause *rec-room-cause*))
                                (declare (type u32 s r gen) (type u8 cause))
                                (host-rec-unlock)
                                (if (= r +rec-no-room+) (rec-room gen cause) (return r))))
                            (let ((gen0 (host-code-resets)))
                              (declare (type u32 gen0))
                              (,compile pc)
                              (rec-lock)
                              (let* ((stale (/= (host-code-resets) gen0))
                                     (s (if stale 0 (rec-slot key)))
                                     (r (cond (stale +rec-no-room+)
                                              ((= (host-rec-tag *rec-tag* s) tag) (rec-twice +rec-by-address+) s)
                                              (t (,commit key))))
                                     (gen *rec-gen*) (cause *rec-room-cause*))
                                (declare (type u32 s r gen) (type u8 cause))
                                (host-rec-unlock)
                                (cond (stale nil)
                                      ((= r +rec-no-room+) (rec-room gen cause))
                                      (t (return r))))))))))
               (defun ,lookup (pc)
                (declare (type u64 pc))
                (,lookup-as pc pc))))
           (t
             `((defun ,lookup (pc)
                "the slot of the block at PC: compiled lock-free in parallel outside
                 rec-lock (or serialized under rec-lock when translator TLS is shared),
                 then deduplicated and published under rec-lock (block.lisp)"
                (declare (type u64 pc))
                (rec-region-following)
                (let ((slot (rec-slot pc)) (key (wrap 64 (+ pc 1))))
                  (if (= (host-rec-tag *rec-tag* slot) key)
                      slot
                      (loop
                        (if (= (host-rec-shared-tls) 1)
                            (progn
                              (rec-lock)
                              (let* ((s (rec-slot pc))
                                     (r (if (= (host-rec-tag *rec-tag* s) key)
                                            s
                                            (progn (,compile pc) (,commit pc))))
                                     (gen *rec-gen*) (cause *rec-room-cause*))
                                (declare (type u32 s r gen) (type u8 cause))
                                (host-rec-unlock)
                                (if (= r +rec-no-room+) (rec-room gen cause) (return r))))
                            (let ((gen0 (host-code-resets)) (place (rec-making ,base-pc)))
                              (declare (type u32 gen0) (type u64 place))
                              (,compile pc)
                              (rec-lock)
                              ;; dropped since, or its code written over meanwhile (rec-made / CFG epoch): once more
                              (let* ((old (or (= (rec-made ,base-pc place) 1)
                                              (and (> *rec-blk-cfg-dep-n* 0)
                                                   (/= *rec-cfg-epoch* *rec-blk-cfg-epoch0*))))
                                     (stale (or old (/= (host-code-resets) gen0)))
                                     (s (if stale 0 (rec-slot pc)))
                                     (r (cond (stale +rec-no-room+)
                                              ((= (host-rec-tag *rec-tag* s) key) (rec-twice +rec-by-address+) s)
                                              (t (,commit pc))))
                                     (gen *rec-gen*) (cause *rec-room-cause*))
                                (declare (type u32 s r gen) (type u8 cause))
                                (host-rec-unlock)
                                (cond (stale nil)
                                      ((= r +rec-no-room+) (rec-room gen cause))
                                      (t (return r)))))))))))))))))

(defmacro define-rec-guest (guest &key isa prefix decode fetch plans ends-block-p hook-p step step-default
                                       (table :address) chain chain-guard no-chain-p call-hook call-hook-if stop-p asm
                                       probe keyed step-pos link-ctx emit-mem emit-stack no-probe-in-p prelink-attach mode
                                       live-flags
                                       weak-call entry-guard kept)
  "GUEST's interface for the recompiler (the file's header). In a build with the explore switch, the guest of
   block.lisp's table gets the explorer's translator and tables too (explore.lisp): ASM, a form evaluated at
   build time, gives its assembler's entries (nil: it has none in the kit). PROBE, with CHAIN on the address
   or local table: an exit after a native branch whose cells name other blocks looks its pc up in the table
   from its own code and goes on (hosts.lisp, the table probe; lcode.lisp, the fast-table probe), as the run
   loop would. NO-PROBE-IN-P (:local only): runtime predicate on a block's last instruction word; blocks where
   it holds are marked noprobe so links and probes never enter them. ENTRY-GUARD (P SLOT): a block with an
   instruction whose word P answers 1 for runs only while SLOT of the state, 32 bits that no block writes, is 0
   (REC-ENTRY-GUARD): the state's links need no part that tells the two apart. MODE: its code changes
   its float mode, which its
   blocks' keys hold (REC-MODE-FIELDS). KEPT, a form of 64 bits: its translations are kept on disk, under the address
   they are asked for (PC in the form) and this, which is all that decides a block's code beside them and the guest's
   words; FETCH tells each word it reads (kept.lisp, REC-KEPT-WORD)"
  ;; its blocks link, and its lookup and its counters are of the region's owner
  (when (rec-second-p)
    (error "define-rec-guest: ~S cannot be a kit's second recompiler, whose guest goes through block.lisp's hooks" guest))
  (unless (member table '(:address :local))
    (error "define-rec-guest: ~S's :table is ~S, not :address or :local" guest table))
  (when (and probe (not chain))
    (error "define-rec-guest: ~S probes the table (:probe) but its blocks do not link (:chain)" guest))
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
         ;; what a block's key has of the registers, by runs of bits: an instruction that may change one ends its block
         (fields (and mode (rec-mode-runs isa)))
         (mode-key (and fields (funcall n "MODE-KEY"))) (mode-now (and fields (funcall n "MODE-NOW")))
         (mode-check (and fields (funcall n "MODE-CHECK")))
         (ends-block-p (if fields (lambda (i) (or (rec-mode-writer-p i fields) (funcall ends-block-p i))) ends-block-p))
         (no-chain-p (if fields
                         (lambda (i) (or (rec-mode-writer-p i fields) (funcall hook-p i) (and no-chain-p (funcall no-chain-p i))))
                         no-chain-p))
         (no-chain (and no-chain-p (funcall n "NO-CHAIN-P")))
         (ib (or (and (integerp (getf c :insn-bytes)) (getf c :insn-bytes))
                 (isel::guest-insn-bytes isa)))
         (declared (cdr (assoc guest *rec-guest-devirt*)))
         (gpr (find :gpr (core::find-regs isa nil) :key #'core::rf-role))
         ;; The scalar fold uses one bit per cell, including its zero and scratch cells.
         (auto-fold (and (not declared) (eq table :address) (macro-function 'define-rec-branch-fold)
                         gpr (dv-auto-fold-p (find-control isa nil) (core::rf-count gpr) isa)
                         (rec-guest-name prefix "IBRANCH")))
         (pred (core:find-predicate isa))
         (carried (and pred (getf pred :carried)))
         (pred-hooks (when pred
                       (list :guarded-native (funcall n "GUARDED-NATIVE")
                             :pred-now (and carried (funcall n "PRED-NOW"))
                             :pred-slot (and carried (funcall n "PRED-SLOT"))
                             :carried-done (and carried (funcall n "CARRIED-DONE"))
                             :carried-sync (and carried (funcall n "CARRIED-SYNC"))
                             :carried-width (and carried (getf carried :width))
                             :addr-bits (or (getf (find-control state) :addr-width) 32)))))
    (setq *rec-guest-hooked* (acons guest (and (some (lambda (i) (funcall hook-p i)) insns) t) *rec-guest-hooked*))
    (setq *rec-guest-weak-call* (acons guest weak-call *rec-guest-weak-call*))
    (when mode-key
      (when (or (not (eq table :address)) keyed pred)
        (error "define-rec-guest: ~S's :mode ~S needs the address table with no other key" guest fields))
      (setq *rec-guest-mode* (acons guest mode-key *rec-guest-mode*)))
    (unless (integerp ib)
      (error "define-rec-guest: ~S's instructions have no fixed size (DEFCONTROL :insn-bytes ~S)" guest (getf c :insn-bytes)))
    (let* ((wt (rec-word-type guest ib))
           (plans-val (eval plans))
           (flag-branch (and (eq table :address) (null pred) (not *rec-prefix-declared*)
                             (fboundp 'rec-flag-branch-forms)
                             (rec-flag-branch-forms guest isa state prefix decode wt plans-val ib)))
           (flag-tracks (and (eq table :address) (null pred) (not *rec-prefix-declared*)
                             (rec-guest-flag-tracks isa state plans-val
                                                    (append live-flags (and flag-branch (getf flag-branch :track-specs))))))
           (fl-words (and flag-tracks (intern (format nil "*~A-FL-WORDS*" (symbol-name prefix)) :rec)))
           (fl-pcs (and flag-tracks (intern (format nil "*~A-FL-PCS*" (symbol-name prefix)) :rec)))
           (fl-skip (and flag-tracks (intern (format nil "*~A-FL-SKIP*" (symbol-name prefix)) :rec)))
           (flag-track (and flag-tracks (list state flag-tracks fl-words fl-pcs fl-skip)))
           (call-p (rec-guest-name prefix "CALL-P"))
           (cfg-query (rec-guest-name prefix "CFG-LIVENESS-QUERY"))
           (tr-kind (rec-guest-name prefix "TRACE-KIND"))
           (tr-link 255)
           (tr-cases nil)
           (heat (and (rec-heat-p) (list (funcall n "HEAT-ENTER") (funcall n "HEAT-NOTE") (funcall n "SAY-HEAT"))))
           ;; a block that counts itself has this run's number in its code
           (kept (and (not heat) kept)))
      (when (and chain (eq table :address) (not (rec-i386-p)) (null pred)
                 (= (regmap-value :npc-step 0) 0))
        (multiple-value-setq (tr-link tr-cases)
          (rec-trace-classify-info isa state ib ends-block-p)))
    (flet ((step-name (i) (rec-guest-name prefix (format nil "STEP/~A" (symbol-name (insn-name i))))))
      `(progn
         (define-rec-emitters ,guest :isa ,isa :prefix ,prefix :decode ,decode :plans ',plans-val :mode ,(and mode-key t)
           :step (,step-address insn)
           ,@(when flag-tracks
               `(:note-slots ,(mapcar #'first flag-tracks)
                 :note-slot-masks ,(mapcar (lambda (e) (cons (first e) (third e))) flag-tracks))))
         ,@(when flag-branch (rec-guest-slots (getf flag-branch :forms) state))
         ,@(when auto-fold
             `((define-rec-branch-fold ,auto-fold :isa ,isa :decode ,decode)))
         ,@(when tr-cases
             `((defun ,tr-kind (insn)
                 "compile-time derived trace-extension kind: 1 pure direct jump, 2 direct call, 3 link-reg return, 0 other"
                 (declare (type ,wt insn))
                 (case (,decode insn)
                   ,@tr-cases
                   (t 0)))))
         ,@(when mode-key
             `((defun ,mode-now (cpu)
                 "the mode that the thread has (REC-MODE-FORM)"
                 (declare (type ,state cpu))
                 ,(labels ((read (x) (cond ((atom x) x)
                                           ((eq (car x) :slot) `(,(core::rf-slot (core::regs-file isa (second x))) cpu))
                                           (t (mapcar #'read x)))))
                    (read (rec-mode-form isa))))
               (defun ,mode-key (cpu)
                 "the key of the block at pc in the mode that the thread has"
                 (declare (type ,state cpu))
                 (rec-key-in-mode ,(rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" guest) (,mode-now cpu)))
               (define-entry ,mode-check ,(format nil "~A_mode_check" cprefix) (cpu mode)
                 "with *REC-MODE-CHECK* each block's first act: its code holds for MODE alone, its key's -> false, or the run ends"
                 (declare (type ,state cpu) (type u32 mode))
                 (let* ((now (,mode-now cpu)) (other (/= now mode)))
                   (declare (type u32 now))
                   (when other
                     (host-console-error 1)
                     (host-write-string "rec: the block at ")
                     (host-write-hex ,(rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" guest) 8)
                     (host-write-string " was made for mode ") (host-write-hex mode 8)
                     (host-write-string " and entered in mode ") (host-write-hex now 8) (host-newline)
                     (host-console-error 0)
                     (host-exit-status 3))
                   other))))
         (defun ,ends (insn)
           (declare (type ,wt insn))
           ,(let ((always nil) (guarded nil))
              (dolist (i insns)
                (let ((r (funcall ends-block-p i)))
                  (cond ((eq r t) (push (insn-index i) always))
                        (r (push `(,(insn-index i) ,(rec-ends-guard-form i r)) guarded)))))
              `(case (,decode insn)
                 ,@(when always `((,(nreverse always) t)))
                 ,@(nreverse guarded)
                 (t nil))))
         (defun ,hook (insn)
           (declare (type ,wt insn))
           (case (,decode insn)
             (,(loop for i in insns when (funcall hook-p i) collect (insn-index i)) t)
             (t nil)))
         ,@(when no-chain
             (let ((always nil) (guarded nil))
               (dolist (i insns)
                 (let ((r (funcall no-chain-p i)))
                   (cond ((eq r t) (push (insn-index i) always))
                         (r (push `(,(insn-index i) ,r) guarded)))))
               `((defun ,no-chain (insn)
                   (declare (type ,wt insn))
                   (case (,decode insn)
                     ,@(when always `((,(nreverse always) t)))
                     ,@(nreverse guarded)
                     (t nil))))))
         (define-rec-interp-counts ,prefix
           ,(loop for i in insns collect (cons (insn-index i) (string-downcase (symbol-name (insn-name i)))))
           ,@(when heat `(:also ((,(third heat))))))
         ,@(when heat
             `((define-rec-heat-guest ,prefix ,state ,wt ,decode ,(if (eq table :local) 1 0)
                 ,(reduce #'max insns :key #'insn-index))))
         ,@(let ((counts (intern (format nil "*~A-INTERP-COUNTS*" (symbol-name prefix)) :rec)))
             (loop for i in insns
                   for idx = (insn-index i)
                   collect (if step-pos
                               `(define-entry ,(step-name i) ,(format nil "~A_step_~D" cprefix idx) (cpu insn pos)
                                  (declare (type ,state cpu) (type ,wt insn) (type u32 pos) (ignorable pos))
                                  (setf (aref ,counts ,idx) (wrap 64 (+ (aref ,counts ,idx) 1)))
                                  (,step ,(insn-fn i)))
                               `(define-entry ,(step-name i) ,(format nil "~A_step_~D" cprefix idx) (cpu insn)
                                  (declare (type ,state cpu) (type ,wt insn))
                                  (setf (aref ,counts ,idx) (wrap 64 (+ (aref ,counts ,idx) 1)))
                                  (,step ,(insn-fn i))))))
         (define-rec-entry-group ,(rec-guest-name prefix "STEP-ENTRIES")
           ,@(loop for i in insns collect (step-name i))
           ,step-default
           ,@(when call-hook (list call-hook))
           ,@(when mode-check (list mode-check))
           ,@(when heat (list (first heat)))
           ,@(mapcar #'core:call-name
                     (sort (remove-if-not (lambda (k) (eq (core:call-state-type k) state))
                                          (copy-list (core:all-calls)))
                           #'string< :key #'core:call-c-name)))
         (defun ,step-address (insn)
           "the interpreter entry for INSN: (cpu insn) -> true to leave the block"
           (declare (type ,wt insn))
           (case (,decode insn)
             ,@(loop for i in insns collect `(,(insn-index i) (entry-address ,(step-name i))))
             (t (entry-address ,step-default))))
         ,@(when flag-track
             `((declaim (type (simple-array ,wt (,+rec-max-insns+)) ,fl-words)
                        (type (simple-array u64 (,+rec-max-insns+)) ,fl-pcs)
                        (type (simple-array u8 (,+rec-max-insns+)) ,fl-skip))
               (define-tls ,fl-words ,fl-pcs ,fl-skip)
               (defparameter ,fl-words (make-array ,+rec-max-insns+ :element-type ',wt :initial-element 0)
                 "instruction words of the block scanned for backward flag liveness")
               (defparameter ,fl-pcs (make-array ,+rec-max-insns+ :element-type 'u64 :initial-element 0)
                 "instruction PCs of the block scanned for backward flag liveness")
               (defparameter ,fl-skip (make-array ,+rec-max-insns+ :element-type 'u8 :initial-element 0)
                 "1 for trace-folded no-op instructions skipped by backward flag liveness")
               (define-rec-fields-backward)
               (defun rec-field-mask () ,(third (first flag-tracks)))
               (defun rec-field-probe (i dead)
                 (declare (type u32 i dead))
                 (if (/= (aref ,fl-skip i) 0)
                     (progn (rec-noted-clear) t)
                     (progn
                       (setq *rec-insn-pc* (aref ,fl-pcs i) *rec-dead-fields* dead)
                       (rec-noted-clear)
                       (,native (aref ,fl-words i) nil))))
               (defun rec-writes-sure-p () t)
               (defun rec-predicate-reads () 0)
               (defun rec-ends-interpreted-p (i)
                 (declare (type u32 i))
                 (and (= (aref ,fl-skip i) 0) (,ends (aref ,fl-words i))))
               ,@(when (and (eq table :address) (not keyed) (eql (getf c :delay 0) 0))
                   (multiple-value-bind (call-always call-guarded)
                       (rec-call-classify-cases isa state ib ends-block-p)
                     (labels
                         ((cfg-mark-rem-gen (u)
                            `(let ((ub (ash ,u 2)))
                               (declare (type u32 ub))
                               (dotimes (s tn)
                                 (let* ((idx (+ ub s))
                                        (rem (logand (aref *rec-track-masks* s)
                                                     (lognot (aref *rec-cfg-n-kill* idx)))))
                                   (declare (type u32 idx rem))
                                   (setf (aref *rec-cfg-n-gen* idx)
                                         (logior (aref *rec-cfg-n-gen* idx) rem))))))
                          (cfg-mark-rem-live (u)
                            `(let ((ub (ash ,u 2)))
                               (declare (type u32 ub))
                               (dotimes (s tn)
                                 (let* ((idx (+ ub s))
                                        (rem (logand (aref *rec-track-masks* s)
                                                     (lognot (aref *rec-cfg-n-kill* idx)))))
                                   (declare (type u32 idx rem))
                                   (setf (aref *rec-cfg-n-live* idx)
                                         (logior (aref *rec-cfg-n-live* idx) rem))))))
                          (cfg-add-page (u pg)
                            `(let ((pb (ash ,u 3))
                                   (pn (aref *rec-cfg-n-pgn* ,u))
                                   (found 0) (ok 1))
                               (declare (type u32 pb) (type u8 pn found ok))
                               (dotimes (j pn)
                                 (when (= (aref *rec-cfg-n-pg* (+ pb j)) ,pg)
                                   (setq found 1) (return)))
                               (when (= found 0)
                                 (if (< pn +rec-cfg-max-pages+)
                                     (progn (setf (aref *rec-cfg-n-pg* (+ pb pn)) ,pg
                                                  (aref *rec-cfg-n-pgn* ,u) (+ pn 1)))
                                     (setq ok 0)))
                               ok))
                          (cfg-merge-child (par larr lbase cpgn pgarr pbase cback ccap)
                            `(let ((ub (ash ,par 2)))
                               (declare (type u32 ub))
                               (dotimes (s tn)
                                 (let* ((idx (+ ub s))
                                        (rem (logand (aref *rec-track-masks* s)
                                                     (lognot (aref *rec-cfg-n-kill* idx)))))
                                   (declare (type u32 idx rem))
                                   (setf (aref *rec-cfg-n-live* idx)
                                         (logior (aref *rec-cfg-n-live* idx)
                                                 (logand (aref ,larr (+ ,lbase s)) rem)))))
                               (dotimes (k ,cpgn)
                                 (when (= ,(cfg-add-page par `(aref ,pgarr (+ ,pbase k))) 0)
                                   (setf (aref *rec-cfg-n-cap* ,par) 1)
                                   ,(cfg-mark-rem-live par)
                                   (return)))
                               (when (< ,cback (aref *rec-cfg-n-back* ,par))
                                 (setf (aref *rec-cfg-n-back* ,par) ,cback))
                               (when (= ,ccap 1)
                                 (setf (aref *rec-cfg-n-cap* ,par) 1))))
                          (cfg-scan-push (tpc-expr)
                            `(let* ((tpc ,tpc-expr)
                                    (u nnodes)
                                    (ub (ash u 2))
                                    (done 0))
                               (declare (type u64 tpc) (type u32 u ub) (type u8 done))
                               (setq nnodes (+ u 1))
                               (setf (aref *rec-cfg-n-key* u) (rec-key-in-mode tpc (the u64 mode))
                                     (aref *rec-cfg-n-state* u) 1
                                     (aref *rec-cfg-n-depth* u) (the u8 sp)
                                     (aref *rec-cfg-n-back* u) 255
                                     (aref *rec-cfg-n-cap* u) 0
                                     (aref *rec-cfg-n-pgn* u) 0
                                     (aref *rec-cfg-n-succn* u) 0
                                     (aref *rec-cfg-n-next* u) 0)
                               (dotimes (s 4)
                                 (setf (aref *rec-cfg-n-gen* (+ ub s)) 0
                                       (aref *rec-cfg-n-kill* (+ ub s)) 0
                                       (aref *rec-cfg-n-live* (+ ub s)) 0))
                               (dotimes (k +rec-cfg-max-block-insns+)
                                 (when (>= steps +rec-cfg-max-steps+)
                                   (setf (aref *rec-cfg-n-cap* u) 1)
                                   ,(cfg-mark-rem-gen 'u)
                                   (setq done 1)
                                   (return))
                                 (let ((kpc (wrap 64 (+ tpc (* (the u64 k) ,ib)))))
                                   (declare (type u64 kpc))
                                   (when (or (not (rec-cfg-code-ok-p kpc))
                                             (/= (logand kpc ,(1- ib)) 0)
                                             ,@(when stop-p `((,stop-p kpc))))
                                     ,(cfg-mark-rem-gen 'u)
                                     (setq done 1)
                                     (return))
                                   (when (= ,(cfg-add-page 'u '(ash kpc -12)) 0)
                                     (setf (aref *rec-cfg-n-cap* u) 1)
                                     ,(cfg-mark-rem-gen 'u)
                                     (setq done 1)
                                     (return))
                                   (let ((kw (,fetch kpc)))
                                     (setq steps (+ steps 1))
                                     (when (,hook kw)
                                       ,(cfg-mark-rem-gen 'u)
                                       (setq done 1)
                                       (return))
                                     (setq *rec-insn-pc* kpc
                                           *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0
                                           *rec-two-ways* 0 *rec-writes-npc* 0)
                                     (rec-noted-clear)
                                     (rec-dead-clear)
                                     (let ((nat (,native kw nil)))
                                       (when (not nat)
                                         ,(cfg-mark-rem-gen 'u)
                                         (setq done 1)
                                         (return))
                                       (let ((fm-op (and (= fm-active 1) (= *rec-noted-mem* 1)))
                                             (trap-op (= *rec-two-ways* 1))
                                             (sure (rec-writes-sure-p))
                                             (all-decided 1))
                                         (declare (type u8 all-decided))
                                         (dotimes (s tn)
                                           (let* ((idx (+ ub s))
                                                  (ms (aref *rec-track-masks* s))
                                                  (st (aref *rec-track-stales* s))
                                                  (rem (logand ms (lognot (aref *rec-cfg-n-kill* idx))))
                                                  (rd (logior (aref *rec-noted-read-v* s)
                                                              (if (and (not sure) (= s 0)) (rec-predicate-reads) 0)
                                                              (if trap-op ms 0)
                                                              (if fm-op (logand ms (lognot st)) 0))))
                                             (declare (type u32 idx ms st rem rd))
                                             (setf (aref *rec-cfg-n-gen* idx)
                                                   (logior (aref *rec-cfg-n-gen* idx) (logand rd rem)))
                                             (when (and sure (not fm-op) (not trap-op))
                                               (setf (aref *rec-cfg-n-kill* idx)
                                                     (logior (aref *rec-cfg-n-kill* idx)
                                                             (aref *rec-noted-writes-v* s))))
                                             (when (/= (logior (aref *rec-cfg-n-gen* idx)
                                                               (aref *rec-cfg-n-kill* idx))
                                                       ms)
                                               (setq all-decided 0))))
                                         (when (= all-decided 1)
                                           (setq done 1)
                                           (return))
                                         (when (,ends kw)
                                           (if (and (not (,call-p kw))
                                                    ,@(when no-chain `((not (,no-chain kw))))
                                                    (not trap-op)
                                                    (or (= *rec-exit-ntargets* 1) (= *rec-exit-ntargets* 2)))
                                               (setf (aref *rec-cfg-n-succn* u) *rec-exit-ntargets*
                                                     (aref *rec-cfg-n-succ0* u) *rec-exit-target0*
                                                     (aref *rec-cfg-n-succ1* u) *rec-exit-target1*)
                                               ,(cfg-mark-rem-gen 'u))
                                           (setq done 1)
                                           (return)))))))
                               (when (= done 0)
                                 (setf (aref *rec-cfg-n-succn* u) 1
                                       (aref *rec-cfg-n-succ0* u)
                                       (wrap 64 (+ tpc (* +rec-cfg-max-block-insns+ ,ib)))))
                               (dotimes (s tn)
                                 (setf (aref *rec-cfg-n-live* (+ ub s)) (aref *rec-cfg-n-gen* (+ ub s))))
                               (setf (aref *rec-cfg-stack* sp) u)
                               (setq sp (+ sp 1)))))
                       `((defun ,call-p (insn)
                           "compile-time derived predicate: true when INSN writes (+ pc ib) to a non-NPC link place"
                           (declare (type ,wt insn) ,@(unless (or call-always call-guarded) '((ignore insn))))
                           ,(if (or call-always call-guarded)
                                `(case (,decode insn)
                                   ,@(when call-always `((,call-always t)))
                                   ,@call-guarded
                                   (t nil))
                                nil))
                         (declaim (notinline ,cfg-query))
                         (defun ,cfg-query (root-pc mode &optional (fm-active (rec-fm-active-p)))
                           "memoized multi-hop iterative-DFS CFG flag-liveness query for (ROOT-PC, MODE):
                            writes live-in bitmasks to *REC-CFG-OUT-LIVE* and depended-on 4 KiB pages to
                            *REC-CFG-OUT-PG*/*REC-CFG-OUT-PGN* (soundly conservative ALL-LIVE on calls,
                            indirect branches, traps, fallbacks, unmapped code, cycles, and budget caps)"
                           (declare (type u64 root-pc) (type u32 mode) (type u8 fm-active))
                           (let ((auto-tr (if (= *rec-track-n* 0) 1 0))
                                 (s-rpc *rec-cfg-root-pc*))
                             (declare (type u8 auto-tr) (type u64 s-rpc))
                             (when (= auto-tr 1)
                               ,@(loop for (sl st-sl mk st-mk) in flag-tracks
                                       collect `(rec-track-add (slot-offset ,state ,st-sl) ,mk ,st-mk)))
                             (let ((tn *rec-track-n*)
                                   (epoch0 *rec-cfg-epoch*)
                                   (use-memo (if (= fm-active (rec-fm-active-p)) 1 0))
                                   (root-key (rec-key-in-mode root-pc (the u64 mode))))
                               (declare (type u32 tn epoch0) (type u8 use-memo) (type u64 root-key))
                               (setq *rec-cfg-out-pgn* 0
                                     *rec-cfg-out-cap* 0)
                               (dotimes (s 4)
                                 (setf (aref *rec-cfg-out-live* s)
                                       (if (< s tn) (aref *rec-track-masks* s) 0)))
                               (when (or (= tn 0) (= *rec-gone-all* 1)
                                         (not (rec-cfg-code-ok-p root-pc))
                                         (/= (logand root-pc ,(1- ib)) 0)
                                         ,@(when stop-p `((,stop-p root-pc))))
                                 (rec-cfg-count-stat 0)
                                 (setq *rec-cfg-root-pc* s-rpc)
                                 (when (= auto-tr 1) (rec-track-clear))
                                 (return-from ,cfg-query nil))
                               (when (= *rec-cfg-root-pc* 0)
                                 (setq *rec-cfg-root-pc* root-pc))
                               (if (= use-memo 1)
                                   (let ((hpgn (rec-cfg-memo-get root-key *rec-cfg-out-live* *rec-cfg-out-pg* 1)))
                                     (declare (type u8 hpgn))
                                     (when (> hpgn 0)
                                       (setq *rec-cfg-out-pgn* hpgn *rec-cfg-out-cap* 0
                                             *rec-cfg-root-pc* s-rpc)
                                       (when (= auto-tr 1) (rec-track-clear))
                                       (return-from ,cfg-query nil)))
                                   (rec-cfg-count-stat 1))
                               (let ((s-cnt *rec-counting*) (s-ipc *rec-insn-pc*)
                                     (s-exn *rec-exit-ntargets*) (s-ext0 *rec-exit-target0*) (s-ext1 *rec-exit-target1*)
                                     (s-feats *rec-blk-feats*) (s-wnpc *rec-writes-npc*)
                                     (s-wide *rec-wide*) (s-tw *rec-two-ways*)
                                     (nnodes 0) (steps 0) (sp 0))
                                 (declare (type u8 s-cnt s-exn s-wnpc s-wide s-tw)
                                          (type u64 s-ipc s-ext0 s-ext1)
                                          (type u32 s-feats nnodes steps sp))
                                 (setq *rec-counting* 0)
                                 (rec-dead-clear)
                                 ,(cfg-scan-push 'root-pc)
                                 (loop
                                   (when (= sp 0) (return))
                                   (let* ((u (aref *rec-cfg-stack* (- sp 1)))
                                          (nxt (aref *rec-cfg-n-next* u))
                                          (sn (aref *rec-cfg-n-succn* u)))
                                     (declare (type u32 u) (type u8 nxt sn))
                                     (if (< nxt sn)
                                         (let ((ub (ash u 2)) (all-live 1))
                                           (declare (type u32 ub) (type u8 all-live))
                                           (dotimes (s tn)
                                             (when (/= (logior (aref *rec-cfg-n-live* (+ ub s))
                                                               (aref *rec-cfg-n-kill* (+ ub s)))
                                                       (aref *rec-track-masks* s))
                                               (setq all-live 0)))
                                           (if (= all-live 1)
                                               (setf (aref *rec-cfg-n-next* u) sn)
                                               (let ((tpc (if (= nxt 0) (aref *rec-cfg-n-succ0* u) (aref *rec-cfg-n-succ1* u))))
                                                 (declare (type u64 tpc))
                                                 (setf (aref *rec-cfg-n-next* u) (+ nxt 1))
                                                 (if (or (not (rec-cfg-code-ok-p tpc))
                                                         (/= (logand tpc ,(1- ib)) 0)
                                                         ,@(when stop-p `((,stop-p tpc))))
                                                     ,(cfg-mark-rem-live 'u)
                                                     (let ((tkey (rec-key-in-mode tpc (the u64 mode)))
                                                           (found +rec-cfg-max-nodes+))
                                                       (declare (type u64 tkey) (type u32 found))
                                                       (dotimes (v nnodes)
                                                         (when (= (aref *rec-cfg-n-key* v) tkey)
                                                           (setq found v) (return)))
                                                       (cond
                                                         ((< found +rec-cfg-max-nodes+)
                                                          (if (= (aref *rec-cfg-n-state* found) 1)
                                                              (progn
                                                                ,(cfg-mark-rem-live 'u)
                                                                (let ((fd (aref *rec-cfg-n-depth* found)))
                                                                  (declare (type u8 fd))
                                                                  (when (< fd (aref *rec-cfg-n-back* u))
                                                                    (setf (aref *rec-cfg-n-back* u) fd))))
                                                              (let ((ccap (if (or (= (aref *rec-cfg-n-cap* found) 1)
                                                                                  (< (aref *rec-cfg-n-back* found)
                                                                                     (aref *rec-cfg-n-depth* found)))
                                                                              1 0)))
                                                                (declare (type u8 ccap))
                                                                ,(cfg-merge-child 'u '*rec-cfg-n-live* '(ash found 2)
                                                                                  '(aref *rec-cfg-n-pgn* found)
                                                                                  '*rec-cfg-n-pg* '(ash found 3) 255 'ccap))))
                                                         ((and (= use-memo 1)
                                                               (let ((mpgn (rec-cfg-memo-get tkey *rec-cfg-tmp-live* *rec-cfg-tmp-pg*)))
                                                                 (declare (type u8 mpgn))
                                                                 (when (> mpgn 0)
                                                                   ,(cfg-merge-child 'u '*rec-cfg-tmp-live* 0 'mpgn '*rec-cfg-tmp-pg* 0 255 0)
                                                                   t)))
                                                          nil)
                                                         ((or (>= nnodes +rec-cfg-max-nodes+)
                                                              (>= sp +rec-cfg-max-depth+)
                                                              (>= steps +rec-cfg-max-steps+))
                                                          (setf (aref *rec-cfg-n-cap* u) 1)
                                                          ,(cfg-mark-rem-live 'u))
                                                         (t ,(cfg-scan-push 'tpc))))))))
                                         (progn
                                           (setq sp (- sp 1))
                                           (setf (aref *rec-cfg-n-state* u) 2)
                                           (when (and (= use-memo 1)
                                                      (= (aref *rec-cfg-n-cap* u) 0)
                                                      (>= (aref *rec-cfg-n-back* u) (aref *rec-cfg-n-depth* u))
                                                      (> (aref *rec-cfg-n-pgn* u) 0))
                                             (rec-cfg-memo-put (aref *rec-cfg-n-key* u) epoch0
                                                               (ash u 2) (aref *rec-cfg-n-pgn* u) (ash u 3)))
                                           (when (> sp 0)
                                             (let ((par (aref *rec-cfg-stack* (- sp 1))))
                                               (declare (type u32 par))
                                               ,(cfg-merge-child 'par '*rec-cfg-n-live* '(ash u 2)
                                                                 '(aref *rec-cfg-n-pgn* u) '*rec-cfg-n-pg* '(ash u 3)
                                                                 '(aref *rec-cfg-n-back* u) '(aref *rec-cfg-n-cap* u))))))))
                                 (rec-dead-clear)
                                 (setq *rec-counting* s-cnt *rec-insn-pc* s-ipc
                                       *rec-exit-ntargets* s-exn *rec-exit-target0* s-ext0 *rec-exit-target1* s-ext1
                                       *rec-blk-feats* s-feats *rec-writes-npc* s-wnpc
                                       *rec-wide* s-wide *rec-two-ways* s-tw)
                                 (if (= *rec-cfg-epoch* epoch0)
                                     (progn
                                       (dotimes (s tn)
                                         (setf (aref *rec-cfg-out-live* s) (aref *rec-cfg-n-live* s)))
                                       (let ((pgn (aref *rec-cfg-n-pgn* 0)))
                                         (declare (type u8 pgn))
                                         (setq *rec-cfg-out-pgn* pgn *rec-cfg-out-cap* (aref *rec-cfg-n-cap* 0))
                                         (dotimes (k pgn)
                                           (setf (aref *rec-cfg-out-pg* k) (aref *rec-cfg-n-pg* k)))))
                                     (progn
                                       (dotimes (s tn)
                                         (setf (aref *rec-cfg-out-live* s) (aref *rec-track-masks* s)))
                                       (setq *rec-cfg-out-pgn* 0 *rec-cfg-out-cap* 1)))))
                             (setq *rec-cfg-root-pc* s-rpc)
                             (when (= auto-tr 1) (rec-track-clear))
                             nil))))))))
         ,@(rec-guest-translator table chain prefix begin translate lookup fetch hook native ends step-address ib
                                 ;; a byte of the state that must be 0 for an exit to follow its link
                                 (if chain-guard `(slot-offset ,state ,chain-guard) -1)
                                 call-hook call-hook-if stop-p nil no-chain
                                 ;; its devirtualisation fold, when one was declared for it (the guarded call),
                                 ;; and its pc's width, which the exits' prices read
                                 (let ((d (or declared (and auto-fold (list auto-fold nil)))))
                                   (and d (append d (list (getf c :pc-bytes)))))
                                 pred-hooks
                                 (and (boundp '*rec-guest-idiom*) (cdr (assoc guest *rec-guest-idiom*)))
                                 probe keyed step-pos
                                 (if link-ctx `(slot-offset ,state ,link-ctx) -1)
                                 emit-mem no-probe-in-p prelink-attach
                                 (and tr-cases (list tr-kind tr-link wt)) mode-check
                                 (and mode-check (> (or (getf (find-control state) :addr-width) 32) 32))
                                 flag-track heat emit-stack
                                 (and emit-stack (getf (core::find-mem state nil) :fastmem) t)
                                 flag-branch
                                 (and entry-guard
                                      (let ((gs (if (consp (first entry-guard)) entry-guard (list entry-guard))))
                                        (loop for g in gs
                                              collect (destructuring-bind (pred slot &optional (mask #xFFFFFFFF) (expect 0)) g
                                                        (let* ((rf (core::regs-file state slot nil))
                                                               (w (and rf (let ((core::*isa-context* state))
                                                                            (core::static-value (core::rf-width rf) nil))))
                                                               (off (if (eql w 64)
                                                                        `(if (rec-host-be-p) (+ (slot-offset ,state ,slot) 4)
                                                                             (slot-offset ,state ,slot))
                                                                        `(slot-offset ,state ,slot))))
                                                          (list pred off mask expect))))))
                                 kept)
         ;; --explore (explore.lisp): the same translator on the explorer's words, in a build with the switch
         ;; that loads explore.lisp (a test of the recompiler alone does not)
         ,@(when (and (eq table :address) (member :explore (core::build-features)) (boundp '*rec-explore-guest*))
             `(,@(rec-guest-translator table chain prefix begin 'rec-explore-translate nil fetch hook native ends step-address
                                       ib (if chain-guard `(slot-offset ,state ,chain-guard) -1)
                                       call-hook call-hook-if stop-p t no-chain nil pred-hooks)
               (define-rec-explore ,guest :isa ,isa :decode ,decode :asm ,asm))))))))

;;; ---- the run loops of a guest of block.lisp's table ------------------------------------------------
;;; A guest whose blocks are keyed by their address and link (DEFINE-REC-GUEST :chain t, the prefix rec)
;;; is run by one strategy, the same for each such guest: run the block at pc and the blocks its exits
;;; link to while they fit in the budget and cannot pass the stop, else step the interpreter up to the
;;; block's end; fill the cell of the exit a run returned from with the block the next run starts with.
;;; Its reference (what a block's code does, by the interpreter, for a Lisp that runs no machine code)
;;; is the same strategy. Everything it reads of the guest is a declared fact:
;;;
;;;   the state type, the instruction size     DEFCONTROL (guest-context's :state, :insn-bytes)
;;;   pc                                       DEFCONTROL :pc
;;;   the pending exception                    DEFEXCEPTIONS :place
;;;   whether a block may start with a hook    DEFINE-REC-GUEST's :hook-p over the ISA's instructions
;;;                                            (a run loop dispatches a hook itself: no cell names one)
;;;
;;; and from the glue: STEP, the interpreter's step of one instruction; RUN-CHAIN, the host interface
;;; that runs a chain for this state type (hosts.lisp: host-code-run-chain, or host-code-run-chain-wide
;;; for a guest whose memory is the wide space); NO-BLOCK-AT, the addresses where the platform's run
;;; contract never enters a block (Horizon's: 0, a thread's return), so a run that stops there may go
;;; on through links. It defines *rec-enabled*, rec-link-pending, rec-chain-room, rec-run-one, rec-run,
;;; rec-reference-run, rec-reference-block and rec-reference-chain (docs/rec.md, "Solver strategies").

;;; ---- block ends from the semantics ---------------------------------------------------------------------
;;; A block ends at an instruction that may change the flow of control: one whose semantics name the next pc's
;;; place (DEFCONTROL :npc: a branch writes it), or that always raises (a RAISE at its body's top level: SVC, BRK).
;;; Ending there only avoids translating code past it: an instruction that branches or raises leaves its block at
;;; run time anyway. A guest's :ends-block-p takes these and adds only what its glue knows besides.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-names-control-p (insn state key)
    "does INSN's semantics name STATE's control place KEY (DEFCONTROL :npc, :nnpc ...)?"
    (let ((name (symbol-name (car (getf (find-control state) key)))))
      (labels ((names-p (x)
                 (cond ((symbolp x) (and x (string= (symbol-name x) name)))
                       ((atom x) nil)
                       ((eq (car x) 'quote) nil)
                       (t (or (names-p (car x)) (names-p (cdr x)))))))
        (names-p (isel::insn-canon insn)))))

  (defun rec-names-npc-p (insn state)
    "does INSN's semantics name STATE's next-pc place (DEFCONTROL :npc)?"
    (rec-names-control-p insn state :npc))

  (defun rec-branches-p (insn state)
    "does INSN branch: does its semantics name the place BRANCH-TO writes (core's flow.lisp: DEFCONTROL :npc,
     or :nnpc in an ISA with a delay slot)?"
    (rec-names-control-p insn state (if (eql (getf (find-control state) :delay 0) 0) :npc :nnpc)))

  (defun rec-always-raises-p (insn)
    "does INSN raise whatever its fields: a RAISE among its body's top-level forms?"
    (some (lambda (f) (and (consp f) (symbolp (car f)) (string= (symbol-name (car f)) "RAISE")))
          (insn-body insn)))

  (defun rec-only-memory-p (insn state places &key stores)
    "does INSN only load (with STORES: or store)? Each call with an effect in its semantics is then a read (or write)
     of STATE's bus (DEFBUS), one at least, or a RAISE, and each place that it writes is REG's, or one of PLACES by the
     name of its file or accessor. After such an instruction a machine's loop has only its clock to look at, and what
     the access itself brought"
    (let* ((bus (or (core::mem-bus (gethash state core::*mems*) nil) (error "~A has no bus (DEFBUS)" state)))
           (sizes '(8 16 32 64 128)) (ok t) (any nil)
           (accesses (append (core::bus-names bus "READ" sizes) (when stores (core::bus-names bus "WRITE" sizes))))
           (isel::*pure-fns* (isel::guest-readers state)))
      (labels ((name (p)
                 (case (car p) (:rf (second p)) (aref (if (consp (second p)) (car (second p)) nil)) (t (car p))))
               (place-ok-p (p)
                 (and (consp p) (or (eq (car p) :reg) (member (symbol-name (name p)) places :key #'symbol-name :test #'string=))))
               (walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)))
                       ((member (car x) '(let let*))
                        (dolist (b (second x)) (when (consp b) (walk (second b))))
                        (mapc #'walk (cddr x)))
                       ((member (car x) '(setf setq))
                        (loop for (p v) on (cdr x) by #'cddr
                              do (unless (or (eq (car x) 'setq) (place-ok-p p)) (setq ok nil)) (walk v)))
                       ((eq (car x) 'case) (walk (second x)) (dolist (c (cddr x)) (mapc #'walk (cdr c))))
                       ((eq (car x) 'cond) (dolist (c (cdr x)) (mapc #'walk c)))
                       ;; a run's loop (REC-ACCESS-OF); another loop stays what it was
                       ((and (eq (car x) 'dotimes) (getf (rec-access-of insn state) :count))
                        (mapc #'walk (cddr x)))
                       ((symbolp (car x))
                        (cond ((member (car x) accesses) (setq any t))
                              ((string= (symbol-name (car x)) "RAISE"))
                              ((or (isel::effectful-p (car x))
                                   (member (symbol-name (car x))
                                           '("INCF" "DECF" "PSETF" "PUSH" "POP" "SHIFTF" "ROTATEF"
                                             "MEM-CAS" "WMEM-CAS" "WMEM-CAS128" "CAS-MEM" "CAS-MEM128")
                                           :test #'string=))
                               (setq ok nil)))
                        (mapc #'walk (cdr x)))
                       (t (mapc #'walk x)))))
        (walk (isel::insn-canon insn))
        (and ok any))))

  (defun rec-names-p (names x)
    "is one of the symbols NAMES anywhere in X?"
    (if (consp x) (or (rec-names-p names (car x)) (rec-names-p names (cdr x))) (and (member x names) t)))

  (defun rec-run-of (forms)
    "the body FORMS with its DOTIMES, where it is their one form (in LETs or not), replaced by one pass of it, and the
     loop's (VAR COUNT); FORMS and nil without one"
    (let ((f (and (null (cdr forms)) (consp (car forms)) (car forms))))
      (cond ((and f (eq (car f) 'dotimes) (null (cddr (second f)))) (values (cddr f) (second f)))
            ((and f (member (car f) '(let let*)))
             (multiple-value-bind (body run) (rec-run-of (cddr f))
               (values (list (list* (car f) (second f) body)) run)))
            (t (values forms nil)))))

  (defun rec-loop-of (forms)
    "the DOTIMES that REC-RUN-OF takes a pass from"
    (let ((f (car forms)))
      (cond ((eq (car f) 'dotimes) f)
            (t (rec-loop-of (cddr f))))))

  (defun rec-count-of (head x)
    "the forms in X that begin with HEAD"
    (if (consp x)
        (+ (if (eq (car x) head) 1 0) (loop for y on x while (consp y) sum (rec-count-of head (car y))))
        0))

  (defun rec-access-of (insn state)
    "the one access of memory that INSN is, by what it writes (GUEST-WRITES), or the run of them, nil for any other
     instruction: (:width BITS :store S :signed S :swap S :value F :base F :base-zero Z :index F :disp FORM :update U
     :count FORM). A body that is a DOTIMES over k (REC-RUN-OF) whose count the fields alone give, its pass one access
     of the register :value's field + k at the address + k * the access's bytes, is a run of :count accesses (PowerPC's
     lmw and stmw), with no update; any other loop is no access, and an instruction without a loop has no :count.
     The register of :value's field is loaded or stored, its low bits, their bytes the other way about with :swap; a
     loaded one is 0 above them, with :signed only above the bits of an address, up to which their sign goes. The address
     is :base's register, with :base-zero 0 where that field is 0, plus :index's register or :disp, a form of the fields;
     with :update it goes to :base's register too, 0 above it. A body that cuts bits off an address or a value, or keeps
     more of one (a register may be wider than an address), has none of these facts"
    (let* ((core::*isa-context* (insn-isa insn))
           (bus (or (core::mem-bus (gethash state core::*mems*) nil) (error "~A has no bus (DEFBUS)" state)))
           (sizes '(8 16 32 64)) (reads (core::bus-names bus "READ" sizes)) (writes (core::bus-names bus "WRITE" sizes))
           (raised (list (car (core::exct-place (find-exceptions state))) 'cpu))
           (ea-bits (core::mem-addr-width (find-mem state) nil))
           (reg-bits (or (core::static-file-width state :gpr) (error "rec-access-of: ~S's :gpr has no one width" state)))
           (word (min reg-bits ea-bits))
           ;; (what a body without an access writes is not asked: a float operation's takes seconds to work out)
           (canon (and (rec-names-p (append reads writes) (isel::insn-canon insn)) (isel::insn-canon insn)))
           (parts (multiple-value-list (rec-run-of canon)))
           (run (second parts))
           (pass (first run))
           (times (second run))
           (acts (let ((w (when canon
                            (let ((isel::*pure-fns* (isel::guest-readers state)))
                              (isel::guest-writes insn nil :canon (first parts))))))
                   (if (rassoc :unknown w) nil w)))
           (access (cdr (find-if (lambda (w) (and (eq (caar w) :effect) (or (member (cadar w) reads) (member (cadar w) writes))))
                                 acts)))
           (regs (remove-if-not (lambda (w) (eq (caar w) :reg)) acts)))
      (labels ((bare (x bits)           ; X without the wraps that keep its low BITS
                 (if (and (consp x) (eq (car x) 'wrap) (integerp (second x)) (>= (second x) bits)) (bare (third x) bits) x))
               ;; X without its wraps, and how many of its low N bits they keep
               (cut (x n) (if (and (consp x) (eq (car x) 'wrap) (integerp (second x))) (cut (third x) (min n (second x))) (values x n)))
               ;; what a register gets where the access raised nothing, the same two
               (gets (w) (multiple-value-bind (x n) (cut (cdr w) reg-bits)
                           (if (and (consp x) (eq (car x) 'if) (equal (second x) `(= ,raised 0))) (cut (third x) n) (values x n))))
               (reg-of (x) (and (consp x) (eq (car x) :reg) (symbolp (second x)) (second x)))
               (static-p (x) (cond ((consp x) (and (not (member (car x) '(:reg :rf :slot))) (every #'static-p (cdr x))))
                                   ((symbolp x) (assoc x (insn-fields insn)))
                                   (t t)))
               (one (op width x) (and (consp x) (eq (car x) op) (eql (second x) width)))
               ;; X without the pass's own part: (+ REST STEP), STEP the pass times ITS
               (at-pass (x its) (and (consp x) (eq (car x) '+) (= (length x) 3)
                                     (let ((step (bare (third x) ea-bits)))
                                       (if (eql its 1)
                                           (eq step pass)
                                           (and (consp step) (eq (car step) '*) (= (length step) 3)
                                                (member its (cdr step)) (member pass (cdr step)))))
                                     (second x))))
        (let* ((address (and (consp access) (bare (second access) ea-bits)))
               (store (and access (member (car access) writes) t))
               (width (and access (nth (position (car access) (if store writes reads)) sizes)))
               (sum (if run (and width (bare (at-pass address (floor width 8)) ea-bits)) address))
               (update (find-if (lambda (w) (multiple-value-bind (x n) (gets w) (and (= n word) (equal x sum)))) regs))
               (value (find-if-not (lambda (w) (eq w update)) regs))
               (base (and (consp sum) (eq (car sum) '+) (= (length sum) 3) (second sum)))
               (zero (and (consp base) (eq (car base) 'if) (eql (third base) 0)
                          (equal (second base) `(= ,(reg-of (fourth base)) 0))))
               (field (reg-of (if zero (fourth base) base)))
               (index (and field (reg-of (bare (third sum) ea-bits))))
               (x (if store (bare (third access) width) (and value (gets value)))) (signed nil) (swap nil)
               (stored nil) (loaded nil))
          (when (and access value (not store))
            (let ((n (nth-value 1 (gets value))))
              (if (one 'sext width x)
                  (setq signed t x (and (= n word) (bare (third x) width)))
                  (when (< n width) (setq x nil)))))
          (when (one 'bswap width x) (setq swap t x (bare (third x) width)))
          ;; the register stored or loaded: a field's; in a run, the field's + the pass
          (if run
              (setq stored (and store (consp x) (eq (car x) :reg) (at-pass (second x) 1))
                    loaded (and value (at-pass (cadar value) 1)))
              (setq stored (and store (reg-of x))
                    loaded (and value (cadar value))))
          (and field (= (length acts) (+ 1 (length regs))) (= (length regs) (+ (if update 1 0) (if store 0 1)))
               (or index (static-p (third sum)))
               (if store stored (and loaded (equal x access)))
               (or (null update) (and (not zero) (eq (cadar update) field)))
               ;; a run's address is taken before its loop: a load's pass names no register but the one it writes,
               ;; which may be the address's
               (or (null run) (and (not update) (static-p times) (or store (= (rec-count-of :reg (cddr (rec-loop-of canon))) 1))))
               (append (list :width width :store store :signed signed :swap swap
                             :value (if store stored loaded) :base field :base-zero zero
                             :index index :disp (if index 0 (third sum)) :update (and update t))
                       (and run (list :count times)))))))))

;;; (define-rec-access-emitter (NAME at i insn step-addr) ISA :decode D [:without (KEY ...)] [:when TEST] :temps N
;;; EMIT ...): the machine's way to run an instruction that is one access of memory (REC-ACCESS-OF) as native code, for
;;; DEFINE-REC-GUEST's :emit-mem; D is the ISA's decoder. EMIT writes it, at AT, for the instruction INSN, the I-th,
;;; whose interpreter is at STEP-ADDR, with the access's facts bound: WIDTH, STORE SIGNED SWAP UPDATE BASE-ZERO INDEXED
;;; (0 or 1), VALUE BASE INDEX (register numbers) and DISP (its low 32 bits), and PASSES, a run's :count (1 for one
;;; access): a run's pass k has register VALUE + k at the address + k * the bytes. An access that has one of :without's facts,
;;; and any while TEST is false, stays the interpreter's. N: the registers that EMIT asks for.

(defmacro define-rec-access-emitter ((name at i insn step-addr) isa (&key decode without when temps) &body emit)
  "NAME, the emitter of ISA's accesses of memory (above)"
  (let ((cases nil) (state (isa-state (find-isa isa))))
    (dolist (n (isa-insn-list isa))
      (let ((a (and (rec-only-memory-p n state nil :stores t) (rec-access-of n state))))
        (when (and a (notany (lambda (k) (getf a k)) without))
          (labels ((field (f) (let ((d (assoc f (insn-fields n)))) `(ldb (byte ,(third d) ,(second d)) ,insn)))
                   (of-fields (x) (sublis (mapcar (lambda (d) (cons (first d) (field (first d)))) (insn-fields n)) x))
                   (bit (k) (if (getf a k) 1 0)))
            (let ((facts `(setq width ,(getf a :width) store ,(bit :store) signed ,(bit :signed) swap ,(bit :swap)
                                update ,(bit :update) base-zero ,(bit :base-zero) indexed ,(bit :index)
                                value ,(field (getf a :value)) base ,(field (getf a :base))
                                index ,(if (getf a :index) (field (getf a :index)) 0)
                                disp ,(of-fields (if (eql (getf a :disp) 0) 0 `(wrap 32 ,(getf a :disp))))
                                passes ,(of-fields (or (getf a :count) 1)))))
              (let ((c (find facts cases :key #'second :test #'equal)))
                (if c (push (insn-index n) (first c)) (push (list (list (insn-index n)) facts) cases))))))))
    (unless cases (error "define-rec-access-emitter: no instruction of ~S is one access of memory without ~S" isa without))
    `(defun ,name (,at ,i ,insn ,step-addr emit)
       "the access of memory INSN as native code, or with EMIT nil the registers it takes; nil: not one of these"
       (declare (type u64 ,at ,step-addr) (type u32 ,i ,insn))
       (let ((width 0) (store 0) (signed 0) (swap 0) (update 0) (base-zero 0) (indexed 0) (value 0) (base 0) (index 0) (disp 0)
             (passes 1))
         (declare (type u8 store signed swap update base-zero indexed value base index passes) (type u32 width disp)
                  (ignorable signed swap indexed index passes))
         ,@(if when
               `((when ,when (case (,decode ,insn) ,@(nreverse cases) (t nil))))
               `((case (,decode ,insn) ,@(nreverse cases) (t nil))))
         (cond ((= width 0) nil)
               (emit ,@emit t)
               (t (unless (and (= base-zero 1) (= base 0)) (rec-count base))
                  (when (= indexed 1) (rec-count index))
                  (dotimes (k passes) (rec-count (+ value k)))
                  (rec-note-feat (if (= store 1) +rec-feat-store+ +rec-feat-load+))
                  (rec-need-temps ,temps)
                  t))))))

(defmacro define-rec-run-loops (guest &key step (run-chain 'host-code-run-chain) no-block-at key-fn ib-override step-pos fastmem weak-call)
  "GUEST's run loops and their reference (above)"
  (let* ((c (guest-context guest))
         (state (getf c :state))
         (ib (or ib-override (getf c :insn-bytes)))
         (pc (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" guest))
         (npc (rec-guest-place (getf (find-control state) :npc) "npc (DEFCONTROL :npc)" guest))
         (exc (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" guest))
         (hooked (assoc guest *rec-guest-hooked*))
         (weak-call (or weak-call (cdr (assoc guest *rec-guest-weak-call*))))
         (exc-tbl (and weak-call (find-exceptions state nil)))
         (syscall-exc (and exc-tbl (assoc :syscall (core::exct-kinds exc-tbl))
                           (core::exception-code exc-tbl :syscall nil)))
         (mode (cdr (assoc guest *rec-guest-mode*)))
         (key-fn (or key-fn mode))
         (key-expr (if key-fn `(,key-fn cpu) 'pc))
         (post-key-expr (if key-fn `(,key-fn cpu) pc))
         (none #xFFFFFFFFFFFFFFFF)
         (fm-on (and fastmem (not (build-has :rec-small)) (member (rec-host-key) '(:x86-64 :a64))))
         (gpr-rf (and fm-on (find-if (lambda (f) (and (eq (core::rf-role f) :gpr) (core::rf-slot f)))
                                     (core::find-regs state nil))))
         (gpr-slot (and gpr-rf (core::rf-slot gpr-rf)))
         (gpr-cnt (and gpr-rf (if (integerp (core::rf-count gpr-rf)) (core::rf-count gpr-rf) 32)))
         (vec-rf (and fm-on (find-if (lambda (f)
                                       (and (not (eq (core::rf-role f) :gpr))
                                            (not (core::rf-alias f))
                                            (core::rf-slot f)
                                            (eql (core::rf-width f) 128)
                                            (integerp (core::rf-count f))
                                            (> (core::rf-count f) 1)))
                                     (core::find-regs state nil))))
         (vec-slot (and vec-rf (core::rf-slot vec-rf)))
         (vec-cnt (and vec-rf (core::rf-count vec-rf)))
         (vec-field (and vec-slot
                         (let ((pfx (concatenate 'string (symbol-name state) "-"))
                               (sn (symbol-name vec-slot)))
                           (when (and (> (length sn) (length pfx))
                                      (string= sn pfx :end1 (length pfx)))
                             (intern (subseq sn (length pfx)) (symbol-package state)))))))
    (unless hooked
      (error "define-rec-run-loops: ~S has no DEFINE-REC-GUEST before it" guest))
    (unless (and (integerp ib) step)
      (error "define-rec-run-loops: ~S needs a fixed instruction size (DEFCONTROL :insn-bytes ~S) and :step" guest ib))
    (when (and weak-call (null syscall-exc))
      (error "define-rec-run-loops: ~S has :weak-call ~S but ~S has no :syscall in DEFEXCEPTIONS"
             guest weak-call state))
    `(progn
       (define-rec-switch)
       ,@(when fm-on
           `((define-rec-fault-map :vec ,(and vec-slot vec-field t))
             (declaim (type u8 *rec-fastmem-armed*) (type u64 *rec-fastmem-faults*))
             (defparameter *rec-fastmem-armed* 0 "1 once host-code-fastmem-set has been enabled")
             (defparameter *rec-fastmem-faults* 0 "count of mid-block FastMem bailouts recovered via interpreter")
             (defun rec-fm-recover-cpu (cpu)
               "recover exact architectural state from a mid-block FastMem fault and step the 1 faulting instruction"
               (declare (type ,state cpu))
               (let ((off (host-code-fault-off))
                     (pre (host-code-fault-retired))
                     (idx 0)
                     (fpc 0)
                     (ok 0))
                 (declare (type u32 off pre idx) (type u64 fpc) (type u8 ok))
                 (unless (= off +code-full+)
                   (rec-lock)
                   (let ((b (rec-fm-find off)))
                     (declare (type u32 b))
                     (when (< b +rec-fm-blocks+)
                       (setq ok 1
                             idx (rec-fm-block-insn b off)
                             fpc (rec-fm-block-pc b off))
                       ,@(when gpr-slot
                           `((let ((aat (aref *rec-fm-aat* b))
                                   (an (aref *rec-fm-an* b))
                                   (valid (rec-fm-block-valid b off)))
                               (declare (type u32 aat valid) (type u8 an))
                               (dotimes (k an)
                                 (let* ((pair (aref *rec-fm-alias* (+ aat k)))
                                        (g (ash pair -8))
                                        (r (logand pair #xFF)))
                                   (declare (type u16 pair) (type u32 g r))
                                   (when (and (< g ,gpr-cnt) (logbitp g valid))
                                     (setf (aref (,gpr-slot cpu) g) (host-code-fault-reg r))))))))
                       ,@(when (and vec-slot vec-field)
                           `((let ((vat (aref *rec-fm-vat* b))
                                   (vn (aref *rec-fm-vn* b))
                                   (vvalid (rec-fm-block-vvalid b off))
                                   (vbase (slot-offset ,state ,vec-field))
                                   (vend (+ (slot-offset ,state ,vec-field) ,(* vec-cnt 16))))
                               (declare (type u32 vat vvalid vbase vend) (type u8 vn))
                               (dotimes (k vn)
                                 (let* ((voff (aref *rec-fm-voff* (+ vat k)))
                                        (vr (aref *rec-fm-vreg* (+ vat k)))
                                        (s (ash vr -8))
                                        (xr (logand vr #xFF)))
                                   (declare (type u32 voff s xr) (type u16 vr))
                                   (when (and (logbitp s vvalid) (>= voff vbase) (< voff vend)
                                              (= (logand (- voff vbase) 15) 0))
                                     (let ((vg (ash (- voff vbase) -4))
                                           (lo (host-code-fault-vreg-lo xr))
                                           (hi (host-code-fault-vreg-hi xr)))
                                       (declare (type u32 vg) (type u64 lo hi))
                                       (when (< vg ,vec-cnt)
                                         (setf (aref (,vec-slot cpu) vg)
                                               (logior (the (unsigned-byte 128) lo)
                                                       (ash (the (unsigned-byte 128) hi) 64)))))))))))))
                   (host-rec-unlock))
                 (when (= ok 0)
                   (host-write-string "rec: FastMem fault outside known fault-map block")
                   (host-newline)
                   (return-from rec-fm-recover-cpu 0))
                 (setf ,pc fpc ,npc fpc)
                 (host-rec-pending-set +code-full+ 0 0)
                 (setq *rec-fastmem-faults* (wrap 64 (+ *rec-fastmem-faults* 1)))
                 (,step cpu)
                 (wrap 32 (+ pre idx 1))))))

       (defun rec-link-pending (pc slot)
         "the run at PC (its block in SLOT) follows the exit the last run returned from: that exit's cell
          names this block, unless a drop came in between, or the block starts with a hook, which a run
          loop dispatches itself. The exit is this host thread's (host-rec-pending-cell)"
         (declare (type u64 pc) (type u32 slot))
         (let ((cell (host-rec-pending-cell)))
           (when (and (/= cell +code-full+) (= pc (host-rec-pending-pc)) (= (host-rec-pending-gen) *rec-gen*)
                      (> (aref *rec-len* slot) 0)
                      ,@(when (cdr hooked) '((= (aref *rec-hook* slot) 0))))
             (host-code-link cell (aref *rec-entry* slot) ,(if mode '(rec-key-pc pc) 'pc) (aref *rec-len* slot))))
         (host-rec-pending-set +code-full+ 0 0)
         nil)

       (defun rec-chain-room (stop max len)
         "the instructions a run that starts with a block of LEN may take through links: MAX when no linked
          block can hold STOP, else LEN (the first block alone). None can when STOP is none (all ones) or an
          address where no block is entered (NO-BLOCK-AT): the run loop never enters a block at STOP, so no
          cell names one there"
         (declare (type u64 stop) (type u32 max len))
         (if (or (= stop ,none) ,@(loop for a in no-block-at collect `(= stop ,a))) max len))

       (defun rec-run-one (cpu stop max)
         "run the block at pc, and the blocks its exits link to while they fit in MAX and cannot pass STOP;
          when the block would pass STOP or MAX (> 0), interpret its instructions up to them instead -> the
          instructions run"
         (declare (type ,state cpu) (type u64 stop) (type u32 max))
         ,@(when fm-on '((when (= *rec-fastmem-armed* 0) (setq *rec-fastmem-armed* 1) (host-code-fastmem-set 1))))
         (let* ((pc ,pc) (key ,key-expr) (slot (rec-lookup key)) (len (aref *rec-len* slot)))
           (rec-link-pending key slot)
           (if (and (<= len max) (or (= stop ,none) (not (rec-block-passes-p slot pc (+ pc (* ,ib len)) stop))))
               (progn
                 (let ((n (with-rec-entries (,state cpu)
                            (,run-chain (aref *rec-entry* slot) cpu (rec-chain-room stop max len)))))
                   (declare (type u32 n))
                   ,@(when fm-on
                       `((when (= n +code-full+)
                           (setq n (rec-fm-recover-cpu cpu))
                           (host-rec-count-add +rec-count-entered+ 1)
                           (host-rec-count-add +rec-count-ran+ n)
                           (return-from rec-run-one n))))
                   (host-rec-count-add +rec-count-entered+ 1)
                   (when (> n len) (host-rec-count-add +rec-count-linked+ 1))
                   (host-rec-count-add +rec-count-ran+ n)
                   (host-rec-count-add +rec-count-ran-native+ (host-code-chain-native))
                   (host-rec-count-add +rec-count-probed+ (host-code-chain-probed))
                   (host-rec-pending-set (host-code-last-cell) ,post-key-expr *rec-gen*)
                   n))
               ;; the block at each next address reaches at least as far as this one, so it would not
               ;; fit either: stepping here rather than through the run loop translates none of them
               (let ((n 0))
                 (declare (type u32 n))
                 (loop
                   (,step cpu)
                   (setq n (+ n 1))
                   (when (or (>= n max) (>= n len) (= ,pc stop) (/= ,exc 0)
                             (/= ,pc (wrap 64 (+ pc (* ,ib n)))))
                     (return n)))))))

       (defun rec-run-until-hook (cpu stop max)
         "run recompiled blocks up to MAX instructions, stopping before a block that starts with a hook
          (*rec-hook*), at STOP, on an exception, or when stale code awaits a drop (*rec-stale*) -> how many ran"
         (declare (type ,state cpu) (type u64 stop) (type u32 max))
         ,@(when fm-on '((when (= *rec-fastmem-armed* 0) (setq *rec-fastmem-armed* 1) (host-code-fastmem-set 1))))
         (with-rec-entries (,state cpu)
           (let ((total 0))
             (declare (type u32 total))
             (loop
               (when (or (>= total max) (= ,pc stop) (/= ,exc 0) (/= *rec-stale* 0)) (return total))
               (let* ((pc ,pc) (key ,key-expr) (slot (rec-lookup key)) (len (aref *rec-len* slot)) (rem (- max total)))
                 (declare (type u32 slot len rem))
                 (rec-link-pending key slot)
                 ,@(when (cdr hooked)
                     '((when (/= (aref *rec-hook* slot) 0) (return total))))
                 (let ((n (if (and (<= len rem) (or (= stop ,none) (not (rec-block-passes-p slot pc (+ pc (* ,ib len)) stop))))
                              (let ((k (,run-chain (aref *rec-entry* slot) cpu (rec-chain-room stop rem len))))
                                (declare (type u32 k))
                                ,@(when fm-on
                                    `((if (= k +code-full+)
                                          (let ((rk (rec-fm-recover-cpu cpu)))
                                            (declare (type u32 rk))
                                            (host-rec-count-add +rec-count-entered+ 1)
                                            (host-rec-count-add +rec-count-ran+ rk)
                                            rk)
                                          (progn
                                            (host-rec-count-add +rec-count-entered+ 1)
                                            (when (> k len) (host-rec-count-add +rec-count-linked+ 1))
                                            (host-rec-count-add +rec-count-ran+ k)
                                            (host-rec-count-add +rec-count-ran-native+ (host-code-chain-native))
                                            (host-rec-count-add +rec-count-probed+ (host-code-chain-probed))
                                            (host-rec-pending-set (host-code-last-cell) ,post-key-expr *rec-gen*)
                                            k))))
                                ,@(unless fm-on
                                    `((host-rec-count-add +rec-count-entered+ 1)
                                      (when (> k len) (host-rec-count-add +rec-count-linked+ 1))
                                      (host-rec-count-add +rec-count-ran+ k)
                                      (host-rec-count-add +rec-count-ran-native+ (host-code-chain-native))
                                      (host-rec-count-add +rec-count-probed+ (host-code-chain-probed))
                                      (host-rec-pending-set (host-code-last-cell) ,post-key-expr *rec-gen*)
                                      k)))
                              (let ((k 0))
                                (declare (type u32 k))
                                (loop
                                  (,step cpu)
                                  (setq k (+ k 1))
                                  (when (or (>= k rem) (>= k len) (= ,pc stop) (/= ,exc 0)
                                            (/= ,pc (wrap 64 (+ pc (* ,ib k)))))
                                    (return k)))))))
                   (declare (type u32 n))
                   (if (> n 0)
                       (setq total (+ total n))
                       (progn (,step cpu) (setq total (+ total 1))))))))))

       (defun rec-run (cpu stop max)
         "the interpreter's run contract (until pc = STOP, an exception is pending or MAX instructions ran
          -> the number run), with recompiled blocks; with *rec-enabled* 0, interpreted"
         (declare (type ,state cpu) (type u64 stop) (type u32 max))
         (let ((n 0))
           (declare (type u32 n))
           (loop
             (when (or (= ,pc stop) (/= ,exc 0) (>= n max)) (return n))
             (when (/= *rec-stale* 0) (rec-drop-stale))
             (if (= *rec-enabled* 0)
                 (progn (,step cpu) (setq n (+ n 1)))
                 (let ((k (rec-run-one cpu stop (- max n))))
                   (declare (type u32 k))
                   (if (> k 0)
                       (setq n (+ n k))
                       (progn (,step cpu) (setq n (+ n 1)))))))))

       ,@(when weak-call
           `((defun rec-run-weak (cpu stop max)
               "host-mode REC-RUN with direct :WEAK-CALL dispatch on :syscall without exiting to OS-STEP"
               (declare (type ,state cpu) (type u64 stop) (type u32 max))
               (let ((n 0))
                 (declare (type u32 n))
                 (loop
                   (when (or (= ,pc stop) (/= ,exc 0) (>= n max)) (return n))
                   (when (/= *rec-stale* 0) (rec-drop-stale))
                   (if (= *rec-enabled* 0)
                       (progn (,step cpu) (setq n (+ n 1)))
                       (let ((k (rec-run-one cpu stop (- max n))))
                         (declare (type u32 k))
                         (if (> k 0)
                             (setq n (+ n k))
                             (progn (,step cpu) (setq n (+ n 1))))))
                   (when (and (= ,exc ,syscall-exc) (< n max))
                     (let ((w (,weak-call cpu)))
                       (declare (type u8 w))
                       (cond ((= w 1) (setq n (+ n 1)))
                             ((= w 2) (return (+ n 1)))
                             (t (return n))))))))))

       ;; the reference of host-code-run (hosts.lisp): what the block's code does, by the interpreter
       (define-rec-reference-run ,state ,pc ,key-expr ,(if step-pos '(rec-step cpu 0 n) '(rec-step cpu 0)))

       ;; the reference of the chain: the blocks run as above, one after the other through the cells, as
       ;; the exits' code takes them. An exit is the normal end when every instruction the interpreter stood
       ;; in for went on to the next one (a native branch ends the block normally)
       (declaim (type u8 *ref-normal*))
       (defparameter *ref-normal* 0)

       (defun rec-reference-block (slot cpu)
         "the block in SLOT run by the interpreter -> its instructions; *ref-normal* 1 when it ended normally"
         (let ((len (aref *rec-len* slot)) (mask (aref *rec-mask* slot)) (n 0))
           (setq *ref-normal* 1)
           (loop
             (when (>= n len) (return n))
             (let ((leave ,(if step-pos '(rec-step cpu 0 (+ *ref-chain-total* n)) '(rec-step cpu 0))))
               (setq n (+ n 1))
               (when (or (/= *rec-stale* 0) (and leave (not (logbitp (- n 1) mask))))
                 (setq *ref-normal* 0)
                 (return n))))))

       (defun rec-reference-chain (entry cpu left)
         (setq *ref-chain-total* 0 *ref-chain-left* left *ref-chain-last* +code-full+ *ref-chain-native* 0
               *ref-chain-probed* 0)
         (let* ((pc ,pc) (slot (rec-slot ,key-expr)))
           (declare (ignorable pc))
           (unless (= (aref *rec-entry* slot) entry)
             (error "no block at ~X has entry ~D" ,pc entry))
           (loop
             (let* ((mask (aref *rec-mask* slot)) (n (rec-reference-block slot cpu))
                    (native (logcount (if (>= n 64) mask (logand mask (- (ash 1 n) 1))))))
               (when (= *ref-normal* 0)
                 ;; an early exit: the instruction that left was interpreted
                 (setq *ref-chain-native* (+ *ref-chain-native* native))
                 (return (+ *ref-chain-total* n)))
               (setq *ref-chain-total* (+ *ref-chain-total* n) *ref-chain-left* (- *ref-chain-left* n)
                     *ref-chain-native* (+ *ref-chain-native* native))
               ;; a block with no link ends the chain
               (when (= (aref *rec-cell* slot) +code-full+) (return *ref-chain-total*))
               (let* ((cell (aref *rec-cell* slot)) (e (aref *ref-link-entry* cell))
                      (pc ,pc) (key ,key-expr) (at ,(if mode '(rec-key-pc key) 'key))) ; a cell holds the address alone
                 (declare (ignorable pc))
                 (cond
                   ((= e 0) (setq *ref-chain-last* cell) (return *ref-chain-total*))
                   ((= (aref *ref-link-pc* cell) at)
                    (if (<= (aref *ref-link-len* cell) *ref-chain-left*)
                        (setq slot (rec-slot key))
                        (progn (setq *ref-chain-last* cell) (return *ref-chain-total*))))
                   ,@(unless (rec-i386-p)
                       `((t (let* ((c1 (+ cell 1)) (e1 (aref *ref-link-entry* c1)))
                              (cond ((and (/= e1 0) (= (aref *ref-link-pc* c1) at) (<= (aref *ref-link-len* c1) *ref-chain-left*))
                                     (setq slot (rec-slot key)))
                                    ;; both ways name other blocks: the table probe, where the exit has one
                                    ((and (/= e1 0) (/= (aref *ref-link-pc* c1) at)
                                          (/= (rec-reference-probe cell key) +code-full+))
                                     (setq slot (rec-slot key)))
                                    (t (setq *ref-chain-last* c1) (return *ref-chain-total*)))))))
                   ,@(when (rec-i386-p)
                       `((t (setq *ref-chain-last* cell) (return *ref-chain-total*)))))))))))))

;;; ---- an instruction's interpreter entry -------------------------------------------------------------------
;;; (rec-step-body-of STATE FN [:before FORM] [:leave FORM]): one instruction (its function FN) as the ISA's step
;;; runs it, the decoding done, in an entry of (cpu insn) (DEFINE-REC-GUEST's :step): true when the block must be
;;; left, as the step's own pc and exception say: an exception (DEFEXCEPTIONS :place), or pc (DEFCONTROL :pc) not
;;; the next instruction's (:insn-bytes on). BEFORE runs first and LEAVE is or'ed in: a machine's hooks (the
;;; GameCube's clock), its glue's. (define-rec-step-entry STATE STEP): REC-STEP, C name rec_step, the same test
;;; around STEP, the interpreter's step that decodes (an entry for a word no instruction decodes).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-step-facts (state &optional insn-bytes)
    "(values pc-place exception-place insn-bytes) of STATE, its places read from CPU"
    (values (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" state)
            (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state)
            (or insn-bytes (getf (find-control state) :insn-bytes)))))

(defmacro rec-insn-step (state fn &optional insn-bytes)
  "one instruction of STATE's ISA (its function FN) as the step runs it, INSN its word"
  (multiple-value-bind (pc exc ib) (rec-step-facts state insn-bytes)
    (declare (ignore pc))
    `(with-isa (,state)
       (step-begin ,ib)
       (,fn cpu insn)
       (when (= ,exc 0)
         (step-end)))))

(defmacro rec-step-body-of (state fn &key before leave insn-bytes)
  (multiple-value-bind (pc exc ib) (rec-step-facts state insn-bytes)
    `(with-isa (,state)
       (let ((pc ,pc))
         ,@(when before (list before))
         (rec-insn-step ,state ,fn ,ib)
         (or (/= ,exc 0) (/= ,pc (wrap 64 (+ pc ,ib))) ,@(when leave (list leave)))))))

(defmacro define-rec-step-entry (state step &key insn-bytes step-pos)
  (multiple-value-bind (pc exc ib) (rec-step-facts state insn-bytes)
    (if step-pos
        `(define-entry rec-step "rec_step" (cpu insn pos)
           (declare (type ,state cpu) (type ,(rec-word-type state ib) insn) (type u32 pos) (ignore insn pos))
           (let ((pc ,pc))
             (,step cpu)
             (or (/= ,exc 0) (/= ,pc (wrap 64 (+ pc ,ib))))))
        `(define-entry rec-step "rec_step" (cpu insn)
           (declare (type ,state cpu) (type ,(rec-word-type state ib) insn) (ignore insn))
           (let ((pc ,pc))
             (,step cpu)
             (or (/= ,exc 0) (/= ,pc (wrap 64 (+ pc ,ib)))))))))

;;; ---- an entry for each instruction of an ISA ----------------------------------------------------------------
;;; (define-rec-insn-entries ISA :prefix P :cname C :lambda-list L :declare D :body B ...): for each instruction
;;; of ISA an entry P/NAME, C name C_<index>, of the lambda list L (declarations D), its body (B fn) with B a
;;; macro of the instruction's function: a block calls it with the word decoded when the block was made, so the
;;; run has no fetch and no decoding switch. With :illegal FN, the entry P-ILLEGAL (C_x), (B FN), stands for an
;;; index no instruction has. With :skip-empty t an instruction with no semantics (an empty body: NOP) has no
;;; entry, as a block has nothing to call for it. :address A defines (A index): the entry's address (0: none);
;;; :call K defines (K index . L): the entry run, for a Lisp that runs no machine code.

(defmacro define-rec-insn-entries (isa &key prefix cname lambda-list declare body illegal skip-empty address call)
  (let* ((insns (remove-if (lambda (i) (and skip-empty (null (insn-body i)))) (isa-insn-list isa)))
         (name (lambda (i) (intern (format nil "~A/~A" (symbol-name prefix) (symbol-name (insn-name i)))
                                   (symbol-package prefix))))
         (bad (and illegal (intern (format nil "~A-ILLEGAL" (symbol-name prefix)) (symbol-package prefix)))))
    `(progn
       ,@(loop for i in insns
               collect `(define-entry ,(funcall name i) ,(format nil "~A_~D" cname (insn-index i)) ,lambda-list
                          (declare ,@declare)
                          (,body ,(insn-fn i))))
       ,@(when bad
           `((define-entry ,bad ,(format nil "~A_x" cname) ,lambda-list
               (declare ,@declare)
               (,body ,illegal))))
       (define-rec-entry-group ,(intern (format nil "~A-ENTRIES" (symbol-name prefix)) (symbol-package prefix))
         ,@(loop for i in insns collect (funcall name i))
         ,@(when bad (list bad)))
       ,@(when address
           `((defun ,address (i)
               ,(format nil "the entry of ~(~A~)'s instruction of index I (~A: 0)" isa
                        (if bad "none: the illegal one's" "none"))
               (declare (type (signed-byte 32) i))
               (case i
                 ,@(loop for x in insns collect `(,(insn-index x) (entry-address ,(funcall name x))))
                 (t ,(if bad `(entry-address ,bad) 0))))))
       ,@(when call
           `((defun ,call (i ,@lambda-list)
               ,(format nil "the entry of ~(~A~)'s instruction of index I run" isa)
               (declare (type (signed-byte 32) i) ,@declare)
               (case i
                 ,@(loop for x in insns collect `(,(insn-index x) (,(funcall name x) ,@lambda-list)))
                 (t ,(if bad `(,bad ,@lambda-list) nil)))))))))

;;; ---- host-neutral guest glue from declarations -------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-control-slot (isa key)
    "the state's slot of ISA's DEFCONTROL place KEY (:nnpc) when it is a plain field of the state
     (core's STATE-INT-FIELDS), else nil"
    (let* ((place (getf (find-control isa nil) key))
           (f (and (consp place) (find (car place) (state-int-fields isa) :key #'first))))
      (and f (second f))))

  (defun rec-plans-control-in-state (isa plans)
    "PLANS ((name variant ...) ...) of ISA for a glue that keeps the control in the state and runs an
     instruction after its step's begin (nnpc the step's default already: vu.lisp's fast way). Each control
     goal (isel's frontflow.lisp) is the write of nnpc it folds: a register jump's (:jump-reg 1) value is
     nnpc's; a branch's (:branch T 1 nil) condition C is (:goal NNPC W T), nnpc (W bits) <- T where C is 1
     (gen.lisp). A goal the state's writes do not give leaves its variant out: a branch-likely's (its slot
     skipped, NULLIFY) and one of an ISA whose control has a taken flag or no nnpc field (mips.lisp's glue
     takes those); an instruction with no variant left is left out"
    (let* ((ctrl (find-control isa nil))
           (nnpc (and ctrl (eql (getf ctrl :delay) 1) (null (getf ctrl :taken)) (rec-control-slot isa :nnpc)))
           (width (and ctrl (getf ctrl :addr-width))))
      (flet ((goal (w)
               (let ((target (car w)))
                 (cond ((not (isel:guest-branch-target-p target)) w)
                       ((null nnpc) nil)
                       ((equal target '(:jump-reg 1)) (cons (list :slot nnpc width) (cdr w)))
                       ((and (eq (car target) :branch) (eql (third target) 1) (null (fourth target)))
                        (cons (list :goal nnpc width (second target)) (cdr w)))
                       (t nil)))))
        (loop for (name . variants) in plans
              for keep = (loop for v in variants
                               for ws = (mapcar #'goal (third v))
                               unless (member nil ws)
                                 collect (list* (first v) (second v) ws (cdddr v)))
              when keep collect (cons name keep)))))

  (defun rec-host-tilings (isa &optional state)
    "the tiling plans of ISA (or STATE) for the active recompiler host (*REC-HOST-LAYERS*)"
    (let* ((ih (host-layer (rec-host-key) :isel-host))
           (pkg (find-package :isel))
           (prefixes (remove-duplicates
                      (remove nil (list (symbol-name isa) (and state (symbol-name state))))
                      :test #'string=))
           (fn (loop for p in prefixes
                     thereis (or (let ((s (find-symbol (format nil "~A-~A-VEC-TILINGS" p (symbol-name ih)) pkg)))
                                   (and s (fboundp s) s))
                                 (let ((s (find-symbol (format nil "~A-~A-TILINGS" p (symbol-name ih)) pkg)))
                                   (and s (fboundp s) s)))))
           ;; else an auto pair (DEFINE-AUTO-PAIR, autopair.lisp), or the guest's own layer for any host
           ;; (guest-<isa>.lisp: guest-cbc.lisp's CBC-HOST-TILINGS), given the host
           (auto (and (not fn) (isel:auto-pair-plans-for isa ih)))
           (any (and (not fn) (not auto)
                     (loop for p in prefixes
                           thereis (let ((s (find-symbol (format nil "~A-HOST-TILINGS" p) pkg)))
                                     (and s (fboundp s) s))))))
      (when auto
        (return-from rec-host-tilings auto))
      (when any
        (return-from rec-host-tilings (funcall any ih)))
      (unless fn
        (error "no isel tilings function found for ~S (host ~S): no ~A-~A-TILINGS, and no ~A-HOST-TILINGS of a guest layer"
               isa ih (first prefixes) (symbol-name ih) (first prefixes)))
      (funcall fn)))

  (defun rec-calls-end-block-p (insn)
    "does INSN's semantics call any DEFCALL declared with :end-block t?"
    (let ((found nil))
      (labels ((walk (x)
                 (when (and (not found) (consp x))
                   (when (symbolp (car x))
                     (let ((c (core::find-call (car x) nil)))
                       (when (and c (core::call-end-block-p c))
                         (setq found t))))
                   (unless found (walk (car x)) (walk (cdr x))))))
        (walk (insn-body insn))
        found)))

  (defun rec-ends-and (a b)
    (cond ((or (null a) (null b)) nil)
          ((eq a t) b)
          ((eq b t) a)
          ((equal a b) a)
          (t `(and ,a ,b))))

  (defun rec-ends-or (a b)
    (cond ((eq a t) t)
          ((eq b t) t)
          ((null a) b)
          ((null b) a)
          ((equal a b) a)
          (t `(or ,a ,b))))

  (defun rec-ends-guard-form (insn guard)
    "compile-time form over INSN's decoded fields evaluating static guard GUARD"
    (let* ((*rec-gen-field-readers* (or *rec-gen-field-readers*
                                        (getf (getf (find-control (insn-isa insn) nil) :decoded) :fields)))
           (used (remove-if-not (lambda (f) (isel::mentions-p guard (list (first f))))
                                (insn-fields insn))))
      (if used
          `(let ,(mapcar (lambda (f) `(,(first f) ,(rec-gen-field-expr f))) used)
             ,guard)
          guard)))

  (defun rec-control-write-cond (forms npc-place isa insn)
    "static field condition under which FORMS of ISA instruction INSN write NPC-PLACE,
     t when unconditional or runtime-conditional, nil when unreachable"
    (let ((isel::*field-widths* (isel::guest-field-widths isa insn)))
      (labels ((subst-env (x env)
                 (cond ((symbolp x)
                        (let ((a (assoc x env))) (if a (cdr a) x)))
                       ((atom x) x)
                       ((eq (car x) 'quote) x)
                       ((and (member (car x) '(let let*)) (listp (second x))) x)
                       (t (cons (subst-env (car x) env)
                                (mapcar (lambda (y) (subst-env y env)) (cdr x))))))
               (static-cond-p (x)
                 (and (not (isel::mentions-p x '(:dynamic))) (isel::static-p x)))
               (decided (x)
                 (labels ((fold-bits (e)
                            (cond ((atom e) e)
                                  ((and (eq (car e) 'bit-at) (= (length e) 3) (integerp (third e)) (>= (third e) 0))
                                   (let ((arg (fold-bits (second e))) (pos (third e)))
                                     (multiple-value-bind (lo hi) (isel::const-range arg)
                                       (if (and lo (>= lo 0) (< hi (ash 1 pos))) 0 `(bit-at ,arg ,pos)))))
                                  ((eq (car e) 'quote) e)
                                  (t (cons (car e) (mapcar #'fold-bits (cdr e)))))))
                   (let ((s (isel::simp (fold-bits x))))
                     (cond ((integerp s) (if (/= s 0) :true :false))
                           ((eq s t) :true)
                           ((null s) :false)
                           (t (isel::static-decided s))))))
               (walk (x env)
                 (cond ((atom x) nil)
                       ((eq (car x) 'quote) nil)
                       ((eq (car x) 'progn) (walk-list (cdr x) env))
                       ((eq (car x) 'block) (walk-list (cddr x) env))
                       ((member (car x) '(let let*))
                        (let ((next env) (pre nil))
                          (dolist (b (second x))
                            (when (consp b)
                              (let* ((e (if (eq (car x) 'let*) next env))
                                     (init (second b))
                                     (sub (subst-env init e)))
                                (setq pre (rec-ends-or pre (walk init e)))
                                (push (cons (first b) (if (static-cond-p sub) sub :dynamic)) next))))
                          (rec-ends-or pre (walk-list (cddr x) next))))
                       ((eq (car x) 'setq)
                        (let ((res nil))
                          (loop for (var val) on (cdr x) by #'cddr
                                do (setq res (rec-ends-or res (walk val env)))
                                   (let ((a (assoc var env)))
                                     (when a (setf (cdr a) :dynamic))))
                          res))
                       ((eq (car x) 'setf)
                        (let ((res nil))
                          (loop for (p v) on (cdr x) by #'cddr
                                do (setq res (rec-ends-or res (walk v env)))
                                   (when (and (equal p npc-place) (not (equal v npc-place)))
                                     (setq res t)))
                          res))
                       ((member (car x) '(when unless cond case ecase))
                        (walk (cl-control-desugar-1 x) env))
                       ((eq (car x) 'if)
                        (let ((tsub (subst-env (second x) env)))
                          (if (static-cond-p tsub)
                              (let ((d (decided tsub)))
                                (case d
                                  (:true (walk (third x) env))
                                  (:false (and (cdddr x) (walk (fourth x) env)))
                                  (t
                                    (let ((ct (walk (third x) env))
                                          (ce (and (cdddr x) (walk (fourth x) env)))
                                          (st (isel::simp tsub)))
                                      (cond ((and (null ct) (null ce)) nil)
                                            ((and (eq ct t) (eq ce t)) t)
                                            ((equal ct ce) ct)
                                            (t (rec-ends-or (rec-ends-and st ct)
                                                            (rec-ends-and `(not ,st) ce))))))))
                              (rec-ends-or (walk (third x) env)
                                           (and (cdddr x) (walk (fourth x) env))))))
                       (t (walk-list (cdr x) env))))
               (walk-list (xs env)
                 (let ((res nil))
                   (dolist (x xs res)
                     (setq res (rec-ends-or res (walk x env)))))))
        (walk-list forms nil))))

  (defun rec-auto-ends-guard (insn state)
    "declared block-end condition for INSN on STATE: t (always ends), nil (never ends),
     or a static field guard expression (e.g. (= rd 15), (= (bit-at register-list 15) 1))"
    (cond ((or (rec-always-raises-p insn) (rec-calls-end-block-p insn)) t)
          (t
           (let* ((ctrl (find-control state))
                  (key (if (eql (getf ctrl :delay 0) 0) :npc :nnpc)))
             (when (rec-names-control-p insn state key)
               (let* ((isa (insn-isa insn))
                      (place (getf ctrl key))
                      (canon (if (core:find-predicate isa)
                                 (isel::guest-predicate-canon isa insn 0)
                                 (isel::insn-canon insn))))
                 (rec-control-write-cond canon place isa insn)))))))

  (defun rec-auto-ends-block-p (insn state)
    "declared block-end predicate for INSN on STATE: branches, top-level RAISE, or :end-block DEFCALLs"
    (and (rec-auto-ends-guard insn state) t))

  (defun rec-auto-ends-cases (isa state)
    "the clauses of a CASE on the index of ISA's instruction INSN that say whether it ends its block
     (REC-AUTO-ENDS-GUARD), nil when none does"
    (let ((always nil) (guarded nil))
      (dolist (i (isa-insn-list isa))
        (let ((r (rec-auto-ends-guard i state)))
          (cond ((eq r t) (push (insn-index i) always))
                (r (push `(,(insn-index i) ,(rec-ends-guard-form i r)) guarded)))))
      (append (when always `((,(nreverse always) t))) (nreverse guarded))))

  (defun rec-no-hook-p (insn)
    "default hook predicate: no instruction dispatches a host HLE hook before a block"
    (declare (ignore insn))
    nil)

  (defun rec-one-unit-p (insn)
    "is INSN's encoding (mask and fields) in the first alignment unit of its ISA's word?"
    (let* ((info (find-isa (insn-isa insn)))
           (bits (core::isa-word-bits info))
           (ctrl (core::find-control (insn-isa insn)))
           (unit (* 8 (or (getf ctrl :insn-align)
                          (let ((b (getf ctrl :insn-bytes))) (and (integerp b) b))
                          (ceiling bits 8))))
           (low (max 0 (- bits unit))))
      (and (zerop (ldb (byte low 0) (insn-mask insn)))
           (every (lambda (f) (>= (second f) low)) (insn-fields insn)))))

  (defun rec-plan-reads-memory-p (plan)
    "does PLAN hold an operation on memory ((:mem FORM), the host's view of a guest access)?"
    (and (consp plan)
         (or (eq (car plan) :mem)
             (loop for y on plan thereis (rec-plan-reads-memory-p (car y))))))

  (defun rec-reg-only-variant-p (variant)
    "does VARIANT write registers and state places only, with no memory reads and no trap?"
    (every (lambda (w)
             (and (member (caar w) '(:gpr :gpr-then :rf :slot :field))
                  (not (rec-plan-reads-memory-p (cdr w)))))
           (third variant)))

  (defun rec-non-mem-variant-p (variant)
    "does VARIANT write registers, state places, or npc only, with no memory reads and no trap?"
    (every (lambda (w)
             (and (member (caar w) '(:gpr :gpr-then :rf :slot :field :npc))
                  (not (rec-plan-reads-memory-p (cdr w)))))
           (third variant)))

  (defun rec-filter-block-plans (isa plans &key multi-unit require-cycles)
    "keep non-memory variants of PLANS for DEFINE-REC-BLOCK-GUEST;
     MULTI-UNIT allows multi-unit encodings and :npc writes;
     REQUIRE-CYCLES requires positive integer :cycles when ISA declares :cycles props"
    (let ((allow-multi (or multi-unit (and (getf (find-control isa nil) :decoded) t)))
          (has-cycles-prop (and require-cycles
                                (some (lambda (i) (getf (insn-props i) :cycles))
                                      (isa-insn-list isa)))))
      (loop for (name . variants) in plans
            for insn = (find-insn isa name)
            for cyc = (and insn (getf (insn-props insn) :cycles))
            for kept = (and insn
                            (or allow-multi (rec-one-unit-p insn))
                            (or (not has-cycles-prop) (and (integerp cyc) (> cyc 0)))
                            (remove-if-not (if allow-multi #'rec-non-mem-variant-p #'rec-reg-only-variant-p)
                                           variants))
            when kept collect (cons name kept))))

  (defun rec-filter-one-unit-plans (isa plans)
    "keep only single-unit register/state-only variants of PLANS for variable-length ISA"
    (rec-filter-block-plans isa plans))

  (defun rec-prop-case-clauses (isa prop default)
    "group ISA instruction indices by integer DEFINSN property PROP (omitting DEFAULT) for CASE on decode"
    (let ((groups nil))
      (dolist (i (isa-insn-list isa))
        (let ((v (getf (insn-props i) prop)))
          (when (and (integerp v) (/= v default))
            (let ((cell (assoc v groups)))
              (if cell
                  (push (insn-index i) (cdr cell))
                  (push (list v (insn-index i)) groups))))))
      (loop for (v . idxs) in (sort groups #'< :key #'car)
            collect `(,(nreverse idxs) ,v)))))

(defmacro define-rec-block-guest (guest &rest args)
  "derive emitters and block.lisp hooks for variable-length or machine-loop GUEST;
   accepts an optional positional HOST before keywords :PREFIX, :INSN-BYTES (:props or fn),
   :CYCLES (:props or fn), :EXTRA (prop keyword or fn), and :OUTSIDE-P (fn or form)"
  (let ((host :x86))
    (when (and args (not (member (car args) '(:prefix :insn-bytes :cycles :extra :outside-p))))
      (setq host (pop args)))
    (destructuring-bind (&key (prefix 'rec) insn-bytes cycles extra outside-p) args
      (declare (ignore host))
      (multiple-value-bind (key isa state) (rec-resolve-guest guest)
    (let* ((pkg (symbol-package isa))
           (ctrl (find-control state))
           (decoded (getf ctrl :decoded))
           (decode (or (and decoded (getf decoded :decode))
                       (find-symbol (format nil "~A-DECODE" (symbol-name isa)) pkg)))
           (insn-bytes (or insn-bytes (and decoded (getf decoded :len))))
           (outside-p (or outside-p (and decoded (getf decoded :outside))))
           (ib (getf ctrl :insn-bytes 4))
           (align (or (getf ctrl :insn-align) (if (integerp ib) ib 1)))
           (wt (rec-word-type key ib))
           (pred (core:find-predicate isa))
           (carried (and pred (getf pred :carried)))
           (ends-cases (rec-auto-ends-cases isa state))
           (begin-fn (rec-guest-name prefix "BEGIN"))
           (native-fn (rec-guest-name prefix "NATIVE"))
           (native-p-fn (rec-guest-name prefix "NATIVE-P"))
           (guarded-native (and pred (rec-guest-name prefix "GUARDED-NATIVE")))
           (cond-val (and pred (rec-guest-name prefix "COND-VALUE")))
           (cond-uncond (and pred (rec-guest-name prefix "COND-UNCOND-P")))
           (pred-pos (and pred (rec-guest-name prefix "PRED-POS")))
           (pred-own (and pred (rec-guest-name prefix "PRED-OWN-P")))
           (pred-now (and carried (rec-guest-name prefix "PRED-NOW")))
           (pred-slot (and carried (rec-guest-name prefix "PRED-SLOT")))
           (pred-state (and carried (rec-guest-name prefix "PRED-STATE")))
           (carried-done (and carried (rec-guest-name prefix "CARRIED-DONE")))
           (carried-sync (and carried (rec-guest-name prefix "CARRIED-SYNC")))
           (ends-fn (rec-guest-name prefix "ENDS-BLOCK-P"))
           (multi-unit (or (and insn-bytes t) (and decoded t)))
           (per-insn-cyc (and cycles t)))
      `(progn
         (define-rec-emitters ,key :isa ,isa :prefix ,prefix :decode ,decode
           :plans (rec-filter-block-plans ',isa (rec-host-tilings ',isa ',state)
                                          :multi-unit ,multi-unit :require-cycles ,per-insn-cyc)
           :step (rec-step-address (wrap 32 insn)) :native-p t)
         (defun ,ends-fn (insn)
           (declare (type ,wt insn))
           (or ,@(when ends-cases `((case (,decode insn) ,@ends-cases)))
               ,(if pred
                    `(let* ((pos (,pred-pos insn))
                            (pwidth ,(or (getf pred :width) 4))
                            (puncond ,(or (getf pred :uncond) 14))
                            ,@(when carried
                                `((in-carried (/= (logand ,pred-now ,(getf carried :active-mask)) 0))))
                            (c (cond ,@(when (getf pred :field)
                                         `(((/= pos 255) (ldb (byte pwidth pos) insn))))
                                     ,@(when carried
                                         `((in-carried (ldb (byte ,(or (getf carried :cond-width) (getf pred :width) 4)
                                                                  ,(getf carried :cond-shift))
                                                            ,pred-now))))
                                     (t puncond)))
                            (word ,(if (getf pred :field)
                                       `(if (and (/= pos 255) (not (,pred-own insn)))
                                            (dpb puncond (byte pwidth pos) insn)
                                            insn)
                                       'insn)))
                       (declare ,@(unless (getf pred :field) '((ignorable pos))))
                       ,@(when carried
                           `((setq ,pred-state (if in-carried
                                                   (logior (ash puncond ,(getf carried :cond-shift))
                                                           (logand ,pred-now ,(getf carried :active-mask)))
                                                   0))))
                       (or (and (not (,cond-uncond c)) (= (,cond-val c nil) 255))
                           (not (,native-p-fn word))))
                    `(not (,native-p-fn insn)))))
         (defun rec-insn-bytes (insn)
           (declare (type ,wt insn) ,@(unless insn-bytes '((ignore insn))))
           ,(cond ((null insn-bytes) align)
                  ((eq insn-bytes :props)
                   `(case (,decode insn)
                      ,@(rec-prop-case-clauses isa :insn-bytes align)
                      (t ,align)))
                  (t `(,insn-bytes insn))))
         ,@(when per-insn-cyc
             `((declaim (type (simple-array u32 (,+rec-slots+)) *rec-slot-cost*))
               (defparameter *rec-slot-cost* (make-array +rec-slots+ :element-type 'u32 :initial-element 0)
                 "per-slot packed leading-native totals: bits 0..15 cycles, bits 16..31 extra counter")
               (defun rec-insn-cycles (insn)
                 (declare (type ,wt insn))
                 ,(if (eq cycles :props)
                      `(case (,decode insn)
                         ,@(rec-prop-case-clauses isa :cycles 0)
                         (t 0))
                      `(,cycles insn)))
               (defun rec-insn-extra (insn)
                 (declare (type ,wt insn) ,@(unless extra '((ignore insn))))
                 ,(cond ((null extra) 0)
                        ((keywordp extra)
                         `(case (,decode insn)
                            ,@(rec-prop-case-clauses isa extra 0)
                            (t 0)))
                        (t `(,extra insn))))
               (defun rec-slot-filled (slot)
                 "save packed leading-native cycles and extra counter totals for the block committed into SLOT"
                 (declare (type u32 slot))
                 (setf (aref *rec-slot-cost* slot)
                       (logior (logand *rec-cur-cyc* #xFFFF)
                               (ash (logand *rec-cur-extra* #xFFFF) 16)))
                 nil)))
         (defun rec-block-begin (key)
           (declare (type u64 key) ,@(unless carried '((ignore key))))
           (,begin-fn)
           ,@(when per-insn-cyc
               '((setq *rec-cur-cyc* 0 *rec-cur-extra* 0)))
           ,@(when carried
               `((setq ,pred-now (ldb (byte ,(getf carried :width) ,(or (getf ctrl :addr-width) 32)) key)
                       ,pred-slot ,pred-now)))
           nil)
         (defun rec-delay-branch-p (at insn)
           (declare (type u64 at) (type ,wt insn) (ignore at insn))
           nil)
         (defun rec-hook-p (insn)
           (declare (type ,wt insn) (ignore insn))
           nil)
         (defun rec-outside-p (insn)
           (declare (type ,wt insn) ,@(unless outside-p '((ignore insn))))
           ,(cond ((null outside-p) nil)
                  ((symbolp outside-p) `(,outside-p insn))
                  (t outside-p)))
         (defun rec-count-one (insn)
           (declare (type ,wt insn))
           (unless ,(if guarded-native
                        `(,guarded-native *rec-insn-pc* insn nil)
                        `(,native-fn insn nil))
             (rec-note-feat +rec-feat-fallback+))
           nil)
         (defun rec-emit-one (at i insn)
           (declare (type u64 at) (type u32 i) (type ,wt insn))
           (if ,(if guarded-native `(,guarded-native at insn t) `(,native-fn insn t))
               ,(if per-insn-cyc
                    '(progn (setq *rec-cur-cyc* (+ *rec-cur-cyc* (rec-insn-cycles insn))
                                  *rec-cur-extra* (+ *rec-cur-extra* (rec-insn-extra insn)))
                            t)
                    t)
               (progn ,@(when carried-sync `((,carried-sync)))
                      (rec-emit-fallback at i insn (rec-step-address (wrap 32 insn)))
                      nil)))
         (defun rec-insn-done (insn fallback)
           (declare (type ,wt insn) (type u32 fallback) ,@(unless carried-done '((ignore insn fallback))))
           ,(if carried-done `(,carried-done insn (ldb (byte 8 0) fallback)) nil))
         (defun rec-block-end-sync (at)
           (declare (type u64 at) (ignore at))
           ,(if carried-sync `(,carried-sync) nil))
         (defun rec-block-counted (n)
           (declare (type u32 n))
           n)
         (defun rec-block-end-pc (at)
           (declare (type u64 at) (ignore at))
           nil)))))))

;;; ---- a guest of several instruction sets on one state ---------------------------------------------------------
;;; (define-rec-sets-guest GUEST ...): everything block.lisp and a run loop ask of the recompiler's glue, for a state
;;; whose DEFCONTROL names its instruction sets (:sets) and whose DEFPREDICATE has the condition an instruction runs
;;; under, the state carried from one to the next (:carried: Thumb's ITSTATE) and the flags whose dead writes a block
;;; leaves out (:live-flags). Nothing here names a processor:
;;;
;;;   the block's key          the pc, above its bits the field that picks the sets, above that the carried state
;;;   the sets of a block      those of its field's value; which one a word is of: the longer when it is no shorter unit
;;;   fetch, decode, length    DEFCONTROL's :bytes, :when and :decode
;;;   the emitters             DEFINE-REC-EMITTERS for each set, under its predicate
;;;   where a block ends       REC-AUTO-ENDS-GUARD of the instruction's body
;;;   the interpreter's calls  an entry for each instruction of each set, rec_step_<set>_<index>, decoded when the
;;;                            block was made
;;;   the flags' liveness      block.lisp's REC-FIELDS-BACKWARD with its hooks
;;;
;;; The first pass reads the block as far as it goes when every flag after each instruction is dead, the most its
;;; instructions may be native under, and counts nothing (REC-COUNT-ONE). REC-BLOCK-COUNTED then goes from the last
;;; instruction to the first, each one's dead flags from those after it; one the first pass let the block go on past
;;; as native but which is interpreted under its own, and ends its block when interpreted, ends it there (the flags
;;; after it then all live). Last, each instruction of the block is counted under its dead flags.
;;;
;;; What only the machine knows is macros of its glue, each left out where nothing is to be done:
;;;
;;;   :read (M bits addr)      a read of code (else guest memory in the state's DEFMEM order)
;;;   :begin (M)               a block's translation begins
;;;   :refuse-p (M c insn)     INSN under condition C is the interpreter's whatever its plan
;;;   :done (M insn)           INSN was native
;;;   :outside-p (M insn)      no block may hold the word INSN
;;;   :ends-p (M insn)         the block ends after INSN, *P-LAST-NATIVE* saying whether it is native
;;;   :most form               the instructions the block being made may have at the most, less than +REC-MAX-INSNS+
;;;   :before, :after (M cpu bytes)  around an interpreted instruction of BYTES: :after true leaves the block
;;;   :counted F               a function of the instruction (an insn-info), a model and the form that runs it ->
;;;                            the form with the machine's count

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-sets-cond-reads (isa slot mask)
    "((c bits) ...): the bits of the flags' SLOT that each condition C of ISA's predicate reads: every one of MASK
     where the slot is read whole, or nothing of it is seen"
    (let* ((flags (isel::isa-flag-bit-map isa)) (fields (cdr (assoc slot flags))))
      (loop for (c nil plan view) in (isel::guest-predicate-plans isa (isel::isel-host (host-layer (rec-host-key) :isel-host)))
            when plan
              collect (let ((m 0))
                        (dolist (atom (isel::collect-expr-reads isa view flags nil))
                          (let ((f (assoc atom fields :test #'equal)))
                            (setq m (logior m (if f (ash (1- (ash 1 (third f))) (second f)) mask)))))
                        (list c (if (zerop m) mask m)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-guest-wide-p (state)
    "is STATE's memory, as recompiled code reaches it, the wide space (DEFMEM :space with no :slot)?"
    (let ((m (core::find-mem state nil))) (and (getf m :space) (null (getf m :slot)) t)))
  (defun rec-guest-run-fn (state)
    "the host's function that runs one block of a guest of STATE (hosts.lisp)"
    (if (rec-guest-wide-p state) 'host-code-run-wide 'host-code-run))
  (defun rec-guest-run-chain-fn (state)
    "the host's function that runs a chain of blocks of a guest of STATE (hosts.lisp)"
    (if (rec-guest-wide-p state) 'host-code-run-chain-wide 'host-code-run-chain)))

(core:defmacro-cached define-rec-sets-guest "rec-sets-guest:v1"
    (guest &key (prefix 'rec) read begin refuse-p done outside-p ends-p before after counted most (chain nil))
  "derive from GUEST's DEFCONTROL :sets, DEFPREDICATE and bodies the emitters, block.lisp's hooks and the run of one
   block (above)"
  (:keyed (idioms (and (boundp '*rec-guest-idiom*) (symbol-value '*rec-guest-idiom*))))
  (let* ((context (guest-context guest)) (state (getf context :state)) (pkg (symbol-package state))
         (ctrl (find-control state)) (sets (core::control-sets state)) (aw (getf ctrl :addr-width))
         (field (first (getf ctrl :sets))) (lead (or (find t sets :key (lambda (s) (getf (cdr s) :carried t))) (first sets)))
         (pred (and sets (core:find-predicate (first lead)))) (carried (getf pred :carried))
         (live (and pred (isel::guest-live-flags-mask (first lead)))) (slot (car (first live))) (mask (cdr (first live)))
         (step (find-symbol (format nil "~A-STEP" (symbol-name state)) pkg))
         (order (or (getf (core::find-mem state) :order) :le)))
    (unless (and sets pred carried (= (length live) 1))
      (error "define-rec-sets-guest ~S: its state ~S needs DEFCONTROL's :sets (~S) and a DEFPREDICATE with :carried (~S) and the ~
              :live-flags of one slot (~S): a guest without them is DEFINE-REC-GUEST's or DEFINE-REC-BLOCK-GUEST's"
             guest state sets carried live))
    (multiple-value-bind (mbits mpos) (isel::field-position (first lead) (cons :flag field))
      (labels ((n (x) (rec-guest-name prefix x))
               (var (x) (intern (format nil "*~A-~A*" (symbol-name prefix) x) :rec))
               (key-of (s k &optional d) (getf (cdr s) k d))
               (of (s x) (rec-guest-name (n (symbol-name (first s))) x))
               (decode (s) (or (find-symbol (symbol-name (key-of s :decode (intern (format nil "~A-DECODE" (first s)) pkg))) pkg)
                               (error "define-rec-sets-guest ~S: no decoder of ~S" guest (first s))))
               (modes () (remove-duplicates (mapcar (lambda (s) (key-of s :mode)) sets)))
               (in (v) (remove v sets :key (lambda (s) (key-of s :mode)) :test-not #'eql))
               (unit (v) (reduce #'min (mapcar (lambda (s) (key-of s :bytes)) (in v))))
               ;; CASE on what is one of a few: the last of CLAUSES ((key form) ...) for any other value
               (pick (on clauses)
                 (if (every (lambda (c) (equal (second c) (second (first clauses)))) clauses)
                     (second (first clauses))
                     `(case ,on ,@(butlast clauses) (t ,(second (car (last clauses)))))))
               (by-mode (f) (pick (var "MODE") (mapcar (lambda (v) (list v (funcall f v))) (modes))))
               (by-set (on f) (pick on (mapcar (lambda (s) (list (key-of s :code) (funcall f s))) sets)))
               (entry (s i) (rec-guest-name prefix (format nil "STEP/~A/~A" (symbol-name (first s)) (symbol-name (insn-name i)))))
               (code (bits addr) (if read `(,read ,bits ,addr) `(mem-read ,bits ,addr ,order)))
               (cpu-mode () `(ldb (byte ,mbits ,mpos) (,(intern (format nil "~A-~A" state (first field)) pkg) cpu)))
               (pc () (values (rec-step-facts state 4)))
               (exc () (nth-value 1 (rec-step-facts state 4))))
        (let* ((mode (var "MODE")) (set-of (n "SET-OF")) (decoder (n "DECODE")) (native (n "SET-NATIVE"))
               (now (n "PRED-NOW")) (kept (n "PRED-SLOT")) (sync (n "CARRIED-SYNC")) (cond-now (var "INSN-COND"))
               (last-native (var "LAST-NATIVE")) (count-i (var "COUNT-I")) (block-n (var "BLOCK-N"))
               (words (var "WORDS-AT")) (pcs (var "PCS-AT")) (states (var "CARRIED-AT"))
               (has-carried (some (lambda (s) (and (key-of s :carried t)
                                                   (some (lambda (i) (isel::guest-predicate-carried-written (first s) i))
                                                         (isa-insn-list (first s)))))
                                  sets))
               (max-unit (reduce #'max (mapcar (lambda (s) (key-of s :bytes)) sets)))
               (mode-slot (first field))
               (mode-mask (ash (1- (ash 1 mbits)) mpos))
               (carry-masks (let ((al nil))
                              (when has-carried
                                (dolist (cf (getf carried :fields))
                                  (multiple-value-bind (cbits cpos)
                                      (isel::field-position (first lead) (list :flag (first cf) (second cf)))
                                    (let* ((cslot (first cf))
                                           (cm (ash (1- (ash 1 cbits)) cpos))
                                           (cell (assoc cslot al)))
                                      (if cell
                                          (setf (cdr cell) (logior (cdr cell) cm))
                                          (push (cons cslot cm) al))))))
                              (nreverse al)))
               (mode-slot-mask (logior mode-mask (or (cdr (assoc mode-slot carry-masks)) 0)))
               (extra-carry-masks (remove mode-slot carry-masks :key #'car))
               (set-idioms (when chain
                             (loop for s in sets
                                   for hit = (assoc (first s) idioms)
                                   when hit collect (list (key-of s :code) (intern (format nil "~A-TRY-EMIT" (cdr hit)) :rec))))))
          `(progn
             (declaim (type u32 ,mode ,cond-now ,count-i ,block-n) (type u8 ,last-native)
                      (type (simple-array u32 (,+rec-max-insns+)) ,words ,states)
                      (type (simple-array u64 (,+rec-max-insns+)) ,pcs))
             (define-tls ,mode ,cond-now ,count-i ,block-n ,last-native ,words ,states ,pcs)
             (defparameter ,mode 0 ,(format nil "the block's ~{~(~A~)'s ~(~A~)~}: which instruction sets it is of" field))
             (defparameter ,cond-now ,(or (getf pred :uncond) 14) "the condition of the instruction looked at last")
             (defparameter ,last-native 0 "1: the count pass found the last instruction native")
             (defparameter ,count-i 0 "the instructions the first pass read")
             (defparameter ,block-n 0 "the block's instructions (REC-BLOCK-COUNTED)")
             (defparameter ,words (make-array ,+rec-max-insns+ :element-type 'u32 :initial-element 0)
               "each instruction of the block, as the first pass read it")
             (defparameter ,pcs (make-array ,+rec-max-insns+ :element-type 'u64 :initial-element 0) "its address")
             (defparameter ,states (make-array ,+rec-max-insns+ :element-type 'u32 :initial-element 0)
               "the carried state before it")

             ;; the words of a block
             (defun ,set-of (insn)
               "the instruction set of the word INSN in the block's mode, its number in DEFCONTROL's :sets"
               (declare (type u32 insn) (ignorable insn))
               ,(by-mode (lambda (v)
                           (let ((in (in v)))
                             (if (rest in)
                                 `(if (> insn ,(1- (ash 1 (* 8 (unit v))))) ,(key-of (first in) :code) ,(key-of (second in) :code))
                                 (key-of (first in) :code))))))
             (defun ,decoder (set insn)
               "INSN's index in SET, as the step decodes it"
               (declare (type u8 set) (type u32 insn))
               ,(by-set 'set (lambda (s) `(,(decode s) insn))))
             (defun rec-insn-bytes (insn)
               (declare (type u32 insn) (ignorable insn))
               ,(by-set `(,set-of insn) (lambda (s) (key-of s :bytes))))
             (defun rec-fetch (addr)
               "the instruction at ADDR in the block's mode, a longer one's first unit the high bits"
               (declare (type u64 addr))
               ,(by-mode (lambda (v)
                           (let ((bits (* 8 (unit v))) (long (first (in v))))
                             (if (rest (in v))
                                 `(let ((unit ,(code bits 'addr)))
                                    (if (,(find-symbol (symbol-name (key-of long :when)) pkg) unit)
                                        (logior (ash unit ,bits) ,(code bits `(wrap ,aw (+ addr ,(unit v)))))
                                        unit))
                                 (code bits 'addr))))))

             ,@(when (rec-guest-wide-p state) `((define-rec-wide-space ,state)))

             ;; the emitters: the predicate's part that is the state's, then each set's
             ,@(rec-predicate-emitters (first lead) state prefix :part :shared)
             (defun ,(n "COND-READS") (c)
               "the bits of the flags' slot that condition C reads"
               (declare (type u32 c))
               (case c ,@(rec-sets-cond-reads (first lead) slot mask) (t ,mask)))
             ,@(loop for s in sets
                     collect `(define-rec-emitters ,guest :isa ,(first s) :prefix ,(n (symbol-name (first s))) :decode ,(decode s)
                                ;; a model may have none of a set's instructions (T32)
                                :plans ,(when (isa-insn-list (first s)) `(rec-host-tilings ',(first s) ',state))
                                :step (,(of s "STEP-ADDRESS") insn)
                                :of (:shared ,prefix :carries ,(key-of s :carried t) :cond-var ,cond-now :refuse ,refuse-p
                                     :note-slots (,slot))))
             (defun ,native (at insn emit)
               "INSN at AT natively, under its condition (EMIT: write its code, else count its registers) -> t, or nil
                when it is the interpreter's"
               (declare (type u64 at) (type u32 insn))
               ,(by-set `(,set-of insn) (lambda (s) `(,(of s "GUARDED-NATIVE") at insn emit))))

             ;; the interpreter for one instruction, called from recompiled code: true when the block must be left (an
             ;; exception, the instruction went elsewhere than the next one, or the machine says so)
             (define-entry rec-step "rec_step" (cpu insn)
               (declare (type ,state cpu) (type u32 insn) (ignore insn))
               ,(multiple-value-bind (pc exc) (rec-step-facts state 4)
                  `(let ((pc ,pc))
                     (,step cpu)
                     (or (/= ,exc 0)
                         (/= ,pc (wrap ,aw (+ pc ,(pick (cpu-mode) (mapcar (lambda (v) (list v (unit v))) (modes))))))))))
             ,@(let ((off 0) (entries nil) (set-offs nil)
                     (counts (intern (format nil "*~A-INTERP-COUNTS*" (symbol-name prefix)) :rec))
                     (multi (> (length sets) 1)))
                 (dolist (s sets)
                   (push (cons (first s) off) set-offs)
                   (let ((mx -1))
                     (dolist (i (isa-insn-list (first s)))
                       (let ((idx (insn-index i)))
                         (when (> idx mx) (setq mx idx))
                         (push (cons (+ off idx)
                                     (if multi
                                         (format nil "~(~A~).~(~A~)" (first s) (insn-name i))
                                         (string-downcase (symbol-name (insn-name i)))))
                               entries)))
                     (setq off (+ off mx 1))))
                 (cons `(define-rec-interp-counts ,prefix ,(nreverse entries))
                       (loop for s in sets
                             for base = (cdr (assoc (first s) set-offs))
                             append (loop for i in (isa-insn-list (first s))
                                          for flat-idx = (+ base (insn-index i))
                                          collect
                                          (multiple-value-bind (pc exc) (rec-step-facts state 4)
                                            (let ((len (key-of s :bytes)) (run `(,(insn-fn i) cpu insn)) (it (key-of s :carried t)))
                                              `(define-entry ,(entry s i)
                                                   ,(format nil "rec_step_~(~A~)_~D" (symbol-name (first s)) (insn-index i)) (cpu insn)
                                                 (declare (type ,state cpu) (type u32 insn))
                                                 (setf (aref ,counts ,flat-idx) (wrap 64 (+ (aref ,counts ,flat-idx) 1)))
                                                 (with-isa (,(first s))
                                                   (let ((pc ,pc) ,@(when it `((carried (,(n "CARRIED-READ") cpu)))))
                                                     ,@(when before `((,before cpu ,len)))
                                                     (step-begin ,len)
                                                     ,(if counted (funcall counted i nil run) run)
                                                     (when (= ,exc 0)
                                                       ,@(when it
                                                           `((when (/= (logand carried ,(getf carried :active-mask)) 0)
                                                               (,(n "CARRIED-WRITE") cpu (,(getf carried :advance) carried)))))
                                                       (step-end))
                                                     (or (/= ,exc 0) (/= ,pc (wrap ,aw (+ pc ,len)))
                                                         ,@(when after `((,after cpu ,len)))))))))))))
             ,@(loop for s in sets
                     collect `(defun ,(of s "STEP-ADDRESS") (insn)
                                (declare (type u32 insn) (ignorable insn))
                                (case (,(decode s) insn)
                                  ,@(loop for i in (isa-insn-list (first s))
                                          collect `(,(insn-index i) (entry-address ,(entry s i))))
                                  (t (entry-address rec-step)))))
             (defun rec-step-address (insn)
               "the interpreter entry for INSN in the block's mode: (cpu insn) -> true to leave the block"
               (declare (type u32 insn))
               ,(by-set `(,set-of insn) (lambda (s) `(,(of s "STEP-ADDRESS") insn))))

             (define-rec-entry-group rec-multi-step-entries
               rec-step
               ,@(loop for s in sets append (loop for i in (isa-insn-list (first s)) collect (entry s i))))
             ;; block.lisp's hooks
             (defun rec-block-begin (key)
               "a block's mode and carried state from its KEY; the flags followed through it"
               (declare (type u64 key))
               (,(of lead "BEGIN"))
               (rec-multi-step-entries)
               (setq *rec-pc-mask* #xFFFFFFFFFFFFFFFF
                     *rec-insn-bytes* 0                    ; no one length
                     *rec-fp-chain-word* +rec-fp-reset+    ; a block of another set may come next
                     ,mode (ldb (byte ,mbits ,aw) key)
                     ,now (ldb (byte ,(getf carried :width) ,(+ aw mbits)) key)
                     ,kept ,now
                     ,count-i 0
                     *rec-track-off* (slot-offset ,state ,(intern (symbol-name slot) pkg))
                     *rec-track-mask* ,mask)
               ,@(when begin `((,begin)))
               nil)
             (defun rec-block-end-sync (at) (declare (type u64 at) (ignore at)) (,sync))
             (defun rec-block-end-pc (at) (declare (type u64 at) (ignore at)) nil)
             (defun rec-delay-branch-p (at insn) (declare (type u64 at) (type u32 insn) (ignore at insn)) nil)
             (defun rec-hook-p (insn) (declare (type u32 insn) (ignore insn)) nil)
             (defun rec-outside-p (insn)
               (declare (type u32 insn) (ignorable insn))
               ,(when outside-p `(,outside-p insn)))
             ,@(loop for s in sets
                     collect `(defun ,(of s "ENDS-P") (insn)
                                "may INSN, interpreted, write the next pc?"
                                (declare (type u32 insn) (ignorable insn))
                                (case (,(decode s) insn) ,@(rec-auto-ends-cases (first s) state) (t nil))))
             (defun rec-ends-block-p (insn)
               "after the count pass of INSN: a native instruction ends its block when its variant writes the next pc; an
                interpreted one when it may (its step leaves the block when it does); or where the machine says so"
               (declare (type u32 insn))
               (or ,@(when ends-p `((,ends-p insn)))
                   (if (= ,last-native 1)
                       (= *rec-writes-npc* 1)
                       ,(by-set `(,set-of insn) (lambda (s) `(,(of s "ENDS-P") insn))))))
             (defun rec-insn-done (insn fallback)
               "after INSN (FALLBACK 1: the interpreter ran it): the carried state follows"
               (declare (type u32 insn) (type u8 fallback) (ignorable insn fallback))
               ,@(when done `((when (= fallback 0) (,done insn))))
               ,(by-set `(,set-of insn) (lambda (s) (when (key-of s :carried t) `(,(of s "CARRIED-DONE") insn fallback))))
               nil)
             (defun rec-count-one (insn)
               "the first pass: INSN at *REC-INSN-PC*, kept for REC-BLOCK-COUNTED; native, for where its block ends
                (REC-ENDS-BLOCK-P), when it is with every flag after it dead; nothing counted"
               (declare (type u32 insn))
               (let ((i ,count-i))
                 (declare (type u32 i))
                 (setq *rec-dead-fields* ,mask *rec-counting* 0)
                 (setq ,last-native (if (,native *rec-insn-pc* insn nil) 1 0))
                 (setq *rec-dead-fields* 0 *rec-counting* 1)
                 (when (< i +rec-max-insns+)
                   (setf (aref ,words i) insn (aref ,pcs i) *rec-insn-pc* (aref ,states i) ,now)
                   (setq ,count-i (+ i 1))))
               nil)
             (define-rec-fields-backward)
             (defun rec-field-mask () ,mask)
             (defun rec-field-probe (i dead)
               "instruction I of the block, as the first pass read it, under its condition with the flags DEAD after it: its
                variant counted (when *REC-COUNTING*), its flag writes and reads noted -> true when native"
               (declare (type u32 i dead))
               (setq ,now (aref ,states i) *rec-insn-pc* (aref ,pcs i)
                     *rec-noted-writes* 0 *rec-noted-read* 0 *rec-dead-fields* dead)
               (,native (aref ,pcs i) (aref ,words i) nil))
             (defun rec-writes-sure-p () (,(n "COND-UNCOND-P") ,cond-now))
             (defun rec-gpr-write-sure-p () (rec-writes-sure-p))
             (defun rec-predicate-reads () (,(n "COND-READS") ,cond-now))
             (defun rec-ends-interpreted-p (i)
               (declare (type u32 i))
               (setq ,last-native 0)
               (rec-ends-block-p (aref ,words i)))
             (defun rec-block-counted (n)
               "after the first pass read N instructions: the flags dead after each (REC-FIELDS-BACKWARD); then each
                instruction counted under its dead flags -> the block's instructions"
               (declare (type u32 n))
               (let* ((carried ,now) (end (rec-fields-backward ,(if most `(min n ,most) 'n))))
                 (declare (type u32 carried end))
                 (dotimes (k end)
                   (unless (rec-field-probe k (aref *rec-dead-fields-at* k))
                     (rec-note-feat +rec-feat-fallback+)))
                 (setq *rec-dead-fields* 0 ,now carried ,block-n end)
                 end))
             (defun ,(n "BLOCK-GOES-ON") (at i)
               "the block's I-th instruction, at AT, interpreted, would end its block, and more follow: said, and the run
                stopped (an index past the end of an array: lowered code has no other error). REC-BLOCK-COUNTED ends a
                block at such an instruction; this is its fault"
               (declare (type u64 at) (type u32 i))
               (host-write-string ,(format nil "rec: the ~(~A~) block's instruction " guest)) (host-write-udec i)
               (host-write-string " of ") (host-write-udec ,block-n)
               (host-write-string ", at ") (host-write-hex at ,(ceiling aw 4))
               (host-write-string ", is interpreted and ends its block, but the block goes on past it") (host-newline)
               (setf (aref *rec-dead-fields-at* (+ +rec-max-insns+ i)) 0)
               nil)
             (defun rec-emit-one (at i insn)
               "INSN at AT, the block's I-th: native with the flags dead after it (REC-BLOCK-COUNTED: their commits left
                out, a variant made under their contract allowed), or through the interpreter -> true when native"
               (declare (type u64 at) (type u32 i insn))
               (setq *rec-dead-fields* (if (< i +rec-max-insns+) (aref *rec-dead-fields-at* i) 0))
               (let ((native (,native at insn t)))
                 (setq *rec-dead-fields* 0)
                 (if native
                     t
                     (progn (when (and (< (+ i 1) ,block-n) (progn (setq ,last-native 0) (rec-ends-block-p insn)))
                              (,(n "BLOCK-GOES-ON") at i))
                            (,sync)
                            (rec-emit-fallback at i insn (rec-step-address insn))
                            nil))))

              ;; the run of one block (and chained runs when :chain t)
             (defun rec-key (cpu)
               "the key of the block at CPU's pc: the pc, what picks its instruction sets, the carried state"
               (declare (type ,state cpu))
               (logior ,(pc) (ash ,(cpu-mode) ,aw)
                       ,(if has-carried
                            `(ash (,(n "CARRIED-READ") cpu) ,(+ aw mbits))
                            0)))          ; a model none of whose instructions sets it
             ;; a block's code: uint32_t (*)(state *cpu, uint8_t *mem) -> the instructions run. A Lisp runs no machine
             ;; code: the reference steps the interpreter through the block's instructions with the block's exit rules
             (defhost ,(rec-guest-run-fn state) ((entry u32) (cpu ,state)) u32
               (rec-reference-run entry cpu))
             (define-rec-reference-run ,state ,(pc) (rec-key cpu) (rec-step cpu 0))
             ,@(when chain
                 `((defun rec-links-p () t)
                   (defun rec-link-ways () (if (= *rec-aot* 1) 1 ,(if (rec-i386-p) 1 2)))
                   (defun rec-link-pc-only-p () nil)
                   (defun rec-link-guard-regs () (rec-guard-scratch-mask))
                   (defun rec-self-loop-guest-ok-p () nil)
                   (defun rec-emit-link-guard ()
                     ;; inline guard: live mode must match this block's mode and carried state must be 0
                     (rec-guard-begin-slot32-xor-mask
                       (slot-offset ,state ,(intern (symbol-name mode-slot) pkg))
                       (ash ,mode ,mpos)
                       ,mode-slot-mask)
                     ,@(loop for (cslot . cmask) in extra-carry-masks
                             collect `(rec-guard-or-slot32-mask (slot-offset ,state ,(intern (symbol-name cslot) pkg)) ,cmask))
                     (rec-guard-finish))
                   ,@(when set-idioms
                       `((defun rec-block-idiom-try-emit (pc n)
                           "dispatch verified self-loop idioms for single-set uncarried blocks (never inside carried state)"
                           (declare (type u64 pc) (type u32 n))
                           (when (and (= ,now 0) (>= n 2) (<= n 8))
                             (let ((s0 (,set-of (aref ,words 0))) (same 1))
                               (declare (type u8 s0 same))
                               (dotimes (i n)
                                 (let ((w (aref ,words i)))
                                   (declare (type u32 w))
                                   (unless (= (,set-of w) s0) (setq same 0))
                                   (setf (aref *rjid-words* i) w)))
                               (when (and (= same 1)
                                          (case s0
                                            ,@(loop for (code fn) in set-idioms
                                                    collect `(,code (,fn pc n)))
                                            (t nil)))
                                 (setq *rec-idiom-blocks* (+ *rec-idiom-blocks* 1))
                                 t))))))
                   (declaim (type u32 *rec-pend-mode*))
                   (define-tls *rec-pend-mode*)
                   (defparameter *rec-pend-mode* 0 "the mode of the block whose exit left *rec-pend-cell*")
                   (defhost ,(rec-guest-run-chain-fn state) ((entry u32) (cpu ,state) (left u32)) u32
                     (rec-reference-chain entry cpu left))
                   (defun rec-reference-chain (entry cpu left)
                     (declare (type u32 entry left) (type ,state cpu))
                     (setq *ref-chain-total* 0 *ref-chain-left* left *ref-chain-last* +code-full+ *ref-chain-native* 0
                           *ref-chain-probed* 0)
                     (let ((start-mode ,(cpu-mode)) (slot (rec-slot (rec-key cpu))))
                       (declare (type u32 start-mode slot))
                       (unless (= (aref *rec-entry* slot) entry)
                         (error "no block at ~X has entry ~D" ,(pc) entry))
                       (loop
                         (let ((len (aref *rec-len* slot)) (mask (aref *rec-mask* slot)) (k 0) (early nil))
                           (declare (type u32 len k) (type u64 mask))
                           (loop
                             (when (or early (>= k len)) (return))
                             (let ((leave (rec-step cpu 0)))
                               (setq k (+ k 1))
                               (when (and leave (or (< k len) (not (logbitp (- k 1) mask))))
                                 (setq early t))))
                           (if early
                               (progn (setq *ref-chain-native*
                                            (+ *ref-chain-native* (logcount (logand mask (- (ash 1 (- k 1)) 1)))))
                                      (return (+ *ref-chain-total* k)))
                               (setq *ref-chain-native*
                                     (+ *ref-chain-native* (logcount (if (>= k 64) mask (logand mask (- (ash 1 k) 1)))))
                                     *ref-chain-total* (+ *ref-chain-total* k)
                                     *ref-chain-left* (- *ref-chain-left* k)))
                           (let* ((cell (aref *rec-cell* slot)) (e (aref *ref-link-entry* cell))
                                  (pc ,(pc)) (m ,(cpu-mode))
                                  (c ,(if has-carried `(,(n "CARRIED-READ") cpu) 0)))
                             (declare (type u32 cell e m c))
                             (cond
                               ((or (/= m start-mode) (/= c 0))
                                (setq *ref-chain-last* cell) (return *ref-chain-total*))
                               ((= e 0) (setq *ref-chain-last* cell) (return *ref-chain-total*))
                               ((= (aref *ref-link-pc* cell) pc)
                                (if (<= (aref *ref-link-len* cell) *ref-chain-left*)
                                    (setq slot (rec-slot (rec-key cpu)))
                                    (progn (setq *ref-chain-last* cell) (return *ref-chain-total*))))
                               ((= (rec-link-ways) 2)
                                (let* ((c1 (+ cell 1)) (e1 (aref *ref-link-entry* c1)))
                                  (if (and (/= e1 0) (= (aref *ref-link-pc* c1) pc)
                                           (<= (aref *ref-link-len* c1) *ref-chain-left*))
                                      (setq slot (rec-slot (rec-key cpu)))
                                      (progn (setq *ref-chain-last* c1) (return *ref-chain-total*)))))
                               (t (setq *ref-chain-last* cell) (return *ref-chain-total*))))))))
                   (defun rec-run-chain (cpu max)
                     "run the block at the pc and the blocks its exits link to, within MAX (> 0) instructions -> the
                      instructions run"
                     (declare (type ,state cpu) (type u64 max))
                     (let ((pc ,(pc)) (m ,(cpu-mode)))
                       (declare (type u32 m))
                       (if (/= (logand pc ,(pick 'm (mapcar (lambda (v) (list v (1- (unit v)))) (modes)))) 0)
                           (progn (rec-link-forget) (,step cpu) 1)
                           (let* ((c ,(if has-carried `(,(n "CARRIED-READ") cpu) 0))
                                  (key (rec-key cpu)) (slot (rec-lookup-key pc key)) (len (aref *rec-len* slot)))
                             (declare (type u32 c slot len) (type u64 key))
                             (if (and (> len 0) (<= len max))
                                 (progn
                                   (if (and (= m *rec-pend-mode*) (= c 0))
                                       (rec-link-after key slot len key)
                                       (rec-link-forget))
                                   (let ((ran (with-rec-entries (,state cpu)
                                                (,(rec-guest-run-chain-fn state) (aref *rec-entry* slot) cpu
                                                                                 (wrap 32 (min #xFFFFFFFF max))))))
                                     (declare (type u32 ran))
                                     (setq *rec-pend-mode* m)
                                     (rec-count-chain len ran (rec-key cpu))))
                                 (progn (rec-link-forget) (,step cpu) 1))))))
                   (defun rec-run (cpu stop max)
                     "run until pc = STOP (#xFFFFFFFFFFFFFFFF: none), an exception is pending, or MAX instructions ran ->
                      the instructions run"
                     (declare (type ,state cpu) (type u64 stop max))
                     (let ((total 0))
                       (declare (type u64 total))
                       (loop
                         (when (or (>= total max) (= ,(pc) stop) (/= ,(exc) 0)) (return total))
                         (let ((rem (- max total)))
                           (declare (type u64 rem))
                           (if (= stop #xFFFFFFFFFFFFFFFF)
                               (setq total (+ total (rec-run-chain cpu rem)))
                               (let ((pc ,(pc)) (m ,(cpu-mode)))
                                 (declare (type u32 m))
                                 (if (/= (logand pc ,(pick 'm (mapcar (lambda (v) (list v (1- (unit v)))) (modes)))) 0)
                                     (progn (rec-link-forget) (,step cpu) (setq total (+ total 1)))
                                     (let* ((key (rec-key cpu)) (slot (rec-lookup-key pc key)) (len (aref *rec-len* slot)))
                                       (declare (type u64 key) (type u32 slot len))
                                       (rec-link-forget)
                                       (if (and (> len 0) (<= len rem)
                                                (not (rec-block-passes-p slot (the u64 pc) (+ (the u64 pc) (* ,max-unit len)) stop)))
                                           (setq total (+ total (rec-count-run slot
                                                                  (with-rec-entries (,state cpu)
                                                                    (,(rec-guest-run-chain-fn state)
                                                                     (aref *rec-entry* slot) cpu len)))))
                                           (progn (,step cpu) (setq total (+ total 1))))))))))))))
             (defun rec-run-one (cpu max)
               "run the block at the pc when it fits in MAX (> 0) instructions, else one instruction -> the instructions
                run"
               (declare (type ,state cpu) (type u64 max))
               (let ((pc ,(pc)))
                 (if (/= (logand pc ,(pick (cpu-mode) (mapcar (lambda (v) (list v (1- (unit v)))) (modes)))) 0)
                     (progn (,step cpu) 1) ; the step raises the pc's alignment fault
                     (let* ((slot (rec-lookup-key pc (rec-key cpu))) (len (aref *rec-len* slot)))
                       (if (and (> len 0) (<= len max))
                           ,(if chain
                                `(progn
                                   (rec-link-forget)
                                   (rec-count-run slot
                                     (with-rec-entries (,state cpu)
                                       (,(rec-guest-run-chain-fn state) (aref *rec-entry* slot) cpu len))))
                                `(progn
                                   (setq *rec-entered* (+ *rec-entered* 1))
                                   (rec-count-run slot
                                     (with-rec-entries (,state cpu)
                                       (,(rec-guest-run-fn state) (aref *rec-entry* slot) cpu)))))
                           (progn (,step cpu) 1))))))))))))

(defmacro define-rec-auto-guest (guest &optional (host :x86) &key (prefix 'rec) (chain t))
  "derive and install complete recompiler guest glue for GUEST on HOST from core/ISA declarations"
  (multiple-value-bind (key isa state) (rec-resolve-guest guest)
    (let* ((ctrl (find-control state))
           (raw-ib (getf ctrl :insn-bytes 4))
           (ib (or (and (integerp raw-ib) raw-ib) (isel::guest-insn-bytes isa)))
           (pred (core:find-predicate isa))
           (carried (and pred (getf pred :carried))))
      (let ((decoded (getf ctrl :decoded)))
        (cond
          ((and (not (integerp ib)) decoded)
           (let* ((pkg (symbol-package isa))
                  (step-fn (or (find-symbol (format nil "~A-STEP" (symbol-name isa)) pkg)
                               (find-symbol (format nil "~A-STEP" (symbol-name state)) pkg)))
                  (fetch-fn (getf decoded :fetch))
                  (len-fn (getf decoded :len))
                  (outside-fn (getf decoded :outside))
                  (run-hook (getf decoded :run))
                  (inv-hook (getf decoded :invalidate))
                  (native-p-fn (rec-guest-name prefix "NATIVE-P"))
                  (pc-place (rec-guest-place (getf ctrl :pc) "pc (DEFCONTROL :pc)" state))
                  (exc-place (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state)))
             `(progn
                (define-rec-switch)
                (defun rec-fetch (addr)
                  (declare (type u64 addr))
                  (,fetch-fn addr))
                (define-entry rec-step "rec_step" (cpu insn)
                  (declare (type ,state cpu) (type u32 insn) (ignore insn))
                  (,step-fn cpu)
                  t)
                (define-rec-entry-group rec-decoded-step-entries rec-step)
                (defun rec-step-address (insn)
                  (declare (type u32 insn) (ignore insn))
                  (entry-address rec-step))
                (define-rec-block-guest ,guest ,host :prefix ,prefix
                  :insn-bytes ,len-fn
                  :outside-p ,(if outside-fn
                                  `(or (,outside-fn insn) (not (,native-p-fn insn)))
                                  `(not (,native-p-fn insn))))
                (defhost host-code-run ((entry u32) (cpu ,state)) u32
                  (rec-reference-run entry cpu))
                (defhost host-code-run-chain ((entry u32) (cpu ,state) (left u32)) u32
                  (rec-reference-chain entry cpu left))
                (defun rec-reference-run (entry cpu)
                  (declare (type u32 entry) (type ,state cpu))
                  (let* ((pc ,pc-place) (slot (rec-slot pc)) (len (aref *rec-len* slot)) (n 0))
                    (declare (type u64 pc) (type u32 slot len n))
                    (unless (= (aref *rec-entry* slot) entry) (error "no block at ~X has entry ~D" pc entry))
                    (loop
                      (when (>= n len) (return))
                      (setq n (+ n 1))
                      (,step-fn cpu)
                      (when (/= ,exc-place 0) (return)))
                    n))
                (defun rec-reference-chain (entry cpu left)
                  (declare (type u32 entry left) (type ,state cpu))
                  (let ((tot 0))
                    (declare (type u32 tot))
                    (loop while (> left 0) do
                      (let* ((pc ,pc-place) (slot (rec-slot pc)) (len (aref *rec-len* slot)))
                        (declare (type u64 pc) (type u32 slot len))
                        (when (or (= len 0) (> len left)) (return))
                        (let ((r (rec-reference-run (aref *rec-entry* slot) cpu)))
                          (declare (type u32 r))
                          (setq tot (+ tot r))
                          (if (< r len) (return) (setq left (- left r))))))
                    tot))
                (defun rec-run-one (cpu max)
                  "run the compiled block at PC if it fits in MAX (> 0) instructions and starts natively -> count run, else 0"
                  (declare (type ,state cpu) (type u64 max))
                  (if (or (= *rec-enabled* 0) (= max 0))
                      0
                      (let* ((pc ,pc-place) (w (rec-fetch pc)))
                        (declare (type u64 pc) (type u32 w))
                        (if (or ,@(when outside-fn `((,outside-fn w)))
                                (not (,native-p-fn w)))
                            0
                            (let* ((slot (rec-lookup pc)) (len (aref *rec-len* slot)))
                              (declare (type u32 slot len))
                              (if (and (> len 0) (<= len max))
                                  (progn
                                    (setq *rec-entered* (+ *rec-entered* 1))
                                    (rec-count-run slot (host-code-run (aref *rec-entry* slot) cpu)))
                                  0))))))
                (defun rec-run (cpu max)
                  "run up to MAX instructions using compiled blocks where eligible, falling back to step -> count run"
                  (declare (type ,state cpu) (type u64 max))
                  (let ((total 0))
                    (declare (type u64 total))
                    (loop while (< total max) do
                      (let ((r (rec-run-one cpu (- max total))))
                        (declare (type u32 r))
                        (if (> r 0)
                            (setq total (+ total r))
                            (progn (,step-fn cpu) (setq total (+ total 1))))))
                    total))
                ,@(when run-hook
                    `((defun ,run-hook (cpu max)
                        (declare (type ,state cpu) (type u64 max))
                        (rec-run-one cpu max))))
                ,@(when inv-hook
                    `((defun ,inv-hook ()
                        (rec-reset)
                        nil)))
                (defun rec-summary ()
                  (rec-say-blocks)
                  (rec-say-runs)))))
          ((not (integerp ib))
           `(define-rec-block-guest ,guest ,host :prefix ,prefix))
          (t
           (let* ((pkg (symbol-package isa))
                 (decode (find-symbol (format nil "~A-DECODE" (symbol-name isa)) pkg))
                 (fetch (find-symbol (format nil "~A-FETCH" (symbol-name isa)) pkg))
                 (step-fn (or (find-symbol (format nil "~A-STEP" (symbol-name isa)) pkg)
                              (find-symbol (format nil "~A-STEP" (symbol-name state)) pkg)))
                 (mem (core::find-mem state nil))
                 (space-bits (and mem (null (getf mem :slot)) (getf mem :space)))
                 (wide-space-p (and space-bits t))
                 (wide-run-p (and space-bits (< space-bits 64)))
                 (ends-pred (rec-guest-name prefix "AUTO-ENDS-P"))
                 (step-macro (rec-guest-name prefix "STEP-BODY"))
                 (fetch-fn (rec-guest-name prefix "FETCH"))
                 (key-fn (and carried (rec-guest-name prefix "BLOCK-KEY")))
                 (carried-read (and carried (rec-guest-name prefix "CARRIED-READ")))
                 (carried-write (and carried (rec-guest-name prefix "CARRIED-WRITE")))
                 (carried-adv (and carried (getf carried :advance)))
                 (carried-guard (and carried (getf carried :active-guard)))
                 (carried-name (and carried (getf carried :name)))
                 (abits (or (getf ctrl :addr-width) 32))
                 (pc-place (rec-guest-place (getf ctrl :pc) "pc (DEFCONTROL :pc)" state))
                 (exc-place (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state))
                 (run-fn (if wide-run-p 'host-code-run-wide 'host-code-run))
                 (run-chain-fn (if wide-run-p 'host-code-run-chain-wide 'host-code-run-chain)))
            `(progn
               ,@(when (and wide-space-p (macro-function 'define-rec-wide-space)) `((define-rec-wide-space ,state)))
               (eval-when (:compile-toplevel :load-toplevel :execute)
                 (defun ,ends-pred (insn) (rec-auto-ends-guard insn ',state)))
               ,(if (and carried carried-adv carried-guard)
                    `(defmacro ,step-macro (fn)
                       `(with-isa (,',state)
                          (let* ((pc ,',pc-place)
                                 (cval (,',carried-read cpu))
                                 (in-block ,',(subst 'cval carried-name carried-guard)))
                            (step-begin ,',ib)
                            (,fn cpu insn)
                            (when (= ,',exc-place 0)
                              (when in-block (,',carried-write cpu (,',carried-adv cval)))
                              (step-end))
                            (or (/= ,',exc-place 0) (/= ,',pc-place (wrap 64 (+ pc ,',ib)))))))
                    `(defmacro ,step-macro (fn)
                       `(rec-step-body-of ,',state ,fn :insn-bytes ,',ib)))
               (declaim (notinline ,fetch-fn))
               (defun ,fetch-fn (addr)
                 (declare (type u64 addr))
                 (,fetch addr))
               (define-rec-step-entry ,state ,step-fn :insn-bytes ,ib)
               (define-rec-guest ,key :isa ,isa :prefix ,prefix :decode ,decode :fetch ,fetch-fn
                 :plans (rec-host-tilings ',isa ',state) :ends-block-p ,ends-pred :hook-p rec-no-hook-p
                 :step ,step-macro :step-default rec-step :chain ,(and chain (not carried)))
               ,@(when key-fn
                   `((defun ,key-fn (cpu)
                       (declare (type ,state cpu))
                       (logior ,(rec-guest-place (getf ctrl :pc) "pc (DEFCONTROL :pc)" guest)
                               (ash (,carried-read cpu) ,abits)))))
               (defhost ,run-fn ((entry u32) (cpu ,state)) u32
                 (rec-reference-run entry cpu))
               (defhost ,run-chain-fn ((entry u32) (cpu ,state) (left u32)) u32
                 (rec-reference-chain entry cpu left))
               (define-rec-run-loops ,key :step ,step-fn :run-chain ,run-chain-fn
                 :key-fn ,key-fn :ib-override ,ib)))))))))

;;; ---- a machine's half of its recompiler ------------------------------------------------------------------------
;;; (define-rec-machine MACHINE ISA :step S :steps LOOP :insns N [:run R [:retired PLACE]] [:clock C]
;;;                     [:costs C :inside RANGES] [:takes E] [:pending (P ...)] [:hooks H]
;;;                     [:translate T] [:touch FORM] [:entries :guest])
;;; (define-rec-machine MACHINE ISA :second Q :step S :steps LOOP :retired PLACE [:moves (M ...)] [:pending (P ...)]
;;;                     [:takes E] :on SWITCH :running R [:at A] [:from F]):
;;; the machine's half of its recompiler. MACHINE is the package whose DEFINE-CODE-WATCH says where its code lies and
;;; through which views; ISA's state has its DEFCONTROL and DEFEXCEPTIONS. S steps one instruction, LOOP is the
;;; machine's own run function, which is defined again here; N counts all instructions, for the summary.
;;;
;;; One list says when the interpreter alone may run: PENDING. A block neither starts while one of its forms (of CPU)
;;; holds, nor goes on after an interpreted instruction that made it hold. A symbol there names a place of DEFCONTROL's
;;; :carried that an instruction inside a block may set (the others are the branch's own): no block starts on any of
;;; :carried anyhow. What every machine has is not listed: an exception, a pc elsewhere, a store into code that a block
;;; holds, and an interrupt that the CPU would take, where its ISA says when (DEFEXCEPTIONS :interrupts).
;;;
;;;   REC-PHYS (pc)       the physical address where a block may start: aligned, in a view, a whole block before the end
;;;   REC-FETCH (addr)    the word there, its line marked
;;;   REC-STEP            the interpreter for one instruction, called from a block: true when the block must be left
;;;   REC-MAY-RUN-P (cpu), REC-SUMMARY, the links' facts, and the reference for a Lisp, which runs no machine code
;;;
;;; The time is one of three. With R, the machine runs its CPU in slices of instructions, (LOOP cpu max), and R
;;; interprets one (block.lisp, DEFINE-REC-SLICE-STEPS); RETIRED: the state's count of instructions, right before each
;;; interpreted one. With :clock, every instruction takes the same time and the clock runs from event to event
;;; (DEFINE-REC-TIMED-STEP, below). With :costs, each has its own (DEFINE-REC-COSTED-STEP, below), and RANGES, (:below
;;; TOP :mask M (START SIZE) ...), are the machine's plain memory: the addresses below TOP whose bits under M lie in a
;;; range. A block leaves before a load or store of anything else, a device's, and the interpreter makes it. E takes
;;; the exception that a run ended with (with :clock too).
;;;
;;; T says that the CPU's addresses are translated (DEFINE-REC-TRANSLATED, below); a block is then left also after an
;;; instruction that may set what T's :reads name. FORM runs before the word at the physical address P is read for a
;;; block: memory that is kept elsewhere is written back. With :entries :guest the ISA's own DEFINE-REC-GUEST comes after
;;; the machine's form and makes the entries of the instructions, from the machine's REC-STEP-BODY, and the links' facts.
;;;
;;; A block's normal end leaves all that a start asks, so blocks link two ways and by the table; but for the load in
;;; flight of an ISA with a load delay, which the exit tests (REC-EMIT-LINK-GUARD), and with :costs one way, since a
;;; run's time is charged after it along the cells that it went on through (REC-ACCOUNT).
;;;
;;; A machine with two CPUs (mips.lisp, "A second CPU of the machine") says H for the first: REC-FETCH and
;;; REC-STEP-ADDRESS get H's name. The second is the form with Q, and all its names are Q's (Q-PHYS, Q-MAY-RUN-P,
;;; Q-REC-SUMMARY, its own counts *Q-REC-...*). Its machine keeps the loop: (LOOP cpu max) runs the block at the pc and
;;; those it links to, at most MAX instructions, and answers how many ran, 0 where the machine has to step
;;; (DEFINE-REC-CALLED-RUN, below). PLACE, its clock, is right before each interpreted instruction; a block also leaves
;;; after one that moved a place M (what MAX was counted from); E takes the exception that a run ended with. SWITCH is
;;; the machine's variable that turns its blocks on, and R holds while this CPU runs. A and F: DEFINE-REC-CODE-VIEWS.
;;; DEFINE-REC-CPUS then gives the translator the two CPUs' hooks.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-watch-ones (watch)
    "the bits of an address in WATCH's code memory (DEFINE-CODE-WATCH), whose size need not be a power of two"
    (1- (ash 1 (integer-length (1- (getf watch :bytes)))))))

(defmacro define-rec-code-views (machine isa &key (prefix 'rec) (fetch (rec-guest-name prefix "FETCH")) at (from 0) grain touch)
  "P-PHYS and FETCH, from the code memory that MACHINE declares (DEFINE-CODE-WATCH). AT: where the CPU has that
   memory, when guest memory holds it elsewhere; FROM: how many bytes at its start are no blocks' code (a constant);
   GRAIN: a block ends at each multiple of it, so also at the memory's end; TOUCH: DEFINE-REC-MACHINE's"
  (let* ((pkg (or (find-package machine) (error "define-rec-code-views: no package ~S" machine)))
         (w (or (cdr (assoc (package-name pkg) *code-watches* :test #'string=))
                (error "define-rec-code-views: ~S declares no code memory (DEFINE-CODE-WATCH)" machine)))
         (state (isa-state (find-isa isa)))
         (base (getf w :base)) (bytes (getf w :bytes)) (at (or at base))
         (ones (rec-watch-ones w))
         (ib (getf (find-control state) :insn-bytes)))
    (unless (integerp ib)
      (error "define-rec-code-views: ~S's instructions have no one size (DEFCONTROL :insn-bytes ~S)" state ib))
    (unless (and (= (logand base ones) 0) (= (logand at ones) 0))
      (error "define-rec-code-views: ~S's code memory, ~D bytes, is at ~X (the CPU's ~X), not at a multiple of ~D"
             machine bytes base at (1+ ones)))
    (unless (or (null grain) (= (mod bytes grain) 0))
      (error "define-rec-code-views: ~S's code memory, ~D bytes, ends in the middle of ~D translated together" machine bytes grain))
    `(progn
       (defun ,(rec-guest-name prefix "PHYS") (pc)
         "the physical address of PC when a block may start there (above), else #xFFFFFFFF"
         (declare (type u64 pc))
         (if (and (= (logand pc ,(1- ib)) 0)
                  (or ,@(loop for v in (getf w :views)
                              for start = (logior v at)
                              collect `(< (wrap 32 (- pc ,(if (eql from 0) start `(+ ,start ,from))))
                                          (- ,bytes ,from ,(if grain 0 `(* ,ib +rec-max-insns+)))))))
             (logior ,at (logand pc ,ones))
             #xFFFFFFFF))
       (defun ,fetch (addr)
         "the instruction word at ADDR (a block's); its line marked"
         (declare (type u64 addr))
         (let ((p (logior ,base (logand addr ,(logandc2 ones (1- ib))))))
           (declare (type u32 p))
           (,(or (find-symbol "CODE-MARK" pkg) (error "define-rec-code-views: ~S has no CODE-MARK" machine)) p)
           ,@(when touch (list touch))
           (with-isa (,isa) (mem-read ,(* 8 ib) p ,(getf (find-mem state) :order))))))))

;;; (define-rec-translated MACHINE STATE :by F :reads R :grain G [:native N] [:data-change FN]): the code memory of a CPU that translates
;;; its addresses. (F cpu address 1) is where the CPU fetches ADDRESS, (F cpu address 0) where it loads and stores it; all
;;; of G bytes at a multiple of G go together, and what the two answer rests on the u32 forms that the function R gives
;;; while the kit is built, (R 1 VAR) and (R 0 VAR), of the variable VAR that holds the CPU. A block is known by its
;;; address, so it is made, kept and run only where the machine's views are translated to the code memory byte for byte:
;;;
;;;   REC-STOP-P (address)   a block ends at each multiple of G, for the next bytes may go elsewhere
;;;   REC-TRANSLATED-P (cpu) asked at the pc, a place in a view: does its fetch go to the code memory? Every block goes
;;;                          when a form of (R 1 VAR) changed. With N true (a form, asked while the kit is built) the
;;;                          host's code reaches the machine's memory through the views itself, and all of them have to
;;;                          go there for loads and stores too, looked at again when a form of (R 0 VAR) changed; else the
;;;                          CPU is stepped (*REC-UNMAPPED-STEPS*)

(defmacro rec-changed-p (seen &rest forms)
  "is one of the u32 FORMS another than SEEN has kept, or is it the first time? SEEN keeps them, after a 1"
  `(let ((changed (= (aref ,seen 0) 0)))
     (setf (aref ,seen 0) 1)
     ,@(loop for f in forms for k from 1
             collect `(let ((x ,f))
                        (declare (type u32 x))
                        (when (/= (aref ,seen ,k) x) (setf (aref ,seen ,k) x) (setq changed t))))
     changed))

(defmacro define-rec-translated (machine state &key by reads grain native data-change)
  "REC-STOP-P and REC-TRANSLATED-P for a CPU that translates its addresses (above). (DATA-CHANGE CPU GRAIN) runs
   on changes to the data translation, before reusing native accesses to additional RAM windows."
  (let* ((w (rec-code-watch-of machine "define-rec-translated"))
         (pc (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" state))
         (native (eval native)) (fetch (funcall reads 1 'cpu)) (data (funcall reads 0 'cpu)))
    `(progn
       (declaim (type (simple-array u32 (,(1+ (length fetch)))) *rec-fetch-seen*) (type u64 *rec-unmapped-steps*))
       (defparameter *rec-fetch-seen* (make-array ,(1+ (length fetch)) :element-type 'u32 :initial-element 0)
         "what the blocks' addresses were translated by (REC-CHANGED-P)")
       (defparameter *rec-unmapped-steps* 0 "steps because a view of the code memory was not all mapped to it")
       ,@(when native
           `((declaim (type (simple-array u32 (,(1+ (length data)))) *rec-data-seen*) (type u8 *rec-data-mapped*))
             (defparameter *rec-data-seen* (make-array ,(1+ (length data)) :element-type 'u32 :initial-element 0)
               "what loads and stores were translated by as *REC-DATA-MAPPED* was found")
             (defparameter *rec-data-mapped* 0 "1: every view of the code memory is mapped to it for loads and stores")
             (defun rec-data-mapped-p (cpu)
               "is every view of the code memory mapped to it, byte for byte, for loads and stores?"
               (declare (type ,state cpu))
               (loop for p of-type u32 from ,(getf w :base) below ,(+ (getf w :base) (getf w :bytes)) by ,grain
                     do (unless (and ,@(loop for v in (getf w :views) collect `(= (,by cpu (logior ,v p) 0) p)))
                          (return-from rec-data-mapped-p nil)))
               t)))
       (defun rec-stop-p (a)
         "does a block end before the address A? (above)"
         (declare (type u64 a))
         (= (logand a ,(1- grain)) 0))
       (defun rec-translated-p (cpu)
         "may blocks run at CPU's pc, by how its addresses are translated? (above)"
         (declare (type ,state cpu))
         (and (= (,by cpu ,pc 1) (rec-phys ,pc))
              (let ((kept (aref *rec-fetch-seen* 0)))
                (when (and (rec-changed-p *rec-fetch-seen* ,@fetch) (= kept 1))
                  (rec-reset)
                  (rec-link-forget))
                ,(if native
                     `(progn
                        (when (rec-changed-p *rec-data-seen* ,@data)
                          ,@(when data-change `((,data-change cpu ,grain)))
                          (setq *rec-data-mapped* (if (rec-data-mapped-p cpu) 1 0)))
                        (when (= *rec-data-mapped* 0)
                          (setq *rec-unmapped-steps* (+ *rec-unmapped-steps* 1)))
                        (= *rec-data-mapped* 1))
                     t)))))))

;;; (define-rec-timed-step LOOP STATE :one ONE :insns N :limit L :each E :now NOW :next-event NEXT [:events F]
;;;                        [:waits W] [:takes X] [:links LINKS]):
;;; (LOOP cpu E), the machine's step: the blocks at the pc that end before the next event, else ONE's one instruction.
;;; Each instruction takes E of the time that NOW counts, an interpreted one too; F runs the events that are due once
;;; NOW reaches NEXT; without F the machine's own loop does. N and L: the instructions so far and the run's limit (0:
;;; none). Where W holds after a run (SLEEP), the CPU does nothing before the next event. (X cpu) takes the exception that
;;; a run ended with. A block that holds no native instruction is stepped. An interpreted instruction in a block finds NOW
;;; right: (rec-account upto) charges the run's instructions up to it first. One that brought the next event forward
;;; (*REC-UNTIL*) leaves its block. LINKS, a form asked while the kit is built: nil on a host whose blocks do not link.

(defmacro define-rec-timed-step (name state &key one insns limit each now next-event events waits wait-turns takes (links t))
  "NAME, a machine's step through blocks up to the next event (above)"
  (let ((pc (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" state))
        (links (eval links)))
    `(progn
       (declaim (type u32 *rec-charged* *rec-each*) (type u64 *rec-until*))
       (define-rec-switch)
       (defparameter *rec-charged* 0 "the running blocks' instructions charged so far")
       (defparameter *rec-each* 1 "what each of them takes")
       (defparameter *rec-until* 0 "the time of the next event as they started")
       (defun rec-account (upto)
         "charge the running blocks' instructions from *REC-CHARGED* to UPTO"
         (declare (type u32 upto))
         (when (> upto *rec-charged*)
           (setq ,now (+ ,now (* (the u64 (- upto *rec-charged*)) (the u64 *rec-each*))) *rec-charged* upto))
         nil)
       (defun ,name (cpu ,each)
         (declare (type ,state cpu) (type u32 ,each))
         (let ((ran 0))
           (declare (type u32 ran))
           (if (rec-may-run-p cpu)
               (let* ((pc ,pc)
                      (time (if (> ,next-event ,now) (floor (- ,next-event ,now) ,each) 0))
                      (left (min #xFFFFFFFF (cond ((= ,limit 0) time) ((> ,limit ,insns) (min time (- ,limit ,insns))) (t 0)))))
                 (declare (type u64 time left))
                 ,@(when wait-turns
                     `((when (> left 1)
                         (let ((w (,wait-turns cpu (wrap 32 left))))
                           (declare (type u32 w))
                           (when (> w 0)
                             (setq ran w
                                   ,now (+ ,now (* (the u64 w) (the u64 ,each)))
                                   ,insns (wrap 64 (+ ,insns w)))
                             (rec-link-forget))))))
                 (when (= ran 0)
                   (let* ((slot (progn (rec-code-check) (rec-lookup pc))) (len (aref *rec-len* slot)))
                     (declare (type u32 slot len))
                     ,@(when links '((rec-link-after pc slot len)))
                     (when (and (/= len 0) (/= (aref *rec-mask* slot) 0) (<= len left))
                       (setq *rec-charged* 0 *rec-each* ,each *rec-until* ,next-event)
                       (let ((n (with-rec-entries (,state cpu)
                                  ,(if links
                                       '(host-code-run-chain (aref *rec-entry* slot) cpu left)
                                       '(host-code-run (aref *rec-entry* slot) cpu)))))
                         (declare (type u32 n))
                         (rec-account n)
                         (setq ran ,(if links
                                        `(rec-count-chain len n ,pc)
                                        '(progn (setq *rec-entered* (+ *rec-entered* 1)) (rec-count-run slot n) n))
                               ,insns (wrap 64 (+ ,insns ran))))
                       ,@(when takes
                           `((unless (= ,(rec-guest-place (core::exct-place (find-exceptions state))
                                                          "exception (DEFEXCEPTIONS :place)" state)
                                        0)
                               (,takes cpu))))
                       ,@(when waits `((when (and ,waits (> ,next-event ,now)) (setq ,now ,next-event))))
                       ,@(when events `((when (>= ,now ,next-event) (,events)))))))))
           (when (= ran 0) (rec-link-forget) (,one cpu ,each)))
         nil))))

;;; (define-rec-costed-step LOOP MACHINE ISA :one ONE :insns N :now NOW :next-event NEXT :fetch (F RUN MOST) :load L
;;;                         [:waits (MOST P ...)] [:units (U P)] [:each E] :record (FETCH DATA WORD) :charge CHARGE [:takes T]):
;;; (LOOP cpu), the machine's step: the block at the pc and those it links to, else ONE's one instruction. A recompiled
;;; run takes the interpreter's time, instruction for instruction:
;;;
;;;   (F pc physical)      the cycles of a fetch, which may change what the next ones take (a cache's tags); MOST at the
;;;                        most. (RUN pc physical n): what each of N fetches from there takes when that is one number
;;;                        and none changes anything, 0 when it is not
;;;   L                    what a load of the machine's plain memory adds. Which instructions load, their semantics say
;;;   (P word)             1 for an instruction that may wait for a unit, MOST more at the most
;;;   (U cpu word at)      with :units (U P), P saying of a word whether it has any: the waits of the word's units, issued at AT, and the units it keeps busy. A
;;;                        block that runs such an instruction natively calls rec-unit-step after it, which charges
;;;                        the run up to it and then its units
;;;   E                    a variable: where it is not 0, each instruction takes E and nothing else counts
;;;   FETCH DATA WORD      where the interpreter's step leaves its fetch's cycles, its loads' and its word; 1 0 0 before
;;;                        it. (CHARGE cpu) adds the cycles of the instruction just interpreted to NOW, by them
;;;
;;; The native instructions are charged after they ran, in order (REC-ACCOUNT): before each interpreted one, so that it
;;; finds NOW right, and at the run's end. A block runs only when the most that all its instructions but the last may
;;; take (REC-WORST) ends before NEXT, so each event falls between two blocks as between the same two steps. A link goes
;;; on when the most that all of the next block's may take (REC-CHAIN-COST) fits in what is left.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-reads-memory-p (x)
    "do the canonical forms X (INSN-CANON) read memory: MEM-READ, or a bus's read (DEFBUS)?"
    (and (consp x) (not (eq (car x) 'quote))
         (or (and (symbolp (car x)) (car x) (or (eq (car x) 'mem-read) (get (car x) :bus-read-bits)) t)
             (loop for y on x while (consp y) thereis (rec-reads-memory-p (car y))))))

  (defun rec-word-of-form (w insns)
    "the form that says whether the instruction word W (a variable) is one of INSNS"
    (let ((sets nil))
      (dolist (i insns)
        (let ((s (assoc (insn-mask i) sets)))
          (if s (push (insn-match i) (cdr s)) (push (list (insn-mask i) (insn-match i)) sets))))
      `(or ,@(loop for (mask . matches) in sets
                   append (loop for m in matches collect `(= (logand ,w ,mask) ,m))))))

  (defun rec-writers-of (state forms)
    "the instructions of STATE's ISA whose body sets a slot of the state, (ACCESSOR CPU), that one of FORMS reads"
    (labels ((slots (x) (cond ((atom x) nil)
                              ((and (= (length x) 2) (eq (second x) 'cpu)) (list (car x)))
                              (t (mapcan #'slots (copy-list (cdr x))))))
             (sets-p (x read) (and (consp x)
                                   (or (and (eq (car x) 'setf) (loop for (place) on (cdr x) by #'cddr thereis (rec-names-p read place)))
                                       (loop for y on x while (consp y) thereis (sets-p (car y) read))))))
      (let* ((slots (mapcan #'slots (copy-list forms)))
             ;; a body names a slot that is a register file by the file
             (read (append slots (loop for f in (find-regs state) when (member (core::rf-slot f) slots) collect (core::rf-name f)))))
        (remove-if-not (lambda (i) (sets-p (isel::insn-canon i) read)) (isa-insn-list state)))))

  (defun rec-code-watch-of (machine what)
    "MACHINE's code memory (DEFINE-CODE-WATCH), for the form WHAT"
    (or (cdr (assoc (package-name (or (find-package machine) (error "~A: no package ~S" what machine))) *code-watches*
                    :test #'string=))
        (error "~A: ~S declares no code memory (DEFINE-CODE-WATCH)" what machine))))

(defmacro rec-word-loads-p (isa w)
  "does the instruction word W (a variable) of ISA read memory (its semantics say)?"
  (rec-word-of-form w (remove-if-not (lambda (i) (rec-reads-memory-p (isel::insn-canon i))) (isa-insn-list isa))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +rec-sp-generic-key+ (ash 1 33)
    "block-table key bit for generic-stack blocks coexisting with direct-stack blocks (:stack-ram)"))

(defmacro define-rec-costed-step (name machine isa &key one insns now next-event fetch load waits units each record charge takes)
  "NAME, a machine's step through blocks whose instructions each have their own time (above)"
  (let* ((state (isa-state (find-isa isa)))
         (pc (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" state))
         (exc (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state))
         (ib (getf (find-control state) :insn-bytes)) (slots (ash 1 (rec-slot-bits)))
         (w (rec-code-watch-of machine "define-rec-costed-step")) (base (getf w :base)) (ones (rec-watch-ones w)))
    (unless (and (member (length fetch) '(3 4)) (= (length record) 3) (integerp load) one insns now next-event charge)
      (error "define-rec-costed-step: ~S: :one ~S, :insns ~S, :now ~S, :next-event ~S and :charge ~S, :fetch ~S of (F RUN ~
              MOST [LINE]), :load ~S cycles, :record ~S of (FETCH DATA WORD): all of them" name one insns now next-event charge
              fetch load record))
    (destructuring-bind ((one-fetch run-fetch most &optional line-fetch) (f-at d-at w-at)) (list fetch record)
      (flet ((physical (a) `(logior ,base (logand ,a ,ones)))
             (unless-each (x) (if each `(if (= ,each 0) ,x ,each) x)))
        `(progn
           (defun rec-link-budget-imm8-p () nil)
           (declaim (type u32 *rec-acc* *rec-acc-slot* *rec-acc-base* *rec-acc-end* *rec-acc-pc* *rec-acc-lcyc*)
                    (type u64 *rec-acc-loads* *rec-worst-steps* *rec-until*
                              *rec-acc-fast* *rec-acc-line* *rec-acc-slow*)
                    (type (simple-array u64 (,slots)) *rec-loads*)
                    (type (simple-array u32 (,slots)) *rec-load-cycles* *rec-worst* *rec-worst-all*))
           (define-rec-switch)
           (defparameter *rec-acc* 0 "the run's instructions charged so far (REC-ACCOUNT)")
           (defparameter *rec-acc-slot* 0 "the slot of the block of the run the next of them is in")
           (defparameter *rec-acc-base* 0 "the run's instructions before that block")
           (defparameter *rec-acc-end* 0 "and to its end")
           (defparameter *rec-acc-pc* 0 "its address")
           (defparameter *rec-acc-loads* 0 "its loads (*REC-LOADS*)")
           (defparameter *rec-acc-lcyc* 0 "its total load wait cycles (*REC-LOAD-CYCLES*)")
           (defparameter *rec-worst-steps* 0 "steps run because a block's worst cost passed the next event")
           (defparameter *rec-until* 0 "the time of the next event as the running run of blocks started")
           (defparameter *rec-acc-fast* 0 "instructions accounted via clean full-block / O(1) cycle fast path")
           (defparameter *rec-acc-line* 0 "instructions accounted via 4-word I-cache line walk (miss or partial block)")
           (defparameter *rec-acc-slow* 0 "instructions accounted via per-instruction fetch fallback")
           (defparameter *rec-loads* (make-array ,slots :element-type '(unsigned-byte 64) :initial-element 0)
             "the loads of the block in each slot (bit i: its i-th instruction)")
           (defparameter *rec-load-cycles* (make-array ,slots :element-type '(unsigned-byte 32) :initial-element 0)
             "the total load wait cycles (* LOAD (logcount loads)) of the block in each slot")
           (defparameter *rec-worst* (make-array ,slots :element-type '(unsigned-byte 32) :initial-element 0)
             "the most cycles the instructions of the block in each slot but its last may take (REC-WORST)")
           (defparameter *rec-worst-all* (make-array ,slots :element-type '(unsigned-byte 32) :initial-element 0)
             "the most cycles all its instructions may take, its share of a linked run's (REC-CHAIN-COST)")

           (defun rec-acc-block (slot base)
             "the run's block in SLOT starts after BASE of its instructions: REC-ACCOUNT's place set to it"
             (declare (type u32 slot base))
             (setq *rec-acc-slot* slot *rec-acc-base* base *rec-acc-end* (+ base (aref *rec-len* slot))
                   *rec-acc-pc* (wrap 32 (- (aref *rec-tag* slot) 1)) *rec-acc-loads* (aref *rec-loads* slot)
                   *rec-acc-lcyc* (aref *rec-load-cycles* slot))
             nil)

           (defun rec-account (upto)
             "the run's instructions from *REC-ACC* to UPTO (not included) ran natively: each one's cycles on the clock,
              the blocks of the run one after the other through the cells their normal ends went on through, as the run
              loop last filled them (no fill comes in a run); the last one's record as its step leaves it"
             (declare (type u32 upto))
             (when (>= *rec-acc* upto) (return-from rec-account nil))
             (let ((f 0) (d 0) (a 0) (i 0) (n 0) (c 0)
                   (acc *rec-acc*) (slot *rec-acc-slot*) (bbase *rec-acc-base*)
                   (bend *rec-acc-end*) (bpc *rec-acc-pc*) (bloads *rec-acc-loads*) (blcyc *rec-acc-lcyc*)
                   (now ,now) (cfast 0) (cline 0) (cslow 0)
                   (anchor #xFFFFFFFF) (anchor-acc 0) (anchor-now 0) (steps 0) (lim 1))
               (declare (type u32 f d a i n c acc slot bbase bend bpc blcyc anchor anchor-acc steps lim)
                        (type u64 bloads now cfast cline cslow anchor-now)
                        (ignorable n c))
               (loop
                 (when (>= acc upto) (return))
                 ;; past the block's end: the run went on into the block its cell names
                 (loop
                   (when (< acc bend) (return))
                   (let* ((cell (aref *rec-cell* slot))
                          (to (if (= cell +code-full+) 0 (aref *rec-cell-to* cell))))
                     (declare (type u32 cell to))
                     (when (= to 0)
                       ;; a run goes on only through a cell the run loop filled: none here is a fault of the links, said
                       ;; with where, and the run's time left as charged so far
                       (host-write-string "rec: the run's time is charged up to instruction ") (host-write-udec acc)
                       (host-write-string " of ") (host-write-udec upto) (host-write-string ": it went past the block at ")
                       (host-write-hex (wrap 32 (- (aref *rec-tag* slot) 1)) 8)
                       (host-write-string " (") (host-write-udec (aref *rec-len* slot))
                       (host-write-string " instructions), whose cell names no block") (host-newline)
                       (setf (aref *rec-zero-wait* 0) 0 (aref *rec-zero-wait* 1) 0)
                       (setq *rec-acc* upto *rec-acc-slot* slot *rec-acc-base* bbase *rec-acc-end* bend
                             *rec-acc-pc* bpc *rec-acc-loads* bloads *rec-acc-lcyc* blcyc ,now now
                             *rec-acc-fast* (wrap 64 (+ *rec-acc-fast* cfast))
                             *rec-acc-line* (wrap 64 (+ *rec-acc-line* cline))
                             *rec-acc-slow* (wrap 64 (+ *rec-acc-slow* cslow)))
                       (return-from rec-account nil))
                     (setq slot (- to 1) bbase bend bend (+ bend (aref *rec-len* slot))
                           bpc (wrap 32 (- (aref *rec-tag* slot) 1))
                           bloads (aref *rec-loads* slot) blcyc (aref *rec-load-cycles* slot))))
                 ,(if line-fetch
                      `(let* ((ii (- acc bbase))
                              (k (min (- bend acc) (- upto acc)))
                              (addr (wrap 32 (+ bpc (* ,ib ii))))
                              (res (,line-fetch addr ,(physical 'addr) k)))
                         (declare (type u32 ii k addr res))
                         (if (/= res 0)
                             (let* ((tot (ash res -9))
                                    (clean (logand (ash res -8) 1))
                                    (lf (logand res #xFF))
                                    (full (and (= ii 0) (= k (- bend bbase))))
                                    (lcyc (if full
                                              blcyc
                                              (* ,load (logcount (let ((m (ash bloads (- ii))))
                                                                   (declare (type u64 m))
                                                                   (if (>= k 64) m (logand m (- (ash 1 k) 1))))))))
                                    (bcost ,(if each `(if (= ,each 0) (+ tot lcyc) (* ,each k)) `(+ tot lcyc)))
                                    (last-i (+ ii k -1)))
                               (declare (type u32 tot clean lf lcyc bcost last-i))
                               (setq i last-i
                                     a (wrap 32 (+ bpc (* ,ib last-i)))
                                     f lf
                                     d (if (logbitp last-i bloads) ,load 0)
                                     now (wrap 64 (+ now bcost))
                                     acc (+ acc k))
                               (if (= clean 1)
                                   (setq cfast (wrap 64 (+ cfast k)))
                                   (setq cline (wrap 64 (+ cline k))))
                               (if (and (= clean 1) full)
                                   ;; O(1) cycle fast-forwarding: since every block in a clean cycle hit without changing
                                   ;; icache tags, all remaining full iterations of a self-loop or multi-block cycle are identical
                                   (when (< acc upto)
                                     (let* ((cell (aref *rec-cell* slot))
                                            (to (if (= cell +code-full+) 0 (aref *rec-cell-to* cell))))
                                       (declare (type u32 cell to))
                                       (unless (= to 0)
                                         (let ((nxt (- to 1)))
                                           (declare (type u32 nxt))
                                           (cond
                                             ((= nxt slot)
                                              (when (>= (- upto acc) k)
                                                (let* ((reps (floor (- upto acc) k))
                                                       (skip (* reps k)))
                                                  (declare (type u32 reps skip))
                                                  (setq now (wrap 64 (+ now (* (the u64 reps) (the u64 bcost))))
                                                        acc (+ acc skip) bbase (+ bbase skip) bend (+ bend skip)
                                                        cfast (wrap 64 (+ cfast skip)))))
                                              (when (< acc upto)
                                                (setq bbase bend bend (+ bend k))))
                                             ((= nxt anchor)
                                              (let ((cins (- acc anchor-acc)))
                                                (declare (type u32 cins))
                                                (when (and (> cins 0) (>= (- upto acc) cins))
                                                  (let* ((reps (floor (- upto acc) cins))
                                                         (ccyc (wrap 64 (- now anchor-now)))
                                                         (skip (* reps cins)))
                                                    (declare (type u32 reps skip) (type u64 ccyc))
                                                    (setq now (wrap 64 (+ now (* (the u64 reps) ccyc)))
                                                          acc (+ acc skip) bbase (+ bbase skip) bend (+ bend skip)
                                                          cfast (wrap 64 (+ cfast skip))))))
                                              (when (< acc upto)
                                                (setq slot nxt bbase bend bend (+ bend (aref *rec-len* nxt))
                                                      bpc (wrap 32 (- (aref *rec-tag* nxt) 1))
                                                      bloads (aref *rec-loads* nxt) blcyc (aref *rec-load-cycles* nxt))))
                                             (t
                                              (setq steps (+ steps 1))
                                              (when (= steps lim)
                                                (setq anchor nxt anchor-acc acc anchor-now now steps 0)
                                                (when (< lim #x40000000) (setq lim (ash lim 1))))
                                              (setq slot nxt bbase bend bend (+ bend (aref *rec-len* nxt))
                                                    bpc (wrap 32 (- (aref *rec-tag* nxt) 1))
                                                    bloads (aref *rec-loads* nxt) blcyc (aref *rec-load-cycles* nxt))))))))
                                   (setq anchor #xFFFFFFFF steps 0 lim 1)))
                             (setq anchor #xFFFFFFFF steps 0 lim 1
                                   i ii a addr
                                   f (,one-fetch a ,(physical 'a))
                                   d (if (logbitp ii bloads) ,load 0)
                                   now (wrap 64 (+ now ,(unless-each '(+ f d))))
                                   acc (+ acc 1)
                                   cslow (wrap 64 (+ cslow 1)))))
                      `(let* ((ii (- acc bbase))
                              (k (min (- bend acc) (- upto acc)))
                              (addr (wrap 32 (+ bpc (* ,ib ii))))
                              (cc (,run-fetch addr ,(physical 'addr) k)))
                         (declare (type u32 ii k addr cc))
                         (if (/= cc 0)
                             ;; the sub-range [ii .. ii+k) at once: each fetch takes CC and changes no icache tag
                             (let* ((full (and (= ii 0) (= k (- bend bbase))))
                                    (lcyc (if full
                                              blcyc
                                              (* ,load (logcount (let ((m (ash bloads (- ii))))
                                                                   (declare (type u64 m))
                                                                   (if (>= k 64) m (logand m (- (ash 1 k) 1))))))))
                                    (bcost ,(if each `(if (= ,each 0) (+ (* cc k) lcyc) (* ,each k)) `(+ (* cc k) lcyc)))
                                    (last-i (+ ii k -1)))
                               (declare (type u32 lcyc bcost last-i))
                               (setq i last-i
                                     a (wrap 32 (+ bpc (* ,ib last-i)))
                                     f cc
                                     d (if (logbitp last-i bloads) ,load 0)
                                     now (wrap 64 (+ now bcost))
                                     acc (+ acc k)
                                     cfast (wrap 64 (+ cfast k)))
                               (if full
                                   ;; O(1) cycle fast-forwarding: since every block in a clean cycle hit without changing
                                   ;; icache tags, all remaining full iterations of a self-loop or multi-block cycle are identical
                                   (when (< acc upto)
                                     (let* ((cell (aref *rec-cell* slot))
                                            (to (if (= cell +code-full+) 0 (aref *rec-cell-to* cell))))
                                       (declare (type u32 cell to))
                                       (unless (= to 0)
                                         (let ((nxt (- to 1)))
                                           (declare (type u32 nxt))
                                           (cond
                                             ((= nxt slot)
                                              (when (>= (- upto acc) k)
                                                (let* ((reps (floor (- upto acc) k))
                                                       (skip (* reps k)))
                                                  (declare (type u32 reps skip))
                                                  (setq now (wrap 64 (+ now (* (the u64 reps) (the u64 bcost))))
                                                        acc (+ acc skip) bbase (+ bbase skip) bend (+ bend skip)
                                                        cfast (wrap 64 (+ cfast skip)))))
                                              (when (< acc upto)
                                                (setq bbase bend bend (+ bend k))))
                                             ((= nxt anchor)
                                              (let ((cins (- acc anchor-acc)))
                                                (declare (type u32 cins))
                                                (when (and (> cins 0) (>= (- upto acc) cins))
                                                  (let* ((reps (floor (- upto acc) cins))
                                                         (ccyc (wrap 64 (- now anchor-now)))
                                                         (skip (* reps cins)))
                                                    (declare (type u32 reps skip) (type u64 ccyc))
                                                    (setq now (wrap 64 (+ now (* (the u64 reps) ccyc)))
                                                          acc (+ acc skip) bbase (+ bbase skip) bend (+ bend skip)
                                                          cfast (wrap 64 (+ cfast skip))))))
                                              (when (< acc upto)
                                                (setq slot nxt bbase bend bend (+ bend (aref *rec-len* nxt))
                                                      bpc (wrap 32 (- (aref *rec-tag* nxt) 1))
                                                      bloads (aref *rec-loads* nxt) blcyc (aref *rec-load-cycles* nxt))))
                                             (t
                                              (setq steps (+ steps 1))
                                              (when (= steps lim)
                                                (setq anchor nxt anchor-acc acc anchor-now now steps 0)
                                                (when (< lim #x40000000) (setq lim (ash lim 1))))
                                              (setq slot nxt bbase bend bend (+ bend (aref *rec-len* nxt))
                                                    bpc (wrap 32 (- (aref *rec-tag* nxt) 1))
                                                    bloads (aref *rec-loads* nxt) blcyc (aref *rec-load-cycles* nxt))))))))
                                   (setq anchor #xFFFFFFFF steps 0 lim 1)))
                             (setq anchor #xFFFFFFFF steps 0 lim 1
                                   i ii a addr
                                   f (,one-fetch a ,(physical 'a))
                                   d (if (logbitp ii bloads) ,load 0)
                                   now (wrap 64 (+ now ,(unless-each '(+ f d))))
                                   acc (+ acc 1)
                                   cslow (wrap 64 (+ cslow 1)))))))
               (let ((zcnt (aref *rec-zero-wait* 0))
                     (zlast (aref *rec-zero-wait* 1)))
                 (declare (type u32 zcnt zlast))
                 (when (/= zcnt 0)
                   (setf (aref *rec-zero-wait* 0) 0
                         (aref *rec-zero-wait* 1) 0)
                   ,@(if each
                         `((when (= ,each 0)
                             (setq now (wrap 64 (- now (* (the u64 ,load) (the u64 zcnt)))))))
                         `((setq now (wrap 64 (- now (* (the u64 ,load) (the u64 zcnt)))))))
                   (when (= zlast upto)
                     (setq d 0))))
               (setq *rec-acc* acc *rec-acc-slot* slot *rec-acc-base* bbase *rec-acc-end* bend
                     *rec-acc-pc* bpc *rec-acc-loads* bloads *rec-acc-lcyc* blcyc ,now now
                     *rec-acc-fast* (wrap 64 (+ *rec-acc-fast* cfast))
                     *rec-acc-line* (wrap 64 (+ *rec-acc-line* cline))
                     *rec-acc-slow* (wrap 64 (+ *rec-acc-slow* cslow)))
               (unless (= f 0)
                 (setq ,f-at f ,d-at d
                       ,w-at (with-isa (,isa) (mem-read ,(* 8 ib) (logior ,base (logand a ,(logandc2 ones (1- ib))))
                                                        ,(getf (find-mem state) :order))))))
             nil)

           (defun rec-block-loads (pc len)
             "the loads among the LEN instructions of the block at PC, a bit each"
             (declare (type u64 pc) (type u32 len))
             (let ((loads 0))
               (declare (type u64 loads))
               (dotimes (j len)
                 (let ((w (rec-fetch (wrap 32 (+ pc (* ,ib j))))))
                   (declare (type u32 w))
                   (when (rec-word-loads-p ,isa w) (setq loads (logior loads (ash 1 j))))))
               loads))

           ,@(when units
               `((define-entry rec-unit-step "rec_unit_step" (cpu insn pos)
                   ;; after a unit's instruction run natively: the run charged up to it, then its units, as its step
                   ;; would have (the free times are set at AT, the cycle its fetch ended in less one)
                   (declare (type ,state cpu) (type u32 insn pos))
                   (rec-account (+ pos 1))
                   (when ,(if each `(= ,each 0) t)
                     (setq ,now (wrap 64 (+ ,now (,(first units) cpu insn
                                                        (wrap 64 (- ,now (+ (if (rec-word-loads-p ,isa insn) ,load 0) 1))))))))
                   nil)
                 (define-rec-entry-group rec-unit-entries rec-unit-step)
                 (defun rec-emit-units (insn)
                   "after INSN's native code: the call that charges its units (REC-UNIT-STEP)"
                   (declare (type u32 insn))
                   (when (,(second units) insn)
                     (rec-unit-entries)
                     (rec-emit-unit-call (entry-address rec-unit-step) insn))
                   nil)))

           (defun rec-worst (pc len)
             "the most cycles the first LEN - 1 instructions of the block at PC may take"
             (declare (type u64 pc) (type u32 len))
             (let ((sum 0))
               (declare (type u32 sum))
               (dotimes (j (- len 1))
                 (let ((w (rec-fetch (wrap 32 (+ pc (* ,ib j))))))
                   (declare (type u32 w))
                   (setq sum (+ sum ,(unless-each
                                      `(+ ,most (if (rec-word-loads-p ,isa w) ,load 0)
                                          ,@(when waits
                                              `((if (or ,@(loop for p in (cdr waits) collect `(= (,p w) 1))) ,(car waits) 0)))))))))
               sum))

           (defun rec-chain-cost (pc n)
             "the block's share of a run's cycles before the next event: the most its N instructions may take"
             (declare (type u64 pc) (type u32 n))
             (rec-worst pc (+ n 1)))
           ,@(when each
               `((defun rec-kept-run ()
                   "the cycles that the run gives each instruction: they are in the exits' code (REC-CHAIN-COST)"
                   (the u64 ,each))))

           (defun rec-self-loop-guest-ok-p () nil)

           (defun rec-run-block (cpu)
             "the block at the pc and those it links to, when its worst cost ends before the next event, else one step:
              their instructions charged and counted, an exception they left taken"
             (declare (type ,state cpu))
             (rec-code-check)
             ,@(when (getf (find-model 'build nil) :stack-ram) '((rec-sp-mode cpu)))
             (let* ((pc ,pc)
                    (key ,(if (getf (find-model 'build nil) :stack-ram)
                              '(rec-stack-if (if (= *rec-sp-direct* 1) pc (logior +rec-sp-generic-key+ pc)) pc)
                              'pc))
                    (made *rec-blocks*)
                    (slot ,(if (getf (find-model 'build nil) :stack-ram)
                               '(rec-lookup-key pc key)
                               '(rec-lookup pc)))
                    (len (aref *rec-len* slot)))
               (declare (type u32 pc slot len) (type u64 key made) (ignorable key))
               (unless (= made *rec-blocks*)
                 ;; translated now: its loads and its worst costs
                 (let ((loads (rec-block-loads pc len)))
                   (declare (type u64 loads))
                   (setf (aref *rec-loads* slot) loads
                         (aref *rec-load-cycles* slot) (* ,load (logcount loads))
                         (aref *rec-worst* slot) (rec-worst pc len)
                         (aref *rec-worst-all* slot) (rec-worst pc (+ len 1)))))
               (rec-link-after pc slot (aref *rec-worst-all* slot) key)
               (cond
                 ;; an instruction no block holds at the pc
                 ((= len 0) (,one cpu))
                 ((>= (+ ,now (aref *rec-worst* slot)) ,next-event)
                  (setq *rec-worst-steps* (+ *rec-worst-steps* 1))
                  (,one cpu))
                 (t
                  (setf (aref *rec-zero-wait* 0) 0 (aref *rec-zero-wait* 1) 0)
                  (setq *rec-acc* 0 *rec-entered* (+ *rec-entered* 1) *rec-until* ,next-event)
                  (rec-acc-block slot 0)
                  ;; the run's cycles: those before the next event less one (every instruction of a linked block starts
                  ;; before it), at least this block's worst, which its normal end takes from them (it runs on the
                  ;; worst of all but its last instruction)
                  (let* ((room (- ,next-event ,now 1))
                         (left (min #xFFFFFFFF (max room (aref *rec-worst-all* slot))))
                         (n (with-rec-entries (,state cpu)
                              (host-code-run-chain (aref *rec-entry* slot) cpu left))))
                    (declare (type u64 room left) (type u32 n))
                    (when (= *rec-unrun* 1)
                      ;; it left before its last instruction, a device's access
                      (setq *rec-unrun* 0 n (- n 1) *rec-step-next* 1))
                    (rec-account n)
                    (rec-count-chain len n
                                     ,(if (getf (find-model 'build nil) :stack-ram)
                                          `(rec-stack-if (if (= *rec-sp-direct* 1) ,pc (logior +rec-sp-generic-key+ ,pc)) ,pc)
                                          pc))
                    (setq ,insns (+ ,insns n))
                    ,@(when takes `((unless (= ,exc 0) (,takes cpu))))))))
             nil)

           (defun ,name (cpu)
             (declare (type ,state cpu))
             (if (rec-may-run-p cpu)
                 (rec-run-block cpu)
                 (progn (setq *rec-step-next* 0)
                        (rec-link-forget)
                        (,one cpu)))))))))

;;; (define-rec-outside ISA :below TOP :mask M :ranges ((START SIZE) ...)): (rec-io-p insn cpu), does INSN, a load or
;;; store, access anything outside the ranges (DEFINE-REC-MACHINE :inside)? The guest's glue gives (REC-VADDR insn cpu),
;;; the address, 1 for an instruction that makes no access.

(defmacro define-rec-outside (isa &key below mask ranges)
  (let ((state (isa-state (find-isa isa))))
    (unless (and (integerp below) (integerp mask) ranges)
      (error "define-rec-outside: ~S: :below ~S and :mask ~S, two addresses, and ranges ~S" isa below mask ranges))
    `(progn
       (declaim (type u8 *rec-unrun* *rec-step-next*) (type u64 *rec-io-exits*))
       (defparameter *rec-unrun* 0 "1: the block left before its last instruction (REC-STEP)")
       (defparameter *rec-step-next* 0 "1: the run loop steps the next instruction (one a block left unrun)")
       (defparameter *rec-io-exits* 0 "blocks left before a load or store of a device")
       (defun rec-io-p (insn cpu)
         "does INSN, a load or store, access anything but the machine's plain memory?"
         (declare (type u32 insn) (type ,state cpu))
         (let ((v (rec-vaddr insn cpu)))
           (declare (type u64 v))
           (and (/= v 1)
                (let ((a (wrap 32 v)))
                  (or (>= a ,below)
                      (let ((p (logand a ,mask)))
                        (not (or ,@(loop for (start size) in ranges
                                         collect (if (eql start 0)
                                                     `(< p ,size)
                                                     `(and (>= p ,start) (< p ,(+ start size))))))))))))))))

;;; (define-rec-stack-ram MACHINE ISA), in a build whose guest keeps its stack in RAM (:stack-ram, machine.cmake's
;;; XSPE_MACHINE_STACK_RAM; mips.lisp, "The direct guest stack"): the run loop's side of the facts. Blocks translated
;;; while *REC-SP-DIRECT* is 1 take the stack pointer to be in the active RAM range *REC-SP-BASE*..+size (or another
;;; same-size mirror of it), aligned. Before a run the pointer is tested (REC-SP-MODE): when it temporarily leaves RAM
;;; (e.g., scratchpad or unaligned), coexisting generic-stack blocks (+REC-SP-GENERIC-KEY+) run without resetting the
;;; cache; only a switch to a different-size RAM range drops the blocks, at most +REC-SP-MODES+ times, then the generic
;;; way for good. A store through sp into a line of code goes the interpreter's way, which drops both block kinds
;;; (REC-STACK-STORE-CHECK).

(defmacro define-rec-stack-ram (machine isa)
  (let* ((state (isa-state (find-isa isa))) (w (rec-code-watch-of machine "define-rec-stack-ram"))
         (gprs (core::rf-slot (find :gpr (find-regs state) :key #'core::rf-role))))
    `(progn
       (define-rec-lines-at ,machine)
       (defconstant +rec-sp-modes+ 16)
       (declaim (type u32 *rec-sp-switches*))
       (defparameter *rec-sp-switches* 0 "times the run loop changed the RAM range blocks take the stack pointer to be in")

       (defun rec-stack-store-check (off v)
         "before a store at OFF from H (V the register stored, kept): out to the interpreter's way (REC-RECORD-OUT) when
          its address is in a code line"
         (declare (type (signed-byte 32) off) (type u8 v) (ignorable off v))
         (rec-stack-if
          (let ((k (rec-temp-avoiding v v)) (l (rec-temp-avoiding v v)))
            (declare (type u8 k l))
            (rec-record-out
             (rec-emit-stack-code-line-check (rec-reg :stack-host) (rec-reg :membase) off ,(getf w :line-shift)
                                             (host-rec-lines-at ,(find-symbol "*CODE-LINES*" (find-package machine))) k l))))
         nil)

       (defun rec-sp-in (sp base size)
         (declare (type u32 sp base size))
         (= (logand (wrap 32 (- sp base)) (logior (wrap 32 (lognot (- size 1))) (- (rec-sp-align) 1))) 0))

       (defun rec-sp-mode (cpu)
         "before a run: keep direct-stack blocks when SP is in the active RAM range, run coexisting generic-stack
          blocks (+REC-SP-GENERIC-KEY+, no cache reset) when SP is temporarily outside RAM (e.g., scratchpad), and
          only reset when SP moves to a different RAM range (at most +REC-SP-MODES+ times)"
         (declare (type ,state cpu) (ignorable cpu))
         (rec-stack-if
          (let ((sp (wrap 32 (aref (,gprs cpu) (rec-sp-reg)))))
            (declare (type u32 sp))
            (cond
              ((and (/= *rec-sp-size* 0) (rec-sp-in sp *rec-sp-base* *rec-sp-size*))
               (setq *rec-sp-direct* 1))
              (t
               (let ((base 0) (size 0))
                 (declare (type u32 base size))
                 (cond ,@(loop for (b . n) in (getf (find-model 'build nil) :stack-ram)
                               collect `((rec-sp-in sp ,b ,n) (setq base ,b size ,n))))
                 (cond
                   ((= size 0)
                    (setq *rec-sp-direct* 0))
                   ;; Another mirror of the same RAM size uses the same H = membase + (sp & (size - 1)): reuse direct blocks
                   ((= size *rec-sp-size*)
                    (setq *rec-sp-direct* 1))
                   ((and (= *rec-sp-size* 0) (< *rec-sp-switches* +rec-sp-modes+))
                    (setq *rec-sp-switches* (+ *rec-sp-switches* 1)
                          *rec-sp-direct* 1 *rec-sp-base* base *rec-sp-size* size))
                   ((< *rec-sp-switches* +rec-sp-modes+)
                    (setq *rec-sp-switches* (+ *rec-sp-switches* 1))
                    (rec-reset)
                    (if (= *rec-sp-switches* +rec-sp-modes+)
                        (setq *rec-sp-direct* 0 *rec-sp-base* 0 *rec-sp-size* 0)
                        (setq *rec-sp-direct* 1 *rec-sp-base* base *rec-sp-size* size)))
                   (t
                    (setq *rec-sp-direct* 0)))))))
          nil)
         nil))))

;;; (define-rec-called-run LOOP STATE Q :clock PLACE [:moves (M ...)] [:takes E]): a second CPU's run (above). The clock
;;; is the caller's: it adds what ran.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +rec-second-key+ (ash 1 32) "the second CPU's bit in its blocks' keys (REC-KEY-CPU)")
  (defvar *rec-second* nil "(Q RUNNING): the machine's second CPU that this build makes blocks for")

  (defun rec-second-count (second name)
    "*Q-REC-NAME*, a count of the second CPU"
    (intern (format nil "*~A-REC-~A*" (symbol-name second) name) :rec))

  (defun rec-moved-name (second k) (rec-second-count second (format nil "MOVED-~D" k)))

  (defun rec-load-delay (state isa)
    "STATE's load in flight (DEFCONTROL :load-delay) where ISA has one"
    (let ((ld (getf (find-control state) :load-delay)) (core::*isa-context* isa))
      (and ld (core::static-value (getf ld :when t) nil) ld))))

(defmacro define-rec-called-run (name state second &key clock moves takes)
  "NAME, the blocks at a second CPU's pc for its machine's own loop (above)"
  (let ((pc (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" state))
        (exc (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state))
        (moved (loop for k from 0 below (length moves) collect (rec-moved-name second k))))
    (flet ((n (s) (rec-second-count second s)))
      `(progn
         (declaim (type u64 ,(n "CLOCK") ,@moved ,@(mapcar #'n '("RAN" "NATIVE" "ENTERED" "LINKED" "CALLS" "STEPS" "FIT-STEPS"))))
         (defparameter ,(n "CLOCK") 0 "the clock as the running run of blocks started")
         ,@(loop for m in moved for p in moves collect `(defparameter ,m 0 ,(format nil "and ~S" p)))
         (defparameter ,(n "RAN") 0 "instructions that blocks ran")
         (defparameter ,(n "NATIVE") 0 "of those, natively")
         (defparameter ,(n "ENTERED") 0 "runs of blocks")
         (defparameter ,(n "LINKED") 0 "of those, gone on through a link")
         (defparameter ,(n "CALLS") 0 "interpreter calls the blocks made")
         (defparameter ,(n "STEPS") 0 "steps of the interpreter between them")
         (defparameter ,(n "FIT-STEPS") 0 "of those, because a block did not fit in the time left")
         (defun ,name (cpu max)
           "the block at the pc and those it links to, at most MAX instructions -> how many ran; 0: the machine steps"
           (declare (type ,state cpu) (type u32 max))
           (let ((ran 0))
             (declare (type u32 ran))
             (when (,(rec-guest-name second "MAY-RUN-P") cpu)
               (,(rec-guest-name second "CODE-CHECK"))
               (let* ((pc ,pc) (key (logior ,+rec-second-key+ pc)) (slot (rec-lookup-key pc key)) (len (aref *rec-len* slot)))
                 (declare (type u32 pc slot len) (type u64 key))
                 (setq *rec-cpu* 0)
                 (rec-link-after pc slot len key)
                 (cond ((= len 0))
                       ((> len max) (setq ,(n "FIT-STEPS") (+ ,(n "FIT-STEPS") 1)))
                       (t
                        (setq ,(n "CLOCK") ,clock ,@(mapcan #'list moved (copy-list moves))
                              ,(n "ENTERED") (+ ,(n "ENTERED") 1)
                              ran (with-rec-entries (,state cpu)
                                    (host-code-run-chain (aref *rec-entry* slot) cpu max))
                              ,clock ,(n "CLOCK")
                              ,(n "RAN") (+ ,(n "RAN") ran) ,(n "NATIVE") (+ ,(n "NATIVE") (host-code-chain-native)))
                        (when (> ran len) (setq ,(n "LINKED") (+ ,(n "LINKED") 1)))
                        (rec-link-pend (logior ,+rec-second-key+ ,pc))
                        ,@(when takes `((unless (= ,exc 0) (,takes cpu))))))))
             (when (= ran 0)
               (setq ,(n "STEPS") (+ ,(n "STEPS") 1))
               (rec-link-forget))
             ran))))))

(defmacro define-rec-called-summary (second on say)
  "Q-REC-OPTIONS, which turns the second CPU's blocks on or off (ON), and Q-REC-SUMMARY, its counts after the first's"
  (flet ((n (s) (rec-second-count second s)))
    `(progn
       (defun ,(rec-guest-name second "REC-OPTIONS") (enabled)
         "the second CPU through blocks (ENABLED 1) or the interpreter"
         (declare (type u8 enabled))
         (setq ,on enabled)
         nil)
       (defun ,(rec-guest-name second "REC-SUMMARY") ()
         "the second CPU's counts, after the first's"
         (when (/= (+ ,(n "RAN") ,(n "STEPS")) 0)
           (host-write-string ,(format nil "rec: ~(~A~) entered blocks " (symbol-name second)))
           (host-write-udec ,(n "ENTERED"))
           (host-write-string " times (") (host-write-udec ,(n "LINKED"))
           (host-write-string " went on through links), ran ") (host-write-udec ,(n "RAN"))
           (host-write-string " instructions (") (host-write-udec ,(n "NATIVE"))
           (host-write-string " native), interpreter calls ") (host-write-udec ,(n "CALLS"))
           (host-write-string ", stepped ") (host-write-udec ,(n "STEPS"))
           (host-write-string " (a block too long for the time left ") (host-write-udec ,(n "FIT-STEPS"))
           (host-write-string ")")
           ,@(when say `((,say :cpu 1 :dropped ,(intern (format nil "*~A-DROPPED*" (symbol-name second)) :rec))))
           (host-newline))
         nil))))

(defmacro define-rec-cpus (state first second)
  "the translator's hooks of a machine with a second CPU, each the CPU's whose block is being written (mips.lisp,
   DEFINE-REC-BY-CPU), by the names of FIRST and SECOND, and the reference of a run, for whichever of them runs"
  `(progn
     (declaim (notinline rec-step-address))
     ,@(loop for (hook args . types) in '((fetch (addr) (declare (type u64 addr)))
                                          (step-address (insn) (declare (type u32 insn)))
                                          (mem-read (n high) (declare (type u32 n high)))
                                          (mem-write (n high) (declare (type u32 n high)))
                                          (mem-rmw-read (n) (declare (type u32 n)))
                                          (mem-rmw-write (n) (declare (type u32 n)))
                                          (ram-writes-p ()) (ram-write-temps ()))
             for name = (symbol-name hook)
             collect `(define-rec-by-cpu ,(rec-guest-name 'rec name)
                        (,(rec-guest-name first name) ,(rec-guest-name second name)) ,args ,@types))
     (defhost host-code-run-chain ((entry u32) (cpu ,state) (left u32)) u32
       ,(if *rec-second*
            `(if ,(second *rec-second*)
                 (,(rec-guest-name second "REFERENCE-LINKS") entry cpu left)
                 (rec-reference-links entry cpu left))
            '(rec-reference-links entry cpu left)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-link-guard-forms (state load stack)
    "the test before an exit goes on (emit.lisp): back to the run loop unless no load is in flight (LOAD, DEFCONTROL's
     :load-delay: no register to load, the step's copy the value's) and, for blocks whose STACK is direct and that
     wrote its pointer otherwise than by a constant, it is aligned in its range"
    (flet ((off (k) `(slot-offset ,state ,(state-slot state (car (getf load k))))))
      (unless load (error "rec: ~S has no load delay: the link guard's first test (REC-GUARD-BEGIN-DIFF64) is a load's" state))
      `((defun rec-link-guard-regs ()
          "the host registers the link guard below writes besides its accumulator: callee-saved ones are saved at the
           entry of a block that links (rec-choose-saved)"
          (rec-guard-scratch-mask))
        (defun rec-self-loop-guest-ok-p () nil)
        (defun rec-emit-link-guard ()
          (let ((need-ld (rec-load-may-be-inflight-p))
                (need-sp ,(if stack '(rec-stack-if (and (= *rec-sp-direct* 1) (= *rec-sp-known* 0)) nil) nil)))
            (if (or need-ld need-sp)
                (progn
                  (if need-ld
                      (progn
                        (rec-guard-begin-diff64 ,(off :copy) ,(off :value))
                        (rec-guard-or-slot8 ,(off :reg)))
                      (rec-guard-begin-zero))
                  ,@(when stack
                      '((when need-sp
                          (rec-guard-or-gpr-sub-mask (rec-sp-reg) *rec-sp-base*
                                                     (logior (wrap 32 (lognot (- *rec-sp-size* 1))) (- (rec-sp-align) 1))))))
                  (rec-guard-finish))
                0)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-left-after (insns body)
    "the form that gives BODY, a step's, in which the variable FN is the instruction's function or nil: true after one of
     INSNS too"
    (if insns
        `(cond ((null fn) '(or ,body ,(rec-word-of-form 'insn insns)))
               ((member fn ',(mapcar #'insn-fn insns)) '(progn ,body t))
               (t ',body))
        `',body)))

(defmacro define-rec-machine (machine isa &key step run steps insns pending retired clock costs inside hooks second moves
                                            takes on running at (from 0) translate touch (entries :machine))
  "MACHINE's half of its recompiler (above)"
  (let* ((pkg (or (find-package machine) (error "define-rec-machine: no package ~S" machine)))
         (state (isa-state (find-isa isa)))
         (ctrl (find-control state))
         (pc (rec-guest-place (getf ctrl :pc) "pc (DEFCONTROL :pc)" state))
         (exc (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state))
         (aw (getf ctrl :addr-width)) (ib (getf ctrl :insn-bytes))
         (q (or second 'rec)) (key (if second +rec-second-key+ 0))
         (fetch (rec-guest-name (or hooks q) "FETCH"))
         (address (rec-guest-name (or hooks q) "STEP-ADDRESS"))
         (step-name (rec-guest-name q "STEP")) (body-name (rec-guest-name q "STEP-BODY"))
         (load (rec-load-delay state isa))
         (stack (and (not second) (getf (find-model 'build nil) :stack-ram)))
         (pos (and (or retired clock costs) t)) (args (if pos '(cpu insn pos) '(cpu insn)))
         ;; what may change how addresses are translated: the block is left after it (REC-TRANSLATED-P asks again)
         (movers (when translate
                   (let ((reads (getf translate :reads)))
                     (rec-writers-of state (append (funcall reads 1 'cpu) (funcall reads 0 'cpu))))))
         ;; the family's own parts, by its name: each instruction's own entry, and its line of the summary
         (own (find-symbol (format nil "DEFINE-~A-REC-STEPS" (symbol-name state)) :rec))
         (say (find-symbol (format nil "REC-SAY-~A-CODE" (symbol-name state)) :rec)))
    (unless (cond (second (and retired on running (not (or run clock costs hooks))))
                  (clock (not (or run retired costs)))
                  (costs (not (or run retired hooks)))
                  (t run))
      (error "define-rec-machine: ~S: :clock ~S, or :costs ~S, or :run ~S with :retired ~S, or :second ~S with :retired, ~
              :on ~S and :running ~S: one of the four" machine clock costs run retired second on running))
    (unless (eq (and costs t) (and inside t))
      (error "define-rec-machine: ~S: :costs ~S and :inside ~S go together" machine costs inside))
    (when (and (not second) (or moves on running at (not (eql from 0))))
      (error "define-rec-machine: ~S: :moves, :on, :running, :at and :from are a :second CPU's" machine))
    (when (and takes (not (or second costs clock)))
      (error "define-rec-machine: ~S: :takes ~S is a :second CPU's, or with :costs or :clock" machine takes))
    (unless (member entries '(:machine :guest))
      (error "define-rec-machine: ~S: :entries ~S is not :machine or :guest" machine entries))
    (when (and (eq entries :guest) (or second costs hooks))
      (error "define-rec-machine: ~S: with :second, :costs or :hooks the machine makes the entries, not DEFINE-REC-GUEST" machine))
    (when second (setq *rec-second* (list second running)))
    (when (core::exct-interrupts (find-exceptions state))
      (setq pending (append pending `((with-isa (,isa) (interrupt-p))))))
    (flet ((of (n) (or (find-symbol n pkg) (error "define-rec-machine: ~S has no ~A" machine n))))
      (dolist (p pending)
        (when (and (symbolp p) (not (member p (getf ctrl :carried) :key #'car)))
          (error "define-rec-machine: :pending ~S is no place of ~S's DEFCONTROL :carried ~S" p state (getf ctrl :carried))))
      `(progn
         (define-rec-code-views ,machine ,isa :prefix ,q :fetch ,fetch :at ,at :from ,from
                                :grain ,(getf translate :grain) :touch ,touch)
         ,@(when translate `((define-rec-translated ,machine ,state ,@translate)))
         ,@(when inside `((define-rec-outside ,isa ,@inside)))
         ,@(when stack `((define-rec-stack-ram ,machine ,isa)))
         ,@(when second
             `((define-rec-called-run ,steps ,state ,second :clock ,retired :moves ,moves :takes ,takes)))
         ,@(when (and retired (not second))
             `((declaim (type u64 *rec-blk-retired*))
               (defparameter *rec-blk-retired* 0 "the instructions retired as the running run of blocks started")))
         (defmacro ,body-name (form &optional fn)
           ;; FN: the function of the one instruction that FORM runs; without it, any, whose word is INSN
           (declare (ignorable fn))
           (subst form 'the-step
                  ,(let ((step `(the-step
                                  ,@(cond (clock '((rec-account (+ pos 1))))
                                          (costs `((,(getf costs :charge) cpu) (setq *rec-acc* (+ pos 1)))))
                                  (or (/= ,exc 0) (/= ,pc (wrap ,aw (+ pc ,ib)))
                                      ;; a store into translated code: the next instruction may be new
                                      (/= ,(of "*CODE-NDIRTY*") 0) (/= ,(of "*CODE-OVERFLOW*") 0)
                                      ,@(loop for m in moves for k from 0 collect `(/= ,m ,(rec-moved-name second k)))
                                      ;; an event before the one that the run was measured to
                                      ,@(when clock `((< ,(getf clock :next-event) *rec-until*)))
                                      ,@(mapcar (lambda (p) (if (symbolp p) `(/= (,p cpu) 0) p)) pending)))))
                     (rec-left-after movers
                      `(let ((pc (wrap ,aw ,pc)))
                         (declare (type (unsigned-byte ,aw) pc))
                         ,@(cond (second
                                  `((setf ,retired (wrap 64 (+ ,(rec-second-count second "CLOCK") pos)))
                                    (setq ,(rec-second-count second "CALLS") (+ ,(rec-second-count second "CALLS") 1))))
                                 (retired
                                  `((setf ,(rec-guest-place retired "retired" state) (wrap 64 (+ *rec-blk-retired* pos)))
                                    (setq *rec-calls-run* (+ *rec-calls-run* 1)))))
                         ,@(when (or clock costs) '((rec-account pos)))
                         ,@(if costs
                               (let ((now-sym (getf costs :now))
                                     (next-sym (getf costs :next-event))
                                     (each-sym (getf costs :each))
                                     (data-sym (second (getf costs :record)))
                                     (load-cyc (getf costs :load)))
                                 `((let ((io (rec-io-p insn cpu)))
                                     (setq ,@(mapcan #'list (copy-list (getf costs :record)) (list 1 0 0)))
                                     the-step
                                     (,(getf costs :charge) cpu)
                                     (setq *rec-acc* (+ pos 1))
                                     (let ((leave (or (/= ,exc 0) (/= ,pc (wrap ,aw (+ pc ,ib)))
                                                      (/= ,(of "*CODE-NDIRTY*") 0) (/= ,(of "*CODE-OVERFLOW*") 0)
                                                      (< ,next-sym *rec-until*)
                                                      (>= ,now-sym ,next-sym)
                                                      ,(if each-sym
                                                           `(and (= ,each-sym 0) (> ,data-sym ,load-cyc))
                                                           `(> ,data-sym ,load-cyc))
                                                      ,@(mapcar (lambda (p) (if (symbolp p) `(/= (,p cpu) 0) p)) pending))))
                                       (when (and io leave) (setq *rec-io-exits* (+ *rec-io-exits* 1)))
                                       leave))))
                               step))))))
         ;; the whole step, which fetches and decodes: for a word that no instruction decodes, and for the reference
         (define-entry ,step-name ,(substitute #\_ #\- (string-downcase (symbol-name step-name))) ,args
           (declare (type ,state cpu) (type u32 ,@(cdr args)) ,@(unless (or costs movers) '((ignore insn))))
           (,body-name (,step cpu)))
         ,@(cond ((eq entries :guest) nil)
                 (own `((declaim (notinline ,address))
                        (,own ,(intern (symbol-name isa) :keyword) ,step-name ,body-name :pos ,pos :address ,address
                              ,@(when costs '(:fetch t))
                              ,@(when second `(:prefix ,(symbol-name step-name))))))
                 (t `((declaim (notinline ,address))
                      (define-rec-entry-group ,(rec-guest-name q "MACHINE-STEP-ENTRIES") ,step-name)
                      (defun ,address (insn) (declare (type u32 insn) (ignore insn)) (entry-address ,step-name)))))
         ;; the translator's, one for both CPUs
         ,@(unless (or second (eq entries :guest))
             `((defun rec-links-p () t)
               ,@(when pos '((defun rec-step-pos-p () t)))
               ,@(unless costs
                   `((defun rec-link-ways () 2)
                     ;; the table names a block by the pc alone for the first CPU only: a second one's key is more
                     (defun rec-link-probe-p () ,(if hooks '(= *rec-cpu* 0) t))))
               ,@(when (and costs (or load stack)) (rec-link-guard-forms state load stack))))
         (define-rec-reference-links ,state ,pc (,step-name cpu (,fetch ,pc) ,@(when pos '(n)))
           ,@(cond (second `(nil k ,(rec-guest-name second "REFERENCE-LINKS") (logior ,key ,pc)))
                   (costs (if (and stack (regmap-opt :stack-host))
                              `((= *rec-unrun* 1) (aref *rec-worst-all* slot) rec-reference-links
                                (if (= *rec-sp-direct* 1) ,pc (logior +rec-sp-generic-key+ ,pc)))
                              '((= *rec-unrun* 1) (aref *rec-worst-all* slot))))))
         ,@(cond ((or hooks second) nil)
                 ((eval (getf clock :links t))
                  `((defhost host-code-run-chain ((entry u32) (cpu ,state) (left u32)) u32
                      (rec-reference-links entry cpu left))))
                 ;; blocks that do not link run one at a time (DEFINE-REC-TIMED-STEP)
                 (t `((define-rec-reference-run ,state ,pc pc (,step-name cpu (,fetch ,pc) n))
                      (defhost host-code-run ((entry u32) (cpu ,state)) u32
                        (rec-reference-run entry cpu)))))
         ,@(cond (second nil)
                 (clock `((define-rec-timed-step ,steps ,state :insns ,insns :takes ,takes ,@clock)))
                 (costs `((define-rec-costed-step ,steps ,machine ,isa :insns ,insns :takes ,takes ,@costs)))
                 (t `((define-rec-slice-steps ,steps ,state :run ,run :step ,step ,@(when retired `(:retired ,retired))))))
         (define-rec-code-check ,machine ,state :prefix ,q :at ,at
           ,@(if (and stack (regmap-opt :stack-host))
                 `(:keys ((,key ,ib) (,(logior key +rec-sp-generic-key+) ,ib)))
                 `(:key ,key)))
         (defun ,(rec-guest-name q "MAY-RUN-P") (cpu)
           "may a block run at the pc (above)?"
           (declare (type ,state cpu))
           (and ,@(unless second '((= *rec-enabled* 1))) ,@(when costs '((= *rec-step-next* 0)))
                (rec-boundary-clear-p ,state cpu)
                ;; a load to a register that stays 0 leaves no register to load, but its value, which the next step evens
                ,@(when load
                    (flet ((of (k) (rec-guest-place (getf load k) "load (DEFCONTROL :load-delay)" state)))
                      `((= ,(of :copy) ,(of :value)))))
                ,@(loop for p in pending unless (symbolp p) collect `(not ,p))
                (/= (,(rec-guest-name q "PHYS") ,pc) #xFFFFFFFF)
                ,@(when translate '((rec-translated-p cpu)))))
         ,(if second
              `(define-rec-called-summary ,second ,on ,say)
              `(defun rec-summary ()
                 "the recompiler's counts, after the run's summary"
                 (rec-say-blocks)
                 ,@(when say `((,say)))
                 ,@(when costs '((host-write-string ", device exits ") (host-write-udec *rec-io-exits*)))
                 ,@(when translate
                     '((host-write-string ", stepped for addresses mapped elsewhere ") (host-write-udec *rec-unmapped-steps*)))
                 (host-write-string "; ") (rec-say-chains)
                 (host-write-string ")")
                 ,@(when retired '((host-write-string ", interpreter calls ") (host-write-udec *rec-calls-run*)))
                 (host-write-string ", stepped ") (host-write-udec (- ,insns (rec-ran)))
                 ,@(when run '((host-write-string " (a block too long for the slice's rest ") (host-write-udec *rec-fit-steps*)
                               (host-write-string ")")))
                 ,@(when costs '((host-write-string " (for an event ") (host-write-udec *rec-worst-steps*)
                                 (host-write-string "); account: fast ") (host-write-udec *rec-acc-fast*)
                                 (host-write-string ", line ") (host-write-udec *rec-acc-line*)
                                 (host-write-string ", slow ") (host-write-udec *rec-acc-slow*)))
                 ,@(when stack
                     '((rec-stack-if
                        (progn (host-write-string "; through sp: loads ") (host-write-udec *rec-sp-loads*)
                               (host-write-string ", stores ") (host-write-udec *rec-sp-stores*)
                               (host-write-string " direct, ") (host-write-udec *rec-sp-generic*)
                               (host-write-string " generic; sp ranges changed ") (host-write-udec *rec-sp-switches*)))))
                 ,@(when (and costs (find-symbol "REC-SYSCALL-SUMMARY" :rec)) '((rec-syscall-summary)))
                 (host-newline)
                 nil))))))

;;; ---- a machine whose native instructions all take the same time -------------------------------------------------
;;; (define-rec-prefix-run STATE :step S :cost C :charge FORM [:stops (PLACE ...)]): the run of a block for a machine
;;; whose clock is time, on a processor whose native instructions touch registers alone, so that each costs it C. A
;;; block may then stop before any of its instructions (DEFINE-REC-PREFIX-EXIT), and one interpreted instruction, S,
;;; ends it: what S costs, it charges itself. FORM charges N native instructions at once (N and CPU are bound), before
;;; S or after the run. The interpreter's reference, for a Lisp, ends at an exception and where a place of STATE in
;;; STOPS is not 0 (HALT, STOP).
;;;
;;;   (rec-run-prefix cpu slot budget room)
;;;                    the block in SLOT at the pc: as many of its instructions as end before BUDGET of the time passes,
;;;                    at most ROOM (0: no bound) -> how many ran; 0, none: the machine steps the interpreter
;;;   (rec-say-runs [INSNS])   for the summary: blocks run, instructions, native ones, what of INSNS was stepped

(defmacro define-rec-prefix-run (state &key step cost charge stops)
  "the run of a block whose native instructions cost COST each, or :PER-INSN for variable per-instruction costs"
  (let ((pc (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" state))
        (per-insn (eq cost :per-insn)))
    (unless charge (error "define-rec-prefix-run: ~S gives no :charge (a form that charges native instructions)" state))
    `(progn
       (declaim (type u32 *rec-blk-native* *rec-charged* ,@(when per-insn '(*rec-blk-cyc* *rec-blk-extra*))))
       (define-rec-switch)
       (defparameter *rec-blk-native* 0 "leading native instructions in the running block")
       (defparameter *rec-charged* 0 "native instructions already charged in the running block")
       ,@(when per-insn
           '((defparameter *rec-blk-cyc* 0 "cycles to charge for the running block's fitted native prefix")
             (defparameter *rec-blk-extra* 0 "extra counter to charge for the running block's fitted native prefix")))
       (defun rec-account (cpu upto)
         "charge the running block's native instructions from *REC-CHARGED* to UPTO"
         (declare (type ,state cpu) (type u32 upto) (ignorable cpu))
         (when (> upto *rec-charged*)
           (let ((n (- upto *rec-charged*))
                 ,@(when per-insn '((cycles *rec-blk-cyc*) (extra *rec-blk-extra*))))
             (declare (type u32 n ,@(when per-insn '(cycles extra)))
                      (ignorable n ,@(when per-insn '(cycles extra))))
             (setq *rec-charged* upto)
             ,charge))
         nil)
       (define-entry rec-step "rec_step" (cpu insn)
         (declare (type ,state cpu) (type u32 insn) (ignore insn))
         (rec-account cpu *rec-blk-native*)
         (,step cpu)
         t)
       (define-rec-entry-group rec-prefix-step-entries rec-step)
       (defun rec-step-address (insn)
         (declare (type u32 insn) (ignore insn))
         (entry-address rec-step))
       (define-rec-prefix-exit ,state :cost ,cost)
       (defhost host-code-run-upto ((entry u32) (cpu ,state) (fit u32)) u32
         (rec-reference-run entry cpu fit))
       (defun rec-reference-run (entry cpu fit)
         (let* ((slot (rec-slot ,pc)) (len (min fit (aref *rec-len* slot))) (n 0))
           (unless (= (aref *rec-entry* slot) entry) (error "no block at ~X has entry ~D" ,pc entry))
           (loop
             (when (>= n len) (return))
             (setq n (+ n 1))
             (,step cpu)
             (when (or ,@(loop for p in (cons (core::exct-place (find-exceptions state)) stops)
                               collect `(/= ,(rec-guest-place p "a stop" state) 0)))
               (return)))
           ;; the interpreter charged them all
           (setq *rec-charged* (min n *rec-blk-native*))
           n))
       ,(if per-insn
            `(defun rec-run-prefix (cpu slot budget room)
               "the block in SLOT within BUDGET and ROOM -> the instructions run (per-instruction variable costs)"
               (declare (type ,state cpu) (type u32 slot) (type u64 budget room))
               (let* ((len (aref *rec-len* slot))
                      (k (logcount (aref *rec-mask* slot))))
                 (declare (type u32 len k))
                 (if (or (= k 0) (= budget 0))
                     0
                     (let* ((packed (aref *rec-slot-cost* slot))
                            (tot-cyc (logand packed #xFFFF))
                            (tot-ext (ash packed -16))
                            (fit 0)
                            (blk-cyc tot-cyc)
                            (blk-ext tot-ext))
                       (declare (type u32 packed tot-cyc tot-ext fit blk-cyc blk-ext))
                       (if (and (< tot-cyc budget) (or (= room 0) (>= room k)))
                           (setq fit (if (or (= room 0) (>= room len)) len (wrap 32 room)))
                           (let ((a ,pc)
                                 (lim (if (and (/= room 0) (< room k)) (wrap 32 room) k))
                                 (m 0) (cc 0) (ce 0))
                             (declare (type u64 a) (type u32 lim m cc ce))
                             (loop while (< m lim) do
                               (let* ((w (rec-fetch a))
                                      (nc (+ cc (rec-insn-cycles w))))
                                 (declare (type u32 w nc))
                                 (when (>= nc budget) (return))
                                 (setq cc nc
                                       ce (+ ce (rec-insn-extra w))
                                       a (wrap 64 (+ a (rec-insn-bytes w)))
                                       m (+ m 1))))
                             (setq fit m blk-cyc cc blk-ext ce)))
                       (if (= fit 0)
                           0
                           (progn
                             (setq *rec-blk-native* k
                                   *rec-blk-cyc* blk-cyc
                                   *rec-blk-extra* blk-ext
                                   *rec-charged* 0
                                   *rec-entered* (+ *rec-entered* 1))
                             (let ((ran (with-rec-entries (,state cpu)
                                          (host-code-run-upto (aref *rec-entry* slot) cpu fit))))
                               (declare (type u32 ran))
                               (rec-account cpu (min ran k))
                               (rec-count-run slot ran))))))))
            `(defun rec-run-prefix (cpu slot budget room)
               "the block in SLOT within BUDGET and ROOM -> the instructions run (above)"
               (declare (type ,state cpu) (type u32 slot) (type u64 budget room))
               (let* ((len (aref *rec-len* slot)) (k (logcount (aref *rec-mask* slot)))
                      ;; all of the block when its native instructions all end in time, else those that do (its prefix exit)
                      (natives (rec-fit budget))
                      (fit (min (if (= room 0) len (min len room)) (if (>= natives k) len natives))))
                 (declare (type u32 len k natives fit))
                 (if (or (= k 0) (= fit 0))
                     0
                     (progn
                       (setq *rec-blk-native* k *rec-charged* 0 *rec-entered* (+ *rec-entered* 1))
                       (let ((ran (with-rec-entries (,state cpu)
                                    (host-code-run-upto (aref *rec-entry* slot) cpu fit))))
                         (declare (type u32 ran))
                         (rec-account cpu (min ran k))
                         (rec-count-run slot ran))))))))))

(defmacro rec-say-runs (&optional insns)
  `(progn (host-write-string "; ran ") (host-write-udec *rec-entered*) (host-write-string " blocks, ")
          (host-write-udec (rec-ran)) (host-write-string " instructions (") (host-write-udec (rec-ran-native))
          (host-write-string " native)")
          ,@(when insns `((host-write-string ", stepped ") (host-write-udec (- ,insns (rec-ran)))))
          (host-newline)
          nil))
