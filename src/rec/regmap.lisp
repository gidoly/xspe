;;;; regmap.lisp - the host register map mechanism of recompiled code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One table per guest says what every host register is for inside its
;;;; recompiled code (docs/rec.md); (define-regmap guest table :state type)
;;;; installs it for the guest GUEST (a keyword, as define-rec-guest names
;;;; it), checks it, and makes the run-time tables the emitter reads. The host
;;;; is x86-64 or IA-32 (src/isel/host-x86.lisp's family): the table's :host
;;;; says which. Guests that share a build (the PS3's PPU and SPU) share the
;;;; roles every block's trampolines use (:membase, :context, :scratch,
;;;; :vec-scratch): a second guest's table that differs there is refused, with
;;;; both; each keeps its own aliases (src/rec/guest.lisp), and the map's
;;;; other keys below are the first guest's. Roles:
;;;;
;;;;   :membase    guest memory: the base of the flat mapping of the guest's
;;;;               address space (a one-level page table); loads and stores
;;;;               are [membase + address]
;;;;   :context    the runtime context: the guest state struct; guest
;;;;               registers that are not hot live there
;;;;   :gpr-alias  hot guest GPRs of a block, chosen per block by use count
;;;;   :vec-scratch  pinned for x86 forms that need a fixed vector operand
;;;;   :vec-alias  hot guest vector registers (none until vec.lisp keeps one)
;;;;   :scratch    the allocator's temporaries, dead at the end of each
;;;;               guest instruction, taken in this order (the caller-saved
;;;;               first: a block saves rbx and rbp only when it needs that
;;;;               many); rax and rdi are also the call sequence's. A
;;;;               register also in :gpr-alias is a temporary in a block
;;;;               whose instructions need that many at once, else an alias
;;;;               (emit.lisp, rec-choose-hot)
;;;;   :gpr-bits   (not a role) the width of a guest GPR in its state struct,
;;;;               64 when absent; a narrower one is loaded zero-extended
;;;;   :pc-bits    (not a role) the width of its pc and npc, 64 when absent
;;;;   :slot-shift (not a role) the block table hashes the block's key from
;;;;               this bit (the instructions' alignment; 2 when absent: words)
;;;;   :slot-bits  (not a role) the block table has 2^this slots, 21 bytes
;;;;               each (block.lisp); 20 when absent (21 MiB)
;;;;   :host       (not a role) :x86-64 (when absent) or :i386: the register
;;;;               names, the forms' widths and the calling convention (SysV
;;;;               AMD64: arguments in rdi, rsi; cdecl: on the stack)
;;;;   :gprs       (not a role) the guest GPR numbers the emitter places, 32
;;;;               when absent (a VR4300's or a PPU's on IA-32: 64, two
;;;;               halves each; a guest's own map's, for its context)
;;;;
;;;; On IA-32 there are 7 registers: no membase (a guest address's host
;;;; offset is the displacement's base, HOST-EA's window, or an access is a
;;;; call: the machine's bus), and the call sequence's registers are EAX
;;;; (the result) and those cdecl lets a callee clobber, EAX ECX EDX.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *rec-regmap* nil "the first guest's register map: ((role register...) ...), its shared roles every guest's")
  (defvar *rec-regmaps* nil "((guest . map) ...), in the order the guests declared them")
  (defvar *rec-guest-states* nil "((guest . state type) ...): each guest's state, whose DEFREGS and DEFCONTROL it is")

  (defparameter *rec-shared-roles* '(:membase :context :scratch :vec-scratch)
    "the roles every guest's blocks share: the trampolines and the emitter use them")

  (defparameter *x86-gpr-names*
    '("RAX" "RCX" "RDX" "RBX" "RSP" "RBP" "RSI" "RDI" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

  (defparameter *i386-gpr-names* '("EAX" "ECX" "EDX" "EBX" "ESP" "EBP" "ESI" "EDI"))

  ;; what a called C function must preserve: SysV AMD64, and cdecl (the
  ;; System V i386 ABI's)
  (defparameter *sysv-callee-saved* '("RBX" "RBP" "R12" "R13" "R14" "R15"))
  (defparameter *cdecl-callee-saved* '("EBX" "EBP" "ESI" "EDI"))

  (defun regmap-value (key default)
    "the guest's value KEY of the map (:gpr-bits: the width of its GPRs in
     its state, :pc-bits: of its pc and npc), DEFAULT when it gives none"
    (let ((e (assoc key *rec-regmap*))) (if e (second e) default)))

  (defun rec-host-key () (regmap-value :host :x86-64))

  (defun rec-i386-p () (eq (rec-host-key) :i386))

  (defun host-gpr-names () (if (rec-i386-p) *i386-gpr-names* *x86-gpr-names*))

  (defun host-callee-saved () (if (rec-i386-p) *cdecl-callee-saved* *sysv-callee-saved*))

  (defun host-reg-number (name)
    "the encoding number of host register NAME (a GPR or an xmm)"
    (let ((s (symbol-name name)))
      (or (position s (host-gpr-names) :test #'string=)
          (and (> (length s) 3) (string= (subseq s 0 3) "XMM") (parse-integer s :start 3))
          (error "~S is not a register of the host ~(~A~)" name (rec-host-key)))))

  (defun guest-regmap (guest)
    (or (cdr (assoc guest *rec-regmaps*)) (error "no register map for the guest ~S (define-regmap)" guest)))

  (defun guest-regmap-numbers (guest role)
    (mapcar #'host-reg-number (cdr (assoc role (guest-regmap guest)))))

  (defun state-slot (state accessor)
    "the slot of STATE's struct that ACCESSOR (STATE-SLOT) reads"
    (let ((s (symbol-name accessor)) (p (concatenate 'string (symbol-name state) "-")))
      (unless (and (> (length s) (length p)) (string= p (subseq s 0 (length p))))
        (error "~S is not an accessor of ~S" accessor state))
      (intern (subseq s (length p)) (symbol-package state))))

  (defun guest-context (guest)
    "what the emitter reads of GUEST, from its declarations: its GPR file
     (DEFREGS :role :gpr; held in host GPRs only when 64 bits wide or less:
     :gprs is then its count, else 0), the file named FPR if there is one,
     its pc and npc (DEFCONTROL; slots the smallest unsigned of :addr-width
     bits) and its map's aliases"
    (let* ((state (or (cdr (assoc guest *rec-guest-states*))
                      (error "the guest ~S has no :state (define-regmap)" guest)))
           (gpr (or (find :gpr (find-regs state) :key #'rf-role)
                    (error "~S declares no register file of role :gpr (DEFREGS)" state)))
           (width (rf-width gpr))
           (fpr (regs-file state 'fpr nil))
           (c (find-control state))
           (aw (getf c :addr-width))
           ;; a map that holds a register as halves (:gprs, :gpr-bits: the PPU on IA-32) says so itself
           (map (cdr (assoc guest *rec-regmaps*)))
           (mgprs (second (assoc :gprs map)))
           (mbits (second (assoc :gpr-bits map))))
      (unless (integerp width) (error "~S's GPR file has a width of the model's (~S): not yet" state width))
      (list :state state
            :gprs (cond (mgprs) ((<= width 64) (rf-count gpr)) (t 0))
            :vgprs (if (= (or mbits width) 128) (rf-count gpr) 0)
            :gpr-bytes (floor (or mbits width) 8)
            :gpr-slot (state-slot state (rf-slot gpr))
            :fpr-slot (and fpr (state-slot state (rf-slot fpr)))
            :pc-slot (state-slot state (car (getf c :pc)))
            :npc-slot (state-slot state (car (getf c :npc)))
            :pc-bytes (cond ((<= aw 8) 1) ((<= aw 16) 2) ((<= aw 32) 4) (t 8))
            :insn-bytes (getf c :insn-bytes)
            :aliases (guest-regmap-numbers guest :gpr-alias))))

  (defun regmap (role)
    (or (cdr (assoc role *rec-regmap*)) (error "no register has role ~S" role)))

  (defun regmap-opt (role)
    "the registers of ROLE, nil when the map gives it none"
    (cdr (assoc role *rec-regmap*)))

  (defvar *rec-statics* nil
    "the guest's static values besides its fields and PC, which its plans
     and guards name, as ((symbol form) ...): FORM, a run-time global the
     translator sets, gives the value when an instruction is translated
     (AArch32's ITSTATE)")

  (defun regmap-numbers (role) (mapcar #'host-reg-number (regmap role)))

  (defun regmap-numbers-opt (role) (mapcar #'host-reg-number (regmap-opt role)))

  ;; the map's invariants: the GPR roles do not overlap, the stack pointer
  ;; has none, the call sequence's registers are scratch (x86-64: rax, the
  ;; callee's address and the result, and rdi, the argument; IA-32: EAX
  ;; ECX EDX, which a cdecl callee may clobber)
  (defun check-regmap ()
   ;; a guest may have no GPR aliases (its GPRs wider than a host register)
   ;; a register may be both an alias and a scratch one: the block's need of temporaries decides
   ;; which it is (emit.lisp, rec-choose-hot)
   (let ((gprs (append (regmap-opt :membase) (regmap :context)
                       (remove-if (lambda (r) (member (symbol-name r) (mapcar #'symbol-name (regmap :scratch))
                                                      :test #'string=))
                                  (regmap-opt :gpr-alias))
                       (regmap :scratch))))
    (unless (member (rec-host-key) '(:x86-64 :i386))
      (error "*rec-regmap*: no host ~S" (rec-host-key)))
    (unless (or (rec-i386-p) (regmap-opt :membase))
      (error "*rec-regmap*: an x86-64 map needs a membase"))
    (unless (= (length (remove-duplicates (mapcar #'symbol-name gprs) :test #'string=)) (length gprs))
      (error "*rec-regmap*: a GPR has two roles"))
    (when (member (if (rec-i386-p) "ESP" "RSP") gprs :key #'symbol-name :test #'string=)
      (error "*rec-regmap*: the stack pointer has a role"))
    (dolist (r (if (rec-i386-p) '("EAX" "ECX" "EDX") '("RAX" "RDI")))
      (unless (member r (regmap :scratch) :key #'symbol-name :test #'string=)
        (error "*rec-regmap*: ~A must be scratch" r)))
    (when (< (length (regmap :scratch)) (if (rec-i386-p) 3 6))
      (error "*rec-regmap*: plans need at least ~D scratch registers" (if (rec-i386-p) 3 6))))))

(defmacro rec-reg (role &optional (i 0))
  "the number of the I-th register of ROLE (a constant)"
  (nth i (regmap-numbers role)))

(defmacro rec-ngprs ()
  "the guest GPR numbers the emitter places (a constant: 32, or 64 for
   registers in two halves)"
  (regmap-value :gprs 32))

(defmacro rec-nvgprs ()
  "the guest 128-bit GPR count, or 0 when its GPRs are narrower than 128 bits"
  (let* ((first (caar *rec-regmaps*))
         (state (and first (cdr (assoc first *rec-guest-states*)))))
    (if state
        (getf (guest-context first) :vgprs)
        0)))

(defmacro rec-word-bytes ()
  "the bytes of a host register (8 on x86-64, 4 on IA-32)"
  (if (rec-i386-p) 4 8))

(defmacro rec-gpr-bits ()
  "the width of a guest GPR in its state (a constant)"
  (regmap-value :gpr-bits 64))

(defmacro rec-slot-shift ()
  "the block table hashes a block's key from this bit on (the alignment of
   an instruction; 2 when the map gives none)"
  (regmap-value :slot-shift 2))

(defmacro rec-slot-bits ()
  "the block table has 2^this slots (a constant): a fact of the host's
   memory (the map's :slot-bits; 20 when it gives none). Each slot takes 21
   bytes (block.lisp)"
  (regmap-value :slot-bits 20))

(defmacro rec-pc-bits ()
  "the width of the guest's pc and npc in its state (a constant)"
  (regmap-value :pc-bits 64))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun install-regmap (guest table)
    "TABLE as GUEST's map: checked, and its shared roles those of the guests
     before it -> t for the first guest (whose map gives the shared tables)"
    (let ((first (or (null *rec-regmaps*) (eq (caar *rec-regmaps*) guest))))
      ;; a guest installed again (at load, after its expansion) keeps its place
      (let ((*rec-regmap* table)) (check-regmap))
      (unless first
        (dolist (role *rec-shared-roles*)
          (unless (equal (mapcar #'symbol-name (cdr (assoc role table)))
                         (mapcar #'symbol-name (cdr (assoc role (cdar *rec-regmaps*)))))
            (error "define-regmap: ~S gives ~S the registers ~S, ~S gives it ~S: guests in one build share it"
                   guest role (cdr (assoc role table)) (caar *rec-regmaps*) (cdr (assoc role (cdar *rec-regmaps*)))))))
      (if (assoc guest *rec-regmaps*)
          (setf (cdr (assoc guest *rec-regmaps*)) table)
          (setq *rec-regmaps* (append *rec-regmaps* (list (cons guest table)))))
      (when first (setq *rec-regmap* table))
      first)))

(defmacro define-regmap (guest table &key state)
  "install TABLE as the register map of GUEST, whose state type is STATE,
   check it; the first guest's makes the run-time tables of the shared roles"
  (let ((first (install-regmap guest table)))
    (setf *rec-guest-states* (cons (cons guest state) (remove guest *rec-guest-states* :key #'car)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (install-regmap ',guest ',table)
         (setf *rec-guest-states* (cons (cons ',guest ',state) (remove ',guest *rec-guest-states* :key #'car))))
       ,@(when first '((define-regmap-tables))))))

(defmacro define-regmap-tables ()
  (let ((scratch (regmap-numbers :scratch)))
    `(progn
       (defconstant +rec-nscratch+ ,(length scratch))
       ;; a bit per scratch register, to tell a temporary from an alias
       (defconstant +rec-scratch-mask+ ,(reduce #'logior (mapcar (lambda (r) (ash 1 r)) scratch)))
       ;; the callee-saved registers the trampoline saves, in push order
       (declaim (type (simple-array u8 (,(length (host-callee-saved)))) *rec-saved*)
                (type (simple-array u8 (,(length scratch))) *rec-scratch*))
       (defparameter *rec-saved*
         (make-array ,(length (host-callee-saved)) :element-type '(unsigned-byte 8)
                     :initial-contents ',(mapcar (lambda (s) (position s (host-gpr-names) :test #'string=))
                                                 (host-callee-saved))))
       (defparameter *rec-scratch*
         (make-array ,(length scratch) :element-type '(unsigned-byte 8) :initial-contents ',scratch)))))

