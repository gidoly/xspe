;;;; regmap.lisp - the host register map mechanism of recompiled code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One table per guest says what every host register is for inside its recompiled code
;;;; (docs/rec.md). (define-regmap guest table :state type) installs and checks it;
;;;; (define-derived-regmap ...) and (define-auto-regmap ...) compute it from DEFREGS,
;;;; DEFABI, DEFINSN fixed-operand constraints, and *REC-HOST-LAYERS*. Guests sharing a
;;;; build share trampoline roles (:membase :context :scratch :vec-scratch).
;;;;
;;;; Roles: :membase (flat guest memory base), :context (guest state struct), :gpr-alias
;;;; (hot block GPRs), :stack-host (direct guest SP when declared), :vec-scratch (vector
;;;; temporaries / fixed vector operands), :vec-alias (hot guest vectors), :scratch
;;;; (allocator temporaries, call registers, and fixed-operand GPRs such as CL/RCX).
;;;; Keys: :gpr-bits, :pc-bits, :slot-shift, :slot-bits, :host, :gprs, :vec-files, :held.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *rec-regmap* nil "the first guest's register map: ((role register...) ...), its shared roles every guest's")
  (defvar *rec-regmaps* nil "((guest . map) ...), in the order the guests declared them")
  (defvar *rec-guest-states* nil "((guest . state type) ...): each guest's state, whose DEFREGS and DEFCONTROL it is")
  (defvar *host-fixed-scratch-cache* (make-hash-table :test 'equal)
    "cache of (host isa insn-count) -> derived fixed-operand scratch GPR names from DEFINSN :fixed operands")

  (defparameter *rec-shared-roles* '(:membase :context :scratch :vec-scratch)
    "the roles every guest's blocks share: the trampolines and the emitter use them")

  (defun regmap-value (key default)
    "the guest's value KEY of *REC-REGMAP*, DEFAULT when absent"
    (let ((e (assoc key *rec-regmap*))) (if e (second e) default)))

  (defun rec-host-key () (regmap-value :host :x86-64))
  (defun rec-i386-p () (eq (rec-host-key) :i386))
  (defun rec-a64-p () (eq (rec-host-key) :a64))
  (defun host-abi () (abi-of-host (rec-host-key)))
  (defun host-gpr-names () (abi-isa-names (abi (host-abi) :isa) :gprs))
  (defun host-callee-saved () (abi (host-abi) :callee-saved))

  (defun host-reg-number (name)
    "the encoding number of host register NAME (a GPR or an xmm)"
    (let ((s (symbol-name name)))
      (or (position s (host-gpr-names) :test #'string=)
          (and (> (length s) 3) (string= (subseq s 0 3) "XMM") (parse-integer s :start 3))
          (error "~S is not a register of the host ~(~A~)" name (rec-host-key)))))

  (defun regmap-stack-host (host)
    "the host register (a name) holding the guest stack pointer's host address on HOST, nil if none"
    (let ((guest (abi-of-build)) (ram (getf (find-model 'build nil) :stack-ram)) (h (abi-of-host host)))
      (and guest ram (not (host-layer host :byte-regs)) (abi guest :sp) (abi h :fp-optional)
           (member (abi h :fp) (abi h :callee-saved) :test #'string=)
           (abi h :fp))))

  (defparameter *rec-host-layers*
    '((:x86-64 :name "x86-64" :word-bits 64 :cmake-host :x86 :isel-host :x86 :layer "emitx86.lisp" :membase t :flat-mem t :bulk-mem t :lcode-chain t :min-scratch 6
               :vector-file (:package "ISA.X86" :state "X86" :file "XMM" :prefix "XMM" :model "HOST" :alias :wide))
      (:i386 :name "IA-32" :word-bits 32 :cmake-host :i386 :isel-host :i386 :layer "emitx86.lisp" :membase nil :bulk-mem nil :lcode-chain nil :min-scratch 3
             :slot-bits 16 :byte-regs ("EAX" "ECX" "EDX" "EBX") :overlap-scratch t)
      (:a64 :name "A64" :word-bits 64 :cmake-host :a64 :isel-host :a64 :layer "emita64.lisp" :membase t :bulk-mem t :lcode-chain t :min-scratch 6 :own ("X0" :fp :link)
            :vector-file (:package "ISA.A64" :state "A64" :file "VREG" :prefix "V" :alias :top))
      (:rv64 :name "RV64" :word-bits 64 :cmake-host :rv64 :isel-host :rv64 :layer "emitrv64.lisp" :membase t :bulk-mem nil :lcode-chain nil :min-scratch 6
             :own ("X5" "X6" "X10" :fp :link))
      (:ppc :name "PPC64" :word-bits 64 :cmake-host :ppc :isel-host :ppc :layer "emitppc.lisp" :membase t :bulk-mem nil :lcode-chain nil :min-scratch 6
            :own ("R0" "R3" "R11" "R12") :big-endian t
            :vector-file (:package "ISA.PPC" :state "PPU" :file "VR" :prefix "V" :alias :pool))
      (:spu :name "SPU" :word-bits 32 :cmake-host :spu :isel-host :spu :layer "spurun.lisp" :membase nil :bulk-mem nil :lcode-chain nil
            :min-scratch 6 :own ("R0" "R124" "R125" "R126") :big-endian t :one-file 42))
    "the recompiler's host layers' own facts, by host key")

  (defparameter *regmap-scratch-want* 8
    "scratch registers kept before giving registers to aliases: plan temporaries plus fixed-operand room")

  (defparameter *regmap-alias-most* 8
    "maximum GPR aliases a derived map gives")

  (defun host-derived-scratch-regs (abi-name)
    "derive 3 emitter scratch register names (ip0 ip1 ip2) from DEFABI alone: highest-numbered volatile
     non-arg non-result registers first (avoiding reg 0 for ip0/ip1), then highest callee-saved registers"
    (let* ((gprs (abi-isa-names (abi abi-name :isa) :gprs))
           (fixed (append (abi-fixed-regs abi-name)
                          (and (stringp (abi abi-name :link)) (list (abi abi-name :link)))))
           (call (append (abi-args abi-name :int) (abi-args abi-name :ptr)
                         (abi-results abi-name :int) (abi-results abi-name :ptr)))
           (cs (abi abi-name :callee-saved))
           (avail (remove-if (lambda (r) (member r fixed :test #'string=)) gprs))
           (vol-free (remove-if (lambda (r) (or (member r call :test #'string=) (member r cs :test #'string=))) avail))
           (r0 (first gprs))
           (vol-nz (reverse (remove r0 vol-free :test #'string=)))
           (cs-rev (reverse (remove-if-not (lambda (r) (member r cs :test #'string=)) avail)))
           (vol-0 (and (member r0 vol-free :test #'string=) (list r0)))
           (pool (append vol-nz cs-rev vol-0)))
      (list (first pool) (second pool) (third pool))))

  (defun host-layer-derived (host key)
    "derive host layer fact KEY from DEFABI, DEFABI-RELOCS and DEFISA when HOST has no explicit entry in *REC-HOST-LAYERS*"
    (let* ((a (abi-of-host host))
           (wb (or (abi a :word-bits) 64))
           (ih (if (assoc host isel::*isel-hosts*)
                   host
                   (intern (symbol-name (abi a :isa)) :keyword)))
           (htbl (cdr (assoc ih isel::*isel-hosts*)))
           (isa-sym (or (and htbl (getf htbl :isa))
                        (let ((row (core::abi-relocs-row a nil)))
                          (and row (getf row :isa) (gethash (getf row :isa) core::*isas*) (getf row :isa)))
                        (and (gethash (abi a :isa) core::*isas*) (abi a :isa)))))
      (case key
        (:name (symbol-name host))
        (:word-bits wb)
        (:cmake-host host)
        (:isel-host ih)
        (:layer "emitisa.lisp")
        (:membase (= wb 64))
        (:flat-mem (= wb 64))
        (:big-endian (let ((info (and isa-sym (gethash isa-sym core::*isas*))))
                       (if info
                           (eq (isa-endian info) :big)
                           (eq (getf (and htbl (getf htbl :memory)) :order) :be))))
        (:min-scratch 4)
        (:own (or (core:abi-reloc-emit a :own)
                  (let* ((ips (host-derived-scratch-regs a))
                         (r0 (first (abi-isa-names (abi a :isa) :gprs)))
                         (res0 (first (abi-results a :int)))
                         (arg0 (first (abi-args a :int)))
                         (pres0 (and (abi-has-ptr-p a :results) (first (abi-results a :ptr))))
                         (parg0 (and (abi-has-ptr-p a :args) (first (abi-args a :ptr)))))
                    (remove-duplicates
                     (remove nil (append ips (list res0 arg0 pres0 parg0)
                                         (when (and r0 (not (member r0 (abi-fixed-regs a) :test #'string=))
                                                    (not (member r0 (abi-args a :int) :test #'string=))
                                                    (not (member r0 (abi-args a :ptr) :test #'string=))
                                                    (not (member r0 (abi-results a :int) :test #'string=))
                                                    (not (member r0 (abi-results a :ptr) :test #'string=))
                                                    (not (member r0 (abi a :callee-saved) :test #'string=)))
                                           (list r0))))
                     :test #'string=))))
        (t nil))))

  (defun host-layer (host key)
    "the fact KEY of HOST's recompiler layer (*REC-HOST-LAYERS*, or derived from DEFABI/DEFISA)"
    (let ((e (assoc host *rec-host-layers*)))
      (if e
          (getf (cdr e) key)
          (host-layer-derived host key))))

  (defun rec-low-part-off (slot-bytes bytes)
    "byte offset of the low BYTES of a SLOT-BYTES state slot: 0 on little-endian, (- slot bytes) on big-endian"
    (if (host-layer (rec-host-key) :big-endian) (- slot-bytes bytes) 0))

  (defun rec-pc-width (ctrl host)
    "bit width of PC/NPC accesses on HOST: slot storage width on big-endian, address width on little-endian"
    (let ((aw (getf ctrl :addr-width 64)))
      (if (and host (host-layer host :big-endian)) (or (getf ctrl :storage) aw) aw))))

(defmacro rec-low-part-bits (slot-bits read-bits)
  "byte offset of the low READ-BITS inside a SLOT-BITS state slot"
  (if (host-layer (rec-host-key) :big-endian)
      `(let ((sb ,slot-bits) (rb ,read-bits))
         (declare (type u32 sb rb))
         (if (> sb rb) (ash (- sb rb) -3) 0))
      0))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun host-layer-own (host)
    "the GPRs (names) HOST's layer keeps for its blocks, no role's"
    (let ((a (abi-of-host host)))
      (remove nil (mapcar (lambda (r) (if (keywordp r) (let ((v (abi a r))) (and (stringp v) v)) r))
                          (host-layer host :own)))))

  (defun regmap-allocatable (host)
    "the GPRs (names) of HOST a role may take, in encoding order: ISA GPRs less ABI fixed, link, and layer own"
    (let* ((a (abi-of-host host))
           (out (append (abi-fixed-regs a) (and (stringp (abi a :link)) (list (abi a :link))) (host-layer-own host))))
      (remove-if (lambda (r) (member r out :test #'string=)) (abi-isa-names (abi a :isa) :gprs))))

  (defun host-call-regs (host)
    "the GPRs (names) a block's calls write that a map keeps scratch, less the layer's own"
    (let* ((a (abi-of-host host))
           (regs (if (or (abi-args a :int) (abi-args a :ptr))
                     (remove nil (list (first (abi-results a :int))
                                       (first (abi-results a :ptr))
                                       (first (abi-args a :int))
                                       (first (abi-args a :ptr))))
                     (remove-if (lambda (r) (member r (abi a :callee-saved) :test #'string=))
                                (regmap-allocatable host)))))
      (remove-if (lambda (r) (member r (host-layer-own host) :test #'string=))
                 (remove-duplicates regs :test #'string= :from-end t))))

  (defun host-loaded-isa (host)
    "loaded DEFISA key matching HOST (e.g. ISA.X86::X86, ISA.PPC::PPU), or nil if not loaded"
    (let ((tag (host-layer host :isel-host))
          (vstate (getf (host-layer host :vector-file) :state))
          (abi-isa (abi (abi-of-host host) :isa))
          (found nil))
      (maphash (lambda (k v)
                 (when (or (core::same-name-p k tag)
                           (core::same-name-p (isa-state v) tag)
                           (and vstate (string-equal (symbol-name (isa-state v)) vstate))
                           (core::same-name-p k abi-isa))
                   (setq found k)))
               core::*isas*)
      found))

  (defun host-fixed-scratch-regs (host &optional forms scan-body)
    "GPR names on HOST that DEFINSN :fixed operand specs require in :scratch (e.g. RAX, RCX/CL
     on x86-64; EAX, ECX on IA-32; plus implicit body GPRs such as RDX/EDX when FORMS or
     SCAN-BODY is given or :fixed DX forms are loaded; nil on A64/RV64/PPC/SPU). Derived from
     loaded DEFINSN specs + DEFABI, never hardcoded."
    (let ((isa (host-loaded-isa host)))
      (when isa
        (let* ((isa-info (find-isa isa))
               (cache-key (and (null forms) (list host isa (core::isa-insn-count isa-info) (and scan-body t))))
               (cached (and cache-key (gethash cache-key *host-fixed-scratch-cache* :miss))))
          (if (and cache-key (not (eq cached :miss)))
              cached
              (let* ((a (abi-of-host host))
                     (gprs (abi-isa-names (abi a :isa) :gprs))
                     (alloc (regmap-allocatable host))
                     (rf (find :gpr (find-regs (isa-state isa-info) nil) :key #'rf-role))
                     (infos (if forms
                                (mapcar (lambda (f) (if (symbolp f) (find-insn isa f) f)) forms)
                                (isa-insn-list isa)))
                     (idxs nil))
                (dolist (info infos)
                  (multiple-value-bind (fr fw) (insn-fixed-gpr-indices info rf (or scan-body (and forms t)))
                    (dolist (i fr) (pushnew i idxs))
                    (dolist (i fw) (pushnew i idxs))))
                (let ((names (loop for i in (sort idxs #'<)
                                   for nm = (and (< i (length gprs)) (nth i gprs))
                                   when (and nm (member nm alloc :test #'string=))
                                     collect nm)))
                  (when cache-key (setf (gethash cache-key *host-fixed-scratch-cache*) names))
                  names)))))))

  (defun host-vector-state (host)
    "the state type of HOST's vector file (the layer's :vector-file), nil if absent or unloaded"
    (let* ((v (host-layer host :vector-file)) (p (and v (find-package (getf v :package)))))
      (and p (let ((st (find-symbol (getf v :state) p))) (and st (find-regs st nil) st)))))

  (defun host-vector-split (host)
    "-> (values every wide alias): numbers of HOST's vector registers a block may take, less ABI callee-saved"
    (let* ((v (host-layer host :vector-file)) (st (host-vector-state host)))
      (when st
        (let* ((file (find-symbol (getf v :file) (getf v :package)))
               (m (and (getf v :model) (find-symbol (getf v :model) (getf v :package))))
               (mkeys (if (getf v :model) (list :model (and m (find-model m nil) m)) nil))
               (kept (mapcar #'first (abi-callee-saved-slots (abi-of-host host) st)))
               (free (lambda (ns) (remove-if (lambda (n) (member (regs-unit st file n) kept)) ns)))
               (all (funcall free (apply #'regs-reached st file mkeys)))
               (every (funcall free (apply #'regs-reached st file :every t mkeys)))
               (wide (remove-if (lambda (n) (member n every)) all)))
          (ecase (getf v :alias)
            ((:wide :pool) (values every wide nil))
            (:top (let ((na (min *regmap-alias-most* (max 0 (- (length every) *regmap-scratch-want*)))))
                    (values (subseq every 0 (- (length every) na)) wide (subseq every (- (length every) na))))))))))

  (defun host-vector-names (host numbers)
    (let ((p (getf (host-layer host :vector-file) :prefix)))
      (mapcar (lambda (n) (format nil "~A~D" p n)) numbers)))

  (defun host-wide-vectors-p (host) (and (nth-value 1 (host-vector-split host)) t))
  (defun regmap-without (r names) (if r (remove r names :test #'string=) names))
  (defun regmap-symbols (names) (mapcar (lambda (r) (intern (string-upcase r) :rec)) names))

  (defparameter *regmap-roles* '(:membase :context :stack-host :gpr-alias :vec-scratch :vec-alias :scratch))
  (defparameter *regmap-set-roles* '(:gpr-alias :scratch :vec-scratch :vec-alias))

  (defun regmap-check-constraint (c)
    "validate (:hard role (reg ...) reason) or (:prefer role (reg ...) weight reason)"
    (flet ((bad (why) (error "regmap-derive: the constraint ~S ~A" c why)))
      (unless (and (consp c) (member (car c) '(:hard :prefer))) (bad "is neither (:hard ...) nor (:prefer ...)"))
      (destructuring-bind (kind role regs &rest more) c
        (let ((reason (car (last more))))
          (unless (and (stringp reason) (plusp (length reason)))
            (bad (format nil "of ~S gives no reason (~(~S~) role (register ...) ~Areason)"
                         role kind (if (eq kind :prefer) "weight " "")))))
        (unless (member role *regmap-roles*) (bad (format nil "names ~S, not a role" role)))
        (unless (and (listp regs) (every #'symbolp regs)) (bad "gives no list of registers"))
        (if (eq kind :hard)
            (unless (= (length more) 1) (bad "is not (:hard role (register ...) reason)"))
            (progn
              (unless (= (length more) 2) (bad "is not (:prefer role (register ...) weight reason)"))
              (unless (and (integerp (first more)) (>= (first more) 0))
                (bad (format nil "gives the weight ~S: a weight is a non-negative integer (a pin is :hard)" (first more))))
              (unless (member role *regmap-set-roles*)
                (bad (format nil "prefers ~S, a role of one register: give it as :hard" role))))))))

  (defun regmap-constrain (roles constraints)
    "apply :prefer weights (ties keep the rule's role) then :hard overrides to ROLES"
    (mapc #'regmap-check-constraint constraints)
    (let ((roles (mapcar #'copy-list roles))
          (prefs (remove :hard constraints :key #'car)))
      (flet ((set-role (role regs)
               (if (assoc role roles)
                   (setf (cdr (assoc role roles)) regs)
                   (setq roles (append roles (list (cons role regs))))))
             (worth (r role)
               (+ (if (member r (cdr (assoc role roles)) :key #'symbol-name :test #'string=) 1 0)
                  (loop for (nil prole regs w) in prefs
                        when (and (eq prole role) (member r regs :key #'symbol-name :test #'string=))
                          sum w))))
        (dolist (r (remove-duplicates (loop for c in prefs append (mapcar #'symbol-name (third c)))
                                      :test #'string= :from-end t))
          (let* ((now (find-if (lambda (e) (member r (cdr e) :key #'symbol-name :test #'string=)) roles))
                 (best (car now)) (most (if now (worth r (car now)) 0)))
            (dolist (role *regmap-set-roles*)
              (when (> (worth r role) most) (setq best role most (worth r role))))
            (unless (eq best (car now))
              (when now (setf (cdr now) (remove r (cdr now) :key #'symbol-name :test #'string=)))
              (set-role best (append (cdr (assoc best roles)) (regmap-symbols (list r)))))))
        (dolist (c constraints roles)
          (when (eq (car c) :hard)
            (set-role (second c) (regmap-symbols (mapcar #'symbol-name (third c)))))))))

  (defun regmap-one-file (host gprs)
    "derived roles on a unified-file HOST (e.g. SPU) for a guest with GPRS registers"
    (let* ((abi (abi-of-host host)) (file (host-layer host :one-file)) (want *regmap-scratch-want*)
           (alloc (regmap-allocatable host))
           (low (remove-if-not (lambda (r) (< (abi-reg-number abi r) file)) alloc))
           (high (remove-if (lambda (r) (< (abi-reg-number abi r) file)) alloc)))
      (list (list :context (nth want low))
            (cons :gpr-alias (subseq high 0 (min gprs (length high))))
            (cons :vec-scratch (nthcdr (1+ want) low))
            (list :vec-alias)
            (cons :scratch (subseq low 0 want)))))

  (defun regmap-derive (host &key (gpr-alias t) (gprs 32) stack-host vec-alias wide-vectors fixed-forms pins constraints keys)
    "derive a guest register map on HOST from DEFABI, DEFREGS, DEFINSN fixed-operand constraints,
     and *REC-HOST-LAYERS*, then apply CONSTRAINTS and PINS."
    (let* ((a (abi-of-host host))
           (p (regmap-allocatable host))
           (bases (if (host-layer host :membase) '(:membase :context) '(:context)))
           (byte-regs (host-layer host :byte-regs))
           (fixed-req (host-fixed-scratch-regs host fixed-forms))
           (na (max 0 (min *regmap-alias-most* (- (length p) (length bases) *regmap-scratch-want*))))
           (ns (- (length p) (length bases) na))
           (low-base (if byte-regs
                         (remove-if-not (lambda (r) (member r byte-regs :test #'string=)) p)
                         (subseq p 0 ns)))
           ;; keep any DEFINSN fixed-operand GPRs (e.g. RCX/CL, RAX) inside the scratch pool
           (extra-fixed (remove-if (lambda (r) (member r low-base :test #'string=)) fixed-req))
           (low (append low-base extra-fixed))
           (rest-p (remove-if (lambda (r) (member r low :test #'string=)) p))
           (base-regs (progn
                        (when (and stack-host (member stack-host fixed-req :test #'string-equal))
                          (error "regmap-derive: :stack-host ~A conflicts with fixed-operand scratch on ~S"
                                 stack-host host))
                        (when (< (length rest-p) (length bases))
                          (error "regmap-derive: ~S has only ~D register(s) left after scratch for ~S"
                                 host (length rest-p) bases))
                        (subseq rest-p 0 (length bases))))
           (top (subseq rest-p (length bases)))
           (call (append (abi-args a :int) (abi-args a :ptr)
                         (abi-results a :int) (abi-results a :ptr)))
           (saved (abi a :callee-saved))
           (scratch (flet ((in (r xs) (member r xs :test #'string=)))
                      (if byte-regs
                          (if (host-layer host :overlap-scratch) (append low top) low)
                          (append (remove-if (lambda (r) (or (in r call) (in r saved))) low)
                                  (remove-if-not (lambda (r) (and (in r call) (not (in r saved)))) low)
                                  (remove-if-not (lambda (r) (in r saved)) low)))))
           (vfile (let ((v (host-layer host :vector-file))) (and v (eq (getf v :alias) :wide) v)))
           (roles
             (if (host-layer host :one-file)
                 (regmap-one-file host (if gpr-alias gprs 0))
                 (append
                  (mapcar #'list bases base-regs)
                  (and stack-host (list (list :stack-host stack-host)))
                  (and gpr-alias (list (cons :gpr-alias (regmap-without stack-host top))))
                  (and vfile
                       (multiple-value-bind (every wide) (host-vector-split host)
                         (unless (host-vector-state host)
                           (error "regmap-derive: ~A's vector file ~A is not loaded (~A)" (host-layer host :name)
                                  (getf vfile :file) (getf vfile :package)))
                         (list (cons :vec-scratch (host-vector-names host every))
                               (cons :vec-alias (and vec-alias wide-vectors (host-vector-names host wide))))))
                  (list (cons :scratch (regmap-without stack-host scratch))))))
           (roles (mapcar (lambda (e) (cons (car e) (regmap-symbols (cdr e)))) roles)))
      (dolist (pin pins)
        (destructuring-bind (role regs &optional reason) pin
          (declare (ignore regs))
          (unless (and (stringp reason) (plusp (length reason)))
            (error "regmap-derive: the pin of ~S gives no reason (a pin is (role (register ...) reason))" role))))
      (append (regmap-constrain roles (append constraints (mapcar (lambda (pin) (cons :hard pin)) pins)))
              (and (not (eq host :x86-64)) (list (list :host host)))
              keys)))

  (defun host-fpr-regs (host)
    "-> (values regs width): volatile scalar FPR keywords and bit width from HOST's loaded
     DEFREGS FPR file (less ABI callee-saved slots), nil when HOST has no separate FPR file."
    (let* ((isa (host-loaded-isa host))
           (st (and isa (isa-state (find-isa isa))))
           (rfs (and st (find-regs st nil)))
           (fpr (find-if (lambda (rf) (or (eq (rf-role rf) :fpr)
                                          (string= (symbol-name (rf-name rf)) "FPR")))
                         rfs)))
      (when (and fpr (rf-count fpr))
        (let* ((kept (mapcar #'first (abi-callee-saved-slots (abi-of-host host) st)))
               (fname (rf-name fpr))
               (w (let ((rw (rf-width fpr))) (if (integerp rw) rw 64)))
               (regs (loop for i from 0 below (rf-count fpr)
                           unless (member (regs-unit st fname i) kept)
                             collect (intern (format nil "F~D" i) :keyword))))
          (when regs (values regs w))))))

  (defun regmap-host-file-model (host &key stack-host (spill-cost 10) (move-cost 2))
    "Derive a CORE:MAKE-HOST-FILE-MODEL for HOST directly from REGMAP-DERIVE (guest-alias
     GPRs only, excluding trampoline/scratch roles), DEFREGS FPRs, and HOST-VECTOR-SPLIT."
    (let* ((one-file (host-layer host :one-file))
           (tbl (regmap-derive host :gpr-alias t :stack-host stack-host))
           (alias-syms (cdr (assoc :gpr-alias tbl)))
           (gprs (mapcar (lambda (r) (intern (symbol-name r) :keyword)) alias-syms))
           (gpr-w (if one-file 128 (host-layer host :word-bits)))
           (scalar-roles '((:load-dst . 2) (:store-src . 1) (:addr-base . 0) (:index . 0)
                           (:alu . 1) (:alu-write . 1) (:inc . 1) (:logic . 1) (:logic-write . 1)
                           (:shift . 1) (:shift-write . 1) (:cmp . 1)))
           (gpr-roles (if one-file
                          (append scalar-roles '((:fp . 1) (:fp-write . 1) (:vec . 1) (:vec-write . 1)))
                          scalar-roles))
           (files (list (make-regfile-spec :name :gpr :width gpr-w :regs gprs :roles gpr-roles)))
           (moves nil)
           (has-fpr nil))
      (unless one-file
        (multiple-value-bind (fregs fw) (host-fpr-regs host)
          (when fregs
            (setq has-fpr t
                  files (append files (list (make-regfile-spec
                                             :name :fpr :width fw :regs fregs
                                             :roles '((:fp . 1) (:fp-write . 1)))))
                  moves (append moves (list (list :gpr :fpr move-cost) (list :fpr :gpr move-cost))))))
        (multiple-value-bind (every wide alias) (host-vector-split host)
          (let ((vregs (append every alias)))
            (when vregs
              (let ((vroles (append (unless has-fpr '((:fp . 1) (:fp-write . 1)))
                                    '((:vec . 1) (:vec-write . 1))
                                    (when wide '((:vec-evex . 1) (:vec-evex-write . 1))))))
                (setq files (append files
                                    (list (make-regfile-spec
                                           :name :vec :width 128
                                           :regs (mapcar (lambda (s) (intern (string-upcase s) :keyword))
                                                         (host-vector-names host vregs))
                                           :roles vroles)))
                      moves (append moves (list (list :gpr :vec move-cost) (list :vec :gpr move-cost)))))))
          (when wide
            (setq files (append files
                                (list (make-regfile-spec
                                       :name :wide :width 128
                                       :regs (mapcar (lambda (s) (intern (string-upcase s) :keyword))
                                                     (host-vector-names host wide))
                                       :roles '((:vec-evex . 1) (:vec-evex-write . 1)))))
                  moves (append moves (list (list :wide :vec 1) (list :vec :wide 1)))))))
      (make-host-file-model :name host :files files :moves moves :spill-cost spill-cost)))

  (defun regmap-place-files (host profiles &key stack-host pair-ops reserve-temps (spill-cost 10) (move-cost 2))
    "Assign guest register PROFILES to HOST's derived register files at least cost via
     CORE:SOLVE-REGISTER-PLACEMENT-SEARCH."
    (solve-register-placement-search
     (regmap-host-file-model host :stack-host stack-host :spill-cost spill-cost :move-cost move-cost)
     profiles :pair-ops pair-ops :reserve-temps reserve-temps))

  (defun regmap-guest-gpr-bits (state &optional isa)
    "width of STATE's :GPR file (0 if none, nil if STATE is nil)"
    (and state
         (let ((g (find :gpr (find-regs state) :key #'rf-role)))
           (if g
               (let ((w (rf-width g)))
                 (if (integerp w) w (let ((core::*isa-context* (or isa state))) (core::static-value w nil))))
               0))))

  (defun guest-regmap (guest)
    (or (cdr (assoc guest *rec-regmaps*)) (error "no register map for the guest ~S (define-regmap)" guest)))

  (defun guest-regmap-numbers (guest role)
    (mapcar #'host-reg-number (cdr (assoc role (guest-regmap guest)))))

  (defun state-slot (state accessor)
    (let ((s (symbol-name accessor)) (p (concatenate 'string (symbol-name state) "-")))
      (unless (and (> (length s) (length p)) (string= p (subseq s 0 (length p))))
        (error "~S is not an accessor of ~S" accessor state))
      (intern (subseq s (length p)) (symbol-package state))))

  (defun guest-context (guest)
    "what the emitter reads of GUEST from its DEFREGS, DEFCONTROL, and register map"
    (let* ((state (or (cdr (assoc guest *rec-guest-states*))
                      (error "the guest ~S has no :state (define-regmap)" guest)))
           (gpr (find :gpr (find-regs state) :key #'rf-role))
           (width (if gpr (rf-width gpr) 8))
           (fpr (regs-file state 'fpr nil))
           (c (find-control state))
           (pcw (rec-pc-width c (rec-host-key)))
           (map (cdr (assoc guest *rec-regmaps*)))
           (mgprs (second (assoc :gprs map)))
           (mheld (second (assoc :held map)))
           (mbits (second (assoc :gpr-bits map)))
           (gprs (cond ((null gpr) 0) (mgprs) ((<= width 64) (rf-count gpr)) (t 0))))
      (unless (integerp width) (error "~S's GPR file has a width of the model's (~S): not yet" state width))
      (when (and mheld (not (and (integerp mheld) (<= 0 mheld gprs))))
        (error "the map of ~S gives :held ~S: host registers hold at most its ~D GPRs" guest mheld gprs))
      (list :state state
            :gprs gprs
            :gpr-count (if gpr (rf-count gpr) 0)
            :gpr-slot-bytes (floor width 8)
            :held (or mheld gprs)
            :vgprs (if (and gpr (= (or mbits width) 128)) (rf-count gpr) 0)
            :gpr-bytes (floor (or mbits width) 8)
            :gpr-slot (and gpr (state-slot state (rf-slot gpr)))
            :fpr-slot (and fpr (state-slot state (rf-slot fpr)))
            :pc-slot (state-slot state (car (getf c :pc)))
            :npc-slot (state-slot state (car (getf c :npc)))
            :pc-bytes (cond ((<= pcw 8) 1) ((<= pcw 16) 2) ((<= pcw 32) 4) (t 8))
            :insn-bytes (getf c :insn-bytes)
            :aliases (guest-regmap-numbers guest :gpr-alias)
            :vec-files (or (cdr (assoc :vec-files map))
                           (loop for rf in (find-regs state)
                                 when (and (not (eq (rf-role rf) :gpr))
                                           (integerp (rf-width rf))
                                           (= (rf-width rf) 128)
                                           (integerp (rf-count rf))
                                           (> (rf-count rf) 1))
                                 collect (rf-name rf))))))

  (defun regmap (role) (or (cdr (assoc role *rec-regmap*)) (error "no register has role ~S" role)))
  (defun regmap-opt (role) (cdr (assoc role *rec-regmap*)))

  (defvar *rec-statics* nil
    "guest static values besides fields and PC, as ((symbol form) ...)")
  (defvar *rec-note-slots* nil
    "state slots whose field writes and reads the emitters' count pass notes")

  (defvar *rec-weakening-tests* nil
    "((NAME . form) ...): the condition of each weakening (src/core/weaken.lisp) that a recompiler of the machine
     tests, a run-time form, as a plan made under NAME asks for it (GEN-GUARD). A plan whose weakening has no row
     is refused when the kit is built")

  (defun regmap-numbers (role) (mapcar #'host-reg-number (regmap role)))
  (defun regmap-numbers-opt (role) (mapcar #'host-reg-number (regmap-opt role)))

  (defun check-regmap ()
    "verify register-map invariants: disjoint GPR roles, no SP/ABI-fixed/layer-own role,
     call registers and DEFINSN fixed-operand registers (e.g. RCX/CL) kept in :scratch,
     and at least :min-scratch temporaries"
    (let* ((scratch (regmap :scratch))
           (gprs (append (regmap-opt :membase) (regmap :context) (regmap-opt :stack-host)
                         (remove-if (lambda (r) (member (symbol-name r) scratch :key #'symbol-name :test #'string=))
                                    (regmap-opt :gpr-alias))
                         scratch))
           (host (rec-host-key)))
      (unless (member host (abi-hosts))
        (error "*rec-regmap*: no host ~S (the hosts: the ISAs of the ABIs that declare :host, ~{~S~^ ~})"
               host (abi-hosts)))
      (unless (or (not (host-layer host :membase)) (regmap-opt :membase))
        (error "*rec-regmap*: a ~(~A~) map needs a membase" host))
      (unless (= (length (remove-duplicates (mapcar #'symbol-name gprs) :test #'string=)) (length gprs))
        (error "*rec-regmap*: a GPR has two roles"))
      (when (member (abi (host-abi) :sp) gprs :key #'symbol-name :test #'string=)
        (error "*rec-regmap*: the stack pointer has a role"))
      (when (host-layer host :own)
        (dolist (r (append (host-layer-own host) (abi-fixed-regs (host-abi))))
          (when (member r gprs :key #'symbol-name :test #'string=)
            (error "*rec-regmap*: ~A has a role, and an ~A block keeps it for itself (~A)" r
                   (host-layer host :name) (host-layer host :layer)))))
      (dolist (r (remove-duplicates (append (host-call-regs host) (host-fixed-scratch-regs host))
                                    :test #'string= :from-end t))
        (unless (member r scratch :key #'symbol-name :test #'string=)
          (error "*rec-regmap*: ~A must be scratch" r)))
      (when (< (length scratch) (host-layer host :min-scratch))
        (error "*rec-regmap*: plans need at least ~D scratch registers" (host-layer host :min-scratch))))))

(defmacro rec-reg (role &optional (i 0)) (nth i (regmap-numbers role)))
(defmacro rec-ngprs () (regmap-value :gprs 32))
(defmacro rec-nvgprs ()
  (let* ((first (caar *rec-regmaps*))
         (state (and first (cdr (assoc first *rec-guest-states*)))))
    (if state (getf (guest-context first) :vgprs) 0)))
;; the bytes of a guest value that one host register holds. The SPU's layer has 32-bit words (its integers), and a register
;; of its one file holds any guest value whole
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-limb-bits (host)
    (if (host-layer host :one-file) 64 (host-layer host :word-bits))))
(defmacro rec-word-bytes () (floor (rec-limb-bits (rec-host-key)) 8))
(defmacro rec-gpr-bits () (regmap-value :gpr-bits 64))
(defmacro rec-slot-shift () (regmap-value :slot-shift 2))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-slot-bits-value ()
    "log2 of block table slot count: the machine's :rec-slot-bits (default 20 on 64-bit hosts), capped by 16 with REC-SMALL or a host regmap's :slot-bits"
    (let* ((m (find-model 'build nil))
           (host-cap (if (member :rec-small (getf m :features)) 16 (regmap-value :slot-bits nil)))
           (guest (getf m :rec-slot-bits))
           (want (if (integerp guest) guest (or host-cap 20))))
      (if (and (integerp host-cap) (> want host-cap)) host-cap want))))
(defmacro rec-slot-bits () (rec-slot-bits-value))
(defmacro rec-ibtc-bits ()
  "log2 of the probe's first table (block.lisp, *REC-IBTC*): an entry for every block that the block table holds"
  (- (rec-slot-bits-value) 1))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-heat-p ()
    "T in a kit with the guest-profile switch: its blocks count the instructions they run (block.lisp, the heatmap)"
    (and (member :guest-profile (core::build-features)) t)))
(defmacro rec-pc-bits () (regmap-value :pc-bits 64))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun install-regmap (guest table)
    "install and check TABLE for GUEST, enforcing shared trampoline roles across guests"
    (let ((first (or (null *rec-regmaps*) (eq (caar *rec-regmaps*) guest))))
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
  "install TABLE as GUEST's register map and emit run-time tables on the first guest"
  (let ((first (install-regmap guest table)))
    (setf *rec-guest-states* (cons (cons guest state) (remove guest *rec-guest-states* :key #'car)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (install-regmap ',guest ',table)
         (setf *rec-guest-states* (cons (cons ',guest ',state) (remove ',guest *rec-guest-states* :key #'car))))
       ,@(when first '((define-regmap-tables))))))

(defmacro define-derived-regmap (guest &key state (host :x86-64) stack-host pins constraints keys)
  "derive and install GUEST's register map on HOST"
  (let ((bits (regmap-guest-gpr-bits state)))
    `(define-regmap ,guest
         ,(regmap-derive host :gpr-alias (not (and (integerp bits) (> bits 64)))
                              :stack-host (and stack-host (regmap-stack-host host))
                              :vec-alias (eql bits 128)
                              :wide-vectors (host-wide-vectors-p host)
                              :pins pins :constraints constraints :keys keys)
       :state ,state)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-host-by-tag (tag)
    "the host key matching TAG (:x86, :x86-64, :i386, :a64, :rv64, :ppc, :spu, :ppc32, :a32, :mips, :m68k, :sh ...)"
    (or (car (find-if (lambda (e)
                        (or (core::same-name-p (car e) tag)
                            (core::same-name-p (getf (cdr e) :cmake-host) tag)
                            (core::same-name-p (getf (cdr e) :isel-host) tag)))
                      *rec-host-layers*))
        (let ((kw (intern (symbol-name tag) :keyword)))
          (when (member kw (abi-hosts)) kw))
        (error "no recompiler host layer matches ~S" tag)))

  (defun rec-resolve-guest (spec)
    "resolve guest SPEC (ISA, state, or family name) to (values guest-key isa state)"
    (let* ((cpu (getf (find-model 'build nil) :cpu))
           (cpu-props (and cpu (find-model cpu nil)))
           (cpu-isas (let ((v (getf cpu-props :isa))) (if (listp v) v (and v (list v)))))
           (isas nil))
      (maphash (lambda (k v) (push (cons k (isa-state v)) isas)) core::*isas*)
      (labels ((match-isa (entry)
                 (or (core::same-name-p (car entry) spec) (core::same-name-p (cdr entry) spec))))
        (let ((isa
                (or (car (find-if (lambda (e)
                                    (and (some (lambda (ci) (core::same-name-p (car e) ci)) cpu-isas)
                                         (match-isa e)))
                                  (reverse isas)))
                    (car (find-if #'match-isa (reverse isas)))
                    (and cpu-props (core::same-name-p (getf cpu-props :family) spec)
                         (let ((v (getf cpu-props :isa))) (if (listp v) (car v) v)))
                    (loop for (nil . props) in (reverse core::*models*)
                          when (and (member (getf props :role) '(:cpu :host :gpu))
                                    (core::same-name-p (getf props :family) spec))
                            return (let ((v (getf props :isa))) (if (listp v) (car v) v))))))
          (unless isa (error "no ISA or model resolves guest ~S" spec))
          (let ((st (isa-state (find-isa isa))))
            (values (intern (symbol-name st) :keyword) isa st))))))

  (defun rec-derived-keys (isa state &optional host)
    "derived regmap :keys for GUEST from ISA, STATE, and HOST layer declarations"
    (let* ((gpr (find :gpr (find-regs state) :key #'rf-role))
           (bits (if gpr (regmap-guest-gpr-bits state isa) 0))
           (hbits (or (and host (host-layer host :word-bits)) 64))
           (split (and gpr (<= bits 64) (> bits hbits)))
           (eff-bits (cond ((null gpr) 8) (split hbits) (t bits)))
           (eff-gprs (cond ((null gpr) 0) (split (* (rf-count gpr) (floor bits hbits))) (t (rf-count gpr))))
           (ctrl (find-control state))
           (aw (getf ctrl :addr-width 64))
           (pcw (rec-pc-width ctrl host))
           (pc-bits (cond ((<= pcw 8) 8) ((<= pcw 16) 16) ((<= pcw 32) 32) (t 64)))
           (align (or (getf ctrl :insn-align) (let ((ib (getf ctrl :insn-bytes 4))) (if (integerp ib) ib 1))))
           (shift (if (plusp align) (1- (integer-length align)) 0))
           (delay (getf ctrl :delay 0))
           (ib (getf ctrl :insn-bytes 4))
           (sbits (and host (host-layer host :slot-bits)))
           (tbits (let ((h (or sbits 21)) (cap (and (integerp aw) (+ (- aw shift) 1))))
                    (if (and cap (< cap h)) cap h)))
           (keys (list (list :gpr-bits eff-bits) (list :pc-bits pc-bits))))
      (when (and (<= bits 64) (/= eff-gprs 32)) (setq keys (append keys (list (list :gprs eff-gprs)))))
      (when (/= shift 2) (setq keys (append keys (list (list :slot-shift shift)))))
      (when (and (eql delay 1) (integerp ib)) (setq keys (append keys (list (list :npc-step ib)))))
      (when (or sbits (/= tbits 21)) (setq keys (append keys (list (list :slot-bits tbits)))))
      keys)))

(defmacro define-auto-regmap (guest &optional (host :x86) &key key (gpr-alias :auto) (stack-host :auto) pins keys)
  "derive and install a register map for GUEST on HOST purely from core/ISA declarations"
  (multiple-value-bind (dkey isa state) (rec-resolve-guest guest)
    (let* ((hkey (rec-host-by-tag host))
           (gpr (find :gpr (find-regs state) :key #'rf-role))
           (bits (regmap-guest-gpr-bits state isa))
           (use-alias (if (eq gpr-alias :auto) (and gpr (not (> bits 64))) gpr-alias))
           (use-stack (if (eq stack-host :auto)
                          (and (null (getf (core::find-mem state nil) :stack-subspace))
                               (regmap-stack-host hkey))
                          (and stack-host (regmap-stack-host hkey))))
           (dkeys (or keys (rec-derived-keys isa state hkey)))
           (table (regmap-derive hkey :gpr-alias use-alias :gprs (if gpr (rf-count gpr) 0)
                                      :stack-host use-stack
                                      :vec-alias (eql bits 128)
                                      :wide-vectors (host-wide-vectors-p hkey)
                                      :pins pins :keys dkeys)))
      `(define-regmap ,(or key dkey) ,table :state ,(if gpr (and (integerp (rf-width gpr)) state) state)))))

(defmacro define-regmap-tables ()
  (let* ((scratch (regmap-numbers :scratch))
         (host (rec-host-key))
         (fixed-names (append (host-fixed-scratch-regs host nil t)
                              (host-layer host :byte-regs)))
         (fixed-mask (loop for i from 0 below (length scratch)
                           for nm in (regmap :scratch)
                           when (member (symbol-name nm) fixed-names :test #'string=)
                             sum (ash 1 i))))
    `(progn
       (defconstant +rec-nscratch+ ,(length scratch))
       (defconstant +rec-scratch-mask+ ,(reduce #'logior (mapcar (lambda (r) (ash 1 r)) scratch)))
       (defconstant +rec-fixed-scratch-mask+ ,fixed-mask)
       (declaim (type (simple-array u8 (,(length (host-callee-saved)))) *rec-saved*)
                (type (simple-array u8 (,(length scratch))) *rec-scratch*))
       (defparameter *rec-saved*
         (make-array ,(length (host-callee-saved)) :element-type '(unsigned-byte 8)
                     :initial-contents ',(mapcar (lambda (s) (position s (host-gpr-names) :test #'string=))
                                                 (host-callee-saved))))
       (defparameter *rec-scratch*
         (make-array ,(length scratch) :element-type '(unsigned-byte 8) :initial-contents ',scratch)))))
