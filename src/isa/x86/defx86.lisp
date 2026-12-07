;;;; defx86.lisp - the x86-64 instruction form: encoding, operands, semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defx86 add.r/m64.r64 "REX.W + 01 /r"
;;;;   ((dest :rm gpr 64 :rw :mem 64) (src :reg gpr 64 :r))
;;;;   (:asm "ADD r/m64, r64") (:page "ADD") (:opsize 64)
;;;;   (psetq dest (wrap 64 (+ dest src)) cf (carry-out 64 dest src) ...)
;;;;   (setq pf (x86-even-parity 8 dest) zf (b2i (= dest 0)) sf (bit-at dest 63)))
;;;;
;;;; The opcode string is the SDM's opcode column, read here (at compile time)
;;;; into the encoding word that both the emitter and the decoder of enc.lisp
;;;; use. Each operand is (NAME ROLE CLASS WIDTH ACCESS . OPTIONS):
;;;;   ROLE    :reg ModRM.reg, :rm ModRM.r/m, :vvvv VEX.vvvv, :imm an immediate,
;;;;           :is4 a register in imm8[7:4], :opreg the opcode's low 3 bits,
;;;;           :fixed an implicit register (:fixed N) or the constant 1,
;;;;           :moffs memory at an address the instruction holds (MOV A0-A3: an
;;;;           immediate of the address size, the mode's GPR width; its value
;;;;           is the operand in memory there)
;;;;   CLASS   gpr, vec (xmm/ymm), imm, mem (memory only), one, fpr (an x87
;;;;           register ST(i): the operand's value is its number i), mm (an
;;;;           MMX register)
;;;;   ACCESS  :r, :w, :rw
;;;;   :mem W  an r/m operand that may be W bits of memory
;;;;   :sext W an immediate sign extended to W bits (Vol. 2A, 2.2.1.5)
;;;; The body is the semantics, in the core vocabulary: a function
;;;; (X86/NAME cpu dest-n src-n ...) of the operands' register numbers (or
;;;; immediates) in which each operand's NAME is bound to its value (a
;;;; register operand's value, at its width), each register named in the
;;;; body (rax ... r15) to its 64 bits, each flag named (cf pf af zf sf of) to
;;;; its bit; what the body sets is written back at the end. A memory operand
;;;; is read as a register (mod = 11); a memory-only one is MVAL.
;;;; (:unread why): the SDM's Operation for the form isn't read; there is no
;;;; function. (:undefined f...) flags the SDM leaves undefined (the body
;;;; keeps them, so they are undefined in some cases at least); (:flags-unread
;;;; f...) flags whose prose isn't read. A body with floating-point arithmetic
;;;; writes it with the forms of fp.lisp (x86-fp ...: core's IEEE primitives
;;;; under MXCSR's rules); it also has MXCSR and FPX, this instruction's
;;;; exceptions, and ends as fp.lisp's X86-FP-END says. X86F-FLOAT is true of it.
;;;;
;;;; The machinery serves two descriptions, each a mode (X86-MODE): x86-64
;;;; here (:x86, package ISA.X86, the state X86, 16 GPRs of 64 bits, RFLAGS,
;;;; RIP) and IA-32 (:i386, src/isa/i386: package ISA.I386, the state I386,
;;;; 8 GPRs of 32 bits, EFLAGS, EIP), whose DEFX86 is (defx86-in :i386 ...).
;;;; A mode has its own forms, its own registry and its own functions, interned
;;;; in its package; the encoding word and the semantics' template are shared.

(in-package :isa.x86)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defstruct (x86-form (:conc-name x86f-))
    name opcode operands asm page (opsize 0) (vlen 0) cpuid undefined flags-unread unread float
    absent ; a form of a mode whose model hasn't its features (src/isa/i386/model.lisp): no function
    fn (index 0) (enc 0)
    body) ; the semantics forms as written (for instruction selection)

  (defvar *x86-forms* (make-hash-table :test 'eq))
  (defvar *x86-form-list* nil "the forms, last defined first")

  ;; a description the machinery serves (above): its package, its state's type, its GPRs' names (in
  ;; register-number order) and width, its flags register, its instruction pointer, the type of an
  ;; effective address, and its forms
  (defstruct x86-mode
    key package state gprs (width 64) flags pc (ea-type 'u64)
    (forms (make-hash-table :test 'eq)) (list nil))

  (defvar *x86-modes* nil)

  (defun define-x86-mode (key &rest args)
    (let ((m (apply #'make-x86-mode :key key args)))
      (setq *x86-modes* (cons (cons key m) (remove key *x86-modes* :key #'car)))
      m))

  (defun x86-mode (&optional (key :x86))
    (or (cdr (assoc key *x86-modes*)) (error "no x86 mode ~S" key)))

  (defun x86-mode-sym (mode name)
    "the symbol NAME (a string) of MODE's package"
    (intern name (x86-mode-package mode)))

  ;; x86-64: the forms are *x86-forms* and *x86-form-list*
  (define-x86-mode :x86 :package :isa.x86 :state 'x86
    :gprs '(rax rcx rdx rbx rsp rbp rsi rdi r8 r9 r10 r11 r12 r13 r14 r15)
    :width 64 :flags 'rflags :pc 'rip :ea-type 'u64 :forms *x86-forms*)

  ;; the encoding word's fields: (name width position). An EVEX form (AVX-512, [SDM] Vol. 2A, 2.7) has
  ;; EVEX set and VEX not; its pp, map, W, LIG (EVEX's LLIG) are VEX's fields; EVEXB its EVEX.b and RC the
  ;; EVEX.RC (EVEX.L'L) of its embedded rounding: 0 RN, 1 RD, 2 RU, 3 RZ (Table 2-38)
  (defparameter *x86-enc-fields*
    '((opc 8 0) (map 2 8) (p66 1 10) (rep 2 11) (rexw 1 13) (vex 1 14) (vexl 1 15) (pp 2 16)
      (vexw 1 18) (modrm 4 19) (plusr 1 23) (imm 4 24) (imm2 4 28) (extra 9 32) (byte 1 41)
      (rmmem 1 42) (rmreg 1 43) (lig 1 44) (wig 1 45) (is4 1 46) (evex 1 47) (evexb 1 48) (rc 2 49)))

  (defun x86-enc-field (name)
    (or (cdr (assoc name *x86-enc-fields*)) (error "no encoding field ~S" name)))

  (defun x86-hex-byte-p (s)
    (and (= (length s) 2) (digit-char-p (char s 0) 16) (digit-char-p (char s 1) 16)))

  (defun x86-words (s)
    "the words of S, apart by spaces and commas"
    (let ((words nil) (start nil))
      (dotimes (i (length s))
        (if (member (char s i) '(#\Space #\,))
            (when start (push (subseq s start i) words) (setq start nil))
            (unless start (setq start i))))
      (when start (push (subseq s start) words))
      (nreverse words)))

  (defun x86-split-dots (s)
    (let ((parts nil) (start 0))
      (dotimes (i (length s))
        (when (char= (char s i) #\.)
          (push (subseq s start i) parts)
          (setq start (1+ i))))
      (push (subseq s start) parts)
      (nreverse parts)))

  (defun x86-encoding (opcode operands opsize vlen &optional (addr 64))
    "the encoding word of the opcode column OPCODE; ADDR the address size (a :moffs operand's bits)"
    (let ((f (list 'modrm 0 'extra 0)) (bytes nil) (vex nil) (imms nil))
      (flet ((put (k v) (setf (getf f k) v)))
        (dolist (w (x86-words opcode))
          (cond ((member w '("+" "NP" "NFx") :test #'string=))
                ((string= w "REX.W") (put 'rexw 1))
                ;; an EVEX form's embedded rounding ('{rn-sae}' ... '{rz-sae}', sdmgen's spelling of the
                ;; assembler's): EVEX.b set, the rounding in EVEX.RC
                ((member w '("{rn-sae}" "{rd-sae}" "{ru-sae}" "{rz-sae}") :test #'string=)
                 (put 'evexb 1)
                 (put 'rc (position w '("{rn-sae}" "{rd-sae}" "{ru-sae}" "{rz-sae}") :test #'string=)))
                ((or (and (> (length w) 4) (string= (subseq w 0 4) "VEX."))
                     (and (> (length w) 5) (string= (subseq w 0 5) "EVEX.")))
                 (setq vex t)
                 (if (char= (char w 0) #\E) (put 'evex 1) (put 'vex 1))
                 (dolist (p (cdr (x86-split-dots w)))
                   (cond ((member p '("LZ" "L0" "128") :test #'string=) (put 'vexl 0))
                         ((member p '("LIG" "LLIG") :test #'string=) (put 'lig 1))
                         ((string= p "NP"))
                         ((member p '("L1" "256") :test #'string=) (put 'vexl 1))
                         ((string= p "66") (put 'pp 1))
                         ((string= p "F3") (put 'pp 2))
                         ((string= p "F2") (put 'pp 3))
                         ((string= p "0F") (put 'map 1))
                         ((string= p "0F38") (put 'map 2))
                         ((string= p "0F3A") (put 'map 3))
                         ((string= p "W1") (put 'vexw 1))
                         ((string= p "W0"))
                         ((string= p "WIG") (put 'wig 1))
                         (t (error "VEX or EVEX field ~A in ~S" p opcode)))))
                ((and (>= (length w) 2) (string= (subseq w 0 2) "/r")) (put 'modrm 9))
                ((and (= (length w) 2) (char= (char w 0) #\/) (digit-char-p (char w 1) 8))
                 (put 'modrm (1+ (digit-char-p (char w 1)))))
                ((string= w "/is4") (put 'is4 1) (push 1 imms))
                ((member w '("ib" "cb") :test #'string=) (push 1 imms))
                ((member w '("iw" "cw") :test #'string=) (push 2 imms))
                ((member w '("id" "cd") :test #'string=) (push 4 imms))
                ((string= w "io") (push 8 imms))
                ((member w '("rb" "rw" "rd" "ro") :test #'string=) (put 'plusr 1))
                ((and (>= (length w) 2) (x86-hex-byte-p (subseq w 0 2)))
                 (let ((b (parse-integer w :end 2 :radix 16)) (rest (subseq w 2)))
                   (cond ((string= rest ""))
                         ;; an x87 register in the second byte, 'D8 C0+i' (Vol. 2A, A.4.1 *(unverified)*):
                         ;; the ModRM byte with mod 11, the digit (b >> 3) & 7 and the register ST(i) in r/m
                         ((and (string= rest "+i") bytes (<= #xD8 (first bytes) #xDF) (>= b #xC0))
                          (put 'modrm (+ 1 (ldb (byte 3 3) b)))
                          (setq b nil))
                         ((char= (char rest 0) #\+) (put 'plusr 1))
                         ((string= rest "/r") (put 'modrm 9))
                         ((and (= b #x0F) (x86-hex-byte-p rest)) ; '0F38', the escape run together (S-11)
                          (push b bytes)
                          (setq b (parse-integer rest :radix 16)))
                         (t (error "opcode word ~A in ~S" w opcode)))
                   (cond ((null b))
                         ((and (null bytes) (not vex) (member b '(#x66 #xF2 #xF3)))
                          (if (= b #x66) (put 'p66 1) (put 'rep (if (= b #xF3) 1 2))))
                         (t (push b bytes)))))
                (t (error "opcode word ~A in ~S" w opcode))))
        (when (find :moffs operands :key #'second) (push (floor addr 8) imms))
        (setq bytes (nreverse bytes) imms (nreverse imms))
        (when (and (not vex) (eql (first bytes) #x0F) (cdr bytes))
          (pop bytes)
          (put 'map 1)
          (when (and (cdr bytes) (member (first bytes) '(#x38 #x3A)))
            (put 'map (if (= (pop bytes) #x38) 2 3))))
        (put 'opc (pop bytes))
        (when bytes (put 'extra (+ 256 (pop bytes))))
        (put 'imm (or (first imms) 0))
        (put 'imm2 (or (second imms) 0))
        ;; a 16-bit operand size is the 66 prefix, which the column leaves out
        (when (and (= opsize 16) (not vex) (= vlen 0)) (put 'p66 1))
        (dolist (o operands)
          (destructuring-bind (name role class width access &rest opts) o
            (declare (ignore name access))
            (when (and (eq class 'gpr) (= width 8) (member role '(:reg :rm :opreg))) (put 'byte 1))
            (when (eq role :rm)
              (when (eq class 'mem) (put 'rmmem 1))
              (unless (or (eq class 'mem) (getf opts :mem)) (put 'rmreg 1))
              ;; SETcc's rows say neither /r nor /digit (erratum E-16)
              (when (and (eql (getf f 'modrm) 0) (eql (getf f 'plusr 0) 0)) (put 'modrm 1)))))
        (let ((word 0))
          (do ((tail f (cddr tail))) ((null tail))
            (destructuring-bind (width pos) (x86-enc-field (first tail))
              (setq word (dpb (second tail) (byte width pos) word))))
          word))))

  (defun x86-fn-name (name &optional (mode (x86-mode)))
    (x86-mode-sym mode (concatenate 'string "X86/" (symbol-name name))))

  (defun x86-mem-fn-name (name &optional (mode (x86-mode)))
    "the function of form NAME's memory form (its r/m operand memory)"
    (x86-mode-sym mode (concatenate 'string "X86M/" (symbol-name name))))

  (defun x86-arg-name (operand &optional (mode (x86-mode)))
    (x86-mode-sym mode (concatenate 'string (symbol-name (first operand)) "-N")))

  (defun x86-explicit-p (operand)
    "an operand the form's function takes (not an implicit register or 1)"
    (not (eq (second operand) :fixed)))

  (defun register-x86-form (name opcode operands options &optional body (mode (x86-mode)))
    (let* ((forms (x86-mode-forms mode))
           (old (gethash name forms))
           (f (make-x86-form :name name :opcode opcode :operands operands
                             :asm (second (assoc :asm options)) :page (second (assoc :page options))
                             :opsize (or (second (assoc :opsize options)) 0)
                             :vlen (or (second (assoc :vlen options)) 0)
                             :cpuid (cdr (assoc :cpuid options))
                             :undefined (cdr (assoc :undefined options))
                             :flags-unread (cdr (assoc :flags-unread options))
                             :unread (second (assoc :unread options))
                             :absent (second (assoc :absent options))
                             :float (x86-float-body-p body)
                             :fn (unless (or (assoc :unread options) (assoc :absent options)) (x86-fn-name name mode))
                             :body body)))
      (setf (x86f-enc f) (x86-encoding opcode operands (x86f-opsize f) (x86f-vlen f) (x86-mode-width mode)))
      (if old
          (progn (setf (x86f-index f) (x86f-index old))
                 (setf (x86-mode-list mode) (substitute f old (x86-mode-list mode))))
          (progn (setf (x86f-index f) (length (x86-mode-list mode)))
                 (push f (x86-mode-list mode))))
      (when (eq (x86-mode-key mode) :x86) (setq *x86-form-list* (x86-mode-list mode)))
      (setf (gethash name forms) f)))

  (defun x86-float-body-p (body)
    "does BODY name one of the floating-point forms of fp.lisp?"
    (cond ((symbolp body) (member body *x86-fp-forms*))
          ((atom body) nil)
          (t (or (x86-float-body-p (car body)) (x86-float-body-p (cdr body))))))

  (defun find-x86-form (name &optional (mode (x86-mode)))
    (or (gethash name (x86-mode-forms mode)) (error "unknown x86 form ~S" name)))

  (defun x86-form-list (&optional (mode (x86-mode))) (reverse (x86-mode-list mode)))

  (defun x86-body-symbols (form written all)
    "the symbols FORM sets (SETQ, PSETQ) into WRITTEN and mentions into ALL (lists), as two values"
    (cond ((symbolp form) (values written (if (member form all) all (cons form all))))
          ((atom form) (values written all))
          (t (when (and (member (car form) '(setq psetq)))
               (do ((tail (cdr form) (cddr tail))) ((null tail))
                 (unless (member (car tail) written) (push (car tail) written))))
             (dolist (x form)
               (multiple-value-setq (written all) (x86-body-symbols x written all)))
             (values written all))))

  (defparameter *x86-gpr-names* '(rax rcx rdx rbx rsp rbp rsi rdi r8 r9 r10 r11 r12 r13 r14 r15))
  ;; the status flags a body names, fields of RFLAGS (state.lisp's defregs)
  (defparameter *x86-flag-names* '(cf pf af zf sf of))
  ;; the x87 words a body names (FLDCW, FNSTSW, FNINIT...): registers of their own (state.lisp)
  (defparameter *x86-fpu-names* '(fcw fsw ftw))

  (defun x86-mem-operand (o)
    "the operand of form operands O that may be memory: the r/m with :mem, or of class mem; nil"
    (find-if (lambda (o) (and (eq (second o) :rm) (or (eq (third o) 'mem) (getf (nthcdr 5 o) :mem)))) o))

  (defun x86-ea-name (o &optional (mode (x86-mode)))
    (x86-mode-sym mode (concatenate 'string (symbol-name (first o)) "-EA")))

  (defun x86-mem-width (o)
    "the bits an operand that is memory occupies there"
    (if (eq (third o) 'mem) (fourth o) (or (getf (nthcdr 5 o) :mem) (fourth o))))

  (defun x86-operand-read (o vex &optional memop (mode (x86-mode)))
    (declare (ignore vex))
    (destructuring-bind (name role class width access &rest opts) o
      (declare (ignore name))
      (let ((n (if (eq role :fixed) (getf opts :fixed 0) (x86-arg-name o mode))))
        (cond
          ((eq o memop)
            ;; the memory form: the operand's bits in memory at its address, zero extended to its width
            `(,(x86-mode-sym mode "X86-LOAD") ,(x86-mem-width o) ,(x86-ea-name o mode)))
          ;; a memory offset: the operand in memory at the address the argument is
          ((eq role :moffs) (if (eq access :w) 0 `(,(x86-mode-sym mode "X86-LOAD") ,width ,n)))
          (t
        (ecase class
          (gpr `(wrap ,width (reg gpr ,n)))
          (kreg `(wrap ,width (reg k ,n)))
          (vec `(,(x86-mode-sym mode "X86-VREG") cpu ,n ,width))
          (sreg `(,(x86-mode-sym mode "X86-SREG") cpu ,n))
          ;; IN's port: WIDTH bits from the machine's port space at DX or the immediate (OUT's is not read)
          (port (if (eq access :w)
                    0
                    `(,(x86-mode-sym mode "X86-PORT-IN") cpu ,width ,(if (eq role :fixed) `(wrap 16 (reg gpr ,n)) n))))
          (mem `(,(x86-mode-sym mode "X86-MEM") cpu ,width))
          (fpr n)
          (mm `(,(x86-mode-sym mode "X86-MMREG") cpu ,n))
          (one 1)
          ((imm rel) (if (getf opts :sext)
                         `(wrap ,(getf opts :sext) (sext ,width ,n))
                         n))))))))

  (defun x86-operand-write (o vex &optional memop (mode (x86-mode)))
    (destructuring-bind (name role class width access &rest opts) o
      (declare (ignore access))
      (let ((n (if (eq role :fixed) (getf opts :fixed 0) (x86-arg-name o mode))))
        (cond
          ((eq o memop)
            `(,(x86-mode-sym mode "X86-STORE") ,(x86-mem-width o) ,(x86-ea-name o mode) ,name))
          ((eq role :moffs) `(,(x86-mode-sym mode "X86-STORE") ,width ,n ,name))
          (t
        (ecase class
          ;; a 32-bit write zero extends, an 8- or 16-bit one keeps the rest ([SDM] Vol. 1, 3.4.1.1; in
          ;; 32-bit mode a 32-bit write is the whole register)
          (gpr `(set-reg-ext gpr ,n ,width ,name ,(if (>= width 32) :zero :keep)))
          (kreg `(set-reg-ext k ,n ,width ,name :zero))
          (vec `(,(x86-mode-sym mode "X86-SET-VREG") cpu ,n ,width ,name ,vex))
          (sreg `(,(x86-mode-sym mode "X86-SET-SREG") cpu ,n ,name))
          (port `(,(x86-mode-sym mode "X86-PORT-OUT") cpu ,width ,(if (eq role :fixed) `(wrap 16 (reg gpr ,n)) n) ,name))
          (mem `(,(x86-mode-sym mode "X86-SET-MEM") cpu ,width ,name))
          (mm `(,(x86-mode-sym mode "X86-SET-MMREG") cpu ,n ,name))
          ((imm rel one fpr) (error "a write to the immediate or x87 register number ~S" name))))))))

  (defun x86-semantics (operands body vex &optional memop (mode (x86-mode)))
    "the function body of a form: its register form, or with MEMOP (an operand) its memory form, where
     that operand is memory at the address <name>-EA"
    (multiple-value-bind (written all) (x86-body-symbols body nil nil)
      (flet ((sym (name) (x86-mode-sym mode name)))
        (let* ((gprs (x86-mode-gprs mode))
               (width (x86-mode-width mode))
               (flagreg (x86-mode-flags mode))
               (pc (x86-mode-pc mode))
               (mxcsr (sym "MXCSR")) (fpx (sym "FPX"))
               (ops (remove-if-not (lambda (o) (member (first o) all)) operands))
               (regs (remove-if-not (lambda (r) (member r all)) gprs))
               (flags (remove-if-not (lambda (f) (member f all)) (mapcar #'sym '("CF" "PF" "AF" "ZF" "SF" "OF"))))
               (fpu (remove-if-not (lambda (r) (member r all)) (mapcar #'sym '("FCW" "FSW" "FTW"))))
               (fp (x86-float-body-p body))
               ;; the next instruction's address (a branch writes it: x86-rip-write)
               (rip (member pc all))
               ;; an operand's address (LEA's EffectiveAddress) in the register form: none
               (eas (unless memop
                      (loop for o in operands when (member (x86-ea-name o mode) all)
                            collect (list (x86-ea-name o mode) 0))))
               (rm-reg-p (sym "RM-REG-P"))
               (vars (append (mapcar (lambda (o) (list (first o) (x86-operand-read o vex memop mode))) ops)
                             (mapcar (lambda (r) (list r `(reg gpr ,(position r gprs)))) regs)
                             (mapcar (lambda (f) (list f `(reg-field ,flagreg ,f))) flags)
                             (mapcar (lambda (r) (list r `(reg ,r))) fpu)
                             (when rip `((,pc (link-address))))
                             ;; is the r/m operand a register (INSERTPS's 'SRC = REG')
                             (when (member rm-reg-p all) `((,rm-reg-p ,(if memop 0 1))))
                             eas
                             (when fp `((,mxcsr (reg ,mxcsr)) (,fpx 0)))
                             ;; MXCSR itself (LDMXCSR, STMXCSR)
                             (when (and (not fp) (member mxcsr all)) `((,mxcsr (reg ,mxcsr))))))
               (wflags (remove-if-not (lambda (f) (member f written)) flags)))
          `(with-isa (,(x86-mode-state mode))
            (let ,vars
             (declare (ignorable ,@(mapcar #'first vars)))
             (block x86-sem
               ,@body
               ,@(when fp '((x86-fp-end)))
               ,@(loop for o in ops
                       when (and (member (first o) written) (not (member (third o) '(imm rel one fpr))))
                         collect (x86-operand-write o vex memop mode))
               ,@(loop for r in regs when (member r written)
                       collect `(set-reg gpr ,(position r gprs) (wrap ,width ,r)))
               ,@(loop for r in fpu when (member r written) collect `(set-reg ,r (wrap 16 ,r)))
               ;; a branch: the next instruction is where RIP was set (docs/norm.md, topic 4)
               ,@(when (and rip (member pc written)) `((branch-to ,pc)))
               ;; the flags the body set: one write of RFLAGS's fields (docs/norm.md, topic 2)
               ,@(when wflags `((set-reg-fields ,flagreg ,@(loop for f in wflags append (list f f)))))
               ,@(when (or fp (member mxcsr written)) `((set-reg ,mxcsr ,mxcsr)))
               nil))))))))

;; the guest role's helpers, for every mode's executor (src/isa/x86/guest.lisp, src/isa/i386/guest.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun x86-call-args (f memp)
    "the arguments of form F's function from the decoded fields (REG RM VVVV EA IMM)"
    (let* ((ops (remove-if-not #'x86-explicit-p (x86f-operands f)))
           (imms (count-if (lambda (o) (eq (second o) :imm)) ops))
           (k 0) (m (and memp (x86-mem-operand (x86f-operands f)))))
      (mapcar (lambda (o)
                (ecase (second o)
                  (:reg 'reg)
                  (:rm (if (eq o m) 'ea 'rm))
                  (:opreg 'rm)
                  (:moffs 'imm)
                  (:vvvv 'vvvv)
                  (:is4 '(ldb (byte 4 4) imm))
                  (:imm (prog1 (if (< imms 2) 'imm (if (= k 0) '(ldb (byte 32 0) imm) '(ash imm -32)))
                          (incf k)))))
              ops)))

  (defun x86-tree-has (x pred)
    (or (funcall pred x) (and (consp x) (or (x86-tree-has (car x) pred) (x86-tree-has (cdr x) pred)))))

  (defun x86-guest-runnable-p (f)
    "can form F's functions be lowered: a DPB of a run-time size into a wide value isn't"
    (not (x86-tree-has (x86f-body f)
                       (lambda (x) (and (consp x) (eq (car x) 'dpb) (consp (third x)) (eq (car (third x)) 'byte)
                                        (not (numberp (second (third x))))
                                        (some (lambda (o) (> (fourth o) 64)) (x86f-operands f))))))))

;; deprecated: (x86-raise de) is (raise :divide-error), core's raise of the
;; fault by its meaning (state.lisp's defexceptions); nothing is written back
(defmacro x86-raise (name)
  `(raise ,(x86-fault-kind name)))

(defmacro defx86-in (key name opcode operands &rest options-and-body)
  "a form of the description KEY (:x86, :i386): DEFX86's expansion"
  (let ((options nil) (body options-and-body) (mode (x86-mode key)))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) options))
    (setq options (nreverse options))
    (let ((vex (search "VEX." opcode))
          (args (lambda (o) (x86-arg-name o mode))))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (register-x86-form ',name ,opcode ',operands ',options ',body (x86-mode ,key)))
         ,@(unless (assoc :unread options)
             `((defun ,(x86-fn-name name mode) (cpu ,@(mapcar args (remove-if-not #'x86-explicit-p operands)))
                 (declare (type ,(x86-mode-state mode) cpu))
                 ,(x86-semantics operands body (if vex t nil) nil mode))))
         ;; the memory form: the guest's r/m operand is memory (x86-load, x86-store at its address,
         ;; which the function takes in the operand's place)
         ,@(let ((m (x86-mem-operand operands)))
             (when (and m (not (assoc :unread options)))
               `((defun ,(x86-mem-fn-name name mode)
                     (cpu ,@(mapcar (lambda (o) (if (eq o m) (x86-ea-name o mode) (x86-arg-name o mode)))
                                    (remove-if-not #'x86-explicit-p operands)))
                   (declare (type ,(x86-mode-state mode) cpu) (type ,(x86-mode-ea-type mode) ,(x86-ea-name m mode)))
                   ,(x86-semantics operands body (if vex t nil) m mode)))))
         ',name))))

(defmacro defx86 (name opcode operands &rest options-and-body)
  `(defx86-in :x86 ,name ,opcode ,operands ,@options-and-body))
