;;;; encfit.lisp - what x86's and IA-32's emitters take: an encoding word's fields, the tables of a mode's forms
;;;; with their names, and the check of every value an emitter is given against the field that holds it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared by x86-64's emitter (enc.lisp) and IA-32's (src/isa/i386/enc.lisp), so loaded in both lists after
;;;; defx86.lisp (a build with both loads it twice, as it does defx86.lisp). An emitter never masks a value into
;;;; its field: X86-UNFIT-P says the first value the form's encoding cannot hold, with the field, and the
;;;; emitter says the form's name (X86-SAY-NAME) and stops the run (X86-UNFIT-STOP).

(in-package :isa.x86)

;; a field of an encoding word
(defmacro x86e (field word)
  (destructuring-bind (width pos) (x86-enc-field field)
    `(ldb (byte ,width ,pos) ,word)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun x86-pack-names (names)
    "NAMES (strings) as (words starts): their characters one after another, eight to a 64-bit word from its low
     byte up, and where each name starts, the end last"
    (let ((words nil) (word 0) (k 0) (starts nil) (at 0))
      (dolist (n names)
        (push at starts)
        (dotimes (i (length n))
          (setq word (logior word (ash (char-code (char n i)) (* 8 k))) k (+ k 1) at (+ at 1))
          (when (= k 8) (push word words) (setq word 0 k 0))))
      (push at starts)
      (when (or (> k 0) (null words)) (push word words))
      (list (nreverse words) (nreverse starts)))))

;; the tables of the forms (LIST-FN) gives: VAR their encoding words, NAMES and NAME-AT their names
;; (X86-PACK-NAMES), and COUNT how many there are
(defmacro define-x86-mode-tables (list-fn var names name-at count)
  (let ((forms (funcall list-fn)))
   (destructuring-bind (words starts) (x86-pack-names (mapcar (lambda (f) (symbol-name (x86f-name f))) forms))
    `(progn
       (declaim (type (simple-array (unsigned-byte 64) (,(length forms))) ,var)
                (type (simple-array (unsigned-byte 64) (,(length words))) ,names)
                (type (simple-array (unsigned-byte 32) (,(length starts))) ,name-at))
       (defparameter ,var
         (make-array ,(length forms) :element-type '(unsigned-byte 64)
                                     :initial-contents ',(mapcar #'x86f-enc forms)))
       (defparameter ,names
         (make-array ,(length words) :element-type '(unsigned-byte 64) :initial-contents ',words)
         "the forms' names, for what the emitter says")
       (defparameter ,name-at
         (make-array ,(length starts) :element-type '(unsigned-byte 32) :initial-contents ',starts)
         "where each form's name starts in the names' characters, the end last")
       (defconstant ,count ,(length forms))))))

;;; ---- what the emitters refuse ------------------------------------------------------------------
;;; x86-64's emitters (enc.lisp) and IA-32's (src/isa/i386/enc.lisp) check every value they are given against
;;; the field the form's encoding holds it in before they write a byte. WHO names the emitter in what is said:
;;; 0 x86-emit, 1 x86-emit-mem, 2 i386-emit, 3 i386-emit-mem (odd: a memory r/m; 2 and up: 32-bit mode,
;;; registers 0-7, no REX, VEX or EVEX).

(declaim (type (simple-array (unsigned-byte 8) (1)) *x86-unfit*))
(defparameter *x86-unfit* (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0)
  "written past its end when a value does not fit: the run stops there")

(defun x86-unfit-stop ()
  "stop the run after a refusal was said: index 1 of *X86-UNFIT*, past its end (its element 0 is 0)"
  (setf (aref *x86-unfit* (+ (aref *x86-unfit* 0) 1)) 0)
  nil)

(defun x86-say-who (who)
  (declare (type u8 who))
  (cond ((= who 0) (host-write-string "x86-emit: "))
        ((= who 1) (host-write-string "x86-emit-mem: "))
        ((= who 2) (host-write-string "i386-emit: "))
        (t (host-write-string "i386-emit-mem: ")))
  nil)

(defun x86-say-reg (cls n e)
  "register N of class CLS (+x86-cls-gpr+ ...), an XMM or YMM one by E's vector length"
  (declare (type u8 cls) (type u64 n e))
  (cond ((= cls +x86-cls-gpr+) (host-write-string "r"))
        ((= cls +x86-cls-vec+) (cond ((and (= (x86e evex e) 1) (= (x86e evexb e) 0) (= (x86e rc e) 2))
                                       (host-write-string "zmm"))
                                      ((= (x86e vexl e) 1) (host-write-string "ymm"))
                                      (t (host-write-string "xmm"))))
        ((= cls +x86-cls-kreg+) (host-write-string "k"))
        ((= cls +x86-cls-mm+) (host-write-string "mm"))
        ((= cls +x86-cls-sreg+) (host-write-string "sreg"))
        ((= cls +x86-cls-fpr+) (host-write-string "st"))
        (t (host-write-string "register ")))
  (host-write-udec n)
  nil)

(defun x86-say-role (role)
  (declare (type u8 role))
  (cond ((= role 0) (host-write-string "ModRM.reg"))
        ((= role 1) (host-write-string "ModRM.r/m"))
        ((= role 2) (host-write-string "the opcode's register (+r)"))
        (t (host-write-string "vvvv")))
  nil)

(defun x86-room (cls e ia32)
  "how many registers of class CLS a role's field holds in encoding E (IA32 1: 32-bit mode)"
  (declare (type u8 cls ia32) (type u64 e))
  (cond ((= cls +x86-cls-gpr+) (if (= ia32 1) 8 16))
        ((= cls +x86-cls-vec+) (cond ((= ia32 1) 8) ((= (x86e evex e) 1) 32) (t 16)))
        ((= cls +x86-cls-sreg+) 6)
        (t 8)))

(defun x86-reg-unfit-p (who e role cls n)
  "is register N, given for ROLE (0 ModRM.reg, 1 ModRM.r/m, 2 a +r opcode's, 3 vvvv), one the field of encoding E
   cannot hold (CLS its class there, 0: the form has no such operand, and N must be 0)? -> t, said"
  (declare (type u8 who role cls n) (type u64 e))
  (let ((ia32 (if (>= who 2) 1 0)))
    (declare (type u8 ia32))
    (cond ((= cls 0)
           (if (= n 0)
               nil
               (progn (x86-say-who who) (host-write-string "register ") (host-write-udec n)
                      (host-write-string " given for ") (x86-say-role role)
                      (host-write-string ", an operand the form has not: ")
                      t)))
          ((< n (x86-room cls e ia32)) nil)
          (t (let ((room (x86-room cls e ia32)))
               (declare (type u8 room))
               (x86-say-who who) (x86-say-reg cls n e) (host-write-string " cannot be encoded in ")
               (cond ((= ia32 1) (host-write-string "32-bit mode"))
                     ((= (x86e evex e) 1) (host-write-string "EVEX"))
                     ((= (x86e vex e) 1) (host-write-string "VEX"))
                     (t (host-write-string "legacy")))
               (host-write-string " (")
               (host-write-udec (cond ((= room 32) 5) ((= room 16) 4) (t 3)))
               (host-write-string " bits: ") (x86-say-reg cls 0 e) (host-write-string " to ")
               (x86-say-reg cls (- room 1) e) (host-write-string ") as ") (x86-say-role role)
               (host-write-string ": ")
               t)))))

(defun x86-imm-fits-p (v nbytes)
  "can NBYTES of immediate hold V: V given zero-extended, or sign-extended to 64 bits or to 32?"
  (declare (type u64 v) (type u8 nbytes))
  (cond ((= nbytes 0) (= v 0))
        ((>= nbytes 8) t)
        (t (let ((bits (* 8 nbytes)))
             (declare (type u8 bits))
             (or (< v (ash 1 bits))
                 (>= v (wrap 64 (- 0 (ash 1 (- bits 1)))))
                 (and (< v (ash 1 32)) (>= v (- (ash 1 32) (ash 1 (- bits 1))))))))))

(defun x86-imm-unfit-p (who v nbytes which)
  "is V an immediate NBYTES cannot hold (WHICH 0 the form's immediate, 1 its second one, bits 32 and up of IMM)?
   -> t, said"
  (declare (type u8 who nbytes which) (type u64 v))
  (if (x86-imm-fits-p v nbytes)
      nil
      (progn
        (x86-say-who who)
        (if (= which 0)
            (host-write-string "the immediate 0x")
            (host-write-string "the second immediate (bits 32 and up) 0x"))
        (host-write-hex v 1)
        (if (= nbytes 0)
            (host-write-string " given, which the form has not: ")
            (progn (host-write-string " cannot be encoded in ") (host-write-udec nbytes)
                   (if (= nbytes 1) (host-write-string " byte (") (host-write-string " bytes ("))
                   (host-write-dec (- 0 (ash 1 (- (* 8 nbytes) 1)))) (host-write-string " to ")
                   (host-write-udec (- (ash 1 (* 8 nbytes)) 1)) (host-write-string "): ")))
        t)))

(defun x86-unfit-p (who e reg rm vvvv imm base index scale disp)
  "does a value WHO (above) was given not fit the field encoding E holds it in? -> t, said up to the form's
   name, which the caller says. BASE, INDEX, SCALE and DISP are a memory r/m's (WHO odd)"
  (declare (type u8 who reg rm vvvv base index scale) (type u64 e imm) (type (signed-byte 64) disp))
  (let* ((mem (logand who 1))
         (ia32 (if (>= who 2) 1 0))
         (modrm (x86e modrm e))
         (plusr (x86e plusr e))
         (vex (logior (x86e vex e) (x86e evex e)))
         (has-rm (or (= plusr 1) (and (/= modrm 0) (< (x86e extra e) 256))))
         (none (if (= ia32 1) 8 16)))
    (declare (type u8 mem ia32 modrm plusr vex none))
    (cond
      ((and (= ia32 1) (= vex 1))
       (x86-say-who who) (host-write-string "32-bit mode has no VEX or EVEX form: ") t)
      ((and (= mem 0) (= (x86e rmmem e) 1))
       (x86-say-who who) (host-write-string "the r/m is memory only, which ")
       (if (= ia32 1) (host-write-string "i386-emit-mem") (host-write-string "x86-emit-mem"))
       (host-write-string " writes: ") t)
      ((and (= mem 1) (or (= plusr 1) (not has-rm)))
       (x86-say-who who) (host-write-string "the form has no ModRM r/m for memory, ")
       (if (= ia32 1) (host-write-string "i386-emit") (host-write-string "x86-emit"))
       (host-write-string " writes it: ") t)
      ((and (= mem 1) (= (x86e rmreg e) 1))
       (x86-say-who who) (host-write-string "the r/m is a register only, which ")
       (if (= ia32 1) (host-write-string "i386-emit") (host-write-string "x86-emit"))
       (host-write-string " writes: ") t)
      ((x86-reg-unfit-p who e 0 (if (= modrm 9) (x86e regcls e) 0) reg) t)
      ((and (= mem 0) (x86-reg-unfit-p who e (if (= plusr 1) 2 1) (if has-rm (x86e rmcls e) 0) rm)) t)
      ((x86-reg-unfit-p who e 3 (if (= vex 1) (x86e vvvvcls e) 0) vvvv) t)
      ((and (= mem 1) (> base none))
       (x86-say-who who) (host-write-string "base ") (host-write-udec base)
       (if (= ia32 1)
           (host-write-string " cannot be encoded (r0 to r7, or 8 for none): ")
           (host-write-string " cannot be encoded (r0 to r15, or 16 for rip): "))
       t)
      ((and (= mem 1) (or (> index none) (= index 4)))
       (x86-say-who who) (host-write-string "index ") (host-write-udec index)
       (host-write-string " cannot be encoded: SIB's index holds ")
       (if (= ia32 1)
           (host-write-string "r0 to r7 but r4 (100b is no index), or 8 for none: ")
           (host-write-string "r0 to r15 but r4 (100b is no index), or 16 for none: "))
       t)
      ((and (= mem 1) (/= scale 1) (/= scale 2) (/= scale 4) (/= scale 8))
       (x86-say-who who) (host-write-string "scale ") (host-write-udec scale)
       (host-write-string " cannot be encoded in SIB.scale (1, 2, 4 or 8): ")
       t)
      ((and (= mem 1) (or (< disp -2147483648) (> disp 2147483647)))
       (x86-say-who who) (host-write-string "the displacement ") (host-write-dec disp)
       (host-write-string " cannot be encoded in 4 bytes (-2147483648 to 2147483647): ")
       t)
      ((= (x86e is4 e) 1)
       (if (< imm 256)
           nil
           (progn (x86-say-who who) (x86-say-reg +x86-cls-vec+ (ash imm -4) e)
                  (host-write-string " cannot be encoded in imm8[7:4] (4 bits: ") (x86-say-reg +x86-cls-vec+ 0 e)
                  (host-write-string " to ") (x86-say-reg +x86-cls-vec+ 15 e) (host-write-string "): ")
                  t)))
      ((= (x86e imm2 e) 0) (x86-imm-unfit-p who imm (x86e imm e) 0))
      ((x86-imm-unfit-p who (logand imm #xFFFFFFFF) (x86e imm e) 0) t)
      (t (x86-imm-unfit-p who (ash imm -32) (x86e imm2 e) 1)))))

(defun x86-say-name (names name-at form)
  "the name of FORM, from its mode's NAMES and NAME-AT (define-x86-mode-tables)"
  (declare (type u32 form))
  (let ((at (aref name-at form)) (end (aref name-at (+ form 1))))
    (declare (type u32 at end))
    (loop while (< at end)
          do (host-write-char (ldb (byte 8 (* 8 (logand at 7))) (aref names (ash at -3))))
             (setq at (+ at 1))))
  nil)

