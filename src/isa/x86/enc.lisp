;;;; enc.lisp - the x86-64 emitter and decoder, from the forms' encoding words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (define-x86-tables) (after the forms) makes *X86-ENC*, every form's
;;;; encoding word (defx86.lisp) by its index. The run-time functions here are
;;;; in the static subset, for the recompiler to write code with:
;;;;
;;;;   (x86-emit buf pos form reg rm vvvv imm)       -> the position after
;;;;   (x86-emit-mem buf pos form reg base index scale disp vvvv imm)
;;;;   (x86-decode buf pos insn)                     -> the form, or -1
;;;;
;;;; BUF is a (simple-array (unsigned-byte 8) (N)); ctil specializes these
;;;; functions for each N they are called with. FORM is a form's index ((x86-form-index 'add.r/m64.r64), a constant at
;;;; compile time). REG, RM, VVVV are register numbers for the operands of
;;;; those roles (a +r opcode's register goes in RM, an is4 register in IMM);
;;;; IMM the immediate (a second one, ENTER's, in its bits 32 and up).
;;;; X86-EMIT-MEM's r/m is memory: BASE 0-15, or 16 for RIP; INDEX 0-15 but 4,
;;;; or 16 for none; SCALE 1, 2, 4, 8; DISP a signed 32-bit displacement.
;;;; A value the form's encoding cannot hold is refused, never masked into its
;;;; field: a register past what its role's field holds in the form's encoding
;;;; (VEX's 4 bits stop at xmm15, EVEX's 5 at xmm31; a GPR at r15, an opmask,
;;;; MMX or x87 register at 7, a segment register at 5), one given for a role
;;;; the form has not, an immediate its bytes cannot hold (signed or not), a
;;;; base, an index or a scale that SIB cannot name, a displacement past 32
;;;; bits, a memory r/m for a form whose r/m is a register (or none) and the
;;;; other way round. The refusal says the value, the field and the form, then
;;;; stops the run (encfit.lisp, X86-UNFIT-P: an index past the end of
;;;; *X86-UNFIT*, as lowered code has no other error).
;;;; The decoder finds the first form whose encoding the bytes have (the
;;;; aliases, SAL and SHL, CMOVB and CMOVC, decode as the first defined) and
;;;; fills an X86-INSN with what the emitter takes.

(in-package :isa.x86)

(defmacro x86-form-index (name)
  "the index of form NAME, a constant; NAME may be read in any package"
  (let ((n (if (and (consp name) (eq (car name) 'quote)) (second name) name)))
    (x86f-index (or (x86-form-named n) (error "unknown x86 form ~S" n)))))

(defmacro define-x86-tables ()
  '(define-x86-mode-tables x86-form-list *x86-enc* *x86-names* *x86-name-at* +x86-forms+))

(defstruct (x86-insn (:conc-name x86i-))
  (form 0 :type (signed-byte 32))
  (reg 0 :type u8) (rm 0 :type u8) (vvvv 0 :type u8)
  (mem 0 :type u1) (base 0 :type u8) (index 0 :type u8) (scale 1 :type u8) (disp 0 :type (signed-byte 32))
  (imm 0 :type u64) (len 0 :type u8))

(defun x86-put (buf pos n v)
  "writes the N low bytes of V at POS, little-endian; the position after"
  (declare (type u32 pos) (type u8 n) (type u64 v))
  (dotimes (i n)
    (declare (type u8 i))
    (setf (aref buf (+ pos i)) (ldb (byte 8 (* 8 i)) v)))
  (+ pos n))

;; the prefixes and opcode of form E: REX's R X B, EVEX's R' (R2) and
;; upper V' of VVVV, and the register numbers given; BYTEREG a byte
;; register 4-7 (SPL..DIL) that needs a REX. An EVEX form's prefix is
;; 62h and P0 P1 P2 ([SDM] Vol. 2A, 2.7.1, Figure 2-11):
;; R X B R' 0 mmm, W vvvv 1 pp, z L'L b V' aaa, the register bits inverted;
;; no opmask (aaa 0), merging (z 0); L'L is EVEX.RC where EVEX.b is set
;; (embedded rounding), else the length
(defun x86-emit-head (buf pos e r x b r2 vvvv bytereg)
  (declare (type u64 e) (type u32 pos) (type u1 r x b r2) (type u5 vvvv))
  (let ((p pos) (map (x86e map e)) (v4 (logand vvvv 15)))
    (declare (type u32 p))
    (cond ((= (x86e evex e) 1)
           (setf (aref buf p) #x62)
           (setf (aref buf (+ p 1))
                 (logior (ash (- 1 r) 7) (ash (- 1 x) 6) (ash (- 1 b) 5) (ash (- 1 r2) 4) map))
           (setf (aref buf (+ p 2)) (logior (ash (x86e vexw e) 7) (ash (logxor 15 v4) 3) 4 (x86e pp e)))
           (setf (aref buf (+ p 3))
                 (logior (ash (if (= (x86e evexb e) 1) (x86e rc e) (logior (x86e vexl e) (x86e rc e))) 5)
                         (ash (x86e evexb e) 4)
                         (ash (- 1 (ash vvvv -4)) 3)))
           (setq p (+ p 4)))
          ((= (x86e vex e) 1)
           (if (and (= x b 0) (= (x86e vexw e) 0) (= map 1))
               (progn
                 (setf (aref buf p) #xC5)
                 (setf (aref buf (+ p 1))
                       (logior (ash (- 1 r) 7) (ash (logxor 15 v4) 3) (ash (x86e vexl e) 2) (x86e pp e)))
                 (setq p (+ p 2)))
               (progn
                 (setf (aref buf p) #xC4)
                 (setf (aref buf (+ p 1)) (logior (ash (- 1 r) 7) (ash (- 1 x) 6) (ash (- 1 b) 5) map))
                 (setf (aref buf (+ p 2))
                       (logior (ash (x86e vexw e) 7) (ash (logxor 15 v4) 3) (ash (x86e vexl e) 2) (x86e pp e)))
                 (setq p (+ p 3)))))
          (t
           (when (= (x86e p66 e) 1) (setf (aref buf p) #x66) (setq p (+ p 1)))
           (unless (= (x86e rep e) 0)
             (setf (aref buf p) (if (= (x86e rep e) 1) #xF3 #xF2))
             (setq p (+ p 1)))
           (when (or (= (x86e rexw e) 1) (= r 1) (= x 1) (= b 1) bytereg)
             (setf (aref buf p) (logior #x40 (ash (x86e rexw e) 3) (ash r 2) (ash x 1) b))
             (setq p (+ p 1)))
           (unless (= map 0)
             (setf (aref buf p) #x0F)
             (setq p (+ p 1))
             (unless (= map 1)
               (setf (aref buf p) (if (= map 2) #x38 #x3A))
               (setq p (+ p 1))))))
    p))

;; the ModRM's reg field: the register, or the opcode's digit
(defun x86-modrm-reg (e reg)
  (declare (type u64 e))
  (if (= (x86e modrm e) 9) (logand reg 7) (- (x86e modrm e) 1)))

(defun x86-emit-tail (buf pos e imm)
  (declare (type u64 e) (type u32 pos) (type u64 imm))
  (let ((p (x86-put buf pos (x86e imm e) imm)))
    (declare (type u32 p))
    (x86-put buf p (x86e imm2 e) (ash imm -32))))

(defun x86-byte-reg-p (e n)
  (and (= (x86e byte e) 1) (>= n 4) (< n 8)))

(defun x86-check (who form reg rm vvvv imm base index scale disp)
  "x86-emit's and x86-emit-mem's values (WHO 0 or 1) for FORM: the run stops on one the form cannot hold, said"
  (declare (type u8 who reg rm vvvv base index scale) (type u32 form) (type u64 imm) (type (signed-byte 64) disp))
  (if (>= form +x86-forms+)
      (progn (x86-say-who who) (host-write-string "form ") (host-write-udec form)
             (host-write-string " is no form (0 to ") (host-write-udec (- +x86-forms+ 1)) (host-write-string ")")
             (host-newline)
             (x86-unfit-stop))
      (when (x86-unfit-p who (aref *x86-enc* form) reg rm vvvv imm base index scale disp)
        (x86-say-name *x86-names* *x86-name-at* form)
        (host-newline)
        (x86-unfit-stop)))
  nil)

(defun x86-emit (buf pos form reg rm vvvv imm)
  "form FORM with a register r/m: the position after its bytes"
  (declare (type u32 pos form) (type u8 reg rm vvvv) (type u64 imm))
  (x86-check 0 form reg rm vvvv imm 0 16 1 0)
  (let* ((e (aref *x86-enc* form))
         (evex (= (x86e evex e) 1))
         (regbit (if (= (x86e modrm e) 9) (logand (ash reg -3) 1) 0))
         (r2 (if (and evex (= (x86e modrm e) 9)) (ash reg -4) 0))
         ;; an r/m (or +r) register only where the form has one
         (rmp (or (= (x86e plusr e) 1) (and (/= (x86e modrm e) 0) (< (x86e extra e) 256))))
         (xbit (if (and evex rmp) (ash rm -4) 0))
         (bbit (if rmp (logand (ash rm -3) 1) 0))
         (byteregs (or (and (= (x86e modrm e) 9) (x86-byte-reg-p e reg)) (and rmp (x86-byte-reg-p e rm))))
         (p (x86-emit-head buf pos e regbit xbit bbit r2
                           (if (or (= (x86e vex e) 1) evex) vvvv 0) byteregs)))
    (declare (type u32 p))
    (if (= (x86e plusr e) 1)
        (progn (setf (aref buf p) (logior (x86e opc e) (logand rm 7))) (setq p (+ p 1)))
        (progn (setf (aref buf p) (x86e opc e)) (setq p (+ p 1))))
    (cond ((>= (x86e extra e) 256)
           (setf (aref buf p) (- (x86e extra e) 256))
           (setq p (+ p 1)))
          ((/= (x86e modrm e) 0)
           (setf (aref buf p) (logior #xC0 (ash (x86-modrm-reg e reg) 3) (logand rm 7)))
           (setq p (+ p 1))))
    (x86-emit-tail buf p e imm)))

(defun x86-emit-mem (buf pos form reg base index scale disp vvvv imm)
  "form FORM with a memory r/m [base + index * scale + disp]: the position after"
  (declare (type u32 pos form) (type u8 reg base index vvvv scale) (type (signed-byte 64) disp)
           (type u64 imm))
  (x86-check 1 form reg 0 vvvv imm base index scale disp)
  (let* ((e (aref *x86-enc* form))
         (evex (= (x86e evex e) 1))
         (regbit (if (= (x86e modrm e) 9) (logand (ash reg -3) 1) 0))
         (r2 (if (and evex (= (x86e modrm e) 9)) (ash reg -4) 0))
         (rip (= base 16))
         (noindex (= index 16))
         (p (x86-emit-head buf pos e regbit (if noindex 0 (ash index -3)) (if rip 0 (ash base -3)) r2 vvvv
                           (and (= (x86e modrm e) 9) (x86-byte-reg-p e reg))))
         (r (x86-modrm-reg e reg))
         (dispsize (cond (rip 4)
                         ((and (= disp 0) (/= (logand base 7) 5)) 0)
                         ((and (= (x86e evex e) 0) (>= disp -128) (< disp 128)) 1)
                         (t 4)))
         (mod (cond (rip 0) ((= dispsize 0) 0) ((= dispsize 1) 1) (t 2)))
         (sib (and (not rip) (or (not noindex) (= (logand base 7) 4)))))
    (declare (type u32 p))
    (setf (aref buf p) (x86e opc e))
    (setq p (+ p 1))
    (setf (aref buf p) (logior (ash mod 6) (ash r 3) (cond (rip 5) (sib 4) (t (logand base 7)))))
    (setq p (+ p 1))
    (when sib
      (setf (aref buf p) (logior (ash (case scale (1 0) (2 1) (4 2) (t 3)) 6)
                                 (ash (if noindex 4 (logand index 7)) 3)
                                 (logand base 7)))
      (setq p (+ p 1)))
    (setq p (x86-put buf p dispsize (wrap 32 disp)))
    (x86-emit-tail buf p e imm)))

(defun x86-read (buf pos n)
  "the N bytes at POS, little-endian"
  (declare (type u32 pos) (type u8 n))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (i n)
      (declare (type u8 i))
      (setq v (logior v (ash (aref buf (+ pos i)) (* 8 i)))))
    v))

;; does form E match the decoded prefix state, opcode byte OPC and ModRM byte?
;; VEX is the prefix: 0 none, 1 VEX, 2 EVEX; L VEX.L, or EVEX's P2[6:4]
;; (L'L, then b)
(defun x86-match-p (e vex p66 rep w l pp map opc modrm)
  (declare (type u64 e))
  (and (= (+ (x86e vex e) (* 2 (x86e evex e))) vex)
       (= (x86e map e) map)
       (if (= (x86e plusr e) 1) (= (x86e opc e) (logand opc #xF8)) (= (x86e opc e) opc))
       (if (>= vex 1)
           (and (= (x86e pp e) pp)
                (if (= vex 2)
                    (and (= (x86e evexb e) (logand l 1))
                         (if (= (x86e evexb e) 1)
                             (= (x86e rc e) (ash l -1))
                             (or (= (x86e lig e) 1) (= (logior (x86e vexl e) (x86e rc e)) (ash l -1)))))
                    (or (= (x86e lig e) 1) (= (x86e vexl e) l)))
                (or (= (x86e wig e) 1) (= (x86e vexw e) w)))
           (and (= (x86e p66 e) p66) (= (x86e rep e) rep) (= (x86e rexw e) w)))
       (cond ((>= (x86e extra e) 256) (= (- (x86e extra e) 256) modrm))
             ((= (x86e modrm e) 0) t)
             (t (and (or (= (x86e modrm e) 9) (= (- (x86e modrm e) 1) (ldb (byte 3 3) modrm)))
                     (or (= (x86e rmmem e) 0) (/= (ldb (byte 2 6) modrm) 3))
                     (or (= (x86e rmreg e) 0) (= (ldb (byte 2 6) modrm) 3)))))))

(defun x86-evex-map (p0 p1 p2)
  "the map EVEX's P0 P1 P2 name (EVEX.mmm), or 7, which no form has, when they
   ask for what no form models: an opmask (aaa), zeroing (z), or a reserved
   bit not as [SDM] Vol. 2A, 2.7.1 fixes it (P0[3] 0, P1[2] 1)"
  (declare (type u8 p0 p1 p2))
  (if (and (= (ldb (byte 1 3) p0) 0) (= (ldb (byte 1 2) p1) 1)
           (= (ldb (byte 3 0) p2) 0) (= (ldb (byte 1 7) p2) 0))
      (ldb (byte 3 0) p0)
      7))

(defun x86-decode (buf pos insn)
  "the form of the instruction at POS (-1 for none); its operands into INSN"
  (declare (type x86-insn insn) (type u32 pos))
  (let ((p pos) (p66 0) (rep 0) (rex 0) (vex 0) (w 0) (l 0) (pp 0) (map 0) (vvvv 0)
        (r 0) (x 0) (b 0) (r2 0) (form -1))
    (declare (type u32 p) (type (signed-byte 32) form))
    ;; legacy prefixes, REX
    (loop while (let ((b (aref buf p))) (or (= b #x66) (= b #xF2) (= b #xF3)))
          do (case (aref buf p) (#x66 (setq p66 1)) (#xF3 (setq rep 1)) (t (setq rep 2)))
             (setq p (+ p 1)))
    (when (= (logand (aref buf p) #xF0) #x40)
      (setq rex (aref buf p) p (+ p 1)
            w (ldb (byte 1 3) rex) r (ldb (byte 1 2) rex) x (ldb (byte 1 1) rex) b (ldb (byte 1 0) rex)))
    (cond ((= (aref buf p) #xC5)
           (let ((v1 (aref buf (+ p 1))))
             (setq vex 1 map 1 r (- 1 (ldb (byte 1 7) v1)) vvvv (logxor 15 (ldb (byte 4 3) v1))
                   l (ldb (byte 1 2) v1) pp (ldb (byte 2 0) v1) p (+ p 2))))
          ((= (aref buf p) #xC4)
           (let ((v1 (aref buf (+ p 1))) (v2 (aref buf (+ p 2))))
             (setq vex 1 r (- 1 (ldb (byte 1 7) v1)) x (- 1 (ldb (byte 1 6) v1)) b (- 1 (ldb (byte 1 5) v1))
                   map (ldb (byte 5 0) v1) w (ldb (byte 1 7) v2) vvvv (logxor 15 (ldb (byte 4 3) v2))
                   l (ldb (byte 1 2) v2) pp (ldb (byte 2 0) v2) p (+ p 3))))
          ((= (aref buf p) #x62)
           (let ((p0 (aref buf (+ p 1))) (p1 (aref buf (+ p 2))) (p2 (aref buf (+ p 3))))
             (setq vex 2 r (- 1 (ldb (byte 1 7) p0)) x (- 1 (ldb (byte 1 6) p0)) b (- 1 (ldb (byte 1 5) p0))
                   r2 (- 1 (ldb (byte 1 4) p0)) map (x86-evex-map p0 p1 p2) w (ldb (byte 1 7) p1)
                   vvvv (logior (ash (- 1 (ldb (byte 1 3) p2)) 4) (logxor 15 (ldb (byte 4 3) p1)))
                   l (ldb (byte 3 4) p2) pp (ldb (byte 2 0) p1) p (+ p 4))))
          ((= (aref buf p) #x0F)
           (setq map 1 p (+ p 1))
           (when (or (= (aref buf p) #x38) (= (aref buf p) #x3A))
             (setq map (if (= (aref buf p) #x38) 2 3) p (+ p 1)))))
    (let ((opc (aref buf p)) (modrm (aref buf (+ p 1))))
      (dotimes (i +x86-forms+)
        (when (and (< form 0) (x86-match-p (aref *x86-enc* i) vex p66 rep w l pp map opc modrm))
          (setq form i)))
      (when (>= form 0)
        (let ((e (aref *x86-enc* form)))
          (setq p (+ p 1))
          (setf (x86i-form insn) form (x86i-vvvv insn) vvvv (x86i-mem insn) 0 (x86i-reg insn) 0)
          (cond ((= (x86e plusr e) 1) (setf (x86i-rm insn) (logior (ash b 3) (logand opc 7))))
                ((>= (x86e extra e) 256) (setq p (+ p 1)))
                ((/= (x86e modrm e) 0)
                 (let ((mod (ldb (byte 2 6) modrm)) (rm (ldb (byte 3 0) modrm)))
                   (setf (x86i-reg insn) (logior (ash r2 4) (ash r 3) (ldb (byte 3 3) modrm)))
                   (setq p (+ p 1))
                   (if (= mod 3)
                       (setf (x86i-rm insn) (logior (if (= vex 2) (ash x 4) 0) (ash b 3) rm))
                       (let ((base (logior (ash b 3) rm)) (index 16) (scale 1) (dispsize (case mod (1 1) (2 4) (t 0))))
                         (setf (x86i-mem insn) 1)
                         (when (= rm 4)
                           (let ((sib (aref buf p)))
                             (setq p (+ p 1)
                                   scale (ash 1 (ldb (byte 2 6) sib))
                                   index (logior (ash x 3) (ldb (byte 3 3) sib))
                                   base (logior (ash b 3) (ldb (byte 3 0) sib)))
                             (when (= index 4) (setq index 16))
                             (when (and (= mod 0) (= (ldb (byte 3 0) sib) 5)) (setq dispsize 4 base 16))))
                         (when (and (= mod 0) (= rm 5)) (setq base 16 dispsize 4))
                         (setf (x86i-base insn) base (x86i-index insn) index (x86i-scale insn) scale
                               (x86i-disp insn) (sext 32 (x86-read buf p dispsize)))
                         (when (= dispsize 1) (setf (x86i-disp insn) (sext 8 (x86-read buf p 1))))
                         (setq p (+ p dispsize)))))))
          (setf (x86i-imm insn) (logior (x86-read buf p (x86e imm e))
                                        (ash (x86-read buf (+ p (x86e imm e)) (x86e imm2 e)) 32)))
          (setq p (+ p (x86e imm e) (x86e imm2 e)))
          (setf (x86i-len insn) (- p pos)))))
    form))

;; the bytes of an instruction of the ISA x86 (DEFISA's :encoder): its normalised word's operands
;; (*X86-WORD-FIELDS*) through X86-EMIT, the form its index (one order in both registries, defx86.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun x86-insn-units (insn word)
    (let ((buf (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
          (out nil))
      (flet ((f (name) (let ((x (assoc name *x86-word-fields*))) (ldb (byte (second x) (third x)) word))))
        (dotimes (i (x86-emit buf 0 (insn-index insn) (f 'reg) (f 'rm) (f 'vvvv) (f 'imm)))
          (push (aref buf i) out)))
      (nreverse out))))
