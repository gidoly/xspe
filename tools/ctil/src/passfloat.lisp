;;;; passfloat.lisp - IEEE directed-rounding / FFLAGS form rewrite (%IEEE-DIR)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Rewrites CORE's FADD, FSUB, FMUL, FFMA, FDIV, FSQRT and FCVT (f64 -> f32) in directed or dynamic
;;;; rounding modes, and their FFLAGS in those modes and :RNE, into
;;;;   (let ((#:a a) ... [(#:rm rm)]) (%IEEE-DIR op w out rm #:a ... reference))
;;;; so each operand is evaluated once and the exact integer reference runs on the same bound values when
;;;; ctilrt.h's fdir helper cannot be sure of the result or flags.

(in-package :ctil)

(defconstant +ieee-dir-cvt+ 6)
(defconstant +ieee-dir-none+ 7)

(defun ieee-width (x)
  "32 for :F32, 64 for :F64, else 0"
  (declare (type u32 x))
  (cond ((kw-is x (nm ":F32")) 32)
        ((kw-is x (nm ":F64")) 64)
        (t 0)))

(defun ieee-dir-op (op)
  "index 0..6 in floats.c's ieee_dir_ops, or +IEEE-DIR-NONE+"
  (declare (type u32 op))
  (cond ((= op (core-symbol (nm "FADD"))) 0)
        ((= op (core-symbol (nm "FSUB"))) 1)
        ((= op (core-symbol (nm "FMUL"))) 2)
        ((= op (core-symbol (nm "FFMA"))) 3)
        ((= op (core-symbol (nm "FDIV"))) 4)
        ((= op (core-symbol (nm "FSQRT"))) 5)
        ((= op (core-symbol (nm "FCVT"))) 6)
        (t +ieee-dir-none+)))

(defun ieee-dir-nargs (k)
  (declare (type u32 k))
  (case k
    (3 3)
    ((5 6) 1)
    (t 2)))

(defun ieee-rm-code (rm)
  "0..4 for :RNE/:RNA/:RTZ/:RUP/:RDN, 5 for a non-keyword expression, 6 for another keyword"
  (declare (type u32 rm))
  (cond ((or (not (h-symbolp rm)) (= (sym-keyword-p rm) 0)) 5)
        ((kw-is rm (nm ":RNE")) 0)
        ((kw-is rm (nm ":RNA")) 1)
        ((kw-is rm (nm ":RTZ")) 2)
        ((kw-is rm (nm ":RUP")) 3)
        ((kw-is rm (nm ":RDN")) 4)
        (t 6)))

(defun ieee-gname (i)
  (declare (type u32 i))
  (case i
    (0 (nm "A"))
    (1 (nm "B"))
    (t (nm "C"))))

(defun ieee-nth-tail (l n)
  (declare (type u32 l n))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (and (< i n) (h-consp l)) do (setq l (hp-cdr l) i (+ i 1))))
  l)

(defun ieee-dir-form (form flags)
  "rewritten (LET ...) form for (op fmt rm args...) or (fflags op fmt rm args... [:tiny when]), or +ABSENT+"
  (declare (type u32 form) (type boolean flags))
  (let* ((a (if flags (hp-cdr (hp-cdr form)) (hp-cdr form)))
         (op (if flags (arg1 form) (hp-car form)))
         (k (ieee-dir-op op))
         (w (if (< k +ieee-dir-none+) (ieee-width (hp-car a)) 0)))
    (declare (type u32 a op k w))
    (if (= w 0)
        +absent+
        (let ((fmts (hp-list (hp-car a))) (ok t))
          (declare (type u32 fmts) (type boolean ok))
          (when (= k +ieee-dir-cvt+)
            (if (or (/= w 32) (/= (ieee-width (arg1 a)) 64))
                (setq ok nil)
                (setq fmts (hp-list (hp-car a) (arg1 a)) a (hp-cdr a))))
          (if (not ok)
              +absent+
              (let* ((len (hp-length a))
                     (n (ieee-dir-nargs k))
                     (x (ieee-nth-tail a (+ n 2)))
                     (out (cond ((and flags (= len (+ n 4)) (kw-is (hp-car x) (nm ":TINY")))
                                 (cond ((kw-is (arg1 x) (nm ":BEFORE")) 2)
                                       ((kw-is (arg1 x) (nm ":AFTER")) 1)
                                       (t 0)))
                                ((= len (+ n 2)) (if flags 1 0))
                                (t 99))))
                (declare (type u32 len n x out))
                (if (or (= out 99) (and flags (= out 0)))
                    +absent+
                    (let* ((rm (arg1 a)) (code (ieee-rm-code rm)))
                      (declare (type u32 rm code))
                      (if (or (= code 6) (= code 1) (and (= code 0) (not flags)))
                          +absent+
                          (let ((sym (ieee-dir-sym)) (rmarg rm) (binds +nil+) (gs +nil+)
                                (cur (hp-cdr (hp-cdr a))))
                            (declare (type u32 sym rmarg binds gs cur))
                            (when (= code 5)
                              (setq rmarg (hp-gensym (nm "RM"))
                                    binds (hp-cons (hp-list rmarg rm) binds)))
                            (dotimes (i n)
                              (let ((g (hp-gensym (ieee-gname i))))
                                (declare (type u32 g))
                                (setq binds (hp-cons (hp-list g (hp-car cur)) binds)
                                      gs (hp-cons g gs)
                                      cur (hp-cdr cur))))
                            (setq binds (hp-reverse binds)
                                  gs (hp-reverse gs))
                            (let ((ref (hp-cons op (hp-append fmts (hp-cons rmarg gs)))))
                              (declare (type u32 ref))
                              (when flags
                                (setq ref (hp-cons (hp-car form)
                                                   (if (= out 2)
                                                       (hp-append ref (hp-list (nm-keyword (nm ":TINY"))
                                                                               (nm-keyword (nm ":BEFORE"))))
                                                       ref))))
                              (setq ref (mexpand ref (cur-fenv)))
                              (let ((dir (hp-cons sym
                                                  (hp-cons (hp-int k)
                                                           (hp-cons (hp-int w)
                                                                    (hp-cons (hp-int out)
                                                                             (hp-cons (if (= code 5) rmarg (hp-int code))
                                                                                      (hp-append gs (hp-list ref)))))))))
                                (declare (type u32 dir))
                                (hp-copy-loc (mk "LET" binds dir) form)))))))))))))
