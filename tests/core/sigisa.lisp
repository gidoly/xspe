;;;; sigisa.lisp - signature patterns in an ISA's own terms (SIGMATCH-INSNS), on A64 code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two sets of patterns written with the A64 description's instructions and fields, with no A64 assembler
;;;; (src/core/sigmatch.lisp). The first: a virtual call (the vptr and the slot captured from one instruction to
;;;; the next), a byte string's length, a byte fill and a read of TPIDRRO_EL0. The second: five functions after
;;;; one frame prologue, as function starts are (the tree's root then reads a later word, and the scan shifts
;;;; by it). Their instances and near misses are llvm-mc 23.1.6's words (-triple=aarch64 -filetype=obj, then
;;;; llvm-objdump -d), planted in 2048 random words. For each set the tree's scan, at every position and with its
;;;; shifts, and the naive scan must give the same hits, and the words of each hit must decode (A64-DECODE) as
;;;; the pattern's instructions; each scan's words read are counted.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sia-names* '("vcall" "strlen" "memset" "tpidrro"))
  (defparameter *sia-pats*
    '(;; ldr x8, [x0]; ldr x9, [x8, #16]; blr x9: the vptr, a slot of it, the call through the slot
      ((ldr-64-uimm :rt %vp :rn _ :imm12 0) (ldr-64-uimm :rt %fn :rn %vp) (blr :rn %fn))
      ;; mov x1, x0; 1: ldrb w2, [x1], #1; cbnz w2, 1b; sub x0, x1, x0; sub x0, x0, #1; ret
      ((orr-log-shift-64 :rd %p :rn 31 :rm %s :imm6 0 :shift 0) (ldrb-post :rt %c :rn %p :imm9 1)
       (cbnz-32 :rt %c :imm19 -1) (sub-addsub-shift-64 :rd 0 :rn %p :rm %s :imm6 0 :shift 0)
       (sub-addsub-imm-64 :rd 0 :rn 0 :sh 0 :imm12 1) (ret :rn 30))
      ;; cbz x2, 2f; 1: strb w1, [x0], #1; subs x2, x2, #1; b.ne 1b; 2: ret
      ((cbz-64 :rt %n :imm19 4) (strb-post :imm9 1) (subs-addsub-imm-64 :rd %n :rn %n :sh 0 :imm12 1)
       (b-cond :cond 1 :imm19 -2) (ret :rn 30))
      ;; mrs x0, tpidrro_el0 (split EL0 sysreg encoding); ret
      ((mrs-tpidrro-el0 :rt 0) (ret :rn 30))))

  ;; stp x29, x30, [sp, #-16]!; mov x29, sp (add x29, sp, #0); ... ldp x29, x30, [sp], #16; ret
  (defparameter *sib-names* '("callonly" "copyword" "zero" "adrpcall" "tls"))
  (defparameter *sib-pats*
    (let ((in '((stp-64-pre :rt 29 :rt2 30 :rn 31 :imm7 -2) (add-addsub-imm-64 :rd 29 :rn 31 :sh 0 :imm12 0)))
          (out '((ldp-64-post :rt 29 :rt2 30 :rn 31 :imm7 2) (ret :rn 30))))
      (mapcar (lambda (body) (append in body out))
              '(((bl))                                                           ; bl f
                ((ldr-64-uimm :rt %v :rn 0) (str-64-uimm :rt %v :rn 1 :imm12 0)) ; ldr x8, [x0, #8]; str x8, [x1]
                ((movz-32 :rd 0 :hw 0 :imm16 0))                                ; mov w0, #0
                ((adrp :rd 0) (bl))                                             ; adrp x0, p; bl f
                ((mrs-tpidrro-el0 :rt 0))))))                                    ; mrs x0, tpidrro_el0

  ;; (label words): llvm-mc's, each planted once; a near miss differs from its pattern in one place
  (defparameter *sia-code*
    '(("vcall" (#xf9400008 #xf9400909 #xd63f0120))
      ("vcall, x10 the slot's base (not the vptr's register)" (#xf9400008 #xf9400949 #xd63f0120))
      ("vcall, other registers, slot 5" (#xf9400263 #xf9401464 #xd63f0080))
      ("strlen" (#xaa0003e1 #x38401422 #x35ffffe2 #xcb000020 #xd1000400 #xd65f03c0))
      ("strlen, a step of 2" (#xaa0003e1 #x38402422 #x35ffffe2 #xcb000020 #xd1000400 #xd65f03c0))
      ("memset" (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #xd65f03c0))
      ("memset, subs x2, x3 (the count not its own)" (#xb4000082 #x38001401 #xf1000462 #x54ffffc1 #xd65f03c0))
      ("memset, other registers" (#xb4000085 #x380014c7 #xf10004a5 #x54ffffc1 #xd65f03c0))
      ("tpidrro" (#xd53bd060 #xd65f03c0))
      ("tpidr_el0 (another register)" (#xd53bd040 #xd65f03c0))))
  (defparameter *sib-code*
    '(("callonly" (#xa9bf7bfd #x910003fd #x97fffffe #xa8c17bfd #xd65f03c0))
      ("copyword" (#xa9bf7bfd #x910003fd #xf9400408 #xf9000028 #xa8c17bfd #xd65f03c0))
      ("zero" (#xa9bf7bfd #x910003fd #x52800000 #xa8c17bfd #xd65f03c0))
      ("adrpcall" (#xa9bf7bfd #x910003fd #x90000000 #x97ffffed #xa8c17bfd #xd65f03c0))
      ("tls" (#xa9bf7bfd #x910003fd #xd53bd060 #xa8c17bfd #xd65f03c0))
      ("zero, a 32-byte frame" (#xa9be7bfd #x910003fd #x52800000 #xa8c27bfd #xd65f03c0))))

  (defparameter *sia-seed* 2718281)
  (defun sia-rand ()
    (setq *sia-seed* (ldb (byte 32 0) (+ (* *sia-seed* 1664525) 1013904223)))
    *sia-seed*)

  (defun sia-segment ()
    "2048 random words, the first set's code at word 64, 256, 448 ..., the second's at word 160, 352, 544 ..."
    (let ((seg (loop repeat 2048 collect (sia-rand))))
      (loop for c in *sia-code* for at from 64 by 192
            do (loop for w in (second c) for k from 0 do (setf (nth (+ at k) seg) w)))
      (loop for c in *sib-code* for at from 160 by 192
            do (loop for w in (second c) for k from 0 do (setf (nth (+ at k) seg) w)))
      seg)))

(declaim (type u64 *sia-reads*))
(defparameter *sia-reads* 0 "the words the scans read")
(defmacro sia-rd (a) `(progn (setq *sia-reads* (+ *sia-reads* 1)) (aref *sia-seg* (floor ,a 4))))

(defmacro sia-define ()
  `(progn
     (declaim (type (simple-array (unsigned-byte 32) (2048)) *sia-seg*))
     (defparameter *sia-seg* (make-array 2048 :element-type '(unsigned-byte 32) :initial-contents ',(sia-segment)))
     (defsigmatch-isa sia sia-rd isa.a64::a64 64 ,@*sia-pats*)
     (defsigmatch-isa sib sia-rd isa.a64::a64 64 ,@*sib-pats*)))

(sia-define)

(defun sia-planted (a)
  "the label of the code planted at byte address A, else nil"
  (let ((k (floor a 4)))
    (flet ((at (first code) (let ((j (- k first)))
                              (and (>= j 0) (= (mod j 192) 0) (< (floor j 192) (length code))
                                   (first (nth (floor j 192) code))))))
      (or (at 64 *sia-code*) (at 160 *sib-code*)))))

(defun sia-insn-name (w)
  "the name of the description's instruction the word W decodes as"
  (let* ((k (isa.a64:a64-decode w))
         (i (find k (isa-insns (find-isa 'isa.a64::a64)) :key #'insn-index)))
    (if i (string-downcase (symbol-name (insn-name i))) "(none)")))

;; the report of one matcher: its patterns' words (VALUE/MASK, then each captured field as %name@lsb:width), the
;; root's shifts, the three scans' hits and words read, and each hit decoded
(defmacro sia-report (name pats names)
  (flet ((sym (fmt) (intern (format nil fmt (symbol-name name)))))
    (let ((scan (sym "~A-SCAN")) (hpat (sym "*~A-HIT-PAT*")) (haddr (sym "*~A-HIT-ADDR*")))
      `(let ((words (mapcar (lambda (p) (sigmatch-insns 'isa.a64::a64 p)) ,pats))
             (pats (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
             (addrs (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
             (n 0))
         (declare (type (unsigned-byte 32) n))
         (loop for p in ,pats for nm in ,names for ws in words
               do (format t "~A:~%" nm)
                  (loop for x in p for w in ws
                        do (format t "  ~(~A~) ~8,'0X/~8,'0X~{ ~A~}~%" (car x) (first w) (second w)
                                   (mapcar (lambda (c) (format nil "%~(~A~)@~D:~D" (symbol-name (first c)) (second c) (third c)))
                                           (third w)))))
         (let ((tree (sigmatch-tree words (loop for i below (length words) collect i) nil)))
           (multiple-value-bind (shifts cap) (sigmatch-shifts words tree)
             (if (eq (first tree) :leaf)
                 (format t "~(~A~): the root reads no word~%" ',name)
                 (format t "~(~A~): the root reads word ~D under ~8,'0X; the shifts: ~{~A~^, ~}~%"
                         ',name (second tree) (third tree)
                         (append (mapcar (lambda (e) (format nil "~8,'0X by ~D" (car e) (cdr e))) shifts)
                                 (list (format nil "any other key by ~D" cap)))))))
         (setq *sia-reads* 0 n (,scan 0 8192 1))
         (dotimes (i n) (setf (aref pats i) (aref ,hpat i) (aref addrs i) (aref ,haddr i)))
         (format t "~(~A~): naive ~D hits, ~D words read for 2048 positions~%" ',name n *sia-reads*)
         (dolist (mode '(2 0))
           (setq *sia-reads* 0)
           (let ((m (,scan 0 8192 mode)) (same 1))
             (declare (type (unsigned-byte 32) m same))
             (unless (= m n) (setq same 0))
             (dotimes (i (min n m))
               (unless (and (= (aref pats i) (aref ,hpat i)) (= (aref addrs i) (aref ,haddr i)))
                 (setq same 0)))
             (format t "~(~A~): ~A ~D hits, ~D words read, ~A~%" ',name
                     (if (= mode 2) "tree at every position" "tree and shifts") m *sia-reads*
                     (if (= same 1) "the same" "DIFFERENT"))))
         (dotimes (i n)
           (let* ((p (aref ,hpat i)) (a (aref ,haddr i))
                  (planted (sia-planted a))
                  (want (mapcar (lambda (x) (string-downcase (symbol-name (car x)))) (nth p ,pats)))
                  (got (loop for k below (length want) collect (sia-insn-name (sia-rd (+ a (* 4 k)))))))
             (format t "  ~A at ~4,'0X (~A): ~{~A~^ ~}, ~A~%" (nth p ,names) a (or planted "random words")
                     got (if (equal got want) "the pattern's instructions" "NOT the pattern's instructions"))))))))

(sia-report sia *sia-pats* *sia-names*)
(sia-report sib *sib-pats* *sib-names*)
