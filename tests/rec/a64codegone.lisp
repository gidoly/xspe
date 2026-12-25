;;;; a64codegone.lisp - A64 recompiler IC IVAU and range-only os-code-gone invalidation tests (#4571).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Lowered to C (tests/rec/tests.cmake) the blocks are real x86-64 code;
;; ECL runs the reference (rec-reference-run), so both agree on:
;;   1. Self-modifying code via DC CVAU / DSB ISH / IC IVAU / DSB ISH / ISB:
;;      in a line of its own (called via BLR) and in the writer's own line
;;      (called via BL and BLR). Matches a64-run bit-for-bit, with zero whole
;;      cache resets; IC IVAU on an uncompiled line drops nothing.
;;   2. Range-only os-code-gone: unmapping +slot+ drops +slot+'s block while
;;      keeping +org+'s block live and *rec-gen* unchanged; unmapping an empty
;;      range drops nothing and does not set *rec-stale*.
;;   3. os-code-gone with size 0 drops every block (full reset).
;;   4. Concurrent translations (rec-making / rec-made): both rec-code-line-gone
;;      and rec-code-range-gone mark overlapping in-flight translations stale.
(in-package :rec)

(defconstant +org+ #x8000000)
(defconstant +slot+ #x8000100)
(defconstant +stop+ 0)
(defconstant +unused+ #x9000000)

;; Assembled with llvm-mc --triple=aarch64:
;;   caller: b +0x100
;;   fn1:    mov w0, #41; ret
;;   fn2:    mov w0, #15; ret
;;   far:    add w0, w0, #0; ret
;;   smc:    self-modifying loop (X29=target, X22=turns, X23=uncompiled line, W20=sum)
(declaim (type (simple-array u32 (1)) *caller*)
         (type (simple-array u32 (2)) *fn1* *fn2* *far*)
         (type (simple-array u32 (27)) *smc*))
(defparameter *caller*
  (make-array 1 :element-type '(unsigned-byte 32) :initial-contents '(#x14000040)))
(defparameter *fn1*
  (make-array 2 :element-type '(unsigned-byte 32) :initial-contents '(#x52800520 #xD65F03C0)))
(defparameter *fn2*
  (make-array 2 :element-type '(unsigned-byte 32) :initial-contents '(#x528001E0 #xD65F03C0)))
(defparameter *far*
  (make-array 2 :element-type '(unsigned-byte 32) :initial-contents '(#x11000000 #xD65F03C0)))
(defparameter *smc*
  (make-array 27 :element-type '(unsigned-byte 32) :initial-contents
    '(#xAA1E03FA #x52800014 #x14000003
      #x11000000 #xD65F03C0
      #x52A22006 #x2A1628C6 #xB90003A6
      #xD50B7B3D #xD5033B9F #xD50B753D #xD5033B9F #xD5033FDF
      #x52800C80 #xD63F03A0 #x0B000294
      #x52807D00 #x97FFFFF2 #x0B000294
      #x52801900 #xD63F03A0 #x0B000294
      #x710006D6 #x54FFFDC1
      #xD50B7537 #xAA1A03FE #xD65F03C0)))

(declaim (type a64 *a* *b*))
(defvar *a* (make-a64))
(defvar *b* (make-a64))

(defmacro write-words (addr arr)
  (let ((a (gensym "A")) (i (gensym "I")))
    `(let ((,a ,addr))
       (declare (type u64 ,a))
       (dotimes (,i (length ,arr))
         (wmem-write 32 (+ ,a (* 4 ,i)) (aref ,arr ,i))))))

(defun reset-cpu (cpu pc)
  (declare (type a64 cpu) (type u64 pc))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
  (setf (aref (a64-x cpu) 30) +stop+
        (a64-nzcv cpu) 0
        (a64-pc cpu) pc
        (a64-npc cpu) 0
        (a64-exc cpu) 0
        (isa.a64::a64-code-gone cpu) 0)
  nil)

(defun same-p (a b)
  (declare (type a64 a b))
  (let ((ok t))
    (dotimes (i 32)
      (unless (= (aref (a64-x a) i) (aref (a64-x b) i))
        (setq ok nil)
        (host-write-string " x") (host-write-dec i) (host-write-string " ")
        (host-write-hex (aref (a64-x a) i) 16) (host-write-string "/")
        (host-write-hex (aref (a64-x b) i) 16)))
    (and ok (= (a64-nzcv a) (a64-nzcv b)) (= (a64-pc a) (a64-pc b)) (= (a64-exc a) (a64-exc b)))))

(defun smc-load ()
  (write-words +org+ *smc*)
  (write-words +slot+ *far*)
  nil)

(defun run-smc (label where)
  (declare (type u64 where))
  (smc-load)
  (reset-cpu *a* +org+)
  (setf (aref (a64-x *a*) 29) where (aref (a64-x *a*) 22) 5 (aref (a64-x *a*) 23) +unused+)
  (a64-run *a* +stop+ 10000)
  (smc-load)
  (rec-reset)
  (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
  (reset-cpu *b* +org+)
  (setf (aref (a64-x *b*) 29) where (aref (a64-x *b*) 22) 5 (aref (a64-x *b*) 23) +unused+)
  (let ((gone *rec-lines-gone*) (resets *rec-gen*))
    (declare (type u64 gone) (type u32 resets))
    (os.horizon.kernel::os-run *b* 10000)
    (host-write-string label)
    (host-write-string ": sum ") (host-write-udec (aref (a64-x *a*) 20))
    (host-write-string ", lines dropped ") (host-write-udec (- *rec-lines-gone* gone))
    (host-write-string ", whole drops ") (host-write-udec (- *rec-gen* resets))
    (host-write-string (if (same-p *a* *b*) " same" " DIFFER"))
    (host-newline)))

(defun run-range-gone ()
  (rec-reset)
  (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
  (write-words +org+ *caller*)
  (write-words +slot+ *fn1*)
  (reset-cpu *b* +org+)
  (os.horizon.kernel::os-run *b* 1000)
  (reset-cpu *b* +org+)
  (os.horizon.kernel::os-run *b* 1000)
  (let ((first-x0 (aref (a64-x *b*) 0)) (g0 *rec-gen*))
    (declare (type u64 first-x0) (type u32 g0))
    ;; Unmapping an empty range must not set *rec-stale* or drop anything
    (os.horizon.kernel::os-code-gone +unused+ #x1000)
    (let ((empty-stale *rec-stale*))
      (declare (type u8 empty-stale))
      ;; Overwrite +slot+ and invalidate only [+slot+, +slot+ + 0x1000): +org+ must stay live
      (write-words +slot+ *fn2*)
      (os.horizon.kernel::os-code-gone +slot+ #x1000)
      (rec-drop-stale)
      (let ((org-kept (if (= (host-rec-tag *rec-tag* (rec-slot +org+)) (+ +org+ 1)) 1 0))
            (slot-gone (if (= (host-rec-tag *rec-tag* (rec-slot +slot+)) (+ +slot+ 1)) 0 1))
            (whole-drops (- *rec-gen* g0)))
        (declare (type u32 org-kept slot-gone whole-drops))
        (reset-cpu *b* +org+)
        (os.horizon.kernel::os-run *b* 1000)
        (host-write-string "range os-code-gone: empty-stale ") (host-write-udec empty-stale)
        (host-write-string ", org-kept ") (host-write-udec org-kept)
        (host-write-string ", slot-gone ") (host-write-udec slot-gone)
        (host-write-string ", whole drops ") (host-write-udec whole-drops)
        (host-write-string ", x0 ") (host-write-udec first-x0)
        (host-write-string " then ") (host-write-udec (aref (a64-x *b*) 0))
        (host-newline))))
  ;; Size 0 drops every block
  (let ((g1 *rec-gen*))
    (declare (type u32 g1))
    (os.horizon.kernel::os-code-gone 0 0)
    (rec-drop-stale)
    (host-write-string "full os-code-gone 0 0: org-kept ")
    (host-write-udec (if (= (host-rec-tag *rec-tag* (rec-slot +org+)) (+ +org+ 1)) 1 0))
    (host-write-string ", whole drops ")
    (host-write-udec (- *rec-gen* g1))
    (host-newline)))

(defun made-while-line (pc ea)
  (declare (type u64 pc ea))
  (let ((place (rec-making pc)))
    (declare (type u64 place))
    (rec-code-line-gone ea)
    (rec-lock)
    (let ((again (rec-made pc place)))
      (host-rec-unlock)
      again)))

(defun made-while-range (pc a size)
  (declare (type u64 pc a size))
  (let ((place (rec-making pc)))
    (declare (type u64 place))
    (rec-code-range-gone a size)
    (rec-lock)
    (let ((again (rec-made pc place)))
      (host-rec-unlock)
      again)))

(defun run-making ()
  (rec-reset)
  (host-write-string "making vs line: own ") (host-write-udec (made-while-line +slot+ +slot+))
  (host-write-string ", far ") (host-write-udec (made-while-line +slot+ +unused+))
  (host-write-string "; vs range: hit ") (host-write-udec (made-while-range +slot+ +slot+ #x1000))
  (host-write-string ", miss ") (host-write-udec (made-while-range +slot+ +unused+ #x1000))
  (host-newline)
  (rec-reset)
  (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (run-smc "a word written in a line of its own" +slot+)
  (run-smc "a word written in the line of its writer" (+ +org+ 12))
  (run-range-gone)
  (run-making))

#-ctil (main)
