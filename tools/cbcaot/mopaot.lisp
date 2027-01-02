;;;; mopaot.lisp - cbcaot_mop: a bitcode image as a static ELF executable of any machine that has a table of operations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   cbcaot_mop --machine=NAME OUT IMAGE     the executable OUT of IMAGE (xcc --native --exe)
;;;;   cbcaot_mop --target=TARGET OUT IMAGE   the same, by the name of xcc's target
;;;;   cbcaot_mop --list                       the machines
;;;;
;;;; One translator and one writer for every machine. What differs is data: the operations (src/rec/mopcomp.lisp:
;;;; *MOP-OPS*, each an encoding with the bits that its constant is spread over) and the DEFMACH of machs.lisp (the
;;;; ELF header's numbers, the system call). No instruction of any machine is written here.
;;;;
;;;; The program keeps the bitcode's 256 registers in memory. Its machine registers are five: T0 T1 T2, for the values
;;;; of one instruction, A, an address, and C, which points into the state. A register of 64 bits is NP pieces of the
;;;; machine's word (W bits), piece 0 the lowest, laid out as the machine lays out a 64-bit integer in memory. Beyond
;;;; the 256 are places for what an instruction puts by (+v-...+).
;;;;
;;;; Control: no instruction but the jump through a register is used. A conditional branch picks one of two addresses
;;;; with a mask. A bitcode address names a function to the program, so the image's code is not in the executable, but
;;;; a table is in its place: at each code word's address, the machine address of its translation, and an indirect
;;;; jump is a load and a jump.
;;;;
;;;; What is long is a subroutine of the translation (shifts by a variable, multiplication, division: XS-HELPERS) or
;;;; the C runtime's __cbcrt_op (floating point, atomics, system calls: tools/xcc/libc/soft/cbcrt.c), which is bitcode of the
;;;; same image. It runs on a second set of registers and its own stack, and may use none of these itself but the
;;;; subroutines. An access is made of bytes, which no machine traps on, but where the stack pointer is the base.
;;;;
;;;; The code is made twice: the first pass finds where everything is, and an address is always as long.

(defpackage :mopaot
  (:use :cl :core))
(in-package :mopaot)

;;; ---- the tables ------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mach-lack (m)
    "why no program is written for machine M: a text, or nil"
    (if (gethash (getf m :mops) core::*mops*)
        (let ((x (core::mach-missing m)))
          (when x (format nil "its instructions gave no ~{~(~A~)~^ ~}~:[~;, and ~D more~]"
                          (if (consp (first x)) (first x) (list (first x))) (rest x) (length (rest x)))))
        "it is declared (tools/cbcaot/machs.lisp), and has no build-time MOP-SOLVE table yet"))
  (defparameter *mach-list* (remove-if #'mach-lack (reverse core::*machs*)))
  (defparameter *mach-lacks* (loop for m in (reverse core::*machs*) for l = (mach-lack m) when l collect (list (getf m :name) l (getf m :targets))))
  (defparameter *err-kinds* '(:negative :flag) "how a system call says that it failed: -errno, or errno and a register that is not 0")
  (defparameter *os-kinds* '(:bare :linux))

  (defun log2-of (n) (1- (integer-length (abs n))))

  (defun mope-record (e)
    "encoding E as bytes: the count of its bytes (2), of its slot's bits (1), the base (8), each bit's place (2), log2
     of its weight (1) and sign (1), the bytes"
    (append (loop for i below 2 collect (ldb (byte 8 (* 8 i)) (length (core::mope-bytes e))))
            (list (length (core::mope-slot e)))
            (loop for i below 8 collect (ldb (byte 8 (* 8 i)) (core::mope-base e)))
            (loop for (b . v) in (core::mope-slot e)
                  append (list (ldb (byte 8 0) b) (ldb (byte 8 8) b) (log2-of v) (if (< v 0) 1 0)))
            (core::mope-bytes e)))

  (defun mach-tables ()
    "-> the pool of records, every machine's places in it"
    (let ((pool nil) (at 0) (seen (make-hash-table :test 'equal)) (dir nil))
      (dolist (m *mach-list*)
        (dolist (e (core::mach-ops m))
          (when (consp e) (error "machine ~S has no operation ~S" (getf m :name) (second e)))
          (let* ((r (mope-record e)) (p (gethash r seen)))
            (unless p
              (setf p at (gethash r seen) at)
              (dolist (b r) (push b pool))
              (incf at (length r)))
            (push p dir))))
      (values (nreverse pool) (nreverse dir))))

  (defparameter *nops* (+ (length core::*mop-ops*) (* 2 3 63)))
  (defun op-number (key)
    "the number of KEY, whose names are of any package"
    (let ((k (mapcar (lambda (x) (if (symbolp x) (intern (symbol-name x) :core) x)) key)))
      (or (position k core::*mop-ops* :test #'equal) (error "no operation ~S" key))))
  (defun mach-width (m) (first (gethash (getf m :mops) core::*mops*))))

(defmacro op (&rest key) "the number of the operation KEY" (op-number key))

(defmacro define-mach-tables ()
  (multiple-value-bind (pool dir) (mach-tables)
    (flet ((u32s (name doc list) `((declaim (type (simple-array u32 (,(length list))) ,name))
                                   (defparameter ,name (make-array ,(length list) :element-type '(unsigned-byte 32) :initial-contents ',list) ,doc))))
      `(progn
         (declaim (type (simple-array u8 (,(length pool))) *pool*))
         (defparameter *pool* (make-array ,(length pool) :element-type '(unsigned-byte 8) :initial-contents ',pool))
         ,@(u32s '*dir* "machine * operations + operation -> its record in *POOL*" dir)
         ,@(u32s '*mach-word* "W" (mapcar #'mach-width *mach-list*))
         ,@(u32s '*mach-be* "1: big-endian" (mapcar (lambda (m) (if (eq (second (gethash (getf m :mops) core::*mops*)) :be) 1 0)) *mach-list*))
         ,@(u32s '*mach-em* "e_machine" (mapcar (lambda (m) (getf m :machine)) *mach-list*))
         ,@(u32s '*mach-flags* "e_flags" (mapcar (lambda (m) (getf m :flags 0)) *mach-list*))
         ,@(u32s '*mach-class* "the ELF class's bits" (mapcar (lambda (m) (getf m :class (mach-width m))) *mach-list*))
         ,@(u32s '*mach-page* "the page" (mapcar (lambda (m) (getf m :page 4096)) *mach-list*))
         ,@(u32s '*mach-err* "*ERR-KINDS*" (mapcar (lambda (m) (position (getf m :err :negative) *err-kinds*)) *mach-list*))
         ,@(u32s '*mach-os* "*OS-KINDS*" (mapcar (lambda (m) (if (getf m :numbers) 1 0)) *mach-list*))
         ,@(u32s '*mach-osabi* "EI_OSABI" (mapcar (lambda (m) (getf m :osabi 0)) *mach-list*))
         ,@(u32s '*mach-far* "1: C does not reach the state" (mapcar (lambda (m) (if (core::mop-c-bias m) 0 1)) *mach-list*))
         ,@(u32s '*mach-bias* "where in the state C points" (mapcar (lambda (m) (or (core::mop-c-bias m) 0)) *mach-list*))
         ,@(u32s '*mach-start* "where argc is from the entry's register; O_CREAT, O_EXCL, O_TRUNC and O_APPEND: 5 a machine"
                 (loop for m in *mach-list*
                       append (cons (ldb (byte 32 0) (getf m :argc 0)) (getf m :open-flags '(#o100 #o200 #o1000 #o2000)))))
         ,@(u32s '*mach-numbers* "the system calls' numbers, 24 a machine"
                 (loop for m in *mach-list*
                       append (let ((n (getf m :numbers))) (append n (make-list (- 24 (length n)) :initial-element #xFFFFFFFF)))))))))
(define-mach-tables)

(defconstant +nops+ #.*nops*)

;;; ---- the tool's memory -------------------------------------------------------------------------

(defconstant +name+ #x00100000 "a command-line argument")
(defconstant +lab+ #x04000000 "for each code word, the place of its translation (4 bytes)")
(defconstant +flg+ #x0C000000 "for each code word: bit 0 a way in, bit 1 the runtime's")
(defconstant +img+ #x10000000 "the image's file")
(defconstant +img-max+ #x10000000)
(defconstant +code+ #x20000000 "the translation")
(defconstant +code-max+ #x50000000)
(defconstant +out+ #x70000000 "the file")
(defconstant +out-max+ #x80000000)

(declaim (type u32 *m* *w* *wb* *np* *be* *far* *bias* *at* *base* *entry* *words* *ncode* *bss* *nsyms* *tls-size* *tls-init*
               *tls-init-size* *state* *tls* *rt-stack* *stack* *text* *bank* *pass* *bad* *known* *known-reg* *sp-ok* *raw* *rt-op* *os-table*)
         (type u64 *known-val*)
         (type (simple-array u32 (32)) *lbl*))
(defparameter *m* 0) (defparameter *w* 0) (defparameter *wb* 0) (defparameter *np* 0) (defparameter *be* 0)
(defparameter *far* 0) (defparameter *bias* 0)
(defparameter *at* 0 "the code's bytes so far")
(defparameter *base* 0) (defparameter *entry* 0) (defparameter *words* 0) (defparameter *ncode* 0) (defparameter *bss* 0)
(defparameter *nsyms* 0) (defparameter *tls-size* 0) (defparameter *tls-init* 0) (defparameter *tls-init-size* 0)
(defparameter *state* 0 "the address of the state: two banks of 4096 bytes")
(defparameter *tls* 0) (defparameter *rt-stack* 0 "its top") (defparameter *stack* 0 "its top")
(defparameter *text* 0 "the code's address")
(defparameter *bank* 0 "the registers in use: 0 the program's, 1 the runtime's")
(defparameter *pass* 0) (defparameter *bad* 0)
(defparameter *known* 0 "1: register *KNOWN-REG* holds *KNOWN-VAL*")
(defparameter *known-reg* 0) (defparameter *known-val* 0)
(defparameter *sp-ok* 0 "1: the stack pointer is always a multiple of 8")
(defparameter *raw* #xFFFFFFFF "the code word of __cbcrt_raw") (defparameter *rt-op* #xFFFFFFFF "of __cbcrt_op")
(defparameter *os-table* 0 "the address of __cbcrt_os")
(defparameter *bare-places* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0)
  "the addresses of __cbcrt_console, __cbcrt_console_n, __cbcrt_status")
(defparameter *lbl* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0) "the places of the subroutines")

;; places of the state after the 256 registers
(defconstant +v-a+ 256) (defconstant +v-b+ 257) (defconstant +v-q+ 258) (defconstant +v-r+ 259)
(defconstant +v-ret+ 260 "where a subroutine goes back to")
(defconstant +v-rtret+ 261 "where the runtime goes back to")
(defconstant +v-addr+ 262) (defconstant +v-n+ 263)
(defconstant +v-insn+ 264 "the instruction that the runtime is to do")
(defconstant +v-t+ 265) (defconstant +v-u+ 266) (defconstant +v-m+ 267) (defconstant +v-s+ 268)
(defconstant +v-args+ 270 "a system call's number and arguments, 7") (defconstant +v-res+ 278 "its result and flag")
(defconstant +v-sp+ 280 "the machine's stack pointer at the entry")
(defconstant +v-back+ 281 "the table word that the runtime returns through")

(defun say (what) (declare (type string what)) (host-write-string what))

(defun fail (what)
  "say WHAT once"
  (declare (type string what))
  (when (= *bad* 0) (say "cbcaot_mop: ") (say what) (host-newline))
  (setq *bad* 1)
  nil)

(defun word-at (a)
  "the little-endian 64-bit word at A of the tool's memory"
  (declare (type u64 a))
  (let ((w 0)) (declare (type u64 w))
    (dotimes (i 8) (setq w (logior w (ash (mem-read 8 (+ a i)) (* 8 i)))))
    w))

;;; ---- encodings --------------------------------------------------------------------------------

(defun put-byte (v)
  (declare (type u8 v))
  (when (= *pass* 1) (mem-write 8 (+ +code+ *at*) v))
  (setq *at* (+ *at* 1))
  (when (>= *at* +code-max+) (fail "the translation is too long") (setq *at* 0))
  nil)

(defun pool-u16 (p) (declare (type u32 p)) (logior (aref *pool* p) (ash (aref *pool* (+ p 1)) 8)))

(defun op-const-p (o v)
  "can operation O have the constant V?"
  (declare (type u32 o) (type u64 v))
  (let* ((p (aref *dir* (+ (* *m* +nops+) o))) (n (aref *pool* (+ p 2))) (r v) (mask (if (= *w* 64) #xFFFFFFFFFFFFFFFF #xFFFFFFFF)))
    (declare (type u32 p n) (type u64 r mask))
    (let ((b 0)) (declare (type u64 b))
      (dotimes (i 8) (setq b (logior b (ash (aref *pool* (+ p 3 i)) (* 8 i)))))
      (setq r (logand mask (- r b))))
    (dotimes (k *w* (if (= r 0) 1 0))
      (when (= r 0) (return 1))
      (when (= (logand (ash r (- k)) 1) 1)
        (let ((best n)) (declare (type u32 best))
          (dotimes (i n)
            (let ((s (+ p 11 (* 4 i)))) (declare (type u32 s))
              (when (and (= (aref *pool* (+ s 2)) k) (or (= best n) (= (aref *pool* (+ s 3)) 0))) (setq best i))))
          (when (= best n) (return 0))
          (if (= (aref *pool* (+ p 14 (* 4 best))) 0)
              (setq r (logand mask (- r (ash 1 k))))
              (setq r (logand mask (+ r (ash 1 k))))))))))

(defmacro say-op-name (o)
  "the name of operation O"
  `(cond ,@(loop for k in core::*mop-ops* for i from 0
                 collect `((= ,o ,i) (say ,(format nil "~{~(~A~)~^ ~}" (if (consp k) k (list k))))))
         (t (say "a shift"))))

(defun unfit (o v)
  "operation O has no bits for the constant V: the machine's table is at fault, or the place this one was asked for"
  (declare (type u32 o) (type u64 v))
  (when (= *bad* 0)
    (say "cbcaot_mop: the constant ") (host-write-hex v 16) (say "h does not fit the operation ") (say-op-name o) (host-newline))
  (setq *bad* 1)
  nil)

(defun op-put (o v)
  "operation O with the constant V: the encoding's bytes, the bits flipped that add up to V"
  (declare (type u32 o) (type u64 v))
  (let* ((p (aref *dir* (+ (* *m* +nops+) o))) (len (pool-u16 p)) (n (aref *pool* (+ p 2))) (start *at*) (r v)
         (mask (if (= *w* 64) #xFFFFFFFFFFFFFFFF #xFFFFFFFF)))
    (declare (type u32 p len n start) (type u64 r mask))
    (dotimes (i len) (put-byte (aref *pool* (+ p 11 (* 4 n) i))))
    (when (and (> n 0) (= *pass* 1))
      (let ((b 0)) (declare (type u64 b))
        (dotimes (i 8) (setq b (logior b (ash (aref *pool* (+ p 3 i)) (* 8 i)))))
        (setq r (logand mask (- r b))))
      (dotimes (k *w*)
        (when (= r 0) (return))
        (when (= (logand (ash r (- k)) 1) 1)
          (let ((best n)) (declare (type u32 best))
            (dotimes (i n)
              (let ((s (+ p 11 (* 4 i)))) (declare (type u32 s))
                (when (and (= (aref *pool* (+ s 2)) k) (or (= best n) (= (aref *pool* (+ s 3)) 0))) (setq best i))))
            (when (= best n) (unfit o v) (return))
            (let* ((s (+ p 11 (* 4 best))) (bit (pool-u16 s)) (a (+ +code+ start (ash bit -3))))
              (declare (type u32 s bit) (type u64 a))
              (mem-write 8 a (logxor (mem-read 8 a) (ash 1 (logand bit 7))))
              (if (= (aref *pool* (+ s 3)) 0)
                  (setq r (logand mask (- r (ash 1 k))))
                  (setq r (logand mask (+ r (ash 1 k)))))))))
      (when (/= r 0) (unfit o v))))
  nil)

(defmacro alu (o d s) "operation O (a name) on T registers D and S (constants)"
  `(op-put (op ,o ,(nth d '(t0 t1 t2)) ,(nth s '(t0 t1 t2))) 0))

(defun con (d v)
  "T register D = V (its low W bits)"
  (declare (type u32 d) (type u64 v))
  (let ((v (if (= *w* 32) (ldb (byte 32 0) v) v))) (declare (type u64 v))
    (cond ((= (op-const-p (+ (op li t0) d) v) 1) (op-put (+ (op li t0) d) v))
          ((= (op-const-p (+ (op lif t0) d) v) 1) (op-put (+ (op lif t0) d) v))
          (t ;; 31 bits, 31 and 2, by T2
           (when (= d 2) (fail "a constant of 64 bits in T2"))
           (op-put (+ (op lif t0) d) (ldb (byte 31 33) v)) (shift 0 d 31)
           (op-put (op lif t2) (ldb (byte 31 2) v)) (if (= d 0) (alu or 0 2) (alu or 1 2)) (shift 0 d 2)
           (op-put (op lif t2) (ldb (byte 2 0) v)) (if (= d 0) (alu or 0 2) (alu or 1 2)))))
  nil)

(defun con-address (d v)
  "T register D = the address V, in as many bytes for any V"
  (declare (type u32 d) (type u64 v))
  (op-put (+ (op lif t0) d) (ldb (byte 31 0) v)))

(defun shift (right d k)
  "T register D shifted by K below W, right (RIGHT 1, zeros in) or left"
  (declare (type u32 right d k))
  (when (/= k 0)
    (op-put (+ #.(length core::*mop-ops*) (* 63 (+ (* 3 right) d)) (- k 1)) 0))
  nil)

(defun place (v k)
  "the bytes from the bank's start to piece K of register V"
  (declare (type u32 v k))
  (+ (* 8 v) (if (= *be* 1) (- 8 (* (+ k 1) *wb*)) (* k *wb*))))

(defun state-op (o v k)
  "O, a load or a store at C, with the place of piece K of V"
  (declare (type u32 o v k))
  (if (= *far* 1)
      (op-put o (+ *state* (* 4096 *bank*) (place v k)))
      (op-put o (wrap 64 (- (place v k) *bias*)))))

;; T register D (3: A) = piece K of V; and back. Where C does not reach, A is used for it
(defun ldr (d v k) (declare (type u32 d v k)) (state-op (+ (op ldc t0) d) v k))
(defun str (d v k) (declare (type u32 d v k)) (state-op (+ (op stc t0) d) v k))

(defun zero-above (v)
  "the upper pieces of V are 0"
  (declare (type u32 v))
  (when (= *np* 2) (con 0 0) (str 0 v 1)))

(defun point-c (bank)
  "C at BANK's registers. Where C does not reach them nothing uses it, and its constant may take T0, a system call's result"
  (declare (type u32 bank))
  (setq *bank* bank)
  (when (= *far* 0) (op-put (op lif c) (+ *state* (* 4096 bank) *bias*))))

(defun go-to (place)
  "to PLACE of the code"
  (declare (type u32 place))
  (con-address 0 (+ *text* place))
  (op-put (op jr t0) 0))

(defun forget () (setq *known* 0) nil)

;;; ---- arithmetic on the registers ----------------------------------------------------------------

(defun low-bits (d w)
  "the low W bits of T register D"
  (declare (type u32 d w))
  (when (< w *w*) (shift 0 d (- *w* w)) (shift 1 d (- *w* w)))
  nil)

(defun put-low (w rd)
  "RD = the low W bits (at most the machine's word) of T0"
  (declare (type u32 w rd))
  (low-bits 0 w) (str 0 rd 0) (zero-above rd))

(defun compare-bit (signed)
  "T0 = 1 where T0 < T1, else 0, of T2 = T0 - T1 (less a borrow): the top bit of d ^ ((x ^ y) & (d ^ y)), and for signed
   numbers of d ^ ((x ^ y) & (d ^ x)) [HD13] 2-12"
  (declare (type u32 signed))
  (if (= signed 1)
      (progn (alu xor 1 0) (alu xor 0 2) (alu and 0 1) (alu xor 0 2))
      (progn (alu xor 0 1) (alu xor 1 2) (alu and 0 1) (alu xor 0 2)))
  (shift 1 0 (- *w* 1)))

(defun x-bits (o w rd ra rb)
  "AND 0, OR 1, exclusive OR 2"
  (declare (type u32 o w rd ra rb))
  (let ((n (if (> w *w*) *np* 1))) (declare (type u32 n))
    (dotimes (k n)
      (ldr 0 ra k) (ldr 1 rb k)
      (case o
        (0 (alu and 0 1))
        (1 (alu or 0 1))
        (t (alu xor 0 1)))
      (when (= n 1) (low-bits 0 w))
      (str 0 rd k))
    (when (= n 1) (zero-above rd))))

(defun add-carry (rd)
  "T1 = T0 + T1 to RD's low piece, T0 = the carry"
  (declare (type u32 rd))
  (alu add 1 0) (str 1 rd 0)
  ;; the sum is less than a term: of T1 < T0
  (alu mov 2 1) (alu sub 2 0) (alu xor 0 1) (alu xor 1 2)
  ;; now T0 = x ^ y and T1 = x ^ d; COMPARE-BIT wants y ^ d = (x ^ y) ^ (x ^ d)
  (alu xor 1 0) (alu and 0 1) (alu xor 0 2) (shift 1 0 (- *w* 1)))

(defun x-add (w rd ra rb)
  (declare (type u32 w rd ra rb))
  (ldr 0 ra 0) (ldr 1 rb 0)
  (cond ((<= w *w*) (alu add 0 1) (put-low w rd))
        (t (add-carry rd)
           (ldr 1 ra 1) (alu add 0 1) (ldr 1 rb 1) (alu add 0 1) (str 0 rd 1))))

(defun x-add-const (rd ra v)
  "RD = RA + V, 64 bits"
  (declare (type u32 rd ra) (type u64 v))
  (ldr 0 ra 0)
  (cond ((= *np* 1) (if (= (op-const-p (op addi t0) v) 1) (op-put (op addi t0) v) (progn (con 1 v) (alu add 0 1))) (str 0 rd 0))
        (t (con 1 v) (add-carry rd)
           (ldr 1 ra 1) (alu add 0 1) (con 1 (ash v -32)) (alu add 0 1) (str 0 rd 1))))

(defun x-sub (w rd ra rb)
  (declare (type u32 w rd ra rb))
  (ldr 0 ra 0) (ldr 1 rb 0)
  (cond ((<= w *w*) (alu sub 0 1) (put-low w rd))
        (t (alu mov 2 0) (alu sub 2 1) (str 2 rd 0) (compare-bit 0)
           (ldr 1 ra 1) (alu sub 1 0) (ldr 0 rb 1) (alu sub 1 0) (str 1 rd 1))))

(defun put-bit (rd) "RD = T0" (declare (type u32 rd)) (str 0 rd 0) (zero-above rd))

(defun x-less (signed w ra rb)
  "T0 = 1 where RA < RB, else 0"
  (declare (type u32 signed w ra rb))
  (ldr 0 ra 0) (ldr 1 rb 0)
  (cond ((<= w *w*)
         (shift 0 0 (- *w* w)) (shift 0 1 (- *w* w))
         (alu mov 2 0) (alu sub 2 1) (compare-bit signed))
        (t (alu mov 2 0) (alu sub 2 1) (compare-bit 0)
           (ldr 2 ra 1) (alu sub 2 0) (ldr 1 rb 1) (alu sub 2 1) (ldr 0 ra 1)
           (compare-bit signed))))

(defun flip-bit () "T0 = 1 - T0, of 0 or 1" (con 1 1) (alu xor 0 1))

(defun not-zero () "T0 = 1 where T0 is not 0" (con 1 0) (alu sub 1 0) (alu or 0 1) (shift 1 0 (- *w* 1)))

(defun x-differ (w ra rb)
  "T0 = 1 where RA and RB differ"
  (declare (type u32 w ra rb))
  (when (> w *w*)
    (ldr 0 ra 1) (ldr 1 rb 1) (alu xor 0 1) (alu mov 2 0))
  (ldr 0 ra 0) (ldr 1 rb 0) (alu xor 0 1)
  (if (> w *w*) (alu or 0 2) (shift 0 0 (- *w* w)))
  (not-zero))

(defun sign-from (bit)
  "T0's bit BIT, its highest, is its sign"
  (declare (type u32 bit))
  (when (< bit (- *w* 1)) (con 1 (ash 1 bit)) (alu xor 0 1) (alu sub 0 1))
  nil)

(defun x-extend (signed w rd ra)
  (declare (type u32 signed w rd ra))
  (cond ((> w *w*) (dotimes (k *np*) (ldr 0 ra k) (str 0 rd k)))
        ((= signed 0) (ldr 0 ra 0) (put-low w rd))
        (t (ldr 0 ra 0)
           (when (< w *w*) (low-bits 0 w) (sign-from (- w 1)))
           (str 0 rd 0)
           (when (= *np* 2) (shift 1 0 (- *w* 1)) (con 1 0) (alu sub 1 0) (str 1 rd 1)))))

(defun x-const (rd v)
  (declare (type u32 rd) (type u64 v))
  (con 0 v) (str 0 rd 0)
  (when (= *np* 2) (con 0 (ash v -32)) (str 0 rd 1)))

(defun shifted-right-signed (k)
  "T0 >> K, the sign in"
  (declare (type u32 k))
  (shift 1 0 k) (sign-from (- *w* 1 k)))

(defun x-shift (o w rd ra n)
  "RD = RA shifted by the constant N: left 0, right 1, right with the sign 2"
  (declare (type u32 o w rd ra n))
  (cond ((<= w *w*)
         (ldr 0 ra 0)
         (case o
           (0
             (shift 0 0 n)
             (put-low w rd))
           (1
             (low-bits 0 w)
             (shift 1 0 n)
             (put-low w rd))
           (t
             (shift 0 0 (- *w* w))
             (if (= (+ n (- *w* w)) 0) nil (shifted-right-signed (+ n (- *w* w))))
             (put-low w rd))))
        ((= n 0) (x-extend 0 64 rd ra))
        ((= o 0)
         (cond ((>= n 32) (ldr 0 ra 0) (shift 0 0 (- n 32)) (str 0 rd 1) (con 0 0) (str 0 rd 0))
               (t (ldr 0 ra 1) (shift 0 0 n) (ldr 1 ra 0) (alu mov 2 1) (shift 1 1 (- 32 n)) (alu or 0 1)
                  (str 0 rd 1) (shift 0 2 n) (str 2 rd 0))))
        (t
         (ldr 0 ra 1)
         (cond ((>= n 32)
                (if (= o 1) (shift 1 0 (- n 32)) (when (> n 32) (shifted-right-signed (- n 32))))
                (str 0 rd 0)
                (if (= o 1) (con 0 0) (progn (shift 1 0 31) (con 1 0) (alu sub 1 0) (alu mov 0 1)))
                (str 0 rd 1))
               (t (alu mov 2 0) (shift 0 2 (- 32 n)) (ldr 1 ra 0) (shift 1 1 n) (alu or 2 1) (str 2 rd 0)
                  (if (= o 1) (shift 1 0 n) (shifted-right-signed n))
                  (str 0 rd 1))))))

(defun x-mask (rd ra bit)
  "RD = all ones where bit BIT of RA's low piece is 1, else 0"
  (declare (type u32 rd ra bit))
  (ldr 0 ra 0) (shift 0 0 (- *w* 1 bit)) (shift 1 0 (- *w* 1)) (con 1 0) (alu sub 1 0)
  (dotimes (k *np*) (str 1 rd k)))

;;; ---- jumps ------------------------------------------------------------------------------------

(defun any-bit (ra)
  "T0 = 1 where RA is not 0"
  (declare (type u32 ra))
  (ldr 0 ra 0)
  (when (= *np* 2) (ldr 1 ra 1) (alu or 0 1))
  (not-zero))

(defun pick (yes no)
  "to the place YES where T0 is 1, to NO where it is 0"
  (declare (type u32 yes no))
  (let ((y (+ *text* yes)) (n (+ *text* no))) (declare (type u32 y n))
    (con 1 0) (alu sub 1 0)
    (con-address 0 (logxor y n)) (alu and 0 1)
    (con-address 1 n) (alu xor 0 1)
    (op-put (op jr t0) 0)))

(defun call-helper (h back)
  "subroutine H of the bank, which goes on at the place BACK"
  (declare (type u32 h back))
  (con-address 0 (+ *text* back)) (str 0 +v-ret+ 0)
  (go-to (aref *lbl* (+ (* 8 *bank*) h))))

(defmacro with-helper (h) "subroutine H, then on"
  ;; the place after the jump: its length is the same for any address, so the first pass's is right in the second
  `(let ((slot (next-slot))) (declare (type u64 slot))
     (call-helper ,h (mem-read 32 slot))
     (mem-write 32 slot *at*)))

;; the places after the calls of subroutines, in order
(defconstant +backs+ #x01000000)
(declaim (type u32 *nbacks*))
(defparameter *nbacks* 0)
(defun next-slot () (let ((a (+ +backs+ (* 4 *nbacks*)))) (declare (type u64 a))
                      (setq *nbacks* (+ *nbacks* 1))
                      (when (> *nbacks* 12000000) (fail "too many calls of subroutines"))
                      a))

(defconstant +h-shl+ 0) (defconstant +h-shr+ 1) (defconstant +h-sar+ 2) (defconstant +h-mul+ 3) (defconstant +h-div+ 4)

(defun leave-helper () (ldr 0 +v-ret+ 0) (op-put (op jr t0) 0))

(defun xs-helpers (bank)
  "the subroutines of BANK. v-a and v-b are their arguments"
  (declare (type u32 bank))
  (setq *bank* bank)
  ;; v-a shifted by v-b (0 to 63): by each power of two in it
  (dotimes (o 3)
    (setf (aref *lbl* (+ (* 8 bank) o)) *at*)
    (dotimes (j 6)
      (x-mask +v-m+ +v-b+ j)
      (x-shift o 64 +v-t+ +v-a+ (ash 1 j))
      (x-bits 2 64 +v-t+ +v-t+ +v-a+) (x-bits 0 64 +v-t+ +v-t+ +v-m+) (x-bits 2 64 +v-a+ +v-a+ +v-t+))
    (leave-helper))
  ;; v-r = v-a * v-b: a term for each bit of v-b, until it is 0
  (setf (aref *lbl* (+ (* 8 bank) +h-mul+)) *at*)
  (x-const +v-r+ 0)
  (let ((top *at*) (slot (next-slot))) (declare (type u32 top) (type u64 slot))
    (x-mask +v-m+ +v-b+ 0) (x-bits 0 64 +v-t+ +v-a+ +v-m+) (x-add 64 +v-r+ +v-r+ +v-t+)
    (x-shift 0 64 +v-a+ +v-a+ 1) (x-shift 1 64 +v-b+ +v-b+ 1)
    (any-bit +v-b+) (pick top (mem-read 32 slot))
    (mem-write 32 slot *at*))
  (leave-helper)
  ;; v-q, v-r = v-a / v-b, the remainder: a bit of the quotient at a time (restoring division)
  (setf (aref *lbl* (+ (* 8 bank) +h-div+)) *at*)
  (x-const +v-r+ 0) (x-const +v-q+ 0) (x-const +v-n+ 64)
  (let ((top *at*) (slot (next-slot))) (declare (type u32 top) (type u64 slot))
    (x-shift 0 64 +v-r+ +v-r+ 1) (x-shift 1 64 +v-t+ +v-a+ 63) (x-bits 1 64 +v-r+ +v-r+ +v-t+)
    (x-shift 0 64 +v-a+ +v-a+ 1) (x-shift 0 64 +v-q+ +v-q+ 1)
    ;; v-r has 64 bits, and its next is never lost: it is less than the divisor before the shift, so where the top
    ;; bit would go out, v-u holds it
    (x-less 0 64 +v-r+ +v-b+) (flip-bit) (str 0 +v-u+ 0) (zero-above +v-u+)
    (x-bits 1 64 +v-u+ +v-u+ +v-s+)
    (x-bits 1 64 +v-q+ +v-q+ +v-u+)
    (x-mask +v-m+ +v-u+ 0) (x-bits 0 64 +v-t+ +v-b+ +v-m+) (x-sub 64 +v-r+ +v-r+ +v-t+)
    (x-shift 1 64 +v-s+ +v-r+ 63)
    (x-add-const +v-n+ +v-n+ #xFFFFFFFFFFFFFFFF)
    (any-bit +v-n+) (pick top (mem-read 32 slot))
    (mem-write 32 slot *at*))
  (x-const +v-s+ 0)
  (leave-helper))

(defun x-shift-by (o w rd ra rb)
  (declare (type u32 o w rd ra rb))
  (if (and (= *known* 1) (= *known-reg* rb))
      (x-shift o w rd ra (ldb (byte 6 0) (logand *known-val* (- w 1))))
      (progn
        (x-extend (if (= o 2) 1 0) w +v-a+ ra)
        (ldr 0 rb 0) (shift 0 0 (- *w* (case w
                                         (8 3)
                                         (16 4)
                                         (32 5)
                                         (t 6))))
        (shift 1 0 (- *w* (case w
                            (8 3)
                            (16 4)
                            (32 5)
                            (t 6))))
        (str 0 +v-b+ 0) (zero-above +v-b+)
        (case o
          (0 (with-helper +h-shl+))
          (1 (with-helper +h-shr+))
          (t (with-helper +h-sar+)))
        (x-extend 0 w rd +v-a+))))

(defun x-mul (w rd ra rb)
  (declare (type u32 w rd ra rb))
  (x-extend 0 w +v-a+ ra) (x-extend 0 w +v-b+ rb)
  (with-helper +h-mul+)
  (x-extend 0 w rd +v-r+))

(defun x-negate-if (v m)
  "V = -V where the mask M is all ones: (V ^ M) - M"
  (declare (type u32 v m))
  (x-bits 2 64 v v m) (x-sub 64 v v m))

(defun run-op (w pc)
  "bitcode instruction W at PC by the runtime"
  (declare (type u64 w pc))
  (declare (ignorable pc))
  (when (= *bank* 1) (fail "the runtime uses an operation that it is there for"))
  (when (= *rt-op* #xFFFFFFFF) (fail "the image has no __cbcrt_op (tools/xcc/libc/soft/cbcrt.c)"))
  (x-const +v-insn+ w)
  (let ((slot (next-slot))) (declare (type u64 slot))
    (con-address 0 (+ *text* (mem-read 32 slot))) (str 0 +v-rtret+ 0)
    (go-to (aref *lbl* 16))
    (mem-write 32 slot *at*)))

(defun x-divide (o w rd ra rb insn pc)
  "O: 0 divu 1 divs 2 remu 3 rems"
  (declare (type u32 o w rd ra rb) (type u64 insn pc))
  (let ((signed (logand o 1)) (slot (next-slot)) (go (next-slot))) (declare (type u32 signed) (type u64 slot go))
    ;; by 0: the runtime stops the program
    (x-extend signed w +v-b+ rb) (any-bit +v-b+) (pick (mem-read 32 go) (mem-read 32 slot))
    (mem-write 32 slot *at*)
    (if (= *bank* 0) (run-op insn pc) (go-to *at*))
    (mem-write 32 go *at*)
    (x-extend signed w +v-a+ ra)
    (when (= signed 1)
      ;; the signs: in the program's own registers' place, for the subroutine uses the others
      (ldr 0 +v-a+ (- *np* 1)) (shift 1 0 (- *w* 1)) (con 1 0) (alu sub 1 0) (dotimes (k *np*) (str 1 (+ +v-args+ 0) k))
      (ldr 0 +v-b+ (- *np* 1)) (shift 1 0 (- *w* 1)) (con 1 0) (alu sub 1 0) (dotimes (k *np*) (str 1 (+ +v-args+ 1) k))
      (x-negate-if +v-a+ (+ +v-args+ 0)) (x-negate-if +v-b+ (+ +v-args+ 1)))
    (with-helper +h-div+)
    (when (= signed 1)
      (x-negate-if +v-r+ (+ +v-args+ 0))
      (x-bits 2 64 (+ +v-args+ 1) (+ +v-args+ 1) (+ +v-args+ 0))
      (x-negate-if +v-q+ (+ +v-args+ 1)))
    (x-extend 0 w rd (if (< o 2) +v-q+ +v-r+))))

;;; ---- memory -----------------------------------------------------------------------------------

(defun step-a (v)
  "A = A + V, in as many equal steps, and one for the rest, as the machine's constants need (FR has 4 bits and a sign,
   Am29000 one instruction for up and one for down)"
  (declare (type u64 v))
  (let* ((neg (ldb (byte 1 63) v)) (left (if (= neg 1) (wrap 64 (- 0 v)) v)) (size left) (o (op addi a)))
    (declare (type u64 neg left size) (type u32 o))
    (loop (let ((c (if (= neg 1) (wrap 64 (- 0 size)) size))) (declare (type u64 c))
            (when (= (op-const-p (op addi a) c) 1) (return))
            (when (= (op-const-p (op subi a) c) 1) (setq o (op subi a)) (return))
            (when (<= size 1) (return)))
          (setq size (ash size -1)))
    (loop (when (= left 0) (return))
          (when (< left size) (setq size left))
          (op-put o (if (= neg 1) (wrap 64 (- 0 size)) size))
          (setq left (- left size)))))

(defun at-offset (o i)
  "O, an access at [A], at [A + I]"
  (declare (type u32 o i))
  (cond ((= (op-const-p o i) 1) (op-put o i))
        (t (step-a i) (op-put o 0) (step-a (wrap 64 (- 0 i))))))

(defun x-address (ra v)
  "A = RA + V"
  (declare (type u32 ra) (type u64 v))
  (ldr 0 ra 0)
  (when (/= v 0) (if (= (op-const-p (op addi t0) v) 1) (op-put (op addi t0) v) (progn (con 1 v) (alu add 0 1))))
  (when (= *far* 1) (str 0 +v-addr+ 0))
  (op-put (op mov a t0) 0))

(defun again-a () "A as X-ADDRESS made it, after a use of the state" (when (= *far* 1) (ldr 3 +v-addr+ 0)) nil)

(defun byte-place (i n) "the place of byte I (0 the lowest) of N" (declare (type u32 i n)) (if (= *be* 1) (- n 1 i) i))

(defun whole-p (w ra v)
  "is the access of W bits at RA + V one of whole machine words, at a multiple of its size?"
  (declare (type u32 w ra) (type u64 v))
  (and (= ra 255) (= *sp-ok* 1) (>= w *w*) (= (logand v (- *wb* 1)) 0)))

(defun x-load (w rd ra v)
  (declare (type u32 w rd ra) (type u64 v))
  (let ((n (floor w 8)) (whole (whole-p w ra v))) (declare (type u32 n))
    (x-address ra v)
    (dotimes (k (if (> w *w*) 2 1))
      (when (> k 0) (again-a))
      (if whole
          (at-offset (op ld t0 a) (if (> w *w*) (place 0 k) 0))
          (let ((m (if (> n *wb*) *wb* n))) (declare (type u32 m))
            (dotimes (j m)
              (let ((i (+ (* k *wb*) (- m 1 j)))) (declare (type u32 i))
                (if (= j 0)
                    (at-offset (op ldb t0 a) (byte-place i n))
                    (progn (shift 0 0 8) (at-offset (op ldb t1 a) (byte-place i n)) (alu or 0 1)))))))
      ;; RD may be the base, whose address is in A (or put by) already
      (str 0 rd k))
    (when (<= w *w*) (zero-above rd))))

(defun x-store (w rb ra v)
  (declare (type u32 w rb ra) (type u64 v))
  (let ((n (floor w 8)) (whole (whole-p w ra v))) (declare (type u32 n))
    (x-address ra v)
    (dotimes (k (if (> w *w*) 2 1))
      (ldr 0 rb k) (again-a)
      (if whole
          (at-offset (op st t0 a) (if (> w *w*) (place 0 k) 0))
          (let ((m (if (> n *wb*) *wb* n))) (declare (type u32 m))
            (dotimes (j m)
              (when (> j 0) (shift 1 0 8))
              (at-offset (op stb t0 a) (byte-place (+ (* k *wb*) j) n))))))))

;;; ---- the instructions --------------------------------------------------------------------------

(defun place-of (pc)
  "the place of the translation of the word at PC"
  (declare (type u64 pc))
  (if (and (>= pc *base*) (< pc (+ *base* (* 8 *ncode*))))
      (mem-read 32 (+ +lab+ (* 4 (floor (- pc *base*) 8))))
      (progn (fail "a branch leaves the image's code") 0)))

(defun through-table (ra link pc)
  "to the word whose address RA holds"
  (declare (type u32 ra link) (type u64 pc))
  (x-address ra 0)
  (when (= link 1) (x-const 254 (+ pc 8)))
  (again-a)
  (op-put (op ld t0 a) 0)
  (op-put (op jr t0) 0))

(defun raw-call ()
  "__cbcrt_raw (args): the system call whose number and arguments are args[0] to args[6]; its result and its flag to
   args[0] and args[1]"
  (x-address 0 0)
  (dotimes (j 7)
    (when (> j 0) (again-a))
    (at-offset (op ld t0 a) (+ (* 8 j) (place 0 0)))
    (str 0 (+ +v-args+ j) 0))
  (dotimes (j 7) (state-op (+ (op ldx 0) j) (+ +v-args+ j) 0))
  (op-put (op trap) 0)
  (point-c *bank*)
  (dotimes (j 2) (state-op (+ (op stx 0) j) (+ +v-res+ j) 0))
  (dotimes (j 2)
    (x-address 0 0)
    (ldr 0 (+ +v-res+ j) 0) (again-a)
    (at-offset (op st t0 a) (+ (* 8 j) (place 0 0))))
  (through-table 254 0 0))

(defun translate (w pc)
  "bitcode instruction W at PC"
  (declare (type u64 w pc))
  (let* ((o (ldb (byte 8 56) w)) (wc (ldb (byte 4 52) w)) (width (ash 8 (logand wc 3)))
         (rd (ldb (byte 8 32) w)) (ra (ldb (byte 8 16) w)) (rb (ldb (byte 8 0) w))
         (imm (wrap 64 (sext 32 (ldb (byte 32 0) w)))) (imm16 (wrap 64 (sext 16 (ldb (byte 16 0) w)))))
    (declare (type u32 o wc width rd ra rb) (type u64 imm imm16))
    (case o
      (#x01 (x-add width rd ra rb))
      (#x02 (x-sub width rd ra rb))
      (#x03 (x-mul width rd ra rb))
      ((#x04 #x05 #x06 #x07) (x-divide (- o 4) width rd ra rb w pc))
      ((#x08 #x09 #x0A) (x-bits (- o 8) width rd ra rb))
      ((#x0B #x0C #x0D) (x-shift-by (- o #x0B) width rd ra rb))
      (#x10 (x-differ width ra rb) (flip-bit) (put-bit rd))
      (#x11 (x-differ width ra rb) (put-bit rd))
      (#x12 (x-less 0 width ra rb) (put-bit rd))
      (#x13 (x-less 1 width ra rb) (put-bit rd))
      (#x14 (x-less 0 width rb ra) (flip-bit) (put-bit rd))
      (#x15 (x-less 1 width rb ra) (flip-bit) (put-bit rd))
      (#x18 (x-extend 0 width rd ra))
      (#x19 (x-extend 1 width rd ra))
      (#x1A (x-const rd imm))
      (#x1B (if (= *np* 2)
                (progn (con 0 (ldb (byte 32 0) w)) (str 0 rd 1))
                (progn (ldr 0 rd 0) (low-bits 0 32) (str 0 +v-t+ 0) (con 0 (ash (ldb (byte 32 0) w) 32)) (ldr 1 +v-t+ 0) (alu or 0 1) (str 0 rd 0))))
      (#x1C (x-add-const rd ra imm16))
      (#x20 (x-load width rd ra imm16))
      (#x21 (x-store width rb ra (wrap 64 (sext 16 (ldb (byte 16 32) w)))))
      (#x30 (go-to (place-of (wrap 64 (+ pc imm)))))
      (#x38 (go-to (place-of (wrap 64 (+ pc imm)))))
      (#x31 (branch-if rd 1 (wrap 64 (+ pc (branch-offset w))) (+ pc 8)))
      (#x32 (branch-if rd 0 (wrap 64 (+ pc (branch-offset w))) (+ pc 8)))
      (#x33 (x-const 254 (+ pc 8)) (go-to (place-of (wrap 64 (+ pc imm)))))
      (#x34 (through-table ra 1 pc))
      (#x35 (through-table ra 0 pc))
      (#x37 (fail "the image calls a function of its host (hcall)"))
      (t (run-op w pc)))
    ;; what the next instruction may know: the constant that this one loaded
    (cond ((= o #x1A) (setq *known* 1 *known-reg* rd *known-val* imm))
          (t (forget))))
  nil)

(defun branch-if (ra want yes no)
  (declare (type u32 ra want) (type u64 yes no))
  (any-bit ra)
  (if (= want 1) (pick (place-of yes) (place-of no)) (pick (place-of no) (place-of yes))))

;;; ---- the program --------------------------------------------------------------------------------

(defun flag (i) (declare (type u32 i)) (mem-read 8 (+ +flg+ i)))
(defun set-flag (pc v)
  (declare (type u64 pc) (type u8 v))
  (when (and (>= pc *base*) (< pc (+ *base* (* 8 *ncode*))) (= (logand pc 7) (logand *base* 7)))
    (let ((a (+ +flg+ (floor (- pc *base*) 8)))) (declare (type u64 a))
      (mem-write 8 a (logior (mem-read 8 a) v))))
  nil)

(defun code-word (i) (declare (type u32 i)) (word-at (+ +img+ 112 (* 8 i))))

(defun branch-offset (w)
  "the offset of bnz and bz: imm"
  (declare (type u64 w))
  (wrap 64 (sext 32 (ldb (byte 32 0) w))))

(defun emit-program ()
  "the code: the entry, the ways into and out of the runtime, the subroutines, each word"
  (setq *at* 0 *nbacks* 0)
  (point-c 0)
  (state-op (op stx 2) +v-sp+ 0)
  (go-to (place-of *entry*))
  ;; the runtime's result is in the program's registers: back
  (setf (aref *lbl* 17) *at*)
  (point-c 0)
  (ldr 0 +v-rtret+ 0) (op-put (op jr t0) 0)
  ;; __cbcrt_op (registers, instruction, stack at the entry) on its own registers. Its return address names the table word v-back
  (setf (aref *lbl* 16) *at*)
  (when (/= *rt-op* #xFFFFFFFF)
    (point-c 1)
    (x-const 0 *state*) (x-const 1 (+ *state* (* 8 +v-insn+))) (x-const 2 (+ *state* (* 8 +v-sp+)))
    (x-const 252 *tls*) (x-const 255 *rt-stack*) (x-const 254 (+ *state* 4096 (* 8 +v-back+)))
    (go-to (mem-read 32 (+ +lab+ (* 4 *rt-op*)))))
  (xs-helpers 0)
  (xs-helpers 1)
  (dotimes (i *ncode*)
    (let ((f (flag i))) (declare (type u8 f))
      (mem-write 32 (+ +lab+ (* 4 i)) *at*)
      (setq *bank* (if (/= (logand f 2) 0) 1 0))
      (when (/= (logand f 1) 0) (forget))
      (if (= i *raw*)
          (raw-call)
          (translate (code-word i) (+ *base* (* 8 i)))))
    (when (= *bad* 1) (return)))
  nil)

;;; ---- the image ---------------------------------------------------------------------------------

(defun sym-next (at) (declare (type u64 at)) (+ at 32 (* 8 (ceiling (word-at (+ at 16)) 8)) (* 8 (ceiling (word-at (+ at 24)) 8))))
(defun syms () (+ +img+ 112 (* 8 *words*)))

(defmacro name-is (at text)
  "is the symbol at AT named TEXT?"
  `(and (= (word-at (+ ,at 16)) ,(length text))
        ,@(loop for c across text for i from 0 collect `(= (mem-read 8 (+ ,at ,(+ 32 i))) ,(char-code c)))))
(defmacro name-starts (at text)
  `(and (>= (word-at (+ ,at 16)) ,(length text))
        ,@(loop for c across text for i from 0 collect `(= (mem-read 8 (+ ,at ,(+ 32 i))) ,(char-code c)))))

(defun mark-words ()
  "the ways in, the runtime's functions, whether the stack pointer stays a multiple of 8"
  (setq *raw* #xFFFFFFFF *rt-op* #xFFFFFFFF *sp-ok* 1 *os-table* 0)
  (dotimes (i *ncode*) (mem-write 8 (+ +flg+ i) 0) (mem-write 32 (+ +lab+ (* 4 i)) 0))
  (set-flag *entry* 1)
  (let ((at (syms))) (declare (type u64 at))
    (dotimes (k *nsyms*)
      (let ((v (word-at at)))
        (declare (type u64 v))
        (set-flag v 5)
        (when (name-is at "__cbcrt_os") (setq *os-table* (ldb (byte 32 0) v)))
        (when (name-is at "__cbcrt_console") (setf (aref *bare-places* 0) (ldb (byte 32 0) v)))
        (when (name-is at "__cbcrt_console_n") (setf (aref *bare-places* 1) (ldb (byte 32 0) v)))
        (when (name-is at "__cbcrt_status") (setf (aref *bare-places* 2) (ldb (byte 32 0) v)))
        (when (name-starts at "__cbcrt_")
          (set-flag v 8)
          (when (name-is at "__cbcrt_op") (setq *rt-op* (ldb (byte 32 0) (floor (- v *base*) 8))))
          (when (name-is at "__cbcrt_raw") (setq *raw* (ldb (byte 32 0) (floor (- v *base*) 8))))))
      (setq at (sym-next at))))
  (let ((rt 0)) (declare (type u8 rt))
    (dotimes (i *ncode*)
      (let* ((pc (+ *base* (* 8 i))) (w (code-word i)) (o (ldb (byte 8 56) w)) (f (flag i)))
        (declare (type u64 pc w) (type u8 o f))
        (when (/= (logand f 4) 0) (setq rt (if (/= (logand f 8) 0) 2 0)))
        (when (/= rt 0) (set-flag pc rt))
        (when (or (and (>= o #x30) (<= o #x33)) (= o #x38)) (set-flag (wrap 64 (+ pc (wrap 64 (sext 32 (ldb (byte 32 0) w))))) 1))
        (when (and (>= o #x30) (<= o #x38)) (set-flag (+ pc 8) 1))
        (when (= o #x1A) (set-flag (wrap 64 (sext 32 (ldb (byte 32 0) w))) 1))
        ;; r255: written only by additions of multiples of 8
        (when (and (= (ldb (byte 8 32) w) 255) (< o #x30) (/= o #x21) (/= o #x23)
                   (not (and (= o #x1C) (= (ldb (byte 8 16) w) 255) (= (logand w 7) 0))))
          (setq *sp-ok* 0)))))
  (loop for i from *ncode* below *words* do (set-flag (code-word i) 1))
  nil)

(defun load-image (arg)
  "-> 1, or 0 after saying why not"
  (declare (type u32 arg))
  (let* ((n (lib::host-arg arg +name+ 4000)) (h (if (> n 0) (lib::host-file-open +name+ (wrap 32 n)) -1)))
    (declare (type s32 n h))
    (when (< h 0) (fail "the image does not open") (return-from load-image 0))
    (let ((size (lib::host-file-size h))) (declare (type s64 size))
      (when (or (< size 112) (> size +img-max+) (/= (lib::host-file-read h 0 +img+ (wrap 32 size)) size))
        (fail "the image does not read, or is longer than 256 MiB") (lib::host-file-close h) (return-from load-image 0))
      (lib::host-file-close h)
      (flet ((field (k) (ldb (byte 32 0) (word-at (+ +img+ (* 8 k))))))
        (setq *base* (field 1) *entry* (field 2) *words* (field 3) *tls-size* (field 5) *tls-init* (field 6)
              *tls-init-size* (field 7) *bss* (field 8) *ncode* (field 11) *nsyms* (field 13))
        (let ((flags (field 4))) (declare (type u32 flags))
          (cond ((/= (word-at +img+) #x3430455845434243) (fail "the image does not start with CBCEXE04 (xcc --native --exe)") 0)
                ((= (logand flags 1) 0) (fail "the image is in the bitcode's own memory: it takes one made with xcc --native") 0)
                ((/= (if (/= (logand flags 64) 0) 1 0) *be*) (fail "the image's data and the machine have different byte orders") 0)
                ((or (> *ncode* *words*) (> (+ 112 (* 8 *words*)) size) (> *ncode* #x1000000)) (fail "the image's words are not all there") 0)
                ((= *entry* 0) (fail "the image has no entry") 0)
                (t 1)))))))

;;; ---- the file ----------------------------------------------------------------------------------

(declaim (type u64 *put*))
(defparameter *put* 0)
(defun file-put (v n)
  "V in N bytes of the machine's order"
  (declare (type u64 v) (type u32 n))
  (dotimes (i n)
    (mem-write 8 (+ *put* (if (= *be* 1) (- n 1 i) i)) (ldb (byte 8 (* 8 i)) v)))
  (setq *put* (+ *put* n))
  nil)

(defun round-to (v n) (declare (type u64 v n)) (* n (ceiling v n)))

(defun segment (class flags offset vaddr filesz memsz page)
  "a PT_LOAD program header [ELF] 'Program Header'"
  (declare (type u32 class flags) (type u64 offset vaddr filesz memsz page))
  (file-put 1 4)
  (if (= class 64)
      (progn (file-put flags 4) (file-put offset 8) (file-put vaddr 8) (file-put vaddr 8) (file-put filesz 8) (file-put memsz 8) (file-put page 8))
      (progn (file-put offset 4) (file-put vaddr 4) (file-put vaddr 4) (file-put filesz 4) (file-put memsz 4) (file-put flags 4) (file-put page 4))))

(defun put-state-word (at v k)
  "register V of bank K is AT in the file's state"
  (declare (type u64 at) (type u32 v k))
  (setq *put* (+ +out+ *state-at* (* 4096 k) (* 8 v)))
  (file-put at 8))
(declaim (type u64 *state-at*))
(defparameter *state-at* 0 "the state's place in the file")

(defmacro bare-names ()
  "the string table: a 0, __cbcrt_console at 1, __cbcrt_console_n at 17, __cbcrt_status at 35, .symtab at 50, .strtab at 58"
  `(progn ,@(loop for name in '("" "__cbcrt_console" "__cbcrt_console_n" "__cbcrt_status" ".symtab" ".strtab")
                  append (loop for c across name collect `(file-put ,(char-code c) 1))
                  collect '(file-put 0 1))))

(defun section-header (n name kind offset size link info align entry)
  "[ELF] 'Section Header', with N-byte words"
  (declare (type u32 n name kind link info align entry) (type u64 offset size))
  (file-put name 4) (file-put kind 4) (file-put 0 n) (file-put 0 n) (file-put offset n) (file-put size n)
  (file-put link 4) (file-put info 4) (file-put align n) (file-put entry n))

(defun bare-symbols (class at)
  "where a machine without a system leaves its output and status, as symbols at offset AT of the file -> its size.
   [ELF] 'Symbol Table': the null symbol, then three global objects at absolute addresses"
  (declare (type u32 class) (type u64 at))
  (let* ((n (floor class 8)) (entry (if (= class 64) 24 16)) (names (+ at (* 4 entry))) (heads (+ names 72)))
    (declare (type u32 n entry) (type u64 names heads))
    (setq *put* (+ +out+ at))
    (dotimes (i entry) (file-put 0 1))
    (dotimes (i 3)
      (let ((name (case i
                    (0 1)
                    (1 17)
                    (t 35))) (size (if (= i 0) 4096 8))) (declare (type u32 name size))
        (file-put name 4)
        (when (= class 32) (file-put (aref *bare-places* i) 4) (file-put size 4))
        (file-put #x11 1) (file-put 0 1) (file-put #xFFF1 2)
        (when (= class 64) (file-put (aref *bare-places* i) 8) (file-put size 8))))
    (bare-names) (dotimes (i 6) (file-put 0 1))
    (section-header n 0 0 0 0 0 0 0 0)
    (section-header n 50 2 at (* 4 entry) 2 1 8 entry)
    (section-header n 58 3 names 66 0 0 1 0)
    ;; the file header's e_shoff, then e_shentsize, e_shnum and e_shstrndx, its last three
    (setq *put* (+ +out+ 24 (* 2 n))) (file-put heads n)
    (setq *put* (+ +out+ (if (= class 64) 58 46))) (file-put (if (= class 64) 64 40) 2) (file-put 3 2) (file-put 2 2)
    (+ heads (* 3 (if (= class 64) 64 40)))))

(defun write-file ()
  "the executable at +OUT+ -> its size: the header, the image with the table in its code's place, the state, the code"
  (let* ((class (aref *mach-class* *m*)) (page (aref *mach-page* *m*))
         (image-size (* 8 *words*)) (image-at page) (state-size (+ 8192 (round-to *tls-size* 8)))
         (state-at (round-to (+ image-at image-size) page)) (text-at (round-to (+ state-at state-size) page))
         (size (+ text-at *at*)))
    (declare (type u32 class) (type u64 page image-size image-at state-size state-at text-at size))
    (setq *state-at* state-at)
    (when (> size +out-max+) (fail "the executable is too long") (return-from write-file 0))
    (loop for a from +out+ below (+ +out+ text-at) by 8 do (mem-write 64 a 0))
    ;; the file header [ELF] 'ELF Header'
    (setq *put* +out+)
    (dolist-put (#x7F #x45 #x4C #x46))
    (mem-write 8 *put* (if (= class 64) 2 1)) (setq *put* (+ *put* 1))
    (mem-write 8 *put* (if (= *be* 1) 2 1)) (setq *put* (+ *put* 1))
    (mem-write 8 *put* 1) (setq *put* (+ *put* 1))
    (mem-write 8 *put* (aref *mach-osabi* *m*)) (setq *put* (+ *put* 9))
    (file-put 2 2) (file-put (aref *mach-em* *m*) 2) (file-put 1 4)
    (let ((n (floor class 8))) (declare (type u32 n))
      (file-put *text* n) (file-put (if (= class 64) 64 52) n) (file-put 0 n))
    (file-put (aref *mach-flags* *m*) 4) (file-put (if (= class 64) 64 52) 2) (file-put (if (= class 64) 56 32) 2) (file-put 3 2)
    (file-put 0 2) (file-put 0 2) (file-put 0 2)
    (segment class 6 image-at *base* image-size (+ image-size *bss*) page)
    (segment class 6 state-at *state* state-size (- (round-to *stack* page) *state*) page)
    (segment class 5 text-at *text* *at* *at* page)
    ;; the table, the data
    (dotimes (i *ncode*)
      (setq *put* (+ +out+ image-at (* 8 i)))
      (file-put (+ *text* (mem-read 32 (+ +lab+ (* 4 i)))) *wb*))
    (loop for a from (* 8 *ncode*) below image-size do (mem-write 8 (+ +out+ image-at a) (mem-read 8 (+ +img+ 112 a))))
    ;; what the runtime is told
    (when (/= *os-table* 0)
      (setq *put* (+ +out+ image-at (- *os-table* *base*)))
      (file-put (aref *mach-os* *m*) 8) (file-put (aref *mach-err* *m*) 8) (file-put *w* 8) (file-put (round-to *stack* 65536) 8)
      (dotimes (i 5) (let ((n (aref *mach-start* (+ (* 5 *m*) i)))) (declare (type u32 n)) (file-put (wrap 64 (sext 32 n)) 8)))
      (dotimes (i 24) (let ((n (aref *mach-numbers* (+ (* 24 *m*) i)))) (declare (type u32 n)) (file-put (wrap 64 (sext 32 n)) 8))))
    ;; the state at the start, the thread's data
    (put-state-word *tls* 252 0) (put-state-word *stack* 255 0)
    (setq *put* (+ +out+ state-at 4096 (* 8 +v-back+))) (file-put (+ *text* (aref *lbl* 17)) *wb*)
    (dotimes (i *tls-init-size*) (mem-write 8 (+ +out+ state-at 8192 i) (mem-read 8 (+ +img+ 112 (- *tls-init* *base*) i))))
    (dotimes (i *at*) (mem-write 8 (+ +out+ text-at i) (mem-read 8 (+ +code+ i))))
    (if (= (aref *mach-os* *m*) 0) (bare-symbols class (round-to size 8)) size)))

(defmacro dolist-put (bytes) `(progn ,@(loop for b in bytes collect `(progn (mem-write 8 *put* ,b) (setq *put* (+ *put* 1))))))

(defun make-executable (image out)
  "-> the process's status"
  (declare (type u32 image out))
  (setq *w* (aref *mach-word* *m*) *wb* (floor *w* 8) *np* (floor 64 *w*) *be* (aref *mach-be* *m*)
        *far* (aref *mach-far* *m*) *bias* (aref *mach-bias* *m*))
  (when (= (load-image image) 0) (return-from make-executable 2))
  (let ((page (aref *mach-page* *m*))) (declare (type u64 page))
    (setq *state* (ldb (byte 32 0) (round-to (+ *base* (* 8 *words*) *bss*) page))
          *tls* (+ *state* 8192)
          *rt-stack* (ldb (byte 32 0) (+ (round-to (+ *tls* *tls-size*) 16) 65536))
          *stack* (+ *rt-stack* #x100000)
          *text* (ldb (byte 32 0) (round-to *stack* 65536))))
  (mark-words)
  (when (and (/= *raw* #xFFFFFFFF) (= *os-table* 0)) (fail "the runtime has no __cbcrt_os"))
  ;; three passes where one would do two: the places after the subroutines' calls are known after the first,
  ;; and nothing's length depends on them
  (setq *pass* 0)
  (emit-program)
  (when (= *bad* 1) (return-from make-executable 2))
  (let ((n *at*)) (declare (type u32 n))
    (setq *pass* 1)
    (emit-program)
    (when (/= *at* n) (fail "the two passes differ")))
  (when (>= (+ *text* *at*) #x7FFF0000) (fail "the program does not fit below 2 GiB"))
  (when (= *bad* 1) (return-from make-executable 2))
  (let* ((size (write-file)) (n (lib::host-arg out +name+ 4000)) (h (if (> n 0) (lib::host-file-create +name+ (wrap 32 n)) -1)))
    (declare (type u64 size) (type s32 n h))
    (when (or (= *bad* 1) (< h 0)) (fail "the executable does not open for writing") (return-from make-executable 2))
    (let ((done (lib::host-file-write h 0 +out+ (wrap 32 size)))) (declare (type s64 done))
      (lib::host-file-close h)
      (if (= done size)
          (progn (lib::host-file-chmod-exec +name+ (wrap 32 n)) 0)
          (progn (fail "the executable does not write") 2)))))

;;; ---- the command line ----------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun arg-is-form (n from s)
    "do the N bytes at +NAME+ after the first FROM spell S?"
    `(and (= ,n ,(+ from (length s)))
          ,@(loop for c across s for k from 0 collect `(= (mem-read 8 (+ +name+ ,(+ from k))) ,(char-code c))))))

(defmacro arg-names-machine (n from)
  "the number of the machine that the N bytes at +NAME+ name after the first FROM, or #xFFFFFFFF"
  `(cond ,@(loop for m in *mach-list* for i from 0 collect `(,(arg-is-form n from (getf m :name)) ,i))
         (t #xFFFFFFFF)))

(defmacro arg-names-target (n from)
  "the machine of xcc's target that the N bytes at +NAME+ name after the first FROM, or #xFFFFFFFF"
  `(cond ,@(loop for m in *mach-list* for i from 0
                 append (loop for s in (getf m :targets) collect `(,(arg-is-form n from s) ,i)))
         (t #xFFFFFFFF)))

(defmacro say-lack (n from)
  "a machine that is declared and has not every operation: say why -> 1, or 0"
  `(cond ,@(loop for (name why targets) in *mach-lacks*
                 collect `(,(arg-is-form n from name)
                           (host-write-string ,(format nil "cbcaot_mop: no executables for ~A: ~A" name why)) (host-newline) 1)
                 append (loop for s in targets
                              collect `(,(arg-is-form n from s)
                                        (host-write-string ,(format nil "cbcaot_mop: no executables for ~A (~A): ~A" s name why))
                                        (host-newline) 1)))
         (t 0)))

(defmacro list-machines () `(progn ,@(loop for m in *mach-list* collect `(progn (host-write-string ,(getf m :name)) (host-newline)))))

(define-entry main "main" ()
  (let ((n (lib::host-arg 0 +name+ 4000))) (declare (type s32 n))
    (when (and (= n 6) (= (mem-read 8 (+ +name+ 2)) 108)) (list-machines) (run:host-exit-status 0) (return-from main nil))
    (run:host-console-error 1)
    ;; --machine= or --target=
    (setq *m* (cond ((<= n 10) #xFFFFFFFF)
                    ((= (mem-read 8 (+ +name+ 2)) 109) (arg-names-machine n 10))
                    ((= (mem-read 8 (+ +name+ 2)) 116) (arg-names-target n 9))
                    (t #xFFFFFFFF)))
    (cond ((and (= *m* #xFFFFFFFF) (> n 10) (= (if (= (mem-read 8 (+ +name+ 2)) 116) (say-lack n 9) (say-lack n 10)) 1)) (run:host-exit-status 2))
          ((= *m* #xFFFFFFFF)
           (when (> n 9)
             (say "cbcaot_mop: no machine of tools/cbcaot/machs.lisp is for ")
             (loop for k of-type u32 from (if (= (mem-read 8 (+ +name+ 2)) 116) 9 10) below n
                   do (host-write-char (mem-read 8 (+ +name+ k))))
             (host-newline))
           (say "usage: cbcaot_mop --machine=NAME|--target=TARGET OUT IMAGE, NAME one of cbcaot_mop --list") (host-newline)
           (run:host-exit-status 2))
          (t (run:host-exit-status (make-executable 2 1))))))
