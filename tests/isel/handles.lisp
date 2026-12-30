;;;; handles.lisp - a bindless handle traced back through SM53 programs by the tracker made from the description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-HANDLE-TRACKER (src/isel/handles.lisp) on SM53, as src/sys/nx/gpudraw.lisp makes it for the
;;;; translator. Each program is ours, assembled from the description (ISA-ENCODE); each line gives the
;;;; register's tag at the word after the program: B... an immediate (bits 51-20), 9... a constant bank
;;;; word (bank bits 4-0, word bits 18-5), A8.../A0... two words added/OR'ed, C8... a word plus an
;;;; immediate, 0 not resolved. The values were checked against the hand-written tracker that gpuvk.lisp
;;;; had before (the same tags on each program it resolves); two differ, as the description says: MOV
;;;; with a mask other than 1 and 15 writes nothing, and an instruction under !PT never runs.

(in-package :isa.nvsass)

(isel:define-handle-tracker hnd-track :isa sm53 :decode sm53-decode :guard sm53-guard
                            :skip sm53-sched-p :arrays ((*sm53-cb* 16384)))

(defvar *code* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *ib* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *ia* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *it* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *bs* (make-array isel::+scfg-blocks+ :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *be* (make-array isel::+scfg-blocks+ :element-type '(unsigned-byte 32) :initial-element 0))

(defun enc (name &rest kv) (apply #'isa-encode 'sm53 name kv))
(defun pt (name &rest kv) (apply #'isa-encode 'sm53 name :pred 7 kv))

(defun hnd-clear ()
  (fill *code* 0) (fill *ib* 0) (fill *ia* 0) (fill *it* 0) (fill *bs* 0) (fill *be* 0))

(defun hnd-put (insns)
  "INSNS at the words 1 2 3 5 6 7 ... (word 0 and each fourth a scheduling word), one block -> the word
   after the last"
  (hnd-clear)
  (let ((pc 1))
    (dolist (w insns)
      (when (= (logand pc 3) 0) (incf pc))
      (setf (aref *code* pc) w)
      (incf pc))
    (when (= (logand pc 3) 0) (incf pc))
    (setf (aref *be* 0) pc)
    pc))

(defun hnd-line (label tag)
  (format t "~A: ~16,'0X~%" label tag))

(defun hnd (label insns reg)
  (let ((pc (hnd-put insns)))
    (hnd-line label (hnd-track *code* *ib* *bs* *be* *it* *ia* 1 pc reg))))

;; straight-line programs
(hnd "mov32i: an immediate" (list (pt 'mov32i :rd 1 :imm32 #x1234)) 1)
(hnd "mov-c: c[2][4]" (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)) 1)
(hnd "mov-i: an immediate" (list (pt 'mov-i :rd 1 :mask 15 :imm 5)) 1)
(hnd "mov-r: through a register" (list (pt 'mov32i :rd 2 :imm32 77) (pt 'mov-r :rd 1 :rb 2 :mask 15)) 1)
(hnd "mov-r mask 3: no write" (list (pt 'mov32i :rd 1 :imm32 9) (pt 'mov32i :rd 2 :imm32 77)
                                    (pt 'mov-r :rd 1 :rb 2 :mask 3)) 1)
(hnd "ldc: c[3][(0x20 + 8) / 4]" (list (pt 'mov32i :rd 1 :imm32 #x20) (pt 'ldc :rd 2 :ra 1 :bank 3 :offset 8 :size 4)) 2)
(hnd "ldc RZ: c[3][4]" (list (pt 'ldc :rd 2 :ra 255 :bank 3 :offset 16 :size 4)) 2)
(hnd "ldc size 5, second register: c[3][5]" (list (pt 'ldc :rd 2 :ra 255 :bank 3 :offset 16 :size 5)) 3)
(hnd "ldc dyn: c[1 + 2][(0x10 + 4) / 4]" (list (pt 'mov32i :rd 1 :imm32 #x20010)
                                             (pt 'ldc :rd 2 :ra 1 :bank 1 :offset 4 :size 4 :dyn 1)) 2)
(hnd "ldc byte: not resolved" (list (pt 'ldc :rd 2 :ra 255 :bank 3 :offset 16 :size 0)) 2)
(hnd "iadd32i: a word plus 0x10" (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
                                       (pt 'iadd32i :rd 3 :ra 1 :imm32 #x10)) 3)
(hnd "iadd-r: two words added" (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
                                     (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
                                     (pt 'iadd-r :rd 3 :ra 1 :rb 2)) 3)
(hnd "iadd-r with carry in: not resolved" (list (pt 'mov32i :rd 1 :imm32 1) (pt 'mov32i :rd 2 :imm32 2)
                                                (pt 'iadd-r :rd 3 :ra 1 :rb 2 :x 1)) 3)
(hnd "lop-r or: two words OR'ed" (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
                                       (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
                                       (pt 'lop-r :rd 3 :ra 1 :rb 2 :op 1)) 3)
(hnd "lop32i and: an immediate" (list (pt 'mov32i :rd 1 :imm32 #xFF0F) (pt 'lop32i :rd 3 :ra 1 :imm32 #xFF :op 0)) 3)
(hnd "lop-r pass b: the word" (list (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
                                    (pt 'lop-r :rd 3 :ra 1 :rb 2 :op 3)) 3)
(hnd "shl-i: an immediate shifted" (list (pt 'mov32i :rd 1 :imm32 3) (pt 'shl-i :rd 2 :ra 1 :imm 4)) 2)
(hnd "shl-i of a word: not resolved" (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
                                           (pt 'shl-i :rd 2 :ra 1 :imm 4)) 2)
(hnd "under P0: not resolved" (list (enc 'mov32i :rd 1 :imm32 5 :pred 0)) 1)
(hnd "under !PT: never runs, the write before" (list (pt 'mov32i :rd 1 :imm32 7)
                                                     (enc 'mov32i :rd 1 :imm32 5 :pred 7 :pred-not 1)) 1)
(hnd "another register written" (list (pt 'mov32i :rd 1 :imm32 7) (pt 'mov32i :rd 4 :imm32 5)) 1)
(hnd "ald disjoint registers: traced through" (list (pt 'mov-c :rd 4 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
                                                    (pt 'ald :rd 0 :ra 255 :rc 255 :offset #x80 :size 1)) 4)
(hnd "ald overwrites handle reg: not resolved" (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
                                                    (pt 'ald :rd 0 :ra 255 :rc 255 :offset #x80 :size 1)) 1)
(hnd "ast writes no GPR: traced through" (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
                                               (pt 'ast :rd 1 :ra 255 :rc 255 :offset #x80 :size 1)) 1)
(hnd "fadd writes it: not resolved" (list (pt 'mov32i :rd 1 :imm32 7) (pt 'fadd-r :rd 1 :ra 2 :rb 3)) 1)
(hnd "not written: not resolved" (list (pt 'mov32i :rd 4 :imm32 7)) 1)
(hnd "RZ: not resolved" (list (pt 'mov32i :rd 4 :imm32 7)) 255)

;; three blocks: block 0 (word 1) jumps to block 2 (word 3), block 1 (word 2) falls through to it
(defun hnd-diamond (label v0 v1)
  (hnd-clear)
  (setf (aref *code* 1) (pt 'mov32i :rd 1 :imm32 v0)
        (aref *code* 2) (pt 'mov32i :rd 1 :imm32 v1)
        (aref *code* 3) (pt 'nop)
        (aref *ib* 1) 0 (aref *ib* 2) 1 (aref *ib* 3) 2 (aref *ib* 5) 2
        (aref *bs* 0) 1 (aref *be* 0) 1 (aref *bs* 1) 2 (aref *be* 1) 2 (aref *bs* 2) 3 (aref *be* 2) 5
        (aref *it* 1) 1 (aref *ia* 1) 3 (aref *it* 2) 0)
  (hnd-line label (hnd-track *code* *ib* *bs* *be* *it* *ia* 3 5 1)))
(hnd-diamond "two predecessors that agree" 5 5)
(hnd-diamond "two predecessors that differ: not resolved" 5 6)

;; masked constant words and 3-input LOP3 bindless handle combines
(hnd "lop32i and 0xfffff: mode 5 masked word"
     (list (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 0 :cbuf-offset #x15C1)
           (pt 'lop32i :rd 2 :ra 2 :imm32 #xFFFFF :op 0)) 2)
(hnd "lop3-c 0xf8: (c[0][0x15c1] & 0xfffff) | (c[1][0] & c[0][0x15c0])"
     (list (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 0 :cbuf-offset #x15C1)
           (pt 'mov-c :rd 3 :mask 15 :cbuf-bank 0 :cbuf-offset #x15C0)
           (pt 'lop32i :rd 2 :ra 2 :imm32 #xFFFFF :op 0)
           (pt 'lop3-c :rd 2 :ra 2 :cbuf-bank 1 :cbuf-offset 0 :rc 3 :lut #xF8)) 2)
(hnd "lop3-r 0xea: c | (a & b) with immediate mask"
     (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'mov32i :rd 2 :imm32 #xFFF00000)
           (pt 'mov-c :rd 3 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
           (pt 'lop3-r :rd 4 :ra 1 :rb 2 :rc 3 :lut #xEA)) 4)
(hnd "lop3-r 0xec: b | (a & c) with masked word"
     (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
           (pt 'mov32i :rd 3 :imm32 #xFFFFF)
           (pt 'lop3-r :rd 4 :ra 1 :rb 2 :rc 3 :lut #xEC)) 4)
(hnd "lop3-r 0xe4: bitwise mux with 0xfffff"
     (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
           (pt 'mov32i :rd 3 :imm32 #xFFFFF)
           (pt 'lop3-r :rd 4 :ra 1 :rb 2 :rc 3 :lut #xE4)) 4)
(hnd "lop3-r 0xd8: bitwise mux with 0xfff00000"
     (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
           (pt 'mov32i :rd 3 :imm32 #xFFF00000)
           (pt 'lop3-r :rd 4 :ra 1 :rb 2 :rc 3 :lut #xD8)) 4)
(hnd "lop3-r 0xca: bitwise mux with 0xfffff"
     (list (pt 'mov32i :rd 1 :imm32 #xFFFFF)
           (pt 'mov-c :rd 2 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'mov-c :rd 3 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
           (pt 'lop3-r :rd 4 :ra 1 :rb 2 :rc 3 :lut #xCA)) 4)
(hnd "lop3-r 0xb8: bitwise mux with 0xfff00000"
     (list (pt 'mov-c :rd 1 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'mov32i :rd 2 :imm32 #xFFF00000)
           (pt 'mov-c :rd 3 :mask 15 :cbuf-bank 2 :cbuf-offset 5)
           (pt 'lop3-r :rd 4 :ra 1 :rb 2 :rc 3 :lut #xB8)) 4)
(let ((w4 #xDEA00005) (w5 #x0030BEEF)
      (t4 (core:htag-make 1 0 2 4 0 0 0)) (t5 (core:htag-make 1 0 2 5 0 0 0))
      (lo (core:htag-of #xFFFFF)) (hi (core:htag-of #xFFF00000)))
  (flet ((eval-m2 (tag)
           (let ((a (if (= (core:htag-off1 tag) 4) w4 w5))
                 (b (if (= (core:htag-off2 tag) 4) w4 w5)))
             (logior (if (logbitp 58 tag) (logand a #xFFFFF) a)
                     (if (logbitp 57 tag) (logand b #xFFF00000) b)))))
    (dolist (c (list (list #xCA lo t4 t5 #xFFFFF w4 w5)
                     (list #xAC hi t4 t5 #xFFF00000 w4 w5)
                     (list #xB8 t4 hi t5 w4 #xFFF00000 w5)
                     (list #xE2 t4 lo t5 w4 #xFFFFF w5)
                     (list #xE4 t4 t5 lo w4 w5 #xFFFFF)
                     (list #xD8 t4 t5 hi w4 w5 #xFFF00000)))
      (let* ((lut (first c))
             (tag (core:htag-lut3 lut (second c) (third c) (fourth c)))
             (got (eval-m2 tag))
             (exp (core:lut3-bits 32 lut (fifth c) (sixth c) (seventh c))))
        (assert (and (= (core:htag-mode tag) 2) (= got exp)) ()
                "mux lut #x~2,'0X mismatch: got #x~8,'0X expected #x~8,'0X" lut got exp)))))
(hnd "lop3-r all immediates (lut 0x96 = a^b^c)"
     (list (pt 'mov32i :rd 1 :imm32 #x1234)
           (pt 'mov32i :rd 2 :imm32 #x00FF)
           (pt 'mov32i :rd 3 :imm32 #xF000)
           (pt 'lop3-r :rd 4 :ra 1 :rb 2 :rc 3 :lut #x96)) 4)
(hnd "tex-b mask 7: rd+3 not clobbered"
     (list (pt 'mov-c :rd 7 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 4 :ra 0 :rb 7 :mask 7 :ttype 1 :lod 1)) 7)
(hnd "tex-b mask 2: rd+3 not clobbered"
     (list (pt 'mov-c :rd 14 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 11 :ra 0 :rb 14 :mask 2 :ttype 1 :lod 1)) 14)
(hnd "tex-b mask 15: rd+3 clobbered"
     (list (pt 'mov-c :rd 7 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 4 :ra 0 :rb 7 :mask 15 :ttype 1 :lod 1)) 7)
(hnd "tex-b mask 7: rd+2 clobbered"
     (list (pt 'mov-c :rd 6 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 4 :ra 0 :rb 6 :mask 7 :ttype 1 :lod 1)) 6)
(hnd "tex-b mask 3: rd+2 not clobbered"
     (list (pt 'mov-c :rd 6 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 4 :ra 0 :rb 6 :mask 3 :ttype 1 :lod 1)) 6)
(hnd "tex-b mask 1: rd+1 not clobbered"
     (list (pt 'mov-c :rd 5 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 4 :ra 0 :rb 5 :mask 1 :ttype 1 :lod 1)) 5)
(hnd "tex-b mask 3: rd+1 clobbered"
     (list (pt 'mov-c :rd 5 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 4 :ra 0 :rb 5 :mask 3 :ttype 1 :lod 1)) 5)
(hnd "tex-b mask 0: rd not clobbered"
     (list (pt 'mov-c :rd 4 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'tex-b :rd 4 :ra 0 :rb 4 :mask 0 :ttype 1 :lod 1)) 4)
(hnd "sel-r runtime cond writes rd: clobbered"
     (list (pt 'mov-c :rd 7 :mask 15 :cbuf-bank 2 :cbuf-offset 4)
           (pt 'sel-r :rd 7 :ra 7 :rb 2 :pred-s 0)) 7)

;; Direct unit checks of core:static-field-form-p and core:reg-write-cond
(let ((fields '(rd mask lc)))
  (assert (core:static-field-form-p '(= mask 15) fields))
  (assert (core:static-field-form-p '(and (not (= lc 1)) (>= (logcount mask) 2)) fields))
  (assert (core:static-field-form-p '(core:bit-field rd 0 4) fields))
  (assert (not (core:static-field-form-p '(setf rd 1) fields)))
  (assert (not (core:static-field-form-p '(when (= rd 1) rd) fields)))
  (assert (not (core:static-field-form-p '(progn rd) fields)))
  (assert (not (core:static-field-form-p '(floor rd 0) fields)))
  (assert (not (core:static-field-form-p '(mod rd 0) fields)))
  (assert (not (core:static-field-form-p '(core:mem-read 0 4) fields)))
  (assert (not (core:static-field-form-p '(core:undefined 32) fields)))
  (assert (not (core:static-field-form-p '(elt rd 0) fields)))
  (assert (not (core:static-field-form-p '(aref rd 0) fields)))
  (assert (not (core:static-field-form-p '(core:shade-tex-query 0 rd 0) fields)))
  (assert (not (core:static-field-form-p '(core:host-write-dec rd) fields)))
  ;; reg-write-cond: never, negated, nested, conjunct intersection, unconditional branch, runtime cond, max-nodes
  (assert (null (core:reg-write-cond 'rd '(:reg rd) fields)))
  (assert (equal (core:reg-write-cond 'rd '(if (= mask 0) (:reg rd) 42) fields)
                 '(not (= mask 0))))
  (assert (equal (core:reg-write-cond 'rd '(if (= lc 1) (:reg rd) (if (= mask 15) 42 (:reg rd))) fields)
                 '(and (not (= lc 1)) (= mask 15))))
  (assert (equal (core:reg-write-cond 'rd
                                      '(if (= rd 1)
                                           (if (= mask 15) 1 (:reg rd))
                                           (if (= mask 15) 2 (:reg rd)))
                                      fields)
                 '(= mask 15)))
  (assert (eq (core:reg-write-cond 'rd '(if (= lc 1) 99 (if (= mask 15) 42 (:reg rd))) fields) t))
  (assert (eq (core:reg-write-cond 'rd '(if (/= (:reg 1) 0) 99 (:reg rd)) fields) t))
  (assert (eq (core:reg-write-cond 'rd '(if (= (+ rd (+ rd (+ rd 1))) 15) 42 (:reg rd)) fields 2) t))
  ;; Shared DAG: memoization keeps traversal linear
  (let ((node '(if (= mask 15) 42 (:reg rd))))
    (dotimes (i 24) (setq node `(if (= lc ,i) ,node ,node)))
    (assert (equal (core:reg-write-cond 'rd node fields) '(= mask 15)))))
