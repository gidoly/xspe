;;;; state.lisp - architectural state of the Transmeta Crusoe VLIW microcode core.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modeled after [BF-INSIDE] (TM5400/TM5800/TM5900 CMS 4.x):
;;;;   - 64 x 32-bit GPRs (%r0..%r63): %r47=SP, %r62=%sink (discards write; enables cond), %r63=%zero
;;;;   - 64 x 32-bit shadow GPRs committed on bundle commit bit 31 and restored on rollback/fault
;;;;   - 32 x 64-bit FP registers (%f0..%f31)
;;;;   - 4 banks x 64 Special Registers (sr0..sr255): bank 0 sr0=EFLAGS working, sr1=EFLAGS arch, sr58=link
;;;;   - Condition producer latch (flag-kind: 0 none, 1 sub/cmp, 2 and; flag-a, flag-b)
;;;;   - Gated store buffer (#b vs #nb) flushed on bundle commit bit and discarded on rollback/trap

(in-package :isa.crusoe)

(defisa crusoe :width 34 :endian :little :state crusoe-cpu
  :doc "Transmeta Crusoe (TM5400/TM5800/TM5900) 32-bit little-endian VLIW microcode architecture (2-bit unit tag + 32-bit atom)")

(defconstant +exc-none+          0)
(defconstant +exc-illegal+       1)
(defconstant +exc-trap+          2)
(defconstant +exc-rollback+      3)
(defconstant +exc-unimplemented+ 4)

(defconstant +reg-sp+   47)
(defconstant +reg-sink+ 62)
(defconstant +reg-zero+ 63)

(defconstant +flag-none+ 0)
(defconstant +flag-sub+  1)
(defconstant +flag-and+  2)

(defconstant +cond-o+   0)
(defconstant +cond-no+  1)
(defconstant +cond-b+   2)
(defconstant +cond-nb+  3)
(defconstant +cond-eq+  4)
(defconstant +cond-ne+  5)
(defconstant +cond-be+  6)
(defconstant +cond-nbe+ 7)
(defconstant +cond-s+   8)
(defconstant +cond-ns+  9)
(defconstant +cond-pe+  10)
(defconstant +cond-po+  11)
(defconstant +cond-lt+  12)
(defconstant +cond-ge+  13)
(defconstant +cond-le+  14)
(defconstant +cond-gt+  15)

(defconstant +sel-x86+      0)
(defconstant +sel-86a+      1)
(defconstant +sel-io+       2)
(defconstant +sel-p95+      4)
(defconstant +sel-ld+       5)
(defconstant +sel-psr+      6)
(defconstant +sel-store+    #x08)
(defconstant +sel-buffered+ #x10)
(defconstant +sel-mapped+   #x20)

(defconstant +bru-ret+    0)
(defconstant +bru-ret-c1+ 1)
(defconstant +bru-ret-c3+ 3)
(defconstant +bru-jmp+    4)
(defconstant +bru-br5+    5)
(defconstant +bru-br7+    7)

(defconstant +slot-alu0+  0)
(defconstant +slot-alu1+  1)
(defconstant +slot-lsu+   2)
(defconstant +slot-bru+   3)

(defconstant +crusoe-mem-size+ 8192)
(defconstant +crusoe-sb-max+   16)

(defstruct (crusoe-cpu (:conc-name crusoe-))
  (r            (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (64)))
  (shadow       (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (64)))
  (f            (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
                :type (simple-array (unsigned-byte 64) (32)))
  (sr           (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (256)))
  (pc           0 :type (unsigned-byte 32))
  (npc          0 :type (unsigned-byte 32))
  (branch-taken 0 :type (unsigned-byte 8))
  (mem          (make-array +crusoe-mem-size+ :element-type '(unsigned-byte 8) :initial-element 0)
                :type (simple-array (unsigned-byte 8) (8192)))
  (mem-size     +crusoe-mem-size+ :type (unsigned-byte 32))
  (flag-kind    0 :type (unsigned-byte 8))
  (flag-a       0 :type (unsigned-byte 32))
  (flag-b       0 :type (unsigned-byte 32))
  (qcarry       0 :type (unsigned-byte 8))
  (qpublished   0 :type (unsigned-byte 8))
  (sb-addr      (make-array +crusoe-sb-max+ :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (16)))
  (sb-val       (make-array +crusoe-sb-max+ :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (16)))
  (sb-space     (make-array +crusoe-sb-max+ :element-type '(unsigned-byte 8) :initial-element 0)
                :type (simple-array (unsigned-byte 8) (16)))
  (sb-width     (make-array +crusoe-sb-max+ :element-type '(unsigned-byte 8) :initial-element 0)
                :type (simple-array (unsigned-byte 8) (16)))
  (sb-count     0 :type (unsigned-byte 8))
  (psr-cells    (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (64)))
  (exc          0 :type (unsigned-byte 8))
  (exc-arg      0 :type (unsigned-byte 32))
  (stop         0 :type (unsigned-byte 8))
  ;; Per-atom VLIW dispatch staging (used by core:definsn executor)
  (atom-snap    (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (64)))
  (atom-imm32   0 :type (unsigned-byte 32))
  (atom-qbit    0 :type (unsigned-byte 8))
  (atom-qcarry  0 :type (unsigned-byte 8))
  (atom-pc      0 :type (unsigned-byte 32))
  (atom-bsize   0 :type (unsigned-byte 8))
  (atom-wrote   0 :type (unsigned-byte 8))
  (atom-wreg    0 :type (unsigned-byte 8))
  (atom-wval    0 :type (unsigned-byte 32))
  (atom-fkind   0 :type (unsigned-byte 8))
  (atom-fa      0 :type (unsigned-byte 32))
  (atom-fb      0 :type (unsigned-byte 32))
  (atom-pubv    0 :type (unsigned-byte 8))
  (atom-pubb    0 :type (unsigned-byte 8))
  (atom-taken   0 :type (unsigned-byte 8))
  (atom-target  0 :type (unsigned-byte 32)))

(defexceptions crusoe :place (crusoe-exc cpu)
  :kinds ((:illegal +exc-illegal+) (:trap +exc-trap+)
          (:rollback +exc-rollback+) (:unimplemented +exc-unimplemented+)))

(defregs crusoe
  (r      :count 64  :width 32 :role :gpr   :slot crusoe-r :zero 63)
  (shadow :count 64  :width 32 :role :sys   :slot crusoe-shadow)
  (f      :count 32  :width 64 :role :fpr   :slot crusoe-f)
  (sr     :count 256 :width 32 :role :sys   :slot crusoe-sr))

(defcontrol crusoe :pc (crusoe-pc cpu) :npc (crusoe-npc cpu)
  :addr-width 32 :storage 32 :insn-bytes 4 :rel-base :pc)

(defmem crusoe :order :le :addr-width 32)

(defun crusoe-mem-r8 (cpu addr)
  "Read byte from Crusoe flat test memory (mod mem-size)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) addr))
  (aref (crusoe-mem cpu) (mod addr (crusoe-mem-size cpu))))

(defun crusoe-mem-w8 (cpu addr val)
  "Write byte into Crusoe flat test memory (mod mem-size)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) addr val))
  (setf (aref (crusoe-mem cpu) (mod addr (crusoe-mem-size cpu))) (logand val #xFF))
  nil)

(defun crusoe-mem-r16 (cpu addr)
  "Read little-endian 16-bit halfword from Crusoe memory."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (crusoe-mem-r8 cpu addr)
          (ash (crusoe-mem-r8 cpu (wrap 32 (+ addr 1))) 8)))

(defun crusoe-mem-w16 (cpu addr val)
  "Write little-endian 16-bit halfword into Crusoe memory."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) addr val))
  (crusoe-mem-w8 cpu addr (logand val #xFF))
  (crusoe-mem-w8 cpu (wrap 32 (+ addr 1)) (logand (ash val -8) #xFF))
  nil)

(defun crusoe-mem-r32 (cpu addr)
  "Read little-endian 32-bit word from Crusoe memory."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (crusoe-mem-r8 cpu addr)
          (ash (crusoe-mem-r8 cpu (wrap 32 (+ addr 1))) 8)
          (ash (crusoe-mem-r8 cpu (wrap 32 (+ addr 2))) 16)
          (ash (crusoe-mem-r8 cpu (wrap 32 (+ addr 3))) 24)))

(defun crusoe-mem-w32 (cpu addr val)
  "Write little-endian 32-bit word into Crusoe memory."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) addr val))
  (crusoe-mem-w8 cpu addr (logand val #xFF))
  (crusoe-mem-w8 cpu (wrap 32 (+ addr 1)) (logand (ash val -8) #xFF))
  (crusoe-mem-w8 cpu (wrap 32 (+ addr 2)) (logand (ash val -16) #xFF))
  (crusoe-mem-w8 cpu (wrap 32 (+ addr 3)) (logand (ash val -24) #xFF))
  nil)

(defun crusoe-get-r (cpu idx)
  "Read working GPR IDX (%r63 returns 0)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) idx))
  (if (>= idx 63) 0 (aref (crusoe-r cpu) (logand idx 63))))

(defun crusoe-set-r (cpu idx val)
  "Write working GPR IDX, discarding writes to %r62 (%sink) and %r63 (%zero)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 32) val))
  (when (< idx 62)
    (setf (aref (crusoe-r cpu) idx) (wrap 32 val)))
  nil)

(defun crusoe-sr-read (cpu bank reg)
  "Read special register REG in BANK (0..3)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) bank reg))
  (aref (crusoe-sr cpu) (+ (ash (logand bank 3) 6) (logand reg 63))))

(defun crusoe-sr-write (cpu bank reg val)
  "Write VAL into special register REG in BANK (0..3)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) bank reg) (type (unsigned-byte 32) val))
  (setf (aref (crusoe-sr cpu) (+ (ash (logand bank 3) 6) (logand reg 63))) (wrap 32 val))
  nil)

(defun crusoe-flush-sb (cpu)
  "Flush pending gated store buffer (#b) entries to target spaces."
  (declare (type crusoe-cpu cpu))
  (let ((n (crusoe-sb-count cpu)))
    (declare (type (unsigned-byte 8) n))
    (dotimes (i n)
      (let ((addr (aref (crusoe-sb-addr cpu) i))
            (val (aref (crusoe-sb-val cpu) i))
            (sp (aref (crusoe-sb-space cpu) i))
            (w (aref (crusoe-sb-width cpu) i)))
        (declare (type (unsigned-byte 32) addr val) (type (unsigned-byte 8) sp w))
        (if (= sp +sel-psr+)
            (setf (aref (crusoe-psr-cells cpu) (logand addr 63)) val)
            (cond ((= w 0) (crusoe-mem-w8 cpu addr val))
                  ((= w 1) (crusoe-mem-w16 cpu addr val))
                  (t (crusoe-mem-w32 cpu addr val)))))))
  (setf (crusoe-sb-count cpu) 0)
  nil)

(defun crusoe-commit (cpu)
  "Commit working GPRs + EFLAGS into shadows and flush gated store buffer."
  (declare (type crusoe-cpu cpu))
  (crusoe-flush-sb cpu)
  (dotimes (i 64)
    (setf (aref (crusoe-shadow cpu) i) (aref (crusoe-r cpu) i)))
  (crusoe-sr-write cpu 0 1 (crusoe-sr-read cpu 0 0))
  nil)

(defun crusoe-rollback (cpu)
  "Roll back working GPRs + EFLAGS from shadows and discard gated store buffer."
  (declare (type crusoe-cpu cpu))
  (setf (crusoe-sb-count cpu) 0)
  (dotimes (i 64)
    (setf (aref (crusoe-r cpu) i) (aref (crusoe-shadow cpu) i)))
  (crusoe-sr-write cpu 0 0 (crusoe-sr-read cpu 0 1))
  nil)

(defun crusoe-cond-p (cpu cond)
  "Evaluate 4-bit BRU condition CODE against latched condition producer."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) cond))
  (let ((kind (crusoe-flag-kind cpu))
        (a (crusoe-flag-a cpu))
        (b (crusoe-flag-b cpu))
        (base (logand cond #xE))
        (inv (/= (logand cond 1) 0))
        (res nil))
    (declare (type (unsigned-byte 8) kind base))
    (declare (type (unsigned-byte 32) a b))
    (when (/= kind +flag-none+)
      (if (= kind +flag-and+)
          (let* ((r (logand a b))
                 (lsb (logand r #xFF))
                 (sf (/= (logand r #x80000000) 0)))
            (declare (type (unsigned-byte 32) r lsb))
            (setq res (cond ((= base +cond-o+) nil)
                            ((= base +cond-b+) nil)
                            ((= base +cond-eq+) (= r 0))
                            ((= base +cond-be+) (= r 0))
                            ((= base +cond-s+) sf)
                            ((= base +cond-pe+) (= (logand (logcount lsb) 1) 0))
                            ((= base +cond-lt+) sf)
                            ((= base +cond-le+) (or (= r 0) sf))
                            (t nil))))
          (let* ((diff (wrap 32 (- a b)))
                 (lsb (logand diff #xFF))
                 (sa (logand a #x80000000))
                 (sb (logand b #x80000000))
                 (sd (logand diff #x80000000))
                 (sf (/= sd 0))
                 (ov (and (/= sa sb) (/= sd sa)))
                 (lt-s (or (and (/= sa 0) (= sb 0))
                           (and (= sa sb) (< a b)))))
            (declare (type (unsigned-byte 32) diff lsb sa sb sd))
            (setq res (cond ((= base +cond-o+) ov)
                            ((= base +cond-b+) (< a b))
                            ((= base +cond-eq+) (= a b))
                            ((= base +cond-be+) (<= a b))
                            ((= base +cond-s+) sf)
                            ((= base +cond-pe+) (= (logand (logcount lsb) 1) 0))
                            ((= base +cond-lt+) lt-s)
                            ((= base +cond-le+) (or lt-s (= a b)))
                            (t nil))))))
    (if inv (not res) res)))

(defun crusoe-divstep (a rb carry)
  "One restoring divide step -> (values remainder quotient-bit)."
  (declare (type (unsigned-byte 32) a rb) (type (unsigned-byte 8) carry))
  (let ((tval (+ (ash (logand a #xFFFFFFFF) 1) (logand carry 1))))
    (declare (type (unsigned-byte 64) tval))
    (if (>= tval rb)
        (values (wrap 32 (- tval rb)) 1)
        (values (wrap 32 tval) 0))))

(defun crusoe-reset (cpu)
  "Zero all architectural and shadow state on CPU."
  (declare (type crusoe-cpu cpu))
  (dotimes (i 64)
    (setf (aref (crusoe-r cpu) i) 0
          (aref (crusoe-shadow cpu) i) 0
          (aref (crusoe-psr-cells cpu) i) 0))
  (dotimes (i 32)
    (setf (aref (crusoe-f cpu) i) 0))
  (dotimes (i 256)
    (setf (aref (crusoe-sr cpu) i) 0))
  (dotimes (i (crusoe-mem-size cpu))
    (setf (aref (crusoe-mem cpu) i) 0))
  (setf (crusoe-pc cpu) 0
        (crusoe-npc cpu) 0
        (crusoe-branch-taken cpu) 0
        (crusoe-flag-kind cpu) 0
        (crusoe-flag-a cpu) 0
        (crusoe-flag-b cpu) 0
        (crusoe-qcarry cpu) 0
        (crusoe-qpublished cpu) 0
        (crusoe-sb-count cpu) 0
        (crusoe-exc cpu) 0
        (crusoe-exc-arg cpu) 0
        (crusoe-stop cpu) 0)
  nil)

(defun crusoe-start (cpu pc sp)
  "Reset CPU state and set initial PC and stack pointer %r47."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) pc sp))
  (crusoe-reset cpu)
  (setf (crusoe-pc cpu) pc
        (crusoe-npc cpu) pc)
  (crusoe-set-r cpu +reg-sp+ sp)
  (crusoe-commit cpu)
  nil)
