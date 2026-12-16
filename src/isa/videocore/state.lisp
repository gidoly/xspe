;;;; state.lisp - VideoCore IV architectural state, SR flags, condition codes, and memory helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.videocore)

(defconstant +exc-none+    0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-bkpt+    2)
(defconstant +exc-swi+     3)
(defconstant +exc-sleep+   4)

;; SR (r30) flag bit positions: UIS- ---- ---- ---- ---- ---- --cb ZNCV
(defconstant +sr-v+ 0)
(defconstant +sr-c+ 1)
(defconstant +sr-n+ 2)
(defconstant +sr-z+ 3)
(defconstant +sr-s+ 29)
(defconstant +sr-i+ 30)
(defconstant +sr-u+ 31)

(defstruct (vc4-cpu (:conc-name vc4-cpu-))
  (r       (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  (preg    (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  (pc      0 :type u32)
  (npc     0 :type u32)
  (exc     0 :type u8)
  (exc-vec 0 :type u8)
  (stop    0 :type u8))

(defregs vc4-cpu
  (gpr :count 32 :width 32 :role :gpr :slot vc4-cpu-r))

(defcontrol vc4-cpu
  :pc (vc4-cpu-pc cpu)
  :npc (vc4-cpu-npc cpu)
  :addr-width 32
  :insn-bytes :variable
  :rel-base :pc)

(defexceptions vc4-cpu
  :place (vc4-cpu-exc cpu)
  :exit (return-from vc4-sem 0)
  :kinds ((:illegal +exc-illegal+)
          (:bkpt +exc-bkpt+)
          (:swi +exc-swi+)
          (:sleep +exc-sleep+)))

(defmem vc4-cpu :order :le :addr-width 32)

(defun vc4-reg (cpu idx)
  "Read scalar register IDX (r31 returns current PC; r30 is SR)."
  (declare (type vc4-cpu cpu) (type u8 idx))
  (let ((i (logand idx 31)))
    (declare (type u8 i))
    (if (= i 31)
        (vc4-cpu-pc cpu)
        (aref (vc4-cpu-r cpu) i))))

(defun vc4-set-reg (cpu idx val)
  "Write 32-bit VAL to scalar register IDX (r31 updates NPC)."
  (declare (type vc4-cpu cpu) (type u8 idx) (type u32 val))
  (let ((i (logand idx 31))
        (v (wrap 32 val)))
    (declare (type u8 i) (type u32 v))
    (if (= i 31)
        (setf (vc4-cpu-npc cpu) v)
        (setf (aref (vc4-cpu-r cpu) i) v))
    v))

(defun vc4-sr (cpu)
  "Return status register r30."
  (declare (type vc4-cpu cpu))
  (aref (vc4-cpu-r cpu) 30))

(defun vc4-set-sr (cpu val)
  "Write 32-bit status register r30."
  (declare (type vc4-cpu cpu) (type u32 val))
  (setf (aref (vc4-cpu-r cpu) 30) (wrap 32 val)))

(defun vc4-set-zncv (cpu z n c v)
  "Update Z, N, C, V bits (3..0) of SR while preserving upper bits."
  (declare (type vc4-cpu cpu) (type u8 z n c v))
  (let ((sr (logand (vc4-sr cpu) #xFFFFFFF0))
        (flags (logior (ash (logand z 1) +sr-z+)
                       (ash (logand n 1) +sr-n+)
                       (ash (logand c 1) +sr-c+)
                       (logand v 1))))
    (declare (type u32 sr flags))
    (vc4-set-sr cpu (logior sr flags))))

(defun vc4-cond-p (sr cc)
  "Evaluate 4-bit VideoCore IV condition code CC against SR (Z=3, N=2, C=1, V=0)."
  (declare (type u32 sr) (type u8 cc))
  (let ((v (logand (ash sr (- +sr-v+)) 1))
        (c (logand (ash sr (- +sr-c+)) 1))
        (n (logand (ash sr (- +sr-n+)) 1))
        (z (logand (ash sr (- +sr-z+)) 1)))
    (declare (type u8 v c n z))
    (case (logand cc 15)
      (0  (= z 1))
      (1  (= z 0))
      (2  (= c 1))
      (3  (= c 0))
      (4  (= n 1))
      (5  (= n 0))
      (6  (= v 1))
      (7  (= v 0))
      (8  (and (= c 0) (= z 0)))
      (9  (or (/= c 0) (/= z 0)))
      (10 (= n v))
      (11 (/= n v))
      (12 (and (= z 0) (= n v)))
      (13 (or (/= z 0) (/= n v)))
      (14 t)
      (t  nil))))

(defun vc4-rd8 (addr)
  (declare (type u32 addr))
  (with-isa (videocore) (mem 8 addr)))

(defun vc4-rd16 (addr)
  (declare (type u32 addr))
  (with-isa (videocore) (mem 16 addr)))

(defun vc4-rd32 (addr)
  (declare (type u32 addr))
  (with-isa (videocore) (mem 32 addr)))

(defun vc4-wr8 (addr val)
  (declare (type u32 addr val))
  (with-isa (videocore) (set-mem 8 addr (logand val #xFF))))

(defun vc4-wr16 (addr val)
  (declare (type u32 addr val))
  (with-isa (videocore) (set-mem 16 addr (logand val #xFFFF))))

(defun vc4-wr32 (addr val)
  (declare (type u32 addr val))
  (with-isa (videocore) (set-mem 32 addr (wrap 32 val))))

(defun vc4-width-shift (ww)
  "Byte scale log2 for indexed load/store width WW (0->4B, 1->2B, 2->1B, 3->2B/1B)."
  (declare (type u8 ww))
  (case (logand ww 3)
    (0 2)
    (1 1)
    (2 0)
    (t 1)))

(defun vc4-load-w (ww addr)
  "Load according to 2-bit VideoCore IV width WW (0=u32, 1=u16, 2=u8, 3=s16)."
  (declare (type u8 ww) (type u32 addr))
  (case (logand ww 3)
    (0 (vc4-rd32 addr))
    (1 (vc4-rd16 addr))
    (2 (vc4-rd8 addr))
    (t (wrap 32 (sext 16 (vc4-rd16 addr))))))

(defun vc4-store-w (cpu rd ww addr)
  "Store according to 2-bit VideoCore IV width WW (0=u32, 1=u16, 2=u8, 3=ldsb -> load s8 to RD)."
  (declare (type vc4-cpu cpu) (type u8 rd ww) (type u32 addr))
  (case (logand ww 3)
    (0 (vc4-wr32 addr (vc4-reg cpu rd)))
    (1 (vc4-wr16 addr (vc4-reg cpu rd)))
    (2 (vc4-wr8  addr (vc4-reg cpu rd)))
    ;; In VideoCore IV, st<ww=11> is ldsb rd, (addr)
    (t (vc4-set-reg cpu rd (wrap 32 (sext 8 (vc4-rd8 addr)))))))
