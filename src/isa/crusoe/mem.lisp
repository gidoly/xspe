;;;; mem.lisp - load/store unit (LSU) core:definsn semantics and gated store buffer for Crusoe VLIW.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defcrusoe lsu-xlate   :lsu #x010 :register  t   "xlate_x86 (hardware-verified)")
(defcrusoe lsu-probe   :lsu #x008 :register  nil "probe_x86 (UNVERIFIED CMS image)")
(defcrusoe lsu-probe2  :lsu #x018 :register  nil "probe_x86_2 (UNVERIFIED CMS image)")
(defcrusoe lsu-nop     :lsu #x03B :immediate nil "nop.lsu filler")
(defcrusoe lsu-ld2     :lsu #x040 :register  t   "ld_2 (hardware-verified selector-6 read)")
(defcrusoe lsu-ldi2    :lsu #x043 :immediate nil "ldi_2 (UNVERIFIED CMS image)")
(defcrusoe lsu-st      :lsu #x044 :register  t   "st (hardware-verified)")
(defcrusoe lsu-sti     :lsu #x047 :immediate nil "sti (UNVERIFIED CMS image)")
(defcrusoe lsu-ld      :lsu #x050 :register  t   "ld (hardware-verified)")
(defcrusoe lsu-ldi     :lsu #x053 :immediate nil "ldi (UNVERIFIED CMS image)")
(defcrusoe lsu-st2     :lsu #x054 :register  nil "st_2 (UNVERIFIED CMS image)")
(defcrusoe lsu-ldhi    :lsu #x058 :register  nil "ld_hi (UNVERIFIED CMS image)")
(defcrusoe lsu-ldi3    :lsu #x08B :immediate nil "ldi_3 (UNVERIFIED CMS image)")
(defcrusoe lsu-sti2    :lsu #x08F :immediate nil "sti_2 (UNVERIFIED CMS image)")

(defun crusoe-lsu-read (cpu space addr width)
  "Read from Crusoe space SPACE (#psr cell or flat memory) with misaligned shift."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 8) space width)
           (type (unsigned-byte 32) addr))
  (if (= space +sel-psr+)
      (aref (crusoe-psr-cells cpu) (logand (ash addr -2) 63))
      (cond ((= width 0) (crusoe-mem-r8 cpu addr))
            ((= width 1) (crusoe-mem-r16 cpu addr))
            (t (let* ((aligned (logand addr #xFFFFFFFC))
                      (sh (* 8 (logand addr 3)))
                      (w (crusoe-mem-r32 cpu aligned)))
                 (declare (type (unsigned-byte 32) aligned sh w))
                 (if (= sh 0) w (ash w (- sh))))))))

(defun crusoe-lsu-store (cpu sel addr val width)
  "Execute or buffer (#b) an LSU store into space (sel & 7)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 8) sel width)
           (type (unsigned-byte 32) addr val))
  (let ((space (logand sel 7))
        (cnt (crusoe-sb-count cpu)))
    (declare (type (unsigned-byte 8) space cnt))
    (if (and (/= (logand sel +sel-buffered+) 0)
             (< cnt +crusoe-sb-max+))
        (progn
          (setf (aref (crusoe-sb-addr cpu) cnt) addr
                (aref (crusoe-sb-val cpu) cnt) val
                (aref (crusoe-sb-space cpu) cnt) space
                (aref (crusoe-sb-width cpu) cnt) width
                (crusoe-sb-count cpu) (+ cnt 1)))
        (if (= space +sel-psr+)
            (setf (aref (crusoe-psr-cells cpu) (logand (ash addr -2) 63)) val)
            (cond ((= width 0) (crusoe-mem-w8 cpu addr (logand val #xFF)))
                  ((= width 1) (crusoe-mem-w16 cpu addr (logand val #xFFFF)))
                  (t (crusoe-mem-w32 cpu addr val))))))
  nil)

;;; ---- Declarative core:definsn LSU Table (34-bit: slot [33:32] = 10, atom [31:0]) ----------------

(defmacro def-crusoe-lsu-ops (prefix ops doc &body body)
  `(progn
     ,@(mapcar (lambda (op)
                 (let ((name (crusoe-sym prefix "-" (format nil "~3,'0X" op))))
                   `(definsn crusoe ,name ,(format nil "10 --- ~9,'0B rd:6 ra:6 rb:6 w:2" op)
                      (:doc ,(format nil "~A (#x~3,'0X)" doc op))
                      (let* ((imm8 (logior (ash rb 2) w))
                             (base (crusoe-snap-get cpu rb))
                             (val-ra (crusoe-snap-get cpu ra))
                             (op-const ,op))
                        (declare (type (unsigned-byte 8) imm8)
                                 (type (unsigned-byte 16) op-const)
                                 (type (unsigned-byte 32) base val-ra)
                                 (ignorable imm8 base val-ra op-const))
                        ,@body)
                      nil)))
               ops)))

(definsn crusoe lsu-nop-filler "10 --- 000111011 rd:6 ra:6 rb:6 w:2"
  (:doc "LSU filler NOP (#x03B)")
  nil)

(definsn crusoe lsu-nop-02c "10 --- 000101100 000000 000000 000000 11"
  (:doc "LSU nop (#x02C, rd=ra=rb=0, w=3)")
  nil)

(def-crusoe-lsu-ops lsu-ldi (#x043 #x053 #x08B) "LSU immediate-offset load"
  (let* ((soff (if (>= imm8 #x80) (- imm8 #x100) imm8))
         (eff (wrap 32 (+ base soff))))
    (declare (type (signed-byte 32) soff) (type (unsigned-byte 32) eff))
    (setf (crusoe-atom-wrote cpu) 1
          (crusoe-atom-wreg cpu) rd
          (crusoe-atom-wval cpu) (crusoe-lsu-read cpu (logand ra 7) eff 3))))

(def-crusoe-lsu-ops lsu-sti (#x047 #x08F) "LSU immediate-offset store"
  (let* ((soff (if (>= imm8 #x80) (- imm8 #x100) imm8))
         (eff (wrap 32 (+ base soff))))
    (declare (type (signed-byte 32) soff) (type (unsigned-byte 32) eff))
    (crusoe-lsu-store cpu rd eff val-ra 3)))

(def-crusoe-lsu-ops lsu-ld (#x040 #x050 #x058) "LSU register load / ld_hi"
  (let ((v (crusoe-lsu-read cpu (logand ra 7) base w)))
    (declare (type (unsigned-byte 32) v))
    (setf (crusoe-atom-wrote cpu) 1
          (crusoe-atom-wreg cpu) rd
          (crusoe-atom-wval cpu) (if (= op-const #x058) (wrap 32 (ash v 16)) v))))

(def-crusoe-lsu-ops lsu-st (#x044 #x054) "LSU register store"
  (crusoe-lsu-store cpu rd base val-ra w))

(def-crusoe-lsu-ops lsu-xlate (#x008 #x010 #x018) "LSU xlate / probe"
  (setf (crusoe-atom-wrote cpu) 1
        (crusoe-atom-wreg cpu) rd
        (crusoe-atom-wval cpu) base))
