;;;; mem.lisp - load/store unit (LSU) and gated store buffer for Transmeta Crusoe VLIW.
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

(defun crusoe-exec-lsu (cpu word r-snap w-idx w-reg w-val)
  "Execute one LSU atom; append any register write into W-REG/W-VAL[W-IDX] -> 0 or 1."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) word)
           (type (simple-array (unsigned-byte 32) (64)) r-snap w-val)
           (type (simple-array (unsigned-byte 8) (64)) w-reg)
           (type (unsigned-byte 8) w-idx))
  (let ((op (logand (ash word -20) #x1FF))
        (rd (logand (ash word -14) #x3F))
        (ra (logand (ash word -8) #x3F))
        (rb (logand (ash word -2) #x3F))
        (w (logand word 3)))
    (declare (type (unsigned-byte 16) op)
             (type (unsigned-byte 8) rd ra rb w))
    (when (or (= op #x03B)
              (and (= op #x02C) (= rd 0) (= ra 0) (= rb 0) (= w 3)))
      (return-from crusoe-exec-lsu 0))
    (let ((base (if (>= rb 63) 0 (aref r-snap rb)))
          (val-ra (if (>= ra 63) 0 (aref r-snap ra))))
      (declare (type (unsigned-byte 32) base val-ra))
      (if (= (logand op 3) 3)
          (let* ((imm8 (logand word #xFF))
                 (soff (if (>= imm8 #x80) (- imm8 #x100) imm8))
                 (eff (wrap 32 (+ base soff))))
            (declare (type (unsigned-byte 8) imm8)
                     (type (signed-byte 32) soff)
                     (type (unsigned-byte 32) eff))
            (cond ((or (= op #x043) (= op #x053) (= op #x08B))
                   (setf (aref w-reg w-idx) rd
                         (aref w-val w-idx) (crusoe-lsu-read cpu (logand ra 7) eff 3))
                   1)
                  ((or (= op #x047) (= op #x08F))
                   (crusoe-lsu-store cpu rd eff val-ra 3)
                   0)
                  (t
                   (setf (crusoe-exc cpu) +exc-unimplemented+
                         (crusoe-exc-arg cpu) word)
                   0)))
          (cond ((or (= op #x050) (= op #x040) (= op #x058))
                 (let ((v (crusoe-lsu-read cpu (logand ra 7) base w)))
                   (declare (type (unsigned-byte 32) v))
                   (setf (aref w-reg w-idx) rd
                         (aref w-val w-idx) (if (= op #x058) (wrap 32 (ash v 16)) v))
                   1))
                ((or (= op #x044) (= op #x054))
                 (crusoe-lsu-store cpu rd base val-ra w)
                 0)
                ((or (= op #x010) (= op #x008) (= op #x018))
                 (setf (aref w-reg w-idx) rd
                         (aref w-val w-idx) base)
                 1)
                (t
                 (setf (crusoe-exc cpu) +exc-unimplemented+
                       (crusoe-exc-arg cpu) word)
                 0))))))
