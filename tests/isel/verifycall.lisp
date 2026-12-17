;;;; verifycall.lisp - verify-plans compares declared :registers (:write ...) files between cpu and cpu-call.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defstruct (vcall (:conc-name vcall-))
  (gpr (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (aux (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (sr 0 :type (unsigned-byte 32))
  (other (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (pc 0 :type (unsigned-byte 16))
  (npc 0 :type (unsigned-byte 16)))

(defisa vcall :width 16 :endian :little :state vcall)
(defregs vcall
  (gpr :count 4 :width 32 :zero 0 :role :gpr)
  (aux :count 4 :width 32)
  (sr :width 32)
  (other :count 4 :width 32))
(defcontrol vcall :pc (vcall-pc cpu) :npc (vcall-npc cpu) :addr-width 16 :insn-bytes 2)

(defcall vcall-set-aux (cpu vcall) ((idx u8) (val u32)) u32
  (:memory nil :channels nil :blocking nil
   :registers (:read (aux sr) :write (aux sr))
   :flags nil :end-block nil
   :doc "Mutate aux[idx] and sr, returning val + 1.")
  (setf (aref (vcall-aux cpu) (logand idx 3)) val)
  (setf (vcall-sr cpu) (wrap 32 (+ val 3)))
  (wrap 32 (+ val 1)))

(defcall vcall-noop (cpu vcall) ((idx u8) (val u32)) u32
  (:memory nil :channels nil :blocking nil
   :registers (:read (aux sr) :write (aux sr))
   :flags nil :end-block nil
   :doc "Declare :write (aux sr) and return val + 1 without performing the register writes.")
  (wrap 32 (+ val 1 (logand idx 0))))

(definsn vcall caux "0001 rd:2 ra:2 rb:2 000000"
  (set-reg gpr rd (vcall-set-aux cpu (wrap 8 (reg gpr ra)) (reg gpr rb))))

(definsn vcall badother "0010 rd:2 ra:2 rb:2 000000"
  (set-reg other (wrap 2 (reg gpr ra)) (reg gpr rb))
  (set-reg gpr rd (vcall-set-aux cpu (wrap 8 (reg gpr ra)) (reg gpr rb))))

(in-package :isel)

(let* ((*seed* 12345)
       (isa 'core::vcall)
       (caux (find-insn isa 'core::caux))
       (badother (find-insn isa 'core::badother))
       (host (list :tiles (lambda () nil)
                   :projections (lambda () nil)
                   :operand (lambda (k e) (declare (ignore k)) e)))
       (sl (guest-slots isa))
       (fl (guest-files isa))
       (keep-plans
         (list (cons '(:call-arg core::vcall-set-aux 0 8) '(:leaf (wrap 8 (:reg core::ra))))
               (cons '(:call-arg core::vcall-set-aux 1 32) '(:leaf (:reg core::rb)))
               (cons '(:call core::vcall-set-aux) '(:call core::vcall-set-aux))
               (cons '(:gpr core::rd) '(:leaf (:call-result core::vcall-set-aux 32)))))
       (drop-write-plans
         (list (cons '(:call-arg core::vcall-noop 0 8) '(:leaf (wrap 8 (:reg core::ra))))
               (cons '(:call-arg core::vcall-noop 1 32) '(:leaf (:reg core::rb)))
               (cons '(:call core::vcall-noop) '(:call core::vcall-noop))
               (cons '(:gpr core::rd) '(:leaf (:call-result core::vcall-noop 32)))))
       (drop-call-plans
         (list (cons '(:gpr core::rd) '(:leaf (wrap 32 (+ (:reg core::rb) 1)))))))
  (flet ((check (label insn plans want-ok files slots)
           (multiple-value-bind (ok applied)
               (verify-plans insn plans 8 :guards '((/= core::rd 0))
                                          :host host :slots slots :files files)
             (unless (and (= applied 8)
                          (if want-ok (= ok applied) (< ok applied)))
               (error "verifycall ~A failed: ok=~D applied=~D (expected ~:[fail~;8/8~])"
                      label ok applied want-ok))
             (format t "~A: ~D/~D~%" label ok applied))))
    ;; (a) Plan calls vcall-set-aux and keeps the :registers (:write (aux sr)) writes -> passes
    (check "keep-write" caux keep-plans t fl sl)
    ;; Also passes when written register file is not in :files (cpu vs cpu-call still checked)
    (check "keep-write-no-files" caux keep-plans t nil nil)
    ;; (b) Plan calls vcall-noop (drops the aux/sr writes, same return value) -> fails
    (check "drop-write" caux drop-write-plans nil fl sl)
    ;; (b2) Plan drops the :call completely -> fails
    (check "drop-call" caux drop-call-plans nil fl sl)
    ;; (c) Guest mutates undeclared register file OTHER -> fails
    (check "undeclared-reg-write" badother keep-plans nil fl sl)
    (format t "PASS~%")))
