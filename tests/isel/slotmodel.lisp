;;;; slotmodel.lisp - a host's vector slots as regclass's file model (src/isel/slotmodel.lisp), solved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On the pinned selection (every feature, x86v4's costs), with a register move and a spill priced by the
;;;; same model (MOVDQA; a MOVDQU store and load):
;;;;   - x86-64 with AVX-512: :vec xmm0-15, :wide xmm16-31, :park the proved lanes of the family (ymmh0-15
;;;;     via VEXTRACTF128/VINSERTF128, ymmh16-31 via VEXTRACTI32X4/VINSERTI32X4; zmmh's two lanes dropped
;;;;     while no proved EVEX.512 form reaches them); 23 128-bit temporaries live at once, each read three
;;;;     times by any form: 16 in :vec, 7 in :wide (a move there and back is cheaper than a lane's get or
;;;;     memory), none spilled;
;;;;   - the same with a model without AVX-512: no :wide; the 7 go to the cheaper of :park and memory;
;;;;   - A64 (AAPCS64): :vec V0-7 and V16-31, 24 units, the low halves of V8-V15 kept across a call.
;;;; Each problem solved by both backends of SOLVE-REGISTER-PLACEMENT: :search (regclass.lisp's) and :sat, the
;;;; exact 0-1 problem on satcore (placesat.lisp), which proves its answer the least cost. Then the live
;;;; ranges: 40 temporaries in 4 waves of 10 that do not overlap, all in :vec (:sat: capacity at each point).
(in-package :isel)
(defparameter *move* (isa.x86::x86-form-cost-units 'isa.x86::movdqa.xmm.xmm/m128))
(defparameter *spill* (+ (isa.x86::x86-form-cost-units 'isa.x86::movdqu.xmm/m128.xmm)
                         (isa.x86::x86-form-cost-units 'isa.x86::movdqu.xmm.xmm/m128)))
(format t "prices: move ~D, spill ~D~%" *move* *spill*)
(defun show-model (what m)
  (format t "~A:~%" what)
  (dolist (f (getf m :files))
    (format t "  ~(~S~) ~D bits, ~D homes: ~(~{~A~^ ~}~)~%" (getf f :name) (getf f :width) (getf f :capacity)
            (getf f :regs)))
  (format t "  moves ~(~S~), spill ~D~%" (getf m :moves) (getf m :spill-cost)))
(defun temps (n uses)
  (loop for i below n collect (make-guest-reg-profile :name (intern (format nil "T~D" i) :keyword) :width 128
                                                      :uses uses)))
(defun show-solution (what m profiles &optional (backend :search))
  (let* ((r (solve-register-placement m profiles :backend backend))
         (by (make-hash-table)))
    (dolist (a (getf r :assignments)) (incf (gethash (getf a :file) by 0)))
    (format t "~A, ~(~S~): total ~D, spills ~D;~{ ~(~S~) ~D~}~%" what backend (getf r :total-cost) (getf r :spills)
            (loop for f in '(:vec :wide :park :park-2 :spill) when (gethash f by) append (list f (gethash f by))))))
(with-isel-host ((isel-host :x86))
  (let ((m (slot-file-model 'isa.x86::x86 'isa.x86::xmm :model 'isa.x86::host :abi 'core::sysv-x86-64
                            :host (isel-host :x86) :move *move* :spill *spill*)))
    (show-model "x86-64, AVX-512" m)
    (show-solution "23 temporaries, 3 uses each" m (temps 23 '((:vec . 3))))
    (show-solution "23 temporaries, 3 uses each" m (temps 23 '((:vec . 3))) :sat)
    (show-solution "40 temporaries in 4 waves of 10" m
                   (loop for i below 40
                         collect (make-guest-reg-profile :name (intern (format nil "W~D" i) :keyword) :width 128
                                                         :uses '((:vec . 3)) :live-start (* 10 (floor i 10))
                                                         :live-end (+ 9 (* 10 (floor i 10)))))
                   :sat)
    (show-solution "40 temporaries in 4 waves of 10" m
                   (loop for i below 40
                         collect (make-guest-reg-profile :name (intern (format nil "W~D" i) :keyword) :width 128
                                                         :uses '((:vec . 3)) :live-start (* 10 (floor i 10))
                                                         :live-end (+ 9 (* 10 (floor i 10)))))))
  (let ((m-hi (slot-file-model 'isa.x86::x86 'isa.x86::xmm :model 'isa.x86::host :abi 'core::sysv-x86-64
                               :host (isel-host :x86) :move *move* :spill 3000)))
    (show-solution "64 temporaries, 1 use each (spill 3000)" m-hi (temps 64 '((:vec . 1))))
    (show-solution "64 temporaries, 1 use each (spill 3000)" m-hi (temps 64 '((:vec . 1))) :sat))
  (let* ((base-host (isel-host :x86))
         (base-forms (funcall (host-entry base-host :lane-forms)))
         (zmm-forms (list (list 'zmm-extract-128 1200 '(dst . 128) '((src . 512)) 'imm
                                (lambda (i) `(bit-field src ,(* 128 i) 128)) 32)
                          (list 'zmm-insert-128 1200 '(dst . 512) '((dst . 512) (src . 128)) 'imm
                                (lambda (i) `(dpb src (byte 128 ,(* 128 i)) dst)) 32)))
         (syn-host (list* :lane-forms (lambda () (append base-forms zmm-forms)) base-host))
         (m-zmm (slot-file-model 'isa.x86::x86 'isa.x86::xmm :model 'isa.x86::host :abi 'core::sysv-x86-64
                                 :host syn-host :move *move* :spill 3000)))
    (show-model "x86-64, AVX-512 with zmmh lane forms" m-zmm)
    (show-solution "128 temporaries, 1 use each (spill 3000)" m-zmm (temps 128 '((:vec . 1))))
    (show-solution "128 temporaries, 1 use each (spill 3000)" m-zmm (temps 128 '((:vec . 1))) :sat))
  (let ((m (slot-file-model 'isa.x86::x86 'isa.x86::xmm :model nil :abi 'core::sysv-x86-64
                            :host (isel-host :x86) :move *move* :spill *spill*)))
    (show-model "x86-64, a model without AVX-512" m)
    (show-solution "23 temporaries, 3 uses each" m (temps 23 '((:vec . 3))))
    (show-solution "23 temporaries, 3 uses each" m (temps 23 '((:vec . 3))) :sat)))
(let ((m (slot-file-model 'isa.a64::a64 'isa.a64::vreg :abi 'core::aapcs64 :move 1 :spill 10)))
  (show-model "A64, AAPCS64" m)
  (show-solution "30 temporaries, 1 use each" m (temps 30 '((:vec . 1))))
  (show-solution "30 temporaries, 1 use each" m (temps 30 '((:vec . 1))) :sat))
