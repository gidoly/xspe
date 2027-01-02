;;;; grvfew.lisp - pure :core tests for DEFINE-GRV-RA-FEW refusal and boundary guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defvar *tf-checks* 0)
(defun tf-check (cond msg)
  (unless cond (error "core_grvfew FAIL: ~A" msg))
  (incf *tf-checks*))

(declaim (type (simple-array u32 (64)) *tf-place*)
         (type u32 *tf-hi* *tf-refused* *tf-take-i* *tf-take-mode*))
(defvar *tf-place* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *tf-hi* 10)
(defvar *tf-refused* 0)
(defvar *tf-take-i* 0)
(defvar *tf-take-mode* 0)

(defun tf-take-one ()
  (let ((i *tf-take-i*))
    (declare (type u32 i))
    (setq *tf-take-i* (+ i 1))
    (case *tf-take-mode*
      (0 +grv-none+)
      (1 (if (= i 0) 10 +grv-none+))
      (2 (if (= i 0) 10 12))
      (t (+ 10 i)))))

(define-grv-ra-few tf
  :member ((x) (progn x 1)) :reg ((x) (aref *tf-place* x))
  :lo 4 :hi *tf-hi* :step 2 :size 32 :per-reg 4 :regs 4
  :take (() (tf-take-one))
  :load ((d r s) (progn d r s nil))
  :store ((r s d) (progn r s d nil))
  :copy ((d s) (progn d s nil))
  :note ((d) (progn d nil))
  :refuse (() (setq *tf-refused* 1) nil))

(defun tf-setup (n hi mode)
  (declare (type u32 n hi mode))
  (setq *tf-hi* hi *tf-refused* 0 *tf-take-i* 0 *tf-take-mode* mode)
  (tf-reset)
  (dotimes (i n)
    (setf (aref *grv-p-pos* i) i
          (aref *grv-p-end* i) 100
          (aref *tf-place* i) 0)
    (tf-met i))
  nil)

;; 1. TAKE returns +GRV-NONE+ at i = 0 with nreg = 1 (room = 3, 4 live -> 3 spilled -> 1 reg)
(tf-setup 4 10 0)
(tf-plan)
(tf-check (and (= *tf-refused* 0) (= *tf-nreg* 1)) "plan needs 1 spill register")
(tf-start)
(tf-check (and (= *tf-refused* 1) (= *tf-nreg* 0) (= *tf-reg* 0))
          "start refuses +GRV-NONE+ at i=0 without keeping #xFFFFFFFF")

;; 2. TAKE returns +GRV-NONE+ at i = 1 with nreg = 2 (room = 3, 6 live -> 5 spilled -> 2 regs)
(tf-setup 6 10 1)
(tf-plan)
(tf-check (and (= *tf-refused* 0) (= *tf-nreg* 2)) "plan needs 2 spill registers")
(tf-start)
(tf-check (and (= *tf-refused* 1) (= *tf-nreg* 0)) "start refuses +GRV-NONE+ at i=1")

;; 3. TAKE returns non-contiguous registers (10, 12)
(tf-setup 6 10 2)
(tf-plan)
(tf-start)
(tf-check (and (= *tf-refused* 1) (= *tf-nreg* 0)) "start refuses non-contiguous registers")

;; 4. TAKE returns contiguous registers (10, 11)
(tf-setup 6 10 3)
(tf-plan)
(tf-start)
(tf-check (and (= *tf-refused* 0) (= *tf-nreg* 2) (= *tf-reg* 10))
          "start accepts contiguous registers")

;; 5. hi < lo with live members refuses without u32 underflow
(tf-setup 1 2 3)
(tf-plan)
(tf-check (and (= *tf-refused* 1) (= *tf-nreg* 0)) "plan refuses hi < lo with live member")

;; 6. hi < lo with zero members does not refuse
(tf-setup 0 2 3)
(tf-plan)
(tf-check (and (= *tf-refused* 0) (= *tf-nreg* 0)) "plan accepts hi < lo with no members")

;; 7. room < 2 (room = 1, hi = 6, lo = 4, step = 2) with 2 live members refuses without u32 underflow
(tf-setup 2 6 3)
(tf-plan)
(tf-check (and (= *tf-refused* 1) (= *tf-nreg* 0)) "plan refuses overflow when room < 2")

;; 8. room = 1 with 1 live member fits without spilling
(tf-setup 1 6 3)
(tf-plan)
(tf-check (and (= *tf-refused* 0) (= *tf-nreg* 0)) "plan accepts 1 live member in room = 1")

(format t "core_grvfew: ~D checks passed~%" *tf-checks*)
