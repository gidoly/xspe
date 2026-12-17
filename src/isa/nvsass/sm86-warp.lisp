;;;; warp.lisp - SM86 warp collective operations: SHFL, VOTE, UVOTE, MATCH, REDUX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Semantics from ScarletNX's Sail ([SCARLETNX] sm86.sail: Shfl, Vote,
;;;; execute_MATCH, execute_REDUX) and SM86_UNIFORM_GUARD ([SCARLETNX]
;;;; sm86.h: UVOTE and REDUX use regular PR guards).
;;;;
;;;; * Multi-lane runs via SM86-WARP-STEP populate *SM86-WARP-ACTIVE*,
;;;;   *SM86-WARP-P0*, *SM86-WARP-R0*, and *SM86-WARP-R1* before stepping
;;;;   each lane cleanly so in-place destinations never race.
;;;; * Single-lane calls (SM86-EXECUTE with *SM86-WARP-ACTIVE* = 0) execute
;;;;   against the lane's own bit (ash 1 lane) / register values.
;;;; * UNVERIFIED: Inactive SHFL source lane behavior and full hardware edge
;;;;   masks inferred from ScarletNX's Sail / PTX shfl.sync.

(in-package :isa.nvsass)

;;; ---- SHFL ([sm86.sail] Shfl) ----------------------------------------------------

(defmacro shfl-body (b-imm c-reg)
  `(let* ((mode f58w2)
          (cval ,(if c-reg '(reg gpr f64w8) 'f40w13))
          (b ,(if b-imm 'f53w5 '(reg gpr f32w8)))
          (lane (logand (sm86-lane cpu) 31))
          (seg (logand (ash cval -8) 31))
          (not-seg (logandc2 31 seg))
          (min-lane (logand lane seg))
          (max-lane (logior min-lane (logand cval not-seg)))
          (j (case mode
               (0 (logior min-lane (logand b not-seg)))
               (1 (- lane b))
               (2 (+ lane b))
               (t (logxor lane b))))
          (ok (b2i (if (= mode 1) (>= j max-lane) (<= j max-lane))))
          (src-lane (wrap 5 j))
          (val (reg gpr ra))
          (got (if (and (/= *sm86-warp-active* 0)
                        (= (bit-at *sm86-warp-active* src-lane) 1))
                   (aref *sm86-warp-r0* src-lane)
                   val)))
     (declare (type (signed-byte 64) j))
     (set-reg gpr rd (if (= ok 1) got val))
     (set-pred f81w3 ok)))

;; UNVERIFIED: Lone/inactive target lane falls back to invoking lane's own Ra.
(defsm86 shfl-ii (:doc "SHFL (imm, imm): warp lane shuffle") (shfl-body t nil))
(defsm86 shfl-ri (:doc "SHFL (reg, imm): warp lane shuffle") (shfl-body nil nil))
(defsm86 shfl-ir (:doc "SHFL (imm, reg): warp lane shuffle") (shfl-body t t))
(defsm86 shfl-rr (:doc "SHFL (reg, reg): warp lane shuffle") (shfl-body nil t))

;;; ---- VOTE and UVOTE ([sm86.sail] Vote) ------------------------------------------

(defmacro vote-body (uniform-p dst-reg)
  `(if (> f72w2 2)
       (raise :not-described)
       (let* ((lane-bit (ash 1 (logand (sm86-lane cpu) 31)))
              (active (if (/= *sm86-warp-active* 0) *sm86-warp-active* lane-bit))
              (pbit (pred-at 0 f87w3 b90))
              (ballot (if (/= *sm86-warp-active* 0)
                          (logand *sm86-warp-p0* active)
                          (if (= pbit 1) lane-bit 0)))
              (all (= ballot active))
              (none (= ballot 0))
              (res (b2i (case f72w2
                          (0 all)
                          (1 (not none))
                          (t (or all none))))))
         ,(if uniform-p
              `(progn (set-reg ugpr ,dst-reg ballot)
                      (set-upred f81w3 res))
              `(progn (set-reg gpr ,dst-reg ballot)
                      (set-pred f81w3 res))))))

(defsm86 vote (:doc "VOTE: warp predicate ballot into Rd and reduction into pred-d") (vote-body nil rd))
(defsm86 uvote (:doc "UVOTE: warp predicate ballot into URd and reduction into UP") (vote-body t f16w6))

;;; ---- MATCH ([sm86.sail] execute_MATCH) ------------------------------------------

(defsm86 match (:doc "MATCH: mask of active warp lanes sharing Ra (or 64-bit pair)")
  (let* ((any (= b79 1))
         (pair (= b73 1))
         (lo (reg gpr ra))
         (hi (if pair (reg gpr (if (< ra 255) (+ ra 1) 255)) 0))
         (lane-bit (ash 1 (logand (sm86-lane cpu) 31)))
         (active (if (/= *sm86-warp-active* 0) *sm86-warp-active* lane-bit))
         (m (if (= *sm86-warp-active* 0)
                active
                (let ((acc 0))
                  (declare (type (unsigned-byte 32) acc))
                  (dotimes (j +warp+)
                    (when (and (= (bit-at active j) 1)
                               (= (aref *sm86-warp-r0* j) lo)
                               (or (not pair) (= (aref *sm86-warp-r1* j) hi)))
                      (setf acc (logior acc (ash 1 j)))))
                  acc))))
    (if any
        (set-reg gpr rd m)
        (let ((all (= m active)))
          (set-reg gpr rd (if all m 0))
          (set-pred f81w3 (b2i all))))))

;;; ---- REDUX ([sm86.sail] execute_REDUX) ------------------------------------------

(defun redux-combine (how is-signed a b)
  (declare (type (unsigned-byte 3) how) (type (unsigned-byte 1) is-signed)
           (type (unsigned-byte 32) a b))
  (case how
    (0 (logand a b))
    (1 (logior a b))
    (2 (logxor a b))
    (3 (wrap 32 (+ a b)))
    (4 (if (= is-signed 1) (if (< (sext 32 a) (sext 32 b)) a b) (min a b)))
    (t (if (= is-signed 1) (if (> (sext 32 a) (sext 32 b)) a b) (max a b)))))

;; UNVERIFIED: Hardware warp reduction over active lanes cleanly handles sparse masks.
(defsm86 redux (:doc "REDUX: reduce Ra across active warp lanes into URd")
  (if (> f78w3 5)
      (raise :not-described)
      (if (= *sm86-warp-active* 0)
          (set-reg ugpr f16w6 (reg gpr ra))
          (let ((first 1) (acc 0))
            (declare (type (unsigned-byte 1) first) (type (unsigned-byte 32) acc))
            (dotimes (j +warp+)
              (when (= (bit-at *sm86-warp-active* j) 1)
                (let ((v (aref *sm86-warp-r0* j)))
                  (declare (type (unsigned-byte 32) v))
                  (if (= first 1)
                      (setf acc v first 0)
                      (setf acc (redux-combine f78w3 b73 acc v))))))
            (set-reg ugpr f16w6 acc)))))
