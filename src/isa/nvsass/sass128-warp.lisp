;;;; sass128-warp.lisp - Unified 128-bit NVSASS warp collective operations: SHFL, VOTE, UVOTE, MATCH, REDUX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Semantics from ScarletNX's Sail ([SCARLETNX] sm86.sail: Shfl, Vote,
;;;; execute_MATCH, execute_REDUX, shared by Ampere/Ada/Blackwell 128-bit SASS)
;;;; and SM86_UNIFORM_GUARD ([SCARLETNX] sm86.h: UVOTE and REDUX use regular PR guards).
;;;;
;;;; * Multi-lane runs via <ISA>-WARP-STEP populate *<ISA>-WARP-ACTIVE*,
;;;;   *<ISA>-WARP-P0*, *<ISA>-WARP-R0*, and *<ISA>-WARP-R1* before stepping
;;;;   each lane cleanly so in-place destinations never race.
;;;; * Single-lane calls (<ISA>-EXECUTE with *<ISA>-WARP-ACTIVE* = 0) execute
;;;;   against the lane's own bit (ash 1 lane) / register values.
;;;; * UNVERIFIED: Inactive SHFL source lane behavior and full hardware edge
;;;;   masks inferred from ScarletNX's Sail / PTX shfl.sync.

(in-package :isa.nvsass)

;;; ---- SHFL ([sm86.sail] Shfl) ----------------------------------------------------

(defmacro sass128-shfl-body (isa b-imm c-reg)
  (let ((lane-fn (%sass128-sym isa "-LANE"))
        (wact (%sass128-gvar isa "-WARP-ACTIVE"))
        (wr0 (%sass128-gvar isa "-WARP-R0")))
    `(let* ((mode f58w2)
            (cval ,(if c-reg '(reg gpr f64w8) 'f40w13))
            (b ,(if b-imm 'f53w5 '(reg gpr f32w8)))
            (lane (logand (,lane-fn cpu) 31))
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
            (got (if (and (/= ,wact 0)
                          (= (bit-at ,wact src-lane) 1))
                     (aref ,wr0 src-lane)
                     val)))
       (declare (type (signed-byte 64) j))
       (set-reg gpr rd (if (= ok 1) got val))
       (set-pred f81w3 ok))))

;;; ---- VOTE and UVOTE ([sm86.sail] Vote) ------------------------------------------

(defmacro sass128-vote-body (isa uniform-p dst-reg)
  (let ((lane-fn (%sass128-sym isa "-LANE"))
        (wact (%sass128-gvar isa "-WARP-ACTIVE"))
        (wp0 (%sass128-gvar isa "-WARP-P0")))
    `(if (> f72w2 2)
         (raise :not-described)
         (let* ((lane-bit (ash 1 (logand (,lane-fn cpu) 31)))
                (active (if (/= ,wact 0) ,wact lane-bit))
                (pbit (pred-at 0 f87w3 b90))
                (ballot (if (/= ,wact 0)
                            (logand ,wp0 active)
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
                        (set-pred f81w3 res)))))))

;;; ---- REDUX helper ([sm86.sail] execute_REDUX) ----------------------------------

(defun sass128-redux-combine (how is-signed a b)
  "Combine two 32-bit lane values A and B under REDUX op HOW (and IS-SIGNED for min/max)."
  (declare (type (unsigned-byte 3) how) (type (unsigned-byte 1) is-signed)
           (type (unsigned-byte 32) a b))
  (case how
    (0 (logand a b))
    (1 (logior a b))
    (2 (logxor a b))
    (3 (wrap 32 (+ a b)))
    (4 (if (= is-signed 1) (if (< (sext 32 a) (sext 32 b)) a b) (min a b)))
    (t (if (= is-signed 1) (if (> (sext 32 a) (sext 32 b)) a b) (max a b)))))

(defmacro define-sass128-warp (isa)
  "Define SHFL, VOTE, UVOTE, MATCH, and REDUX semantics for 128-bit NVSASS model ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (lane-fn (%sass128-sym isa-sym "-LANE"))
         (wact (%sass128-gvar isa-sym "-WARP-ACTIVE"))
         (wr0 (%sass128-gvar isa-sym "-WARP-R0"))
         (wr1 (%sass128-gvar isa-sym "-WARP-R1")))
    `(progn
       ;; UNVERIFIED: Lone/inactive target lane falls back to invoking lane's own Ra.
       (,def-mac shfl-ii (:doc "SHFL (imm, imm): warp lane shuffle") (sass128-shfl-body ,isa-sym t nil))
       (,def-mac shfl-ri (:doc "SHFL (reg, imm): warp lane shuffle") (sass128-shfl-body ,isa-sym nil nil))
       (,def-mac shfl-ir (:doc "SHFL (imm, reg): warp lane shuffle") (sass128-shfl-body ,isa-sym t t))
       (,def-mac shfl-rr (:doc "SHFL (reg, reg): warp lane shuffle") (sass128-shfl-body ,isa-sym nil t))

       (,def-mac vote (:doc "VOTE: warp predicate ballot into Rd and reduction into pred-d")
         (sass128-vote-body ,isa-sym nil rd))
       (,def-mac uvote (:doc "UVOTE: warp predicate ballot into URd and reduction into UP")
         (sass128-vote-body ,isa-sym t f16w6))

       (,def-mac match (:doc "MATCH: mask of active warp lanes sharing Ra (or 64-bit pair)")
         (let* ((any (= b79 1))
                (pair (= b73 1))
                (lo (reg gpr ra))
                (hi (if pair (reg gpr (if (< ra 255) (+ ra 1) 255)) 0))
                (lane-bit (ash 1 (logand (,lane-fn cpu) 31)))
                (active (if (/= ,wact 0) ,wact lane-bit))
                (m (if (= ,wact 0)
                       active
                       (let ((acc 0))
                         (declare (type (unsigned-byte 32) acc))
                         (dotimes (j +warp+)
                           (when (and (= (bit-at active j) 1)
                                      (= (aref ,wr0 j) lo)
                                      (or (not pair) (= (aref ,wr1 j) hi)))
                             (setf acc (logior acc (ash 1 j)))))
                         acc))))
           (if any
               (set-reg gpr rd m)
               (let ((all (= m active)))
                 (set-reg gpr rd (if all m 0))
                 (set-pred f81w3 (b2i all))))))

       ;; UNVERIFIED: Hardware warp reduction over active lanes cleanly handles sparse masks.
       (,def-mac redux (:doc "REDUX: reduce Ra across active warp lanes into URd")
         (if (> f78w3 5)
             (raise :not-described)
             (if (= ,wact 0)
                 (set-reg ugpr f16w6 (reg gpr ra))
                 (let ((first 1) (acc 0))
                   (declare (type (unsigned-byte 1) first) (type (unsigned-byte 32) acc))
                   (dotimes (j +warp+)
                     (when (= (bit-at ,wact j) 1)
                       (let ((v (aref ,wr0 j)))
                         (declare (type (unsigned-byte 32) v))
                         (if (= first 1)
                             (setf acc v first 0)
                             (setf acc (sass128-redux-combine f78w3 b73 acc v))))))
                   (set-reg ugpr f16w6 acc))))))))

(defmacro define-sass128-warp-for-model ()
  `(define-sass128-warp ,(%sass128-sym (nvsass-model))))

(define-sass128-warp-for-model)
