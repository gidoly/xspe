;;;; grvpass.lisp - shared grv back-end analysis and lowering helpers
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared tables and passes used by every grv back end (grvx64, grvi915, grvadreno, grvrdna):
;;;;   1. Output materialisation & (node, index) -> out lookup (*GRV-P-OUT-AT*, *GRV-P-OUTS-TAB*),
;;;;      alias table (*GRV-P-ALIAS*), and nested alias chain compression (GRV-P-COMPRESS-ALIASES).
;;;;   2. Use counting & single-use same-region fusion absorption (GRV-P-COUNT-USES, GRV-P-FUSE,
;;;;      GRV-P-USES-OF).
;;;;   3. Instruction-order liveness (*GRV-P-POS*, *GRV-P-END*) and θ loop-boundary liveness
;;;;      extension (GRV-P-LIVENESS-RESET, GRV-P-DEF-POS, GRV-P-USE-POS, GRV-P-THETA-EXTEND).
;;;;   4. Control-flow predicates & θ carried-value / continue-predicate analysis
;;;;      (GRV-P-GAMMA-STATES-SAME-P, GRV-P-GAMMA-SEL-P, GRV-P-THETA-CARRY-P,
;;;;      GRV-P-THETA-MOVE-KIND, GRV-P-THETA-PRED-CLOBBERED-P, GRV-P-THETA-MAX-CARRY).

(in-package :isel)

(declaim (type (simple-array u8 (65536)) *grv-p-absorbed*)
         (type (simple-array u16 (65536)) *grv-p-uses* *grv-p-fuse*)
         (type (simple-array u32 (65536)) *grv-p-pos* *grv-p-end* *grv-p-alias*
               *grv-p-out-at* *grv-p-outs-tab*)
         (type u32 *grv-p-nouts*))

(defvar *grv-p-absorbed* (make-array 65536 :element-type 'u8 :initial-element 0)
  "1: node absorbed by a fusion and skipped during lowering")
(defvar *grv-p-uses* (make-array 65536 :element-type 'u16 :initial-element 0)
  "live use count of each node (operands and region results)")
(defvar *grv-p-fuse* (make-array 65536 :element-type 'u16 :initial-element 0)
  "fusion index matched at each node, or 0")
(defvar *grv-p-pos* (make-array 65536 :element-type 'u32 :initial-element 0)
  "node definition position in walk 0 (+GRV-NONE+ if none)")
(defvar *grv-p-end* (make-array 65536 :element-type 'u32 :initial-element 0)
  "node last-use position in walk 0")
(defvar *grv-p-alias* (make-array 65536 :element-type 'u32 :initial-element 0)
  "canonical root value of each node (compressed: a θ arg's out, an atomic's out 0, nested chains)")
(defvar *grv-p-out-at* (make-array 65536 :element-type 'u32 :initial-element 0)
  "start index in *GRV-P-OUTS-TAB* of a γ, θ, or sample node's outputs")
(defvar *grv-p-outs-tab* (make-array 65536 :element-type 'u32 :initial-element 0)
  "flat table of materialized output nodes indexed by *GRV-P-OUT-AT*")
(defparameter *grv-p-nouts* 0 "entries used in *GRV-P-OUTS-TAB*")

;;; ---- 1. outputs & alias compression --------------------------------------------------------------

(defun grv-p-atomic-kind-p (k)
  "1 when grv kind K is an atomic RMW node (out 0 aliases the node's own result)"
  (declare (type u32 k))
  (if (or (= k (grv-kind "atomic-add")) (= k (grv-kind "atomic-and")) (= k (grv-kind "atomic-or"))) 1 0))

(defun grv-p-out-type (g k)
  "the type of output K of γ or θ node G"
  (declare (type u32 g k))
  (if (= (aref *grv-kind* g) (grv-kind "gamma"))
      (aref *grv-type* (grv-result (logand (aref *grv-imm* g) #xFFFF) k))
      (aref *grv-type* (grv-arg-of g k))))

(defun grv-p-out (g k)
  "output K of γ, θ, or sample G (materialized by GRV-P-OUTS), or +GRV-NONE+ if out of range"
  (declare (type u32 g k))
  (let ((idx (+ (aref *grv-p-out-at* g) k)))
    (declare (type u32 idx))
    (if (< idx *grv-p-nouts*) (aref *grv-p-outs-tab* idx) +grv-none+)))

(defun grv-p-own-out-p (g o)
  "1 when O is an OUT node belonging to γ or θ G (not an invariant value GRV-OUT folded through)"
  (declare (type u32 g o))
  (if (and (/= o +grv-none+) (= (aref *grv-kind* o) (grv-kind "out")) (= (grv-arg-of o 0) g)) 1 0))

(defun grv-p-theta-out (th k)
  "θ TH's own OUT node for carried value K, or +GRV-NONE+ when value K is passed unchanged"
  (declare (type u32 th k))
  (let ((o (grv-p-out th k)))
    (declare (type u32 o))
    (if (= (grv-p-own-out-p th o) 1) o +grv-none+)))

(defun grv-p-alias (x)
  "canonical aliased node of X (after GRV-P-OUTS)"
  (declare (type u32 x))
  (aref *grv-p-alias* x))

(defun grv-p-compress-aliases ()
  "compress *GRV-P-ALIAS* chains so every node points directly to its canonical root
   (e.g. an inner θ passing an outer θ's arg or an atomic's out 0 unchanged)"
  (dotimes (x *grv-n*)
    (let ((y (aref *grv-p-alias* x)) (steps 0))
      (declare (type u32 y steps))
      (loop
        (let ((ny (if (< y 65536) (aref *grv-p-alias* y) y)))
          (declare (type u32 ny))
          (when (or (= ny y) (>= steps 65536)) (return))
          (setq y ny steps (+ steps 1))))
      (setf (aref *grv-p-alias* x) y)))
  nil)

(defun grv-p-outs (include-gamma include-samples include-atomics)
  "materialize outputs for every live θ (and live γ when INCLUDE-GAMMA is 1) into *GRV-P-OUTS-TAB*,
   populate sample output slots when INCLUDE-SAMPLES is 1, alias atomic out 0 to its atomic node when
   INCLUDE-ATOMICS is 1, alias every live θ argument to its θ's output, and compress alias chains ->
   1 on capacity overflow (*GRV-FULL* or *GRV-P-OUTS-TAB*), 0 otherwise"
  (declare (type u32 include-gamma include-samples include-atomics))
  (let ((n *grv-n*) (overflow 0))
    (declare (type u32 n overflow))
    (setq *grv-p-nouts* 0)
    (dotimes (x n) (setf (aref *grv-p-alias* x) x))
    (dotimes (g n)
      (when (grv-live-p g)
        (let ((k (aref *grv-kind* g)))
          (declare (type u32 k))
          (when (or (= k (grv-kind "theta")) (and (= include-gamma 1) (= k (grv-kind "gamma"))))
            (let ((nv (if (= k (grv-kind "gamma"))
                          (aref *grv-rg-nres* (logand (aref *grv-imm* g) #xFFFF))
                          (aref *grv-nargs* g)))
                  (cur *grv-cur*))
              (declare (type u32 nv cur))
              (setq *grv-cur* (aref *grv-region* g))
              (when (> (+ *grv-p-nouts* nv) 65536)
                (setq overflow 1 nv 0))
              (setf (aref *grv-p-out-at* g) *grv-p-nouts*)
              (dotimes (j nv)
                (let ((o (grv-out g j (grv-p-out-type g j))))
                  (declare (type u32 o))
                  (if (= *grv-full* 1)
                      (setq overflow 1)
                      (progn
                        (setf (aref *grv-p-outs-tab* (+ *grv-p-nouts* j)) o)
                        (setf (aref *grv-flags* o) (logior (aref *grv-flags* o) +grv-live+))))))
              (setq *grv-p-nouts* (+ *grv-p-nouts* nv))
              (setq *grv-cur* cur))))))
    (when (= include-samples 1)
      (dotimes (g n)
        (when (and (grv-live-p g) (= (aref *grv-kind* g) (grv-kind "sample")))
          (if (> (+ *grv-p-nouts* 4) 65536)
              (setq overflow 1)
              (progn
                (setf (aref *grv-p-out-at* g) *grv-p-nouts*)
                (dotimes (j 4) (setf (aref *grv-p-outs-tab* (+ *grv-p-nouts* j)) +grv-none+))
                (setq *grv-p-nouts* (+ *grv-p-nouts* 4))))))
      (when (= overflow 0)
        (dotimes (o n)
          (when (and (grv-live-p o) (= (aref *grv-kind* o) (grv-kind "out"))
                     (= (aref *grv-kind* (grv-arg-of o 0)) (grv-kind "sample"))
                     (< (grv-imm-of o) 4))
            (setf (aref *grv-p-outs-tab* (+ (aref *grv-p-out-at* (grv-arg-of o 0)) (grv-imm-of o))) o)))))
    (dotimes (x *grv-n*)
      (when (>= x n) (setf (aref *grv-p-alias* x) x))
      (when (and (= include-atomics 1)
                 (= (aref *grv-kind* x) (grv-kind "out"))
                 (= (grv-p-atomic-kind-p (aref *grv-kind* (grv-arg-of x 0))) 1)
                 (= (grv-imm-of x) 0))
        (setf (aref *grv-p-alias* x) (grv-arg-of x 0)))
      (when (and (= overflow 0) (= *grv-full* 0) (= (aref *grv-kind* x) (grv-kind "arg")))
        (let* ((r (logand (ash (aref *grv-imm* x) -16) #xFFFF))
               (th (aref *grv-rg-owner* r)))
          (declare (type u32 r th))
          (when (and (/= th +grv-none+) (grv-live-p th))
            (let ((idx (logand (aref *grv-imm* x) #xFFFF)))
              (declare (type u32 idx))
              (when (< idx (aref *grv-nargs* th))
                (let ((po (grv-p-out th idx)))
                  (declare (type u32 po))
                  (unless (= po +grv-none+) (setf (aref *grv-p-alias* x) po)))))))))
    (grv-p-compress-aliases)
    (if (or (= overflow 1) (= *grv-full* 1)) 1 0)))

;;; ---- 2. use counting & fusion absorption ---------------------------------------------------------

(defun grv-p-count-uses ()
  "clear fusion tables and count live uses of every node (operands and region results)"
  (dotimes (x *grv-n*)
    (setf (aref *grv-p-uses* x) 0 (aref *grv-p-absorbed* x) 0 (aref *grv-p-fuse* x) 0))
  (dotimes (x *grv-n*)
    (when (grv-live-p x)
      (dotimes (k (if (= (aref *grv-kind-weak* (aref *grv-kind* x)) 1)
                      (min 1 (aref *grv-nargs* x))
                      (aref *grv-nargs* x)))
        (let ((o (grv-arg-of x k)))
          (declare (type u32 o))
          (setf (aref *grv-p-uses* o) (min 65535 (+ (aref *grv-p-uses* o) 1)))))))
  (dotimes (r *grv-nregions*)
    (dotimes (k (aref *grv-rg-nres* r))
      (let ((o (grv-result r k)))
        (declare (type u32 o))
        (setf (aref *grv-p-uses* o) (min 65535 (+ (aref *grv-p-uses* o) 1))))))
  nil)

(defmacro grv-p-fuse (match-fn inner-fn)
  "match back-end fusions across live nodes in reverse topological order; absorb single-use
   same-region inner nodes while skipping nodes already absorbed into an outer fusion"
  (let ((xv (gensym "X")) (fv (gensym "F")) (inv (gensym "IN")))
    `(progn
       (grv-p-count-uses)
       (let ((,xv *grv-n*))
         (declare (type u32 ,xv))
         (loop
           (when (= ,xv 0) (return))
           (setq ,xv (- ,xv 1))
           (when (and (grv-live-p ,xv) (= (aref *grv-p-absorbed* ,xv) 0))
             (let ((,fv (,match-fn ,xv)))
               (declare (type u32 ,fv))
               (when (/= ,fv 0)
                 (setf (aref *grv-p-fuse* ,xv) ,fv)
                 (let ((,inv (,inner-fn ,xv ,fv)))
                   (declare (type u32 ,inv))
                   (when (and (= (aref *grv-p-uses* ,inv) 1)
                              (= (aref *grv-region* ,inv) (aref *grv-region* ,xv)))
                     (setf (aref *grv-p-absorbed* ,inv) 1))))))))
       nil)))

(defmacro grv-p-uses-of (x inner-fn leaf-fn use-fn)
  "record uses of X's operands (or of its fused leaves when X absorbs an inner node)"
  (let ((xv (gensym "X")) (fv (gensym "F")) (kv (gensym "K")) (lv (gensym "L")))
    `(let* ((,xv ,x) (,fv (aref *grv-p-fuse* ,xv)))
       (declare (type u32 ,xv ,fv))
       (if (and (/= ,fv 0) (= (aref *grv-p-absorbed* (,inner-fn ,xv ,fv)) 1))
           (dotimes (,kv 3)
             (let ((,lv (,leaf-fn ,xv ,fv ,kv)))
               (declare (type u32 ,lv))
               (unless (= ,lv +grv-none+) (,use-fn ,lv))))
           (dotimes (,kv (aref *grv-nargs* ,xv)) (,use-fn (grv-arg-of ,xv ,kv))))
       nil)))

;;; ---- 3. instruction-order liveness & θ loop-boundary extension -----------------------------------

(defun grv-p-liveness-reset ()
  "reset *GRV-P-POS* and *GRV-P-END* for a fresh walk 0"
  (dotimes (x *grv-n*)
    (setf (aref *grv-p-pos* x) +grv-none+ (aref *grv-p-end* x) 0))
  nil)

(defun grv-p-def-pos (x p)
  "record node X's definition at walk-0 position P"
  (declare (type u32 x p))
  (setf (aref *grv-p-pos* x) p (aref *grv-p-end* x) (max (aref *grv-p-end* x) p))
  nil)

(defun grv-p-use-pos (x p)
  "record a read of node X (resolved through *GRV-P-ALIAS*) at walk-0 position P"
  (declare (type u32 x p))
  (let ((a (aref *grv-p-alias* x)))
    (declare (type u32 a))
    (setf (aref *grv-p-end* a) (max (aref *grv-p-end* a) p)))
  nil)

(defun grv-p-theta-extend (th start end-p)
  "extend live intervals across θ TH (positions START .. END-P): every value defined before START
   and read in the loop stays live to END-P, as does every own carried output of TH"
  (declare (type u32 th start end-p))
  (dotimes (x *grv-n*)
    (let ((px (aref *grv-p-pos* x)))
      (declare (type u32 px))
      (when (and (< px start) (>= (aref *grv-p-end* x) start) (/= px +grv-none+))
        (setf (aref *grv-p-end* x) (max (aref *grv-p-end* x) end-p)))))
  (dotimes (k (aref *grv-nargs* th))
    (let ((o (grv-p-out th k)))
      (declare (type u32 o))
      (when (= (grv-p-own-out-p th o) 1)
        (setf (aref *grv-p-end* o) (max (aref *grv-p-end* o) end-p)))))
  nil)

;;; ---- 4. γ & θ lowering analysis helpers ----------------------------------------------------------

(defun grv-p-gamma-states-same-p (then else)
  "1 when every state result of γ arms THEN and ELSE is the same node (no state carried by the γ)"
  (declare (type u32 then else))
  (let ((ok 1))
    (declare (type u32 ok))
    (dotimes (k (min (aref *grv-rg-nres* then) (aref *grv-rg-nres* else)))
      (let ((rt (grv-result then k)))
        (declare (type u32 rt))
        (when (and (= (aref *grv-type* rt) +grv-state+) (/= rt (grv-result else k)))
          (setq ok 0))))
    ok))

(defun grv-p-gamma-sel-p (g max-nodes)
  "1 when γ G can be lowered as predicated selects: no state carried, its arms at most MAX-NODES live
   nodes total, with no effects, no loads, and no nested regions"
  (declare (type u32 g max-nodes))
  (let* ((then (logand (aref *grv-imm* g) #xFFFF))
         (else (logand (ash (aref *grv-imm* g) -16) #xFFFF))
         (ok (grv-p-gamma-states-same-p then else))
         (count 0))
    (declare (type u32 then else ok count))
    (when (= ok 1)
      (dotimes (a 2)
        (let* ((r (if (= a 0) then else))
               (x (aref *grv-rg-first* r))
               (end (aref *grv-rg-end* r)))
          (declare (type u32 r x end))
          (loop
            (when (>= x end) (return))
            (when (grv-live-p x)
              (setq count (+ count 1))
              (let ((k (aref *grv-kind* x)))
                (declare (type u32 k))
                (when (or (= (aref *grv-kind-effect* k) 1) (= k (grv-kind "load"))
                          (= k (grv-kind "image-load")) (= k (grv-kind "sample"))
                          (= k (grv-kind "gamma")) (= k (grv-kind "theta"))
                          (/= (aref *grv-region* x) r))
                  (setq ok 0))))
            (setq x (+ x 1))))))
    (if (and (= ok 1) (<= count max-nodes)) 1 0)))

(defun grv-p-theta-carry-p (th k)
  "1 when carried slot K of θ TH owns a non-state register/slot (not a state and not folded invariant)"
  (declare (type u32 th k))
  (let ((o (grv-p-out th k)))
    (declare (type u32 o))
    (if (and (= (grv-p-own-out-p th o) 1) (/= (aref *grv-type* o) +grv-state+)) 1 0)))

(defun grv-p-theta-move-kind (th k)
  "back-edge move classification for carried slot K of θ TH:
     0 = no move (state, invariant, or self-aliased nx -> o)
     1 = direct move safe (nx does not alias another carried output of TH)
     2 = cycle-risk move (nx aliases another carried output of TH; stage in a temp first)"
  (declare (type u32 th k))
  (if (= (grv-p-theta-carry-p th k) 0)
      0
      (let* ((r (wrap 32 (aref *grv-imm* th)))
             (o (grv-p-out th k))
             (na (aref *grv-p-alias* (grv-result r k))))
        (declare (type u32 r o na))
        (cond ((= na o) 0)
              ((= (grv-p-own-out-p th na) 1) 2)
              (t 1)))))

(defun grv-p-theta-pred-clobbered-p (th)
  "1 when θ TH's continue predicate aliases a carried output that TH's back-edge overwrites
   (so the predicate must be evaluated or saved before carried outputs are updated)"
  (declare (type u32 th))
  (let* ((r (wrap 32 (aref *grv-imm* th)))
         (n (aref *grv-nargs* th))
         (pa (aref *grv-p-alias* (grv-result r n))))
    (declare (type u32 r n pa))
    (if (and (= (grv-p-own-out-p th pa) 1)
             (/= (grv-p-theta-move-kind th (grv-imm-of pa)) 0))
        1 0)))

(defun grv-p-theta-max-carry ()
  "maximum (nargs + 1) across all live θ nodes (0 if there are none)"
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (th *grv-n*)
      (when (and (grv-live-p th) (= (aref *grv-kind* th) (grv-kind "theta")))
        (let ((need (+ (aref *grv-nargs* th) 1)))
          (declare (type u32 need))
          (when (> need m) (setq m need)))))
    m))
