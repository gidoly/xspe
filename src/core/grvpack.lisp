;;;; grvpack.lisp - shared cost-searched four-component register and vector instruction packer for grv.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Packs independent scalar grv nodes into 4-component (xyzw) vector instructions and allocates
;;;; 4-component registers (lanes 0..3) in the static subset (ctil C99-lowerable, zero heap allocation).
;;;;
;;;; A host with 4-component vector registers fills the per-node descriptors for live nodes:
;;;;   *GRV-PK-OP*[x]              pack-compatibility class (0: non-packable/scalar, >0: packable op key)
;;;;   *GRV-PK-ARITY*[x]           number of source operands (0..3)
;;;;   *GRV-PK-ARG*[3x+j]          underlying source node (after peeling direct modifiers), or +GRV-NONE+
;;;;   *GRV-PK-MOD*[3x+j]          per-source modifier bits (e.g. neg | abs<<1) that must match across lanes
;;;;   *GRV-PK-SKIND*[3x+j]        source class: 0 temp node, 1 input reg, 2 const reg, 3 inline literal
;;;;   *GRV-PK-SREG*[3x+j]         input/const register number or 32-bit literal bits
;;;;   *GRV-PK-SCOMP*[3x+j]        source component (0..3) for non-temp sources
;;;;   *GRV-PK-PIN*[x]             required destination lane (0..3), or #xFF when unpinned
;;;;   *GRV-PK-OUT-REG*[x]         1 when node writes a fixed output/target (takes no temporary register)
;;;;   *GRV-PK-SEED*[x]            optional co-packing hint ID (e.g. same output or sample coord vector)
;;;;
;;;; Then (GRV-PK-PACK first-reg max-regs cost-op cost-move cost-lit max-in max-const has-inline-lit4)
;;;; runs in three phases:
;;;;   1. Topological ready-set pack formation with bounded cost search: groups up to 4 ready independent
;;;;      same-op, same-region nodes whose source operands satisfy the host's single-register-per-source,
;;;;      max-input-register, max-constant-register, and inline-literal-4 constraints, choosing partitions
;;;;      and lane assignments that minimize (ops * cost-op + lits * cost-lit + moves * cost-move) while
;;;;      maximizing alignment with downstream seed groups (outputs, sample coordinates, vector consumers).
;;;;   2. Vector-aware linear-scan 4-component register allocation: assigns each packed group distinct lanes
;;;;      of ONE 4-component register R (putting 4*R + lane into *GRV-RA-REG*[x]), packing partial groups
;;;;      into free lanes of already-open registers to minimize total register count.
;;;;   3. Emits the packed group schedule in *GRV-PK-N*, *GRV-PK-MASK*[g], *GRV-PK-NODE*[4g+c],
;;;;      *GRV-PK-GROUP*[x], and *GRV-PK-LANE*[x].

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+grv-pk-max-groups+ +grv-pk-unpinned+
            *grv-pk-op* *grv-pk-arity* *grv-pk-arg* *grv-pk-mod*
            *grv-pk-skind* *grv-pk-sreg* *grv-pk-scomp* *grv-pk-pin*
            *grv-pk-out-reg* *grv-pk-seed*
            *grv-pk-n* *grv-pk-mask* *grv-pk-node* *grv-pk-group* *grv-pk-lane*
            *grv-pk-pack-reg* *grv-pk-pack-mask* *grv-pk-saved-ops* *grv-pk-saved-lits*
            grv-pk-reset grv-pk-pack)
          :core))

(defmacro define-grv-pk-pool-constants ()
  `(defconstant +grv-pk-max-groups+ ,(grv-nodes-cap)))
(define-grv-pk-pool-constants)
(defconstant +grv-pk-unpinned+ #xFF)
(defconstant +grv-pk-max-vregs+ 256)
(defconstant +grv-pk-win+ 64 "ready-pool search window per op-key")

;;; ---- Public input/output tables -------------------------------------------------------------------

(define-grv-tables u32 0
  (*grv-pk-op* :nodes) (*grv-pk-seed* :nodes) (*grv-pk-sreg* :args)
  (*grv-pk-indeg* :nodes) (*grv-pk-ready* :nodes) (*grv-pk-gstart* :nodes) (*grv-pk-gend* :nodes)
  (*grv-pk-use-to* :nodes) (*grv-pk-cands* :nodes))
(define-grv-tables u32 +grv-none+
  (*grv-pk-arg* :args)
  (*grv-pk-node* :lanes "node in lane C of group G (at 4G+C)")
  (*grv-pk-group* :nodes "group index containing node X")
  (*grv-pk-use-head* :nodes) (*grv-pk-use-next* :nodes))
(define-grv-tables u8 0
  (*grv-pk-arity* :nodes) (*grv-pk-out-reg* :nodes)
  (*grv-pk-lane* :nodes "lane (0..3) of node X inside its group")
  (*grv-pk-mod* :args) (*grv-pk-skind* :args) (*grv-pk-scomp* :args)
  (*grv-pk-mask* :nodes "4-bit active lane mask of group G")
  (*grv-pk-pack-mask* :nodes "4-bit lane mask occupied by group G in R")
  (*grv-pk-done* :nodes) (*grv-pk-want* :nodes) (*grv-pk-sched-seen* :nodes))
(define-grv-tables u8 +grv-pk-unpinned+ (*grv-pk-pin* :nodes))
(define-grv-tables u16 #xFFFF (*grv-pk-pack-reg* :nodes "4-component register R assigned to group G"))

(declaim (type (simple-array u8  (256)) *grv-pk-vreg-busy*)
         (type (simple-array u32 (256)) *grv-pk-act-g*)
         (type (simple-array u32 (4)) *grv-pk-cur-nodes* *grv-pk-best-nodes*)
         (type (simple-array u32 (8)) *grv-pk-tmp-in* *grv-pk-tmp-co*)
         (type u32 *grv-pk-n* *grv-pk-nready* *grv-pk-nuse* *grv-pk-nact* *grv-pk-edge-overflow*
               *grv-pk-saved-ops* *grv-pk-saved-lits*
               *grv-pk-cost-op* *grv-pk-cost-move* *grv-pk-cost-lit*
               *grv-pk-max-in* *grv-pk-max-const* *grv-pk-inline-lit4*))

(defvar *grv-pk-n*          0 "number of packed groups emitted")
(defvar *grv-pk-edge-overflow* 0 "1 when the dependency edge table overflowed")
(defvar *grv-pk-saved-ops*  0 "scalar instructions eliminated by vector packing")
(defvar *grv-pk-saved-lits* 0 "inline literal blocks eliminated by vector packing")

;;; ---- Internal scratch tables ----------------------------------------------------------------------

(defvar *grv-pk-vreg-busy*  (make-array 256   :element-type 'u8  :initial-element 0))
(defvar *grv-pk-act-g*      (make-array 256   :element-type 'u32 :initial-element 0))
(defvar *grv-pk-cur-nodes*  (make-array 4     :element-type 'u32 :initial-element +grv-none+))
(defvar *grv-pk-best-nodes* (make-array 4     :element-type 'u32 :initial-element +grv-none+))
(defvar *grv-pk-tmp-in*     (make-array 8     :element-type 'u32 :initial-element 0))
(defvar *grv-pk-tmp-co*     (make-array 8     :element-type 'u32 :initial-element 0))
(defvar *grv-pk-nready*     0)
(defvar *grv-pk-nuse*       0)
(defvar *grv-pk-nact*       0)
(defvar *grv-pk-cost-op*    1)
(defvar *grv-pk-cost-move*  1)
(defvar *grv-pk-cost-lit*   1)
(defvar *grv-pk-max-in*     1)
(defvar *grv-pk-max-const*  1)
(defvar *grv-pk-inline-lit4* 0)

(defun grv-pk-reset ()
  "Clear per-node packer inputs for the current graph (*GRV-N* nodes)."
  (setq *grv-pk-n* 0 *grv-pk-saved-ops* 0 *grv-pk-saved-lits* 0)
  (dotimes (x *grv-n*)
    (setf (aref *grv-pk-op* x) 0
          (aref *grv-pk-arity* x) 0
          (aref *grv-pk-pin* x) +grv-pk-unpinned+
          (aref *grv-pk-out-reg* x) 0
          (aref *grv-pk-seed* x) 0
          (aref *grv-pk-group* x) +grv-none+
          (aref *grv-pk-lane* x) 0
          (aref *grv-pk-done* x) 0
          (aref *grv-pk-want* x) 0
          (aref *grv-pk-indeg* x) 0
          (aref *grv-pk-use-head* x) +grv-none+))
  nil)

;;; ---- Dependency graph over active nodes in region 0 -----------------------------------------------

(defun grv-pk-add-edge (u v)
  "Record dependency edge U -> V in the adjacency list (U must be scheduled before V)."
  (declare (type u32 u v))
  (when (and (< u *grv-n*) (< v *grv-n*) (/= u v))
    ;; Avoid duplicate edges from U to V
    (let ((e (aref *grv-pk-use-head* u)))
      (declare (type u32 e))
      (loop while (/= e +grv-none+) do
        (when (= (aref *grv-pk-use-to* e) v) (return-from grv-pk-add-edge nil))
        (setq e (aref *grv-pk-use-next* e))))
    (when (>= *grv-pk-nuse* +grv-pk-max-groups+)
      (setq *grv-pk-edge-overflow* 1)
      (return-from grv-pk-add-edge nil))
    (let ((idx *grv-pk-nuse*))
      (declare (type u32 idx))
      (incf *grv-pk-nuse*)
      (setf (aref *grv-pk-use-to* idx) v
            (aref *grv-pk-use-next* idx) (aref *grv-pk-use-head* u)
            (aref *grv-pk-use-head* u) idx)
      (incf (aref *grv-pk-indeg* v))))
  nil)

(defun grv-pk-dep-walk (dep v)
  "Add dependency edges from every non-direct producer reachable through DEP to consumer V."
  (declare (type u32 dep v))
  (let ((n (grv-ra-node-of dep)))
    (declare (type u32 n))
    (when (< n *grv-n*)
      (cond
        ((= (aref *grv-pk-want* n) 1)
         (grv-pk-add-edge n v))
        ((= (aref *grv-ra-direct* n) 1)
         (dotimes (i (aref *grv-nargs* n))
           (let ((a (grv-arg-of n i)))
             (declare (type u32 a))
             (when (and (< a *grv-n*) (/= (aref *grv-type* a) +grv-state+))
               (grv-pk-dep-walk a v)))))
        ((= (aref *grv-kind* n) (grv-kind "out"))
         ;; An OUT node belongs to its parent (sample/gamma/theta)
         (let ((p (grv-arg-of n 0)))
           (declare (type u32 p))
           (when (and (< p *grv-n*) (= (aref *grv-pk-want* p) 1))
             (grv-pk-add-edge p v)))))))
  nil)

(defun grv-pk-build-deps ()
  "Mark schedulable region-0 nodes (*GRV-PK-WANT*) and build exact producer -> consumer DAG."
  (setq *grv-pk-nuse* 0 *grv-pk-nready* 0 *grv-pk-edge-overflow* 0)
  (dotimes (x *grv-n*)
    (setf (aref *grv-pk-group* x) +grv-none+
          (aref *grv-pk-lane* x) 0
          (aref *grv-pk-done* x) 0
          (aref *grv-pk-want* x) 0
          (aref *grv-pk-indeg* x) 0
          (aref *grv-pk-use-head* x) +grv-none+))
  (let ((prev-side +grv-none+))
    (declare (type u32 prev-side))
    (dotimes (x *grv-n*)
      (when (and (= (aref *grv-region* x) 0) (grv-live-p x) (= (aref *grv-ra-direct* x) 0))
        (let ((k (aref *grv-kind* x)))
          (declare (type u32 k))
          (unless (or (= k (grv-kind "const")) (= k (grv-kind "state0")) (= k (grv-kind "join"))
                      (= k (grv-kind "arg")) (= k (grv-kind "out")))
            (setf (aref *grv-pk-want* x) 1)
            ;; Preserve strict order among side-effecting / control nodes (kill, gamma, theta)
            ;; and between kill and outputs/samples so kills are never reordered past side effects
            (when (or (= k (grv-kind "kill")) (= k (grv-kind "gamma")) (= k (grv-kind "theta")))
              (when (/= prev-side +grv-none+) (grv-pk-add-edge prev-side x))
              (setq prev-side x)))))))
  ;; Add data edges
  (dotimes (x *grv-n*)
    (when (= (aref *grv-pk-want* x) 1)
      (let ((k (aref *grv-kind* x)))
        (declare (type u32 k))
        (if (> (aref *grv-pk-arity* x) 0)
            (dotimes (j (aref *grv-pk-arity* x))
              (let ((a (aref *grv-pk-arg* (+ (* 3 x) j))))
                (declare (type u32 a))
                (when (/= a +grv-none+) (grv-pk-dep-walk a x))))
            (dotimes (i (aref *grv-nargs* x))
              (let ((a (grv-arg-of x i)))
                (declare (type u32 a))
                (when (and (< a *grv-n*) (/= (aref *grv-type* a) +grv-state+))
                  (grv-pk-dep-walk a x)))))
        ;; For gamma, also depend on all values used inside its then/else regions
        (when (= k (grv-kind "gamma"))
          (let* ((imm (grv-imm-of x))
                 (rt (logand imm #xFFFF))
                 (re (logand (ash imm -16) #xFFFF)))
            (declare (type u32 imm rt re))
            (dotimes (y *grv-n*)
              (when (and (grv-live-p y) (or (= (aref *grv-region* y) rt) (= (aref *grv-region* y) re)))
                (dotimes (i (aref *grv-nargs* y))
                  (let ((a (grv-arg-of y i)))
                    (declare (type u32 a))
                    (when (and (< a *grv-n*) (= (aref *grv-region* a) 0) (/= (aref *grv-type* a) +grv-state+))
                      (grv-pk-dep-walk a x)))))))))))
  ;; Two writes of one lane of one output keep the graph's order (the state edges are not walked)
  (dotimes (y *grv-n*)
    (when (and (= (aref *grv-pk-want* y) 1) (= (aref *grv-pk-out-reg* y) 1))
      (dotimes (x y)
        (when (and (= (aref *grv-pk-want* x) 1) (= (aref *grv-pk-out-reg* x) 1)
                   (= (aref *grv-pk-op* x) (aref *grv-pk-op* y)) (= (aref *grv-pk-pin* x) (aref *grv-pk-pin* y)))
          (grv-pk-add-edge x y)))))
  ;; Seed ready queue with all 0-indegree wanted nodes
  (dotimes (x *grv-n*)
    (when (and (= (aref *grv-pk-want* x) 1) (= (aref *grv-pk-indeg* x) 0))
      (setf (aref *grv-pk-ready* *grv-pk-nready*) x)
      (incf *grv-pk-nready*)))
  nil)

;;; ---- Source-register & word-constraint compatibility check ----------------------------------------

(defun grv-pk-src-id (x j)
  "Canonical source identity for operand J of node X (already scheduled producers have *GRV-PK-GROUP* set):
   returns a packed key encoding (skind, group-or-reg), or #xFFFFFFFF for inline-lit4-mergeable literal."
  (declare (type u32 x j))
  (let* ((idx (+ (* 3 x) j))
         (sk (aref *grv-pk-skind* idx)))
    (declare (type u32 idx sk))
    (case sk
      (0
        (let ((a (aref *grv-pk-arg* idx)))
          (declare (type u32 a))
          (if (and (< a *grv-n*) (/= (aref *grv-pk-group* a) +grv-none+))
              (aref *grv-pk-group* a)
              (logior #x40000000 a))))
      (1 (logior #x10000000 (aref *grv-pk-sreg* idx)))
      (2
        (if (= *grv-pk-inline-lit4* 1)
            #xFFFFFFFE ; inline constant bank words pack into the 4-word inline literal block!
            (logior #x20000000 (aref *grv-pk-sreg* idx))))
      (t
        (if (= *grv-pk-inline-lit4* 1)
            #xFFFFFFFE ; 4-lane inline literal block holds up to 4 distinct 32-bit literals
            (logior #x30000000 (logand (aref *grv-pk-sreg* idx) #x0FFFFFFF)))))))

(defun grv-pk-pair-compat-p (a b)
  "1 iff scalar nodes A and B can execute in the same 4-lane vector instruction with ZERO extra moves."
  (declare (type u32 a b))
  (when (or (= a b) (= (aref *grv-pk-op* a) 0) (/= (aref *grv-pk-op* a) (aref *grv-pk-op* b))
            (/= (aref *grv-pk-arity* a) (aref *grv-pk-arity* b))
            (/= (aref *grv-pk-out-reg* a) (aref *grv-pk-out-reg* b)))
    (return-from grv-pk-pair-compat-p 0))
  ;; Pinned lanes must not collide
  (let ((pa (aref *grv-pk-pin* a)) (pb (aref *grv-pk-pin* b)))
    (declare (type u32 pa pb))
    (when (and (/= pa +grv-pk-unpinned+) (/= pb +grv-pk-unpinned+) (= pa pb))
      (return-from grv-pk-pair-compat-p 0)))
  ;; Every source operand slot J must share register & modifier (or merge into inline-lit4)
  (let ((ar (aref *grv-pk-arity* a)))
    (declare (type u32 ar))
    (dotimes (j ar)
      (let* ((ia (+ (* 3 a) j)) (ib (+ (* 3 b) j))
             (ma (aref *grv-pk-mod* ia)) (mb (aref *grv-pk-mod* ib))
             (sa (grv-pk-src-id a j)) (sb (grv-pk-src-id b j)))
        (declare (type u32 ia ib ma mb sa sb))
        ;; Modifiers (neg/abs) are per-source on 4-lane vector words: must match!
        (when (/= ma mb) (return-from grv-pk-pair-compat-p 0))
        ;; Source register must match (inline-lit4 literals/cbanks both yield #xFFFFFFFE)
        (when (/= sa sb) (return-from grv-pk-pair-compat-p 0))
        ;; When not inline-lit4, literal bits must be identical (not just low 28 bits)
        (when (and (= *grv-pk-inline-lit4* 0) (= (aref *grv-pk-skind* ia) 3)
                   (/= (aref *grv-pk-sreg* ia) (aref *grv-pk-sreg* ib)))
          (return-from grv-pk-pair-compat-p 0)))))
  1)

(defun grv-pk-group-legal-p (cnt)
  "Check word-level resource limits (distinct input regs <= max-in, distinct const regs / inline-lit4 <= 4)
   and distinct pinned lanes for the CNT nodes in *GRV-PK-CUR-NODES*[0..CNT-1]."
  (declare (type u32 cnt))
  (let ((pin-mask 0) (nin 0) (nco 0) (nlit 0))
    (declare (type u32 pin-mask nin nco nlit))
    (dotimes (i cnt)
      (let* ((x (aref *grv-pk-cur-nodes* i))
             (p (aref *grv-pk-pin* x)))
        (declare (type u32 x p))
        (when (/= p +grv-pk-unpinned+)
          (when (logbitp p pin-mask) (return-from grv-pk-group-legal-p 0))
          (setq pin-mask (logior pin-mask (ash 1 p))))
        (dotimes (j (aref *grv-pk-arity* x))
          (let* ((idx (+ (* 3 x) j))
                 (sk (aref *grv-pk-skind* idx))
                 (sr (aref *grv-pk-sreg* idx)))
            (declare (type u32 idx sk sr))
            (case sk
              (1
                (let ((found 0))
                  (declare (type u32 found))
                  (dotimes (k nin) (when (= (aref *grv-pk-tmp-in* k) sr) (setq found 1)))
                  (when (= found 0)
                    (when (>= nin *grv-pk-max-in*) (return-from grv-pk-group-legal-p 0))
                    (setf (aref *grv-pk-tmp-in* nin) sr)
                    (incf nin))))
              ((2 3)
                (if (= *grv-pk-inline-lit4* 1)
                    ;; Count distinct inline words across the whole vector instruction (at most 4!)
                    (let ((found 0))
                      (declare (type u32 found))
                      (dotimes (k nlit)
                        (when (and (= (aref *grv-pk-tmp-co* k) sr)
                                   (= (aref *grv-pk-tmp-co* (+ k 4)) (if (= sk 2) 1 0)))
                          (setq found 1)))
                      (when (= found 0)
                        (when (>= nlit 4) (return-from grv-pk-group-legal-p 0))
                        (setf (aref *grv-pk-tmp-co* nlit) sr
                              (aref *grv-pk-tmp-co* (+ nlit 4)) (if (= sk 2) 1 0))
                        (incf nlit)))
                    (let ((found 0))
                      (declare (type u32 found))
                      (dotimes (k nco)
                        (when (and (= (aref *grv-pk-tmp-co* k) sr)
                                   (= (aref *grv-pk-tmp-co* (+ k 4)) sk))
                          (setq found 1)))
                      (when (= found 0)
                        (when (>= nco *grv-pk-max-const*) (return-from grv-pk-group-legal-p 0))
                        (setf (aref *grv-pk-tmp-co* nco) sr
                              (aref *grv-pk-tmp-co* (+ nco 4)) sk)
                        (incf nco))))))))))
    1))

;;; ---- Cost evaluation of a candidate pack (searched by cost!) --------------------------------------

(defun grv-pk-pack-score (cnt)
  "Compute host cost savings (higher is better) of packing *GRV-PK-CUR-NODES*[0..CNT-1] into 1 vector op:
     (cnt - 1) * cost-op
   + inline-literal block savings ((cnt - 1) * cost-lit when inline-lit4 merges distinct literal words)
   + downstream alignment bonus (nodes sharing the same non-zero *GRV-PK-SEED* or feeding the same consumer)."
  (declare (type u32 cnt))
  (when (<= cnt 1) (return-from grv-pk-pack-score 0))
  (let ((score (* (1- cnt) *grv-pk-cost-op*))
        (uses-lit 0)
        (seed-hits 0)
        (s0 (aref *grv-pk-seed* (aref *grv-pk-cur-nodes* 0))))
    (declare (type u32 score uses-lit seed-hits s0))
    ;; Inline literal savings when multiple lanes carry inline literals/cbank1
    (when (= *grv-pk-inline-lit4* 1)
      (dotimes (i cnt)
        (let ((x (aref *grv-pk-cur-nodes* i)) (hl 0))
          (declare (type u32 x hl))
          (dotimes (j (aref *grv-pk-arity* x))
            (let ((sk (aref *grv-pk-skind* (+ (* 3 x) j))))
              (declare (type u32 sk))
              (when (or (= sk 2) (= sk 3)) (setq hl 1))))
          (incf uses-lit hl)))
      (when (> uses-lit 1)
        (incf score (* (1- uses-lit) *grv-pk-cost-lit*))))
    ;; Seed alignment bonus: co-packing siblings of the same output / sample-coord vector eliminates moves
    (when (/= s0 0)
      (dotimes (i cnt)
        (when (= (aref *grv-pk-seed* (aref *grv-pk-cur-nodes* i)) s0)
          (incf seed-hits)))
      (when (> seed-hits 1)
        (incf score (* (1- seed-hits) *grv-pk-cost-move*))))
    ;; Consumer-pair bonus: if two nodes in the pack feed the same op-class downstream (enabling vector chaining)
    (let ((chain-hits 0))
      (declare (type u32 chain-hits))
      (dotimes (i cnt)
        (let* ((x (aref *grv-pk-cur-nodes* i))
               (ex (aref *grv-pk-use-head* x)))
          (declare (type u32 x ex))
          (when (/= ex +grv-none+)
            (let ((ux (aref *grv-pk-use-to* ex)))
              (declare (type u32 ux))
              (let ((j (1+ i)))
                (declare (type u32 j))
                (loop while (< j cnt) do
                  (let* ((y (aref *grv-pk-cur-nodes* j))
                         (ey (aref *grv-pk-use-head* y)))
                    (declare (type u32 y ey))
                    (when (/= ey +grv-none+)
                      (let ((uy (aref *grv-pk-use-to* ey)))
                        (declare (type u32 uy))
                        (when (and (/= ux uy) (/= (aref *grv-pk-op* ux) 0)
                                   (= (aref *grv-pk-op* ux) (aref *grv-pk-op* uy)))
                          (incf chain-hits)))))
                  (incf j)))))))
      (incf score (* chain-hits *grv-pk-cost-move*)))
    score))

(defun grv-pk-search-best (anchor ncands)
  "Search over compatible ready candidates *GRV-PK-CANDS*[0..NCANDS-1] for the highest-saving legal pack
   of size 1..4 containing ANCHOR. Stores winning nodes in *GRV-PK-BEST-NODES* and returns its size (1..4)."
  (declare (type u32 anchor ncands))
  (setf (aref *grv-pk-best-nodes* 0) anchor)
  (let ((best-cnt 1) (best-score 0)
        (lim (if (> ncands +grv-pk-win+) +grv-pk-win+ ncands)))
    (declare (type u32 best-cnt best-score lim))
    ;; Exact search over subsets of size 2, 3, 4 (bounded by window)
    ;; Size 2
    (dotimes (i lim)
      (let ((b (aref *grv-pk-cands* i)))
        (declare (type u32 b))
        (setf (aref *grv-pk-cur-nodes* 0) anchor (aref *grv-pk-cur-nodes* 1) b)
        (when (= (grv-pk-group-legal-p 2) 1)
          (let ((sc (grv-pk-pack-score 2)))
            (declare (type u32 sc))
            (when (> sc best-score)
              (setq best-score sc best-cnt 2)
              (setf (aref *grv-pk-best-nodes* 0) anchor (aref *grv-pk-best-nodes* 1) b)))
          ;; Size 3
          (let ((j (1+ i)))
            (declare (type u32 j))
            (loop while (< j lim) do
              (let ((c (aref *grv-pk-cands* j)))
                (declare (type u32 c))
                (when (= (grv-pk-pair-compat-p b c) 1)
                  (setf (aref *grv-pk-cur-nodes* 2) c)
                  (when (= (grv-pk-group-legal-p 3) 1)
                    (let ((sc3 (grv-pk-pack-score 3)))
                      (declare (type u32 sc3))
                      (when (> sc3 best-score)
                        (setq best-score sc3 best-cnt 3)
                        (setf (aref *grv-pk-best-nodes* 0) anchor
                              (aref *grv-pk-best-nodes* 1) b
                              (aref *grv-pk-best-nodes* 2) c)))
                    ;; Size 4
                    (let ((k (1+ j)))
                      (declare (type u32 k))
                      (loop while (< k lim) do
                        (let ((d (aref *grv-pk-cands* k)))
                          (declare (type u32 d))
                          (when (and (= (grv-pk-pair-compat-p b d) 1) (= (grv-pk-pair-compat-p c d) 1))
                            (setf (aref *grv-pk-cur-nodes* 3) d)
                            (when (= (grv-pk-group-legal-p 4) 1)
                              (let ((sc4 (grv-pk-pack-score 4)))
                                (declare (type u32 sc4))
                                (when (> sc4 best-score)
                                  (setq best-score sc4 best-cnt 4)
                                  (setf (aref *grv-pk-best-nodes* 0) anchor
                                        (aref *grv-pk-best-nodes* 1) b
                                        (aref *grv-pk-best-nodes* 2) c
                                        (aref *grv-pk-best-nodes* 3) d))))))
                        (incf k))))))
              (incf j))))))
    best-cnt))

;;; ---- Commit a packed group & assign lanes ---------------------------------------------------------

(defun grv-pk-emit-group (cnt)
  "Commit *GRV-PK-BEST-NODES*[0..CNT-1] as packed group *GRV-PK-N*, respecting pinned lanes,
   and release newly-ready consumers."
  (declare (type u32 cnt))
  (let ((g *grv-pk-n*) (mask 0))
    (declare (type u32 g mask))
    (incf *grv-pk-n*)
    (dotimes (c 4) (setf (aref *grv-pk-node* (+ (* 4 g) c)) +grv-none+))
    ;; First place pinned nodes into their exact required lanes
    (dotimes (i cnt)
      (let* ((x (aref *grv-pk-best-nodes* i))
             (p (aref *grv-pk-pin* x)))
        (declare (type u32 x p))
        (when (/= p +grv-pk-unpinned+)
          (setf (aref *grv-pk-node* (+ (* 4 g) p)) x
                (aref *grv-pk-group* x) g
                (aref *grv-pk-lane* x) p
                (aref *grv-pk-done* x) 1)
          (setq mask (logior mask (ash 1 p))))))
    ;; Place unpinned nodes into lowest free lanes (preferring ascending node order)
    (dotimes (i cnt)
      (let* ((x (aref *grv-pk-best-nodes* i))
             (p (aref *grv-pk-pin* x)))
        (declare (type u32 x p))
        (when (= p +grv-pk-unpinned+)
          (let ((lane 0))
            (declare (type u32 lane))
            (loop while (and (< lane 4) (logbitp lane mask)) do (incf lane))
            (setf (aref *grv-pk-node* (+ (* 4 g) lane)) x
                  (aref *grv-pk-group* x) g
                  (aref *grv-pk-lane* x) lane
                  (aref *grv-pk-done* x) 1)
            (setq mask (logior mask (ash 1 lane)))))))
    (setf (aref *grv-pk-mask* g) mask)
    (when (> cnt 1)
      (incf *grv-pk-saved-ops* (1- cnt))
      (when (= *grv-pk-inline-lit4* 1)
        (let ((lit-nodes 0))
          (declare (type u32 lit-nodes))
          (dotimes (i cnt)
            (let ((x (aref *grv-pk-best-nodes* i)) (has 0))
              (declare (type u32 x has))
              (dotimes (j (aref *grv-pk-arity* x))
                (let ((sk (aref *grv-pk-skind* (+ (* 3 x) j))))
                  (declare (type u32 sk))
                  (when (or (= sk 2) (= sk 3)) (setq has 1))))
              (when (= has 1) (incf lit-nodes))))
          (when (> lit-nodes 1)
            (incf *grv-pk-saved-lits* (1- lit-nodes))))))
    ;; If a sample node was committed, register its live OUT nodes as belonging to this group at lanes 0..3
    (when (= cnt 1)
      (let ((x (aref *grv-pk-best-nodes* 0)))
        (declare (type u32 x))
        (when (= (aref *grv-kind* x) (grv-kind "sample"))
          (let ((smask 0))
            (declare (type u32 smask))
            (dotimes (c 4)
              (let ((o (grv-p-read-out x c)))
                (declare (type u32 o))
                (when (/= o +grv-none+)
                  (setf (aref *grv-pk-group* o) g
                        (aref *grv-pk-lane* o) c)
                  (setq smask (logior smask (ash 1 c))))))
            (setf (aref *grv-pk-mask* g) smask)))))
    ;; Decrement consumer indegrees and push newly ready nodes
    (dotimes (i cnt)
      (let* ((x (aref *grv-pk-best-nodes* i))
             (e (aref *grv-pk-use-head* x)))
        (declare (type u32 x e))
        (loop while (/= e +grv-none+) do
          (let ((v (aref *grv-pk-use-to* e)))
            (declare (type u32 v))
            (when (> (aref *grv-pk-indeg* v) 0)
              (decf (aref *grv-pk-indeg* v))
              (when (and (= (aref *grv-pk-indeg* v) 0) (= (aref *grv-pk-done* v) 0))
                (setf (aref *grv-pk-ready* *grv-pk-nready*) v)
                (incf *grv-pk-nready*))))
          (setq e (aref *grv-pk-use-next* e))))))
  nil)

(defun grv-pk-schedule ()
  "Run topological ready-set cost-searched packing over all wanted nodes in region 0."
  (let ((left 0))
    (declare (type u32 left))
    (dotimes (x *grv-n*) (when (= (aref *grv-pk-want* x) 1) (incf left)))
    (loop while (> left 0) do
      ;; Compact ready queue (drop already-done entries) and pick lowest-index non-output anchor first
      ;; so producers pack before outputs; among same kind, prefer packable ops with highest potential
      (let ((nr 0) (anchor +grv-none+) (anchor-out 2))
        (declare (type u32 nr anchor anchor-out))
        (dotimes (i *grv-pk-nready*)
          (let ((x (aref *grv-pk-ready* i)))
            (declare (type u32 x))
            (when (= (aref *grv-pk-done* x) 0)
              (setf (aref *grv-pk-ready* nr) x)
              (incf nr)
              (let ((is-out (aref *grv-pk-out-reg* x)))
                (declare (type u32 is-out))
                (when (or (= anchor +grv-none+) (< is-out anchor-out)
                          (and (= is-out anchor-out) (< x anchor)))
                  (setq anchor x anchor-out is-out))))))
        (setq *grv-pk-nready* nr)
        (when (= anchor +grv-none+) (return))
        (let ((cnt 1))
          (declare (type u32 cnt))
          (if (= (aref *grv-pk-op* anchor) 0)
              (setf (aref *grv-pk-best-nodes* 0) anchor)
              (let ((nc 0))
                (declare (type u32 nc))
                (dotimes (i nr)
                  (let ((y (aref *grv-pk-ready* i)))
                    (declare (type u32 y))
                    (when (and (/= y anchor) (= (grv-pk-pair-compat-p anchor y) 1))
                      (setf (aref *grv-pk-cands* nc) y)
                      (incf nc))))
                (setq cnt (grv-pk-search-best anchor nc))))
          (grv-pk-emit-group cnt)
          (decf left cnt)))))
  nil)

;;; ---- Phase 2: Vector-aware 4-component linear-scan register allocator -----------------------------

(defun grv-pk-mark-use (dep pos)
  "Extend the live interval of the packed group producing DEP to POS."
  (declare (type u32 dep pos))
  (let ((n (grv-ra-node-of dep)))
    (declare (type u32 n))
    (when (< n *grv-n*)
      (let ((g (aref *grv-pk-group* n)))
        (declare (type u32 g))
        (when (/= g +grv-none+)
          (when (> pos (aref *grv-pk-gend* g)) (setf (aref *grv-pk-gend* g) pos))))
      (when (= (aref *grv-ra-direct* n) 1)
        (dotimes (i (aref *grv-nargs* n))
          (let ((a (grv-arg-of n i)))
            (declare (type u32 a))
            (when (and (< a *grv-n*) (/= (aref *grv-type* a) +grv-state+))
              (grv-pk-mark-use a pos)))))))
  nil)

(defun grv-pk-needs-vreg-p (g)
  "1 iff packed group G produces a temporary value needing a 4-component register."
  (declare (type u32 g))
  (let ((mask (aref *grv-pk-mask* g)))
    (declare (type u32 mask))
    (when (= mask 0) (return-from grv-pk-needs-vreg-p 0))
    (dotimes (c 4)
      (when (logbitp c mask)
        (let ((x (aref *grv-pk-node* (+ (* 4 g) c))))
          (declare (type u32 x))
          (when (/= x +grv-none+)
            (let ((k (aref *grv-kind* x)))
              (declare (type u32 k))
              (when (or (= (aref *grv-pk-out-reg* x) 1) (= k (grv-kind "kill"))
                        (= k (grv-kind "gamma")) (= k (grv-kind "theta")))
                (return-from grv-pk-needs-vreg-p 0)))
            (return-from grv-pk-needs-vreg-p 1)))))
    ;; Sample groups store their live outputs via *grv-pk-mask* even when *grv-pk-node* has the sample in lane 0
    1))

(defun grv-pk-alloc-vregs (first-reg max-regs)
  "Allocate 4-component registers from FIRST-REG..MAX-REGS (component indices, multiples of 4) for all
   packed groups in *GRV-PK-N*, writing 4*R + lane into *GRV-RA-REG*[x].
   -> 0 on success, 5 when out of registers."
  (declare (type u32 first-reg max-regs))
  (let ((first-v (ash (+ first-reg 3) -2))
        (max-v (ash max-regs -2)))
    (declare (type u32 first-v max-v))
    (dotimes (r +grv-pk-max-vregs+) (setf (aref *grv-pk-vreg-busy* r) 0))
    (setq *grv-pk-nact* 0)
    ;; Compute live intervals over packed schedule positions 0..*grv-pk-n*-1
    (dotimes (g *grv-pk-n*)
      (setf (aref *grv-pk-gstart* g) g
            (aref *grv-pk-gend* g) g
            (aref *grv-pk-pack-reg* g) #xFFFF
            (aref *grv-pk-pack-mask* g) 0))
    (dotimes (g *grv-pk-n*)
      (let ((mask (aref *grv-pk-mask* g)))
        (declare (type u32 mask))
        (dotimes (c 4)
          (let ((x (aref *grv-pk-node* (+ (* 4 g) c))))
            (declare (type u32 x))
            (when (/= x +grv-none+)
              (if (> (aref *grv-pk-arity* x) 0)
                  (dotimes (j (aref *grv-pk-arity* x))
                    (let ((a (aref *grv-pk-arg* (+ (* 3 x) j))))
                      (declare (type u32 a))
                      (when (/= a +grv-none+) (grv-pk-mark-use a g))))
                  (dotimes (i (aref *grv-nargs* x))
                    (let ((a (grv-arg-of x i)))
                      (declare (type u32 a))
                      (when (and (< a *grv-n*) (/= (aref *grv-type* a) +grv-state+))
                        (grv-pk-mark-use a g))))))))))
    ;; Linear scan over packed groups in schedule order
    (dotimes (g *grv-pk-n*)
      ;; Release groups whose last use is strictly before G (never clobbering a live source of G!)
      (let ((k 0))
        (declare (type u32 k))
        (dotimes (i *grv-pk-nact*)
          (let ((ag (aref *grv-pk-act-g* i)))
            (declare (type u32 ag))
            (if (< (aref *grv-pk-gend* ag) g)
                (let ((vr (aref *grv-pk-pack-reg* ag))
                      (vm (aref *grv-pk-pack-mask* ag)))
                  (declare (type u32 vr vm))
                  (setf (aref *grv-pk-vreg-busy* vr) (logand (aref *grv-pk-vreg-busy* vr) (logxor #xF vm))))
                (progn (setf (aref *grv-pk-act-g* k) ag) (incf k)))))
        (setq *grv-pk-nact* k))
      (when (= (grv-pk-needs-vreg-p g) 1)
        (let* ((mask (aref *grv-pk-mask* g))
               (sample-p (let ((n0 (aref *grv-pk-node* (* 4 g))))
                           (declare (type u32 n0))
                           (if (and (/= n0 +grv-none+) (= (aref *grv-kind* n0) (grv-kind "sample"))) 1 0)))
               (pinned-p (let ((p 0))
                           (declare (type u32 p))
                           (dotimes (c 4)
                             (let ((x (aref *grv-pk-node* (+ (* 4 g) c))))
                               (declare (type u32 x))
                               (when (and (/= x +grv-none+) (/= (aref *grv-pk-pin* x) +grv-pk-unpinned+))
                                 (setq p 1))))
                           p))
               (need-cnt (+ (ldb (byte 1 0) mask) (ldb (byte 1 1) mask) (ldb (byte 1 2) mask) (ldb (byte 1 3) mask)))
               (best-r #xFFFF)
               (best-busy 0)
               (best-exact 0))
          (declare (type u32 mask sample-p pinned-p need-cnt best-r best-busy best-exact))
          ;; Search registers first-v..max-v-1: prefer an already partially-busy register where our mask fits
          ;; (keeping total register count minimal), falling back to an empty register
          (let ((r first-v))
            (declare (type u32 r))
            (loop while (< r max-v) do
              (let ((busy (aref *grv-pk-vreg-busy* r)))
                (declare (type u32 busy))
                (let* ((free (logand #xF (logxor #xF busy)))
                       (free-cnt (+ (ldb (byte 1 0) free) (ldb (byte 1 1) free) (ldb (byte 1 2) free) (ldb (byte 1 3) free))))
                  (declare (type u32 free free-cnt))
                  (if (or (= sample-p 1) (= pinned-p 1))
                      ;; Sample outputs and pinned groups require exact lanes MASK (0..3)
                      (when (= (logand busy mask) 0)
                        (when (or (= best-r #xFFFF) (and (> busy 0) (= best-busy 0)))
                          (setq best-r r best-busy busy best-exact 1)))
                      ;; General ALU group: exact lane mask fit preferred, else any register with >= need-cnt free lanes
                      (cond
                        ((= (logand busy mask) 0)
                         (when (or (= best-r #xFFFF) (= best-exact 0) (and (> busy 0) (= best-busy 0)))
                           (setq best-r r best-busy busy best-exact 1)))
                        ((and (= best-exact 0) (>= free-cnt need-cnt))
                         (when (or (= best-r #xFFFF) (and (> busy 0) (= best-busy 0)))
                           (setq best-r r best-busy busy)))))))
              (incf r)))
          (when (= best-r #xFFFF) (return-from grv-pk-alloc-vregs 5))
          ;; Assign lanes inside BEST-R (re-mapping unpinned lanes if needed when best-exact == 0)
          (let ((busy (aref *grv-pk-vreg-busy* best-r))
                (new-mask 0))
            (declare (type u32 busy new-mask))
            (if (= sample-p 1)
                (let ((sx (aref *grv-pk-node* (* 4 g))))
                  (declare (type u32 sx))
                  (setq new-mask mask)
                  (dotimes (c 4)
                    (let ((o (grv-p-read-out sx c)))
                      (declare (type u32 o))
                      (when (/= o +grv-none+)
                        (setf (aref *grv-ra-reg* o) (+ (* 4 best-r) c)
                              (aref *grv-pk-lane* o) c)))))
                (if (= best-exact 1)
                    (progn
                      (setq new-mask mask)
                      (dotimes (c 4)
                        (when (logbitp c mask)
                          (let ((x (aref *grv-pk-node* (+ (* 4 g) c))))
                            (declare (type u32 x))
                            (setf (aref *grv-ra-reg* x) (+ (* 4 best-r) c)
                                  (aref *grv-pk-lane* x) c)))))
                    ;; Re-pack lanes of group G into the free lanes of BEST-R
                    (let ((old0 (aref *grv-pk-node* (+ (* 4 g) 0)))
                          (old1 (aref *grv-pk-node* (+ (* 4 g) 1)))
                          (old2 (aref *grv-pk-node* (+ (* 4 g) 2)))
                          (old3 (aref *grv-pk-node* (+ (* 4 g) 3))))
                      (declare (type u32 old0 old1 old2 old3))
                      (dotimes (c 4) (setf (aref *grv-pk-node* (+ (* 4 g) c)) +grv-none+))
                      (dotimes (i 4)
                        (let ((x (case i (0 old0) (1 old1) (2 old2) (otherwise old3))))
                          (declare (type u32 x))
                          (when (/= x +grv-none+)
                            (let ((lane 0))
                              (declare (type u32 lane))
                              (loop while (and (< lane 4) (logbitp lane (logior busy new-mask))) do (incf lane))
                              (setf (aref *grv-pk-node* (+ (* 4 g) lane)) x
                                    (aref *grv-pk-lane* x) lane
                                    (aref *grv-ra-reg* x) (+ (* 4 best-r) lane))
                              (setq new-mask (logior new-mask (ash 1 lane)))))))
                      (setf (aref *grv-pk-mask* g) new-mask))))
            (setf (aref *grv-pk-vreg-busy* best-r) (logior busy new-mask)
                  (aref *grv-pk-pack-reg* g) best-r
                  (aref *grv-pk-pack-mask* g) new-mask)
            (when (< *grv-pk-nact* 256)
              (setf (aref *grv-pk-act-g* *grv-pk-nact*) g)
              (incf *grv-pk-nact*))))))
    0))

(defun grv-pk-pack (first-reg max-regs cost-op cost-move cost-lit max-in max-const has-inline-lit4)
  "Pack live region-0 nodes into 4-component vector groups (searched by host cost) and allocate
   4-component registers from FIRST-REG..MAX-REGS into *GRV-RA-REG* -> 0 on success, 5 out of registers, 7 edge overflow."
  (declare (type u32 first-reg max-regs cost-op cost-move cost-lit max-in max-const has-inline-lit4))
  (setq *grv-pk-cost-op* cost-op
        *grv-pk-cost-move* cost-move
        *grv-pk-cost-lit* cost-lit
        *grv-pk-max-in* max-in
        *grv-pk-max-const* max-const
        *grv-pk-inline-lit4* has-inline-lit4
        *grv-pk-n* 0
        *grv-pk-saved-ops* 0
        *grv-pk-saved-lits* 0)
  (grv-pk-build-deps)
  (when (/= *grv-pk-edge-overflow* 0) (return-from grv-pk-pack 7))
  (grv-pk-schedule)
  (grv-pk-alloc-vregs first-reg max-regs))
