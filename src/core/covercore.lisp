;;;; covercore.lisp - arch-neutral native C engine for DAG tree-cover DP, O(1) memo/cycle state, and plan-node interning.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Provides three flat-array static-subset kernels lowered into ctil as native C (prefix cvrc_):
;;;;   1. DAG tree-cover DP solver (CVRC-DP-*): bottom-up/fixpoint minimum-cost cover over flat
;;;;      (node, kind) slots and up-to-4-ary tile edges, cycle-safe with deterministic edge-order ties.
;;;;   2. Generation-bumped O(1) cover memo & cycle-state table (CVRC-MEMO-*): open-addressed lookup
;;;;      keyed by (u32 node-id, u32 kind-id) with O(1) reset between covers and zero Lisp allocation.
;;;;   3. Zero-allocation structural plan-node interner (CVRC-PNODE-*): open-addressed C interning of
;;;;      plan nodes (op-id, kind-id, okinds-id, arity, c0..c3) -> compact u32 structural ID.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+cvr-max-slots+ +cvr-max-edges+ +cvr-memo-cap+ +cvr-pn-cap+
            +cvr-inf+ +cvr-none+ +cvr-leaf+
            +cvr-empty+ +cvr-pending+ +cvr-done+ +cvr-fail+
            +cvr-full-slots+ +cvr-full-edges+ +cvr-full-memo+ +cvr-full-pnode+
            cvrs *cvrs*
            cvrc-failed
            cvrc-dp-reset cvrc-dp-leaf cvrc-dp-edge cvrc-dp-solve
            cvrc-dp-cost cvrc-dp-edge-of cvrc-dp-tile-of cvrc-dp-edge-count
            cvrc-memo-reset cvrc-memo-lookup cvrc-memo-cost cvrc-memo-handle cvrc-memo-put
            cvrc-pnode-reset cvrc-pnode-intern cvrc-pnode-count)))

;;; ---- capacities & sentinels ---------------------------------------------------------------

(defconstant +cvr-max-slots+ 65536 "maximum (node, kind) slots in one DP cover")
(defconstant +cvr-max-edges+ 131072 "maximum candidate tile edges in one DP cover")
(defconstant +cvr-memo-cap+ 65536 "open-addressed memo table slots (power of two)")
(defconstant +cvr-memo-mask+ 65535 "bitmask for +CVR-MEMO-CAP+")
(defconstant +cvr-pn-cap+ 65536 "open-addressed plan-node interner slots (power of two)")
(defconstant +cvr-pn-mask+ 65535 "bitmask for +CVR-PN-CAP+")

(defconstant +cvr-inf+ #x3FFFFFFF "infinite / uncovered cost sentinel")
(defconstant +cvr-none+ #xFFFFFFFF "absent edge / tile / slot sentinel")
(defconstant +cvr-leaf+ #xFFFFFFFE "winning cover is a leaf")

(defconstant +cvr-empty+ 0 "memo slot not present in current generation")
(defconstant +cvr-pending+ 1 "memo slot currently on the active recursion stack (cycle guard)")
(defconstant +cvr-done+ 2 "memo slot covered with a plan")
(defconstant +cvr-fail+ 3 "memo slot proved uncovered")

(defconstant +cvr-full-slots+ 1)
(defconstant +cvr-full-edges+ 2)
(defconstant +cvr-full-memo+ 3)
(defconstant +cvr-full-pnode+ 4)

;;; ---- flat store ---------------------------------------------------------------------------

(defstore cvrs *cvrs*
  (failed) (nslots) (nedges)
  (mgen) (mcount)
  (pgen) (pnext)
  ;; DP solver arrays
  (s-leaf +cvr-max-slots+)
  (s-cost +cvr-max-slots+)
  (s-edge +cvr-max-slots+)
  (e-slot +cvr-max-edges+)
  (e-tile +cvr-max-edges+)
  (e-cost +cvr-max-edges+)
  (e-arity +cvr-max-edges+ (unsigned-byte 8))
  (e-c0 +cvr-max-edges+)
  (e-c1 +cvr-max-edges+)
  (e-c2 +cvr-max-edges+)
  (e-c3 +cvr-max-edges+)
  ;; Generation-bumped O(1) memo table
  (m-gen +cvr-memo-cap+)
  (m-node +cvr-memo-cap+)
  (m-kind +cvr-memo-cap+)
  (m-state +cvr-memo-cap+ (unsigned-byte 8))
  (m-cost +cvr-memo-cap+)
  (m-handle +cvr-memo-cap+)
  ;; Generation-bumped structural plan-node interner
  (p-gen +cvr-pn-cap+)
  (p-op +cvr-pn-cap+)
  (p-kind +cvr-pn-cap+)
  (p-okinds +cvr-pn-cap+)
  (p-arity +cvr-pn-cap+ (unsigned-byte 8))
  (p-c0 +cvr-pn-cap+)
  (p-c1 +cvr-pn-cap+)
  (p-c2 +cvr-pn-cap+)
  (p-c3 +cvr-pn-cap+)
  (p-id +cvr-pn-cap+))

(defmacro cvrs (slot &optional (index nil index-p))
  "the store's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "CVRS-~A" slot) :core)))
    (if index-p `(aref (,reader *cvrs*) ,index) `(,reader *cvrs*))))

(defmacro cvr-entry (name c-name lambda-list &body body)
  `(define-engine-entry covercore ,name ,c-name ,lambda-list ,@body))

;;; ---- internal helpers ---------------------------------------------------------------------

(defun cvr-mix32 (x)
  (declare (type u32 x))
  (let* ((a (logxor x (ash x -16)))
         (b (logand (* a #x7FEB352D) #xFFFFFFFF))
         (c (logxor b (ash b -15)))
         (d (logand (* c #x846CA68B) #xFFFFFFFF)))
    (declare (type u32 a b c d))
    (logxor d (ash d -16))))

(defun cvr-memo-slot (node kind)
  (declare (type u32 node kind))
  (let ((h (logand (cvr-mix32 (logxor node (logand (* kind #x9E3779B1) #xFFFFFFFF))) +cvr-memo-mask+))
        (gen (cvrs mgen))
        (probes 0)
        (res +cvr-none+))
    (declare (type u32 h gen probes res))
    (loop while (and (= res +cvr-none+) (< probes +cvr-memo-cap+)) do
      (if (/= (cvrs m-gen h) gen)
          (setq res h)
          (if (and (= (cvrs m-node h) node) (= (cvrs m-kind h) kind))
              (setq res h)
              (setq h (logand (+ h 1) +cvr-memo-mask+)
                    probes (+ probes 1)))))
    res))

(defun cvr-pnode-hash (op kind okinds arity c0 c1 c2 c3)
  (declare (type u32 op kind okinds arity c0 c1 c2 c3))
  (let* ((h (cvr-mix32 (logxor op (logand (* kind #x9E3779B1) #xFFFFFFFF))))
         (h (cvr-mix32 (logxor h (logxor okinds (ash arity 24)))))
         (h (cvr-mix32 (logxor h c0)))
         (h (cvr-mix32 (logxor h c1)))
         (h (cvr-mix32 (logxor h c2)))
         (h (cvr-mix32 (logxor h c3))))
    (declare (type u32 h))
    (logand h +cvr-pn-mask+)))

;;; ---- status entry -------------------------------------------------------------------------

(cvr-entry cvrc-failed "failed" ()
  "0, or why the last operation failed (+CVR-FULL-...+)"
  (cvrs failed))

;;; ---- 1. DAG tree-cover DP solver ----------------------------------------------------------

(cvr-entry cvrc-dp-reset "dp_reset" (nslots)
  "initialize a new DP cover problem with NSLOTS (node, kind) slots -> 1 on success, 0 on overflow"
  (declare (type u32 nslots))
  (if (> nslots +cvr-max-slots+)
      (progn (setf (cvrs failed) +cvr-full-slots+ (cvrs nslots) 0 (cvrs nedges) 0) 0)
      (progn
        (setf (cvrs failed) 0 (cvrs nslots) nslots (cvrs nedges) 0)
        (dotimes (i nslots)
          (setf (cvrs s-leaf i) +cvr-inf+
                (cvrs s-cost i) +cvr-inf+
                (cvrs s-edge i) +cvr-none+))
        1)))

(cvr-entry cvrc-dp-leaf "dp_leaf" (slot cost)
  "register a leaf cover of COST for SLOT (keeps minimum leaf cost)"
  (declare (type u32 slot cost))
  (when (and (< slot (cvrs nslots)) (< cost (cvrs s-leaf slot)))
    (setf (cvrs s-leaf slot) cost))
  0)

(cvr-entry cvrc-dp-edge "dp_edge" (slot tile-id tile-cost arity c0 c1 c2 c3)
  "append a candidate tile edge for SLOT with up to 4 child slots -> edge index, or +CVR-NONE+ if full"
  (declare (type u32 slot tile-id tile-cost arity c0 c1 c2 c3))
  (let ((e (cvrs nedges)))
    (declare (type u32 e))
    (if (or (>= e +cvr-max-edges+) (>= slot (cvrs nslots)) (> arity 4))
        (progn (setf (cvrs failed) +cvr-full-edges+) +cvr-none+)
        (progn
          (setf (cvrs e-slot e) slot
                (cvrs e-tile e) tile-id
                (cvrs e-cost e) tile-cost
                (cvrs e-arity e) arity
                (cvrs e-c0 e) c0
                (cvrs e-c1 e) c1
                (cvrs e-c2 e) c2
                (cvrs e-c3 e) c3
                (cvrs nedges) (+ e 1))
          e))))

(cvr-entry cvrc-dp-solve "dp_solve" (max-rounds)
  "run bottom-up/fixpoint minimum-cost DAG DP up to MAX-ROUNDS passes -> rounds run"
  (declare (type u32 max-rounds))
  (let ((ns (cvrs nslots)) (ne (cvrs nedges)) (rounds 0) (changed 1))
    (declare (type u32 ns ne rounds changed))
    (dotimes (i ns)
      (let ((lc (cvrs s-leaf i)))
        (declare (type u32 lc))
        (setf (cvrs s-cost i) lc
              (cvrs s-edge i) (if (< lc +cvr-inf+) +cvr-leaf+ +cvr-none+))))
    (loop while (and (= changed 1) (< rounds max-rounds)) do
      (setq changed 0
            rounds (+ rounds 1))
      (dotimes (e ne)
        (let ((slot (cvrs e-slot e))
              (total (cvrs e-cost e))
              (ar (cvrs e-arity e))
              (ok 1))
          (declare (type u32 slot total ar ok))
          (when (>= ar 1)
            (let ((c (cvrs s-cost (cvrs e-c0 e))))
              (declare (type u32 c))
              (if (>= c +cvr-inf+) (setq ok 0) (setq total (+ total c)))))
          (when (and (= ok 1) (>= ar 2))
            (let ((c (cvrs s-cost (cvrs e-c1 e))))
              (declare (type u32 c))
              (if (>= c +cvr-inf+) (setq ok 0) (setq total (+ total c)))))
          (when (and (= ok 1) (>= ar 3))
            (let ((c (cvrs s-cost (cvrs e-c2 e))))
              (declare (type u32 c))
              (if (>= c +cvr-inf+) (setq ok 0) (setq total (+ total c)))))
          (when (and (= ok 1) (>= ar 4))
            (let ((c (cvrs s-cost (cvrs e-c3 e))))
              (declare (type u32 c))
              (if (>= c +cvr-inf+) (setq ok 0) (setq total (+ total c)))))
          (when (and (= ok 1) (< total (cvrs s-cost slot)))
            (setf (cvrs s-cost slot) total
                  (cvrs s-edge slot) e)
            (setq changed 1)))))
    rounds))

(cvr-entry cvrc-dp-cost "dp_cost" (slot)
  "minimum cover cost of SLOT, or +CVR-INF+ if uncovered"
  (declare (type u32 slot))
  (if (< slot (cvrs nslots)) (cvrs s-cost slot) +cvr-inf+))

(cvr-entry cvrc-dp-edge-of "dp_edge_of" (slot)
  "winning edge index of SLOT, +CVR-LEAF+ for a leaf, or +CVR-NONE+ if uncovered"
  (declare (type u32 slot))
  (if (< slot (cvrs nslots)) (cvrs s-edge slot) +cvr-none+))

(cvr-entry cvrc-dp-tile-of "dp_tile_of" (slot)
  "winning tile-id of SLOT, or +CVR-NONE+ if leaf or uncovered"
  (declare (type u32 slot))
  (if (< slot (cvrs nslots))
      (let ((e (cvrs s-edge slot)))
        (declare (type u32 e))
        (if (< e (cvrs nedges)) (cvrs e-tile e) +cvr-none+))
      +cvr-none+))

(cvr-entry cvrc-dp-edge-count "dp_edge_count" ()
  "number of candidate tile edges currently loaded"
  (cvrs nedges))

;;; ---- 2. Generation-bumped O(1) cover memo & cycle-state table -----------------------------

(cvr-entry cvrc-memo-reset "memo_reset" ()
  "O(1) reset of the cover memo table via generation bump"
  (let ((g (+ (cvrs mgen) 1)))
    (declare (type u32 g))
    (when (= g 0)
      (dotimes (i +cvr-memo-cap+) (setf (cvrs m-gen i) 0))
      (setq g 1))
    (setf (cvrs mgen) g (cvrs mcount) 0 (cvrs failed) 0)
    g))

(cvr-entry cvrc-memo-lookup "memo_lookup" (node kind)
  "lookup (NODE, KIND) in the active memo generation -> +CVR-EMPTY+, +CVR-PENDING+, +CVR-DONE+, or +CVR-FAIL+"
  (declare (type u32 node kind))
  (let ((s (cvr-memo-slot node kind)))
    (declare (type u32 s))
    (if (and (/= s +cvr-none+) (= (cvrs m-gen s) (cvrs mgen)))
        (cvrs m-state s)
        +cvr-empty+)))

(cvr-entry cvrc-memo-cost "memo_cost" (node kind)
  "stored cost for (NODE, KIND), or +CVR-INF+ if absent"
  (declare (type u32 node kind))
  (let ((s (cvr-memo-slot node kind)))
    (declare (type u32 s))
    (if (and (/= s +cvr-none+) (= (cvrs m-gen s) (cvrs mgen)))
        (cvrs m-cost s)
        +cvr-inf+)))

(cvr-entry cvrc-memo-handle "memo_handle" (node kind)
  "stored plan handle for (NODE, KIND), or +CVR-NONE+ if absent"
  (declare (type u32 node kind))
  (let ((s (cvr-memo-slot node kind)))
    (declare (type u32 s))
    (if (and (/= s +cvr-none+) (= (cvrs m-gen s) (cvrs mgen)))
        (cvrs m-handle s)
        +cvr-none+)))

(cvr-entry cvrc-memo-put "memo_put" (node kind state cost handle)
  "insert or update (NODE, KIND) -> (STATE, COST, HANDLE) -> 1 on success, 0 if full"
  (declare (type u32 node kind state cost handle))
  (let ((s (cvr-memo-slot node kind))
        (gen (cvrs mgen)))
    (declare (type u32 s gen))
    (if (= s +cvr-none+)
        (progn (setf (cvrs failed) +cvr-full-memo+) 0)
        (progn
          (when (/= (cvrs m-gen s) gen)
            (if (>= (cvrs mcount) 49152)
                (progn (setf (cvrs failed) +cvr-full-memo+) (return-from cvrc-memo-put 0))
                (setf (cvrs m-gen s) gen
                      (cvrs m-node s) node
                      (cvrs m-kind s) kind
                      (cvrs mcount) (+ (cvrs mcount) 1))))
          (setf (cvrs m-state s) state
                (cvrs m-cost s) cost
                (cvrs m-handle s) handle)
          1))))

;;; ---- 3. Zero-allocation structural plan-node interner -------------------------------------

(cvr-entry cvrc-pnode-reset "pnode_reset" ()
  "O(1) reset of the structural plan-node interner via generation bump"
  (let ((g (+ (cvrs pgen) 1)))
    (declare (type u32 g))
    (when (= g 0)
      (dotimes (i +cvr-pn-cap+) (setf (cvrs p-gen i) 0))
      (setq g 1))
    (setf (cvrs pgen) g (cvrs pnext) 0 (cvrs failed) 0)
    g))

(cvr-entry cvrc-pnode-intern "pnode_intern" (op kind okinds arity c0 c1 c2 c3)
  "intern a structural plan node (OP, KIND, OKINDS, ARITY, C0..C3) -> unique u32 ID >= 1, or 0 if full"
  (declare (type u32 op kind okinds arity c0 c1 c2 c3))
  (let ((h (cvr-pnode-hash op kind okinds arity c0 c1 c2 c3))
        (gen (cvrs pgen))
        (probes 0)
        (res 0))
    (declare (type u32 h gen probes res))
    (loop while (and (= res 0) (< probes +cvr-pn-cap+)) do
      (if (/= (cvrs p-gen h) gen)
          (if (>= (cvrs pnext) 49152)
              (progn (setf (cvrs failed) +cvr-full-pnode+) (setq probes +cvr-pn-cap+))
              (let ((id (+ (cvrs pnext) 1)))
                (declare (type u32 id))
                (setf (cvrs p-gen h) gen
                      (cvrs p-op h) op
                      (cvrs p-kind h) kind
                      (cvrs p-okinds h) okinds
                      (cvrs p-arity h) arity
                      (cvrs p-c0 h) c0
                      (cvrs p-c1 h) c1
                      (cvrs p-c2 h) c2
                      (cvrs p-c3 h) c3
                      (cvrs p-id h) id
                      (cvrs pnext) id)
                (setq res id)))
          (if (and (= (cvrs p-op h) op)
                   (= (cvrs p-kind h) kind)
                   (= (cvrs p-okinds h) okinds)
                   (= (cvrs p-arity h) arity)
                   (= (cvrs p-c0 h) c0)
                   (= (cvrs p-c1 h) c1)
                   (= (cvrs p-c2 h) c2)
                   (= (cvrs p-c3 h) c3))
              (setq res (cvrs p-id h))
              (setq h (logand (+ h 1) +cvr-pn-mask+)
                    probes (+ probes 1)))))
    res))

(cvr-entry cvrc-pnode-count "pnode_count" ()
  "number of interned plan nodes in the current generation"
  (cvrs pnext))

#+ctil (%engine 'covercore)
