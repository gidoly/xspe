;;;; grvcover.lisp - differential tests (CPU reference == grvrun-wave == grvspv GPU) for cover-search batch UNIFY
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(declaim (type (simple-array u32 (262144)) *gc-mem* *gc-init* *gc-want*)
         (type (simple-array u32 (16)) *gc-params* *gc-u1*)
         (type (simple-array u32 (8192)) *gc-frame*)
         (type (simple-array u32 (4096)) *gc-banks* *gc-pval* *gc-pnext* *gc-croot* *gc-csubj*
                                       *gc-sval* *gc-snext* *gc-sid*)
         (type (simple-array u8 (4096)) *gc-ptag* *gc-cnvars* *gc-stag*)
         (type u32 *gc-np* *gc-nc* *gc-ns* *gc-spv-n*))

(defvar *gc-mem* (make-array 262144 :element-type 'u32 :initial-element 0))
(defvar *gc-init* (make-array 262144 :element-type 'u32 :initial-element 0))
(defvar *gc-want* (make-array 262144 :element-type 'u32 :initial-element 0))
(defvar *gc-params* (make-array 16 :element-type 'u32 :initial-element 0))
(defvar *gc-u1* (make-array 16 :element-type 'u32 :initial-element 0))
(defvar *gc-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *gc-banks* (make-array 4096 :element-type 'u32 :initial-element 0))

(defvar *gc-ptag* (make-array 4096 :element-type 'u8 :initial-element 0))
(defvar *gc-pval* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gc-pnext* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gc-croot* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gc-cnvars* (make-array 4096 :element-type 'u8 :initial-element 0))
(defvar *gc-csubj* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gc-stag* (make-array 4096 :element-type 'u8 :initial-element 0))
(defvar *gc-sval* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gc-snext* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gc-sid* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *gc-np* 0)
(defparameter *gc-nc* 0)
(defparameter *gc-ns* 0)
(defparameter *gc-spv-n* 0)

(defun grvrun-load (binding addr)
  (declare (type u32 binding addr) (ignorable binding))
  (aref *gc-mem* (ash addr -2)))

(defun grvrun-store (binding addr val)
  (declare (type u32 binding addr val) (ignorable binding))
  (setf (aref *gc-mem* (ash addr -2)) val)
  nil)

(defun grvrun-atomic (op binding addr val)
  (declare (type u32 op binding addr val) (ignorable binding))
  (let* ((wi (ash addr -2))
         (old (aref *gc-mem* wi))
         (nv (cond ((= op 0) (wrap 32 (+ old val)))
                   ((= op 1) (logand old val))
                   (t (logior old val)))))
    (declare (type u32 wi old nv))
    (setf (aref *gc-mem* wi) nv)
    old))

(defun gc-write-words (path arr n)
  "write N u32 little-endian words from ARR to PATH"
  (declare (type (simple-array u32 (*)) arr) (type u32 n))
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (dotimes (i n)
      (let ((w (aref arr i)))
        (declare (type u32 w))
        (write-byte (logand w #xFF) s)
        (write-byte (logand (ash w -8) #xFF) s)
        (write-byte (logand (ash w -16) #xFF) s)
        (write-byte (logand (ash w -24) #xFF) s)))))

(defun gc-reset-tables ()
  (setq *gc-np* 0 *gc-nc* 0 *gc-ns* 0)
  nil)

(defun gc-p-node (tag val next)
  (declare (type u32 tag val next))
  (let ((i *gc-np*))
    (declare (type u32 i))
    (setf (aref *gc-ptag* i) tag
          (aref *gc-pval* i) val
          (aref *gc-pnext* i) next)
    (setq *gc-np* (+ i 1))
    i))

(defun gc-s-node (tag val next id)
  (declare (type u32 tag val next id))
  (let ((i *gc-ns*))
    (declare (type u32 i))
    (setf (aref *gc-stag* i) tag
          (aref *gc-sval* i) val
          (aref *gc-snext* i) next
          (aref *gc-sid* i) id)
    (setq *gc-ns* (+ i 1))
    i))

(defun gc-add-cand (root nvars &optional (subj 0))
  (declare (type u32 root nvars subj))
  (let ((c *gc-nc*))
    (declare (type u32 c))
    (setf (aref *gc-croot* c) root
          (aref *gc-cnvars* c) nvars
          (aref *gc-csubj* c) subj)
    (setq *gc-nc* (+ c 1))
    c))

(defun gc-populate-pool-and-subject ()
  "build subject (ADD (MUL x y) (MUL x y)) and 10 diverse candidate pattern roots covering MATCH/FAIL/ASK"
  (gc-reset-tables)
  ;; Interned atoms: ADD=10, MUL=11, SUB=12, x=20, y=21, z=99
  ;; Subject S indices (0..7):
  ;;   0: FORM 3 next=8 id=100  (ADD (MUL x y) (MUL x y))
  ;;   1: FORM 3 next=5 id=101  (MUL x y)
  ;;   2: ATOM 11 next=3 id=11  MUL
  ;;   3: ATOM 20 next=4 id=20  x
  ;;   4: ATOM 21 next=5 id=21  y
  ;;   5: FORM 3 next=8 id=101  (MUL x y)  -- structural id matches node 1
  ;;   6: ATOM 11 next=7 id=11  MUL
  ;;   7: ATOM 20 next=8 id=20  x
  ;; Wait: node 5 is FORM 3 so children are 6(MUL), 7(x), 8(y)!
  (gc-s-node +grv-cover-tag-form+ 3 9 100) ; 0: ADD expr
  (gc-s-node +grv-cover-tag-atom+ 10 2 10)  ; 1: ADD
  (gc-s-node +grv-cover-tag-form+ 3 6 101) ; 2: (MUL x y) #1
  (gc-s-node +grv-cover-tag-atom+ 11 4 11)  ; 3: MUL
  (gc-s-node +grv-cover-tag-atom+ 20 5 20)  ; 4: x
  (gc-s-node +grv-cover-tag-atom+ 21 6 21)  ; 5: y
  (gc-s-node +grv-cover-tag-form+ 3 10 101) ; 6: (MUL x y) #2 (same hash-cons id 101!)
  (gc-s-node +grv-cover-tag-atom+ 11 8 11)  ; 7: MUL
  (gc-s-node +grv-cover-tag-atom+ 20 9 20)  ; 8: x
  (gc-s-node +grv-cover-tag-atom+ 21 10 21) ; 9: y
  ;; Fix node 0 s-next=10:
  (setf (aref *gc-snext* 0) 10)

  ;; Pattern templates in pool:
  (let ((r0 0) (r1 0) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0) (r10 0))
    (declare (type u32 r0 r1 r2 r3 r4 r5 r6 r7 r8 r9 r10))
    ;; P0: (ADD v0 v0) -> MATCH, v0 = 2
    (setq r0 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r0 4))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r0 2))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r0 3))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r0 4))
    ;; P1: (ADD (MUL v0 v1) (MUL v1 v0)) -> FAIL on repeated VAR mismatch (y != x)
    (setq r1 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r1 10))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r1 2))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r1 6))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r1 4))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r1 5))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r1 6))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r1 10))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r1 8))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r1 9))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r1 10))
    ;; P2: (ADD (MUL v0 v1) (MUL v0 v1)) -> MATCH, v0=4(x), v1=5(y)
    (setq r2 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r2 10))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r2 2))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r2 6))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r2 4))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r2 5))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r2 6))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r2 10))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r2 8))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r2 9))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r2 10))
    ;; P3: (ADD v0 OPEN) -> ASK (with v0 bound to 2)
    (setq r3 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r3 4))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r3 2))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r3 3))
    (gc-p-node +grv-cover-tag-open+ 0 (+ r3 4))
    ;; P4: (SUB v0 v1) -> FAIL head mismatch
    (setq r4 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r4 4))
    (gc-p-node +grv-cover-tag-atom+ 12 (+ r4 2))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r4 3))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r4 4))
    ;; P5: (ADD v0 v1 v2) -> FAIL form arity mismatch (4 != 3)
    (setq r5 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 4 (+ r5 5))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r5 2))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r5 3))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r5 4))
    (gc-p-node +grv-cover-tag-var+ 2 (+ r5 5))
    ;; P6: bare v7 (exercises MAXV slot 7) -> MATCH v7=0
    (setq r6 *gc-np*)
    (gc-p-node +grv-cover-tag-var+ 7 (+ r6 1))
    ;; P7: bare OPEN -> ASK
    (setq r7 *gc-np*)
    (gc-p-node +grv-cover-tag-open+ 0 (+ r7 1))
    ;; P8: (ADD (MUL OPEN v0) v1) -> ASK nested OPEN
    (setq r8 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r8 7))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r8 2))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r8 6))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r8 4))
    (gc-p-node +grv-cover-tag-open+ 0 (+ r8 5))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r8 6))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r8 7))
    ;; P9: (ADD (MUL v0 v1) z) -> FAIL atom vs form on 2nd child
    (setq r9 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r9 8))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r9 2))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r9 6))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r9 4))
    (gc-p-node +grv-cover-tag-var+ 0 (+ r9 5))
    (gc-p-node +grv-cover-tag-var+ 1 (+ r9 6))
    (gc-p-node +grv-cover-tag-atom+ 99 (+ r9 8))
    ;; P10: deep nested exact (ADD (MUL x y) (MUL x z)) -> FAIL deep leaf atom mismatch
    (setq r10 *gc-np*)
    (gc-p-node +grv-cover-tag-form+ 3 (+ r10 10))
    (gc-p-node +grv-cover-tag-atom+ 10 (+ r10 2))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r10 6))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r10 4))
    (gc-p-node +grv-cover-tag-atom+ 20 (+ r10 5))
    (gc-p-node +grv-cover-tag-atom+ 21 (+ r10 6))
    (gc-p-node +grv-cover-tag-form+ 3 (+ r10 10))
    (gc-p-node +grv-cover-tag-atom+ 11 (+ r10 8))
    (gc-p-node +grv-cover-tag-atom+ 20 (+ r10 9))
    (gc-p-node +grv-cover-tag-atom+ 99 (+ r10 10))
    (gc-add-cand r0 1)
    (gc-add-cand r1 2)
    (gc-add-cand r2 2)
    (gc-add-cand r3 1)
    (gc-add-cand r4 2)
    (gc-add-cand r5 3)
    (gc-add-cand r6 8)
    (gc-add-cand r7 0)
    (gc-add-cand r8 2)
    (gc-add-cand r9 2)
    (gc-add-cand r10 0))
  nil)

(defun gc-run-wave-all (total-words)
  "execute compiled grv graph via grvrun-wave across all workgroups/waves for *GC-NC* candidates"
  (declare (type u32 total-words))
  (dotimes (i total-words) (setf (aref *gc-mem* i) (aref *gc-init* i)))
  (dotimes (i 16) (setf (aref *gc-frame* (+ +gf-param+ i)) (aref *gc-params* i)))
  (setf (aref *gc-frame* +gf-ctl+) 255)
  (let* ((groups (ash (+ *gc-nc* 63) -6)))
    (declare (type u32 groups))
    (dotimes (gx groups)
      (dotimes (w 8)
        (let ((why (grvrun-wave *gc-frame* *gc-banks* gx 0 0 (* w 8))))
          (declare (type u32 why))
          (when (/= why 0)
            (error "grvrun-wave refused execution (~D)" why))))))
  nil)

(defun gc-verify-and-emit (cases-stream name maxv &optional (check-unit 1))
  (declare (type u32 maxv check-unit))
  (let ((total-words (grv-cover-pack-batch *gc-init* *gc-params*
                                           *gc-ptag* *gc-pval* *gc-pnext*
                                           *gc-croot* *gc-cnvars* *gc-csubj*
                                           *gc-stag* *gc-sval* *gc-snext* *gc-sid*
                                           *gc-np* *gc-nc* *gc-ns* maxv)))
    (declare (type u32 total-words))
    ;; 1. Run CPU reference into *gc-want*
    (dotimes (i total-words) (setf (aref *gc-want* i) (aref *gc-init* i)))
    (grv-cover-cpu-run *gc-want* *gc-params*)
    ;; 2. Run grvrun-wave interpreter into *gc-mem*
    (gc-run-wave-all total-words)
    ;; 3. Assert 0 differ across the entire flat buffer
    (let ((diff 0))
      (declare (type u32 diff))
      (dotimes (i total-words)
        (when (/= (aref *gc-mem* i) (aref *gc-want* i))
          (when (< diff 8)
            (format t "~A: cpu vs grvrun word ~D mismatch: got ~8,'0X want ~8,'0X~%"
                    name i (aref *gc-mem* i) (aref *gc-want* i)))
          (setq diff (+ diff 1))))
      (when (/= diff 0)
        (error "~A: CPU reference and grvrun-wave differed in ~D words" name diff)))
    ;; 4. Verify semantic unit expectations on single-subject unit cases
    (when (/= check-unit 0)
      (let ((off-rc (aref *gc-params* +grv-cover-p-rcode+))
            (off-rb (aref *gc-params* +grv-cover-p-rbind+)))
        (declare (type u32 off-rc off-rb))
        (unless (and (= (grv-cover-read-u8 *gc-want* off-rc 0) +grv-cover-res-match+)
                     (= (grv-cover-read-u32 *gc-want* off-rb 0) 2)
                     (= (grv-cover-read-u8 *gc-want* off-rc 1) +grv-cover-res-fail+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 2) +grv-cover-res-match+)
                     (= (grv-cover-read-u32 *gc-want* off-rb (+ (* 2 maxv) 0)) 4)
                     (= (grv-cover-read-u32 *gc-want* off-rb (+ (* 2 maxv) 1)) 5)
                     (= (grv-cover-read-u8 *gc-want* off-rc 3) +grv-cover-res-ask+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 4) +grv-cover-res-fail+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 5) +grv-cover-res-fail+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 6) +grv-cover-res-match+)
                     (= (grv-cover-read-u32 *gc-want* off-rb (+ (* 6 maxv) 7)) 0)
                     (= (grv-cover-read-u8 *gc-want* off-rc 7) +grv-cover-res-ask+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 8) +grv-cover-res-ask+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 9) +grv-cover-res-fail+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 10) +grv-cover-res-fail+))
          (error "~A: semantic assertion failed on cover unit patterns" name))))
    ;; 5. Emit binary artifacts for spirv-val + gpurun --cover
    (let ((dir (symbol-value '*grvspv-dir*)))
      (gc-write-words (format nil "~A/~A.spv" dir name) *gs-words* *gc-spv-n*)
      (gc-write-words (format nil "~A/~A.u0" dir name) *gc-params* 16)
      (gc-write-words (format nil "~A/~A.u1" dir name) *gc-u1* 16)
      (gc-write-words (format nil "~A/~A.in" dir name) *gc-init* total-words)
      (gc-write-words (format nil "~A/~A.want" dir name) *gc-want* total-words)
      (format cases-stream "~A ~D~%" name *gc-nc*)
      (format t "~A: cpu==grvrun OK (~D candidates, ~D words)~%" name *gc-nc* total-words)))
  nil)

(defun gc-extend-candidates (target-nc)
  (declare (type u32 target-nc))
  (let ((base-n *gc-nc*))
    (declare (type u32 base-n))
    (loop while (< *gc-nc* target-nc) do
      (let ((src (mod *gc-nc* base-n)))
        (declare (type u32 src))
        (gc-add-cand (aref *gc-croot* src) (aref *gc-cnvars* src) (aref *gc-csubj* src)))))
  nil)

(defun gc-build-multi-subject-batch (cases-stream name target-nc n-copies)
  "construct a multi-subject heterogeneous batch: S0=(ADD (MUL x y) (MUL x y)), S1=(SUB x y), S2=(ADD (MUL x y) z),
   replicated N-COPIES across the subject table, interleaving candidates across subjects via c-subj"
  (declare (type u32 target-nc n-copies))
  (gc-populate-pool-and-subject)
  ;; Append S1=(SUB x y) [4 nodes] and S2=(ADD (MUL x y) z) [8 nodes] via GRV-COVER-APPEND-SUBJECT
  (let ((s1-tag (make-array 4 :element-type 'u8 :initial-element 0))
        (s1-val (make-array 4 :element-type 'u32 :initial-element 0))
        (s1-next (make-array 4 :element-type 'u32 :initial-element 0))
        (s1-id (make-array 4 :element-type 'u32 :initial-element 0))
        (s2-tag (make-array 8 :element-type 'u8 :initial-element 0))
        (s2-val (make-array 8 :element-type 'u32 :initial-element 0))
        (s2-next (make-array 8 :element-type 'u32 :initial-element 0))
        (s2-id (make-array 8 :element-type 'u32 :initial-element 0))
        (s1-bases (make-array 32 :element-type 'u32 :initial-element 0))
        (s2-bases (make-array 32 :element-type 'u32 :initial-element 0)))
    (declare (type (simple-array u8 (4)) s1-tag) (type (simple-array u8 (8)) s2-tag)
             (type (simple-array u32 (4)) s1-val s1-next s1-id)
             (type (simple-array u32 (8)) s2-val s2-next s2-id)
             (type (simple-array u32 (32)) s1-bases s2-bases))
    ;; S1: (SUB x y)
    (setf (aref s1-tag 0) +grv-cover-tag-form+ (aref s1-val 0) 3 (aref s1-next 0) 4 (aref s1-id 0) 200
          (aref s1-tag 1) +grv-cover-tag-atom+ (aref s1-val 1) 12 (aref s1-next 1) 2 (aref s1-id 1) 12
          (aref s1-tag 2) +grv-cover-tag-atom+ (aref s1-val 2) 20 (aref s1-next 2) 3 (aref s1-id 2) 20
          (aref s1-tag 3) +grv-cover-tag-atom+ (aref s1-val 3) 21 (aref s1-next 3) 4 (aref s1-id 3) 21)
    ;; S2: (ADD (MUL x y) z)
    (setf (aref s2-tag 0) +grv-cover-tag-form+ (aref s2-val 0) 3 (aref s2-next 0) 8 (aref s2-id 0) 300
          (aref s2-tag 1) +grv-cover-tag-atom+ (aref s2-val 1) 10 (aref s2-next 1) 2 (aref s2-id 1) 10
          (aref s2-tag 2) +grv-cover-tag-form+ (aref s2-val 2) 3 (aref s2-next 2) 7 (aref s2-id 2) 101
          (aref s2-tag 3) +grv-cover-tag-atom+ (aref s2-val 3) 11 (aref s2-next 3) 4 (aref s2-id 3) 11
          (aref s2-tag 4) +grv-cover-tag-atom+ (aref s2-val 4) 20 (aref s2-next 4) 5 (aref s2-id 4) 20
          (aref s2-tag 5) +grv-cover-tag-atom+ (aref s2-val 5) 21 (aref s2-next 5) 6 (aref s2-id 5) 21
          (aref s2-tag 6) +grv-cover-tag-atom+ (aref s2-val 6) 21 (aref s2-next 6) 7 (aref s2-id 6) 21
          (aref s2-tag 7) +grv-cover-tag-atom+ (aref s2-val 7) 99 (aref s2-next 7) 8 (aref s2-id 7) 99)
    ;; Wait: child 2 of S2 is node 7 (`z`), child 1 is FORM 3 starting at 2 so children are 3,4,5 and s-next[2] is 6 (then node 6=ATOM 99, total 7 nodes):
    (setf (aref s2-next 0) 7 (aref s2-next 2) 6
          (aref s2-tag 6) +grv-cover-tag-atom+ (aref s2-val 6) 99 (aref s2-next 6) 7 (aref s2-id 6) 99)
    (dotimes (rep n-copies)
      (let ((b1 *gc-ns*))
        (declare (type u32 b1))
        (setf (aref s1-bases rep) b1)
        (setq *gc-ns* (grv-cover-append-subject *gc-stag* *gc-sval* *gc-snext* *gc-sid* *gc-ns*
                                                s1-tag s1-val s1-next s1-id 4))
        (let ((b2 *gc-ns*))
          (declare (type u32 b2))
          (setf (aref s2-bases rep) b2)
          (setq *gc-ns* (grv-cover-append-subject *gc-stag* *gc-sval* *gc-snext* *gc-sid* *gc-ns*
                                                  s2-tag s2-val s2-next s2-id 7)))))
    ;; Build interleaved candidates targeting S0 (0), S1 (b1), S2 (b2) using template roots from pool:
    ;; r0 = croot[0], r1 = croot[1], r3 = croot[3], r4 = croot[4] `(SUB v0 v1)`, r9 = croot[9] `(ADD (MUL v0 v1) z)`
    (let ((r0 (aref *gc-croot* 0))
          (r1 (aref *gc-croot* 1))
          (r3 (aref *gc-croot* 3))
          (r4 (aref *gc-croot* 4))
          (r9 (aref *gc-croot* 9)))
      (declare (type u32 r0 r1 r3 r4 r9))
      (setq *gc-nc* 0)
      (loop while (< *gc-nc* target-nc) do
        (let* ((rep (mod *gc-nc* n-copies))
               (b1 (aref s1-bases rep))
               (b2 (aref s2-bases rep))
               (sel (mod *gc-nc* 6)))
          (declare (type u32 rep b1 b2 sel))
          (cond ((= sel 0) (gc-add-cand r0 1 0))    ; S0 + (ADD v0 v0) -> MATCH, v0=2
                ((= sel 1) (gc-add-cand r4 2 b1))   ; S1 + (SUB v0 v1) -> MATCH, v0=b1+2, v1=b1+3
                ((= sel 2) (gc-add-cand r9 2 b2))   ; S2 + (ADD (MUL v0 v1) z) -> MATCH, v0=b2+4, v1=b2+5
                ((= sel 3) (gc-add-cand r0 1 b2))   ; S2 + (ADD v0 v0) -> FAIL (id 101 != 99)
                ((= sel 4) (gc-add-cand r3 1 b1))   ; S1 + (ADD v0 OPEN) -> FAIL (SUB != ADD)
                (t         (gc-add-cand r1 2 0))))) ; S0 + P1 -> FAIL
      (gc-verify-and-emit cases-stream name 8 0)
      ;; Verify multi-subject offsets in first 6 candidates bit-for-bit:
      (let ((off-rc (aref *gc-params* +grv-cover-p-rcode+))
            (off-rb (aref *gc-params* +grv-cover-p-rbind+))
            (b1-0 (aref s1-bases (mod 1 n-copies)))
            (b2-0 (aref s2-bases (mod 2 n-copies))))
        (declare (type u32 off-rc off-rb b1-0 b2-0))
        (unless (and (= (grv-cover-read-u8 *gc-want* off-rc 0) +grv-cover-res-match+)
                     (= (grv-cover-read-u32 *gc-want* off-rb 0) 2)
                     (= (grv-cover-read-u8 *gc-want* off-rc 1) +grv-cover-res-match+)
                     (= (grv-cover-read-u32 *gc-want* off-rb (+ (* 1 8) 0)) (+ b1-0 2))
                     (= (grv-cover-read-u32 *gc-want* off-rb (+ (* 1 8) 1)) (+ b1-0 3))
                     (= (grv-cover-read-u8 *gc-want* off-rc 2) +grv-cover-res-match+)
                     (= (grv-cover-read-u32 *gc-want* off-rb (+ (* 2 8) 0)) (+ b2-0 4))
                     (= (grv-cover-read-u32 *gc-want* off-rb (+ (* 2 8) 1)) (+ b2-0 5))
                     (= (grv-cover-read-u8 *gc-want* off-rc 3) +grv-cover-res-fail+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 4) +grv-cover-res-fail+)
                     (= (grv-cover-read-u8 *gc-want* off-rc 5) +grv-cover-res-fail+))
          (error "~A: multi-subject pair semantic check failed" name)))))
  nil)

(defun gc-test-slot-crossover ()
  "verify GRV-COVER-SELECT-SLOT switches cleanly from CPU (0) to GPU (1) at the measured round-trip crossover"
  (let ((launch (make-array 8 :element-type 'u64 :initial-element 0))
        (per (make-array 8 :element-type 'u64 :initial-element 0)))
    ;; Slot 0 (CPU): launch=0, 120 ns/cand (120000000 fs)
    ;; Slot 1 (GPU): measured launch=50 us (50000000000 fs), 5 ns/cand (5000000 fs)
    ;; Crossover at N = 50000 / 115 ~ 435 candidates
    (setf (aref launch 0) 0 (aref per 0) 120000000
          (aref launch 1) 50000000000 (aref per 1) 5000000)
    (unless (and (= (grv-cover-select-slot 16 2 launch per) 0)
                 (= (grv-cover-select-slot 256 2 launch per) 0)
                 (= (grv-cover-select-slot 1024 2 launch per) 1)
                 (= (grv-cover-select-slot 2048 2 launch per) 1))
      (error "grv-cover-select-slot crossover mismatch")))
  nil)

(defun gc-run-all ()
  (gc-test-slot-crossover)
  (grv-cover-build-batch-graph 6)
  (let ((n (grvspv-compile)))
    (declare (type u32 n))
    (when (or (= n 0) (/= *grvspv-why* 0))
      (error "grvcover: grvspv-compile failed (n=~D why=~D kind=~D)" n *grvspv-why* *grvspv-why-kind*))
    (setq *gc-spv-n* n))
  (grvrun-prepare)
  (with-open-file (cs (format nil "~A/cases" (symbol-value '*grvspv-dir*))
                      :direction :output :if-exists :supersede)
    (gc-populate-pool-and-subject)
    (gc-verify-and-emit cs "cover_unit" 8 1)
    (dolist (pair '(("cover_65" . 65) ("cover_257" . 257) ("cover_1024" . 1024) ("cover_2048" . 2048)))
      (gc-populate-pool-and-subject)
      (gc-extend-candidates (cdr pair))
      (gc-verify-and-emit cs (car pair) 8 1))
    (gc-build-multi-subject-batch cs "cover_pairs" 192 4)
    (gc-build-multi-subject-batch cs "cover_pairs_1024" 1024 16))
  (format t "grvcover: ~D spirv words verified~%" *gc-spv-n*))

(gc-run-all)
