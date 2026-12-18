;;;; grvkern.lisp - ctil's SPIR-V kernel compiler engine driving grv + grvspv in the static subset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Interim fixed-target (SPIR-V) path, to be replaced by solver-driven target selection.
;;;;
;;;; Phase 1.5 PR 4 (Slice 1): exposes the GRVKERN engine (built in ctil stage 2->3) to ctil's C lowerer
;;;; (tools/btil/src/lower.c) so eligible (independent) loops compile directly into GLCompute SPIR-V modules
;;;; with specialization-constant workgroup size (SpecId 0, default from calibrated probe or subgroup size, BuiltIn WorkgroupSize).
;;;;
;;;; All engine entries take and return fixed-width integers (<= 64 bits, engine.h):
;;;;   - Memory binding state (bindings 0..15) and pending-load joins are tracked internally in *GRVK* across
;;;;     top-level, gamma (if/else), and theta (loop) regions; dirty bindings' final states are rooted at
;;;;     GRVK-COMPILE.
;;;;   - GRVK-COMPILE emits SPIR-V via grvspv-compile with :spec-wg 1 :spec-wg-id 0 and device/probe-driven
;;;;     default workgroup size, returning the word count (or 0 on refusal; GRVK-WHY / GRVK-WHY-KIND explain).

(in-package :isel)

;;; ---- C ABI constants (mirrored in lower.c / gpudisp.c) ----------------------------------------

(defconstant +grvk-bindings+ 16 "storage buffer bindings 0..15 (matches +GS-BINDINGS+)")
(defconstant +grvk-max-loads+ 64 "pending loads buffered per binding before auto-joining")
(defconstant +grvk-gamma-depth+ 32 "maximum nested gamma (if/else) depth")
(defconstant +grvk-theta-depth+ 16 "maximum nested theta (loop) depth")
(defconstant +grvk-max-carry+ 239 "maximum user carried values in a theta loop (256 - 16 - 1)")
(defconstant +grvk-max-gresults+ 240 "maximum user results in a gamma (256 - 16)")

(defconstant +grvk-loads-cap+ 1024)
(defconstant +grvk-gamma-states+ 512)
(defconstant +grvk-theta-inits+ 3824)
(defconstant +grvk-theta-states+ 256)
(defconstant +grvk-stage-cap+ 256)

;; Value type codes for GRVK-CONST, GRVK-ARG, GRVK-OUT (matches grv.lisp)
(defconstant +grvk-type-u32+ +grv-u32+)
(defconstant +grvk-type-bool+ +grv-bool+)
(defconstant +grvk-type-state+ +grv-state+)
(defconstant +grvk-type-u64+ +grv-u64+)

;; Atomic operation codes for GRVK-ATOMIC
(defconstant +grvk-atomic-add+ 0)
(defconstant +grvk-atomic-and+ 1)
(defconstant +grvk-atomic-or+ 2)

;; Refusal codes (0 ok, 1..5 match *GRVSPV-WHY*, 6 grvkern API/capacity error)
(defconstant +grvk-why-ok+ 0)
(defconstant +grvk-why-no-plan+ 1)
(defconstant +grvk-why-unsupported+ 2)
(defconstant +grvk-why-binding+ 3)
(defconstant +grvk-why-capacity+ 4)
(defconstant +grvk-why-operand+ 5)
(defconstant +grvk-why-api+ 6)

;;; ---- Opcode table for GRVK-OP ------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *grvk-ops*
    '(;; 32-bit integer arithmetic, bitwise, shifts, div/rem, compares, select (0..22)
      (0  add      "add"      +grv-u32+  2)
      (1  sub      "sub"      +grv-u32+  2)
      (2  mul      "mul"      +grv-u32+  2)
      (3  and      "and"      +grv-u32+  2)
      (4  or       "or"       +grv-u32+  2)
      (5  xor      "xor"      +grv-u32+  2)
      (6  not      "not"      +grv-u32+  1)
      (7  shl      "shl"      +grv-u32+  2)
      (8  shr      "shr"      +grv-u32+  2)
      (9  asr      "asr"      +grv-u32+  2)
      (10 udiv     "udiv"     +grv-u32+  2)
      (11 urem     "urem"     +grv-u32+  2)
      (12 sdiv     "sdiv"     +grv-u32+  2)
      (13 srem     "srem"     +grv-u32+  2)
      (14 eq       "eq"       +grv-bool+ 2)
      (15 ne       "ne"       +grv-bool+ 2)
      (16 ult      "ult"      +grv-bool+ 2)
      (17 ule      "ule"      +grv-bool+ 2)
      (18 slt      "slt"      +grv-bool+ 2)
      (19 sle      "sle"      +grv-bool+ 2)
      (20 popcnt   "popcnt"   +grv-u32+  1)
      (21 clz      "clz"      +grv-u32+  1)
      (22 select   "select"   +grv-u32+  3)
      ;; Boolean logic (23..26)
      (23 band     "band"     +grv-bool+ 2)
      (24 bor      "bor"      +grv-bool+ 2)
      (25 bxor     "bxor"     +grv-bool+ 2)
      (26 bnot     "bnot"     +grv-bool+ 1)
      ;; 32-bit IEEE float (bits in u32) (27..54)
      (27 fadd     "fadd"     +grv-u32+  2)
      (28 fsub     "fsub"     +grv-u32+  2)
      (29 fmul     "fmul"     +grv-u32+  2)
      (30 fmad     "fmad"     +grv-u32+  3)
      (31 ffma     "ffma"     +grv-u32+  3)
      (32 fdiv     "fdiv"     +grv-u32+  2)
      (33 fsqrt    "fsqrt"    +grv-u32+  1)
      (34 fmin     "fmin"     +grv-u32+  2)
      (35 fmax     "fmax"     +grv-u32+  2)
      (36 fmin2    "fmin2"    +grv-u32+  2)
      (37 fmax2    "fmax2"    +grv-u32+  2)
      (38 frcp     "frcp"     +grv-u32+  1)
      (39 frsq     "frsq"     +grv-u32+  1)
      (40 ffloor   "ffloor"   +grv-u32+  1)
      (41 ftrunc   "ftrunc"   +grv-u32+  1)
      (42 ffract   "ffract"   +grv-u32+  1)
      (43 fround   "fround"   +grv-u32+  1)
      (44 flt      "flt"      +grv-bool+ 2)
      (45 fle      "fle"      +grv-bool+ 2)
      (46 feq      "feq"      +grv-bool+ 2)
      (47 fne      "fne"      +grv-bool+ 2)
      (48 f2i      "f2i"      +grv-u32+  1)
      (49 f2u      "f2u"      +grv-u32+  1)
      (50 i2f      "i2f"      +grv-u32+  1)
      (51 u2f      "u2f"      +grv-u32+  1)
      (52 f2h      "f2h"      +grv-u32+  1)
      (53 h2f      "h2f"      +grv-u32+  1)
      (54 fquant16 "fquant16" +grv-u32+  1)
      ;; 64-bit integer (55..80)
      (55 sext64   "sext64"   +grv-u64+  1)
      (56 zext64   "zext64"   +grv-u64+  1)
      (57 trunc64  "trunc64"  +grv-u32+  1)
      (58 hi64     "hi64"     +grv-u32+  1)
      (59 pack64   "pack64"   +grv-u64+  2)
      (60 add64    "add64"    +grv-u64+  2)
      (61 sub64    "sub64"    +grv-u64+  2)
      (62 mul64    "mul64"    +grv-u64+  2)
      (63 and64    "and64"    +grv-u64+  2)
      (64 or64     "or64"     +grv-u64+  2)
      (65 xor64    "xor64"    +grv-u64+  2)
      (66 not64    "not64"    +grv-u64+  1)
      (67 shl64    "shl64"    +grv-u64+  2)
      (68 shr64    "shr64"    +grv-u64+  2)
      (69 asr64    "asr64"    +grv-u64+  2)
      (70 udiv64   "udiv64"   +grv-u64+  2)
      (71 urem64   "urem64"   +grv-u64+  2)
      (72 sdiv64   "sdiv64"   +grv-u64+  2)
      (73 srem64   "srem64"   +grv-u64+  2)
      (74 eq64     "eq64"     +grv-bool+ 2)
      (75 ne64     "ne64"     +grv-bool+ 2)
      (76 ult64    "ult64"    +grv-bool+ 2)
      (77 ule64    "ule64"    +grv-bool+ 2)
      (78 slt64    "slt64"    +grv-bool+ 2)
      (79 sle64    "sle64"    +grv-bool+ 2)
      (80 select64 "select64" +grv-u64+  3))))

(defmacro define-grvk-ops ()
  "Generate +GRVK-OP-*+ constants and GRVK-EMIT-OP from *GRVK-OPS*."
  `(progn
     ,@(loop for (code sym kind rtype nargs) in *grvk-ops*
             collect `(defconstant ,(intern (format nil "+GRVK-OP-~A+" sym) :isel) ,code))
     (defun grvk-emit-op (op a b c)
       "Build a grv compute node for GRVK-OP opcode OP on operands A, B, C."
       (declare (type u32 op a b c))
       (the u32
            (case op
              ,@(loop for (code sym kind rtype nargs) in *grvk-ops*
                      collect `(,code
                                (the u32
                                     (grv-node ,(grv-kind-number kind) ,rtype 0
                                               ,(if (>= nargs 1) 'a 0)
                                               ,(if (>= nargs 2) 'b 0)
                                               ,(if (>= nargs 3) 'c 0)
                                               ,nargs))))
              (otherwise (grvk-refuse +grvk-why-api+ op)))))))

;;; ---- Engine store & helpers --------------------------------------------------------------------

(defstore grvks *grvk*
  (why)
  (why-kind)
  (gamma-sp)
  (theta-sp)
  (state +grvk-bindings+)
  (dirty +grvk-bindings+)
  (nloads +grvk-bindings+)
  (loads +grvk-loads-cap+)
  (user-stage +grvk-stage-cap+)
  (g-rt +grvk-gamma-depth+)
  (g-re +grvk-gamma-depth+)
  (g-state +grvk-gamma-states+)
  (t-ncarry +grvk-theta-depth+)
  (t-init +grvk-theta-inits+)
  (t-state +grvk-theta-states+))

(defmacro grvk-g (slot &optional i)
  "Access *GRVK* slot (or element I of an array slot)."
  (if i
      `(aref (,(intern (format nil "GRVKS-~A" slot) :isel) *grvk*) ,i)
      `(,(intern (format nil "GRVKS-~A" slot) :isel) *grvk*)))

(defun grvk-refuse (why kind)
  "Record the first grvkern refusal code WHY and KIND; returns 0."
  (declare (type u32 why kind))
  (when (= (grvk-g why) 0)
    (setf (grvk-g why) why (grvk-g why-kind) kind))
  0)

(define-grvk-ops)

(defun grvk-flush-binding (b)
  "Join any pending loads on binding B into its current memory state."
  (declare (type u32 b))
  (let ((n (grvk-g nloads b)))
    (declare (type u32 n))
    (when (> n 0)
      (grv-stage 0 (grvk-g state b))
      (let ((base (* b +grvk-max-loads+)))
        (declare (type u32 base))
        (dotimes (i n)
          (grv-stage (+ i 1) (grvk-g loads (+ base i)))))
      (setf (grvk-g state b) (grv-join (+ n 1))
            (grvk-g nloads b) 0)))
  (grvk-g state b))

(defun grvk-flush-all ()
  "Join pending loads across all bindings 0..15."
  (dotimes (b +grvk-bindings+)
    (grvk-flush-binding b))
  0)

;;; ---- Engine entries ----------------------------------------------------------------------------

(defmacro grvk-entry (name c-name lambda-list &body body)
  "Define a grvkern engine entry lowered by ctil stage 2->3 as grvk_<c-name>."
  `(define-engine-entry grvkern ,name ,c-name ,lambda-list ,@body))

(grvk-entry grvk-reset "reset" ()
  "Reset grv + grvspv state and initialize memory state0 for bindings 0..15."
  (grv-reset)
  (setq *grv-expand-slot* 0
        *grvspv-why* 0
        *grvspv-why-kind* 0
        *gs-words-n* 0
        *gs-ban-srem* 0
        *gs-spec-wg* 1
        *gs-spec-wg-id* 0
        *gs-spec-wg-default* 0)
  (setf (grvk-g why) 0 (grvk-g why-kind) 0 (grvk-g gamma-sp) 0 (grvk-g theta-sp) 0)
  (dotimes (b +grvk-bindings+)
    (setf (grvk-g state b) (grv-node (grv-kind "state0") +grv-state+ b 0 0 0 0)
          (grvk-g dirty b) 0
          (grvk-g nloads b) 0))
  0)

(grvk-entry grvk-const "const" (val ty)
  "Create or CSE a 32-bit u32 (+GRVK-TYPE-U32+) or bool (+GRVK-TYPE-BOOL+) constant node."
  (declare (type u32 val ty))
  (let ((gty (if (= ty +grv-bool+) +grv-bool+ +grv-u32+)))
    (declare (type u32 gty))
    (the u32 (grv-make (grv-kind "const") gty (if (= gty +grv-bool+) (if (= val 0) 0 1) val) 0 0 0 0))))

(grvk-entry grvk-const64 "const64" (val)
  "Create or CSE a 64-bit integer constant node."
  (declare (type u64 val))
  (the u32 (grv-const64 val)))

(grvk-entry grvk-param "param" (index)
  "Uniform parameter word INDEX (set 1 binding 0)."
  (declare (type u32 index))
  (the u32 (grv-node (grv-kind "param") +grv-u32+ index 0 0 0 0)))

(grvk-entry grvk-gid "gid" (comp)
  "WorkgroupId component COMP (0=x, 1=y, 2=z)."
  (declare (type u32 comp))
  (the u32 (grv-node (grv-kind "group-id") +grv-u32+ (logand comp 3) 0 0 0 0)))

(grvk-entry grvk-lid "lid" (comp)
  "LocalInvocationId component COMP (0=x, 1=y, 2=z)."
  (declare (type u32 comp))
  (the u32 (grv-node (grv-kind "local-id") +grv-u32+ (logand comp 3) 0 0 0 0)))

(grvk-entry grvk-op "op" (op a b c)
  "Emit compute node for +GRVK-OP-*+ opcode OP with operands A, B, C."
  (declare (type u32 op a b c))
  (the u32 (grvk-emit-op op a b c)))

(grvk-entry grvk-load "load" (binding addr)
  "Load a 32-bit word at byte address ADDR from storage buffer BINDING (0..15)."
  (declare (type u32 binding addr))
  (when (>= binding +grvk-bindings+)
    (return-from grvk-load (grvk-refuse +grvk-why-binding+ binding)))
  (when (>= (grvk-g nloads binding) +grvk-max-loads+)
    (grvk-flush-binding binding))
  (let* ((st (grvk-g state binding))
         (ld (grv-node (grv-kind "load") +grv-u32+ binding st addr 0 2))
         (nl (grvk-g nloads binding)))
    (declare (type u32 st ld nl))
    (setf (grvk-g loads (+ (* binding +grvk-max-loads+) nl)) ld
          (grvk-g nloads binding) (+ nl 1))
    ld))

(grvk-entry grvk-store "store" (binding addr val)
  "Store 32-bit word VAL at byte address ADDR in storage buffer BINDING (0..15) -> new state."
  (declare (type u32 binding addr val))
  (when (>= binding +grvk-bindings+)
    (return-from grvk-store (grvk-refuse +grvk-why-binding+ binding)))
  (let* ((st0 (grvk-flush-binding binding))
         (st1 (grv-node (grv-kind "store") +grv-state+ binding st0 addr val 3)))
    (declare (type u32 st0 st1))
    (setf (grvk-g state binding) st1
          (grvk-g dirty binding) 1)
    st1))

(grvk-entry grvk-atomic "atomic" (op binding addr val)
  "Atomic RMW (0=add, 1=and, 2=or) at byte address ADDR in BINDING with VAL -> old value."
  (declare (type u32 op binding addr val))
  (when (>= binding +grvk-bindings+)
    (return-from grvk-atomic (grvk-refuse +grvk-why-binding+ binding)))
  (when (> op +grvk-atomic-or+)
    (return-from grvk-atomic (grvk-refuse +grvk-why-api+ op)))
  (grvk-flush-all)
  (dotimes (b +grvk-bindings+)
    (grv-stage b (grvk-g state b)))
  (let ((node (cond ((= op +grvk-atomic-add+) (grv-atomic-add binding +grvk-bindings+ addr val))
                    ((= op +grvk-atomic-and+) (grv-atomic-and binding +grvk-bindings+ addr val))
                    (t (grv-atomic-or binding +grvk-bindings+ addr val)))))
    (declare (type u32 node))
    (dotimes (b +grvk-bindings+)
      (setf (grvk-g state b) (grv-out node (+ b 1) +grv-state+)))
    (setf (grvk-g dirty binding) 1)
    (grv-out node 0 +grv-u32+)))

(grvk-entry grvk-stage "stage" (idx node)
  "Stage NODE at result/carried index IDX for the next GAMMA-SPLIT/CLOSE or THETA-OPEN/CLOSE."
  (declare (type u32 idx node))
  (when (>= idx +grvk-stage-cap+)
    (return-from grvk-stage (grvk-refuse +grvk-why-capacity+ idx)))
  (setf (grvk-g user-stage idx) node)
  node)

(grvk-entry grvk-gamma-open "gamma_open" ()
  "Open a structured gamma (if/else) then-region -> region id."
  (let ((sp (grvk-g gamma-sp)))
    (declare (type u32 sp))
    (when (>= sp +grvk-gamma-depth+)
      (return-from grvk-gamma-open (grvk-refuse +grvk-why-capacity+ 0)))
    (grvk-flush-all)
    (let ((base (* sp +grvk-bindings+))
          (rt (grv-region-open)))
      (declare (type u32 base rt))
      (dotimes (b +grvk-bindings+)
        (setf (grvk-g g-state (+ base b)) (grvk-g state b)))
      (setf (grvk-g g-rt sp) rt
            (grvk-g g-re sp) 0
            (grvk-g gamma-sp) (+ sp 1))
      rt)))

(grvk-entry grvk-gamma-split "gamma_split" (nres)
  "Close the current gamma then-region with NRES staged results and open its else-region -> else region id."
  (declare (type u32 nres))
  (let ((sp (grvk-g gamma-sp)))
    (declare (type u32 sp))
    (when (= sp 0)
      (return-from grvk-gamma-split (grvk-refuse +grvk-why-api+ 0)))
    (when (> nres +grvk-max-gresults+)
      (return-from grvk-gamma-split (grvk-refuse +grvk-why-capacity+ nres)))
    (grvk-flush-all)
    (dotimes (k nres)
      (grv-stage k (grvk-g user-stage k)))
    (dotimes (b +grvk-bindings+)
      (grv-stage (+ nres b) (grvk-g state b)))
    (let* ((idx (- sp 1))
           (base (* idx +grvk-bindings+))
           (rt (grvk-g g-rt idx)))
      (declare (type u32 idx base rt))
      (grv-region-close rt (+ nres +grvk-bindings+))
      (dotimes (b +grvk-bindings+)
        (setf (grvk-g state b) (grvk-g g-state (+ base b))
              (grvk-g nloads b) 0))
      (let ((re (grv-region-open)))
        (declare (type u32 re))
        (setf (grvk-g g-re idx) re)
        re))))

(grvk-entry grvk-gamma-close "gamma_close" (pred nres)
  "Close the current gamma else-region with NRES staged results and emit gamma on PRED -> gamma node."
  (declare (type u32 pred nres))
  (let ((sp (grvk-g gamma-sp)))
    (declare (type u32 sp))
    (when (= sp 0)
      (return-from grvk-gamma-close (grvk-refuse +grvk-why-api+ 0)))
    (when (> nres +grvk-max-gresults+)
      (return-from grvk-gamma-close (grvk-refuse +grvk-why-capacity+ nres)))
    (grvk-flush-all)
    (dotimes (k nres)
      (grv-stage k (grvk-g user-stage k)))
    (dotimes (b +grvk-bindings+)
      (grv-stage (+ nres b) (grvk-g state b)))
    (let* ((idx (- sp 1))
           (rt (grvk-g g-rt idx))
           (re (grvk-g g-re idx)))
      (declare (type u32 idx rt re))
      (setf (grvk-g gamma-sp) idx)
      (grv-region-close re (+ nres +grvk-bindings+))
      (let ((g (grv-gamma pred rt re)))
        (declare (type u32 g))
        (dotimes (b +grvk-bindings+)
          (setf (grvk-g state b) (grv-out g (+ nres b) +grv-state+)
                (grvk-g nloads b) 0))
        g))))

(grvk-entry grvk-theta-open "theta_open" (ncarry)
  "Open a structured theta loop with NCARRY initial values previously staged -> theta region id."
  (declare (type u32 ncarry))
  (let ((sp (grvk-g theta-sp)))
    (declare (type u32 sp))
    (when (or (>= sp +grvk-theta-depth+) (> ncarry +grvk-max-carry+))
      (return-from grvk-theta-open (grvk-refuse +grvk-why-capacity+ ncarry)))
    (let ((ibase (* sp +grvk-max-carry+))
          (sbase (* sp +grvk-bindings+)))
      (declare (type u32 ibase sbase))
      (dotimes (k ncarry)
        (setf (grvk-g t-init (+ ibase k)) (grvk-g user-stage k)))
      (grvk-flush-all)
      (dotimes (b +grvk-bindings+)
        (setf (grvk-g t-state (+ sbase b)) (grvk-g state b)))
      (let ((r (grv-theta-open (+ ncarry +grvk-bindings+))))
        (declare (type u32 r))
        (setf (grvk-g t-ncarry sp) ncarry
              (grvk-g theta-sp) (+ sp 1))
        (dotimes (b +grvk-bindings+)
          (setf (grvk-g state b) (grv-arg r (+ ncarry b) +grv-state+)
                (grvk-g nloads b) 0))
        r))))

(grvk-entry grvk-theta-close "theta_close" (region ncarry)
  "Close theta REGION with NCARRY next values + continue predicate staged -> theta node."
  (declare (type u32 region ncarry))
  (let ((sp (grvk-g theta-sp)))
    (declare (type u32 sp))
    (when (= sp 0)
      (return-from grvk-theta-close (grvk-refuse +grvk-why-api+ 0)))
    (let* ((idx (- sp 1))
           (expected (grvk-g t-ncarry idx)))
      (declare (type u32 idx expected))
      (when (or (/= ncarry expected) (> ncarry +grvk-max-carry+))
        (return-from grvk-theta-close (grvk-refuse +grvk-why-api+ ncarry)))
      (grvk-flush-all)
      (dotimes (k ncarry)
        (grv-stage k (grvk-g user-stage k)))
      (dotimes (b +grvk-bindings+)
        (grv-stage (+ ncarry b) (grvk-g state b)))
      (grv-stage (+ ncarry +grvk-bindings+) (grvk-g user-stage ncarry))
      (grv-region-close region (+ ncarry +grvk-bindings+ 1))
      (let ((ibase (* idx +grvk-max-carry+))
            (sbase (* idx +grvk-bindings+)))
        (declare (type u32 ibase sbase))
        (dotimes (k ncarry)
          (grv-stage k (grvk-g t-init (+ ibase k))))
        (dotimes (b +grvk-bindings+)
          (grv-stage (+ ncarry b) (grvk-g t-state (+ sbase b)))))
      (setf (grvk-g theta-sp) idx)
      (let ((th (grv-theta region (+ ncarry +grvk-bindings+))))
        (declare (type u32 th))
        (dotimes (b +grvk-bindings+)
          (setf (grvk-g state b) (grv-out th (+ ncarry b) +grv-state+)
                (grvk-g nloads b) 0))
        th))))

(grvk-entry grvk-arg "arg" (region idx ty)
  "Loop-carried input IDX of theta REGION with type TY (+GRVK-TYPE-*+)."
  (declare (type u32 region idx ty))
  (grv-arg region idx ty))

(grvk-entry grvk-out "out" (node idx ty)
  "Output IDX of gamma/theta/atomic tuple NODE with type TY (+GRVK-TYPE-*+)."
  (declare (type u32 node idx ty))
  (grv-out node idx ty))

(grvk-entry grvk-compile "compile" (ban-srem wg-default)
  "Root dirty binding states and compile graph to SPIR-V (SpecId 0 default WG-DEFAULT) -> word count or 0."
  (declare (type u32 ban-srem wg-default))
  (when (/= (grvk-g why) 0)
    (return-from grvk-compile 0))
  (when (or (/= (grvk-g gamma-sp) 0) (/= (grvk-g theta-sp) 0))
    (return-from grvk-compile (grvk-refuse +grvk-why-api+ 0)))
  (grvk-flush-all)
  (dotimes (b +grvk-bindings+)
    (when (/= (grvk-g dirty b) 0)
      (grv-root (grvk-g state b))))
  (setq *gs-ban-srem* (if (= ban-srem 0) 0 1)
        *gs-spec-wg* 1
        *gs-spec-wg-id* 0
        *gs-spec-wg-default* wg-default)
  (the u32 (grvspv-compile :spec-wg 1 :spec-wg-id 0 :spec-wg-default *gs-spec-wg-default*)))

(grvk-entry grvk-why "why" ()
  "Refusal reason code of the last GRVK-COMPILE (0 on success)."
  (the u32 (if (/= (grvk-g why) 0) (grvk-g why) *grvspv-why*)))

(grvk-entry grvk-why-kind "why_kind" ()
  "Node kind / binding / opcode associated with GRVK-WHY."
  (the u32 (if (/= (grvk-g why) 0) (grvk-g why-kind) *grvspv-why-kind*)))

(grvk-entry grvk-int64-p "int64_p" ()
  "1 when the last compiled SPIR-V module requires OpCapability Int64, else 0."
  (the u32 *gs-int64*))

(grvk-entry grvk-word-count "word_count" ()
  "Number of 32-bit SPIR-V words produced by the last GRVK-COMPILE."
  (the u32 *gs-words-n*))

(grvk-entry grvk-word "word" (idx)
  "32-bit SPIR-V word at IDX (0 .. GRVK-WORD-COUNT - 1)."
  (declare (type u32 idx))
  (the u32 (if (< idx *gs-words-n*) (aref *gs-words* idx) 0)))

(grvk-entry grvk-compile-rdna "compile_rdna" ()
  "Root dirty binding states and compile graph to GFX10.3 wave32 RDNA2 via SAT-proved grvrdna -> dword count or 0."
  (when (/= (grvk-g why) 0)
    (return-from grvk-compile-rdna 0))
  (when (or (/= (grvk-g gamma-sp) 0) (/= (grvk-g theta-sp) 0))
    (return-from grvk-compile-rdna (grvk-refuse +grvk-why-api+ 0)))
  (grvk-flush-all)
  (dotimes (b +grvk-bindings+)
    (when (/= (grvk-g dirty b) 0)
      (grv-root (grvk-g state b))))
  (the u32 (grvrdna-compile)))

(grvk-entry grvk-rdna-why "rdna_why" ()
  "Refusal reason code of the last GRVK-COMPILE-RDNA (0 on success)."
  (the u32 (if (/= (grvk-g why) 0) (grvk-g why) *grvrdna-why*)))

(grvk-entry grvk-rdna-vgprs "rdna_vgprs" ()
  "VGPR count of the last GRVK-COMPILE-RDNA."
  (the u32 *grvrdna-vgprs*))

(grvk-entry grvk-rdna-sgprs "rdna_sgprs" ()
  "SGPR count of the last GRVK-COMPILE-RDNA."
  (the u32 *grvrdna-sgprs*))

(grvk-entry grvk-rdna-word "rdna_word" (idx)
  "32-bit RDNA2 instruction dword at IDX (0 .. GRVK-COMPILE-RDNA - 1)."
  (declare (type u32 idx))
  (the u32 (if (< idx *rd-pc*) (aref *rd-code* idx) 0)))

(grvk-entry grvk-compile-sm89 "compile_sm89" ()
  "Root dirty binding states and compile graph to SM89 Ada SASS via sm89grv-compile-static -> dword count or 0."
  (when (/= (grvk-g why) 0)
    (return-from grvk-compile-sm89 0))
  (when (or (/= (grvk-g gamma-sp) 0) (/= (grvk-g theta-sp) 0))
    (return-from grvk-compile-sm89 (grvk-refuse +grvk-why-api+ 0)))
  (grvk-flush-all)
  (dotimes (b +grvk-bindings+)
    (when (/= (grvk-g dirty b) 0)
      (grv-root (grvk-g state b))))
  (the u32 (sm89grv-compile-static)))

(grvk-entry grvk-sm89-why "sm89_why" ()
  "Refusal reason code of the last GRVK-COMPILE-SM89 (0 on success)."
  (the u32 (if (/= (grvk-g why) 0) (grvk-g why) (sm89grv-why-code))))

(grvk-entry grvk-sm89-gprs "sm89_gprs" ()
  "GPR allocation count of the last GRVK-COMPILE-SM89."
  (the u32 (sm89grv-gpr-count)))

(grvk-entry grvk-sm89-word "sm89_word" (idx)
  "32-bit SM89 SASS dword at IDX (0 .. GRVK-COMPILE-SM89 - 1)."
  (declare (type u32 idx))
  (the u32 (sm89grv-word idx)))

#+ctil (%engine 'grvkern)
