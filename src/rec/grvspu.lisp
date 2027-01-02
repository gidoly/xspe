;;;; grvspu.lisp - thin Cell SPU back end of core:grv, derived from DEFINSN + :spu-vec + emitspu.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Zero hardcoded SPU opcode tables or hand-written instruction emitters:
;;;;   - Every compute op's semantic lane body comes from DEFGRV-KIND via core:grv-derive-lane-expr
;;;;     (src/core/grvderive.lisp) and is lowered & SAT-proved onto :spu-vec by SPU-LET (emitspu.lisp).
;;;;   - Native-op capability is derived by probing SPU-PLAN; every remaining integer/float kind
;;;;     (udiv/urem/sdiv/srem/popcnt/brev/ubfe/ibfe and exact IEEE-754 binary32 ops) is expanded
;;;;     automatically by core:grvderive + core:grvexp into the proved native basis.
;;;;   - Memory loads/stores, branches, calls, and stops come from DEFINSN effects via SPU-DO.
;;;;   - Register ABI (:link, :sp, :args), quadword width, and GPR count come from DEFABI cell-spu
;;;;     and DEFREGS (src/isa/spu/abi.lisp, state.lisp).
;;;;   - Scratchpad DMA strip sizing delegates to core:grv-derive-strip-plan (:cell :spu passplan,
;;;;     matching CELL-RT-TILE-COUNT) and spujobs.lisp's MFC DMA job generator.
;;;;   - Instruction words come from ISA-ENCODE (SPU-PROGRAM-WORDS).

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+grvspu-q-exec+ +grvspu-q-cover+ +grvspu-q-kill+ +grvspu-q-ids+
            +grvspu-q-param+ +grvspu-q-bind+ +grvspu-q-in+ +grvspu-q-out+
            +grvspu-frame-quads+ +grvspu-frame-bytes+
            grvspu-native-kind-p grvspu-kind-cost grvspu-compile grvspu-run-interp
            grvspu-dma-strip-plan grvspu-dma-trampoline grvspu-dma-job-words
            grvspu-verify-words grvspu-verify-roundtrip-op)
          :rec)

  ;;; ---- Local Store 4-lane SIMT frame layout (all offsets in 16-byte quadwords) -----------

  (defconstant +grvspu-q-exec+  0  "quadword 0 (+0x000): 4x u32 active-lane mask (0 or #xFFFFFFFF)")
  (defconstant +grvspu-q-cover+ 1  "quadword 1 (+0x010): 4x u32 covered-lane mask (0 or #xFFFFFFFF)")
  (defconstant +grvspu-q-kill+  2  "quadword 2 (+0x020): 4x u32 killed-lane mask (output)")
  (defconstant +grvspu-q-ids+   3  "quadword 3 (+0x030): (local0, gid-x, gid-y, gid-z)")
  (defconstant +grvspu-q-param+ 4  "quadwords 4..7 (+0x040): 16 u32 parameter words")
  (defconstant +grvspu-q-bind+  8  "quadwords 8..9 (+0x080): 8 u32 compute binding LS base addresses")
  (defconstant +grvspu-q-in+    10 "quadwords 10..73 (+0x0A0): 64 input slots x 4 lanes")
  (defconstant +grvspu-q-out+   74 "quadwords 74..137 (+0x4A0): 64 output slots x 4 lanes")
  (defconstant +grvspu-frame-quads+ 138 "quadwords per 4-lane SIMT frame")
  (defconstant +grvspu-frame-bytes+ (* +grvspu-frame-quads+ (spu-quad-bytes)))

  ;;; ---- Derived native-kind capability probe (zero hardcoded opcode lists) ----------------

  (defvar *grvspu-cost-cache* (make-hash-table :test 'equal)
    "kind-name -> instruction count or nil: SPU-PLAN cost of DEFGRV-KIND NAME on :spu-vec.")

  (defun grvspu-plan-cost (plan)
    "Number of SPU instructions in a proved SPU-PLAN tree."
    (if (and (consp plan) (eq (first plan) :op))
        (+ 1 (loop for child in (nthcdr 4 plan) sum (grvspu-plan-cost child)))
        0))

  (defun grvspu-kind-cost (name)
    "Cached SPU instruction count for DEFGRV-KIND NAME, or NIL when non-native."
    (multiple-value-bind (val hit) (gethash name *grvspu-cost-cache*)
      (when hit (return-from grvspu-kind-cost val)))
    (let ((cost (cond
                  ((or (grv-kind-prop name :float) (null (grv-kind-prop name :fold))
                       (null (grv-kind-prop name :params))
                       (eq (grv-kind-prop name :type) :u64)
                       (member :u64 (grv-kind-prop name :okinds)))
                   nil)
                  ;; 32x32->32 mul: lo16*lo16 + ((hi16_a*lo16_b + hi16_b*lo16_a) << 16), each
                  ;; half-product covered & SAT-proved by SPU-LET
                  ((string= name "mul")
                   (and (null (spu-refused
                                (spu-plan '(vmap 32 (lambda (a b) (* (wrap 16 a) (wrap 16 b))) (:reg r0) (:reg r1)))
                                (spu-plan '(vmap 32 (lambda (a b) (wrap 32 (ash (* (bit-field a 16 16) (wrap 16 b)) 16))) (:reg r0) (:reg r1)))))
                        5))
                  (t
                   (let* ((nargs (length (grv-kind-prop name :params)))
                          (regs (loop for i below nargs collect `(:reg ,(intern (format nil "P~D" i) :rec))))
                          (expr (grv-derive-lane-expr name regs :lane-bits 32 :bool-mode :mask))
                          (plan nil))
                     (unless (spu-refused (setq plan (spu-plan expr)))
                       (grvspu-plan-cost plan)))))))
      (setf (gethash name *grvspu-cost-cache*) cost)))

  (defun grvspu-native-kind-p (name)
    "T when DEFGRV-KIND NAME lowers directly onto :spu-vec via SPU-LET (derived by probing
     SPU-PLAN on NAME's declared DEFGRV-KIND body; cached)."
    (and (grvspu-kind-cost name) t))

  ;;; ---- Derived SPU lane-shuffle & memory helpers (SPU-LET / SPU-DO / SPU-GATHER) --------

  (defun grvspu-splat-ctrl (lane)
    "128-bit byte-gather control replicating 32-bit big-endian word LANE (0..3) across all 4 words."
    (let ((w 0))
      (dotimes (b 4) (setq w (logior (ash w 8) (+ (* 4 lane) b))))
      (logior (ash w 96) (ash w 64) (ash w 32) w)))

  (defun grvspu-insert-ctrl (lane)
    "128-bit byte-gather control replacing word LANE (0..3) of A with word 0 of B."
    (let ((c 0))
      (dotimes (w 4 c)
        (dotimes (b 4)
          (setq c (logior (ash c 8) (if (= w lane) (+ 16 b) (+ (* 4 w) b))))))))

  (defun grvspu-splat-lane (dst src lane)
    "Replicate word LANE (0..3) of SRC into all 4 words of DST via SPU-GATHER."
    (spu-gather dst src src (spu-constant (grvspu-splat-ctrl lane))))

  (defun grvspu-insert-lane (dst base pref-word lane)
    "Replace word LANE (0..3) of BASE with word 0 of PREF-WORD into DST via SPU-GATHER."
    (spu-gather dst base pref-word (spu-constant (grvspu-insert-ctrl lane))))

  (defun grvspu-emit-op (dst kind expr arg-regs)
    "Emit one native core:grv op onto SPU via SPU-LET (SAT-proved on :spu-vec)."
    (if (string= kind "mul")
        (let ((ra (first arg-regs)) (rb (second arg-regs)))
          (spu-let '(gspu mul-lo) `(vmap 32 (lambda (a b) (* (wrap 16 a) (wrap 16 b))) (:reg ,ra) (:reg ,rb)))
          (spu-let '(gspu mul-h1) `(vmap 32 (lambda (a b) (wrap 32 (ash (* (bit-field a 16 16) (wrap 16 b)) 16))) (:reg ,ra) (:reg ,rb)))
          (spu-let '(gspu mul-h2) `(vmap 32 (lambda (a b) (wrap 32 (ash (* (bit-field a 16 16) (wrap 16 b)) 16))) (:reg ,rb) (:reg ,ra)))
          (spu-let '(gspu mul-hi) '(vmap 32 (lambda (x y) (wrap 32 (+ x y))) (:reg (gspu mul-h1)) (:reg (gspu mul-h2))))
          (spu-let dst '(vmap 32 (lambda (x y) (wrap 32 (+ x y))) (:reg (gspu mul-lo)) (:reg (gspu mul-hi)))))
        (spu-let dst expr)))

  (defun grvspu-emit-any-active (dst mask-reg)
    "Reduce 4-lane mask MASK-REG to nonzero preferred word in DST iff any lane is active (ORX)."
    (spu-let dst `(ash (logior (ash (:reg ,mask-reg) -96)
                               (wrap 32 (ash (:reg ,mask-reg) -64))
                               (wrap 32 (ash (:reg ,mask-reg) -32))
                               (wrap 32 (:reg ,mask-reg)))
                       96)))

  (defun grvspu-emit-select (dst mask-reg then-reg else-reg)
    "Emit 4-lane bitwise select DST := MASK ? THEN : ELSE via derived SPU-LET (SELB)."
    (spu-let dst (grv-derive-lane-expr "select"
                                       (list `(:reg ,mask-reg) `(:reg ,then-reg) `(:reg ,else-reg))
                                       :lane-bits 32 :bool-mode :mask)))

  (defun grvspu-ls-load-lanes (dst base-reg byte-off-reg uniform-p)
    "Load 32-bit words from Local Store at BASE-REG + BYTE-OFF-REG into the 4 lanes of DST."
    (spu-let '(gspu ea) `(vmap 32 (lambda (b o) (wrap 32 (+ b o))) (:reg ,base-reg) (:reg ,byte-off-reg)))
    (if uniform-p
        (progn
          (spu-do :load-at '(gspu lq) '(gspu ea) 0)
          (spu-let '(gspu lw) (spu-rotl-by-addr '(gspu lq) '(gspu ea)))
          (grvspu-splat-lane dst '(gspu lw) 0))
        (progn
          (dotimes (l 4)
            (let ((ea-l (if (= l 0) '(gspu ea) '(gspu eal))))
              (when (> l 0) (spu-turn ea-l '(gspu ea) (* 32 l)))
              (spu-do :load-at '(gspu lq) ea-l 0)
              (spu-let '(gspu lw) (spu-rotl-by-addr '(gspu lq) ea-l))
              (if (= l 0)
                  (spu-move '(gspu lacc) '(gspu lw))
                  (grvspu-insert-lane '(gspu lacc) '(gspu lacc) '(gspu lw) l))))
          (spu-move dst '(gspu lacc)))))

  (defun grvspu-ls-store-lanes (base-reg byte-off-reg val-reg exec-reg)
    "Store 32-bit words of VAL-REG to Local Store at BASE-REG + BYTE-OFF-REG for each active lane in EXEC-REG."
    (spu-let '(gspu sea) `(vmap 32 (lambda (b o) (wrap 32 (+ b o))) (:reg ,base-reg) (:reg ,byte-off-reg)))
    (let ((plan (spu-store-plan 4)))
      (dotimes (l 4)
        (let ((skip (spu-label))
              (ex-l (if (= l 0) exec-reg '(gspu sexl)))
              (ea-l (if (= l 0) '(gspu sea) '(gspu seal)))
              (vl-l (if (= l 0) val-reg '(gspu svll))))
          (when (> l 0)
            (spu-turn ex-l exec-reg (* 32 l))
            (spu-turn ea-l '(gspu sea) (* 32 l))
            (spu-turn vl-l val-reg (* 32 l)))
          (spu-do :branch-if-zero ex-l skip)
          (spu-do :load-at '(gspu sq) ea-l 0)
          (spu-emit-plan (sublis `(((:reg v) . (:reg ,vl-l)) ((:reg q) . (:reg (gspu sq))) ((:reg a) . (:reg ,ea-l)))
                                 plan :test #'equal)
                         '(gspu sm))
          (spu-do :store-at '(gspu sm) ea-l 0)
          (push (list skip) *spu-code*)))))

  (defun grvspu-emit-fsub-template (dst hi-reg lo-reg)
    "Emit exact IEEE-754 binary32 subtraction DST := HI-REG - LO-REG using core:grvderive's
     cached fsub expansion template (shared by ddx and ddy)."
    (let* ((tpl (grv-derive-get-template "fsub" #'grvspu-native-kind-p :spu))
           (steps (getf tpl :steps))
           (nsteps (length steps))
           (last-use (make-array nsteps :initial-element -1))
           (vreg-of (make-array nsteps :initial-element nil))
           (active nil)
           (free nil)
           (next-r 0))
      ;; Compute compact liveness inside the fsub template so scratch registers are reused
      (loop for st in steps for i from 0
            do (dolist (a (fourth st))
                 (when (integerp a) (setf (aref last-use a) i))))
      (let ((res-ref (getf tpl :result)))
        (when (integerp res-ref) (setf (aref last-use res-ref) nsteps)))
      (loop for st in steps for i from 0
            do (let ((still nil))
                 (dolist (act active)
                   (if (< (car act) i) (push (cdr act) free) (push act still)))
                 (setq active still))
               (setq free (sort free #'<))
               (let ((r (if free (pop free) (prog1 next-r (incf next-r)))))
                 (setf (aref vreg-of i) (list 'gspu-dd r))
                 (push (cons (aref last-use i) r) active)))
      (flet ((ref-reg (a)
               (if (and (consp a) (eq (car a) :param))
                   (if (= (second a) 0) hi-reg lo-reg)
                   (aref vreg-of a))))
        (loop for st in steps for i from 0
              do (destructuring-bind (sk sty simm sargs) st
                   (let ((d (aref vreg-of i)))
                     (if (string= sk "const")
                         (let ((v (if (= sty +grv-bool+)
                                      (if (/= (logand simm 1) 0) #xFFFFFFFF 0)
                                      (logand simm #xFFFFFFFF))))
                           (spu-let-word d v))
                         (let* ((aregs (mapcar #'ref-reg sargs))
                                (aexprs (mapcar (lambda (r) `(:reg ,r)) aregs))
                                (expr (grv-derive-lane-expr sk aexprs :lane-bits 32 :bool-mode :mask)))
                           (grvspu-emit-op d sk expr aregs))))))
        (let ((res-ref (getf tpl :result)))
          (spu-move dst (ref-reg res-ref))))))

  ;;; ---- Main SPU grv compiler (active core:grv graph -> SPU machine-code words) -----------

  (defun grvspu-compile (&key (origin #x4000))
    "Compile the active core:grv graph into SPU machine-code words at Local Store address ORIGIN ->
     (values words ir-stats).
     ABI (derived from DEFABI cell-spu):
       r0 (link):   return address in Local Store
       r1 (sp):     preserved
       r3 (frame):  LS address of first 4-lane SIMT frame (+GRVSPU-FRAME-BYTES+ each)
       r4 (banks):  LS address of constant banks (bank b at banks + b * 8192)
       r5 (strips): number of 4-lane strips to process (>= 0)"
    (let* ((ir (grv-derive-prepare #'grvspu-native-kind-p :cache-key :spu
                                   :kind-cost #'grvspu-kind-cost))
           (arg-regs (spu-abi-arg-regs))
           (*spu-code* nil)
           (*spu-cold* nil)
           (*spu-labels* 0)
           (*spu-resident* (make-hash-table :test 'equal))
           (*spu-registers* (list (cons 'link (spu-abi-reg :link))
                                  (cons 'sp (spu-abi-reg :sp))
                                  (cons 'frame (first arg-regs))
                                  (cons 'banks (second arg-regs))
                                  (cons 'strips (third arg-regs))))
           (target
             (list
              :name :spu
              :lanes 4
              :lane-bits 32
              :bool-mode :mask
              :vreg (lambda (slot) (list 'grv-v slot))
              :exec-reg '(gspu exec)
              :cover-reg '(gspu cover)
              :kill-reg '(gspu kill)
              :emit-op #'grvspu-emit-op
              :emit-const (lambda (dst word) (spu-let-word dst word))
              :emit-move (lambda (dst src) (unless (equal dst src) (spu-move dst src)))
              :emit-select #'grvspu-emit-select
              :emit-any-active #'grvspu-emit-any-active
              :emit-branch-zero (lambda (reg lbl) (spu-do :branch-if-zero reg lbl))
              :emit-branch-nz (lambda (reg lbl) (spu-do :branch-if-nonzero reg lbl))
              :emit-branch (lambda (lbl) (spu-do :branch lbl))
              :emit-label (lambda (lbl) (push (list lbl) *spu-code*))
              :emit-input (lambda (dst slot)
                            (spu-do :load-at dst 'frame (+ +grvspu-q-in+ (logand slot 63))))
              :emit-output (lambda (slot val-reg exec-reg)
                             (let ((q (+ +grvspu-q-out+ (logand slot 63))))
                               (spu-let '(gspu out-m)
                                        `(logand (:reg ,exec-reg) (:reg (gspu cover))))
                               (spu-do :load-at '(gspu out-old) 'frame q)
                               (grvspu-emit-select '(gspu out-new) '(gspu out-m) val-reg '(gspu out-old))
                               (spu-do :store-at '(gspu out-new) 'frame q)))
              :emit-param (lambda (dst idx)
                            (let ((p (logand idx 15)))
                              (spu-do :load-at '(gspu pq) 'frame (+ +grvspu-q-param+ (ash p -2)))
                              (grvspu-splat-lane dst '(gspu pq) (logand p 3))))
              :emit-local-id (lambda (dst dim)
                               (if (= (logand dim 3) 0)
                                   (progn
                                     (grvspu-splat-lane '(gspu lid0) '(gspu ids) 0)
                                     (spu-let dst `(vmap 32 (lambda (a b) (wrap 32 (+ a b)))
                                                         (:reg (gspu lid0))
                                                         (:reg ,(spu-constant #x00000000000000010000000200000003)))))
                                   (spu-let-word dst 0)))
              :emit-group-id (lambda (dst dim)
                               (let ((d (logand dim 3)))
                                 (if (< d 3)
                                     (grvspu-splat-lane dst '(gspu ids) (1+ d))
                                     (spu-let-word dst 0))))
              :emit-cbank (lambda (dst bank idx-reg uniform-p)
                            (let ((b-off (* 8192 (logand bank 1))))
                              (spu-let '(gspu cbo)
                                       `(vmap 32 (lambda (i) (wrap 32 (ash (logand i 2047) 2))) (:reg ,idx-reg)))
                              (if (= b-off 0)
                                  (grvspu-ls-load-lanes dst '(gspu banks-v) '(gspu cbo) uniform-p)
                                  (progn
                                    (spu-let '(gspu cba)
                                             `(vmap 32 (lambda (a) (wrap 32 (+ a ,b-off))) (:reg (gspu banks-v))))
                                    (grvspu-ls-load-lanes dst '(gspu cba) '(gspu cbo) uniform-p)))))
              :emit-ddx (lambda (dst src-reg)
                          (spu-gather '(gspu dhi) src-reg src-reg (spu-constant #x04050607040506070C0D0E0F0C0D0E0F))
                          (spu-gather '(gspu dlo) src-reg src-reg (spu-constant #x000102030001020308090A0B08090A0B))
                          (grvspu-emit-fsub-template dst '(gspu dhi) '(gspu dlo)))
              :emit-ddy (lambda (dst src-reg)
                          (spu-gather '(gspu dhi) src-reg src-reg (spu-constant #x08090A0B0C0D0E0F08090A0B0C0D0E0F))
                          (spu-gather '(gspu dlo) src-reg src-reg (spu-constant #x00010203040506070001020304050607))
                          (grvspu-emit-fsub-template dst '(gspu dhi) '(gspu dlo)))
              :emit-kill (lambda (pred-reg exec-reg)
                           (spu-let '(gspu kill)
                                    `(logior (:reg (gspu kill))
                                             (logand (:reg ,exec-reg) (:reg ,pred-reg)))))
              :emit-load (lambda (dst binding addr-reg exec-reg)
                           (declare (ignore exec-reg))
                           (let ((b (logand binding 7)))
                             (spu-do :load-at '(gspu bq) 'frame (+ +grvspu-q-bind+ (ash b -2)))
                             (grvspu-splat-lane '(gspu bbase) '(gspu bq) (logand b 3))
                             (grvspu-ls-load-lanes dst '(gspu bbase) addr-reg nil)))
              :emit-store (lambda (binding addr-reg val-reg exec-reg)
                            (let ((b (logand binding 7)))
                              (spu-do :load-at '(gspu bq) 'frame (+ +grvspu-q-bind+ (ash b -2)))
                              (grvspu-splat-lane '(gspu bbase) '(gspu bq) (logand b 3))
                              (grvspu-ls-store-lanes '(gspu bbase) addr-reg val-reg exec-reg))))))
      ;; Strip loop prologue
      (spu-do :branch-if-zero 'strips :grvspu-exit)
      (grvspu-splat-lane '(gspu banks-v) 'banks 0)
      (push '(:grvspu-strip) *spu-code*)
      (spu-do :load-at '(gspu exec) 'frame +grvspu-q-exec+)
      (spu-do :load-at '(gspu cover) 'frame +grvspu-q-cover+)
      (spu-let-word '(gspu kill) 0)
      (spu-do :load-at '(gspu ids) 'frame +grvspu-q-ids+)
      ;; Lower RVSDG graph body
      (grv-derive-lower ir target)
      ;; Strip loop epilogue
      (spu-do :store-at '(gspu kill) 'frame +grvspu-q-kill+)
      (spu-let 'frame `(vmap 32 (lambda (a) (wrap 32 (+ a ,+grvspu-frame-bytes+))) (:reg frame)))
      (spu-let 'strips '(vmap 32 (lambda (n) (wrap 32 (+ n #xFFFFFFFF))) (:reg strips)))
      (spu-do :branch-if-nonzero 'strips :grvspu-strip)
      (push '(:grvspu-exit) *spu-code*)
      (spu-do :jump 'link)
      (spu-program-end)
      (setq *spu-code* (spu-with-pool *spu-code*))
      (spu-append-pool (spu-pool-names *spu-code*))
      (spu-number-registers)
      (let ((words (spu-program-words origin)))
        (values words (list :words (length words) :vregs (grv-ir-max-vreg ir) :top-reg (spu-program-top)
                            :nodes (length (grv-ir-nodes ir)))))))

  ;;; ---- DMA strip planning & spujobs.lisp MFC DMA job contract ----------------------------

  (defun grvspu-dma-strip-plan (total-strips &key (workers nil) (double-buffer-p t) max-tile-bytes)
    "Partition TOTAL-STRIPS of 4-lane SIMT frames across SPU Local Store DMA tiles using the
     declared :cell :spu passplan capacity facts (matching CELL-RT-TILE-COUNT), or directly
     from cell-spu's declared cost-model properties when :cell passplan is not loaded."
    (let* ((m (find-cost-model 'isa.spu:cell-spu))
           (props (costm-props m))
           (cores (or workers (getf props :cores) 1))
           (total-bytes (* total-strips +grvspu-frame-bytes+)))
      (if (assoc :cell core::*passplan-hosts*)
          (or (grv-derive-strip-plan :cell :spu total-bytes total-strips
                                     :workers cores :double-buffer-p double-buffer-p
                                     :max-tile-bytes max-tile-bytes)
              (list (list :slot 0 :offset 0 :bytes total-bytes :items total-strips
                          :tile-bytes total-bytes :tiles 1 :double-buffer-p double-buffer-p)))
          (let* ((usable (isa.spu::spu-usable-ls-bytes :model m))
                 (cap (or max-tile-bytes (if double-buffer-p (floor usable 2) usable)))
                 (strips-per-tile (max 1 (floor cap +grvspu-frame-bytes+)))
                 (tile-bytes (* strips-per-tile +grvspu-frame-bytes+))
                 (tiles (max 1 (ceiling total-strips strips-per-tile))))
            (list (list :slot 0 :offset 0 :bytes total-bytes :items total-strips
                        :tile-bytes (min total-bytes tile-bytes) :tiles tiles
                        :double-buffer-p double-buffer-p))))))

  (defun grvspu-dma-trampoline (entry-ls frame-ls banks-ls strips &key (origin #x3E000))
    "Emit a tiny SPU trampoline at ORIGIN that loads ABI args (frame-ls, banks-ls, strips)
     and tail-calls the compiled grvspu kernel at ENTRY-LS (using SPU-LET + SPU-DO)."
    (let* ((arg-regs (spu-abi-arg-regs))
           (*spu-code* nil)
           (*spu-cold* nil)
           (*spu-resident* (make-hash-table :test 'equal))
           (*spu-registers* (list (cons 'link (spu-abi-reg :link))
                                  (cons 'sp (spu-abi-reg :sp))
                                  (cons 'frame (first arg-regs))
                                  (cons 'banks (second arg-regs))
                                  (cons 'strips (third arg-regs)))))
      (spu-let-word 'frame frame-ls)
      (spu-let-word 'banks banks-ls)
      (spu-let-word 'strips strips)
      (spu-let-word 'target entry-ls)
      (spu-do :jump 'target)
      (setq *spu-code* (spu-with-pool *spu-code*))
      (spu-append-pool (spu-pool-names *spu-code*))
      (spu-number-registers)
      (spu-program-words origin)))

  (defun grvspu-dma-job-words (&key (at #x3F000) (own #x3F800) (tramp-ls #x3E000)
                                    (frame-ls #x10000) (banks-ls #x18000)
                                    (strips 2) (banks-bytes 0))
    "Emit an spujobs.lisp MFC DMA job driver at AT that streams STRIPS frames (and optional
     banks) between main memory and LS, enters TRAMP-LS (which runs the grvspu kernel), and
     DMAs output frames back to main memory."
    (let* ((fbytes (* strips +grvspu-frame-bytes+))
           (steps (append
                   (list (list :get frame-ls 'frames fbytes))
                   (when (> banks-bytes 0) (list (list :get banks-ls 'banks banks-bytes)))
                   (list (list :enter tramp-ls)
                         (list :put frame-ls 'frames fbytes)))))
      (spu-jobs-words
       (list :at at :own own :given '(frames banks line) :wait :line
             :queue 'line :mark '(line 128)
             :kinds (list (cons 'run steps)
                          (list 'end '(:leave #x102)))))))

  ;;; ---- PC SPU interpreter execution harness (grvrun 8-lane frame compatible) -------------

  (defun grvspu-pack-quad (spu ls-base frame banks q &key (local0 0) (gx 0) (gy 0) (gz 0) bind-bases)
    "Pack 4 lanes (4*Q .. 4*Q+3) of a grvrun 8-lane FRAME into Local Store at LS-BASE."
    (declare (ignore banks))
    (let ((exec-mask (aref frame isel::+gf-ctl+))
          (cov-mask (aref frame (+ isel::+gf-ctl+ 1))))
      (dotimes (l 4)
        (let ((lane (+ (* 4 q) l)))
          (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-exec+) (* 4 l)) 4
                                 (if (logbitp lane exec-mask) #xFFFFFFFF 0))
          (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-cover+) (* 4 l)) 4
                                 (if (logbitp lane cov-mask) #xFFFFFFFF 0))
          (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-kill+) (* 4 l)) 4 0)))
      ;; IDs: (local0 + 4*q, gx, gy, gz)
      (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-ids+) 0) 4 (+ local0 (* 4 q)))
      (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-ids+) 4) 4 gx)
      (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-ids+) 8) 4 gy)
      (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-ids+) 12) 4 gz)
      ;; 16 params
      (dotimes (p 16)
        (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-param+) (* 4 p)) 4
                               (aref frame (+ isel::+gf-param+ p))))
      ;; 8 compute binding LS base addresses
      (dotimes (b 8)
        (isa.spu::spu-ls-store spu (+ ls-base (* 16 +grvspu-q-bind+) (* 4 b)) 4
                               (or (and bind-bases (nth b bind-bases)) 0)))
      ;; 64 inputs and 64 outputs (initial output values preserved for unmasked lanes!)
      (dotimes (k 64)
        (dotimes (l 4)
          (let ((lane (+ (* 4 q) l)))
            (isa.spu::spu-ls-store spu (+ ls-base (* 16 (+ +grvspu-q-in+ k)) (* 4 l)) 4
                                   (aref frame (+ isel::+gf-in+ (* 8 k) lane)))
            (isa.spu::spu-ls-store spu (+ ls-base (* 16 (+ +grvspu-q-out+ k)) (* 4 l)) 4
                                   (aref frame (+ isel::+gf-out+ (* 8 k) lane)))))))
    nil)

  (defun grvspu-unpack-quad (spu ls-base frame q)
    "Unpack 4 lanes (4*Q .. 4*Q+3) from Local Store at LS-BASE back into grvrun 8-lane FRAME."
    (let ((kbits (aref frame (+ isel::+gf-ctl+ 2))))
      (dotimes (l 4)
        (let ((lane (+ (* 4 q) l)))
          (when (/= (isa.spu::spu-ls-load spu (+ ls-base (* 16 +grvspu-q-kill+) (* 4 l)) 4) 0)
            (setq kbits (logior kbits (ash 1 lane))))))
      (setf (aref frame (+ isel::+gf-ctl+ 2)) kbits))
    (dotimes (k 64)
      (dotimes (l 4)
        (let ((lane (+ (* 4 q) l)))
          (setf (aref frame (+ isel::+gf-out+ (* 8 k) lane))
                (isa.spu::spu-ls-load spu (+ ls-base (* 16 (+ +grvspu-q-out+ k)) (* 4 l)) 4)))))
    nil)

  (defun grvspu-run-interp (words frame banks &key (code-ls #x4000) (frame-ls #x20000) (banks-ls #x28000)
                                                   (back-ls #x3000) (strips 2) (local0 0) (gx 0) (gy 0) (gz 0)
                                                   bind-bases (max-steps 2000000) spu)
    "Execute compiled grvspu WORDS on an 8-lane grvrun FRAME and BANKS in the PC SPU interpreter ->
     (values steps spu). When SPU is passed, reuses its LS (e.g. pre-populated compute bindings)."
    (let ((cpu (or spu (isa.spu::make-spu))))
      (isa.spu::spu-load-words cpu words code-ls)
      (isa.spu::spu-load-words cpu (isa.spu::spu-assemble '((isa.spu::stop 0))) back-ls)
      ;; Copy constant banks (4096 u32 words = 16 KiB)
      (when banks
        (dotimes (i (length banks))
          (isa.spu::spu-ls-store cpu (+ banks-ls (* 4 i)) 4 (aref banks i))))
      ;; Reset kill output and pack strips (each strip = 4 lanes)
      (setf (aref frame (+ isel::+gf-ctl+ 2)) 0)
      (dotimes (q strips)
        (grvspu-pack-quad cpu (+ frame-ls (* q +grvspu-frame-bytes+)) frame banks q
                          :local0 local0 :gx gx :gy gy :gz gz :bind-bases bind-bases))
      ;; Set ABI registers from DEFABI cell-spu
      (let ((arg-regs (spu-abi-arg-regs)))
        (setf (aref (isa.spu::spu-gpr cpu) (spu-abi-reg :link)) (ash back-ls 96)
              (aref (isa.spu::spu-gpr cpu) (spu-abi-reg :sp)) (ash #x3FFE0 96)
              (aref (isa.spu::spu-gpr cpu) (first arg-regs)) (ash frame-ls 96)
              (aref (isa.spu::spu-gpr cpu) (second arg-regs)) (ash banks-ls 96)
              (aref (isa.spu::spu-gpr cpu) (third arg-regs)) (ash strips 96)))
      (isa.spu::spu-start cpu code-ls)
      (let ((ran (isa.spu::spu-run cpu max-steps)))
        (unless (= (isa.spu::spu-status cpu) isa.spu::+spu-stopped+)
          (error "grvspu-run-interp: SPU did not stop after ~D steps (status=#x~X pc=#x~X)"
                 ran (isa.spu::spu-status cpu) (isa.spu::spu-pc cpu)))
        (dotimes (q strips)
          (grvspu-unpack-quad cpu (+ frame-ls (* q +grvspu-frame-bytes+)) frame q))
        (values (1- ran) cpu))))

  ;;; ---- Derived DEFINSN word verification & round-trip check ------------------------------

  (defun grvspu-verify-words (words)
    "Verify that every code word in emitted WORDS decodes to a declared src/isa/spu DEFINSN,
     re-encodes via ISA-ENCODE to the identical 32-bit word, and belongs to either a derived
     :spu-vec tile or a derived SPU-INSN-EFFECT -> (values code-count pool-count unique-ops)."
    (let ((insns (isa-insn-list 'isa.spu::spu))
          (vec-ops (mapcar (lambda (tl) (getf tl :op)) (isel::spu-vec-tiles)))
          (code-n 0) (seen nil) (done nil))
      (dolist (w words)
        (unless done
          (let ((insn (find-if (lambda (i) (core::insn-word-p i w)) insns)))
            (unless insn
              (error "grvspu-verify-words: word #x~8,'0X at ~D decodes to no SPU DEFINSN" w code-n))
            ;; Exact decode -> re-encode round-trip check
            (let* ((nm (insn-name insn))
                   (fargs (loop for (f pos width) in (insn-fields insn)
                                append (list (intern (symbol-name f) :keyword) (ldb (byte width pos) w))))
                   (reenc (apply #'isa-encode 'isa.spu::spu nm fargs))
                   (eff (spu-insn-effect insn)))
              (unless (= reenc w)
                (error "grvspu-verify-words: ~A round-trip encode mismatch #x~8,'0X != #x~8,'0X" nm reenc w))
              (unless (or (member nm vec-ops :test #'eq) eff)
                (error "grvspu-verify-words: ~A is neither a derived :spu-vec tile nor an SPU effect" nm))
              (pushnew nm seen :test #'eq)
              (incf code-n)
              (when (and eff (eq (car eff) :jump))
                (setq done t))))))
      (values code-n (- (length words) code-n) (nreverse seen))))

  (defun grvspu-verify-roundtrip-op (kind-name)
    "Formal round-trip proof for a single native core:grv op KIND-NAME:
     lowers KIND-NAME via core:grvderive -> SPU-LET -> ISA-ENCODE -> 32-bit SPU machine words,
     decodes the emitted machine words back through src/isa/spu DEFINSNs (GUEST-WRITES), and
     SAT-proves (PROVE-SAME) that the decoded machine words compute KIND-NAME's exact DEFGRV-KIND
     semantics -> :proved (or signals an error)."
    (let* ((params (grv-kind-prop kind-name :params))
           (nargs (length params))
           (arg-regs (spu-abi-arg-regs))
           (in-regs (subseq arg-regs 0 nargs))
           (in-names (loop for i below nargs collect (intern (format nil "RTIN~D" i) :rec)))
           (out-name 'rtout)
           (out-reg (nth nargs arg-regs))
           (*spu-code* nil)
           (*spu-cold* nil)
           (*spu-resident* (make-hash-table :test 'equal))
           (*spu-registers* (append (list (cons 'link (spu-abi-reg :link))
                                          (cons out-name out-reg))
                                    (mapcar #'cons in-names in-regs)))
           (arg-exprs (mapcar (lambda (nm) `(:reg ,nm)) in-names))
           (want (grv-derive-lane-expr kind-name arg-exprs :lane-bits 32 :bool-mode :mask)))
      (grvspu-emit-op out-name kind-name want in-names)
      (setq *spu-code* (spu-with-pool *spu-code*))
      (spu-append-pool (spu-pool-names *spu-code*))
      (spu-number-registers)
      (let* ((origin #x4000)
             (words (spu-program-words origin))
             (insns (isa-insn-list 'isa.spu::spu))
             (env (make-hash-table :test 'eql))
             (word-vec (coerce words 'vector)))
        (loop for r in in-regs for nm in in-names
              do (setf (gethash r env) (list :reg nm)))
        ;; Symbolically execute the decoded machine words through src/isa/spu DEFINSNs
        (let ((pc 0) (code-limit (count-if #'spu-code-item-p *spu-code*)))
          (loop while (< pc code-limit)
                for w = (aref word-vec pc)
                for insn = (find-if (lambda (i) (core::insn-word-p i w)) insns)
                while insn
                do (let* ((fields (loop for (f pos width) in (insn-fields insn)
                                        collect (cons f (ldb (byte width pos) w))))
                          (eff (spu-insn-effect insn)))
                     (cond
                       ;; Pool load (lqr): read the exact 128-bit constant quadword from the emitted pool
                       ((and eff (eq (car eff) :load-rel))
                        (let* ((rt (cdr (assoc (second eff) fields)))
                               (rel-words (sext (spu-field-width insn (third eff)) (cdr (assoc (third eff) fields))))
                               (qidx (logand (+ pc rel-words) (lognot 3)))
                               (qval (logior (ash (aref word-vec qidx) 96)
                                             (ash (aref word-vec (1+ qidx)) 64)
                                             (ash (aref word-vec (+ qidx 2)) 32)
                                             (aref word-vec (+ qidx 3)))))
                          (setf (gethash rt env) qval)))
                       (t
                        (let* ((tile (or (find (insn-name insn) (isel::spu-vec-tiles) :key (lambda (tl) (getf tl :op)))
                                         (error "grvspu-verify-roundtrip-op: ~A has no :spu-vec tile" (insn-name insn))))
                               (dest-f (cdr (spu-facts (insn-name insn))))
                               (dest-r (cdr (assoc dest-f fields)))
                               (sub (loop for p in (getf tile :params)
                                          for ok in (getf tile :okinds)
                                          for fv = (cdr (assoc p fields))
                                          collect (cons p (if (eq ok :v128)
                                                              (or (gethash fv env) (error "unread reg r~D" fv))
                                                              fv))))
                               (rhs (isel::simp (sublis sub (getf tile :body)))))
                          (setf (gethash dest-r env) rhs)))))
                   (incf pc)))
        (let* ((got (gethash out-reg env))
               (res (spu-with-prover (host in-names)
                      (declare (ignorable host))
                      (prove-same (isel::simp want) got :reg-width 128))))
          (unless (eq (car res) :proved)
            (error "grvspu-verify-roundtrip-op: ~A decoded words failed SAT round-trip: ~S" kind-name res))
          :proved)))))
