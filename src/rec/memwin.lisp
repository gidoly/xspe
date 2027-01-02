;;;; memwin.lisp - host-neutral declarative memory-window guards, guarded instruction fallbacks, and RAM/window steps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared memory-window guard layer for CPU recompilers (loaded after guest.lisp and before per-guest glue):
;;;;   1. Guarded instruction boilerplate (WITH-REC-GUARDED-INSN): saves/restores dirty alias masks across an inline
;;;;      interpreter fallback and patches every recorded miss jump.
;;;;   2. Declarative row-based memory guards (DEFINE-REC-MEM-GUARD + WITH-REC-MEM-APPEND):
;;;;      - RAM rows: mirror mask, base, size, whole-span inclusive check [pa, pa + bytes) for any span 1..128 bytes
;;;;        (not required to be a power of 2), optional single-access boundary cross check, and arbitrary mark tables
;;;;        checked across every touched grain (GX 32-byte marks, 256-byte code lines, pages).
;;;;      - FIFO :append rows: host-array append windows (buffer + count + open flag) for single stores while
;;;;        count + bytes < cap and open != 0, automatically refusing multi-word spans and falling back on the
;;;;        filling write.
;;;;   3. Step-based RAM/window emitters (DEFINE-REC-RAM-READ, DEFINE-REC-RAM-WRITE, DEFINE-REC-WINDOW):
;;;;      lifted from mips.lisp over the same host-neutral range/window/code-line guard primitives.

(in-package :rec)

(defmacro rec-word-bits ()
  "host integer register width in bits (32 on IA-32, 64 on 64-bit hosts)"
  (host-layer (rec-host-key) :word-bits))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-memwin-name (prefix &rest parts)
    "the symbol PREFIX-PARTS... in :REC"
    (intern (format nil "~A-~{~A~}" (symbol-name prefix) parts) :rec)))

;;; ---- miss jump recording and guarded fast-path + inline fallback ------------------------------------------

(declaim (type (simple-array u32 (8)) *rec-outs*)
         (type (simple-array u32 (4)) *rec-io-outs*)
         (type u8 *rec-nouts* *rec-io-nouts*))
(defparameter *rec-outs* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
  "where the rel32 of each jump to the interpreter's way of the access being written ends")
(defparameter *rec-nouts* 0)
(defparameter *rec-io-outs* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
  "where the rel32 of each jump to the in-block I/O callback ends")
(defparameter *rec-io-nouts* 0)

(defun rec-record-out (patch)
  "record a branch patch site PATCH to the interpreter's way of the access being written"
  (declare (type u32 patch))
  (setf (aref *rec-outs* *rec-nouts*) patch)
  (setq *rec-nouts* (+ *rec-nouts* 1))
  nil)

(defun rec-record-io-out (patch)
  "record a branch patch site PATCH to the in-block I/O callback of the access being written"
  (declare (type u32 patch))
  (setf (aref *rec-io-outs* *rec-io-nouts*) patch)
  (setq *rec-io-nouts* (+ *rec-io-nouts* 1))
  nil)

(defconstant +rec-guard-max-outs+ 32 "capacity of *REC-GUARD-OUTS*")
(declaim (type (simple-array u32 (32)) *rec-guard-outs*)
         (type u8 *rec-guard-nouts*)
         (type u32 *rec-guard-ram-miss*))
(defparameter *rec-guard-outs* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
  "patch positions of jumps to the interpreter fallback recorded by a declarative memory guard")
(defparameter *rec-guard-nouts* 0)
(defparameter *rec-guard-ram-miss* 0
  "deferred final RAM range-miss patch position handed from a memory guard to an :append row")

(defun rec-guard-miss (patch)
  "record a non-zero branch patch position PATCH for the current guarded instruction"
  (declare (type u32 patch))
  (unless (= patch 0)
    (setf (aref *rec-guard-outs* *rec-guard-nouts*) patch)
    (setq *rec-guard-nouts* (+ *rec-guard-nouts* 1)))
  nil)

(defun rec-guard-patch-misses ()
  "patch every miss jump recorded in *REC-GUARD-OUTS* to the current emission position"
  (dotimes (k *rec-guard-nouts*)
    (rec-patch-rel32 (aref *rec-guard-outs* k)))
  nil)

(defmacro with-rec-guarded-insn ((&key fallback (outs :guard) begin-insn vdirty inline-flush always extra-done)
                                 &body body)
  "Emit a guarded fast-path BODY with an inline interpreter FALLBACK for every recorded miss jump.
   OUTS selects :guard (*REC-GUARD-OUTS*) or :ram (*REC-OUTS*). When ALWAYS is nil, the slow path is
   emitted only when at least one miss was recorded during BODY. Saves *REC-DIRTY* (and *REC-VDIRTY*
   when VDIRTY is true) across the slow path so the fallback flushes only pre-instruction dirty aliases
   while the fast path keeps its post-instruction dirty mask."
  (let* ((d0 '%rec-guard-dirty0)
         (vd0 '%rec-guard-vdirty0)
         (df '%rec-guard-dirtyf)
         (done '%rec-guard-done)
         (k '%rec-guard-k)
         (reset-form (ecase outs
                       (:guard '(setq *rec-guard-nouts* 0))
                       (:ram '(setq *rec-nouts* 0))))
         (count-var (ecase outs (:guard '*rec-guard-nouts*) (:ram '*rec-nouts*)))
         (patch-form (ecase outs
                       (:guard '(rec-guard-patch-misses))
                       (:ram `(dotimes (,k *rec-nouts*) (rec-patch-rel32 (aref *rec-outs* ,k)))))))
    (let ((slow-path
            `(progn
               (rec-vc-barrier)
               (let ((,df *rec-dirty*)
                     (,done (rec-emit-skip)))
                 (declare (type u64 ,df) (type u32 ,done))
                 ,patch-form
                 ,@(when begin-insn '((rec-begin-insn)))
                 (setq *rec-dirty* ,d0 ,@(when vdirty `(*rec-vdirty* ,vd0)))
                 ,fallback
                 (setq *rec-dirty* ,df ,@(when vdirty `(*rec-vdirty* ,vd0)))
                 (rec-patch-rel32 ,done)
                 ,@(loop for d in extra-done collect `(unless (= ,d 0) (rec-patch-rel32 ,d)))))))
      `(progn
         ,@(when inline-flush '((setq *rec-blk-inline-flush* 1)))
         (rec-vc-barrier)
         (let ((,d0 *rec-dirty*) ,@(when vdirty `((,vd0 *rec-vdirty*))))
           (declare (type u64 ,d0) ,@(when vdirty `((type u32 ,vd0))))
           ,reset-form
           ,@body
           ,(if always slow-path `(when (/= ,count-var 0) ,slow-path)))))))

;;; ---- declarative row-based memory-window guards -----------------------------------------------------------

(defun rec-emit-mark-span-check (addr base bytes shift pre-marked table t1 t2)
  "Check every grain (size 2^SHIFT) in TABLE touched by [ADDR, ADDR + BYTES), recording each miss via
   REC-GUARD-MISS. When PRE-MARKED > 0 and BYTES <= PRE-MARKED, checking offset 0 alone covers the access
   (e.g. pre-marked 32-byte GX blocks or single-grain accesses already guarded by a cross-check).
   Otherwise checks offsets 0, G, 2*G, ..., floor((BYTES - 1)/G)*G and BYTES - 1 (all touched grains)."
  (declare (type u8 addr shift t1 t2) (type u32 base bytes pre-marked) (type u64 table))
  (rec-guard-miss (rec-emit-code-line-check addr base shift table t1 t2))
  (when (and (> bytes 1) (or (= pre-marked 0) (> bytes pre-marked)))
    (let ((grain (ash 1 shift))
          (last (1- bytes))
          (off (ash 1 shift)))
      (declare (type u32 grain last off))
      (loop while (< off last) do
        (rec-guard-miss (rec-emit-code-line-check addr (wrap 32 (- base off)) shift table t1 t2))
        (setq off (+ off grain)))
      (rec-guard-miss (rec-emit-code-line-check addr (wrap 32 (- base last)) shift table t1 t2))))
  nil)

(defun rec-emit-cross-guard (ea t1 bytes load-span store-span store)
  "For single accesses (1 < BYTES <= 8), guard against crossing LOAD-SPAN (loads) or STORE-SPAN (stores)."
  (declare (type u8 ea t1 store) (type u32 bytes load-span store-span))
  (when (and (> bytes 1) (<= bytes 8))
    (let ((span (if (= store 1) store-span load-span)))
      (declare (type u32 span))
      (when (> span 0)
        (rec-emit-mask-u32 t1 ea (1- span))
        (rec-guard-miss (rec-emit-cmp-u32-branch t1 (- span bytes) 2)))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-mem-guards* nil
    "((name . (:ram-rows ... :append-rows ...)) ...): declared DEFINE-REC-MEM-GUARD tables")

  (defun rec-mem-guard-parse-row (clause)
    (destructuring-bind (tag row-name &key append when (mask #xFFFFFFFF) base size (pa :offset) cross marks
                                           buf count open (cap 32) big (max-bytes 8))
        clause
      (declare (ignore tag))
      (unless (and base size)
        (error "define-rec-mem-guard: row ~S requires :base and :size" row-name))
      (when append
        (unless (and buf count open)
          (error "define-rec-mem-guard: :append row ~S requires :buf, :count, and :open" row-name))
        (when (and (integerp cap) (or (<= cap 0) (> cap 256)))
          (error "define-rec-mem-guard: :append row ~S :cap ~D must be in 1..256 (8-bit counter)" row-name cap))
        (when (and (integerp cap) (integerp max-bytes) (<= cap max-bytes))
          (error "define-rec-mem-guard: :append row ~S :cap ~D must exceed :max-bytes ~D" row-name cap max-bytes)))
      (list :name row-name :append append :when when :mask mask :base base :size size :pa pa
            :cross cross :marks marks :buf buf :count count :open open :cap cap :big big :max-bytes max-bytes)))

  (defun rec-mem-guard-worst-misses (pre top-cross ram-rows append-rows)
    "Conservative upper bound on miss jumps recorded for a 128-byte span across all declared rows."
    (let ((n (+ 1 (length pre) (if top-cross 1 0))))
      (dolist (row ram-rows)
        (when (getf row :cross) (incf n))
        (dolist (m (getf row :marks))
          (let* ((raw (getf m :shift))
                 (sh (cond ((integerp raw) raw)
                           ((and (symbolp raw) (boundp raw) (integerp (symbol-value raw))) (symbol-value raw))
                           (t nil))))
            (incf n (if sh (+ (ceiling 128 (ash 1 sh)) 2) 1)))))
      (incf n (* 3 (length append-rows)))
      n))

  (defun rec-mem-guard-mark-form (mark)
    (destructuring-bind (&key table (base 0) shift stores-only (pre-marked 0) (single-grain-max 0)) mark
      (unless (and table shift)
        (error "define-rec-mem-guard: mark ~S requires :table and :shift" mark))
      (let* ((single-max (max pre-marked single-grain-max))
             (call `(rec-emit-mark-span-check pa ,base bytes ,shift ,single-max ,table t1 t2)))
        (if stores-only `(when (= store 1) ,call) call))))

  (defun rec-mem-guard-cross-form (cross)
    (when cross
      (destructuring-bind (&key (load 0) (store 0)) cross
        `(rec-emit-cross-guard ea t1 bytes ,load ,store store))))

  (defun rec-mem-guard-ram-row-body (row)
    (let* ((mask (getf row :mask))
           (base (getf row :base))
           (size (getf row :size))
           (pa-mode (getf row :pa))
           (dst (if (eq pa-mode :keep) 't1 'pa))
           (phys (and (consp pa-mode) (eq (car pa-mode) :phys) (second pa-mode)))
           (cross (rec-mem-guard-cross-form (getf row :cross)))
           (marks (mapcar #'rec-mem-guard-mark-form (getf row :marks))))
      `((setq miss (rec-emit-range-guard ,dst ea ,mask ,base (- ,size bytes) 1))
        ,@(when (eq pa-mode :ea) '((rec-mov-u32 pa ea)))
        ,@(when (and phys (not (eql phys 0)))
            `((rec-emit-sub-u32-imm pa (wrap 32 (- ,phys)))))
        ,@(when cross (list cross))
        ,@marks)))

  (defun rec-mem-guard-append-row-form (row ea pa bytes big t1 t2 val prepare hit-sym)
    (let ((when-form (getf row :when))
          (mask (getf row :mask))
          (base (getf row :base))
          (size (getf row :size))
          (buf (getf row :buf))
          (cnt (getf row :count))
          (open (getf row :open))
          (cap (getf row :cap))
          (row-big (getf row :big))
          (max-bytes (getf row :max-bytes)))
      `(when (and (<= ,bytes ,max-bytes)
                  ,@(when row-big `((= ,big ,row-big)))
                  ,@(when when-form `(,when-form)))
         (if (= ram-ok 0)
             (setq ram-ok (rec-emit-skip))
             (setq ,hit-sym (rec-emit-skip)))
         (rec-patch-rel32 amiss)
         (setq amiss (rec-emit-range-guard ,t1 ,ea ,mask ,base (- ,size ,bytes) 1))
         (rec-emit-host-addr ,t2 ,open)
         (rec-emit-stack-access ,t2 1 8 ,t1 0)
         (rec-guard-miss (rec-emit-test-u32-z ,t1 #xFF))
         (rec-emit-host-addr ,t2 ,cnt)
         (rec-emit-stack-access ,t2 1 8 ,t1 0)
         (rec-guard-miss (rec-emit-cmp-u32-branch ,t1 (- ,cap ,bytes) 1))
         ,@(when prepare (list prepare))
         (rec-emit-host-addr ,t2 ,cnt)
         (rec-emit-stack-access ,t2 1 8 ,pa 0)
         (rec-emit-host-addr ,t2 ,buf)
         (rec-emit-add64 ,t2 ,t2 ,pa)
         (rec-emit-host-store ,t2 (ash ,bytes 3) ,val ,(if row-big row-big big))
         (rec-emit-stack-add ,pa ,bytes)
         (rec-emit-host-addr ,t2 ,cnt)
         (rec-emit-stack-access ,t2 0 8 ,pa 0)))))

(defmacro define-rec-mem-guard (name &body clauses)
  "Declare a host-neutral memory-window guard function NAME from row declarations.
   Clauses:
     (:pre FORM ...)               pre-checks run when optional CHECK-PRE is 1 (record misses via REC-GUARD-MISS)
     (:init-pa :ea)                initialize PA = (u32)EA before testing rows
     (:cross :load L :store S)     optional single-access boundary cross check before row 0
     (:row ROW-NAME                RAM row (whole-span [pa, pa + bytes) check for bytes 1..128):
       [:when PRED] :mask M :base B :size S
       [:pa (:offset | :ea | :keep | (:phys P))]
       [:cross (:load L :store S)]
       [:marks ((:table ADDR :base MB :shift SH [:stores-only T] [:pre-marked N] [:single-grain-max N]) ...)])
     (:row ROW-NAME :append t      FIFO host-array append row (single stores only; refuses multi-word spans):
       [:when PRED] :mask M :base B :size S :buf BUF-ADDR :count CNT-ADDR :open OPEN-ADDR
       [:cap 32] [:big 1] [:max-bytes 8])
   Generated function signature: (NAME ea pa store bytes t1 t2 &optional (check-pre 1) (defer-miss 0)) -> pa."
  (let ((pre nil) (init-pa nil) (top-cross nil) (ram-rows nil) (append-rows nil))
    (dolist (c clauses)
      (unless (consp c) (error "define-rec-mem-guard ~S: invalid clause ~S" name c))
      (case (car c)
        (:pre (setq pre (append pre (cdr c))))
        (:init-pa (setq init-pa (second c)))
        (:cross (setq top-cross (cdr c)))
        (:row (let ((r (rec-mem-guard-parse-row c)))
                (if (getf r :append) (push r append-rows) (push r ram-rows))))
        (t (error "define-rec-mem-guard ~S: unknown clause ~S" name c))))
    (setq ram-rows (nreverse ram-rows) append-rows (nreverse append-rows))
    (unless ram-rows (error "define-rec-mem-guard ~S: at least one RAM :row is required" name))
    (when (getf (first ram-rows) :when)
      (error "define-rec-mem-guard ~S: first RAM :row ~S cannot have :when (at least one unconditional RAM row is required)"
             name (getf (first ram-rows) :name)))
    (let ((worst (rec-mem-guard-worst-misses pre top-cross ram-rows append-rows)))
      (when (> worst +rec-guard-max-outs+)
        (error "define-rec-mem-guard ~S: worst-case miss jumps (~D) exceed *REC-GUARD-OUTS* capacity (~D)"
               name worst +rec-guard-max-outs+)))
    (let ((hit-vars (loop for k from 1 below (length ram-rows)
                          collect (intern (format nil "HIT-~D" k) :rec)))
          (desc (list :ram-rows ram-rows :append-rows append-rows)))
      (setf *rec-mem-guards* (cons (cons name desc) (remove name *rec-mem-guards* :key #'car)))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (setf *rec-mem-guards* (cons (cons ',name ',desc) (remove ',name *rec-mem-guards* :key #'car))))
         (defun ,name (ea pa store bytes t1 t2 &optional (check-pre 1) (defer-miss 0))
           "Validate span [EA, EA + BYTES) against declared memory rows; record misses in *REC-GUARD-OUTS* and return PA."
           (declare (type u8 ea pa store t1 t2 check-pre defer-miss) (type u32 bytes)
                    (ignorable store t1 t2 check-pre defer-miss))
           (let ((miss 0) ,@(loop for h in hit-vars collect `(,h 0)))
             (declare (type u32 miss ,@hit-vars))
             (setq *rec-guard-ram-miss* 0)
             ,@(when pre `((when (= check-pre 1) ,@pre)))
             ,@(when (eq init-pa :ea) '((rec-mov-u32 pa ea)))
             ,@(when top-cross (list (rec-mem-guard-cross-form top-cross)))
             ,@(rec-mem-guard-ram-row-body (first ram-rows))
             ,@(loop for row in (rest ram-rows)
                     for h in hit-vars
                     for body = `((setq ,h (rec-emit-skip))
                                  (rec-patch-rel32 miss)
                                  ,@(rec-mem-guard-ram-row-body row))
                     collect (if (getf row :when)
                                 `(when ,(getf row :when) ,@body)
                                 `(progn ,@body)))
             (if (= defer-miss 1)
                 (setq *rec-guard-ram-miss* miss)
                 (rec-guard-miss miss))
             ,@(loop for h in hit-vars
                     collect `(unless (= ,h 0) (rec-patch-rel32 ,h)))
             pa))))))

(defmacro with-rec-mem-append ((name ea pa bytes big t1 t2 &key (check-pre 1) (val t1) prepare) &body ram-body)
  "Emit a single-access store guarded by NAME (from DEFINE-REC-MEM-GUARD):
   runs RAM-BODY when EA hits a RAM row, and when NAME declares any :append FIFO rows, chains them on the
   RAM range-miss (writing BYTES bytes into buffer + count while count + bytes < cap and open != 0, and
   merging right after RAM-BODY so any base-register update runs for both paths). Expands with zero overhead
   when NAME declares no :append rows."
  (let* ((entry (or (assoc name *rec-mem-guards*)
                    (error "with-rec-mem-append: unknown guard ~S (not declared with DEFINE-REC-MEM-GUARD)" name)))
         (append-rows (getf (cdr entry) :append-rows)))
    (if (null append-rows)
        `(progn
           (,name ,ea ,pa 1 ,bytes ,t1 ,t2 ,check-pre)
           ,@(when prepare (list prepare))
           ,@ram-body)
        (let ((ahit-vars (loop for k from 0 below (length append-rows)
                               collect (intern (format nil "%REC-APPEND-HIT-~D" k) :rec))))
          `(progn
             (,name ,ea ,pa 1 ,bytes ,t1 ,t2 ,check-pre 1)
             ,@(when prepare (list prepare))
             ,@ram-body
             (when (/= *rec-guard-ram-miss* 0)
               (let ((ram-ok 0) (amiss *rec-guard-ram-miss*) ,@(loop for h in ahit-vars collect `(,h 0)))
                 (declare (type u32 ram-ok amiss ,@ahit-vars) (ignorable ,@ahit-vars))
                 ,@(loop for row in append-rows
                         for h in ahit-vars
                         collect (rec-mem-guard-append-row-form row ea pa bytes big t1 t2 val prepare h))
                 (rec-guard-miss amiss)
                 ,@(loop for h in ahit-vars collect `(unless (= ,h 0) (rec-patch-rel32 ,h)))
                 (unless (= ram-ok 0) (rec-patch-rel32 ram-ok)))))))))

;;; ---- step-based RAM and wrapping-window emitters (MIPS and shared bus maps) -------------------------------
;;;
;;; A machine's load from its RAM, from its memory map (DEFINE-REC-RAM-READ): REC-MEM-READ, the N-bit load at the
;;; address in the kept register (REC-LOAD-ADDR's), out to the interpreter's way (REC-OUT) unless every step
;;; holds, read into the kept register in guest order. The steps, in order, are the map's facts:
;;;   (:below V)         the address is below V (unsigned)
;;;   (:clear M)         the address has no bit of M set (a segment, a mirror outside RAM)
;;;   :sext32            the address is a sign-extended word (on IA-32 the plan supplies the guard)
;;;   (:range M B S)     the offset (address AND M) - B, in 32 bits, is below S: a B past M adds 2^32 - B
;;;   (:wrap-window B S) the plans give an offset in S bytes at B; a crossing access goes to the step
;;;   :bswap             last: reverse the bytes of a load or a window store
;;;   :align             the address is a multiple of the access's size
;;;   (:mask M)          the offset in guest memory is the address AND M (RAM's mirrors folded)
;;;   (:in LO HI)        that offset is in [LO, HI)
;;;   (:window B S ...)  an address in [B, B + S) is another memory the map holds at that same offset (or :flat)
;;;   (:code M)          store step: the line of the offset in M's code memory holds no block's code (*CODE-LINES*)
;;;   (:io FN)           in-block I/O callback table for aligned non-RAM accesses

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun code-step-forms (who st steps)
    "the code of a store's step ST, (:code M) (above), the last of STEPS: the line of the offset in K1 in M's
     code memory (core's DEFINE-CODE-WATCH) marked, out; the offset's range (a (:mask M), (:in LO HI) or (:range M B
     S) step before it) must be in that memory. A B past the mask M adds: the offsets then start at 2^32 - B"
    (let* ((pkg (or (find-package (second st)) (error "~(~A~): no package ~S" who (second st))))
           (w (or (cdr (assoc (package-name pkg) *code-watches* :test #'string=))
                  (error "~(~A~): ~S declares no code memory (DEFINE-CODE-WATCH)" who (second st))))
           (base (getf w :base)) (end (+ base (getf w :bytes))) (shift (getf w :line-shift))
           (lines (or (find-symbol "*CODE-LINES*" pkg) (error "~(~A~): ~S has no *CODE-LINES*" who (second st))))
           (range (find-if (lambda (x) (and (consp x) (member (car x) '(:mask :in :range)))) steps :from-end t)))
      (unless (and range (case (car range)
                           (:mask (and (= base 0) (<= (1+ (second range)) end)))
                           (:range (let* ((lim (fourth range))
                                          (hi (cond ((integerp lim) lim)
                                                    ((and (symbolp lim) (boundp lim)) (symbol-value lim))))
                                          (b (third range))
                                          (lo (if (and (integerp b) (> b (second range))) (- (ash 1 32) b) 0)))
                                     (and (<= base lo) (integerp hi) (<= hi end))))
                           (t (and (<= base (second range)) (<= (third range) end)))))
        (error "~(~A~): the offset ~S is not in ~S's code memory [~X, ~X)" who range (second st) base end))
      `((let ((k (rec-temp)) (l (rec-temp)))
          (declare (type u8 k l))
          (rec-record-out (rec-emit-code-line-check k1 ,base ,shift (,(rec-lines-at-of pkg) ,lines) k l))
          (rec-temp-free k 255)
          (rec-temp-free l 255)))))

  (defun ram-step-forms (who steps &key rmw)
    "the code of the memory map's STEPS (above) for WHO (a macro's name, for its errors): K1 the offset in guest
     memory of the address in K0, else a jump out (REC-RECORD-OUT); a store's steps (WHO DEFINE-REC-RAM-WRITE) send
     every address no window holds out. When (:window ...) appears after (:clear ...), RAM is checked first on the
     hot path and the window is tested only when (:clear ...) fails."
    (let* ((io-step (find-if (lambda (st) (and (consp st) (eq (car st) :io))) steps))
           (steps (remove io-step steps))
           (window-p (find-if (lambda (st) (and (consp st) (eq (car st) :window))) steps))
           (store-p (eq who 'define-rec-ram-write))
           (win-mask (and window-p (integerp (fourth window-p)) (fourth window-p)))
           (win-zero (and window-p (second (member :zero-wait window-p))))
           (win-flat (and window-p (cadr (member :flat window-p))))
           (win-pos (and window-p (position window-p steps :test #'eq)))
           (clear-pos (position-if (lambda (st) (and (consp st) (eq (car st) :clear))) steps))
           (ram-first-win (and win-pos clear-pos (> win-pos clear-pos)))
           (non-win-steps (remove window-p steps :test #'eq)))
      (when (> (count-if (lambda (st) (and (consp st) (eq (car st) :window))) steps) 1)
        (error "~(~A~): one (:window B S) step at most" who))
      (when (and ram-first-win
                 (> (count-if (lambda (st) (and (consp st) (eq (car st) :clear))) steps) 1))
        (error "~(~A~): one (:clear M) step at most with RAM-first (:window ...): ~S" who steps))
      ;; a store's steps past its windows reach a memory that may hold code: they end with the code lines' test
      (when (and store-p (find-if-not (lambda (st) (or (eq st :align) (and (consp st) (eq (car st) :window)))) steps)
                 (not (and (consp (car (last non-win-steps))) (eq (car (car (last non-win-steps))) :code))))
        (error "~(~A~): a store into a memory that may hold code ends with (:code M): ~S" who steps))
      (flet ((rec-miss (branch)
               (if io-step
                   `(if (/= io-entry 0) (rec-record-io-out ,branch) (rec-record-out ,branch))
                   `(rec-record-out ,branch))))
        `(,@(loop for st in steps
                  append (cond ((and (consp st) (eq (car st) :window))
                                (if ram-first-win
                                    nil
                                    ;; k1 = (k0 [& M]) - B; below S: the window, its offset in guest memory k0 [& M] or FLAT + k1
                                    (if win-mask
                                        `((rec-emit-mask-u32 k1 k0 ,win-mask)
                                          (setq windows (rec-emit-window-guard k1 k1 ,(second st) ,(third st))))
                                        `((setq windows (rec-emit-window-guard k1 k0 ,(second st) ,(third st)))))))
                               ((eq st :sext32)
                                `(,(rec-miss '(rec-emit-sext32-guard k0 k1))))
                               ((and (consp st) (eq (car st) :range))
                                `(,(rec-miss `(rec-emit-range-guard k1 k0 ,(second st) ,(third st) ,(fourth st) 0))))
                               ((and (consp st) (eq (car st) :wrap-window))
                                (unless (eq who 'define-rec-window)
                                  (error "~S: a wrapping window needs an offset plan" who))
                                `((when (> n 8)
                                    (rec-record-out (rec-emit-cmp-u32-branch k0 (- ,(third st) (ash n -3)) 2)))))
                               ((and (eq st :bswap)
                                     (or (and (not store-p) (eq st (car (last non-win-steps))))
                                         (and store-p (let ((rest (cdr (member :bswap non-win-steps))))
                                                        (and (= (length rest) 1) (consp (car rest))
                                                             (eq (caar rest) :code))))))
                                nil)
                               ((eq st :align)
                                '((when (> n 8)
                                    (rec-record-out (rec-emit-test-u32-nz k0 (- (ash n -3) 1))))))
                               ((atom st) (error "~S: invalid step ~S" who st))
                               ((eq (car st) :code)
                                (unless store-p (error "~(~A~): (:code M) is a store's step" who))
                                (code-step-forms who st steps))
                               ((eq (car st) :below)
                                `(,(rec-miss `(rec-emit-cmp-u32-branch k0 ,(second st) 1))))
                               ((eq (car st) :clear)
                                (if ram-first-win
                                    `((setq windows (rec-emit-test-u32-nz k0 ,(second st))))
                                    `(,(rec-miss `(rec-emit-test-u32-nz k0 ,(second st))))))
                               ((eq (car st) :mask)
                                `((rec-emit-mask-u32 k1 k0 ,(second st))))
                               ((eq (car st) :in)
                                `(,(rec-miss `(rec-emit-cmp-u32-branch k1 ,(second st) 0))
                                  ,(rec-miss `(rec-emit-cmp-u32-branch k1 ,(third st) 1))))
                               (t (error "~(~A~): no step ~S" who st))))
          ,@(let ((win-addr (cond ((and win-flat (/= win-flat (second window-p)))
                                   `(rec-emit-sub-u32-imm k1 ,(logand #xFFFFFFFF (- win-flat))))
                                  (win-mask
                                   `(rec-emit-mask-u32 k1 k0 ,win-mask))
                                  (t '(rec-mov-u32 k1 k0)))))
              (cond (ram-first-win
                     `((setq past (rec-emit-skip))
                       (rec-patch-rel32 windows)
                       ,(rec-miss `(rec-emit-range-guard k1 k0 ,(or win-mask #xFFFFFFFF) ,(second window-p) ,(third window-p) 0))
                       ,win-addr
                       ,@(when (and win-zero (or (not store-p) rmw))
                           '((when (= *rec-chain* 1)
                               (rec-emit-zero-wait-note (host-rec-u32-at *rec-zero-wait*) *rec-acc-insn-i* k0))))
                       (rec-patch-rel32 past)))
                    ((and store-p (not (find-if (lambda (st) (and (consp st) (eq (car st) :code))) steps)))
                     ;; past the window (or with none), the interpreter's way
                     `((rec-record-out (rec-emit-skip))
                       ,@(when window-p
                           `((rec-patch-rel32 windows)
                             ,win-addr
                             ,@(when (and win-zero rmw)
                                 '((when (= *rec-chain* 1)
                                     (rec-emit-zero-wait-note (host-rec-u32-at *rec-zero-wait*) *rec-acc-insn-i* k0))))))))
                    (window-p
                     `((setq past (rec-emit-skip))
                       (rec-patch-rel32 windows)
                       ,win-addr
                       ,@(when (and win-zero (or (not store-p) rmw))
                           '((when (= *rec-chain* 1)
                               (rec-emit-zero-wait-note (host-rec-u32-at *rec-zero-wait*) *rec-acc-insn-i* k0))))
                       (rec-patch-rel32 past)))))))))

  (defun ram-transfer (steps store &optional base)
    "The transfer after the address steps. An indexed window has a BASE and K0 as its offset.
     A RAM read has K1 as its offset. Loads put the zero-extended result in K0."
    (let ((swap (if (member :bswap steps) 1 0)))
      (if base
          `(rec-emit-window-access ,(if store 1 0) n ,(if store 'k1 'k0) k0 ,base ,swap)
          `(rec-emit-ram-read (if (and (= n 128) (= high 0)) 64 n) k0 k1 high ,swap)))))

(defmacro define-rec-ram-read (&rest steps)
  `(define-rec-ram-read-of rec ,@steps))

(defmacro define-rec-ram-read-of (prefix &rest steps)
  "P-MEM-READ of a CPU's memory map: of a machine with a second CPU, one each (DEFINE-REC-BY-CPU)"
  (let ((io-step (find-if (lambda (st) (and (consp st) (eq (car st) :io))) steps)))
    `(defun ,(rec-memwin-name prefix "MEM-READ") (n high)
       "The N-bit load at the address in the kept register, else the interpreter's way."
       (declare (type u32 n high) (ignorable high))
       (let ((k0 (aref *rec-kept* 0))
             (k1 ,(if (and (member :sext32 steps) (= (host-layer (rec-host-key) :word-bits) 32))
                      '(aref *rec-kept* 1)
                      '(rec-temp)))
             (windows 0) (past 0)
             ,@(when io-step
                 `((io-entry (if (and (<= n 64) (= (rec-word-bits) 64)
                                      (or (/= *rec-br* 2) (= *rec-br-kept* 0)))
                                 (,(second io-step) n) 0)))))
         (declare (type u8 k0 k1) (type u32 windows past) (ignorable windows past)
                  ,@(when io-step '((type u64 io-entry))))
         ,@(when io-step '((setq *rec-io-nouts* 0)))
         ,@(ram-step-forms 'define-rec-ram-read steps)
         ,(ram-transfer steps nil)
         ,@(when io-step
             '((when (/= *rec-io-nouts* 0)
                 (let ((io-done (rec-emit-skip)))
                   (declare (type u32 io-done))
                   (dotimes (j *rec-io-nouts*) (rec-patch-rel32 (aref *rec-io-outs* j)))
                   (rec-emit-io-read-call k0 k0 k1 io-entry *rec-insn-index*)
                   (rec-patch-rel32 io-done))))))
       nil)))

(defmacro define-rec-window (prefix &rest steps)
  "Load and store plans over a wrapping data window. Only a crossing access needs the interpreter."
  (unless (and (consp (first steps)) (eq (caar steps) :wrap-window)
               (member (cdr steps) '(nil (:bswap)) :test #'equal))
    (error "define-rec-window: expected (:wrap-window base size) and optional :bswap, got ~S" steps))
  (let ((base (second (first steps))) (value (rec-memwin-name prefix "WINDOW-VALUE")))
    `(defun ,(rec-memwin-name prefix "EMIT-WINDOW") (at i insn prev)
       (declare (type u64 at) (type u32 i insn) (type u8 prev) (ignore prev))
       (let ((n (,(rec-memwin-name prefix "WINDOW-BITS") insn))
             (store (,(rec-memwin-name prefix "WINDOW-STORE-P") insn)))
         (declare (type u32 n))
         (when (> n 8) (rec-flush-dirty))
         (with-rec-guarded-insn (:outs :ram
                                 :fallback (rec-emit-fallback at i insn (,(rec-memwin-name prefix "STEP-ADDRESS") insn)))
           (setq *rec-reserved* 0)
           (rec-begin-insn)
           (,(rec-memwin-name prefix "WINDOW-ADDR") insn t)
           (when store (,value insn t))
           (let ((k0 (aref *rec-kept* 0)) (k1 (aref *rec-kept* 1)))
             (declare (type u8 k0 k1))
             ,@(ram-step-forms 'define-rec-window steps)
             (if store
                 ,(ram-transfer steps t base)
                 (progn ,(ram-transfer steps nil base)
                        (setf (aref *rec-loaded* 0) k0)
                        (setq *rec-reserved* 0)
                        (rec-reserve k0)
                        (,value insn t)))
             (setq *rec-reserved* 0))))
       t)))

(defmacro define-rec-ram-write (&rest steps)
  `(progn
     ,@(let ((code (find-if (lambda (st) (and (consp st) (eq (car st) :code))) steps)))
         (when code `((define-rec-lines-at ,(second code)))))
     (define-rec-ram-write-of rec ,@steps)))

(defmacro define-rec-ram-write-of (prefix &rest steps)
  "P-MEM-WRITE and what the glue asks of it, of a CPU's memory map: of a machine with a second CPU, one each
   (DEFINE-REC-BY-CPU), after one DEFINE-REC-LINES-AT"
  (let ((io-step (find-if (lambda (st) (and (consp st) (eq (car st) :io))) steps)))
    `(progn
       (defun ,(rec-memwin-name prefix "RAM-WRITES-P") ()
         "may a store's way be native (DEFINE-REC-RAM-WRITE: the map gives a step)?"
         ,(if steps t nil))
       (defun ,(rec-memwin-name prefix "RAM-WRITE-TEMPS") ()
         "the scratch registers REC-MEM-WRITE holds at once, the kept two among them"
         ,(if (find-if (lambda (st) (and (consp st) (eq (car st) :code))) steps) 5 3))
       (defun ,(rec-memwin-name prefix "MEM-WRITE") (n high)
         "the N-bit store of the value in the second kept register (and, N 128, the high 64 bits at HIGH, their
          offset in the state) at the address in the first: where the memory map's steps (memwin.lisp) hold, else
          the interpreter's way"
         (declare (type u32 n high) (ignorable high))
         (let ((k0 (aref *rec-kept* 0)) (v (aref *rec-kept* 1)) (k1 (rec-temp)) (windows 0) (past 0)
               ,@(when io-step
                   `((io-entry (if (and (<= n 64) (= (rec-word-bits) 64) (/= *rec-br* 2))
                                   (,(second io-step) n) 0)))))
           (declare (type u8 k0 v k1) (type u32 windows past) (ignorable k0 v windows past)
                    ,@(when io-step '((type u64 io-entry))))
           ,@(when io-step '((setq *rec-io-nouts* 0)))
           ,@(ram-step-forms 'define-rec-ram-write steps)
           ,@(when steps `((rec-emit-ram-write n v k1 high ,(if (member :bswap steps) 1 0))))
           ,@(when io-step
               '((when (/= *rec-io-nouts* 0)
                   (let ((io-done (rec-emit-skip)))
                     (declare (type u32 io-done))
                     (dotimes (j *rec-io-nouts*) (rec-patch-rel32 (aref *rec-io-outs* j)))
                     (rec-emit-io-write-call k0 v k1 io-entry *rec-insn-pc* *rec-insn-index*)
                     (rec-patch-rel32 io-done))))))
         nil)
       (defun ,(rec-memwin-name prefix "MEM-RMW-READ") (n)
         "validate the address in (:keep 0) against the store map's steps (no I/O path: falls back on miss),
          read N bits from guest RAM into *REC-LOADED*[0], and keep the validated RAM offset in (:keep 0)"
         (declare (type u32 n) (ignorable n))
         ,@(let ((rmw-steps (remove io-step steps)))
             (when rmw-steps
               `((let ((k0 (aref *rec-kept* 0)) (k1 (rec-temp)) (windows 0) (past 0))
                   (declare (type u8 k0 k1) (type u32 windows past) (ignorable k0 windows past))
                   ,@(ram-step-forms 'define-rec-ram-write rmw-steps :rmw t)
                   (rec-emit-ram-read n k0 k1 0 ,(if (member :bswap rmw-steps) 1 0))
                   (setf (aref *rec-kept* 0) k1 (aref *rec-loaded* 0) k0)))))
         nil)
       (defun ,(rec-memwin-name prefix "MEM-RMW-WRITE") (n)
         "write the N-bit merged value in (:keep 1) to the validated RAM offset kept in (:keep 0)"
         (declare (type u32 n) (ignorable n))
         ,@(when steps
             `((rec-emit-ram-write n (aref *rec-kept* 1) (aref *rec-kept* 0) 0 ,(if (member :bswap steps) 1 0))))
         nil))))
