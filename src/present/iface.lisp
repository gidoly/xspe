;;;; iface.lisp - declarative presenter interface table and single-/multi-unit dispatch (#3592).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One table declares every operation of the presenter interface across the :open, :picture, and
;;;; :raster families: name, typed arguments, result type, per-word flag, and documentation.
;;;;
;;;; Dispatch (DEFINE-PRESENT-DISPATCH):
;;;;   - One unit in the build: each name is a zero-overhead macro alias straight to that unit's
;;;;     implementation (no CASE, no wrapper frame -- identical C to a direct call).
;;;;   - Several units in the build: each name is a CASE on the active unit index (*PRESENT-UNIT*
;;;;     by default), calling the selected unit's implementation or recording a clean refusal
;;;;     ("no form for this") when a unit does not implement that operation.
;;;;   - Planner capability queries: PRESENT-UNIT-SUPPORTS-P and PRESENT-UNIT-UNSUPPORTED-REASON
;;;;     answer by name ("no form for this") so the planner leaves unsupported units out.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :present)
    (defpackage :present (:use :cl :core))))

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*present-unit* *present-ops* *present-op-families* *present-no-form*
            *present-refused-count* *present-last-refusal*
            defpresent-op register-present-op
            present-op-name present-op-family present-op-args present-op-result
            present-op-per-word present-op-doc
            present-find-op present-family-ops
            present-unit-op-symbol present-unit-supports-p present-unit-unsupported-reason
            present-units-supporting present-refuse define-present-dispatch)))

;;; ---- runtime unit selector & refusal tracking ----------------------------------------------------

(declaim (type u8 *present-unit*)
         (type u32 *present-refused-count*)
         (type string *present-last-refusal*))

(defparameter *present-unit* 0
  "active presenter unit index for multi-unit dispatch (0..N-1)")
(defparameter *present-refused-count* 0
  "count of runtime refusals when the active unit has no form for an operation")
(defparameter *present-last-refusal* ""
  "reason string of the most recent runtime refusal (\"no form for this\")")

(defun present-refuse (unit-idx op-name)
  "record and log a refusal when unit UNIT-IDX has no form for OP-NAME"
  (declare (type u32 unit-idx) (type string op-name))
  (setq *present-refused-count* (+ *present-refused-count* 1)
        *present-last-refusal* "no form for this")
  (host-write-string "present: unit ")
  (host-write-udec unit-idx)
  (host-write-string " ")
  (host-write-string op-name)
  (host-write-string ": no form for this")
  (host-newline)
  nil)

;;; ---- declarative operation table -----------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *present-no-form* "no form for this"
    "canonical refusal answer when a presenter unit does not implement an operation")

  (defparameter *present-op-families* '(:open :picture :raster)
    "operation families declared in *PRESENT-OPS*")

  (defvar *present-ops* nil
    "ordered list of presenter operation descriptors:
     (:name SYM :family KW :args ((VAR TYPE) ...) :result TYPE :per-word BOOL :doc STR)")

  (defun present-op-name (op) (getf op :name))
  (defun present-op-family (op) (getf op :family))
  (defun present-op-args (op) (getf op :args))
  (defun present-op-result (op) (getf op :result))
  (defun present-op-per-word (op) (getf op :per-word))
  (defun present-op-doc (op) (getf op :doc))

  (defun present-find-op (name)
    "look up an operation descriptor by symbol or string name -> plist or nil"
    (let ((target (string name)))
      (dolist (op *present-ops*)
        (when (string-equal (symbol-name (present-op-name op)) target)
          (return-from present-find-op op)))
      nil))

  (defun present-family-ops (family)
    "return all declared operation descriptors belonging to FAMILY in declaration order"
    (let ((out nil))
      (dolist (op *present-ops*)
        (when (eq (present-op-family op) family)
          (push op out)))
      (nreverse out)))

  (defun register-present-op (name family args result &key per-word doc)
    "declare or update a presenter operation in *PRESENT-OPS*"
    (unless (member family *present-op-families*)
      (error "defpresent-op ~S: unknown family ~S (expected one of ~S)" name family *present-op-families*))
    (let ((entry (list :name name :family family :args args :result result
                       :per-word (if per-word t nil) :doc (or doc "")))
          (replaced nil))
      (setq *present-ops*
            (mapcar (lambda (op)
                      (if (string-equal (symbol-name (present-op-name op)) (symbol-name name))
                          (progn (setq replaced t) entry)
                          op))
                    *present-ops*))
      (unless replaced
        (setq *present-ops* (append *present-ops* (list entry))))
      entry))

  (defun present-unit-op-symbol (unit-pkg op-name)
    "return the defined function/macro symbol for OP-NAME in UNIT-PKG, or nil"
    (let ((pkg (find-package unit-pkg)))
      (when pkg
        (let ((sym (find-symbol (string-upcase (string op-name)) pkg)))
          (when (and sym (or (fboundp sym) (macro-function sym)))
            sym)))))

  (defun present-unit-supports-p (unit-pkg op-name)
    "T when UNIT-PKG defines a function or macro for OP-NAME, else NIL"
    (if (present-unit-op-symbol unit-pkg op-name) t nil))

  (defun present-unit-unsupported-reason (unit-pkg op-name)
    "NIL when UNIT-PKG supports OP-NAME, else \"no form for this\" so the planner leaves it out"
    (if (present-unit-supports-p unit-pkg op-name) nil *present-no-form*))

  (defun present-units-supporting (units op-name)
    "return the subset of UNITS (package designators) that implement OP-NAME"
    (let ((out nil))
      (dolist (u units)
        (when (present-unit-supports-p u op-name)
          (push u out)))
      (nreverse out)))

  (defun present-op-refusal-value (result)
    "typed sentinel returned on runtime refusal for RESULT type"
    (cond ((null result) nil)
          ((eq result 's32) -1)
          (t 0))))

(defmacro defpresent-op (name family args result &key per-word doc)
  "declare presenter operation NAME in FAMILY (:open, :picture, :raster)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-present-op ',name ,family ',args ',result :per-word ,per-word :doc ,doc)))

;;; ---- Family 1: :open (open / close / poll / video-mode) ------------------------------------------

(defpresent-op present-open :open
  ((width u32) (height u32) (mode u32)) s32
  :doc "open the presenter device/screen (MODE 0 auto, 1 window, 2 offscreen) -> 0 or negative error")

(defpresent-op present-close :open
  () nil
  :doc "finish any active frame, print summaries, and close the presenter")

(defpresent-op present-poll :open
  () u1
  :doc "poll window/input events -> 1 once the window was asked to close, else 0")

(defpresent-op present-video-mode :open
  ((width u32) (height u32) (aspect-w u32) (aspect-h u32)) nil
  :doc "set the console output mode size and display aspect ratio")

;;; ---- Family 2: :picture (picture / show / shot) --------------------------------------------------

(defpresent-op present-picture :picture
  ((width u32) (height u32)) u1
  :doc "begin a WIDTH x HEIGHT CPU-written RGBA8 picture -> 1 ready, 0 closed/empty/too large")

(defpresent-op present-picture-put :picture
  ((i u32) (rgba u32)) nil
  :per-word t
  :doc "store pixel I (#xAABBGGRR, rows packed) of the active picture")

(defpresent-op present-picture-guest :picture
  ((ea u32)) nil
  :doc "copy the active picture's packed RGBA8 pixels from guest memory at EA")

(defpresent-op present-show :picture
  () nil
  :doc "end the frame showing the active picture")

(defpresent-op present-show-image :picture
  ((image u32)) nil
  :doc "end the frame showing GPU-drawn RGBA8 image handle IMAGE")

(defpresent-op present-show-black :picture
  () nil
  :doc "end a frame showing a black screen (display turned off)")

(defpresent-op present-shot :picture
  ((path string)) s32
  :doc "write the last shown offscreen frame as a PPM file at PATH -> 0, -1 closed, -2 failed")

;;; ---- Family 3: :raster (compute & immediate-primitive rasterizer) --------------------------------

(defpresent-op present-raster-open :raster
  ((width u32) (height u32)) s32
  :doc "open rasterizer local memory (WIDTH x HEIGHT) and built-in shaders -> 0 or negative")

(defpresent-op present-raster-draw :raster
  ((g gfx)) u1
  :doc "draw the immediate primitive currently held in abstract graphics state G -> 1 drawn, 0 skipped")

(defpresent-op present-raster-show :raster
  ((x u32) (y u32) (w u32) (h u32) (wide u32)) u1
  :doc "show display rectangle (X, Y, W x H; WIDE 1 = 24-bit) from raster memory -> 0 shown, 1 fallback")

(defpresent-op present-raster-want-x :raster () u32
  :doc "requested display area X origin for raster readback/show")
(defpresent-op present-raster-want-y :raster () u32
  :doc "requested display area Y origin for raster readback/show")
(defpresent-op present-raster-want-w :raster () u32
  :doc "requested display area width for raster readback/show")
(defpresent-op present-raster-want-h :raster () u32
  :doc "requested display area height for raster readback/show")

(defpresent-op present-raster-int64-p :raster () u1
  :doc "1 when compute shaders support 64-bit integers, else 0")

(defpresent-op present-raster-memory :raster
  ((width u32) (height u32) (bits u32)) s32
  :doc "allocate WIDTH x HEIGHT raster local memory of BITS (16 or 32) bits per texel -> 0 or negative")

(defpresent-op present-raster-module-pipeline :raster () u64
  :doc "compile the active shader graph (SX-BEGIN .. SX-END) into a compute pipeline handle -> handle or 0")

(defpresent-op present-raster-module-failed :raster
  ((name string)) nil
  :doc "log diagnostics when shader NAME failed to compile")

(defpresent-op present-raster-block :raster () u32
  :doc "reserve a parameter block in the upload buffer -> byte offset (or #xFFFFFFFF)")

(defpresent-op present-raster-block-data :raster
  ((bytes u32)) u32
  :doc "reserve a parameter block followed by BYTES of bulk data in one upload chunk -> offset or #xFFFFFFFF")

(defpresent-op present-raster-data-word :raster
  ((at u32)) u32
  :doc "u32 word index within the upload chunk for the bulk data of parameter block AT")

(defpresent-op present-raster-put16 :raster
  ((at u32) (v u32)) nil
  :per-word t
  :doc "write a 16-bit value V into the raster upload buffer at byte offset AT")

(defpresent-op present-raster-put32 :raster
  ((at u32) (v u32)) nil
  :per-word t
  :doc "write a 32-bit value V into the raster upload buffer at byte offset AT")

(defpresent-op present-raster-put64 :raster
  ((at u32) (v u64)) nil
  :per-word t
  :doc "write a 64-bit value V into the raster upload buffer at byte offset AT")

(defpresent-op present-raster-up-get64 :raster
  ((at u32)) u64
  :per-word t
  :doc "read a 64-bit value from the raster upload buffer at byte offset AT")

(defpresent-op present-raster-put-words :raster
  ((at u32) (words (simple-array u32 (256))) (from u32) (count u32)) nil
  :doc "copy COUNT u32 words from WORDS[FROM..] into the upload buffer at byte offset AT")

(defpresent-op present-raster-put-span :raster
  ((at u32) (words (simple-array u32 (262144))) (from u32) (count u32)) nil
  :doc "copy COUNT u32 words from a 256K-word span WORDS[FROM..] into the upload buffer at AT")

(defpresent-op present-raster-put-pages :raster
  ((at u32) (words (simple-array u32 (1048576))) (from u32) (count u32)) nil
  :doc "copy COUNT u32 words from a 1M-word local-memory array WORDS[FROM..] into the upload buffer at AT")

(defpresent-op present-raster-put-span64 :raster
  ((at u32) (words (simple-array u64 (524288))) (from u32) (count u32)) nil
  :doc "copy COUNT u64 words from WORDS[FROM..] into the upload buffer at AT")

(defpresent-op present-raster-get :raster
  ((at u32) (bytes u32)) u32
  :per-word t
  :doc "read BYTES (1, 2, or 4) from the raster write-back buffer at byte offset AT")

(defpresent-op present-raster-get-span :raster
  ((at u32) (words (simple-array u32 (1048576))) (from u32) (count u32)) nil
  :doc "copy COUNT u32 words from the write-back buffer at AT into WORDS[FROM..]")

(defpresent-op present-raster-upload-begin :raster
  ((w u32) (h u32)) u32
  :doc "reserve upload buffer room for W x H texels -> byte offset")

(defpresent-op present-raster-upload :raster
  ((x u32) (y u32) (w u32) (h u32) (at u32)) nil
  :doc "copy texels staged at AT into raster memory rectangle (X, Y, W, H)")

(defpresent-op present-raster-read :raster
  ((x u32) (y u32) (w u32) (h u32)) s32
  :doc "read raster memory rectangle (X, Y, W, H) into the write-back buffer and wait -> 0 or -1")

(defpresent-op present-raster-read-older-pages :raster
  ((words (simple-array u32 (1048576)))
   (want (simple-array u8 (512)))
   (older (simple-array u8 (512)))) s32
  :doc "pull wanted GPU-newer local-memory pages into WORDS and clear OLDER -> 0 or -1")

(defpresent-op present-raster-output :raster
  ((w u32) (h u32)) u32
  :doc "allocate or reuse a W x H RGBA8 output picture image -> image handle or 0")

(defpresent-op present-raster-dispatch :raster
  ((pipeline u64) (at u32) (w u32) (h u32)) nil
  :doc "dispatch compute PIPELINE over W x H invocations with parameter block AT")

(defpresent-op present-raster-xfer-in-place-p :raster () u1
  :doc "1 when transfer uploads may be written in place, else 0")
(defpresent-op present-raster-recs-in-place-p :raster () u1
  :doc "1 when primitive/state records may be written in place into the dedicated recs buffer, else 0")
(defpresent-op present-raster-tail-shadow-p :raster () u1
  :doc "1 when the upload tail word is shadowed on the CPU rather than read back, else 0")

(defpresent-op present-raster-up-alloc :raster
  ((bytes u32) (align u32)) u32
  :doc "allocate BYTES (ALIGN-byte aligned) in the active upload chunk -> byte offset or #xFFFFFFFF")

(defpresent-op present-raster-up-grow :raster
  ((at u32) (cur-bytes u32) (extra-bytes u32)) u1
  :doc "extend upload slice AT..AT+CUR-BYTES in place by EXTRA-BYTES -> 1 or 0")

(defpresent-op present-raster-up-shrink :raster
  ((at u32) (cur-bytes u32) (used-bytes u32)) nil
  :doc "rewind unused tail of upload slice AT..AT+CUR-BYTES back to USED-BYTES")

(defpresent-op present-raster-up-word :raster
  ((at u32)) u32
  :doc "u32 word index within the upload binding for byte offset AT")

(defpresent-op present-raster-up-same-chunk-p :raster
  ((a u32) (b u32)) u1
  :doc "1 when upload byte offsets A and B lie in the same chunk in order (A <= B), else 0")

(defpresent-op present-raster-xfer-slice-cap :raster () u32
  :doc "maximum 64-bit transfer words for one written-in-place upload slice")

(defpresent-op present-raster-recs-begin :raster () u1
  :doc "sync the dedicated records buffer slot for the active frame -> 1 or 0")

(defpresent-op present-raster-recs-room-p :raster
  ((rec-words u32) (state-words u32)) u1
  :doc "1 when the active recs slot has room for REC-WORDS and STATE-WORDS u32s, else 0")

(defpresent-op present-raster-recs-flush :raster () nil
  :doc "flush the active frame to rotate to the next dedicated recs buffer slot")

(defpresent-op present-raster-recs-alloc :raster
  ((words u32)) u32
  :doc "reserve WORDS u32s in the active recs sub-ring -> byte offset or #xFFFFFFFF")

(defpresent-op present-raster-recs-alloc-state :raster
  ((words u32)) u32
  :doc "reserve WORDS u32s in the active states sub-ring -> byte offset or #xFFFFFFFF")

(defpresent-op present-raster-recs-put32 :raster
  ((at u32) (v u32)) nil
  :per-word t
  :doc "write a 32-bit value V into the dedicated recs buffer at byte offset AT")

(defpresent-op present-raster-recs-word :raster
  ((at u32)) u32
  :doc "u32 word index within the recs binding for byte offset AT")

(defpresent-op present-raster-dispatch-recs :raster
  ((pipeline u64) (at u32) (w u32) (h u32)) nil
  :doc "dispatch PIPELINE over W x H invocations with parameter block AT and the dedicated recs buffer")

(defpresent-op present-raster-hash-rgb :raster
  ((image u32) (w u32) (h u32)) u64
  :doc "read back and compute the 64-bit FNV-1a RGB hash of W x H picture IMAGE")

(defpresent-op present-raster-hash-later :raster
  ((image u32) (w u32) (h u32)) s32
  :doc "enqueue a deferred FNV-1a RGB hash of W x H picture IMAGE -> 0 or -1")

(defpresent-op present-raster-hashes :raster () u32
  :doc "number of completed deferred RGB hashes ready to take")

(defpresent-op present-raster-hash-take :raster () u64
  :doc "pop the next completed 64-bit FNV-1a RGB hash")

(defpresent-op present-raster-hashes-settle :raster () nil
  :doc "wait for all submitted frames so deferred RGB hashes are ready")

;;; ---- dispatch code generation (single-unit direct alias vs multi-unit CASE) ----------------------

(defmacro define-present-dispatch (units &key (active-var '*present-unit*) (target-pkg :present) (families nil))
  "Generate presenter dispatch forms in TARGET-PKG for UNITS (list of unit package designators).
   - 1 unit: zero-overhead direct DEFMACRO alias to that unit's implementation (no CASE).
   - >1 units: DEFUN with CASE on ACTIVE-VAR (0, 1, ...), or PRESENT-REFUSE (\"no form for this\")
     for any unit that does not implement that operation."
  (when (null units)
    (error "define-present-dispatch: UNITS must be non-empty"))
  (let* ((pkg (or (find-package target-pkg)
                  (error "define-present-dispatch: target package ~S does not exist" target-pkg)))
         (ops (if families
                  (let ((sel nil))
                    (dolist (op *present-ops*)
                      (when (member (present-op-family op) families)
                        (push op sel)))
                    (nreverse sel))
                  *present-ops*))
         (single-p (= (length units) 1))
         (forms nil)
         (exports nil))
    (dolist (op ops)
      (let* ((name (present-op-name op))
             (op-str (string-downcase (symbol-name name)))
             (args (present-op-args op))
             (arg-names (mapcar #'first args))
             (result (present-op-result op))
             (refusal-val (present-op-refusal-value result))
             (target-sym (intern (symbol-name name) pkg)))
        (push target-sym exports)
        (if single-p
            ;; Single-unit build: direct zero-overhead macro alias (no CASE, no wrapper frame)
            (let ((u0-sym (present-unit-op-symbol (first units) name)))
              (cond
                ((and u0-sym (eq target-sym u0-sym))
                 nil)
                (u0-sym
                 (push `(defmacro ,target-sym ,arg-names
                          (list ',u0-sym ,@arg-names))
                       forms))
                (t
                 (push `(defmacro ,target-sym ,arg-names
                          (list 'progn
                                ,@arg-names
                                '(present-refuse 0 ,op-str)
                                ',refusal-val))
                       forms))))
            ;; Multi-unit build: CASE on ACTIVE-VAR (0, 1, ...)
            (let ((clauses nil)
                  (idx 0)
                  (supported 0))
              (dolist (u units)
                (let ((u-sym (present-unit-op-symbol u name)))
                  (if u-sym
                      (progn
                        (setq supported (+ supported 1))
                        (push `(,idx (,u-sym ,@arg-names)) clauses))
                      (push `(,idx (present-refuse ,idx ,op-str) ,refusal-val) clauses)))
                (setq idx (+ idx 1)))
              (push `(otherwise (present-refuse ,active-var ,op-str) ,refusal-val) clauses)
              (push `(defun ,target-sym ,arg-names
                       ,@(when args
                           `((declare ,@(mapcar (lambda (a) `(type ,(second a) ,(first a))) args)
                                      ,@(when (= supported 0) `((ignore ,@arg-names))))))
                       (case ,active-var
                         ,@(nreverse clauses)))
                    forms)))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (export ',(nreverse exports) ,target-pkg))
       ,@(nreverse forms))))
