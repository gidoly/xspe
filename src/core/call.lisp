;;;; call.lisp - declared call effects and their side-effect specifications.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest instruction that leaves pure register/memory semantics (SPU
;;;; channels, MFC commands) routes through a call effect declared with
;;;; DEFCALL. Every side effect of the call is explicitly declared so static
;;;; analysis (symexec, isel, SAT proof checks) and the recompiler derive
;;;; lowering from the declaration rather than special-casing instructions:
;;;;
;;;;   :memory    nil, or (:read spaces :write spaces [:space-hook bool])
;;;;   :channels  nil, or (:read slots :write slots)
;;;;   :blocking  nil, or (:stall bool :halt bool :yield bool :slots slots
;;;;                       [:running (slot mask) | :exit-mask (slot mask)])
;;;;   :registers nil, or (:read files :write files)
;;;;   :flags     nil, or (:read flags :write flags)
;;;;   :end-block t or nil (whether the instruction ends a translation block)
;;;;
;;;; Every parameter and return width is fixed (1..64 bits; nil return is
;;;; void). Errors name both the value given and the value in effect.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (call-info (:conc-name call-))
    (name nil :type symbol)
    (c-name "" :type string)
    (state-var nil :type symbol)
    (state-type nil :type symbol)
    (params nil :type list)
    (result nil)
    (result-bits nil)
    (memory nil :type list)
    (channels nil :type list)
    (blocking nil :type list)
    (registers nil :type list)
    (flags nil :type list)
    (end-block-p nil)
    (doc nil))

  (defvar *calls* (make-hash-table :test 'eq)
    "call-effect symbol -> CALL-INFO")

  (defun all-call-names ()
    (let ((names nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k names)) *calls*)
      (sort names #'string< :key #'symbol-name)))

  (defun all-calls ()
    (mapcar (lambda (n) (gethash n *calls*)) (all-call-names)))

  (defun find-call (name &optional (errorp nil))
    (or (and (symbolp name) (gethash name *calls*))
        (and errorp
             (error "unknown call effect ~S; declared call effects in effect: ~S"
                    name (all-call-names)))))

  (defun call-param-bits (info)
    (mapcar #'third (call-params info)))

  (defun call-reads-memory-p (info)
    (and (getf (call-memory info) :read) t))

  (defun call-writes-memory-p (info)
    (and (getf (call-memory info) :write) t))

  (defun call-space-hook-p (info)
    (and (getf (call-memory info) :space-hook) t))

  (defun call-stalls-p (info)
    (and (getf (call-blocking info) :stall) t))

  (defun call-halts-p (info)
    (and (getf (call-blocking info) :halt) t))

  (defun call-yields-p (info)
    (and (getf (call-blocking info) :yield) t))

  (defun call-blocks-p (info)
    (or (call-stalls-p info) (call-halts-p info) (call-yields-p info)))

  (defun call-blocking-slots (info)
    (getf (call-blocking info) :slots))

  (defun call-exit-mask (info)
    "-> (slot mask) under which a blocking call exited/left the block, or nil"
    (getf (call-blocking info) :exit-mask))

  (defun call-running-test (info)
    "-> (slot mask) under which the guest kept running, or nil"
    (getf (call-blocking info) :running))

  (defun call-reads-slots (info)
    (remove-duplicates (append (getf (call-channels info) :read)
                               (getf (call-flags info) :read))
                       :test #'same-name-p))

  (defun call-writes-slots (info)
    (remove-duplicates (append (getf (call-channels info) :write)
                               (getf (call-blocking info) :slots)
                               (getf (call-flags info) :write))
                       :test #'same-name-p))

  (defun call-reads-regs (info)
    (getf (call-registers info) :read))

  (defun call-writes-regs (info)
    (getf (call-registers info) :write))

  (defun call-reads-flags (info)
    (getf (call-flags info) :read))

  (defun call-writes-flags (info)
    (getf (call-flags info) :write))

  (defun call-side-effects-summary (info)
    (list :memory (call-memory info)
          :channels (call-channels info)
          :blocking (call-blocking info)
          :registers (call-registers info)
          :flags (call-flags info)
          :end-block (call-end-block-p info)))

  ;; ---- validation helpers --------------------------------------------------------

  (defun call-state-slots (state-type who)
    (unless (and (symbolp state-type) (not (keywordp state-type)))
      (error "~A: state type ~S is not a struct symbol" who state-type))
    (let ((ok #+ctil (get state-type '%struct-slots)
              #-ctil (find-class state-type nil)))
      (unless ok
        (error "~A: state type ~S has no struct definition in effect" who state-type))
      (mapcar #'first (struct-slot-specs state-type))))

  (defun call-type-bits (ty who &optional allow-nil)
    (when (and allow-nil (null ty))
      (return-from call-type-bits nil))
    (let ((w (cond ((eq ty 'bit) 1)
                   ((and (symbolp ty)
                         (let ((s (symbol-name ty)))
                           (and (>= (length s) 2)
                                (member (char s 0) '(#\U #\S))
                                (every #'digit-char-p (subseq s 1)))))
                    (parse-integer (subseq (symbol-name ty) 1)))
                   (t (int-type-bits ty)))))
      (unless (and (integerp w) (<= 1 w 64))
        (error "~A: type ~S is not a fixed 1..64-bit integer type~:[~; or nil~] (supported: u1..u64, s8..s64, (unsigned-byte N), (signed-byte N), bit)"
               who ty allow-nil))
      w))

  (defun call-check-plist (form keys who)
    (unless (and (listp form) (evenp (length form)))
      (error "~A: expected a keyword plist with keys among ~S, got ~S" who keys form))
    (loop for (k v) on form by #'cddr
          do (unless (member k keys)
               (error "~A: unknown key ~S in ~S; valid keys in effect: ~S" who k form keys))))

  (defun call-resolve-mask (expr who)
    (let ((v (cond ((integerp expr) expr)
                   ((and (symbolp expr) (not (keywordp expr)) (boundp expr) (constantp expr))
                    (symbol-value expr))
                   ((and (consp expr) (member (car expr) '(logior logand logxor + - ash)))
                    (eval expr))
                   (t nil))))
      (unless (and (integerp v) (> v 0))
        (error "~A: blocking mask ~S does not evaluate to a positive integer" who expr))
      v))

  (defun call-validate-slots (names valid who kind)
    (unless (listp names)
      (error "~A ~A: expected a list of state slots among ~S, got ~S" who kind valid names))
    (mapcar (lambda (s)
              (let ((hit (find s valid :test #'same-name-p)))
                (unless hit
                  (error "~A ~A: ~S is not a slot of state (slots in effect: ~S)" who kind s valid))
                hit))
            names))

  (defun call-validate-memory (mem state-type who)
    (when mem
      (call-check-plist mem '(:read :write :space-hook) (format nil "~A :memory" who))
      (unless (and (member :read mem) (member :write mem))
        (error "~A :memory: both :read and :write must be declared explicitly, got ~S" who mem))
      (let* ((m (find-mem state-type nil))
             (sp (and m (getf m :space)))
             (valid (remove nil (list :mem :ls :wide sp))))
        (dolist (dir '(:read :write))
          (let ((spaces (getf mem dir)))
            (unless (listp spaces)
              (error "~A :memory ~S: expected list of memory spaces among ~S, got ~S" who dir valid spaces))
            (dolist (x spaces)
              (unless (member x valid :test #'equal)
                (error "~A :memory ~S: unknown space ~S; spaces in effect for ~S: ~S"
                       who dir x state-type valid)))))
        (let ((hook (getf mem :space-hook)))
          (unless (member hook '(t nil))
            (error "~A :memory :space-hook: expected t or nil, got ~S" who hook))
          (when (and hook (not (and m (getf m :write-hook))))
            (error "~A :memory :space-hook is t, but ~S has no DEFMEM :write-hook in effect (~S)"
                   who state-type m)))
        (list :read (getf mem :read) :write (getf mem :write) :space-hook (and (getf mem :space-hook) t)))))

  (defun call-validate-channels (ch valid-slots who)
    (when ch
      (call-check-plist ch '(:read :write) (format nil "~A :channels" who))
      (unless (and (member :read ch) (member :write ch))
        (error "~A :channels: both :read and :write must be declared explicitly, got ~S" who ch))
      (list :read (call-validate-slots (getf ch :read) valid-slots who ":channels :read")
            :write (call-validate-slots (getf ch :write) valid-slots who ":channels :write"))))

  (defun call-validate-blocking (blk valid-slots who)
    (when blk
      (call-check-plist blk '(:stall :halt :yield :slots :running :exit-mask)
                        (format nil "~A :blocking" who))
      (dolist (req '(:stall :halt :yield :slots))
        (unless (member req blk)
          (error "~A :blocking: missing required key ~S in ~S (required: :stall :halt :yield :slots)"
                 who req blk)))
      (dolist (flag '(:stall :halt :yield))
        (unless (member (getf blk flag) '(t nil))
          (error "~A :blocking ~S: expected t or nil, got ~S" who flag (getf blk flag))))
      (let* ((any (or (getf blk :stall) (getf blk :halt) (getf blk :yield)))
             (slots (call-validate-slots (getf blk :slots) valid-slots who ":blocking :slots"))
             (run (getf blk :running))
             (exm (getf blk :exit-mask)))
        (when (and any (null slots))
          (error "~A :blocking: :stall/:halt/:yield is enabled but :slots is ~S (must name modified status/pc slots among ~S)"
                 who slots valid-slots))
        (when (and (not any) (or slots run exm))
          (error "~A :blocking: :stall/:halt/:yield are all nil so :slots/:running/:exit-mask must be nil, got ~S"
                 who blk))
        (flet ((check-mask (pair kname)
                 (when pair
                   (unless (and (listp pair) (= (length pair) 2))
                     (error "~A :blocking ~S: expected (slot mask), got ~S" who kname pair))
                   (let ((s (car (call-validate-slots (list (first pair)) valid-slots who (format nil ":blocking ~S" kname))))
                         (m (call-resolve-mask (second pair) (format nil "~A :blocking ~S" who kname))))
                     (list s m)))))
          (list :stall (getf blk :stall)
                :halt (getf blk :halt)
                :yield (getf blk :yield)
                :slots slots
                :running (check-mask run :running)
                :exit-mask (check-mask exm :exit-mask))))))

  (defun call-validate-registers (regs state-type who)
    (when regs
      (call-check-plist regs '(:read :write) (format nil "~A :registers" who))
      (unless (and (member :read regs) (member :write regs))
        (error "~A :registers: both :read and :write must be declared explicitly, got ~S" who regs))
      (let* ((files (find-regs state-type nil))
             (valid (mapcar #'rf-name files)))
        (flet ((chk (xs dir)
                 (unless (listp xs)
                   (error "~A :registers ~S: expected list of register files among ~S, got ~S" who dir valid xs))
                 (mapcar (lambda (r)
                           (let ((hit (find r valid :test #'same-name-p)))
                             (unless hit
                               (error "~A :registers ~S: unknown register file ~S; files in effect for ~S: ~S"
                                      who dir r state-type valid))
                             hit))
                         xs)))
          (list :read (chk (getf regs :read) :read)
                :write (chk (getf regs :write) :write))))))

  (defun call-validate-flags (flags state-type valid-slots who)
    (when flags
      (call-check-plist flags '(:read :write) (format nil "~A :flags" who))
      (unless (and (member :read flags) (member :write flags))
        (error "~A :flags: both :read and :write must be declared explicitly, got ~S" who flags))
      (let* ((files (find-regs state-type nil))
             (field-names (loop for f in files
                                append (mapcar #'first (rf-fields f))))
             (valid (remove-duplicates (append valid-slots (mapcar #'rf-name files) field-names) :test #'same-name-p)))
        (flet ((chk (xs dir)
                 (unless (listp xs)
                   (error "~A :flags ~S: expected list of flag names among ~S, got ~S" who dir valid xs))
                 (mapcar (lambda (x)
                           (let ((hit (find x valid :test #'same-name-p)))
                             (unless hit
                               (error "~A :flags ~S: unknown flag ~S; flags/slots in effect for ~S: ~S"
                                      who dir x state-type valid))
                             hit))
                         xs)))
          (list :read (chk (getf flags :read) :read)
                :write (chk (getf flags :write) :write))))))

  (defun parse-call-spec (name state-var state-type params result spec)
    (let* ((who (format nil "DEFCALL ~S" name))
           (valid-slots (call-state-slots state-type who)))
      (unless (and (symbolp name) (not (keywordp name)))
        (error "~A: name ~S must be a non-keyword symbol" who name))
      (unless (and (symbolp state-var) (not (keywordp state-var)))
        (error "~A: state parameter ~S must be a non-keyword symbol" who state-var))
      (unless (and (listp params) (<= (length params) 5))
        (error "~A: parameter count ~D exceeds maximum 5 (given ~S)" who (length params) params))
      (let* ((parsed-params
               (mapcar (lambda (p)
                         (unless (and (consp p) (= (length p) 2) (symbolp (first p)))
                           (error "~A: malformed parameter ~S; expected (name type)" who p))
                         (list (first p) (second p) (call-type-bits (second p) who nil)))
                       params))
             (res-bits (call-type-bits result who t))
             (required '(:memory :channels :blocking :registers :flags :end-block))
             (allowed '(:memory :channels :blocking :registers :flags :end-block :c-name :doc)))
        (call-check-plist spec allowed who)
        (dolist (req required)
          (unless (member req spec)
            (error "~A: missing required side-effect key ~S in ~S (required: ~S)"
                   who req spec required)))
        (let ((eb (getf spec :end-block)))
          (unless (member eb '(t nil))
            (error "~A :end-block: expected t or nil, got ~S" who eb)))
        (let ((cname (or (getf spec :c-name)
                         (substitute #\_ #\- (string-downcase (symbol-name name))))))
          (unless (stringp cname)
            (error "~A :c-name: expected string, got ~S" who cname))
          (make-call-info
           :name name
           :c-name cname
           :state-var state-var
           :state-type state-type
           :params parsed-params
           :result result
           :result-bits res-bits
           :memory (call-validate-memory (getf spec :memory) state-type who)
           :channels (call-validate-channels (getf spec :channels) valid-slots who)
           :blocking (call-validate-blocking (getf spec :blocking) valid-slots who)
           :registers (call-validate-registers (getf spec :registers) state-type who)
           :flags (call-validate-flags (getf spec :flags) state-type valid-slots who)
           :end-block-p (getf spec :end-block)
           :doc (getf spec :doc)))))))

(defmacro defcall (name state-spec params result spec &body body)
  "Declare a callable side-effecting guest operation NAME with complete
   side-effect metadata (memory, channels, blocking, registers, flags,
   end-block) and lower it as a C entry point."
  (unless (and (listp state-spec) (= (length state-spec) 2))
    (error "DEFCALL ~S: expected (state-var state-type), got ~S" name state-spec))
  (let* ((state-var (first state-spec))
         (state-type (second state-spec))
         (info (parse-call-spec name state-var state-type params result spec))
         (cname (call-c-name info))
         (res-bits (call-result-bits info))
         (signed-res (and res-bits
                          (or (and (symbolp result) (char= (char (symbol-name result) 0) #\S))
                              (and (consp result) (eq (car result) 'signed-byte)))))
         (wrapped-body (cond ((null res-bits) body)
                             (signed-res `((sext ,res-bits (progn ,@body))))
                             (t `((wrap ,res-bits (progn ,@body))))))
         (arg-names (cons state-var (mapcar #'first params)))
         (decls `((declare (type ,state-type ,state-var)
                           ,@(loop for (p ty nil) in (call-params info)
                                   collect `(type ,ty ,p))))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (gethash ',name *calls*)
               (parse-call-spec ',name ',state-var ',state-type ',params ',result ',spec)))
       (define-entry ,name ,cname ,arg-names
         ,@decls
         ,@wrapped-body))))
