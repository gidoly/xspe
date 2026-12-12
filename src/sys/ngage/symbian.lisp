;;;; symbian.lisp - Symbian OS 6.1 (EKA1) executive SWI HLE (HAL, heap/chunk, LCD flush, keypad, audio, exit).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ngage)

(defconstant +heap-start+ #x00400000)
(defconstant +heap-end+   #x00F00000)

(declaim (type u32 *symbian-calls* *heap-ptr* *debug-len*)
         (type (simple-array (unsigned-byte 8) (512)) *debug-buf*))
(defparameter *symbian-calls* 0)
(defparameter *heap-ptr* +heap-start+)
(defparameter *debug-len* 0)
(defparameter *debug-buf* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))

(defun symbian-reset ()
  (setq *symbian-calls* 0 *heap-ptr* +heap-start+ *debug-len* 0)
  (dotimes (i 512) (setf (aref *debug-buf* i) 0))
  nil)

(defun symbian-alloc (sz)
  (declare (type u32 sz))
  (let ((n (logand (+ (if (> sz 0) sz 4) 15) #xFFFFFFF0))
        (p *heap-ptr*))
    (declare (type u32 n p))
    (if (> (+ p n) +heap-end+)
        0
        (progn (setq *heap-ptr* (+ p n)) p))))

(defun symbian-screen-clear (col)
  (declare (type u32 col))
  (let ((fmt (ldb (byte 2 1) *lcd-ctrl*))
        (base *lcd-fb-addr*)
        (total (* +screen-w+ +screen-h+)))
    (declare (type u8 fmt) (type u32 base total))
    (if (= fmt 2)
        (dotimes (i total) (mem-write 32 (wrap 32 (+ base (* i 4))) col :le))
        (dotimes (i total) (mem-write 16 (wrap 32 (+ base (* i 2))) (logand col #xFFFF) :le))))
  nil)

(defun symbian-put-pixel (x y col)
  (declare (type u32 x y col))
  (when (and (< x +screen-w+) (< y +screen-h+))
    (let ((fmt (ldb (byte 2 1) *lcd-ctrl*))
          (idx (+ x (* y +screen-w+)))
          (base *lcd-fb-addr*))
      (declare (type u8 fmt) (type u32 idx base))
      (if (= fmt 2)
          (mem-write 32 (wrap 32 (+ base (* idx 4))) col :le)
          (mem-write 16 (wrap 32 (+ base (* idx 2))) (logand col #xFFFF) :le))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *symbian-outcomes* '(:go :ended)
    "the outcomes a Symbian SWI hook's body may have, :go its normal return")

  (defun symbian-handler (nums)
    (intern (format nil "SYMBIAN/SWI-~2,'0X" (first nums)) :sys.ngage))

  (defun symbian-arg-form (place)
    (ecase (first place)
      (:r `(aref (arm-r cpu) ,(second place)))
      (:stack `(ng-read32 (wrap 32 (+ (aref (arm-r cpu) 13) ,(second place))))))))

(defmacro defsymbian (swi-nums name &rest proto-and-body)
  "Declare Symbian OS 6.1 executive SWI hook NAME for SWI number(s) SWI-NUMS (:aapcs32)."
  (multiple-value-bind (plist body) (hook-split proto-and-body)
    (let* ((nums (if (listp swi-nums) swi-nums (list swi-nums)))
           (where (format nil "~A (SWI ~{~2,'0X~^ ~})" name nums))
           (h (symbian-handler nums))
           (args (getf plist :args))
           (ret (getf plist :ret))
           (full (list* :abi :aapcs32 :via :address :at +thunk-base+
                        :selector (cons :imm nums) :selector-mask #xFF
                        :handler h :ret ret :args args :variadic (or (getf plist :variadic) 0)
                        :effects (or (getf plist :effects) :any)
                        :install (hook-check-install where plist '(:thunk) :thunk)
                        :outcomes (hook-check-outcomes where plist *symbian-outcomes*)
                        (hook-clobbers-given plist))))
      (hook-check-proto where plist)
      (hook-check-via where (list :via :address) '(:address) :address)
      (hook-check-at where full :aapcs32 nil)
      (hook-declare name full)
      (let ((ret-place (hook-ret-place :aapcs32 ret)))
        `(defun ,h (cpu)
           (declare (type arm cpu) (ignorable cpu))
           (let ,(loop for a in args for place in (hook-layout :aapcs32 args)
                       collect (list (first a) (symbian-arg-form place)))
             ,@(when args
                 `((declare (type u32 ,@(mapcar #'first args))
                            (ignorable ,@(mapcar #'first args)))))
             ,(if ret-place
                  `(setf (aref (arm-r cpu) ,(second ret-place)) (wrap 32 (progn ,@body)))
                  `(progn ,@body)))
           nil)))))

(defsymbian #x00 "Exec::UserExit" :ret :void :args ((reason :u32)) :outcomes (:ended)
  (setq *exit-code* reason *ngage-stop* 2)
  nil)

(defsymbian #x01 "Exec::TickCount" :ret :u32 :args ()
  (hw-tick-count))

(defsymbian #x02 "Exec::UserAfter" :ret :u32 :args ((usec :u32))
  (setq *now* (+ *now* (* usec 104)))
  0)

(defsymbian #x03 "Exec::HalGet" :ret :u32 :args ((attr :u32))
  (case attr
    (0 +device-uid+)
    (1 +screen-w+)
    (2 +screen-h+)
    (3 *lcd-fb-addr*)
    (4 4096)
    (5 +sdram-size+)
    (t 0)))

(defsymbian #x04 "Exec::ChunkCreate" :ret :addr :args ((size :u32))
  (symbian-alloc size))

(defsymbian #x05 "Exec::ScreenFlush" :ret :u32 :args ()
  (setq *lcd-vbl* (wrap 32 (+ *lcd-vbl* 1))
        *frames* (+ *frames* 1)
        *frame-done* 1)
  (ngage-frame)
  0)

(defsymbian #x06 "Exec::KeypadRead" :ret :u32 :args ()
  *keypad-state*)

(defsymbian #x07 "Exec::DebugPrint" :ret :u32 :args ((cstr :addr))
  (let ((p cstr) (n 0))
    (declare (type u32 p n))
    (loop
      (let ((b (ng-read8 p)))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 128)) (return))
        (when (< *debug-len* 512)
          (setf (aref *debug-buf* *debug-len*) b
                *debug-len* (+ *debug-len* 1)))
        (setq p (wrap 32 (+ p 1)) n (+ n 1)))))
  0)

(defsymbian #x08 "Exec::AudioOpen" :ret :u32 :args ((rate :u32) (channels :u32))
  (when (> rate 0) (setq *audio-rate* rate))
  (setq *audio-ctrl* 1)
  0)

(defsymbian #x09 "Exec::AudioWrite" :ret :u32 :args ((ptr :addr) (samples :u32))
  (setq *audio-samples* (+ *audio-samples* samples))
  samples)

(defsymbian #x0A "Exec::ScreenSetPixel" :ret :u32 :args ((x :u32) (y :u32) (colour :u32))
  (symbian-put-pixel x y colour)
  0)

(defsymbian #x0B "Exec::ScreenClear" :ret :u32 :args ((colour :u32))
  (symbian-screen-clear colour)
  0)

(defmacro define-symbian-dispatch ()
  "Generate SYMBIAN-SWI from core's hook table (HOOK-SYSCALLS :aapcs32 +THUNK-BASE+)."
  `(defun symbian-swi (cpu imm)
     "Handle Symbian OS 6.1 executive SWI IMM on ARMv4T CPU."
     (declare (type arm cpu) (type u32 imm))
     (setq *symbian-calls* (+ *symbian-calls* 1))
     (case (logand imm #xFF)
       ,@(loop for (v nil p) in (hook-syscalls :aapcs32 +thunk-base+)
               collect `((,v) (,(getf p :handler) cpu)))
       (otherwise
        (setf (aref (arm-r cpu) 0) 0)))
     nil))

(define-symbian-dispatch)
