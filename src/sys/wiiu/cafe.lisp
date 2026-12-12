;;;; cafe.lisp - Cafe OS HLE (coreinit, gx2, vpad, proc_ui) via declarative hooks and 8-byte sc;blr thunks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each registered Cafe OS symbol gets a fixed thunk slot at (+ +hle-thunk-base+ (* id 8)):
;;;;   +0: 44000002h  (sc)
;;;;   +4: 4E800020h  (blr)
;;;; When Espresso executes sc inside [+hle-thunk-base+, +hle-thunk-base+ + +hle-thunk-size+),
;;;; loop.lisp intercepts +exc-syscall-code+, calls (cafe-dispatch cpu id), clears ppu-exc and
;;;; advances pc to +4 (blr) so control returns cleanly to the caller with r3/r4 set.
;;;;
;;;; Hooks are declared once via DEFCAFE on src/core/hook.lisp (prototype validation, hook-declare,
;;;; and hook-syscalls dispatch generation), which generates both CAFE-LOOKUP-IMPORT and
;;;; CAFE-DISPATCH. Note: src/core/abi.lisp and src/core/hook.lisp do not yet define a 32-bit
;;;; PowerPC EABI (:ppc32-eabi), so DEFCAFE currently registers under :abi :none with explicit
;;;; PowerPC EABI clobbers and local r3..r10 / r3:r4 marshalling.

(in-package :sys.wiiu)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cafe-fnv32-string (s)
    (let ((h #x811C9DC5))
      (dotimes (i (length s) h)
        (setq h (logand (* (logxor h (char-code (char s i))) #x01000193) #xFFFFFFFF))))))

;; Cafe OS HLE function IDs
(defconstant +cafe-exit+ 0)
(defconstant +cafe-os-get-core-id+ 1)
(defconstant +cafe-os-get-core-count+ 2)
(defconstant +cafe-os-get-time+ 3)
(defconstant +cafe-os-get-tick+ 4)
(defconstant +cafe-os-report+ 5)
(defconstant +cafe-os-alloc+ 6)
(defconstant +cafe-os-screen-init+ 7)
(defconstant +cafe-os-screen-get-buf-size+ 8)
(defconstant +cafe-os-screen-set-buf+ 9)
(defconstant +cafe-os-screen-enable+ 10)
(defconstant +cafe-os-screen-clear+ 11)
(defconstant +cafe-os-screen-put-pixel+ 12)
(defconstant +cafe-os-screen-flip+ 13)
(defconstant +cafe-gx2-init+ 14)
(defconstant +cafe-gx2-shutdown+ 15)
(defconstant +cafe-gx2-set-tv-buf+ 16)
(defconstant +cafe-gx2-set-drc-buf+ 17)
(defconstant +cafe-gx2-set-tv-enable+ 18)
(defconstant +cafe-gx2-set-drc-enable+ 19)
(defconstant +cafe-gx2-copy-color+ 20)
(defconstant +cafe-gx2-swap+ 21)
(defconstant +cafe-gx2-flush+ 22)
(defconstant +cafe-gx2-wait-vsync+ 23)
(defconstant +cafe-gx2-get-swap-status+ 24)
(defconstant +cafe-vpad-init+ 25)
(defconstant +cafe-vpad-read+ 26)
(defconstant +cafe-procui-init+ 27)
(defconstant +cafe-procui-process+ 28)
(defconstant +cafe-procui-shutdown+ 29)
(defconstant +cafe-os-free+ 30)
(defconstant +cafe-unknown-stub+ 31)
(defconstant +cafe-max-id+ 64)

(defconstant +heap-start+ #x12000000)
(defconstant +heap-end+ #x4E000000)

(declaim (type u32 *cafe-calls* *os-report-len* *heap-ptr*)
         (type (simple-array (unsigned-byte 8) (1024)) *os-report-buf*))
(defparameter *cafe-calls* 0)
(defparameter *os-report-len* 0)
(defparameter *os-report-buf* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *heap-ptr* +heap-start+)

(defun cafe-thunk-addr (id)
  "Guest address of Cafe OS HLE thunk slot ID."
  (declare (type u32 id))
  (+ +hle-thunk-base+ (* id 8)))

(defun cafe-install-thunks ()
  "Populate 8-byte (sc; blr) stubs at +hle-thunk-base+ for all Cafe OS IDs."
  (dotimes (i +cafe-max-id+)
    (let ((a (cafe-thunk-addr i)))
      (declare (type u32 a))
      (mem-write 32 a #x44000002)        ; sc
      (mem-write 32 (+ a 4) #x4E800020))) ; blr
  nil)

(defun cafe-reset ()
  (setq *cafe-calls* 0 *os-report-len* 0 *heap-ptr* +heap-start+)
  (dotimes (i 1024) (setf (aref *os-report-buf* i) 0))
  (cafe-install-thunks)
  nil)

(defun cafe-fnv32-guest (addr)
  "32-bit FNV-1a hash of NUL-terminated ASCII string at guest backing address ADDR."
  (declare (type u32 addr))
  (let ((h #x811C9DC5) (p addr) (n 0))
    (declare (type u32 h p n))
    (loop
      (let ((b (mem-read 8 p)))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 128)) (return h))
        (setq h (wrap 32 (* (logxor h b) #x01000193))
              p (wrap 32 (+ p 1))
              n (+ n 1))))))

;;; ---- HLE helpers ---------------------------------------------------------------------------

(defun cafe-alloc (size align)
  (declare (type u32 size align))
  (let* ((al (if (and (> align 0) (= (logand align (- align 1)) 0)) align 64))
         (p (logand (+ *heap-ptr* (- al 1)) (lognot (- al 1))))
         (sz (if (> size 0) size 4)))
    (declare (type u32 al p sz))
    (if (> (+ p sz) +heap-end+)
        0
        (progn (setq *heap-ptr* (+ p sz)) p))))

(defun cafe-capture-report (ea)
  "Copy NUL-terminated message from guest EA into *os-report-buf*."
  (declare (type u32 ea))
  (let ((p ea) (n 0))
    (declare (type u32 p n))
    (loop
      (let ((b (wiiu-read8 (translate-ea p 0))))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 256)) (return))
        (when (< *os-report-len* 1024)
          (setf (aref *os-report-buf* *os-report-len*) b)
          (setq *os-report-len* (+ *os-report-len* 1)))
        (setq p (wrap 32 (+ p 1)) n (+ n 1)))))
  nil)

(defun cafe-screen-clear (disp colour)
  (declare (type u32 disp colour))
  (let* ((fb (if (= disp 0) *tv-fb-addr* *drc-fb-addr*))
         (w (if (= disp 0) *tv-fb-w* *drc-fb-w*))
         (h (if (= disp 0) *tv-fb-h* *drc-fb-h*))
         (stride (if (= disp 0) *tv-fb-stride* *drc-fb-stride*))
         (ba (ram-backing-addr fb)))
    (declare (type u32 fb w h stride ba))
    (when (and (/= fb 0) (/= ba #xFFFFFFFF))
      (dotimes (y h)
        (let ((row (+ ba (* y stride 4))))
          (declare (type u32 row))
          (dotimes (x w)
            (mem-write 32 (wrap 32 (+ row (* x 4))) colour))))))
  nil)

(defun cafe-screen-put-pixel (disp x y colour)
  (declare (type u32 disp x y colour))
  (let* ((fb (if (= disp 0) *tv-fb-addr* *drc-fb-addr*))
         (w (if (= disp 0) *tv-fb-w* *drc-fb-w*))
         (h (if (= disp 0) *tv-fb-h* *drc-fb-h*))
         (stride (if (= disp 0) *tv-fb-stride* *drc-fb-stride*))
         (ba (ram-backing-addr fb)))
    (declare (type u32 fb w h stride ba))
    (when (and (/= fb 0) (/= ba #xFFFFFFFF) (< x w) (< y h))
      (mem-write 32 (wrap 32 (+ ba (* (+ x (* y stride)) 4))) colour)))
  nil)

(defun cafe-present-flip ()
  "Commit a display flip: increment swap/flip counters, run presenter/hash hook, advance frame."
  (setq *gx2-swap-count* (+ *gx2-swap-count* 1)
        *gx2-flip-count* (+ *gx2-flip-count* 1)
        *frames* (+ *frames* 1)
        *frame-done* 1)
  (latte-raise-vsync)
  (wiiu-frame)
  nil)

;;; ---- declarative Cafe OS HLE hooks (src/core/hook.lisp) ------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cafe-outcomes* '(:go :ended)
    "the outcomes a Cafe OS HLE hook's body may have, :go its normal return")
  (defvar *cafe-imports* nil
    "((fnv32-hash . id) ...) collected by DEFCAFE for CAFE-LOOKUP-IMPORT")

  (defun cafe-handler-sym (id)
    (intern (format nil "CAFE/ID-~2,'0D" id) :sys.wiiu))

  (defun cafe-clobbers-for-ret (ret)
    (cond ((eq ret :void) nil)
          ((member ret '(:u64 :i64)) '("R3" "R4"))
          (t '("R3")))))

(defmacro defcafe (id-form names &rest proto-and-body)
  "Declare Cafe OS HLE hook for thunk ID-FORM and import symbol(s) NAMES on src/core/hook.lisp."
  (multiple-value-bind (plist body) (hook-split proto-and-body)
    (let* ((id (if (integerp id-form) id-form (symbol-value id-form)))
           (sym-names (if (listp names) names (list names)))
           (primary (first sym-names))
           (where (format nil "~A (Cafe ID ~D)" primary id))
           (h (cafe-handler-sym id))
           (args (getf plist :args))
           (ret (getf plist :ret))
           (clobbers (or (hook-clobbers-given plist)
                         (list :clobbers (cafe-clobbers-for-ret ret))))
           (full (list* :abi :none :via :address :at +hle-thunk-base+
                        :selector (list :imm id)
                        :handler h :ret ret :args args :variadic (or (getf plist :variadic) 0)
                        :effects (or (getf plist :effects) :any)
                        :install (hook-check-install where plist '(:thunk) :thunk)
                        :outcomes (hook-check-outcomes where plist *cafe-outcomes*)
                        clobbers)))
      (hook-check-proto where plist)
      (hook-check-via where (list :via :address) '(:address) :address)
      (hook-check-at where full :none nil)
      (hook-declare primary full)
      (dolist (s sym-names)
        (let ((hv (cafe-fnv32-string s)))
          (setq *cafe-imports* (acons hv id (remove hv *cafe-imports* :key #'car)))))
      `(defun ,h (cpu)
         (declare (type ppu cpu) (ignorable cpu))
         (let ,(loop for a in args for i from 0
                     collect (list (first a) `(wrap 32 (aref (ppu-gpr cpu) ,(+ 3 i)))))
           ,@(when args
               `((declare (type u32 ,@(mapcar #'first args))
                          (ignorable ,@(mapcar #'first args)))))
           ,(cond ((eq ret :void)
                   `(progn ,@body))
                  ((member ret '(:u64 :i64))
                   `(let ((res (progn ,@body)))
                      (declare (type u64 res))
                      (setf (aref (ppu-gpr cpu) 3) (ldb (byte 32 32) res)
                            (aref (ppu-gpr cpu) 4) (ldb (byte 32 0) res))))
                  (t
                   `(setf (aref (ppu-gpr cpu) 3) (wrap 32 (progn ,@body))))))
         nil))))

(defcafe +cafe-exit+ ("_Exit" "OSExitThread") :ret :void :args ((code :u32)) :outcomes (:ended)
  (setq *exit-code* code *wiiu-stop* 2)
  nil)

(defcafe +cafe-os-get-core-id+ "OSGetCoreId" :ret :u32 :args ()
  (aref (ppu-spr cpu) +spr-pir+))

(defcafe +cafe-os-get-core-count+ "OSGetCoreCount" :ret :u32 :args ()
  3)

(defcafe +cafe-os-get-time+ ("OSGetTime" "OSGetSystemTime") :ret :u64 :args ()
  (ppu-timebase))

(defcafe +cafe-os-get-tick+ ("OSGetTick" "OSGetSystemTick") :ret :u32 :args ()
  (wrap 32 (ppu-timebase)))

(defcafe +cafe-os-report+ "OSReport" :ret :u32 :args ((fmt :addr)) :variadic 1
  (cafe-capture-report fmt)
  0)

(defcafe +cafe-os-alloc+ ("OSAllocFromSystem" "MEMAllocFromDefaultHeap" "MEMAllocFromDefaultHeapEx")
  :ret :addr :args ((size :u32) (align :u32))
  (cafe-alloc size align))

(defcafe +cafe-os-free+ ("OSFreeToSystem" "MEMFreeToDefaultHeap") :ret :u32 :args ((ptr :addr))
  0)

(defcafe +cafe-os-screen-init+ "OSScreenInit" :ret :u32 :args ()
  0)

(defcafe +cafe-os-screen-get-buf-size+ "OSScreenGetBufferSizeEx" :ret :u32 :args ((disp :u32))
  (if (= disp 0) (* *tv-fb-stride* *tv-fb-h* 4) (* *drc-fb-stride* *drc-fb-h* 4)))

(defcafe +cafe-os-screen-set-buf+ "OSScreenSetBufferEx" :ret :u32 :args ((disp :u32) (addr :addr))
  (if (= disp 0)
      (setq *tv-fb-addr* addr *tv-fb-fmt* +tv-fmt-rgba8888+)
      (setq *drc-fb-addr* addr))
  0)

(defcafe +cafe-os-screen-enable+ "OSScreenEnableEx" :ret :u32 :args ((disp :u32) (enable :u32))
  (if (= disp 0)
      (setq *tv-enabled* (if (/= enable 0) 1 0))
      (setq *drc-enabled* (if (/= enable 0) 1 0)))
  0)

(defcafe +cafe-os-screen-clear+ "OSScreenClearBufferEx" :ret :u32 :args ((disp :u32) (colour :u32))
  (cafe-screen-clear disp colour)
  0)

(defcafe +cafe-os-screen-put-pixel+ "OSScreenPutPixelEx"
  :ret :u32 :args ((disp :u32) (x :u32) (y :u32) (colour :u32))
  (cafe-screen-put-pixel disp x y colour)
  0)

(defcafe +cafe-os-screen-flip+ "OSScreenFlipBuffersEx" :ret :u32 :args ((disp :u32))
  (when (= disp 0) (cafe-present-flip))
  0)

(defcafe +cafe-gx2-init+ "GX2Init" :ret :u32 :args ()
  0)

(defcafe +cafe-gx2-shutdown+ "GX2Shutdown" :ret :u32 :args ()
  0)

(defcafe +cafe-gx2-set-tv-buf+ "GX2SetTVBuffer"
  :ret :u32 :args ((addr :addr) (size :u32) (mode :u32) (fmt :u32))
  (setq *tv-fb-addr* addr)
  (case mode
    (0 (setq *tv-fb-w* 640 *tv-fb-h* 480 *tv-fb-stride* 640))
    (1 (setq *tv-fb-w* 854 *tv-fb-h* 480 *tv-fb-stride* 854))
    (2 (setq *tv-fb-w* 1280 *tv-fb-h* 720 *tv-fb-stride* 1280))
    (3 (setq *tv-fb-w* 1920 *tv-fb-h* 1080 *tv-fb-stride* 1920)))
  (when (= fmt #x08) (setq *tv-fb-fmt* +tv-fmt-rgb565+))
  (when (= fmt #x1A) (setq *tv-fb-fmt* +tv-fmt-rgba8888+))
  0)

(defcafe +cafe-gx2-set-drc-buf+ "GX2SetDRCBuffer" :ret :u32 :args ((addr :addr))
  (setq *drc-fb-addr* addr)
  0)

(defcafe +cafe-gx2-set-tv-enable+ "GX2SetTVEnable" :ret :u32 :args ((enable :u32))
  (setq *tv-enabled* (if (/= enable 0) 1 0))
  0)

(defcafe +cafe-gx2-set-drc-enable+ "GX2SetDRCEnable" :ret :u32 :args ((enable :u32))
  (setq *drc-enabled* (if (/= enable 0) 1 0))
  0)

(defcafe +cafe-gx2-copy-color+ "GX2CopyColorBufferToScanBuffer"
  :ret :u32 :args ((cbuf :addr) (target :u32))
  ;; GX2ColorBuffer.surface.imagePtr is at offset +0x2C in GX2Surface
  (when (/= cbuf 0)
    (let ((img (wiiu-read32 (translate-ea (wrap 32 (+ cbuf #x2C)) 0))))
      (declare (type u32 img))
      (when (/= img 0)
        (if (= target 1) (setq *tv-fb-addr* img) (setq *drc-fb-addr* img)))))
  0)

(defcafe +cafe-gx2-swap+ "GX2SwapScanBuffers" :ret :u32 :args ()
  (cafe-present-flip)
  0)

(defcafe +cafe-gx2-flush+ "GX2Flush" :ret :u32 :args ()
  0)

(defcafe +cafe-gx2-wait-vsync+ "GX2WaitForVsync" :ret :u32 :args ()
  (latte-raise-vsync)
  0)

(defcafe +cafe-gx2-get-swap-status+ "GX2GetSwapStatus"
  :ret :u32 :args ((swap-ptr :addr) (flip-ptr :addr) (time-ptr :addr) (vbl-ptr :addr))
  (when (/= swap-ptr 0) (wiiu-write32 (translate-ea swap-ptr 0) (wrap 32 *gx2-swap-count*)))
  (when (/= flip-ptr 0) (wiiu-write32 (translate-ea flip-ptr 0) (wrap 32 *gx2-flip-count*)))
  (when (/= time-ptr 0) (wiiu-write32 (translate-ea time-ptr 0) (wrap 32 (ppu-timebase))))
  (when (/= vbl-ptr 0) (wiiu-write32 (translate-ea vbl-ptr 0) *vbl-count*))
  0)

(defcafe +cafe-vpad-init+ "VPADInit" :ret :u32 :args ()
  0)

(defcafe +cafe-vpad-read+ "VPADRead"
  :ret :u32 :args ((chan :u32) (buf :addr) (count :u32) (err-ptr :addr))
  ;; Write VPADStatus: hold at +0, trigger at +4, release at +8; error=0 at *err-ptr
  (when (and (/= buf 0) (> count 0))
    (wiiu-write32 (translate-ea buf 0) *vpad-hold*)
    (wiiu-write32 (translate-ea (wrap 32 (+ buf 4)) 0) 0)
    (wiiu-write32 (translate-ea (wrap 32 (+ buf 8)) 0) 0))
  (when (/= err-ptr 0) (wiiu-write32 (translate-ea err-ptr 0) 0))
  1)

(defcafe +cafe-procui-init+ "ProcUIInit" :ret :u32 :args ()
  0)

(defcafe +cafe-procui-process+ "ProcUIProcessMessages" :ret :u32 :args ()
  0) ; PROCUI_STATUS_IN_FOREGROUND

(defcafe +cafe-procui-shutdown+ "ProcUIShutdown" :ret :u32 :args ()
  0)

(defmacro define-cafe-dispatch ()
  "Generate CAFE-LOOKUP-IMPORT and CAFE-DISPATCH from core's hook table."
  `(progn
     (defun cafe-lookup-import (name-backing-addr)
       "Map a Cafe OS import symbol name at NAME-BACKING-ADDR to its HLE function ID."
       (declare (type u32 name-backing-addr))
       (let ((h (cafe-fnv32-guest name-backing-addr)))
         (declare (type u32 h))
         (case h
           ,@(loop for (hv . id) in (reverse *cafe-imports*)
                   collect `((,hv) ,id))
           (otherwise +cafe-unknown-stub+))))
     (defun cafe-register-import (name-backing-addr)
       "Return the guest thunk address for Cafe OS import symbol at NAME-BACKING-ADDR."
       (declare (type u32 name-backing-addr))
       (cafe-thunk-addr (cafe-lookup-import name-backing-addr)))
     (defun cafe-dispatch (cpu id)
       "Execute Cafe OS HLE function ID on Espresso CPU, updating r3/r4 per PowerPC EABI."
       (declare (type ppu cpu) (type u32 id))
       (setq *cafe-calls* (+ *cafe-calls* 1))
       (case id
         ,@(loop for (v nil p) in (hook-syscalls :none +hle-thunk-base+)
                 collect `((,v) (,(getf p :handler) cpu)))
         (otherwise
          (setf (aref (ppu-gpr cpu) 3) 0)))
       nil)))

(define-cafe-dispatch)
