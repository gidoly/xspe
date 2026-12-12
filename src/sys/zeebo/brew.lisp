;;;; brew.lisp - Zeebo BREW vtable + SWI HLE (IShell, IDisplay, IHeap, ISound, IGLES).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds in-memory BREW COM-style interface instances and vtables at +BREW-OBJ-BASE+
;;;; whose vtable entries point to ARMv6 trampoline stubs (SWI #imm; BX LR) at +BREW-STUB-BASE+.
;;;; A BREW .MOD entry point receives R0 = +ISHELL-PTR+ (IShell*), R1 = module class ID.

(in-package :sys.zeebo)

(defconstant +heap-init+ #x00800000)
(defconstant +heap-top+  #x01E00000)

(declaim (type u32 *brew-heap* *brew-class-id*))
(defparameter *brew-heap* +heap-init+)
(defparameter *brew-class-id* 0)

(defun brew-reset ()
  (setq *brew-heap* +heap-init+ *brew-class-id* 0)
  nil)

(defun emit-trampoline (slot swi-num)
  "Write two-word ARM trampoline at +BREW-STUB-BASE+ + 8*SLOT: SWI #swi-num; BX LR -> address."
  (declare (type u32 slot swi-num))
  (let ((addr (+ +brew-stub-base+ (* slot 8))))
    (declare (type u32 addr))
    (zb-write32 addr (logior #xEF000000 (logand swi-num #xFFFFFF)))
    (zb-write32 (+ addr 4) #xE12FFF1E)       ; BX LR
    addr))

(defun install-iface (obj-ptr base-slot base-swi count)
  "Build a BREW interface object at OBJ-PTR with vtable at OBJ-PTR+16 and COUNT method trampolines."
  (declare (type u32 obj-ptr base-slot base-swi count))
  (let ((vtbl (+ obj-ptr 16)))
    (declare (type u32 vtbl))
    (zb-write32 obj-ptr vtbl)                ; obj->pvtbl = vtbl
    (zb-write32 (+ obj-ptr 4) 1)             ; refcount = 1
    (dotimes (i count)
      (zb-write32 (+ vtbl (* i 4)) (emit-trampoline (+ base-slot i) (+ base-swi i)))))
  nil)

(defun brew-install-tables ()
  "Populate IShell, IDisplay, IHeap, ISound and IGLES objects, vtables and ARM trampolines in SDRAM."
  ;; IShell (SWI 0x10..0x15): AddRef, Release, CreateInstance, GetDeviceInfo, GetUpTimeMS, CloseApplet
  (install-iface +ishell-ptr+   0  #x10 6)
  ;; IDisplay (SWI 0x20..0x25): AddRef, Release, GetDeviceBitmap, ClearScreen, FillRect, Update
  (install-iface +idisplay-ptr+ 8  #x20 6)
  ;; IHeap (SWI 0x30..0x33): AddRef, Release, Malloc, Free
  (install-iface +iheap-ptr+    16 #x30 4)
  ;; ISound (SWI 0x40..0x42): AddRef, Release, WritePCM
  (install-iface +isound-ptr+   24 #x40 3)
  ;; IGLES (SWI 0x50..0x55): AddRef, Release, glClearColor, glClear, glDrawRect, eglSwapBuffers
  (install-iface +igles-ptr+    32 #x50 6)
  nil)

(defun fb-fill-rect (x y w h rgb565)
  "Fill an RGB565 rectangle clipped to the active MDP framebuffer."
  (declare (type u32 x y w h) (type u16 rgb565))
  (let ((x1 (min *mdp-w* (+ x w)))
        (y1 (min *mdp-h* (+ y h)))
        (base *mdp-fb-addr*)
        (stride *mdp-stride*))
    (declare (type u32 x1 y1 base stride))
    (loop for py from y below y1 do
      (let ((row (+ base (* py stride))))
        (declare (type u32 row))
        (loop for px from x below x1 do
          (zb-write16 (wrap 32 (+ row (* px 2))) rgb565)))))
  nil)

(defun rgb888-to-rgb565 (r g b)
  (declare (type u8 r g b))
  (logior (ash (ash r -3) 11) (ash (ash g -2) 5) (ash b -3)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *brew-outcomes* '(:go :ended)
    "the outcomes a BREW hook's body may have, :go its normal return")

  (defun brew-handler (nums)
    (intern (format nil "BREW/SWI-~2,'0X" (first nums)) :sys.zeebo))

  (defun brew-arg-form (place)
    (ecase (first place)
      (:r `(aref (arm-r cpu) ,(second place)))
      (:stack `(zb-read32 (wrap 32 (+ (aref (arm-r cpu) 13) ,(second place))))))))

(defmacro defbrew (swi-nums name &rest proto-and-body)
  "Declare BREW SWI hook NAME for SWI number(s) SWI-NUMS in the shared hook grammar (:aapcs32)."
  (multiple-value-bind (plist body) (hook-split proto-and-body)
    (let* ((nums (if (listp swi-nums) swi-nums (list swi-nums)))
           (where (format nil "~A (SWI ~{~2,'0X~^ ~})" name nums))
           (h (brew-handler nums))
           (args (getf plist :args))
           (ret (getf plist :ret))
           (full (list* :abi :aapcs32 :via :address :at +brew-stub-base+
                        :selector (cons :imm nums) :selector-mask #xFF
                        :handler h :ret ret :args args :variadic (or (getf plist :variadic) 0)
                        :effects (or (getf plist :effects) :any)
                        :install (hook-check-install where plist '(:thunk) :thunk)
                        :outcomes (hook-check-outcomes where plist *brew-outcomes*)
                        (hook-clobbers-given plist))))
      (hook-check-proto where plist)
      (hook-check-via where (list :via :address) '(:address) :address)
      (hook-check-at where full :aapcs32 nil)
      (hook-declare name full)
      (let ((ret-place (hook-ret-place :aapcs32 ret)))
        `(defun ,h (cpu)
           (declare (type arm cpu) (ignorable cpu))
           (let ,(loop for a in args for place in (hook-layout :aapcs32 args)
                       collect (list (first a) (brew-arg-form place)))
             ,@(when args
                 `((declare (type u32 ,@(mapcar #'first args))
                            (ignorable ,@(mapcar #'first args)))))
             ,(if ret-place
                  `(setf (aref (arm-r cpu) ,(second ret-place)) (wrap 32 (progn ,@body)))
                  `(progn ,@body)))
           nil)))))

;;; ---- Shared COM AddRef / Release across IShell, IDisplay, IHeap, ISound, IGLES ----

(defbrew (#x10 #x20 #x30 #x40 #x50) "IBase::AddRef" :ret :u32 :args ((self :addr))
  2)

(defbrew (#x11 #x21 #x31 #x41 #x51) "IBase::Release" :ret :u32 :args ((self :addr))
  1)

;;; ---- IShell ----

(defbrew #x12 "IShell::CreateInstance" :ret :u32 :args ((self :addr) (clsid :u32) (pp-obj :addr))
  (let ((ptr (case clsid
               (#.+clsid-display+ +idisplay-ptr+)
               (#.+clsid-heap+    +iheap-ptr+)
               (#.+clsid-sound+   +isound-ptr+)
               (#.+clsid-gles+    +igles-ptr+)
               (otherwise 0))))
    (declare (type u32 ptr))
    (if (/= ptr 0)
        (progn (when (/= pp-obj 0) (zb-write32 pp-obj ptr)) 0)  ; SUCCESS
        1)))                                                     ; ECLASSNOTSUPPORT

(defbrew #x13 "IShell::GetDeviceInfo" :ret :u32 :args ((self :addr) (p-info :addr))
  (when (/= p-info 0)
    (zb-write32 p-info *mdp-w*)
    (zb-write32 (wrap 32 (+ p-info 4)) *mdp-h*)
    (zb-write32 (wrap 32 (+ p-info 8)) +ram-size+)
    (zb-write32 (wrap 32 (+ p-info 12)) *brew-class-id*))
  0)

(defbrew #x14 "IShell::GetUpTimeMS" :ret :u32 :args ((self :addr))
  (wrap 32 (floor (zeebo-clock-usec) 1000)))

(defbrew #x15 "IShell::CloseApplet" :ret :u32 :args ((self :addr) (code :u32)) :outcomes (:ended)
  (setq *exit-code* code *zeebo-stop* 2)
  0)

;;; ---- IDisplay ----

(defbrew #x22 "IDisplay::GetDeviceBitmap" :ret :addr :args ((self :addr))
  *mdp-fb-addr*)

(defbrew #x23 "IDisplay::ClearScreen" :ret :u32 :args ((self :addr) (rgb565 :u32))
  (fb-fill-rect 0 0 *mdp-w* *mdp-h* (logand rgb565 #xFFFF))
  0)

(defbrew #x24 "IDisplay::FillRect" :ret :u32 :args ((self :addr) (xy :u32) (wh :u32) (rgb565 :u32))
  (fb-fill-rect (logand xy #xFFFF) (ash xy -16)
                (logand wh #xFFFF) (ash wh -16)
                (logand rgb565 #xFFFF))
  0)

(defbrew #x25 "IDisplay::Update" :ret :u32 :args ((self :addr))
  (setq *frames* (+ *frames* 1) *vblanks* (+ *vblanks* 1)
        *vic-status* (logior *vic-status* 1))
  (zeebo-present-frame)
  (wrap 32 *frames*))

;;; ---- IHeap ----

(defbrew #x32 "IHeap::Malloc" :ret :addr :args ((self :addr) (size :u32))
  (let* ((sz (logand (+ (max size 16) 15) #xFFFFFFF0))
         (ptr *brew-heap*))
    (declare (type u32 sz ptr))
    (if (<= (+ ptr sz) +heap-top+)
        (progn (setq *brew-heap* (+ ptr sz)) ptr)
        0)))

(defbrew #x33 "IHeap::Free" :ret :u32 :args ((self :addr) (ptr :addr))
  0)

;;; ---- ISound ----

(defbrew #x42 "ISound::WritePCM" :ret :u32 :args ((self :addr) (buf :addr) (samples :u32))
  (setq *audio-samples* (wrap 32 (+ *audio-samples* samples)))
  *audio-samples*)

;;; ---- IGLES (Adreno 130 GLES 1.x HLE) ----

(defbrew #x52 "IGLES::glClearColor" :ret :u32 :args ((self :addr) (r8 :u32) (g8 :u32) (b8 :u32))
  (setq *gles-clear-rgb565* (rgb888-to-rgb565 (logand r8 #xFF) (logand g8 #xFF) (logand b8 #xFF)))
  0)

(defbrew #x53 "IGLES::glClear" :ret :u32 :args ((self :addr) (mask :u32))
  (fb-fill-rect 0 0 *mdp-w* *mdp-h* (logand *gles-clear-rgb565* #xFFFF))
  (setq *gles-draws* (+ *gles-draws* 1))
  0)

(defbrew #x54 "IGLES::glDrawRect" :ret :u32 :args ((self :addr) (xy :u32) (wh :u32) (rgb565 :u32))
  (fb-fill-rect (logand xy #xFFFF) (ash xy -16)
                (logand wh #xFFFF) (ash wh -16)
                (logand rgb565 #xFFFF))
  (setq *gles-draws* (+ *gles-draws* 1))
  0)

(defbrew #x55 "IGLES::eglSwapBuffers" :ret :u32 :args ((self :addr))
  (setq *frames* (+ *frames* 1) *vblanks* (+ *vblanks* 1)
        *vic-status* (logior *vic-status* 1))
  (zeebo-present-frame)
  1)

(defmacro define-brew-dispatch ()
  "Generate BREW-SVC from core's hook table (HOOK-SYSCALLS :aapcs32 +BREW-STUB-BASE+)."
  `(defun brew-svc (cpu num)
     "Dispatch BREW vtable / SWI call NUM on CPU."
     (declare (type arm cpu) (type u32 num))
     (setq *brew-calls* (+ *brew-calls* 1))
     (case (logand num #xFF)
       ,@(loop for (v nil p) in (hook-syscalls :aapcs32 +brew-stub-base+)
               collect `((,v) (,(getf p :handler) cpu)))
       (otherwise
        (setf (aref (arm-r cpu) 0) #xFFFFFFFF)))
     nil))

(define-brew-dispatch)
