;;;; gxm.lisp - SceGxm: the GPU's driver as HLE: contexts, targets, surfaces, scenes, draw state, programs, the display queue.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SceGxm is the firmware's driver of the GPU: here it writes the GPU's
;;;; state (*SGX*, src/isa/gxm/state.lisp) and makes its events (scenes,
;;;; draws), which the machine's GPU (src/sys/vita/gpu.lisp) derives and
;;;; draws. Its answers are those of ScarletNX's src/vita/hle/gxm.c (after
;;;; Vita3K's modules/SceGxm/SceGxm.cpp) [SCARLETNX], read and written again
;;;; here, the enumerations and errors vita-headers' [VITAHEADERS psp2/gxm.h]:
;;;;
;;;;   initialize     the display queue's size, callback and data size; its thread
;;;;   memory         mapped ranges kept (the GPU reads guest memory as it is);
;;;;                  USSE memory: the programs' code is read from their GXPs,
;;;;                  so a USSE offset is the address
;;;;   context        one immediate context (the console has no other kind here):
;;;;                  its vertex and fragment rings, from which the default uniform
;;;;                  buffers are reserved (aligned to 16, wrapping)
;;;;   targets        16 render targets (their size, multisample mode); colour and
;;;;                  depth/stencil surfaces in the guest's structures, in this
;;;;                  driver's own layout (below), which the game only reads back
;;;;                  through SceGxm
;;;;   scenes         BeginScene sets the surfaces, the default region clip and
;;;;                  viewport over the valid region; EndScene gives the scene to
;;;;                  the GPU, and its notifications are written when the GPU has
;;;;                  done it (gpu.lisp's fences), as on the console
;;;;   draw state     every Set* of the context into the GPU's state, front and back
;;;;   programs       the shader patcher: a registered program's ID is its GXP's
;;;;                  address; vertex programs (the GXP, its attributes and streams)
;;;;                  and fragment programs (the GXP, output format, multisample
;;;;                  mode, blend info) made once per distinct state and counted,
;;;;                  released with their last reference; queries read the GXP
;;;;                  (src/isa/gxm/gxp.lisp)
;;;;   textures       SceGxmTexture's control words (src/isa/gxm/texture.lisp)
;;;;   display queue  AddEntry copies the callback's data; a thread of the game's
;;;;                  process (SceGxmDisplayQueue) runs the callback with it at the
;;;;                  first vertical blank after the GPU has done the scenes ended
;;;;                  before it; a full queue makes AddEntry wait
;;;;
;;;; The handles of what the driver keeps (programs, targets, the patcher, sync
;;;; objects) are addresses in the kernel's data that nothing maps for the game.
;;;;
;;;; This driver's surfaces: SceGxmColorSurface (48 bytes) holds the words
;;;; 0 scale mode, 1 width, 2 height, 3 stride in pixels, 4 data, 5 format,
;;;; 6 type, 7 output register size, 8 gamma mode, 9 and 10 the clip's
;;;; corners (x | y << 16); SceGxmDepthStencilSurface (20 bytes): 0 the
;;;; control word (the format >> 12 in bits 0..13, force load 14, force
;;;; store 15, tiled 16, the stride in samples from bit 17), 1 the depth data,
;;;; 2 the stencil data, 3 the background depth (f32), 4 the background stencil.

(in-package :sys.vita)

(defconstant +gxm-uninitialized+ #x805B0000)
(defconstant +gxm-already-initialized+ #x805B0001)
(defconstant +gxm-out-of-memory+ #x805B0002)
(defconstant +gxm-invalid-value+ #x805B0003)
(defconstant +gxm-invalid-pointer+ #x805B0004)
(defconstant +gxm-invalid-alignment+ #x805B0005)
(defconstant +gxm-not-within-scene+ #x805B0006)
(defconstant +gxm-within-scene+ #x805B0007)
(defconstant +gxm-null-program+ #x805B0008)
(defconstant +gxm-unsupported+ #x805B0009)
(defconstant +gxm-reserve-failed+ #x805B000B)
(defconstant +gxm-invalid-index-count+ #x805B000D)

;; The driver's handles: addresses in the kernel's data range that no area uses (the audio's areas end at +#x521000,
;; the decoders' start at +#x600000), so that a handle is never an address the HLE writes.
(defconstant +gxm-vp-handle+ (+ +kdata-base+ #x530000))       ; 4096 vertex programs, 16 bytes apart
(defconstant +gxm-fp-handle+ (+ +kdata-base+ #x540000))       ; 32768 fragment programs
(defconstant +gxm-target-handle+ (+ +kdata-base+ #x5C0000))   ; 16 render targets
(defconstant +gxm-sync-handle+ (+ +kdata-base+ #x5C1000))
(defconstant +gxm-patcher-handle+ (+ +kdata-base+ #x5C2000))
(defconstant +gxm-vps+ 4096)
(defconstant +gxm-fps+ 32768)
(defconstant +gxm-targets+ 16)
(defconstant +w-gxm+ 10)                       ; a thread waits for the GPU (0) or the display queue (1)

;;; ---- the driver's state ----------------------------------------------------------------------------------

(declaim (type u32 *gxm-on* *gxm-context* *gxm-vring* *gxm-vring-size* *gxm-vring-used* *gxm-fring* *gxm-fring-size*
               *gxm-fring-used* *gxm-vp* *gxm-fp* *gxm-dq-max* *gxm-dq-callback* *gxm-dq-size* *gxm-dq-memory*
               *gxm-dq-head* *gxm-dq-count* *gxm-dq-thread* *gxm-dq-busy* *gxm-notes* *gxm-vp-high* *gxm-fp-high*
               *gxm-refused-format*)
         (type u64 *gxm-dq-wait*)
         (type (simple-array u32 (16)) *gxm-dq-data* *gxm-target-w* *gxm-target-h* *gxm-target-msaa*)
         (type (simple-array u64 (16)) *gxm-dq-due*))
(defparameter *gxm-on* 0)
(defparameter *gxm-context* 0)          ; the context's handle (its host memory), 0 for none
(defparameter *gxm-vring* 0)
(defparameter *gxm-vring-size* 0)
(defparameter *gxm-vring-used* 0)
(defparameter *gxm-fring* 0)
(defparameter *gxm-fring-size* 0)
(defparameter *gxm-fring-used* 0)
(defparameter *gxm-vp* 0)               ; the context's programs (handles)
(defparameter *gxm-fp* 0)
(defparameter *gxm-notes* 0)            ; the notification region
(defparameter *gxm-vp-high* 0)          ; the program tables' rows ever used
(defparameter *gxm-fp-high* 0)
(defparameter *gxm-refused-format* 0)   ; texture base formats refused: said once each
(defparameter *gxm-target-w* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *gxm-target-h* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *gxm-target-msaa* (make-array 16 :element-type 'u32 :initial-element 0))
;; the display queue: entries' data copies (in the game's memory) and their done times, oldest first
(defparameter *gxm-dq-max* 0)
(defparameter *gxm-dq-callback* 0)
(defparameter *gxm-dq-size* 0)
(defparameter *gxm-dq-memory* 0)
(defparameter *gxm-dq-head* 0)
(defparameter *gxm-dq-count* 0)
(defparameter *gxm-dq-thread* 0)
(defparameter *gxm-dq-busy* 0)          ; 1 while the display thread runs the callback
(defparameter *gxm-dq-wait* 0)          ; the vertical blank the display thread waits for
(defparameter *gxm-dq-data* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *gxm-dq-due* (make-array 16 :element-type 'u64 :initial-element 0))

(defmacro define-gxm-tables (type n &rest names)
  `(progn
     (declaim (type (simple-array ,type (,n)) ,@names))
     ,@(mapcar (lambda (s) `(defparameter ,s (make-array ,n :element-type ',type :initial-element 0))) names)))
;; vertex programs: references, the GXP, attribute and stream counts; each attribute stream | offset << 16
;; and format | components << 8 | register << 16; each stream stride | index source << 16
(define-gxm-tables u32 4096 *vp-refs* *vp-gxp* *vp-acount* *vp-scount*)
(define-gxm-tables u32 65536 *vp-attr* *vp-attr2* *vp-stream*)
;; fragment programs: references, the GXP, the vertex program, output format, multisample mode, blend on,
;; SceGxmBlendInfo
(define-gxm-tables u32 32768 *fp-refs* *fp-gxp* *fp-vp* *fp-format* *fp-msaa* *fp-blend-on* *fp-blend*)

(defun gxm-vp-index (h)
  "the vertex program of handle H, or 4096"
  (declare (type u32 h))
  (let ((i (floor (- h +gxm-vp-handle+) 16)))
    (if (and (>= h +gxm-vp-handle+) (< i +gxm-vps+) (= (mod h 16) 0) (> (aref *vp-refs* i) 0)) i +gxm-vps+)))

(defun gxm-fp-index (h)
  "the fragment program of handle H, or 32768"
  (declare (type u32 h))
  (let ((i (floor (- h +gxm-fp-handle+) 16)))
    (if (and (>= h +gxm-fp-handle+) (< i +gxm-fps+) (= (mod h 16) 0) (> (aref *fp-refs* i) 0)) i +gxm-fps+)))

(defmacro ctx-ok (context) `(and (/= ,context 0) (= ,context *gxm-context*)))

;;; ---- initialization, memory, the display queue -------------------------------------------------------------

;; SceGxmInitializeParams: flags, the display queue's most pending entries, its callback, the size of an
;; entry's data, the parameter buffer's size
(defvhle "sceGxmInitialize" :ret :u32 :args ((params :addr))
  (vita-gxm-sync)
  (cond ((= *gxm-on* 1) +gxm-already-initialized+)
        ((= params 0) +gxm-invalid-pointer+)
        (t
         (let ((max (mem-read 32 (+ params 4) :le)) (size (mem-read 32 (+ params 12) :le)))
           (if (or (= max 0) (> max 16) (> size 512))
               +gxm-invalid-value+
               (let ((mem (if (= size 0) 0 (mem-alloc 0 (* max (logand (+ size 15) (lognot 15))) #x1000)))
                     (name (mem-alloc 0 #x1000 #x1000)))
                 (if (or (= name 0) (and (/= size 0) (= mem 0)))
                     +gxm-out-of-memory+
                     (progn
                       (put-literal name "SceGxmDisplayQueue")
                       (setq *gxm-dq-max* max *gxm-dq-callback* (mem-read 32 (+ params 8) :le) *gxm-dq-size* size
                             *gxm-dq-memory* mem *gxm-dq-head* 0 *gxm-dq-count* 0 *gxm-dq-busy* 0 *gxm-dq-wait* 0)
                       (gxm-reset *sgx*)
                       ;; the queue's thread: its entry is the display loop's thunk
                       (let ((uid (thread-new name (kit-thunk (+ +kit-thunks+ (hle-resolve 0 #xF7A0D150)))
                                              #x10000100 #x10000 0)))
                         (when (< uid #x80000000)
                           (setq *gxm-dq-thread* (thread-of-uid uid))
                           (thread-start *gxm-dq-thread* 0 0)))
                       (setq *gxm-on* 1)
                       0))))))))

(defvhle "sceGxmTerminate" :ret :u32 :args () (vita-gxm-sync) (setq *gxm-on* 0) 0)

(defun gxm-dq-ready ()
  "1 when the oldest entry's scenes are done by the vertical blank the display thread waits for"
  (if (and (> *gxm-dq-count* 0) (<= (aref *gxm-dq-due* *gxm-dq-head*) *gxm-dq-wait*)) 1 0))

;; the display queue's thread (its own NID: no game imports it): the callback of the oldest entry at the
;; first vertical blank after the GPU has done its scenes, returning here, then the next entry
(defvhle-nid #xF7A0D150 "_xspeGxmDisplayQueueLoop" :ret :u32 :args ()
  (gpu-tick)
  (when (= *gxm-dq-busy* 1)
    ;; the callback returned: the entry is shown
    (setq *gxm-dq-busy* 0 *gxm-dq-head* (mod (+ *gxm-dq-head* 1) (max 1 *gxm-dq-max*))
          *gxm-dq-count* (- *gxm-dq-count* 1))
    (thread-wake +w-gxm+ 1))
  (cond ((= *gxm-dq-count* 0)
         (setq *gxm-dq-wait* 0)
         (thread-block-until +w-gxm+ 0 0))
        ((and (/= *gxm-dq-wait* 0) (>= *cpu-insns* *gxm-dq-wait*) (= (gxm-dq-ready) 1))
         ;; its vertical blank: the callback with the entry's data, returning to this thunk
         (setq *gxm-dq-busy* 1 *gxm-dq-wait* 0)
         (setf (gr 0) (aref *gxm-dq-data* *gxm-dq-head*) (gr 14) (arm-pc *cpu*))
         (cpu-jump *gxm-dq-callback*)
         (setq *cpu-pc-set* 1))
        (t
         ;; the first vertical blank at or after the entry's scenes are done
         (let ((at *dsp-next-vblank*) (due (aref *gxm-dq-due* *gxm-dq-head*)))
           (declare (type u64 at due))
           (loop while (< at due) do (setq at (+ at +dsp-refresh-insns+)))
           (setq *gxm-dq-wait* at)
           (thread-block-until +w-vblank+ 0 at))))
  0)

;; sceGxmDisplayQueueAddEntry(old, new, data): the data copied for the callback; a full queue waits
(defvhle "sceGxmDisplayQueueAddEntry" :ret :u32 :args ((old-buffer :u32) (new-buffer :u32) (data :addr))
  (cond ((= *gxm-on* 0) +gxm-uninitialized+)
        ((>= *gxm-dq-count* *gxm-dq-max*)
         (thread-block-until +w-gxm+ 1 0)
         0)
        (t
         (let* ((slot (mod (+ *gxm-dq-head* *gxm-dq-count*) *gxm-dq-max*))
                (copy (+ *gxm-dq-memory* (* slot (logand (+ *gxm-dq-size* 15) (lognot 15))))))
           (declare (type u32 slot copy))
           (when (and (/= *gxm-dq-size* 0) (/= data 0)) (guest-move copy data *gxm-dq-size*))
           (setf (aref *gxm-dq-data* slot) copy (aref *gxm-dq-due* slot) *gpu-done-at*)
           (setq *gxm-dq-count* (+ *gxm-dq-count* 1))
           (say 2 "gxm: display queue entry " (udec slot) " data " (hex data 8) " due " (udec *gpu-done-at*))
           (thread-wake +w-gxm+ 0)
           0))))

(defvhle "sceGxmDisplayQueueFinish" :ret :u32 :args ()
  (vita-gxm-sync)
  (if (and (= *gxm-on* 1) (> *gxm-dq-count* 0))
      (progn (thread-block-until +w-gxm+ 1 0) 0)
      0))

(defun gxm-wait-gpu ()
  "the calling thread waits until the GPU has done what it was given (made again when woken)"
  (vita-gxm-sync)
  (gpu-tick)
  (if (> *gpu-done-at* *cpu-insns*)
      (progn (thread-block-until +w-sleep+ 0 *gpu-done-at*) 0)
      0))

(defvhle "sceGxmFinish" :ret :u32 :args () (gxm-wait-gpu))
(defvhle "sceGxmTransferFinish" :ret :u32 :args () (gxm-wait-gpu))
(defvhle "sceGxmPadHeartbeat" :ret :u32 :args () 0)
(defvhle "sceGxmPushUserMarker" :ret :u32 :args () 0)
(defvhle "sceGxmPopUserMarker" :ret :u32 :args () 0)

(defvhle "sceGxmMapMemory" :ret :u32 :args ((base :addr) (size :u32))
  (cond ((= base 0) +gxm-invalid-pointer+)
        ((/= (logand (logior base size) #xFFF) 0) +gxm-invalid-alignment+)
        ((= size 0) +gxm-invalid-value+)
        (t (say 2 "gxm: mapped " (hex base 8) " " (hex size 1)) 0)))
(defvhle "sceGxmUnmapMemory" :ret :u32 :args ((base :u32)) (if (= base 0) +gxm-invalid-value+ 0))
;; the programs' code is read from the GXPs: the USSE offset is the address
(defvhle "sceGxmMapVertexUsseMemory" :ret :u32 :args ((base :u32) (size :u32) (offset :addr))
  (if (or (= base 0) (= offset 0)) +gxm-invalid-pointer+ (progn (mem-write 32 offset base :le) 0)))
(defvhle "sceGxmMapFragmentUsseMemory" :ret :u32 :args ((base :u32) (size :u32) (offset :addr))
  (if (or (= base 0) (= offset 0)) +gxm-invalid-pointer+ (progn (mem-write 32 offset base :le) 0)))
(defvhle "sceGxmUnmapVertexUsseMemory" :ret :u32 :args () 0)
(defvhle "sceGxmUnmapFragmentUsseMemory" :ret :u32 :args () 0)

;;; ---- contexts, targets, surfaces, sync objects -------------------------------------------------------------

;; SceGxmContextParams: host memory (the handle), its size, the VDM ring, the vertex ring (16, 20), the
;; fragment ring (24, 28), the fragment USSE ring
(defvhle "sceGxmCreateContext" :ret :u32 :args ((params :addr) (out :addr))
  (cond ((= *gxm-on* 0) +gxm-uninitialized+)
        ((or (= params 0) (= out 0)) +gxm-invalid-pointer+)
        ((/= *gxm-context* 0) +gxm-out-of-memory+)
        (t (setq *gxm-context* (mem-read 32 params :le)
                 *gxm-vring* (mem-read 32 (+ params 16) :le) *gxm-vring-size* (mem-read 32 (+ params 20) :le)
                 *gxm-fring* (mem-read 32 (+ params 24) :le) *gxm-fring-size* (mem-read 32 (+ params 28) :le)
                 *gxm-vring-used* 0 *gxm-fring-used* 0 *gxm-vp* 0 *gxm-fp* 0)
           (gxm-reset *sgx*)
           (mem-write 32 out *gxm-context* :le)
           0)))

(defvhle "sceGxmDestroyContext" :ret :u32 :args ((context :u32))
  (if (ctx-ok context) (progn (setq *gxm-context* 0) 0) +gxm-invalid-pointer+))

;; SceGxmRenderTargetParams: flags, width and height (16 bits each), scenes per frame and multisample mode
(defvhle "sceGxmCreateRenderTarget" :ret :u32 :args ((params :addr) (out :addr))
  (if (or (= params 0) (= out 0))
      +gxm-invalid-pointer+
      (let ((size (mem-read 32 (+ params 4) :le)) (slot +gxm-targets+))
        (declare (type u32 size slot))
        (dotimes (i +gxm-targets+) (when (and (= slot +gxm-targets+) (= (aref *gxm-target-w* i) 0)) (setq slot i)))
        (cond ((= slot +gxm-targets+) +gxm-out-of-memory+)
              ((or (= (ldb (byte 16 0) size) 0) (= (ldb (byte 16 16) size) 0)) +gxm-invalid-value+)
              (t (setf (aref *gxm-target-w* slot) (ldb (byte 16 0) size) (aref *gxm-target-h* slot) (ldb (byte 16 16) size)
                       (aref *gxm-target-msaa* slot) (ldb (byte 16 16) (mem-read 32 (+ params 8) :le)))
                 (mem-write 32 out (+ +gxm-target-handle+ (* 16 slot)) :le)
                 0)))))

(defun gxm-target-index (h)
  (declare (type u32 h))
  (let ((i (floor (- h +gxm-target-handle+) 16)))
    (if (and (>= h +gxm-target-handle+) (< i +gxm-targets+) (/= (aref *gxm-target-w* i) 0)) i +gxm-targets+)))

(defvhle "sceGxmDestroyRenderTarget" :ret :u32 :args ((target :u32))
  (let ((i (gxm-target-index target)))
    (if (= i +gxm-targets+) +gxm-invalid-pointer+ (progn (setf (aref *gxm-target-w* i) 0) 0))))
;; the driver memory a target takes, which the game allocates and maps (this driver leaves it unused)
(defvhle "sceGxmGetRenderTargetMemSize" :ret :u32 :args ((params :u32) (size :addr)) (unless (= size 0) (mem-write 32 size #x200000 :le)) 0)
(defvhle "sceGxmRenderTargetGetDriverMemBlock" :ret :u32 :args ((target :u32) (out :addr)) (unless (= out 0) (mem-write 32 out 0 :le)) 0)

(defvhle "sceGxmColorSurfaceInit" :ret :u32 :args ((surface :addr) (format :u32) (type :u32) (mode :u32) (size :u32) (width :u32) (height :u32) (stride :u32) (data :u32))
  (cond ((= surface 0) +gxm-invalid-pointer+)
        ((or (= width 0) (= height 0) (> width 4096) (> height 4096) (< stride width)) +gxm-invalid-value+)
        ((/= (logand data 3) 0) +gxm-invalid-alignment+)
        (t (guest-zero surface 48)
           (mem-write 32 surface mode :le) (mem-write 32 (+ surface 4) width :le)
           (mem-write 32 (+ surface 8) height :le) (mem-write 32 (+ surface 12) stride :le)
           (mem-write 32 (+ surface 16) data :le) (mem-write 32 (+ surface 20) format :le)
           (mem-write 32 (+ surface 24) type :le) (mem-write 32 (+ surface 28) size :le)
           (mem-write 32 (+ surface 40) (logior (- width 1) (ash (- height 1) 16)) :le)
           0)))
(defvhle "sceGxmColorSurfaceInitDisabled" :ret :u32 :args ((surface :addr))
  (if (= surface 0) +gxm-invalid-pointer+ (progn (guest-zero surface 48) 0)))
(defvhle "sceGxmColorSurfaceGetData" :ret :u32 :args ((i :addr)) (mem-read 32 (+ i 16) :le))
(defvhle "sceGxmColorSurfaceGetStrideInPixels" :ret :u32 :args ((i :addr)) (mem-read 32 (+ i 12) :le))
;; (surface, xMin, yMin, xMax, yMax)
(defvhle "sceGxmColorSurfaceSetClip" :ret :u32 :args ()
  (let ((s (gr 0)))
    (if (= s 0)
        +gxm-invalid-pointer+
        (progn (mem-write 32 (+ s 36) (logior (logand (gr 1) #xFFFF) (ash (logand (gr 2) #xFFFF) 16)) :le)
               (mem-write 32 (+ s 40) (logior (logand (gr 3) #xFFFF)
                                              (ash (logand (mem-read 32 (gr 13) :le) #xFFFF) 16)) :le)
               0))))
(defvhle "sceGxmColorSurfaceSetGammaMode" :ret :u32 :args ()
  (if (= (gr 0) 0) +gxm-invalid-pointer+ (progn (mem-write 32 (+ (gr 0) 32) (gr 1) :le) 0)))

(defvhle "sceGxmDepthStencilSurfaceInit" :ret :u32 :args ((surface :addr) (format :u32) (type :u32) (stride :u32) (data :u32) (value :u32))
  (cond ((= surface 0) +gxm-invalid-pointer+)
        ((> stride #x7FFF) +gxm-invalid-value+)
        (t (mem-write 32 surface (logior (logand (ash format -12) #x3FFF) (ash stride 17)
                                         (if (= type #x00011000) #x10000 0)) :le)
           (mem-write 32 (+ surface 4) data :le) (mem-write 32 (+ surface 8) value :le)
           (mem-write 32 (+ surface 12) #x3F800000 :le) (mem-write 32 (+ surface 16) 0 :le)
           0)))
(defun gxm-depth-force (surface enable bit)
  (declare (type u32 surface enable bit))
  (if (= surface 0)
      +gxm-invalid-pointer+
      (let ((c (logand (mem-read 32 surface :le) (lognot bit))))
        (mem-write 32 surface (logior c (if (= enable 0) 0 bit)) :le)
        0)))
(defvhle "sceGxmDepthStencilSurfaceSetForceLoadMode" :ret :u32 :args ((surface :addr) (enable :u32)) (gxm-depth-force surface enable #x4000))
(defvhle "sceGxmDepthStencilSurfaceSetForceStoreMode" :ret :u32 :args ((surface :addr) (enable :u32)) (gxm-depth-force surface enable #x8000))

(defvhle "sceGxmSyncObjectCreate" :ret :u32 :args ((out :addr))
  (if (= out 0) +gxm-invalid-pointer+ (progn (mem-write 32 out +gxm-sync-handle+ :le) 0)))
(defvhle "sceGxmSyncObjectDestroy" :ret :u32 :args () 0)

;;; ---- the notifications ---------------------------------------------------------------------------------

(defvhle "sceGxmGetNotificationRegion" :ret :u32 :args ()
  (when (= *gxm-notes* 0) (setq *gxm-notes* (mem-alloc 0 #x1000 #x1000)))
  *gxm-notes*)

;; met once its address holds its value: the thread waits for the GPU to write it (made again when woken)
(defvhle "sceGxmNotificationWait" :ret :u32 :args ((n :addr))
  (if (= n 0)
      +gxm-invalid-pointer+
      (progn
        (vita-gxm-sync)
        (gpu-tick)
        (let ((due (gpu-fence-due (mem-read 32 n :le))))
          (declare (type u64 due))
          (if (> due *cpu-insns*) (progn (thread-block-until +w-sleep+ 0 due) 0) 0)))))

;;; ---- scenes and draws --------------------------------------------------------------------------------------

(defvhle "sceGxmBeginScene" :ret :u32 :args ((context :u32) (flags :u32) (target :u32) (valid-region :addr) (vertex-sync :u32) (fragment-sync :u32) (color :addr) (depth :addr))
  (let ((g *sgx*) (i (gxm-target-index target)))
    (declare (type u32 i))
    (cond ((not (ctx-ok context)) +gxm-invalid-pointer+)
          ((= (sgx-in-scene g) 1) +gxm-within-scene+)
          ((= i +gxm-targets+) +gxm-invalid-pointer+)
          (t
           (let* ((w (aref *gxm-target-w* i)) (h (aref *gxm-target-h* i))
                  (x1 (if (= valid-region 0) (- w 1) (mem-read 32 valid-region :le)))
                  (y1 (if (= valid-region 0) (- h 1) (mem-read 32 (+ valid-region 4) :le))))
             (declare (type u32 w h x1 y1))
             (setf (sgx-target-width g) w (sgx-target-height g) h (sgx-target-msaa g) (aref *gxm-target-msaa* i)
                   (sgx-color-data g) (if (= color 0) 0 (mem-read 32 (+ color 16) :le))
                   (sgx-color-width g) (if (= color 0) 0 (mem-read 32 (+ color 4) :le))
                   (sgx-color-height g) (if (= color 0) 0 (mem-read 32 (+ color 8) :le))
                   (sgx-color-stride g) (if (= color 0) 0 (mem-read 32 (+ color 12) :le))
                   (sgx-color-format g) (if (= color 0) 0 (mem-read 32 (+ color 20) :le))
                   (sgx-color-type g) (if (= color 0) 0 (mem-read 32 (+ color 24) :le))
                   (sgx-color-scale g) (if (= color 0) 0 (mem-read 32 color :le))
                   (sgx-color-gamma g) (if (= color 0) 0 (mem-read 32 (+ color 32) :le)))
             (if (= depth 0)
                 (setf (sgx-depth-format g) 0 (sgx-depth-data g) 0 (sgx-stencil-data g) 0)
                 (let ((c (mem-read 32 depth :le)))
                   (setf (sgx-depth-format g) (ash (ldb (byte 14 0) c) 12) (sgx-depth-load g) (ldb (byte 1 14) c)
                         (sgx-depth-store g) (ldb (byte 1 15) c) (sgx-depth-tiled g) (ldb (byte 1 16) c)
                         (sgx-depth-stride g) (ldb (byte 15 17) c)
                         (sgx-depth-data g) (mem-read 32 (+ depth 4) :le) (sgx-stencil-data g) (mem-read 32 (+ depth 8) :le)
                         (sgx-depth-background g) (mem-read 32 (+ depth 12) :le)
                         (sgx-stencil-background g) (mem-read 8 (+ depth 16)))))
             ;; sceGxmSetDefaultRegionClipAndViewport over the valid region: the rest clipped, [-1, 1] onto it,
             ;; y down, z onto [0, 1]
             (setf (sgx-region-mode g) #x80000000 (sgx-clip-x0 g) 0 (sgx-clip-y0 g) 0 (sgx-clip-x1 g) x1
                   (sgx-clip-y1 g) y1 (sgx-viewport-on g) 1)
             (let ((v (sgx-viewport g)) (hw (* 0.5 (float (+ x1 1) 1.0))) (hh (* 0.5 (float (+ y1 1) 1.0))))
               (setf (aref v 0) hw (aref v 1) hw (aref v 2) hh (aref v 3) (- hh) (aref v 4) 0.5 (aref v 5) 0.5))
             (setf (sgx-in-scene g) 1 (sgx-scenes g) (+ (sgx-scenes g) 1))
             (gxm-event g +gxm-event-scene-begin+)
             0)))))

(defvhle "sceGxmEndScene" :ret :u32 :args ((context :u32) (vertex-notification :addr) (fragment-notification :addr))
  (let ((g *sgx*))
    (cond ((not (ctx-ok context)) +gxm-invalid-pointer+)
          ((= (sgx-in-scene g) 0) +gxm-not-within-scene+)
          (t
           (setf (sgx-in-scene g) 0)
           (gxm-event g +gxm-event-scene-end+)
           (gpu-scene-end)
           (gxm-notify vertex-notification)
           (gxm-notify fragment-notification)
           (gpu-tick)
           0))))

(defun gxm-notify (n)
  "the SceGxmNotification at N (an address and a value), written when the GPU has done the scene"
  (declare (type u32 n))
  (unless (or (= n 0) (= (mem-read 32 n :le) 0))
    (gpu-fence (mem-read 32 n :le) (mem-read 32 (+ n 4) :le)))
  nil)

(defun gxm-program-state (g)
  "the GPU's program state from the context's programs -> 1, or 0 when one is not set"
  (declare (type sgx g))
  (let ((v (gxm-vp-index *gxm-vp*)) (f (gxm-fp-index *gxm-fp*)))
    (declare (type u32 v f))
    (if (or (= v +gxm-vps+) (= f +gxm-fps+))
        0
        (progn
          (setf (sgx-vertex-gxp g) (aref *vp-gxp* v) (sgx-fragment-gxp g) (aref *fp-gxp* f)
                (sgx-attr-count g) (aref *vp-acount* v) (sgx-stream-count g) (aref *vp-scount* v)
                (sgx-blend-on g) (aref *fp-blend-on* f) (sgx-blend-info g) (aref *fp-blend* f)
                (sgx-output-format g) (aref *fp-format* f) (sgx-fragment-msaa g) (aref *fp-msaa* f))
          (dotimes (k 16)
            (let ((a (aref *vp-attr* (+ (* v 16) k))) (b (aref *vp-attr2* (+ (* v 16) k)))
                  (s (aref *vp-stream* (+ (* v 16) k))))
              (setf (aref (sgx-attr-stream g) k) (ldb (byte 16 0) a) (aref (sgx-attr-offset g) k) (ldb (byte 16 16) a)
                    (aref (sgx-attr-format g) k) (ldb (byte 8 0) b) (aref (sgx-attr-components g) k) (ldb (byte 8 8) b)
                    (aref (sgx-attr-register g) k) (ldb (byte 16 16) b)
                    (aref (sgx-stream-stride g) k) (ldb (byte 16 0) s) (aref (sgx-stream-source g) k) (ldb (byte 16 16) s))))
          1))))

(defun hle-gxm-draw (g type format indices count instances)
  (declare (type sgx g) (type u32 type format indices count instances))
  (cond ((= (sgx-in-scene g) 0) +gxm-not-within-scene+)
        ((= (gxm-program-state g) 0) +gxm-null-program+)
        ((= count 0) +gxm-invalid-index-count+)
        (t (setf (sgx-primitive g) type (sgx-index-format g) format (sgx-indices g) indices (sgx-count g) count
                 (sgx-instances g) instances (sgx-draws g) (+ (sgx-draws g) 1))
           (gxm-event g +gxm-event-draw+)
           0)))

(defvhle "sceGxmDraw" :ret :u32 :args ((context :u32) (type :u32) (format :u32) (indices :u32) (count :u32))
  (if (ctx-ok context) (hle-gxm-draw *sgx* type format indices count 1) +gxm-invalid-pointer+))

;;; ---- precomputed draws and fragment states: their words (program, extra data, then a draw's type, index
;;; format, indices, count) in the game's memory; the extra data holds a draw's 16 streams or a state's 14
;;; uniform buffers

(defvhle "sceGxmGetPrecomputedDrawSize" :ret :u32 :args () 64)
(defvhle "sceGxmGetPrecomputedFragmentStateSize" :ret :u32 :args () 56)
(defun gxm-precomputed-init (state program extra bytes)
  (declare (type u32 state program extra bytes))
  (cond ((or (= state 0) (= program 0) (= extra 0)) +gxm-invalid-pointer+)
        ((/= (logand extra 15) 0) +gxm-invalid-alignment+)
        (t (guest-zero state 24) (guest-zero extra bytes)
           (mem-write 32 state program :le) (mem-write 32 (+ state 4) extra :le)
           0)))
(defvhle "sceGxmPrecomputedDrawInit" :ret :u32 :args ((state :addr) (program :u32) (extra :addr)) (gxm-precomputed-init state program extra 64))
(defvhle "sceGxmPrecomputedFragmentStateInit" :ret :u32 :args ((state :addr) (program :u32) (extra :addr)) (gxm-precomputed-init state program extra 56))
(defvhle "sceGxmPrecomputedDrawSetVertexStream" :ret :u32 :args ((state :addr) (index :u32) (value :u32))
  (cond ((= state 0) +gxm-invalid-pointer+) ((>= index 16) +gxm-invalid-value+)
        (t (mem-write 32 (+ (mem-read 32 (+ state 4) :le) (* 4 index)) value :le) 0)))
(defvhle "sceGxmPrecomputedDrawSetParams" :ret :u32 :args ((state :addr) (type :u32) (format :u32) (indices :u32) (count :u32))
  (if (or (= state 0) (= indices 0))
      +gxm-invalid-pointer+
      (progn (mem-write 32 (+ state 8) type :le) (mem-write 32 (+ state 12) format :le)
             (mem-write 32 (+ state 16) indices :le) (mem-write 32 (+ state 20) count :le) 0)))
(defvhle "sceGxmPrecomputedFragmentStateSetUniformBuffer" :ret :u32 :args ((state :addr) (index :u32) (value :u32))
  (cond ((= state 0) +gxm-invalid-pointer+) ((>= index 14) +gxm-invalid-value+)
        (t (mem-write 32 (+ (mem-read 32 (+ state 4) :le) (* 4 index)) value :le) 0)))
(defvhle "sceGxmSetPrecomputedFragmentState" :ret :u32 :args ((context :u32) (state :addr))
  (when (and (ctx-ok context) (/= state 0))
    (setq *gxm-fp* (mem-read 32 state :le))
    (let ((extra (mem-read 32 (+ state 4) :le)))
      (dotimes (i 14) (setf (aref (sgx-uniform *sgx*) (+ 16 i)) (mem-read 32 (+ extra (* 4 i)) :le)))))
  0)
(defvhle "sceGxmDrawPrecomputed" :ret :u32 :args ((context :u32) (d :addr))
  (if (or (not (ctx-ok context)) (= d 0))
      +gxm-invalid-pointer+
      (let ((extra (mem-read 32 (+ d 4) :le)))
        (setq *gxm-vp* (mem-read 32 d :le))
        (dotimes (i 16)
          (let ((s (mem-read 32 (+ extra (* 4 i)) :le)))
            (unless (= s 0) (setf (aref (sgx-stream-address *sgx*) i) s))))
        (hle-gxm-draw *sgx* (mem-read 32 (+ d 8) :le) (mem-read 32 (+ d 12) :le) (mem-read 32 (+ d 16) :le)
                  (mem-read 32 (+ d 20) :le) 1))))

;;; ---- the draw state -------------------------------------------------------------------------------------

(defvhle "sceGxmSetVertexProgram" :ret :u32 :args ((context :u32) (vertex-program :u32)) (when (ctx-ok context) (setq *gxm-vp* vertex-program)) 0)
(defvhle "sceGxmSetFragmentProgram" :ret :u32 :args ((context :u32) (fragment-program :u32))
  (when (ctx-ok context) (setq *gxm-fp* fragment-program)) 0)
(defvhle "sceGxmSetVertexStream" :ret :u32 :args ((context :u32) (index :u32) (data :u32))
  (cond ((not (ctx-ok context)) +gxm-invalid-pointer+) ((>= index 16) +gxm-invalid-value+)
        (t (setf (aref (sgx-stream-address *sgx*) index) data) 0)))

(defun gxm-set-texture (context unit texture)
  (declare (type u32 context unit texture))
  (cond ((or (not (ctx-ok context)) (= texture 0)) +gxm-invalid-pointer+)
        (t (dotimes (k 4) (setf (aref (sgx-tex *sgx*) (+ (* 4 unit) k)) (mem-read 32 (+ texture (* 4 k)) :le)))
           (let* ((w0 (aref (sgx-tex *sgx*) (* 4 unit))) (w1 (aref (sgx-tex *sgx*) (+ (* 4 unit) 1)))
                  (w3 (aref (sgx-tex *sgx*) (+ (* 4 unit) 3))) (fmt (gxm-tex-format w0 w1 w3)))
             (declare (type u32 w0 w1 w3 fmt))
             ;; a format the GPU's description refuses: named once (its index's bit)
             (when (= (gxm-texture-class fmt) +gxm-class-none+)
               (let ((bit (ash 1 (min 31 (- (logior (ldb (byte 5 24) fmt) (if (logbitp 31 fmt) 32 0)) 16)))))
                 (when (= (logand *gxm-refused-format* bit) 0)
                   (setq *gxm-refused-format* (logior *gxm-refused-format* bit))
                   (host-write-string "gxm: a texture of base format ")
                   (isa.gxm::gxm-texture-name-say fmt)
                   (say 0 " (" (hex fmt 8) ") is not drawn: its format is not described"))))
             0))))
(defvhle "sceGxmSetFragmentTexture" :ret :u32 :args ((context :u32) (index :u32) (texture :addr))
  (if (>= index 16) +gxm-invalid-value+ (gxm-set-texture context index texture)))
(defvhle "sceGxmSetVertexTexture" :ret :u32 :args ((context :u32) (index :u32) (texture :addr))
  (if (>= index 4) +gxm-invalid-value+ (gxm-set-texture context (+ 16 index) texture)))

(defvhle "sceGxmSetVertexUniformBuffer" :ret :u32 :args ((context :u32) (index :u32) (buffer :u32))
  (cond ((not (ctx-ok context)) +gxm-invalid-pointer+) ((>= index 14) +gxm-invalid-value+)
        (t (setf (aref (sgx-uniform *sgx*) index) buffer) 0)))
(defvhle "sceGxmSetFragmentUniformBuffer" :ret :u32 :args ((context :u32) (index :u32) (buffer :u32))
  (cond ((not (ctx-ok context)) +gxm-invalid-pointer+) ((>= index 14) +gxm-invalid-value+)
        (t (setf (aref (sgx-uniform *sgx*) (+ 16 index)) buffer) 0)))

(defun gxm-reserve (context out fragment)
  "a default uniform buffer for the program's default uniforms, from the context's ring"
  (declare (type u32 context out fragment))
  (if (or (not (ctx-ok context)) (= out 0))
      +gxm-invalid-pointer+
      (let* ((f (gxm-fp-index *gxm-fp*)) (v (gxm-vp-index *gxm-vp*))
             (gxp (if (= fragment 1) (if (= f +gxm-fps+) 0 (aref *fp-gxp* f)) (if (= v +gxm-vps+) 0 (aref *vp-gxp* v)))))
        (declare (type u32 f v gxp))
        (if (= gxp 0)
            +gxm-null-program+
            (let ((size (* 4 (gxp-default-uniform-words gxp)))
                  (ring (if (= fragment 1) *gxm-fring* *gxm-vring*))
                  (ring-size (if (= fragment 1) *gxm-fring-size* *gxm-vring-size*))
                  (used (logand (+ (if (= fragment 1) *gxm-fring-used* *gxm-vring-used*) 15) (lognot 15))))
              (declare (type u32 size ring ring-size used))
              (cond ((= size 0)
                     (setf (aref (sgx-uniform *sgx*) (+ 14 (* 16 fragment))) 0)
                     (mem-write 32 out 0 :le) 0)
                    ((> size ring-size) +gxm-reserve-failed+)
                    (t (when (> (+ used size) ring-size) (setq used 0))
                       (setf (aref (sgx-uniform *sgx*) (+ 14 (* 16 fragment))) (+ ring used))
                       (mem-write 32 out (+ ring used) :le)
                       (if (= fragment 1) (setq *gxm-fring-used* (+ used size)) (setq *gxm-vring-used* (+ used size)))
                       0)))))))
(defvhle "sceGxmReserveVertexDefaultUniformBuffer" :ret :u32 :args ((context :u32) (out :addr)) (gxm-reserve context out 0))
(defvhle "sceGxmReserveFragmentDefaultUniformBuffer" :ret :u32 :args ((context :u32) (out :addr)) (gxm-reserve context out 1))

(defun gxm-float-int (f)
  "F toward zero as an integer (two's complement in 32 bits), out of range saturated"
  (declare (type single-float f))
  (cond ((not (= f f)) 0)
        ((>= f 2147483647.0) #x7FFFFFFF)
        ((<= f -2147483648.0) #x80000000)
        ((< f 0.0) (wrap 32 (- (floor (- f)))))
        (t (floor f))))

(defun gxm-put-component (at type v)
  "the float V (its bits) at AT in the parameter TYPE"
  (declare (type u32 at type v))
  (let ((f (bits-f32 v)))
    (declare (type single-float f))
    (case type
      (0 (mem-write 32 at v :le))
      (1 (mem-write 16 at (f16-bits v) :le))
      ((3 4) (mem-write 32 at (wrap 32 (gxm-float-int f)) :le))
      ((5 6) (mem-write 16 at (wrap 16 (gxm-float-int f)) :le))
      ((7 8) (mem-write 8 at (wrap 8 (gxm-float-int f))))
      (otherwise (mem-write 32 at v :le))))
  nil)

;; sceGxmSetUniformDataF(buffer, parameter, componentOffset, componentCount, data): the components from the
;; parameter's resource index, each in its type: a scalar array or one vector packed (a scalar a word), an
;; array of vectors each element aligned to 8 bytes (floats) or 4
(defvhle "sceGxmSetUniformDataF" :ret :u32 :args ((buffer :addr) (parameter :addr) (offset :u32) (count :u32) (data :addr))
  (if (or (= buffer 0) (= parameter 0) (= data 0))
      +gxm-invalid-pointer+
      (if (/= (gxp-param-category parameter) 1)
          +gxm-invalid-value+
          (let* ((type (gxp-param-type parameter)) (size (gxp-type-bytes type))
                 (n (max 1 (gxp-param-components parameter))) (base (+ buffer (* 4 (gxp-param-resource parameter)))))
            (declare (type u32 type size n base))
            (if (or (= n 1) (= (gxp-param-array-size parameter) 1))
                (dotimes (i count)
                  (gxm-put-component (+ base (* (+ offset i) (if (= n 1) 4 size))) (if (and (= n 1) (/= type 0)) 3 type)
                                     (mem-read 32 (+ data (* 4 i)) :le)))
                (let* ((e (* n size)) (padded (if (or (= type 0) (= type 1)) (logand (+ e 7) (lognot 7))
                                                  (logand (+ e 3) (lognot 3)))))
                  (declare (type u32 e padded))
                  (dotimes (i count)
                    (let ((at (+ offset i)))
                      (gxm-put-component (+ base (* (floor at n) padded) (* (mod at n) size)) type
                                         (mem-read 32 (+ data (* 4 i)) :le))))))
            0))))

(defmacro define-gxm-setters (&rest rows)
  "(name command): a setter of the context's state from its second argument (R1), the command's
   meaning (src/isa/gxm/cmd.lisp)"
  `(progn ,@(mapcar (lambda (r)
                      `(defvhle ,(first r) ()
                         (when (ctx-ok (gr 0)) (,(second r) *sgx* (gr 1)))
                         0))
                    rows)))
(define-gxm-setters
  ("sceGxmSetCullMode" gxm-set-cull-mode)
  ("sceGxmSetTwoSidedEnable" gxm-set-two-sided-enable)
  ("sceGxmSetFrontPolygonMode" gxm-set-front-polygon-mode)
  ("sceGxmSetBackPolygonMode" gxm-set-back-polygon-mode)
  ("sceGxmSetFrontDepthFunc" gxm-set-front-depth-func)
  ("sceGxmSetBackDepthFunc" gxm-set-back-depth-func)
  ("sceGxmSetFrontDepthWriteEnable" gxm-set-front-depth-write-enable)
  ("sceGxmSetBackDepthWriteEnable" gxm-set-back-depth-write-enable)
  ("sceGxmSetFrontStencilRef" gxm-set-front-stencil-ref)
  ("sceGxmSetFrontFragmentProgramEnable" gxm-set-front-fragment-program-enable)
  ("sceGxmSetBackFragmentProgramEnable" gxm-set-back-fragment-program-enable)
  ("sceGxmSetFrontPointLineWidth" gxm-set-front-point-line-width)
  ("sceGxmSetViewportEnable" gxm-set-viewport-enable))

;; (context, func, stencilFail, depthFail, depthPass, compareMask, writeMask)
(defvhle "sceGxmSetFrontStencilFunc" :ret :u32 :args ((context :u32) (func :u32) (stencil-fail :u32) (depth-fail :u32) (depth-pass :u32) (compare-mask :u32) (write-mask :u32))
  (when (ctx-ok context)
    (gxm-set-front-stencil-func *sgx* func stencil-fail depth-fail depth-pass compare-mask write-mask))
  0)

(defvhle "sceGxmSetRegionClip" :ret :u32 :args ((context :u32) (mode :u32) (x-min :u32) (y-min :u32) (x-max :u32) (y-max :u32))
  (if (ctx-ok context)
      (progn (gxm-set-region-clip *sgx* mode x-min y-min x-max y-max) 0)
      +gxm-invalid-pointer+))

;; the floats in S0..S5, as the hard-float ABI passes them
(defvhle "sceGxmSetViewport" :ret :u32 :args ((context :u32) (x-offset :f32) (x-scale :f32) (y-offset :f32) (y-scale :f32) (z-offset :f32) (z-scale :f32))
  (if (ctx-ok context)
      (progn (gxm-set-viewport *sgx* (bits-f32 x-offset) (bits-f32 x-scale) (bits-f32 y-offset) (bits-f32 y-scale)
                               (bits-f32 z-offset) (bits-f32 z-scale))
             0)
      +gxm-invalid-pointer+))

;; with no occlusion query drawn, every primitive counts as visible: the buffer all ones for the 4 cores
(defvhle "sceGxmSetVisibilityBuffer" :ret :u32 :args ((context :u32) (base :addr) (stride :u32))
  (cond ((not (ctx-ok context)) +gxm-invalid-pointer+)
        (t (when (and (/= base 0) (/= stride 0) (<= stride #x100000))
             (dotimes (i (* stride 4)) (mem-write 8 (+ base i) #xFF)))
           0)))

;;; ---- the shader patcher and programs -----------------------------------------------------------------------

(defvhle "sceGxmShaderPatcherCreate" :ret :u32 :args ((params :u32) (out :addr))
  (if (or (= params 0) (= out 0)) +gxm-invalid-pointer+ (progn (mem-write 32 out +gxm-patcher-handle+ :le) 0)))
(defvhle "sceGxmShaderPatcherDestroy" :ret :u32 :args () 0)
;; a registered program's ID is its GXP's address
(defvhle "sceGxmShaderPatcherRegisterProgram" :ret :u32 :args ((patcher :u32) (program :addr) (id :addr))
  (cond ((or (= program 0) (= id 0)) +gxm-invalid-pointer+)
        ((= (gxp-p program) 0) +gxm-invalid-value+)
        (t (mem-write 32 id program :le) 0)))
(defvhle "sceGxmShaderPatcherUnregisterProgram" :ret :u32 :args () 0)
(defvhle "sceGxmShaderPatcherGetProgramFromId" :ret :u32 :args ((id :u32)) id)

;; SceGxmVertexAttribute (8 bytes): stream, offset, format, components, register; SceGxmVertexStream (4):
;; stride, index source
(defvhle "sceGxmShaderPatcherCreateVertexProgram" :ret :u32 :args ((patcher :u32) (program :u32) (attributes :addr) (attribute-count :u32) (streams :addr) (stream-count :u32) (out :addr))
  (cond ((or (= program 0) (= out 0)) +gxm-invalid-pointer+)
        ((or (> attribute-count 16) (> stream-count 16)) +gxm-invalid-value+)
        (t
         (let ((found +gxm-vps+) (free +gxm-vps+))
           (declare (type u32 found free))
           (dotimes (i *gxm-vp-high*)
             (if (= (aref *vp-refs* i) 0)
                 (when (= free +gxm-vps+) (setq free i))
                 (when (and (= found +gxm-vps+) (= (aref *vp-gxp* i) program) (= (aref *vp-acount* i) attribute-count)
                            (= (aref *vp-scount* i) stream-count)
                            (let ((same 1))
                              (dotimes (k attribute-count)
                                (unless (and (= (aref *vp-attr* (+ (* i 16) k)) (mem-read 32 (+ attributes (* 8 k)) :le))
                                             (= (aref *vp-attr2* (+ (* i 16) k))
                                                (logior (mem-read 16 (+ attributes (* 8 k) 4) :le)
                                                        (ash (mem-read 16 (+ attributes (* 8 k) 6) :le) 16))))
                                  (setq same 0)))
                              (dotimes (k stream-count)
                                (unless (= (aref *vp-stream* (+ (* i 16) k)) (mem-read 32 (+ streams (* 4 k)) :le))
                                  (setq same 0)))
                              (= same 1)))
                   (setq found i))))
           (when (and (= found +gxm-vps+) (= free +gxm-vps+) (< *gxm-vp-high* +gxm-vps+))
             (setq free *gxm-vp-high* *gxm-vp-high* (+ *gxm-vp-high* 1)))
           (cond ((/= found +gxm-vps+)
                  (setf (aref *vp-refs* found) (+ (aref *vp-refs* found) 1))
                  (mem-write 32 out (+ +gxm-vp-handle+ (* 16 found)) :le) 0)
                 ((= free +gxm-vps+) (say 1 "gxm: the vertex program table (4096) is full") +gxm-out-of-memory+)
                 (t (setf (aref *vp-refs* free) 1 (aref *vp-gxp* free) program (aref *vp-acount* free) attribute-count
                          (aref *vp-scount* free) stream-count)
                    (dotimes (k 16)
                      (setf (aref *vp-attr* (+ (* free 16) k))
                            (if (< k attribute-count) (mem-read 32 (+ attributes (* 8 k)) :le) 0)
                            (aref *vp-attr2* (+ (* free 16) k))
                            (if (< k attribute-count)
                                (logior (mem-read 16 (+ attributes (* 8 k) 4) :le)
                                        (ash (mem-read 16 (+ attributes (* 8 k) 6) :le) 16))
                                0)
                            (aref *vp-stream* (+ (* free 16) k))
                            (if (< k stream-count) (mem-read 32 (+ streams (* 4 k)) :le) 0)))
                    (mem-write 32 out (+ +gxm-vp-handle+ (* 16 free)) :le) 0))))))

;; (patcher, id, output format, multisample mode, blend info (null: none, all channels written), vertex
;; program, *program)
(defvhle "sceGxmShaderPatcherCreateFragmentProgram" :ret :u32 :args ((patcher :u32) (program :u32) (format :u32) (mode :u32) (blend :addr) (vertex-program :u32) (out :addr))
  (if (or (= program 0) (= out 0))
      +gxm-invalid-pointer+
      (let ((on (if (= blend 0) 0 1)) (info (if (= blend 0) #xF (mem-read 32 blend :le)))
            (vgxp (let ((v (gxm-vp-index vertex-program))) (if (= v +gxm-vps+) 0 (aref *vp-gxp* v))))
            (found +gxm-fps+) (free +gxm-fps+))
        (declare (type u32 on info vgxp found free))
        (dotimes (i *gxm-fp-high*)
          (if (= (aref *fp-refs* i) 0)
              (when (= free +gxm-fps+) (setq free i))
              (when (and (= found +gxm-fps+) (= (aref *fp-gxp* i) program) (= (aref *fp-vp* i) vgxp)
                         (= (aref *fp-format* i) format) (= (aref *fp-msaa* i) mode) (= (aref *fp-blend-on* i) on)
                         (= (aref *fp-blend* i) info))
                (setq found i))))
        (when (and (= found +gxm-fps+) (= free +gxm-fps+) (< *gxm-fp-high* +gxm-fps+))
          (setq free *gxm-fp-high* *gxm-fp-high* (+ *gxm-fp-high* 1)))
        (cond ((/= found +gxm-fps+)
               (setf (aref *fp-refs* found) (+ (aref *fp-refs* found) 1))
               (mem-write 32 out (+ +gxm-fp-handle+ (* 16 found)) :le) 0)
              ((= free +gxm-fps+) (say 1 "gxm: the fragment program table (32768) is full") +gxm-out-of-memory+)
              (t (setf (aref *fp-refs* free) 1 (aref *fp-gxp* free) program (aref *fp-vp* free) vgxp
                       (aref *fp-format* free) format (aref *fp-msaa* free) mode (aref *fp-blend-on* free) on
                       (aref *fp-blend* free) info)
                 (mem-write 32 out (+ +gxm-fp-handle+ (* 16 free)) :le) 0)))))

(defvhle "sceGxmShaderPatcherReleaseVertexProgram" :ret :u32 :args ((patcher :u32) (handle :u32))
  (let ((i (gxm-vp-index handle)))
    (if (= i +gxm-vps+) +gxm-invalid-pointer+ (progn (setf (aref *vp-refs* i) (- (aref *vp-refs* i) 1)) 0))))
(defvhle "sceGxmShaderPatcherReleaseFragmentProgram" :ret :u32 :args ((patcher :u32) (handle :u32))
  (let ((i (gxm-fp-index handle)))
    (if (= i +gxm-fps+) +gxm-invalid-pointer+ (progn (setf (aref *fp-refs* i) (- (aref *fp-refs* i) 1)) 0))))
(defvhle "sceGxmShaderPatcherAddRefFragmentProgram" :ret :u32 :args ((patcher :u32) (handle :u32))
  (let ((i (gxm-fp-index handle)))
    (if (= i +gxm-fps+) +gxm-invalid-pointer+ (progn (setf (aref *fp-refs* i) (+ (aref *fp-refs* i) 1)) 0))))
(defvhle "sceGxmVertexProgramGetProgram" :ret :u32 :args ((handle :u32))
  (let ((i (gxm-vp-index handle))) (if (= i +gxm-vps+) 0 (aref *vp-gxp* i))))
(defvhle "sceGxmFragmentProgramGetProgram" :ret :u32 :args ((handle :u32))
  (let ((i (gxm-fp-index handle))) (if (= i +gxm-fps+) 0 (aref *fp-gxp* i))))
;; SceGxmPassType from what the program does: it writes its depth, discards, or blends
(defvhle "sceGxmFragmentProgramGetPassType" :ret :u32 :args ((program :u32))
  (let ((i (gxm-fp-index program)))
    (if (= i +gxm-fps+)
        0
        (let ((flags (gxp-flags (aref *fp-gxp* i))))
          (cond ((logbitp 4 flags) #x0A000000) ((logbitp 3 flags) #x04000000)
                ((= (aref *fp-blend-on* i) 1) #x02000000) (t 0))))))

;;; ---- a program's queries -----------------------------------------------------------------------------------

(defvhle "sceGxmProgramCheck" :ret :u32 :args ((program :addr))
  (cond ((= program 0) +gxm-invalid-pointer+) ((= (gxp-p program) 0) +gxm-invalid-value+) (t 0)))
(defvhle "sceGxmProgramGetType" :ret :u32 :args ((a :addr)) (gxp-fragment-p a))
(defvhle "sceGxmProgramGetParameterCount" :ret :u32 :args ((a :addr)) (gxp-param-count a))
(defvhle "sceGxmProgramGetParameter" :ret :u32 :args ((program :addr) (index :u32))
  (if (>= index (gxp-param-count program)) 0 (gxp-param program index)))
(defvhle "sceGxmProgramGetDefaultUniformBufferSize" :ret :u32 :args ((a :addr)) (* 4 (gxp-default-uniform-words a)))
(defvhle "sceGxmProgramIsNativeColorUsed" :ret :u32 :args ((a :addr)) (if (logbitp 6 (gxp-flags a)) 1 0))

(defun gxm-name-equal (a b)
  "1 when the C strings at A and B are equal"
  (declare (type u32 a b))
  (let ((r 2))
    (declare (type u32 r))
    (dotimes (i 1024)
      (when (= r 2)
        (let ((x (mem-read 8 (+ a i))) (y (mem-read 8 (+ b i))))
          (cond ((/= x y) (setq r 0)) ((= x 0) (setq r 1))))))
    (if (= r 1) 1 0)))

(defvhle "sceGxmProgramFindParameterByName" :ret :u32 :args ((program :addr) (address :addr))
  (let ((r 0))
    (declare (type u32 r))
    (when (and (/= program 0) (/= address 0))
      (dotimes (i (min 1024 (gxp-param-count program)))
        (let ((q (gxp-param program i)))
          (when (and (= r 0) (= (gxm-name-equal (gxp-param-name q) address) 1)) (setq r q)))))
    r))
(defvhle "_sceGxmProgramFindParameterBySemantic" :ret :u32 :args ((program :addr) (semantic :u32) (index :u32))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (i (min 1024 (gxp-param-count program)))
      (let ((q (gxp-param program i)))
        (when (and (= r 0) (= (gxp-param-category q) 0) (= (gxp-param-semantic q) semantic)
                   (= (gxp-param-semantic-index q) index))
          (setq r q))))
    r))
(defvhle "sceGxmProgramParameterGetName" :ret :u32 :args ((q :addr)) (if (= q 0) 0 (gxp-param-name q)))
(defvhle "sceGxmProgramParameterGetCategory" :ret :u32 :args ((a :addr)) (gxp-param-category a))
(defvhle "sceGxmProgramParameterGetType" :ret :u32 :args ((a :addr)) (gxp-param-type a))
(defvhle "sceGxmProgramParameterGetComponentCount" :ret :u32 :args ((a :addr)) (gxp-param-components a))
(defvhle "sceGxmProgramParameterGetContainerIndex" :ret :u32 :args ((a :addr)) (gxp-param-container a))
(defvhle "sceGxmProgramParameterGetArraySize" :ret :u32 :args ((a :addr)) (gxp-param-array-size a))
(defvhle "sceGxmProgramParameterGetResourceIndex" :ret :u32 :args ((parameter :addr)) (if (= parameter 0) 0 (gxp-param-resource parameter)))
(defvhle "sceGxmProgramParameterGetIndex" :ret :u32 :args ((program :addr) (parameter :u32))
  (let ((first (gxp-param program 0))) (if (>= parameter first) (floor (- parameter first) 16) 0)))

;;; ---- textures: their control words --------------------------------------------------------------------------

(defmacro with-texture ((w0 w1 w2 w3) address &body body)
  "BODY with the texture's words read, and written back after"
  `(if (= ,address 0)
       +gxm-invalid-pointer+
       (let ((,w0 (mem-read 32 ,address :le)) (,w1 (mem-read 32 (+ ,address 4) :le))
             (,w2 (mem-read 32 (+ ,address 8) :le)) (,w3 (mem-read 32 (+ ,address 12) :le)))
         (declare (type u32 ,w0 ,w1 ,w2 ,w3) (ignorable ,w0 ,w1 ,w2 ,w3))
         (let ((r (progn ,@body)))
           (mem-write 32 ,address ,w0 :le) (mem-write 32 (+ ,address 4) ,w1 :le)
           (mem-write 32 (+ ,address 8) ,w2 :le) (mem-write 32 (+ ,address 12) ,w3 :le)
           r))))

(defmacro tex-get (address form)
  `(let ((w0 (mem-read 32 ,address :le)) (w1 (mem-read 32 (+ ,address 4) :le)) (w2 (mem-read 32 (+ ,address 8) :le))
         (w3 (mem-read 32 (+ ,address 12) :le)))
     (declare (type u32 w0 w1 w2 w3) (ignorable w0 w1 w2 w3))
     ,form))

(defun gxm-texture-init (address data format width height levels type)
  "a texture's words: clamped (SCE_GXM_TEXTURE_ADDR_CLAMP), point sampled, normalised, the size in its
   type's form"
  (declare (type u32 address data format width height levels type))
  (cond ((= address 0) +gxm-invalid-pointer+)
        ((or (= width 0) (= height 0) (> width 4096) (> height 4096) (> levels 16)) +gxm-invalid-value+)
        (t
         (let* ((lv (min 15 (if (= levels 0) 0 (- levels 1))))
                (w0 (logior (ash lv 17) (ash (ldb (byte 1 31) format) 31) (ash 31 21) (ash 2 6) (ash 2 3)))
                (pow2 (or (= type +tex-swizzled+) (= type +tex-cube+)))
                (w1 (logior (if pow2
                                (logior (isa.gxm::gxm-log2 height) (ash (isa.gxm::gxm-log2 width) 16))
                                (logior (- height 1) (ash (- width 1) 12)))
                            (ash (ldb (byte 5 24) format) 24) (ash type 29)))
                (w3 (logior (ash (ldb (byte 3 12) format) 28) #x80000000)))
           (declare (type u32 lv w0 w1 w3))
           (mem-write 32 address w0 :le) (mem-write 32 (+ address 4) w1 :le)
           (mem-write 32 (+ address 8) (logand data #xFFFFFFFC) :le) (mem-write 32 (+ address 12) w3 :le)
           0))))

(defvhle "sceGxmTextureInitLinear" :ret :u32 :args ((address :u32) (data :u32) (format :u32) (width :u32) (height :u32) (levels :u32))
  (gxm-texture-init address data format width height levels +tex-linear+))
(defvhle "sceGxmTextureInitSwizzled" :ret :u32 :args ((address :u32) (data :u32) (format :u32) (width :u32) (height :u32) (levels :u32))
  (gxm-texture-init address data format width height levels +tex-swizzled+))
(defvhle "sceGxmTextureInitTiled" :ret :u32 :args ((address :u32) (data :u32) (format :u32) (width :u32) (height :u32) (levels :u32))
  (gxm-texture-init address data format width height levels +tex-tiled+))
(defvhle "sceGxmTextureInitCube" :ret :u32 :args ((address :u32) (data :u32) (format :u32) (width :u32) (height :u32) (levels :u32))
  (if (or (/= (logand width (- width 1)) 0) (/= (logand height (- height 1)) 0))
      +gxm-invalid-alignment+
      (gxm-texture-init address data format width height levels +tex-cube+)))
;; one level of rows STRIDE bytes apart: the stride in words less one where the mip filter, min filter,
;; level count and LOD bias are kept otherwise
(defvhle "sceGxmTextureInitLinearStrided" :ret :u32 :args ((address :u32) (data :u32) (format :u32) (width :u32) (height :u32) (stride :u32))
  (cond ((/= (logand stride 3) 0) +gxm-invalid-alignment+)
        ((or (< stride 4) (> stride #x20000)) +gxm-invalid-value+)
        (t (let ((r (gxm-texture-init address data format width height 1 +tex-linear-strided+)))
             (declare (type u32 r))
             (when (= r 0)
               (let ((u (- (floor stride 4) 1)))
                 (with-texture (w0 w1 w2 w3) address
                   (setq w0 (logior (logand w0 (lognot (logior #x600 #x200 #x1E0000 #x7E00000)))
                                    (ash (ldb (byte 1 0) u) 9) (ash (ldb (byte 2 1) u) 10) (ash (ldb (byte 4 3) u) 17)
                                    (ash (ldb (byte 6 7) u) 21)))
                   0)))
             r))))

(defmacro define-texture-setters (&rest rows)
  "(name (params) form): a setter of a texture's words; FORM sees W0..W3 and returns the result"
  `(progn ,@(mapcar (lambda (r) `(defvhle ,(first r) (address ,@(second r))
                                   (with-texture (w0 w1 w2 w3) address ,(third r))))
                    rows)))
(define-texture-setters
  ("sceGxmTextureSetMipFilter" (x200)
   (if (= (gxm-tex-type w1) +tex-linear-strided+) +gxm-unsupported+
       (progn (setq w0 (logior (logand w0 (lognot #x200)) (if (= x200 0) 0 #x200))) 0)))
  ("sceGxmTextureSetMinFilter" (filter)
   (if (= (gxm-tex-type w1) +tex-linear-strided+) +gxm-unsupported+
       (progn (setq w0 (logior (logand w0 (lognot #xC00)) (ash (logand filter 3) 10))) 0)))
  ("sceGxmTextureSetMagFilter" (filter) (progn (setq w0 (logior (logand w0 (lognot #x3000)) (ash (logand filter 3) 12))) 0))
  ("sceGxmTextureSetUAddrMode" (mode) (progn (setq w0 (logior (logand w0 (lognot #x1C0)) (ash (logand mode 7) 6))) 0))
  ("sceGxmTextureSetVAddrMode" (mode) (progn (setq w0 (logior (logand w0 (lognot #x38)) (ash (logand mode 7) 3))) 0))
  ("sceGxmTextureSetUAddrModeSafe" (mode) (progn (setq w0 (logior (logand w0 (lognot #x1C0)) (ash (logand mode 7) 6))) 0))
  ("sceGxmTextureSetVAddrModeSafe" (mode) (progn (setq w0 (logior (logand w0 (lognot #x38)) (ash (logand mode 7) 3))) 0))
  ("sceGxmTextureSetLodBias" (to)
   (cond ((> to 63) +gxm-invalid-value+) ((= (gxm-tex-type w1) +tex-linear-strided+) +gxm-unsupported+)
         (t (setq w0 (logior (logand w0 (lognot #x7E00000)) (ash to 21))) 0)))
  ("sceGxmTextureSetData" (data) (progn (setq w2 (logior (logand w2 3) (logand data #xFFFFFFFC))) 0))
  ("sceGxmTextureSetPalette" (palette)
   (if (/= (logand palette #x3F) 0) +gxm-invalid-alignment+
       (progn (setq w3 (logior (logand w3 (lognot #x3FFFFFF)) (ash palette -6))) 0)))
  ("sceGxmTextureSetWidth" (size)
   (cond ((or (= size 0) (> size 4096)) +gxm-invalid-value+)
         ((= (gxm-tex-pow2-p w1) 1)
          (if (/= (logand size (- size 1)) 0) +gxm-invalid-value+
              (progn (setq w1 (logior (logand w1 (lognot #xF0000)) (ash (isa.gxm::gxm-log2 size) 16))) 0)))
         (t (setq w1 (logior (logand w1 (lognot #xFFF000)) (ash (- size 1) 12))) 0)))
  ("sceGxmTextureSetHeight" (size)
   (cond ((or (= size 0) (> size 4096)) +gxm-invalid-value+)
         ((= (gxm-tex-pow2-p w1) 1)
          (if (/= (logand size (- size 1)) 0) +gxm-invalid-value+
              (progn (setq w1 (logior (logand w1 (lognot #xF)) (isa.gxm::gxm-log2 size))) 0)))
         (t (setq w1 (logior (logand w1 (lognot #xFFF)) (- size 1))) 0))))

;; SceGxmTextureGammaMode (0, R #x08000000, GR #x18000000) kept in W0 bits 27..28
(defvhle "sceGxmTextureSetGammaMode" :ret :u32 :args ()
  (let ((address (gr 0)) (mode (gr 1)))
    (with-texture (w0 w1 w2 w3) address
      (setq w0 (logior (logand w0 (lognot #x18000000)) (logand mode #x18000000)))
      0)))
(defvhle "sceGxmTextureGetGammaMode" :ret :u32 :args () (logand (mem-read 32 (gr 0) :le) #x18000000))
(defvhle "sceGxmTextureGetData" :ret :u32 :args ((address :u32)) (tex-get address (gxm-tex-data w2)))
(defvhle "sceGxmTextureGetFormat" :ret :u32 :args ((address :u32)) (tex-get address (gxm-tex-format w0 w1 w3)))
(defvhle "sceGxmTextureGetWidth" :ret :u32 :args ((address :u32)) (tex-get address (gxm-tex-width w1)))
(defvhle "sceGxmTextureGetHeight" :ret :u32 :args ((address :u32)) (tex-get address (gxm-tex-height w1)))
(defvhle "sceGxmTextureGetType" :ret :u32 :args ((i :addr)) (logand (mem-read 32 (+ i 4) :le) #xE0000000))
(defvhle "sceGxmTextureGetMipmapCount" :ret :u32 :args ((address :u32)) (tex-get address (gxm-tex-levels w0 w1)))
(defvhle "sceGxmTextureGetStride" :ret :u32 :args ((address :u32))
  (tex-get address (if (= (gxm-tex-type w1) +tex-linear-strided+) (gxm-tex-stride w0) 0)))
(defvhle "sceGxmTextureGetMinFilter" :ret :u32 :args ((address :u32))
  (tex-get address (if (= (gxm-tex-type w1) +tex-linear-strided+) (gxm-tex-mag-filter w0) (gxm-tex-min-filter w0))))
(defvhle "sceGxmTextureGetMagFilter" :ret :u32 :args ((address :u32)) (tex-get address (gxm-tex-mag-filter w0)))
(defvhle "sceGxmTextureGetPalette" :ret :u32 :args ((address :u32))
  (tex-get address (if (or (= (gxm-texture-class (gxm-tex-format w0 w1 w3)) +gxm-class-palette4+)
                           (= (gxm-texture-class (gxm-tex-format w0 w1 w3)) +gxm-class-palette8+))
                       (gxm-tex-palette w3) 0)))
