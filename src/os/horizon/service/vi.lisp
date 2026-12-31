;;;; vi.lisp - vi:u, vi:s and vi:m: the display, and the binder driver of each layer's buffer queue (nvflinger).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/vi.c and vi.h ([SCARLETNX]),
;;;; which are ported from Eden (src/core/hle/service/vi/
;;;; application_display_service.cpp, system_display_service.cpp,
;;;; vi_types.h, vi_results.h, src/core/hle/service/nvnflinger/parcel.h,
;;;; buffer_queue_producer.cpp, graphic_buffer_producer.h,
;;;; hos_binder_driver.cpp, window.h, ui/graphic_buffer.h, ui/fence.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; SPDX-FileCopyrightText: Copyright 2021 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2010 The Android Open Source Project
;;;; The NvGraphicBuffer's planes as libnx's nvidia/graphic_buffer.h lays
;;;; them out (ISC).
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's vi.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * The root services: vi:u, vi:s and vi:m each give the same
;;;;     IApplicationDisplayService. It gives the binder driver
;;;;     (IHOSBinderDriver: GetRelayService, GetIndirectDisplayTransaction-
;;;;     Service), ISystemDisplayService and IManagerDisplayService.
;;;;   * The display: one, "Default" (ListDisplays: one layer at most,
;;;;     1920x1080); OpenDisplay knows the names Switchbrew lists, each its
;;;;     own id. Its resolution is 1280x720, docked or not; its mode
;;;;     1920x1080 docked (am's *AM-DOCKED*), else 1280x720, at 60 Hz.
;;;;   * The layers: VI-LAYERS of them. OpenLayer and CreateStrayLayer open
;;;;     the layer of an id in the first free place (the binder id is the
;;;;     place + 1), and write its native window: a parcel with one
;;;;     flattened binder (magic 2, process 1, the binder id, "dispdrv").
;;;;     CloseLayer and DestroyStrayLayer free the place: the queue goes, a
;;;;     frame that waits for its fences is dropped, and a DEQUEUE that
;;;;     waits answers NO_INIT. Stray and managed layers count from
;;;;     0x10000.
;;;;   * The buffer queue (Android's IGraphicBufferProducer, through
;;;;     TransactParcel and TransactParcelAuto): the program gives its own
;;;;     buffers (SET_PREALLOCATED_BUFFER), each a flattened NvGraphicBuffer
;;;;     kept as it came. DEQUEUE hands out the oldest free slot that has a
;;;;     buffer, with no fence. QUEUE keeps the frame's crop, transform,
;;;;     swap interval and fences. A queued frame is done when its fences
;;;;     are reached (src/isa/sm53's syncpoints): then it is free again,
;;;;     and the layer's event (GetNativeHandle) is signaled.
;;;;   * The vsync event, signaled at 60 Hz of the virtual clock
;;;;     (services-tick).
;;;;
;;;; Where xspe differs from ScarletNX (the questions of the PR):
;;;;
;;;;   * A frame of the buffer queue is not shown yet: a frame of the first
;;;;     layer is counted as shown (*VI-SHOWN*, said once); then its slot
;;;;     is free, as in ScarletNX after the show. *VI-SHOWN* is the
;;;;     machine's frame count (nx's and ounce's main.lisp), as ScarletNX's
;;;;     g_frames counts each frame shown (present.c). A frame that NVN's
;;;;     QueuePresentTexture gives (VI-SHOW-GPU, src/sys/nx/nvn/window.lisp)
;;;;     is shown: the presenter's image of the colour target at its GPU
;;;;     address (MX-SHOW, src/sys/nx/gpudraw.lisp), as ScarletNX's present
;;;;     goes to its renderer and not through the binder.
;;;;   * A DEQUEUE with every buffer in use parks its request in the kernel
;;;;     (request-park), in mle and in hle, for one vsync at most, and comes
;;;;     again: when a frame comes free, or when the vsync passes. ScarletNX
;;;;     blocks the thread on a condition variable, in one-second steps.
;;;;   * No pace: ScarletNX makes a DEQUEUE of the shown layer wait for the
;;;;     vsync that its swap interval asks (present_pace). Here a frame is
;;;;     free as soon as its fences are reached.
;;;;
;;;; Results: Switchbrew "Error codes", module 114.

(in-package :os.horizon.service)

(defconstant rc-vi-operation-failed #x272)         ; 114-1 OperationFailed
(defconstant rc-vi-not-found #xE72)                ; 114-7 NotFound

;; android::status_t
(defconstant bq-ok 0)
(defconstant bq-needs-realloc 1)
(defconstant bq-no-init #xFFFFFFED)                ; -19
(defconstant bq-bad-value #xFFFFFFEA)              ; -22

;; IGraphicBufferProducer's transactions
(defconstant bq-request-buffer 1)
(defconstant bq-set-buffer-count 2)
(defconstant bq-dequeue-buffer 3)
(defconstant bq-queue-buffer 7)
(defconstant bq-cancel-buffer 8)
(defconstant bq-query 9)
(defconstant bq-connect 10)
(defconstant bq-disconnect 11)
(defconstant bq-set-preallocated-buffer 14)

(defconstant vi-layers 8)
(defconstant vi-slots 64)                          ; BufferQueueDefs::NUM_BUFFER_SLOTS
(defconstant vi-gbuf #x16C)                        ; the flattened NvGraphicBuffer
(defconstant vi-qbi 84)                            ; QueueBufferInput
;; a parcel: its header, then the data; a request's data begins with the interface's token
(deflayout parcel-head 16 (data-bytes 0) (data-at 4) (object-bytes 8) (object-at 12))
(defclient-string bq-interface "android.gui.IGraphicBufferProducer")
(defconstant parcel-strict-mode #x100)
;; NvGraphicBuffer (libnx's nvidia/graphic_buffer.h): the fields that a frame is shown by. STRIDE is in pixels, PITCH
;; in bytes. A console's program writes more of them, which are not declared here
(deflayout nv-gbuf 364 (width 4) (height 8) (stride #x0C) (format #x10) (nvmap-id #x2C) (layout #x6C) (pitch #x70)
  (offset #x78) (block-height-log2 #x80))
(defconstant nv-gbuf-rgba8888 1)                   ; FORMAT's
(defconstant nv-gbuf-pitch-linear 1)               ; LAYOUT's
;; QueueBufferInput: CROP is left, top, right and bottom; then up to four fences of (id, value)
(deflayout bq-qbi-head 84 (crop 12) (transform 32) (swap 44) (fence-count 48) (fences 52))
(defconstant vi-fence 36)                          ; android::Fence: a count and four NvFences
(defconstant vi-width 1280)
(defconstant vi-height 720)
(defconstant vi-stray-id #x10000)                  ; vi's own layer ids, apart from am's managed ones
(defconstant vi-shown 0)                           ; the layer the display shows: the first
(defconstant vi-period 16667)                      ; microseconds from one vsync to the next, 60 Hz
(defconstant vi-interval-min -3)
(defconstant vi-park-tag 2)                        ; the top byte of a parked DEQUEUE's word (nvdrv's is 1)
(defconstant vi-refresh-60 #x42700000)             ; 60.0f
;; the native window that OpenLayer and CreateStrayLayer write, a parcel with one flattened binder: its bytes, and
;; where the binder's id stands (a kit that shows its picture reads it, tools/ctil/resolute/horizon/disphz.c)
(defconstant vi-window-bytes #x3C)
(defconstant vi-window-binder-at #x18)

(defconstant slot-free 0)
(defconstant slot-dequeued 1)
(defconstant slot-queued 2)

(defconstant vi-ev-vsync +ev-vi+)
(defconstant vi-ev-mode-changed (+ +ev-vi+ 1))
(defconstant vi-ev-hotplug (+ +ev-vi+ 2))
(defconstant vi-ev-layer (+ +ev-vi+ 3))            ; a layer's buffer queue: the event of place L is this + L

(declaim (type (simple-array (unsigned-byte 64) (8)) *vi-layer-id*)
         (type (simple-array (unsigned-byte 32) (8)) *vi-lwidth* *vi-lheight* *vi-lformat* *vi-maxbuf*
               *vi-interval* *vi-gen* *vi-weak-ref* *vi-strong-ref*)
         (type (simple-array (unsigned-byte 8) (8)) *vi-connected* *vi-ev-made*)
         (type (simple-array (unsigned-byte 8) (512)) *vi-state* *vi-has-buf* *vi-nfences*)
         (type (simple-array (unsigned-byte 64) (512)) *vi-freed*)
         (type (simple-array (unsigned-byte 32) (512)) *vi-transform*)
         (type (simple-array (unsigned-byte 32) (2048)) *vi-crop* *vi-fence-id* *vi-fence-val*)
         (type (simple-array (unsigned-byte 8) (186880)) *vi-gbuf*)
         (type (simple-array (unsigned-byte 8) (512)) *vi-out*)
         (type (unsigned-byte 64) *vi-next-stray* *vi-frees* *vi-shown* *vi-dropped* *vi-last-vsync*
               *vi-vsync-base* *vi-vsync-seq* *vi-vsync-hz*
               *vi-in* *vi-parks* *vi-underscan* *vi-indirect-layer*)
         (type (unsigned-byte 32) *vi-in-size* *vi-in-pos* *vi-out-n* *vi-layer-scaling* *vi-layer-z*
               *vi-content-type* *vi-rgb-range* *vi-cmu-mode* *vi-contrast* *vi-gamma* *vi-cmu-luma*)
         (type (unsigned-byte 8) *vi-display-enabled* *vi-layer-visible* *vi-tv-mode*))
(defparameter *vi-layer-id* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)) ; 0: unused
(defparameter *vi-lwidth* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-lheight* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-lformat* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-maxbuf* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-interval* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 1)) ; its bits
(defparameter *vi-gen* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-connected* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-ev-made* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-weak-ref* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-strong-ref* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
;; the slots: layer L's slot S is (+ (* L 64) S)
(defparameter *vi-state* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-has-buf* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-nfences* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-freed* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *vi-transform* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-crop* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-fence-id* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-fence-val* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-gbuf* (make-array 186880 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-out* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-out-n* 0)
(defparameter *vi-in* 0)                           ; the request's parcel: its guest address,
(defparameter *vi-in-size* 0)                      ; its size,
(defparameter *vi-in-pos* 0)                       ; and the place read next
(defparameter *vi-next-stray* 0)
(defparameter *vi-frees* 0)
(defparameter *vi-shown* 0)                        ; the frames of the shown layer: the machine's frames
(declaim (type (unsigned-byte 64) *vi-slice-start*))
(defparameter *vi-slice-start* 0)                  ; *VI-SHOWN* at the start of the current host slice
(defparameter *vi-dropped* 0)                      ; frames of a layer that closed before their fences
(defparameter *vi-last-vsync* 0)
(defparameter *vi-vsync-base* 0)                   ; anchor virtual us for exact rational vsync deadlines
(defparameter *vi-vsync-seq* 0)                    ; vsync tick count since *vi-vsync-base*
(defparameter *vi-vsync-hz* 60)                    ; active vsync rate (Hz) for *vi-vsync-base*/*vi-vsync-seq*
(defparameter *vi-parks* 0)                        ; DEQUEUEs parked for a buffer
(defparameter *vi-display-enabled* 1)
(defparameter *vi-tv-mode* 1)                      ; last observed *am-docked* for mode/hotplug events
(defparameter *vi-layer-scaling* 0)
(defparameter *vi-layer-visible* 1)
(defparameter *vi-layer-z* 0)
(defparameter *vi-underscan* 0)
(defparameter *vi-content-type* 0)
(defparameter *vi-rgb-range* 0)
(defparameter *vi-cmu-mode* 0)
(defparameter *vi-contrast* #x3F800000)            ; 1.0f
(defparameter *vi-gamma* #x3F800000)               ; 1.0f
(defparameter *vi-cmu-luma* #x3F800000)            ; 1.0f
(defparameter *vi-indirect-layer* 0)

(defmacro vi-slot (l s) `(+ (* ,l vi-slots) ,s))

;;; ---- the layers ----------------------------------------------------------------------------------

(defun vi-layer-open (layer-id first)
  "the layer of LAYER-ID, made on its first open in the first free place from FIRST on -> its binder id, 0: none"
  (declare (type (unsigned-byte 64) layer-id) (type (unsigned-byte 32) first))
  (let ((free vi-layers) (found 0))
    (declare (type (unsigned-byte 32) free found))
    (dotimes (i vi-layers)
      (when (and (= found 0) (= (aref *vi-layer-id* i) layer-id)) (setq found (+ i 1)))
      (when (and (= (aref *vi-layer-id* i) 0) (= free vi-layers) (>= i first)) (setq free i)))
    (cond ((/= found 0) found)
          ((= free vi-layers) 0)
          (t (when (= (aref *vi-ev-made* free) 0)
               (setf (aref *vi-ev-made* free) 1)
               (event-signal (+ vi-ev-layer free)))
             (setf (aref *vi-interval* free) 1 (aref *vi-layer-id* free) layer-id
                   (aref *vi-lwidth* free) vi-width (aref *vi-lheight* free) vi-height
                   (aref *vi-lformat* free) 1                 ; RGBA8888
                   (aref *vi-maxbuf* free) 2                  ; SetBufferCount's answer for a window that never asks
                   (aref *vi-weak-ref* free) 0 (aref *vi-strong-ref* free) 1)
             (+ free 1)))))

(defun vi-wake ()
  "each parked DEQUEUE comes again"
  (do-parked-requests (slot w)
    (when (= (ash w -56) vi-park-tag) (request-resume slot)))
  nil)

(defun vi-layer-close (layer-id)
  (declare (type (unsigned-byte 64) layer-id))
  (let ((done 0))
    (declare (type (unsigned-byte 32) done))
    (dotimes (l vi-layers)
      (when (and (= done 0) (/= layer-id 0) (= (aref *vi-layer-id* l) layer-id))
        (setq done 1)
        (dotimes (s vi-slots)
          (when (= (aref *vi-state* (vi-slot l s)) slot-queued) (setq *vi-dropped* (+ *vi-dropped* 1)))
          (setf (aref *vi-state* (vi-slot l s)) slot-free (aref *vi-has-buf* (vi-slot l s)) 0
                (aref *vi-nfences* (vi-slot l s)) 0 (aref *vi-freed* (vi-slot l s)) 0))
        (setf (aref *vi-layer-id* l) 0 (aref *vi-connected* l) 0 (aref *vi-interval* l) 1
              (aref *vi-maxbuf* l) 2 (aref *vi-gen* l) (wrap 32 (+ (aref *vi-gen* l) 1))
              (aref *vi-weak-ref* l) 0 (aref *vi-strong-ref* l) 0)
        (event-signal (+ vi-ev-layer l))       ; as when a buffer comes free: a waiter finds the queue gone
        (vi-wake)))
    (when (and (= done 0) (ipc-say-once #x56490001))
      (ipc-say 1 "vi: closing layer " (hex layer-id 8) ", which is not open"))
    nil))

(defun vi-offscreen-layer-open (layer-id)
  "open an offscreen layer for grc (never in place VI-SHOWN) -> binder id, or 0 when full"
  (declare (type (unsigned-byte 64) layer-id))
  (vi-layer-open layer-id (+ vi-shown 1)))

(defun vi-offscreen-layer-close (layer-id)
  "close an offscreen layer opened by grc"
  (declare (type (unsigned-byte 64) layer-id))
  (vi-layer-close layer-id)
  nil)

(defun vi-create-stray-layer (native-window native-window-size)
  "allocate a stray layer id, open it, and write its native window -> (values layer-id rc)"
  (declare (type (unsigned-byte 64) native-window native-window-size))
  (let* ((id (+ vi-stray-id *vi-next-stray*))
         (rc (progn (setq *vi-next-stray* (+ *vi-next-stray* 1))
                    (vi-native-window native-window native-window-size (vi-layer-open id vi-shown)))))
    (declare (type (unsigned-byte 64) id) (type (unsigned-byte 32) rc))
    (values id rc)))

(defun vi-binder (binder-id)
  "the place of binder BINDER-ID (signed) -> it, or VI-LAYERS when no open layer has it"
  (declare (type (signed-byte 64) binder-id))
  (if (and (>= binder-id 1) (<= binder-id vi-layers) (/= (aref *vi-layer-id* (- binder-id 1)) 0))
      (- binder-id 1)
      vi-layers))

(defun vi-native-window (out size binder)
  "the native window of BINDER into the buffer OUT of SIZE bytes -> the result; its size is always 0x3C"
  (declare (type (unsigned-byte 64) out size) (type (unsigned-byte 32) binder))
  (cond ((= binder 0) rc-vi-operation-failed)
        ((or (= out 0) (< size vi-window-bytes))
         (when (ipc-say-once #x56490002)
           (ipc-say 1 "vi: the native window's buffer has " (hex size 4) " bytes, 0x3C are needed"))
         rc-ok)
        (t (dotimes (i (min size #x100)) (ww8 (+ out i) 0))
           (ww32 out #x28) (ww32 (+ out 4) #x10) (ww32 (+ out 8) 4) (ww32 (+ out 12) #x38)
           (ww32 (+ out #x10) 2) (ww32 (+ out #x14) 1) (ww64 (+ out vi-window-binder-at) binder)
           (ww64 (+ out #x28) #x0076726470736964)           ; "dispdrv"
           rc-ok)))

;;; ---- parcels ---------------------------------------------------------------------------------------

(defun parcel-open (at size)
  "the request's parcel at AT of SIZE bytes: past its header and its interface token"
  (declare (type (unsigned-byte 64) at size))
  (let ((n (if (= at 0) 0 (min size #x10000))))
    (declare (type (unsigned-byte 32) n))
    (setq *vi-in* at *vi-in-size* n *vi-out-n* 0)
    (let ((off (if (>= n parcel-head-bytes) (wr32 (+ at parcel-head-data-at-at)) 0)))
      (declare (type (unsigned-byte 32) off))
      (setq *vi-in-pos* (min off n))
      (when (<= (+ *vi-in-pos* 8) n)
        (let ((len (wr32 (+ at *vi-in-pos* 4))))
          (declare (type (unsigned-byte 32) len))
          (setq *vi-in-pos* (+ *vi-in-pos* 8))
          (when (< len n) (setq *vi-in-pos* (+ *vi-in-pos* (logand (+ (* (+ len 1) 2) 3) (lognot 3)))))
          (when (> *vi-in-pos* n) (setq *vi-in-pos* n)))))
    nil))

(defun parcel-u32 ()
  "the next word (0 past the end), then on to a multiple of 4"
  (let ((v (if (<= (+ *vi-in-pos* 4) *vi-in-size*) (wr32 (+ *vi-in* *vi-in-pos*)) 0)))
    (declare (type (unsigned-byte 32) v))
    (setq *vi-in-pos* (+ *vi-in-pos* 4))
    v))

(defun parcel-skip (n)
  "N bytes, then on to a multiple of 4 -> the guest address of the first, or 0 when they run past the end"
  (declare (type (unsigned-byte 32) n))
  (if (and (<= *vi-in-pos* *vi-in-size*) (<= n (- *vi-in-size* *vi-in-pos*)))
      (let ((a (+ *vi-in* *vi-in-pos*)))
        (declare (type (unsigned-byte 64) a))
        (setq *vi-in-pos* (min *vi-in-size* (logand (+ *vi-in-pos* n 3) (lognot 3))))
        a)
      (progn (setq *vi-in-pos* *vi-in-size*) 0)))

(defun parcel-w8 (v)
  (declare (type (unsigned-byte 32) v))
  (when (< *vi-out-n* 512) (setf (aref *vi-out* *vi-out-n*) (logand v #xFF)) (setq *vi-out-n* (+ *vi-out-n* 1)))
  nil)

(defun parcel-w32 (v)
  (declare (type (unsigned-byte 32) v))
  (when (<= (+ *vi-out-n* 4) 512) (dotimes (i 4) (parcel-w8 (ldb (byte 8 (* 8 i)) v))))
  nil)

(defun parcel-reply (at size)
  "the reply parcel into the buffer AT of SIZE bytes: a header, the data, no objects"
  (declare (type (unsigned-byte 64) at size))
  (let ((n (+ parcel-head-bytes *vi-out-n*)))
    (declare (type (unsigned-byte 32) n))
    (if (or (= at 0) (> n size))
        (when (ipc-say-once #x56490003)
          (ipc-say 1 "vi: a binder reply of " (hex n 4) " bytes does not fit the program's " (hex size 4)))
        (progn (ww32 (+ at parcel-head-data-bytes-at) *vi-out-n*) (ww32 (+ at parcel-head-data-at-at) parcel-head-bytes)
               (ww32 (+ at parcel-head-object-bytes-at) 0) (ww32 (+ at parcel-head-object-at-at) n)
               (dotimes (i *vi-out-n*) (ww8 (+ at parcel-head-bytes i) (aref *vi-out* i)))))
    nil))

;; a flattened object: present, its size as Flattenable's length and fd count, then its bytes
(defun parcel-flat-gbuf (k)
  "slot K's NvGraphicBuffer, flattened"
  (declare (type (unsigned-byte 32) k))
  (parcel-w32 1) (parcel-w32 vi-gbuf) (parcel-w32 0)
  (dotimes (i vi-gbuf) (parcel-w8 (aref *vi-gbuf* (+ (* k vi-gbuf) i))))
  nil)

(defun parcel-flat-no-fence ()
  "a fence with no NvFence: the count 0, then four of id -1 and value -1"
  (parcel-w32 1) (parcel-w32 vi-fence) (parcel-w32 0)
  (parcel-w32 0)
  (dotimes (i 8) (parcel-w32 #xFFFFFFFF))
  nil)

(defun gb32 (k off)
  "the word at OFF of slot K's NvGraphicBuffer"
  (declare (type (unsigned-byte 32) k off))
  (let ((b (+ (* k vi-gbuf) off)))
    (logior (aref *vi-gbuf* b) (ash (aref *vi-gbuf* (+ b 1)) 8) (ash (aref *vi-gbuf* (+ b 2)) 16)
            (ash (aref *vi-gbuf* (+ b 3)) 24))))

;;; ---- frames ----------------------------------------------------------------------------------------

(defun vi-slot-free (k)
  "slot K is free again: its layer's event, the parked DEQUEUEs"
  (declare (type (unsigned-byte 32) k))
  (setq *vi-frees* (+ *vi-frees* 1))
  (setf (aref *vi-state* k) slot-free (aref *vi-freed* k) *vi-frees*)
  (event-signal (+ vi-ev-layer (floor k vi-slots)))
  (vi-wake)
  nil)

(defun vi-fences-reached-now-p (k)
  "T when all fences of queued slot K are already reached (never calls nv-gpu-wait-idle)."
  (declare (type (unsigned-byte 32) k))
  (let ((ok t))
    (dotimes (i (aref *vi-nfences* k))
      (unless (maxwell-syncpt-reached-p (aref *vi-fence-id* (+ (* k 4) i)) (aref *vi-fence-val* (+ (* k 4) i)))
        (setq ok nil)))
    ok))

(defun vi-fences-reached-p (k)
  (declare (type (unsigned-byte 32) k))
  (when (> (aref *vi-nfences* k) 0)
    (nv-gpu-wait-idle))
  (vi-fences-reached-now-p k))

(defun vi-count-shown ()
  "a frame of the shown layer counted as shown"
  (setq *vi-shown* (+ *vi-shown* 1))
  (when (sched-host-mode-p)
    (sched-lock-signal thread-max))
  (nvn-lookups-say)                                     ; the NVN lookups' counts at --log 4, one time
  nil)

(defun vi-show-gpu (gva width height &optional (flip-v 0))
  "a frame of the shown layer that the GPU drew at GVA (WIDTH x HEIGHT; 0: none), as NVN's QueuePresentTexture
   queues its window's texture: the presenter's image of the colour target there (MX-SHOW), or black -> 1 when
   the image was found, else 0"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height flip-v))
  (nv-gpu-wait-idle)
  (let* ((pend-before (mx-async-cwb-pending-count))
         (ok (mx-show gva width height flip-v)))
    (declare (type (unsigned-byte 32) pend-before ok))
    (when (/= (mx-async-cwb-pending-count) pend-before)
      (nv-events-check))
    (vi-count-shown)
    ok))

(defun vi-show-gpu-cpu (gva cpu width height pitch layout bhl format bytes &optional (flip-v 0))
  "a present of the window texture the GPU drew at GVA, else the texture's own guest memory at CPU: the
   target MX-SHOW finds, or the pixels NVN copied there (MX-SHOW-BUFFER's CPU surface) -> 1 when shown"
  (declare (type (unsigned-byte 64) gva cpu bytes) (type (unsigned-byte 32) width height pitch layout bhl format flip-v))
  (nv-gpu-wait-idle)
  (let ((ok 0)
        (xfm (if (/= flip-v 0) 2 0)))
    (declare (type (unsigned-byte 32) ok xfm))
    (when (/= gva 0) (setq ok (vi-show-gpu gva width height flip-v)))
    (if (/= ok 0) 1
        (mx-show-buffer cpu width height pitch layout bhl format 0 0 width height xfm bytes))))

(defun vi-show-slot (k &optional (wait-idle t))
  "queued slot K's NvGraphicBuffer resolved through nvmap to MX-SHOW-BUFFER -> 1 when a GPU target or guest frame
   buffer was shown, else 0 (ported from ScarletNX's QueueBuffer and vi_show_buffer, [SCARLETNX])"
  (declare (type (unsigned-byte 32) k))
  (when wait-idle (nv-gpu-wait-idle))
  (let* ((w (gb32 k nv-gbuf-width-at)) (h (gb32 k nv-gbuf-height-at)) (fmt (gb32 k nv-gbuf-format-at))
         (nvmap (gb32 k nv-gbuf-nvmap-id-at))
         (layout (gb32 k nv-gbuf-layout-at)) (pitch (gb32 k nv-gbuf-pitch-at)) (off (gb32 k nv-gbuf-offset-at))
         (bhl (gb32 k nv-gbuf-block-height-log2-at))
         (cpu (nvh-cpu-addr nvmap off))
         (limit (nvh-cpu-limit nvmap off))
         (cpu-bytes (if (and (/= cpu 0) (> limit 0) (vm-mapped cpu limit)) limit 0)))
    (declare (type (unsigned-byte 32) w h fmt nvmap layout pitch off bhl limit cpu-bytes)
             (type (unsigned-byte 64) cpu))
    (when (= pitch 0)
      (let ((stride (gb32 k nv-gbuf-stride-at))
            (bpp (if (and (>= fmt 4) (<= fmt 7) (/= fmt 5)) 2 4)))
        (declare (type (unsigned-byte 32) stride bpp))
        (setq pitch (wrap 32 (* stride bpp)))))
    (mx-show-buffer cpu w h pitch layout bhl fmt
                    (aref *vi-crop* (* k 4)) (aref *vi-crop* (+ (* k 4) 1))
                    (aref *vi-crop* (+ (* k 4) 2)) (aref *vi-crop* (+ (* k 4) 3))
                    (logand (aref *vi-transform* k) 7) cpu-bytes)))

(declaim (type (unsigned-byte 8) *vi-frames-checking*))
(defparameter *vi-frames-checking* 0)

(defun vi-frames-check-ready ()
  "Non-re-entrant check of queued frames whose fences are already reached (never re-enters nv-gpu-wait-idle)."
  (when (and (= *vi-frames-checking* 0) (= *nv-gpu-busy* 0))
    (setq *vi-frames-checking* 1)
    (dotimes (k (* vi-layers vi-slots))
      (when (and (= (aref *vi-state* k) slot-queued) (vi-fences-reached-now-p k))
        (when (= (floor k vi-slots) vi-shown)
          (vi-count-shown)
          (when (and (= (vi-show-slot k nil) 0) (ipc-say-once #x56490004))
            (ipc-say 1 "vi: a frame of " (udec (gb32 k 4)) "x" (udec (gb32 k 8))
                     " is done; nothing shows it yet (the presenter shows no target of this GPU)")))
        (vi-slot-free k)))
    (setq *vi-frames-checking* 0))
  nil)

(defun vi-frames-check ()
  "each queued frame whose fences are reached: shown when its layer is the display's, then free"
  (nv-gpu-wait-idle)
  (vi-frames-check-ready)
  nil)

(defun vi-free-slot (l)
  "the oldest free slot of layer L, those with a buffer first -> the slot; 64: wait for one; 65: none at all"
  (declare (type (unsigned-byte 32) l))
  (let ((best vi-slots) (any vi-slots) (buffers 0))
    (declare (type (unsigned-byte 32) best any buffers))
    (dotimes (s vi-slots)
      (let ((k (vi-slot l s)))
        (when (= (aref *vi-has-buf* k) 1) (setq buffers 1))
        (when (= (aref *vi-state* k) slot-free)
          (if (= (aref *vi-has-buf* k) 1)
              (when (or (= best vi-slots) (< (aref *vi-freed* k) (aref *vi-freed* (vi-slot l best)))) (setq best s))
              (when (= any vi-slots) (setq any s))))))
    (cond ((/= best vi-slots) best)
          ((= buffers 1) vi-slots)                  ; the program's buffers are all in use: wait for one
          ((/= any vi-slots) any)
          (t (+ vi-slots 1)))))

(defun vi-queue (l s q)
  "QUEUE of slot S of layer L, its QueueBufferInput at Q (0: too short): its crop, transform, interval, fences"
  (declare (type (unsigned-byte 32) l s) (type (unsigned-byte 64) q))
  (let ((k (vi-slot l s)) (swap 1) (pending 0))
    (declare (type (unsigned-byte 32) k pending) (type (signed-byte 64) swap))
    (setf (aref *vi-transform* k) 0 (aref *vi-nfences* k) 0)
    (dotimes (i 4) (setf (aref *vi-crop* (+ (* k 4) i)) 0))
    (when (/= q 0)
      (dotimes (i 4) (setf (aref *vi-crop* (+ (* k 4) i)) (wr32 (+ q bq-qbi-head-crop-at (* 4 i)))))
      (setf (aref *vi-transform* k) (wr32 (+ q bq-qbi-head-transform-at)))
      (let ((w (wr32 (+ q bq-qbi-head-swap-at)))) (setq swap (if (logbitp 31 w) (- w #x100000000) w)))
      (let ((n 0))
        (declare (type (unsigned-byte 32) n))
        (dotimes (i (min 4 (wr32 (+ q bq-qbi-head-fence-count-at))))
          (let ((id (wr32 (+ q bq-qbi-head-fences-at (* 8 i)))))
            (when (/= id #xFFFFFFFF)
              (setf (aref *vi-fence-id* (+ (* k 4) n)) id (aref *vi-fence-val* (+ (* k 4) n)) (wr32 (+ q bq-qbi-head-fences-at 4 (* 8 i))))
              (setq n (+ n 1)))))
        (setf (aref *vi-nfences* k) n)))
    ;; the SDK's intervals are 0 to 4; less is a frame rate mod's (ScarletNX's vi_queue)
    (setf (aref *vi-interval* l) (wrap 32 (max vi-interval-min (min 4 swap))))
    (setf (aref *vi-state* k) slot-queued)
    (dotimes (i vi-slots) (when (= (aref *vi-state* (vi-slot l i)) slot-queued) (setq pending (+ pending 1))))
    (parcel-w32 (aref *vi-lwidth* l))
    (parcel-w32 (aref *vi-lheight* l))
    (parcel-w32 0)                              ; transform hint
    (parcel-w32 pending)
    nil))

;;; ---- one transaction ---------------------------------------------------------------------------------

(defun vi-query (l what)
  "QUERY's answer -> the value, or #x100000000 for an unknown WHAT"
  (declare (type (unsigned-byte 32) l what))
  (case what
    ((0 6) (aref *vi-lwidth* l))                ; Width, DefaultWidth
    ((1 7) (aref *vi-lheight* l))
    (2 (aref *vi-lformat* l))
    ((3 9 10 11) 0)                             ; MinUndequeuedBuffers, ConsumerRunningBehind, usage bits, sticky
    (12 (aref *vi-maxbuf* l))
    (t #x100000000)))

(defun vi-transact (l code)
  "one transaction on layer L's buffer queue, the parcel open -> the status, or #x100000000: the request parked"
  (declare (type (unsigned-byte 32) l code))
  (let ((status bq-ok))
    (declare (type (unsigned-byte 64) status))
    (case code
      (1                                      ; REQUEST_BUFFER
       (let ((s (parcel-u32)))
         (cond ((>= s vi-slots) (setq status bq-bad-value))
               ((= (aref *vi-has-buf* (vi-slot l s)) 0) (parcel-w32 0))
               (t (parcel-flat-gbuf (vi-slot l s))))))
      (3                                      ; DEQUEUE_BUFFER
       ;; async, width, height, format, usage: the buffers are the program's own, whatever it asks
       (if (nv-gpu-async-worker-p)
           (progn
             (vi-frames-check-ready)
             (if (= (vi-free-slot l) vi-slots)
                 (progn (nv-gpu-wait-idle) (vi-frames-check))
                 (when (or (/= *nv-stage-njobs* 0) (/= *mx-njobs* 0))
                   (nv-gpu-kick))))
           (progn (nv-gpu-run)
                  (vi-frames-check)))
       (let ((s (vi-free-slot l)))
         (declare (type (unsigned-byte 32) s))
         (cond ((= s vi-slots)
                (setq *vi-parks* (+ *vi-parks* 1) status #x100000000)
                (request-park (logior (ash vi-park-tag 56) l) vi-period))
               ((> s vi-slots) (setq status bq-bad-value))
               (t (setf (aref *vi-state* (vi-slot l s)) slot-dequeued)
                  (when (= (aref *vi-has-buf* (vi-slot l s)) 0) (setq status bq-needs-realloc))
                  (parcel-w32 s)
                  (parcel-flat-no-fence)))))      ; the buffer was shown and freed: no fence to wait for
      (7                                      ; QUEUE_BUFFER
       (let ((s (parcel-u32)))
         (parcel-u32) (parcel-u32)              ; the flattened size, and its fd count
         (let ((q (parcel-skip vi-qbi)))
           (if (or (>= s vi-slots) (/= (aref *vi-state* (vi-slot l s)) slot-dequeued)
                   (= (aref *vi-has-buf* (vi-slot l s)) 0))
               (setq status bq-bad-value)
               (progn (vi-queue l s q)
                      (if (nv-gpu-async-worker-p)
                          (if (not (vi-fences-reached-now-p (vi-slot l s)))
                              (nv-gpu-kick)
                              (progn (nv-gpu-wait-idle)
                                     (vi-frames-check)))
                          (progn (nv-gpu-run)
                                 (vi-frames-check))))))))
      (8                                      ; CANCEL_BUFFER
       (let ((s (parcel-u32)))
         (when (and (< s vi-slots) (= (aref *vi-state* (vi-slot l s)) slot-dequeued))
           (vi-slot-free (vi-slot l s)))))
      (9                                      ; QUERY
       (let ((v (vi-query l (parcel-u32))))
         (declare (type (unsigned-byte 64) v))
         (if (= v #x100000000)
             (progn (parcel-w32 0) (setq status bq-bad-value))
             (parcel-w32 v))))
      (10                                      ; CONNECT
       ;; enable listener, api, producer controlled by app: the output's queue size is all that changes
       (setf (aref *vi-connected* l) 1)
       (parcel-w32 (aref *vi-lwidth* l)) (parcel-w32 (aref *vi-lheight* l)) (parcel-w32 0) (parcel-w32 0))
      (11                                      ; DISCONNECT
       (when (= (aref *vi-connected* l) 0) (setq status bq-no-init))
       (setf (aref *vi-connected* l) 0))
      (14                                      ; SET_PREALLOCATED_BUFFER
       (let ((s (parcel-u32)))
         (if (>= s vi-slots)
             (setq status bq-bad-value)
             (let ((k (vi-slot l s)))
               (setf (aref *vi-state* k) slot-free (aref *vi-has-buf* k) 0 (aref *vi-freed* k) 0
                     (aref *vi-nfences* k) 0 (aref *vi-transform* k) 0)
               (dotimes (i vi-gbuf) (setf (aref *vi-gbuf* (+ (* k vi-gbuf) i)) 0))
               (when (/= (parcel-u32) 0)       ; the buffer is there: its flattened size and fd count, then it
                 (let ((v (parcel-u32)))
                   (parcel-u32)
                   (if (or (< v #x84) (> (+ *vi-in-pos* #x84) *vi-in-size*))
                       (when (ipc-say-once #x56490005)
                         (ipc-say 1 "vi: a graphic buffer of " (hex v 4) " bytes, too few: the slot is cleared"))
                       (let* ((avail (if (> *vi-in-size* *vi-in-pos*) (- *vi-in-size* *vi-in-pos*) 0))
                              (n (min v vi-gbuf avail))
                              (a (parcel-skip n)))
                         (declare (type (unsigned-byte 32) avail n) (type (unsigned-byte 64) a))
                         (when (/= a 0)
                           (dotimes (i n) (setf (aref *vi-gbuf* (+ (* k vi-gbuf) i)) (wr8 (+ a i)))))
                         (setf (aref *vi-has-buf* k) 1
                               (aref *vi-lwidth* l) (gb32 k 4) (aref *vi-lheight* l) (gb32 k 8)
                               (aref *vi-lformat* l) (gb32 k #x10))))))
               (event-signal (+ vi-ev-layer l))
               (vi-wake)))))
      (2                                      ; SET_BUFFER_COUNT
       ;; the program's window asks for 2; answering the 64 slots made NVN abort (ScarletNX)
       (let ((v (parcel-u32)))
         (if (> v vi-slots)
             (setq status bq-bad-value)
             (setf (aref *vi-maxbuf* l) (if (= v 0) 2 v)))))
      ((4 5 6 13 17) nil)                       ; detach, attach, allocate, the buffer history: nothing kept
      (t (when (ipc-say-once (+ #x56491000 (logand code #xFF)))
           (ipc-say 1 "vi: binder transaction " (udec code) " is not known: it answers success"))))
    status))

(declaim (type (unsigned-byte 8) *vi-parcel-busy*)
         (type (unsigned-byte 32) *vi-parcel-waiters*)
         (type (simple-array (unsigned-byte 64) (6)) *vi-parcel-wait-mask*))
(defparameter *vi-parcel-busy* 0)
(defparameter *vi-parcel-waiters* 0)
(defparameter *vi-parcel-wait-mask* (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0))

(defun vi-parcel-enter ()
  "Under sched_lock: serialize access to VI parcel scratch buffers across unlocked GPU waits."
  (when (sched-host-mode-p)
    (let ((me (host-sched-self)))
      (declare (type (unsigned-byte 32) me))
      (when (or (/= *vi-parcel-busy* 0)
                (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
        (let ((saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type (unsigned-byte 32) saved-cur) (type (unsigned-byte 8) kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *vi-parcel-waiters* (+ *vi-parcel-waiters* 1))
          (sched-wmask-add *vi-parcel-wait-mask* me)
          (loop while (or (/= *vi-parcel-busy* 0)
                          (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
                do (if (= *sched-world-stop* 1)
                       (sched-park-world-wait me +sched-lc-thread+)
                       (sched-lock-wait me 0 +sched-lc-thread+)))
          (sched-wmask-del *vi-parcel-wait-mask* me)
          (setq *vi-parcel-waiters* (- *vi-parcel-waiters* 1)
                *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (when (= *vi-parcel-waiters* 0) (sched-wmask-wake-all *vi-parcel-wait-mask*)))))
    (setq *vi-parcel-busy* 1))
  nil)

(defun vi-parcel-leave ()
  "Under sched_lock: release VI parcel scratch serialization."
  (when (sched-host-mode-p)
    (setq *vi-parcel-busy* 0)
    (sched-wmask-wake-all *vi-parcel-wait-mask*))
  nil)

(defun vi-binder-call (binder-id code parcel parcel-size reply reply-size)
  (declare (type (signed-byte 64) binder-id) (type (unsigned-byte 32) code)
           (type (unsigned-byte 64) parcel parcel-size reply reply-size))
  (if (< parcel-size 16)
      rc-vi-operation-failed                     ; not even a parcel's header
      (progn
        (vi-parcel-enter)
        (let ((l (vi-binder binder-id))
              (res rc-vi-not-found))
          (declare (type (unsigned-byte 32) l res))
          (when (< l vi-layers)
            (parcel-open parcel parcel-size)
            (let ((status (vi-transact l code)))
              (declare (type (unsigned-byte 64) status))
              (when (/= status #x100000000)
                (parcel-w32 (logand status #xFFFFFFFF))
                (parcel-reply reply reply-size))
              (setq res rc-ok)))
          (vi-parcel-leave)
          res))))

;;; ---- the services ----------------------------------------------------------------------------------

;; an object of IFACE out into VAR -> the result
(defmacro vi-give (var iface)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max) rc-out-of-handles (progn (setq ,var (+ ,o 1)) rc-ok)))))

;; a handle to vi's event E into VAR -> the result
(defmacro vi-event (var e)
  `(progn (setq ,var (event-new-handle ,e)) (if (= ,var 0) rc-out-of-handles rc-ok)))

;; a new event handle into VAR -> the result
(defmacro vi-new-event (var signaled)
  `(progn (setq ,var (event-give ,signaled)) (if (= ,var 0) rc-out-of-handles rc-ok)))

(defipc-command "nn::visrv::sf::IApplicationRootService" 0 "GetDisplayServiceWithWorkaround"
  :args ((policy u32))
  :out-objects ((service "nn::visrv::sf::IApplicationDisplayService"))
  (vi-give service "nn::visrv::sf::IApplicationDisplayService"))

(defipc-command "nn::visrv::sf::IApplicationRootService" 1 "GetDisplayService"
  :args ((policy u32))
  :out-objects ((service "nn::visrv::sf::IApplicationDisplayService"))
  (vi-give service "nn::visrv::sf::IApplicationDisplayService"))

(defipc-command "nn::visrv::sf::ISystemRootService" 1 "GetDisplayService"
  :args ((policy u32))
  :out-objects ((service "nn::visrv::sf::IApplicationDisplayService"))
  (vi-give service "nn::visrv::sf::IApplicationDisplayService"))

(defipc-command "nn::visrv::sf::ISystemRootService" 3 "GetDisplayServiceWithProxyNameExchange"
  :args ((proxy-name "nn::vi::ProxyName") (policy u32))
  :out-objects ((service "nn::visrv::sf::IApplicationDisplayService"))
  (vi-give service "nn::visrv::sf::IApplicationDisplayService"))

(defipc-command "nn::visrv::sf::IManagerRootService" 2 "GetDisplayService"
  :args ((policy u32))
  :out-objects ((service "nn::visrv::sf::IApplicationDisplayService"))
  (vi-give service "nn::visrv::sf::IApplicationDisplayService"))

(defipc-command "nn::visrv::sf::IManagerRootService" 3 "GetDisplayServiceWithProxyNameExchange"
  :args ((proxy-name "nn::vi::ProxyName") (policy u32))
  :out-objects ((service "nn::visrv::sf::IApplicationDisplayService"))
  (vi-give service "nn::visrv::sf::IApplicationDisplayService"))

(defun vi-name-is (name w n)
  "T when the string at NAME is the N bytes of W (little-endian), then its NUL"
  (declare (type (unsigned-byte 64) name w) (type (unsigned-byte 32) n))
  (let ((ok t))
    (dotimes (i n) (unless (= (wr8 (+ name i)) (ldb (byte 8 (* 8 i)) w)) (setq ok nil)))
    (and ok (= (wr8 (+ name n)) 0))))

(defun vi-display-id (name)
  "the display named by the 64 bytes at NAME -> its id (the names Switchbrew lists, in its order), or 5: none"
  (declare (type (unsigned-byte 64) name))
  (cond ((vi-name-is name #x746C7561666544 7) 0)         ; "Default"
        ((vi-name-is name #x6C616E7265747845 8) 1)       ; "External"
        ((vi-name-is name #x64696445 4) 2)               ; "Edid"
        ((vi-name-is name #x6C616E7265746E49 8) 3)       ; "Internal"
        ((vi-name-is name #x6C6C754E 4) 4)               ; "Null"
        (t 5)))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 100 "GetRelayService"
  :out-objects ((service "nns::hosbinder::IHOSBinderDriver"))
  (vi-give service "nns::hosbinder::IHOSBinderDriver"))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 101 "GetSystemDisplayService"
  :out-objects ((service "nn::visrv::sf::ISystemDisplayService"))
  (vi-give service "nn::visrv::sf::ISystemDisplayService"))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 102 "GetManagerDisplayService"
  :out-objects ((service "nn::visrv::sf::IManagerDisplayService"))
  (vi-give service "nn::visrv::sf::IManagerDisplayService"))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 103 "GetIndirectDisplayTransactionService"
  :out-objects ((service "nns::hosbinder::IHOSBinderDriver"))
  (vi-give service "nns::hosbinder::IHOSBinderDriver"))

;; the one display: "Default", one layer, 1920x1080 at most
(defipc-command "nn::visrv::sf::IApplicationDisplayService" 1000 "ListDisplays"
  :buffers ((displays #x6 (bytes #x60)))
  :outs ((count i64))
  (when (and (/= displays 0) (>= displays-size #x60))
    (dotimes (i #x60) (ww8 (+ displays i) 0))
    (ww64 displays #x00746C7561666544)
    (ww8 (+ displays #x40) 1)                  ; has_limited_layers
    (ww64 (+ displays #x48) 1) (ww64 (+ displays #x50) 1920) (ww64 (+ displays #x58) 1080)
    (setq count 1))
  rc-ok)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 1010 "OpenDisplay"
  :args ((name "nn::vi::DisplayName"))
  :outs ((display-id u64))
  (let ((id (vi-display-id name)))
    (if (= id 5) rc-vi-operation-failed (progn (setq display-id id) rc-ok))))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 1011 "OpenDefaultDisplay"
  :outs ((display-id u64))
  (setq display-id 0) rc-ok)

; single-display handler tracks CloseDisplay without closing "Default"
(defipc-command "nn::visrv::sf::IApplicationDisplayService" 1020 "CloseDisplay"
  :args ((display-id u64))
  rc-ok)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 1101 "SetDisplayEnabled"
  :args ((enabled b8) (display-id u64))
  (setq *vi-display-enabled* (if (= enabled 0) 0 1))
  rc-ok)

;; fixed, docked or not, as on the console
(defipc-command "nn::visrv::sf::IApplicationDisplayService" 1102 "GetDisplayResolution"
  :args ((display-id u64))
  :outs ((width i64) (height i64))
  (setq width vi-width height vi-height) rc-ok)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2020 "OpenLayer"
  :args ((display-name "nn::vi::DisplayName") (layer-id u64) (aruid aruid))
  :buffers ((native-window #x6))
  :outs ((native-window-size i64))
  (if (= (vi-display-id display-name) 5)
      rc-vi-operation-failed
      (progn (setq native-window-size #x3C)
             (vi-native-window native-window native-window-bytes (vi-layer-open layer-id vi-shown)))))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2021 "CloseLayer"
  :args ((layer-id u64))
  (vi-layer-close layer-id) rc-ok)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2030 "CreateStrayLayer"
  :args ((layer-flags u32) (display-id u64))
  :buffers ((native-window #x6))
  :outs ((layer-id u64) (native-window-size i64))
  (multiple-value-bind (id rc) (vi-create-stray-layer native-window native-window-bytes)
    (setq layer-id id native-window-size #x3C)
    rc))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2031 "DestroyStrayLayer"
  :args ((layer-id u64))
  (vi-layer-close layer-id) rc-ok)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2101 "SetLayerScalingMode"
  :args ((scaling-mode u32) (layer-id u64))
  (setq *vi-layer-scaling* scaling-mode)
  rc-ok)

;; nn::vi::ScalingMode to the Android one
(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2102 "ConvertScalingMode"
  :args ((mode u32))
  :outs ((converted u64))
  (if (>= mode 5)
      rc-vi-operation-failed
      (progn (setq converted (case mode (0 3) (1 0) (2 1) (3 2) (t 4))) rc-ok)))

;;; UNVERIFIED
(defun vi-indirect-image-map (width height image image-size)
  "validate indirect layer RGBA8888 dimensions, zero-fill IMAGE, and return (values size stride rc)"
  (declare (type (signed-byte 64) width height)
           (type (unsigned-byte 64) image image-size))
  (if (or (<= width 0) (<= height 0) (> width 4096) (> height 4096))
      (values 0 0 rc-vi-operation-failed)
      (let* ((row-stride (* width 4))
             (total-bytes (* row-stride height)))
        (declare (type (unsigned-byte 64) row-stride total-bytes))
        (if (or (= image 0) (< image-size total-bytes))
            (values 0 0 rc-vi-operation-failed)
            (progn
              (let ((i 0))
                (declare (type (unsigned-byte 64) i))
                (loop while (<= (+ i 8) total-bytes)
                      do (ww64 (+ image i) 0)
                         (setq i (+ i 8)))
                (loop while (< i total-bytes)
                      do (ww8 (+ image i) 0)
                         (setq i (+ i 1))))
              (values total-bytes row-stride rc-ok))))))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2450 "GetIndirectLayerImageMap"
  :args ((width i64) (height i64) (consumer-handle u64) (aruid aruid))
  :buffers ((image #x46))
  :outs ((size i64) (stride i64))
  (multiple-value-bind (sz st rc) (vi-indirect-image-map width height image image-size)
    (setq size sz stride st)
    rc))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2451 "GetIndirectLayerImageCropMap"
  :args ((x f32) (y f32) (width f32) (height f32) (image-width i64) (image-height i64) (consumer-handle u64)
         (aruid aruid))
  :buffers ((image #x46))
  :outs ((size i64) (stride i64))
  (multiple-value-bind (sz st rc) (vi-indirect-image-map image-width image-height image image-size)
    (setq size sz stride st)
    rc))

;; the sizes are any 64 bits of the program's: the product keeps its low 64, as the console's unchecked one
(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2460 "GetIndirectLayerImageRequiredMemoryInfo"
  :args ((width i64) (height i64))
  :outs ((size i64) (alignment i64))
  (let* ((bytes (wrap 64 (* (wrap 64 (* (wrap 64 width) (wrap 64 height))) 4)))
         (u (wrap 64 (* (floor (wrap 64 (+ bytes #x1FFFF)) #x20000) #x20000))))
    (declare (type (unsigned-byte 64) bytes u))
    (setq size (if (logbitp 63 u) (- u #x10000000000000000) u) alignment #x1000))
  rc-ok)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 5202 "GetDisplayVsyncEvent"
  :args ((display-id u64))
  :out-handles ((event copy))
  (vi-event event vi-ev-vsync))

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 5203 "GetDisplayVsyncEventForDebug"
  :args ((display-id u64))
  :out-handles ((event copy))
  (vi-event event vi-ev-vsync))

(defipc-command "nn::visrv::sf::ISystemDisplayService" 1200 "GetZOrderCountMin"
  :args ((display-id u64))
  :outs ((count i64))
  (setq count 1) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 1202 "GetZOrderCountMax"
  :args ((display-id u64))
  :outs ((count i64))
  (setq count 255) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 1203 "GetDisplayLogicalResolution"
  :args ((display-id u64))
  :outs ((width i32) (height i32))
  (setq width 1920 height 1080) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3200 "GetDisplayMode"
  :args ((display-id u64))
  :outs ((mode "nn::vi::DisplayModeInfo"))
  (out-put mode 4 (if (= *am-docked* 1) 1920 vi-width))
  (out-put (+ mode 4) 4 (if (= *am-docked* 1) 1080 vi-height))
  (out-put (+ mode 8) 4 vi-refresh-60)
  (out-put (+ mode 12) 4 0)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 1204 "SetDisplayMagnification"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2201 "SetLayerPosition"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2203 "SetLayerSize"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

;; UNVERIFIED: promoted ISystemDisplayService layer commands from stubs/visrv.lisp
(defipc-command "nn::visrv::sf::ISystemDisplayService" 2210 "SetLayerPositionAndSize"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2312 "CreateStrayLayer"
  :args ((layer-flags u32) (display-id u64))
  :buffers ((native-window #x6))
  :outs ((layer-id u64) (native-window-size i64))
  (multiple-value-bind (id rc) (vi-create-stray-layer native-window native-window-bytes)
    (setq layer-id id native-window-size #x3C)
    rc))

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2204 "GetLayerZ"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *vi-layer-z*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2205 "SetLayerZ"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-layer-z* (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2207 "SetLayerVisibility"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-layer-visible* (if (= (wr8 (+ in-raw 8)) 0) 0 1))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2209 "SetLayerAlpha"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2400 "OpenIndirectLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unsorted t
  (let* ((id (+ vi-stray-id *vi-next-stray*))
         (binder (progn (setq *vi-next-stray* (+ *vi-next-stray* 1) *vi-indirect-layer* id)
                        (vi-offscreen-layer-open id))))
    (declare (type (unsigned-byte 64) id) (type (unsigned-byte 32) binder))
    (if (= binder 0)
        rc-vi-operation-failed
        (progn (out-put out-raw 8 #x3C)
               (vi-native-window buf0 buf0-size binder)))))

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2401 "CloseIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  (vi-offscreen-layer-close (wr64 in-raw))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2402 "FlipIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3000 "ListDisplayModes"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (let ((n (if (= buf0 0) 0 (min 2 (floor buf0-size 16)))))
    (declare (type (unsigned-byte 32) n))
    (when (>= n 1)
      (ww32 buf0 1920) (ww32 (+ buf0 4) 1080) (ww32 (+ buf0 8) vi-refresh-60) (ww32 (+ buf0 12) 0))
    (when (>= n 2)
      (ww32 (+ buf0 16) vi-width) (ww32 (+ buf0 20) vi-height)
      (ww32 (+ buf0 24) vi-refresh-60) (ww32 (+ buf0 28) 0))
    (out-put out-raw 8 n))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3201 "SetDisplayMode"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3202 "GetDisplayUnderscan"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *vi-underscan*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3203 "SetDisplayUnderscan"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-underscan* (wr64 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3204 "GetDisplayContentType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *vi-content-type*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3205 "SetDisplayContentType"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-content-type* (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3206 "GetDisplayRgbRange"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *vi-rgb-range*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3207 "SetDisplayRgbRange"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-rgb-range* (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3208 "GetDisplayCmuMode"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *vi-cmu-mode*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3209 "SetDisplayCmuMode"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-cmu-mode* (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3210 "GetDisplayContrastRatio"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *vi-contrast*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3211 "SetDisplayContrastRatio"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-contrast* (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3214 "GetDisplayGamma"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *vi-gamma*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3215 "SetDisplayGamma"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-gamma* (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3216 "GetDisplayCmuLuma"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *vi-cmu-luma*)
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3217 "SetDisplayCmuLuma"
  :args ((in-raw (bytes #x10 8)))
  (setq *vi-cmu-luma* (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8256 "GetSharedFrameBufferAcquirableEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (vi-new-event out-handle0 1))

(defipc-command "nn::visrv::sf::ISystemDisplayService" 9000 "GetDp2hdmiController"
  :out-objects ((out-obj0 "nn::dp2hdmi::detail::IDp2hdmiController"))
  (vi-give out-obj0 "nn::dp2hdmi::detail::IDp2hdmiController"))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 1102 "GetDisplayResolution"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 vi-width)
  (out-put (+ out-raw 8) 8 vi-height)
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2010 "CreateManagedLayer"
  :args ((layer-flags u32) (display-id u64) (aruid "nn::applet::AppletResourceUserId"))
  :outs ((layer-id u64))
  (setq layer-id (+ vi-stray-id *vi-next-stray*) *vi-next-stray* (+ *vi-next-stray* 1))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2011 "DestroyManagedLayer"
  :args ((in-raw (bytes #x8 8)))
  (vi-layer-close (wr64 in-raw))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2012 "CreateStrayLayer"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (multiple-value-bind (id rc) (vi-create-stray-layer buf0 buf0-size)
    (out-put out-raw 8 id)
    (out-put (+ out-raw 8) 8 #x3C)
    rc))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2300 "AcquireLayerTexturePresentingEvent"
  :args ((layer-id u64))
  :out-handles ((event copy))
  (vi-new-event event 0))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2301 "ReleaseLayerTexturePresentingEvent"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2302 "GetDisplayHotplugEvent"
  :args ((display-id u64))
  :out-handles ((event copy))
  (vi-event event vi-ev-hotplug))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2303 "GetDisplayModeChangedEvent"
  :args ((display-id u64))
  :out-handles ((event copy))
  (vi-event event vi-ev-mode-changed))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2402 "GetDisplayHotplugState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1)
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2601 "GetDisplayErrorEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (vi-new-event out-handle0 0))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2701 "GetDisplayFatalErrorEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (vi-new-event out-handle0 0))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4209 "IsDisplayPanelOn"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1)
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6000 "AddToLayerStack"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6001 "RemoveFromLayerStack"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6002 "SetLayerVisibility"
  :args ((visible u8) (layer-id u64))
  (setq *vi-layer-visible* (if (= visible 0) 0 1))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6010 "GetLayerPresentationAllFencesExpiredEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (vi-new-event out-handle0 1))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8220 "GetSharedLayerDetachReadyEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (vi-new-event out-handle0 1))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8221 "GetSharedLowLevelLayerSynchronizedEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (vi-new-event out-handle0 1))

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8222 "CheckSharedLowLevelLayerSynchronized"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 1)
  rc-ok)

;;; ---- Switch 2 applet draw (adraw:a, UNVERIFIED) ---------------------------------------------------

; UNVERIFIED: Ounce adraw:a sessions and ping echoes
(defipc-command "nn::appletdraw::sfif::IAppletRoot" 1 "OpenResourceSession"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::appletdraw::sfif::IResourceSession"))
  (vi-give out-obj0 "nn::appletdraw::sfif::IResourceSession"))

(defipc-command "nn::appletdraw::sfif::IAppletRoot" 2 "OpenAppletSession"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::appletdraw::sfif::IAppletSession"))
  (vi-give out-obj0 "nn::appletdraw::sfif::IAppletSession"))

(defipc-command "nn::appletdraw::sfif::IAppletSession" 1 "Ping"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 (wr64 in-raw))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 2 "GetEvent"
  :out-handles ((out-handle0 copy))
  (vi-new-event out-handle0 0))

(defipc-command "nn::appletdraw::sfif::IResourceSession" 1 "Ping"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 (wr64 in-raw))
  rc-ok)

(defipc-command "nns::hosbinder::IHOSBinderDriver" 0 "TransactParcel"
  :args ((binder-id i32) (code u32) (flags u32))
  :buffers ((parcel #x5) (reply #x6))
  (vi-binder-call binder-id code parcel parcel-size reply reply-size))

;;; UNVERIFIED
(defipc-command "nns::hosbinder::IHOSBinderDriver" 1 "AdjustRefcount"
  :args ((binder-id i32) (add-value i32) (type i32))
  (let ((l (vi-binder binder-id)))
    (declare (type (unsigned-byte 32) l))
    (cond ((= l vi-layers) rc-vi-not-found)
          ((or (= type 0) (= type 1))
           (let* ((arr (if (= type 0) *vi-weak-ref* *vi-strong-ref*))
                  (cur (aref arr l))
                  (next (+ cur add-value)))
             (declare (type (signed-byte 64) next))
             (setf (aref arr l) (if (< next 0) 0 (wrap 32 next))))
           rc-ok)
          (t rc-vi-operation-failed))))

;; the buffer queue's event, signaled when a buffer comes free
(defipc-command "nns::hosbinder::IHOSBinderDriver" 2 "GetNativeHandle"
  :args ((binder-id i32) (type-id u32))
  :out-handles ((event copy))
  (let ((l (vi-binder binder-id)))
    (declare (type (unsigned-byte 32) l))
    (if (= l vi-layers) rc-vi-not-found (vi-event event (+ vi-ev-layer l)))))

(defipc-command "nns::hosbinder::IHOSBinderDriver" 3 "TransactParcelAuto"
  :args ((binder-id i32) (code u32) (flags u32))
  :buffers ((parcel #x21) (reply #x22))
  (vi-binder-call binder-id code parcel parcel-size reply reply-size))

;;; ---- the display's clock ----------------------------------------------------------------------------

(defun vi-vsync-hz ()
  "vsync rate in Hz: 60 for swap interval > 0 or no shown layer, else 120 * (1 - interval)"
  (if (= (aref *vi-layer-id* vi-shown) 0)
      60
      (let* ((raw (aref *vi-interval* vi-shown))
             (interval (if (logbitp 31 raw) (- raw #x100000000) raw)))
        (declare (type (unsigned-byte 32) raw) (type (signed-byte 64) interval))
        (if (> interval 0)
            60
            (let ((clamped (max vi-interval-min interval)))
              (declare (type (signed-byte 64) clamped))
              (the (unsigned-byte 64) (* 120 (- 1 clamped))))))))

(defun vi-vsync-period ()
  "microseconds between vsyncs: 60 Hz for swap interval > 0 or no shown layer, else 120 * (1 - interval) Hz"
  (let ((hz (vi-vsync-hz)))
    (declare (type (unsigned-byte 64) hz))
    (if (= hz 60)
        vi-period
        (floor 1000000 hz))))

(defun vi-vsync-next-deadline ()
  "exact rational deadline in virtual us for the next vsync: base + floor((seq + 1) * 1000000 / hz)"
  (let ((hz (vi-vsync-hz)))
    (declare (type (unsigned-byte 64) hz))
    (when (or (/= hz *vi-vsync-hz*)
              (/= *vi-last-vsync* (+ *vi-vsync-base* (floor (* *vi-vsync-seq* 1000000) *vi-vsync-hz*))))
      (setq *vi-vsync-base* *vi-last-vsync* *vi-vsync-seq* 0 *vi-vsync-hz* hz))
    (+ *vi-vsync-base* (floor (* (+ *vi-vsync-seq* 1) 1000000) hz))))

;; vi's part of SERVICES-TICK (hooks.lisp): the frames whose fences are reached, and a vsync on exact rational cadence
(defun vi-tick (now)
  (declare (type (unsigned-byte 64) now))
  (vi-frames-check)
  (gsv-vi2-frames-check)
  (let* ((deadline (vi-vsync-next-deadline))
         (period (vi-vsync-period)))
    (declare (type (unsigned-byte 64) deadline period))
    (when (>= now deadline)
      (if (> now (+ deadline (* 2 period)))
          (setq *vi-vsync-base* now *vi-vsync-seq* 0 *vi-last-vsync* now)
          (setq *vi-vsync-seq* (+ *vi-vsync-seq* 1) *vi-last-vsync* deadline))
      (event-signal vi-ev-vsync)
      (gsv-vi2-vsync-tick)
      (when (/= *am-docked* *vi-tv-mode*)
        (setq *vi-tv-mode* (logand *am-docked* 1))
        (event-signal vi-ev-mode-changed)
        (event-signal vi-ev-hotplug))))
  nil)

(defun vi-next-deadline ()
  "when a waiting thread waits on the vsync event, the virtual time of the next vsync; else NO-DEADLINE"
  (if (sync-waiting-event-p vi-ev-vsync)
      (vi-vsync-next-deadline)
      no-deadline))

(defun gsv-count-shown () (vi-count-shown))

(declaim (type (unsigned-byte 32) *vi-appletdraw-ev*))
(defparameter *vi-appletdraw-ev* event-max)

;; vi's part of SERVICES-RESET: no layer open, no frame, the events clear
(defun vi-reset ()
  (dotimes (l vi-layers)
    (setf (aref *vi-layer-id* l) 0 (aref *vi-connected* l) 0 (aref *vi-interval* l) 1 (aref *vi-maxbuf* l) 2
          (aref *vi-gen* l) 0 (aref *vi-ev-made* l) 0 (aref *vi-lwidth* l) vi-width (aref *vi-lheight* l) vi-height
          (aref *vi-lformat* l) 1 (aref *vi-weak-ref* l) 0 (aref *vi-strong-ref* l) 0))
  (dotimes (k (* vi-layers vi-slots))
    (setf (aref *vi-state* k) slot-free (aref *vi-has-buf* k) 0 (aref *vi-nfences* k) 0 (aref *vi-freed* k) 0))
  (dotimes (i +vi-events+) (event-clear (+ +ev-vi+ i)))
  (setq *vi-appletdraw-ev* event-max
        *vi-frames-checking* 0
        *vi-parcel-busy* 0 *vi-parcel-waiters* 0
        *vi-next-stray* 0 *vi-frees* 0 *vi-shown* 0 *vi-slice-start* 0 *vi-dropped* 0 *vi-last-vsync* 0
        *vi-vsync-base* 0 *vi-vsync-seq* 0 *vi-vsync-hz* 60 *vi-parks* 0 *vi-out-n* 0
        *vi-display-enabled* 1 *vi-tv-mode* (logand *am-docked* 1) *vi-layer-scaling* 0 *vi-layer-visible* 1 *vi-layer-z* 0
        *vi-underscan* 0 *vi-content-type* 0 *vi-rgb-range* 0 *vi-cmu-mode* 0
        *vi-contrast* #x3F800000 *vi-gamma* #x3F800000 *vi-cmu-luma* #x3F800000 *vi-indirect-layer* 0)
  nil)

;;; ---- promoted vi family commands [UNVERIFIED] --------------------------------------------

(defipc-command "nn::appletdraw::sfif::IAppletSession" 3 "Cmd3"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 11 "Cmd11"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 12 "Cmd12"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 13 "Cmd13"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 15 "Cmd15"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #xC 4)))
  (sysg-zero-out out-raw 12)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 16 "Cmd16"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 17 "Cmd17"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 18 "Cmd18"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 19 "Cmd19"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 21 "Cmd21"
  :outs ((out-raw (bytes #x40 8)))
  (sysg-zero-out out-raw 64)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 22 "Cmd22"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 23 "Cmd23"
  :outs ((out-raw (bytes #xC8 8)))
  (sysg-zero-out out-raw 200)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 24 "Cmd24"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 31 "GetFrameBufferInfo"
  :outs ((out-raw (bytes #x28 8)))
  (sysg-zero-out out-raw 40)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8001 "GetFrameBufferInfoForDebug"
  :outs ((out-raw (bytes #x28 8)))
  (sysg-zero-out out-raw 40)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8003 "Cmd8003"
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8004 "Cmd8004"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IResourceSession" 10 "Cmd10"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (svc-give-event *vi-appletdraw-ev* out-handle0))

(defipc-command "nn::appletdraw::sfif::IResourceSession" 11 "Cmd11"
  rc-ok)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2103 "Cmd2103"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 200 "AllocateProcessHeapBlock"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 201 "FreeProcessHeapBlock"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2050 "CreateIndirectLayer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2051 "DestroyIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2052 "CreateIndirectProducerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2053 "DestroyIndirectProducerEndPoint"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2054 "CreateIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2055 "DestroyIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2060 "CreateWatermarkCompositor"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2062 "SetWatermarkText"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2063 "SetWatermarkLayerStacks"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2501 "GetCompositorErrorInfo"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4201 "SetDisplayAlpha"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4203 "SetDisplayLayerStack"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4205 "SetDisplayPowerState"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4206 "SetDefaultDisplay"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4207 "ResetDisplayPanel"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4208 "SetDisplayFatalErrorEnabled"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4300 "GetInternalPanelId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x3 1)))
  (sysh-zero-out out-raw 3) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6003 "SetLayerConfig"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6004 "AttachLayerPresentationTracer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6005 "DetachLayerPresentationTracer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6006 "StartLayerPresentationRecording"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6007 "StopLayerPresentationRecording"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6008 "StartLayerPresentationFenceWait"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6009 "StopLayerPresentationFenceWait"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6011 "EnableLayerAutoClearTransitionBuffer"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6012 "DisableLayerAutoClearTransitionBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6013 "SetLayerOpacity"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6014 "AttachLayerWatermarkCompositor"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6015 "DetachLayerWatermarkCompositor"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 7000 "SetContentVisibility"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8000 "SetConductorLayer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8001 "SetTimestampTracking"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8100 "SetIndirectProducerFlipOffset"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8200 "CreateSharedBufferStaticStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8201 "CreateSharedBufferTransferMemory"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8202 "DestroySharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8203 "BindSharedLowLevelLayerToManagedLayer"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8204 "BindSharedLowLevelLayerToIndirectLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8207 "UnbindSharedLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8208 "ConnectSharedLowLevelLayerToSharedBuffer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8209 "DisconnectSharedLowLevelLayerFromSharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8210 "CreateSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8211 "DestroySharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8216 "AttachSharedLayerToLowLevelLayer"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8217 "ForceDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8218 "StartDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8219 "FinishDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8223 "RegisterSharedBufferImporterAruid"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8224 "UnregisterSharedBufferImporterAruid"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8227 "CreateSharedBufferProcessHeap"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8228 "GetSharedLayerLayerStacks"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8229 "SetSharedLayerLayerStacks"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8291 "PresentDetachedSharedFrameBufferToLowLevelLayer"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8292 "FillDetachedSharedFrameBufferColor"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8293 "GetDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8294 "SetDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8295 "CopyDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8296 "SetDetachedSharedFrameBufferSubImage"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8297 "GetSharedFrameBufferContentParameter"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8298 "ExpandStartupLogoOnSharedFrameBuffer"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 100 "PrepareFatal"
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 101 "ShowFatal"
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 102 "DrawFatalRectangle"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 103 "DrawFatalText32"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3001 "ListDisplayRgbRanges"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3002 "ListDisplayContentTypes"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3218 "SetDisplayCrcMode"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 6013 "GetLayerPresentationSubmissionTimestamps"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8225 "GetSharedBufferMemoryHandleId"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8250 "OpenSharedLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8251 "CloseSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8252 "ConnectSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8253 "DisconnectSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8254 "AcquireSharedFrameBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8255 "PresentSharedFrameBuffer"
  :args ((in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8257 "FillSharedFrameBufferColor"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8258 "CancelSharedFrameBuffer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(lock-allow machine :gpu-wait vi-show-gpu :issue 5169)
(lock-allow machine :gpu-wait vi-show-gpu-cpu :issue 5169)
(lock-allow machine :gpu-wait vi-show-slot :issue 5169)
