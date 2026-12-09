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
;;;; The interfaces are vi.swipc's (a copy of ScarletNX's, here;
;;;; src/sys/horizon/ipc/gen/ifaces.lisp).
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
;;;;     address (MX-SHOW, src/sys/nx/gpuvk.lisp), as ScarletNX's present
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

(in-package :sys.horizon.service)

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
(defconstant vi-fence 36)                          ; android::Fence: a count and four NvFences
(defconstant vi-width 1280)
(defconstant vi-height 720)
(defconstant vi-stray-id #x10000)                  ; vi's own layer ids, apart from am's managed ones
(defconstant vi-shown 0)                           ; the layer the display shows: the first
(defconstant vi-period 16667)                      ; microseconds from one vsync to the next, 60 Hz
(defconstant vi-interval-min -3)
(defconstant vi-park-tag 2)                        ; the top byte of a parked DEQUEUE's word (nvdrv's is 1)
(defconstant vi-refresh-60 #x42700000)             ; 60.0f

(defconstant slot-free 0)
(defconstant slot-dequeued 1)
(defconstant slot-queued 2)

(defconstant vi-ev-vsync +ev-vi+)
(defconstant vi-ev-mode-changed (+ +ev-vi+ 1))
(defconstant vi-ev-hotplug (+ +ev-vi+ 2))
(defconstant vi-ev-layer (+ +ev-vi+ 3))            ; a layer's buffer queue: the event of place L is this + L

(declaim (type (simple-array (unsigned-byte 64) (8)) *vi-layer-id*)
         (type (simple-array (unsigned-byte 32) (8)) *vi-lwidth* *vi-lheight* *vi-lformat* *vi-maxbuf*
               *vi-interval* *vi-gen*)
         (type (simple-array (unsigned-byte 8) (8)) *vi-connected* *vi-ev-made*)
         (type (simple-array (unsigned-byte 8) (512)) *vi-state* *vi-has-buf* *vi-nfences*)
         (type (simple-array (unsigned-byte 64) (512)) *vi-freed*)
         (type (simple-array (unsigned-byte 32) (512)) *vi-transform*)
         (type (simple-array (unsigned-byte 32) (2048)) *vi-crop* *vi-fence-id* *vi-fence-val*)
         (type (simple-array (unsigned-byte 8) (186880)) *vi-gbuf*)
         (type (simple-array (unsigned-byte 8) (512)) *vi-out*)
         (type (unsigned-byte 64) *vi-next-stray* *vi-frees* *vi-shown* *vi-dropped* *vi-last-vsync*
               *vi-in* *vi-parks*)
         (type (unsigned-byte 32) *vi-in-size* *vi-in-pos* *vi-out-n*))
(defparameter *vi-layer-id* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)) ; 0: unused
(defparameter *vi-lwidth* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-lheight* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-lformat* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-maxbuf* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-interval* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 1)) ; its bits
(defparameter *vi-gen* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi-connected* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi-ev-made* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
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
(defparameter *vi-dropped* 0)                      ; frames of a layer that closed before their fences
(defparameter *vi-last-vsync* 0)
(defparameter *vi-parks* 0)                        ; DEQUEUEs parked for a buffer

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
                   (aref *vi-maxbuf* free) 2)                 ; SetBufferCount's answer for a window that never asks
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
              (aref *vi-maxbuf* l) 2 (aref *vi-gen* l) (wrap 32 (+ (aref *vi-gen* l) 1)))
        (event-signal (+ vi-ev-layer l))       ; as when a buffer comes free: a waiter finds the queue gone
        (vi-wake)))
    (when (and (= done 0) (ipc-say-once #x56490001))
      (ipc-say 1 "vi: closing layer " (hex layer-id 8) ", which is not open"))
    nil))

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
        ((< size #x3C)
         (when (ipc-say-once #x56490002)
           (ipc-say 1 "vi: the native window's buffer has " (hex size 4) " bytes, 0x3C are needed"))
         rc-ok)
        (t (dotimes (i (min size #x100)) (ww8 (+ out i) 0))
           (ww32 out #x28) (ww32 (+ out 4) #x10) (ww32 (+ out 8) 4) (ww32 (+ out 12) #x38)
           (ww32 (+ out #x10) 2) (ww32 (+ out #x14) 1) (ww64 (+ out #x18) binder)
           (ww64 (+ out #x28) #x0076726470736964)           ; "dispdrv"
           rc-ok)))

;;; ---- parcels ---------------------------------------------------------------------------------------

(defun parcel-open (at size)
  "the request's parcel at AT of SIZE bytes: past its header and its interface token"
  (declare (type (unsigned-byte 64) at size))
  (let ((n (min size #x10000)))
    (declare (type (unsigned-byte 32) n))
    (setq *vi-in* at *vi-in-size* n *vi-out-n* 0)
    (let ((off (if (>= n 16) (wr32 (+ at 4)) 0)))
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
  (let ((a (if (<= (+ *vi-in-pos* n) *vi-in-size*) (+ *vi-in* *vi-in-pos*) 0)))
    (declare (type (unsigned-byte 64) a))
    (setq *vi-in-pos* (logand (+ *vi-in-pos* n 3) (lognot 3)))
    a))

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
  (let ((n (+ 16 *vi-out-n*)))
    (declare (type (unsigned-byte 32) n))
    (if (> n size)
        (when (ipc-say-once #x56490003)
          (ipc-say 1 "vi: a binder reply of " (hex n 4) " bytes does not fit the program's " (hex size 4)))
        (progn (ww32 at *vi-out-n*) (ww32 (+ at 4) 16) (ww32 (+ at 8) 0) (ww32 (+ at 12) n)
               (dotimes (i *vi-out-n*) (ww8 (+ at 16 i) (aref *vi-out* i)))))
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

(defun vi-fences-reached-p (k)
  (declare (type (unsigned-byte 32) k))
  (let ((ok t))
    (dotimes (i (aref *vi-nfences* k))
      (unless (maxwell-syncpt-reached-p (aref *vi-fence-id* (+ (* k 4) i)) (aref *vi-fence-val* (+ (* k 4) i)))
        (setq ok nil)))
    ok))

(defun vi-count-shown ()
  "a frame of the shown layer counted as shown"
  (setq *vi-shown* (+ *vi-shown* 1))
  (nvn-lookups-say)                                     ; the NVN lookups' counts at --log 4, one time
  nil)

(defun vi-show-gpu (gva width height)
  "a frame of the shown layer that the GPU drew at GVA (WIDTH x HEIGHT; 0: none), as NVN's QueuePresentTexture
   queues its window's texture: the presenter's image of the colour target there (MX-SHOW), or black -> 1 when
   the image was found, else 0"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height))
  (let ((ok (mx-show gva width height)))
    (declare (type (unsigned-byte 32) ok))
    (vi-count-shown)
    ok))

(defun vi-show-slot (k)
  "queued slot K's NvGraphicBuffer resolved through nvmap to MX-SHOW-BUFFER -> 1 when a GPU target or guest frame
   buffer was shown, else 0 (ported from ScarletNX's QueueBuffer and vi_show_buffer, [SCARLETNX])"
  (declare (type (unsigned-byte 32) k))
  (let* ((w (gb32 k 4)) (h (gb32 k 8)) (fmt (gb32 k #x10)) (nvmap (gb32 k #x2C))
         (layout (gb32 k #x6C)) (pitch (gb32 k #x70)) (off (gb32 k #x78)) (bhl (gb32 k #x80))
         (cpu (nvh-cpu-addr nvmap off))
         (limit (nvh-cpu-limit nvmap off))
         (cpu-bytes (if (and (/= cpu 0) (> limit 0) (vm-mapped cpu limit)) limit 0)))
    (declare (type (unsigned-byte 32) w h fmt nvmap layout pitch off bhl limit cpu-bytes)
             (type (unsigned-byte 64) cpu))
    (when (= pitch 0)
      (let ((stride (gb32 k #x0C))
            (bpp (if (and (>= fmt 4) (<= fmt 7) (/= fmt 5)) 2 4)))
        (declare (type (unsigned-byte 32) stride bpp))
        (setq pitch (wrap 32 (* stride bpp)))))
    (mx-show-buffer cpu w h pitch layout bhl fmt
                    (aref *vi-crop* (* k 4)) (aref *vi-crop* (+ (* k 4) 1))
                    (aref *vi-crop* (+ (* k 4) 2)) (aref *vi-crop* (+ (* k 4) 3))
                    (logand (aref *vi-transform* k) 7) cpu-bytes)))

(defun vi-frames-check ()
  "each queued frame whose fences are reached: shown when its layer is the display's, then free"
  (dotimes (k (* vi-layers vi-slots))
    (when (and (= (aref *vi-state* k) slot-queued) (vi-fences-reached-p k))
      (when (= (floor k vi-slots) vi-shown)
        (vi-count-shown)
        (when (and (= (vi-show-slot k) 0) (ipc-say-once #x56490004))
          (ipc-say 1 "vi: a frame of " (udec (gb32 k 4)) "x" (udec (gb32 k 8))
                   " is done; nothing shows it yet (the presenter shows no target of this GPU)")))
      (vi-slot-free k)))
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
      (dotimes (i 4) (setf (aref *vi-crop* (+ (* k 4) i)) (wr32 (+ q 12 (* 4 i)))))
      (setf (aref *vi-transform* k) (wr32 (+ q 32)))
      (let ((w (wr32 (+ q 44)))) (setq swap (if (logbitp 31 w) (- w #x100000000) w)))
      (let ((n 0))
        (declare (type (unsigned-byte 32) n))
        (dotimes (i (min 4 (wr32 (+ q 48))))
          (let ((id (wr32 (+ q 52 (* 8 i)))))
            (when (/= id #xFFFFFFFF)
              (setf (aref *vi-fence-id* (+ (* k 4) n)) id (aref *vi-fence-val* (+ (* k 4) n)) (wr32 (+ q 56 (* 8 i))))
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
       (nv-gpu-run)
       (vi-frames-check)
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
                      (nv-gpu-run)
                      (vi-frames-check))))))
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
                       (let* ((n (min v vi-gbuf)) (a (parcel-skip n)))
                         (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) a))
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

(defun vi-binder-call (binder-id code parcel parcel-size reply reply-size)
  (declare (type (signed-byte 64) binder-id) (type (unsigned-byte 32) code)
           (type (unsigned-byte 64) parcel parcel-size reply reply-size))
  (if (< parcel-size 16)
      rc-vi-operation-failed                     ; not even a parcel's header
      (let ((l (vi-binder binder-id)))
        (declare (type (unsigned-byte 32) l))
        (if (= l vi-layers)
            rc-vi-not-found
            (progn
              (parcel-open parcel parcel-size)
              (let ((status (vi-transact l code)))
                (declare (type (unsigned-byte 64) status))
                (when (/= status #x100000000)
                  (parcel-w32 (logand status #xFFFFFFFF))
                  (parcel-reply reply reply-size))
                rc-ok))))))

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

(defservice viu "nn::visrv::sf::IApplicationRootService"
  (get-display-service-with-workaround (vi-give service "nn::visrv::sf::IApplicationDisplayService"))
  (get-display-service (vi-give service "nn::visrv::sf::IApplicationDisplayService")))

(defservice vis "nn::visrv::sf::ISystemRootService"
  (get-display-service (vi-give service "nn::visrv::sf::IApplicationDisplayService"))
  (get-display-service-with-proxy-name-exchange (vi-give service "nn::visrv::sf::IApplicationDisplayService")))

(defservice vim "nn::visrv::sf::IManagerRootService"
  (get-display-service (vi-give service "nn::visrv::sf::IApplicationDisplayService"))
  (get-display-service-with-proxy-name-exchange (vi-give service "nn::visrv::sf::IApplicationDisplayService")))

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

(defservice vidisp "nn::visrv::sf::IApplicationDisplayService"
  (get-relay-service (vi-give service "nns::hosbinder::IHOSBinderDriver"))
  (get-system-display-service (vi-give service "nn::visrv::sf::ISystemDisplayService"))
  (get-manager-display-service (vi-give service "nn::visrv::sf::IManagerDisplayService"))
  (get-indirect-display-transaction-service (vi-give service "nns::hosbinder::IHOSBinderDriver"))
  ;; the one display: "Default", one layer, 1920x1080 at most
  (list-displays
   (when (>= displays-size #x60)
     (dotimes (i #x60) (ww8 (+ displays i) 0))
     (ww64 displays #x00746C7561666544)
     (ww8 (+ displays #x40) 1)                  ; has_limited_layers
     (ww64 (+ displays #x48) 1) (ww64 (+ displays #x50) 1920) (ww64 (+ displays #x58) 1080)
     (setq count 1))
   rc-ok)
  (open-display (let ((id (vi-display-id name)))
                  (if (= id 5) rc-vi-operation-failed (progn (setq display-id id) rc-ok))))
  (open-default-display (setq display-id 0) rc-ok)
  ;; fixed, docked or not, as on the console
  (get-display-resolution (setq width vi-width height vi-height) rc-ok)
  (open-layer
   (if (= (vi-display-id display-name) 5)
       rc-vi-operation-failed
       (progn (setq native-window-size #x3C)
              (vi-native-window native-window native-window-bytes (vi-layer-open layer-id vi-shown)))))
  (close-layer (vi-layer-close layer-id) rc-ok)
  (destroy-stray-layer (vi-layer-close layer-id) rc-ok)
  (create-stray-layer
   (setq layer-id (+ vi-stray-id *vi-next-stray*) *vi-next-stray* (+ *vi-next-stray* 1) native-window-size #x3C)
   (vi-native-window native-window native-window-bytes (vi-layer-open layer-id vi-shown)))
  ;; nn::vi::ScalingMode to the Android one
  (convert-scaling-mode
   (if (>= mode 5)
       rc-vi-operation-failed
       (progn (setq converted (case mode (0 3) (1 0) (2 1) (3 2) (t 4))) rc-ok)))
  ;; the sizes are any 64 bits of the program's: the product keeps its low 64, as the console's unchecked one
  (get-indirect-layer-image-required-memory-info
   (let* ((bytes (wrap 64 (* (wrap 64 (* (wrap 64 width) (wrap 64 height))) 4)))
          (u (wrap 64 (* (floor (wrap 64 (+ bytes #x1FFFF)) #x20000) #x20000))))
     (declare (type (unsigned-byte 64) bytes u))
     (setq size (if (logbitp 63 u) (- u #x10000000000000000) u) alignment #x1000))
   rc-ok)
  (get-display-vsync-event (vi-event event vi-ev-vsync))
  (get-display-vsync-event-for-debug (vi-event event vi-ev-vsync)))

(defservice visys "nn::visrv::sf::ISystemDisplayService"
  (get-z-order-count-min (setq count 1) rc-ok)
  (get-z-order-count-max (setq count 255) rc-ok)
  (get-display-logical-resolution (setq width 1920 height 1080) rc-ok)
  (get-display-mode
   (out-put mode 4 (if (= *am-docked* 1) 1920 vi-width))
   (out-put (+ mode 4) 4 (if (= *am-docked* 1) 1080 vi-height))
   (out-put (+ mode 8) 4 vi-refresh-60)
   (out-put (+ mode 12) 4 0)
   rc-ok))

(defservice vimgr "nn::visrv::sf::IManagerDisplayService"
  (create-managed-layer
   (setq layer-id (+ vi-stray-id *vi-next-stray*) *vi-next-stray* (+ *vi-next-stray* 1))
   rc-ok)
  (acquire-layer-texture-presenting-event
   (setq event (event-give 0))
   (if (= event 0) rc-out-of-handles rc-ok))
  (get-display-hotplug-event (vi-event event vi-ev-hotplug))
  (get-display-mode-changed-event (vi-event event vi-ev-mode-changed)))

(defservice vibind "nns::hosbinder::IHOSBinderDriver"
  (transact-parcel (vi-binder-call binder-id code parcel parcel-size reply reply-size))
  (transact-parcel-auto (vi-binder-call binder-id code parcel parcel-size reply reply-size))
  ;; the buffer queue's event, signaled when a buffer comes free
  (get-native-handle
   (let ((l (vi-binder binder-id)))
     (declare (type (unsigned-byte 32) l))
     (if (= l vi-layers) rc-vi-not-found (vi-event event (+ vi-ev-layer l))))))

;;; ---- the display's clock ----------------------------------------------------------------------------

;; vi's part of SERVICES-TICK (hooks.lisp): the frames whose fences are reached, and a vsync each VI-PERIOD
(defun vi-tick (now)
  (declare (type (unsigned-byte 64) now))
  (vi-frames-check)
  (gsv-vi2-frames-check)
  (when (>= now (+ *vi-last-vsync* vi-period))
    (setq *vi-last-vsync* now)
    (event-signal vi-ev-vsync)
    (gsv-vi2-vsync-tick))
  nil)

(defun vi-next-deadline ()
  "when a waiting thread waits on the vsync event, the virtual time of the next vsync; else NO-DEADLINE"
  (if (sync-waiting-event-p vi-ev-vsync)
      (+ *vi-last-vsync* vi-period)
      no-deadline))

(defun gsv-count-shown () (vi-count-shown))

;; vi's part of SERVICES-RESET: no layer open, no frame, the events clear
(defun vi-reset ()
  (dotimes (l vi-layers)
    (setf (aref *vi-layer-id* l) 0 (aref *vi-connected* l) 0 (aref *vi-interval* l) 1 (aref *vi-maxbuf* l) 2
          (aref *vi-gen* l) 0 (aref *vi-ev-made* l) 0 (aref *vi-lwidth* l) vi-width (aref *vi-lheight* l) vi-height
          (aref *vi-lformat* l) 1))
  (dotimes (k (* vi-layers vi-slots))
    (setf (aref *vi-state* k) slot-free (aref *vi-has-buf* k) 0 (aref *vi-nfences* k) 0 (aref *vi-freed* k) 0))
  (dotimes (i +vi-events+) (event-clear (+ +ev-vi+ i)))
  (setq *vi-next-stray* 0 *vi-frees* 0 *vi-shown* 0 *vi-dropped* 0 *vi-last-vsync* 0 *vi-parks* 0 *vi-out-n* 0)
  nil)
