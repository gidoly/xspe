;;;; gsv.lisp - the Switch 2's graphics supervisor (gsv), its sessions, the camera, and the native video's pools.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/gsv.c, native_video.c and
;;;; native_video_core.c ([SCARLETNX] at 6954af42). CalculateNativeImageSize's
;;;; layout is the one ScarletNX takes from Eden's PR #4588 (GPL-2.0-or-later):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;;
;;;; The interfaces are gsv.swipc's and native_video.swipc's (copies of
;;;; ScarletNX's, here; src/sys/horizon/ipc/gen/ifaces.lisp). gsv is a TIPC
;;;; service that has no name: am's ISelfController GetGraphicsSupervisor
;;;; (2000) gives a session to its UserSession (below, with the other
;;;; ISelfController bodies in am.lisp). Only the Switch 2 has command 2000:
;;;; the Switch refuses it by name, UnknownMethodId (params.lisp,
;;;; +AM-GRAPHICS-SUPERVISOR+). Each session below is an object of
;;;; the IPC area; the state of the supervisor is one for the process, as
;;;; ScarletNX keeps it.
;;;;
;;;;   * UserSession: the contexts (create, initialize, destroy) succeed and
;;;;     keep nothing. The sessions: camera (602), syncpoint (202), display
;;;;     (305, vi2's IVi2Session), GPU (497), graphics frame (1121), chat
;;;;     (1202), nvdrv2 (1402: nvdrv's INvDrvServices, whose commands
;;;;     ScarletNX shares with it), and the video decoder's and encoder's
;;;;     contexts (902, 905, 906, 1002). BootNativeMemoryManagement answers
;;;;     attributes 0 (the native memory stays cached), GetPostBootMode 0 (the
;;;;     SDK boots on without command 120).
;;;;   * The native memories: CreateNativeMemory (a size of whole pages, else
;;;;     InvalidSize) gives the handles 1, 2, ... (GSV-HANDLES - 1 at most,
;;;;     then InvalidCurrentMemory); DestroyNativeMemory forgets its size;
;;;;     BindNativeMemory and BindNativeMemoryToCpu keep the CPU address of a
;;;;     memory whose size holds the range, page aligned, in the address space
;;;;     (+ASPACE-BITS+), with a zero offset (else InvalidCurrentMemory).
;;;;     Not checked yet: that the pages are mapped (the kernel has no memory
;;;;     map).
;;;;   * The native images: CreateNativeImage of a live memory gives the
;;;;     handles 1, 2, ..., and a video pool takes COUNT handles together;
;;;;     SetDisplayLayerImage takes a layer and an image made, else
;;;;     InvalidCurrentMemory. CalculateNativeImageSize and
;;;;     CalculateInterModuleImageRequirements: 64-byte GOB rows, a block
;;;;     height of 2^p4 rows, 4-byte (p6 = 1, 4) or 8-byte (p6 = 5) pixels
;;;;     and nonzero p7, times the image count; a preference of another
;;;;     layout, InvalidSize.
;;;;   * The camera's session, as a console with no camera plugged in: its
;;;;     Initialize (3) gives the device 0, Finalize (4) succeeds, GetEvent
;;;;     (21) gives an event nobody signals, and each other command answers
;;;;     the camera's DeviceNotDetected (452-3, 0x7C4), said once.
;;;;   * The GPU session: event ids 0 to 32, each CreateEvent a new event,
;;;;     signaled; address space 1; device type 1; the user partition from
;;;;     0x8000000 to 0xC000000000 and the supervisor's from there to 1 << 40.
;;;;     The KUserWorker session that it gives has no bodies yet (below).
;;;;   * Syncpoint cache and SyncptSession: BindSyncpointMemory binds the
;;;;     game's rw and ro transfer memories, writes the cache header and
;;;;     hands out the request and completed events (svcSignalEvent on the
;;;;     request event copies values and requests and signals completed);
;;;;     Ping echoes, AllocateSyncpoint delegates to nvdrv, GetEvent/ArmWait/
;;;;     CancelWait manage 63 armed wait slots, QueryCounter reads ~id.
;;;;   * The graphics frame session: Ping echoes the token, the GPU time span
;;;;     is 0 (nothing measures it). Chat: the event id 0, events nobody
;;;;     signals. vi2: the notification and session limits 0, the request
;;;;     group limit 7.
;;;;   * The video: the decoder and the encoder initialize and finalize with
;;;;     success; a context's CreateCodec gives a codec session (its data:
;;;;     1 for the encoder's). The image pools (911, 912, 961, 991, and chat's
;;;;     1211, 1212, 1291, which send the same and read the same answers): a
;;;;     preference of an NV12 kind (1, 4: a plane of a byte a pixel and one
;;;;     of half its rows) or of 4 bytes a pixel (2, 3, 5, 6), rows of a
;;;;     pitch of 256 bytes, 16 rows at a time, each image of whole pages;
;;;;     a pool in a bound native memory that holds its COUNT images (1 to
;;;;     256), 32 pools; QueryVideoImage the CPU descriptor of an image.
;;;;     The codec's results are module 111's, 3001 to 3004 (the names are
;;;;     ScarletNX's).
;;;;
;;;; Not ported yet (each a command with no body: a stub, counted and said
;;;; once): the native images' GPU maps (426 to 428) and the codec's commands
;;;; (the decode waits for the codec step of the plan). A command that no
;;;; interface declares is refused (UnknownMethodId), as ScarletNX's
;;;; gsv_user_unknown and gsv_kuser_unknown do after their log.

(in-package :sys.horizon.service)

(defconstant rc-camera-device-not-detected #x7C4)    ; 452-3 DeviceNotDetected
(defconstant rc-codec-bad-argument #x17726F)         ; 111-3001
(defconstant rc-codec-not-found #x17766F)            ; 111-3003
(defconstant rc-codec-no-room #x17786F)              ; 111-3004

(defconstant rc-vi2-out-of-resource #x809)             ; 9-4 OutOfResource
(defconstant rc-vi2-invalid-argument #xA09)            ; 9-5 InvalidArgument
(defconstant rc-vi2-buffer-too-small #xC09)            ; 9-6 BufferTooSmall
(defconstant rc-vi2-not-found #xE09)                   ; 9-7 NotFound

(defconstant gsv-handles 4096)                       ; the native memories and images, each (ScarletNX's GSV_HANDLES)
(defconstant gsv-pools 32)                           ; the video image pools (ScarletNX's NVIDEO_POOLS)
(defconstant gsv-sync-waits 63)                      ; armed syncpoint wait slots (ScarletNX's GSV_SYNC_WAITS)
(defconstant gsv-sync-slots 192)                     ; syncpoint cache value slots
(defconstant vi2-displays 4)                         ; "default", "player1", "player2", "player3"
(defconstant vi2-clients 16)                         ; max registered VI2 clients
(defconstant vi2-groups 8)                           ; max VI2 request groups
(defconstant vi2-presents 16)                        ; pending VI2 client buffer presents
(defconstant +vi2-default-display+ #x00746C7561666564) ; "default"

(declaim (type (unsigned-byte 32) *gsv-memories* *gsv-images* *gsv-gpu-memories*
               *gsv-sync-req-ev* *gsv-sync-comp-ev* *vi2-event* *vi2-client-slots*)
         (type (unsigned-byte 64) *gsv-sync-rw* *gsv-sync-ro* *vi2-rates-on*)
         (type (simple-array (unsigned-byte 64) (4096)) *gsv-mem-size* *gsv-mem-cpu* *gsv-mem-bound*
               *gsv-gpu-start* *gsv-gpu-end*)
         (type (simple-array (unsigned-byte 32) (4096)) *gsv-img-mem* *gsv-img-pitch* *gsv-img-bhl*)
         (type (simple-array (unsigned-byte 32) (32)) *gsv-pool-first* *gsv-pool-count* *gsv-pool-kind*
               *gsv-pool-extent* *vi2-notifs*)
         (type (simple-array (unsigned-byte 32) (63)) *gsv-sync-id* *gsv-sync-thresh* *gsv-sync-ev*)
         (type (simple-array (unsigned-byte 8) (63)) *gsv-sync-armed*)
         (type (simple-array (unsigned-byte 32) (4)) *vi2-disp-refs* *vi2-disp-endpoint*)
         (type (simple-array (unsigned-byte 64) (16)) *vi2-cl-token* *vi2-cl-avail* *vi2-cl-disp*)
         (type (simple-array (unsigned-byte 32) (16)) *vi2-cl-slots* *vi2-cl-notif*)
         (type (simple-array (unsigned-byte 32) (8)) *vi2-grp-ev*)
         (type (simple-array (unsigned-byte 8) (8)) *vi2-grp-vsync* *vi2-grp-refresh* *vi2-grp-hdr*)
         (type (simple-array (unsigned-byte 8) (16)) *vi2-p-used*)
         (type (simple-array (unsigned-byte 32) (16)) *vi2-p-w* *vi2-p-h* *vi2-p-pitch* *vi2-p-bhl*
               *vi2-p-client* *vi2-p-slot* *vi2-p-fid* *vi2-p-fval*)
         (type (simple-array (unsigned-byte 64) (16)) *vi2-p-cpu* *vi2-p-bytes*))
(defparameter *gsv-memories* 0)                      ; the native memories made: the next is this + 1
(defparameter *gsv-images* 0)                        ; the native images made, the pools' too
(defparameter *gsv-gpu-memories* 0)
(defparameter *gsv-sync-rw* 0)                       ; guest address of BindSyncpointMemory rw transfer memory
(defparameter *gsv-sync-ro* 0)                       ; guest address of BindSyncpointMemory ro transfer memory
(defparameter *gsv-sync-req-ev* event-max)
(defparameter *gsv-sync-comp-ev* event-max)
(defparameter *vi2-event* event-max)
(defparameter *vi2-client-slots* 0)
(defparameter *vi2-rates-on* 0)
(defparameter *gsv-mem-size* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)) ; 0: none
(defparameter *gsv-mem-cpu* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))  ; 0: not bound
(defparameter *gsv-mem-bound* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gsv-gpu-start* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gsv-gpu-end* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gsv-img-mem* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-img-pitch* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-img-bhl* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-pool-first* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)) ; 0: free
(defparameter *gsv-pool-count* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-pool-kind* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-pool-extent* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-sync-id* (make-array 63 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-sync-thresh* (make-array 63 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-sync-ev* (make-array 63 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *gsv-sync-armed* (make-array 63 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi2-notifs* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-disp-refs* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-disp-endpoint* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-cl-token* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *vi2-cl-slots* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-cl-avail* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *vi2-cl-notif* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-cl-disp* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *vi2-grp-ev* (make-array 8 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *vi2-grp-vsync* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi2-grp-refresh* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi2-grp-hdr* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi2-p-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vi2-p-cpu* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *vi2-p-bytes* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *vi2-p-w* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-p-h* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-p-pitch* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-p-bhl* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-p-client* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-p-slot* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-p-fid* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vi2-p-fval* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

;; gsv's part of SERVICES-RESET (hooks.lisp): no memory, image or pool made
(defun gsv-reset ()
  (setq *gsv-memories* 0 *gsv-images* 0 *gsv-gpu-memories* 0 *gsv-sync-rw* 0 *gsv-sync-ro* 0
        *gsv-sync-req-ev* event-max *gsv-sync-comp-ev* event-max
        *vi2-event* event-max *vi2-client-slots* 0 *vi2-rates-on* 0)
  (dotimes (i gsv-handles)
    (setf (aref *gsv-mem-size* i) 0 (aref *gsv-mem-cpu* i) 0 (aref *gsv-mem-bound* i) 0
          (aref *gsv-gpu-start* i) 0 (aref *gsv-gpu-end* i) 0
          (aref *gsv-img-mem* i) 0 (aref *gsv-img-pitch* i) 0 (aref *gsv-img-bhl* i) 0))
  (dotimes (i gsv-pools)
    (setf (aref *gsv-pool-first* i) 0 (aref *gsv-pool-count* i) 0 (aref *gsv-pool-kind* i) 0
          (aref *gsv-pool-extent* i) 0))
  (dotimes (i gsv-sync-waits)
    (setf (aref *gsv-sync-id* i) 0 (aref *gsv-sync-thresh* i) 0
          (aref *gsv-sync-ev* i) event-max (aref *gsv-sync-armed* i) 0))
  (dotimes (i 32) (setf (aref *vi2-notifs* i) 0))
  (dotimes (i vi2-displays) (setf (aref *vi2-disp-refs* i) 0 (aref *vi2-disp-endpoint* i) 0))
  (dotimes (i vi2-clients)
    (setf (aref *vi2-cl-token* i) 0 (aref *vi2-cl-slots* i) 0 (aref *vi2-cl-avail* i) 0
          (aref *vi2-cl-notif* i) 0 (aref *vi2-cl-disp* i) 0))
  (dotimes (i vi2-groups)
    (setf (aref *vi2-grp-ev* i) event-max (aref *vi2-grp-vsync* i) 0
          (aref *vi2-grp-refresh* i) 0 (aref *vi2-grp-hdr* i) 0))
  (dotimes (i vi2-presents) (setf (aref *vi2-p-used* i) 0))
  nil)

(declaim (notinline gsv-count-shown))
(defun gsv-count-shown () nil)

;;; ---- syncpoint cache and waits ([SCARLETNX] gsv.c) -----------------------------------------------------------

(defun gsv-syncpt-write-cache ()
  "copy the 192 syncpoint values into the read-only syncpoint cache value page and syncpoint shim"
  (when (/= *gsv-sync-ro* 0)
    (dotimes (i gsv-sync-slots)
      (ww64 (+ *gsv-sync-ro* #x40 (* i 8)) (maxwell-syncpt-read i))))
  (when (/= *nv-sync-shim-cpu* 0)
    (dotimes (i gsv-sync-slots)
      (ww32 (+ *nv-sync-shim-cpu* (* i 4)) (maxwell-syncpt-read i))))
  nil)

(defun gsv-syncpoint-request (e)
  "if E is the BindSyncpointMemory request event, acknowledge requests into RO cache and signal completed -> 1"
  (declare (type (unsigned-byte 32) e))
  (if (and (/= *gsv-sync-req-ev* event-max) (= e *gsv-sync-req-ev*))
      (progn
        (gsv-syncpt-write-cache)
        (dotimes (i 3) (ww64 (+ *gsv-sync-ro* #x648 (* i 8)) (wr64 (+ *gsv-sync-rw* 8 (* i 8)))))
        (ww64 (+ *gsv-sync-ro* #x640) (wr64 *gsv-sync-rw*))
        (when (/= *gsv-sync-comp-ev* event-max) (event-signal *gsv-sync-comp-ev*))
        1)
      0))

(defun gsv-syncpt-changed ()
  "check armed syncpoint waits, refresh RO cache value page, and flush any ready VI2 presents"
  (dotimes (i gsv-sync-waits)
    (when (and (= (aref *gsv-sync-armed* i) 1)
               (maxwell-syncpt-reached-p (aref *gsv-sync-id* i) (aref *gsv-sync-thresh* i)))
      (setf (aref *gsv-sync-armed* i) 0)
      (when (/= (aref *gsv-sync-ev* i) event-max)
        (event-signal (aref *gsv-sync-ev* i)))))
  (gsv-syncpt-write-cache)
  (gsv-vi2-frames-check)
  nil)

(defun gsv-bind-sync-mem (rw ro)
  "BindSyncpointMemory validation and cache/event setup -> rc-ok on success (populates *GSV-SYNC-*)"
  (declare (type (unsigned-byte 32) rw ro))
  (let ((rwt (handle-object rw handle-tmem))
        (rot (handle-object ro handle-tmem)))
    (declare (type (unsigned-byte 32) rwt rot))
    (cond ((or (= rwt handle-none) (= rot handle-none)) rc-invalid-handle)
          ((or (< (tmem-size rot) #x2000) (< (tmem-size rwt) #x20)) rc-invalid-size)
          (t
           (let ((s-rw (tmem-at rwt)) (s-ro (tmem-at rot)))
             (declare (type (unsigned-byte 64) s-rw s-ro))
             (dotimes (i #x400) (ww64 (+ s-ro (* i 8)) 0))
             ;; Eden's GraphicsSyncpointCache::Header: {1, 0, 191, 0x40, 0, 0x640, 8, 0x648}
             (ww32 s-ro 1) (ww32 (+ s-ro 4) 0) (ww32 (+ s-ro 8) 191) (ww32 (+ s-ro 12) #x40)
             (ww32 (+ s-ro 16) 0) (ww32 (+ s-ro 20) #x640) (ww32 (+ s-ro 24) 8) (ww32 (+ s-ro 28) #x648)
             (dotimes (i gsv-sync-slots)
               (ww64 (+ s-ro #x40 (* i 8)) #xFFFFFFFFFFFFFFFF))
             (when (/= *gsv-sync-req-ev* event-max) (event-unref *gsv-sync-req-ev*))
             (when (/= *gsv-sync-comp-ev* event-max) (event-unref *gsv-sync-comp-ev*))
             (setq *gsv-sync-req-ev* (event-new 0) *gsv-sync-comp-ev* (event-new 0))
             (if (or (= *gsv-sync-req-ev* event-max) (= *gsv-sync-comp-ev* event-max))
                 (progn
                   (when (< *gsv-sync-req-ev* event-max) (event-unref *gsv-sync-req-ev*))
                   (when (< *gsv-sync-comp-ev* event-max) (event-unref *gsv-sync-comp-ev*))
                   (setq *gsv-sync-req-ev* event-max *gsv-sync-comp-ev* event-max)
                   rc-out-of-handles)
                 (progn
                   (setq *gsv-sync-rw* s-rw *gsv-sync-ro* s-ro)
                   rc-ok)))))))

(defmacro gsv-bind-syncpoint-memory (rw ro req-var comp-var)
  (let ((rc (gensym "RC")) (hr (gensym "HR")) (hc (gensym "HC")))
    `(let ((,rc (gsv-bind-sync-mem ,rw ,ro)))
       (declare (type (unsigned-byte 32) ,rc))
       (if (/= ,rc rc-ok)
           ,rc
           (let ((,hr (event-new-handle *gsv-sync-req-ev*))
                 (,hc (event-new-handle *gsv-sync-comp-ev*)))
             (declare (type (unsigned-byte 32) ,hr ,hc))
             (if (or (= ,hr 0) (= ,hc 0))
                 (progn
                   (when (/= ,hr 0) (handle-close ,hr))
                   (when (/= ,hc 0) (handle-close ,hc))
                   (event-unref *gsv-sync-req-ev*)
                   (event-unref *gsv-sync-comp-ev*)
                   (setq *gsv-sync-req-ev* event-max *gsv-sync-comp-ev* event-max)
                   rc-out-of-handles)
                 (progn (setq ,req-var ,hr ,comp-var ,hc) rc-ok)))))))

;; a session to a new object of IFACE whose data is DATA, its handle into VAR -> the result
(defmacro gsv-session (var iface &optional (data 0))
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) 0)))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn (setf (aref *obj-data* ,o) ,data)
                  (setq ,var (session-new ,o))
                  (if (= ,var 0) rc-out-of-handles rc-ok))))))

;; a new event for one handle into VAR -> the result
(defmacro gsv-event (var signaled)
  `(progn (setq ,var (event-give ,signaled)) (if (= ,var 0) rc-out-of-handles rc-ok)))

(defun gsv-align (v a)
  "V up to a multiple of A, a power of two"
  (declare (type (unsigned-byte 64) v a))
  (wrap 64 (logand (+ v (- a 1)) (lognot (- a 1)))))

;;; ---- the native memories and images ------------------------------------------------------------------------

(defun gsv-memory-p (m)
  "T when M is a native memory's handle, with its size"
  (declare (type (unsigned-byte 32) m))
  (and (> m 0) (< m gsv-handles) (/= (aref *gsv-mem-size* m) 0)))

(defun gsv-bind (m cpu size)
  "native memory M bound to the CPU's pages from CPU, SIZE bytes -> the result"
  (declare (type (unsigned-byte 32) m) (type (unsigned-byte 64) cpu size))
  (let ((end (ash 1 +aspace-bits+)))
    (declare (type (unsigned-byte 64) end))
    (if (and (gsv-memory-p m) (>= (aref *gsv-mem-size* m) size) (/= size 0)
             (= (logand cpu #xFFF) 0) (= (logand size #xFFF) 0) (< cpu end) (<= size (- end cpu)))
        (progn (setf (aref *gsv-mem-cpu* m) cpu (aref *gsv-mem-bound* m) size) rc-ok)
        rc-invalid-current-memory)))

(defun gsv-images-reserve (count)
  "COUNT native images' handles together -> the first, or 0 when they do not fit"
  (declare (type (unsigned-byte 32) count))
  (let ((first (+ *gsv-images* 1)))
    (declare (type (unsigned-byte 32) first))
    (if (or (= count 0) (> count (- gsv-handles first)))
        0
        (progn (setq *gsv-images* (+ *gsv-images* count)) first))))

(defun gsv-image-size-n (p n)
  "the bytes of N native images of the 16-word preference at P, or 0 for a preference of another layout"
  (declare (type (unsigned-byte 64) p) (type (unsigned-byte 32) n))
  (let ((zero t))
    (loop for i from 8 below 16 do (unless (= (wr32 (+ p (* 4 i))) 0) (setq zero nil)))
    (let ((kind (wr32 (+ p 4))) (extent (wr32 (+ p 8))) (bh-log (wr32 (+ p 16))) (gobs (wr32 (+ p 20)))
          (fmt (wr32 (+ p 24))) (w7 (wr32 (+ p 28))))
      (declare (type (unsigned-byte 32) kind extent bh-log gobs fmt w7))
      (let ((bpp (cond ((or (= fmt 1) (= fmt 4)) 4)
                       ((= fmt 5) 8)
                       (t 0))))
        (declare (type (unsigned-byte 32) bpp))
        (if (not (and zero (= (wr32 p) 0) (or (= kind 1) (= kind 2)) (= (wr32 (+ p 12)) 0) (>= bh-log 3) (<= bh-log 8)
                      (/= bpp 0) (/= w7 0) (/= n 0)))
            0
            (let* ((width (+ (logand extent #xFFFF) 1)) (height (+ (ash extent -16) 1))
                   (rows (gsv-align height (ash 1 bh-log))) (bytes (* gobs 64 rows)))
              (declare (type (unsigned-byte 64) width height rows bytes))
              (if (or (< gobs (ash (+ (* width bpp) 63) -6)) (> gobs 4096) (> bytes (floor (ash 1 48) n)))
                  0
                  (* bytes n))))))))

(defun gsv-image-size (p)
  "the bytes of the native images the 17 words of preference at P describe, or 0 for a preference of another
   layout"
  (declare (type (unsigned-byte 64) p))
  (gsv-image-size-n p (wr32 (+ p 64))))

;;; ---- the video image pools -----------------------------------------------------------------------------------

(defun gsv-nv12-p (kind)
  (declare (type (unsigned-byte 32) kind))
  (or (= kind 1) (= kind 4)))

(defun gsv-video-kind-p (kind)
  (declare (type (unsigned-byte 32) kind))
  (or (gsv-nv12-p kind) (= kind 2) (= kind 3) (= kind 5) (= kind 6)))

(defun gsv-video-pitch (kind extent)
  (declare (type (unsigned-byte 32) kind extent))
  (gsv-align (* (+ (logand extent #xFFFF) 1) (if (gsv-nv12-p kind) 1 4)) 256))

(defun gsv-video-rows (extent)
  (declare (type (unsigned-byte 32) extent))
  (gsv-align (+ (ash extent -16) 1) 16))

(defun gsv-video-chroma-rows (kind extent)
  (declare (type (unsigned-byte 32) kind extent))
  (if (gsv-nv12-p kind) (ash (gsv-video-rows extent) -1) 0))

(defun gsv-video-image-bytes (kind extent)
  "an image's bytes, whole pages: its rows, with an NV12 image's chroma rows after them"
  (declare (type (unsigned-byte 32) kind extent))
  (gsv-align (* (gsv-video-pitch kind extent) (+ (gsv-video-rows extent) (gsv-video-chroma-rows kind extent))) 4096))

(defun gsv-video-preference-p (p count)
  "T when the 16 words of the preference at P and COUNT describe images the pools hold"
  (declare (type (unsigned-byte 64) p) (type (unsigned-byte 32) count))
  (let ((ok (and (= (wr32 p) 0) (> count 0) (<= count 256) (gsv-video-kind-p (wr32 (+ p 4))))))
    (loop for i from 3 below 16 do (unless (= (wr32 (+ p (* 4 i))) 0) (setq ok nil)))
    (and ok (<= (gsv-video-image-bytes (wr32 (+ p 4)) (wr32 (+ p 8))) #xFFFFFFFF))))

(defun gsv-pool-of (image)
  "the pool that holds IMAGE, or GSV-POOLS"
  (declare (type (unsigned-byte 32) image))
  (dotimes (i gsv-pools gsv-pools)
    (let ((f (aref *gsv-pool-first* i)))
      (when (and (/= f 0) (>= image f) (< (- image f) (aref *gsv-pool-count* i))) (return i)))))

(defmacro gsv-requirements (size alignment preference count)
  `(if (not (gsv-video-preference-p ,preference ,count))
       rc-codec-bad-argument
       (progn (setq ,size (* (gsv-video-image-bytes (wr32 (+ ,preference 4)) (wr32 (+ ,preference 8))) ,count)
                    ,alignment 4096)
              rc-ok)))

(defun gsv-pool-create (p count m)
  "a pool of COUNT images of the preference at P in native memory M -> its first image, or the result's
   complement: (lognot rc)"
  (declare (type (unsigned-byte 64) p) (type (unsigned-byte 32) count m))
  (if (not (gsv-video-preference-p p count))
      (wrap 32 (lognot rc-codec-bad-argument))
      (let ((kind (wr32 (+ p 4))) (extent (wr32 (+ p 8))))
        (declare (type (unsigned-byte 32) kind extent))
        (cond ((not (and (gsv-memory-p m) (/= (aref *gsv-mem-cpu* m) 0))) (wrap 32 (lognot rc-codec-not-found)))
              ((< (aref *gsv-mem-size* m) (* (gsv-video-image-bytes kind extent) count))
               (wrap 32 (lognot rc-codec-bad-argument)))
              (t (let ((slot (dotimes (i gsv-pools gsv-pools) (when (= (aref *gsv-pool-first* i) 0) (return i)))))
                   (declare (type (unsigned-byte 32) slot))
                   (let ((first (if (= slot gsv-pools) 0 (gsv-images-reserve count))))
                     (declare (type (unsigned-byte 32) first))
                     (if (= first 0)
                         (wrap 32 (lognot rc-codec-no-room))
                         (progn (setf (aref *gsv-pool-first* slot) first (aref *gsv-pool-count* slot) count
                                      (aref *gsv-pool-kind* slot) kind (aref *gsv-pool-extent* slot) extent)
                                first)))))))))

(defmacro gsv-pool-answer (image form)
  "IMAGE from GSV-POOL-CREATE's FORM -> the result"
  (let ((r (gensym "R")))
    `(let ((,r (gsv-pool-create ,@form)))
       (declare (type (unsigned-byte 32) ,r))
       (if (logbitp 31 ,r) (wrap 32 (lognot ,r)) (progn (setq ,image ,r) rc-ok)))))

(defun gsv-pool-destroy (image)
  "the pool whose first image is IMAGE goes -> the result"
  (declare (type (unsigned-byte 32) image))
  (let ((i (gsv-pool-of image)))
    (declare (type (unsigned-byte 32) i))
    (if (or (= i gsv-pools) (/= (aref *gsv-pool-first* i) image))
        rc-codec-not-found
        (progn (setf (aref *gsv-pool-first* i) 0 (aref *gsv-pool-count* i) 0) rc-ok))))

(defun gsv-cpu-descriptor (image d)
  "IMAGE's CPU descriptor, 16 words, into the reply's data at D -> the result"
  (declare (type (unsigned-byte 32) image d))
  (let ((i (gsv-pool-of image)))
    (declare (type (unsigned-byte 32) i))
    (if (= i gsv-pools)
        rc-codec-not-found
        (let* ((kind (aref *gsv-pool-kind* i)) (extent (aref *gsv-pool-extent* i))
               (pitch (gsv-video-pitch kind extent)) (rows (gsv-video-rows extent))
               (at (* (- image (aref *gsv-pool-first* i)) (gsv-video-image-bytes kind extent))))
          (declare (type (unsigned-byte 32) kind extent) (type (unsigned-byte 64) pitch rows at))
          (dotimes (k 16) (out-put (+ d (* 8 k)) 8 0))
          (out-put d 8 (logior (cond ((gsv-nv12-p kind) #xA) ((or (= kind 2) (= kind 5)) 9) (t 8)) (ash extent 32)))
          (out-put (+ d 8) 8 (wrap 64 (logior at (ash (* pitch rows) 32))))
          (out-put (+ d 16) 8 pitch)
          (when (gsv-nv12-p kind)
            (out-put (+ d 24) 8 (wrap 64 (logior (+ at (* pitch rows))
                                                 (ash (* pitch (gsv-video-chroma-rows kind extent)) 32))))
            (out-put (+ d 32) 8 pitch))
          rc-ok))))

;;; ---- the interfaces -------------------------------------------------------------------------------------------

;; am's ISelfController GetGraphicsSupervisor (2000): on the Switch 2, a session of the supervisor; on the Switch,
;; a command that its console does not have, refused by name (+AM-GRAPHICS-SUPERVISOR+ and *AM-GSV-OTHER*,
;; params.lisp). The machine's constant picks the body when it is made: no run-time test. am.lisp has the other bodies
(defmacro am-graphics-supervisor (var)
  (if (= +am-graphics-supervisor+ 1)
      `(gsv-session ,var "nn::gsv::UserSession")
      `(progn (setq *ipc-unknown* (+ *ipc-unknown* 1))
              (when (ipc-say-once (logior (ash (+ (aref *obj-iface* self) 1) 16) 2000))
                (ipc-say 1 "am: refused: ISelfController cmd 2000 (GetGraphicsSupervisor): " ,*am-gsv-other*
                         " -> UnknownMethodId"))
              rc-sf-unknown-method)))

(defservice amself "nn::am::service::ISelfController"
  (get-graphics-supervisor (am-graphics-supervisor session)))

(defservice gsvu "nn::gsv::UserSession"
  (boot-with-remote-memory rc-ok)
  (set-current-process-handle rc-ok)
  (create-context rc-ok)
  (create-native-memory
   (let ((size (wr64 (+ request 4))))
     (declare (type (unsigned-byte 64) size))
     (cond ((or (= size 0) (/= (logand size #xFFF) 0)) rc-invalid-size)
           ((>= (+ *gsv-memories* 1) gsv-handles) rc-invalid-current-memory)
           (t (setq *gsv-memories* (+ *gsv-memories* 1) memory-handle *gsv-memories*)
              (setf (aref *gsv-mem-size* memory-handle) size (aref *gsv-mem-cpu* memory-handle) 0)
              rc-ok))))
  (destroy-native-memory
   (when (< memory-handle gsv-handles)
     (setf (aref *gsv-mem-size* memory-handle) 0 (aref *gsv-mem-cpu* memory-handle) 0
           (aref *gsv-mem-bound* memory-handle) 0))
   rc-ok)
  (bind-native-memory-to-cpu
   (if (= (wr64 offset) 0) (gsv-bind memory-handle (wr64 address) (wr64 size)) rc-invalid-current-memory))
  (boot-native-memory-management (setq attributes 0) rc-ok)
  (get-post-boot-mode (setq mode 0) rc-ok)
  (create-syncpt-context rc-ok)
  (initialize-syncpt-context (gsv-session session "nn::gsv::SyncptSession"))
  (bind-syncpoint-memory (gsv-bind-syncpoint-memory rw ro request-event completed-event))
  (create-display-context rc-ok)
  (finalize-display-context rc-ok)
  (initialize-display-context (gsv-session session "nn::vi2::IVi2Session"))
  (set-display-layer-image
   (if (and (/= layer-id 0) (/= image-handle 0) (<= image-handle *gsv-images*)) rc-ok rc-invalid-current-memory))
  (create-gpu-context rc-ok)
  (initialize-gpu-context rc-ok)
  (bind-native-memory (gsv-bind (wr32 request) (wr64 (+ request 4)) (wr64 (+ request 12))))
  (create-native-image
   (let ((m (wr32 (+ request #x44))))
     (declare (type (unsigned-byte 32) m))
     (if (not (gsv-memory-p m))
         rc-invalid-current-memory
         (let ((first (gsv-images-reserve 1)))
           (declare (type (unsigned-byte 32) first))
           (if (= first 0)
               rc-invalid-current-memory
               (progn
                 (setf (aref *gsv-img-mem* first) m
                       (aref *gsv-img-bhl* first) (wr32 (+ request #x10))
                       (aref *gsv-img-pitch* first) (wrap 32 (* (wr32 (+ request #x14)) 64)))
                 (setq image-handle first)
                 rc-ok))))))
  (exists-address-space rc-ok)
  (calculate-native-image-size
   (setq size (gsv-image-size preference))
   (if (= size 0) rc-invalid-size rc-ok))
  (create-gpu-session-with-remote-memory (gsv-session session "nn::gsv::GpuSession"))
  ;; nn::camera::sdk::CreateCameraContext sends 601, then 602, and a game stops if they fail: the context exists
  ;; whether or not a camera does
  (create-camera-context rc-ok)
  (initialize-camera-context (gsv-session session "nn::gsv::CameraSession"))
  (destroy-camera-context rc-ok)
  (initialize-video-decoder rc-ok)
  (finalize-video-decoder rc-ok)
  (open-video-decoder-context (gsv-session context "nn::gsv::INativeVideoContext" 0))
  (open-video-decoder-context-with-flag (gsv-session context "nn::gsv::INativeVideoContext" 0))
  (open-video-decoder-context-with-version (gsv-session context "nn::gsv::INativeVideoContext" 0))
  (initialize-video-encoder rc-ok)
  (finalize-video-encoder rc-ok)
  (open-video-encoder-context (gsv-session context "nn::gsv::INativeVideoContext" 1))
  (create-video-image-pool (gsv-pool-answer image (preference count memory-handle)))
  (destroy-video-image-pool (gsv-pool-destroy image))
  (query-video-image (gsv-cpu-descriptor image descriptor))
  (calculate-video-image-requirements (gsv-requirements size alignment preference count))
  (create-chat-context rc-ok)
  (initialize-chat-context (gsv-session session "nn::gsv::ChatSession"))
  (destroy-chat-context rc-ok)
  (create-chat-image-pool (gsv-pool-answer image (preference count memory-handle)))
  (destroy-chat-image-pool (gsv-pool-destroy image))
  (calculate-chat-image-requirements (gsv-requirements size alignment preference count))
  (create-graphics-frame-context rc-ok)
  (initialize-graphics-frame-context rc-ok)
  (open-graphics-frame-session (gsv-session session "nn::gsv::GraphicsFrameSession"))
  (create-nv-drv2-user-session-with-remote-memory (gsv-session session "nns::nvdrv::INvDrvServices"))
  (calculate-inter-module-image-requirements
   (setq size (gsv-image-size-n preference count) alignment 4096)
   (if (= size 0) rc-invalid-size rc-ok)))

(defservice gsvcam "nn::gsv::CameraSession"
  ;; the device handle of the camera that NAME names ("Default"), which the SDK gives back in its calls on that
  ;; camera: none comes while no camera is plugged in, so the value is the session's choice
  (initialize (setq device 0) rc-ok)
  (finalize rc-ok)
  ;; the module attaches it as a system event as it starts: with no camera, nothing changes to signal it
  (get-event (gsv-event event 0)))

(defservice gsvframe "nn::gsv::GraphicsFrameSession"
  (ping (setq echo token) rc-ok)
  ;; the GPU time the application used between two points, which nothing here measures
  (query-application-gpu-time-span (setq span 0) rc-ok))

(defservice gsvchat "nn::gsv::ChatSession"
  (get-event-id (setq id 0) rc-ok)
  (get-event (gsv-event event 0)))

(defservice gsvsync "nn::gsv::SyncptSession"
  (ping (setq echoed-tick tick) rc-ok)
  (allocate-syncpoint (setq id (nv-syncpt-alloc)) rc-ok)
  (set-syncpoint-limit rc-ok)
  (get-event
   (if (>= slot gsv-sync-waits)
       rc-out-of-handles
       (progn
         (when (/= (aref *gsv-sync-ev* slot) event-max)
           (event-unref (aref *gsv-sync-ev* slot)))
         (let ((e (event-new 0)))
           (declare (type (unsigned-byte 32) e))
           (if (= e event-max)
               (progn (setf (aref *gsv-sync-ev* slot) event-max) rc-out-of-handles)
               (let ((h (event-new-handle e)))
                 (declare (type (unsigned-byte 32) h))
                 (if (= h 0)
                     (progn (event-unref e) (setf (aref *gsv-sync-ev* slot) event-max) rc-out-of-handles)
                     (progn (setf (aref *gsv-sync-ev* slot) e) (setq event h) rc-ok))))))))
  (query-counter
   (setq value (maxwell-syncpt-read (wrap 32 (lognot id))) reserved 0)
   rc-ok)
  (arm-wait
   (let ((slot (wr32 request))
         (sp (wrap 32 (lognot (wr32 (+ request 4)))))
         (thresh (wr32 (+ request 8))))
     (declare (type (unsigned-byte 32) slot sp thresh))
     (if (>= slot gsv-sync-waits)
         rc-out-of-handles
         (let ((e (aref *gsv-sync-ev* slot)))
           (declare (type (unsigned-byte 32) e))
           (setf (aref *gsv-sync-id* slot) sp
                 (aref *gsv-sync-thresh* slot) thresh)
           (when (/= e event-max) (event-clear e))
           (if (maxwell-syncpt-reached-p sp thresh)
               (progn
                 (setf (aref *gsv-sync-armed* slot) 0)
                 (when (/= e event-max) (event-signal e)))
               (setf (aref *gsv-sync-armed* slot) 1))
           rc-ok))))
  (cancel-wait
   (if (>= slot gsv-sync-waits)
       rc-out-of-handles
       (let ((e (aref *gsv-sync-ev* slot)))
         (declare (type (unsigned-byte 32) e))
         (setf (aref *gsv-sync-armed* slot) 0)
         (when (/= e event-max) (event-signal e))
         rc-ok))))

(defservice gsvgpu "nn::gsv::GpuSession"
  (get-event-id-range (setq min-id 0 max-id 32) rc-ok)
  (create-event (gsv-event event 1))
  (request-k-user-worker-session rc-ok)
  (get-k-user-worker-session (gsv-session session "nn::gsv::KUserWorkerSession"))
  (create-gpu-address-space (setq address-space 1) rc-ok)
  (create-graphics-device (setq device-type 1) rc-ok)
  (get-user-partition-gpu-address (setq min-address #x8000000 max-address #xC000000000) rc-ok)
  (get-gsv-partition-gpu-address (setq min-address #xC000000000 max-address #x10000000000) rc-ok)
  (query-user-partition-gpu-address-range-list
   (setq count 1)
   (dotimes (k 8) (out-put (+ ranges (* k 8)) 8 0))
   (out-put ranges 8 #x8000000)
   (out-put (+ ranges 8) 8 #xC000000000)
   rc-ok))

(defservice gsvkuser "nn::gsv::KUserWorkerSession"
  (create-gpu-memory
   (let ((start (wr64 request))
         (end (wr64 (+ request 8))))
     (declare (type (unsigned-byte 64) start end))
     (if (or (> start end) (/= (logand start #xFFF) 0) (/= (logand end #xFFF) #xFFF)
             (>= end (ash 1 +aspace-bits+)))
         rc-invalid-address
         (let ((size (+ (- end start) 1)))
           (declare (type (unsigned-byte 64) size))
           (cond ((not (vm-gpu-sharable-p start size)) rc-invalid-current-memory)
                 ((>= (+ *gsv-gpu-memories* 1) gsv-handles) rc-invalid-current-memory)
                 (t (setq *gsv-gpu-memories* (+ *gsv-gpu-memories* 1) memory-handle *gsv-gpu-memories*)
                    (setf (aref *gsv-gpu-start* memory-handle) start
                          (aref *gsv-gpu-end* memory-handle) (+ end 1))
                    rc-ok))))))
  (destroy-gpu-memory
   (when (< memory-handle gsv-handles)
     (setf (aref *gsv-gpu-start* memory-handle) 0 (aref *gsv-gpu-end* memory-handle) 0))
   rc-ok)
  (normal-map-gpu-memory4-k
   (let ((as (wr32 request))
         (gva (wr64 (+ request 4)))
         (end (wr64 (+ request 12)))
         (mem (wr32 (+ request 20)))
         (off (wr64 (+ request 24))))
     (declare (type (unsigned-byte 32) as mem) (type (unsigned-byte 64) gva end off))
     (cond ((or (/= as 1) (= mem 0) (>= mem gsv-handles)
                (<= (aref *gsv-gpu-end* mem) (aref *gsv-gpu-start* mem)))
            rc-invalid-current-memory)
           ((or (> gva end) (/= (logand gva #xFFF) 0) (/= (logand end #xFFF) #xFFF)
                (>= end (ash 1 +gmmu-va-bits+)))
            rc-invalid-address)
           (t (let ((size (+ (- end gva) 1))
                    (msize (- (aref *gsv-gpu-end* mem) (aref *gsv-gpu-start* mem))))
                (declare (type (unsigned-byte 64) size msize))
                (if (or (> off msize) (> size (- msize off)))
                    rc-invalid-size
                    (progn (gmmu-map gva (+ (aref *gsv-gpu-start* mem) off) size 0) rc-ok)))))))
  (normal-modify-gpu-memory4-k rc-ok)
  (normal-unmap-gpu-memory4-k rc-ok)
  (create-sparse-region rc-ok)
  (destroy-sparse-region rc-ok)
  (execute-sparse-map-requests
   (dotimes (i out-size) (ww8 (+ out i) 0))
   (setq processed 0)
   rc-ok))

;;; ---- the Ounce display session (nn::vi2::IVi2Session, [SCARLETNX] gsv.c) ------------------------------------

(defun vi2-display-index (name)
  "display index 0..3 for NAME (default, player1..3), or VI2-DISPLAYS"
  (declare (type (unsigned-byte 64) name))
  (cond ((= name +vi2-default-display+) 0)
        ((= name #x0031726579616C70) 1)
        ((= name #x0032726579616C70) 2)
        ((= name #x0033726579616C70) 3)
        (t vi2-displays)))

(defun vi2-client-index (token)
  "client slot 0..15 for TOKEN (/= 0), or VI2-CLIENTS"
  (declare (type (unsigned-byte 64) token))
  (if (= token 0)
      vi2-clients
      (dotimes (i vi2-clients vi2-clients)
        (when (= (aref *vi2-cl-token* i) token) (return i)))))

(defun vi2-register-monitor (request kind)
  (declare (type (unsigned-byte 64) request) (type (unsigned-byte 8) kind))
  (let ((d (vi2-display-index (wr64 request)))
        (g (wr32 (+ request 8))))
    (declare (type (unsigned-byte 32) d g))
    (if (or (>= g vi2-groups) (= d vi2-displays) (= (aref *vi2-grp-ev* g) event-max))
        rc-vi2-not-found
        (progn
          (if (= kind 0)
              (setf (aref *vi2-grp-vsync* g) 1)
              (event-signal (aref *vi2-grp-ev* g)))
          (when (= kind 1) (setf (aref *vi2-grp-refresh* g) 1))
          (when (= kind 2) (setf (aref *vi2-grp-hdr* g) 1))
          rc-ok))))

(defun vi2-unregister-monitor (request kind)
  (declare (type (unsigned-byte 64) request) (type (unsigned-byte 8) kind))
  (let ((d (vi2-display-index (wr64 request)))
        (g (wr32 (+ request 8))))
    (declare (type (unsigned-byte 32) d g))
    (if (or (>= g vi2-groups) (= d vi2-displays))
        rc-vi2-not-found
        (progn
          (setf (aref *vi2-grp-vsync* g) 0)
          (when (= kind 1) (setf (aref *vi2-grp-refresh* g) 0))
          (when (= kind 2) (setf (aref *vi2-grp-hdr* g) 0))
          rc-ok))))

(defun gsv-vi2-vsync-tick ()
  "signal every VI2 request group registered for the display vsync"
  (dotimes (i vi2-groups)
    (when (and (= (aref *vi2-grp-vsync* i) 1) (/= (aref *vi2-grp-ev* i) event-max))
      (event-signal (aref *vi2-grp-ev* i))))
  nil)

(defun gsv-vi2-frames-check ()
  "show any pending VI2 client buffer present whose syncpoint fence is reached"
  (dotimes (k vi2-presents)
    (when (and (= (aref *vi2-p-used* k) 1)
               (maxwell-syncpt-reached-p (aref *vi2-p-fid* k) (aref *vi2-p-fval* k)))
      (let* ((cpu (aref *vi2-p-cpu* k))
             (limit (aref *vi2-p-bytes* k))
             (cbytes (if (and (/= cpu 0) (> limit 0) (vm-mapped cpu limit)) limit 0))
             (w (aref *vi2-p-w* k))
             (h (aref *vi2-p-h* k))
             (cl (aref *vi2-p-client* k))
             (slot (aref *vi2-p-slot* k)))
        (declare (type (unsigned-byte 64) cpu limit) (type (unsigned-byte 32) cbytes w h cl slot))
        (mx-show-buffer cpu w h (aref *vi2-p-pitch* k) 3 (aref *vi2-p-bhl* k) 1 0 0 w h 0 (wrap 32 cbytes))
        (gsv-count-shown)
        (when (and (> cl 0) (<= cl vi2-clients))
          (let* ((ci (- cl 1))
                 (bit (aref *vi2-cl-notif* ci))
                 (wi (ash bit -5)))
            (declare (type (unsigned-byte 32) ci bit wi))
            (setf (aref *vi2-cl-avail* ci) (logior (aref *vi2-cl-avail* ci) (ash 1 slot)))
            (when (< wi 32)
              (setf (aref *vi2-notifs* wi) (logior (aref *vi2-notifs* wi) (ash 1 (logand bit 31)))))
            (when (/= *vi2-event* event-max) (event-signal *vi2-event*))))
        (setf (aref *vi2-p-used* k) 0))))
  nil)

(defservice gsvvideo "nn::gsv::INativeVideoContext"
  (create-codec (gsv-session codec "nn::gsv::INativeVideoCodec" (aref *obj-data* self))))

(defservice vi2 "nn::vi2::IVi2Session"
  (get-notification-limit (setq limit 0) rc-ok)
  (get-session-limit (setq limit 0) rc-ok)
  (get-request-group-limit (setq limit 7) rc-ok)
  (get-notification-event
   (when (= *vi2-event* event-max) (setq *vi2-event* (event-new 0)))
   (if (= *vi2-event* event-max)
       rc-out-of-handles
       (let ((h (event-new-handle *vi2-event*)))
         (declare (type (unsigned-byte 32) h))
         (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok)))))
  (release-notification-event rc-ok)
  (get-notifications
   (if (< out-size 128)
       rc-vi2-buffer-too-small
       (progn
         (dotimes (i 32)
           (ww32 (+ out (* i 4)) (aref *vi2-notifs* i))
           (setf (aref *vi2-notifs* i) 0))
         (when (/= *vi2-event* event-max) (event-clear *vi2-event*))
         rc-ok)))
  (create-request-group-event
   (let ((g (wr32 request)))
     (declare (type (unsigned-byte 32) g))
     (cond ((>= g vi2-groups) rc-vi2-out-of-resource)
           (t (when (= (aref *vi2-grp-ev* g) event-max)
                (setf (aref *vi2-grp-ev* g) (event-new 0)))
              (if (= (aref *vi2-grp-ev* g) event-max)
                  rc-out-of-handles
                  (let ((h (event-new-handle (aref *vi2-grp-ev* g))))
                    (declare (type (unsigned-byte 32) h))
                    (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok))))))))
  (duplicate-request-group-event
   (let ((g (wr32 request)))
     (declare (type (unsigned-byte 32) g))
     (if (or (>= g vi2-groups) (= (aref *vi2-grp-ev* g) event-max))
         rc-vi2-not-found
         (let ((h (event-new-handle (aref *vi2-grp-ev* g))))
           (declare (type (unsigned-byte 32) h))
           (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok))))))
  (configure-request-groups rc-ok)
  (open-display
   (let* ((name (wr64 request))
          (flags (wr32 (+ request 8)))
          (d (vi2-display-index name)))
     (declare (type (unsigned-byte 64) name) (type (unsigned-byte 32) flags d))
     (if (or (= d vi2-displays) (and (= name +vi2-default-display+) (/= flags 1)))
         rc-vi2-not-found
         (progn (setf (aref *vi2-disp-refs* d) (+ (aref *vi2-disp-refs* d) 1)) rc-ok))))
  (close-display
   (let ((d (vi2-display-index (wr64 request))))
     (declare (type (unsigned-byte 32) d))
     (if (or (= d vi2-displays) (= (aref *vi2-disp-refs* d) 0))
         rc-vi2-not-found
         (progn (setf (aref *vi2-disp-refs* d) (- (aref *vi2-disp-refs* d) 1)) rc-ok))))
  (get-display-refresh-rate
   (if (= (vi2-display-index (wr64 request)) vi2-displays)
       rc-vi2-not-found
       (progn (setq rate 1) rc-ok)))
  (get-hdr-status
   (if (= (vi2-display-index (wr64 request)) vi2-displays)
       rc-vi2-not-found
       (progn (setq format 1 peak 0) rc-ok)))
  (get-hdr-paper-white
   (if (= (vi2-display-index (wr64 request)) vi2-displays)
       rc-vi2-not-found
       (progn (setq paper-white 0) rc-ok)))
  (get-buffer-max-resolution
   (if (= (vi2-display-index (wr64 request)) vi2-displays)
       rc-vi2-not-found
       (progn (setq resolution (if (= *am-tv-2160* 1) 8 2)) rc-ok)))
  (get-display-mode-capability
   (setq refresh-rates 1 hdr-formats 1 refresh-rates2 0)
   rc-ok)
  (open-endpoint
   (let* ((d (vi2-display-index (wr64 request)))
          (ep (wr64 (+ request 8)))
          (tok (wr64 (+ request 16))))
     (declare (type (unsigned-byte 32) d) (type (unsigned-byte 64) ep tok))
     (if (or (/= ep +vi2-default-display+) (= d vi2-displays) (= (vi2-client-index tok) vi2-clients)
             (/= (aref *vi2-disp-endpoint* d) 0))
         rc-vi2-not-found
         (progn (setf (aref *vi2-disp-endpoint* d) (wrap 32 tok)) rc-ok))))
  (close-endpoint
   (let* ((d (vi2-display-index (wr64 request)))
          (ep (wr64 (+ request 8))))
     (declare (type (unsigned-byte 32) d) (type (unsigned-byte 64) ep))
     (if (or (/= ep +vi2-default-display+) (= d vi2-displays) (= (aref *vi2-disp-endpoint* d) 0))
         rc-vi2-not-found
         (progn (setf (aref *vi2-disp-endpoint* d) 0) rc-ok))))
  (register-client-state
   (let ((tok (wr64 request))
         (first (wr32 (+ request 8)))
         (second (wr32 (+ request 12))))
     (declare (type (unsigned-byte 64) tok) (type (unsigned-byte 32) first second))
     (if (or (= tok 0) (>= first 32) (>= second 32) (= first second) (/= (vi2-client-index tok) vi2-clients))
         rc-vi2-invalid-argument
         (let ((slots (logior (ash 1 first) (ash 1 second))))
           (declare (type (unsigned-byte 32) slots))
           (if (/= (logand *vi2-client-slots* slots) 0)
               rc-vi2-out-of-resource
               (let ((ci (dotimes (i vi2-clients vi2-clients) (when (= (aref *vi2-cl-token* i) 0) (return i)))))
                 (declare (type (unsigned-byte 32) ci))
                 (if (= ci vi2-clients)
                     rc-vi2-out-of-resource
                     (progn
                       (setf (aref *vi2-cl-token* ci) tok
                             (aref *vi2-cl-slots* ci) slots
                             (aref *vi2-cl-avail* ci) #x7FFF
                             (aref *vi2-cl-notif* ci) second
                             (aref *vi2-cl-disp* ci) 0)
                       (setq *vi2-client-slots* (logior *vi2-client-slots* slots))
                       rc-ok))))))))
  (unregister-client-state
   (let* ((tok (wr64 request))
          (ci (vi2-client-index tok)))
     (declare (type (unsigned-byte 64) tok) (type (unsigned-byte 32) ci))
     (if (= ci vi2-clients)
         rc-vi2-not-found
         (progn
           (setq *vi2-client-slots* (logand *vi2-client-slots* (lognot (aref *vi2-cl-slots* ci))))
           (dotimes (i vi2-displays)
             (when (= (aref *vi2-disp-endpoint* i) (wrap 32 tok))
               (setf (aref *vi2-disp-endpoint* i) 0)))
           (setf (aref *vi2-cl-token* ci) 0)
           rc-ok))))
  (get-client-availability
   (let ((ci (vi2-client-index (wr64 request))))
     (declare (type (unsigned-byte 32) ci))
     (if (= ci vi2-clients)
         rc-vi2-not-found
         (progn (setq available (aref *vi2-cl-avail* ci)) rc-ok))))
  (cancel-client-buffer
   (let ((ci (vi2-client-index (wr64 request)))
         (slot (logand (wr32 (+ request 8)) #xFF)))
     (declare (type (unsigned-byte 32) ci slot))
     (if (or (= ci vi2-clients) (>= slot 15))
         rc-vi2-not-found
         (progn
           (setf (aref *vi2-cl-avail* ci) (logior (aref *vi2-cl-avail* ci) (ash 1 slot)))
           (setq available (aref *vi2-cl-avail* ci) reserved 0)
           rc-ok))))
  (present-client-buffer
   (let* ((tok (wr64 request))
          (slot (logand (wr32 (+ request 8)) #xFF))
          (image (wr32 (+ request 12)))
          (dims (wr32 (+ request 20)))
          (fid (wrap 32 (lognot (wr32 (+ request #x50)))))
          (fval (wr32 (+ request #x58)))
          (ci (vi2-client-index tok))
          (w (+ (logand dims #xFFFF) 1))
          (h (+ (ash dims -16) 1)))
     (declare (type (unsigned-byte 64) tok)
              (type (unsigned-byte 32) slot image dims fid fval ci w h))
     (cond ((or (= ci vi2-clients) (>= slot 15) (= image 0) (> image *gsv-images*)) rc-vi2-not-found)
           ((or (= (aref *gsv-img-mem* image) 0)
                (= (aref *gsv-mem-cpu* (aref *gsv-img-mem* image)) 0)
                (= w 0) (= h 0))
            rc-vi2-not-found)
           (t
            (let ((pk (dotimes (i vi2-presents vi2-presents) (when (= (aref *vi2-p-used* i) 0) (return i)))))
              (declare (type (unsigned-byte 32) pk))
              (if (= pk vi2-presents)
                  rc-vi2-out-of-resource
                  (let ((mem (aref *gsv-img-mem* image)))
                    (declare (type (unsigned-byte 32) mem))
                    (setf (aref *vi2-cl-avail* ci) (logand (aref *vi2-cl-avail* ci) (lognot (ash 1 slot)))
                          (aref *vi2-p-used* pk) 1
                          (aref *vi2-p-cpu* pk) (aref *gsv-mem-cpu* mem)
                          (aref *vi2-p-bytes* pk) (aref *gsv-mem-bound* mem)
                          (aref *vi2-p-w* pk) w
                          (aref *vi2-p-h* pk) h
                          (aref *vi2-p-pitch* pk) (aref *gsv-img-pitch* image)
                          (aref *vi2-p-bhl* pk) (aref *gsv-img-bhl* image)
                          (aref *vi2-p-client* pk) (+ ci 1)
                          (aref *vi2-p-slot* pk) slot
                          (aref *vi2-p-fid* pk) fid
                          (aref *vi2-p-fval* pk) fval)
                    (setq available (aref *vi2-cl-avail* ci) reserved 0)
                    (gsv-vi2-frames-check)
                    rc-ok)))))))
  (bind-client-display
   (let ((ci (vi2-client-index (wr64 request)))
         (name (wr64 (+ request 8))))
     (declare (type (unsigned-byte 32) ci) (type (unsigned-byte 64) name))
     (let ((d (vi2-display-index name)))
       (declare (type (unsigned-byte 32) d))
       (if (or (= ci vi2-clients) (= d vi2-displays) (= (aref *vi2-disp-refs* d) 0))
           rc-vi2-not-found
           (progn (setf (aref *vi2-cl-disp* ci) name) rc-ok)))))
  (unbind-client-display
   (let ((ci (vi2-client-index (wr64 request))))
     (declare (type (unsigned-byte 32) ci))
     (if (= ci vi2-clients)
         rc-vi2-not-found
         (progn (setf (aref *vi2-cl-disp* ci) 0) rc-ok))))
  (register-display-event-monitor (vi2-register-monitor request 0))
  (unregister-display-event-monitor (vi2-unregister-monitor request 0))
  (register-refresh-rate-monitor (vi2-register-monitor request 1))
  (unregister-refresh-rate-monitor (vi2-unregister-monitor request 1))
  (register-hdr-status-monitor (vi2-register-monitor request 2))
  (unregister-hdr-status-monitor (vi2-unregister-monitor request 2))
  (register-display-monitor267 (vi2-register-monitor request 3))
  (unregister-display-monitor268 (vi2-unregister-monitor request 3))
  (register-buffer-max-resolution-monitor (vi2-register-monitor request 4))
  (unregister-buffer-max-resolution-monitor (vi2-unregister-monitor request 4))
  (register-display-monitor271 (vi2-register-monitor request 5))
  (unregister-display-monitor272 (vi2-unregister-monitor request 5))
  (set-display-refresh-rate-capability
   (let ((name (wr64 request))
         (value (wr64 (+ request 8)))
         (mask (wr64 (+ request 16))))
     (declare (type (unsigned-byte 64) name value mask))
     (if (= (vi2-display-index name) vi2-displays)
         rc-vi2-not-found
         (progn
           (when (= name +vi2-default-display+)
             (setq *vi2-rates-on* (logior (logand *vi2-rates-on* (lognot mask)) (logand value mask) 1)))
           rc-ok))))
  (set-client-output-encoding
   (if (= (vi2-client-index (wr64 request)) vi2-clients) rc-vi2-not-found rc-ok))
  (set-client-output-levels
   (if (= (vi2-client-index (wr64 request)) vi2-clients) rc-vi2-not-found rc-ok))
  (get-display-refresh-rate-bits
   (if (= (vi2-display-index (wr64 request)) vi2-displays)
       rc-vi2-not-found
       (progn (setq rate 1) rc-ok))))

;;; ---- the fallbacks ---------------------------------------------------------------------------------------------

;; a command the camera's interface does not declare: no camera is plugged in, said once
(defun gsv-camera-none (o)
  (declare (type (unsigned-byte 32) o))
  (when (ipc-say-once (logior (ash (+ (aref *obj-iface* o) 1) 16) (logand *rq-cmd* #xFFFF)))
    (ipc-say 1 "gsv: camera cmd " (udec *rq-cmd*) ": no camera is plugged in, DeviceNotDetected"))
  rc-camera-device-not-detected)

(defun gsv-unknown (o)
  (declare (type (unsigned-byte 32) o))
  (ipc-unknown o))

(defipc-fallback "gsv_camera_none" gsv-camera-none)
(defipc-fallback "gsv_user_unknown" gsv-unknown)
(defipc-fallback "gsv_kuser_unknown" gsv-unknown)
