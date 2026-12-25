;;;; gsv.lisp - the Switch 2's graphics supervisor (gsv), its sessions, the camera, and the native video's pools.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/gsv.c, native_video.c and
;;;; native_video_core.c ([SCARLETNX] at 6954af42). CalculateNativeImageSize's
;;;; layout is the one ScarletNX takes from Eden's PR #4588 (GPL-2.0-or-later):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's gsv.swipc and native_video.swipc first declared them
;;;; (src/os/horizon/ipc/ifaces.lisp). gsv is a TIPC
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
;;;;     256), 32 pools; QueryVideoImage the CPU descriptor of an image,
;;;;     QueryNativeImage (428) the GPU descriptor, and MapNativeImage (426)
;;;;     and UnmapNativeImage (427) refcounted 64 KiB-aligned GPU mappings
;;;;     in the supervisor's partition (0xC000000000 to 0x10000000000, 64
;;;;     slots, kept across pool/memory destroy until 427).
;;;;     The codec's results are module 111's, 3001 to 3004 (the names are
;;;;     ScarletNX's).
;;;;
;;;; All UserSession commands (including 1111..1113 graphics frame modes and
;;;; 1501..1502 inter-module image context flags, UNVERIFIED) track HLE state.
;;;; INativeVideoCodec (3, 6, 8, 101, 109, 115, 200, 201, 207, 210, 212,
;;;; 213, 311, 314) is ported (HLE syncpoint/queue/fence state without a
;;;; host video decoder; UNVERIFIED). A command that no interface declares is
;;;; refused (UnknownMethodId), as ScarletNX's gsv_user_unknown and
;;;; gsv_kuser_unknown do after their log.

(in-package :os.horizon.service)

(defconstant rc-camera-device-not-detected #x7C4)    ; 452-3 DeviceNotDetected
(defconstant rc-codec-bad-argument #x17726F)         ; 111-3001
(defconstant rc-codec-bad-state #x17746F)            ; 111-3002
(defconstant rc-codec-not-found #x17766F)            ; 111-3003
(defconstant rc-codec-no-room #x17786F)              ; 111-3004
(defconstant rc-codec-input-full #x1C266F)           ; 111-3603
(defconstant rc-codec-output-empty #x1C286F)         ; 111-3604

(defconstant rc-vi2-out-of-resource #x809)             ; 9-4 OutOfResource
(defconstant rc-vi2-invalid-argument #xA09)            ; 9-5 InvalidArgument
(defconstant rc-vi2-buffer-too-small #xC09)            ; 9-6 BufferTooSmall
(defconstant rc-vi2-not-found #xE09)                   ; 9-7 NotFound

(defconstant gsv-handles 4096)                       ; the native memories and images, each (ScarletNX's GSV_HANDLES)
(defconstant gsv-pools 32)                           ; the video image pools (ScarletNX's NVIDEO_POOLS)
(defconstant gsv-maps 64)                            ; GPU mappings of native images (ScarletNX's NVIDEO_MAPS)
(defconstant +nvideo-va-first+ #xC000000000)         ; supervisor GPU partition start (ScarletNX's NVIDEO_VA_FIRST)
(defconstant +nvideo-va-end+ #x10000000000)          ; supervisor GPU partition end (ScarletNX's NVIDEO_VA_END)
(defconstant gsv-sync-waits 63)                      ; armed syncpoint wait slots (ScarletNX's GSV_SYNC_WAITS)
(defconstant gsv-sync-slots 192)                     ; syncpoint cache value slots
(defconstant vi2-displays 4)                         ; "default", "player1", "player2", "player3"
(defconstant vi2-clients 16)                         ; max registered VI2 clients
(defconstant vi2-groups 8)                           ; max VI2 request groups
(defconstant vi2-presents 16)                        ; pending VI2 client buffer presents
(defconstant +vi2-default-display+ #x00746C7561666564) ; "default"

;; INativeVideoCodec (ScarletNX native_video.h, UNVERIFIED)
(defconstant nvideo-codecs 8)
(defconstant nvideo-images 16)
(defconstant nvideo-inputs 16)
(defconstant nvideo-outputs 16)
(defconstant nvideo-props 16)
(defconstant nvideo-new 0)
(defconstant nvideo-initialized 1)
(defconstant nvideo-configured 2)
(defconstant nvideo-mime-none 0)
(defconstant nvideo-mime-vp9 1)
(defconstant nvideo-mime-vp8 2)
(defconstant nvideo-mime-h264 3)
(defconstant nvideo-mime-av1 4)

(declaim (type (unsigned-byte 32) *gsv-memories* *gsv-images* *gsv-gpu-memories*
               *gsv-sync-req-ev* *gsv-sync-comp-ev* *vi2-event* *vi2-client-slots*
               *gsv-frame-length-mode* *gsv-frame-restart-mode* *gsv-frame-timeslice-mode*)
         (type (unsigned-byte 8) *gsv-decoder-ready* *gsv-encoder-ready*
               *gsv-frame-ctx-created* *gsv-frame-ctx-init* *gsv-im-ctx-created* *gsv-im-ctx-init*)
         (type (unsigned-byte 64) *gsv-sync-rw* *gsv-sync-ro* *vi2-rates-on* *gsv-map-va*)
         (type (simple-array (unsigned-byte 64) (4096)) *gsv-mem-size* *gsv-mem-cpu* *gsv-mem-bound*
               *gsv-gpu-start* *gsv-gpu-end*)
         (type (simple-array (unsigned-byte 32) (4096)) *gsv-img-mem* *gsv-img-pitch* *gsv-img-bhl*)
         (type (simple-array (unsigned-byte 32) (32)) *gsv-pool-first* *gsv-pool-count* *gsv-pool-kind*
               *gsv-pool-extent* *vi2-notifs*)
         (type (simple-array (unsigned-byte 64) (32)) *gsv-pool-cpu*)
         (type (simple-array (unsigned-byte 32) (64)) *gsv-map-img* *gsv-map-as* *gsv-map-refs*)
         (type (simple-array (unsigned-byte 64) (64)) *gsv-map-addr* *gsv-map-size*)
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
         (type (simple-array (unsigned-byte 64) (16)) *vi2-p-cpu* *vi2-p-bytes*)
         (type (simple-array (unsigned-byte 32) (8)) *nv-c-obj* *nv-c-codec* *nv-c-infmt* *nv-c-outfmt*
               *nv-c-mime* *nv-c-tmem* *nv-c-w* *nv-c-h* *nv-c-fps* *nv-c-cap* *nv-c-ev* *nv-c-syncpt*
               *nv-c-issued* *nv-c-next-fence* *nv-c-in-head* *nv-c-in-cnt* *nv-c-out-head* *nv-c-out-cnt*
               *nv-c-frames*)
         (type (simple-array (unsigned-byte 8) (8)) *nv-c-encoder* *nv-c-state* *nv-c-started* *nv-c-eos*)
         (type (simple-array (unsigned-byte 64) (8)) *nv-c-work* *nv-c-eos-ts*)
         (type (simple-array (unsigned-byte 32) (128)) *nv-img-id* *nv-img-fence* *nv-img-wait-id*
               *nv-img-wait-val* *nv-in-size*)
         (type (simple-array (unsigned-byte 8) (128)) *nv-img-queued* *nv-in-eos*)
         (type (simple-array (unsigned-byte 64) (128)) *nv-in-ts*)
         (type (simple-array (unsigned-byte 32) (2048)) *nv-out-props*))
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
(defparameter *gsv-map-va* +nvideo-va-first+)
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
(defparameter *gsv-pool-cpu* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gsv-map-img* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-map-as* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-map-refs* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gsv-map-addr* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gsv-map-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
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
(defparameter *gsv-decoder-ready* 0)
(defparameter *gsv-encoder-ready* 0)
(defparameter *gsv-frame-ctx-created* 0)
(defparameter *gsv-frame-ctx-init* 0)
(defparameter *gsv-frame-length-mode* 0)
(defparameter *gsv-frame-restart-mode* 0)
(defparameter *gsv-frame-timeslice-mode* 0)
(defparameter *gsv-im-ctx-created* 0)
(defparameter *gsv-im-ctx-init* 0)
(defparameter *nv-c-obj* (make-array 8 :element-type '(unsigned-byte 32) :initial-element obj-max))
(defparameter *nv-c-encoder* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nv-c-state* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nv-c-started* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nv-c-eos* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nv-c-eos-ts* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nv-c-codec* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-infmt* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-outfmt* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-mime* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-tmem* (make-array 8 :element-type '(unsigned-byte 32) :initial-element tmem-max))
(defparameter *nv-c-work* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nv-c-w* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-h* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-fps* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-cap* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-ev* (make-array 8 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *nv-c-syncpt* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-issued* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-next-fence* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-in-head* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-in-cnt* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-out-head* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-out-cnt* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-c-frames* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-img-id* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-img-fence* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-img-queued* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nv-img-wait-id* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-img-wait-val* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-in-ts* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nv-in-size* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nv-in-eos* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nv-out-props* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))

;; gsv's part of SERVICES-RESET (hooks.lisp): no memory, image or pool made
(defun gsv-reset ()
  (setq *gsv-memories* 0 *gsv-images* 0 *gsv-gpu-memories* 0 *gsv-sync-rw* 0 *gsv-sync-ro* 0
        *gsv-sync-req-ev* event-max *gsv-sync-comp-ev* event-max
        *vi2-event* event-max *vi2-client-slots* 0 *vi2-rates-on* 0 *gsv-map-va* +nvideo-va-first+
        *gsv-decoder-ready* 0 *gsv-encoder-ready* 0
        *gsv-frame-ctx-created* 0 *gsv-frame-ctx-init* 0
        *gsv-frame-length-mode* 0 *gsv-frame-restart-mode* 0 *gsv-frame-timeslice-mode* 0
        *gsv-im-ctx-created* 0 *gsv-im-ctx-init* 0)
  (dotimes (i gsv-handles)
    (setf (aref *gsv-mem-size* i) 0 (aref *gsv-mem-cpu* i) 0 (aref *gsv-mem-bound* i) 0
          (aref *gsv-gpu-start* i) 0 (aref *gsv-gpu-end* i) 0
          (aref *gsv-img-mem* i) 0 (aref *gsv-img-pitch* i) 0 (aref *gsv-img-bhl* i) 0))
  (dotimes (i gsv-pools)
    (setf (aref *gsv-pool-first* i) 0 (aref *gsv-pool-count* i) 0 (aref *gsv-pool-kind* i) 0
          (aref *gsv-pool-extent* i) 0 (aref *gsv-pool-cpu* i) 0))
  (dotimes (i gsv-maps)
    (setf (aref *gsv-map-img* i) 0 (aref *gsv-map-as* i) 0 (aref *gsv-map-refs* i) 0
          (aref *gsv-map-addr* i) 0 (aref *gsv-map-size* i) 0))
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
  (dotimes (i nvideo-codecs)
    (setf (aref *nv-c-obj* i) obj-max (aref *nv-c-encoder* i) 0 (aref *nv-c-state* i) nvideo-new
          (aref *nv-c-started* i) 0 (aref *nv-c-eos* i) 0 (aref *nv-c-eos-ts* i) 0
          (aref *nv-c-codec* i) 0 (aref *nv-c-infmt* i) 0 (aref *nv-c-outfmt* i) 0
          (aref *nv-c-mime* i) nvideo-mime-none (aref *nv-c-tmem* i) tmem-max (aref *nv-c-work* i) 0
          (aref *nv-c-w* i) 0 (aref *nv-c-h* i) 0 (aref *nv-c-fps* i) 0 (aref *nv-c-cap* i) 0
          (aref *nv-c-ev* i) event-max (aref *nv-c-syncpt* i) 0 (aref *nv-c-issued* i) 0
          (aref *nv-c-next-fence* i) 0 (aref *nv-c-in-head* i) 0 (aref *nv-c-in-cnt* i) 0
          (aref *nv-c-out-head* i) 0 (aref *nv-c-out-cnt* i) 0 (aref *nv-c-frames* i) 0))
  (dotimes (i 128)
    (setf (aref *nv-img-id* i) 0 (aref *nv-img-fence* i) 0 (aref *nv-img-queued* i) 0
          (aref *nv-img-wait-id* i) #xFFFFFFFF (aref *nv-img-wait-val* i) 0
          (aref *nv-in-ts* i) 0 (aref *nv-in-size* i) 0 (aref *nv-in-eos* i) 0))
  (dotimes (i 2048) (setf (aref *nv-out-props* i) 0))
  nil)

(declaim (notinline gsv-count-shown))
(defun gsv-count-shown () nil)

;;; ---- syncpoint cache and waits ([SCARLETNX] gsv.c) -----------------------------------------------------------

(defun gsv-syncpt-write-cache ()
  "copy the 192 syncpoint values into the read-only syncpoint cache value page and syncpoint shim"
  (when (or (/= *gsv-sync-ro* 0) (/= *nv-sync-shim-cpu* 0))
    (nv-gpu-wait-idle))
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

(defun gsv-native-image-cpu (image)
  "guest CPU address of native image IMAGE (video pool or CreateNativeImage), or 0 if unknown"
  (declare (type (unsigned-byte 32) image))
  (let ((p (gsv-pool-of image)))
    (declare (type (unsigned-byte 32) p))
    (cond ((< p gsv-pools)
           (let ((bytes (gsv-video-image-bytes (aref *gsv-pool-kind* p) (aref *gsv-pool-extent* p))))
             (declare (type (unsigned-byte 64) bytes))
             (+ (aref *gsv-pool-cpu* p) (* (- image (aref *gsv-pool-first* p)) bytes))))
          ((and (> image 0) (< image gsv-handles))
           (let ((m (aref *gsv-img-mem* image)))
             (declare (type (unsigned-byte 32) m))
             (if (and (/= m 0) (< m gsv-handles))
                 (aref *gsv-mem-cpu* m)
                 0)))
          (t 0))))

(defun gsv-native-image-size (image)
  "byte size of native image IMAGE (video pool or CreateNativeImage), or 0 if unknown"
  (declare (type (unsigned-byte 32) image))
  (let ((p (gsv-pool-of image)))
    (declare (type (unsigned-byte 32) p))
    (cond ((< p gsv-pools)
           (gsv-video-image-bytes (aref *gsv-pool-kind* p) (aref *gsv-pool-extent* p)))
          ((and (> image 0) (< image gsv-handles))
           (let ((m (aref *gsv-img-mem* image)))
             (declare (type (unsigned-byte 32) m))
             (if (and (/= m 0) (< m gsv-handles))
                 (aref *gsv-mem-size* m)
                 0)))
          (t 0))))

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
                                      (aref *gsv-pool-kind* slot) kind (aref *gsv-pool-extent* slot) extent
                                      (aref *gsv-pool-cpu* slot) (aref *gsv-mem-cpu* m))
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

(defun gsv-gpu-descriptor (p image d mapped-p)
  "IMAGE's GPU descriptor from pool P, 16 words, into the reply's data at D; MAPPED-P zeroes the pool offset"
  (declare (type (unsigned-byte 32) p image d) (type (unsigned-byte 8) mapped-p))
  (let* ((kind (aref *gsv-pool-kind* p)) (extent (aref *gsv-pool-extent* p))
         (bytes (gsv-video-image-bytes kind extent))
         (off (if (= mapped-p 1) 0 (* (- image (aref *gsv-pool-first* p)) bytes))))
    (declare (type (unsigned-byte 32) kind extent) (type (unsigned-byte 64) bytes off))
    (dotimes (k 16) (out-put (+ d (* 8 k)) 8 0))
    (out-put d 8 1)
    (out-put (+ d 8) 8 extent)
    (out-put (+ d 32) 8 #x101000001)
    (out-put (+ d 40) 8 (wrap 64 (logior (ash bytes 32) off)))
    nil))

(defun gsv-gpu-query (image d)
  "QueryNativeImage: IMAGE's GPU descriptor into D -> the result"
  (declare (type (unsigned-byte 32) image d))
  (let ((p (gsv-pool-of image)))
    (declare (type (unsigned-byte 32) p))
    (if (= p gsv-pools)
        rc-codec-not-found
        (progn (gsv-gpu-descriptor p image d 0) rc-ok))))

(defun gsv-gpu-map (image as d)
  "MapNativeImage helper: map IMAGE in AS and write its GPU descriptor into D -> map slot, or (lognot rc)"
  (declare (type (unsigned-byte 32) image as d))
  (nv-gpu-wait-idle)
  (let ((p (gsv-pool-of image)))
    (declare (type (unsigned-byte 32) p))
    (if (= p gsv-pools)
        (wrap 32 (lognot rc-codec-not-found))
        (let ((hit gsv-maps) (free gsv-maps))
          (declare (type (unsigned-byte 32) hit free))
          (dotimes (i gsv-maps)
            (let ((img (aref *gsv-map-img* i)))
              (declare (type (unsigned-byte 32) img))
              (when (and (= hit gsv-maps) (= img image) (= (aref *gsv-map-as* i) as)) (setq hit i))
              (when (and (= free gsv-maps) (= img 0)) (setq free i))))
          (if (< hit gsv-maps)
              (progn
                (setf (aref *gsv-map-refs* hit) (wrap 32 (+ (aref *gsv-map-refs* hit) 1)))
                (gsv-gpu-descriptor p image d 1)
                hit)
              (let* ((bytes (gsv-video-image-bytes (aref *gsv-pool-kind* p) (aref *gsv-pool-extent* p)))
                     (cpu (+ (aref *gsv-pool-cpu* p) (* (- image (aref *gsv-pool-first* p)) bytes))))
                (declare (type (unsigned-byte 64) bytes cpu))
                (if (or (= free gsv-maps) (> *gsv-map-va* +nvideo-va-end+) (> bytes (- +nvideo-va-end+ *gsv-map-va*)))
                    (wrap 32 (lognot rc-codec-no-room))
                    (let ((va *gsv-map-va*))
                      (declare (type (unsigned-byte 64) va))
                      (setf (aref *gsv-map-img* free) image (aref *gsv-map-as* free) as
                            (aref *gsv-map-refs* free) 1 (aref *gsv-map-addr* free) va
                            (aref *gsv-map-size* free) bytes)
                      (setq *gsv-map-va* (+ va (gsv-align bytes #x10000)))
                      (gmmu-map va cpu bytes 0)
                      (gsv-gpu-descriptor p image d 1)
                      free))))))))

(defun gsv-gpu-unmap (image as first last)
  "UnmapNativeImage: drop one reference for (IMAGE, AS) at [FIRST, LAST] -> the result"
  (declare (type (unsigned-byte 32) image as) (type (unsigned-byte 64) first last))
  (nv-gpu-wait-idle)
  (dotimes (i gsv-maps rc-codec-not-found)
    (let ((addr (aref *gsv-map-addr* i)) (sz (aref *gsv-map-size* i)))
      (declare (type (unsigned-byte 64) addr sz))
      (when (and (= (aref *gsv-map-img* i) image) (= (aref *gsv-map-as* i) as)
                 (= addr first) (> sz 0) (= last (+ addr sz -1)))
        (let ((refs (- (aref *gsv-map-refs* i) 1)))
          (declare (type (unsigned-byte 32) refs))
          (setf (aref *gsv-map-refs* i) refs)
          (when (= refs 0)
            (gmmu-unmap addr sz 0 0)
            (setf (aref *gsv-map-img* i) 0 (aref *gsv-map-as* i) 0
                  (aref *gsv-map-addr* i) 0 (aref *gsv-map-size* i) 0))
          (return rc-ok))))))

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

(defipc-command "nn::am::service::ISelfController" 2000 "GetGraphicsSupervisor"
  :out-handles ((session copy))
  (am-graphics-supervisor session))

(defipc-command "nn::gsv::UserSession" 4 "BootWithRemoteMemory"
  :args ((aruid u64) (version u64) (reserved0 u64) (reserved1 u64) (reserved2 u64) (usage u64))
  :handles ((process copy))
  rc-ok)

(defipc-command "nn::gsv::UserSession" 11 "SetCurrentProcessHandle"
  :handles ((process copy))
  rc-ok)

(defipc-command "nn::gsv::UserSession" 101 "CreateContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 111 "CreateNativeMemory"
  :args ((request (bytes #xC 1)))
  :outs ((memory-handle u32))
  (let ((size (wr64 (+ request 4))))
    (declare (type (unsigned-byte 64) size))
    (cond ((or (= size 0) (/= (logand size #xFFF) 0)) rc-invalid-size)
          ((>= (+ *gsv-memories* 1) gsv-handles) rc-invalid-current-memory)
          (t (setq *gsv-memories* (+ *gsv-memories* 1) memory-handle *gsv-memories*)
             (setf (aref *gsv-mem-size* memory-handle) size (aref *gsv-mem-cpu* memory-handle) 0)
             rc-ok))))

(defipc-command "nn::gsv::UserSession" 112 "DestroyNativeMemory"
  :args ((memory-handle u32))
  (when (< memory-handle gsv-handles)
    (setf (aref *gsv-mem-size* memory-handle) 0 (aref *gsv-mem-cpu* memory-handle) 0
          (aref *gsv-mem-bound* memory-handle) 0))
  rc-ok)

(defipc-command "nn::gsv::UserSession" 114 "BindNativeMemoryToCpu"
  :args ((memory-handle u32) (address (bytes 8 4)) (size (bytes 8 4)) (flags (bytes 8 4)) (offset (bytes 8 4)))
  (if (= (wr64 offset) 0) (gsv-bind memory-handle (wr64 address) (wr64 size)) rc-invalid-current-memory))

(defipc-command "nn::gsv::UserSession" 115 "BootNativeMemoryManagement"
  :args ((mode u64))
  :outs ((attributes u64))
  (setq attributes 0) rc-ok)

(defipc-command "nn::gsv::UserSession" 126 "GetPostBootMode"
  :outs ((mode u32))
  (setq mode 0) rc-ok)

(defipc-command "nn::gsv::UserSession" 201 "CreateSyncptContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 202 "InitializeSyncptContext"
  :out-handles ((session copy))
  (gsv-session session "nn::gsv::SyncptSession"))

(defipc-command "nn::gsv::UserSession" 204 "BindSyncpointMemory"
  :args ((request (bytes #x18 1)))
  :handles ((rw copy) (ro copy))
  :out-handles ((request-event move) (completed-event move))
  (gsv-bind-syncpoint-memory rw ro request-event completed-event))

(defipc-command "nn::gsv::UserSession" 301 "CreateDisplayContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 303 "FinalizeDisplayContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 305 "InitializeDisplayContext"
  :args ((version u64))
  :out-handles ((session copy))
  (gsv-session session "nn::vi2::IVi2Session"))

;; UNVERIFIED: Switch 2 fefw calls UserSession 314 before SetDisplayLayerImage (315).
(defipc-command "nn::gsv::UserSession" 314 "SetDisplayLayer"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 315 "SetDisplayLayerImage"
  :args ((layer-id u32) (image-handle u32))
  (if (and (/= layer-id 0) (/= image-handle 0) (<= image-handle *gsv-images*)) rc-ok rc-invalid-current-memory))

(defipc-command "nn::gsv::UserSession" 401 "CreateGpuContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 402 "InitializeGpuContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 423 "BindNativeMemory"
  :args ((request (bytes #x30 1)))
  (gsv-bind (wr32 request) (wr64 (+ request 4)) (wr64 (+ request 12))))

(defipc-command "nn::gsv::UserSession" 426 "MapNativeImage"
  :args ((image u32) (one u32) (address-space u32) (mode u8))
  :outs ((first u64) (last u64) (descriptor "nn::gsv::VideoDescriptor") (flags u32))
  :unsorted t
  (if (not (and (= one 1) (or (= mode 1) (= mode 3))))
      rc-invalid-size
      (let ((slot (gsv-gpu-map image address-space descriptor)))
        (declare (type (unsigned-byte 32) slot))
        (if (logbitp 31 slot)
            (wrap 32 (lognot slot))
            (let ((va (aref *gsv-map-addr* slot)))
              (declare (type (unsigned-byte 64) va))
              (setq first va last (+ va (aref *gsv-map-size* slot) -1) flags 0)
              rc-ok)))))

(defipc-command "nn::gsv::UserSession" 427 "UnmapNativeImage"
  :args ((image u32) (address-space u32) (first u64) (last u64))
  (gsv-gpu-unmap image address-space first last))

(defipc-command "nn::gsv::UserSession" 428 "QueryNativeImage"
  :args ((image u32))
  :outs ((first u64) (last u64) (descriptor "nn::gsv::VideoDescriptor") (flags u32))
  :unsorted t
  (gsv-gpu-query image descriptor))

(defipc-command "nn::gsv::UserSession" 429 "CreateNativeImage"
  :args ((request (bytes #x48 1)))
  :outs ((image-handle u32))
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

(defipc-command "nn::gsv::UserSession" 434 "ExistsAddressSpace"
  :args ((address-space u32))
  rc-ok)

(defipc-command "nn::gsv::UserSession" 435 "CalculateNativeImageSize"
  :args ((preference (bytes #x44 1)))
  :outs ((size u64))
  (setq size (gsv-image-size preference))
  (if (= size 0) rc-invalid-size rc-ok))

(defipc-command "nn::gsv::UserSession" 497 "CreateGpuSessionWithRemoteMemory"
  :args ((version u64))
  :out-handles ((session copy))
  (gsv-session session "nn::gsv::GpuSession"))

;; nn::camera::sdk::CreateCameraContext sends 601, then 602, and a game stops if they fail: the context exists
;; whether or not a camera does
(defipc-command "nn::gsv::UserSession" 601 "CreateCameraContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 602 "InitializeCameraContext"
  :args ((version u64))
  :out-handles ((session copy))
  (gsv-session session "nn::gsv::CameraSession"))

(defipc-command "nn::gsv::UserSession" 603 "DestroyCameraContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 901 "InitializeVideoDecoder"
  (setq *gsv-decoder-ready* 1)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 902 "OpenVideoDecoderContext"
  :out-handles ((context move))
  (gsv-session context "nn::gsv::INativeVideoContext" 0))

(defipc-command "nn::gsv::UserSession" 903 "FinalizeVideoDecoder"
  (setq *gsv-decoder-ready* 0)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 905 "OpenVideoDecoderContextWithFlag"
  :args ((flag u8))
  :out-handles ((context move))
  (gsv-session context "nn::gsv::INativeVideoContext" 0))

(defipc-command "nn::gsv::UserSession" 906 "OpenVideoDecoderContextWithVersion"
  :args ((flag u8) (version (bytes 8 4)))
  :out-handles ((context move))
  (gsv-session context "nn::gsv::INativeVideoContext" 0))

(defipc-command "nn::gsv::UserSession" 911 "CreateVideoImagePool"
  :args ((preference "nn::gsv::VideoImagePreference") (count u32) (memory-handle u32))
  :outs ((image u32))
  (gsv-pool-answer image (preference count memory-handle)))

(defipc-command "nn::gsv::UserSession" 912 "DestroyVideoImagePool"
  :args ((image u32))
  (gsv-pool-destroy image))

(defipc-command "nn::gsv::UserSession" 961 "QueryVideoImage"
  :args ((image u32))
  :outs ((descriptor "nn::gsv::VideoDescriptor"))
  (gsv-cpu-descriptor image descriptor))

(defipc-command "nn::gsv::UserSession" 991 "CalculateVideoImageRequirements"
  :args ((preference "nn::gsv::VideoImagePreference") (count u32))
  :outs ((size u64) (alignment u64))
  (gsv-requirements size alignment preference count))

(defipc-command "nn::gsv::UserSession" 1001 "InitializeVideoEncoder"
  (setq *gsv-encoder-ready* 1)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1002 "OpenVideoEncoderContext"
  :out-handles ((context move))
  (gsv-session context "nn::gsv::INativeVideoContext" 1))

(defipc-command "nn::gsv::UserSession" 1003 "FinalizeVideoEncoder"
  (setq *gsv-encoder-ready* 0)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1201 "CreateChatContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1202 "InitializeChatContext"
  :out-handles ((session copy))
  (gsv-session session "nn::gsv::ChatSession"))

(defipc-command "nn::gsv::UserSession" 1203 "DestroyChatContext"
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1211 "CreateChatImagePool"
  :args ((preference "nn::gsv::VideoImagePreference") (count u32) (memory-handle u32))
  :outs ((image u32))
  (gsv-pool-answer image (preference count memory-handle)))

(defipc-command "nn::gsv::UserSession" 1212 "DestroyChatImagePool"
  :args ((image u32))
  (gsv-pool-destroy image))

(defipc-command "nn::gsv::UserSession" 1291 "CalculateChatImageRequirements"
  :args ((preference "nn::gsv::VideoImagePreference") (count u32))
  :outs ((size u64) (alignment u64))
  (gsv-requirements size alignment preference count))

;; UNVERIFIED: graphics frame and inter-module image context HLE flags/modes
(defipc-command "nn::gsv::UserSession" 1101 "CreateGraphicsFrameContext"
  (setq *gsv-frame-ctx-created* 1)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1102 "InitializeGraphicsFrameContext"
  (setq *gsv-frame-ctx-init* 1)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1111 "SetGraphicsFrameLengthMode"
  :args ((mode u32))
  (setq *gsv-frame-length-mode* mode)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1112 "SetGraphicsFrameRestartMode"
  :args ((mode u32))
  (setq *gsv-frame-restart-mode* mode)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1113 "SetGraphicsFrameGpuTimesliceMode"
  :args ((mode u32))
  (setq *gsv-frame-timeslice-mode* mode)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1121 "OpenGraphicsFrameSession"
  :out-handles ((session move))
  (gsv-session session "nn::gsv::GraphicsFrameSession"))

(defipc-command "nn::gsv::UserSession" 1402 "CreateNvDrv2UserSessionWithRemoteMemory"
  :out-handles ((session copy))
  (gsv-session session "nns::nvdrv::INvDrvServices"))

(defipc-command "nn::gsv::UserSession" 1501 "CreateInterModuleImageContext"
  (setq *gsv-im-ctx-created* 1)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1502 "InitializeInterModuleImageContext"
  (setq *gsv-im-ctx-init* 1)
  rc-ok)

(defipc-command "nn::gsv::UserSession" 1510 "CalculateInterModuleImageRequirements"
  :args ((preference (bytes #x40 4)) (count u32))
  :outs ((size u64) (alignment u64))
  (setq size (gsv-image-size-n preference count) alignment 4096)
  (if (= size 0) rc-invalid-size rc-ok))

;; the device handle of the camera that NAME names ("Default"), which the SDK gives back in its calls on that
;; camera: none comes while no camera is plugged in, so the value is the session's choice
(defipc-command "nn::gsv::CameraSession" 3 "Initialize"
  :args ((name (bytes #x10 1)))
  :outs ((device u64))
  (setq device 0) rc-ok)

(defipc-command "nn::gsv::CameraSession" 4 "Finalize"
  rc-ok)

;; the module attaches it as a system event as it starts: with no camera, nothing changes to signal it
(defipc-command "nn::gsv::CameraSession" 21 "GetEvent"
  :args ((id u32))
  :out-handles ((event copy))
  (gsv-event event 0))

(defipc-command "nn::gsv::GraphicsFrameSession" 0 "Ping"
  :args ((token u64))
  :outs ((echo u64))
  (setq echo token) rc-ok)

;; the GPU time the application used between two points, which nothing here measures
(defipc-command "nn::gsv::GraphicsFrameSession" 11 "QueryApplicationGpuTimeSpan"
  :args ((first u64) (second u64))
  :outs ((span u64))
  (setq span 0) rc-ok)

(defipc-command "nn::gsv::ChatSession" 1 "GetEventId"
  :outs ((id u32))
  (setq id 0) rc-ok)

(defipc-command "nn::gsv::ChatSession" 11 "GetEvent"
  :args ((id u32))
  :out-handles ((event copy))
  (gsv-event event 0))

;; UNVERIFIED: Switch 2 MLE stub
(defipc-command "nn::gsv::ChatSession" 103 "Cmd103"
  rc-ok)

;; UNVERIFIED: Switch 2 MLE stub
(defipc-command "nn::gsv::ChatSession" 121 "Cmd121"
  rc-ok)

(defipc-command "nn::gsv::SyncptSession" 0 "Ping"
  :args ((tick u64))
  :outs ((echoed-tick u64))
  (setq echoed-tick tick) rc-ok)

(defipc-command "nn::gsv::SyncptSession" 1 "AllocateSyncpoint"
  :outs ((id u32))
  (setq id (nv-syncpt-alloc)) rc-ok)

(defipc-command "nn::gsv::SyncptSession" 21 "SetSyncpointLimit"
  :args ((id u32))
  rc-ok)

(defipc-command "nn::gsv::SyncptSession" 22 "GetEvent"
  :args ((slot u32))
  :out-handles ((event copy))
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

(defipc-command "nn::gsv::SyncptSession" 103 "QueryCounter"
  :args ((id u32))
  :outs ((value u64) (reserved u32))
  (nv-gpu-wait-idle)
  (setq value (maxwell-syncpt-read (wrap 32 (lognot id))) reserved 0)
  rc-ok)

(defipc-command "nn::gsv::SyncptSession" 201 "ArmWait"
  :args ((request (bytes #x14 1)))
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
          (nv-gpu-wait-idle)
          (if (maxwell-syncpt-reached-p sp thresh)
              (progn
                (setf (aref *gsv-sync-armed* slot) 0)
                (when (/= e event-max) (event-signal e)))
              (setf (aref *gsv-sync-armed* slot) 1))
          rc-ok))))

(defipc-command "nn::gsv::SyncptSession" 202 "CancelWait"
  :args ((slot u32))
  (if (>= slot gsv-sync-waits)
      rc-out-of-handles
      (let ((e (aref *gsv-sync-ev* slot)))
        (declare (type (unsigned-byte 32) e))
        (setf (aref *gsv-sync-armed* slot) 0)
        (when (/= e event-max) (event-signal e))
        rc-ok)))

(defipc-command "nn::gsv::GpuSession" 11 "GetEventIdRange"
  :outs ((min-id u32) (max-id u32))
  (setq min-id 0 max-id 32) rc-ok)

(defipc-command "nn::gsv::GpuSession" 12 "CreateEvent"
  :args ((id u32))
  :out-handles ((event copy))
  (gsv-event event 1))

(defipc-command "nn::gsv::GpuSession" 21 "RequestKUserWorkerSession"
  :args ((id u32))
  rc-ok)

(defipc-command "nn::gsv::GpuSession" 22 "GetKUserWorkerSession"
  :out-handles ((session copy))
  (gsv-session session "nn::gsv::KUserWorkerSession"))

(defipc-command "nn::gsv::GpuSession" 33 "CreateGpuAddressSpace"
  :outs ((address-space u32))
  (setq address-space 1) rc-ok)

(defipc-command "nn::gsv::GpuSession" 41 "CreateGraphicsDevice"
  :args ((name u64) (flags u64) (sdk-label u64))
  :outs ((device-type u8))
  (setq device-type 1) rc-ok)

(defipc-command "nn::gsv::GpuSession" 201 "GetUserPartitionGpuAddress"
  :args ((address-space u32))
  :outs ((min-address u64) (max-address u64))
  (setq min-address #x8000000 max-address #xC000000000) rc-ok)

(defipc-command "nn::gsv::GpuSession" 202 "GetGsvPartitionGpuAddress"
  :args ((address-space u32))
  :outs ((min-address u64) (max-address u64))
  (setq min-address #xC000000000 max-address #x10000000000) rc-ok)

(defipc-command "nn::gsv::GpuSession" 203 "QueryUserPartitionGpuAddressRangeList"
  :args ((address-space u32))
  :outs ((count u64) (ranges (bytes #x40 8)))
  (setq count 1)
  (dotimes (k 8) (out-put (+ ranges (* k 8)) 8 0))
  (out-put ranges 8 #x8000000)
  (out-put (+ ranges 8) 8 #xC000000000)
  rc-ok)

(defipc-command "nn::gsv::KUserWorkerSession" 101 "CreateGpuMemory"
  :args ((request (bytes #x18 1)))
  :outs ((memory-handle u32))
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

(defipc-command "nn::gsv::KUserWorkerSession" 102 "DestroyGpuMemory"
  :args ((memory-handle u32) (event-id u32))
  (when (< memory-handle gsv-handles)
    (setf (aref *gsv-gpu-start* memory-handle) 0 (aref *gsv-gpu-end* memory-handle) 0))
  rc-ok)

(defipc-command "nn::gsv::KUserWorkerSession" 211 "NormalMapGpuMemory4K"
  :args ((request (bytes #x40 1)))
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
                   (progn (nv-gpu-wait-idle)
                          (gmmu-map gva (+ (aref *gsv-gpu-start* mem) off) size 0)
                          rc-ok)))))))

(defipc-command "nn::gsv::KUserWorkerSession" 212 "NormalModifyGpuMemory4K"
  :args ((request (bytes #x24 1)))
  rc-ok)

(defipc-command "nn::gsv::KUserWorkerSession" 213 "NormalUnmapGpuMemory4K"
  :args ((request (bytes #x1C 1)))
  rc-ok)

(defipc-command "nn::gsv::KUserWorkerSession" 214 "CreateSparseRegion"
  :args ((request (bytes #x28 1)))
  rc-ok)

(defipc-command "nn::gsv::KUserWorkerSession" 215 "DestroySparseRegion"
  :args ((request (bytes #x1C 1)))
  rc-ok)

(defipc-command "nn::gsv::KUserWorkerSession" 216 "ExecuteSparseMapRequests"
  :args ((request (bytes #x1C 1)))
  :buffers ((in #x5) (out #x6))
  :outs ((processed u64))
  (dotimes (i out-size) (ww8 (+ out i) 0))
  (setq processed 0)
  rc-ok)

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
  (nv-gpu-wait-idle)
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

(declaim (notinline gsv-codec-reset-fields))

(defmacro gsv-open-codec (var enc)
  "allocate a native video codec slot and session object into VAR -> rc-ok / error"
  (let ((slot (gensym "SLOT")) (o (gensym "OBJ")) (h (gensym "H")))
    `(let ((,slot (dotimes (i nvideo-codecs nvideo-codecs)
                    (when (= (aref *nv-c-obj* i) obj-max) (return i)))))
       (declare (type (unsigned-byte 32) ,slot))
       (if (= ,slot nvideo-codecs)
           rc-codec-no-room
           (let ((,o (obj-new (iface-of "nn::gsv::INativeVideoCodec") 0)))
             (declare (type (unsigned-byte 32) ,o))
             (if (= ,o obj-max)
                 rc-out-of-handles
                 (progn
                   (gsv-codec-reset-fields ,slot)
                   (setf (aref *nv-c-obj* ,slot) ,o
                         (aref *nv-c-encoder* ,slot) (if (/= ,enc 0) 1 0)
                         (aref *obj-data* ,o) ,slot)
                   (let ((,h (session-new ,o)))
                     (declare (type (unsigned-byte 32) ,h))
                     (if (= ,h 0)
                         (progn (setf (aref *nv-c-obj* ,slot) obj-max) rc-out-of-handles)
                         (progn (setq ,var ,h) rc-ok))))))))))

(defipc-command "nn::gsv::INativeVideoContext" 1 "CreateCodec"
  :out-handles ((codec move))
  (gsv-open-codec codec (aref *obj-data* self)))

(defipc-command "nn::vi2::IVi2Session" 1 "GetNotificationLimit"
  :outs ((limit u32))
  (setq limit 0) rc-ok)

(defipc-command "nn::vi2::IVi2Session" 3 "GetSessionLimit"
  :outs ((limit u32))
  (setq limit 0) rc-ok)

(defipc-command "nn::vi2::IVi2Session" 5 "GetRequestGroupLimit"
  :outs ((limit u32))
  (setq limit 7) rc-ok)

(defipc-command "nn::vi2::IVi2Session" 11 "GetNotificationEvent"
  :args ((request (bytes 4 1)))
  :out-handles ((event copy))
  (svc-give-event *vi2-event* event))

(defipc-command "nn::vi2::IVi2Session" 13 "ReleaseNotificationEvent"
  :args ((request (bytes 4 1)))
  rc-ok)

(defipc-command "nn::vi2::IVi2Session" 21 "GetNotifications"
  :buffers ((out #x6))
  (if (< out-size 128)
      rc-vi2-buffer-too-small
      (progn
        (dotimes (i 32)
          (ww32 (+ out (* i 4)) (aref *vi2-notifs* i))
          (setf (aref *vi2-notifs* i) 0))
        (when (/= *vi2-event* event-max) (event-clear *vi2-event*))
        rc-ok)))

(defipc-command "nn::vi2::IVi2Session" 31 "CreateRequestGroupEvent"
  :args ((request (bytes 4 1)))
  :out-handles ((event copy))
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

(defipc-command "nn::vi2::IVi2Session" 32 "DuplicateRequestGroupEvent"
  :args ((request (bytes 4 1)))
  :handles ((copied copy))
  :out-handles ((event copy))
  (let ((g (wr32 request)))
    (declare (type (unsigned-byte 32) g))
    (if (or (>= g vi2-groups) (= (aref *vi2-grp-ev* g) event-max))
        rc-vi2-not-found
        (let ((h (event-new-handle (aref *vi2-grp-ev* g))))
          (declare (type (unsigned-byte 32) h))
          (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok))))))

(defipc-command "nn::vi2::IVi2Session" 51 "ConfigureRequestGroups"
  :args ((request (bytes 4 1)))
  rc-ok)

(defipc-command "nn::vi2::IVi2Session" 101 "OpenDisplay"
  :args ((request (bytes #xC 1)))
  (let* ((name (wr64 request))
         (d (vi2-display-index name)))
    (declare (type (unsigned-byte 64) name) (type (unsigned-byte 32) d))
    (if (= d vi2-displays)
        rc-vi2-not-found
        (progn (setf (aref *vi2-disp-refs* d) (+ (aref *vi2-disp-refs* d) 1)) rc-ok))))

(defipc-command "nn::vi2::IVi2Session" 102 "CloseDisplay"
  :args ((request (bytes 8 1)))
  (let ((d (vi2-display-index (wr64 request))))
    (declare (type (unsigned-byte 32) d))
    (if (or (= d vi2-displays) (= (aref *vi2-disp-refs* d) 0))
        rc-vi2-not-found
        (progn (setf (aref *vi2-disp-refs* d) (- (aref *vi2-disp-refs* d) 1)) rc-ok))))

(defipc-command "nn::vi2::IVi2Session" 103 "GetDisplayRefreshRate"
  :args ((request (bytes 8 1)))
  :outs ((rate u64))
  (if (= (vi2-display-index (wr64 request)) vi2-displays)
      rc-vi2-not-found
      (progn (setq rate 1) rc-ok)))

(defipc-command "nn::vi2::IVi2Session" 104 "GetHdrStatus"
  :args ((request (bytes 8 1)))
  :outs ((format u64) (peak u32))
  :unsorted t
  (if (= (vi2-display-index (wr64 request)) vi2-displays)
      rc-vi2-not-found
      (progn (setq format 1 peak 0) rc-ok)))

(defipc-command "nn::vi2::IVi2Session" 105 "GetHdrPaperWhite"
  :args ((request (bytes 8 1)))
  :outs ((paper-white u32))
  (if (= (vi2-display-index (wr64 request)) vi2-displays)
      rc-vi2-not-found
      (progn (setq paper-white 0) rc-ok)))

(defipc-command "nn::vi2::IVi2Session" 106 "GetBufferMaxResolution"
  :args ((request (bytes 8 1)))
  :outs ((resolution u64))
  (if (= (vi2-display-index (wr64 request)) vi2-displays)
      rc-vi2-not-found
      (progn (setq resolution (if (= *am-tv-2160* 1) 8 2)) rc-ok)))

(defipc-command "nn::vi2::IVi2Session" 107 "GetDisplayModeCapability"
  :args ((request (bytes 8 1)))
  :outs ((refresh-rates u64) (hdr-formats u64) (refresh-rates2 u64))
  (setq refresh-rates 1 hdr-formats 1 refresh-rates2 0)
  rc-ok)

(defipc-command "nn::vi2::IVi2Session" 111 "OpenEndpoint"
  :args ((request (bytes #x18 1)))
  (let* ((d (vi2-display-index (wr64 request)))
         (ep (wr64 (+ request 8)))
         (tok (wr64 (+ request 16))))
    (declare (type (unsigned-byte 32) d) (type (unsigned-byte 64) ep tok))
    (if (or (/= ep +vi2-default-display+) (= d vi2-displays) (= (vi2-client-index tok) vi2-clients)
            (/= (aref *vi2-disp-endpoint* d) 0))
        rc-vi2-not-found
        (progn (setf (aref *vi2-disp-endpoint* d) (wrap 32 tok)) rc-ok))))

(defipc-command "nn::vi2::IVi2Session" 112 "CloseEndpoint"
  :args ((request (bytes #x10 1)))
  (let* ((d (vi2-display-index (wr64 request)))
         (ep (wr64 (+ request 8))))
    (declare (type (unsigned-byte 32) d) (type (unsigned-byte 64) ep))
    (if (or (/= ep +vi2-default-display+) (= d vi2-displays) (= (aref *vi2-disp-endpoint* d) 0))
        rc-vi2-not-found
        (progn (setf (aref *vi2-disp-endpoint* d) 0) rc-ok))))

(defipc-command "nn::vi2::IVi2Session" 201 "RegisterClientState"
  :args ((request (bytes #x10 1)))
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

(defipc-command "nn::vi2::IVi2Session" 202 "UnregisterClientState"
  :args ((request (bytes 8 1)))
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

(defipc-command "nn::vi2::IVi2Session" 212 "GetClientAvailability"
  :args ((request (bytes 8 1)))
  :outs ((available u64))
  (let ((ci (vi2-client-index (wr64 request))))
    (declare (type (unsigned-byte 32) ci))
    (if (= ci vi2-clients)
        rc-vi2-not-found
        (progn (setq available (aref *vi2-cl-avail* ci)) rc-ok))))

(defipc-command "nn::vi2::IVi2Session" 228 "CancelClientBuffer"
  :args ((request (bytes #x4C 1)))
  :outs ((available u64) (reserved u64))
  (let ((ci (vi2-client-index (wr64 request)))
        (slot (logand (wr32 (+ request 8)) #xFF)))
    (declare (type (unsigned-byte 32) ci slot))
    (if (or (= ci vi2-clients) (>= slot 15))
        rc-vi2-not-found
        (progn
          (setf (aref *vi2-cl-avail* ci) (logior (aref *vi2-cl-avail* ci) (ash 1 slot)))
          (setq available (aref *vi2-cl-avail* ci) reserved 0)
          rc-ok))))

(defipc-command "nn::vi2::IVi2Session" 229 "PresentClientBuffer"
  :args ((request (bytes #x60 1)))
  :outs ((available u64) (reserved u64))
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

(defipc-command "nn::vi2::IVi2Session" 251 "BindClientDisplay"
  :args ((request (bytes #x10 1)))
  (let ((ci (vi2-client-index (wr64 request)))
        (name (wr64 (+ request 8))))
    (declare (type (unsigned-byte 32) ci) (type (unsigned-byte 64) name))
    (let ((d (vi2-display-index name)))
      (declare (type (unsigned-byte 32) d))
      (if (or (= ci vi2-clients) (= d vi2-displays) (= (aref *vi2-disp-refs* d) 0))
          rc-vi2-not-found
          (progn (setf (aref *vi2-cl-disp* ci) name) rc-ok)))))

(defipc-command "nn::vi2::IVi2Session" 252 "UnbindClientDisplay"
  :args ((request (bytes 8 1)))
  (let ((ci (vi2-client-index (wr64 request))))
    (declare (type (unsigned-byte 32) ci))
    (if (= ci vi2-clients)
        rc-vi2-not-found
        (progn (setf (aref *vi2-cl-disp* ci) 0) rc-ok))))

(defipc-command "nn::vi2::IVi2Session" 261 "RegisterDisplayEventMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-register-monitor request 0))

(defipc-command "nn::vi2::IVi2Session" 262 "UnregisterDisplayEventMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-unregister-monitor request 0))

(defipc-command "nn::vi2::IVi2Session" 263 "RegisterRefreshRateMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-register-monitor request 1))

(defipc-command "nn::vi2::IVi2Session" 264 "UnregisterRefreshRateMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-unregister-monitor request 1))

(defipc-command "nn::vi2::IVi2Session" 265 "RegisterHdrStatusMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-register-monitor request 2))

(defipc-command "nn::vi2::IVi2Session" 266 "UnregisterHdrStatusMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-unregister-monitor request 2))

(defipc-command "nn::vi2::IVi2Session" 267 "RegisterDisplayMonitor267"
  :args ((request (bytes #xC 1)))
  (vi2-register-monitor request 3))

(defipc-command "nn::vi2::IVi2Session" 268 "UnregisterDisplayMonitor268"
  :args ((request (bytes #xC 1)))
  (vi2-unregister-monitor request 3))

(defipc-command "nn::vi2::IVi2Session" 269 "RegisterBufferMaxResolutionMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-register-monitor request 4))

(defipc-command "nn::vi2::IVi2Session" 270 "UnregisterBufferMaxResolutionMonitor"
  :args ((request (bytes #xC 1)))
  (vi2-unregister-monitor request 4))

(defipc-command "nn::vi2::IVi2Session" 271 "RegisterDisplayMonitor271"
  :args ((request (bytes #xC 1)))
  (vi2-register-monitor request 5))

(defipc-command "nn::vi2::IVi2Session" 272 "UnregisterDisplayMonitor272"
  :args ((request (bytes #xC 1)))
  (vi2-unregister-monitor request 5))

(defipc-command "nn::vi2::IVi2Session" 301 "SetDisplayRefreshRateCapability"
  :args ((request (bytes #x18 1)))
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

(defipc-command "nn::vi2::IVi2Session" 351 "SetClientOutputEncoding"
  :args ((request (bytes #x10 1)))
  (if (= (vi2-client-index (wr64 request)) vi2-clients) rc-vi2-not-found rc-ok))

(defipc-command "nn::vi2::IVi2Session" 352 "SetClientOutputLevels"
  :args ((request (bytes #x14 1)))
  (if (= (vi2-client-index (wr64 request)) vi2-clients) rc-vi2-not-found rc-ok))

(defipc-command "nn::vi2::IVi2Session" 354 "GetDisplayRefreshRateBits"
  :args ((request (bytes 8 1)))
  :outs ((rate u64))
  (if (= (vi2-display-index (wr64 request)) vi2-displays)
      rc-vi2-not-found
      (progn (setq rate 1) rc-ok)))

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

;;; ---- INativeVideoCodec ([SCARLETNX] native_video.c, native_video_core.c; UNVERIFIED) -----------------------

(defun gsv-codec-reset-fields (s)
  "clear state of codec slot S without releasing kernel handles"
  (declare (type (unsigned-byte 32) s))
  (setf (aref *nv-c-state* s) nvideo-new (aref *nv-c-started* s) 0
        (aref *nv-c-eos* s) 0 (aref *nv-c-eos-ts* s) 0
        (aref *nv-c-codec* s) 0 (aref *nv-c-infmt* s) 0 (aref *nv-c-outfmt* s) 0
        (aref *nv-c-mime* s) nvideo-mime-none (aref *nv-c-tmem* s) tmem-max (aref *nv-c-work* s) 0
        (aref *nv-c-w* s) 0 (aref *nv-c-h* s) 0 (aref *nv-c-fps* s) 0 (aref *nv-c-cap* s) 0
        (aref *nv-c-ev* s) event-max (aref *nv-c-syncpt* s) 0 (aref *nv-c-issued* s) 0
        (aref *nv-c-next-fence* s) 0 (aref *nv-c-in-head* s) 0 (aref *nv-c-in-cnt* s) 0
        (aref *nv-c-out-head* s) 0 (aref *nv-c-out-cnt* s) 0 (aref *nv-c-frames* s) 0)
  (let ((base (* s nvideo-images)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (i nvideo-images)
      (setf (aref *nv-img-id* (+ base i)) 0 (aref *nv-img-fence* (+ base i)) 0
            (aref *nv-img-queued* (+ base i)) 0 (aref *nv-img-wait-id* (+ base i)) #xFFFFFFFF
            (aref *nv-img-wait-val* (+ base i)) 0
            (aref *nv-in-ts* (+ base i)) 0 (aref *nv-in-size* (+ base i)) 0
            (aref *nv-in-eos* (+ base i)) 0)))
  nil)

(defun gsv-codec-reset (s)
  "return codec slot S to newly-created state, releasing its syncpoint, transfer memory, and event"
  (declare (type (unsigned-byte 32) s))
  (let ((sp (aref *nv-c-syncpt* s))
        (tm (aref *nv-c-tmem* s))
        (ev (aref *nv-c-ev* s)))
    (declare (type (unsigned-byte 32) sp tm ev))
    (when (/= sp 0) (nv-syncpt-free sp))
    (when (< tm tmem-max) (tmem-unref tm))
    (when (< ev event-max) (event-unref ev)))
  (gsv-codec-reset-fields s)
  nil)

(defun gsv-obj-freed (o)
  "release any INativeVideoCodec slot owned by freed object O"
  (declare (type (unsigned-byte 32) o))
  (dotimes (i nvideo-codecs)
    (when (= (aref *nv-c-obj* i) o)
      (gsv-codec-reset i)
      (setf (aref *nv-c-obj* i) obj-max)))
  nil)

(defun gsv-codec-slot (self)
  (declare (type (unsigned-byte 32) self))
  (aref *obj-data* self))

(defun gsv-codec-submission-ev (s)
  "signal submission event of codec S while the input ring has room, else clear it"
  (declare (type (unsigned-byte 32) s))
  (let ((ev (aref *nv-c-ev* s)))
    (declare (type (unsigned-byte 32) ev))
    (when (< ev event-max)
      (if (< (aref *nv-c-in-cnt* s) nvideo-inputs)
          (event-signal ev)
          (event-clear ev))))
  nil)

(defmacro gsv-mime-match-p (addr size str)
  "check whether guest MIME string at ADDR (SIZE bytes, with optional trailing NUL) matches literal STR"
  (let ((a (gensym "ADDR"))
        (s (gensym "SIZE"))
        (n (length str)))
    `(let ((,a ,addr) (,s ,size))
       (declare (type (unsigned-byte 64) ,a ,s))
       (and (or (= ,s ,n) (and (= ,s ,(1+ n)) (= (wr8 (+ ,a ,n)) 0)))
            ,@(loop for i below n
                    collect `(= (wr8 (+ ,a ,i)) ,(char-code (char str i))))))))

(defun gsv-nvideo-mime (addr size)
  "parse codec MIME type at guest ADDR (SIZE bytes) -> NVIDEO-MIME-*"
  (declare (type (unsigned-byte 64) addr size))
  (cond ((gsv-mime-match-p addr size "video/vp9") nvideo-mime-vp9)
        ((or (gsv-mime-match-p addr size "video/x-vnd.on2.vp8")
             (gsv-mime-match-p addr size "video/vp8")) nvideo-mime-vp8)
        ((gsv-mime-match-p addr size "video/avc") nvideo-mime-h264)
        ((gsv-mime-match-p addr size "video/av1") nvideo-mime-av1)
        (t nvideo-mime-none)))

(defun gsv-video-fence (s value dst)
  (declare (type (unsigned-byte 32) s value dst))
  (out-put dst 4 (wrap 32 (lognot (aref *nv-c-syncpt* s))))
  (out-put (+ dst 4) 4 0)
  (out-put (+ dst 8) 8 value)
  (out-put (+ dst 16) 8 0)
  (out-put (+ dst 24) 8 0)
  nil)

(defun gsv-nv-image-idx (s id)
  "index 0..15 of image ID in codec S, or NVIDEO-IMAGES when not registered"
  (declare (type (unsigned-byte 32) s id))
  (let ((base (* s nvideo-images)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (i nvideo-images nvideo-images)
      (when (= (aref *nv-img-id* (+ base i)) id) (return i)))))

(defun gsv-nv-image-next (s)
  "lowest-fence queued image index 0..15 in codec S, or NVIDEO-IMAGES"
  (declare (type (unsigned-byte 32) s))
  (if (= (aref *nv-c-out-cnt* s) nvideo-outputs)
      nvideo-images
      (let ((base (* s nvideo-images))
            (issued (aref *nv-c-issued* s))
            (best nvideo-images)
            (best-d #xFFFFFFFF))
        (declare (type (unsigned-byte 32) base issued best best-d))
        (dotimes (i nvideo-images best)
          (let ((idx (+ base i)))
            (declare (type (unsigned-byte 32) idx))
            (when (and (/= (aref *nv-img-id* idx) 0) (= (aref *nv-img-queued* idx) 1))
              (let ((d (wrap 32 (- (aref *nv-img-fence* idx) issued))))
                (declare (type (unsigned-byte 32) d))
                (when (or (= best nvideo-images) (< d best-d))
                  (setq best i best-d d)))))))))

(defun gsv-nv-write-props (s img-slot img-id ts eos)
  (declare (type (unsigned-byte 32) s img-id eos) (type (unsigned-byte 64) ts))
  (let* ((slot (mod (+ (aref *nv-c-out-head* s) (aref *nv-c-out-cnt* s)) nvideo-outputs))
         (pbase (* (+ (* s nvideo-outputs) slot) nvideo-props))
         (ns (* ts 1000)))
    (declare (type (unsigned-byte 32) slot pbase) (type (unsigned-byte 64) ns))
    (dotimes (k nvideo-props) (setf (aref *nv-out-props* (+ pbase k)) 0))
    (setf (aref *nv-out-props* pbase) img-id
          (aref *nv-out-props* (+ pbase 1)) (aref *nv-c-w* s)
          (aref *nv-out-props* (+ pbase 2)) (aref *nv-c-h* s)
          (aref *nv-out-props* (+ pbase 3)) (aref *nv-c-w* s)
          (aref *nv-out-props* (+ pbase 4)) (aref *nv-c-h* s)
          (aref *nv-out-props* (+ pbase 6)) (ldb (byte 32 0) ns)
          (aref *nv-out-props* (+ pbase 7)) (ldb (byte 32 32) ns)
          (aref *nv-out-props* (+ pbase 8)) (if (/= eos 0) 1 0))
    (setf (aref *nv-c-out-cnt* s) (+ (aref *nv-c-out-cnt* s) 1))
    (let* ((idx (+ (* s nvideo-images) img-slot))
           (inc (wrap 32 (- (aref *nv-img-fence* idx) (aref *nv-c-issued* s))))
           (sp (aref *nv-c-syncpt* s)))
      (declare (type (unsigned-byte 32) idx inc sp))
      (setf (aref *nv-c-issued* s) (aref *nv-img-fence* idx)
            (aref *nv-img-queued* idx) 0
            (aref *nv-img-wait-id* idx) #xFFFFFFFF)
      (when (/= sp 0)
        (nv-gpu-wait-idle)
        (dotimes (k inc) (maxwell-syncpt-incr sp))
        (gsv-syncpt-changed))))
  nil)

(defun gsv-codec-kick (s)
  "UNVERIFIED: consume queued input packets into queued images when codec S is started (no host FFmpeg)"
  (declare (type (unsigned-byte 32) s))
  (when (and (= (aref *nv-c-state* s) nvideo-configured) (= (aref *nv-c-started* s) 1))
    (loop while (> (aref *nv-c-in-cnt* s) 0) do
      (let ((img (gsv-nv-image-next s)))
        (declare (type (unsigned-byte 32) img))
        (when (= img nvideo-images) (return))
        (let* ((head (aref *nv-c-in-head* s))
               (iidx (+ (* s nvideo-inputs) head))
               (ts (aref *nv-in-ts* iidx))
               (eos (aref *nv-in-eos* iidx))
               (img-id (aref *nv-img-id* (+ (* s nvideo-images) img))))
          (declare (type (unsigned-byte 32) head iidx eos img-id) (type (unsigned-byte 64) ts))
          (setf (aref *nv-in-ts* iidx) 0 (aref *nv-in-size* iidx) 0 (aref *nv-in-eos* iidx) 0
                (aref *nv-c-in-head* s) (mod (+ head 1) nvideo-inputs)
                (aref *nv-c-in-cnt* s) (- (aref *nv-c-in-cnt* s) 1)
                (aref *nv-c-frames* s) (+ (aref *nv-c-frames* s) 1))
          (gsv-nv-write-props s img img-id ts eos)
          (gsv-codec-submission-ev s)))))
  nil)

(defun gsv-codec-init (s tm size codec infmt outfmt)
  (declare (type (unsigned-byte 32) s tm codec infmt outfmt) (type (unsigned-byte 64) size))
  (unless (= (aref *nv-c-state* s) nvideo-new) (gsv-codec-reset s))
  (setf (aref *nv-c-state* s) nvideo-initialized
        (aref *nv-c-tmem* s) tm
        (aref *nv-c-work* s) size
        (aref *nv-c-codec* s) codec
        (aref *nv-c-infmt* s) infmt
        (aref *nv-c-outfmt* s) outfmt)
  rc-ok)

(defun gsv-codec-init-tmem (self memory size codec infmt outfmt)
  (declare (type (unsigned-byte 32) self memory codec infmt outfmt) (type (unsigned-byte 64) size))
  (let ((s (gsv-codec-slot self))
        (m (handle-object memory handle-tmem)))
    (declare (type (unsigned-byte 32) s m))
    (cond ((>= s nvideo-codecs) rc-codec-bad-state)
          ((= m handle-none) rc-invalid-handle)
          ((> size (tmem-size m)) rc-codec-bad-argument)
          (t (tmem-ref m)
             (gsv-codec-init s m size codec infmt outfmt)))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 3 "GetSubmissionEvent"
  :out-handles ((event copy))
  (let* ((s (gsv-codec-slot self))
         (ev (if (< s nvideo-codecs) (aref *nv-c-ev* s) event-max)))
    (declare (type (unsigned-byte 32) s ev))
    (if (= ev event-max)
        rc-codec-bad-state
        (let ((h (event-new-handle ev)))
          (declare (type (unsigned-byte 32) h))
          (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok))))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 6 "Start"
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (if (or (>= s nvideo-codecs) (/= (aref *nv-c-state* s) nvideo-configured))
        rc-codec-bad-state
        (progn
          (setf (aref *nv-c-started* s) 1)
          (gsv-codec-kick s)
          rc-ok))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 8 "Flush"
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (if (or (>= s nvideo-codecs) (/= (aref *nv-c-state* s) nvideo-configured))
        rc-codec-bad-state
        (progn (gsv-codec-kick s) rc-ok))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 101 "Configure"
  :args ((configuration "nn::gsv::VideoConfiguration"))
  :buffers ((mime #x5))
  :outs ((reserved u64))
  (let ((s (gsv-codec-slot self))
        (w (wr32 configuration))
        (h (wr32 (+ configuration 4)))
        (fps (wr32 (+ configuration 8)))
        (cap (wr32 (+ configuration 12))))
    (declare (type (unsigned-byte 32) s w h fps cap))
    (cond ((or (>= s nvideo-codecs)
               (/= (aref *nv-c-state* s) nvideo-initialized)
               (/= (aref *nv-c-encoder* s) 0))
           rc-codec-bad-state)
          ((or (= mime 0) (= mime-size 0) (> mime-size 64) (not (vm-mapped mime mime-size)))
           rc-codec-bad-argument)
          ((or (= w 0) (= h 0) (> w 8192) (> h 8192))
           rc-codec-bad-argument)
          (t
           (let* ((kind (gsv-nvideo-mime mime mime-size))
                  (eff-kind (if (and (= kind nvideo-mime-none) (= (aref *nv-c-codec* s) 0)) nvideo-mime-h264 kind)))
             (declare (type (unsigned-byte 32) kind eff-kind))
             (if (= eff-kind nvideo-mime-none)
                 rc-codec-bad-argument
                 (let ((ev (event-new 0)))
                   (declare (type (unsigned-byte 32) ev))
                   (if (= ev event-max)
                       rc-codec-no-room
                       (progn
                         (setf (aref *nv-c-ev* s) ev
                               (aref *nv-c-mime* s) eff-kind
                               (aref *nv-c-w* s) w (aref *nv-c-h* s) h
                               (aref *nv-c-fps* s) fps (aref *nv-c-cap* s) cap
                               (aref *nv-c-state* s) nvideo-configured)
                         (gsv-codec-submission-ev s)
                         (setq reserved 0)
                         rc-ok)))))))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 109 "Submit"
  :args ((timestamp u64) (eos u8))
  :buffers ((input #x5))
  :outs ((consumed u64))
  :unsorted t
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (cond ((or (>= s nvideo-codecs) (/= (aref *nv-c-state* s) nvideo-configured))
           rc-codec-bad-state)
          ((or (> input-size #x7FFFFFFF) (and (> input-size 0) (not (vm-mapped input input-size))))
           rc-codec-bad-argument)
          ((and (/= eos 0) (= input-size 0) (/= (aref *nv-c-in-cnt* s) 0)
                (/= (aref *nv-in-eos* (+ (* s nvideo-inputs)
                                         (mod (+ (aref *nv-c-in-head* s) (aref *nv-c-in-cnt* s) -1)
                                              nvideo-inputs)))
                    0))
           (setq consumed 0) rc-ok)
          (t
           (let ((need (+ (if (/= input-size 0) 1 0) (if (/= eos 0) 1 0))))
             (declare (type (unsigned-byte 32) need))
             (if (> (+ (aref *nv-c-in-cnt* s) need) nvideo-inputs)
                 (progn (gsv-codec-submission-ev s) rc-codec-input-full)
                 (progn
                   (when (/= input-size 0)
                     (let* ((cnt (aref *nv-c-in-cnt* s))
                            (slot (mod (+ (aref *nv-c-in-head* s) cnt) nvideo-inputs))
                            (idx (+ (* s nvideo-inputs) slot)))
                       (declare (type (unsigned-byte 32) cnt slot idx))
                       (setf (aref *nv-in-ts* idx) timestamp
                             (aref *nv-in-size* idx) (wrap 32 input-size)
                             (aref *nv-in-eos* idx) 0
                             (aref *nv-c-in-cnt* s) (+ cnt 1))))
                   (when (/= eos 0)
                     (let* ((cnt (aref *nv-c-in-cnt* s))
                            (slot (mod (+ (aref *nv-c-in-head* s) cnt) nvideo-inputs))
                            (idx (+ (* s nvideo-inputs) slot)))
                       (declare (type (unsigned-byte 32) cnt slot idx))
                       (setf (aref *nv-in-ts* idx) timestamp
                             (aref *nv-in-size* idx) 0
                             (aref *nv-in-eos* idx) 1
                             (aref *nv-c-in-cnt* s) (+ cnt 1))))
                   (gsv-codec-kick s)
                   (gsv-codec-submission-ev s)
                   (setq consumed input-size)
                   rc-ok)))))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 115 "Finalize"
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (when (< s nvideo-codecs) (gsv-codec-reset s)))
  rc-ok)

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 200 "InitializeWithTransferMemory"
  :args ((size u64) (codec u32) (input-format u32) (output-format u32))
  :handles ((memory copy))
  :unsorted t
  (gsv-codec-init-tmem self memory size codec input-format output-format))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 201 "InitializeH264WithTransferMemory"
  :args ((size u64) (codec u32) (input-format u32) (output-format u32) (extra u32))
  :handles ((memory copy))
  :unsorted t
  (gsv-codec-init-tmem self memory size codec input-format output-format))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 207 "Stop"
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (if (or (>= s nvideo-codecs) (/= (aref *nv-c-state* s) nvideo-configured))
        rc-codec-bad-state
        (progn
          (setf (aref *nv-c-in-head* s) 0 (aref *nv-c-in-cnt* s) 0
                (aref *nv-c-started* s) 0 (aref *nv-c-eos* s) 0)
          (gsv-codec-submission-ev s)
          rc-ok))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 210 "InitializeWithProcess"
  :args ((size u64) (codec u32) (input-format u32) (output-format u32))
  :handles ((process copy))
  :unsorted t
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (if (>= s nvideo-codecs)
        rc-codec-bad-state
        (gsv-codec-init s tmem-max size codec input-format output-format))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 212 "UnregisterImage"
  :args ((image u32) (reserved (bytes #x1C 4)))
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (if (or (>= s nvideo-codecs) (= image 0))
        rc-codec-not-found
        (let ((i (gsv-nv-image-idx s image)))
          (declare (type (unsigned-byte 32) i))
          (if (= i nvideo-images)
              rc-codec-not-found
              (let ((idx (+ (* s nvideo-images) i)))
                (declare (type (unsigned-byte 32) idx))
                (setf (aref *nv-img-id* idx) 0 (aref *nv-img-fence* idx) 0
                      (aref *nv-img-queued* idx) 0 (aref *nv-img-wait-id* idx) #xFFFFFFFF
                      (aref *nv-img-wait-val* idx) 0)
                rc-ok))))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 213 "GetOutputProperties"
  :outs ((properties (bytes #x40 4)))
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (if (or (>= s nvideo-codecs) (= (aref *nv-c-out-cnt* s) 0))
        rc-codec-output-empty
        (let* ((head (aref *nv-c-out-head* s))
               (pbase (* (+ (* s nvideo-outputs) head) nvideo-props)))
          (declare (type (unsigned-byte 32) head pbase))
          (dotimes (k nvideo-props)
            (out-put (+ properties (* 4 k)) 4 (aref *nv-out-props* (+ pbase k))))
          (setf (aref *nv-c-out-head* s) (mod (+ head 1) nvideo-outputs)
                (aref *nv-c-out-cnt* s) (- (aref *nv-c-out-cnt* s) 1))
          (gsv-codec-kick s)
          rc-ok))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 311 "RegisterImage"
  :args ((image u32) (reserved (bytes #xC 4)))
  :outs ((fence "nn::gsv::VideoFence"))
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (cond ((or (>= s nvideo-codecs) (= (aref *nv-c-state* s) nvideo-new)) rc-codec-bad-state)
          ((or (= image 0) (= (gsv-pool-of image) gsv-pools)) rc-codec-not-found)
          ((/= (gsv-nv-image-idx s image) nvideo-images) rc-codec-bad-state)
          (t
           (let ((free (gsv-nv-image-idx s 0)))
             (declare (type (unsigned-byte 32) free))
             (if (= free nvideo-images)
                 rc-codec-no-room
                 (let ((sp (aref *nv-c-syncpt* s)))
                   (declare (type (unsigned-byte 32) sp))
                   (when (= sp 0)
                     (setq sp (nv-syncpt-alloc))
                     (when (/= sp 0)
                       (let ((val (maxwell-syncpt-read sp)))
                         (declare (type (unsigned-byte 32) val))
                         (setf (aref *nv-c-syncpt* s) sp
                               (aref *nv-c-issued* s) val
                               (aref *nv-c-next-fence* s) val))))
                   (if (= sp 0)
                       rc-codec-no-room
                       (let* ((val (wrap 32 (+ (aref *nv-c-next-fence* s) 1)))
                              (idx (+ (* s nvideo-images) free)))
                         (declare (type (unsigned-byte 32) val idx))
                         (setf (aref *nv-c-next-fence* s) val
                               (aref *nv-img-id* idx) image
                               (aref *nv-img-fence* idx) val
                               (aref *nv-img-queued* idx) 1
                               (aref *nv-img-wait-id* idx) #xFFFFFFFF
                               (aref *nv-img-wait-val* idx) 0)
                         (gsv-video-fence s val fence)
                         (gsv-codec-kick s)
                         rc-ok)))))))))

;; UNVERIFIED
(defipc-command "nn::gsv::INativeVideoCodec" 314 "ReleaseImage"
  :args ((image u32) (reserved u32) (wait "nn::gsv::NativeSyncHandle") (reserved2 u64))
  :outs ((fence "nn::gsv::VideoFence"))
  (let ((s (gsv-codec-slot self)))
    (declare (type (unsigned-byte 32) s))
    (if (or (>= s nvideo-codecs) (= image 0))
        rc-codec-not-found
        (let ((i (gsv-nv-image-idx s image)))
          (declare (type (unsigned-byte 32) i))
          (if (= i nvideo-images)
              rc-codec-not-found
              (let ((idx (+ (* s nvideo-images) i)))
                (declare (type (unsigned-byte 32) idx))
                (when (= (aref *nv-img-queued* idx) 0)
                  (let ((val (wrap 32 (+ (aref *nv-c-next-fence* s) 1)))
                        (wid (wrap 32 (lognot (wr32 wait))))
                        (wval (wr32 (+ wait 8))))
                    (declare (type (unsigned-byte 32) val wid wval))
                    (setf (aref *nv-c-next-fence* s) val
                          (aref *nv-img-queued* idx) 1
                          (aref *nv-img-fence* idx) val
                          (aref *nv-img-wait-id* idx) (if (< wid 192) wid #xFFFFFFFF)
                          (aref *nv-img-wait-val* idx) wval)))
                (gsv-video-fence s (aref *nv-img-fence* idx) fence)
                (gsv-codec-kick s)
                rc-ok))))))
