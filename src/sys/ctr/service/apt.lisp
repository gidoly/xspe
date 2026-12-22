;;;; apt.lisp - APT, the applet manager, as the one application with no Home Menu sees it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After ScarletNX's src/3ds/services/apt.c ([SCARLETNX], which follows
;;;; Azahar's apt.cpp) (unverified): the lock is a mutex the application's
;;;; library takes around each command; Initialize gives the notification
;;;; and parameter events and queues the startup's Wakeup, which the first
;;;; ReceiveParameter (or GlanceParameter) gives: sender 0, signal 1, no
;;;; payload. No Home Menu sends one after it; the library applets the kit
;;;; plays do (applets.lisp): the software keyboard (401h, 201h) and the Mii
;;;; selector (402h, 202h), each answering at once in the player's place.
;;;; A game registers one (PrepareToStartLibraryApplet, PreloadLibraryApplet),
;;;; sends it parameters (SendParameter: a Request for the capture block is
;;;; answered with the block, the Response) and starts it
;;;; (StartLibraryApplet); its answer waits as the one parameter for the
;;;; application (ReceiveParameter, GlanceParameter), the parameter event
;;;; signalled. Another library applet is refused by name. AppletUtility
;;;; answers zeros, but for TryLockTransition (6), which says 1. The shared
;;;; font is the open stand-in (font.lisp).
;;;;
;;;; The application's close, after Azahar's applet_manager.cpp [AZAHAR]:
;;;; PrepareToCloseApplication (22h) with "back to the system" chooses the
;;;; Home Menu; without it there is nowhere to go back to (InvalidAppletSlot,
;;;; C8A0CC04, said), as before Initialize; a parameter still waiting for the
;;;; application (the startup's Wakeup too) refuses it (C8A0CC02).
;;;; CloseApplication (27h) after it ends the run at the next vblank, said,
;;;; as the console ends the process (a game's own close never returns) and
;;;; Azahar ends its emulation with no Home Menu loaded; before it, or after a
;;;; refused one, it answers success and the application runs on.

(in-package :sys.ctr.hle)

(ctr-alias "APT:U" "snx::ctr::apt_wire")
(ctr-alias "APT:A" "snx::ctr::apt_wire")

(defconstant +apt-no-data+ #xC8A0CFEF)
(defconstant +apt-not-found+ #xC880CFFA)
(defconstant +apt-parameter-present+ #xC8A0CC02)
(defconstant +apt-already-exists+ #xC8A0CFFC)
(defconstant +apt-invalid-slot+ #xC8A0CC04)   ; InvalidAppletSlot, Applet, InvalidState, Status [AZAHAR]
(defconstant +apt-request+ 2)             ; the signals: a Request, its Response, a Message, an applet's exit
(defconstant +apt-response+ 3)
(defconstant +apt-message+ 5)
(defconstant +apt-wakeup-by-exit+ 10)
(defconstant +apt-wakeup-by-cancel+ 12)

(declaim (type u32 *apt-lock* *apt-notification* *apt-parameter* *apt-phase* *apt-percent* *apt-library*
               *apt-loaded* *apt-next* *apt-next-sender* *apt-next-signal* *apt-next-object* *apt-next-size*
               *apt-next-buf* *apt-capture* *apt-close* *apt-screen-cap* *apt-jump-media* *apt-transition-lock*)
         (type u64 *apt-jump-tid*)
         (type (simple-array u32 (8)) *apt-capture-info*))
(defparameter *apt-lock* 0)
(defparameter *apt-notification* 0)
(defparameter *apt-parameter* 0)
(defparameter *apt-phase* 0)              ; 0, 1 initialized (the Wakeup waits), 3 the Wakeup received
(defparameter *apt-percent* 0)            ; the system core's CPU time limit
(defparameter *apt-library* 0)            ; the library applet registered for the application, 0 none
(defparameter *apt-loaded* 0)             ; it was preloaded
(defparameter *apt-next* 0)               ; a parameter waits for the application: its sender, signal, object,
(defparameter *apt-next-sender* 0)        ; and its bytes (*APT-NEXT-BUF*, 1000h of the staging area)
(defparameter *apt-next-signal* 0)
(defparameter *apt-next-object* 0)
(defparameter *apt-next-size* 0)
(defparameter *apt-next-buf* 0)
(defparameter *apt-capture* 0)            ; the capture block a Request was answered with
(defparameter *apt-close* 0)              ; 1 PrepareToCloseApplication chose the Home Menu, 2 the application closed
(defparameter *apt-screen-cap* 0)         ; SetScreenCapPostPermission / GetScreenCapPostPermission
(defparameter *apt-jump-tid* 0)
(defparameter *apt-jump-media* 0)
(defparameter *apt-transition-lock* 0)
(defparameter *apt-capture-info* (make-array 8 :element-type 'u32 :initial-element 0))

(defun apt-reset ()
  (setq *apt-lock* 0 *apt-notification* 0 *apt-parameter* 0 *apt-phase* 0 *apt-percent* 0 *apt-library* 0
        *apt-loaded* 0 *apt-next* 0 *apt-next-object* 0 *apt-capture* 0 *apt-close* 0 *apt-screen-cap* 0
        *apt-jump-tid* 0 *apt-jump-media* 0 *apt-transition-lock* 0)
  (dotimes (i 8) (setf (aref *apt-capture-info* i) 0))
  (when (= *apt-next-buf* 0) (setq *apt-next-buf* (stage-alloc #x1000)))
  nil)

(defun apt-library-p (id)
  "T for an applet the kit plays: the software keyboard or the Mii selector"
  (declare (type u32 id))
  (or (= id #x201) (= id #x401) (= id #x202) (= id #x402)))

(defun apt-drop ()
  "the waiting parameter dropped, its object let go"
  (when (and (= *apt-next* 1) (/= *apt-next-object* 0)) (obj-unref *apt-next-object*))
  (setq *apt-next* 0 *apt-next-object* 0)
  nil)

(defun apt-send (sender signal object src size)
  "a parameter for the application from SENDER: SIGNAL, OBJECT (kept, 0 for none), SIZE bytes at SRC; the
   parameter event signalled"
  (declare (type u32 sender signal object src size))
  (apt-drop)
  (setq *apt-next* 1 *apt-next-sender* sender *apt-next-signal* signal *apt-next-object* object
        *apt-next-size* (min size #x1000))
  (unless (= object 0) (obj-ref object))
  (unless (= *apt-next-size* 0) (guest-move *apt-next-buf* src *apt-next-size*))
  (signal-obj *apt-parameter*)
  nil)

(defun apt-library-closed () (setq *apt-library* 0 *apt-loaded* 0) nil)

(defctr-command "snx::ctr::apt_wire" #x1 "GetLockHandle"
  :args ((attributes u32))
  :outs ((corrected u32) (state u32))
  :out-handles ((lock copy))
  (when (= *apt-lock* 0)
    (setq *apt-lock* (obj-new +o-mutex+))
    (unless (= *apt-lock* 0) (obj-ref *apt-lock*)))
  (setq corrected attributes state 0 lock (copy-handle *apt-lock*))
  (if (= lock 0) +r-out-of-handles+ +ok+))

(defctr-command "snx::ctr::apt_wire" #x2 "Initialize"
  :args ((app-id u32) (attributes u32))
  :out-handles ((notification copy) (parameter copy))
  (when (= *apt-notification* 0)
    (setq *apt-notification* (event-new 0) *apt-parameter* (event-new 0)))
  (setq notification (copy-handle *apt-notification*) parameter (copy-handle *apt-parameter*))
  (say 1 "ctr: APT: application " (hex app-id 3) " initialized")
  ;; the startup's Wakeup waits for the application
  (setq *apt-phase* 1)
  (setf (oa *apt-parameter*) 1)
  +ok+)

(defctr-command "snx::ctr::apt_wire" #x3 "Enable"
  :args ((attributes u32))
  +ok+)

(defctr-command "snx::ctr::apt_wire" #x9 "IsRegistered"
  :args ((app-id u32))
  :outs ((registered u32))
  (setq registered (if (if (= app-id #x300) (/= *apt-phase* 0) (and (/= *apt-library* 0) (= app-id *apt-library*))) 1 0))
  +ok+)

;; CancelParameter: the waiting parameter goes when it is from SENDER and for the application, each as asked
(defctr-command "snx::ctr::apt_wire" #xF "CancelParameter"
  :args ((check-sender u32) (sender u32) (check-receiver u32) (receiver u32))
  :outs ((cancelled u32))
  (setq cancelled (if (and (= *apt-next* 1) (or (= (logand check-sender #xFF) 0) (= *apt-next-sender* sender))
                           (or (= (logand check-receiver #xFF) 0) (= receiver #x300)))
                      1 0))
  (when (= cancelled 1) (apt-drop))
  +ok+)

(defctr-command "snx::ctr::apt_wire" #x18 "PrepareToStartLibraryApplet"
  :args ((app-id u32))
  (cond ((not (apt-library-p app-id))
         (say 0 "ctr: APT: library applet " (hex app-id 3) " asked for: the kit plays the software keyboard (401) "
              "and the Mii selector (402) alone, refused")
         +apt-not-found+)
        ((= *apt-phase* 0) +r-invalid-state+)
        ((= *apt-next* 1) +apt-parameter-present+)
        ((/= *apt-library* 0) +apt-already-exists+)
        (t (setq *apt-library* app-id *apt-loaded* 0) +ok+)))

(defctr-command "snx::ctr::apt_wire" #x43 "NotifyToWait"
  :args ((app-id u32))
  +ok+)

(defctr-command "snx::ctr::apt_wire" #x44 "GetSharedFont"
  :outs ((address u32))
  :out-handles ((font copy))
  (when (= *font-block* 0) (setq *font-block* (font-load)))
  (if (= *font-block* 0)
      #xFFFFFFFF
      (progn (setq address (oa *font-block*) font (copy-handle *font-block*)) +ok+)))

(defctr-command "snx::ctr::apt_wire" #x101 "GetTargetPlatform"
  :outs ((platform u32))
  (setq platform 0) +ok+)
(defctr-command "snx::ctr::apt_wire" #x102 "IsNew3DS"
  :outs ((is-new u32))
  (setq is-new 0) +ok+)

;; PreloadLibraryApplet(app ID): registered and loaded at once, as Azahar's preload finishes in the same call
(defctr-raw-command "snx::ctr::apt_wire" #x16 (1 0)
  (let ((id (in 1)))
    (declare (type u32 id))
    (cond ((/= *apt-library* 0) +apt-already-exists+)
          ((not (apt-library-p id))
           (say 0 "ctr: APT: library applet " (hex id 3) " preloaded: the kit plays the software keyboard (401) and "
                "the Mii selector (402) alone, refused")
           +apt-not-found+)
          (t (setq *apt-library* id *apt-loaded* 1) +ok+))))

;; GetAppletInfo(app ID) -> the title (two words), the media type (SDMC), registered, loaded, the position
(defun ipc-apt-get-applet-info ()
  (let ((id (in 1)))
    (declare (type u32 id))
    (if (if (= id #x300) (= *apt-phase* 0) (or (= *apt-library* 0) (/= id *apt-library*)))
        (ipc-error +apt-not-found+)
        (progn (out 0 #x000601C0) (out 1 +ok+) (out 2 (ldb (byte 32 0) *title-id*)) (out 3 (ldb (byte 32 32) *title-id*))
               (out 4 1) (out 5 1) (out 6 (if (and (/= id #x300) (= *apt-loaded* 1)) 1 0))
               (out 7 (if (= id #x300) 0 1)))))
  nil)

;; SendParameter(source, destination, signal, size; a copied handle; the bytes as static buffer): to the library
;; applet registered alone. A Request whose 32-byte capture info names a size is answered with the capture
;; block (block-sys), the Response; the software keyboard takes a Message or a cancel (applets.lisp)
(defun ipc-apt-send-parameter ()
  (let* ((dst (in 2)) (signal (in 3)) (size (in 4)) (o (handle-obj (in 6))) (src (in 8)) (want (rd32 src)))
    (declare (type u32 dst signal size o src want))
    (cond ((or (= *apt-library* 0) (/= dst *apt-library*))
           (say 0 "ctr: APT: a parameter for " (hex dst 3) ", which runs no applet here: refused")
           (ipc-error +apt-not-found+))
          ((= *apt-next* 1) (ipc-error +apt-parameter-present+))
          ((and (= signal +apt-request+) (= size #x20) (> want 0) (<= want #x200000))
           (when (or (= *apt-capture* 0) (< (ob *apt-capture*) want))
             (let ((b (block-sys want)))
               (declare (type u32 b))
               (unless (= b 0) (obj-ref b) (unless (= *apt-capture* 0) (obj-unref *apt-capture*)) (setq *apt-capture* b))))
           (if (= *apt-capture* 0)
               (ipc-error +r-out-of-memory+)
               (progn (apt-send *apt-library* +apt-response+ *apt-capture* 0 0) (out 0 #x000C0040) (out 1 +ok+))))
          ((or (= *apt-library* #x201) (= *apt-library* #x401))
           (let ((r (swkbd-parameter signal src size o)))
             (declare (type u32 r))
             (if (= r +ok+) (progn (out 0 #x000C0040) (out 1 +ok+)) (ipc-error r))))
          (t (say 0 "ctr: APT: the Mii selector takes no signal " (udec signal) " (" (udec size)
                  " bytes): it answers as it starts")
             (ipc-error +r-invalid-state+))))
  nil)

;; StartLibraryApplet(app ID, size; a copied handle; the parameter as static buffer): the registered applet
;; starts and answers
(defun ipc-apt-start-library-applet ()
  (let ((id (in 1)) (size (in 2)) (o (handle-obj (in 4))) (src (in 6)))
    (declare (type u32 id size o src))
    (cond ((or (= *apt-library* 0) (/= id *apt-library*))
           (say 0 "ctr: APT: library applet " (hex id 3) " started, not registered: refused")
           (ipc-error +apt-not-found+))
          ((= *apt-next* 1) (ipc-error +apt-parameter-present+))
          (t (let ((r (if (or (= id #x201) (= id #x401)) (swkbd-start src size o) (mii-selector-start src size))))
               (declare (type u32 r))
               (if (= r +ok+) (progn (out 0 #x001E0040) (out 1 +ok+)) (ipc-error r))))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "snx::ctr::apt_wire" #x6 'ipc-apt-get-applet-info)
  (ctr-body-add "snx::ctr::apt_wire" #xC 'ipc-apt-send-parameter)
  (ctr-body-add "snx::ctr::apt_wire" #x1E 'ipc-apt-start-library-applet))

;; InquireNotification(app ID) -> the signal: none
(defctr-raw-command "snx::ctr::apt_wire" #xB (2 0) (out 2 0) +ok+)

(defun apt-parameter (id glance)
  "ReceiveParameter (#xD) or GlanceParameter (#xE): (app ID, size) -> sender, signal, actual size, a moved
   handle, the payload in receive buffer 0 (padded with zeros to SIZE): the startup's Wakeup first, then the
   parameter waiting (taken, but by a glance)"
  (declare (type u32 id glance))
  (let ((size (in 2)) (address (receive-buffer 0)))
    (declare (type u32 size address))
    (cond ((and (/= *apt-phase* 1) (= *apt-next* 0)) (ipc-error +apt-no-data+))
          ((and (> size 0) (or (= address 0) (< (receive-size 0) size))) (ipc-error +r-invalid-combination+))
          ((= *apt-phase* 1)
           (when (> size 0) (host-mem-zero address size))
           (out 0 (logior (ash id 16) #x104))
           (out 1 0)
           (out 2 0) (out 3 1) (out 4 0) (out 5 #x10) (out 6 0)
           (out 7 (logior (ash size 14) 2)) (out 8 address)
           (when (= glance 0) (setq *apt-phase* 3)))
          (t (let ((n (min size *apt-next-size*))
                   (h (if (= *apt-next-object* 0) 0 (handle-new *apt-next-object*))))
               (declare (type u32 n h))
               (when (> size 0) (host-mem-zero address size))
               (unless (= n 0) (guest-move address *apt-next-buf* n))
               (out 0 (logior (ash id 16) #x104))
               (out 1 0)
               (out 2 *apt-next-sender*) (out 3 *apt-next-signal*) (out 4 n) (out 5 #x10) (out 6 h)
               (out 7 (logior (ash size 14) 2)) (out 8 address)
               (when (= glance 0) (apt-drop))))))
  nil)

(defun ipc-apt-receive-parameter () (apt-parameter #xD 0))
(defun ipc-apt-glance-parameter () (apt-parameter #xE 1))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "snx::ctr::apt_wire" #xD 'ipc-apt-receive-parameter)
  (ctr-body-add "snx::ctr::apt_wire" #xE 'ipc-apt-glance-parameter))

;; AppletUtility(utility, input size, output size, the input as static buffer 1) -> the utility's result,
;; the output in receive buffer 0
(defun ipc-apt-applet-utility ()
  (let ((utility (in 1)) (size (in 3)) (address (receive-buffer 0)))
    (if (and (> size 0) (= address 0))
        (ipc-error +r-invalid-combination+)
        (progn
          (when (> size 0)
            (host-mem-zero address (min size #x1000))
            (when (= utility 6) (wr8 address 1)))
          (out 0 #x004B0082) (out 1 0) (out 2 0)
          (out 3 (logior (ash size 14) 2)) (out 4 address))))
  nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "snx::ctr::apt_wire" #x4B 'ipc-apt-applet-utility))

;; PrepareToCloseApplication(back to the system, a byte)
(defctr-raw-command "snx::ctr::apt_wire" #x22 (1 0)
  (let ((back (logand (in 1) #xFF)))
    (declare (type u32 back))
    (setq *apt-close* 0)
    (cond ((= *apt-phase* 0)
           (say 0 "ctr: APT: PrepareToCloseApplication before Initialize: no application is active, refused (C8A0CC04)")
           +apt-invalid-slot+)
          ((= back 0)
           (say 0 "ctr: APT: PrepareToCloseApplication not back to the system (0): no Home Menu or system applet "
                "runs to go to, refused (C8A0CC04)")
           +apt-invalid-slot+)
          ((or (= *apt-phase* 1) (= *apt-next* 1)) +apt-parameter-present+)
          (t (setq *apt-close* 1) +ok+))))

;; CloseApplication(the parameter's size; a handle; the parameter as static buffer): for the Home Menu, which
;; the kit has not: the run ends at the next vblank (APT-VBLANK)
(defctr-raw-command "snx::ctr::apt_wire" #x27 (1 0)
  (when (= *apt-close* 1) (setq *apt-close* 2))
  +ok+)

(defun apt-vblank ()
  "the application closed after PrepareToCloseApplication: the run ends, said"
  (when (and (= *apt-close* 2) (= *cpu-stopped* 0))
    (say 0 "ctr: APT: the application closed itself (CloseApplication) and no Home Menu takes it back: the run "
         "ends, as the console ends its process")
    (cpu-stop 0))
  nil)

;; SetApplicationCpuTimeLimit(1, percent), GetApplicationCpuTimeLimit(1) -> the percent
(defctr-raw-command "snx::ctr::apt_wire" #x4F (1 0)
  (let ((pct (in 2)))
    (declare (type u32 pct))
    (if (> pct 80) +r-invalid-combination+ (progn (setq *apt-percent* pct) +ok+))))
(defctr-raw-command "snx::ctr::apt_wire" #x50 (2 0) (out 2 *apt-percent*) +ok+)
;; ReplySleepQuery(app ID, reply), ReplySleepNotificationComplete(app ID)
(defctr-raw-command "snx::ctr::apt_wire" #x3E (1 0) +ok+)
(defctr-raw-command "snx::ctr::apt_wire" #x3F (1 0) +ok+)
;; Finalize(app ID)
(defctr-raw-command "snx::ctr::apt_wire" #x4 (1 0)
  (when (= (in 1) #x300) (setq *apt-phase* 0))
  +ok+)
;; GetAppletManInfo(pos) -> cur_pos, req_app_id, home_menu_id, active_app_id
(defctr-raw-command "snx::ctr::apt_wire" #x5 (5 0)
  (out 2 0) (out 3 #x300) (out 4 #x101) (out 5 #x300) +ok+)
;; GetAppletProgramInfo(app ID, flags) -> title_id (u64)
(defctr-raw-command "snx::ctr::apt_wire" #x7 (3 0)
  (wr64 (+ *cb* 8) *title-id*) +ok+)
;; CancelLibraryApplet(app_exiting)
(defctr-raw-command "snx::ctr::apt_wire" #x3B (1 0)
  (apt-library-closed) (apt-drop) +ok+)
;; SendCaptureBufferInfo(size, static_buf0)
(defctr-raw-command "snx::ctr::apt_wire" #x40 (1 0)
  (let ((size (min (in 1) 32)) (src (in 3)))
    (declare (type u32 size src))
    (dotimes (i 8) (setf (aref *apt-capture-info* i) 0))
    (unless (= src 0)
      (dotimes (i (floor size 4))
        (setf (aref *apt-capture-info* i) (rd32 (+ src (* i 4)))))))
  +ok+)
;; ReceiveCaptureBufferInfo(size) -> actual_size, static_buf0
(defun ipc-apt-receive-capture ()
  (let* ((want (in 1)) (to (receive-buffer 0))
         (n (if (= to 0) 0 (min want (min 32 (receive-size 0))))))
    (declare (type u32 want to n))
    (dotimes (i (floor n 4))
      (wr32 (+ to (* i 4)) (aref *apt-capture-info* i)))
    (out 0 #x00410082) (out 1 +ok+) (out 2 n)
    (out 3 (logior (ash n 14) 2)) (out 4 to))
  nil)
;; GetWirelessRebootInfo(size) -> zeros in receive buffer 0
(defun ipc-apt-wireless-reboot ()
  (let* ((want (in 1)) (to (receive-buffer 0))
         (n (if (= to 0) 0 (min want (min #x100 (receive-size 0))))))
    (declare (type u32 want to n))
    (unless (= n 0) (host-mem-zero to n))
    (out 0 #x00450042) (out 1 +ok+)
    (out 2 (logior (ash n 14) 2)) (out 3 to))
  nil)
;; GetStartupArgument(size, type) -> exists=0, zeros in receive buffer 0
(defun ipc-apt-startup-arg ()
  (let* ((want (in 1)) (to (receive-buffer 0))
         (n (if (= to 0) 0 (min want (min #x1000 (receive-size 0))))))
    (declare (type u32 want to n))
    (unless (= n 0) (host-mem-zero to n))
    (out 0 #x00080082) (out 1 +ok+) (out 2 0)
    (out 3 (logior (ash n 14) 2)) (out 4 to))
  nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "snx::ctr::apt_wire" #x8 'ipc-apt-startup-arg)
  (ctr-body-add "snx::ctr::apt_wire" #x41 'ipc-apt-receive-capture)
  (ctr-body-add "snx::ctr::apt_wire" #x45 'ipc-apt-wireless-reboot))
;; FinishPreloadingLibraryApplet(app ID)
(defctr-raw-command "snx::ctr::apt_wire" #x17 (1 0)
  (let ((id (in 1)))
    (declare (type u32 id))
    (if (and (/= *apt-library* 0) (= id *apt-library*))
        (progn (setq *apt-loaded* 1) +ok+)
        +apt-not-found+)))
;; PrepareToCloseLibraryApplet(not_pause, exiting, jump_home), CloseLibraryApplet(...)
(defctr-raw-command "snx::ctr::apt_wire" #x23 (1 0) +ok+)
(defctr-raw-command "snx::ctr::apt_wire" #x28 (1 0) (apt-library-closed) +ok+)
;; PrepareToDoApplicationJump(flags, tid_lo, tid_hi, media), DoApplicationJump(...)
(defctr-raw-command "snx::ctr::apt_wire" #x3C (1 0)
  (setq *apt-jump-tid* (rd64 (+ *cb* 8))
        *apt-jump-media* (logand (in 4) #xFF))
  +ok+)
(defctr-raw-command "snx::ctr::apt_wire" #x3D (1 0) +ok+)
;; SleepSystem(flags)
(defctr-raw-command "snx::ctr::apt_wire" #x42 (1 0) +ok+)
;; GetProgramIDOnApplicationJump() -> current_tid (u64), target_tid (u64)
(defctr-raw-command "snx::ctr::apt_wire" #x48 (5 0)
  (wr64 (+ *cb* 8) *title-id*)
  (wr64 (+ *cb* 16) *apt-jump-tid*)
  +ok+)
;; LockTransition(transition, flag), TryLockTransition(transition) -> acquired, UnlockTransition(transition)
(defctr-raw-command "snx::ctr::apt_wire" #x4C (1 0) (setq *apt-transition-lock* 1) +ok+)
(defctr-raw-command "snx::ctr::apt_wire" #x4D (2 0)
  (if (= *apt-transition-lock* 0)
      (progn (setq *apt-transition-lock* 1) (out 2 1))
      (out 2 0))
  +ok+)
(defctr-raw-command "snx::ctr::apt_wire" #x4E (1 0) (setq *apt-transition-lock* 0) +ok+)
;; SetScreenCapPostPermission(perm), GetScreenCapPostPermission -> perm, CheckNew3DSApp -> 0
(defctr-raw-command "snx::ctr::apt_wire" #x55 (1 0) (setq *apt-screen-cap* (in 1)) +ok+)
(defctr-raw-command "snx::ctr::apt_wire" #x56 (2 0) (out 2 *apt-screen-cap*) +ok+)
(defctr-raw-command "snx::ctr::apt_wire" #x58 (2 0) (out 2 0) +ok+)
