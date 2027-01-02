;;;; vsh.lisp - LV2 VSH/system syscalls: sys_config, sys_storage, sys_console, sys_btsetting.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; General LV2 syscalls used by system software (VSH) and internal firmware modules:
;;;;   213, 398    sys_console_write2 / sys_console_write (TTY output)
;;;;   382         sys_sm_initialize
;;;;   516..525    sys_config_* (subscription-based service event store over event queues)
;;;;   600..616    sys_storage_* (block storage device discovery, handles and info)
;;;;   635         sys_btsetting_if
;;;; Layouts, device IDs, and error codes follow [RPCS3] lv2/sys_config.cpp,
;;;; lv2/sys_storage.cpp, lv2/sys_console.cpp and lv2/sys_btsetting.cpp (facts only).

(in-package :sys.ps3.lv2)

;;; ---- console write, system manager init, bluetooth settings ----------------------

(deflv2 213 "sys_console_write2" ((buf u32) (len u32))
  (when (and (/= buf 0) (> len 0) (< len #x80000000))
    (host-tty-write 0 buf len))
  cell_ok)

(deflv2 382 "sys_sm_initialize" ()
  cell_ok)

(deflv2 398 "sys_console_write" ((buf u32) (len u32))
  (when (and (/= buf 0) (> len 0) (< len #x80000000))
    (host-tty-write 0 buf len))
  cell_ok)

(deflv2 635 "sys_btsetting_if" ((cmd u64) (msg u32))
  cell_ok)

;;; ---- sys_config (516..525) -------------------------------------------------------
;;;; Subscription-based data store backed by LV2 event queues:
;;;;   - handles (516/517) attach to an event queue;
;;;;   - listeners (519/520) subscribe to a service ID (repeating or one-shot);
;;;;   - services (521/522) register a payload and notify matching listeners;
;;;;   - events (518) carry the matching service snapshot to the listener's queue.

(defconstant cfg-hdl-base #x52000000)
(defconstant cfg-lis-base #x53000000)
(defconstant cfg-svc-base #x54000000)
(defconstant cfg-hdl-max 32)
(defconstant cfg-lis-max 64)
(defconstant cfg-svc-max 64)
(defconstant cfg-evt-max 64)
(defconstant cfg-data-max 256)
(defconstant cfg-event-source-service 1)
(defconstant cfg-svc-padmanager #x11)
(defconstant cfg-svc-padmanager2 #x12)

;; config handles: 0 = free, else event queue slot + 1
(declaim (type (simple-array (unsigned-byte 16) (32)) *cfg-hdl-eq*)
         ;; listeners: hdl slot + 1 (0 = free), type (0 once, 1 repeating), filter0 (first byte of in), service-id, min-verbosity
         (type (simple-array (unsigned-byte 8) (64)) *cfg-lis-hdl* *cfg-lis-type* *cfg-lis-f0*)
         (type (simple-array (unsigned-byte 64) (64)) *cfg-lis-svc-id* *cfg-lis-min-verb*)
         ;; services: active (0 = free), size, service-id, user-id, verbosity, flat data buffer
         (type (simple-array (unsigned-byte 8) (64)) *cfg-svc-used*)
         (type (simple-array (unsigned-byte 32) (64)) *cfg-svc-size*)
         (type (simple-array (unsigned-byte 64) (64)) *cfg-svc-id* *cfg-svc-uid* *cfg-svc-verb*)
         (type (simple-array (unsigned-byte 8) (16384)) *cfg-svc-data*)
         ;; pending service events: hdl slot + 1 (0 = free), registered (0/1), listener id, size, ids, data
         (type (simple-array (unsigned-byte 8) (64)) *cfg-evt-hdl* *cfg-evt-reg*)
         (type (simple-array (unsigned-byte 32) (64)) *cfg-evt-id* *cfg-evt-lis* *cfg-evt-size*)
         (type (simple-array (unsigned-byte 64) (64)) *cfg-evt-svc-id* *cfg-evt-uid* *cfg-evt-verb*)
         (type (simple-array (unsigned-byte 8) (16384)) *cfg-evt-data*)
         (type (unsigned-byte 32) *cfg-next-evt-id*)
         (type (unsigned-byte 8) *cfg-init*))

(defparameter *cfg-hdl-eq* (make-array 32 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *cfg-lis-hdl* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-lis-type* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-lis-f0* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-lis-svc-id* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-lis-min-verb* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-svc-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-svc-size* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cfg-svc-id* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-svc-uid* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-svc-verb* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-svc-data* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-evt-hdl* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-evt-reg* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-evt-id* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cfg-evt-lis* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cfg-evt-size* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cfg-evt-svc-id* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-evt-uid* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-evt-verb* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cfg-evt-data* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cfg-next-evt-id* 1)
(defparameter *cfg-init* 0)

(defun cfg-seed-pad-service (slot service-id)
  "seed an internal PADMANAGER service entry with a standard 26-byte controller HID descriptor"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) service-id))
  (let ((base (* slot cfg-data-max)))
    (declare (type (unsigned-byte 32) base))
    (setf (aref *cfg-svc-used* slot) 1
          (aref *cfg-svc-id* slot) service-id
          (aref *cfg-svc-uid* slot) 0
          (aref *cfg-svc-verb* slot) 1
          (aref *cfg-svc-size* slot) 26)
    (dotimes (k 26) (setf (aref *cfg-svc-data* (+ base k)) 0))
    (setf (aref *cfg-svc-data* (+ base 0)) #x01 (aref *cfg-svc-data* (1+ base)) #x01
          (aref *cfg-svc-data* (+ base 2)) #x02 (aref *cfg-svc-data* (+ base 3)) #x02
          (aref *cfg-svc-data* (+ base 10)) #x05 (aref *cfg-svc-data* (+ base 11)) #x4C
          (aref *cfg-svc-data* (+ base 12)) #x02 (aref *cfg-svc-data* (+ base 13)) #x68
          (aref *cfg-svc-data* (+ base 15)) #x10 (aref *cfg-svc-data* (+ base 16)) #x91
          (aref *cfg-svc-data* (+ base 17)) #x88 (aref *cfg-svc-data* (+ base 18)) #x04
          (aref *cfg-svc-data* (+ base 21)) #x07)))

(defun cfg-ensure-init ()
  (when (= *cfg-init* 0)
    (setq *cfg-init* 1)
    (cfg-seed-pad-service 0 cfg-svc-padmanager)
    (cfg-seed-pad-service 1 cfg-svc-padmanager2)))

(defun cfg-listener-matches-p (lis-slot svc-slot)
  (declare (type (unsigned-byte 32) lis-slot svc-slot))
  (and (= (aref *cfg-lis-svc-id* lis-slot) (aref *cfg-svc-id* svc-slot))
       (>= (aref *cfg-svc-verb* svc-slot) (aref *cfg-lis-min-verb* lis-slot))
       (or (/= (aref *cfg-lis-svc-id* lis-slot) cfg-svc-padmanager)
           (= (aref *cfg-lis-f0* lis-slot) 1))))

(defun cfg-hdl-slot (id)
  (declare (type (unsigned-byte 32) id))
  (let ((s (- (logand id #xFFFFFF) 1)))
    (if (and (= (logand id #xFF000000) cfg-hdl-base) (>= (logand id #xFFFFFF) 1)
             (< s cfg-hdl-max) (/= (aref *cfg-hdl-eq* s) 0))
        s
        cfg-hdl-max)))

(defun cfg-lis-slot (id)
  (declare (type (unsigned-byte 32) id))
  (let ((s (- (logand id #xFFFFFF) 1)))
    (if (and (= (logand id #xFF000000) cfg-lis-base) (>= (logand id #xFFFFFF) 1)
             (< s cfg-lis-max) (/= (aref *cfg-lis-hdl* s) 0))
        s
        cfg-lis-max)))

(defun cfg-svc-slot (id)
  (declare (type (unsigned-byte 32) id))
  (let ((s (- (logand id #xFFFFFF) 1)))
    (if (and (= (logand id #xFF000000) cfg-svc-base) (>= (logand id #xFFFFFF) 1)
             (< s cfg-svc-max) (/= (aref *cfg-svc-used* s) 0))
        s
        cfg-svc-max)))

(defun cfg-post-service-event (lis-slot svc-slot registered)
  "queue a service event for listener LIS-SLOT about service SVC-SLOT -> T on success"
  (declare (type (unsigned-byte 32) lis-slot svc-slot) (type (unsigned-byte 8) registered))
  (let ((h-tag (aref *cfg-lis-hdl* lis-slot)))
    (when (= h-tag 0) (return-from cfg-post-service-event nil))
    (let* ((h-slot (1- h-tag))
           (eq-tag (aref *cfg-hdl-eq* h-slot)))
      (when (= eq-tag 0) (return-from cfg-post-service-event nil))
      (let ((eslot cfg-evt-max))
        (declare (type (unsigned-byte 32) eslot))
        (dotimes (i cfg-evt-max)
          (when (and (= eslot cfg-evt-max) (= (aref *cfg-evt-hdl* i) 0)) (setq eslot i)))
        (when (= eslot cfg-evt-max) (return-from cfg-post-service-event nil))
        (let* ((eid *cfg-next-evt-id*)
               (dsize (if (= registered 1) (aref *cfg-svc-size* svc-slot) 0))
               (buf-needed (if (= registered 1) (+ 40 dsize) 24))
               (lis-id (logior cfg-lis-base (1+ lis-slot)))
               (hdl-id (logior cfg-hdl-base (1+ h-slot))))
          (declare (type (unsigned-byte 32) eid dsize buf-needed lis-id hdl-id))
          (setq *cfg-next-evt-id* (wrap 32 (1+ eid)))
          (when (= *cfg-next-evt-id* 0) (setq *cfg-next-evt-id* 1))
          (setf (aref *cfg-evt-hdl* eslot) h-tag
                (aref *cfg-evt-reg* eslot) registered
                (aref *cfg-evt-id* eslot) eid
                (aref *cfg-evt-lis* eslot) lis-id
                (aref *cfg-evt-size* eslot) dsize
                (aref *cfg-evt-svc-id* eslot) (aref *cfg-svc-id* svc-slot)
                (aref *cfg-evt-uid* eslot) (aref *cfg-svc-uid* svc-slot)
                (aref *cfg-evt-verb* eslot) (aref *cfg-svc-verb* svc-slot))
          (dotimes (k dsize)
            (setf (aref *cfg-evt-data* (+ (* eslot cfg-data-max) k))
                  (aref *cfg-svc-data* (+ (* svc-slot cfg-data-max) k))))
          (let ((eq-slot (1- eq-tag)))
            (when (= (aref *obj-kind* eq-slot) obj-equeue)
              (eq-send eq-slot cfg-event-source-service hdl-id
                       (logior eid (ash registered 32)) buf-needed)))
          t)))))

(deflv2 516 "sys_config_open" ((equeue-hdl u32) (out-hdl u32))
  (let ((eq-s (obj-find equeue-hdl obj-equeue)))
    (cond ((= eq-s obj-max) cell_esrch)
          ((= out-hdl 0) cell_efault)
          (t (cfg-ensure-init)
             (let ((slot cfg-hdl-max))
               (declare (type (unsigned-byte 32) slot))
               (dotimes (i cfg-hdl-max)
                 (when (and (= slot cfg-hdl-max) (= (aref *cfg-hdl-eq* i) 0)) (setq slot i)))
               (if (= slot cfg-hdl-max)
                   cell_eagain
                   (progn
                     (setf (aref *cfg-hdl-eq* slot) (1+ eq-s))
                     (mem-write 32 out-hdl (logior cfg-hdl-base (1+ slot)))
                     cell_ok)))))))

(deflv2 517 "sys_config_close" ((config-hdl u32))
  (let ((s (cfg-hdl-slot config-hdl)))
    (if (= s cfg-hdl-max)
        cell_esrch
        (let ((tag (1+ s)))
          (setf (aref *cfg-hdl-eq* s) 0)
          (dotimes (i cfg-lis-max)
            (when (= (aref *cfg-lis-hdl* i) tag) (setf (aref *cfg-lis-hdl* i) 0)))
          (dotimes (i cfg-evt-max)
            (when (= (aref *cfg-evt-hdl* i) tag) (setf (aref *cfg-evt-hdl* i) 0)))
          cell_ok))))

(deflv2 518 "sys_config_get_service_event" ((config-hdl u32) (event-id u32) (dst u32) (size u64))
  (let ((h (cfg-hdl-slot config-hdl)))
    (cond ((= h cfg-hdl-max) cell_esrch)
          ((= dst 0) cell_efault)
          (t (let ((tag (1+ h)) (eslot cfg-evt-max))
               (declare (type (unsigned-byte 32) tag eslot))
               (dotimes (i cfg-evt-max)
                 (when (and (= eslot cfg-evt-max) (= (aref *cfg-evt-hdl* i) tag)
                            (= (aref *cfg-evt-id* i) event-id))
                   (setq eslot i)))
               (if (= eslot cfg-evt-max)
                   cell_esrch
                   (let* ((reg (aref *cfg-evt-reg* eslot))
                          (dsize (aref *cfg-evt-size* eslot))
                          (needed (if (= reg 1) (+ 40 dsize) 24)))
                     (declare (type (unsigned-byte 32) reg dsize needed))
                     (if (< size needed)
                         cell_eagain
                         (progn
                           (mem-write 32 dst (aref *cfg-evt-lis* eslot))
                           (mem-write 32 (+ dst 4) reg)
                           (mem-write 64 (+ dst 8) (aref *cfg-evt-svc-id* eslot))
                           (mem-write 64 (+ dst 16) (aref *cfg-evt-uid* eslot))
                           (when (= reg 1)
                             (mem-write 64 (+ dst 24) (aref *cfg-evt-verb* eslot))
                             (mem-write 32 (+ dst 32) dsize)
                             (mem-write 32 (+ dst 36) 0)
                             (dotimes (k dsize)
                               (mem-write 8 (+ dst 40 k)
                                          (aref *cfg-evt-data* (+ (* eslot cfg-data-max) k)))))
                           (setf (aref *cfg-evt-hdl* eslot) 0)
                           cell_ok)))))))))

(deflv2 519 "sys_config_add_service_listener"
    ((config-hdl u32) (service-id u64) (min-verb u64) (in u32) (size u64) (ltype u32) (out-lis u32))
  (let ((h (cfg-hdl-slot config-hdl)))
    (cond ((= h cfg-hdl-max) cell_esrch)
          ((= out-lis 0) cell_efault)
          (t (let ((slot cfg-lis-max))
               (declare (type (unsigned-byte 32) slot))
               (dotimes (i cfg-lis-max)
                 (when (and (= slot cfg-lis-max) (= (aref *cfg-lis-hdl* i) 0)) (setq slot i)))
               (if (= slot cfg-lis-max)
                   cell_eagain
                   (progn
                     (setf (aref *cfg-lis-hdl* slot) (1+ h)
                           (aref *cfg-lis-type* slot) (logand ltype 1)
                           (aref *cfg-lis-f0* slot) (if (and (/= in 0) (> size 0)) (mem-read 8 in) 0)
                           (aref *cfg-lis-svc-id* slot) service-id
                           (aref *cfg-lis-min-verb* slot) min-verb)
                     (mem-write 32 out-lis (logior cfg-lis-base (1+ slot)))
                     ;; Deliver any matching past registrations
                     (dotimes (i cfg-svc-max)
                       (when (and (/= (aref *cfg-svc-used* i) 0)
                                  (cfg-listener-matches-p slot i))
                         (cfg-post-service-event slot i 1)
                         (when (= (aref *cfg-lis-type* slot) 0) (return))))
                     cell_ok)))))))

(deflv2 520 "sys_config_remove_service_listener" ((config-hdl u32) (listener-hdl u32))
  (let ((s (cfg-lis-slot listener-hdl)))
    (if (= s cfg-lis-max)
        cell_esrch
        (progn (setf (aref *cfg-lis-hdl* s) 0) cell_ok))))

(deflv2 521 "sys_config_register_service"
    ((config-hdl u32) (service-id u64) (user-id u64) (verb u64) (data-buf u32) (size u64) (out-svc u32))
  (let ((h (cfg-hdl-slot config-hdl)))
    (cond ((= h cfg-hdl-max) cell_esrch)
          ((= out-svc 0) cell_efault)
          (t (let ((slot cfg-svc-max) (dsize (min (wrap 32 size) cfg-data-max)))
               (declare (type (unsigned-byte 32) slot dsize))
               (dotimes (i cfg-svc-max)
                 (when (and (= slot cfg-svc-max) (= (aref *cfg-svc-used* i) 0)) (setq slot i)))
               (if (= slot cfg-svc-max)
                   cell_eagain
                   (progn
                     (setf (aref *cfg-svc-used* slot) 1
                           (aref *cfg-svc-id* slot) service-id
                           (aref *cfg-svc-uid* slot) user-id
                           (aref *cfg-svc-verb* slot) verb
                           (aref *cfg-svc-size* slot) (if (= data-buf 0) 0 dsize))
                     (when (/= data-buf 0)
                       (dotimes (k dsize)
                         (setf (aref *cfg-svc-data* (+ (* slot cfg-data-max) k))
                               (mem-read 8 (+ data-buf k)))))
                     (mem-write 32 out-svc (logior cfg-svc-base (1+ slot)))
                     (dotimes (i cfg-lis-max)
                       (when (and (/= (aref *cfg-lis-hdl* i) 0)
                                  (cfg-listener-matches-p i slot))
                         (cfg-post-service-event i slot 1)))
                     cell_ok)))))))

(deflv2 522 "sys_config_unregister_service" ((config-hdl u32) (service-hdl u32))
  (let ((s (cfg-svc-slot service-hdl)))
    (if (= s cfg-svc-max)
        cell_esrch
        (progn
          (dotimes (i cfg-lis-max)
            (when (and (/= (aref *cfg-lis-hdl* i) 0)
                       (cfg-listener-matches-p i s))
              (cfg-post-service-event i s 0)))
          (setf (aref *cfg-svc-used* s) 0)
          cell_ok))))

(deflv2 523 "sys_config_get_io_event" ((config-hdl u32) (event-id u32) (out-buf u32) (size u64))
  (if (= (cfg-hdl-slot config-hdl) cfg-hdl-max) cell_esrch cell_ok))

(deflv2 524 "sys_config_register_io_error_listener" ((config-hdl u32))
  (if (= (cfg-hdl-slot config-hdl) cfg-hdl-max) cell_esrch cell_ok))

(deflv2 525 "sys_config_unregister_io_error_listener" ((config-hdl u32))
  (if (= (cfg-hdl-slot config-hdl) cfg-hdl-max) cell_esrch cell_ok))

;;; ---- sys_storage (600..616) ------------------------------------------------------
;;;; Block storage device discovery and handles for VSH (ATA HDD, BDVD, NAND/NOR flash,
;;;; USB mass storage; [RPCS3] lv2/sys_storage.cpp and sys_storage.h, facts only).

(defconstant stor-id-base #x45000000)
(defconstant stor-max 32)
(defconstant stor-dev-count 17)

(defconstant stor-dev-ata-hdd #x0101000000000007)
(defconstant stor-dev-bdvd    #x0101000000000006)
(defconstant stor-dev-nand    #x0100000000000001)
(defconstant stor-dev-nand-u  #x0100000000000003)
(defconstant stor-dev-nor     #x0100000000000004)
(defconstant stor-dev-usb0    #x010300000000000A)

(declaim (type (simple-array (unsigned-byte 64) (32)) *stor-dev*)
         (type (unsigned-byte 32) *stor-async-eq*))
(defparameter *stor-dev* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *stor-async-eq* obj-max)

(defun stor-slot (fd)
  (declare (type (unsigned-byte 32) fd))
  (let ((s (- (logand fd #xFFFFFF) 1)))
    (if (and (= (logand fd #xFF000000) stor-id-base) (>= (logand fd #xFFFFFF) 1)
             (< s stor-max) (/= (aref *stor-dev* s) 0))
        s
        stor-max)))

(defun stor-device-by-index (i)
  "the I-th reported storage device ID (0..16), matching [RPCS3] sys_storage_report_devices"
  (declare (type (unsigned-byte 32) i))
  (cond ((= i 0) stor-dev-usb0)
        ((and (>= i 1) (<= i 7)) (logior stor-dev-nand (ash (1- i) 32)))
        ((and (>= i 8) (<= i 10)) (logior stor-dev-ata-hdd (ash (- i 8) 32)))
        ((= i 11) stor-dev-bdvd)
        ((and (>= i 12) (<= i 15)) (logior stor-dev-nor (ash (- i 12) 32)))
        ((= i 16) stor-dev-nand-u)
        (t 0)))

(deflv2 600 "sys_storage_open" ((device u64) (mode u64) (fd u32) (flags u64))
  (cond ((= device 0) cell_enoent)
        ((= fd 0) cell_efault)
        (t (let ((slot stor-max))
             (declare (type (unsigned-byte 32) slot))
             (dotimes (i stor-max)
               (when (and (= slot stor-max) (= (aref *stor-dev* i) 0)) (setq slot i)))
             (if (= slot stor-max)
                 cell_eagain
                 (progn
                   (setf (aref *stor-dev* slot) device)
                   (mem-write 32 fd (logior stor-id-base (1+ slot)))
                   cell_ok))))))

(deflv2 601 "sys_storage_close" ((fd u32))
  (let ((s (stor-slot fd)))
    (when (< s stor-max) (setf (aref *stor-dev* s) 0))
    cell_ok))

(deflv2 602 "sys_storage_read"
    ((fd u32) (mode u32) (start-sector u32) (num-sectors u32) (buf u32) (sectors-read u32) (flags u64))
  (cond ((or (= buf 0) (= sectors-read 0)) cell_efault)
        ((= (stor-slot fd) stor-max) cell_esrch)
        (t (let ((bytes (min (wrap 32 (* num-sectors #x200)) #x1000000)))
             (guest-fill buf bytes 0)
             (mem-write 32 sectors-read num-sectors)
             cell_ok))))

(deflv2 603 "sys_storage_write"
    ((fd u32) (mode u32) (start-sector u32) (num-sectors u32) (data u32) (sectors-wrote u32) (flags u64))
  (cond ((or (= data 0) (= sectors-wrote 0)) cell_efault)
        ((= (stor-slot fd) stor-max) cell_esrch)
        (t (mem-write 32 sectors-wrote num-sectors)
           cell_ok)))

(deflv2 604 "sys_storage_send_device_command"
    ((dev-hdl u32) (cmd u64) (in u32) (inlen u64) (out u32) (outlen u64))
  (when (and (/= out 0) (> outlen 0) (< outlen #x100000))
    (guest-fill out (wrap 32 outlen) 0))
  cell_ok)

(deflv2 605 "sys_storage_async_configure" ((fd u32) (io-buf u32) (equeue-id u32) (unk u32))
  (let ((q (obj-find equeue-id obj-equeue)))
    (setq *stor-async-eq* q))
  cell_ok)

(deflv2 606 "sys_storage_async_read" () cell_ok)
(deflv2 607 "sys_storage_async_write" () cell_ok)
(deflv2 608 "sys_storage_async_cancel" () cell_ok)

(deflv2 619 "sys_storage_async_send_device_command"
    ((dev-hdl u32) (cmd u64) (in u32) (inlen u64) (out u32) (outlen u64) (unk u64))
  (when (and (/= out 0) (> outlen 0) (< outlen #x100000))
    (guest-fill out (wrap 32 outlen) 0))
  (when (< *stor-async-eq* obj-max)
    (eq-send *stor-async-eq* 0 unk unk unk))
  cell_ok)

;; StorageDeviceInfo (0x40 bytes): name[0x20], zero[2] (u32), sector_count (u64), sector_size (u32), one (u32), flags[8]
(defun stor-write-device-info (buf sectors sec-size f1)
  (declare (type (unsigned-byte 32) buf sec-size) (type (unsigned-byte 64) sectors) (type (unsigned-byte 8) f1))
  (guest-write-literal buf "unnamed")
  (mem-write 64 (+ buf #x28) sectors)
  (mem-write 32 (+ buf #x30) sec-size)
  (mem-write 32 (+ buf #x34) 1)
  (mem-write 8 (+ buf #x39) f1)
  (mem-write 8 (+ buf #x3A) 1)
  (mem-write 8 (+ buf #x3F) 1)
  cell_ok)

(deflv2 609 "sys_storage_get_device_info" ((device u64) (buf u32))
  (when (= buf 0) (return-from hle cell_efault))
  (guest-fill buf #x40 0)
  (let ((storage (logand device #x000FFFFF00FFFFFFFF))
        (dev-num (logand (ash device -32) #xFF)))
    (declare (type (unsigned-byte 64) storage) (type (unsigned-byte 32) dev-num))
    (cond ((= storage stor-dev-ata-hdd)
           (if (> dev-num 2)
               #xFFFFFFFB
               (stor-write-device-info buf
                                       (case dev-num (0 #x2542EAB0) (1 #x24FAEA98) (t #x3FFFF8))
                                       #x200 1)))
          ((= storage stor-dev-bdvd)
           (if (> dev-num 0) #xFFFFFFFB (stor-write-device-info buf #x4D955 #x800 0)))
          ((= storage stor-dev-usb0)
           (if (> dev-num 0) #xFFFFFFFB (stor-write-device-info buf 0 #x200 0)))
          ((= storage stor-dev-nand)
           (if (> dev-num 6)
               #xFFFFFFFB
               (stor-write-device-info buf
                                       (case dev-num (0 #x80000) (1 #x75F8) (2 #x63E00) (3 #x8000)
                                             (4 #x400) (5 #x2000) (t #x200))
                                       #x200 1)))
          ((= storage stor-dev-nor)
           (if (> dev-num 3)
               #xFFFFFFFB
               (stor-write-device-info buf
                                       (case dev-num (0 #x8000) (1 #x77F8) (2 #x100) (t #x400))
                                       #x200 0)))
          ((= storage stor-dev-nand-u)
           (if (> dev-num 1) #xFFFFFFFB (stor-write-device-info buf #x7FFFFFFF #x800 0)))
          (t cell_ok))))

(deflv2 610 "sys_storage_get_device_config" ((storages u32) (devices u32))
  (cond ((or (= storages 0) (= devices 0)) cell_efault)
        (t (mem-write 32 storages 6)
           (mem-write 32 devices stor-dev-count)
           cell_ok)))

(deflv2 611 "sys_storage_report_devices" ((storages u32) (start u32) (devices u32) (device-ids u32))
  (cond ((= device-ids 0) cell_efault)
        ((or (= devices 0) (>= start stor-dev-count) (> devices (- stor-dev-count start))) cell_einval)
        (t (dotimes (i devices)
             (mem-write 64 (+ device-ids (* 8 i)) (stor-device-by-index (+ start i))))
           cell_ok)))

(deflv2 612 "sys_storage_configure_medium_event" ((fd u32) (equeue-id u32) (c u32))
  cell_ok)

(deflv2 613 "sys_storage_set_medium_polling_interval" ()
  cell_ok)

(deflv2 616 "sys_storage_execute_device_command"
    ((fd u32) (cmd u64) (cmdbuf u32) (cmdbuf-size u64) (databuf u32) (databuf-size u64) (driver-status u32))
  (when (/= driver-status 0) (mem-write 32 driver-status 0))
  cell_ok)

;;; ---- sys_usbd (530..559) ---------------------------------------------------------
;;;; USB bus driver interface: initializes a handle backed by an internal LV2 event
;;;; queue so sys_usbd_receive_event blocks without spinning until sys_usbd_finalize.

(defconstant usbd-handle #x115B)
(declaim (type (unsigned-byte 8) *usbd-init*)
         (type (unsigned-byte 32) *usbd-eq-slot*))
(defparameter *usbd-init* 0)
(defparameter *usbd-eq-slot* obj-max)

(deflv2 530 "sys_usbd_initialize" ((handle u32))
  (when (= handle 0) (return-from hle cell_efault))
  (when (= *usbd-init* 0)
    (let ((ring (hle-alloc (* 8 (guest-sizeof sys-event)) 16))
          (out (hle-alloc 8 8)))
      (when (and (/= ring 0) (/= out 0))
        (obj-create obj-equeue sys_sync_fifo out
          (setf (aref *obj-attr* slot) sys_ppu_queue
                (eq-size slot) 8 (eq-ring slot) ring)
          (setq *usbd-eq-slot* slot))))
    (setq *usbd-init* 1))
  (mem-write 32 handle usbd-handle)
  cell_ok)

(deflv2 531 "sys_usbd_finalize" ((handle u32))
  (when (/= *usbd-init* 0)
    (setq *usbd-init* 0)
    (when (< *usbd-eq-slot* obj-max)
      (loop
        (let ((w (sched-waiter wait-equeue *usbd-eq-slot* sys_sync_fifo)))
          (when (>= w ppu-thread-max) (return))
          (eq-deliver (thr-cpu w) 4 0 0 0)
          (sched-wake w cell_ok)))
      (obj-delete *usbd-eq-slot*)
      (setq *usbd-eq-slot* obj-max)))
  cell_ok)

(deflv2 532 "sys_usbd_get_device_list" ((handle u32) (dev-list u32) (max-devs u32))
  (if (= *usbd-init* 0) cell_einval 0))

(deflv2 533 "sys_usbd_get_descriptor_size" ((handle u32) (dev-id u32))
  (if (= *usbd-init* 0) cell_einval cell_enodev))

(deflv2 534 "sys_usbd_get_descriptor" ((handle u32) (dev-id u32) (buf u32) (len u32))
  (if (= *usbd-init* 0) cell_einval cell_enodev))

(deflv2 535 "sys_usbd_register_ldd" ((handle u32) (product u32) (slen u16))
  (if (= *usbd-init* 0) cell_einval cell_ok))

(deflv2 536 "sys_usbd_unregister_ldd" ((handle u32) (product u32) (slen u16))
  (if (= *usbd-init* 0) cell_einval cell_ok))

(deflv2 540 "sys_usbd_receive_event" ((handle u32) (arg1 u32) (arg2 u32) (arg3 u32))
  (cond ((or (= *usbd-init* 0) (= *usbd-eq-slot* obj-max)) cell_einval)
        (t (sched-block *thr-current* wait-equeue *usbd-eq-slot* 0)
           cell_ok)))

(deflv2 541 "sys_usbd_detect_event" () cell_ok)
(deflv2 542 "sys_usbd_attach" ((handle u32) (u1 u32) (u2 u32) (dev u32)) cell_ok)
(deflv2 547 "sys_usbd_get_device_location" ((handle u32) (dev u32) (loc u32)) cell_enodev)
(deflv2 548 "sys_usbd_send_event" () cell_ok)
(deflv2 549 "sys_usbd_event_port_send" ((handle u32) (a1 u64) (a2 u64) (a3 u64)) cell_ok)
(deflv2 550 "sys_usbd_allocate_memory" ((handle u32) (size u32) (addr u32))
  (if (= addr 0) cell_efault cell_enomem))
(deflv2 551 "sys_usbd_free_memory" ((handle u32) (addr u32)) cell_ok)
(deflv2 556 "sys_usbd_get_device_speed" ((handle u32) (dev u32) (speed u32)) cell_enodev)
(deflv2 558 "sys_usbd_unregister_extra_ldd" ((handle u32) (product u32) (slen u16))
  (if (= *usbd-init* 0) cell_einval cell_ok))
(deflv2 559 "sys_usbd_register_extra_ldd"
    ((handle u32) (product u32) (slen u16) (vid u16) (pid-min u16) (pid-max u16))
  (if (= *usbd-init* 0) cell_einval cell_ok))

;;; ---- sys_uart (367..370) ---------------------------------------------------------
;;;; PS3AV virtual UART command/event interface used by VSH to discover displays,
;;;; configure video/audio output modes, and receive HDMI hotplug/HDCP events.
;;;; Packet IDs and reply layouts follow [RPCS3] lv2/sys_uart.{h,cpp} (facts only).

(defconstant uart-rx-cap 4096)
(defconstant uart-buf-size #x800)
(defconstant uart-retry-key #x55415254)
(defconstant ps3av-version #x205)
(defconstant ps3av-reply-bit #x80000000)

(declaim (type (unsigned-byte 8) *uart-init* *uart-hdmi-mode* *uart-head-b* *uart-hdcp-first*)
         (type (unsigned-byte 16) *uart-av-ver*)
         (type (unsigned-byte 32) *uart-rx-head* *uart-rx-len* *uart-hdmi-events*)
         (type (simple-array (unsigned-byte 8) (4096)) *uart-rx*))
(defparameter *uart-init* 0)
(defparameter *uart-hdmi-mode* #xFF)
(defparameter *uart-head-b* 0)
(defparameter *uart-hdcp-first* 1)
(defparameter *uart-av-ver* ps3av-version)
(defparameter *uart-rx-head* 0)
(defparameter *uart-rx-len* 0)
(defparameter *uart-hdmi-events* 0)
(defparameter *uart-rx* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))

(defun uart-rx-push-u8 (b)
  (declare (type (unsigned-byte 32) b))
  (when (< *uart-rx-len* uart-rx-cap)
    (let ((pos (mod (+ *uart-rx-head* *uart-rx-len*) uart-rx-cap)))
      (setf (aref *uart-rx* pos) (ldb (byte 8 0) b))
      (setq *uart-rx-len* (+ *uart-rx-len* 1))))
  nil)

(defun uart-rx-push-u16 (w)
  (declare (type (unsigned-byte 32) w))
  (uart-rx-push-u8 (ldb (byte 8 8) w))
  (uart-rx-push-u8 (ldb (byte 8 0) w)))

(defun uart-rx-push-u32 (w)
  (declare (type (unsigned-byte 32) w))
  (uart-rx-push-u8 (ldb (byte 8 24) w))
  (uart-rx-push-u8 (ldb (byte 8 16) w))
  (uart-rx-push-u8 (ldb (byte 8 8) w))
  (uart-rx-push-u8 (ldb (byte 8 0) w)))

(defun uart-rx-push-zeros (n)
  (declare (type (unsigned-byte 32) n))
  (dotimes (i n) (uart-rx-push-u8 0)))

(defun uart-rx-pop-u8 ()
  (let ((b (aref *uart-rx* *uart-rx-head*)))
    (setq *uart-rx-head* (mod (+ *uart-rx-head* 1) uart-rx-cap)
          *uart-rx-len* (- *uart-rx-len* 1))
    b))

(defun uart-write-resp-hdr (cid status payload-len)
  (declare (type (unsigned-byte 32) cid status payload-len))
  (uart-rx-push-u16 ps3av-version)
  (uart-rx-push-u16 (+ payload-len 8))
  (uart-rx-push-u32 (logior cid ps3av-reply-bit))
  (uart-rx-push-u32 status))

(defun uart-push-hdmi-monitor-info (avport total-bytes)
  "push a ps3av_get_monitor_info_reply (TOTAL-BYTES: 204 for HDMI, 208 for AVMULTI)"
  (declare (type (unsigned-byte 32) avport total-bytes))
  (cond ((= avport #x10)  ; AVMULTI_0 (208 bytes)
         (uart-rx-push-u8 #x10)         ; avport
         (uart-rx-push-zeros 10)        ; monitor_id
         (uart-rx-push-u8 3)            ; PS3AV_MONITOR_TYPE_AVMULTI
         (uart-rx-push-zeros 16)        ; monitor_name
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0) ; res_60
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0) ; res_50
         (uart-rx-push-u32 0) (uart-rx-push-u32 0)          ; res_other
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0) ; res_vesa
         (uart-rx-push-u8 1) (uart-rx-push-u8 1) (uart-rx-push-u8 1) (uart-rx-push-u8 0) ; cs
         (uart-rx-push-zeros 20)        ; color
         (uart-rx-push-u8 0)            ; supported_ai
         (uart-rx-push-u8 1)            ; speaker_info
         (uart-rx-push-u16 1)           ; num_of_audio_block
         (uart-rx-push-u8 1) (uart-rx-push-u8 2) (uart-rx-push-u8 127) (uart-rx-push-u8 7) ; audio_info[0]
         (uart-rx-push-zeros (- total-bytes 92)))
        (t                ; HDMI_0 (204 bytes)
         (uart-rx-push-u8 avport)
         ;; monitor_id[10]
         (uart-rx-push-u8 #x4A) (uart-rx-push-u8 #x13) (uart-rx-push-u8 #x03)
         (uart-rx-push-zeros 6) (uart-rx-push-u8 #x15)
         (uart-rx-push-u8 1)            ; PS3AV_MONITOR_TYPE_HDMI
         ;; monitor_name[16]: "VirtualMonitor\0\0"
         (uart-rx-push-u8 86) (uart-rx-push-u8 105) (uart-rx-push-u8 114) (uart-rx-push-u8 116)
         (uart-rx-push-u8 117) (uart-rx-push-u8 97) (uart-rx-push-u8 108) (uart-rx-push-u8 77)
         (uart-rx-push-u8 111) (uart-rx-push-u8 110) (uart-rx-push-u8 105) (uart-rx-push-u8 116)
         (uart-rx-push-u8 111) (uart-rx-push-u8 114) (uart-rx-push-u8 0) (uart-rx-push-u8 0)
         ;; res_60, res_50, res_other, res_vesa (native 720p = #x0004)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 #x0004)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 #x0004)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0)
         (uart-rx-push-u32 1) (uart-rx-push-u32 0)
         ;; cs: rgb=25, yuv444=17, yuv422=1, colorimetry=#x73
         (uart-rx-push-u8 25) (uart-rx-push-u8 17) (uart-rx-push-u8 1) (uart-rx-push-u8 #x73)
         ;; color primaries
         (uart-rx-push-u16 1023) (uart-rx-push-u16 0)
         (uart-rx-push-u16 0) (uart-rx-push-u16 1023)
         (uart-rx-push-u16 0) (uart-rx-push-u16 0)
         (uart-rx-push-u16 341) (uart-rx-push-u16 341)
         (uart-rx-push-u32 100)
         ;; supported_ai=1, speaker_info=#x4F, num_of_audio_block=7
         (uart-rx-push-u8 1) (uart-rx-push-u8 #x4F) (uart-rx-push-u16 7)
         ;; 7 audio blocks + 9 zero blocks = 64 bytes
         (uart-rx-push-u8 1) (uart-rx-push-u8 8) (uart-rx-push-u8 #x7F) (uart-rx-push-u8 #x07)
         (uart-rx-push-u8 2) (uart-rx-push-u8 8) (uart-rx-push-u8 #x7F) (uart-rx-push-u8 #xFF)
         (uart-rx-push-u8 6) (uart-rx-push-u8 8) (uart-rx-push-u8 #x7F) (uart-rx-push-u8 #xFF)
         (uart-rx-push-u8 7) (uart-rx-push-u8 8) (uart-rx-push-u8 #x7F) (uart-rx-push-u8 #xFF)
         (uart-rx-push-u8 10) (uart-rx-push-u8 8) (uart-rx-push-u8 #x7F) (uart-rx-push-u8 #xFF)
         (uart-rx-push-u8 11) (uart-rx-push-u8 8) (uart-rx-push-u8 #x7F) (uart-rx-push-u8 #xFF)
         (uart-rx-push-u8 12) (uart-rx-push-u8 8) (uart-rx-push-u8 #x7F) (uart-rx-push-u8 #xFF)
         (uart-rx-push-zeros 36)
         ;; hor=60, ver=34, content_types=#xF, reserved_1[3]
         (uart-rx-push-u16 60) (uart-rx-push-u16 34) (uart-rx-push-u8 #x0F) (uart-rx-push-zeros 3)
         ;; 5 x 3D resolution pairs (40 bytes)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0)
         (uart-rx-push-u32 #xFFFFFFFF) (uart-rx-push-u32 0)
         ;; vendor_specific_flags + remaining reserved (total 204 -> 4 bytes)
         (uart-rx-push-zeros (- total-bytes 200))))
  nil)

(defun uart-push-hdmi-event (kind)
  "push an asynchronous HDMI event (1 = plugged, 2 = hdcp done) if enabled"
  (declare (type (unsigned-byte 8) kind))
  (cond ((and (= kind 1) (logtest *uart-hdmi-events* 2))
         ;; PS3AV_CID_EVENT_PLUGGED: header(8) + monitor_info(204) = 212 bytes
         (uart-rx-push-u16 *uart-av-ver*)
         (uart-rx-push-u16 208)
         (uart-rx-push-u32 #x10000002)
         (uart-push-hdmi-monitor-info 0 204))
        ((= kind 2)
         (let ((cid (cond ((and (/= *uart-hdcp-first* 0) (logtest *uart-hdmi-events* 4))
                           (setq *uart-hdcp-first* 0) #x10000003)
                          ((and (= *uart-hdcp-first* 0) (logtest *uart-hdmi-events* #x10))
                           #x10000005)
                          (t 0))))
           (when (/= cid 0)
             ;; header(8) + ksv_cnt(4) + bksv(5) + pad(3) = 20 bytes
             (uart-rx-push-u16 *uart-av-ver*)
             (uart-rx-push-u16 16)
             (uart-rx-push-u32 cid)
             (uart-rx-push-u32 1)
             (uart-rx-push-u8 #xFF) (uart-rx-push-u8 #xFF) (uart-rx-push-u8 #xF0)
             (uart-rx-push-u8 0) (uart-rx-push-u8 0)
             (uart-rx-push-zeros 3)))))
  nil)

(defun uart-handle-pkt (addr pkt-size)
  "process one PS3AV packet at guest ADDR of PKT-SIZE bytes and enqueue its reply"
  (declare (type (unsigned-byte 32) addr pkt-size))
  (let ((ver (mem-read 16 addr))
        (cid (mem-read 32 (+ addr 4))))
    (declare (type (unsigned-byte 32) ver cid))
    (when (/= ver ps3av-version)
      (uart-write-resp-hdr (logand cid #xFFFF) 3 0)
      (return-from uart-handle-pkt nil))
    (case cid
      (#x00000001  ; PS3AV_CID_AV_INIT
       (let ((ev (mem-read 32 (+ addr 8))))
         (setq *uart-av-ver* ver
               *uart-hdmi-events* (logior *uart-hdmi-events* ev))
         (if (logtest ev #x80000000)
             (progn (uart-write-resp-hdr cid 0 4) (uart-rx-push-u32 0))
             (uart-write-resp-hdr cid 0 0))))
      (#x00000002  ; PS3AV_CID_AV_FIN
       (setq *uart-hdmi-events* 0)
       (uart-write-resp-hdr cid 0 0))
      (#x00000003  ; PS3AV_CID_AV_GET_HW_CONF
       (uart-write-resp-hdr cid 0 8)
       (uart-rx-push-u16 1) (uart-rx-push-u16 1) (uart-rx-push-u16 1) (uart-rx-push-u16 1))
      (#x00000004  ; PS3AV_CID_AV_GET_MONITOR_INFO
       (let ((avport (mem-read 16 (+ addr 8))))
         (cond ((= avport #x10)
                (uart-write-resp-hdr cid 0 208)
                (uart-push-hdmi-monitor-info #x10 208))
               ((= avport 0)
                (uart-write-resp-hdr cid 0 204)
                (uart-push-hdmi-monitor-info 0 204))
               ((= avport 1) (uart-write-resp-hdr cid 2 0))
               (t (uart-write-resp-hdr cid 4 0)))))
      (#x00000005  ; PS3AV_CID_AV_GET_BKSV_LIST
       (let ((avport (mem-read 16 (+ addr 8))))
         (cond ((= avport 0)
                (uart-write-resp-hdr cid 0 16)
                (uart-rx-push-u16 0) (uart-rx-push-u16 0) (uart-rx-push-u32 1)
                (uart-rx-push-u8 #xFF) (uart-rx-push-u8 #xFF) (uart-rx-push-u8 #xF0)
                (uart-rx-push-u8 0) (uart-rx-push-u8 0) (uart-rx-push-zeros 3))
               ((= avport 1) (uart-write-resp-hdr cid 2 0))
               (t (uart-write-resp-hdr cid 4 0)))))
      (#x00000006  ; PS3AV_CID_AV_ENABLE_EVENT
       (setq *uart-hdmi-events* (logior *uart-hdmi-events* (mem-read 32 (+ addr 8))))
       (uart-write-resp-hdr cid 0 0))
      (#x00000007  ; PS3AV_CID_AV_DISABLE_EVENT
       (setq *uart-hdmi-events* (logand *uart-hdmi-events* (lognot (mem-read 32 (+ addr 8)))))
       (uart-write-resp-hdr cid 0 0))
      (#x0000000C  ; PS3AV_CID_AV_GET_AKSV
       (uart-write-resp-hdr cid 0 16)
       (uart-rx-push-u32 5)
       (uart-rx-push-u8 0) (uart-rx-push-u8 0) (uart-rx-push-u8 #x0F) (uart-rx-push-u8 #xFF) (uart-rx-push-u8 #xFF)
       (uart-rx-push-zeros 7))
      (#x00010003  ; PS3AV_CID_AV_VIDEO_DISABLE_SIG
       (let ((avport (mem-read 16 (+ addr 8))))
         (cond ((= avport 1) (uart-write-resp-hdr cid 2 0))
               ((and (= avport #x10) (= *uart-head-b* 0)) nil)
               (t (uart-write-resp-hdr cid 0 0)))))
      (#x00020002  ; PS3AV_CID_AV_AUDIO_MUTE
       (let ((avport (mem-read 16 (+ addr 8))))
         (cond ((= avport #x11) (uart-write-resp-hdr cid 4 0))
               ((or (= avport 1) (and (> avport 1) (/= avport #x10))) (uart-write-resp-hdr cid 2 0))
               (t (uart-write-resp-hdr cid 0 0)))))
      (#x00040001  ; PS3AV_CID_AV_HDMI_MODE
       (setq *uart-hdmi-mode* (mem-read 8 (+ addr 8)))
       (uart-write-resp-hdr cid 0 0)
       (uart-push-hdmi-event 1))
      (#x000A0002  ; PS3AV_CID_AV_GET_CEC_CONFIG
       (uart-write-resp-hdr cid 0 4)
       (uart-rx-push-u32 1))
      (#x01000003  ; PS3AV_CID_VIDEO_ROUTE
       (uart-write-resp-hdr cid #x0F 0))
      (#x01000006  ; PS3AV_CID_VIDEO_GET_HW_CONF
       (uart-write-resp-hdr cid 0 4)
       (uart-rx-push-u32 0))
      (#x04000001  ; PS3AV_CID_AVB_PARAM (multipacket)
       (let ((nv (mem-read 16 (+ addr 8)))
             (nav (mem-read 16 (+ addr 12)))
             (p (+ addr 16))
             (hdmi0 0))
         (declare (type (unsigned-byte 32) nv nav p) (type (unsigned-byte 8) hdmi0))
         (dotimes (i nv)
           (when (<= (+ p 12) (+ addr pkt-size))
             (when (= (mem-read 32 (+ p 8)) 1) (setq *uart-head-b* 1))
             (setq p (+ p (mem-read 16 (+ p 2)) 4))))
         (dotimes (i nav)
           (when (<= (+ p 10) (+ addr pkt-size))
             (when (= (mem-read 16 (+ p 8)) 0) (setq hdmi0 1))
             (setq p (+ p (mem-read 16 (+ p 2)) 4))))
         (uart-write-resp-hdr cid 0 0)
         (when (/= hdmi0 0) (uart-push-hdmi-event 2))))
      (otherwise
       (uart-write-resp-hdr cid 0 0))))
  nil)

(deflv2 367 "sys_uart_initialize" ()
  (cond ((not (process-root-p)) cell_enosys)
        ((/= *uart-init* 0) cell_eperm)
        (t (setq *uart-init* 1 *uart-rx-head* 0 *uart-rx-len* 0)
           cell_ok)))

(deflv2 368 "sys_uart_receive" ((buf u32) (size u64) (mode u32))
  (cond ((not (process-root-p)) cell_enosys)
        ((= size 0) cell_ok)
        ((/= (logand mode (lognot 1)) 0) cell_einval)
        ((= *uart-init* 0) cell_esrch)
        ((= buf 0) cell_efault)
        ((> *uart-rx-len* 0)
         (let ((n (if (< size *uart-rx-len*) (ldb (byte 32 0) size) *uart-rx-len*)))
           (declare (type (unsigned-byte 32) n))
           (dotimes (i n)
             (mem-write 8 (+ buf i) (uart-rx-pop-u8)))
           n))
        ((/= (logand mode 1) 0)
         ;; blocking receive: sleep until sys_uart_send enqueues a response or event
         (setf (ppu-npc cpu) (ppu-pc cpu))
         (sched-block *thr-current* wait-retry uart-retry-key 0)
         (setq *sched-switch* 1 *hle-retry* 1)
         0)
        (t 0)))

(deflv2 369 "sys_uart_send" ((buf u32) (size u64) (mode u32))
  (cond ((not (process-root-p)) cell_enosys)
        ((= size 0) cell_ok)
        ((/= (logand mode (lognot 3)) 0) cell_einval)
        ((= *uart-init* 0) cell_esrch)
        ((= buf 0) cell_efault)
        (t
         (let ((off 0) (tot (ldb (byte 32 0) size)))
           (declare (type (unsigned-byte 32) off tot))
           (loop while (< (+ off 8) (1+ tot)) do
             (let* ((len (mem-read 16 (+ buf off 2)))
                    (psz (+ len 4)))
               (when (or (= len #xFFFC) (> (+ off psz) tot))
                 (when (= len #xFFFC) (uart-write-resp-hdr #xDEAD #x0B 0))
                 (return))
               (uart-handle-pkt (+ buf off) psz)
               (setq off (+ off psz)))))
         (when (> *uart-rx-len* 0)
           (hle-retry-wake uart-retry-key))
         (ldb (byte 32 0) size))))

(deflv2 370 "sys_uart_get_params" ((buf u32))
  (cond ((not (process-root-p)) cell_enosys)
        ((= *uart-init* 0) cell_esrch)
        ((= buf 0) cell_efault)
        (t (mem-write 64 buf uart-buf-size)
           (mem-write 64 (+ buf 8) uart-buf-size)
           cell_ok)))

;;; ---- sys_hid_manager (500..514) --------------------------------------------------

(declaim (type (unsigned-byte 32) *hid-next-handle*)
         (type (unsigned-byte 64) *hid-pad-report*))
(defparameter *hid-next-handle* #x100)
(defparameter *hid-pad-report* 0)

(deflv2 500 "sys_hid_manager_open" ((device-type u64) (port-no u64) (handle u32))
  (cond ((> device-type 3) cell_einval)
        ((= handle 0) cell_efault)
        (t (let ((h *hid-next-handle*))
             (setq *hid-next-handle* (1+ h))
             (mem-write 32 handle h)
             cell_ok))))

(deflv2 501 "sys_hid_manager_close" ((handle u32)) cell_ok)

(deflv2 502 "sys_hid_manager_read" ((handle u32) (pkg-id u32) (buf u32) (buf-size u64))
  (cond ((= buf 0) cell_efault)
        ((or (= pkg-id 2) (= pkg-id #x81))
         (let ((s (host-hid-sample 0)))
           (declare (type (unsigned-byte 64) s))
           (if (not (logbitp 32 s))
               0
               (let* ((b (hid-pad-buttons ps3-pad s 0))
                      (d1 (ldb (byte 8 0) b))
                      (d2 (ldb (byte 8 8) b))
                      (rx (hid-pad-axis ps3-pad rx 0 s))
                      (ry (hid-pad-axis ps3-pad ry 0 s))
                      (lx (hid-pad-axis ps3-pad lx 0 s))
                      (ly (hid-pad-axis ps3-pad ly 0 s))
                      (report (logior b (ash rx 16) (ash ry 24) (ash lx 32) (ash ly 40) (ash 1 48))))
                 (declare (type (unsigned-byte 32) b d1 d2 rx ry lx ly) (type (unsigned-byte 64) report))
                 (if (= report *hid-pad-report*)
                     0
                     (let ((n (min (wrap 32 buf-size) 24)))
                       (declare (type (unsigned-byte 32) n))
                       (setq *hid-pad-report* report)
                       (when (>= n 1) (mem-write 16 (+ buf 0) 0))
                       (when (>= n 2) (mem-write 16 (+ buf 2) (+ #x70 (ash n -1))))
                       (when (>= n 3) (mem-write 16 (+ buf 4) d1))
                       (when (>= n 4) (mem-write 16 (+ buf 6) d2))
                       (when (>= n 5) (mem-write 16 (+ buf 8) rx))
                       (when (>= n 6) (mem-write 16 (+ buf 10) ry))
                       (when (>= n 7) (mem-write 16 (+ buf 12) lx))
                       (when (>= n 8) (mem-write 16 (+ buf 14) ly))
                       (when (>= n 9)  (mem-write 16 (+ buf 16) (if (logbitp 5 d1) 255 0)))
                       (when (>= n 10) (mem-write 16 (+ buf 18) (if (logbitp 7 d1) 255 0)))
                       (when (>= n 11) (mem-write 16 (+ buf 20) (if (logbitp 4 d1) 255 0)))
                       (when (>= n 12) (mem-write 16 (+ buf 22) (if (logbitp 6 d1) 255 0)))
                       (when (>= n 13) (mem-write 16 (+ buf 24) (if (logbitp 4 d2) 255 0)))
                       (when (>= n 14) (mem-write 16 (+ buf 26) (if (logbitp 5 d2) 255 0)))
                       (when (>= n 15) (mem-write 16 (+ buf 28) (if (logbitp 6 d2) 255 0)))
                       (when (>= n 16) (mem-write 16 (+ buf 30) (if (logbitp 7 d2) 255 0)))
                       (when (>= n 17) (mem-write 16 (+ buf 32) (if (logbitp 2 d2) 255 0)))
                       (when (>= n 18) (mem-write 16 (+ buf 34) (if (logbitp 3 d2) 255 0)))
                       (when (>= n 19) (mem-write 16 (+ buf 36) (if (logbitp 0 d2) 255 0)))
                       (when (>= n 20) (mem-write 16 (+ buf 38) (if (logbitp 1 d2) 255 0)))
                       (when (>= n 21) (mem-write 16 (+ buf 40) 512))
                       (when (>= n 22) (mem-write 16 (+ buf 42) 512))
                       (when (>= n 23) (mem-write 16 (+ buf 44) 512))
                       (when (>= n 24) (mem-write 16 (+ buf 46) 399))
                       (if (= pkg-id 2) (* n 2) n)))))))
        (t cell_ok)))

(deflv2 503 "sys_hid_manager_ioctl" ((handle u32) (pkg-id u32) (buf u32) (buf-size u64))
  (cond ((or (= pkg-id #x64) (= pkg-id #x65)) cell_einval)
        (t
         (when (/= buf 0)
           (cond ((and (= pkg-id 2) (>= buf-size 21))
                  (mem-write 16 buf #x054C)
                  (mem-write 16 (+ buf 2) #x0268)
                  (mem-write 8 (+ buf 4) #x01) (mem-write 8 (+ buf 5) #x02) (mem-write 8 (+ buf 6) #x02)
                  (dotimes (i 7) (mem-write 8 (+ buf 7 i) 0))
                  (mem-write 8 (+ buf 14) #x08) (mem-write 8 (+ buf 15) #x03) (mem-write 8 (+ buf 16) #x50)
                  (mem-write 8 (+ buf 17) 0) (mem-write 8 (+ buf 18) 0)
                  (mem-write 8 (+ buf 19) #x1C) (mem-write 8 (+ buf 20) #x1F))
                 ((and (= pkg-id 4) (>= buf-size 1))
                  (mem-write 8 buf #xEE))
                 ((and (= pkg-id 5) (>= buf-size 4))
                  (mem-write 16 buf #x054C)
                  (mem-write 16 (+ buf 2) #x0268))))
         cell_ok)))

(deflv2 504 "sys_hid_manager_map_logical_id_to_port_id" ((a1 u64) (a2 u64) (a3 u64)) cell_ok)
(deflv2 505 "sys_hid_manager_unmap_logical_id_to_port_id" ((a1 u64) (a2 u64) (a3 u64)) cell_ok)
(deflv2 506 "sys_hid_manager_add_hot_key_observer" ((eq-id u32) (unk u32)) cell_ok)
(deflv2 507 "sys_hid_manager_remove_hot_key_observer" ((eq-id u32) (unk u32)) cell_ok)
(deflv2 508 "sys_hid_manager_grab_focus" ((pid u32)) cell_ok)
(deflv2 509 "sys_hid_manager_release_focus" ((pid u32)) cell_ok)
(deflv2 510 "sys_hid_manager_check_focus" () 1)
(deflv2 511 "sys_hid_manager_set_master_process" ((pid u32)) cell_ok)
(deflv2 512 "sys_hid_manager_is_process_permission_root" ((pid u32))
  (if (process-root-p) 1 0))
(deflv2 513 "sys_hid_manager_513" ((a1 u64) (a2 u64) (buf u32) (buf-size u64)) cell_ok)
(deflv2 514 "sys_hid_manager_514" ((pkg-id u32) (buf u32) (buf-size u64)) cell_ok)

(deflv2 27 "sys_process_spawns_a_self2"
    ((pid u32) (prio u32) (flags u64) (stack u32) (stack-size u32) (mem-id u32) (sfo u32) (dbg u32))
  (if (process-debug-p) cell_ok cell_enosys))

(deflv2 55 "sys_55" ()
  (if (process-root-p) cell_ok cell_enosys))

(deflv2 561 "sys_561" ()
  (if (process-root-p) cell_ok cell_enosys))

(deflv2 563 "sys_563" () cell_ok)

(deflv2 584 "sys_bt_complete_wake_on_host" ()
  (if (process-root-p) cell_ok cell_enosys))

(deflv2 591 "sys_bt_clear_registered_contoller" () cell_ok)

(deflv2 598 "sys_598" ()
  (if (process-root-p) cell_ok cell_enosys))

(deflv2 638 "sys_638" () cell_ok)

(deflv2 699 "sys_bdemu_send_command" ((cmd u64) (a2 u64) (a3 u64) (buf u32) (buf-len u64))
  cell_ok)

(deflv2 944 "sys_dbg_initialize_ppu_exception_handler" () cell_ok)
(deflv2 945 "sys_dbg_finalize_ppu_exception_handler" () cell_ok)

;;; ---- sys_io_buffer (624..627) & sys_crypto_engine (976..977, 984) ----------------

(defconstant iobuf-max 16)
(defconstant iobuf-hdl-base #x62000001)

(declaim (type (simple-array (unsigned-byte 32) (16)) *iobuf-used* *iobuf-bytes*))
(defparameter *iobuf-used* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *iobuf-bytes* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

(deflv2 624 "sys_io_buffer_create" ((block-count u32) (block-size u32) (blocks u32) (unk1 u32) (handle u32))
  (if (= handle 0)
      cell_efault
      (dotimes (i iobuf-max cell_esrch)
        (when (= (aref *iobuf-used* i) 0)
          (let ((tot (wrap 32 (* block-count block-size))))
            (setf (aref *iobuf-used* i) 1
                  (aref *iobuf-bytes* i) (if (= tot 0) #x10000 tot))
            (mem-write 32 handle (+ iobuf-hdl-base i))
            (return cell_ok))))))

(deflv2 625 "sys_io_buffer_destroy" ((handle u32))
  (let ((i (- handle iobuf-hdl-base)))
    (when (and (>= handle iobuf-hdl-base) (< i iobuf-max))
      (setf (aref *iobuf-used* i) 0 (aref *iobuf-bytes* i) 0)))
  cell_ok)

(deflv2 626 "sys_io_buffer_allocate" ((handle u32) (block u32))
  (let ((i (- handle iobuf-hdl-base)))
    (cond ((= block 0) cell_efault)
          ((or (< handle iobuf-hdl-base) (>= i iobuf-max) (= (aref *iobuf-used* i) 0)) cell_esrch)
          (t (let ((addr (arena-alloc *user-arena* (aref *iobuf-bytes* i) #x10000)))
               (if (= addr 0)
                   cell_enomem
                   (progn (mem-write 32 block addr) cell_ok)))))))

(deflv2 627 "sys_io_buffer_free" ((handle u32) (block u32))
  (let ((i (- handle iobuf-hdl-base)))
    (cond ((or (< handle iobuf-hdl-base) (>= i iobuf-max) (= (aref *iobuf-used* i) 0)) cell_esrch)
          (t (when (arena-holds *user-arena* block)
               (arena-free *user-arena* block))
             cell_ok))))

(deflv2 976 "sys_crypto_engine_create" ((id u32))
  (when (/= id 0) (mem-write 32 id 1))
  cell_ok)

(deflv2 977 "sys_crypto_engine_destroy" ((id u32))
  cell_ok)

(deflv2 984 "sys_crypto_engine_random_generate" ((buf u32) (size u64))
  (when (and (/= buf 0) (> size 0))
    (let ((n (min size #x10000)))
      (declare (type (unsigned-byte 64) n))
      (dotimes (i n)
        (mem-write 8 (wrap 32 (+ buf i)) (ldb (byte 8 0) (logxor #xA5 (+ i 17)))))))
  cell_ok)

(deflv2 579 "sys_bluetooth_aud_serial_get_event_579"
    ((arg1 u32) (out1 u32) (out2 u32) (out3 u32) (out4 u32))
  (cond ((or (= out1 0) (= out2 0) (= out3 0) (= out4 0)) cell_einval)
        ((> arg1 1) cell_enosys)
        (t (mem-write 32 out1 0) (mem-write 32 out2 0)
           (mem-write 32 out3 0) (mem-write 32 out4 0)
           cell_ok)))

;;; ---- system software version (375..376) & update manager (863) -------------------

(defconstant eeprom-max 64)
(defconstant vsh-default-sw-ver #x0000049200000000)

(declaim (type (unsigned-byte 64) *sys-sw-version*)
         (type (simple-array (unsigned-byte 32) (64)) *eeprom-off*)
         (type (simple-array (unsigned-byte 8) (64)) *eeprom-val*))
(defparameter *sys-sw-version* vsh-default-sw-ver)
(defparameter *eeprom-off* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *eeprom-val* (make-array 64 :element-type '(unsigned-byte 8) :initial-element #xFF))

(defun eeprom-seed ()
  "seed default EEPROM entries (English language and default system target)"
  (dotimes (i eeprom-max)
    (setf (aref *eeprom-off* i) 0 (aref *eeprom-val* i) #xFF))
  (setf (aref *eeprom-off* 0) #x48C18 (aref *eeprom-val* 0) 0
        (aref *eeprom-off* 1) #x48C19 (aref *eeprom-val* 1) 0
        (aref *eeprom-off* 2) #x48C1A (aref *eeprom-val* 2) 0
        (aref *eeprom-off* 3) #x48C1B (aref *eeprom-val* 3) (logand *sys-lang* #xFF)
        (aref *eeprom-off* 4) #x48C1C (aref *eeprom-val* 4) 0
        (aref *eeprom-off* 5) #x48C1D (aref *eeprom-val* 5) 0
        (aref *eeprom-off* 6) #x48C1E (aref *eeprom-val* 6) 0
        (aref *eeprom-off* 7) #x48C1F (aref *eeprom-val* 7) 0)
  nil)

(defun eeprom-get (off)
  (declare (type (unsigned-byte 32) off))
  (dotimes (i eeprom-max #xFF)
    (when (= (aref *eeprom-off* i) off)
      (return (aref *eeprom-val* i)))))

(defun eeprom-set (off val)
  (declare (type (unsigned-byte 32) off) (type (unsigned-byte 8) val))
  (let ((free eeprom-max))
    (declare (type (unsigned-byte 32) free))
    (dotimes (i eeprom-max)
      (cond ((= (aref *eeprom-off* i) off)
             (if (= val #xFF)
                 (setf (aref *eeprom-off* i) 0 (aref *eeprom-val* i) #xFF)
                 (setf (aref *eeprom-val* i) val))
             (return-from eeprom-set nil))
            ((and (= free eeprom-max) (= (aref *eeprom-off* i) 0))
             (setq free i))))
    (when (and (/= val #xFF) (< free eeprom-max))
      (setf (aref *eeprom-off* free) off (aref *eeprom-val* free) val)))
  nil)

(deflv2 375 "_sys_game_set_system_sw_version" ((version u64))
  (if (not (process-root-p))
      cell_enosys
      (progn (setq *sys-sw-version* version) cell_ok)))

(deflv2 376 "_sys_game_get_system_sw_version" ()
  (:returns u64)
  *sys-sw-version*)

(deflv2 863 "sys_ss_update_manager"
    ((pkg-id u64) (a1 u64) (a2 u64) (a3 u64) (a4 u64) (a5 u64) (a6 u64))
  (when (not (process-root-p))
    (return-from hle cell_enosys))
  (case pkg-id
    (#x6003  ; get installed package info
     (if (= a2 0)
         cell_efault
         (progn (mem-write 64 (wrap 32 a2) *sys-sw-version*) cell_ok)))
    (#x600B  ; read EEPROM byte
     (if (= a2 0)
         cell_efault
         (progn (mem-write 8 (wrap 32 a2) (eeprom-get (wrap 32 a1))) cell_ok)))
    (#x600C  ; write EEPROM byte
     (eeprom-set (wrap 32 a1) (ldb (byte 8 0) a2))
     cell_ok)
    (#x600E  ; allocate buffer
     (if (= a2 0)
         cell_efault
         (let ((addr (hle-alloc (wrap 32 a1) #x1000)))
           (if (= addr 0)
               cell_enomem
               (progn (mem-write 32 (wrap 32 a2) addr) cell_ok)))))
    (#x600F  ; release buffer
     (arena-free *sys-arena* (wrap 32 a1))
     cell_ok)
    (#x6011  ; get applicable version (3.40)
     (if (= a2 0)
         cell_efault
         (progn (mem-write 64 (wrap 32 a2) (ash #x30040 32)) cell_ok)))
    (#x6012  ; allocate buffer from container
     (if (= a3 0)
         cell_efault
         (let ((addr (hle-alloc (wrap 32 a2) #x1000)))
           (if (= addr 0)
               cell_enomem
               (progn (mem-write 32 (wrap 32 a3) addr) cell_ok)))))
    ((#x6001 #x6002 #x6004 #x6005 #x6006 #x6007 #x6008 #x6009 #x600A #x600D #x6010 #x6013)
     cell_ok)
    (otherwise cell_einval)))

;;; ---- sys_rsxaudio (650..659) -----------------------------------------------------
;;;; RSX audio DMA shared memory and event-queue notification interface used by
;;;; sys_audio.sprx. Layout follows [RPCS3] lv2/sys_rsxaudio.{h,cpp} (facts only).

(defconstant rsxaudio-handle #x60000001)
(defconstant rsxaudio-shmem-size #x20000)
(defconstant rsxaudio-ctrl-off #x1C000)
(defconstant rsxaudio-dma-io-base #x30000000)

(declaim (type (unsigned-byte 8) *rsxaudio-init* *rsxaudio-prepared*)
         (type (unsigned-byte 32) *rsxaudio-shmem*)
         (type (simple-array (unsigned-byte 32) (3)) *rsxaudio-eq*))
(defparameter *rsxaudio-init* 0)
(defparameter *rsxaudio-prepared* 0)
(defparameter *rsxaudio-shmem* 0)
(defparameter *rsxaudio-eq* (make-array 3 :element-type '(unsigned-byte 32) :initial-element obj-max))

(deflv2 650 "sys_rsxaudio_initialize" ((handle u32))
  (cond ((/= *rsxaudio-init* 0) cell_einval)
        ((= handle 0) cell_efault)
        (t
         (let ((sh (hle-alloc rsxaudio-shmem-size #x1000)))
           (when (= sh 0) (return-from hle cell_enomem))
           (let ((ctrl (+ sh rsxaudio-ctrl-off)))
             (mem-write 32 (+ ctrl #x6CC) #x8000)
             (mem-write 32 (+ ctrl #x6D0) #xDEADBEEF))
           (setq *rsxaudio-init* 1 *rsxaudio-prepared* 0 *rsxaudio-shmem* sh)
           (dotimes (i 3) (setf (aref *rsxaudio-eq* i) obj-max))
           (mem-write 32 handle rsxaudio-handle)
           cell_ok))))

(deflv2 651 "sys_rsxaudio_finalize" ((handle u32))
  (cond ((or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch)
        (t (when (/= *rsxaudio-shmem* 0)
             (arena-free *sys-arena* *rsxaudio-shmem*))
           (setq *rsxaudio-init* 0 *rsxaudio-prepared* 0 *rsxaudio-shmem* 0)
           (dotimes (i 3) (setf (aref *rsxaudio-eq* i) obj-max))
           cell_ok)))

(deflv2 652 "sys_rsxaudio_import_shared_memory" ((handle u32) (addr u32))
  (cond ((or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch)
        ((= addr 0) cell_efault)
        (t (mem-write 64 addr *rsxaudio-shmem*)
           cell_ok)))

(deflv2 653 "sys_rsxaudio_unimport_shared_memory" ((handle u32) (addr u32))
  (if (or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch cell_ok))

(deflv2 654 "sys_rsxaudio_create_connection" ((handle u32))
  (cond ((or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch)
        (t
         (let* ((ctrl (+ *rsxaudio-shmem* rsxaudio-ctrl-off))
                (q1 (obj-find (mem-read 32 (+ ctrl #x694)) obj-equeue))
                (q2 (obj-find (mem-read 32 (+ ctrl #x6A8)) obj-equeue))
                (q3 (obj-find (mem-read 32 (+ ctrl #x6BC)) obj-equeue)))
           (when (or (= q1 obj-max) (= q2 obj-max) (= q3 obj-max))
             (return-from hle cell_esrch))
           (setf (aref *rsxaudio-eq* 0) q1 (aref *rsxaudio-eq* 1) q2 (aref *rsxaudio-eq* 2) q3)
           (dotimes (p 3)
             (let ((rb (+ ctrl (* p #x230))))
               (mem-write 32 (+ rb #x04) 100)
               (mem-write 32 (+ rb #x20) (+ rsxaudio-dma-io-base #x18000))))
           (dotimes (i 16)
             (mem-write 32 (+ ctrl #x000 #x30 (* i #x20) #x1C) (+ rsxaudio-dma-io-base #x00000 (* i #x1000)))
             (mem-write 32 (+ ctrl #x230 #x30 (* i #x20) #x1C) (+ rsxaudio-dma-io-base #x10000 (* i #x0400)))
             (mem-write 32 (+ ctrl #x460 #x30 (* i #x20) #x1C) (+ rsxaudio-dma-io-base #x14000 (* i #x0400))))
           cell_ok))))

(deflv2 655 "sys_rsxaudio_close_connection" ((handle u32))
  (cond ((or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch)
        (t (setq *rsxaudio-prepared* 0)
           (dotimes (i 3) (setf (aref *rsxaudio-eq* i) obj-max))
           cell_ok)))

(deflv2 656 "sys_rsxaudio_prepare_process" ((handle u32))
  (cond ((or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch)
        ((/= *rsxaudio-prepared* 0) -1)
        (t (setq *rsxaudio-prepared* 1) cell_ok)))

(deflv2 657 "sys_rsxaudio_start_process" ((handle u32))
  (cond ((or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch)
        (t
         (let ((ctrl (+ *rsxaudio-shmem* rsxaudio-ctrl-off)))
           (dotimes (p 3)
             (let ((rb (+ ctrl (* p #x230)))
                   (qs (aref *rsxaudio-eq* p)))
               (when (and (< qs obj-max) (/= (mem-read 32 rb) 0))
                 (eq-send qs (+ #x8000000000400100 (* p #x100)) p 0 0)))))
         cell_ok)))

(deflv2 658 "sys_rsxaudio_stop_process" ((handle u32))
  (if (or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch cell_ok))

(deflv2 659 "sys_rsxaudio_get_dma_param" ((handle u32) (flag u32) (out u32))
  (cond ((or (= *rsxaudio-init* 0) (/= handle rsxaudio-handle)) cell_esrch)
        ((= out 0) cell_efault)
        ((= flag 0) (mem-write 64 out rsxaudio-dma-io-base) cell_ok)
        ((= flag 1) (mem-write 64 out 1) cell_ok)
        (t cell_ok)))

;;; ---- reset -----------------------------------------------------------------------

(defun vsh-reset ()
  (setq *cfg-next-evt-id* 1 *cfg-init* 0 *usbd-init* 0 *usbd-eq-slot* obj-max
        *uart-init* 0 *uart-hdmi-mode* #xFF *uart-head-b* 0 *uart-hdcp-first* 1
        *uart-av-ver* ps3av-version *uart-rx-head* 0 *uart-rx-len* 0 *uart-hdmi-events* 0
        *hid-next-handle* #x100 *hid-pad-report* 0
        *rsxaudio-init* 0 *rsxaudio-prepared* 0 *rsxaudio-shmem* 0
        *sys-sw-version* vsh-default-sw-ver
        *lv2-timezone* 0 *lv2-summertime* 0 *lv2-tz-set* 0
        *stor-async-eq* obj-max)
  (eeprom-seed)
  (dotimes (i 3) (setf (aref *rsxaudio-eq* i) obj-max))
  (dotimes (i cfg-hdl-max) (setf (aref *cfg-hdl-eq* i) 0))
  (dotimes (i cfg-lis-max) (setf (aref *cfg-lis-hdl* i) 0 (aref *cfg-lis-f0* i) 0))
  (dotimes (i cfg-svc-max) (setf (aref *cfg-svc-used* i) 0))
  (dotimes (i cfg-evt-max) (setf (aref *cfg-evt-hdl* i) 0))
  (dotimes (i stor-max) (setf (aref *stor-dev* i) 0))
  (dotimes (i iobuf-max) (setf (aref *iobuf-used* i) 0 (aref *iobuf-bytes* i) 0)))
