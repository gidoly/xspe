;;;; misc.lisp - cfg, ptm, ndm, ac, ir:rst.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After ScarletNX's src/3ds/services/cfg.c, system.c, ac.c and
;;;; irrst.c ([SCARLETNX], which follow Azahar's) (unverified):
;;;;
;;;;   cfg:u (cfg:s, cfg:i)  the configuration blocks a game reads: English, the
;;;;                         United States, stereo, the 3DS XL; another block is
;;;;                         zeros, said once
;;;;   ptm:u (ptm:sysm)      the shell open, the battery full, an Old 3DS
;;;;   ndm:u                 the daemons' states: nothing to suspend
;;;;   ac:u                  no Wi-Fi
;;;;   ir:rst                the Circle Pad Pro's block and event: nothing is
;;;;                         plugged in, the block stays zeros

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::cfg" :services ("cfg:u" "cfg:s" "cfg:i") :commands ())
(defctr-interface "xspe::ctr::ndm" :services ("ndm:u") :commands ())
(defctr-interface "xspe::ctr::ac" :services ("ac:u" "ac:i") :commands ())
(ctr-alias "ptm:u" "snx::ctr::ptm")
(ctr-alias "ptm:s" "snx::ctr::ptm")

;;; ---- cfg -----------------------------------------------------------------------------------------

(defun cfg-block (id ea size)
  "configuration block ID (SIZE bytes) at EA"
  (declare (type u32 id ea size))
  (host-mem-zero ea size)
  (case id
    (#x00050005                                  ; StereoCameraSettings (floats)
     (let ((v (stage-alloc 32)))
       (declare (ignorable v))
       (when (>= size 32)
         (wr32 ea #x42780000) (wr32 (+ ea 4) #x43908000) (wr32 (+ ea 8) #x4299999A) (wr32 (+ ea 12) #x4238522D)
         (wr32 (+ ea 16) #x41200000) (wr32 (+ ea 20) #x40A00000) (wr32 (+ ea 24) #x425E51EC)
         (wr32 (+ ea 28) #x41AC8F5C))))
    (#x00050001 (wr8 (+ ea 1) 2))                ; BacklightControls
    (#x00070001 (wr8 ea 1))                      ; SoundOutputMode: stereo
    (#x000A0000 (put-literal-16 ea))             ; the user's name
    (#x000A0001 (wr8 ea 11) (wr8 (+ ea 1) 7))    ; birthday
    (#x000A0002 (wr8 ea 1))                      ; language: English
    (#x000B0000 (wr8 (+ ea 2) 2) (wr8 (+ ea 3) 49)) ; country: the United States
    (#x000D0000 (wr8 ea #x7F) (wr8 (+ ea 1) #x7F)) ; EULA 127.127
    (#x000F0004 (wr8 ea 1))                      ; the model: 3DS XL
    (#x00110000 (wr8 ea 1))
    (#x00150002 (wr8 ea 76) (wr8 (+ ea 1) 49))  ; ServerType: "L1"
    ((#x00030001 #x00050009 #x00090000 #x00090001 #x00090002 #x000B0001 #x000B0002 #x000B0003 #x000C0000
      #x000C0001 #x000C0002 #x000E0000 #x000F0006 #x00130000 #x00150000 #x00160000 #x00170000)
     nil)
    (t (when (first-time-p (+ #x40000000 (logand id #xFFFFFF)))
         (say 0 "ctr: cfg: block " (hex id 8) " is not described yet: zeros (once)"))))
  nil)

(defun put-literal-16 (ea)
  "the user's name, xspe, in UTF-16 -> its length, 4 units"
  (declare (type u32 ea))
  (wr16 ea 120) (wr16 (+ ea 2) 115) (wr16 (+ ea 4) 112) (wr16 (+ ea 6) 101)
  4)

;; GetConfigInfoBlk2 (#x1) and GetConfigInfoBlk8 (#x401): (size, block ID, the buffer mapped for
;; writing) -> the buffer's descriptor
(defun cfg-get (id)
  (declare (type u32 id))
  (let ((size (in 1)) (blk (in 2)) (desc (in 3)) (ea (in 4)))
    (cfg-block blk ea (min size #x1000))
    (out 0 (logior (ash id 16) #x42)) (out 1 0) (out 2 desc) (out 3 ea))
  nil)
(defun ipc-cfg-1 () (cfg-get 1))
(defun ipc-cfg-401 () (cfg-get #x401))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "xspe::ctr::cfg" #x1 'ipc-cfg-1)
  (ctr-body-add "xspe::ctr::cfg" #x401 'ipc-cfg-401))

;; GetRegion -> 1, the Americas; GetTransferableId -> 0; IsCoppacsSupported -> 1; GetSystemModel -> 1,
;; the 3DS XL; GetModelNintendo2DS -> 1, no 2DS; SecureInfoGetRegion (cfg:s, cfg:i)
(declaim (type u32 *cfg-first-byte* *cfg-saved*))
(defparameter *cfg-first-byte* 0)
(defparameter *cfg-saved* 0)

(defun cfg-country-str (id)
  "country ID -> 2-char ASCII packed u32 (default US)"
  (declare (type u32 id))
  (case id
    (1 #x0000504A)    ; JP
    (18 #x00004143)   ; CA
    (49 #x00005355)   ; US
    (65 #x00005541)   ; AU
    (110 #x00004247)  ; GB
    (t #x00005355)))

(defun cfg-country-id (code)
  "2-char ASCII packed u16 -> country ID (default 49 = US)"
  (declare (type u32 code))
  (case (logand code #xFFFF)
    (#x504A 1)
    (#x4143 18)
    (#x5355 49)
    (#x5541 65)
    (#x4247 110)
    (t 49)))

(defctr-raw-command "xspe::ctr::cfg" #x2 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x3 (3 0) (out 2 0) (out 3 0) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x4 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x5 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x6 (2 0) (out 2 1) +ok+)
;; WriteToFirstByteCfgSavegame, GoThroughTableFunctionality, GetCountryCodeString, GetCountryCodeID, IsFangateSupported
(defctr-raw-command "xspe::ctr::cfg" #x7 (1 0) (setq *cfg-first-byte* (logand (in 1) #xFF)) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x8 (2 0) (out 2 (cfg-country-str (logand (ash (in 1) -24) #xFF))) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x9 (2 0) (out 2 (cfg-country-str (logand (in 1) #xFFFF))) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #xA (2 0) (out 2 (cfg-country-id (in 1))) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #xB (2 0) (out 2 1) +ok+)
;; cfg:s / cfg:i: SetConfigInfoBlk4, UpdateConfigNANDSavegame, SecureInfoGetRegion, GenHashConsoleUnique,
;; GetRegionCanadaUSA, GetSystemModel, GetModelNintendo2DS, GetSupportedLanguages
(defctr-raw-command "xspe::ctr::cfg" #x402 (1 2)
  (let ((desc (in 3)) (ea (in 4)))
    (declare (type u32 desc ea))
    (out 2 desc) (out 3 ea))
  +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x403 (1 0) (setq *cfg-saved* (+ *cfg-saved* 1)) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x406 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x407 (3 0)
  (let* ((salt (logand (in 1) #xFFFFF))
         (lo (wrap 32 (logxor #xE1234567 (wrap 32 (* salt #x7F4A7C15)))))
         (hi (wrap 32 (logxor #x3D5C0FFE (wrap 32 (* salt #x9E3779B9))))))
    (declare (type u32 salt lo hi))
    (out 2 lo) (out 3 hi))
  +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x408 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x409 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x40A (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::cfg" #x40F (2 0) (out 2 #x226) +ok+)

;;; ---- ptm -----------------------------------------------------------------------------------------

(declaim (type u32 *ptm-n3ds-cpu-cfg* *ndm-exclusive* *ndm-locked* *ndm-suspended-mask*
               *ndm-sched-disable* *ndm-default-daemons* *ndm-scan-interval* *ndm-retry-interval*))
(defparameter *ptm-n3ds-cpu-cfg* 0)
(defparameter *ndm-exclusive* 0)
(defparameter *ndm-locked* 0)
(defparameter *ndm-suspended-mask* 0)
(defparameter *ndm-sched-disable* 0)
(defparameter *ndm-default-daemons* #xF)
(defparameter *ndm-scan-interval* 30)
(defparameter *ndm-retry-interval* 10)

(defctr-command "snx::ctr::ptm" #x40A "CheckNew3DS"
  :outs ((is-new u32))
  (setq is-new 0) +ok+)
(defctr-command "snx::ctr::ptm" #x818 "ConfigureNew3DSCPU"
  :args ((configuration u32))
  (setq *ptm-n3ds-cpu-cfg* (logand configuration #xFF))
  +ok+)
;; GetAdapterState -> 1, GetShellState -> 1 open, GetBatteryLevel -> 5, GetBatteryChargeState -> 0,
;; GetPedometerState -> 0, GetTotalStepCount -> 0
(defctr-raw-command "snx::ctr::ptm" #x5 (2 0) (out 2 1) +ok+)
(defctr-raw-command "snx::ctr::ptm" #x6 (2 0) (out 2 1) +ok+)
(defctr-raw-command "snx::ctr::ptm" #x7 (2 0) (out 2 5) +ok+)
(defctr-raw-command "snx::ctr::ptm" #x8 (2 0) (out 2 0) +ok+)
(defctr-raw-command "snx::ctr::ptm" #x9 (2 0) (out 2 0) +ok+)
(defctr-raw-command "snx::ctr::ptm" #xC (2 0) (out 2 0) +ok+)

;;; ---- ndm, ac -------------------------------------------------------------------------------------

;; ndm:u: daemon exclusive state, lock, suspend/resume, scheduler, and intervals
(defctr-raw-command "xspe::ctr::ndm" #x1 (1 0)
  (let ((st (in 1)))
    (declare (type u32 st))
    (if (> st 4)
        +r-invalid-enum+
        (progn (setq *ndm-exclusive* st) +ok+))))
(defctr-raw-command "xspe::ctr::ndm" #x2 (1 0) (setq *ndm-exclusive* 0) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x3 (2 0) (out 2 *ndm-exclusive*) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x4 (1 0)
  (if (= *ndm-locked* 0) (progn (setq *ndm-locked* 1) +ok+) +r-invalid-state+))
(defctr-raw-command "xspe::ctr::ndm" #x5 (1 0)
  (if (= *ndm-locked* 1) (progn (setq *ndm-locked* 0) +ok+) +r-invalid-state+))
(defctr-raw-command "xspe::ctr::ndm" #x6 (1 0)
  (setq *ndm-suspended-mask* (logior *ndm-suspended-mask* (logand (in 1) #xF))) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x7 (1 0)
  (setq *ndm-suspended-mask* (logand *ndm-suspended-mask* (lognot (logand (in 1) #xF)))) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x8 (1 0)
  (setq *ndm-sched-disable* (+ *ndm-sched-disable* 1)) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x9 (1 0)
  (when (> *ndm-sched-disable* 0) (setq *ndm-sched-disable* (- *ndm-sched-disable* 1))) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #xA (2 0)
  (out 2 (if (> *ndm-sched-disable* 0) 4 2)) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #xB (2 0)
  (out 2 (if (> *ndm-sched-disable* 0) 4 2)) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #xD (2 0)
  (let ((d (in 1)))
    (declare (type u32 d))
    (if (>= d 4)
        (progn (out 2 0) +r-invalid-enum+)
        (progn (out 2 (if (logbitp d *ndm-suspended-mask*) 3 1)) +ok+))))
(defctr-raw-command "xspe::ctr::ndm" #xE (2 0)
  (let ((d (in 1)))
    (declare (type u32 d))
    (if (>= d 4)
        (progn (out 2 0) +r-invalid-enum+)
        (progn (out 2 (if (logbitp d *ndm-suspended-mask*) 1 0)) +ok+))))
(defctr-raw-command "xspe::ctr::ndm" #xF (3 0)
  (out 2 *ndm-sched-disable*) (out 3 *ndm-sched-disable*) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x10 (1 0) (setq *ndm-scan-interval* (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x11 (2 0) (out 2 *ndm-scan-interval*) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x12 (1 0) (setq *ndm-retry-interval* (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x13 (2 0) (out 2 *ndm-retry-interval*) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x14 (1 0) (setq *ndm-default-daemons* (logand (in 1) #xF)) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x15 (1 0) (setq *ndm-default-daemons* #xF) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x16 (2 0) (out 2 *ndm-default-daemons*) +ok+)
(defctr-raw-command "xspe::ctr::ndm" #x17 (1 0) +ok+)

;; CreateDefaultConfig -> #x200 bytes of zeros in receive buffer 0
(defun ipc-ac-1 ()
  (let ((to (receive-buffer 0)))
    (unless (= to 0) (host-mem-zero to #x200))
    (out 0 #x00010042) (out 1 0) (out 2 (logior (ash #x200 14) 2)) (out 3 to))
  nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "xspe::ctr::ac" #x1 'ipc-ac-1))
;; ConnectAsync, CloseAsync, SetClientVersion: done; GetLastErrorCode, GetStatus, GetWifiStatus,
;; IsConnected -> 0, no network
(defctr-raw-command "xspe::ctr::ac" #x4 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::ac" #x8 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::ac" #x40 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::ac" #xA (2 0) (out 2 0) +ok+)
(defctr-raw-command "xspe::ctr::ac" #xC (2 0) (out 2 0) +ok+)
(defctr-raw-command "xspe::ctr::ac" #xD (2 0) (out 2 0) +ok+)
(defun ipc-ac-ap-info ()
  (let* ((want (in 1)) (to (receive-buffer 0))
         (n (if (= to 0) 0 (min want (min #x200 (receive-size 0))))))
    (declare (type u32 want to n))
    (unless (= n 0) (host-mem-zero to n))
    (out 0 #x000E0042) (out 1 +ok+) (out 2 (logior (ash n 14) 2)) (out 3 to))
  nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "xspe::ctr::ac" #xE 'ipc-ac-ap-info))
(defctr-raw-command "xspe::ctr::ac" #x27 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::ac" #x30 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::ac" #x3E (2 0) (out 2 0) +ok+)

;;; ---- ir:rst --------------------------------------------------------------------------------------

(declaim (type u32 *irrst-block* *irrst-event*))
(defparameter *irrst-block* 0)
(defparameter *irrst-event* 0)

(defctr-command "snx::ctr::irrst" #x1 "GetHandles"
  :out-handles ((memory move) (event move))
  (when (= *irrst-block* 0)
    (setq *irrst-block* (block-sys #x1000) *irrst-event* (event-new 0))
    (unless (= *irrst-block* 0) (obj-ref *irrst-block*)))
  (setq memory (copy-handle *irrst-block*) event (copy-handle *irrst-event*))
  (if (= memory 0) +r-out-of-memory+ +ok+))
(defctr-command "snx::ctr::irrst" #x2 "Initialize"
  :args ((update-period u32) (raw-c-stick u32))
  +ok+)
(defctr-command "snx::ctr::irrst" #x3 "Shutdown"
  +ok+)

(defun misc-reset ()
  (setq *irrst-block* 0 *irrst-event* 0 *cfg-first-byte* 0 *cfg-saved* 0
        *ptm-n3ds-cpu-cfg* 0 *ndm-exclusive* 0 *ndm-locked* 0 *ndm-suspended-mask* 0
        *ndm-sched-disable* 0 *ndm-default-daemons* #xF
        *ndm-scan-interval* 30 *ndm-retry-interval* 10)
  nil)
