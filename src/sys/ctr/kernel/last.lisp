;;;; last.lisp - the services' dispatch, made last, and the kernel's hooks that reach every service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-CTR-DISPATCH (../ipc/iface.lisp) sees every interface and every
;;;; command's body once all the services' files are read; then the hooks the
;;;; machine calls (cpu.lisp, main.lisp) that go to each service: the vblank
;;;; (GSP's interrupts and frame buffers, HID's sample), a session's end, the
;;;; run's summary.

(in-package :sys.ctr.hle)

(define-ctr-dispatch)

(defun services-reset ()
  (srv-reset) (apt-reset) (font-reset) (fs-reset) (hid-reset) (gsp-reset) (misc-reset) (y2r-reset) (audio-reset) (dsp-service-reset) (csnd-reset)
  (soc-reset) (mic-reset) (ir-reset) (cam-reset) (frd-reset) (applets-reset) (cro-reset) (uds-reset)
  (boss-reset) (cecd-reset) (nfc-reset)
  (news-reset) (qtm-reset) (dlp-reset) (act-reset)
  (ssl-reset) (http-reset) (ps-reset) (gsplcd-reset) (mvd-reset)
  (err-reset) (nim-reset) (mcu-reset) (ptm-ext-reset) (ns-reset)
  (pxi-reset) (iru-reset) (nwm-ext-reset) (pm-reset) (am-sys-reset) (cfg-nor-reset)
  (setq *ipc-count* 0 *ipc-unknown-count* 0 *ipc-todo-count* 0 *said-count* 0 *svc-unknown* 0)
  nil)

(defun session-gone (o)
  "session O's last handle closed"
  (declare (type u32 o))
  (cond ((= (oa o) (iface-of "xspe::ctr::gsp")) (gsp-gone o))
        ((= (oa o) (iface-of "xspe::ctr::csnd")) (csnd-gone o))
        ((or (= (oa o) (iface-of "snx::ctr::file_wire")) (= (oa o) (iface-of "xspe::ctr::dir"))) (fs-gone o)))
  nil)

;; the services' own timed events: the DSP's audio frames, CSND's frames and fades, a Y2R conversion's end,
;; the microphone's samples, the cameras' vsyncs and frames (HID samples at the vblank)
(defun svc-next-event ()
  (min (if (= *dsp-next* 0) #xFFFFFFFFFFFFFFFF *dsp-next*) (csnd-next-event)
       (if (= *y2r-done* 0) #xFFFFFFFFFFFFFFFF *y2r-done*) (mic-next-event) (cam-next-event)))
(defun svc-tick (now)
  (declare (type u64 now))
  (dsp-frames-due now) (csnd-due now) (y2r-due now) (mic-due now) (cam-due now)
  nil)

(defun hle-vblank ()
  (shared-time-update)
  (hid-sample)
  (gsp-vblank)
  (apt-vblank)
  (soc-tick)
  (schedule)
  (next-event)
  nil)

(defun shared-time-update ()
  "the shared page's date and time, once a frame (the console's every second or so): the entry the
   counter at the page's start does not select is written whole, then the counter moves on, so a reader
   (libctru's osGetTimeRef: the entry of the counter's parity) switches to it [SCARLETNX
   src/3ds/runtime/process.c, after Azahar's UpdateTimeCallback]"
  (let ((n (rd32 +shared-page+)))
    (declare (type u32 n))
    (shared-time (+ +shared-page+ (if (logbitp 0 n) #x20 #x40)))
    (wr32 +shared-page+ (wrap 32 (+ n 1))))
  nil)

(defun hle-say-summary ()
  (when (>= *fmt-verbose* 2) (stuck))
  (say 0 "run: threads made " (udec *threads-made*) ", objects " (udec *objects-live*) ", IPC requests "
       (udec *ipc-count*) ", not described " (udec *ipc-unknown-count*) ", without a body "
       (udec *ipc-todo-count*) ", unknown SVCs " (udec *svc-unknown*))
  (say 0 "run: fs opens " (udec *fs-opens*) ", reads " (udec *fs-reads*) "; hid samples " (udec *hid-samples*)
       "; gsp GX commands " (udec *gsp-gx*) " (DMA " (udec *gsp-dma*) "), other registers "
       (udec *gsp-other-regs*))
  (say 0 "run: dsp frames " (udec *dsp-frames*) ", audio frames out " (udec *out-frames*) ", host periods "
       (udec *out-periods*))
  (say 0 "run: soc calls " (udec *soc-calls*) ", waits " (udec *soc-parks*) ", network changes "
       (udec *net-changes*)))
