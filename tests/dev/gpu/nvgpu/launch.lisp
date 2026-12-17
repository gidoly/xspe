;; The compute launch (src/dev/gpu/nvgpu/compute.lisp) on a hand-built pushbuffer: a QMD in memory, the registers, then
;; SEND_SIGNALING_PCAS_B; the event prints the launch. The lines before "kit:" are those that cxref.c prints from
;; ScarletNX's mx_dispatch_state (draw_state.c) for the same QMD words and registers (maxwell_launch_scarletnx);
;; the rest are this test's own.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +done+ #x8000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x100000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defvar *opb* +opb+)
(defvar *runs* 0)
(defvar *words* nil)
(defun w (&rest ws) (setq *words* (append *words* ws)))
(defun h (mode sub m n) (pb-header mode sub m n))
(defconstant +ch+ 24)
(defun run ()
  (setq *runs* (+ *runs* 1))
  (w (h 1 0 4 4) 0 +done+ *runs* (logior 2 (ash 1 24)))
  (let ((va *opb*) (n (length *words*)))
    (loop for x in *words* for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)) *words* nil)
    (maxwell-submit-begin +ch+ 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))

(defun mx-event (ch kind)
  (when (= kind +mx-event-launch+)
    (format t "launch ch ~D code ~X grid ~D ~D ~D block ~D ~D ~D shared ~D cbs ~X~%" ch *mx-launch-code*
            (aref *mx-launch-grid* 0) (aref *mx-launch-grid* 1) (aref *mx-launch-grid* 2)
            (aref *mx-launch-block* 0) (aref *mx-launch-block* 1) (aref *mx-launch-block* 2) *mx-launch-shared*
            *mx-launch-cb-on*)
    (dotimes (i 8)
      (when (logbitp i *mx-launch-cb-on*)
        (format t "cb ~D ~X ~D~%" i (aref *mx-launch-cb-addr* i) (aref *mx-launch-cb-size* i))))
    (format t "pools tex ~X smp ~X max ~D ~D mode ~D bank ~D~%" *mx-launch-tex-pool* *mx-launch-smp-pool*
            *mx-launch-tex-max* *mx-launch-smp-max* *mx-launch-smp-mode* *mx-launch-tex-bank*)))

;;; the compute class on subchannel 1, as NVN binds it
(w (h 1 1 0 1) #xB1C0)
(run)

;;; the case {
;;; the QMD at #x30000, by word (clb1c0qmd.h's QMDV01_07): PROGRAM_OFFSET (word 8) #x1200; SAMPLER_INDEX (word 11 bit
;;; 30) via the header's index; CTA_RASTER_WIDTH (12) 40, _HEIGHT and _DEPTH (13) 3 and 2; SHARED_MEMORY_SIZE (17)
;;; #x2000; CTA_THREAD_DIMENSION0 (18, bits 31:16) 64, 1 and 2 (19) 4 and 2; CONSTANT_BUFFER_VALID (20) 0, 2 and 7;
;;; constant buffer i's address at words 29 + 2i (lower) and 30 + 2i (upper 7:0, SIZE 31:15): 0 #x1_0004_0000 #x1000
;;; bytes, 1 not valid, 2 #x5_0000 #x10000, 7 #xFF_0006_0000 #x200
(defparameter *qmd*
  '((8 #x1200) (11 #x40000000) (12 40) (13 #x00020003) (17 #x2000) (18 #x00400000) (19 #x00020004) (20 #x85)
    (29 #x40000) (30 #x08000001) (31 #x12345678) (32 #x12345678) (33 #x50000) (34 #x80000000)
    (43 #x60000) (44 #x010000FF)))
;;; the registers: SET_PROGRAM_REGION_A/B (#x582, #x583) #x1_8000_0000; SET_TEX_HEADER_POOL_A to _C (#x55D to #x55F)
;;; #x7_0000, 1023; SET_TEX_SAMPLER_POOL_A to _C (#x557 to #x559) #x7_1000, 511; SET_BINDLESS_TEXTURE (#x982) 3;
;;; SEND_PCAS_A (#xAD) #x300 (#x30000 >> 8); SEND_SIGNALING_PCAS_B (#xAF) 3: INVALIDATE and SCHEDULE
(defparameter *regs*
  '((#x582 1) (#x583 #x80000000) (#x55D 0) (#x55E #x70000) (#x55F 1023) (#x557 0) (#x558 #x71000) (#x559 511)
    (#x982 3) (#xAD #x300) (#xAF 3)))
;;; }
(dolist (p *qmd*) (gput (+ #x30000 (* 4 (first p))) (second p)))
(dolist (p *regs*) (w (h 1 1 (first p) 1) (second p)))
(run)

;;; past ScarletNX's lines: what only the kit has. SEND_SIGNALING_PCAS_B with INVALIDATE alone: no launch (said
;;; once). The grid's width with bit 31 set (ScarletNX takes 31 bits), the pools' upper words past bit 7 (the header's
;;; OFFSET_UPPER is 8 bits) and their limits past the header's MAXIMUM_INDEX
(format t "kit:~%")
(w (h 1 1 #xAF 1) 1)
(gput (+ #x30000 (* 4 12)) #x80000005)
(w (h 1 1 #x55D 1) #x1FF (h 1 1 #x55F 1) #xFFFFFFFF (h 1 1 #x559 1) #xFFFFFFFF (h 1 1 #xAF 1) 2)
(run)
(format t "launches ~D, unscheduled ~D, unrun ~D~%" *mx-launches* *mx-launch-unscheduled* *mx-unrun*)
