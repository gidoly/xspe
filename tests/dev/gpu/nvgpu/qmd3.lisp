;; The GA10F's compute launch (src/dev/gpu/nvgpu/compute.lisp with model/ga10f.lisp): the class numbers of the model's
;; tables, then a QMD of version 3.0 in memory ([OPENGPUDOC] clc7c0qmd.h, NVC7C0_QMDV03_00_, gen/qmd3.lisp), the
;; registers, and SEND_SIGNALING_PCAS2_B (0xB0) with SCHEDULE, INVALIDATE_COPY_SCHEDULE, PREFETCH_SCHEDULE,
;; INVALIDATE_PREFETCH_COPY_SCHEDULE and NOP; the event prints the launch. It is the launch of
;; maxwell_launch (launch.lisp, the GM20B's QMD 1.7 with the same values, which ScarletNX's mx_dispatch_state
;; checks), so its first lines are that test's. Then the dependence counter down and up (DECREMENT_DEPENDENCE 7 and
;; INCREMENT_DEPENDENCE 0xC: [SCARLETNX] docs/platforms/nx/ounce.md, "Compute QMDs"), its ends refused, an action
;; not described, and SEND_SIGNALING_PCAS_B (0xAF) with SCHEDULE. Each word below is written from the header's bit
;; positions (bit 32 w + b is bit b of word w), not from the kit's output.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +done+ #x8000)
(defconstant +qmd+ #x30000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x100000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defun gget (gva) (wmem-read 32 (gmmu-translate gva)))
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

;;; the model's classes: AMPERE_B, AMPERE_COMPUTE_B, KEPLER_INLINE_TO_MEMORY_B, FERMI_TWOD_A, AMPERE_DMA_COPY_B and
;;; the channels' AMPERE_CHANNEL_GPFIFO_B ([SCARLETNX] nvdrv.c, gpu_characteristics_s2)
(format t "classes 3d ~X compute ~X i2m ~X 2d ~X dma ~X gpfifo ~X~%" +class-3d+ +class-compute+ +class-i2m+
        +class-2d+ +class-dma+ (mx-model-value :gpfifo-class))
(format t "methods send-pcas-a ~X pcas-b ~X pcas2-b ~X, dependence counter in word ~D, at most ~D~%"
        (mxr :compute send-pcas-a) (mxr :compute send-signaling-pcas-b) (mxr :compute send-signaling-pcas2-b)
        (mxq-word dependence-counter) (mxq-max dependence-counter))

;;; the compute class on subchannel 1
(w (h 1 1 0 1) #xC7C0)
(run)

;;; the case: the QMD at #x30000, by word (NVC7C0_QMDV03_00_): DEPENDENCE_COUNTER (word 4, bits 29:14) 2;
;;; SAMPLER_INDEX (word 11 bit 30) via the header's index; CTA_RASTER_WIDTH (12) 40, _HEIGHT (13, bits 15:0) 3,
;;; _DEPTH (14, bits 15:0) 2; SHARED_MEMORY_SIZE (17, bits 17:0) #x2000; QMD_MAJOR_VERSION (18, bits 7:4) 3;
;;; CTA_THREAD_DIMENSION0 (18, bits 31:16) 64, 1 and 2 (19) 4 and 2; CONSTANT_BUFFER_VALID (20) 0, 2 and 7;
;;; constant buffer i's address at words 32 + 2i (lower) and 33 + 2i (upper 16:0), SIZE_SHIFTED4 (33 + 2i, bits
;;; 31:19) in 16 bytes: 0 #x1_0004_0000 #x1000 bytes, 1 not valid, 2 #x5_0000 #x10000, 7 #xFF_0006_0000 #x200;
;;; PROGRAM_ADDRESS_LOWER (48) and _UPPER (49, bits 16:0) #x1_8000_1200: the address QMD 1.7 makes of
;;; maxwell_launch's region and offset
(defparameter *qmd*
  '((4 #x8000) (11 #x40000000) (12 40) (13 3) (14 2) (17 #x2000) (18 #x00400030) (19 #x00020004) (20 #x85)
    (32 #x40000) (33 #x08000001) (34 #x12345678) (35 #x12345678) (36 #x50000) (37 #x80000000)
    (46 #x60000) (47 #x010000FF) (48 #x80001200) (49 1)))
;;; the registers: SET_TEX_HEADER_POOL_A to _C (#x55D to #x55F) #x7_0000, 1023; SET_TEX_SAMPLER_POOL_A to _C (#x557
;;; to #x559) #x7_1000, 511; SET_BINDLESS_TEXTURE (#x982) 3; SEND_PCAS_A (#xAD) #x300 (#x30000 >> 8);
;;; SEND_SIGNALING_PCAS2_B (#xB0) 2: SCHEDULE (held while DEPENDENCE_COUNTER is 2; fires when decremented to 0)
(defparameter *regs*
  '((#x55D 0) (#x55E #x70000) (#x55F 1023) (#x557 0) (#x558 #x71000) (#x559 511) (#x982 3) (#xAD #x300) (#xB0 2)))
(dolist (p *qmd*) (gput (+ +qmd+ (* 4 (first p))) (second p)))
(dolist (p *regs*) (w (h 1 1 (first p) 1) (second p)))
(run)

;;; the dependence counter: down twice to 0 (second decrement launches the parked QMD), down again (refused, said once),
;;; up; at its largest, up (refused)
(defun dep () (ldb (byte 16 14) (gget (+ +qmd+ 16))))
(defun pcas2 (action) (w (h 1 1 #xB0 1) action) (run) (dep))
(format t "kit:~%")
(format t "dependence ~D: down ~D, down ~D, down ~D, up ~D~%" (dep) (pcas2 7) (pcas2 7) (pcas2 7) (pcas2 #xC))
(gput (+ +qmd+ 16) (logior #x3 (ash #xFFFF 14) (ash 1 30)))
(format t "at its largest: up ~D, the word's other bits ~X; down ~D~%" (pcas2 #xC)
        (logand (gget (+ +qmd+ 16)) (lognot (ash #xFFFF 14))) (pcas2 7))
;;; clear dependence-counter to 0 so immediate-launch actions below fire on SCHEDULE;
;;; NOP (0): does nothing; INVALIDATE_COPY_SCHEDULE (3), PREFETCH_SCHEDULE (9) and
;;; INVALIDATE_PREFETCH_COPY_SCHEDULE (0xA) launch; INVALIDATE (1): not described, counted;
;;; SEND_SIGNALING_PCAS_B (#xAF) 2: SCHEDULE launches too
(gput (+ +qmd+ 16) 0)
(pcas2 0)
(pcas2 3)
(pcas2 9)
(pcas2 #xA)
(pcas2 1)
(w (h 1 1 #xAF 1) 2)
(run)
(format t "launches ~D, refused ~D, actions not described ~D, unrun ~D~%" *mx-launches* *mx-dep-refused*
        *mx-pcas-unrun* *mx-unrun*)

;;; QMD completion: RELEASE0 (one-word), RELEASE1 (two-words 64-bit with red-add), RELEASE2 (four-words) and
;;; DEPENDENT_QMD0 (DECREMENT_DEPENDENCE chaining QMD A -> QMD B)
(defconstant +qmd-a+ #x31000)
(defconstant +qmd-b+ #x32000)
(defconstant +rel0+ #x40000)
(defconstant +rel1+ #x40010)
(defconstant +rel2+ #x40020)
(defconstant +relb+ #x40040)
(gput +rel1+ 10)
(dolist (p (list (list 4 (ash 2 14))
                 (list 15 (ash +qmd-b+ -8))
                 (list 16 9)                                  ; dependent-qmd0 enable=1, action=4 (decrement-dependence)
                 (list 24 +rel0+)
                 (list 25 (logior (ash 1 30) (ash 1 23)))     ; release0 enable=1, one-word
                 (list 26 #xCAFEBABE)
                 (list 28 +rel1+)
                 ;; release1 enable=1, two-words, payload64b=1, reduction-enable=1, red-add (0), unsigned (0)
                 (list 29 (logior (ash 2 30) (ash 1 29) (ash 1 26) (ash 1 23)))
                 (list 30 32)
                 (list 31 #x12345678)
                 (list 52 +rel2+)
                 (list 53 (ash 1 23))                         ; release2 enable=1, four-words
                 (list 54 #x55667788)
                 (list 48 #x80002000) (list 49 1)))
  (gput (+ +qmd-a+ (* 4 (first p))) (second p)))
(dolist (p (list (list 4 (ash 1 14))
                 (list 24 +relb+)
                 (list 25 (logior (ash 1 30) (ash 1 23)))
                 (list 26 #x99887766)
                 (list 48 #x80003000) (list 49 1)))
  (gput (+ +qmd-b+ (* 4 (first p))) (second p)))
(setq *maxwell-ticks* #x1122334455667788)
(w (h 1 1 #xAD 1) (ash +qmd-a+ -8) (h 1 1 #xB0 1) 3
   (h 1 1 #xAD 1) (ash +qmd-b+ -8) (h 1 1 #xB0 1) 3
   (h 1 1 #xAD 1) (ash +qmd-a+ -8) (h 1 1 #xB0 1) 7)
(run)
(format t "chain after 1st dec: rel0 ~X qmd-b-dep ~D launches ~D~%"
        (gget +rel0+) (ldb (byte 16 14) (gget (+ +qmd-b+ 16))) *mx-launches*)
;; second decrement drops QMD A 1->0 -> fires QMD A (releases 0..2), decrements QMD B 1->0 -> fires QMD B
(w (h 1 1 #xAD 1) (ash +qmd-a+ -8) (h 1 1 #xB0 1) 7)
(run)
(format t "chain after 2nd dec: rel0 ~X rel1 ~X ~X rel2 ~X ~X ~X ~X relb ~X qmd-b-dep ~D launches ~D~%"
        (gget +rel0+) (gget +rel1+) (gget (+ +rel1+ 4))
        (gget +rel2+) (gget (+ +rel2+ 4)) (gget (+ +rel2+ 8)) (gget (+ +rel2+ 12))
        (gget +relb+) (ldb (byte 16 14) (gget (+ +qmd-b+ 16))) *mx-launches*)
