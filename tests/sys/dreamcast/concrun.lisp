;;;; concrun.lisp - lowered C99 threaded, 2-core packing, 1-core inline, and deterministic parity test
;;;; for Dreamcast :STREAM units (dc-pvr, dc-aica).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(declaim (type u32 *dcr-fails*)
         (type (simple-array u64 (3)) *dcr-h-ref* *dcr-h-cur*))
(defparameter *dcr-fails* 0)
(defparameter *dcr-h-ref* (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *dcr-h-cur* (make-array 3 :element-type 'u64 :initial-element 0))

(defun dcr-check (ok code)
  (declare (type u32 code))
  (unless ok
    (setq *dcr-fails* (+ *dcr-fails* 1))
    (host-write-string "FAIL ")
    (host-write-udec code)
    (host-newline))
  nil)

(defun dcr-ta-pkt (w0 w1 w2 w3 w4 w5 w6 w7)
  (declare (type u32 w0 w1 w2 w3 w4 w5 w6 w7))
  (dc-write32 #x10000000 w0)
  (dc-write32 #x10000004 w1)
  (dc-write32 #x10000008 w2)
  (dc-write32 #x1000000C w3)
  (dc-write32 #x10000010 w4)
  (dc-write32 #x10000014 w5)
  (dc-write32 #x10000018 w6)
  (dc-write32 #x1000001C w7)
  nil)

(defun dcr-submit-frame (shift)
  "Submit two colored TA triangles (shifted by SHIFT pixels) and trigger STARTRENDER."
  (declare (type u32 shift))
  (let* ((x0 (f32-bits (float (+ 20 shift) 1.0)))
         (x1 (f32-bits (float (+ 180 shift) 1.0)))
         (x2 (f32-bits (float (+ 240 shift) 1.0)))
         (x3 (f32-bits (float (+ 400 shift) 1.0))))
    (declare (type u32 x0 x1 x2 x3))
    (dc-write32 #xA05F8144 1) ; TA_LIST_INIT
    (dcr-ta-pkt #x80000000 0 0 0 0 0 0 0) ; Opaque polygon global parameter
    ;; Triangle 1: Red
    (dcr-ta-pkt #xE0000000 x0 #x41A00000 #x3F800000 0 0 #xFFFF0000 0)
    (dcr-ta-pkt #xE0000000 x1 #x41A00000 #x3F800000 0 0 #xFFFF0000 0)
    (dcr-ta-pkt #xF0000000 x0 #x43020000 #x3F800000 0 0 #xFFFF0000 0)
    ;; Triangle 2: Green
    (dcr-ta-pkt #xE0000000 x2 #x42700000 #x3F800000 0 0 #xFF00FF00 0)
    (dcr-ta-pkt #xE0000000 x3 #x42700000 #x3F800000 0 0 #xFF00FF00 0)
    (dcr-ta-pkt #xF0000000 x2 #x435C0000 #x3F800000 0 0 #xFF00FF00 0)
    ;; End of List
    (dcr-ta-pkt #x00000000 0 0 0 0 0 0 0)
    ;; STARTRENDER
    (dc-write32 #xA05F8014 1))
  nil)

(defun dcr-setup-scene ()
  "Reset Dreamcast and stage a deterministic SH-4 + PVR2 + AICA (PCM + Timer A + ARM7DI) workload."
  (dreamcast-reset)
  (setq *audio-on* 0)
  ;; PVR2 640x480 RGB565 scanout & render target at VRAM + 0, blue border/background
  (dc-write32 #xA05F8040 #x00000080) ; VO_BORDER_COL blue
  (dc-write32 #xA05F8044 #x00000005) ; FB_R_CTRL enable + RGB565
  (dc-write32 #xA05F8048 #x00000001) ; FB_W_CTRL RGB565
  (dc-write32 #xA05F804C 160)        ; FB_W_LINESTRIDE = 160 * 8 = 1280 bytes
  (dc-write32 #xA05F8050 0)          ; FB_R_SOF1 = 0
  (dc-write32 #xA05F805C (logior (ash 479 10) 319)) ; 640x480
  (dc-write32 #xA05F8060 0)          ; FB_W_SOF1 = 0
  ;; AICA Sound RAM: ARM7DI code at 0 (MOV R0, #0x42; ADD R1, R1, #1; B -8), 16-bit PCM wave at 0x100
  (dc-write32 #xA0800000 #xE3A00042) ; MOV R0, #0x42
  (dc-write32 #xA0800004 #xE2811001) ; ADD R1, R1, #1
  (dc-write32 #xA0800008 #xEAFFFFFD) ; B 0x04
  (dc-write16 #xA0800100 #x4000)
  (dc-write16 #xA0800102 #x2000)
  (dc-write16 #xA0800104 #xE000)
  (dc-write16 #xA0800106 #xC000)
  ;; AICA channel 0: 16-bit looped PCM at SA=0x100, LEA=4, DISDL=15, MVOL=15
  (dc-write32 #xA0702800 15)         ; MVOL = 15
  (dc-write32 #xA0700004 #x0100)     ; SA lo = 0x100
  (dc-write32 #xA0700008 0)          ; LSA = 0
  (dc-write32 #xA070000C 4)          ; LEA = 4
  (dc-write32 #xA0700010 #x001F)     ; AR = 31 (instant attack)
  (dc-write32 #xA0700024 #x0F00)     ; DISDL = 15, DIPAN = 0
  (dc-write32 #xA0700000 #xC200)     ; KYONEX | KYONB | LPCTL=1
  ;; Timer A overflows after 2 samples -> MCIPD bit 6, MCIEB enables bit 6 (Holly SPU IRQ stays masked)
  (dc-write32 #xA0702890 #x00FE)     ; TIMA ctl=0, cnt=0xFE
  (dc-write32 #xA07028B4 #x0040)     ; MCIEB = Timer A (bit 6)
  (dc-write32 #xA0702C00 0)          ; Release ARM7DI reset
  ;; SH-4 code at 8C010000h: SLEEP; BRA -2; NOP
  (dc-write16 #x8C010000 #x001B)
  (dc-write16 #x8C010002 #xAFFD)
  (dc-write16 #x8C010004 #x0009)
  (setq *entry* #x8C010000)
  (dreamcast-boot)
  nil)

(defun dcr-run-3-frames (out-hashes)
  "Run 3 frames, shifting TA triangles each frame and checking VRAM/AICA/Holly SPU IRQ hazard syncs."
  (declare (type (simple-array u64 (3)) out-hashes))
  (dotimes (f 3)
    (dcr-submit-frame (* f 16))
    (setq *frame-limit* (+ *frames* 1) *insn-limit* 0 *dc-stop* 0)
    (dreamcast-run)
    (setf (aref out-hashes f) (dreamcast-frame-hash))
    ;; Exercise VRAM readback hazard right after frame 0
    (when (= f 0)
      (let ((px (dc-read16 (+ #xA4000000 (* 2 (+ (* 30 640) 30))))))
        (declare (type u16 px))
        (dcr-check (= px #xF800) 900))))
  ;; Reading SB_ISTEXT (#x0904) must drain dc-aica and deliver the deferred Holly SPU IRQ leaf (+ist-ext-spu+)
  (let ((istext (dc-read32 #xA05F6904))
        (istnrm (dc-read32 #xA05F6900)))
    (declare (type u32 istext istnrm))
    (dcr-check (/= (logand istext +ist-ext-spu+) 0) 901)
    (dcr-check (logbitp 30 istnrm) 902))
  (dc-units-sync)
  nil)

(defun dcr-config-host (cores det)
  (declare (type u32 cores) (type u8 det))
  (dc-units-sync)
  (sched:sched-conc-set-deterministic det)
  (sched:sched-host-set (if (and (= det 0) (>= cores 2)) 1 0))
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) cores)
  (sched:sched-conc-set-cluster 0 0 cores 4000 (if (>= cores 4) 15 (if (= cores 2) 3 1)) 0)
  (dc-units-start)
  nil)

(define-entry main "main" ()
  (setq *fmt-verbose* 0)
  (sched:sched-threads-reset)
  (sched:sched-reset)

  (let ((ref-renders 0) (ref-samples 0) (ref-l 0) (ref-r 0) (ref-istext 0) (ref-arm-r0 0) (ref-arm-r1 0))
    (declare (type u32 ref-renders ref-istext ref-arm-r0 ref-arm-r1) (type u64 ref-samples) (type s32 ref-l ref-r))

    ;; 1. 1-core inline baseline
    (dcr-config-host 1 0)
    (dcr-check (= *dc-pvr-thread* 0) 101)
    (dcr-check (= *dc-aica-thread* 0) 102)
    (dcr-setup-scene)
    (dcr-run-3-frames *dcr-h-ref*)
    (setq ref-renders *pvr-renders*
          ref-samples *aica-samples*
          ref-l *aica-last-l*
          ref-r *aica-last-r*
          ref-istext *sb-istext*
          ref-arm-r0 (aref (isa.a32::arm-r *aica-cpu*) 0)
          ref-arm-r1 (aref (isa.a32::arm-r *aica-cpu*) 1))
    (dcr-check (= ref-renders 3) 103)
    (dcr-check (> ref-samples 1000) 104)
    (dcr-check (= ref-arm-r0 #x42) 105)
    (dcr-check (> ref-arm-r1 1000) 106)
    (dcr-check (/= (aref *dcr-h-ref* 1) (aref *dcr-h-ref* 0)) 107)
    (dcr-check (/= (aref *dcr-h-ref* 2) (aref *dcr-h-ref* 1)) 108)

    ;; 2. 2-core shared-worker packing (both units on 1 worker)
    (dcr-config-host 2 0)
    (dcr-check (build-case (:threads-host (= *dc-pvr-thread* 1)) (t (= *dc-pvr-thread* 0))) 201)
    (dcr-check (build-case (:threads-host (= *dc-aica-thread* 1)) (t (= *dc-aica-thread* 0))) 202)
    (build-case (:threads-host
                 (dcr-check (= (aref sched:*unit-worker* 0) (aref sched:*unit-worker* 1)) 203)))
    (dcr-setup-scene)
    (dcr-run-3-frames *dcr-h-cur*)
    (dotimes (f 3)
      (dcr-check (= (aref *dcr-h-cur* f) (aref *dcr-h-ref* f)) (+ 210 f)))
    (dcr-check (= *pvr-renders* ref-renders) 220)
    (dcr-check (= *aica-samples* ref-samples) 221)
    (dcr-check (= *aica-last-l* ref-l) 222)
    (dcr-check (= *aica-last-r* ref-r) 223)
    (dcr-check (= *sb-istext* ref-istext) 224)
    (dcr-check (= (aref (isa.a32::arm-r *aica-cpu*) 0) ref-arm-r0) 225)
    (dcr-check (= (aref (isa.a32::arm-r *aica-cpu*) 1) ref-arm-r1) 226)

    ;; 3. 4-core dedicated workers (dc-pvr and dc-aica on 2 distinct workers)
    (dcr-config-host 4 0)
    (dcr-check (build-case (:threads-host (= *dc-pvr-thread* 1)) (t (= *dc-pvr-thread* 0))) 301)
    (dcr-check (build-case (:threads-host (= *dc-aica-thread* 1)) (t (= *dc-aica-thread* 0))) 302)
    (dcr-check (= (sched:os-unit-role 0) +cc-role-compute+) 303)
    (dcr-check (= (sched:os-unit-role 1) +cc-role-io-wait+) 304)
    (build-case (:threads-host
                 (dcr-check (/= (aref sched:*unit-worker* 0) (aref sched:*unit-worker* 1)) 305)))
    (dcr-setup-scene)
    (dcr-run-3-frames *dcr-h-cur*)
    (dotimes (f 3)
      (dcr-check (= (aref *dcr-h-cur* f) (aref *dcr-h-ref* f)) (+ 310 f)))
    (dcr-check (= *pvr-renders* ref-renders) 320)
    (dcr-check (= *aica-samples* ref-samples) 321)
    (dcr-check (= *aica-last-l* ref-l) 322)
    (dcr-check (= *aica-last-r* ref-r) 323)
    (dcr-check (= *sb-istext* ref-istext) 324)
    (dcr-check (= (aref (isa.a32::arm-r *aica-cpu*) 0) ref-arm-r0) 325)
    (dcr-check (= (aref (isa.a32::arm-r *aica-cpu*) 1) ref-arm-r1) 326)
    (dcr-check (> *dc-pvr-submitted* 0) 327)
    (dcr-check (= *dc-pvr-submitted* *dc-pvr-completed*) 328)
    (dcr-check (> *dc-aica-submitted* 0) 329)
    (dcr-check (= *dc-aica-submitted* *dc-aica-completed*) 330)

    ;; 3b. Unmasked Holly SPU IRQ runs AICA synchronously for immediate cycle-exact delivery
    (dcr-setup-scene)
    (dc-write32 #xA05F6934 +ist-ext-spu+) ; SB_IML6EXT = SPU IRQ
    (aica-sample-event)
    (aica-sample-event)                  ; 2 samples -> Timer A overflows -> immediate Holly IRL 6
    (dcr-check (/= (logand *sb-istext* +ist-ext-spu+) 0) 340)
    (dcr-check (= (sh-irq *cpu*) 6) 341)
    (dcr-check (= (sh-ivec *cpu*) #x320) 342)
    (dc-units-sync)

    ;; 4. Deterministic mode on 4 cores folds both units inline and reproduces exact hashes
    (dcr-config-host 4 1)
    (dcr-check (= *dc-pvr-thread* 0) 401)
    (dcr-check (= *dc-aica-thread* 0) 402)
    (dcr-setup-scene)
    (dcr-run-3-frames *dcr-h-cur*)
    (dotimes (f 3)
      (dcr-check (= (aref *dcr-h-cur* f) (aref *dcr-h-ref* f)) (+ 410 f)))
    (dcr-check (= *pvr-renders* ref-renders) 420)
    (dcr-check (= *aica-samples* ref-samples) 421)
    (dcr-check (= *aica-last-l* ref-l) 422)
    (dcr-check (= *aica-last-r* ref-r) 423)
    (dcr-check (= *sb-istext* ref-istext) 424)
    (dcr-check (= (aref (isa.a32::arm-r *aica-cpu*) 0) ref-arm-r0) 425)
    (dcr-check (= (aref (isa.a32::arm-r *aica-cpu*) 1) ref-arm-r1) 426))

  (when (= *dcr-fails* 0)
    (host-write-string "ok")
    (host-newline))
  (if (= *dcr-fails* 0) 0 1))
