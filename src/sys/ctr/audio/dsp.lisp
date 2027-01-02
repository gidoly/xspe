;;;; dsp.lisp - the DSP in high level: its firmware's audio pipeline run here, its pipes and power states, its mixers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; After ScarletNX's src/3ds/audio/dsp.c, mixers.c and internal.h
;;;; ([SCARLETNX]), ported from Azahar audio_core/hle/{hle,mixers,effects}.cpp
;;;; and shared_memory.h at a4b335e (Copyright 2016-2026 Citra Emulator
;;;; Project / Azahar Emulator Project, GPL-2.0-or-later) (unverified).
;;;;
;;;; No DSP firmware runs, and none is needed: LoadComponent is answered
;;;; (service/dsp.lisp) and the pipeline the firmware runs is here. Every audio
;;;; frame (160 samples at 32728 Hz: 160 x 4096 Teak cycles x 2, 1310720
;;;; ARM11 ticks) reads what the application wrote into the newer of the two
;;;; shared memory regions in DSP RAM (#x50000 and #x70000 past its start, the
;;;; newer by their frame counters), plays the 24 sources (source.lisp) into
;;;; three quadraphonic intermediate mixes, mixes those down into the frame,
;;;; writes the statuses and the frame into the other region and raises the
;;;; audio pipe's interrupt. The frame goes to the host (out.lisp).
;;;;
;;;; The DSP is a 16-bit machine: a 32-bit field it reads has its halves
;;;; swapped (DSP32); floats and the intermediate samples do not.
;;;;
;;;; The mixers: the first intermediate mix is the dry one, at the master
;;;; volume; the other two are aux buses, which the application may take
;;;; (written to the other region) and give back (read from this one) at
;;;; their return volumes, each through its delay effect, H(z) = a z^-N /
;;;; (1 - b z^-1 + a g z^-N), N = its frames x 160, at most 4 x 32728 samples,
;;;; kept here rather than in the application's work buffer. Reverb, the
;;;; limiter, the compressor and surround (played as stereo) are not
;;;; implemented, as in Azahar.
;;;;
;;;; The binary pipe carries the AAC decoder's requests: there is no AAC
;;;; decoder here, so its Init and Decode are answered with an error, said
;;;; once; Shutdown and the state commands are answered as Azahar answers them.
;;;;
;;;; Sleep keeps DSP RAM, the sources' state and the mixers' (not the delay
;;;; lines' samples, which go on) and wakeup gives them back, as the
;;;; application expects.

(in-package :sys.ctr.hle)

(defconstant +dsp-frame-ticks+ 1310720)
(defconstant +dsp-region0+ (+ +dspram-base+ #x50000))
(defconstant +dsp-region1+ (+ +dspram-base+ #x70000))
(defconstant +dsp-pipes+ 8)
(defconstant +dsp-pipe-bytes+ 1024)
(defconstant +dsp-max-delay+ 130912)                 ; 4 x 32728

;; the regions' structures (Azahar's SharedMemory)
(defconstant +dsp-status+ #x0800)
(defconstant +dsp-final+ #x0A80)
(defconstant +dsp-source-status+ #x0D00)
(defconstant +dsp-config+ #x2860)
(defconstant +dsp-intermediate+ #x2924)
(defconstant +dsp-source-config+ #x3D24)
(defconstant +dsp-coeffs+ #x4F24)
(defconstant +dsp-frame-counter+ #x7FFE)

(declaim (type u32 *dsp-state* *dsp-frames* *dsp-backup*) (type u64 *dsp-next*)
         (type (simple-array u8 (8192)) *dsp-pipe*) (type (simple-array u32 (8)) *dsp-pipe-n*)
         (type (simple-array s32 (1920)) *dsp-mixes* *dsp-imb*)
         (type (simple-array s16 (320)) *dsp-frame*))
(defparameter *dsp-state* 0)                    ; 0 off, 1 on, 2 sleeping
(defparameter *dsp-frames* 0)
(defparameter *dsp-backup* 0)                   ; DSP RAM across sleep (staging), 0 until a sleep
(defparameter *dsp-next* 0)                     ; the tick of the next frame, 0 while off
(defparameter *dsp-pipe* (make-array 8192 :element-type 'u8 :initial-element 0))
(defparameter *dsp-pipe-n* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *dsp-mixes* (make-array 1920 :element-type 's32 :initial-element 0))
(defparameter *dsp-imb* (make-array 1920 :element-type 's32 :initial-element 0))
(defparameter *dsp-frame* (make-array 320 :element-type 's16 :initial-element 0))

;; the mixers' state, two banks (0 now, 1 kept across sleep): the three volumes, the aux buses, the
;; output format, the delay effects' enable, samples, g a b, last outputs and place
(declaim (type (simple-array single-float (6)) *mx-volume*) (type (simple-array u8 (4)) *mx-aux* *dl-on*)
         (type (simple-array u16 (2)) *mx-format*) (type (simple-array u32 (4)) *dl-samples* *dl-pos*)
         (type (simple-array single-float (12)) *dl-gab*) (type (simple-array single-float (16)) *dl-last*)
         (type (simple-array single-float (1047296)) *dl-line*))
(defparameter *mx-volume* (make-array 6 :element-type 'single-float :initial-element 0.0))
(defparameter *mx-aux* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *mx-format* (make-array 2 :element-type 'u16 :initial-element 1))
(defparameter *dl-on* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *dl-samples* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *dl-pos* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *dl-gab* (make-array 12 :element-type 'single-float :initial-element 0.0))
(defparameter *dl-last* (make-array 16 :element-type 'single-float :initial-element 0.0))
(defparameter *dl-line* (make-array 1047296 :element-type 'single-float :initial-element 0.0)) ; 2 x 4 x max

(defun dsp-region (k) (declare (type u32 k)) (if (= k 0) +dsp-region0+ +dsp-region1+))

;;; ---- the mixers ------------------------------------------------------------------------------------------

(defun delay-reset (d)
  (declare (type u32 d))
  (setf (aref *dl-on* d) 0 (aref *dl-samples* d) 0 (aref *dl-pos* d) 0)
  (dotimes (k 3) (setf (aref *dl-gab* (+ (* 3 d) k)) 0.0))
  (dotimes (c 4) (setf (aref *dl-last* (+ (* 4 d) c)) 0.0))
  nil)

(defun mixers-reset ()
  (setf (aref *mx-volume* 0) 0.0 (aref *mx-volume* 1) 0.0 (aref *mx-volume* 2) 0.0
        (aref *mx-aux* 0) 0 (aref *mx-aux* 1) 0 (aref *mx-format* 0) 1)
  (delay-reset 0) (delay-reset 1)
  nil)

(defun mixers-bank (from to)
  (declare (type u32 from to))
  (dotimes (k 3) (setf (aref *mx-volume* (+ (* 3 to) k)) (aref *mx-volume* (+ (* 3 from) k))))
  (dotimes (k 2)
    (setf (aref *mx-aux* (+ (* 2 to) k)) (aref *mx-aux* (+ (* 2 from) k))
          (aref *dl-on* (+ (* 2 to) k)) (aref *dl-on* (+ (* 2 from) k))
          (aref *dl-samples* (+ (* 2 to) k)) (aref *dl-samples* (+ (* 2 from) k))
          (aref *dl-pos* (+ (* 2 to) k)) (aref *dl-pos* (+ (* 2 from) k))))
  (dotimes (k 6) (setf (aref *dl-gab* (+ (* 6 to) k)) (aref *dl-gab* (+ (* 6 from) k))))
  (dotimes (k 8) (setf (aref *dl-last* (+ (* 8 to) k)) (aref *dl-last* (+ (* 8 from) k))))
  (setf (aref *mx-format* to) (aref *mx-format* from))
  nil)

(defun delay-parse (d cfg)
  "delay effect D's configuration at CFG (20 bytes), its dirty half-word cleared"
  (declare (type u32 d cfg))
  (unless (= (rd16 cfg) 0)
    (let ((was (aref *dl-on* d)))
      (setf (aref *dl-on* d) (if (= (rd16 (+ cfg 2)) 0) 0 1))
      (wr16 cfg 0)
      (if (= (aref *dl-on* d) 0)
          (when (= was 1) (delay-reset d))
          (let ((samples (* (rd16 (+ cfg 12)) +dsp-samples+)))
            (declare (type u32 samples))
            ;; a delay of nothing would read the sample about to be written: bypassed
            (if (= samples 0)
                (delay-reset d)
                (let ((n (min samples +dsp-max-delay+)))
                  (declare (type u32 n))
                  (setf (aref *dl-gab* (* 3 d)) (/ (float (sext 16 (rd16 (+ cfg 14))) 1.0) 128.0)
                        (aref *dl-gab* (+ (* 3 d) 1)) (/ (float (sext 16 (rd16 (+ cfg 16))) 1.0) 128.0)
                        (aref *dl-gab* (+ (* 3 d) 2)) (/ (float (sext 16 (rd16 (+ cfg 18))) 1.0) 128.0))
                  (unless (= n (aref *dl-samples* d))
                    (setf (aref *dl-samples* d) n (aref *dl-pos* d) 0)
                    (dotimes (c 4) (setf (aref *dl-last* (+ (* 4 d) c)) 0.0))
                    (dotimes (k (* 4 n)) (setf (aref *dl-line* (+ (* d 4 +dsp-max-delay+) k)) 0.0)))))))))
  nil)

(defun delay-run (d m)
  "delay effect D over intermediate mix M of *DSP-IMB*: y[n] = b y[n-1] + a v[n-N], v[n] = x[n] - g y[n]"
  (declare (type u32 d m))
  (when (and (= (aref *dl-on* d) 1) (/= (aref *dl-samples* d) 0))
    (let ((ns (aref *dl-samples* d)) (g (aref *dl-gab* (* 3 d))) (a (aref *dl-gab* (+ (* 3 d) 1)))
          (b (aref *dl-gab* (+ (* 3 d) 2))))
      (declare (type u32 ns) (type single-float g a b))
      (dotimes (n +dsp-samples+)
        (let ((pos (mod (+ (aref *dl-pos* d) n) ns)))
          (declare (type u32 pos))
          (dotimes (c 4)
            (let* ((k (+ (* 640 m) (* 4 n) c)) (at (+ (* d 4 +dsp-max-delay+) (* c ns) pos))
                   (x (float (aref *dsp-imb* k) 1.0))
                   (y (+ (* b (aref *dl-last* (+ (* 4 d) c))) (* a (aref *dl-line* at)))))
              (declare (type u32 k at) (type single-float x y))
              (setf (aref *dl-line* at) (- x (* g y)) (aref *dl-last* (+ (* 4 d) c)) y (aref *dsp-imb* k) (to32 y))))))
      (setf (aref *dl-pos* d) (mod (+ (aref *dl-pos* d) +dsp-samples+) ns))))
  nil)

(defun mixers-parse (cfg)
  "the DSP configuration at CFG taken, its dirty word cleared"
  (declare (type u32 cfg))
  (let ((dirty (rd32 cfg)))
    (declare (type u32 dirty))
    (unless (= dirty 0)
      (dotimes (k 2)
        (when (logbitp (+ 8 k) dirty) (setf (aref *mx-aux* k) (if (= (rd16 (+ cfg #x28 (* 2 k))) 0) 0 1)))
        (when (logbitp (+ 24 k) dirty) (setf (aref *mx-volume* (1+ k)) (bits-f32 (rd32 (+ cfg 8 (* 4 k))))))
        (when (logbitp (+ 10 k) dirty) (delay-parse k (+ cfg #x2C (* 20 k)))))
      (when (logbitp 16 dirty) (setf (aref *mx-volume* 0) (bits-f32 (rd32 (+ cfg 4)))))
      (when (logbitp 26 dirty) (setf (aref *mx-format* 0) (rd16 (+ cfg #x16))))
      (wr32 cfg 0)))
  nil)

(defun mixers-run (read write)
  "the intermediate mixes (*DSP-MIXES*) through the aux buses (READ and WRITE the regions) and the delays,
   down into *DSP-FRAME*"
  (declare (type u32 read write))
  (mixers-parse (+ read +dsp-config+))
  (dotimes (k 640) (setf (aref *dsp-imb* k) (aref *dsp-mixes* k)))
  (dotimes (bus 2)
    (if (= (aref *mx-aux* bus) 1)
        ;; AuxReturn from the region read, AuxSend to the region written (channel-major)
        (dotimes (n +dsp-samples+)
          (dotimes (c 4)
            (let ((k (+ (* 640 (1+ bus)) (* 4 n) c)) (off (+ (* bus 2560) (* c 640) (* 4 n))))
              (declare (type u32 k off))
              (wr32 (+ write +dsp-intermediate+ off) (wrap 32 (aref *dsp-mixes* k)))
              (setf (aref *dsp-imb* k) (sext 32 (rd32 (+ read +dsp-intermediate+ off)))))))
        (dotimes (k 640) (setf (aref *dsp-imb* (+ (* 640 (1+ bus)) k)) (aref *dsp-mixes* (+ (* 640 (1+ bus)) k))))))
  (delay-run 0 1)
  (delay-run 1 2)
  (dotimes (k 320) (setf (aref *dsp-frame* k) 0))
  (let ((mono (if (= (aref *mx-format* 0) 0) 1 0)))
    (declare (type u32 mono))
    (dotimes (m 3)
      (let ((gain (aref *mx-volume* m)))
        (declare (type single-float gain))
        (dotimes (n +dsp-samples+)
          (let* ((k (+ (* 640 m) (* 4 n)))
                 (x0 (* gain (float (aref *dsp-imb* k) 1.0))) (x1 (* gain (float (aref *dsp-imb* (1+ k)) 1.0)))
                 (x2 (* gain (float (aref *dsp-imb* (+ k 2)) 1.0))) (x3 (* gain (float (aref *dsp-imb* (+ k 3)) 1.0)))
                 (l (if (= mono 1) (clamp16 (to32 (/ (+ x0 x1 x2 x3) 2.0))) (clamp16 (to32 (+ x0 x2)))))
                 (r (if (= mono 1) l (clamp16 (to32 (+ x1 x3))))))
            (declare (type u32 k) (type single-float x0 x1 x2 x3) (type s64 l r))
            (setf (aref *dsp-frame* (* 2 n)) (clamp16 (+ (aref *dsp-frame* (* 2 n)) l))
                  (aref *dsp-frame* (+ (* 2 n) 1)) (clamp16 (+ (aref *dsp-frame* (+ (* 2 n) 1)) r))))))))
  nil)

;;; ---- the pipes -------------------------------------------------------------------------------------------

(defun pipe-put8 (p b)
  (declare (type u32 p b))
  (let ((n (aref *dsp-pipe-n* p)))
    (when (< n +dsp-pipe-bytes+)
      (setf (aref *dsp-pipe* (+ (* p +dsp-pipe-bytes+) n)) (logand b #xFF) (aref *dsp-pipe-n* p) (1+ n))))
  nil)

(defun pipe-put16 (p v) (declare (type u32 p v)) (pipe-put8 p v) (pipe-put8 p (ash v -8)) nil)
(defun pipe-put32 (p v) (declare (type u32 p v)) (pipe-put16 p (logand v #xFFFF)) (pipe-put16 p (ash v -16)) nil)

(defun dsp-pipe-read (p ea size)
  "up to SIZE bytes of pipe P moved to EA -> how many"
  (declare (type u32 p ea size))
  (let* ((n (min size (aref *dsp-pipe-n* p))) (base (* p +dsp-pipe-bytes+)) (left (- (aref *dsp-pipe-n* p) n)))
    (declare (type u32 n base left))
    (dotimes (k n) (wr8 (+ ea k) (aref *dsp-pipe* (+ base k))))
    (dotimes (k left) (setf (aref *dsp-pipe* (+ base k)) (aref *dsp-pipe* (+ base n k))))
    (setf (aref *dsp-pipe-n* p) left)
    n))

(defun dsp-pipes-reset () (dotimes (p +dsp-pipes+) (setf (aref *dsp-pipe-n* p) 0)) nil)

(defmacro put-struct-addresses (&rest offsets)
  `(progn ,@(mapcar (lambda (off) `(pipe-put16 2 ,(+ #x8000 (ash off -1)))) offsets)))

(defun dsp-struct-addresses ()
  "the region's structures, as the DSP's word addresses, on the audio pipe: a count, then 15"
  (pipe-put16 2 15)
  (put-struct-addresses #x7FFE #x3D24 #x0D00 #x4F24 #x2860 #x0800 #x0A80 #x2924 #x0E20 #x0820
                        #x5224 #x5424 #x55A4 #x58A4 #x58B8)
  (dsp-interrupt 2)
  nil)

(defun dsp-ram-clear ()
  (let ((a +dspram-base+)) (dotimes (k (ash +dspram-size+ -2)) (wr32 (+ a (* 4 k)) 0)))
  nil)

(defun dsp-reset ()
  "the DSP as the application's Initialize finds it: not quite the hardware's, but clean every time"
  (dsp-ram-clear)
  (mixers-reset)
  (dotimes (i +dsp-sources+) (source-init i))
  (dsp-pipes-reset)
  nil)

(defun dsp-start ()
  (setq *dsp-state* 1)
  (when (= *dsp-next* 0) (setq *dsp-next* (+ *ticks* +dsp-frame-ticks+)))
  nil)

(defun dsp-sleep ()
  (when (= *dsp-backup* 0) (setq *dsp-backup* (stage-alloc +dspram-size+)))
  (unless (= *dsp-backup* 0)
    (dotimes (k (ash +dspram-size+ -2)) (wr32 (+ *dsp-backup* (* 4 k)) (rd32 (+ +dspram-base+ (* 4 k))))))
  (mixers-bank 0 1)
  (dsp-sources-sleep)
  nil)

(defun dsp-wakeup ()
  (unless (= *dsp-backup* 0)
    (dotimes (k (ash +dspram-size+ -2))
      (wr32 (+ +dspram-base+ (* 4 k)) (rd32 (+ *dsp-backup* (* 4 k))))
      (wr32 (+ *dsp-backup* (* 4 k)) 0)))
  (mixers-bank 1 0)
  (dsp-sources-wakeup)
  (dsp-pipes-reset)
  nil)

(defun dsp-binary (ea size)
  "a request of SIZE bytes at EA on the binary pipe: the AAC decoder's, 32 bytes (Azahar decoder.h): codec,
   command, result, six words; answered on the same pipe"
  (declare (type u32 ea size))
  (when (= size 32)                       ; another size gets no answer, as in Azahar
    (let ((codec (rd16 ea)) (cmd (rd16 (+ ea 2))) (done 0))
      (declare (type u32 codec cmd done))
      (when (= codec 1)
        (if (< cmd 2)
            (when (first-time-p #x10000041)
              (say 0 "ctr: dsp: the AAC decoder of the binary pipe is not described (none in the kit): refused"))
            (when (< cmd 5) (setq done 1))))
      (setf (aref *dsp-pipe-n* 3) 0)    ; one answer at a time
      (if (= done 1)
          (progn (pipe-put16 3 codec) (pipe-put16 3 cmd) (pipe-put32 3 0)
                 (dotimes (k 6) (pipe-put32 3 (rd32 (+ ea 8 (* 4 k))))))
          (progn (pipe-put16 3 codec) (pipe-put16 3 cmd) (pipe-put32 3 1)
                 (dotimes (k 6) (pipe-put32 3 0))))
      (dsp-interrupt 3)))
  nil)

(defun dsp-pipe-write (p ea size)
  "the application's bytes for pipe P -> 1 taken, 0 a pipe not described"
  (declare (type u32 p ea size))
  (cond ((= p 2)
         ;; the state changes; another length is an application error the DSP ignores
         (when (= size 4)
           (case (rd8 ea)
             (0 (dsp-reset) (dsp-struct-addresses) (dsp-start))
             (1 (setq *dsp-state* 0))
             (2 (dsp-wakeup) (dsp-struct-addresses) (dsp-start))
             (3 (dsp-sleep) (dsp-struct-addresses) (setq *dsp-state* 2))
             (t (setq *dsp-state* 0))))
         1)
        ((= p 3) (dsp-binary ea size) 1)
        (t 0)))

;;; ---- a frame ---------------------------------------------------------------------------------------------

(defun dsp-current-region ()
  "the region the application finished: the higher frame counter, unless it wrapped"
  (let ((c0 (rd16 (+ +dsp-region0+ +dsp-frame-counter+))) (c1 (rd16 (+ +dsp-region1+ +dsp-frame-counter+))))
    (declare (type u32 c0 c1))
    (cond ((and (= c0 #xFFFF) (/= c1 #xFFFE)) 1)
          ((and (= c1 #xFFFF) (/= c0 #xFFFE)) 0)
          ((> c0 c1) 0)
          (t 1))))

(defun dsp-tick ()
  "one audio frame -> 1 when the DSP was on and made one into *DSP-FRAME*"
  (if (/= *dsp-state* 1)
      0
      (let* ((cur (dsp-current-region)) (read (dsp-region cur)) (write (dsp-region (- 1 cur))))
        (declare (type u32 cur read write))
        (dotimes (k 1920) (setf (aref *dsp-mixes* k) 0))
        (dotimes (i +dsp-sources+)
          (source-parse i (+ read +dsp-source-config+ (* 192 i)) (+ read +dsp-coeffs+ (* 32 i)))
          (when (= (aref *s-enabled* i) 1) (source-frame i))
          (dotimes (mix 3) (source-mix i *dsp-mixes* mix))
          ;; the status: enabled, a new buffer, the sync count, the position, the buffer IDs
          (let ((st (+ write +dsp-source-status+ (* 12 i))))
            (wr8 st (aref *s-enabled* i)) (wr8 (1+ st) (aref *s-update* i)) (wr16 (+ st 2) (aref *s-sync* i))
            (wr32 (+ st 4) (dsp32 (aref *s-sample-no* i))) (wr16 (+ st 8) (aref *s-cur-id* i))
            (wr16 (+ st 10) (aref *s-last-id* i)))
          (setf (aref *s-update* i) 0))
        (mixers-run read write)
        (wr32 (+ write +dsp-status+) 0)
        (dotimes (k 320) (wr16 (+ write +dsp-final+ (* 2 k)) (wrap 16 (aref *dsp-frame* k))))
        (setq *dsp-frames* (+ *dsp-frames* 1))
        (dsp-interrupt 2)
        1)))

;;; ---- hardware DSP hooks (HLE defaults; audio/dsp_mle.lisp overrides in XSPE_MODE=mle) ----------------

(declaim (notinline dsp-hw-active-p dsp-hw-reset dsp-hw-load-component dsp-hw-unload-component
                    dsp-hw-set-semaphore dsp-hw-set-semaphore-mask dsp-hw-recv-data
                    dsp-hw-recv-data-ready-p dsp-hw-send-data dsp-hw-send-data-empty-p
                    dsp-hw-get-semaphore dsp-hw-step))

(defun dsp-hw-active-p () 0)
(defun dsp-hw-reset () nil)
(defun dsp-hw-load-component (ea size prog-mask data-mask)
  (declare (type u32 ea size prog-mask data-mask) (ignore ea size prog-mask data-mask))
  1)
(defun dsp-hw-unload-component () nil)
(defun dsp-hw-set-semaphore (val) (declare (type u32 val) (ignore val)) nil)
(defun dsp-hw-set-semaphore-mask (mask) (declare (type u32 mask) (ignore mask)) nil)
(defun dsp-hw-recv-data (reg)
  (declare (type u32 reg) (ignore reg))
  (if (= *dsp-state* 1) 0 1))
(defun dsp-hw-recv-data-ready-p (reg) (declare (type u32 reg) (ignore reg)) 1)
(defun dsp-hw-send-data (reg val)
  (declare (type u32 reg val) (ignore reg val))
  nil)
(defun dsp-hw-send-data-empty-p (reg) (declare (type u32 reg) (ignore reg)) 1)
(defun dsp-hw-get-semaphore () 0)
(defun dsp-hw-step (steps) (declare (type u32 steps) (ignore steps)) nil)
