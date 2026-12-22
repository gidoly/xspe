;;;; csnd.lisp - csnd:SND: the command lists that drive the CSND hardware, its fades, its frames.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; After ScarletNX's src/3ds/services/csnd.c ([SCARLETNX]), ported from
;;;; Azahar's core/hle/service/csnd/csnd_snd.cpp at 6e42de8 (Copyright
;;;; 2014-2026 Citra Emulator Project / Azahar Emulator Project,
;;;; GPL-2.0-or-later) (unverified).
;;;;
;;;; Each session (up to four) gets its shared memory and a mutex at
;;;; Initialize; the command lists the application writes there (32 bytes a
;;;; command: the next one's offset, its ID, a finished byte, six words) drive
;;;; the hardware (audio/csnd.lisp): channels configured, started, paused and
;;;; stopped, with Azahar's volume fades (40 steps, four a 1.666 ms tick)
;;;; before a pause or a stop, and the state the application reads written
;;;; back. While a session is initialized or a channel plays, the hardware
;;;; renders a frame each DSP frame's time (1310720 ticks), a command landing
;;;; at the sample it comes at, and the frame goes out mixed with the DSP's
;;;; (audio/out.lisp). The shared memory is written where the application has
;;;; mapped it; before that, nothing is.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::csnd" :services ("csnd:SND") :commands ())

(defconstant +csnd-invalid-state+ #xC8A0B7FF)
(defconstant +csnd-already+ #xE0A0183B)
(defconstant +csnd-invalid-address+ #xE0E3FFF6)

;; the clients: the session, the mutex and the block (objects), the channels and capture units it has,
;; its states' offsets (master, channels, captures, direct sound)
(define-csnd-table u32 4 *ck-session* *ck-mutex* *ck-shared* *ck-channels* *ck-captures* *ck-master*
                   *ck-chstate* *ck-capstate* *ck-direct*)
;; the channels' volumes: now, the fade's target and step, the one asked for (left, right)
(define-csnd-table s32 64 *cv-current* *cv-target* *cv-step* *cv-requested*)
(define-csnd-table u8 2 *cap-in-use*)
(declaim (type u32 *cs-clients* *cs-started* *cs-fading* *cs-stop* *cs-pause* *cs-fade-step* *cs-frame-n*)
         (type u64 *cs-next-frame* *cs-frame-start* *cs-next-fade*) (type (simple-array s16 (320)) *cs-frame*))
(defparameter *cs-clients* 0)                  ; initialized
(defparameter *cs-started* 0)
(defparameter *cs-fading* 0)
(defparameter *cs-stop* 0)
(defparameter *cs-pause* 0)
(defparameter *cs-fade-step* 0)
(defparameter *cs-frame-n* 0)                  ; the frame's samples rendered
(defparameter *cs-next-frame* 0)
(defparameter *cs-frame-start* 0)
(defparameter *cs-next-fade* 0)
(defparameter *cs-frame* (make-array 320 :element-type 's16 :initial-element 0))

(defun csnd-reset ()
  (csnd-hw-reset)
  (dotimes (k 4)
    (setf (aref *ck-session* k) 0 (aref *ck-mutex* k) 0 (aref *ck-shared* k) 0 (aref *ck-channels* k) 0
          (aref *ck-captures* k) 0))
  (dotimes (k 64) (setf (aref *cv-current* k) 0 (aref *cv-target* k) 0 (aref *cv-step* k) 0 (aref *cv-requested* k) 0))
  (setf (aref *cap-in-use* 0) 0 (aref *cap-in-use* 1) 0)
  (setq *cs-clients* 0 *cs-started* 0 *cs-fading* 0 *cs-stop* 0 *cs-pause* 0 *cs-fade-step* 0 *cs-frame-n* 0
        *cs-next-frame* 0 *cs-frame-start* 0 *cs-next-fade* 0)
  nil)

;;; ---- clients and their shared memory -------------------------------------------------------------------

(defun csnd-client ()
  "the requesting session's client, claimed at its first command -> 0-3, 4 when all are taken"
  (let ((k 4) (free 4))
    (declare (type u32 k free))
    (dotimes (i 4)
      (cond ((= (aref *ck-session* i) *ipc-obj*) (setq k i))
            ((and (= (aref *ck-session* i) 0) (= free 4)) (setq free i))))
    (when (and (= k 4) (/= free 4)) (setf (aref *ck-session* free) *ipc-obj*) (setq k free))
    k))

(defun csnd-uninit (k)
  "client K's block and mutex let go"
  (declare (type u32 k))
  (unless (= (aref *ck-mutex* k) 0)
    (setq *cs-clients* (- *cs-clients* 1))
    (obj-unref (aref *ck-mutex* k))
    (obj-unref (aref *ck-shared* k)))
  (setf (aref *ck-mutex* k) 0 (aref *ck-shared* k) 0)
  nil)

(defun csnd-gone (o)
  "session O closed: its client goes (Azahar's ClientDisconnected)"
  (declare (type u32 o))
  (dotimes (k 4)
    (when (= (aref *ck-session* k) o)
      (csnd-uninit k)
      (dotimes (u 2) (when (logbitp u (aref *ck-captures* k)) (setf (aref *cap-in-use* u) 0)))
      (setf (aref *ck-session* k) 0 (aref *ck-channels* k) 0 (aref *ck-captures* k) 0)))
  nil)

(defun shared-va (k off n)
  "where the application sees N bytes at OFF of client K's block, 0 past its end or before it is mapped"
  (declare (type u32 k off n))
  (let ((o (aref *ck-shared* k)))
    (if (or (= o 0) (> off (ob o)) (< (- (ob o) off) n)) 0 (ctr-paddr->vaddr (+ (oc o) off)))))

(defun shared-w32 (k off v)
  (declare (type u32 k off v))
  (let ((a (shared-va k off 4))) (unless (= a 0) (wr32 a v)))
  nil)

(defun shared-w8 (k off v)
  (declare (type u32 k off v))
  (let ((a (shared-va k off 1))) (unless (= a 0) (wr8 a v)))
  nil)

;;; ---- the frame the hardware renders, and the fades -------------------------------------------------------

(defun csnd-catch-up ()
  "the frame rendered up to now, so a command lands at the sample it comes at"
  (unless (= *cs-next-frame* 0)
    (let ((n (min +dsp-samples+ (floor (- *ticks* (min *ticks* *cs-frame-start*)) 8192))))
      (declare (type u32 n))
      (when (> n *cs-frame-n*)
        (csnd-render *cs-frame* *cs-frame-n* (- n *cs-frame-n*))
        (setq *cs-frame-n* n))))
  nil)

(defun csnd-start-ticking ()
  (when (= *cs-next-frame* 0)
    (setq *cs-frame-n* 0 *cs-frame-start* *ticks* *cs-next-frame* (+ *ticks* +dsp-frame-ticks+)))
  nil)

(defun csnd-frame-tick (due now)
  "the rest of the frame rendered and sent; the next one while a client is initialized or a channel plays"
  (declare (type u64 due now))
  (when (< *cs-frame-n* +dsp-samples+) (csnd-render *cs-frame* *cs-frame-n* (- +dsp-samples+ *cs-frame-n*)))
  (audio-csnd-frame *cs-frame*)
  (setq *cs-frame-n* 0)
  (if (and (= *cs-clients* 0) (= (csnd-busy) 0))
      (setq *cs-next-frame* 0)
      (setq *cs-frame-start* (if (< (+ due +dsp-frame-ticks+) now) now due)
            *cs-next-frame* (+ *cs-frame-start* +dsp-frame-ticks+)))
  nil)

(defun ch-running (c)
  (declare (type u32 c))
  (if (= (logand (aref *ch-cnt* c) (logior +csnd-enable+ +csnd-run+)) (logior +csnd-enable+ +csnd-run+)) 1 0))

(defun write-current-volume (c)
  (declare (type u32 c))
  (csnd-set-volume c (aref *cv-current* (* 2 c)) (aref *cv-current* (+ (* 2 c) 1)))
  nil)

(defun start-fade ()
  (when (= *cs-next-fade* 0) (setq *cs-fade-step* 0 *cs-next-fade* (max 1 *ticks*)))
  nil)

(defun set-target-volume (c l r fade)
  (declare (type u32 c l r fade))
  (dotimes (side 2)
    (let ((k (+ (* 2 c) side)) (tg (if (= side 0) l r)))
      (declare (type u32 k) (type s32 tg))
      (setf (aref *cv-step* k) (truncate (- tg (aref *cv-current* k)) 40) (aref *cv-target* k) tg)
      (when (= (aref *cv-step* k) 0) (setf (aref *cv-current* k) tg))))
  (setq *cs-fading* (logior *cs-fading* (ash 1 c)))
  (when (= fade 1) (start-fade))
  nil)

(defun set-requested-volume (c l r fade)
  (declare (type u32 c l r fade))
  (setf (aref *cv-requested* (* 2 c)) l (aref *cv-requested* (+ (* 2 c) 1)) r)
  (set-target-volume c l r fade)
  nil)

(defun stop-channel (c)
  (declare (type u32 c))
  (csnd-set-cnt c (logand (aref *ch-cnt* c)
                          (lognot (logior +csnd-enable+ +csnd-run+ +csnd-interpolate+ +csnd-hold+)) #xFFFF))
  nil)

(defun csnd-fade (due now)
  "one step of each fading channel's volume; at a tick's last step, a channel at its target stops or pauses
   if that waited for the fade"
  (declare (type u64 due now))
  (let ((work (logand (logior *cs-fading* *cs-stop* *cs-pause*) *cs-started*)) (step *cs-fade-step*))
    (declare (type u32 work step))
    (if (= work 0)
        (setq *cs-next-fade* 0)
        (let ((fading-now (logand *cs-fading* *cs-started*)))
          (declare (type u32 fading-now))
          (csnd-catch-up)
          (dotimes (c +csnd-channels+)
            (when (logbitp c fading-now)
              (dotimes (side 2)
                (let ((k (+ (* 2 c) side)))
                  (unless (= (aref *cv-current* k) (aref *cv-target* k))
                    (setf (aref *cv-current* k) (max 0 (min #x8000 (+ (aref *cv-current* k) (aref *cv-step* k))))))))))
          (when (= step 3)
            (dotimes (c +csnd-channels+)
              (when (logbitp c work)
                (let ((reached 1))
                  (declare (type u32 reached))
                  (dotimes (side 2)
                    (let ((k (+ (* 2 c) side)))
                      (if (if (> (aref *cv-step* k) 0)
                              (>= (aref *cv-current* k) (aref *cv-target* k))
                              (<= (aref *cv-current* k) (aref *cv-target* k)))
                          (setf (aref *cv-current* k) (aref *cv-target* k))
                          (setq reached 0))))
                  (when (= reached 1)
                    (setq *cs-fading* (logand *cs-fading* (lognot (ash 1 c))))
                    (when (logbitp c *cs-stop*)
                      (stop-channel c)
                      (setq *cs-stop* (logand *cs-stop* (lognot (ash 1 c))) *cs-started* (logand *cs-started* (lognot (ash 1 c)))))
                    (when (logbitp c *cs-pause*)
                      (csnd-set-cnt c (logand (aref *ch-cnt* c) (lognot +csnd-run+) #xFFFF))
                      (setq *cs-pause* (logand *cs-pause* (lognot (ash 1 c)))
                            *cs-started* (logand *cs-started* (lognot (ash 1 c))))))))))
          (dotimes (c +csnd-channels+) (when (logbitp c fading-now) (write-current-volume c)))
          (if (= (logand (logior *cs-fading* *cs-stop* *cs-pause*) *cs-started*) 0)
              (setq *cs-next-fade* 0)
              (let ((wait (if (< step 3) (ns-ticks 200000) (ns-ticks (- 1666000 600000)))))
                (declare (type u64 wait))
                (setq *cs-fade-step* (if (< step 3) (+ step 1) 0)
                      *cs-next-fade* (+ (if (> (+ due wait) now) due now) wait)))))))
  nil)

(defun csnd-due (now)
  "the fades and the frame due by tick NOW"
  (declare (type u64 now))
  (when (and (/= *cs-next-fade* 0) (>= now *cs-next-fade*)) (csnd-fade *cs-next-fade* now))
  (when (and (/= *cs-next-frame* 0) (>= now *cs-next-frame*)) (csnd-frame-tick *cs-next-frame* now))
  nil)

(defun csnd-next-event ()
  (let ((at #xFFFFFFFFFFFFFFFF))
    (declare (type u64 at))
    (unless (= *cs-next-frame* 0) (setq at *cs-next-frame*))
    (unless (= *cs-next-fade* 0) (setq at (min at *cs-next-fade*)))
    at))

;;; ---- the commands a list holds -------------------------------------------------------------------------

(defun set-play-state-raw (c play)
  (declare (type u32 c play))
  (cond ((= play 1) (csnd-set-cnt c (logior (aref *ch-cnt* c) +csnd-enable+)))
        ((= (ch-running c) 1) (setq *cs-stop* (logior *cs-stop* (ash 1 c))) (set-target-volume c 0 0 1))
        (t (stop-channel c)
           (setf (aref *cv-current* (* 2 c)) 0 (aref *cv-current* (+ (* 2 c) 1)) 0)
           (setq *cs-started* (logand *cs-started* (lognot (ash 1 c))))))
  nil)

(defun set-play-state (c play)
  (declare (type u32 c play))
  (cond ((= play 1)
         (setq *cs-started* (logior *cs-started* (ash 1 c)))
         (setf (aref *cv-current* (* 2 c)) (aref *cv-requested* (* 2 c))
               (aref *cv-current* (+ (* 2 c) 1)) (aref *cv-requested* (+ (* 2 c) 1)))
         (write-current-volume c)
         (csnd-set-cnt c (logior (aref *ch-cnt* c) +csnd-enable+ +csnd-run+)))
        ((= (ch-running c) 1) (setq *cs-pause* (logior *cs-pause* (ash 1 c))) (set-target-volume c 0 0 1))
        (t (csnd-set-cnt c (logand (aref *ch-cnt* c) (lognot +csnd-run+) #xFFFF))
           (setf (aref *cv-current* (* 2 c)) 0 (aref *cv-current* (+ (* 2 c) 1)) 0)
           (setq *cs-started* (logand *cs-started* (lognot (ash 1 c))))))
  nil)

(defun channel-place (k c)
  "channel C's place among client K's channels, whose states follow each other"
  (declare (type u32 k c))
  (logcount (logand (aref *ck-channels* k) (- (ash 1 c) 1))))

(defun csnd-update-state (k)
  "the state client K reads: the masks applied, its channels' (active, ADPCM predictor and index), its
   capture units'"
  (declare (type u32 k))
  (shared-w32 k (aref *ck-master* k) (logand *csnd-channel-mask* (aref *ck-channels* k)))
  (shared-w32 k (+ (aref *ck-master* k) 4) (logand *csnd-capture-mask* (aref *ck-captures* k)))
  (let ((index 0))
    (declare (type u32 index))
    (dotimes (c +csnd-channels+)
      (when (logbitp c (aref *ck-channels* k))
        (let ((adpcm (csnd-adpcm-state c)) (off (+ (aref *ck-chstate* k) (* index 12))))
          (declare (type u32 adpcm off))
          (shared-w8 k off (ch-running c))
          (shared-w8 k (+ off 4) (logand adpcm #xFF))
          (shared-w8 k (+ off 5) (logand (ash adpcm -8) #xFF))
          (shared-w8 k (+ off 6) (logand (ash adpcm -16) #x7F))
          (shared-w32 k (+ off 8) 0)
          (setq index (+ index 1))))))
  (dotimes (u 2)
    (when (logbitp u (aref *ck-captures* k))
      (shared-w8 k (+ (aref *ck-capstate* k) (* u 8)) 0)
      (shared-w32 k (+ (aref *ck-capstate* k) (* u 8) 4) 0)))
  nil)

(defun set-cnt-bits (c mask bits)
  (declare (type u32 c mask bits))
  (csnd-set-cnt c (logior (logand (aref *ch-cnt* c) (lognot mask) #xFFFF) bits))
  nil)

(defun set-cap-bits (u mask bits)
  (declare (type u32 u mask bits))
  (setf (aref *cap-cnt* u) (logior (logand (aref *cap-cnt* u) (lognot mask) #xFFFF) bits))
  nil)

(defun csnd-execute (k ea)
  "the command at EA for client K"
  (declare (type u32 k ea))
  (let* ((id (rd16 (+ ea 2))) (p0 (rd32 (+ ea 8))) (v (rd32 (+ ea 12))) (p2 (rd32 (+ ea 16)))
         (c (logand p0 #x1F)) (busy (if (= (logand (aref *ch-cnt* c) +csnd-enable+) 0) 0 1)))
    (declare (type u32 id p0 v p2 c busy))
    (unless (or (and (< id #x100) (not (logbitp c (aref *ck-channels* k))))
                (and (>= id #x100) (< id #x200) (>= c 2)))
      (case id
        (#x000 (set-play-state-raw c (if (= v 0) 0 1)))
        (#x001 (set-play-state c (if (= v 0) 0 1)))
        (#x002 (when (= busy 0) (set-cnt-bits c #x3000 (logand (ash (logand v #xFF) 12) #xFFFF))))
        (#x003 (setf (aref *ch-loop* c) v (aref *ch-size* c) (logand p2 #x7FFFFFF)))
        (#x004 (when (= busy 0) (set-cnt-bits c #xC00 (logand (ash (logand v #xFF) 10) #xFFFF))))
        (#x005 (set-cnt-bits c +csnd-hold+ (if (= v 0) 0 +csnd-hold+)))
        (#x006 (when (= busy 0) (set-cnt-bits c +csnd-interpolate+ (if (= v 0) 0 +csnd-interpolate+))))
        (#x008 (setf (aref *ch-timer* c) (logand (- #x10000 v) #xFFFF)))
        (#x009 (set-requested-volume c (logand v #xFFFF) (ash v -16) 1)
               (csnd-set-capture-volume c (logand p2 #xFFFF) (ash p2 -16)))
        (#x00A (setf (aref *ch-start* c) v (aref *ch-size* c) (logand p2 #x7FFFFFF))
               (shared-w32 k (+ (aref *ck-chstate* k) (* 12 (channel-place k c)) 8) 0))
        (#x00B (setf (aref *ch-adpcm* c) (logior (logand v #xFFFF) (ash (logand p2 #xFF) 16)) (aref *ch-loop-adpcm* c) 0))
        (#x00C (setf (aref *ch-loop-adpcm* c) (logior (logand v #xFFFF) (ash (logand p2 #xFF) 16) +csnd-loop-reload+)))
        (#x00D (setf (aref *ch-loop-adpcm* c)
                     (logior (logand (aref *ch-loop-adpcm* c) (lognot +csnd-loop-reload+)) (if (= v 0) 0 +csnd-loop-reload+))))
        (#x00E
         ;; p0: the channel 0-4, interpolation 6, the loop 10-11, the format 12-13, play 14, the timer 16-31
         (let ((fmt (logand (ash p0 -12) 3)))
           (declare (type u32 fmt))
           (csnd-set-cnt c 0)
           (setf (aref *ch-timer* c) (logand (- #x10000 (ash p0 -16)) #xFFFF))
           (csnd-set-volume c 0 0)
           (csnd-set-capture-volume c (logand p2 #xFFFF) (ash p2 -16))
           (setf (aref *ch-loop* c) (rd32 (+ ea 24)) (aref *ch-size* c) (logand (rd32 (+ ea 28)) #x7FFFFFF)
                 (aref *ch-start* c) (rd32 (+ ea 20)))
           (unless (= fmt 2) (setf (aref *ch-adpcm* c) 0 (aref *ch-loop-adpcm* c) 0))
           (csnd-set-cnt c (logior (ash fmt 12) (ash (logand (ash p0 -10) 3) 10) (if (logbitp 6 p0) +csnd-interpolate+ 0)))
           (set-requested-volume c (logand v #xFFFF) (ash v -16) 0)
           (set-play-state c (logand (ash p0 -14) 1))
           (shared-w32 k (+ (aref *ck-chstate* k) (* 12 (channel-place k c)) 8) 0)))
        (#x100 (set-cap-bits c #x8000 (if (= v 0) 0 #x8000)))
        (#x101 (set-cap-bits c 1 (logand v #xFF)))
        (#x102 (set-cap-bits c 2 (logand (ash (logand v #xFF) 1) #xFFFF)))
        (#x103 (set-cap-bits c 4 (if (= v 0) 0 4)))
        (#x104 (setf (aref *cap-timer* c) (logand (- #x10000 v) #xFFFF)))
        (#x105 (setf (aref *cap-address* c) v (aref *cap-size* c) p2)
               (shared-w32 k (+ (aref *ck-capstate* k) (* c 8) 4) 0))
        (#x106 (setf (aref *cap-timer* c) (logand (- #x10000 (ash v -16)) #xFFFF) (aref *cap-address* c) p2
                     (aref *cap-size* c) (rd32 (+ ea 20)) (aref *cap-cnt* c) (logand v #x8007))
               (shared-w32 k (+ (aref *ck-capstate* k) (* c 8) 4) 0))
        (#x200 (setq *csnd-channel-mask* (aref *ck-channels* k) *csnd-capture-mask* (aref *ck-captures* k)))
        (#x300 (csnd-update-state k))
        (t nil))))                              ; PSG, noise and unknown commands: nothing, as in Azahar
  nil)

;;; ---- the service -----------------------------------------------------------------------------------------

;; Initialize(size, the master, channel, capture and direct sound states' offsets) -> the mutex and the
;; shared memory, copied
(defctr-raw-command "xspe::ctr::csnd" #x1 (1 3)
  (let ((k (csnd-client)))
    (declare (type u32 k))
    (cond ((= k 4) +csnd-invalid-state+)
          ((/= (aref *ck-mutex* k) 0) +csnd-already+)
          (t (let ((m (obj-new +o-mutex+)) (b (block-sys (if (= (in 1) 0) #x1000 (in 1)))))
               (declare (type u32 m b))
               (if (or (= m 0) (= b 0))
                   +r-out-of-memory+
                   (progn
                     (obj-ref m) (obj-ref b)
                     (setf (aref *ck-mutex* k) m (aref *ck-shared* k) b (aref *ck-master* k) (in 2)
                           (aref *ck-chstate* k) (in 3) (aref *ck-capstate* k) (in 4) (aref *ck-direct* k) (in 5))
                     (setq *cs-clients* (+ *cs-clients* 1))
                     (csnd-start-ticking)
                     (out 2 #x4000000) (out 3 (copy-handle m)) (out 4 (copy-handle b))
                     +ok+)))))))

;; Shutdown
(defctr-raw-command "xspe::ctr::csnd" #x2 (1 0)
  (let ((k (csnd-client))) (unless (= k 4) (csnd-uninit k)))
  +ok+)

;; ExecuteCommands (#x3) and ExecuteType1Commands (#x4): the list to #xFFFF, at most as many as the block
;; holds; the first one's finished byte set
(defun csnd-exec-list ()
  (let ((k (csnd-client)) (first (in 1)))
    (declare (type u32 k first))
    (if (or (= k 4) (= (aref *ck-shared* k) 0))
        +csnd-invalid-state+
        (let ((size (ob (aref *ck-shared* k))) (off first) (done 0))
          (declare (type u32 size off done))
          (csnd-catch-up)
          (loop while (and (/= off #xFFFF) (<= (+ off 32) size) (< done (floor size 32)))
                do (let ((ea (shared-va k off 32)))
                     (declare (type u32 ea))
                     (if (= ea 0)
                         (setq off #xFFFF)
                         (progn (csnd-execute k ea) (setq done (+ done 1) off (rd16 ea))))))
          (when (<= (+ first 32) size) (shared-w8 k (+ first 4) 1))
          +ok+))))

(defctr-raw-command "xspe::ctr::csnd" #x3 (1 0) (csnd-exec-list))
(defctr-raw-command "xspe::ctr::csnd" #x4 (1 0) (csnd-exec-list))

;; AcquireSoundChannels -> the channels a client may use, 8 to 31; ReleaseSoundChannels
(defctr-raw-command "xspe::ctr::csnd" #x5 (2 0)
  (let ((k (csnd-client)))
    (if (= k 4) +csnd-invalid-state+ (progn (setf (aref *ck-channels* k) #xFFFFFF00) (out 2 #xFFFFFF00) +ok+))))
(defctr-raw-command "xspe::ctr::csnd" #x6 (1 0)
  (let ((k (csnd-client))) (unless (= k 4) (setf (aref *ck-channels* k) 0)))
  +ok+)

;; AcquireCapUnit -> the first free unit, its state zeroed; ReleaseCapUnit(unit)
(defctr-raw-command "xspe::ctr::csnd" #x7 (2 0)
  (let ((k (csnd-client)) (u (if (= (aref *cap-in-use* 0) 0) 0 (if (= (aref *cap-in-use* 1) 0) 1 2))))
    (declare (type u32 k u))
    (if (or (= k 4) (= u 2))
        +csnd-invalid-state+
        (progn
          (setf (aref *cap-in-use* u) 1 (aref *ck-captures* k) (logior (aref *ck-captures* k) (ash 1 u)))
          (shared-w8 k (+ (aref *ck-capstate* k) (* u 8)) 0)
          (shared-w32 k (+ (aref *ck-capstate* k) (* u 8) 4) 0)
          (out 2 u)
          +ok+))))
(defctr-raw-command "xspe::ctr::csnd" #x8 (1 0)
  (let ((k (csnd-client)) (u (in 1)))
    (declare (type u32 k u))
    (if (or (= k 4) (>= u 2) (not (logbitp u (aref *ck-captures* k))))
        +csnd-invalid-state+
        (progn (setf (aref *ck-captures* k) (logand (aref *ck-captures* k) (lognot (ash 1 u))) (aref *cap-in-use* u) 0)
               +ok+))))

;; FlushDataCache, StoreDataCache, InvalidateDataCache(address, size, process): within the linear heap or
;; FCRAM's mirror
(defun csnd-cache-range ()
  (let* ((a (in 1)) (e (+ a (in 2))))
    (declare (type u64 a e))
    (if (or (and (<= #x14000000 a) (<= a #x1C000000) (<= #x14000000 e) (<= e #x1C000000))
            (and (<= #x30000000 a) (<= a #x40000000) (<= #x30000000 e) (<= e #x40000000)))
        +ok+
        +csnd-invalid-address+)))
(defctr-raw-command "xspe::ctr::csnd" #x9 (1 0) (csnd-cache-range))
(defctr-raw-command "xspe::ctr::csnd" #xA (1 0) (csnd-cache-range))
(defctr-raw-command "xspe::ctr::csnd" #xB (1 0) (csnd-cache-range))

;; Reset: every channel stopped at volume 0, no fade or stop left
(defctr-raw-command "xspe::ctr::csnd" #xC (1 0)
  (csnd-catch-up)
  (dotimes (c +csnd-channels+)
    (stop-channel c)
    (setf (aref *cv-current* (* 2 c)) 0 (aref *cv-current* (+ (* 2 c) 1)) 0)
    (write-current-volume c))
  (setq *cs-started* 0 *cs-fading* 0 *cs-stop* 0 *cs-pause* 0)
  +ok+)
