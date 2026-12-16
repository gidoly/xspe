;;;; presentwin.lisp - the raw present in an app's window: frames copied by the 2D engine into the window's own scanout buffers and shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not a ctest (no device here): built into an APK by bringup/presentapk.sh and run on the phone (src/isa/adreno/
;;;; README.md, "The raw present"). The whole present path of docs/android.md, "Raw GPU present", with no Vulkan:
;;;;   presentwin FRAMES LAYOUT FRAMES frames (0: 600); LAYOUT the buffers asked: 0 the model's, 1 linear (the
;;;;                            fallback a device with no UBWC takes), 2 UBWC
;;;; It opens the activity's window (android_sc), takes its three scanout buffers in the layout the model bakes
;;;; (+APR-SCANOUT-UBWC+: UBWC on the a610 and the a830), imports each into KGSL, fills a frame twice the window's
;;;; height in GPU memory, and each frame copies the window's height of it, one row further down, into the next
;;;; buffer: the copy waits on the GPU for the display's release fence of that buffer, the show takes the copy's
;;;; sync file as its acquire fence. The CPU waits for no fence of the display's; it waits for the copy before it
;;;; writes the next one into the one command buffer. "presentwin: N frames in T us" at the end, in the app's
;;;; kit.log, and each call's time on the calling thread (CLOCK_MONOTONIC around it), its median and 99th percentile
;;;; in ns: the KGSL submission, its sync file, the window's show (android_sc's transaction, and its wait for the
;;;; transaction before's OnComplete) and the wait for the copy (the model's :kgsl-calls, src/isa/adreno/wait.lisp).

(in-package :isa.adreno)

(defhost host-sleep-usec ((us u64)) nil (declare (ignore us)) nil)

(defvar *dev* (make-kmd))
(declaim (type kmd *dev*))
;; each scanout buffer's bo, layout, pitch, and the release fence the display gave back for it (-1 none)
(defvar *bo* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *layout* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pitch* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *release* (make-array 3 :element-type '(signed-byte 32) :initial-element -1))
;; each frame's time in each call, ns: the submission, its sync file, the show, the wait for the copy
(defconstant +pw-max+ 4096)
(defvar *ns* (make-array (* 4 +pw-max+) :element-type '(unsigned-byte 64) :initial-element 0))

(defun pw-fail (what)
  (host-write-string "presentwin: ")
  (host-write-string what)
  (host-newline)
  0)

(defun pw-window ()
  "the activity's window opened and its size known, 5 s at most -> its pixels (w | h << 16), or 0 and why"
  (if (/= (lib:host-win-open 0 0 0 lib:win-open-scanout) 0)
      (pw-fail "the window did not open")
      (let ((px 0))
        (declare (type (unsigned-byte 32) px))
        (dotimes (i 500)
          (lib:host-win-pump)
          (setq px (lib:host-win-get 0 lib:win-pixels))
          (when (and (/= (ldb (byte 16 0) px) 0) (/= (ldb (byte 16 16) px) 0)) (return))
          (host-sleep-usec 10000))
        (if (or (= (ldb (byte 16 0) px) 0) (= (ldb (byte 16 16) px) 0))
            (pw-fail "the activity gave no window in 5 s")
            px))))

(defun pw-buffers (k w h layout)
  "the window's three scanout buffers, W x H XB24, taken in LAYOUT (0 the model's, +APR-LINEAR+, +APR-UBWC+) and
   imported -> 1, or 0 and why"
  (declare (type kmd k) (type (unsigned-byte 32) w h layout))
  (let ((asked (if (or (= layout +apr-ubwc+) (and (= layout 0) (= +apr-scanout-ubwc+ 1)))
                   lib:win-mod-qcom-compressed lib:win-mod-linear)))
    (dotimes (i 3 1)
      (let ((fd (lib:host-win-scanout-get 0 i w h #x34324258 asked)))
        (declare (type (signed-byte 32) fd))
        (when (< fd 0) (return (pw-fail "the window gave no scanout buffer")))
        (let* ((mod (lib:host-win-scanout-info 0 i lib:win-scanout-modifier))
               (size (lib:host-win-scanout-info 0 i lib:win-scanout-size))
               (ubwc (= mod lib:win-mod-qcom-compressed))
               (stride (lib:host-win-scanout-info 0 i lib:win-scanout-stride))
               (need (if ubwc (ubwc-size w h 4) (* stride h))))
          (declare (type (unsigned-byte 64) mod size stride need))
          (host-write-string "presentwin: buffer ") (host-write-udec i)
          (host-write-string (if ubwc " UBWC, " " linear, ")) (host-write-udec size)
          (host-write-string " bytes, the layout needs ") (host-write-udec need) (host-newline)
          (when (< size need) (return (pw-fail "a scanout buffer is smaller than its layout")))
          (let ((bo (kmd-import-dmabuf k fd)))
            (declare (type (signed-byte 32) bo))
            (when (< bo 0) (return (pw-fail "a scanout buffer's import failed")))
            (setf (aref *bo* i) bo
                  (aref *layout* i) (if ubwc +apr-ubwc+ +apr-linear+)
                  (aref *pitch* i) (if ubwc (ubwc-pitch w 4) stride))))))))

(defun pw-fill (k w h src-pitch)
  "the frame in bo 1, 2H rows: red across, green down (period H), blue a 64-pixel checker"
  (declare (type kmd k) (type (unsigned-byte 32) w h src-pitch))
  (let ((m (aref (kmd-map k) 1)))
    (declare (type (unsigned-byte 32) m))
    (dotimes (y (* 2 h))
      (let ((g (floor (* 255 (mod y h)) h)))
        (dotimes (x w)
          (host-adreno-map-write32 m (+ (* y src-pitch) (* 4 x))
                                   (logior (floor (* 255 x) w) (ash g 8)
                                           (ash (if (= (logand (logxor (ash x -6) (ash y -6)) 1) 0) #x80 #xC0) 16)
                                           (ash 255 24))))))))

(defun pw-say-times (n)
  "each call's median and 99th percentile over N frames (each call's times sorted in place)"
  (declare (type (unsigned-byte 32) n))
  (dotimes (c 4)
    (let ((base (* c +pw-max+)))
      (declare (type (unsigned-byte 32) base))
      ;; insertion sort: a few thousand frames at most
      (loop for j from 1 below n
            do (let ((v (aref *ns* (+ base j))) (k j))
                 (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) k))
                 (loop while (and (> k 0) (> (aref *ns* (+ base k -1)) v))
                       do (setf (aref *ns* (+ base k)) (aref *ns* (+ base k -1)))
                          (setq k (- k 1)))
                 (setf (aref *ns* (+ base k)) v)))
      (host-write-string "presentwin: ")
      (cond ((= c 0) (host-write-string "IOCTL_KGSL_GPU_COMMAND"))
            ((= c 1) (host-write-string "IOCTL_KGSL_TIMESTAMP_EVENT"))
            ((= c 2) (host-write-string "win_scanout_show"))
            (t (host-write-string "IOCTL_KGSL_DEVICE_WAITTIMESTAMP_CTXTID")))
      (host-write-string " ns: median ") (host-write-udec (aref *ns* (+ base (floor n 2))))
      (host-write-string ", p99 ") (host-write-udec (aref *ns* (+ base (floor (* n 99) 100))))
      (host-newline))))

(define-entry main "main" ()
  (let* ((k *dev*) (frames (min +pw-max+ (if (= (arg-num 0) 0) 600 (arg-num 0)))) (px (pw-window))
         (w (ldb (byte 16 0) px)) (h (ldb (byte 16 16) px))
         ;; the frame's rows 64-byte aligned: an a6xx's source pitch counts 64 bytes
         (src-pitch (logand (+ (* w 4) 63) (lognot 63))))
    (declare (type (unsigned-byte 32) frames px w h src-pitch))
    (when (and (/= px 0) (= (kmd-open-kgsl k) 1) (= (kmd-check-chip k) 1) (= (kmd-context k) 1)
               (= (kmd-alloc k 16384) 0) (= (kmd-alloc k (* src-pitch h 2)) 1) (= (pw-buffers k w h (arg-num 1)) 1))
      (pw-fill k w h src-pitch)
      (host-write-string "presentwin: ") (host-write-udec w) (host-write-string "x") (host-write-udec h)
      (host-write-string ", ") (host-write-udec frames) (host-write-string " frames") (host-newline)
      (let ((scratch (+ (aref (kmd-iova k) 0) 16380)) (t0 (host-adreno-now-ns)) (shown 0))
        (declare (type (unsigned-byte 64) scratch t0) (type (unsigned-byte 32) shown))
        (dotimes (f frames)
          (let* ((i (mod f 3)) (bo (aref *bo* i)) (n (adreno-present-init k scratch))
                 (end (if (= n 0) 0
                          (adreno-present-copy k n scratch (+ (aref (kmd-iova k) 1) (* (mod f h) src-pitch)) src-pitch
                                               w h (aref (kmd-iova k) bo) (aref *pitch* i) (aref *layout* i)
                                               (ubwc-flag-pitch w 4) (ubwc-flag-size w h 4)))))
            (declare (type (unsigned-byte 32) i bo n end))
            (when (= end 0) (return (pw-fail "a frame's copy was not written")))
            (let ((drel (lib:host-win-scanout-release 0 i)))
              (declare (type (signed-byte 32) drel))
              (when (>= drel 0)
                (when (>= (aref *release* i) 0) (host-adreno-close (aref *release* i)))
                (setf (aref *release* i) drel)))
            (let ((a (host-adreno-now-ns)) (ok (kmd-submit-after k 0 end (aref *release* i))))
              (setf (aref *ns* f) (- (host-adreno-now-ns) a))
              (when (= ok 0) (return (pw-fail "a frame's copy was not submitted"))))
            (when (>= (aref *release* i) 0)
              (host-adreno-close (aref *release* i))
              (setf (aref *release* i) -1))
            ;; the display takes the copy's sync file; what it gives back frees the buffer shown before this one
            (let* ((a (host-adreno-now-ns)) (fence (kmd-fence-fd k)) (b (host-adreno-now-ns))
                   (rel (lib:host-win-scanout-show 0 i fence)) (before (mod (+ i 2) 3)))
              (declare (type (unsigned-byte 64) a b) (type (signed-byte 32) fence rel))
              (setf (aref *ns* (+ +pw-max+ f)) (- b a)
                    (aref *ns* (+ (* 2 +pw-max+) f)) (- (host-adreno-now-ns) b))
              (when (>= rel 0)
                (when (>= (aref *release* before) 0) (host-adreno-close (aref *release* before)))
                (setf (aref *release* before) rel)))
            (let ((a (host-adreno-now-ns)) (ok (kmd-wait k 2000)))
              (setf (aref *ns* (+ (* 3 +pw-max+) f)) (- (host-adreno-now-ns) a))
              (when (= ok 0) (return (pw-fail "a frame's copy did not retire in 2 s"))))
            (lib:host-win-pump)
            (setq shown (+ shown 1))))
        (host-write-string "presentwin: ") (host-write-udec shown) (host-write-string " frames in ")
        (host-write-udec (floor (- (host-adreno-now-ns) t0) 1000)) (host-write-string " us") (host-newline)
        (when (> shown 1) (pw-say-times shown)))
      (dotimes (i 3)
        (when (>= (aref *release* i) 0) (host-adreno-close (aref *release* i)))))
    (lib:host-win-close 0)))

#-ctil (main)
