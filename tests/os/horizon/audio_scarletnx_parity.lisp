;;;; Regression test for ScarletNX audio parity ports:
;;;;   1. audrdsp adaptive host-queue frame shortening (ard-queued-frame / ard-shorten)
;;;;   2. AArch32 OpenAudioRenderer (...EPvj) hook lookup
;;;;   3. IPC audout:u audout-append ignoring uninitialized +0x20 data offset
(in-package :os.horizon.service)

(defconstant +t-base+ #x06100000)

(kernel-reset)
(os.horizon.ipc:ipc-reset)
(os.horizon.nn:hook-install)
(os.horizon.kernel:vm-alloc-map +t-base+ #x2000)

;; 1. ard-queued-frame state machine (48 kHz, 240 samples/frame = 5 ms, 192 bytes/ms)
(ard-reset)
(let ((slot (ard-open 48000 240 2 1 4 2 0 0 0))
      (ms20 (* 20 192))
      (ms60 (* 60 192))
      (ms201 (* 201 192)))
  (let ((normal-sum 0))
    (dotimes (i 200)
      (setq normal-sum (+ normal-sum (ard-queued-frame slot ms20))))
    (format t "normal_sum=~D calm=~D over=~D~%"
            normal-sum (aref *ard-q-calm* slot) (aref *ard-q-over* slot)))
  (let ((u (ard-queued-frame slot 0)))
    (format t "underrun=~D calm=~D over=~D~%"
            u (aref *ard-q-calm* slot) (aref *ard-q-over* slot)))
  (ard-queued-reset slot)
  (let ((before-cut 0)
        (at-2000 0)
        (after-sum 0))
    (dotimes (i 1999)
      (setq before-cut (+ before-cut (ard-queued-frame slot ms60))))
    (setq at-2000 (ard-queued-frame slot ms60))
    (dotimes (i 20)
      (setq after-sum (+ after-sum (ard-queued-frame slot ms60))))
    (format t "before=~D at2000=~D after20=~D max_cut=~D~%"
            before-cut at-2000 after-sum (aref *ard-q-cut* slot)))
  (format t "drop201=~D dropped=~D~%"
          (ard-queued-frame slot ms201) (aref *ard-q-dropped* slot))

  ;; 2. ard-shorten linear interpolation (240 stereo frames -> 239)
  (dotimes (i 240)
    (setf (aref *ard-stereo* (+ (* slot 2048) (* i 2))) (* i 100)
          (aref *ard-stereo* (+ (* slot 2048) (* i 2) 1)) (- (* i 100))))
  (ard-shorten slot 240 239)
  (format t "shorten first=(~D ~D) mid=(~D ~D) last=(~D ~D)~%"
          (aref *ard-shorter* 0) (aref *ard-shorter* 1)
          (aref *ard-shorter* (* 119 2)) (aref *ard-shorter* (+ (* 119 2) 1))
          (aref *ard-shorter* (* 238 2)) (aref *ard-shorter* (+ (* 238 2) 1))))

;; 3. IPC audout-append ignores garbage +0x20 data offset
(let ((buf (+ +t-base+ #x0100))
      (pcm (+ +t-base+ #x0200))
      (doffs (list 1 2 #xFFFFFFFF #xCDCDCDCD))
      (s 0)
      (ok t))
  (setf (aref *ao-used* s) 1
        (aref *ao-channels* s) 2
        (aref *ao-started* s) 0
        (aref *ao-first* s) 0
        (aref *ao-nrel* s) 0
        (aref *ao-nqueued* s) 0
        (aref *ao-ev* s) event-max)
  (dotimes (i 4)
    (let ((doff (nth i doffs)))
      (ww64 buf 0)
      (ww64 (+ buf 8) pcm)
      (ww64 (+ buf 16) #x1000)
      (ww64 (+ buf 24) 960)
      (ww64 (+ buf 32) doff)
      (let ((rc (audout-append s (+ #x100 i) buf #x28)))
        (when (or (/= rc 0)
                  (/= (aref *ao-pcm* i) pcm)
                  (/= (aref *ao-frames* i) 240))
          (setq ok nil)))))
  (format t "audout_doff_ignored=~D~%" (if ok 1 0)))

;; 4. AArch32 OpenAudioRenderer (...EPvj) hook lookup
(let* ((s1 "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleERKNS0_22AudioRendererParameterEPvj")
       (s2 "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleEPNS_2os11SystemEventERKNS0_22AudioRendererParameterEPvj")
       (k1 (os.horizon.nn::hook-find (os.horizon.nn::hook-fnv s1) (length s1)))
       (k2 (os.horizon.nn::hook-find (os.horizon.nn::hook-fnv s2) (length s2))))
  (format t "a32_hooks_found=(~D ~D)~%" (if (>= k1 0) 1 0) (if (>= k2 0) 1 0)))
