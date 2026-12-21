;; audout:u, audout:a, audout:d and aud:u's IAudioOutManager / IAudioOut (src/os/horizon/service/audio.lisp)
;; through sm: device enumeration, opening, channel clamping, 32-slot pool limit and cleanup, buffer
;; enqueue/release/flush, played sample count, volume, and WaitSynchronization wakeup via os-next-deadline.
(in-package :os.horizon.ipc)

(boot)

(defun close-h (h)
  "svcCloseHandle H on thread 0"
  (let ((cpu (aref *k-cpu* 0)))
    (setf (aref (a64-x cpu) 0) h)
    (os.horizon.kernel::svc-close-handle cpu)
    (aref (a64-x cpu) 0)))

(defun ao-open (mgr name rate ch &key (cmd 1) (use-xc nil))
  "OpenAudioOut (CMD 1) or OpenAudioOutAuto (CMD 3) -> (rc rate ch fmt state handle name-out)"
  (put-string (+ +buf+ #x100) name #x100)
  (put-string (+ +buf+ #x200) "xxxxxxxxxxxxxxxxxxxx" #x100)
  (let ((in-buf (list (list (+ +buf+ #x100) #x100)))
        (out-buf (list (list (+ +buf+ #x200) #x100))))
    (if use-xc
        (request 4 cmd (list rate ch 0 0) :pid t :copy (list #xFFFF8001) :a '((0 0)) :b '((0 0)) :x in-buf :c out-buf)
        (request 4 cmd (list rate ch 0 0) :pid t :copy (list #xFFFF8001) :a in-buf :b out-buf)))
  (let ((rc (ask mgr (if (= cmd 1) "OpenAudioOut" "OpenAudioOutAuto") 4)))
    (list rc
          (if (= rc 0) (reply32 0) 0)
          (if (= rc 0) (reply32 1) 0)
          (if (= rc 0) (reply32 2) 0)
          (if (= rc 0) (reply32 3) 0)
          (if (= rc 0) (or (first *handles*) 0) 0)
          (if (= rc 0) (guest-string (+ +buf+ #x200) 32) ""))))

(defun write-ao-buf (addr samples cap dsize doff)
  "write AudioOutBuffer header at ADDR"
  (ww64 addr 0)
  (ww64 (+ addr 8) samples)
  (ww64 (+ addr 16) cap)
  (ww64 (+ addr 24) dsize)
  (ww64 (+ addr 32) doff))

(format t "~%---- audout managers~%")
(defparameter *aom-u* (open-service "audout:u"))
(defparameter *aom-a* (open-service "audout:a"))
(defparameter *aom-d* (open-service "audout:d"))
(defparameter *aud-u* (open-service "aud:u"))
(defparameter *aom-nat* (ask-h *aud-u* 1 '() "GetAudioOutManager"))
(check "all audio out manager aliases and aud:u GetAudioOutManager open"
       (list (/= *aom-u* 0) (/= *aom-a* 0) (/= *aom-d* 0) (/= *aom-nat* 0))
       '(t t t t))

(put-string +buf+ "zzzzzzzzzzzzzzzz" #x100)
(request 4 0 '() :b (list (list +buf+ #x100)))
(ask *aom-u* "ListAudioOuts" 1)
(check "ListAudioOuts lists DeviceOut"
       (list (reply32 0) (guest-string +buf+ 32) (wr8 (+ +buf+ 16)))
       '(1 "DeviceOut" 0))

(request 4 0 '() :b (list (list +buf+ #x40)))
(ask *aom-u* "ListAudioOuts short buffer" 1)
(check "ListAudioOuts skips when buffer smaller than 0x100" (reply32 0) 0)

(put-string +buf+ "zzzzzzzzzzzzzzzz" #x100)
(request 4 2 '() :b '((0 0)) :c (list (list +buf+ #x100)))
(ask *aom-nat* "ListAudioOutsAuto via C buffer" 1)
(check "ListAudioOutsAuto lists DeviceOut"
       (list (reply32 0) (guest-string +buf+ 32))
       '(1 "DeviceOut"))

(format t "~%---- opening and closing slots~%")
(let ((bad (ao-open *aom-u* "NoSuchDevice" 48000 2)))
  (check "OpenAudioOut refuses unknown device" (first bad) #x299))

(defparameter *o0* (ao-open *aom-u* "" 44100 3))
(check "empty name defaults to DeviceOut, 48 kHz, 2 ch, stopped"
       (list (first *o0*) (second *o0*) (third *o0*) (fourth *o0*) (fifth *o0*) (seventh *o0*))
       '(0 48000 2 2 1 "DeviceOut"))

(defparameter *o1* (ao-open *aom-d* "DeviceOut" 48000 6 :cmd 3 :use-xc t))
(check "OpenAudioOutAuto accepts DeviceOut and 6 channels"
       (list (first *o1*) (second *o1*) (third *o1*) (fourth *o1*) (seventh *o1*))
       '(0 48000 6 2 "DeviceOut"))

(defparameter *o-mono* (ao-open *aom-a* "DeviceOut" 48000 1))
(check "OpenAudioOut keeps 1 channel" (third *o-mono*) 1)
(defparameter *o-quad* (ao-open *aom-a* "DeviceOut" 48000 4))
(check "OpenAudioOut keeps 4 channels" (third *o-quad*) 4)

;; 4 slots open now; fill up to 32 total slots, hit #xA99, close one and reopen
(let ((extra '()))
  (dotimes (i 28)
    (let ((r (ao-open *aom-u* "DeviceOut" 48000 2)))
      (when (= (first r) 0) (push (sixth r) extra))))
  (check "32 total IAudioOut slots opened" (length extra) 28)
  (check "33rd IAudioOut returns TooManyOpen"
         (first (ao-open *aom-u* "DeviceOut" 48000 2)) #xA99)
  (close-h (pop extra))
  (let ((reopen (ao-open *aom-u* "DeviceOut" 48000 2)))
    (check "closing a handle frees its slot cleanly" (first reopen) 0)
    (push (sixth reopen) extra))
  (dolist (h extra) (close-h h)))
(close-h (sixth *o1*))
(close-h (sixth *o-mono*))
(close-h (sixth *o-quad*))

(format t "~%---- playback, ring and events~%")
(defparameter *ao* (sixth *o0*))
(request 4 0 '())
(ask *ao* "GetAudioOutState initial" 1)
(check "initial state is Stopped (1)" (reply32 0) 1)

(defparameter *ev* (ask-h *ao* 4 '() "RegisterBufferEvent"))
(check "RegisterBufferEvent yields handle and initially unsignaled"
       (list (/= *ev* 0) (poll (list *ev*)))
       '(t "EA01, index -1"))

(request 4 12 '(#x3F000000))
(ask *ao* "SetAudioOutVolume 0.5" 0)
(request 4 13 '())
(ask *ao* "GetAudioOutVolume" 1)
(check "volume 0.5 persists" (reply32 0) #x3F000000)

;; null buffer rejected
(request 4 3 (words64 #x100) :a '((0 0)))
(check "AppendAudioOutBuffer rejects null buffer" (ask *ao* "Append null" 0) #x499)

;; fill 64 queued buffers while stopped -> 65th fails with #x1099
(defparameter +pcm+ (+ +buf+ #x2000))
(defparameter +hdr+ (+ +buf+ #x4000))
(defparameter +tags+ (+ +buf+ #x6000))
(dotimes (i 480) (ww32 (+ +pcm+ (* i 4)) #xFC1803E8)) ; stereo int16 (+1000, -1000)
;; 480 stereo int16 frames = 1920 bytes = 10 ms at 48 kHz
(write-ao-buf +hdr+ +pcm+ #x2000 1920 0)
(let ((ok 0))
  (dotimes (i 64)
    (request 4 3 (words64 (+ #x1000 i)) :a (list (list +hdr+ #x28)))
    (when (= (ask *ao* "AppendAudioOutBuffer fill" 0) 0) (incf ok)))
  (check "all 64 ring slots queued" ok 64))
(request 4 7 (words64 #x9999) :a '((0 0)) :x (list (list +hdr+ #x28)))
(check "65th append returns BufferRingFull" (ask *ao* "Append full" 0) #x1099)

(request 4 6 (words64 #x1005))
(ask *ao* "ContainsAudioOutBuffer hit" 1)
(defparameter *hit* (logand (reply32 0) #xFF))
(request 4 6 (words64 #x7777))
(ask *ao* "ContainsAudioOutBuffer miss" 1)
(check "ContainsAudioOutBuffer checks ring tags"
       (list *hit* (logand (reply32 0) #xFF)) '(1 0))

(request 4 9 '())
(ask *ao* "GetAudioOutBufferCount" 1)
(check "64 queued buffers counted" (reply32 0) 64)

;; Start / double Start / Flush while started
(check "Start transitions to Started" (progn (request 4 1 '()) (ask *ao* "Start" 0)) 0)
(check "second Start returns OperationFailed" (progn (request 4 1 '()) (ask *ao* "Start twice" 0)) #x499)
(request 4 0 '())
(ask *ao* "GetAudioOutState started" 1)
(check "GetAudioOutState reports Started (0)" (reply32 0) 0)

(request 4 11 '())
(ask *ao* "FlushAudioOutBuffers while started" 1)
(check "Flush reports buffers released and signals event"
       (list (logand (reply32 0) #xFF) (poll (list *ev*)))
       '(1 "0, index 0"))

(dotimes (k 72) (ww64 (+ +tags+ (* k 8)) #xDEADBEEF))
(request 4 5 '() :b (list (list +tags+ #x240)))
(ask *ao* "GetReleasedAudioOutBuffers after flush" 1)
(check "all 64 flushed tags returned oldest-first and tail zeroed"
       (list (reply32 0) (wr64 +tags+) (wr64 (+ +tags+ (* 63 8))) (wr64 (+ +tags+ (* 64 8))))
       '(64 #x1000 #x103F 0))

(format t "~%---- timed buffer release and WaitSynchronization wakeup~%")
;; enqueue two 480-frame buffers (10 ms each at 48 kHz = 10000 us); second uses Auto with 0x20 size
(write-ao-buf (+ +hdr+ #x40) +pcm+ #x2000 1920 0)
(request 4 3 (words64 #xA001) :a (list (list (+ +hdr+ #x40) #x28)))
(ask *ao* "Append 10ms buf 1" 0)
(write-ao-buf (+ +hdr+ #x80) (+ +pcm+ #x1000) #x2000 1920 0)
(request 4 7 (words64 #xA002) :a '((0 0)) :x (list (list (+ +hdr+ #x80) #x20)))
(ask *ao* "AppendAuto 10ms buf 2" 0)

(let ((cpu0 (aref os.horizon.kernel:*k-cpu* 0))
      (ev (os.horizon.kernel:handle-object *ev* os.horizon.kernel:handle-event)))
  (ww32 #x10004 #xD503201F)                             ; NOP
  (setf (isa.a64:a64-pc cpu0) #x10004
        (aref sched:*thr-mask* 0) 1
        (aref sched:*thr-fresh* 0) 0
        (aref (isa.a64:a64-x cpu0) 0) #xCCCCCCCC
        (aref (isa.a64:a64-x cpu0) 1) #xCCCCCCCC)
  (ww32 (+ +buf+ #x8000) *ev*)
  (os.horizon.kernel:event-clear ev)
  (sched:sched-block 0 os.horizon.kernel::wait-sync 0 sched:no-deadline)
  (setf (aref sched:*thr-warg0* 0) (+ +buf+ #x8000) (aref sched:*thr-warg1* 0) 1)
  (let* ((t0 (sched:clock-now))
         (want (+ t0 10000))
         (dl (sched:os-next-deadline)))
    (setq sched:*sched-until* #xFFFFFFFFFFFFFFFF)
    (let ((ran (kernel-run 1)))
      (check "WaitSynchronization on RegisterBufferEvent jumps 10 ms, signals and wakes thread 0"
             (list (- dl t0) ran sched:*sched-stop* (- (sched:clock-now) t0)
                   (aref sched:*thr-state* 0)
                   (aref (isa.a64:a64-x cpu0) 0) (aref (isa.a64:a64-x cpu0) 1))
             (list 10000 1 sched:sched-stop-max-steps 10000 sched:thread-ready 0 0)))))

(request 4 10 '())
(ask *ao* "GetAudioOutPlayedSampleCount after 10 ms" 2)
(check "480 samples played after first buffer" (reply64 0) 480)

(request 4 8 '() :b '((0 0)) :c (list (list +tags+ #x40)))
(ask *ao* "GetReleasedAudioOutBuffersAuto" 1)
(check "first tag popped, second still queued"
       (list (reply32 0) (wr64 +tags+))
       '(1 #xA001))

;; Stop releases remaining queued buffer and signals event
(request 4 2 '())
(ask *ao* "Stop" 0)
(request 4 9 '())
(ask *ao* "GetAudioOutBufferCount after Stop" 1)
(defparameter *after-stop-cnt* (reply32 0))
(request 4 5 '() :b (list (list +tags+ #x40)))
(ask *ao* "GetReleasedAudioOutBuffers after Stop" 1)
(check "Stop transitions to Stopped, releases queued buffers and signals event"
       (list *after-stop-cnt* (reply32 0) (wr64 +tags+) (poll (list *ev*)))
       '(0 1 #xA002 "0, index 0"))

(format t "~%---- audin-append mapping & wrap guards~%")
(check "audin-append unmapped buffer -> OperationFailed"
       (os.horizon.service::audin-append 0 #xB001 #x90000000 #x28) #x499)
(write-ao-buf (+ +hdr+ #xC0) #xFFFFFFFFFFFFF000 #x4000 #x1000 #x2000)
(check "audin-append samples+off 64-bit wrap safely skipped"
       (os.horizon.service::audin-append 0 #xB002 (+ +hdr+ #xC0) #x28) 0)
