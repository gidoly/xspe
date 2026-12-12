;; The Switch 2 SDK's nn hooks (src/sys/horizon/nn/pl.lisp, audio.lisp,
;; gs.lisp, sync.lisp, codec.lisp), their bodies called as the trap calls
;; them (the CPU, then the declaration's arguments), with the machine's
;; parameters of the build of the test: ListAudioIns names "Microphone"
;; on the Switch 2 and none on the Switch; nn::pl maps the shared fonts at
;; the lowest free ASLR address; nn::gs reads NV12 pitch-linear rectangles;
;; nn::sync answers deterministic clocks; nn::codec decodes hwacod packets
;; through lib.opus.
(in-package :sys.horizon.nn)

(defconstant +infos+ #x06100000)
(defconstant +scratch+ #x06200000)
(defparameter *cpu* (make-a64))

(defun check-eq (label got want)
  (unless (equal got want)
    (error "~A: got ~S, expected ~S" label got want))
  (format t "ok: ~A~%" label))

(dotimes (i #x200) (ww8 (+ +infos+ i) #xAA))
(let ((n (hk/nnaudio-list-ins *cpu* +infos+ 4)))
  (format t "ListAudioIns: ~D~%" n)
  (if (= n 0)
      (format t "  the first entry left: ~2,'0X~%" (wr8 +infos+))
      (format t "  its first entry: ~S~%"
              (map 'string #'code-char (loop for i below 16 for c = (wr8 (+ +infos+ i)) until (= c 0) collect c))))
  (format t "  zero to 0x100: ~A, the next entry left: ~2,'0X~%"
          (if (= n 0) "-" (loop for i from 10 below #x100 always (= (wr8 (+ +infos+ i)) 0)))
          (wr8 (+ +infos+ #x100))))
(format t "ListAudioIns with no room: ~D~%" (hk/nnaudio-list-ins *cpu* +infos+ 0))
(format t "ListAudioIns with no array: ~D~%" (hk/nnaudio-list-ins *cpu* 0 4))
(format t "OpenAudioIn: ~X~%" (hk/nnaudio-open-in *cpu* +infos+ 0 0))
(format t "OpenAudioIn with an event: ~X~%" (hk/nnaudio-open-in-event *cpu* +infos+ 0 0 0))
(format t "OpenDefaultAudioIn: ~X~%" (hk/nnaudio-open-default-in-event *cpu* +infos+ 0 0))

(ww32 +infos+ 7)
(let ((ok (hk/nnpl-get-built-in-font-data *cpu* (+ +infos+ 8) 0 1)))
  (check-eq "nn::pl GetBuiltInFontData" ok 1)
  (check-eq "nn::pl GetBuiltInFontData flag" (wr8 (+ +infos+ 8)) 1)
  (check-eq "nn::pl GetBuiltInFontData addr" (wr64 (+ +infos+ #x10)) #x08000008)
  (check-eq "nn::pl GetBuiltInFontData size" (wr64 (+ +infos+ #x18)) 10)
  (ww32 (+ +infos+ #x100) 0)
  (check-eq "nn::pl GetBuiltInFontDataSet ok"
            (hk/nnpl-get-built-in-font-data-set *cpu* +infos+ (+ +infos+ #x40) (+ +infos+ #x100) 1 0 1) 1)
  (check-eq "nn::pl GetBuiltInFontDataSet count" (wr32 +infos+) 1)
  (check-eq "nn::pl GetBuiltInFontSize 1" (hk/nnpl-get-shared-font-size *cpu* 1) 11)
  (check-eq "nn::pl GetSharedFontSize 2 equals 1" (hk/nnpl-get-shared-font-size *cpu* 2) 11)
  (check-eq "nn::pl GetSharedFontAddress 0" (hk/nnpl-get-shared-font-address *cpu* 0) #x08000008)
  (check-eq "nn::pl GetSharedFontLoadState 0" (hk/nnpl-get-shared-font-load-state *cpu* 0) 1)
  (check-eq "nn::pl GetSharedFont ok"
            (hk/nnpl-get-shared-font *cpu* +infos+ (+ +infos+ #x140) 6 0) 1)
  (check-eq "nn::pl GetSharedFont count" (wr32 +infos+) 6))

;; nn::gs ReadUserImageNv12: pitch-linear NV12 (0xA) 4x4 -> 2x2 rect at (2, 2)
(let ((src +scratch+)
      (desc (+ +scratch+ #x100))
      (dst-y (+ +scratch+ #x200))
      (dst-uv (+ +scratch+ #x300))
      (sp (+ +scratch+ #x400)))
  (dotimes (i #x40) (ww8 (+ src i) (+ #x10 i)))
  (dotimes (i #x30) (ww8 (+ desc i) 0))
  (ww8 desc #xA)
  (ww32 (+ desc 8) 0)       ; Y offset = 0
  (ww64 (+ desc #x10) 4)    ; Y pitch = 4
  (ww32 (+ desc #x18) 16)   ; UV offset = 16
  (ww64 (+ desc #x20) 4)    ; UV pitch = 4
  (setf (aref (a64-x *cpu*) 31) sp)
  (ww64 sp 2) (ww64 (+ sp 8) 2) (ww64 (+ sp 16) 2) (ww64 (+ sp 24) 2)
  (check-eq "nn::gs ReadUserImageNv12 rc"
            (hk/gs-read-user-image-nv12 *cpu* dst-y 8 4 dst-uv 4 4 desc src) 0)
  (check-eq "nn::gs NV12 Y row0" (list (wr8 dst-y) (wr8 (+ dst-y 1))) (list (+ #x10 10) (+ #x10 11)))
  (check-eq "nn::gs NV12 Y row1" (list (wr8 (+ dst-y 4)) (wr8 (+ dst-y 5))) (list (+ #x10 14) (+ #x10 15)))
  (check-eq "nn::gs NV12 UV row0" (list (wr8 dst-uv) (wr8 (+ dst-uv 1))) (list (+ #x10 22) (+ #x10 23)))
  (ww8 desc #xB)
  (check-eq "nn::gs bad descriptor"
            (hk/gs-read-user-image-nv12 *cpu* dst-y 8 4 dst-uv 4 4 desc src) #x100F3))

;; nn::sync clocks
(check-eq "nn::sync steady_clock::now" (hk/sync-steady-now *cpu*) 0)
(check-eq "nn::sync system_clock::now" (hk/sync-system-now *cpu*) (* +time-deterministic-epoch+ 1000000))

;; nn::codec hwacod
(let ((mgr (+ +scratch+ #x1000))
      (dec (+ +scratch+ #x1100))
      (evt (+ +scratch+ #x1200))
      (pkt (+ +scratch+ #x1300))
      (consumed (+ +scratch+ #x1400))
      (samples (+ +scratch+ #x1408))
      (pcm (+ +scratch+ #x2000))
      (silence '(0 0 0 3 0 0 0 0 #xF8 #xFF #xFF)))
  (check-eq "nn::codec work buffer size"
            (hk/codec-manager-work-size *cpu* 48000 2 20000000 4 8) #x15000)
  (check-eq "nn::codec free buffers" (hk/codec-manager-free-buffers *cpu* mgr) 256)
  (check-eq "nn::codec manager init without AttachEvent"
            (hk/codec-manager-init *cpu* mgr evt 48000 2 20000000 4 8 0) #x1EE6F)
  (check-eq "nn::codec decoder init"
            (hk/codec-decoder-init *cpu* dec 48000 2 20000000 mgr) 0)
  (loop for b in silence for i from 0 do (ww8 (+ pkt i) b))
  (ww32 pcm #xCAFE)
  (check-eq "nn::codec enqueue"
            (hk/codec-decoder-enqueue *cpu* dec consumed pkt (length silence)) 0)
  (check-eq "nn::codec consumed bytes" (wr64 consumed) (length silence))
  (check-eq "nn::codec waiting count" (hk/codec-decoder-waiting *cpu* dec) 1)
  (check-eq "nn::codec executing count" (hk/codec-decoder-executing *cpu* dec) 0)
  (check-eq "nn::codec completed count before execute" (hk/codec-decoder-completed *cpu* dec) 0)
  (check-eq "nn::codec manager execute" (hk/codec-manager-execute *cpu* mgr) 0)
  (check-eq "nn::codec waiting after execute" (hk/codec-decoder-waiting *cpu* dec) 0)
  (check-eq "nn::codec completed after execute" (hk/codec-decoder-completed *cpu* dec) 1)
  (check-eq "nn::codec dequeue"
            (hk/codec-decoder-dequeue *cpu* dec samples pcm #x4000) 0)
  (check-eq "nn::codec dequeued samples" (wr32 samples) 960)
  (check-eq "nn::codec PCM silence edges"
            (list (wr16 pcm) (wr16 (+ pcm (* 959 4) 2))) '(0 0))
  (check-eq "nn::codec completed after dequeue" (hk/codec-decoder-completed *cpu* dec) 0)
  (check-eq "nn::codec enqueue 2"
            (hk/codec-decoder-enqueue *cpu* dec consumed pkt (length silence)) 0)
  (hk/codec-decoder-reset *cpu* dec)
  (check-eq "nn::codec waiting after reset" (hk/codec-decoder-waiting *cpu* dec) 0)
  (hk/codec-decoder-finalize *cpu* dec)
  (check-eq "nn::codec dequeue after finalize"
            (hk/codec-decoder-dequeue *cpu* dec samples pcm #x4000) #x1EE6F))
