;;;; Regression test for native nn::audio renderer hooks (src/os/horizon/nn/audioren.lisp).
(in-package :os.horizon.nn)

(defconstant +base+ #x06100000)
(defparameter *cpu* (make-a64))

(defun put-params (p &key (rate 48000) (samples 240) (buffers 2) (submixes 1) (voices 4) (sinks 2) (effects 1)
                          (perf 0) (voice-drop 1) (device 2) (exec 0) (rev-off #x34) (rev #x38564552))
  (dotimes (i #x40) (ww8 (+ p i) 0))
  (ww32 (+ p #x00) rate)
  (ww32 (+ p #x04) samples)
  (ww32 (+ p #x08) buffers)
  (ww32 (+ p #x0C) submixes)
  (ww32 (+ p #x10) voices)
  (ww32 (+ p #x14) sinks)
  (ww32 (+ p #x18) effects)
  (ww32 (+ p #x1C) perf)
  (ww8 (+ p #x20) voice-drop)
  (if (= rev-off #x30)
      (progn
        (ww8 (+ p #x22) device)
        (ww8 (+ p #x23) exec)
        (ww32 (+ p #x30) rev))
      (progn
        (ww8 (+ p #x2C) device)
        (ww8 (+ p #x30) exec)
        (ww32 (+ p rev-off) rev))))

(kernel-reset)
(os.horizon.ipc:ipc-reset)
(hook-install)

(let ((p0 (+ +base+ #x0100))
      (p1 (+ +base+ #x0180))
      (p2 (+ +base+ #x0200))
      (p3 (+ +base+ #x0280))
      (p-bad (+ +base+ #x0300))
      (hnd (+ +base+ #x0380))
      (ev (+ +base+ #x0390))
      (cfg (+ +base+ #x0400))
      (buf-in (+ +base+ #x1000))
      (buf-out (+ +base+ #x2000)))
  (dotimes (i #x80) (ww8 (+ cfg i) 0) (ww8 (+ ev i) 0))

  ;; 1. WorkBufferSize across all 4 parameter layouts (<2.0, 3..5, 6..8, >=9.0)
  (put-params p0 :rev-off #x30 :rev #x30564552)
  (put-params p1 :rev-off #x34 :rev #x35564552)
  (put-params p2 :rev-off #x38 :rev #x38564552)
  (put-params p3 :rev-off #x34 :rev #x3F564552)
  (let ((w0 (hk/nnaudio-get-renderer-work-buffer-size/nn-audio-audio-renderer-parameter-0 *cpu* p0))
        (w1 (hk/nnaudio-get-renderer-work-buffer-size/nn-audio-audio-renderer-parameter-1 *cpu* p1))
        (w2 (hk/nnaudio-get-renderer-work-buffer-size/nn-audio-audio-renderer-parameter-2 *cpu* p2))
        (w3 (hk/nnaudio-get-renderer-work-buffer-size/nn-audio-audio-renderer-parameter-3 *cpu* p3)))
    (format t "work sizes=(~X ~X ~X ~X)~%" w0 w1 w2 w3))

  ;; 2. OpenAudioRenderer invalid revision refusal
  (put-params p-bad :rev-off #x34 :rev #x41564552) ; REV17 > 16
  (ww64 hnd #xDEAD) (ww64 (+ hnd 8) #xBEEF)
  (format t "open badrev=~X h=(~X ~X)~%"
          (hk/nnaudio-open-renderer/nn-audio-audio-renderer-parameter-3 *cpu* hnd p-bad 0 0)
          (wr64 hnd) (wr64 (+ hnd 8)))

  ;; 3. 2-word OpenAudioRenderer, control, queries, drop, time limit, execute, update errors, close
  (format t "open ok=~X~%"
          (hk/nnaudio-open-renderer/nn-audio-audio-renderer-parameter-3 *cpu* hnd p3 0 #x10000))
  (let ((id (wr64 hnd))
        (ctx (wr64 (+ hnd 8))))
    (format t "handle id=~D ctx=~D init_state=~D~%"
            id ctx (hk/nnaudio-get-renderer-state *cpu* id ctx))
    (let ((rs (hk/nnaudio-start-renderer *cpu* id ctx))
          (s1 (hk/nnaudio-get-renderer-state *cpu* id ctx)))
      (hk/nnaudio-stop-renderer *cpu* id ctx)
      (format t "start=(~X ~D) stop_state=~D~%" rs s1 (hk/nnaudio-get-renderer-state *cpu* id ctx)))
    (format t "info rate=~D samp=~D mix=~D mode=~D dev=~D~%"
            (hk/nnaudio-get-renderer-sample-rate *cpu* id ctx)
            (hk/nnaudio-get-renderer-sample-count *cpu* id ctx)
            (hk/nnaudio-get-renderer-mix-buffer-count *cpu* id ctx)
            (hk/nnaudio-get-renderer-execution-mode *cpu* id ctx)
            (hk/nnaudio-get-renderer-rendering-device *cpu* id ctx))
    (hk/nnaudio-set-renderer-time-limit *cpu* id ctx 55)
    (hk/nnaudio-set-renderer-voice-drop *cpu* id ctx #x3F400000)
    (format t "limit=~D drop=~X exec=~X~%"
            (hk/nnaudio-get-renderer-time-limit *cpu* id ctx)
            (hk/nnaudio-get-renderer-voice-drop *cpu* id ctx)
            (hk/nnaudio-execute-renderer *cpu* id ctx))
    ;; RequestUpdate error paths: missing SDK methods -> OperationFailed, tiny buffer -> InvalidUpdateInfo
    (ww64 (+ cfg #x48) buf-in)
    (ww64 (+ cfg #x50) #x20) ; < #x40
    (ww64 (+ cfg #x58) buf-out)
    (ww64 (+ cfg #x60) #x20)
    (let ((r-nometh (hk/nnaudio-request-update-frames/nn-audio-audio-renderer-config-5 *cpu* id ctx cfg)))
      (setq *nn-ar-fn-found* 1)
      (let ((r-tiny (hk/nnaudio-request-update-frames/nn-audio-audio-renderer-config-5 *cpu* id ctx cfg)))
        (setq *nn-ar-fn-found* 0)
        (format t "update errs nometh=~X tiny=~X nullcfg=~X~%"
                r-nometh r-tiny
                (hk/nnaudio-request-update-frames/nn-audio-audio-renderer-config-5 *cpu* id ctx 0))))
    (hk/nnaudio-close-renderer *cpu* id ctx)
    (format t "after close start=~X rate=~D qev=~X exec=~X upd=~X~%"
            (hk/nnaudio-start-renderer *cpu* id ctx)
            (hk/nnaudio-get-renderer-sample-rate *cpu* id ctx)
            (hk/nnaudio-query-renderer-event *cpu* hnd ev)
            (hk/nnaudio-execute-renderer *cpu* id ctx)
            (hk/nnaudio-request-update/nn-audio-audio-renderer-config-2 *cpu* id ctx cfg)))

  ;; 4. 1-word handle (SDK < 2.0.0) manual mode, word time-limit, QuerySystemEvent NotSupported, Close
  (put-params p0 :rate 32000 :samples 160 :buffers 4 :device 1 :exec 1 :rev-off #x30 :rev #x30564552)
  (ww64 hnd 0) (ww64 (+ hnd 8) #x9999)
  (format t "open word=~X~%"
          (hk/nnaudio-open-renderer-word/nn-audio-audio-renderer-parameter-0 *cpu* hnd p0 0 #x10000))
  (let ((id (wr64 hnd)))
    (hk/nnaudio-set-renderer-time-limit-word *cpu* id 70)
    (format t "word id=~D w1=~X rate=~D mode=~D limit=~D qev=~X~%"
            id (wr64 (+ hnd 8))
            (hk/nnaudio-get-renderer-sample-rate *cpu* id 0)
            (hk/nnaudio-get-renderer-execution-mode *cpu* id 0)
            (hk/nnaudio-get-renderer-time-limit *cpu* id 0)
            (hk/nnaudio-query-renderer-event *cpu* hnd ev))
    (hk/nnaudio-close-renderer *cpu* id 0)))
