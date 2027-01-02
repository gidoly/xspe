;;;; package.lisp - the RUN package: what an emulator binary needs around a machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :run
  (:use :cl :core :lib)
  (:export
    ;; the host interfaces (hosts.lisp)
    #:host-arg-byte #:host-arg-setting #:host-write-char #:host-real-usec #:host-sleep-usec #:host-frame-on #:host-frame-wait #:host-exit-status
    #:host-stop-requested #:host-setting-given #:host-setting-fresh-dir #:host-setting-byte #:host-setting-set #:host-console-error #:*ref-console-error* #:*ref-host-settings* #:*ref-exit-status* #:*ref-stop-signal*
    #:host-pad-script-step #:host-control-read #:host-control-arg #:host-control-wait #:host-hand-close
    #:host-fresh-line #:host-state-save #:host-state-load
    ;; the command line (cli.lisp)
    #:define-options #:arg-is #:arg-length #:arg-number #:arg-none #:arg-bad-number #:say-arg #:option-error
    #:*path-arg-len* #:stage-path-arg #:read-path-arg #:with-path-arg
    ;; system/game language (lang.lisp)
    #:*opt-language* #:+lang-ja+ #:+lang-en-us+ #:+lang-fr+ #:+lang-de+ #:+lang-it+ #:+lang-es+
    #:+lang-zh-cn+ #:+lang-ko+ #:+lang-nl+ #:+lang-pt+ #:+lang-ru+ #:+lang-zh-tw+ #:+lang-en-gb+
    #:+lang-fr-ca+ #:+lang-es-419+ #:+lang-zh-hans+ #:+lang-zh-hant+ #:+lang-pt-br+ #:+lang-count+
    #:lang-parse-arg #:lang-given-p #:lang-check #:lang-id
    #:lang-ctr #:lang-wiiu #:lang-gc #:lang-wii #:lang-nds #:lang-ps2 #:lang-ps3 #:lang-orbis
    #:lang-psp #:lang-dreamcast #:lang-xbox
    ;; pacing to real time (pace.lisp)
    #:pace-reset #:pace-limit #:pace-wait #:pace-real-usec #:*pace-slack*
    ;; the machine interface (machine.lisp): options, hooks, the entry
    #:define-machine-options #:define-machine-entry #:parse-args #:usage #:run-main #:run-loop #:load-state
    #:*opt-image* #:*opt-headless* #:*opt-no-gpu* #:*opt-frames* #:*opt-insns* #:*opt-deterministic* #:*opt-log*
    #:*opt-control* #:*opt-peek* #:*opt-width* #:*opt-height* #:*opt-help* #:*opt-shot* #:*opt-video-out* #:*opt-net* #:*opt-fullscreen*
    #:*opt-video-aspect* #:*opt-exact* #:*opt-interp* #:*opt-touch-overlay* #:exact-p #:title-boot-serial #:title-hex #:title-word-code #:title-bytes
    #:title-sfo-id #:title-json-title-id
    #:+run-go+ #:+run-exit+ #:+run-fault+ #:+run-stopped+
    #:machine-boot #:machine-open #:machine-frames #:machine-clock #:machine-insns #:machine-run
    #:machine-status #:machine-deterministic-p #:machine-trace #:machine-loaded #:machine-summary #:machine-peek #:machine-size
    #:machine-rest #:machine-window-ask #:machine-clock-host-p #:window-turn #:window-close-note #:run-insns-left
    #:machine-stall-dump #:machine-title-id #:machine-image-optional-p #:machine-upload-write-only-p
    #:machine-before-load #:machine-before-save #:machine-state-check #:machine-state-lacks-p #:machine-options-check #:machine-exit-status
    #:ratio100 #:say-hundredths #:say-run-times #:define-machine-counters #:define-state-version #:*state-version* #:state-version-check #:define-machine-ram-peek #:define-machine-frame #:define-machine-files
    #:define-machine-shell #:define-machine-report #:rec-say-summary #:rec-reset-if-any))
