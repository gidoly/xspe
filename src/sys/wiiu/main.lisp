;;;; main.lisp - Wii U as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.wiiu.main
  (:use :cl :core :lib :isa.ppc :os.cafe :sys.wiiu :run))

(in-package :sys.wiiu.main)

(declaim (type u64 *opt-hash*)
         (type u32 *opt-content* *opt-update-content* *opt-keys*))
(defparameter *opt-hash* 0)
(defparameter *opt-content* 0)
(defparameter *opt-update-content* 0)
(defparameter *opt-keys* 0)

(define-machine-options "IMAGE: a Cafe OS RPX/RPL (.rpx/.rpl), PowerPC ELF (.elf), or Wii U disc image (.wud/.wux)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the TV picture every N frames (default 0: never)")
  (:path "--content" *opt-content* "DIR" "extracted Wii U title content/ directory mounted at /vol/content (default: sibling content/ beside IMAGE)")
  (:path "--update-content" *opt-update-content* "DIR" "extracted Wii U update content/ directory overlaid on /vol/content before --content (default: none)")
  (:path "--keys" *opt-keys* "FILE" "user-supplied Wii U keys file (wiiu_common_key / wiiu_disc_key / wiiu_title_key) for .wud/.wux images"))

(sched:define-machine-state :packages (:sys.wiiu :os.cafe)
  :except (os.cafe::*fs-host-fd* os.cafe::*fs-root* os.cafe::*fs-update-root*
           os.cafe::*fs-root-len* os.cafe::*fs-update-root-len*
           os.cafe::*fs-last-suffix-start* os.cafe::*fs-last-suffix-len*
           sys.wiiu::*wiiu-wud-fd*))

(defun wiiu-apply-fs-roots ()
  "Configure Cafe OS host content and update roots from current command-line options."
  (if (/= *opt-content* 0)
      (let ((p (stage-path-arg *opt-content*)))
        (declare (type u32 p))
        (when (> *path-arg-len* 0)
          (cafe-fs-set-root p *path-arg-len*)))
      (let ((p (stage-path-arg *opt-image*)))
        (declare (type u32 p))
        (when (> *path-arg-len* 0)
          (cafe-fs-set-root-from-image p *path-arg-len*))))
  (when (/= *opt-update-content* 0)
    (let ((p (stage-path-arg *opt-update-content*)))
      (declare (type u32 p))
      (when (> *path-arg-len* 0)
        (cafe-fs-set-update-root p *path-arg-len*))))
  nil)

(defun machine-before-load ()
  (cafe-fs-close-all)
  nil)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  (wiiu-select-core *core-id*)
  nil)

(defun virtual-usec () (wiiu-clock-usec))
(defun machine-size () (wiiu-dual-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec)
                         :loaded ((apply-options) (wiiu-apply-fs-roots) (cafe-fs-reopen-all) (rec-reset-if-any)))

(defun machine-peek (address)
  (declare (type u32 address))
  (wiiu-peek32 address))

(defun machine-boot ()
  (apply-options)
  (wiiu-reset)
  (wiiu-apply-fs-roots)
  (when (/= *opt-keys* 0)
    (let ((p (stage-path-arg *opt-keys*)))
      (declare (type u32 p))
      (when (> *path-arg-len* 0)
        (wiiu-wud-load-keys-file p *path-arg-len*))))
  (let ((r (wiiu-load-file *opt-image*)))
    (when (= r 0) (wiiu-boot))
    r))

(defun machine-open ()
  (present:present-video-mode 1280 1200 1280 1200)
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignore until))
  (setq *frame-limit* (wrap 64 (+ *frames* 1)) *insn-limit* *opt-insns* *wiiu-stop* 0)
  (wiiu-run)
  (cond ((= *wiiu-stop* 2) +run-exit+)
        ((= *wiiu-stop* 3) +run-fault+)
        (t +run-go+)))

(defun machine-exit-status ()
  (wrap 32 *exit-code*))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " core " (udec *core-id*) " pc " (hex (wrap 32 (ppu-pc (cur-cpu))) 8)
       " cafe " (udec *cafe-calls*))
  nil)

(defmacro wiiu-rec-summary ()
  (let ((f (and (find-package :rec) (find-symbol "REC-SUMMARY" :rec))))
    (when (and f (fboundp f))
      `(when (= *opt-interp* 0) (,f)))))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", cafe " (udec *cafe-calls*) ", exit " (udec *exit-code*)
         ", pc " (hex (wrap 32 (ppu-pc (cur-cpu))) 8))
    (cafe-say-top-calls)
    (wiiu-gpu-summary)
    (say-run-times virtual real-us *frames* *insns*)
    (rec-say-summary)
    (wiiu-rec-summary))
  nil)

(define-machine-entry)
