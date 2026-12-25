;;;; Deterministic unit test for the build UX heartbeat (tools/gui/src/making.lisp).
;;;; Verifies that a silent build emits a status heartbeat after the configured interval,
;;;; tracks elapsed seconds per step, resets on new builder output, and stops when the build ends.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :gui.xmb)
(defparameter *hb-ui* (make-xmb))

(defun hb-show (label fired ui)
  (declare (type string label) (type u32 fired) (type xmb ui))
  (host-write-string label)
  (host-write-char 32)
  (host-write-udec fired)
  (host-write-char 32)
  (host-write-udec *log-n*)
  (host-write-char 32)
  (let ((s (slot-address ui 7)))
    (declare (type u32 s))
    (if (= 0 (mem-read 8 s))
        (host-write-string "<empty>")
        (write-text s)))
  (host-newline)
  nil)

(defmacro feed-lit (ui lit)
  `(let* ((buf (slot-address ,ui 9)) (n (put-literal buf ,lit)))
     (declare (type u32 buf n))
     (make-line ,ui buf n)))

(define-entry main "main" ()
  (let ((ui *hb-ui*) (sec 1000000))
    (declare (type xmb ui) (type u64 sec))
    (setf (ui-base ui) (stage-alloc (* total-slots slot-size)))
    (mem-write 8 (slot-address ui 7) 0)
    (init-catalog ui)
    (setq *bar-n* 0)
    (cats-load ui)
    (setf (ui-category ui) 1)
    (log-clear)
    ;; 1. Not building: heartbeat never fires.
    (setq *child-open* 0 *making* making-none *make-step-start* 0 *make-last-word* 0
          *make-hb-interval* make-heartbeat-usec)
    (hb-show "idle" (make-heartbeat ui (* 100 sec)) ui)
    ;; 2. Setup phase: anchors at t=100s, silent at 129s, fires at 130s (30s) and 160s (60s).
    (setq *child-open* 1 *making* making-setup *made-step* 0 *made-total* 0
          *make-step-start* 0 *make-last-word* 0)
    (hb-show "setup-anchor" (make-heartbeat ui (* 100 sec)) ui)
    (hb-show "setup-29s" (make-heartbeat ui (* 129 sec)) ui)
    (hb-show "setup-30s" (make-heartbeat ui (* 130 sec)) ui)
    (hb-show "setup-59s" (make-heartbeat ui (* 159 sec)) ui)
    (hb-show "setup-60s" (make-heartbeat ui (* 160 sec)) ui)
    ;; 3. Step [109/132] starts: resets silence and step elapsed timers.
    (feed-lit ui "[109/132] Lowering kit.c")
    (hb-show "step109-anchor" (make-heartbeat ui (* 200 sec)) ui)
    (hb-show "step109-29s" (make-heartbeat ui (* 229 sec)) ui)
    (hb-show "step109-30s" (make-heartbeat ui (* 230 sec)) ui)
    (hb-show "step109-60s" (make-heartbeat ui (* 260 sec)) ui)
    ;; 4. Non-step output resets silence timer without resetting step elapsed time.
    (feed-lit ui "warning: slow pass")
    (hb-show "warn-anchor" (make-heartbeat ui (* 280 sec)) ui)
    (hb-show "warn-20s" (make-heartbeat ui (* 300 sec)) ui)
    (hb-show "warn-30s" (make-heartbeat ui (* 310 sec)) ui)
    ;; 5. Next step [116/132] resets step elapsed time back to 0.
    (feed-lit ui "[116/132] Compiling kit.c")
    (hb-show "step116-anchor" (make-heartbeat ui (* 400 sec)) ui)
    (hb-show "step116-30s" (make-heartbeat ui (* 430 sec)) ui)
    ;; 6. Custom configured interval (5s) fires after 5s.
    (setq *make-hb-interval* (* 5 sec))
    (hb-show "custom-4s" (make-heartbeat ui (* 434 sec)) ui)
    (hb-show "custom-5s" (make-heartbeat ui (* 435 sec)) ui)
    ;; 7. Build ends: heartbeat stops firing.
    (setq *child-open* 0 *making* making-done *make-step-start* 0 *make-last-word* 0)
    (hb-show "done" (make-heartbeat ui (* 500 sec)) ui)
    0))
