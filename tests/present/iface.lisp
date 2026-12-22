;;;; iface.lisp - unit tests for src/present/iface.lisp (declarative presenter op table & dispatch, #3592).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;; ---- Mock unit 0: :unit-sw (omits PRESENT-SHOW-IMAGE and PRESENT-RASTER-RECS-BEGIN) --------------

(defpackage :unit-sw
  (:use :cl :core)
  (:export
    #:*sw-opened* #:*sw-w* #:*sw-h* #:*sw-mode* #:*sw-closed* #:*sw-poll-val*
    #:*sw-vid-w* #:*sw-vid-h* #:*sw-pic-w* #:*sw-pic-h* #:*sw-last-idx* #:*sw-last-rgba*
    #:*sw-shows* #:*sw-blacks* #:*sw-shot-path*
    #:*sw-raster-w* #:*sw-raster-h* #:*sw-mem-bits* #:*sw-dispatches* #:*sw-last-pipe*
    #:present-open #:present-close #:present-poll #:present-video-mode
    #:present-picture #:present-picture-put #:present-show #:present-show-black #:present-shot
    #:present-raster-open #:present-raster-memory #:present-raster-put32
    #:present-raster-dispatch #:present-raster-hash-rgb))

(in-package :unit-sw)

(defparameter *sw-opened* 0)
(defparameter *sw-w* 0)
(defparameter *sw-h* 0)
(defparameter *sw-mode* 0)
(defparameter *sw-closed* 0)
(defparameter *sw-poll-val* 0)
(defparameter *sw-vid-w* 0)
(defparameter *sw-vid-h* 0)
(defparameter *sw-pic-w* 0)
(defparameter *sw-pic-h* 0)
(defparameter *sw-last-idx* 0)
(defparameter *sw-last-rgba* 0)
(defparameter *sw-shows* 0)
(defparameter *sw-blacks* 0)
(defparameter *sw-shot-path* "")
(defparameter *sw-raster-w* 0)
(defparameter *sw-raster-h* 0)
(defparameter *sw-mem-bits* 0)
(defparameter *sw-dispatches* 0)
(defparameter *sw-last-pipe* 0)

(defun present-open (width height mode)
  (declare (type u32 width height mode))
  (setq *sw-opened* (+ *sw-opened* 1) *sw-w* width *sw-h* height *sw-mode* mode)
  0)

(defun present-close ()
  (setq *sw-closed* (+ *sw-closed* 1))
  nil)

(defun present-poll () *sw-poll-val*)

(defun present-video-mode (width height aspect-w aspect-h)
  (declare (type u32 width height aspect-w aspect-h) (ignore aspect-w aspect-h))
  (setq *sw-vid-w* width *sw-vid-h* height)
  nil)

(defun present-picture (width height)
  (declare (type u32 width height))
  (setq *sw-pic-w* width *sw-pic-h* height)
  1)

(defun sw-put-pixel (i rgba)
  (declare (type u32 i rgba))
  (setq *sw-last-idx* i *sw-last-rgba* rgba)
  nil)

;; Macro implementation to verify both single-unit alias and multi-unit CASE handle macro ops
(defmacro present-picture-put (i rgba)
  `(sw-put-pixel ,i ,rgba))

(defun present-show ()
  (setq *sw-shows* (+ *sw-shows* 1))
  nil)

(defun present-show-black ()
  (setq *sw-blacks* (+ *sw-blacks* 1))
  nil)

(defun present-shot (path)
  (declare (type string path))
  (setq *sw-shot-path* path)
  0)

(defun present-raster-open (width height)
  (declare (type u32 width height))
  (setq *sw-raster-w* width *sw-raster-h* height)
  0)

(defun present-raster-memory (width height bits)
  (declare (type u32 width height bits))
  (setq *sw-raster-w* width *sw-raster-h* height *sw-mem-bits* bits)
  0)

(defun present-raster-put32 (at v)
  (declare (type u32 at v))
  (setq *sw-last-idx* at *sw-last-rgba* v)
  nil)

(defun present-raster-dispatch (pipeline at w h)
  (declare (type u64 pipeline) (type u32 at w h) (ignore at w h))
  (setq *sw-dispatches* (+ *sw-dispatches* 1) *sw-last-pipe* pipeline)
  nil)

(defun present-raster-hash-rgb (image w h)
  (declare (type u32 image w h))
  (+ #x1000000000000000 (* image 10000) (* w 100) h))

;;; ---- Mock unit 1: :unit-vk (implements PRESENT-SHOW-IMAGE and PRESENT-RASTER-RECS-BEGIN) ---------

(defpackage :unit-vk
  (:use :cl :core)
  (:export
    #:*vk-opened* #:*vk-w* #:*vk-h* #:*vk-mode* #:*vk-closed* #:*vk-poll-val*
    #:*vk-vid-w* #:*vk-vid-h* #:*vk-pic-w* #:*vk-pic-h* #:*vk-last-idx* #:*vk-last-rgba*
    #:*vk-shows* #:*vk-shown-image* #:*vk-blacks* #:*vk-shot-path*
    #:*vk-raster-w* #:*vk-raster-h* #:*vk-mem-bits* #:*vk-dispatches* #:*vk-last-pipe*
    #:*vk-recs-begun*
    #:present-open #:present-close #:present-poll #:present-video-mode
    #:present-picture #:present-picture-put #:present-show #:present-show-image
    #:present-show-black #:present-shot
    #:present-raster-open #:present-raster-memory #:present-raster-put32
    #:present-raster-dispatch #:present-raster-recs-begin #:present-raster-hash-rgb))

(in-package :unit-vk)

(defparameter *vk-opened* 0)
(defparameter *vk-w* 0)
(defparameter *vk-h* 0)
(defparameter *vk-mode* 0)
(defparameter *vk-closed* 0)
(defparameter *vk-poll-val* 1)
(defparameter *vk-vid-w* 0)
(defparameter *vk-vid-h* 0)
(defparameter *vk-pic-w* 0)
(defparameter *vk-pic-h* 0)
(defparameter *vk-last-idx* 0)
(defparameter *vk-last-rgba* 0)
(defparameter *vk-shows* 0)
(defparameter *vk-shown-image* 0)
(defparameter *vk-blacks* 0)
(defparameter *vk-shot-path* "")
(defparameter *vk-raster-w* 0)
(defparameter *vk-raster-h* 0)
(defparameter *vk-mem-bits* 0)
(defparameter *vk-dispatches* 0)
(defparameter *vk-last-pipe* 0)
(defparameter *vk-recs-begun* 0)

(defun present-open (width height mode)
  (declare (type u32 width height mode))
  (setq *vk-opened* (+ *vk-opened* 1) *vk-w* width *vk-h* height *vk-mode* mode)
  0)

(defun present-close ()
  (setq *vk-closed* (+ *vk-closed* 1))
  nil)

(defun present-poll () *vk-poll-val*)

(defun present-video-mode (width height aspect-w aspect-h)
  (declare (type u32 width height aspect-w aspect-h) (ignore aspect-w aspect-h))
  (setq *vk-vid-w* width *vk-vid-h* height)
  nil)

(defun present-picture (width height)
  (declare (type u32 width height))
  (setq *vk-pic-w* width *vk-pic-h* height)
  1)

(defun present-picture-put (i rgba)
  (declare (type u32 i rgba))
  (setq *vk-last-idx* i *vk-last-rgba* rgba)
  nil)

(defun present-show ()
  (setq *vk-shows* (+ *vk-shows* 1))
  nil)

(defun present-show-image (image)
  (declare (type u32 image))
  (setq *vk-shown-image* image)
  nil)

(defun present-show-black ()
  (setq *vk-blacks* (+ *vk-blacks* 1))
  nil)

(defun present-shot (path)
  (declare (type string path))
  (setq *vk-shot-path* path)
  0)

(defun present-raster-open (width height)
  (declare (type u32 width height))
  (setq *vk-raster-w* width *vk-raster-h* height)
  0)

(defun present-raster-memory (width height bits)
  (declare (type u32 width height bits))
  (setq *vk-raster-w* width *vk-raster-h* height *vk-mem-bits* bits)
  0)

(defun present-raster-put32 (at v)
  (declare (type u32 at v))
  (setq *vk-last-idx* at *vk-last-rgba* v)
  nil)

(defun present-raster-dispatch (pipeline at w h)
  (declare (type u64 pipeline) (type u32 at w h) (ignore at w h))
  (setq *vk-dispatches* (+ *vk-dispatches* 1) *vk-last-pipe* pipeline)
  nil)

(defun present-raster-recs-begin ()
  (setq *vk-recs-begun* (+ *vk-recs-begun* 1))
  1)

(defun present-raster-hash-rgb (image w h)
  (declare (type u32 image w h))
  (+ #x2000000000000000 (* image 10000) (* w 100) h))

;;; ---- Dispatch target packages --------------------------------------------------------------------

(defpackage :disp-single (:use :cl :core))
(defpackage :disp-multi (:use :cl :core))

(in-package :present)

(define-present-dispatch (:unit-sw) :target-pkg :disp-single)
(define-present-dispatch (:unit-sw :unit-vk) :target-pkg :disp-multi)

;;; ---- Self-checking test suite --------------------------------------------------------------------

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun iface-test-main ()
  ;; 1. Operation table completeness & metadata
  (check "families" *present-op-families* '(:open :picture :raster))
  (check "open op count" (length (present-family-ops :open)) 4)
  (check "picture op count" (length (present-family-ops :picture)) 7)
  (check "raster op count" (length (present-family-ops :raster)) 52)
  (check "total op count" (length *present-ops*) 63)

  (let ((op-open (present-find-op 'present-open))
        (op-put (present-find-op 'present-picture-put))
        (op-show-img (present-find-op 'present-show-image))
        (op-r-put16 (present-find-op 'present-raster-put16))
        (op-r-hash (present-find-op 'present-raster-hash-rgb)))
    (check "present-open family" (present-op-family op-open) :open)
    (check "present-open args" (present-op-args op-open) '((width u32) (height u32) (mode u32)))
    (check "present-open result" (present-op-result op-open) 's32)
    (check "present-open per-word" (present-op-per-word op-open) nil)
    (check "present-picture-put family" (present-op-family op-put) :picture)
    (check "present-picture-put per-word" (present-op-per-word op-put) t)
    (check "present-show-image family" (present-op-family op-show-img) :picture)
    (check "present-raster-put16 per-word" (present-op-per-word op-r-put16) t)
    (check "present-raster-hash-rgb result" (present-op-result op-r-hash) 'u64))

  ;; Every op has a valid family, well-formed (var type) args, and non-empty doc
  (let ((bad 0))
    (dolist (op *present-ops*)
      (unless (and (member (present-op-family op) *present-op-families*)
                   (stringp (present-op-doc op))
                   (> (length (present-op-doc op)) 0))
        (setq bad (+ bad 1)))
      (dolist (a (present-op-args op))
        (unless (and (consp a) (= (length a) 2) (symbolp (first a)))
          (setq bad (+ bad 1)))))
    (check "all ops well-formed" bad 0))

  ;; 2. Planner capability queries & "no form for this" refusal reason
  (check "sw supports present-open" (present-unit-supports-p :unit-sw 'present-open) t)
  (check "sw supports macro present-picture-put" (present-unit-supports-p :unit-sw 'present-picture-put) t)
  (check "sw reason present-open" (present-unit-unsupported-reason :unit-sw 'present-open) nil)
  (check "sw omits present-show-image" (present-unit-supports-p :unit-sw 'present-show-image) nil)
  (check "sw reason present-show-image" (present-unit-unsupported-reason :unit-sw 'present-show-image) "no form for this")
  (check "sw omits present-raster-recs-begin" (present-unit-supports-p :unit-sw 'present-raster-recs-begin) nil)
  (check "sw reason present-raster-recs-begin" (present-unit-unsupported-reason :unit-sw 'present-raster-recs-begin) "no form for this")
  (check "vk supports present-show-image" (present-unit-supports-p :unit-vk 'present-show-image) t)
  (check "vk reason present-show-image" (present-unit-unsupported-reason :unit-vk 'present-show-image) nil)
  (check "units supporting present-open" (present-units-supporting '(:unit-sw :unit-vk) 'present-open) '(:unit-sw :unit-vk))
  (check "units supporting present-show-image" (present-units-supporting '(:unit-sw :unit-vk) 'present-show-image) '(:unit-vk))
  (check "units supporting present-raster-recs-begin" (present-units-supporting '(:unit-sw :unit-vk) 'present-raster-recs-begin) '(:unit-vk))

  ;; 3. Single-unit direct alias generation (macroexpand-1 -> direct call, zero CASE)
  (let ((e-open (macroexpand-1 '(disp-single:present-open 640 480 2)))
        (e-put (macroexpand-1 '(disp-single:present-picture-put 5 #xFF00FF00)))
        (e-disp (macroexpand-1 '(disp-single:present-raster-dispatch 7 64 32 16))))
    (check "single-unit open expands to direct call" e-open '(unit-sw:present-open 640 480 2))
    (check "single-unit picture-put expands to direct call" e-put '(unit-sw:present-picture-put 5 #xFF00FF00))
    (check "single-unit dispatch expands to direct call" e-disp '(unit-sw:present-raster-dispatch 7 64 32 16)))

  (check "single-unit open executes directly" (disp-single:present-open 320 240 2) 0)
  (check "single-unit sw state updated" (list unit-sw:*sw-opened* unit-sw:*sw-w* unit-sw:*sw-h*) '(1 320 240))
  (disp-single:present-picture-put 11 #xDEADBEEF)
  (check "single-unit macro op executes" (list unit-sw:*sw-last-idx* unit-sw:*sw-last-rgba*) '(11 #xDEADBEEF))
  (check "single-unit omitted op refuses" (disp-single:present-show-image 9) nil)
  (check "single-unit refusal recorded" (list *present-refused-count* *present-last-refusal*) '(1 "no form for this"))

  ;; 4. Multi-unit CASE dispatch across :unit-sw (0) and :unit-vk (1) with independent state
  (setq *present-unit* 0)
  (check "multi unit 0 open" (disp-multi:present-open 640 480 1) 0)
  (check "multi unit 0 poll" (disp-multi:present-poll) 0)
  (check "multi unit 0 picture" (disp-multi:present-picture 160 120) 1)
  (disp-multi:present-picture-put 3 #x11223344)
  (disp-multi:present-show)
  (check "multi unit 0 raster-open" (disp-multi:present-raster-open 1024 512) 0)
  (disp-multi:present-raster-dispatch 99 128 64 64)
  (check "multi unit 0 hash-rgb" (disp-multi:present-raster-hash-rgb 2 16 8) (+ #x1000000000000000 21608))
  (check "multi unit 0 sw state"
         (list unit-sw:*sw-opened* unit-sw:*sw-w* unit-sw:*sw-shows* unit-sw:*sw-dispatches* unit-sw:*sw-last-pipe*)
         '(2 640 1 1 99))
  (check "multi unit 0 vk untouched"
         (list unit-vk:*vk-opened* unit-vk:*vk-shows* unit-vk:*vk-dispatches*)
         '(0 0 0))

  (setq *present-unit* 1)
  (check "multi unit 1 open" (disp-multi:present-open 1280 720 2) 0)
  (check "multi unit 1 poll" (disp-multi:present-poll) 1)
  (check "multi unit 1 picture" (disp-multi:present-picture 320 200) 1)
  (disp-multi:present-picture-put 7 #x55667788)
  (disp-multi:present-show-image 42)
  (check "multi unit 1 raster-open" (disp-multi:present-raster-open 2048 1024) 0)
  (check "multi unit 1 recs-begin" (disp-multi:present-raster-recs-begin) 1)
  (check "multi unit 1 hash-rgb" (disp-multi:present-raster-hash-rgb 2 16 8) (+ #x2000000000000000 21608))
  (check "multi unit 1 vk state"
         (list unit-vk:*vk-opened* unit-vk:*vk-w* unit-vk:*vk-shown-image* unit-vk:*vk-recs-begun*)
         '(1 1280 42 1))
  (check "multi unit 1 sw preserved"
         (list unit-sw:*sw-opened* unit-sw:*sw-w* unit-sw:*sw-last-rgba*)
         '(2 640 #x11223344))

  ;; 5. Multi-unit refusal when unit 0 omits an op, and out-of-range unit refusal
  (setq *present-unit* 0)
  (setq *present-last-refusal* "")
  (check "multi unit 0 omitted show-image returns nil" (disp-multi:present-show-image 77) nil)
  (check "multi unit 0 omitted show-image reason" (list *present-refused-count* *present-last-refusal*) '(2 "no form for this"))
  (setq *present-last-refusal* "")
  (check "multi unit 0 omitted recs-begin returns 0" (disp-multi:present-raster-recs-begin) 0)
  (check "multi unit 0 omitted recs-begin reason" (list *present-refused-count* *present-last-refusal*) '(3 "no form for this"))

  (setq *present-unit* 9)
  (setq *present-last-refusal* "")
  (check "multi invalid unit open returns -1" (disp-multi:present-open 100 100 2) -1)
  (check "multi invalid unit reason" (list *present-refused-count* *present-last-refusal*) '(4 "no form for this"))

  ;; Restore active unit
  (setq *present-unit* 0)
  nil)

(iface-test-main)
