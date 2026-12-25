;;;; hidpath.lisp - input paths: what each host delivers, and the path the build solves from it to a guest's device.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hid.md, "Paths". The abstract HID state (hid.lisp, tools/ctil/resolute/hid/hid.h) is one possible path,
;;;; not the only one. Each input host describes here what it delivers, for each device: the form (a :stream of
;;;; raw bytes in an encoding, :events of usages, or the abstract :sample row), the encoding, the host function
;;;; that reads it, and the price of its host-side C for each event. Each guest device describes what it consumes
;;;; and offers its candidate paths (dev.input.ps2's KBC-HOST-KEYS: :struct, :event, :decode, :direct). At macroexpansion
;;;; HID-PATH-CHOOSE keeps the candidates that this build's host can feed, that no forced choice excludes and whose
;;;; proof holds, prices each on the build's CPU cost model, and takes the cheapest (ties: the least memory, then
;;;; the fewest queue hops). The choice is a constant of the build: the code of the other paths is not made.
;;;;
;;;; The pad script's layer (hid.c with CTIL_HID_SCRIPT: the unix and win32 platforms, not dos) writes slot 0 of the
;;;; abstract state and queues usage events, so on those platforms a device fed from the keyboard must also take
;;;; usage events, and slot 0 of a pad stays the abstract row: the script forces these (HID-SCRIPT-LAYER-P). A test
;;;; build forces a path with XSPE_HID_PATHS (the build model's :hid-paths, cmake/switch.cmake).
;;;;
;;;; The rows of *HID-SOURCES* are data for the input hostisas (src/hostisa/input/<host>.lisp, docs/hostisa.md),
;;;; which schedule the pump; this file only chooses what is between the host's data and the guest's device.

(in-package :lib)

;;; ---- the host's raw keyboard stream (dos: the 8042's bytes, set 1) ----

(defvar *ref-kbd-bytes* nil "Reference only: the host keyboard's raw bytes still to come, oldest first")

;; the next byte of the host keyboard's raw stream (its encoding: *HID-SOURCES*' :stream row), #x100 when none
;; waits. Only a host with a :stream row has bytes; the others always give #x100
(defhost host-kbd-byte () u32
  (if *ref-kbd-bytes* (pop *ref-kbd-bytes*) #x100))

;; a byte into the host keyboard's own decoder as if the keyboard had sent it (dos: hiddos.c's set-1 decoder, its
;; key array and event queue): the tests' injection on a platform with no pad script; a no-op elsewhere
(defhost host-kbd-feed ((b u32)) nil
  (setq *ref-kbd-bytes* (append *ref-kbd-bytes* (list (logand b #xFF))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;;; ---- what each input host delivers ----
  ;;;
  ;;; (host (device form encoding reader :ops ((class . n) ...) :doc "...") ...)
  ;;;   form      :stream (raw bytes, read one by one), :events (usage events, oldest first: HOST-KEY-EVENT),
  ;;;             :sample (the abstract slot row: HOST-HID-SAMPLE, HOST-HID-AXIS, HOST-HID-KEY)
  ;;;   encoding  :pc-set1 (a PC keyboard's scan code set 1 [KEYCODEMAPDB], as the 8042 translates it), :usage
  ;;;             ([HID-UT] page 07h), :abstract (hid.lisp's buttons and axes)
  ;;;   ops       the host side's work for 10 key events, in the cost models' classes (and HID-OPS-PRICE's extra
  ;;;             ones): the instructions executed, traced in the i486 code clang -O2 -march=i486 makes (FreeBSD
  ;;;             clang 19.1.7, 2026-12-09, via the retired i486ops harness); a row without :ops is not measured
  ;;;             and costs nothing here
  (defparameter *hid-sources*
    '((:dos
       (:keyboard :stream :pc-set1 host-kbd-byte
        :ops ((:alu . 130) (:br . 28) (:brnt . 3) (:call . 15) (:lea . 13) (:movx . 40) (:pop . 7) (:push . 7)
              (:ret . 15) (:shift . 13) (:store . 13))
        :doc "the loader's IRQ 1 ring of the 8042's bytes (X_KBREAD), raw: hiddos.c host_kbd_byte")
       (:keyboard :events :usage host-key-event
        :ops ((:alu . 732) (:br . 88) (:brnt . 53) (:call . 25) (:div32 . 47) (:imul . 47) (:jmp . 48) (:lea . 25)
              (:load . 148) (:movx . 68) (:mulx . 47) (:other . 27) (:pop . 98) (:push . 192) (:ret . 50)
              (:setcc . 10) (:shift . 20) (:store . 77))
        :doc "the same bytes decoded by hiddos.c (kb_byte: set 1 to usages, the key array, the event queue), then
              host_key_event's queue")
       (:keyboard :sample :abstract host-hid-key :doc "the decoded keys down, hiddos.c's kb_down read in place")
       (:pad :sample :abstract host-hid-sample
        :doc "the gameport and the keyboard as a pad, into the abstract row"))
      (:sdl3
       (:keyboard :events :usage host-key-event :doc "SDL's key events by scancode = usage")
       (:keyboard :sample :abstract host-hid-key :doc "SDL_GetKeyboardState's array, in place")
       (:pad :sample :abstract host-hid-sample :doc "SDL's gamepads, read button by button into the abstract row"))
      (:x11_raw (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:x11_raw_xi2 (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:x11_raw_core (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:x11_xinput (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:x11_core (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:rawinput (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:rawinput_hid (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample
                  :doc "Win32 Raw Input RIM_TYPEHID parsed via hidparse (HidP_*) on the win_raw pump thread"))
      (:rawinput_hid_xinput (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample
                  :doc "Win32 Raw Input HID gamepads composed with XInput (slots 0..3 + non-XInput HID pads)"))
      (:rawinput_xinput (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:rawinput_xinput_dll (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:evdev (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:ainput (:keyboard :events :usage host-key-event) (:keyboard :sample :abstract host-hid-key)
                 (:pad :sample :abstract host-hid-sample))
      (:none (:keyboard :events :usage host-key-event :doc "the pad script's key events alone")
             (:keyboard :sample :abstract host-hid-key :doc "the pad script's keys down")
             (:pad :sample :abstract host-hid-sample))))

  (defun hid-build-prop (key default)
    (getf (find-model 'core::build nil) key default))

  (defun hid-input-host ()
    "this build's input host (XSPE_INPUT_HOST as configure resolved it); :none without a build model"
    (hid-build-prop :input-host :none))

  (defun hid-script-layer-p ()
    "T when the platform has the pad script's layer (hid.c's CTIL_HID_SCRIPT: unix and win32, not dos)"
    (not (eq (hid-build-prop :platform :unix) :dos)))

  (defun hid-host-delivers (device form encoding &optional (host (hid-input-host)))
    "the row of *HID-SOURCES* by which HOST delivers DEVICE as FORM in ENCODING, or nil"
    (find-if (lambda (r) (and (eq (first r) device) (eq (second r) form) (eq (third r) encoding)))
             (cdr (assoc host *hid-sources*))))

  ;;; ---- prices ----
  ;;;
  ;;; A path's work for 10 events is a list of (class . count) in the cost models' classes; its price for one event
  ;;; is the sum of count x the class's reciprocal throughput on the build's CPU cost model (core's *COST-CPU*,
  ;;; XSPE_COST_CPU), or on MODEL, over 10, rounded. The classes the models have no row for are
  ;;; *HID-EXTRA-CYCLES*' ([I486PRM] appendix E as measured for the i486 ops tables *(unverified: from memory)*): a CALL, a
  ;;; RET, MOVZX/MOVSX, PUSH, POP, a branch not taken, JMP, an instruction of no class; else 1.

  (defparameter *hid-extra-cycles*
    '((:call . 3) (:ret . 5) (:movx . 3) (:push . 1) (:pop . 1) (:brnt . 1) (:jmp . 3) (:other . 2)))

  (defun hid-ops-price (ops &optional model)
    (let ((m (find-cost-model (or model *cost-cpu* 'generic-cpu) nil)) (sum 0))
      (dolist (o ops (round sum 10))
        (let* ((x (assoc (car o) *hid-extra-cycles*))
               (e (and m (not x) (cost-class-entry m (car o))))
               (each (cond (x (cdr x)) (e (cost-rtp e)) (t 1))))
          (setq sum (+ sum (* (cdr o) each)))))))

  (defun hid-ops-add (&rest lists)
    (let ((r nil))
      (dolist (l lists r)
        (dolist (o l)
          (let ((e (assoc (car o) r)))
            (if e (setf (cdr e) (+ (cdr e) (cdr o))) (setq r (append r (list (cons (car o) (cdr o)))))))))))

  ;;; ---- the choice ----
  ;;;
  ;;; A candidate: (:path P :needs (form encoding) [:from device] :ops ops :mem bytes :hops n :script-ok t when it
  ;;; also takes the script's usage events [:refused why]). Its proof is a test's (SAT, as DEFHID-PAD's transforms'). HID-PATH-CHOOSE -> the chosen candidate; every
  ;;; decision is kept in *HID-PATH-DECISIONS* (device, the candidates priced, the choice and why), for the tests
  ;;; and the kit's report.

  (defvar *hid-path-decisions* nil "((device sink choice priced) ...), the newest first")

  (defun hid-path-forced (device)
    (cdr (assoc device (hid-build-prop :hid-paths nil))))

  (defun hid-path-price-of (device c host model script)
    "C priced for HOST: (path price why), price nil when it cannot be taken; C's :from names the source's device
     when it is not DEVICE (a pad fed from the keyboard)"
    (let* ((needs (getf c :needs))
           (row (hid-host-delivers (getf c :from device) (first needs) (second needs) host))
           (forced (hid-path-forced device)))
      (cond ((null row) (list (getf c :path) nil (format nil "~(~a~) delivers no ~(~a~) ~(~a~)" host (first needs)
                                                           (second needs))))
            ((and forced (not (eq forced (getf c :path))))
             (list (getf c :path) nil (format nil "XSPE_HID_PATHS forces ~(~a~)" forced)))
            ((and script (not (getf c :script-ok)))
             (list (getf c :path) nil "the pad script's layer needs usage events or the abstract row"))
            ((getf c :refused) (list (getf c :path) nil (getf c :refused)))
            (t (list (getf c :path)
                     (hid-ops-price (hid-ops-add (getf row :ops) (getf c :ops)) model)
                     "")))))

  (defun hid-path-choose (device sink candidates &key (host (hid-input-host)) model (script (hid-script-layer-p)))
    "the cheapest candidate of SINK (a guest device's name) for DEVICE that this build can take"
    (let* ((priced (mapcar (lambda (c) (append (hid-path-price-of device c host model script) (list c))) candidates))
           (ok (remove nil priced :key #'second))
           (best (first (sort (copy-list ok)
                              (lambda (a b)
                                (let ((ca (fourth a)) (cb (fourth b)))
                                  (cond ((/= (second a) (second b)) (< (second a) (second b)))
                                        ((/= (getf ca :mem 0) (getf cb :mem 0)) (< (getf ca :mem 0) (getf cb :mem 0)))
                                        (t (< (getf ca :hops 0) (getf cb :hops 0))))))))))
      (unless best
        (error "hid: no input path for ~(~a~) ~(~a~) on the ~(~a~) host: ~{~a~^; ~}" device sink host
               (mapcar (lambda (p) (format nil "~(~a~) ~a" (first p) (third p))) priced)))
      (push (list device sink (first best) (mapcar (lambda (p) (subseq p 0 3)) priced) host) *hid-path-decisions*)
      (fourth best)))

  (defun hid-path-report (&optional (stream t))
    "the decisions of this load, oldest first"
    (dolist (d (reverse *hid-path-decisions*))
      (format stream "~(~a~) ~(~a~) on ~(~a~): ~(~a~)~%" (first d) (second d) (fifth d) (third d))
      (dolist (p (fourth d))
        (format stream "  ~(~8a~) ~:[-~;~:*~d cycles~]~@[  (~a)~]~%" (first p) (second p)
                (and (plusp (length (third p))) (third p)))))))

;;; ---- a guest pad fed by a PC keyboard's bytes, with no abstract state ----
;;;
;;; The keyboard as a pad (hidkeys.lisp's HID-SOLVE-KEYPAD: a key -> an abstract control) composed with a guest pad's
;;; solve (DEFHID-PAD: an abstract control -> a guest control and its bit) and the host's decode (hidpc.lisp): each
;;; set-1 make or break sets or clears one guest bit. The table is the build's; tests prove it by SAT against the
;;; composition through the pad's own transform (tests/sys/nes/hidpad.lisp). It holds while each guest bit is fed
;;; by one key at most (then the bits are a function of the keys down) and only through an abstract button: a guest
;;; control served by a stick (the keyboard's keys move an axis) or an active-low bit is not composed.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *hid-keypad-cache* nil)

  (defun hid-keypad-bits ()
    "a 256-vector: usage -> the abstract button bit + 1 the keyboard-as-pad gives it, 0 none (the solve's, cached)"
    (or *hid-keypad-cache*
        (let ((v (make-array 256 :initial-element 0)))
          (dolist (p (hid-solve-keypad))
            (let ((a (hid-control (cdr p))))
              (case (second a)
                (:button (setf (aref v (car p)) (+ 1 (third a))))
                (:trigger (setf (aref v (car p)) (+ 1 (car (third a))))))))
          (setq *hid-keypad-cache* v))))

  (defun hid-pad-kbd-refusal (name)
    "why the guest pad NAME cannot be fed straight from the keyboard's bytes, or nil"
    (let ((fed (make-array 64 :initial-element 0)) (kb (hid-keypad-bits)))
      (dolist (gm (hid-pad-map name))
        (let* ((g (cdr (hid-pad-control name (car gm)))) (a (cdr gm)))
          (cond ((null a))
                ((getf g :low) (return-from hid-pad-kbd-refusal (format nil "~(~a~) is active low" (car gm))))
                ((not (member (second a) '(:button :trigger)))
                 (when (getf g :bit)
                   (return-from hid-pad-kbd-refusal
                     (format nil "~(~a~) is served by ~(~a~), an axis the keys move" (car gm) (first a))))))))
      (dotimes (u 256)
        (unless (= (aref kb u) 0)
          (let ((g (hid-pad-guest-bit name (- (aref kb u) 1))))
            (when g (incf (aref fed g))))))
      (dotimes (i 64)
        (when (> (aref fed i) 1) (return-from hid-pad-kbd-refusal (format nil "bit ~d is fed by ~d keys" i (aref fed i)))))
      nil))

  (defun hid-pad-guest-bit (name abit)
    "the guest bit of pad NAME that the abstract button bit ABIT serves, or nil"
    (dolist (gm (hid-pad-map name))
      (let* ((g (cdr (hid-pad-control name (car gm)))) (a (cdr gm)))
        (when (and a (getf g :bit)
                   (= abit (case (second a) (:button (third a)) (:trigger (car (third a))) (t -1))))
          (return (getf g :bit))))))

  (defun hid-pad-kbd-table (name)
    "for the guest pad NAME: a 512-vector, E0h seen x 256 + a set-1 byte -> the guest bit + 1 its make sets and its
     break clears, 0 none (a reply, a key with no usage, a key the pad does not take)"
    (let ((v (make-array 512 :initial-element 0)) (inv (hid-set1-inverse)) (kb (hid-keypad-bits)))
      (dotimes (e0 2 v)
        (dotimes (b 256)
          (unless (or (member b *hid-set1-replies*) (= b #xE0) (= b #xE1))
            (let* ((u (aref inv (+ (* e0 128) (logand b #x7F))))
                   (g (and (/= u 0) (/= (aref kb u) 0) (hid-pad-guest-bit name (- (aref kb u) 1)))))
              (when g (setf (aref v (+ (* e0 256) b)) (+ g 1))))))))))

;; (hid-pad-kbd-byte TABLE ST PAD B): byte B of the host's set-1 stream onto the guest pad's buttons in the place
;; PAD, by TABLE (a variable holding HID-PAD-KBD-TABLE's vector), the prefix state in the place ST
(defmacro hid-pad-kbd-byte (table st pad b)
  (let ((u (gensym "U")) (down (gensym "DOWN")) (k (gensym "K")))
    `(hid-set1-step ,st ,b (,u ,down)
       (let ((,k (aref ,table ,u)))
         (declare (type u32 ,k))
         (unless (= ,k 0)
           (setf ,pad (if (= ,down 1)
                          (logior ,pad (ash 1 (- ,k 1)))
                          (logand ,pad (wrap 32 (lognot (ash 1 (- ,k 1))))))))))))
