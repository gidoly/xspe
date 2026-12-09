;; svcGetInfo (src/sys/horizon/kernel/info.lisp) on thread 0's registers, as the A64 code calls it, with the
;; machine's parameters: horizon_getinfo the Switch's (src/sys/horizon/params.lisp, the answers of
;; infonx.lisp), ounce_getinfo the Switch 2's (src/sys/ounce/params.lisp, tests/sys/ounce/info.lisp). The
;; NPDM says 16 MiB of system resource and a program id. Then the refusals in ScarletNX's order (svc_mem.c,
;; svc_get_info): a subtype, then a handle other than the process's; and an id that ScarletNX does not
;; answer, InvalidEnumValue. Then RandomEntropy (11) and its refusals, and the ids that ask of the system or a
;; thread (svc_mem.c, svc.c's get_info). Each line: the call, its result and its value.
(in-package :sys.horizon.kernel)

(defvar *fails* 0)
(defun cpu0 () (aref *k-cpu* 0))
(defun x (i) (aref (a64-x (cpu0)) i))
(defun get-info (id handle subtype)
  "GetInfo ID of HANDLE with SUBTYPE: X1 the id, X2 the handle, X3 the subtype -> (result value)"
  (setf (aref (a64-x (cpu0)) 1) id (aref (a64-x (cpu0)) 2) handle (aref (a64-x (cpu0)) 3) subtype)
  (svc-get-info (cpu0))
  (list (x 0) (x 1)))

(kernel-reset)
(setq *thr-current* 0)
(setq *npdm-sysres* #x1000000 *npdm-title* #x0100000000010000)

(dolist (w *info-want*)
  (destructuring-bind (id want) w
    (destructuring-bind (r v) (get-info id #xFFFF8001 0)
      (format t "GetInfo ~2D: ~X ~16,'0X~:[  WRONG, want 0 ~16,'0X~;~]~%" id r v (and (= r 0) (= v want)) want)
      (unless (and (= r 0) (= v want)) (incf *fails*)))))

(format t "a subtype: ~X~%" (first (get-info 5 #xFFFF8001 1)))
(format t "a thread's pseudo-handle: ~X~%" (first (get-info 5 #xFFFF8000 0)))
(format t "a subtype and a handle: ~X~%" (first (get-info 5 #xFFFF8000 1)))
(setq *k-todo* 0)
(format t "~&an id ScarletNX does not answer (27): ~X, the run stops: ~D~%" (first (get-info 27 #xFFFF8001 0)) *k-todo*)
;; RandomEntropy (11): no handle, subtypes 0 to 3. The virtual clock is 0 after the reset, so the words are
;; SplitMix64's first four from the state 0 [SPLITMIX], each with its low bit set:
;; E220A8397B1DCDAF 6E789E6AA1B965F5 06C45D188009454F F88BB8A8724C81ED (worked out apart from xspe)
(dolist (w '((0 #xE220A8397B1DCDAF) (1 #x6E789E6AA1B965F5) (2 #x06C45D188009454F) (3 #xF88BB8A8724C81ED)))
  (destructuring-bind (sub want) w
    (destructuring-bind (r v) (get-info 11 0 sub)
      (format t "~&GetInfo 11, subtype ~D: ~X ~16,'0X~:[  WRONG, want 0 ~16,'0X~;~]~%" sub r v
              (and (= r 0) (= v want)) want)
      (unless (and (= r 0) (= v want)) (incf *fails*)))))
(format t "~&GetInfo 11, subtype 4: ~X~%" (first (get-info 11 0 4)))
(format t "~&GetInfo 11, the process's handle: ~X~%" (first (get-info 11 #xFFFF8001 0)))
(defun show (what id handle subtype)
  (destructuring-bind (r v) (get-info id handle subtype)
    (format t "~&~A: ~X ~X~%" what r v)))
(show "DebuggerAttached (8)" 8 0 0)
(show "ResourceLimit (9), a handle" 9 0 0)
(show "ResourceLimit (9), the process's handle" 9 #xFFFF8001 0)
(show "ResourceLimit (9), a subtype" 9 0 1)
(show "IdleTickCount (10), core 3" 10 0 3)
(show "IdleTickCount (10), all" 10 0 #xFFFFFFFFFFFFFFFF)
(show "IdleTickCount (10), core 4" 10 0 4)
(show "IdleTickCount (10), core +cores+" 10 0 sys.horizon:+cores+)
(show "InitialProcessIdRange (19), 0" 19 0 0)
(show "InitialProcessIdRange (19), 1" 19 0 1)
(show "InitialProcessIdRange (19), 2" 19 0 2)
(format t "~&ThreadTickCount (25), the caller: ~X~%" (first (get-info 25 #xFFFF8000 #xFFFFFFFFFFFFFFFF)))
(format t "~&ThreadTickCount (0xF0000002), core 0: ~X~%" (first (get-info #xF0000002 #xFFFF8000 0)))
(show "ThreadTickCount (25), the process's handle" 25 #xFFFF8001 0)
(show "ThreadTickCount (25), core 4" 25 #xFFFF8000 4)
(show "ThreadTickCount (25), core +cores+" 25 #xFFFF8000 sys.horizon:+cores+)
(show "IsSvcPermitted (26), 0x36" 26 0 #x36)
(show "IsSvcPermitted (26), 0x35" 26 0 #x35)
(let ((h (second (get-info #xF0000001 0 0))))
  (format t "~&the current process (0xF0000001): a handle ~:[none~;given~]~%" (/= h 0))
  (show "GetInfo 2 of that handle" 2 h 0)
  (format t "~&closed: ~X~%" (handle-close h)))
(show "the current process (0xF0000001), a subtype" #xF0000001 0 1)
(format t "~D wrong~%" *fails*)
