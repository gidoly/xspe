;; nvntrace.lisp - the trace of the NVN lookups (*HORIZON-TRACE*, --log 4): src/sys/nx/nvn/hooks.lisp's
;; nvnBootstrapLoader and nvnDeviceGetProcAddress through src/os/horizon/nn/dispatch.lisp's HOOK-LOOKUP-TRACE,
;; and NVN-LOOKUPS-SAY (src/os/horizon/svc.lisp). The values to check by hand:
;;  - a lookup that gives a function has no line, and is counted;
;;  - a lookup that gives 0 has a line: the thread, the loader, the name, x30 with its module and offset, and
;;    why: "nvnNonExistentFunc" is in no hook; "putchar" is declared in nn/stubs/libc-fmt.lisp with no DEFHOOK body
;;    here (it runs its own code); a name at address 0; a free name when no site is free;
;;  - the module: "main" at 0x08000000, size 0x10000, so x30 0x08000204 is main+0x204, and 0x20000000 is in
;;    no module;
;;  - the counts' line comes one time: 3 gave a function, 5 gave 0;
;;  - the trace off: no line and no count, and each lookup gives the same address as with the trace on.
(in-package :os.horizon.nn)

(host-wmem-reserve 39)

(defconstant +base+ #x08000000)
(defconstant +names+ #x08008000)

(defun put-name (i text)
  "TEXT, NUL-terminated, at the I-th 64 bytes of +NAMES+ -> its address"
  (let ((a (+ +names+ (* i 64))))
    (loop for c across text for k from 0 do (ww8 (+ a k) (char-code c)))
    (ww8 (+ a (length text)) 0)
    a))

(defun from (lr) (setf (aref (a64-x (aref *k-cpu* 0)) 30) lr))

(defun show (what r) (format t "~A: ~X~%" what r))

(kernel-reset)
(setq *thr-current* 0)
(module-reset)
(let ((p (stage-alloc 8)))
  (dotimes (i 4) (mem-write 8 (+ p i) (char-code (char "main" i))))
  (setq *mod-count* 1)
  (os.horizon::module-clear 0)
  (setf (aref *mod-base* 0) +base+ (aref *mod-size* 0) #x10000 (aref *mod-name* 0) p (aref *mod-namelen* 0) 4))
(hook-install)

(defvar *gpa* (put-name 0 "nvnDeviceGetProcAddress"))
(defvar *th* (put-name 1 "nvnDeviceGetTextureHandle"))
(defvar *unk* (put-name 2 "nvnNonExistentFunc"))
(defvar *qpt* (put-name 3 "putchar"))
(defvar *ih* (put-name 4 "nvnDeviceGetImageHandle"))

;;; ---- the trace off: no line, no count ---------------------------------------------------------

(from (+ +base+ #x204))
(defvar *off-gpa* (sys.nx.nvn:nvn-bootstrap-loader *gpa*))
(defvar *off-th* (sys.nx.nvn:nvn-device-get-proc-address 0 *th*))
(defvar *off-unk* (sys.nx.nvn:nvn-device-get-proc-address 0 *unk*))
(defvar *off-qpt* (sys.nx.nvn:nvn-device-get-proc-address 0 *qpt*))
(show "the trace off: nvnDeviceGetProcAddress" *off-gpa*)
(show "the trace off: nvnDeviceGetTextureHandle" *off-th*)
(show "the trace off: nvnNonExistentFunc" *off-unk*)
(show "the trace off: putchar" *off-qpt*)
(nvn-lookups-say)
(show "the trace off: counted found" *nvn-found*)
(show "the trace off: counted 0" *nvn-zero*)

;;; ---- the trace on -----------------------------------------------------------------------------

(setq *horizon-trace* 1)
(show "nvnBootstrapLoader nvnDeviceGetProcAddress, no line" (sys.nx.nvn:nvn-bootstrap-loader *gpa*))
(show "the same address as with the trace off" (if (= (sys.nx.nvn:nvn-bootstrap-loader *gpa*) *off-gpa*) 1 0))
(show "nvnDeviceGetTextureHandle, the same address"
      (if (= (sys.nx.nvn:nvn-device-get-proc-address 0 *th*) *off-th*) 1 0))
(format t "nvnNonExistentFunc from main+0x204: no hook has the name~%")
(show "nvnNonExistentFunc" (sys.nx.nvn:nvn-device-get-proc-address 0 *unk*))
(format t "putchar from main+0x204: declared, no body~%")
(show "putchar" (sys.nx.nvn:nvn-device-get-proc-address 0 *qpt*))
(from #x20000000)
(format t "nvnBootstrapLoader of the name at 0, x30 in no module~%")
(show "no name" (sys.nx.nvn:nvn-bootstrap-loader 0))
(format t "nvnBootstrapLoader nvnNonExistentFunc, x30 in no module~%")
(show "nvnNonExistentFunc" (sys.nx.nvn:nvn-bootstrap-loader *unk*))
(let ((sites *hook-sites*))
  (setq *hook-sites* 1024)
  (format t "nvnDeviceGetImageHandle with each site taken: no hook site is free~%")
  (show "nvnDeviceGetImageHandle" (sys.nx.nvn:nvn-device-get-proc-address 0 *ih*))
  (setq *hook-sites* sites *hook-full* 0))

(format t "the counts, one time~%")
(nvn-lookups-say)
(nvn-lookups-say)
(show "counted found" *nvn-found*)
(show "counted 0" *nvn-zero*)
(setq *horizon-trace* 0)
