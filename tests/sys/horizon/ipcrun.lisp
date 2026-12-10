;; IPC from A64 code: ipc.nro (ipc.s, made by mkfix.cmake) loaded, its main
;; thread booted on the kernel and run to its ExitProcess, then the results
;; it wrote: svcConnectToNamedPort("sm:"), sm's RegisterClient and
;; GetServiceHandle("set"), set's GetLanguageCode, svcCloseHandle of both
;; sessions and a request on a closed one.
(in-package :sys.horizon.ipc)

(defun show-word (what v)
  (format t "~40A ~8,'0X~%" what v))

(ref-host-file-slurp (ipc-nro-path))
(stage-reset)
(kernel-reset)
(ipc-reset)
(if (/= (program-load-nro (stage-ipc-nro) +ipc-nro-len+) fmt-ok)
    (format t "ipc.nro did not load~%")
    (let ((res (+ (aref *mod-base* 0) (aref *mod-data* 0))))
      (sys.horizon.kernel::vm-boot +code-base+)
      (kernel-boot *program-entry* 0 +code-base+ 44 0)
      (kernel-run 10000000)
      (show-word "stop" *sched-stop*)
      (loop for (off what) in '((0 "ConnectToNamedPort sm:") (4 "  handle") (8 "RegisterClient: the SVC")
                                (12 "  the result") (16 "GetServiceHandle set: the SVC")
                                (20 "  the special header") (24 "  the handle") (28 "  the result")
                                (32 "GetLanguageCode: the SVC") (36 "  the result") (48 "CloseHandle set")
                                (52 "a request on it") (56 "CloseHandle sm"))
            do (show-word what (wr32 (+ res off))))
      (format t "~40A ~16,'0X~%" "  the language code" (wr64 (+ res 40)))
      (format t "sessions left: ~D~%" (loop for i below 64 count (= (aref *ses-used* i) 1)))))
