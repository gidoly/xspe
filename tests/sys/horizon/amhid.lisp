;; am and hid from A64 code: amhid.nro (amhid.s, made by mkfix.cmake)
;; loaded, its main thread booted on the kernel and run to its ExitProcess,
;; then the results it wrote: sm's GetServiceHandle("appletOE"),
;; OpenApplicationProxy, GetCommonStateGetter, GetEventHandle, a wait on the
;; event, two ReceiveMessage, GetCurrentFocusState, GetOperationMode, sm's
;; GetServiceHandle("hid"), CreateAppletResource, GetSharedMemoryHandle,
;; svcMapSharedMemory, SetSupportedNpadStyleSet, SetSupportedNpadIdType,
;; then what Npad No1 holds in the mapped memory, the unmap and the closes.
;; The host's pad is the test's own (HID slot 0 of the reference state): connected, with its right face button
;; (A) held from the start, so the reset's two samples have it.
(in-package :sys.horizon.ipc)

(ref-hid-set 0 (ash 1 13))

(defun show-word (what v)
  (format t "~44A ~8,'0X~%" what v))

(ref-host-file-slurp (amhid-nro-path))
(stage-reset)
(kernel-reset)
(ipc-reset)
(if (/= (program-load-nro (stage-amhid-nro) +amhid-nro-len+) fmt-ok)
    (format t "amhid.nro did not load~%")
    (let ((res (+ (aref *mod-base* 0) (aref *mod-data* 0))))
      (sys.horizon.kernel::vm-boot +code-base+)
      (kernel-boot *program-entry* 0 +code-base+ 44 0)
      (kernel-run 10000000)
      (show-word "stop" *sched-stop*)
      (loop for (off what) in '((0 "ConnectToNamedPort sm:") (4 "GetServiceHandle appletOE: the SVC")
                                (8 "  the result") (12 "OpenApplicationProxy: the SVC") (16 "  the result")
                                (20 "GetCommonStateGetter: the SVC") (24 "  the result")
                                (28 "GetEventHandle: the SVC") (32 "  the result")
                                (36 "WaitSynchronization on the event")
                                (40 "ReceiveMessage: the result") (44 "  the message")
                                (48 "ReceiveMessage: the result") (52 "  the message")
                                (56 "GetCurrentFocusState: the result") (60 "  the state")
                                (64 "GetOperationMode: the result") (68 "  the mode")
                                (72 "GetServiceHandle hid: the SVC") (76 "  the result")
                                (80 "CreateAppletResource: the SVC") (84 "  the result")
                                (88 "GetSharedMemoryHandle: the SVC") (92 "  the result")
                                (96 "MapSharedMemory")
                                (100 "SetSupportedNpadStyleSet: the SVC") (104 "  the result")
                                (108 "SetSupportedNpadIdType: the SVC") (112 "  the result")
                                (116 "Npad No1's style") (120 "  the full-key ring's tail")
                                (124 "  the latest state's sampling number") (128 "  its buttons")
                                (132 "  its attributes") (136 "UnmapSharedMemory")
                                (140 "CloseHandle the shared memory") (144 "CloseHandle IAppletResource")
                                (148 "CloseHandle hid") (152 "CloseHandle the event")
                                (156 "CloseHandle ICommonStateGetter") (160 "CloseHandle IApplicationProxy")
                                (164 "CloseHandle appletOE") (168 "CloseHandle sm"))
            do (show-word what (wr32 (+ res off))))
      (format t "the styles hid keeps: ~X, the ids: ~X~%" sys.horizon.service::*hid-styles-ok* sys.horizon.service::*hid-ids*)
      (format t "sessions left: ~D~%" (loop for i below 64 count (= (aref *ses-used* i) 1)))))
