;; nn::os's locks and waits from A64 code: nnos.nro (nnos.s, made by
;; mkfix.cmake) loaded, its hooks installed, its main thread booted and run
;; to its ExitProcess, then what the install found and the words and
;; results the two threads wrote. The threads' handles are the kernel's
;; first two (main's, then B's).
(in-package :sys.horizon.nn)

(defun show-word (what v)
  (format t "~44A ~8,'0X~%" what v))

(ref-host-file-slurp (nnos-nro-path))
(stage-reset)
(kernel-reset)
(sys.horizon.ipc:ipc-reset)
(if (/= (program-load-nro (stage-nnos-nro) +nnos-nro-len+) fmt-ok)
    (format t "nnos.nro did not load~%")
    (let ((res (+ (aref *mod-base* 0) (aref *mod-data* 0))))
      (show-word "sites" (hook-install))
      (show-word "  aliases" *hook-aliases*)
      (sys.horizon.kernel::vm-boot +code-base+)
      (kernel-boot *program-entry* 0 +code-base+ 44 0)
      (show-word "main's handle" (aref *k-handle* 0))
      (kernel-run 10000000)
      (show-word "stop" *sched-stop*)
      (loop for (off what) in '((#x30 "CreateThread B") (#x34 "StartThread B")
                                (0 "the section's word while B waits")
                                (4 "B held the section")
                                (#xC "the section's word after the cv wait")
                                (#x10 "B acquired the semaphore")
                                (#x14 "B's TimedWait (timed out)")
                                (#x18 "the SdkMutex's word after it")
                                (#x1C "B's TrySend")
                                (#x20 "the message main received")
                                (#x28 "the event's word after main's wait"))
            do (show-word what (wr32 (+ res off))))
      (show-word "calls of the section's Enter"
                 (aref *hook-calls* (hook-select (hook-find (hook-fnv "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv") 62) 0)))))
