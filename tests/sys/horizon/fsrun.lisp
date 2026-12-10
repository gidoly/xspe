;; fsp-srv from A64 code: fsread.nro (fsread.s, made by mkfix.cmake) loaded,
;; its main thread booted on the kernel and run to its ExitProcess, then the
;; results it wrote: svcConnectToNamedPort("sm:"), sm's
;; GetServiceHandle("fsp-srv"), fsp-srv's OpenDataStorageByCurrentProcess,
;; three IStorage Reads (the RomFS's header, the first file's entry, that
;; file's data) and svcCloseHandle of the three sessions. The RomFS is made
;; from a synthetic romfs/ folder.
(in-package :sys.horizon.ipc)

(defun show-word (what v)
  (format t "~40A ~8,'0X~%" what v))

(ref-host-file-slurp (fs-nro-path))
(ref-host-file-put "/game/romfs/a.txt" (map 'list #'char-code "the first file"))
(ref-host-file-put "/game/romfs/b/c.txt" (map 'list #'char-code "c"))
(stage-reset)
(kernel-reset)
(ipc-reset)
(let ((p (stage-alloc 5)))
  (put-literal p "/game")
  (sys.horizon.fs:romfs-init p 5))
(if (/= (program-load-nro (stage-fs-nro) +fs-nro-len+) fmt-ok)
    (format t "fsread.nro did not load~%")
    (let ((res (+ (aref *mod-base* 0) (aref *mod-data* 0))))
      (sys.horizon.kernel::vm-boot +code-base+)
      (kernel-boot *program-entry* 0 +code-base+ 44 0)
      (kernel-run 10000000)
      (show-word "stop" *sched-stop*)
      (loop for (off what) in '((0 "ConnectToNamedPort sm:") (4 "GetServiceHandle fsp-srv: the SVC")
                                (8 "  the result") (12 "OpenDataStorageByCurrentProcess: the SVC")
                                (16 "  the result") (20 "Read the header: the SVC") (24 "  the result")
                                (28 "Read the first file's entry: the SVC") (32 "  the result")
                                (36 "Read its data: the SVC") (40 "  the result") (44 "  its size")
                                (48 "CloseHandle the storage") (52 "CloseHandle fsp-srv") (56 "CloseHandle sm"))
            do (show-word what (wr32 (+ res off))))
      (format t "the header:~{ ~16,'0X~}~%" (loop for i below 10 collect (wr64 (+ res #x40 (* 8 i)))))
      (format t "the entry: ~{~2,'0X~^ ~}~%" (loop for i below #x20 collect (wr8 (+ res #x90 i))))
      (format t "the data: ~S~%" (map 'string #'code-char (loop for i below (wr32 (+ res 44)) collect (wr8 (+ res #xb0 i)))))
      (format t "sessions left: ~D~%" (loop for i below 64 count (= (aref *ses-used* i) 1)))))
