;; A dump's RomFS from A64 code: fsread.nro (fsread.s, made by mkfix.cmake) run on the kernel to its ExitProcess
;; after mknsp.c's game.nsp was loaded (src/sys/horizon/loader/dump.lisp) and its RomFS mounted
;; (sys.horizon.fs:romfs-init-dump), as fsrun.lisp runs it on a folder's: sm, fsp-srv's
;; OpenDataStorageByCurrentProcess, the RomFS's header, its first file's entry and that file's data, each read from
;; the NCA and decrypted as fsp-srv asks for it. Then the same with update.nsp laid over it: the file's data is the
;; update's. First, mknsp's RomFS is held to src/sys/horizon/fs/romfs.lisp's build of the same two files.
(in-package :sys.horizon.ipc)

(defun show-word (what v)
  (format t "~40A ~8,'0X~%" what v))

(defun real-bytes (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((bytes nil))
      (loop for b = (read-byte s nil nil) while b do (push b bytes))
      (nreverse bytes))))

(dolist (f '("game.nsp" "update.nsp" "nsp.keys"))
  (ref-host-file-put (concatenate 'string "/nsp/" f)
                     (real-bytes (concatenate 'string sys.horizon::*fix-dir* "/nsp/" f))))
(ref-host-file-slurp (fs-nro-path))
(ref-host-file-put "/game/romfs/a.txt" (map 'list #'char-code "the first file"))
(ref-host-file-put "/game/romfs/b/c.txt" (map 'list #'char-code "c"))
(setq *ref-nx-keys-paths* (list "/nsp/nsp.keys" nil))

(defun stage-string (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    (values p (length s))))

(defun romfs-image ()
  "the mounted RomFS, read whole through romfs-read into the wide space"
  (let ((at (+ +code-base+ #x400000)))
    (sys.horizon.fs:romfs-read 0 at sys.horizon.fs:*romfs-size*)
    (loop for i below sys.horizon.fs:*romfs-size* collect (wr8 (+ at i)))))

(stage-reset)
(multiple-value-bind (p n) (stage-string "/game")
  (sys.horizon.fs:romfs-init p n))
(defvar *built* (romfs-image))
(format t "mknsp's romfs.bin is romfs.lisp's build of the same files: ~:[no~;yes~]~%"
        (equal *built* (real-bytes (concatenate 'string sys.horizon::*fix-dir* "/nsp/romfs.bin"))))

(defvar *updated* (real-bytes (concatenate 'string sys.horizon::*fix-dir* "/nsp/romfs-upd.bin")))

(defun run-fsread (update expected)
  (stage-reset)
  (kernel-reset)
  (ipc-reset)
  (multiple-value-bind (u un) (if update (stage-string update) (values 0 0))
    (dump-options u un 0 0 0 0))
  (multiple-value-bind (p n) (stage-string "/nsp/game.nsp")
    (format t "game.nsp~:[~; with ~:*~A~]: ~D~%" update (program-load-image p n)))
  (sys.horizon.fs:romfs-init-dump)
  (format t "the RomFS read whole is ~:[NOT ~;~]~A~%" (equal (romfs-image) expected)
          (if update "romfs-upd.bin" "the folder's build"))
  (if (/= (program-load-nro (stage-fs-nro) +fs-nro-len+) fmt-ok)
      (format t "fsread.nro did not load~%")
      (let ((res (+ (aref *mod-base* 0) (aref *mod-data* 0))))
        (sys.horizon.kernel::vm-boot +code-base+)
        (kernel-boot *program-entry* 0 +code-base+ 44 0)
        (kernel-run 10000000)
        (show-word "stop" *sched-stop*)
        (loop for (off what) in '((8 "GetServiceHandle fsp-srv") (16 "OpenDataStorageByCurrentProcess")
                                  (24 "Read the header") (32 "Read the first file's entry") (40 "Read its data")
                                  (44 "  its size"))
              do (show-word what (wr32 (+ res off))))
        (format t "the entry: ~{~2,'0X~^ ~}~%" (loop for i below #x20 collect (wr8 (+ res #x90 i))))
        (format t "the data: ~S~%"
                (map 'string #'code-char (loop for i below (wr32 (+ res 44)) collect (wr8 (+ res #xb0 i)))))
        (format t "sessions left: ~D~%" (loop for i below 64 count (= (aref *ses-used* i) 1))))))

(run-fsread nil *built*)
(run-fsread "/nsp/update.nsp" *updated*)
