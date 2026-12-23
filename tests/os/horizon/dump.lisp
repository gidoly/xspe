;; A game's NSP or XCI read in place (src/os/horizon/loader: keys.lisp, pfs.lisp, nca.lisp, dump.lisp), on the
;; synthetic dumps of mknsp.c (made-up keys; the ExeFS the fixtures', mkfix.cmake; a RomFS of two files; lib's
;; ciphers are held to known answers by lib_cipher, tests/lib/cipher.lisp):
;;   * Each dump loaded as the machine's IMAGE: the modules must be the fixture folder's, byte for byte where they
;;     are placed, and the RomFS read through the NCA must be mknsp's plain romfs.bin: game.nsp (the title key
;;     from its ticket; a bigger program of a higher title and a Control NCA beside it), the same with keys that
;;     only make the keys (derive.keys), notik.nsp (title.keys), game.xci and keyarea.xci (the key area's key), and
;;     game.nsp with update.nsp laid over it (its ExeFS has a fourth module; its RomFS romfs-upd.bin, read through
;;     its relocation table and its two generations of AES-CTR-EX).
;;   * The program made sparse: sparse.nsp's ExeFS read through its table (each part away from its place), its
;;     RomFS's header too, a part it does not hold read as the console reads it (zeros under the AES-CTR, said
;;     once); sparse0.nsp (none of its ExeFS) with update.nsp laid over it, the base's parts of romfs-upd.bin read
;;     through the sparse table.
;;   * Each refusal names what is missing: no prod.keys, no header key, a header key that is not the one, no
;;     titlekek_03, no title key (no ticket, no title.keys), a personalized ticket, a title key that is not the
;;     one (the section does not read as its hash says, a sparse table does not read as one), a sparse section the
;;     NCA holds none of (its update holds it).
;;   * After a load, no key is left in the staging area.
;; The paths are the reference store's (/nsp/...), so no path of the build is printed.
(in-package :os.horizon)

(defvar *fails* 0)

(defun check (what ok)
  (format t "~60A ~:[WRONG~;yes~]~%" what ok)
  (unless ok (incf *fails*)))

(defun real-bytes (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((bytes nil))
      (loop for b = (read-byte s nil nil) while b do (push b bytes))
      (nreverse bytes))))

;; the fixtures' files under /nsp and /exefs of the reference store
(dolist (f '("game.nsp" "notik.nsp" "personal.nsp" "game.xci" "keyarea.xci" "update.nsp" "sparse.nsp" "sparse0.nsp"
             "sparsenotik.nsp" "nsp.keys" "derive.keys" "nohdr.keys" "wrong.keys" "notkek.keys" "title.keys"
             "wrongtk.keys"))
  (ref-host-file-put (concatenate 'string "/nsp/" f) (real-bytes (concatenate 'string *fix-dir* "/nsp/" f))))
(dolist (f '("main.npdm" "rtld" "main" "subsdk0"))
  (ref-host-file-put (concatenate 'string "/exefs/" f) (real-bytes (concatenate 'string *fix-dir* "/exefs/" f))))
(defvar *romfs* (real-bytes (concatenate 'string *fix-dir* "/nsp/romfs.bin")))
(defvar *romfs-upd* (real-bytes (concatenate 'string *fix-dir* "/nsp/romfs-upd.bin")))

(defun stage-string (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    (values p (length s))))

(defun stage-bytes (list)
  (let ((p (stage-alloc (length list))))
    (loop for b in list for i from 0 do (mem-write 8 (+ p i) b))
    p))

(defun hex-bytes (s)
  (loop for i from 0 below (length s) by 2 collect (parse-integer s :start i :end (+ i 2) :radix 16)))

(defun bytes-at (p n) (loop for i below n collect (mem-read 8 (+ p i))))

(defun hex-of (list) (format nil "~{~2,'0x~}" list))

;;; ---- the dumps --------------------------------------------------------------------------

(defvar *folder-modules* nil)

(defun modules ()
  "the module table as (base size text text-size ro ro-size data data-size bss) lists, and each module's image"
  (loop for m below *mod-count*
        collect (list (aref *mod-base* m) (aref *mod-size* m) (aref *mod-text* m) (aref *mod-text-size* m)
                      (aref *mod-ro* m) (aref *mod-ro-size* m) (aref *mod-data* m) (aref *mod-data-size* m)
                      (aref *mod-bss* m)
                      (loop for i below (aref *mod-size* m) collect (wr8 (+ (aref *mod-base* m) i))))))

(defun load-image (image &key (keys "/nsp/nsp.keys") title update keys-option)
  "IMAGE loaded as the machine's main.lisp loads it -> its result; the keys files the platform finds are KEYS and
   TITLE, the --update file UPDATE, the --keys file KEYS-OPTION"
  (stage-reset)
  (setq *ref-nx-keys-paths* (list keys title))
  (multiple-value-bind (u un) (if update (stage-string update) (values 0 0))
    (multiple-value-bind (k kn) (if keys-option (stage-string keys-option) (values 0 0))
      (dump-options u un k kn 0 0)))
  (multiple-value-bind (p n) (stage-string image)
    (program-load-image p n)))

(defun staged-has (bytes)
  "T when the byte list BYTES is anywhere in the staging area used"
  (let ((n (length bytes)) (first (first bytes)))
    (loop for a from stage-base below (- *stage-top* n)
          thereis (and (= (mem-read 8 a) first) (equal (bytes-at a n) bytes)))))

(defun key-of-file (file name)
  "the key NAME of the reference's keys FILE, as bytes"
  (let* ((text (map 'string #'code-char (gethash file *ref-host-files*)))
         (at (search (concatenate 'string name " = ") text))
         (start (+ at (length name) 3))
         (end (position-if (lambda (c) (not (digit-char-p c 16))) text :start start)))
    (hex-bytes (subseq text start end))))

(defun romfs-bytes ()
  (let ((p (stage-alloc *dump-romfs-size*)))
    (if (/= (dump-romfs-read 0 p *dump-romfs-size*) 0) nil (bytes-at p *dump-romfs-size*))))

(stage-reset)
(multiple-value-bind (p n) (stage-string "/exefs")
  (format t "the fixture folder: ~D~%" (program-load-image p n)))
(setq *folder-modules* (modules))
(format t "  ~D modules, entry ~10,'0X~%" *mod-count* *program-entry*)

(defun loaded (what image &rest args)
  (format t "~A:~%" what)
  (let ((r (apply #'load-image image args)))
    (format t "  result ~D, kind ~D, ~D modules, title ~16,'0X~%" r *program-kind* *mod-count* *npdm-title*)
    (when (= r fmt-ok)
      (format t "  the program: title ~16,'0X, master key generation ~D, ~:[the key area's key~;a title key~]~%"
              (nca-title 0) (nca-gen 0) (nca-rights-p 0))
      (check "  the modules are the folder's, byte for byte" (equal (modules) *folder-modules*))
      (check "  the RomFS is romfs.bin" (equal (romfs-bytes) *romfs*)))
    r))

(loaded "game.nsp, nsp.keys" "/nsp/game.nsp")
(check "  no key left in the staging area"
       (notany #'staged-has (list (key-of-file "/nsp/nsp.keys" "header_key")
                                  (key-of-file "/nsp/nsp.keys" "titlekek_03")
                                  (key-of-file "/nsp/nsp.keys" "key_area_key_application_03"))))
(loaded "game.nsp, the keys made from derive.keys" "/nsp/game.nsp" :keys "/nsp/derive.keys")
(loaded "game.nsp, --keys nsp.keys over the platform's wrong.keys" "/nsp/game.nsp" :keys "/nsp/wrong.keys"
        :keys-option "/nsp/nsp.keys")
(loaded "notik.nsp, nsp.keys and title.keys" "/nsp/notik.nsp" :title "/nsp/title.keys")
(loaded "game.xci, nsp.keys" "/nsp/game.xci")
(loaded "keyarea.xci, nsp.keys" "/nsp/keyarea.xci")

(format t "game.nsp with update.nsp:~%")
(let ((r (load-image "/nsp/game.nsp" :update "/nsp/update.nsp")))
  (format t "  result ~D, ~D modules~%" r *mod-count*)
  (check "  the update's ExeFS: the folder's modules and a fourth"
         (and (= *mod-count* 4) (equal (subseq (modules) 0 3) *folder-modules*)))
  (format t "  the update: title ~16,'0X, its RomFS ~D bytes at ~X of its virtual section ~X bytes, ~D relocations, ~D counter runs~%"
          (nca-title 1) *dump-romfs-size* *dump-romfs-at* *bk-end* *bk-reloc-n* *bk-sub-n*)
  (check "  the RomFS is romfs-upd.bin" (equal (romfs-bytes) *romfs-upd*))
  (let ((p (stage-alloc 32)))
    (dump-romfs-read #x1F8 p 32)
    (format t "  across the update's runs (1F8h, 32 bytes): ~A~%" (hex-of (bytes-at p 32)))))

(format t "sparse.nsp, its ExeFS held, of its RomFS only what update.nsp reads:~%")
(let ((r (load-image "/nsp/sparse.nsp")))
  (format t "  result ~D, ~D modules~%" r *mod-count*)
  (check "  the modules are the folder's, byte for byte" (equal (modules) *folder-modules*))
  (let ((p (stage-alloc #x50)))
    (check "  the RomFS's header reads as romfs.bin's"
           (and (= (dump-romfs-read 0 p #x50) 0) (equal (bytes-at p #x50) (subseq *romfs* 0 #x50)))))
  (let ((all (romfs-bytes)))
    (check "  the whole RomFS reads, not romfs.bin where the NCA does not hold it (said)"
           (and all (not (equal all *romfs*)) (equal (subseq all 0 #x50) (subseq *romfs* 0 #x50))))))

(format t "sparse0.nsp, none of its ExeFS, with update.nsp:~%")
(let ((r (load-image "/nsp/sparse0.nsp" :update "/nsp/update.nsp")))
  (format t "  result ~D, ~D modules~%" r *mod-count*)
  (check "  the update's ExeFS: the folder's modules and a fourth"
         (and (= *mod-count* 4) (equal (subseq (modules) 0 3) *folder-modules*)))
  (check "  the RomFS is romfs-upd.bin, the base's parts through its sparse table" (equal (romfs-bytes) *romfs-upd*)))

(format t "the refusals:~%")
(format t "  result ~D~%" (load-image "/nsp/game.nsp" :keys nil))
(format t "  result ~D~%" (load-image "/nsp/game.nsp" :keys "/nsp/nohdr.keys"))
(format t "  result ~D~%" (load-image "/nsp/game.nsp" :keys "/nsp/wrong.keys"))
(format t "  result ~D~%" (load-image "/nsp/game.nsp" :keys "/nsp/notkek.keys"))
(format t "  result ~D~%" (load-image "/nsp/notik.nsp"))
(format t "  result ~D~%" (load-image "/nsp/personal.nsp"))
(format t "  result ~D~%" (load-image "/nsp/notik.nsp" :title "/nsp/wrongtk.keys"))
(format t "  result ~D~%" (load-image "/nsp/game.nsp" :keys "/nsp/no-such.keys"))
(format t "  result ~D~%" (load-image "/nsp/game.nsp" :keys-option "/nsp/no-such.keys"))
(format t "  result ~D~%" (load-image "/nsp/notik.nsp" :title "/nsp/no-such.keys"))
(format t "  result ~D~%" (load-image "/nsp/game.nsp" :update "/nsp/game.xci"))
(format t "  result ~D~%" (load-image "/nsp/sparse0.nsp"))
(format t "  result ~D~%" (load-image "/nsp/sparsenotik.nsp" :title "/nsp/wrongtk.keys"))

(format t "the states:~%")
(dolist (v '(*nca-key* *tik-key* *nca-aes-key-lo* *nca-aes-key-hi* *nca-aes-rk* *nca-aes-rk32*))
  (check (format nil "  ~(~A~), which has a key or its rounds, is in none" v) (member v core::*ctil-state-except*)))

(format t "~:[~D FAILED~;all checks pass~*~]~%" (= *fails* 0) *fails*)
