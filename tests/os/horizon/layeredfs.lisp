;;;; layeredfs.lisp - LayeredFS RomFS overlay tests (extracted, romfs.bin image, size changes, new files/dirs, multi-mod).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.fs)

(defvar *lf-fails* 0)
(defconstant +lf-buf+ #x09000000)

(defun lf-check (label got expected)
  (unless (= got expected)
    (incf *lf-fails*)
    (format t "FAIL ~A: got ~X want ~X~%" label got expected)))

(defun lf-stage-str (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    p))

(defun lf-str-bytes (s)
  (loop for c across s collect (char-code c)))

(defun lf-le32 (v off)
  (logior (aref v off)
          (ash (aref v (+ off 1)) 8)
          (ash (aref v (+ off 2)) 16)
          (ash (aref v (+ off 3)) 24)))

(defun lf-le64 (v off)
  (logior (lf-le32 v off) (ash (lf-le32 v (+ off 4)) 32)))

(defun lf-read-all ()
  "Read entire current RomFS image (*ROMFS-SIZE* bytes) via romfs-read -> octet vector."
  (let* ((sz *romfs-size*)
         (v (make-array sz :element-type '(unsigned-byte 8) :initial-element 0)))
    (lf-check "romfs-read-rc" (romfs-read 0 +lf-buf+ sz) 0)
    (dotimes (i sz) (setf (aref v i) (wr8 (+ +lf-buf+ i))))
    v))

(defun lf-name-eq (v off len s)
  (and (= len (length s))
       (loop for i below len always (= (aref v (+ off i)) (char-code (char s i))))))

(defun lf-lookup (v parts)
  "Walk RomFS image bytes V along path components PARTS (list of dir names + final file name).
   Returns (values data-offset size) or (values nil nil) if not found."
  (let* ((dtab (lf-le64 v 24))
         (ftab (lf-le64 v 56))
         (data (lf-le64 v 72))
         (dir-off 0))
    (loop for rem on parts do
      (let ((seg (car rem))
            (is-last (null (cdr rem))))
        (if is-last
            (let ((f (lf-le32 v (+ dtab dir-off 12))))
              (loop while (/= f #xFFFFFFFF) do
                (let ((nl (lf-le32 v (+ ftab f 28))))
                  (when (lf-name-eq v (+ ftab f #x20) nl seg)
                    (return-from lf-lookup
                      (values (+ data (lf-le64 v (+ ftab f 8)))
                              (lf-le64 v (+ ftab f 16))))))
                (setq f (lf-le32 v (+ ftab f 4))))
              (return-from lf-lookup (values nil nil)))
            (let ((c (lf-le32 v (+ dtab dir-off 8)))
                  (found nil))
              (loop while (and (/= c #xFFFFFFFF) (not found)) do
                (let ((nl (lf-le32 v (+ dtab c 20))))
                  (if (lf-name-eq v (+ dtab c #x18) nl seg)
                      (setq dir-off c found t)
                      (setq c (lf-le32 v (+ dtab c 4))))))
              (unless found (return-from lf-lookup (values nil nil)))))))))

(defun lf-check-file (label v parts expected-bytes)
  (multiple-value-bind (off sz) (lf-lookup v parts)
    (if (null off)
        (progn (incf *lf-fails*)
               (format t "FAIL ~A: path ~S not found~%" label parts))
        (progn
          (lf-check (format nil "~A-size" label) sz (length expected-bytes))
          (when (= sz (length expected-bytes))
            (loop for b in expected-bytes for i from 0 do
              (lf-check (format nil "~A-b~D" label i) (aref v (+ off i)) b)))))))

(defun lf-check-absent (label v parts)
  (multiple-value-bind (off sz) (lf-lookup v parts)
    (declare (ignore sz))
    (unless (null off)
      (incf *lf-fails*)
      (format t "FAIL ~A: path ~S unexpectedly present~%" label parts))))

(stage-reset)
(setq *fmt-verbose* 0)
(program-set-mod 0 0)

;;; Setup base extracted romfs/ and two mod layers
(ref-host-file-put "lf_game/romfs/keep.txt" (lf-str-bytes "BASE-KEEP"))
(ref-host-file-put "lf_game/romfs/grow.txt" (lf-str-bytes "OLD"))
(ref-host-file-put "lf_game/romfs/shrink.txt" (lf-str-bytes "LONG-ORIGINAL-CONTENT!"))
(ref-host-file-put "lf_game/romfs/sub/exist.bin" '(1 2 3))

(ref-host-file-put "lf_mod1/romfs/grow.txt" (lf-str-bytes "MUCH-LONGER-MOD-PAYLOAD-12345"))
(ref-host-file-put "lf_mod1/romfs/shrink.txt" (lf-str-bytes "TINY"))
(ref-host-file-put "lf_mod1/romfs/sub/added.txt" (lf-str-bytes "NEW-IN-EXIST-DIR"))
(ref-host-file-put "lf_mod1/romfs/newdir/deep/file.bin" '(#xDE #xAD #xBE #xEF))

(ref-host-file-put "lf_mod2/romfs/grow.txt" (lf-str-bytes "MOD2-WINS"))
(ref-host-file-put "lf_mod2/romfs/newdir/deep/second.bin" '(#xCA #xFE))

;;; 0. Build an unlayered base romfs.bin image from lf_game/romfs/ for Test 3
(let* ((top *stage-top*)
       (g (lf-stage-str "lf_game")))
  (romfs-init g 7)
  (lf-check "base-kind" *romfs-kind* +romfs-built+)
  (lf-check "base-layered" *romfs-layered* 0)
  (let ((base-img (lf-read-all)))
    (lf-check-file "base-grow" base-img '("grow.txt") (lf-str-bytes "OLD"))
    (lf-check-file "base-shrink" base-img '("shrink.txt") (lf-str-bytes "LONG-ORIGINAL-CONTENT!"))
    (ref-host-file-put "lf_img/romfs.bin" base-img))
  (setq *stage-top* top))

;;; 1. Extracted romfs/ + single mod (grow, shrink + zero tail padding, new file in existing dir, new nested dir)
(let* ((top *stage-top*)
       (g (lf-stage-str "lf_game"))
       (m1 (lf-stage-str "lf_mod1")))
  (program-set-mod 0 0)
  (program-add-mod m1 7)
  (romfs-init g 7)
  (lf-check "t1-kind" *romfs-kind* +romfs-built+)
  (lf-check "t1-layered" *romfs-layered* 1)
  (let ((img (lf-read-all)))
    (lf-check-file "t1-keep" img '("keep.txt") (lf-str-bytes "BASE-KEEP"))
    (lf-check-file "t1-grow" img '("grow.txt") (lf-str-bytes "MUCH-LONGER-MOD-PAYLOAD-12345"))
    (lf-check-file "t1-shrink" img '("shrink.txt") (lf-str-bytes "TINY"))
    ;; verify no stale tail bytes after shrunk file up to 16-byte alignment
    (multiple-value-bind (soff ssz) (lf-lookup img '("shrink.txt"))
      (when (and soff (= ssz 4))
        (loop for k from 4 below 16 do
          (when (< (+ soff k) (length img))
            (lf-check "t1-shrink-pad" (aref img (+ soff k)) 0)))))
    (lf-check-file "t1-exist" img '("sub" "exist.bin") '(1 2 3))
    (lf-check-file "t1-added" img '("sub" "added.txt") (lf-str-bytes "NEW-IN-EXIST-DIR"))
    (lf-check-file "t1-newdir" img '("newdir" "deep" "file.bin") '(#xDE #xAD #xBE #xEF))
    (lf-check-absent "t1-absent" img '("newdir" "deep" "second.bin")))
  (setq *stage-top* top))

;;; 2. Extracted romfs/ + multi-mod precedence (mod1 + mod2 -> mod2 wins overlap, mod1 & base survive)
(let* ((top *stage-top*)
       (g (lf-stage-str "lf_game"))
       (m1 (lf-stage-str "lf_mod1"))
       (m2 (lf-stage-str "lf_mod2")))
  (program-set-mod 0 0)
  (program-add-mod m1 7)
  (program-add-mod m2 7)
  (romfs-init g 7)
  (lf-check "t2-kind" *romfs-kind* +romfs-built+)
  (lf-check "t2-layered" *romfs-layered* 1)
  (let ((img (lf-read-all)))
    (lf-check-file "t2-keep" img '("keep.txt") (lf-str-bytes "BASE-KEEP"))
    (lf-check-file "t2-mod2-wins" img '("grow.txt") (lf-str-bytes "MOD2-WINS"))
    (lf-check-file "t2-mod1-shrink" img '("shrink.txt") (lf-str-bytes "TINY"))
    (lf-check-file "t2-mod1-added" img '("sub" "added.txt") (lf-str-bytes "NEW-IN-EXIST-DIR"))
    (lf-check-file "t2-mod1-newdir" img '("newdir" "deep" "file.bin") '(#xDE #xAD #xBE #xEF))
    (lf-check-file "t2-mod2-newdir" img '("newdir" "deep" "second.bin") '(#xCA #xFE)))
  (setq *stage-top* top))

;;; 3. Base romfs.bin image: unlayered fast path (0 mods), then overlaid by mod1 + mod2
(let* ((top *stage-top*)
       (gi (lf-stage-str "lf_img"))
       (m1 (lf-stage-str "lf_mod1"))
       (m2 (lf-stage-str "lf_mod2")))
  ;; 3a. Fast path with no mods
  (program-set-mod 0 0)
  (romfs-init gi 6)
  (lf-check "t3a-kind" *romfs-kind* +romfs-image+)
  (lf-check "t3a-layered" *romfs-layered* 0)
  (let ((img (lf-read-all)))
    (lf-check-file "t3a-grow" img '("grow.txt") (lf-str-bytes "OLD"))
    (lf-check-file "t3a-keep" img '("keep.txt") (lf-str-bytes "BASE-KEEP")))
  ;; 3b. Overlaid by mod1 + mod2
  (program-add-mod m1 7)
  (program-add-mod m2 7)
  (romfs-init gi 6)
  (lf-check "t3b-kind" *romfs-kind* +romfs-built+)
  (lf-check "t3b-layered" *romfs-layered* 1)
  (let ((img (lf-read-all)))
    ;; untouched image-backed files
    (lf-check-file "t3b-img-keep" img '("keep.txt") (lf-str-bytes "BASE-KEEP"))
    (lf-check-file "t3b-img-exist" img '("sub" "exist.bin") '(1 2 3))
    ;; mod-replaced and mod-added files
    (lf-check-file "t3b-mod2-wins" img '("grow.txt") (lf-str-bytes "MOD2-WINS"))
    (lf-check-file "t3b-mod1-shrink" img '("shrink.txt") (lf-str-bytes "TINY"))
    (lf-check-file "t3b-mod1-added" img '("sub" "added.txt") (lf-str-bytes "NEW-IN-EXIST-DIR"))
    (lf-check-file "t3b-mod1-newdir" img '("newdir" "deep" "file.bin") '(#xDE #xAD #xBE #xEF))
    (lf-check-file "t3b-mod2-newdir" img '("newdir" "deep" "second.bin") '(#xCA #xFE)))
  (program-set-mod 0 0)
  (setq *stage-top* top))

(format t "horizon_layeredfs fails=~D~%" *lf-fails*)
(when (> *lf-fails* 0) (error "horizon_layeredfs failed"))
