;;;; gamedir.lisp - game folder and RomFS resolution with '/' and '\' host path separators.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.horizon.fs)

(defun stage-str (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    p))

(defun show-game-dir (s)
  (let* ((top *stage-top*)
         (n (length s))
         (p (stage-str s))
         (d (program-game-dir p n)))
    (format t "~S -> ~S (~D)~%"
            s
            (map 'string #'code-char (loop for i below *game-dir-len* collect (mem-read 8 (+ d i))))
            *game-dir-len*)
    (setq *stage-top* top)))

(defun show-exefs-file (dir trail-name content)
  (let* ((top *stage-top*)
         (d (stage-str dir))
         (nm (stage-str "main.npdm")))
    (ref-host-file-put trail-name content)
    (setq sys.horizon::*exefs-dump* 0
          sys.horizon::*exefs-dir* d
          sys.horizon::*exefs-dir-len* (length dir))
    (let ((f (sys.horizon::exefs-stage nm 9)))
      (format t "exefs-stage ~S -> ~D bytes~%" dir (if (= f 0) -1 sys.horizon::*staged-size*)))
    (setq *stage-top* top)))

(stage-reset)
(setq *program-kind* +program-exefs+)

(show-game-dir "/a/b/exefs")
(show-game-dir "/a/b/exefs/")
(show-game-dir "X:\\a\\b\\exefs")
(show-game-dir "X:\\a\\b\\exefs\\")
(show-game-dir "X:\\a/b\\exefs/")
(show-game-dir "/exefs")
(show-game-dir "Z:\\exefs")
(show-game-dir "Z:/exefs")
(show-game-dir "Z:\\exefs\\")
(show-game-dir "exefs")
(show-game-dir "exefs\\")
(show-game-dir "")

(show-exefs-file "Z:\\game\\exefs" "Z:\\game\\exefs/main.npdm" '(1 2 3 4 5))
(show-exefs-file "Z:\\trail\\exefs\\" "Z:\\trail\\exefs\\main.npdm" '(6 7 8))

;; end-to-end program-game-dir -> romfs-init from romfs/ and root romfs.bin
(ref-host-file-put "X:\\win\\game/romfs/hello.txt" '(10 20 30 40))
(let* ((top *stage-top*)
       (exefs "X:\\win\\game\\exefs")
       (p (stage-str exefs))
       (d (program-game-dir p (length exefs))))
  (romfs-init d *game-dir-len*)
  (format t "built kind ~D, ~D folders, ~D files, ~D bytes~%"
          *romfs-kind* *romfs-dirs* *romfs-files* *romfs-size*)
  (setq *stage-top* top))

(ref-host-file-put "Z:\\romfs.bin" '(11 22 33 44 55 66))
(let* ((top *stage-top*)
       (exefs "Z:\\exefs\\")
       (p (stage-str exefs))
       (d (program-game-dir p (length exefs))))
  (romfs-init d *game-dir-len*)
  (format t "root-bin kind ~D, ~D bytes~%" *romfs-kind* *romfs-size*)
  (setq *stage-top* top))

(ref-host-file-put "Z:\\sz/empty.bin" nil)
(ref-host-file-put "Z:\\sz/four.bin" '(1 2 3 4))
(ref-host-file-put "Z:\\sz/sub/x" '(9))
(let* ((top *stage-top*)
       (p (stage-str "Z:\\sz")))
  (format t "dirent-size empty ~D four ~D dir ~D oob ~D~%"
          (host-file-dirent-size p 5 0)
          (host-file-dirent-size p 5 1)
          (host-file-dirent-size p 5 2)
          (host-file-dirent-size p 5 3))
  (setq *stage-top* top))
