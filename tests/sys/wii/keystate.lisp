;;;; keystate.lisp - a save state made with an encrypted disc's partition open has no key in it, and another run that loads it
;;;; reads the partition.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered only (keystate.cmake runs it once for each process). Both keys are made up here, by a rule and not as a table, which
;;;; would be in the state itself. What is printed is how often one of them was found, never a key.
;;;;   save IMAGE KIND ROOM --load-state STATE    the disc is mounted, its partition opened and read, and the state saved
;;;;   look STATE                                 counts the places in the file STATE where one of the keys stands
;;;;   load IMAGE KIND ROOM --load-state STATE    the disc is mounted, its partition left alone; STATE loaded, the partition read
;;;;   none IMAGE KIND ROOM --load-state STATE    the same without the user's common key
;;;; KIND: how IMAGE is stored: 0 as it is, 1 WIA, which has the partition decrypted and its key beside it. ROOM: the KiB that the
;;;; run takes from the stage first, so that its buffers lie elsewhere.

(in-package :sys.gc)

(define-state :packages (:sys.gc))      ; as main.lisp's, without the version, which is the run interface's
(define-host-setting "LOAD_STATE" "FILE" "the state's file, for this test's save and its load")
(defhost host-state-save () s32 -1)
(defhost host-state-load () s32 -1)

(defconstant disc-bytes #x68000)
(defconstant part-at #x50000)
(defconstant data-at #x58000)           ; two clusters

(defun key-octet (which i)
  "octet I of the made-up common key (WHICH 0) or title key (1)"
  (declare (type u32 which i))
  (logand (+ (* i (if (= which 0) 29 43)) (if (= which 0) #xC3 #x5B)) 255))
(defun plain-octet (at)
  "the partition's octet AT, decrypted"
  (declare (type u32 at))
  (logand (+ (* at 7) (ash at -8)) 255))

(defun arg-word (i ea)
  "argument I at EA -> its length"
  (declare (type u32 i ea))
  (wrap 32 (max 0 (host-arg i ea 200))))
(defun arg-number (i)
  (declare (type u32 i))
  (let* ((b (stage-alloc 256)) (n (arg-word i b)) (v 0))
    (declare (type u32 b n v))
    (dotimes (k n) (setq v (+ (* v 10) (- (mem-read 8 (+ b k)) 48))))
    v))

(defun key-set (which)
  "the cipher's key := the made-up key WHICH"
  (declare (type u32 which))
  (let ((k (stage-alloc 16)))
    (declare (type u32 k))
    (dotimes (i 16) (mem-write 8 (+ k i) (key-octet which i)))
    (aes-set-key k 128)
    (guest-zero k 16)))

(defun disc-made (p)
  "the disc at P: a partition table, a ticket with the title key under the common one, two clusters"
  (declare (type u32 p))
  (let ((iv (stage-alloc 16)) (tk (+ p part-at #x1BF)))
    (declare (type u32 iv tk))
    (guest-zero p disc-bytes)
    (mem-write 32 p #x58585858)
    (mem-write 32 (+ p #x18) +wii-magic+)
    (mem-write 32 (+ p #x40000) 1)
    (mem-write 32 (+ p #x40004) (ash #x40020 -2))
    (mem-write 32 (+ p #x40020) (ash part-at -2))
    (mem-write 32 (+ p part-at #x1DC) #x00010000)
    (mem-write 32 (+ p part-at #x1E0) #x58585858)
    (mem-write 32 (+ p part-at #x2B8) (ash (- data-at part-at) -2))
    (mem-write 32 (+ p part-at #x2BC) (ash #x10000 -2))
    (key-set 0)
    (guest-zero iv 16)
    (guest-move iv (+ p part-at #x1DC) 8)
    (aes-set-iv iv)
    (dotimes (i 16) (mem-write 8 (+ tk i) (key-octet 1 i)))
    (aes-cbc-encrypt tk 16)
    (key-set 1)
    (dotimes (c 2)
      (let ((at (+ p data-at (* c #x8000))))
        (declare (type u32 at))
        (dotimes (i #x7C00) (mem-write 8 (+ at #x400 i) (plain-octet (+ (* c #x7C00) i))))
        (aes-set-iv (+ at #x3D0))
        (aes-cbc-encrypt (+ at #x400) #x7C00)))))

(defun wia-made (f iso)
  "the disc at ISO as a WIA at F: a raw piece up to the partition's data, then the data decrypted -> its bytes"
  (declare (type u32 f iso))
  (let* ((d (+ f #x48)) (r (+ f #x200)) (g (+ f #x240)) (p (+ f #x280)) (raw #x300) (part (+ raw data-at)) (size (+ part 4 #xF800)))
    (declare (type u32 d r g p raw part size))
    (guest-zero f size)
    (mem-write 32 f +wia-magic+)
    (mem-write 32 (+ f 4) #x01000000)
    (mem-write 32 (+ f 8) #x01000000)
    (mem-write 32 (+ f 12) #xDC)
    (mem-write 64 (+ f #x24) disc-bytes)
    (mem-write 64 (+ f #x2C) size)
    (mem-write 32 d 2)
    (mem-write 32 (+ d 12) #x200000)
    (guest-move (+ d 16) iso 128)
    (mem-write 32 (+ d #x90) 1)
    (mem-write 32 (+ d #x94) 48)
    (mem-write 64 (+ d #x98) #x280)
    (mem-write 32 (+ d #xB4) 1)
    (mem-write 64 (+ d #xB8) #x200)
    (mem-write 32 (+ d #xC0) 24)
    (mem-write 32 (+ d #xC4) 2)
    (mem-write 64 (+ d #xC8) #x240)
    (mem-write 32 (+ d #xD0) 16)
    (mem-write 64 r 128)
    (mem-write 64 (+ r 8) (- data-at 128))
    (mem-write 32 (+ r 20) 1)
    (mem-write 32 g (ash raw -2))
    (mem-write 32 (+ g 4) data-at)
    (mem-write 32 (+ g 8) (ash part -2))
    (mem-write 32 (+ g 12) (+ 4 #xF800))
    (dotimes (i 16) (mem-write 8 (+ p i) (key-octet 1 i)))
    (mem-write 32 (+ p 16) (ash data-at -15))
    (mem-write 32 (+ p 20) 2)
    (mem-write 32 (+ p 24) 1)
    (mem-write 32 (+ p 28) 1)
    (guest-move (+ f raw) iso data-at)
    (dotimes (i #xF800) (mem-write 8 (+ f part 4 i) (plain-octet i)))
    (sha1-start) (sha1-guest p 48) (sha1-finish-guest (+ d #xA0))
    (sha1-start) (sha1-guest d #xDC) (sha1-finish-guest (+ f 16))
    (sha1-start) (sha1-guest f #x34) (sha1-finish-guest (+ f #x34))
    size))

(defun disc-in (name n kind)
  "the disc stored as KIND in the file NAME, and mounted; what the making of it left in the stage is zeroed"
  (declare (type u32 name n kind))
  (let* ((iso (stage-alloc disc-bytes)) (f (stage-alloc disc-bytes)) (at iso) (size disc-bytes) (h 0))
    (declare (type u32 iso f at size) (type s32 h))
    (disc-made iso)
    (when (= kind 1) (setq at f size (wia-made f iso)))
    (setq h (host-file-create name n))
    (when (or (< h 0) (/= (host-file-write (wrap 32 h) 0 at size) size)) (say 0 "the image could not be written"))
    (guest-zero iso disc-bytes)
    (guest-zero f disc-bytes)
    (di-mount-handle h size)
    (say 0 "disc: kind " (udec kind) ", " (udec *di-size*) " bytes")))

(defun part-wrong ()
  "how many of the partition's octets are read wrong, all when a read fails"
  (let ((b (stage-alloc #xF800)) (bad 0))
    (declare (type u32 b bad))
    (guest-zero b #xF800)
    (when (/= (wii-part-read 0 b #xF800) 0) (return-from part-wrong #xF800))
    (dotimes (i #xF800) (when (/= (mem-read 8 (+ b i)) (plain-octet i)) (setq bad (+ bad 1))))
    bad))

(defun keys-in-file (name n)
  "how many places of the file NAME hold one of the two keys"
  (declare (type u32 name n))
  (let* ((h (host-file-open name n)) (size (if (< h 0) 0 (host-file-size (wrap 32 h)))) (b (stage-alloc #x100010)) (at 0) (found 0))
    (declare (type s32 h) (type s64 size) (type u64 at) (type u32 b found))
    (when (<= size 0) (say 0 "there is no such state") (return-from keys-in-file #xFFFFFFFF))
    (loop while (< at (wrap 64 size)) do
      (let ((got (host-file-read (wrap 32 h) at b #x10000F)))   ; each piece with the first 15 bytes of the next
        (declare (type s64 got))
        (when (<= got 0) (return))
        (dotimes (i (min #x100000 (max 0 (- (wrap 32 got) 15))))
          (dotimes (which 2)
            (let ((same 0))
              (declare (type u32 same))
              (loop while (and (< same 16) (= (mem-read 8 (+ b i same)) (key-octet which same))) do (setq same (+ same 1)))
              (when (= same 16) (setq found (+ found 1))))))
        (setq at (+ at #x100000))))
    found))

(defun disc-run (what name n kind room)
  (declare (type u32 what name n kind room))
  (when (> room 0) (stage-alloc (* 1024 room)))
  (gc-reset)
  (unless (= what #x6E6F)               ; "no": none
    (dotimes (i 16) (setf (aref *wii-common-key* i) (key-octet 0 i)))
    (setq *wii-key-read* 1))
  (disc-in name n kind)
  (if (= what #x7361)                   ; "sa": save
      (progn
        (say 0 "opened: " (dec (wii-open-partition part-at)) ", " (udec (part-wrong)) " bytes wrong")
        (state-note)
        (say 0 "saved: " (dec (host-state-save)))
        (say 0 "after it: " (udec (part-wrong)) " bytes wrong"))
      (progn
        (say 0 "loaded: " (dec (host-state-load)))
        (state-loaded)
        (say 0 "the partition after it: " (udec (part-wrong)) " bytes wrong"))))

(define-entry main "main" ()
  (let* ((word (stage-alloc 256)) (name (stage-alloc 256)) (n 0) (what 0))
    (declare (type u32 word name n what))
    (arg-word 0 word)
    (setq what (mem-read 16 word) n (arg-word 1 name))
    (if (and (= what #x6C6F) (= (mem-read 8 (+ word 2)) 111))   ; "loo": look
        (say 0 "keys in the state: " (udec (keys-in-file name n)))
        (disc-run what name n (arg-number 2) (arg-number 3)))))
