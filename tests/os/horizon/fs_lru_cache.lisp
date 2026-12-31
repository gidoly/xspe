;;;; Regression test for 12-slot LRU romfs-file-read handle cache (with pin-safe eviction)
;;;; and auto-staged MountRom(cache=0).
(in-package :os.horizon.nn)

(defconstant +base+ #x06100000)
(defparameter *cpu* (make-a64))

(defun put-cstr (addr s)
  (dotimes (i (length s)) (ww8 (+ addr i) (char-code (char s i))))
  (ww8 (+ addr (length s)) 0))

(defun get-cstr (addr &optional (limit 256))
  (map 'string #'code-char (loop for i below limit for c = (wr8 (+ addr i)) until (= c 0) collect c)))

(defun read-text (addr n)
  (map 'string #'code-char (loop for i below n collect (wr8 (+ addr i)))))

(defun romfs-init-at (dir)
  (let ((p (stage-alloc (length dir))))
    (dotimes (i (length dir)) (mem-write 8 (+ p i) (char-code (char dir i))))
    (os.horizon.fs:romfs-init p (length dir))))

(defun lru-occupied ()
  (loop for i below os.horizon.fs::romfs-open-slots count (/= (aref os.horizon.fs::*romfs-open-node* i) 0)))

(kernel-reset)
(stage-reset)
(setq os.horizon:*npdm-title* #x01000000000AB100)
(os.horizon.fs:ref-nx-fs-reset)
(hook-install)

;; Stage 20 extracted RomFS files + a nested directory file
(ref-host-file-put "/game/exefs/main" '(0))
(dotimes (k 20)
  (ref-host-file-put (format nil "/game/romfs/f~2,'0D.bin" k)
                     (loop for j below 16 collect (logand (+ (* k 7) j) #xFF))))
(ref-host-file-put "/game/romfs/sub/deep.txt" (map 'list #'char-code "AutoStageOK"))
(romfs-init-at "/game")

(let ((p0 (+ +base+ #x0100))
      (p1 (+ +base+ #x0300))
      (fh (+ +base+ #x0500))
      (dh (+ +base+ #x0510))
      (out (+ +base+ #x0520))
      (out2 (+ +base+ #x0528))
      (buf (+ +base+ #x1000))
      (ents (+ +base+ #x2000))
      (handles (make-array 20 :initial-element 0)))

  ;; 1. MountRom(name) with cache=0 auto-stages metadata tables into flat staging memory
  (put-cstr p0 "rom")
  (let ((rm (hk/nnfs-mount-rom-name *cpu* p0)))
    (format t "mount0 rc=~X stage_ok=~D cache_ok=~D~%"
            rm *nnfs-rom-stage-ok* (aref *nnfs-mnt-cache-ok* 0)))

  ;; Verify lookups and directory iteration via auto-staged flat cache
  (ww32 out 99)
  (let ((r1 (hk/nnfs-get-entry-type *cpu* out (progn (put-cstr p0 "rom:/f00.bin") p0)))
        (t1 (wr32 out)))
    (ww32 out 99)
    (let ((r2 (hk/nnfs-get-entry-type *cpu* out (progn (put-cstr p1 "rom:/sub/deep.txt") p1)))
          (t2 (wr32 out))
          (r3 (hk/nnfs-get-entry-type *cpu* out (progn (put-cstr p1 "rom:/missing") p1))))
      (format t "lookup f00=(~X ~D) deep=(~X ~D) miss=~X~%" r1 t1 r2 t2 r3)))

  (hk/nnfs-open-file *cpu* fh (progn (put-cstr p0 "rom:/sub/deep.txt") p0) 1)
  (let ((h (wr64 fh)))
    (ww64 out 0)
    (hk/nnfs-read-file *cpu* out h 0 buf 32)
    (format t "deep n=~D txt=~S~%" (wr64 out) (read-text buf (wr64 out)))
    (hk/nnfs-close-file *cpu* h))

  (hk/nnfs-open-directory *cpu* dh (progn (put-cstr p0 "rom:/sub") p0) 3)
  (let ((d (wr64 dh)))
    (ww64 out 0) (ww64 out2 0)
    (hk/nnfs-get-directory-entry-count *cpu* out d)
    (hk/nnfs-read-directory *cpu* out2 ents d 4)
    (format t "sub dir cnt=~D read=~D name=~S type=~D size=~D~%"
            (wr64 out) (wr64 out2) (get-cstr ents) (wr8 (+ ents #x304)) (wr64 (+ ents #x308)))
    (hk/nnfs-close-directory *cpu* d))

  ;; Verify second MountRom(cache=0) reuses staged metadata without growing *stage-top*
  (let ((top-before *stage-top*)
        (dhash-before *nnfs-rom-stage-dhash*))
    (put-cstr p0 "rom2")
    (let ((rm2 (hk/nnfs-mount-rom-name *cpu* p0)))
      (format t "mount2 rc=~X reused=~D~%"
              rm2 (if (and (= *stage-top* top-before) (= *nnfs-rom-stage-dhash* dhash-before)) 1 0)))
    (hk/nnfs-unmount *cpu* p0))

  ;; 2. 12-slot LRU open-file handle cache: interleaved reads across 4 files
  (os.horizon.fs::romfs-close-open)
  (dotimes (k 20)
    (put-cstr p0 (format nil "rom:/f~2,'0D.bin" k))
    (hk/nnfs-open-file *cpu* fh p0 1)
    (setf (aref handles k) (wr64 fh)))

  (let ((ok 1))
    (dotimes (round 3)
      (declare (ignore round))
      (dotimes (k 4)
        (ww64 out 0)
        (hk/nnfs-read-file *cpu* out (aref handles k) 0 buf 16)
        (when (/= (wr64 out) 16) (setq ok 0))
        (dotimes (j 16)
          (when (/= (wr8 (+ buf j)) (logand (+ (* k 7) j) #xFF))
            (setq ok 0)))))
    (format t "interleave4 ok=~D misses=~D hits=~D occ=~D~%"
            ok os.horizon.fs::*romfs-open-misses* os.horizon.fs::*romfs-open-hits* (lru-occupied)))

  ;; 3. Read all 20 files (>12 slots): verify clean LRU eviction, exact data, and 12 occupied slots
  (let ((ok 1))
    (dotimes (k 20)
      (ww64 out 0)
      (hk/nnfs-read-file *cpu* out (aref handles k) 0 buf 16)
      (when (/= (wr64 out) 16) (setq ok 0))
      (dotimes (j 16)
        (when (/= (wr8 (+ buf j)) (logand (+ (* k 7) j) #xFF))
          (setq ok 0))))
    (format t "evict20 ok=~D misses=~D hits=~D occ=~D~%"
            ok os.horizon.fs::*romfs-open-misses* os.horizon.fs::*romfs-open-hits* (lru-occupied)))
  ;; Verify concrete (simple-array u8 (48)) signature on nca-key-u64 / nca-aes128-load-key
  (os.horizon::nca-aes128-load-key os.horizon::*nca-key* 0)
  (assert (integerp (os.horizon::nca-key-u64 os.horizon::*nca-key* 0)))

  ;; 4. f19 is hot (hit), f00 was evicted (miss)
  (hk/nnfs-read-file *cpu* out (aref handles 19) 0 buf 16)
  (let ((h1 os.horizon.fs::*romfs-open-hits*)
        (m1 os.horizon.fs::*romfs-open-misses*))
    (hk/nnfs-read-file *cpu* out (aref handles 0) 0 buf 16)
    (format t "post f19=(~D ~D) f00=(~D ~D) occ=~D~%"
            m1 h1 os.horizon.fs::*romfs-open-misses* os.horizon.fs::*romfs-open-hits* (lru-occupied)))

  ;; 5. Pinned-slot eviction skip: pin slot 0, sweep 15 other files -> slot 0 stays pinned & un-evicted
  (let ((pinned-node (aref os.horizon.fs::*romfs-open-node* 0))
        (pinned-h (aref os.horizon.fs::*romfs-open-h* 0)))
    (setf (aref os.horizon.fs::*romfs-open-pin* 0) 1)
    (dotimes (k 15)
      (hk/nnfs-read-file *cpu* out (aref handles (+ k 4)) 0 buf 16))
    (let ((kept (if (and (= (aref os.horizon.fs::*romfs-open-node* 0) pinned-node)
                         (= (aref os.horizon.fs::*romfs-open-h* 0) pinned-h))
                    1 0)))
      (setf (aref os.horizon.fs::*romfs-open-pin* 0) 0)
      (format t "pinned kept=~D occ=~D~%" kept (lru-occupied))))

  (dotimes (k 20) (hk/nnfs-close-file *cpu* (aref handles k)))
  (os.horizon.fs::romfs-close-open)
  (format t "closed occ=~D~%" (lru-occupied))
  (hk/nnfs-unmount *cpu* (progn (put-cstr p0 "rom") p0)))
