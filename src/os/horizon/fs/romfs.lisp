;;;; romfs.lisp - the game's RomFS from its extracted folder: romfs.bin as it is, or an image made from romfs/.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/filesystem/fs.c ([SCARLETNX]: romfs_init,
;;;; romfs_build, rhash, hcount, romfs_read, at the commit before its fsp-srv
;;;; went, 3e55ae45), which is ported from Eden ([EDEN],
;;;; src/core/file_sys/fsmitm_romfsbuild.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2018, 2019 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; (romfs-init dir len): the game's folder, the LEN bytes at the flat
;;;; address DIR, as the extraction leaves it (exefs/, romfs/). Its
;;;; romfs.bin, when it has one, is the image, read in place. Else the image
;;;; is made from its romfs/ folder: the header and the tables here, each
;;;; file's data read from its host file when the game reads that part. No
;;;; romfs.bin and nothing in romfs/: no RomFS (said once).
;;;;
;;;; (romfs-init-nro): an NRO's RomFS, among the assets after its image, read in
;;;; place from the NRO's file at *romfs-base* (the loader keeps its place).
;;;;
;;;; The image (the format as ScarletNX and Eden build it; the hash and the
;;;; bucket counts are the format's, which the game's own tables use): a header of
;;;; ten u64s (its size 0x50, then the offset and size of the directory
;;;; hash table, the directory table, the file hash table and the file
;;;; table, then the data's offset), the four tables, padding to 0x200,
;;;; then the files' data, each file at a multiple of 16.
;;;;
;;;;   * The folders go breadth first, so that each folder's subfolders are
;;;;     next to each other and chain as siblings; each folder's entries in
;;;;     byte order (host-file-dirent lists them so). The files go folder by
;;;;     folder in that order. An entry refers to another by its offset in
;;;;     its table; none is #xFFFFFFFF.
;;;;   * A directory entry: its parent, its next sibling, its first
;;;;     subfolder, its first file, the next entry in its hash bucket, its
;;;;     name's length, its name padded to 4 bytes. A file entry: its parent,
;;;;     its next sibling, its data's offset (u64, from the data's start), its
;;;;     size (u64), the next in its bucket, its name's length, its name.
;;;;   * The hash of a name in the folder at table offset P: P xor 123456789,
;;;;     then for each byte, rotated right by 5 and the byte xored in. The
;;;;     buckets: 3 for fewer than 3 entries, N | 1 for fewer than 19, else
;;;;     the first count from N up with no factor 2 to 17.
;;;;   * A zero-size file shares its offset with the next file.
;;;;
;;;; The tables are sized when the folder is read: a first walk of romfs/
;;;; counts its folders, files and the bytes of their names, then one region
;;;; of the staging area holds the nodes, the names and the header and tables
;;;; (48 bytes for each node, the names, the tables' own size). It stays there
;;;; until the staging area is reset (the machine's boot), as a loader's
;;;; staged files do. Limits: a host path of ROMFS-PATH-MAX bytes, and the
;;;; staging area (lib's STAGE-SIZE). A folder past one has no RomFS, said
;;;; once.
;;;; (romfs-init-dump): the RomFS of the program's NSP or XCI, decrypted from
;;;; its NCA as it is read (src/os/horizon/loader/dump.lisp), its update's
;;;; laid over it there.
;;;; Not ported: the mods' RomFS laid over the game's.

(in-package :os.horizon.fs)

(defconstant +romfs-none+ 0)
(defconstant +romfs-image+ 1)            ; romfs.bin, read in place
(defconstant +romfs-built+ 2)            ; made from romfs/
(defconstant +romfs-dump+ 3)             ; the program's NCA's, read in place (src/os/horizon/loader/dump.lisp)
(defconstant romfs-game-max 512)         ; the game folder's path
(defconstant romfs-path-max 4096)        ; a host path below the game folder
(defconstant romfs-chunk #x10000)        ; a read's piece, through the staging area
(defconstant rom-none #xFFFFFFFF)
(defconstant rom-dir-entry #x18)
(defconstant rom-file-entry #x20)
(defconstant rom-node-bytes 48)          ; eight u32 fields and two u64 fields

(declaim (type u32 *romfs-kind* *romfs-n* *romfs-names-used* *romfs-dirs* *romfs-files* *romfs-meta-size*
               *romfs-game-len* *romfs-h* *romfs-open* *romfs-open-h* *romfs-path-len* *rn-base* *rn-cap*
               *rn-pool* *rn-pool-cap* *romfs-meta* *rc-nodes* *rc-names* *rc-dirs* *rc-files* *rc-dbytes*
               *rc-fbytes*)
         (type u64 *romfs-size* *romfs-data-off*)
         (type (simple-array u8 (512)) *romfs-game*))
(defparameter *romfs-kind* +romfs-none+)
(defparameter *romfs-size* 0)            ; the image's bytes
(defparameter *romfs-data-off* 0)        ; where the files' data starts (built)
(defparameter *romfs-meta-size* 0)       ; the header and tables (built)
(defparameter *romfs-dirs* 0)
(defparameter *romfs-files* 0)
(defparameter *romfs-game* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *romfs-game-len* 0)
(defparameter *romfs-h* 0)               ; romfs.bin's host handle + 1, or the NRO's
(declaim (type u64 *romfs-base*))
(defparameter *romfs-base* 0)            ; where the image starts in that file (an NRO's assets), else 0
(defparameter *romfs-open* 0)            ; the node whose host file is open + 1
(defparameter *romfs-open-h* 0)          ; and its handle
(defparameter *romfs-path-len* 0)
;; the first walk's counts: nodes, name bytes, folders, files, the folder and file tables' bytes
(defparameter *rc-nodes* 0)
(defparameter *rc-names* 0)
(defparameter *rc-dirs* 0)
(defparameter *rc-files* 0)
(defparameter *rc-dbytes* 0)
(defparameter *rc-fbytes* 0)
;; the folders and files, in the order they were listed (breadth first): node 0 is the root. The region
;; at *RN-BASE* holds *RN-CAP* nodes, field by field (RN, RN64); the names at *RN-POOL*; the header and
;; tables at *ROMFS-META*
(defparameter *romfs-n* 0)
(defparameter *romfs-names-used* 0)
(defparameter *rn-base* 0)
(defparameter *rn-cap* 0)
(defparameter *rn-pool* 0)
(defparameter *rn-pool-cap* 0)
(defparameter *romfs-meta* 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rn-field (f)
    "a node's u32 field F: its number"
    (or (position f '(:parent :name :nlen :dir :first :count :toff :file)) (error "no node field ~S" f))))

;; node K's u32 field F (:parent, :name (its name's offset in the pool), :nlen, :dir (1 a folder),
;; :first (a folder's first child node), :count (and how many), :toff (its offset in its table), :file
;; (the files' nodes, in data order, by K))
(defmacro rn (f k) `(mem-read 32 (+ *rn-base* (* 4 (+ (* ,(rn-field f) *rn-cap*) ,k)))))
(defmacro rn-set (f k v) `(mem-write 32 (+ *rn-base* (* 4 (+ (* ,(rn-field f) *rn-cap*) ,k))) ,v))
;; node K's u64 field: :size, or :data (a file's data in the image)
(defmacro rn64 (f k) `(mem-read 64 (+ *rn-base* (* 8 (+ (* ,(if (eq f :size) 4 5) *rn-cap*) ,k)))))
(defmacro rn64-set (f k v) `(mem-write 64 (+ *rn-base* (* 8 (+ (* ,(if (eq f :size) 4 5) *rn-cap*) ,k))) ,v))
(defmacro pool-byte (i) `(mem-read 8 (+ *rn-pool* ,i)))

;;; ---- the host's side ----------------------------------------------------------------------

(defun romfs-close-open ()
  (when (/= *romfs-open* 0)
    (host-file-close *romfs-open-h*)
    (setq *romfs-open* 0))
  nil)

(defun romfs-stage-romfs (extra)
  "the game folder's path and \"romfs\" (with '/' when it does not end in a
   separator) staged, with room for EXTRA bytes more -> its address; its
   length in *ROMFS-PATH-LEN*"
  (declare (type u32 extra))
  (let* ((sep (if (and (> *romfs-game-len* 0)
                       (not (path-sep-p (aref *romfs-game* (- *romfs-game-len* 1)))))
                  1
                  0))
         (base (+ *romfs-game-len* sep))
         (p (stage-alloc (+ base 5 extra))))
    (declare (type u32 sep base p))
    (dotimes (i *romfs-game-len*) (mem-write 8 (+ p i) (aref *romfs-game* i)))
    (when (= sep 1) (mem-write 8 (+ p *romfs-game-len*) 47))
    (put-literal (+ p base) "romfs")
    (setq *romfs-path-len* (+ base 5))
    p))

(defun romfs-node-path (k)
  "the host path of node K staged (the game folder, romfs, then its names) ->
   its address; its length in *ROMFS-PATH-LEN*"
  (declare (type u32 k))
  (let ((j k) (extra 0))
    (declare (type u32 j extra))
    (loop while (/= j 0) do (setq extra (+ extra 1 (rn :nlen j)) j (rn :parent j)))
    (let* ((p (romfs-stage-romfs extra)) (len (+ *romfs-path-len* extra)) (at len))
      (declare (type u32 p len at))
      (setq j k)
      (loop while (/= j 0) do
        (let ((nl (rn :nlen j)) (nm (rn :name j)))
          (declare (type u32 nl nm))
          (setq at (- at nl))
          (dotimes (i nl) (mem-write 8 (+ p at i) (pool-byte (+ nm i))))
          (setq at (- at 1))
          (mem-write 8 (+ p at) 47)
          (setq j (rn :parent j))))
      (setq *romfs-path-len* len)
      p)))

(defun romfs-stage-mod-romfs (extra)
  "Stage <*MOD-DIR*>/romfs with room for EXTRA bytes -> address; length in *ROMFS-PATH-LEN*."
  (declare (type u32 extra))
  (let* ((mlen *mod-dir-len*)
         (sep (if (and (> mlen 0) (not (path-sep-p (aref *mod-dir* (- mlen 1))))) 1 0))
         (base (+ mlen sep))
         (p (stage-alloc (+ base 5 extra))))
    (declare (type u32 mlen sep base p))
    (dotimes (i mlen) (mem-write 8 (+ p i) (aref *mod-dir* i)))
    (when (= sep 1) (mem-write 8 (+ p mlen) 47))
    (put-literal (+ p base) "romfs")
    (setq *romfs-path-len* (+ base 5))
    p))

(defun romfs-node-mod-path (k)
  "Host path of node K under <*MOD-DIR*>/romfs -> address; length in *ROMFS-PATH-LEN*."
  (declare (type u32 k))
  (let ((j k) (extra 0))
    (declare (type u32 j extra))
    (loop while (/= j 0) do (setq extra (+ extra 1 (rn :nlen j)) j (rn :parent j)))
    (let* ((p (romfs-stage-mod-romfs extra)) (len (+ *romfs-path-len* extra)) (at len))
      (declare (type u32 p len at))
      (setq j k)
      (loop while (/= j 0) do
        (let ((nl (rn :nlen j)) (nm (rn :name j)))
          (declare (type u32 nl nm))
          (setq at (- at nl))
          (dotimes (i nl) (mem-write 8 (+ p at i) (pool-byte (+ nm i))))
          (setq at (- at 1))
          (mem-write 8 (+ p at) 47)
          (setq j (rn :parent j))))
      (setq *romfs-path-len* len)
      p)))

(defun copy-to-wide (src dst n)
  "N bytes of the flat space at SRC to the wide space at DST"
  (declare (type u32 src) (type u64 dst n))
  (dotimes (i n) (ww8 (+ dst i) (mem-read 8 (+ src i)))))

(defun zero-wide (dst n)
  (declare (type u64 dst n))
  (dotimes (i n) (ww8 (+ dst i) 0)))

(defun host-file-to-wide (h off dst n)
  "N bytes of host file H at OFF into the wide space at DST, through the
   staging area -> 0, or -1 when part of it could not be read (that part 0)"
  (declare (type u32 h) (type u64 off dst n))
  (let ((top *stage-top*) (buf (stage-alloc romfs-chunk)) (done 0) (r 0))
    (declare (type u64 done) (type (signed-byte 32) r))
    (loop while (< done n) do
      (let* ((k (min romfs-chunk (- n done)))
             (got (host-file-read h (+ off done) buf (wrap 32 k))))
        (declare (type u64 k) (type (signed-byte 64) got))
        (if (= got k)
            (copy-to-wide buf (+ dst done) k)
            (progn (when (> got 0) (copy-to-wide buf (+ dst done) (wrap 64 got)))
                   (zero-wide (+ dst done (max got 0)) (- k (wrap 64 (max got 0))))
                   (setq r -1)))
        (setq done (+ done k))))
    (setq *stage-top* top)
    r))

;;; ---- the folder counted, then listed ------------------------------------------------------

(defun name-entry (fixed nlen)
  "the table bytes of an entry whose fixed part is FIXED bytes, with a name of NLEN bytes"
  (declare (type u32 fixed nlen))
  (+ fixed (logand (+ nlen 3) (lognot 3))))

(defun romfs-count ()
  "romfs/ walked depth first: its counts in *RC-NODES*, *RC-NAMES*,
   *RC-DIRS*, *RC-FILES*, *RC-DBYTES* and *RC-FBYTES* (the root counted) ->
   0, or 1 when a path passes ROMFS-PATH-MAX"
  (let* ((top *stage-top*) (p (romfs-stage-romfs romfs-path-max)) (len *romfs-path-len*)
         (lim (+ *romfs-game-len* romfs-path-max))
         (stack (stage-alloc (* 2 romfs-path-max))) (d 0) (over 0) (done 0))
    (declare (type u32 len lim d over done))
    (setq *rc-nodes* 1 *rc-names* 0 *rc-dirs* 1 *rc-files* 0 *rc-dbytes* rom-dir-entry *rc-fbytes* 0)
    (mem-write 32 stack 0)
    (loop while (= done 0) do
      (let ((e (if (< (+ len 1 #x300) lim)
                   (host-file-dirent p len (mem-read 32 (+ stack (* 4 d))) (+ p len 1) #x300)
                   -1)))
        (declare (type (signed-byte 32) e))
        (cond
          ((and (< e 0) (>= (+ len 1 #x300) lim)) (setq over 1 done 1))
          ((< e 0)
           (if (= d 0)
               (setq done 1)
               (progn (loop while (not (path-sep-p (mem-read 8 (+ p (- len 1))))) do (setq len (- len 1)))
                      (setq len (- len 1) d (- d 1))
                      (mem-write 32 (+ stack (* 4 d)) (+ (mem-read 32 (+ stack (* 4 d))) 1)))))
          (t (let ((nl (wrap 32 (logand e #xFFFF))))
               (declare (type u32 nl))
               (setq *rc-nodes* (+ *rc-nodes* 1) *rc-names* (+ *rc-names* nl))
               (if (/= (logand e #x10000) 0)
                   (progn (setq *rc-dirs* (+ *rc-dirs* 1) *rc-dbytes* (+ *rc-dbytes* (name-entry rom-dir-entry nl)))
                          (mem-write 8 (+ p len) 47)
                          (setq len (+ len 1 nl) d (+ d 1))
                          (mem-write 32 (+ stack (* 4 d)) 0))
                   (progn (setq *rc-files* (+ *rc-files* 1)
                                *rc-fbytes* (+ *rc-fbytes* (name-entry rom-file-entry nl)))
                          (mem-write 32 (+ stack (* 4 d)) (+ (mem-read 32 (+ stack (* 4 d))) 1)))))))))
    (setq *stage-top* top)
    over))

(defun romfs-add (parent name len dir)
  "a node in folder node PARENT, its name the LEN bytes staged at NAME ->
   its number, or RN-CAP when the region is full (the folder changed
   since it was counted)"
  (declare (type u32 parent name len dir))
  (let ((k *romfs-n*))
    (declare (type u32 k))
    (if (or (>= k *rn-cap*) (> (+ *romfs-names-used* len) *rn-pool-cap*))
        *rn-cap*
        (progn
          (dotimes (i len) (mem-write 8 (+ *rn-pool* *romfs-names-used* i) (mem-read 8 (+ name i))))
          (rn-set :parent k parent)
          (rn-set :name k *romfs-names-used*)
          (rn-set :nlen k len)
          (rn-set :dir k dir)
          (rn-set :first k 0)
          (rn-set :count k 0)
          (rn64-set :size k 0)
          (setq *romfs-names-used* (+ *romfs-names-used* len) *romfs-n* (+ k 1))
          k))))

(defun romfs-list ()
  "romfs/ listed breadth first into the nodes -> 0, or 1 when it does not
   fit the region that its count sized"
  (setq *romfs-n* 0 *romfs-names-used* 0)
  (romfs-add 0 0 0 1)
  (let ((k 0) (over 0))
    (declare (type u32 k over))
    (loop while (and (< k *romfs-n*) (= over 0)) do
      (when (= (rn :dir k) 1)
        (let* ((top *stage-top*) (p (romfs-node-path k)) (plen *romfs-path-len*) (name (stage-alloc path-max))
               (i 0) (e 0))
          (declare (type u32 i) (type (signed-byte 32) e))
          (rn-set :first k *romfs-n*)
          (loop
            (setq e (host-file-dirent p plen i name #x300))
            (when (< e 0) (return))
            (let ((c (romfs-add k name (wrap 32 (logand e #xFFFF)) (if (/= (logand e #x10000) 0) 1 0))))
              (declare (type u32 c))
              (if (= c *rn-cap*)
                  (progn (setq over 1) (return))
                  (when (= (rn :dir c) 0)
                    (let ((sz (host-file-dirent-size p plen i)))
                      (declare (type (signed-byte 64) sz))
                      (when (>= sz 0)
                        (rn64-set :size c (wrap 64 sz)))))))
            (setq i (+ i 1)))
          (rn-set :count k (- *romfs-n* (rn :first k)))
          (setq *stage-top* top)))
      (setq k (+ k 1)))
    over))

;;; ---- the image's header and tables ----------------------------------------------------------

(defun m32 (off v)
  (declare (type u64 off) (type u32 v))
  (dotimes (i 4) (mem-write 8 (+ *romfs-meta* off i) (ldb (byte 8 (* 8 i)) v))))

(defun m64 (off v)
  (declare (type u64 off v))
  (dotimes (i 8) (mem-write 8 (+ *romfs-meta* off i) (ldb (byte 8 (* 8 i)) v))))

(defun m32-get (off)
  (declare (type u64 off))
  (let ((a (+ *romfs-meta* off)))
    (logior (mem-read 8 a) (ash (mem-read 8 (+ a 1)) 8) (ash (mem-read 8 (+ a 2)) 16) (ash (mem-read 8 (+ a 3)) 24))))

(defun romfs-hash (parent k)
  "the hash of node K's name in the folder at table offset PARENT"
  (declare (type u32 parent k))
  (let ((h (logxor parent 123456789)) (nm (rn :name k)))
    (declare (type u32 h nm))
    (dotimes (i (rn :nlen k))
      (setq h (logxor (rotr 32 h 5) (pool-byte (+ nm i)))))
    h))

(defun romfs-buckets (n)
  "the buckets of a hash table of N entries"
  (declare (type u32 n))
  (cond ((< n 3) 3)
        ((< n 19) (logior n 1))
        (t (let ((c n))
             (declare (type u32 c))
             (loop while (or (= (mod c 2) 0) (= (mod c 3) 0) (= (mod c 5) 0) (= (mod c 7) 0) (= (mod c 11) 0)
                             (= (mod c 13) 0) (= (mod c 17) 0))
                   do (setq c (+ c 1)))
             c))))

(defun romfs-meta-bytes (ndirs nfiles dbytes fbytes)
  "the bytes of the header and tables of NDIRS folders and NFILES files"
  (declare (type u32 ndirs nfiles dbytes fbytes))
  (+ #x50 (* 4 (romfs-buckets ndirs)) dbytes (* 4 (romfs-buckets nfiles)) fbytes))

(defun entry-size (fixed k)
  (declare (type u32 fixed k))
  (name-entry fixed (rn :nlen k)))

(defun romfs-entry-name (at k)
  (declare (type u64 at) (type u32 k))
  (let ((nm (rn :name k)))
    (declare (type u32 nm))
    (dotimes (i (rn :nlen k)) (mem-write 8 (+ *romfs-meta* at i) (pool-byte (+ nm i))))))

(defun romfs-first-of (k dir)
  "the table offset of folder node K's first child that is a folder (DIR 1)
   or a file (DIR 0), or ROM-NONE"
  (declare (type u32 k dir))
  (let ((r rom-none) (end (+ (rn :first k) (rn :count k))))
    (declare (type u32 r end))
    (loop for c from (rn :first k) below end
          do (when (and (= r rom-none) (= (rn :dir c) dir)) (setq r (rn :toff c))))
    r))

(defun romfs-layout ()
  "the header and tables of the listed nodes, at *ROMFS-META* (sized by the count)"
  (let ((ndirs 0) (nfiles 0) (dbytes 0) (fbytes 0))
    (declare (type u32 ndirs nfiles dbytes fbytes))
    (dotimes (k *romfs-n*)
      (if (= (rn :dir k) 1)
          (setq ndirs (+ ndirs 1) dbytes (+ dbytes (entry-size rom-dir-entry k)))
          (setq nfiles (+ nfiles 1) fbytes (+ fbytes (entry-size rom-file-entry k)))))
    (let* ((dbuckets (romfs-buckets ndirs)) (fbuckets (romfs-buckets nfiles))
           (dhash #x50) (dtab (+ dhash (* 4 dbuckets))) (fhash (+ dtab dbytes)) (ftab (+ fhash (* 4 fbuckets)))
           (end (+ ftab fbytes)) (off 0) (data 0) (nf 0))
      (declare (type u32 dbuckets fbuckets dhash dtab fhash ftab end off nf) (type u64 data))
      (dotimes (i end) (mem-write 8 (+ *romfs-meta* i) 0))
      (loop for i from dhash below dtab do (mem-write 8 (+ *romfs-meta* i) #xFF))
      (loop for i from fhash below ftab do (mem-write 8 (+ *romfs-meta* i) #xFF))
      ;; the folders' table offsets, breadth first
      (dotimes (k *romfs-n*)
        (when (= (rn :dir k) 1)
          (rn-set :toff k off)
          (setq off (+ off (entry-size rom-dir-entry k)))))
      ;; the files, folder by folder, with their data's offsets
      (setq off 0)
      (dotimes (d *romfs-n*)
        (when (= (rn :dir d) 1)
          (let ((prev rom-none) (end2 (+ (rn :first d) (rn :count d))))
            (declare (type u32 prev end2))
            (loop for c from (rn :first d) below end2
                  do (when (= (rn :dir c) 0)
                       (let ((e (+ ftab off)) (b (mod (romfs-hash (rn :toff d) c) fbuckets)))
                         (declare (type u32 e b))
                         (when (/= prev rom-none) (m32 (+ ftab prev 4) off))   ; the one before: its sibling
                         (setq data (logand (+ data 15) (lognot 15)))
                         (m32 e (rn :toff d))
                         (m32 (+ e 4) rom-none)
                         (m64 (+ e 8) data)
                         (m64 (+ e 16) (rn64 :size c))
                         (m32 (+ e 24) (m32-get (+ fhash (* 4 b))))
                         (m32 (+ fhash (* 4 b)) off)
                         (m32 (+ e 28) (rn :nlen c))
                         (romfs-entry-name (+ e rom-file-entry) c)
                         (rn-set :toff c off)
                         (rn64-set :data c data)
                         (rn-set :file nf c)
                         (setq nf (+ nf 1) prev off data (+ data (rn64 :size c))
                               off (+ off (entry-size rom-file-entry c)))))))))
      ;; the folders' entries, now that their first files are known
      (dotimes (k *romfs-n*)
        (when (= (rn :dir k) 1)
          (let* ((e (+ dtab (rn :toff k))) (parent (rn :toff (rn :parent k)))
                 (next (+ k 1)) (sib rom-none) (b (mod (romfs-hash parent k) dbuckets)))
            (declare (type u32 e parent next sib b))
            (loop while (and (< next *romfs-n*) (= (rn :dir next) 0)) do (setq next (+ next 1)))
            (when (and (/= k 0) (< next *romfs-n*) (= (rn :parent next) (rn :parent k)))
              (setq sib (rn :toff next)))
            (m32 e parent)
            (m32 (+ e 4) sib)
            (m32 (+ e 8) (romfs-first-of k 1))
            (m32 (+ e 12) (romfs-first-of k 0))
            (m32 (+ e 16) (m32-get (+ dhash (* 4 b))))
            (m32 (+ dhash (* 4 b)) (rn :toff k))
            (m32 (+ e 20) (rn :nlen k))
            (romfs-entry-name (+ e rom-dir-entry) k))))
      (setq *romfs-meta-size* end
            *romfs-data-off* (logand (+ end #x1FF) (lognot #x1FF))
            *romfs-size* (+ *romfs-data-off* data)
            *romfs-dirs* ndirs *romfs-files* nf)
      (dotimes (i nf)
        (let ((c (rn :file i)))
          (declare (type u32 c))
          (rn64-set :data c (+ (rn64 :data c) *romfs-data-off*))))
      (m64 0 #x50)
      (m64 8 dhash)
      (m64 16 (* 4 dbuckets))
      (m64 24 dtab)
      (m64 32 dbytes)
      (m64 40 fhash)
      (m64 48 (* 4 fbuckets))
      (m64 56 ftab)
      (m64 64 fbytes)
      (m64 72 *romfs-data-off*)
      nil)))

;;; ---- the RomFS --------------------------------------------------------------------------

(defun romfs-region ()
  "the region of the counted nodes, names and tables, in the staging area ->
   0, or 1 when the staging area cannot hold it"
  (let* ((meta (romfs-meta-bytes *rc-dirs* *rc-files* *rc-dbytes* *rc-fbytes*))
         (nodes (* rom-node-bytes *rc-nodes*))
         (bytes (+ nodes (* 64 (ceiling *rc-names* 64)) meta)))
    (declare (type u64 meta nodes bytes))
    (if (>= bytes (- stage-size (- *stage-top* stage-base)))
        1
        (let ((p (stage-alloc (wrap 32 bytes))))
          (setq *rn-base* p *rn-cap* *rc-nodes* *rn-pool* (+ p (wrap 32 nodes)) *rn-pool-cap* *rc-names*
                *romfs-meta* (+ p (wrap 32 nodes) (* 64 (ceiling *rc-names* 64))))
          0))))

(defun romfs-init (dir len)
  "the RomFS of the game folder named by the LEN bytes at flat DIR (see the header)"
  (declare (type u32 dir len))
  (romfs-close-open)
  (when (/= *romfs-h* 0) (host-file-close (- *romfs-h* 1)))
  (setq *romfs-kind* +romfs-none+ *romfs-size* 0 *romfs-h* 0 *romfs-n* 0 *romfs-dirs* 0 *romfs-files* 0
        *romfs-meta-size* 0 *romfs-data-off* 0 *romfs-base* 0 *romfs-game-len* (min len romfs-game-max))
  (dotimes (i *romfs-game-len*) (setf (aref *romfs-game* i) (mem-read 8 (+ dir i))))
  (let* ((top *stage-top*) (p (romfs-stage-romfs 4)) (h 0))
    (declare (type (signed-byte 32) h))
    (put-literal (+ p *romfs-path-len*) ".bin")
    (setq h (host-file-open p (+ *romfs-path-len* 4)))
    (setq *stage-top* top)
    (cond
      ((>= h 0)
       (setq *romfs-kind* +romfs-image+ *romfs-h* (+ h 1) *romfs-size* (wrap 64 (max 0 (host-file-size h)))))
      ((/= (romfs-count) 0)
       (say 0 "fs: a path in the game's romfs/ passes the kit's " (udec romfs-path-max) " bytes: no RomFS"))
      ((= *rc-nodes* 1) nil)
      ((/= (romfs-region) 0)
       (say 0 "fs: the staging area cannot hold the tables of the game's romfs/ (" (udec *rc-nodes*)
            " folders and files, " (udec *rc-names*) " bytes of names): no RomFS"))
      ((/= (romfs-list) 0)
       (say 0 "fs: the game's romfs/ changed while it was read: no RomFS"))
      (t (romfs-layout) (setq *romfs-kind* +romfs-built+))))
  (case *romfs-kind*
    (1 (say 1 "fs: the RomFS: romfs.bin, " (udec *romfs-size*) " bytes"))
    (2 (say 1 "fs: the RomFS: made from romfs/, " (udec *romfs-dirs*) " folders, " (udec *romfs-files*) " files, "
            (udec *romfs-size*) " bytes"))
    (t (setq *romfs-n* 0) (say 1 "fs: the game has no RomFS (no romfs.bin, nothing in romfs/)")))
  nil)

(defun romfs-init-dump ()
  "the RomFS of the program's NSP or XCI (src/os/horizon/loader/dump.lisp): its NCA's, decrypted as it is read"
  (romfs-close-open)
  (when (/= *romfs-h* 0) (host-file-close (- *romfs-h* 1)))
  (setq *romfs-kind* +romfs-none+ *romfs-size* 0 *romfs-h* 0 *romfs-n* 0 *romfs-dirs* 0 *romfs-files* 0
        *romfs-meta-size* 0 *romfs-data-off* 0 *romfs-base* 0 *romfs-game-len* 0)
  (if (= *dump-romfs* 1)
      (progn (setq *romfs-kind* +romfs-dump+ *romfs-size* *dump-romfs-size*)
             (say 1 "fs: the RomFS: the dump's, " (udec *romfs-size*) " bytes, read in place"))
      (say 1 "fs: the dump's program has no RomFS"))
  nil)

(defun romfs-init-nro ()
  "the RomFS among the assets of the program's NRO (src/os/horizon/loader/nro.lisp): an image read in place
   from the NRO's file, at its offset there"
  (romfs-close-open)
  (when (/= *romfs-h* 0) (host-file-close (- *romfs-h* 1)))
  (setq *romfs-kind* +romfs-none+ *romfs-size* 0 *romfs-h* 0 *romfs-n* 0 *romfs-dirs* 0 *romfs-files* 0
        *romfs-meta-size* 0 *romfs-data-off* 0 *romfs-base* 0 *romfs-game-len* 0)
  (let* ((top *stage-top*) (p (stage-alloc *nro-path-len*)) (h 0))
    (declare (type u32 p) (type (signed-byte 32) h))
    (dotimes (k *nro-path-len*) (mem-write 8 (+ p k) (aref *nro-path* k)))
    (setq h (host-file-open p *nro-path-len*))
    (setq *stage-top* top)
    (if (< h 0)
        (say 0 "fs: the NRO's file could not be opened again for its RomFS (" (hex (wrap 32 h) 8) "): no RomFS")
        (progn (setq *romfs-kind* +romfs-image+ *romfs-h* (+ h 1) *romfs-size* *nro-romfs-size* *romfs-base* *nro-romfs-off*)
               (say 1 "fs: the RomFS: the NRO's, " (udec *romfs-size*) " bytes at " (udec *romfs-base*) " of its file")))
    nil))

(defun romfs-file-read (c rel dst n)
  "N bytes of file node C at REL into the wide space at DST -> 0, or -1"
  (declare (type u32 c) (type u64 rel dst n))
  (when (/= *romfs-open* (+ c 1))
    (romfs-close-open)
    (let ((top *stage-top*) (h -1))
      (declare (type u32 top) (type (signed-byte 32) h))
      (when (> *mod-dir-len* 0)
        (let ((mp (romfs-node-mod-path c)))
          (declare (type u32 mp))
          (setq h (host-file-open mp *romfs-path-len*))
          (setq *stage-top* top)))
      (when (< h 0)
        (let ((p (romfs-node-path c)))
          (declare (type u32 p))
          (setq h (host-file-open p *romfs-path-len*))
          (setq *stage-top* top)))
      (when (>= h 0) (setq *romfs-open* (+ c 1) *romfs-open-h* (wrap 32 h)))))
  (if (/= *romfs-open* (+ c 1))
      (progn (zero-wide dst n) -1)
      (host-file-to-wide *romfs-open-h* rel dst n)))

(defun romfs-read (off dst size)
  "SIZE bytes of the image at OFF into the wide space at DST (the caller
   checked the range) -> 0, or -1 when a part could not be read from the
   host (that part 0)"
  (declare (type u64 off dst size))
  (let ((r 0) (o off) (d dst) (left size))
    (declare (type (signed-byte 32) r) (type u64 o d left))
    (cond
      ((= *romfs-kind* +romfs-image+)
       (setq r (host-file-to-wide (- *romfs-h* 1) (+ *romfs-base* off) dst size)))
      ((= *romfs-kind* +romfs-dump+)
       ;; through the staging area, a piece at a time, as host-file-to-wide
       (let ((top *stage-top*) (buf (stage-alloc romfs-chunk)))
         (declare (type u32 top buf))
         (loop while (> left 0) do
           (let ((n (min romfs-chunk left)))
             (declare (type u64 n))
             (if (= (dump-romfs-read o buf (wrap 32 n)) 0)
                 (copy-to-wide buf d n)
                 (progn (zero-wide d n) (setq r -1)))
             (setq o (+ o n) d (+ d n) left (- left n))))
         (setq *stage-top* top)))
      (t
        (loop while (> left 0) do
          (let ((n 0))
            (declare (type u64 n))
            (if (< o *romfs-meta-size*)
                (progn (setq n (min left (- *romfs-meta-size* o)))
                       (copy-to-wide (+ *romfs-meta* (wrap 32 o)) d n))
                ;; the last file that starts at or before O
                (let ((lo 0) (hi *romfs-files*))
                  (declare (type u32 lo hi))
                  (loop while (< lo hi) do
                    (let ((mid (+ lo (ash (- hi lo) -1))))
                      (declare (type u32 mid))
                      (if (<= (rn64 :data (rn :file mid)) o) (setq lo (+ mid 1)) (setq hi mid))))
                  (let ((c (if (> lo 0) (rn :file (- lo 1)) 0)))
                    (declare (type u32 c))
                    (if (and (> lo 0) (< (- o (rn64 :data c)) (rn64 :size c)))
                        (progn (setq n (min left (- (+ (rn64 :data c) (rn64 :size c)) o)))
                               (when (/= (romfs-file-read c (- o (rn64 :data c)) d n) 0) (setq r -1)))
                        ;; padding: up to the next file, or past the last
                        (progn (setq n (if (< lo *romfs-files*)
                                           (min left (- (rn64 :data (rn :file lo)) o))
                                           left))
                               (zero-wide d n))))))
            (setq o (+ o n) d (+ d n) left (- left n))))))
    r))
