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
;;;;
;;;; LayeredFS mods (ported from ScarletNX's rnode_image, rnode_lay, romfs_build):
;;;; when any active mod (*MOD-DIRS* / *MOD-DIR*) has a <mod>/romfs/ directory,
;;;; the base RomFS (extracted romfs/, romfs.bin / NRO image, or NSP/XCI dump)
;;;; is parsed into the in-memory node tree, each mod's <mod>/romfs/ is layered
;;;; over it in order (last mod wins: replacing files with updated sizes, adding
;;;; new files and directories), and unified RomFS tables are rebuilt. Untouched
;;;; image/dump files read directly from their base image/dump offset; mod files
;;;; read from their winning mod host file. When no active mod has <mod>/romfs/,
;;;; the zero-overhead unlayered path is used untouched.

(in-package :os.horizon.fs)

(defconstant +romfs-none+ 0)
(defconstant +romfs-image+ 1)            ; romfs.bin, read in place
(defconstant +romfs-built+ 2)            ; made from romfs/
(defconstant +romfs-dump+ 3)             ; the program's NCA's, read in place (src/os/horizon/loader/dump.lisp)
(defconstant romfs-game-max 512)         ; the game folder's path
(defconstant romfs-path-max 4096)        ; a host path below the game folder
(defconstant romfs-chunk #x200000)       ; a read's piece, through the staging area (2 MiB)
(defconstant rom-none #xFFFFFFFF)
(defconstant rom-dir-entry #x18)
(defconstant rom-file-entry #x20)
(defconstant rom-depth-max 256)
(defconstant rom-node-bytes 72)          ; twelve u32 fields (48B) and three u64 fields (24B)
(defconstant +rsrc-game+ 0)              ; base extracted romfs/
(defconstant +rsrc-image+ 1)             ; base romfs.bin or NRO image (*romfs-h* at *romfs-base* + :src-off)
(defconstant +rsrc-dump+ 2)              ; base dump (*dump-romfs* via dump-romfs-read at :src-off)
(defconstant +rsrc-mod-base+ 3)          ; mod slot mi = (- src +rsrc-mod-base+)
(defconstant romfs-open-slots 12)        ; LRU cache of open host file handles (leaves headroom under Win32 HOST_FILE_MAX=16)
(defconstant +romfs-cache-kit+ 0)                  ; kit 0 avoids claiming/evicting a BLOBCACHE_KITS slot
(defconstant +romfs-cache-seed+ #x524F4D4653494458) ; "ROMFSIDX" key domain separation
(defconstant +romfs-cache-magic+ #x52465343)       ; "RFSC"
(defconstant +romfs-cache-ver+ 2)
(defconstant +romfs-cache-buf-cap+ 262144)         ; 256 KiB chunk buffer
(defconstant +romfs-cache-hdr-bytes+ 72)
(defconstant +romfs-cache-max-parts+ 64)           ; up to 16 MiB cached index
(defconstant +romfs-cache-node-bytes+ 32)
(defconstant +romfs-cache-max-stamps+ 4096)

(declaim (type u32 *romfs-kind* *romfs-layered* *romfs-n* *romfs-names-used* *romfs-dirs* *romfs-files*
               *romfs-meta-size* *romfs-game-len* *romfs-h* *romfs-open-clock* *romfs-open-hits*
               *romfs-open-misses* *romfs-path-len* *romfs-gen*
               *romfs-cache-hits* *romfs-cache-misses* *romfs-cache-saves*
               *rn-base* *rn-cap* *rn-pool* *rn-pool-cap* *romfs-meta* *rc-nodes* *rc-names* *rc-dirs*
               *rc-files* *rc-dbytes* *rc-fbytes* *ri-dirs-left* *ri-files-left*)
         (type u64 *romfs-size* *romfs-data-off* *romfs-ck-lo* *romfs-ck-hi* *romfs-ck-mtime* *romfs-ck-fp*)
         (type (simple-array u8 (512)) *romfs-game*)
         (type (simple-array u8 (262144)) *romfs-cache-buf*)
         (type (simple-array u32 (4096)) *romfs-stamp-dir*)
         (type (simple-array u64 (4096)) *romfs-stamp-mt*)
         (type (simple-array u32 (12)) *romfs-open-node* *romfs-open-h* *romfs-open-tick* *romfs-open-pin*))
(defparameter *romfs-kind* +romfs-none+)
(defparameter *romfs-layered* 0)         ; 1 when built with LayeredFS mod overlay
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
(defparameter *romfs-open-node* (make-array 12 :element-type 'u32 :initial-element 0)) ; node + 1, or 0
(defparameter *romfs-open-h* (make-array 12 :element-type 'u32 :initial-element 0))    ; host handle
(defparameter *romfs-open-tick* (make-array 12 :element-type 'u32 :initial-element 0)) ; LRU clock tick
(defparameter *romfs-open-pin* (make-array 12 :element-type 'u32 :initial-element 0))  ; active unlocked-read refcount
(defparameter *romfs-open-clock* 0)
(defparameter *romfs-open-hits* 0)
(defparameter *romfs-open-misses* 0)
(defparameter *romfs-path-len* 0)
(defparameter *romfs-gen* 1)              ; bumped on every RomFS init/reset/layered rebuild
(defparameter *romfs-cache-hits* 0)
(defparameter *romfs-cache-misses* 0)
(defparameter *romfs-cache-saves* 0)
(defparameter *romfs-ck-lo* 0)
(defparameter *romfs-ck-hi* 0)
(defparameter *romfs-ck-mtime* 0)
(defparameter *romfs-ck-fp* 0)
(defparameter *romfs-cache-buf* (make-array 262144 :element-type 'u8 :initial-element 0))
(defparameter *romfs-stamp-dir* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *romfs-stamp-mt* (make-array 4096 :element-type 'u64 :initial-element 0))
;; the first walk's counts: nodes, name bytes, folders, files, the folder and file tables' bytes
(defparameter *rc-nodes* 0)
(defparameter *rc-names* 0)
(defparameter *rc-dirs* 0)
(defparameter *rc-files* 0)
(defparameter *rc-dbytes* 0)
(defparameter *rc-fbytes* 0)
(defparameter *ri-dirs-left* 0)
(defparameter *ri-files-left* 0)
;; the folders and files: node 0 is the root. The region at *RN-BASE* holds *RN-CAP* nodes, field by field
;; (RN, RN64); the names at *RN-POOL*; the header and tables at *ROMFS-META*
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
    (or (position f '(:parent :name :nlen :dir :first :count :toff :file :next :src :bdir :pad))
        (error "no node field ~S" f)))
  (defun rn64-field (f)
    "a node's u64 field F: its 8-byte slot number (after 12 u32 fields = 6 u64 slots)"
    (or (case f (:size 6) (:data 7) (:src-off 8))
        (error "no node u64 field ~S" f))))

;; node K's u32 field F (:parent, :name, :nlen, :dir, :first, :count, :toff, :file, :next, :src, :bdir, :pad)
(defmacro rn (f k) `(mem-read 32 (+ *rn-base* (* 4 (+ (* ,(rn-field f) *rn-cap*) ,k)))))
(defmacro rn-set (f k v) `(mem-write 32 (+ *rn-base* (* 4 (+ (* ,(rn-field f) *rn-cap*) ,k))) ,v))
;; node K's u64 field: :size, :data (output offset), or :src-off (base image/dump byte offset)
(defmacro rn64 (f k) `(mem-read 64 (+ *rn-base* (* 8 (+ (* ,(rn64-field f) *rn-cap*) ,k)))))
(defmacro rn64-set (f k v) `(mem-write 64 (+ *rn-base* (* 8 (+ (* ,(rn64-field f) *rn-cap*) ,k))) ,v))
(defmacro pool-byte (i) `(mem-read 8 (+ *rn-pool* ,i)))

;;; ---- the host's side ----------------------------------------------------------------------

(defun romfs-bump-gen ()
  "advance the RomFS generation counter to invalidate downstream path-lookup caches"
  (setq *romfs-gen* (wrap 32 (+ *romfs-gen* 1)))
  nil)

(defun romfs-close-open ()
  (dotimes (i romfs-open-slots)
    (when (/= (aref *romfs-open-node* i) 0)
      (host-file-close (aref *romfs-open-h* i))
      (setf (aref *romfs-open-node* i) 0
            (aref *romfs-open-h* i) 0
            (aref *romfs-open-tick* i) 0
            (aref *romfs-open-pin* i) 0)))
  (setq *romfs-open-clock* 0 *romfs-open-hits* 0 *romfs-open-misses* 0)
  nil)

(defun romfs-open-release (h slot)
  "Under machine lock: unpin LRU slot SLOT (or close one-shot handle H when SLOT == ROMFS-OPEN-SLOTS + 1)."
  (declare (type u32 h slot))
  (cond ((< slot romfs-open-slots)
         (when (> (aref *romfs-open-pin* slot) 0)
           (setf (aref *romfs-open-pin* slot) (- (aref *romfs-open-pin* slot) 1))))
        ((= slot (+ romfs-open-slots 1))
         (host-file-close h)))
  nil)

(defun romfs-open-acquire (c src)
  "Under machine lock: return (values h slot) for file node C via the 12-slot LRU cache, or (values -1 0) on error.
   Caller must pair a non-negative H with (ROMFS-OPEN-RELEASE H SLOT) under machine lock."
  (declare (type u32 c src))
  (let ((key (+ c 1))
        (hit romfs-open-slots))
    (declare (type u32 key hit))
    (dotimes (i romfs-open-slots)
      (when (= (aref *romfs-open-node* i) key)
        (setq hit i)
        (return)))
    (when (< hit romfs-open-slots)
      (setq *romfs-open-clock* (wrap 32 (+ *romfs-open-clock* 1))
            *romfs-open-hits* (wrap 32 (+ *romfs-open-hits* 1)))
      (setf (aref *romfs-open-tick* hit) *romfs-open-clock*
            (aref *romfs-open-pin* hit) (+ (aref *romfs-open-pin* hit) 1))
      (return-from romfs-open-acquire (values (sext 32 (aref *romfs-open-h* hit)) hit)))
    (let ((slot romfs-open-slots)
          (best-age 0))
      (declare (type u32 slot best-age))
      (dotimes (i romfs-open-slots)
        (cond
          ((= (aref *romfs-open-node* i) 0)
           (setq slot i)
           (return))
          ((= (aref *romfs-open-pin* i) 0)
           (let ((age (wrap 32 (- *romfs-open-clock* (aref *romfs-open-tick* i)))))
             (declare (type u32 age))
             (when (or (= slot romfs-open-slots) (> age best-age))
               (setq slot i best-age age))))))
      (when (and (< slot romfs-open-slots) (/= (aref *romfs-open-node* slot) 0))
        (host-file-close (aref *romfs-open-h* slot))
        (setf (aref *romfs-open-node* slot) 0
              (aref *romfs-open-h* slot) 0
              (aref *romfs-open-tick* slot) 0
              (aref *romfs-open-pin* slot) 0))
      (let* ((top *stage-top*)
             (p (if (>= src +rsrc-mod-base+)
                    (romfs-node-mod-slot-path (- src +rsrc-mod-base+) c)
                    (romfs-node-path c)))
             (h (if (/= p 0) (host-file-open p *romfs-path-len*) -1)))
        (declare (type u32 top p) (type (signed-byte 32) h))
        ;; Under host FD pressure (e.g. 16-handle Win32/ref host), evict oldest unpinned LRU and retry once
        (when (and (< h 0) (/= p 0))
          (let ((victim romfs-open-slots) (v-age 0))
            (declare (type u32 victim v-age))
            (dotimes (i romfs-open-slots)
              (when (and (/= (aref *romfs-open-node* i) 0) (= (aref *romfs-open-pin* i) 0))
                (let ((age (wrap 32 (- *romfs-open-clock* (aref *romfs-open-tick* i)))))
                  (declare (type u32 age))
                  (when (or (= victim romfs-open-slots) (> age v-age))
                    (setq victim i v-age age)))))
            (when (< victim romfs-open-slots)
              (host-file-close (aref *romfs-open-h* victim))
              (setf (aref *romfs-open-node* victim) 0
                    (aref *romfs-open-h* victim) 0
                    (aref *romfs-open-tick* victim) 0
                    (aref *romfs-open-pin* victim) 0)
              (setq slot victim
                    h (host-file-open p *romfs-path-len*)))))
        (setq *stage-top* top)
        (if (< h 0)
            (values -1 0)
            (progn
              (setq *romfs-open-clock* (wrap 32 (+ *romfs-open-clock* 1))
                    *romfs-open-misses* (wrap 32 (+ *romfs-open-misses* 1)))
              (if (< slot romfs-open-slots)
                  (progn
                    (setf (aref *romfs-open-node* slot) key
                          (aref *romfs-open-h* slot) (wrap 32 h)
                          (aref *romfs-open-tick* slot) *romfs-open-clock*
                          (aref *romfs-open-pin* slot) 1)
                    (values h slot))
                  (values h (+ romfs-open-slots 1)))))))))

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

(defun romfs-mod-slot-count ()
  "Number of active mod roots (multi-mod packed table, or 1 for legacy *MOD-DIR*)."
  (if (> *mod-dir-count* 0)
      *mod-dir-count*
      (if (> *mod-dir-len* 0) 1 0)))

(defun romfs-mod-slot-id (idx)
  "Slot ID for active mod IDX: 0..*MOD-DIR-COUNT*-1, or +MAX-MOD-DIRS+ for legacy *MOD-DIR*."
  (declare (type u32 idx))
  (if (> *mod-dir-count* 0) idx +max-mod-dirs+))

(defun romfs-stage-mod-slot-romfs (mi extra)
  "Stage <mod(MI)>/romfs with room for EXTRA bytes -> address (or 0 on OOM/empty); length in *ROMFS-PATH-LEN*."
  (declare (type u32 mi extra))
  (let ((mlen (if (< mi +max-mod-dirs+) (aref *mod-dir-lens* mi) *mod-dir-len*))
        (mbase (if (< mi +max-mod-dirs+) (aref *mod-dir-offs* mi) 0)))
    (declare (type u32 mlen mbase))
    (if (= mlen 0)
        0
        (let* ((lastb (if (< mi +max-mod-dirs+)
                          (aref *mod-dirs* (+ mbase (- mlen 1)))
                          (aref *mod-dir* (- mlen 1))))
               (sep (if (path-sep-p lastb) 0 1))
               (base (+ mlen sep))
               (p (stage-alloc (+ base 5 extra))))
          (declare (type u32 lastb sep base p))
          (if (= p 0)
              0
              (progn
                (if (< mi +max-mod-dirs+)
                    (dotimes (i mlen) (mem-write 8 (+ p i) (aref *mod-dirs* (+ mbase i))))
                    (dotimes (i mlen) (mem-write 8 (+ p i) (aref *mod-dir* i))))
                (when (= sep 1) (mem-write 8 (+ p mlen) 47))
                (put-literal (+ p base) "romfs")
                (setq *romfs-path-len* (+ base 5))
                p))))))

(defun romfs-node-mod-slot-path (mi k)
  "Host path of node K under <mod(MI)>/romfs -> address (or 0 on OOM); length in *ROMFS-PATH-LEN*."
  (declare (type u32 mi k))
  (let ((j k) (extra 0))
    (declare (type u32 j extra))
    (loop while (/= j 0) do (setq extra (+ extra 1 (rn :nlen j)) j (rn :parent j)))
    (let ((p (romfs-stage-mod-slot-romfs mi extra)))
      (declare (type u32 p))
      (if (= p 0)
          0
          (let* ((len (+ *romfs-path-len* extra)) (at len))
            (declare (type u32 len at))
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
            p)))))

(defun romfs-mod-has-romfs-p (mi)
  "1 when <mod(MI)>/romfs has at least one entry, else 0."
  (declare (type u32 mi))
  (let* ((top *stage-top*)
         (p (romfs-stage-mod-slot-romfs mi 0))
         (plen *romfs-path-len*)
         (tmp (if (/= p 0) (stage-alloc #x300) 0))
         (ok 0))
    (declare (type u32 top p plen tmp ok))
    (when (and (/= p 0) (/= tmp 0))
      (when (>= (host-file-dirent p plen 0 tmp #x300) 0)
        (setq ok 1)))
    (setq *stage-top* top)
    ok))

(defun romfs-any-mod-romfs-p ()
  "1 when any active mod has a non-empty <mod>/romfs directory, else 0."
  (let ((n (romfs-mod-slot-count)) (found 0))
    (declare (type u32 n found))
    (dotimes (i n)
      (when (and (= found 0) (= (romfs-mod-has-romfs-p (romfs-mod-slot-id i)) 1))
        (setq found 1)))
    found))

(defun romfs-dump-to-wide (off dst size)
  "SIZE bytes of the dump's RomFS at OFF into wide DST -> 0, or -1 on read error."
  (declare (type u64 off dst size))
  (if (= size 0)
      0
      (progn
        ;; Direct-to-wide zero-copy fast path (falls back cleanly to staged copy on guarded pages / BKTR / NCZ)
        (when (<= size #x40000000)
          (when (= (dump-romfs-read-wide off dst (wrap 32 size)) 1)
            (return-from romfs-dump-to-wide 0)))
        (let ((top *stage-top*) (buf (stage-alloc (wrap 32 (min romfs-chunk size))))
              (o off) (d dst) (left size) (r 0))
          (declare (type u32 top buf) (type u64 o d left) (type (signed-byte 32) r))
          (if (= buf 0)
              (progn (zero-wide dst size) (setq r -1))
              (loop while (> left 0) do
                (let ((n (min romfs-chunk left)))
                  (declare (type u64 n))
                  (if (= (dump-romfs-read o buf (wrap 32 n)) 0)
                      (copy-to-wide buf d n)
                      (progn (zero-wide d n) (setq r -1)))
                  (setq o (+ o n) d (+ d n) left (- left n)))))
          (setq *stage-top* top)
          r))))

(defun copy-to-wide (src dst n)
  "N bytes of the flat space at SRC to the wide space at DST"
  (declare (type u32 src) (type u64 dst n))
  (when (> n 0)
    (host-wmem-copy-from-flat dst src (wrap 32 n)))
  nil)

(defun zero-wide (dst n)
  (declare (type u64 dst n))
  (when (> n 0)
    (host-wmem-zero dst n))
  nil)

(defun host-file-to-wide (h off dst n)
  "N bytes of host file H at OFF into the wide space at DST -> 0, or -1 when part of it could not be read (that part 0)."
  (declare (type u32 h) (type u64 off dst n))
  (if (= n 0)
      0
      (progn
        ;; Direct-to-wide zero-copy fast path (falls back cleanly to staged copy on short/EOF/guarded page)
        (when (<= n #x40000000)
          (when (= (host-file-read-wide h off dst (wrap 32 n)) n)
            (return-from host-file-to-wide 0)))
        (let ((top *stage-top*) (buf (stage-alloc (wrap 32 (min romfs-chunk n)))) (done 0) (r 0))
          (declare (type u32 top buf) (type u64 done) (type (signed-byte 32) r))
          (if (= buf 0)
              (progn (zero-wide dst n) (setq r -1))
              (loop while (< done n) do
                (let* ((k (min romfs-chunk (- n done)))
                       (got (host-file-read h (+ off done) buf (wrap 32 k))))
                  (declare (type u64 k) (type (signed-byte 64) got))
                  (if (= got k)
                      (copy-to-wide buf (+ dst done) k)
                      (progn (when (> got 0) (copy-to-wide buf (+ dst done) (wrap 64 got)))
                             (zero-wide (+ dst done (max got 0)) (- k (wrap 64 (max got 0))))
                             (setq r -1)))
                  (setq done (+ done k)))))
          (setq *stage-top* top)
          r))))

;;; ---- the folder counted, then listed ------------------------------------------------------

(defun name-entry (fixed nlen)
  "the table bytes of an entry whose fixed part is FIXED bytes, with a name of NLEN bytes"
  (declare (type u32 fixed nlen))
  (+ fixed (logand (+ nlen 3) (lognot 3))))

(defun romfs-count-staged (p root-len)
  "Walk host directory staged at P (ROOT-LEN bytes, with ROMFS-PATH-MAX spare bytes after it)
   depth first and ADD its counts into *RC-NODES*, *RC-NAMES*, *RC-DIRS*, *RC-FILES*,
   *RC-DBYTES*, *RC-FBYTES* -> 0, or 1 when a path passes ROMFS-PATH-MAX."
  (declare (type u32 p root-len))
  (let* ((top *stage-top*) (len root-len) (lim (+ root-len romfs-path-max))
         (stack (stage-alloc (* 4 rom-depth-max))) (d 0) (over 0) (done 0))
    (declare (type u32 top len lim stack d over done))
    (if (= stack 0)
        (setq over 1)
        (progn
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
                         (if (>= (+ d 1) rom-depth-max)
                             (setq over 1 done 1)
                             (progn (setq *rc-dirs* (+ *rc-dirs* 1)
                                          *rc-dbytes* (+ *rc-dbytes* (name-entry rom-dir-entry nl)))
                                    (mem-write 8 (+ p len) 47)
                                    (setq len (+ len 1 nl) d (+ d 1))
                                    (mem-write 32 (+ stack (* 4 d)) 0)))
                         (progn (setq *rc-files* (+ *rc-files* 1)
                                      *rc-fbytes* (+ *rc-fbytes* (name-entry rom-file-entry nl)))
                                (mem-write 32 (+ stack (* 4 d)) (+ (mem-read 32 (+ stack (* 4 d))) 1)))))))))))
    (setq *stage-top* top)
    over))

(defun romfs-count ()
  "romfs/ walked depth first: its counts in *RC-NODES*, *RC-NAMES*,
   *RC-DIRS*, *RC-FILES*, *RC-DBYTES* and *RC-FBYTES* (the root counted) ->
   0, or 1 when a path passes ROMFS-PATH-MAX"
  (setq *rc-nodes* 1 *rc-names* 0 *rc-dirs* 1 *rc-files* 0 *rc-dbytes* rom-dir-entry *rc-fbytes* 0)
  (let* ((top *stage-top*) (p (romfs-stage-romfs romfs-path-max)) (r 0))
    (declare (type u32 top p r))
    (setq r (if (= p 0) 1 (romfs-count-staged p *romfs-path-len*)))
    (setq *stage-top* top)
    r))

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
          (rn-set :first k rom-none)
          (rn-set :count k 0)
          (rn-set :next k rom-none)
          (rn-set :src k +rsrc-game+)
          (rn64-set :size k 0)
          (rn64-set :src-off k 0)
          (setq *romfs-names-used* (+ *romfs-names-used* len) *romfs-n* (+ k 1))
          k))))

(defun romfs-list ()
  "romfs/ listed breadth first into the nodes (unlayered fast path) -> 0, or 1 when it does not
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

;;; ---- LayeredFS tree merge & base image/dump parser --------------------------------------

(defun flat-le32 (a)
  "Little-endian u32 at flat address A (unaligned-safe)."
  (declare (type u32 a))
  (logior (mem-read 8 a)
          (ash (mem-read 8 (+ a 1)) 8)
          (ash (mem-read 8 (+ a 2)) 16)
          (ash (mem-read 8 (+ a 3)) 24)))

(defun flat-le64 (a)
  "Little-endian u64 at flat address A (unaligned-safe)."
  (declare (type u32 a))
  (logior (wrap 64 (flat-le32 a))
          (ash (wrap 64 (flat-le32 (+ a 4))) 32)))

(defun romfs-name-valid-p (a nlen)
  "1 when the NLEN bytes at flat A form a valid RomFS entry name (non-empty, no NUL or '/'), else 0."
  (declare (type u32 a nlen))
  (if (= nlen 0)
      0
      (let ((ok 1))
        (declare (type u32 ok))
        (dotimes (i nlen)
          (let ((b (mem-read 8 (+ a i))))
            (declare (type u32 b))
            (when (or (= b 0) (= b 47)) (setq ok 0))))
        ok)))

(defun rnode-name-cmp (k name nlen)
  "Unsigned byte comparison of node K's name against NLEN bytes at flat NAME -> -1, 0, or 1."
  (declare (type u32 k name nlen))
  (let* ((kn (rn :name k)) (kl (rn :nlen k)) (m (min kl nlen)) (r 0))
    (declare (type u32 kn kl m) (type (signed-byte 32) r))
    (dotimes (i m)
      (when (= r 0)
        (let ((a (pool-byte (+ kn i))) (b (mem-read 8 (+ name i))))
          (declare (type u32 a b))
          (cond ((< a b) (setq r -1))
                ((> a b) (setq r 1))))))
    (when (= r 0)
      (cond ((< kl nlen) (setq r -1))
            ((> kl nlen) (setq r 1))))
    r))

(defun rnode-child (dir last name nlen is-dir)
  "Find or insert child NAME (NLEN bytes at flat NAME) under folder DIR in sorted byte order.
   LAST is the previously returned child for DIR (or ROM-NONE) for O(1) sorted insertion.
   If an entry of the opposite kind exists, replaces it in-place (detaching any old subtree).
   Returns node index, or *RN-CAP* on overflow."
  (declare (type u32 dir last name nlen is-dir))
  (let ((prev rom-none) (cur (rn :first dir)))
    (declare (type u32 prev cur))
    (when (and (/= last rom-none) (< (rnode-name-cmp last name nlen) 0))
      (setq prev last cur (rn :next last)))
    (loop while (and (/= cur rom-none) (< (rnode-name-cmp cur name nlen) 0)) do
      (setq prev cur cur (rn :next cur)))
    (if (and (/= cur rom-none) (= (rnode-name-cmp cur name nlen) 0))
        (progn
          (when (/= (rn :dir cur) is-dir)
            (rn-set :dir cur is-dir)
            (rn-set :first cur rom-none)
            (rn-set :count cur 0)
            (rn-set :src cur +rsrc-game+)
            (rn64-set :size cur 0)
            (rn64-set :src-off cur 0))
          cur)
        (let ((n (romfs-add dir name nlen is-dir)))
          (declare (type u32 n))
          (if (= n *rn-cap*)
              *rn-cap*
              (progn
                (rn-set :first n rom-none)
                (rn-set :next n cur)
                (if (= prev rom-none)
                    (rn-set :first dir n)
                    (rn-set :next prev n))
                n))))))

(defun romfs-lay-staged (p root-len src)
  "Overlay host directory staged at P (ROOT-LEN bytes, with ROMFS-PATH-MAX spare bytes after it)
   onto the RNode tree rooted at 0, tagging files with backing SRC -> 0 or 1 on overflow."
  (declare (type u32 p root-len src))
  (let* ((top *stage-top*) (len root-len) (lim (+ root-len romfs-path-max))
         (idx-stk (stage-alloc (* 4 rom-depth-max)))
         (dir-stk (stage-alloc (* 4 rom-depth-max)))
         (last-stk (stage-alloc (* 4 rom-depth-max)))
         (d 0) (over 0) (done 0))
    (declare (type u32 top len lim idx-stk dir-stk last-stk d over done))
    (if (or (= idx-stk 0) (= dir-stk 0) (= last-stk 0))
        (setq over 1)
        (progn
          (mem-write 32 idx-stk 0)
          (mem-write 32 dir-stk 0)
          (mem-write 32 last-stk rom-none)
          (loop while (= done 0) do
            (let* ((di (mem-read 32 (+ idx-stk (* 4 d))))
                   (e (if (< (+ len 1 #x300) lim)
                          (host-file-dirent p len di (+ p len 1) #x300)
                          -1)))
              (declare (type u32 di) (type (signed-byte 32) e))
              (cond
                ((and (< e 0) (>= (+ len 1 #x300) lim)) (setq over 1 done 1))
                ((< e 0)
                 (if (= d 0)
                     (setq done 1)
                     (progn
                       (loop while (not (path-sep-p (mem-read 8 (+ p (- len 1))))) do (setq len (- len 1)))
                       (setq len (- len 1) d (- d 1))
                       (mem-write 32 (+ idx-stk (* 4 d)) (+ (mem-read 32 (+ idx-stk (* 4 d))) 1)))))
                (t (let* ((nl (wrap 32 (logand e #xFFFF)))
                          (is-dir (if (/= (logand e #x10000) 0) 1 0))
                          (parent (mem-read 32 (+ dir-stk (* 4 d))))
                          (last (mem-read 32 (+ last-stk (* 4 d))))
                          (c (rnode-child parent last (+ p len 1) nl is-dir)))
                     (declare (type u32 nl is-dir parent last c))
                     (if (= c *rn-cap*)
                         (setq over 1 done 1)
                         (progn
                           (mem-write 32 (+ last-stk (* 4 d)) c)
                           (if (= is-dir 1)
                               (if (>= (+ d 1) rom-depth-max)
                                   (setq over 1 done 1)
                                   (progn
                                     (mem-write 8 (+ p len) 47)
                                     (setq len (+ len 1 nl) d (+ d 1))
                                     (mem-write 32 (+ idx-stk (* 4 d)) 0)
                                     (mem-write 32 (+ dir-stk (* 4 d)) c)
                                     (mem-write 32 (+ last-stk (* 4 d)) rom-none)))
                               (let ((sz (host-file-dirent-size p len di)))
                                 (declare (type (signed-byte 64) sz))
                                 (rn-set :src c src)
                                 (rn64-set :size c (if (>= sz 0) (wrap 64 sz) 0))
                                 (rn64-set :src-off c 0)
                                 (mem-write 32 (+ idx-stk (* 4 d)) (+ di 1)))))))))))))
    (setq *stage-top* top)
    over))

(defun romfs-base-read-flat (base-kind off dst n)
  "Read N bytes at OFF from base RomFS (BASE-KIND = +ROMFS-IMAGE+ or +ROMFS-DUMP+) into flat DST -> 0 or -1."
  (declare (type u32 base-kind dst n) (type u64 off))
  (cond
    ((= base-kind +romfs-image+)
     (if (= (host-file-read (- *romfs-h* 1) (+ *romfs-base* off) dst n) n) 0 -1))
    ((= base-kind +romfs-dump+)
     (if (= (dump-romfs-read off dst n) 0) 0 -1))
    (t -1)))

(defun romfs-image-header-bounds (base-kind total)
  "Validate base RomFS header (0x50 bytes) and add upper-bound counts to *RC-* -> 0 or -1."
  (declare (type u32 base-kind) (type u64 total))
  (let* ((top *stage-top*) (head (stage-alloc #x50)) (rc -1))
    (declare (type u32 top head) (type (signed-byte 32) rc))
    (when (and (/= head 0) (>= total #x50) (= (romfs-base-read-flat base-kind 0 head #x50) 0))
      (let ((h0 (flat-le64 head))
            (dtab-off (flat-le64 (+ head 24)))
            (dtab-sz (flat-le64 (+ head 32)))
            (ftab-off (flat-le64 (+ head 56)))
            (ftab-sz (flat-le64 (+ head 64)))
            (data-off (flat-le64 (+ head 72))))
        (declare (type u64 h0 dtab-off dtab-sz ftab-off ftab-sz data-off))
        (when (and (= h0 #x50)
                   (<= dtab-off total) (<= dtab-sz (- total dtab-off))
                   (<= ftab-off total) (<= ftab-sz (- total ftab-off))
                   (<= data-off total)
                   (>= dtab-sz rom-dir-entry)
                   (<= dtab-sz #xFFFFFFFF) (<= ftab-sz #xFFFFFFFF)
                   (< (+ dtab-sz ftab-sz) stage-size))
          (let ((nd (wrap 32 (floor dtab-sz rom-dir-entry)))
                (nf (wrap 32 (floor ftab-sz rom-file-entry))))
            (declare (type u32 nd nf))
            (setq *rc-nodes* (+ *rc-nodes* nd nf)
                  *rc-names* (+ *rc-names* (wrap 32 (+ dtab-sz ftab-sz)))
                  *rc-dirs* (+ *rc-dirs* nd)
                  *rc-files* (+ *rc-files* nf)
                  *rc-dbytes* (+ *rc-dbytes* (wrap 32 dtab-sz))
                  *rc-fbytes* (+ *rc-fbytes* (wrap 32 ftab-sz))
                  rc 0)))))
    (setq *stage-top* top)
    rc))

(defun romfs-img-add-files (src dtab ftab dtab-sz ftab-sz data-off total dir-off rnode)
  "Insert all file entries of image folder DIR-OFF into RNODE with backing SRC -> 0 or -1."
  (declare (type u32 src dtab ftab dtab-sz ftab-sz dir-off rnode) (type u64 data-off total))
  (if (> (+ (wrap 64 dir-off) rom-dir-entry) (wrap 64 dtab-sz))
      -1
      (let ((file (flat-le32 (+ dtab dir-off 12))) (last rom-none) (err 0))
        (declare (type u32 file last) (type (signed-byte 32) err))
        (loop while (and (/= file rom-none) (= err 0)) do
          (if (or (= *ri-files-left* 0) (> (+ (wrap 64 file) rom-file-entry) (wrap 64 ftab-sz)))
              (setq err -1)
              (progn
                (setq *ri-files-left* (- *ri-files-left* 1))
                (let* ((e (+ ftab file))
                       (at (flat-le64 (+ e 8)))
                       (sz (flat-le64 (+ e 16)))
                       (nlen (flat-le32 (+ e 28)))
                       (avail (- ftab-sz file rom-file-entry)))
                  (declare (type u32 e nlen avail) (type u64 at sz))
                  (if (or (> nlen avail)
                          (= (romfs-name-valid-p (+ e rom-file-entry) nlen) 0)
                          (> at (- total data-off))
                          (> sz (- total data-off at)))
                      (setq err -1)
                      (let ((c (rnode-child rnode last (+ e rom-file-entry) nlen 0)))
                        (declare (type u32 c))
                        (if (= c *rn-cap*)
                            (setq err -1)
                            (progn
                              (setq last c)
                              (rn-set :src c src)
                              (rn64-set :src-off c (+ data-off at))
                              (rn64-set :size c sz)
                              (setq file (flat-le32 (+ e 4)))))))))))
        err)))

(defun romfs-lay-image (base-kind total)
  "Parse base RomFS image/dump (TOTAL bytes) into RNode tree rooted at 0 -> 0 or -1."
  (declare (type u32 base-kind) (type u64 total))
  (let* ((top *stage-top*) (head (stage-alloc #x50)) (err -1))
    (declare (type u32 top head) (type (signed-byte 32) err))
    (when (and (/= head 0) (>= total #x50) (= (romfs-base-read-flat base-kind 0 head #x50) 0))
      (let ((h0 (flat-le64 head))
            (dtab-off (flat-le64 (+ head 24)))
            (dtab-sz64 (flat-le64 (+ head 32)))
            (ftab-off (flat-le64 (+ head 56)))
            (ftab-sz64 (flat-le64 (+ head 64)))
            (data-off (flat-le64 (+ head 72))))
        (declare (type u64 h0 dtab-off dtab-sz64 ftab-off ftab-sz64 data-off))
        (when (and (= h0 #x50)
                   (<= dtab-off total) (<= dtab-sz64 (- total dtab-off))
                   (<= ftab-off total) (<= ftab-sz64 (- total ftab-off))
                   (<= data-off total)
                   (>= dtab-sz64 rom-dir-entry)
                   (<= dtab-sz64 #xFFFFFFFF) (<= ftab-sz64 #xFFFFFFFF))
          (let* ((dtab-sz (wrap 32 dtab-sz64))
                 (ftab-sz (wrap 32 ftab-sz64))
                 (dtab (stage-alloc dtab-sz))
                 (ftab (if (> ftab-sz 0) (stage-alloc ftab-sz) 1))
                 (child-stk (stage-alloc (* 4 rom-depth-max)))
                 (rnode-stk (stage-alloc (* 4 rom-depth-max)))
                 (last-stk (stage-alloc (* 4 rom-depth-max)))
                 (src (if (= base-kind +romfs-image+) +rsrc-image+ +rsrc-dump+)))
            (declare (type u32 dtab-sz ftab-sz dtab ftab child-stk rnode-stk last-stk src))
            (when (and (/= dtab 0) (/= ftab 0) (/= child-stk 0) (/= rnode-stk 0) (/= last-stk 0)
                       (= (romfs-base-read-flat base-kind dtab-off dtab dtab-sz) 0)
                       (or (= ftab-sz 0) (= (romfs-base-read-flat base-kind ftab-off ftab ftab-sz) 0)))
              (setq *ri-dirs-left* (floor dtab-sz rom-dir-entry)
                    *ri-files-left* (floor ftab-sz rom-file-entry)
                    err (romfs-img-add-files src dtab ftab dtab-sz ftab-sz data-off total 0 0))
              (when (= err 0)
                (mem-write 32 child-stk (flat-le32 (+ dtab 8)))
                (mem-write 32 rnode-stk 0)
                (mem-write 32 last-stk rom-none)
                (let ((d 0) (done 0))
                  (declare (type u32 d done))
                  (loop while (and (= err 0) (= done 0)) do
                    (let ((child (mem-read 32 (+ child-stk (* 4 d)))))
                      (declare (type u32 child))
                      (if (= child rom-none)
                          (if (= d 0) (setq done 1) (setq d (- d 1)))
                          (if (or (= *ri-dirs-left* 0) (> (+ (wrap 64 child) rom-dir-entry) (wrap 64 dtab-sz)))
                              (setq err -1)
                              (progn
                                (setq *ri-dirs-left* (- *ri-dirs-left* 1))
                                (let* ((e (+ dtab child))
                                       (nlen (flat-le32 (+ e 20)))
                                       (avail (- dtab-sz child rom-dir-entry)))
                                  (declare (type u32 e nlen avail))
                                  (if (or (> nlen avail)
                                          (= (romfs-name-valid-p (+ e rom-dir-entry) nlen) 0))
                                      (setq err -1)
                                      (let* ((parent (mem-read 32 (+ rnode-stk (* 4 d))))
                                             (last (mem-read 32 (+ last-stk (* 4 d))))
                                             (c (rnode-child parent last (+ e rom-dir-entry) nlen 1)))
                                        (declare (type u32 parent last c))
                                        (mem-write 32 (+ child-stk (* 4 d)) (flat-le32 (+ e 4)))
                                        (cond
                                          ((or (= c *rn-cap*) (>= (+ d 1) rom-depth-max))
                                           (setq err -1))
                                          ((/= (romfs-img-add-files src dtab ftab dtab-sz ftab-sz
                                                                    data-off total child c)
                                               0)
                                           (setq err -1))
                                          (t
                                           (mem-write 32 (+ last-stk (* 4 d)) c)
                                           (setq d (+ d 1))
                                           (mem-write 32 (+ child-stk (* 4 d)) (flat-le32 (+ e 8)))
                                           (mem-write 32 (+ rnode-stk (* 4 d)) c)
                                           (mem-write 32 (+ last-stk (* 4 d)) rom-none))))))))))))))))))
    (setq *stage-top* top)
    err))

(defun romfs-tree-first-of (k dir)
  "Table offset of folder node K's first child in linked list that is a folder (DIR 1) or file (DIR 0), or ROM-NONE."
  (declare (type u32 k dir))
  (let ((c (rn :first k)) (r rom-none))
    (declare (type u32 c r))
    (loop while (and (/= c rom-none) (= r rom-none)) do
      (when (= (rn :dir c) dir) (setq r (rn :toff c)))
      (setq c (rn :next c)))
    r))

(defun romfs-layout-tree ()
  "Rebuild unified RomFS header and tables at *ROMFS-META* from the merged RNode tree rooted at 0."
  (let ((nd 1) (nfiles 0) (dbytes rom-dir-entry) (fbytes 0) (doff rom-dir-entry))
    (declare (type u32 nd nfiles dbytes fbytes doff))
    ;; 1. BFS over reachable directories, recording BFS order in :bdir and table offsets in :toff
    (rn-set :bdir 0 0)
    (rn-set :toff 0 0)
    (let ((i 0))
      (declare (type u32 i))
      (loop while (< i nd) do
        (let* ((d (rn :bdir i)) (c (rn :first d)))
          (declare (type u32 d c))
          (loop while (/= c rom-none) do
            (if (= (rn :dir c) 1)
                (let ((es (entry-size rom-dir-entry c)))
                  (declare (type u32 es))
                  (rn-set :bdir nd c)
                  (rn-set :toff c doff)
                  (setq doff (+ doff es) dbytes (+ dbytes es) nd (+ nd 1)))
                (setq nfiles (+ nfiles 1) fbytes (+ fbytes (entry-size rom-file-entry c))))
            (setq c (rn :next c))))
        (setq i (+ i 1))))
    ;; 2. Compute table layout, zero tables, fill hash tables with 0xFF
    (let* ((dbuckets (romfs-buckets nd)) (fbuckets (romfs-buckets nfiles))
           (dhash #x50) (dtab (+ dhash (* 4 dbuckets))) (fhash (+ dtab dbytes)) (ftab (+ fhash (* 4 fbuckets)))
           (end (+ ftab fbytes)) (off 0) (data 0) (nf 0))
      (declare (type u32 dbuckets fbuckets dhash dtab fhash ftab end off nf) (type u64 data))
      (dotimes (i end) (mem-write 8 (+ *romfs-meta* i) 0))
      (loop for i from dhash below dtab do (mem-write 8 (+ *romfs-meta* i) #xFF))
      (loop for i from fhash below ftab do (mem-write 8 (+ *romfs-meta* i) #xFF))
      ;; 3. Emit files folder by folder in BFS order
      (dotimes (i nd)
        (let ((d (rn :bdir i)) (prev rom-none))
          (declare (type u32 d prev))
          (let ((c (rn :first d)))
            (declare (type u32 c))
            (loop while (/= c rom-none) do
              (when (= (rn :dir c) 0)
                (let ((e (+ ftab off)) (b (mod (romfs-hash (rn :toff d) c) fbuckets)))
                  (declare (type u32 e b))
                  (when (/= prev rom-none) (m32 (+ ftab prev 4) off))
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
                        off (+ off (entry-size rom-file-entry c)))))
              (setq c (rn :next c))))))
      ;; 4. Emit directories in BFS order
      (dotimes (i nd)
        (let* ((k (rn :bdir i))
               (e (+ dtab (rn :toff k)))
               (parent (rn :toff (rn :parent k)))
               (sib (if (and (/= i 0) (< (+ i 1) nd)
                             (= (rn :parent (rn :bdir (+ i 1))) (rn :parent k)))
                        (rn :toff (rn :bdir (+ i 1)))
                        rom-none))
               (b (mod (romfs-hash parent k) dbuckets)))
          (declare (type u32 k e parent sib b))
          (m32 e parent)
          (m32 (+ e 4) sib)
          (m32 (+ e 8) (romfs-tree-first-of k 1))
          (m32 (+ e 12) (romfs-tree-first-of k 0))
          (m32 (+ e 16) (m32-get (+ dhash (* 4 b))))
          (m32 (+ dhash (* 4 b)) (rn :toff k))
          (m32 (+ e 20) (rn :nlen k))
          (romfs-entry-name (+ e rom-dir-entry) k)))
      ;; 5. Finalize header and file data offsets
      (setq *romfs-meta-size* end
            *romfs-data-off* (logand (+ end #x1FF) (lognot #x1FF))
            *romfs-size* (+ *romfs-data-off* data)
            *romfs-dirs* nd *romfs-files* nf)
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

(defun romfs-build-layered (base-kind base-size)
  "Build unified LayeredFS RomFS over BASE-KIND (+ROMFS-NONE+, +ROMFS-IMAGE+, +ROMFS-BUILT+, or +ROMFS-DUMP+)
   with all active mods' <mod>/romfs/ directories applied in order (last mod wins) -> 0 on success, -1 on failure."
  (declare (type u32 base-kind) (type u64 base-size))
  (let ((orig-top *stage-top*) (ok 0) (nmods (romfs-mod-slot-count)))
    (declare (type u32 orig-top nmods) (type (signed-byte 32) ok))
    ;; Pass 1: upper-bound counts across base + all mods
    (setq *rc-nodes* 1 *rc-names* 0 *rc-dirs* 1 *rc-files* 0 *rc-dbytes* rom-dir-entry *rc-fbytes* 0)
    (cond
      ((or (= base-kind +romfs-image+) (= base-kind +romfs-dump+))
       (when (/= (romfs-image-header-bounds base-kind base-size) 0) (setq ok -1)))
      ((and (= base-kind +romfs-built+) (> *romfs-game-len* 0))
       (let* ((top *stage-top*) (p (romfs-stage-romfs romfs-path-max)))
         (declare (type u32 top p))
         (when (or (= p 0) (/= (romfs-count-staged p *romfs-path-len*) 0)) (setq ok -1))
         (setq *stage-top* top))))
    (dotimes (i nmods)
      (when (= ok 0)
        (let* ((mi (romfs-mod-slot-id i))
               (top *stage-top*)
               (p (romfs-stage-mod-slot-romfs mi romfs-path-max)))
          (declare (type u32 mi top p))
          (when (/= p 0)
            (when (/= (romfs-count-staged p *romfs-path-len*) 0) (setq ok -1)))
          (setq *stage-top* top))))
    ;; Pass 2: allocate region and merge base + mod layers
    (when (and (= ok 0) (= *rc-nodes* 1)) (setq ok -1))
    (when (and (= ok 0) (/= (romfs-region) 0)) (setq ok -1))
    (when (= ok 0)
      (setq *romfs-n* 0 *romfs-names-used* 0)
      (romfs-add 0 0 0 1)
      (cond
        ((or (= base-kind +romfs-image+) (= base-kind +romfs-dump+))
         (when (/= (romfs-lay-image base-kind base-size) 0) (setq ok -1)))
        ((and (= base-kind +romfs-built+) (> *romfs-game-len* 0))
         (let* ((top *stage-top*) (p (romfs-stage-romfs romfs-path-max)))
           (declare (type u32 top p))
           (when (or (= p 0) (/= (romfs-lay-staged p *romfs-path-len* +rsrc-game+) 0)) (setq ok -1))
           (setq *stage-top* top))))
      (dotimes (i nmods)
        (when (= ok 0)
          (let* ((mi (romfs-mod-slot-id i))
                 (top *stage-top*)
                 (p (romfs-stage-mod-slot-romfs mi romfs-path-max)))
            (declare (type u32 mi top p))
            (when (/= p 0)
              (when (/= (romfs-lay-staged p *romfs-path-len* (+ +rsrc-mod-base+ mi)) 0)
                (setq ok -1)))
            (setq *stage-top* top)))))
    ;; Pass 3: rebuild unified RomFS tables or roll back on error
    (if (= ok 0)
        (progn
          (romfs-layout-tree)
          (setq *romfs-kind* +romfs-built+ *romfs-layered* 1)
          (romfs-bump-gen)
          0)
        (progn
          (setq *stage-top* orig-top)
          -1))))

;;; ---- Persistent loose-folder RomFS index cache (blobcache.h) ----------------------------

(defun romfs-fnv-u8 (h b)
  (declare (type u64 h) (type u8 b))
  (wrap 64 (* (logxor h (the u64 b)) #x100000001B3)))

(defun romfs-fnv-u64 (h v)
  (declare (type u64 h v))
  (let ((x h))
    (declare (type u64 x))
    (dotimes (i 8)
      (setq x (romfs-fnv-u8 x (wrap 8 (ash v (* -8 i))))))
    x))

(defun romfs-cbuf-put32 (off v)
  (declare (type u32 off v))
  (dotimes (i 4)
    (setf (aref *romfs-cache-buf* (+ off i)) (wrap 8 (ash v (* -8 i)))))
  nil)

(defun romfs-cbuf-put64 (off v)
  (declare (type u32 off) (type u64 v))
  (dotimes (i 8)
    (setf (aref *romfs-cache-buf* (+ off i)) (wrap 8 (ash v (* -8 i)))))
  nil)

(defun romfs-cbuf-get32 (off)
  (declare (type u32 off))
  (logior (the u32 (aref *romfs-cache-buf* off))
          (ash (the u32 (aref *romfs-cache-buf* (+ off 1))) 8)
          (ash (the u32 (aref *romfs-cache-buf* (+ off 2))) 16)
          (ash (the u32 (aref *romfs-cache-buf* (+ off 3))) 24)))

(defun romfs-cbuf-get64 (off)
  (declare (type u32 off))
  (logior (the u64 (romfs-cbuf-get32 off))
          (ash (the u64 (romfs-cbuf-get32 (+ off 4))) 32)))

(defun romfs-cache-key-and-root ()
  "Compute 128-bit blobcache key (*ROMFS-CK-LO*, *ROMFS-CK-HI*) from canonicalised <game>/romfs
   path and root directory stamp (*ROMFS-CK-MTIME*, *ROMFS-CK-FP*) -> 1 if root exists, else 0."
  (let* ((top *stage-top*) (p (romfs-stage-romfs 0)) (plen *romfs-path-len*) (ok 0))
    (declare (type u32 top p plen ok))
    (when (/= p 0)
      (let ((mt (host-file-time p plen)))
        (declare (type (signed-byte 64) mt))
        (when (>= mt 0)
          (let ((klo (logxor #xCBF29CE484222325 +romfs-cache-seed+))
                (khi (logxor #x84222325CBF29CE4 +romfs-cache-seed+))
                (fp #xCBF29CE484222325) (name (stage-alloc path-max)) (i 0)
                (end plen) (prev-sep 0) (ci 0))
            (declare (type u64 klo khi fp) (type u32 name i end prev-sep ci))
            ;; Canonicalise path before hashing: strip trailing '/'/'\' and collapse duplicate separators to '/'
            (loop while (and (> end 1) (path-sep-p (mem-read 8 (+ p (- end 1))))) do
              (setq end (- end 1)))
            (dotimes (j end)
              (let* ((raw (mem-read 8 (+ p j)))
                     (is-sep (if (path-sep-p raw) 1 0))
                     (b (if (= is-sep 1) 47 raw)))
                (declare (type u8 raw b) (type u32 is-sep))
                (when (not (and (= is-sep 1) (= prev-sep 1)))
                  (setq klo (romfs-fnv-u8 klo b)
                        khi (romfs-fnv-u8 (logxor khi (the u64 ci)) b)
                        ci (+ ci 1)))
                (setq prev-sep is-sep)))
            (when (/= name 0)
              (setq fp (romfs-fnv-u64 fp (wrap 64 mt)))
              (loop
                (let ((e (host-file-dirent p plen i name #x300)))
                  (declare (type (signed-byte 32) e))
                  (when (< e 0) (return))
                  (let ((nl (wrap 32 (logand e #xFFFF)))
                        (isdir (if (/= (logand e #x10000) 0) 1 0)))
                    (declare (type u32 nl isdir))
                    (setq fp (romfs-fnv-u64 fp (the u64 (logior (ash isdir 16) nl))))
                    (dotimes (j nl)
                      (setq fp (romfs-fnv-u8 fp (mem-read 8 (+ name j)))))
                    (when (= isdir 0)
                      (let ((sz (host-file-dirent-size p plen i)))
                        (declare (type (signed-byte 64) sz))
                        (setq fp (romfs-fnv-u64 fp (wrap 64 (if (>= sz 0) sz 0))))))))
                (setq i (+ i 1)))
              (setq fp (romfs-fnv-u64 fp (the u64 i))
                    *romfs-ck-lo* klo *romfs-ck-hi* khi
                    *romfs-ck-mtime* (wrap 64 mt) *romfs-ck-fp* fp
                    ok 1))))))
    (setq *stage-top* top)
    ok))

(defun romfs-cache-verify-small-dir (d)
  "Verify every child of cached directory node D matches the host directory -> 1 if exact, else 0."
  (declare (type u32 d))
  (let* ((top *stage-top*) (p (romfs-node-path d)) (plen *romfs-path-len*)
         (name (stage-alloc path-max)) (first (rn :first d)) (cnt (rn :count d))
         (ok 1) (i 0))
    (declare (type u32 top p plen name first cnt ok i))
    (if (or (= p 0) (= name 0))
        (setq ok 0)
        (progn
          (loop while (and (= ok 1) (< i cnt)) do
            (let ((e (host-file-dirent p plen i name #x300))
                  (c (+ first i)))
              (declare (type (signed-byte 32) e) (type u32 c))
              (if (< e 0)
                  (setq ok 0)
                  (let ((nl (wrap 32 (logand e #xFFFF)))
                        (isdir (if (/= (logand e #x10000) 0) 1 0)))
                    (declare (type u32 nl isdir))
                    (if (or (/= nl (rn :nlen c)) (/= isdir (rn :dir c)))
                        (setq ok 0)
                        (progn
                          (dotimes (j nl)
                            (when (/= (mem-read 8 (+ name j)) (pool-byte (+ (rn :name c) j)))
                              (setq ok 0)))
                          (when (and (= ok 1) (= isdir 0))
                            (let ((sz (host-file-dirent-size p plen i)))
                              (declare (type (signed-byte 64) sz))
                              (when (or (< sz 0) (/= (wrap 64 sz) (rn64 :size c)))
                                (setq ok 0)))))))))
            (setq i (+ i 1)))
          (when (= ok 1)
            (when (>= (host-file-dirent p plen cnt name #x300) 0)
              (setq ok 0)))))
    (setq *stage-top* top)
    ok))

(defun romfs-cache-name-safe-p (nm nl)
  "1 when the NL pool bytes at NM form a safe single-component name (non-empty, no NUL/'/'/'\\', not '.' or '..')."
  (declare (type u32 nm nl))
  (when (= nl 0) (return-from romfs-cache-name-safe-p 0))
  (when (and (= nl 1) (= (pool-byte nm) 46)) (return-from romfs-cache-name-safe-p 0))
  (when (and (= nl 2) (= (pool-byte nm) 46) (= (pool-byte (+ nm 1)) 46))
    (return-from romfs-cache-name-safe-p 0))
  (dotimes (i nl)
    (let ((b (pool-byte (+ nm i))))
      (declare (type u8 b))
      (when (or (= b 0) (= b 47) (= b 92))
        (return-from romfs-cache-name-safe-p 0))))
  1)

(defun romfs-cache-meta-fits-p (ndirs nfiles dbytes fbytes)
  "1 when RomFS metadata table size for NDIRS/NFILES/DBYTES/FBYTES fits u32 without overflow."
  (declare (type u32 ndirs nfiles) (type u64 dbytes fbytes))
  (let* ((db (the u64 (romfs-buckets ndirs)))
         (fb (the u64 (romfs-buckets nfiles)))
         (tot (+ #x50 (* 4 db) dbytes (* 4 fb) fbytes)))
    (declare (type u64 db fb tot))
    (if (<= tot #xFFFFFFFF) 1 0)))

(defun romfs-cache-save ()
  "Persist the built loose-folder RomFS node table and name pool to blobcache."
  (when (= (romfs-cache-key-and-root) 0) (return-from romfs-cache-save 0))
  (let* ((node-bytes (* (the u64 *romfs-n*) +romfs-cache-node-bytes+))
         (data-bytes (+ node-bytes (the u64 *romfs-names-used*)))
         (nparts (wrap 32 (floor (+ data-bytes (- +romfs-cache-buf-cap+ 1)) +romfs-cache-buf-cap+)))
         (ndirs 0) (nfiles 0) (dbytes 0) (fbytes 0) (digest #xCBF29CE484222325))
    (declare (type u64 node-bytes data-bytes dbytes fbytes digest) (type u32 nparts ndirs nfiles))
    (dotimes (k *romfs-n*)
      (if (= (rn :dir k) 1)
          (setq ndirs (+ ndirs 1) dbytes (+ dbytes (the u64 (entry-size rom-dir-entry k))))
          (setq nfiles (+ nfiles 1) fbytes (+ fbytes (the u64 (entry-size rom-file-entry k))))))
    (when (or (= *romfs-n* 0) (= nparts 0) (> nparts +romfs-cache-max-parts+)
              (> ndirs +romfs-cache-max-stamps+)
              (= (romfs-cache-meta-fits-p ndirs nfiles dbytes fbytes) 0))
      (return-from romfs-cache-save 0))
    ;; 1. Write data parts 1..nparts (nodes, then name pool) before header part 0, computing cross-part digest.
    (let ((part 1) (pos 0) (ok 1))
      (declare (type u32 part pos ok))
      (dotimes (k *romfs-n*)
        (when (= ok 1)
          (when (> (+ pos +romfs-cache-node-bytes+) +romfs-cache-buf-cap+)
            (dotimes (j pos) (setq digest (romfs-fnv-u8 digest (aref *romfs-cache-buf* j))))
            (when (<= (host-blobcache-kit-put +romfs-cache-kit+ *romfs-ck-lo*
                                              (wrap 64 (+ *romfs-ck-hi* (the u64 part)))
                                              *romfs-cache-buf* pos) 0)
              (setq ok 0))
            (setq part (+ part 1) pos 0))
          (when (= ok 1)
            (romfs-cbuf-put32 pos (rn :parent k))
            (romfs-cbuf-put32 (+ pos 4) (rn :name k))
            (romfs-cbuf-put32 (+ pos 8) (rn :nlen k))
            (romfs-cbuf-put32 (+ pos 12) (rn :dir k))
            (romfs-cbuf-put32 (+ pos 16) (rn :first k))
            (romfs-cbuf-put32 (+ pos 20) (rn :count k))
            (romfs-cbuf-put64 (+ pos 24) (rn64 :size k))
            (setq pos (+ pos +romfs-cache-node-bytes+)))))
      (let ((pidx 0))
        (declare (type u32 pidx))
        (loop while (and (= ok 1) (< pidx *romfs-names-used*)) do
          (when (= pos +romfs-cache-buf-cap+)
            (dotimes (j pos) (setq digest (romfs-fnv-u8 digest (aref *romfs-cache-buf* j))))
            (when (<= (host-blobcache-kit-put +romfs-cache-kit+ *romfs-ck-lo*
                                              (wrap 64 (+ *romfs-ck-hi* (the u64 part)))
                                              *romfs-cache-buf* pos) 0)
              (setq ok 0))
            (setq part (+ part 1) pos 0))
          (when (= ok 1)
            (let ((chunk (min (- *romfs-names-used* pidx) (- +romfs-cache-buf-cap+ pos))))
              (declare (type u32 chunk))
              (dotimes (j chunk)
                (setf (aref *romfs-cache-buf* (+ pos j)) (pool-byte (+ pidx j))))
              (setq pos (+ pos chunk) pidx (+ pidx chunk))))))
      (when (and (= ok 1) (> pos 0))
        (dotimes (j pos) (setq digest (romfs-fnv-u8 digest (aref *romfs-cache-buf* j))))
        (when (<= (host-blobcache-kit-put +romfs-cache-kit+ *romfs-ck-lo*
                                          (wrap 64 (+ *romfs-ck-hi* (the u64 part)))
                                          *romfs-cache-buf* pos) 0)
          (setq ok 0))
        (setq part (+ part 1)))
      (when (or (= ok 0) (/= (- part 1) nparts))
        (return-from romfs-cache-save 0)))
    ;; 2. Collect all directory mtimes and write header part 0 last.
    (let ((nstamps 0))
      (declare (type u32 nstamps))
      (dotimes (k *romfs-n*)
        (when (and (= (rn :dir k) 1) (< nstamps +romfs-cache-max-stamps+))
          (let* ((top *stage-top*) (p (romfs-node-path k)) (mt (if (/= p 0) (host-file-time p *romfs-path-len*) -1)))
            (declare (type u32 top p) (type (signed-byte 64) mt))
            (setq *stage-top* top)
            (when (>= mt 0)
              (setf (aref *romfs-stamp-dir* nstamps) k
                    (aref *romfs-stamp-mt* nstamps) (wrap 64 mt))
              (setq nstamps (+ nstamps 1))))))
      (when (/= nstamps ndirs) (return-from romfs-cache-save 0))
      (romfs-cbuf-put32 0 +romfs-cache-magic+)
      (romfs-cbuf-put32 4 +romfs-cache-ver+)
      (romfs-cbuf-put32 8 *romfs-n*)
      (romfs-cbuf-put32 12 *romfs-names-used*)
      (romfs-cbuf-put32 16 ndirs)
      (romfs-cbuf-put32 20 nfiles)
      (romfs-cbuf-put32 24 (wrap 32 dbytes))
      (romfs-cbuf-put32 28 (wrap 32 fbytes))
      (romfs-cbuf-put32 32 nparts)
      (romfs-cbuf-put32 36 nstamps)
      (romfs-cbuf-put64 40 *romfs-ck-mtime*)
      (romfs-cbuf-put64 48 *romfs-ck-fp*)
      (romfs-cbuf-put64 56 data-bytes)
      (romfs-cbuf-put64 64 digest)
      (dotimes (i nstamps)
        (let ((off (+ +romfs-cache-hdr-bytes+ (* i 12))))
          (declare (type u32 off))
          (romfs-cbuf-put32 off (aref *romfs-stamp-dir* i))
          (romfs-cbuf-put64 (+ off 4) (aref *romfs-stamp-mt* i))))
      (let ((hdr-len (+ +romfs-cache-hdr-bytes+ (* nstamps 12))))
        (declare (type u32 hdr-len))
        (when (> (host-blobcache-kit-put +romfs-cache-kit+ *romfs-ck-lo* *romfs-ck-hi*
                                         *romfs-cache-buf* hdr-len) 0)
          (setq *romfs-cache-saves* (+ *romfs-cache-saves* 1))
          (return-from romfs-cache-save 1))))
    0))

(defun romfs-cache-try-load ()
  "Attempt warm-boot RomFS index restore from blobcache -> 1 on validated hit, else 0."
  (when (= (romfs-cache-key-and-root) 0) (return-from romfs-cache-try-load 0))
  (let ((got (host-blobcache-kit-get +romfs-cache-kit+ *romfs-ck-lo* *romfs-ck-hi*
                                     *romfs-cache-buf* +romfs-cache-buf-cap+)))
    (declare (type (signed-byte 32) got))
    (when (< got +romfs-cache-hdr-bytes+)
      (setq *romfs-cache-misses* (+ *romfs-cache-misses* 1))
      (return-from romfs-cache-try-load 0))
    (let* ((magic (romfs-cbuf-get32 0)) (ver (romfs-cbuf-get32 4))
           (nnodes (romfs-cbuf-get32 8)) (nnames (romfs-cbuf-get32 12))
           (ndirs (romfs-cbuf-get32 16)) (nfiles (romfs-cbuf-get32 20))
           (dbytes (romfs-cbuf-get32 24)) (fbytes (romfs-cbuf-get32 28))
           (nparts (romfs-cbuf-get32 32)) (nstamps (romfs-cbuf-get32 36))
           (rmt (romfs-cbuf-get64 40)) (rfp (romfs-cbuf-get64 48))
           (dlen (romfs-cbuf-get64 56)) (hdr-digest (romfs-cbuf-get64 64))
           (want-dlen (+ (* (the u64 nnodes) +romfs-cache-node-bytes+) (the u64 nnames))))
      (declare (type u32 magic ver nnodes nnames ndirs nfiles dbytes fbytes nparts nstamps)
               (type u64 rmt rfp dlen hdr-digest want-dlen))
      (when (or (/= magic +romfs-cache-magic+) (/= ver +romfs-cache-ver+)
                (/= rmt *romfs-ck-mtime*) (/= rfp *romfs-ck-fp*)
                (< nnodes 2) (= ndirs 0) (> nparts +romfs-cache-max-parts+) (= nparts 0)
                (> nstamps +romfs-cache-max-stamps+) (/= nstamps ndirs)
                (/= (wrap 32 got) (+ +romfs-cache-hdr-bytes+ (* nstamps 12)))
                (/= dlen want-dlen)
                (= (romfs-cache-meta-fits-p ndirs nfiles (the u64 dbytes) (the u64 fbytes)) 0))
        (setq *romfs-cache-misses* (+ *romfs-cache-misses* 1))
        (return-from romfs-cache-try-load 0))
      ;; Save directory stamps before overwriting *romfs-cache-buf* with parts 1..nparts.
      (dotimes (i nstamps)
        (let ((off (+ +romfs-cache-hdr-bytes+ (* i 12))))
          (declare (type u32 off))
          (setf (aref *romfs-stamp-dir* i) (romfs-cbuf-get32 off)
                (aref *romfs-stamp-mt* i) (romfs-cbuf-get64 (+ off 4)))))
      (let ((orig-top *stage-top*) (ok 1))
        (declare (type u32 orig-top ok))
        (setq *rc-nodes* nnodes *rc-names* nnames *rc-dirs* ndirs *rc-files* nfiles
              *rc-dbytes* dbytes *rc-fbytes* fbytes)
        (if (/= (romfs-region) 0)
            (setq ok 0)
            (let ((part 1) (pos 0) (avail 0) (pidx 0)
                  (dec-dirs 0) (dec-files 0) (next-child 1)
                  (dec-dbytes 0) (dec-fbytes 0) (dec-digest #xCBF29CE484222325))
              (declare (type u32 part pos avail pidx dec-dirs dec-files next-child)
                       (type u64 dec-dbytes dec-fbytes dec-digest))
              ;; Stream nodes
              (dotimes (k nnodes)
                (when (= ok 1)
                  (when (> (+ pos +romfs-cache-node-bytes+) avail)
                    (if (or (/= pos avail) (> part nparts))
                        (setq ok 0)
                        (let ((pg (host-blobcache-kit-get +romfs-cache-kit+ *romfs-ck-lo*
                                                          (wrap 64 (+ *romfs-ck-hi* (the u64 part)))
                                                          *romfs-cache-buf* +romfs-cache-buf-cap+)))
                          (declare (type (signed-byte 32) pg))
                          (if (<= pg 0)
                              (setq ok 0)
                              (progn
                                (setq avail (wrap 32 pg) pos 0 part (+ part 1))
                                (dotimes (j avail)
                                  (setq dec-digest (romfs-fnv-u8 dec-digest (aref *romfs-cache-buf* j)))))))))
                  (when (= ok 1)
                    (if (> (+ pos +romfs-cache-node-bytes+) avail)
                        (setq ok 0)
                        (let ((par (romfs-cbuf-get32 pos))
                              (nm (romfs-cbuf-get32 (+ pos 4)))
                              (nl (romfs-cbuf-get32 (+ pos 8)))
                              (dr (romfs-cbuf-get32 (+ pos 12)))
                              (fst (romfs-cbuf-get32 (+ pos 16)))
                              (cnt (romfs-cbuf-get32 (+ pos 20)))
                              (sz (romfs-cbuf-get64 (+ pos 24))))
                          (declare (type u32 par nm nl dr fst cnt) (type u64 sz))
                          (if (or (and (> k 0) (or (>= par k) (/= (rn :dir par) 1)))
                                  (and (= k 0) (or (/= par 0) (/= dr 1) (/= nl 0)))
                                  (> (+ (the u64 nm) (the u64 nl)) (the u64 nnames))
                                  (> dr 1)
                                  (and (= dr 1) (/= cnt 0)
                                       (or (/= fst next-child)
                                           (> (+ (the u64 fst) (the u64 cnt)) (the u64 nnodes))))
                                  (and (= dr 0) (/= cnt 0)))
                              (setq ok 0)
                              (progn
                                (if (= dr 1)
                                    (progn
                                      (setq dec-dirs (+ dec-dirs 1)
                                            dec-dbytes (+ dec-dbytes (the u64 (name-entry rom-dir-entry nl))))
                                      (when (/= cnt 0) (setq next-child (+ fst cnt))))
                                    (setq dec-files (+ dec-files 1)
                                          dec-fbytes (+ dec-fbytes (the u64 (name-entry rom-file-entry nl)))))
                                (rn-set :parent k par)
                                (rn-set :name k nm)
                                (rn-set :nlen k nl)
                                (rn-set :dir k dr)
                                (rn-set :first k fst)
                                (rn-set :count k cnt)
                                (rn-set :next k rom-none)
                                (rn-set :src k +rsrc-game+)
                                (rn64-set :size k sz)
                                (rn64-set :src-off k 0)
                                (setq pos (+ pos +romfs-cache-node-bytes+)))))))))
              (when (and (= ok 1)
                         (or (/= dec-dirs ndirs) (/= dec-files nfiles)
                             (/= dec-dbytes (the u64 dbytes)) (/= dec-fbytes (the u64 fbytes))
                             (/= next-child nnodes)))
                (setq ok 0))
              ;; Stream name pool
              (loop while (and (= ok 1) (< pidx nnames)) do
                (when (>= pos avail)
                  (if (> part nparts)
                      (setq ok 0)
                      (let ((pg (host-blobcache-kit-get +romfs-cache-kit+ *romfs-ck-lo*
                                                        (wrap 64 (+ *romfs-ck-hi* (the u64 part)))
                                                        *romfs-cache-buf* +romfs-cache-buf-cap+)))
                        (declare (type (signed-byte 32) pg))
                        (if (<= pg 0)
                            (setq ok 0)
                            (progn
                              (setq avail (wrap 32 pg) pos 0 part (+ part 1))
                              (dotimes (j avail)
                                (setq dec-digest (romfs-fnv-u8 dec-digest (aref *romfs-cache-buf* j)))))))))
                (when (and (= ok 1) (< pos avail))
                  (let ((chunk (min (- nnames pidx) (- avail pos))))
                    (declare (type u32 chunk))
                    (dotimes (j chunk)
                      (mem-write 8 (+ *rn-pool* pidx j) (aref *romfs-cache-buf* (+ pos j))))
                    (setq pos (+ pos chunk) pidx (+ pidx chunk)))))
              (when (and (= ok 1)
                         (or (/= pidx nnames) (/= pos avail) (/= (- part 1) nparts)
                             (/= dec-digest hdr-digest)))
                (setq ok 0))
              ;; Validate every non-root node name, parent-child linkage, directory mtimes, and child sizes
              (when (= ok 1)
                (setq *romfs-n* nnodes *romfs-names-used* nnames)
                (loop for k from 1 below nnodes do
                  (when (and (= ok 1) (= (romfs-cache-name-safe-p (rn :name k) (rn :nlen k)) 0))
                    (setq ok 0)))
                (dotimes (d nnodes)
                  (when (and (= ok 1) (= (rn :dir d) 1))
                    (let ((fst (rn :first d)) (cnt (rn :count d)))
                      (declare (type u32 fst cnt))
                      (dotimes (i cnt)
                        (when (/= (rn :parent (+ fst i)) d)
                          (setq ok 0))))))
                (dotimes (i nstamps)
                  (when (= ok 1)
                    (let ((d (aref *romfs-stamp-dir* i)))
                      (declare (type u32 d))
                      (if (or (>= d nnodes) (/= (rn :dir d) 1))
                          (setq ok 0)
                          (let* ((top *stage-top*) (p (romfs-node-path d))
                                 (mt (if (/= p 0) (host-file-time p *romfs-path-len*) -1)))
                            (declare (type u32 top p) (type (signed-byte 64) mt))
                            (setq *stage-top* top)
                            (when (or (< mt 0) (/= (wrap 64 mt) (aref *romfs-stamp-mt* i)))
                              (setq ok 0)))))))
                (when (= ok 1)
                  (dotimes (k nnodes)
                    (when (and (= ok 1) (= (rn :dir k) 1))
                      (when (= (romfs-cache-verify-small-dir k) 0)
                        (setq ok 0))))))))
        (if (= ok 1)
            (progn
              (romfs-layout)
              (setq *romfs-kind* +romfs-built+
                    *romfs-cache-hits* (+ *romfs-cache-hits* 1))
              1)
            (progn
              (setq *stage-top* orig-top *romfs-n* 0 *romfs-names-used* 0
                    *romfs-cache-misses* (+ *romfs-cache-misses* 1))
              0))))))

(defun romfs-init (dir len)
  "the RomFS of the game folder named by the LEN bytes at flat DIR (see the header)"
  (declare (type u32 dir len))
  (romfs-close-open)
  (romfs-bump-gen)
  (when (/= *romfs-h* 0) (host-file-close (- *romfs-h* 1)))
  (setq *romfs-kind* +romfs-none+ *romfs-layered* 0 *romfs-size* 0 *romfs-h* 0 *romfs-n* 0 *romfs-dirs* 0
        *romfs-files* 0 *romfs-meta-size* 0 *romfs-data-off* 0 *romfs-base* 0
        *romfs-game-len* (min len romfs-game-max))
  (dotimes (i *romfs-game-len*) (setf (aref *romfs-game* i) (mem-read 8 (+ dir i))))
  (let* ((has-mods (romfs-any-mod-romfs-p)) (top *stage-top*) (p (romfs-stage-romfs 4)) (plen *romfs-path-len*) (h -1))
    (declare (type u32 has-mods top p plen) (type (signed-byte 32) h))
    (when (/= p 0)
      (put-literal (+ p plen) ".bin")
      (setq h (host-file-open p (+ plen 4))))
    (setq *stage-top* top)
    (cond
      ((>= h 0)
       (setq *romfs-kind* +romfs-image+ *romfs-h* (+ h 1) *romfs-size* (wrap 64 (max 0 (host-file-size h))))
       (when (and (= has-mods 1) (/= (romfs-build-layered +romfs-image+ *romfs-size*) 0))
         (say 0 "fs: RomFS image tables could not be layered; using base romfs.bin without mods")))
      ((= has-mods 1)
       (when (/= (romfs-build-layered +romfs-built+ 0) 0)
         (say 0 "fs: could not build layered RomFS: no RomFS")))
      ((= (romfs-cache-try-load) 1) nil)
      ((/= (romfs-count) 0)
       (say 0 "fs: a path in the game's romfs/ passes the kit's " (udec romfs-path-max) " bytes: no RomFS"))
      ((= *rc-nodes* 1) nil)
      ((/= (romfs-region) 0)
       (say 0 "fs: the staging area cannot hold the tables of the game's romfs/ (" (udec *rc-nodes*)
            " folders and files, " (udec *rc-names*) " bytes of names): no RomFS"))
      ((/= (romfs-list) 0)
       (say 0 "fs: the game's romfs/ changed while it was read: no RomFS"))
      (t (romfs-layout) (setq *romfs-kind* +romfs-built+) (romfs-cache-save))))
  (cond
    ((= *romfs-layered* 1)
     (say 1 "fs: the RomFS: layered, " (udec *romfs-dirs*) " folders, " (udec *romfs-files*) " files, "
          (udec *romfs-size*) " bytes"))
    ((= *romfs-kind* +romfs-image+)
     (say 1 "fs: the RomFS: romfs.bin, " (udec *romfs-size*) " bytes"))
    ((= *romfs-kind* +romfs-built+)
     (say 1 "fs: the RomFS: made from romfs/, " (udec *romfs-dirs*) " folders, " (udec *romfs-files*) " files, "
          (udec *romfs-size*) " bytes"))
    (t (setq *romfs-n* 0) (say 1 "fs: the game has no RomFS (no romfs.bin, nothing in romfs/)")))
  nil)

(defun romfs-init-dump ()
  "the RomFS of the program's NSP or XCI (src/os/horizon/loader/dump.lisp): its NCA's, decrypted as it is read"
  (romfs-close-open)
  (romfs-bump-gen)
  (when (/= *romfs-h* 0) (host-file-close (- *romfs-h* 1)))
  (setq *romfs-kind* +romfs-none+ *romfs-layered* 0 *romfs-size* 0 *romfs-h* 0 *romfs-n* 0 *romfs-dirs* 0
        *romfs-files* 0 *romfs-meta-size* 0 *romfs-data-off* 0 *romfs-base* 0 *romfs-game-len* 0)
  (let ((has-mods (romfs-any-mod-romfs-p)))
    (declare (type u32 has-mods))
    (cond
      ((= *dump-romfs* 1)
       (setq *romfs-kind* +romfs-dump+ *romfs-size* *dump-romfs-size*)
       (if (and (= has-mods 1) (= (romfs-build-layered +romfs-dump+ *dump-romfs-size*) 0))
           (say 1 "fs: the RomFS: layered over dump, " (udec *romfs-dirs*) " folders, " (udec *romfs-files*)
                " files, " (udec *romfs-size*) " bytes")
           (progn
             (when (= has-mods 1)
               (say 0 "fs: dump RomFS tables could not be layered; using base dump without mods"))
             (say 1 "fs: the RomFS: the dump's, " (udec *romfs-size*) " bytes, read in place"))))
      ((and (= has-mods 1) (= (romfs-build-layered +romfs-none+ 0) 0))
       (say 1 "fs: the RomFS: layered (mods only), " (udec *romfs-dirs*) " folders, " (udec *romfs-files*)
            " files, " (udec *romfs-size*) " bytes"))
      (t (say 1 "fs: the dump's program has no RomFS"))))
  nil)

(defun romfs-init-nro ()
  "the RomFS among the assets of the program's NRO (src/os/horizon/loader/nro.lisp): an image read in place
   from the NRO's file, at its offset there"
  (romfs-close-open)
  (romfs-bump-gen)
  (when (/= *romfs-h* 0) (host-file-close (- *romfs-h* 1)))
  (setq *romfs-kind* +romfs-none+ *romfs-layered* 0 *romfs-size* 0 *romfs-h* 0 *romfs-n* 0 *romfs-dirs* 0
        *romfs-files* 0 *romfs-meta-size* 0 *romfs-data-off* 0 *romfs-base* 0 *romfs-game-len* 0)
  (let* ((top *stage-top*) (p (stage-alloc *nro-path-len*)) (h 0))
    (declare (type u32 top p) (type (signed-byte 32) h))
    (dotimes (k *nro-path-len*) (mem-write 8 (+ p k) (aref *nro-path* k)))
    (setq h (host-file-open p *nro-path-len*))
    (setq *stage-top* top)
    (if (< h 0)
        (say 0 "fs: the NRO's file could not be opened again for its RomFS (" (hex (wrap 32 h) 8) "): no RomFS")
        (progn
          (setq *romfs-kind* +romfs-image+ *romfs-h* (+ h 1) *romfs-size* *nro-romfs-size*
                *romfs-base* *nro-romfs-off*)
          (if (and (= (romfs-any-mod-romfs-p) 1) (= (romfs-build-layered +romfs-image+ *nro-romfs-size*) 0))
              (say 1 "fs: the RomFS: layered over NRO, " (udec *romfs-dirs*) " folders, " (udec *romfs-files*)
                   " files, " (udec *romfs-size*) " bytes")
              (say 1 "fs: the RomFS: the NRO's, " (udec *romfs-size*) " bytes at " (udec *romfs-base*) " of its file"))))
    nil))

(defun romfs-file-read (c rel dst n)
  "N bytes of file node C at REL into the wide space at DST -> 0, or -1"
  (declare (type u32 c) (type u64 rel dst n))
  (let ((src (rn :src c)))
    (declare (type u32 src))
    (cond
      ((= src +rsrc-image+)
       (host-file-to-wide (- *romfs-h* 1) (+ *romfs-base* (rn64 :src-off c) rel) dst n))
      ((= src +rsrc-dump+)
       (romfs-dump-to-wide (+ (rn64 :src-off c) rel) dst n))
      (t
       (multiple-value-bind (h slot) (romfs-open-acquire c src)
         (declare (type (signed-byte 32) h) (type u32 slot))
         (if (< h 0)
             (progn (zero-wide dst n) -1)
             (let* ((uh (wrap 32 h))
                    (res (host-file-to-wide uh rel dst n)))
               (declare (type u32 uh) (type (signed-byte 32) res))
               (romfs-open-release uh slot)
               res)))))))

(defun romfs-read-flat (off dst size)
  "SIZE bytes of the image at OFF into flat staging memory at DST -> 0, or -1 on error"
  (declare (type u64 off) (type u32 dst size))
  (when (= size 0) (return-from romfs-read-flat 0))
  (cond
    ((= *romfs-kind* +romfs-image+)
     (let ((done 0) (r 0))
       (declare (type u32 done) (type (signed-byte 32) r))
       (loop while (and (< done size) (= r 0)) do
         (let* ((k (min romfs-chunk (- size done)))
                (got (host-file-read (- *romfs-h* 1) (+ *romfs-base* off done) (+ dst done) k)))
           (declare (type u32 k) (type (signed-byte 64) got))
           (if (= got k)
               (setq done (+ done k))
               (setq r -1))))
       r))
    ((= *romfs-kind* +romfs-dump+)
     (let ((done 0) (r 0))
       (declare (type u32 done) (type (signed-byte 32) r))
       (loop while (and (< done size) (= r 0)) do
         (let ((k (min romfs-chunk (- size done))))
           (declare (type u32 k))
           (if (= (dump-romfs-read (+ off done) (+ dst done) k) 0)
               (setq done (+ done k))
               (setq r -1))))
       r))
    ((= *romfs-kind* +romfs-built+)
     (if (and (< off *romfs-meta-size*) (<= (+ off size) *romfs-meta-size*))
         (progn (guest-move dst (+ *romfs-meta* (wrap 32 off)) size) 0)
         -1))
    (t -1)))

(defun romfs-read-direct-begin (off size)
  "Under machine lock: if [OFF, OFF+SIZE) maps to a single lock-free host-file-read-wide span,
   pin any cached handle and return (values 1 host-handle file-offset slot); else (values 0 0 0 0).
   Caller MUST pair a returned OK=1 with (ROMFS-READ-DIRECT-END H SLOT) under machine lock."
  (declare (type u64 off size))
  (when (or (= size 0) (> size #x40000000))
    (return-from romfs-read-direct-begin (values 0 0 0 0)))
  (cond
    ((and (= *romfs-kind* +romfs-image+) (/= *romfs-h* 0))
     (values 1 (- *romfs-h* 1) (+ *romfs-base* off) romfs-open-slots))
    ((= *romfs-kind* +romfs-dump+)
     (multiple-value-bind (ok h foff) (dump-romfs-direct-span off (wrap 32 size))
       (declare (type u32 ok h) (type u64 foff))
       (if (= ok 1)
           (values 1 h foff romfs-open-slots)
           (values 0 0 0 0))))
    ((and (= *romfs-kind* +romfs-built+) (>= off *romfs-meta-size*) (> *romfs-files* 0))
     (let ((lo 0) (hi *romfs-files*))
       (declare (type u32 lo hi))
       (loop while (< lo hi) do
         (let ((mid (+ lo (ash (- hi lo) -1))))
           (declare (type u32 mid))
           (if (<= (rn64 :data (rn :file mid)) off) (setq lo (+ mid 1)) (setq hi mid))))
       (if (= lo 0)
           (values 0 0 0 0)
           (let* ((c (rn :file (- lo 1)))
                  (rel (- off (rn64 :data c)))
                  (fsize (rn64 :size c)))
             (declare (type u32 c) (type u64 rel fsize))
             (if (or (>= rel fsize) (> size (- fsize rel)))
                 (values 0 0 0 0)
                 (let ((src (rn :src c)))
                   (declare (type u32 src))
                   (cond
                     ((and (= src +rsrc-image+) (/= *romfs-h* 0))
                      (values 1 (- *romfs-h* 1) (+ *romfs-base* (rn64 :src-off c) rel) romfs-open-slots))
                     ((= src +rsrc-dump+)
                      (multiple-value-bind (ok h foff)
                          (dump-romfs-direct-span (+ (rn64 :src-off c) rel) (wrap 32 size))
                        (declare (type u32 ok h) (type u64 foff))
                        (if (= ok 1)
                            (values 1 h foff romfs-open-slots)
                            (values 0 0 0 0))))
                     (t
                      ;; Only take unlocked fast path when file node C is already open in the LRU cache
                      ;; (cold misses fall through to romfs-read under machine lock to open & cache it).
                      (let ((key (+ c 1))
                            (hit romfs-open-slots))
                        (declare (type u32 key hit))
                        (dotimes (i romfs-open-slots)
                          (when (= (aref *romfs-open-node* i) key)
                            (setq hit i)
                            (return)))
                        (if (< hit romfs-open-slots)
                            (progn
                              (setq *romfs-open-clock* (wrap 32 (+ *romfs-open-clock* 1))
                                    *romfs-open-hits* (wrap 32 (+ *romfs-open-hits* 1)))
                              (setf (aref *romfs-open-tick* hit) *romfs-open-clock*
                                    (aref *romfs-open-pin* hit) (+ (aref *romfs-open-pin* hit) 1))
                              (values 1 (aref *romfs-open-h* hit) rel hit))
                            (values 0 0 0 0)))))))))))
    (t (values 0 0 0 0))))

(defun romfs-read-direct-end (h slot)
  "Under machine lock: release the handle pin acquired by ROMFS-READ-DIRECT-BEGIN."
  (declare (type u32 h slot) (ignorable h))
  (when (and (< slot romfs-open-slots) (> (aref *romfs-open-pin* slot) 0))
    (setf (aref *romfs-open-pin* slot) (- (aref *romfs-open-pin* slot) 1)))
  nil)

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
       (setq r (romfs-dump-to-wide off dst size)))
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
