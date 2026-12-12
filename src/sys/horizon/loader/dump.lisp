;;;; dump.lisp - a game's NSP or XCI read in place: its program's NCA, its ExeFS and its RomFS, an update over it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A dump is one file, never extracted ([SWITCHBREW] "NCA"; [HACTOOL]
;;;; xci.c, xci.h; [SCARLETNX] container.c, the choices it makes and their
;;;; words):
;;;;   * An NSP is a PFS0 (pfs.lisp): its NCAs (.nca), the tickets of their
;;;;     title keys (.tik), the certificates, the content meta. An XCI (a
;;;;     gamecard's dump: "HEAD" at 100h, after the card's key area of 1000h
;;;;     bytes when the dump has it; "DXCI" a decrypted one) holds at 130h the
;;;;     offset of its root HFS0, whose partition "secure" holds the game's
;;;;     NCAs; the others (update, normal, logo) are not read.
;;;;   * The program: of the NCAs whose header says Program (content type 0)
;;;;     and that are not an update's (nca.lisp, NCA-PATCH-P), the one of the
;;;;     lowest title ID, the biggest of that ID; its key from its ticket,
;;;;     title.keys or its key area (keys.lisp). A Program NCA that is an
;;;;     update's of the same title, in the dump or in the --update file, is
;;;;     laid over it: the update's ExeFS is the program's, and its RomFS reads
;;;;     the base's through the update's tables (below). The content meta
;;;;     (.cnmt.nca) is not read: a title of several programs runs its first.
;;;;   * The ExeFS is the program's section 0, a PFS0 at the offset its
;;;;     section header gives; its files (main.npdm, rtld, main, subsdk*,
;;;;     sdk) are decrypted into the staging area as the loader reads them
;;;;     (DUMP-EXEFS-STAGE, program.lisp). The RomFS is section 1's: the IVFC
;;;;     level 6's bytes, decrypted when fsp-srv reads them (DUMP-ROMFS-READ,
;;;;     fs/romfs.lisp). Each section's master hash is checked at the load
;;;;     (DUMP-SEC-VERIFY: a wrong key reads as noise, said as such); the hash
;;;;     levels below it are not.
;;;;
;;;; An update's RomFS (the layout of LibHac's IndirectStorage,
;;;; AesCtrCounterExtendedStorage and BucketTree, [LIBHAC], as ScarletNX's
;;;; hactool/storage.c and nca.c port them): the update's section 1 is a virtual section, its IVFC
;;;; levels included, made from the base's section 1 and the update's own
;;;; data. Its section header holds two tables, each a bucket tree: at
;;;; 100h the relocation table's offset, size and header ("BKTR", the
;;;; version, the entry count), at 120h the counter table's. A tree is nodes
;;;; of 4000h bytes: the first gives (at 8) the end of the virtual range, any
;;;; second-level nodes follow, then the entry sets, each a header of 10h
;;;; bytes (its index, its count, its end) and its entries in offset order.
;;;; A relocation entry (14h bytes): a virtual offset, a physical offset,
;;;; and its storage (0 the base's section, 1 the update's data). A counter
;;;; entry (10h bytes): an offset of the update's data, then at Ch the
;;;; generation its AES-CTR counter takes (nca.lisp, NCA-CTR-READ). The
;;;; update's data runs to the tables' offset; the tables are AES-CTR with
;;;; the section's own counter.

(in-package :sys.horizon)

(defconstant dump-none 0)
(defconstant dump-nsp 1)
(defconstant dump-xci 2)
(defconstant bk-node #x4000)
(defconstant bk-reloc-bytes #x14)
(defconstant bk-sub-bytes #x10)

(declaim (type (simple-array (signed-byte 32) (2)) *dump-h*)
         (type (simple-array u32 (2)) *dump-kind* *dump-table* *dump-path* *dump-path-len*)
         (type (simple-array u64 (2)) *dump-base*)
         (type u32 *program-dump* *exefs-table* *dump-patch* *dump-romfs* *dump-romfs-mode* *exefs-sec*
               *romfs-base-sec* *romfs-upd-sec* *bk-reloc* *bk-reloc-n* *bk-sub* *bk-sub-n* *dump-update*
               *dump-update-len* *dump-staged-size*)
         (type (signed-byte 32) *dump-error*)
         (type u64 *exefs-at* *dump-romfs-at* *dump-romfs-size* *bk-end* *bk-data-end* *bk-sub-end* *dump-xci-at*
               *bk-staged-end*))
(defparameter *dump-h* (make-array 2 :element-type '(signed-byte 32) :initial-element -1))
(defparameter *dump-kind* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *dump-table* (make-array 2 :element-type 'u32 :initial-element 0))   ; the NCAs' partition, staged
(defparameter *dump-base* (make-array 2 :element-type 'u64 :initial-element 0))    ; where that partition starts
(defparameter *dump-path* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *dump-path-len* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *program-dump* 0)       ; 1: the program came from a dump (fs-launch mounts its RomFS)
(defparameter *dump-update* 0)        ; the --update file's path, staged (DUMP-OPTIONS)
(defparameter *dump-update-len* 0)
(defparameter *dump-error* 0)         ; a load's error, a FMT-E- code (said where it happened)
(defparameter *dump-patch* 0)         ; 1: slot 1 holds an update laid over the program
(defparameter *exefs-table* 0)        ; the ExeFS's table, staged
(defparameter *exefs-sec* 0)          ; the NCA section holding the ExeFS
(defparameter *exefs-at* 0)           ; and where its partition starts in that section
(defparameter *dump-romfs* 0)         ; 1: the program has a RomFS
(defparameter *dump-romfs-mode* 0)    ; 0: base slot 0 direct, 1: BKTR update over slot 0, 2: update slot 1 direct
(defparameter *romfs-base-sec* 1)     ; slot 0's NCA section holding the base RomFS
(defparameter *romfs-upd-sec* 1)      ; slot 1's NCA section holding the update RomFS
(defparameter *dump-romfs-at* 0)      ; the RomFS's offset in that section (the virtual one, with an update)
(defparameter *dump-romfs-size* 0)
(defparameter *bk-reloc* 0)           ; an update's relocation entries, staged, and their count
(defparameter *bk-reloc-n* 0)
(defparameter *bk-end* 0)             ; the virtual section's end
(defparameter *bk-sub* 0)             ; its counter entries, staged, and their count
(defparameter *bk-sub-n* 0)
(defparameter *bk-data-end* 0)        ; the end of the update's data: the tables' offset
(defparameter *bk-sub-end* 0)         ; the counter table's end: past it the section's own counter
(defparameter *bk-staged-end* 0)      ; BK-STAGE's tree's end
(defparameter *dump-xci-at* 0)        ; where an XCI's header starts: 0, or 1000h after the card's key area
(defparameter *dump-staged-size* 0)   ; DUMP-EXEFS-STAGE's file's size

(defun dump-options (update ulen prod plen title tlen)
  "the options' paths, staged (a length 0: not given): --update, --keys, --title-keys"
  (declare (type u32 update ulen prod plen title tlen))
  (setq *dump-update* update *dump-update-len* ulen)
  (keys-options prod plen title tlen))

(defun dump-reset ()
  "no dump open, no NCA, no key (after the staging area's reset)"
  (dotimes (c 2)
    (when (>= (aref *dump-h* c) 0) (host-file-close (wrap 32 (aref *dump-h* c))))
    (setf (aref *dump-h* c) -1 (aref *dump-kind* c) dump-none (aref *dump-table* c) 0 (aref *dump-base* c) 0
          (aref *dump-path-len* c) 0))
  (setq *program-dump* 0 *dump-error* fmt-ok *dump-patch* 0 *exefs-table* 0 *exefs-sec* 0 *exefs-at* 0
        *dump-romfs* 0 *dump-romfs-mode* 0 *romfs-base-sec* 1 *romfs-upd-sec* 1 *dump-romfs-at* 0
        *dump-romfs-size* 0 *bk-reloc* 0 *bk-reloc-n* 0 *bk-end* 0 *bk-sub* 0 *bk-sub-n* 0 *bk-data-end* 0
        *bk-sub-end* 0)
  (nca-reset)
  (keys-reset))

(defun say-dump (c)
  "container C's file, as part of a line"
  (declare (type u32 c))
  (say-on 0 (text (aref *dump-path* c) (aref *dump-path-len* c))))

(defun dump-file-read (c off ea n)
  "N bytes at OFF of container C's file to EA -> 0, or -1 (said once)"
  (declare (type u32 c ea n) (type u64 off))
  (nca-file-read (aref *dump-h* c) off ea n))

;;; ---- the container -------------------------------------------------------------------------------

(defun dump-kind-of (h)
  "the kind of the host file H -> DUMP-NSP, DUMP-XCI with the key area's size in *DUMP-XCI-AT*, or DUMP-NONE"
  (declare (type (signed-byte 32) h))
  (let* ((top *stage-top*) (b (stage-alloc #x200)) (k dump-none) (hh (wrap 32 (max h 0))))
    (declare (type u32 top b k hh))
    (setq *dump-xci-at* 0)
    (cond ((and (= (host-file-read hh 0 b #x10) #x10) (bytes= b "PFS0")) (setq k dump-nsp))
          ((and (= (host-file-read hh #x100 b 4) 4) (or (bytes= b "HEAD") (bytes= b "DXCI"))) (setq k dump-xci))
          ((and (= (host-file-read hh #x1100 b 4) 4) (or (bytes= b "HEAD") (bytes= b "DXCI")))
           (setq k dump-xci *dump-xci-at* #x1000)))
    (setq *stage-top* top)
    k))


(defun dump-file-kind (p n)
  "the kind of the host file named by the N bytes at P: DUMP-NSP, DUMP-XCI, or DUMP-NONE (not a dump, a folder, no
   such file)"
  (declare (type u32 p n))
  (let ((h (host-file-open p n)))
    (declare (type (signed-byte 32) h))
    (if (< h 0)
        dump-none
        (let ((k (dump-kind-of h)))
          (declare (type u32 k))
          (host-file-close (wrap 32 h))
          k))))

(defun dump-pfs-read (c off ea n)
  (declare (type u32 c ea n) (type u64 off))
  (dump-file-read c off ea n))

(defun dump-open (c p n)
  "container C: the dump named by the N bytes at P opened and its NCAs' partition staged -> FMT-OK, or a FMT-E- code
   (said)"
  (declare (type u32 c p n))
  (let ((h (host-file-open p n)))
    (declare (type (signed-byte 32) h))
    (setf (aref *dump-path* c) p (aref *dump-path-len* c) n)
    (if (< h 0)
        (progn (say-on 0 "dump: ") (say-dump c) (say 0 " cannot be opened") fmt-e-io)
        (let ((kind (dump-kind-of h)))
          (declare (type u32 kind))
          (setf (aref *dump-h* c) h (aref *dump-kind* c) kind)
          (cond
            ((= kind dump-nsp)
             (setf (aref *dump-table* c) (pfs-stage dump-pfs-read c 0) (aref *dump-base* c) 0))
            ((= kind dump-xci)
             ;; the root HFS0, then its partition "secure"
             (let* ((x *dump-xci-at*) (hd (stage-alloc #x200)))
               (declare (type u64 x) (type u32 hd))
               (when (= (dump-file-read c x hd #x200) 0)
                 (let* ((root-at (+ x (at64 hd #x130))) (root (pfs-stage dump-pfs-read c root-at)))
                   (declare (type u64 root-at) (type u32 root))
                   (if (= root 0)
                       (progn (say-on 0 "dump: ") (say-dump c) (say 0 "'s root HFS0 at " (hex root-at 10) " is not one"))
                       (let ((s (stage-alloc 6)))
                         (declare (type u32 s))
                         (put-literal s "secure")
                         (let ((i (pfs-find root s 6)))
                           (declare (type u32 i))
                           (if (= i (pfs-count root))
                               (progn (say-on 0 "dump: ") (say-dump c) (say 0 " has no partition \"secure\""))
                               (let ((at (+ root-at (pfs-file-offset root i))))
                                 (declare (type u64 at))
                                 (setf (aref *dump-table* c) (pfs-stage dump-pfs-read c at) (aref *dump-base* c) at))))))))))
            (t (say-on 0 "dump: ") (say-dump c) (say 0 " is neither an NSP (PFS0) nor an XCI (HEAD at 100h or 1100h)")))
          (cond ((= kind dump-none) fmt-e-format)
                ((= (aref *dump-table* c) 0)
                 (say-on 0 "dump: ") (say-dump c) (say 0 ": its partition of NCAs is not a PFS0 or HFS0 table")
                 fmt-e-format)
                (t fmt-ok))))))

(defun dump-tickets (c)
  "container C's tickets (.tik): the common ones' title keys kept (keys.lisp)"
  (declare (type u32 c))
  (let ((p (aref *dump-table* c)))
    (declare (type u32 p))
    (dotimes (i (pfs-count p))
      (when (pfs-name-ends p i ".tik")
        (let* ((top *stage-top*) (n (wrap 32 (min (pfs-file-size p i) #x400))) (b (stage-alloc n)))
          (declare (type u32 top n b))
          (when (= (dump-file-read c (+ (aref *dump-base* c) (pfs-file-offset p i)) b n) 0)
            (ticket-add b n))
          (guest-zero b n)
          (setq *stage-top* top))))
    nil))

;;; ---- the program's NCA -----------------------------------------------------------------------------

(defun dump-nca-open (c i k)
  "file I of container C, an NCA, into slot K -> FMT-OK or a FMT-E- code (said)"
  (declare (type u32 c i k))
  (let ((p (aref *dump-table* c)))
    (declare (type u32 p))
    (nca-open k (aref *dump-h* c) (+ (aref *dump-base* c) (pfs-file-offset p i)) (pfs-file-size p i)
              (pfs-file-name p i) (pfs-name-length p i))))

(defun dump-select (c base title)
  "container C's Program NCA: BASE 1 the program's (not an update's: the lowest title ID, the biggest of it), BASE 0
   an update's of TITLE (the biggest) -> its index, the count when there is none, or -1 after an error (said)"
  (declare (type u32 c base) (type u64 title))
  (let* ((p (aref *dump-table* c)) (n (pfs-count p)) (best n) (best-title 0) (best-size 0) (ncz 0) (r 0))
    (declare (type u32 p n best ncz) (type u64 best-title best-size) (type (signed-byte 32) r))
    (dotimes (i n)
      (when (= r 0)
        (cond
          ((pfs-name-ends p i ".ncz") (setq ncz (+ ncz 1)))
          ((pfs-name-ends p i ".nca")
           (let ((e (dump-nca-open c i 2)))
             (declare (type (signed-byte 32) e))
             (if (/= e fmt-ok)
                 (setq r e)
                 (when (= (nca-type 2) 0)
                   (let ((tid (nca-title 2)) (size (pfs-file-size p i)) (patch (if (nca-patch-p 2) 1 0)))
                     (declare (type u64 tid size) (type u32 patch))
                     (if (= base 1)
                         (when (and (= patch 0)
                                    (or (= best n) (< tid best-title) (and (= tid best-title) (> size best-size))))
                           (setq best i best-title tid best-size size))
                         (when (and (= patch 1) (= (logand tid (lognot #x800)) (logand title (lognot #x800)))
                                    (or (= best n) (> size best-size)))
                           (setq best i best-title tid best-size size)))))))))))
    (when (and (> ncz 0) (= best n) (= r 0))
      (say-on 0 "dump: ") (say-dump c)
      (say 0 " holds " (udec ncz) " NCZs (NCAs compressed: an NSZ's or an XCZ's): not read yet"))
    (if (/= r 0) (progn (setq *dump-error* r) -1) best)))

(defun say-nca-line (k what)
  "slot K's NCA said at the log's level 1: WHAT 0 the program, 1 the update"
  (declare (type u32 k what))
  (when (>= *fmt-verbose* 1)
    (if (= what 0) (say-on 1 "dump: the program: ") (say-on 1 "dump: the update: "))
    (say-nca k)
    (say-on 1 ", title " (hex (nca-title k) 16) ", master key generation " (udec (nca-gen k)))
    (cond ((= (aref *nca-plain* k) 1) (say 1 ", decrypted"))
          ((nca-rights-p k) (say 1 ", its title key's"))
          (t (say 1 ", its key area's")))))

(defun dump-program (c k base title)
  "slot K: container C's program NCA (BASE 1) or its update's of TITLE (BASE 0), its key set up -> 1 when there is
   one, 0 when there is none, -1 after an error (said)"
  (declare (type u32 c k base) (type u64 title))
  (let ((i (dump-select c base title)))
    (declare (type (signed-byte 32) i))
    (cond ((< i 0) -1)
          ((= i (pfs-count (aref *dump-table* c))) 0)
          (t (let ((e (dump-nca-open c (wrap 32 i) k)))
               (declare (type (signed-byte 32) e))
               (when (= e fmt-ok) (setq e (nca-key-setup k)))
               (if (/= e fmt-ok) (progn (setq *dump-error* e) -1) 1))))))

;;; ---- the update's tables ----------------------------------------------------------------------------

(defun bk-stage (at size esz count)
  "the bucket tree of COUNT entries of ESZ bytes at AT of the update's section 1 (SIZE bytes) read: its entries
   staged in order -> their address, its end in *BK-STAGED-END*; 0 when it is not a tree (said)"
  (declare (type u64 at size) (type u32 esz count))
  (let* ((per (floor (- bk-node #x10) esz)) (sets (ceiling count per)) (offs (floor (- bk-node #x10) 8))
         (l2 (if (<= sets offs) 0 (ceiling (- sets (- offs (- (ceiling sets offs) 1))) offs)))
         (nodes (* bk-node (+ 1 l2))) (top *stage-top*) (node (stage-alloc bk-node))
         (out (stage-alloc (* esz (max count 1)))) (got 0) (bad 0))
    (declare (type u32 per sets offs l2 nodes top node out got bad))
    (cond
      ((or (= count 0) (< size (+ nodes (* sets bk-node))) (= out 0)) (setq bad 1))
      ((/= (nca-ctr-read 1 1 at node bk-node 0 0) 0) (setq bad 1))
      ((or (/= (at32 node 0) 0) (= (at32 node 4) 0)) (setq bad 1))
      (t (setq *bk-staged-end* (at64 node 8))
         (dotimes (s sets)
           (when (= bad 0)
             (if (/= (nca-ctr-read 1 1 (+ at nodes (* s bk-node)) node bk-node 0 0) 0)
                 (setq bad 1)
                 (let ((m (at32 node 4)))
                   (declare (type u32 m))
                   (if (or (/= (at32 node 0) s) (= m 0) (> m per) (> (+ got m) count))
                       (setq bad 1)
                       (progn (guest-move (+ out (* got esz)) (+ node #x10) (* m esz))
                              (setq got (+ got m))))))))
         (when (or (/= got count) (/= (at64 out 0) 0)) (setq bad 1))
         (dotimes (i (- count 1))
           (when (> (at64 out (* i esz)) (at64 out (* (+ i 1) esz))) (setq bad 1)))))
    (if (= bad 1)
        (progn (setq *stage-top* top)
               (say-on 0 "dump: ") (say-nca 1)
               (say 0 ": the update's table at " (hex at 10) " (" (udec count) " entries) is not a bucket tree")
               0)
        out)))


(defun bk-find (tbl n esz off)
  "the last of the N entries of ESZ bytes at TBL whose offset is at most OFF"
  (declare (type u32 tbl n esz) (type u64 off))
  (let ((lo 0) (hi n))
    (declare (type u32 lo hi))
    (loop while (> (- hi lo) 1) do
      (let ((mid (+ lo (ash (- hi lo) -1))))
        (declare (type u32 mid))
        (if (<= (at64 tbl (* mid esz)) off) (setq lo mid) (setq hi mid))))
    lo))

(defun dump-update-tables ()
  "the update's (slot 1) relocation and counter tables staged -> FMT-OK, or FMT-E-FORMAT (said)"
  (let* ((sec *romfs-upd-sec*) (fsh (nca-fsh 1 sec)) (size (- (nca-sec-end 1 sec) (nca-sec-start 1 sec)))
         (r-at (at64 fsh #x100)) (r-n (at32 fsh #x118)) (s-at (at64 fsh #x120)) (s-n (at32 fsh #x138)))
    (declare (type u32 sec fsh r-n s-n) (type u64 size r-at s-at))
    (cond
      ((or (not (bytes= (+ fsh #x110) "BKTR")) (not (bytes= (+ fsh #x130) "BKTR")) (> (at32 fsh #x114) 1)
           (> (at32 fsh #x134) 1) (> r-at size) (< s-at r-at) (> s-at size))
       (say-on 0 "dump: ") (say-nca 1) (say 0 ": its section 1 has no update tables (BKTR) this reads")
       fmt-e-format)
      (t
       (setq *bk-data-end* r-at *bk-reloc-n* r-n *bk-sub-n* s-n *bk-sub-end* 0
             *bk-reloc* (if (= r-n 0) 0 (bk-stage r-at (- size r-at) bk-reloc-bytes r-n)))
       (setq *bk-end* *bk-staged-end*)
       (when (and (/= *bk-reloc* 0) (> s-n 0))
         (setq *bk-sub* (bk-stage s-at (- size s-at) bk-sub-bytes s-n) *bk-sub-end* *bk-staged-end*))
       (cond ((= r-n 0)
              (say-on 0 "dump: ") (say-nca 1) (say 0 ": its relocation table has no entry: no RomFS to read")
              fmt-e-format)
             ((= *bk-reloc* 0) fmt-e-format)
             ((and (> s-n 0) (= *bk-sub* 0)) fmt-e-format)
             (t fmt-ok))))))

(defun bk-data-read (off ea n)
  "N bytes at OFF of the update's data (its section 1 before the tables) to EA: each run of the counter table with
   its generation, or plain when its entry says so (its byte 8 not 0); past the table's end, the section's own
   counter -> 0, or -1"
  (declare (type u64 off) (type u32 ea n))
  (let ((done 0) (r 0))
    (declare (type u32 done) (type (signed-byte 32) r))
    (loop while (and (< done n) (= r 0)) do
      (let ((cur (+ off done)) (m (- n done)))
        (declare (type u64 cur) (type u32 m))
        (if (>= cur *bk-sub-end*)
            (setq r (nca-ctr-read 1 *romfs-upd-sec* cur (+ ea done) m 0 0))
            (let* ((j (bk-find *bk-sub* *bk-sub-n* bk-sub-bytes cur)) (e (+ *bk-sub* (* j bk-sub-bytes)))
                   (end (if (< (+ j 1) *bk-sub-n*) (at64 e bk-sub-bytes) *bk-sub-end*)))
              (declare (type u32 j e) (type u64 end))
              (setq m (wrap 32 (min m (- end cur))))
              (setq r (if (= (mem-read 8 (+ e 8)) 0)
                          (nca-ctr-read 1 *romfs-upd-sec* cur (+ ea done) m 1 (at32 e #xC))
                          (nca-file-read (aref *nca-h* 1)
                                         (+ (aref *nca-at* 1) (nca-sec-start 1 *romfs-upd-sec*) cur)
                                         (+ ea done) m)))))
        (setq done (+ done m))))
    r))

(defun bk-read (off ea n)
  "N bytes at OFF of the update's virtual section 1 to EA: the base's section or the update's data, as the
   relocation table maps each part -> 0, or -1 (said)"
  (declare (type u64 off) (type u32 ea n))
  (let ((done 0) (r 0))
    (declare (type u32 done) (type (signed-byte 32) r))
    (if (> (+ off n) *bk-end*)
        (progn (say-on 0 "dump: ") (say-nca 1)
               (say 0 ": a read at " (hex off 10) " passes its section's end, " (hex *bk-end* 10))
               -1)
        (progn
          (loop while (and (< done n) (= r 0)) do
            (let* ((cur (+ off done)) (i (bk-find *bk-reloc* *bk-reloc-n* bk-reloc-bytes cur))
                   (e (+ *bk-reloc* (* i bk-reloc-bytes))) (next (if (< (+ i 1) *bk-reloc-n*)
                                                                    (at64 e bk-reloc-bytes)
                                                                    *bk-end*))
                   (m (wrap 32 (min (- n done) (- next cur)))) (phys (+ (at64 e 8) (- cur (at64 e 0)))))
              (declare (type u64 cur next phys) (type u32 i e m))
              (setq r (case (at32 e #x10)
                        (0 (nca-read 0 *romfs-base-sec* phys (+ ea done) m))
                        (1 (if (> (+ phys m) *bk-data-end*)
                               (progn (say-on 0 "dump: ") (say-nca 1)
                                      (say 0 ": a relocation entry points past the update's data, at " (hex phys 10))
                                      -1)
                               (bk-data-read phys (+ ea done) m)))
                        (t (say-on 0 "dump: ") (say-nca 1)
                           (say 0 ": a relocation entry's storage is " (udec (at32 e #x10)) ", not 0 or 1")
                           -1)))
              (setq done (+ done m))))
          r))))

;;; ---- the load ------------------------------------------------------------------------------------

(defun dump-sec-read (k sec off ea n)
  "N bytes at OFF of slot K's section SEC to EA, as it reads: an update's RomFS section through its tables -> 0, or -1"
  (declare (type u32 k sec ea n) (type u64 off))
  (if (and (= k 1) (= sec *romfs-upd-sec*) (= *dump-romfs-mode* 1)) (bk-read off ea n) (nca-read k sec off ea n)))

(defun say-nca-key (k)
  "where slot K's key came from, as part of a line"
  (declare (type u32 k))
  (cond ((= (aref *nca-plain* k) 1) (say-on 0 "it is a decrypted NCA"))
        ((nca-rights-p k) (say-on 0 "its key, the title key of its rights ID, is not the one"))
        (t (say-on 0 "its key, from the key area's key " (udec (mem-read 8 (+ (aref *nca-hdr* k) #x207)))
                   " of master key generation " (udec (nca-gen k)) ", is not the one"))))

(defun dump-sec-verify (k sec)
  "-> 0 when slot K's section SEC reads as its header's master hash says (a PFS0's hash table, an IVFC's first level,
   padded to its block, [HACTOOL] nca.c), else -1 (said: the key is not the one, or the dump is damaged); the levels
   below are not checked"
  (declare (type u32 k sec))
  (let* ((fsh (nca-fsh k sec)) (pfs (= (nca-sec-hash k sec) 2)) (top *stage-top*)
         (at (if pfs (at64 fsh #x30) (at64 fsh #x18)))
         (log2 (at32 fsh #x28))
         (size (if pfs (at64 fsh #x38) (if (< log2 32) (ash 1 log2) 0)))
         (len (if pfs size (min size (at64 fsh #x20))))
         (r 0))
    (declare (type u32 fsh top log2) (type u64 at size len) (type (signed-byte 32) r))
    (if (or (= size 0) (> size #x1000000))
        (progn (say-on 0 "dump: ") (say-nca k)
               (say 0 ": section " (udec sec) "'s hash covers " (udec size) " bytes: not a size a section has")
               -1)
        (let ((buf (stage-alloc (wrap 32 size))) (sum (stage-alloc 32)))
          (declare (type u32 buf sum))
          (if (/= (dump-sec-read k sec at buf (wrap 32 len)) 0)
              (setq r -1)
              (progn
                (guest-zero (+ buf (wrap 32 len)) (- size len))
                (sha256-message buf (wrap 32 size) sum)
                (dotimes (i 32)
                  (when (/= (mem-read 8 (+ sum i)) (mem-read 8 (+ fsh (if pfs 8 #xC8) i))) (setq r -1)))
                (when (/= r 0)
                  (say-on 0 "dump: ") (say-nca k) (say-on 0 ": section " (udec sec) " does not read as its hash says: ")
                  (say-nca-key k)
                  (say 0 ", or the dump is damaged"))))
          (guest-zero buf (wrap 32 size))
          (setq *stage-top* top)
          r))))

(defun dump-section-check (k sec hash)
  "-> 0 when slot K's section SEC is there and of hash type HASH (2 a PFS0, 3 a RomFS), and one this reads"
  (declare (type u32 k sec hash))
  (if (and (nca-sec-present k sec) (= (nca-sec-hash k sec) hash)) (nca-check-section k sec) 1))

;; UNVERIFIED: derived from ScarletNX loader (scan all 4 NCA section slots rather than hardcoding 0=ExeFS, 1=RomFS)
(defun dump-find-section (k hash)
  "-> index 0..3 of slot K's first readable section with hash type HASH (2 a PFS0, 3 a RomFS), or 4 if none"
  (declare (type u32 k hash))
  (dotimes (sec 4 4)
    (when (= (dump-section-check k sec hash) 0)
      (return sec))))

(defun dump-exefs-read (k off ea n)
  (declare (type u32 k ea n) (type u64 off))
  (nca-read k *exefs-sec* off ea n))

(defun dump-load (p n)
  "the dump named by the N bytes at P, and the --update file when there is one: their tickets read, the program's
   NCA in slot 0, an update's in slot 1, the ExeFS's table staged, the RomFS found -> FMT-OK, or a FMT-E- code
   (said)"
  (declare (type u32 p n))
  (dump-reset)
  (keys-load 0)
  (keys-load 1)
  (let ((r (dump-open 0 p n)))
    (declare (type (signed-byte 32) r))
    (when (= r fmt-ok)
      (dump-tickets 0)
      (let ((b (dump-program 0 0 1 0)))
        (declare (type (signed-byte 32) b))
        (cond
          ((< b 0) (setq r *dump-error*))
          ((= b 0)
           (say-on 0 "dump: ") (say-dump 0)
           (say 0 " has no Program NCA of a game: an update's or a DLC's dump goes with --update, after the game's")
           (setq r fmt-e-notfound))
          (t
           (say-nca-line 0 0)
           ;; an update: the --update file's, else one the dump holds
           (let ((u (if (> *dump-update-len* 0)
                        (let ((e (dump-open 1 *dump-update* *dump-update-len*)))
                          (declare (type (signed-byte 32) e))
                          (if (/= e fmt-ok)
                              (progn (setq r e) -1)
                              (progn (dump-tickets 1)
                                     (let ((v (dump-program 1 1 0 (nca-title 0))))
                                       (declare (type (signed-byte 32) v))
                                       (when (= v 0)
                                         (say-on 0 "dump: --update ") (say-dump 1)
                                         (say 0 " has no update of the title " (hex (nca-title 0) 16))
                                         (setq r fmt-e-notfound))
                                       v))))
                        (dump-program 0 1 0 (nca-title 0)))))
             (declare (type (signed-byte 32) u))
             (cond ((and (< u 0) (= r fmt-ok)) (setq r *dump-error*))
                   ((= u 1) (setq *dump-patch* 1) (say-nca-line 1 1)))
             (when (= r fmt-ok)
               (let ((x (if (= *dump-patch* 1) 1 0)))
                 (declare (type u32 x))
                 ;; the ExeFS: the update's when there is one (scan section slots 0..3)
                 (let ((ex-sec (dump-find-section x 2)))
                   (declare (type u32 ex-sec))
                   (if (>= ex-sec 4)
                       (progn (say-on 0 "dump: ") (say-nca x) (say 0 " has no ExeFS (a PFS0 section)")
                              (setq r fmt-e-format))
                       (progn
                         (setq *exefs-sec* ex-sec
                               *exefs-at* (at64 (nca-fsh x ex-sec) #x40)
                               *exefs-table* (pfs-stage dump-exefs-read x *exefs-at*))
                         (cond ((/= (dump-sec-verify x ex-sec) 0) (setq r fmt-e-decrypt))
                               ((= *exefs-table* 0)
                                (say-on 0 "dump: ") (say-nca x) (say 0 "'s ExeFS is not a PFS0")
                                (setq r fmt-e-format))))))
                 ;; the RomFS (scan section slots 0..3)
                 (when (= r fmt-ok)
                   (let ((upd-r (if (= *dump-patch* 1) (dump-find-section 1 3) 4))
                         (base-r (dump-find-section 0 3)))
                     (declare (type u32 upd-r base-r))
                     (cond
                       ((= *dump-patch* 1)
                        (cond
                          ((and (< upd-r 4) (= (nca-sec-crypt 1 upd-r) 4))
                           (cond ((>= base-r 4)
                                  (say-on 0 "dump: ") (say-nca 0) (say 0 " has no RomFS for its update to read")
                                  (setq r fmt-e-format))
                                 ((/= (dump-sec-verify 0 base-r) 0) (setq r fmt-e-decrypt))
                                 (t (setq *romfs-base-sec* base-r *romfs-upd-sec* upd-r
                                          r (dump-update-tables))
                                    (when (= r fmt-ok)
                                      (setq *dump-romfs-mode* 1)
                                      (when (/= (dump-sec-verify 1 upd-r) 0) (setq r fmt-e-decrypt)))
                                    (setq *dump-romfs* (if (= r fmt-ok) 1 0)
                                          *dump-romfs-at* (at64 (nca-fsh 1 upd-r) #x90)
                                          *dump-romfs-size* (at64 (nca-fsh 1 upd-r) #x98)))))
                          ((< upd-r 4)
                           (if (/= (dump-sec-verify 1 upd-r) 0)
                               (setq r fmt-e-decrypt)
                               (setq *romfs-upd-sec* upd-r *dump-romfs* 1 *dump-romfs-mode* 2
                                     *dump-romfs-at* (at64 (nca-fsh 1 upd-r) #x90)
                                     *dump-romfs-size* (at64 (nca-fsh 1 upd-r) #x98))))
                          ((< base-r 4)
                           (if (/= (dump-sec-verify 0 base-r) 0)
                               (setq r fmt-e-decrypt)
                               (setq *romfs-base-sec* base-r *dump-romfs* 1 *dump-romfs-mode* 0
                                     *dump-romfs-at* (at64 (nca-fsh 0 base-r) #x90)
                                     *dump-romfs-size* (at64 (nca-fsh 0 base-r) #x98))))))
                       ((< base-r 4)
                        (if (/= (dump-sec-verify 0 base-r) 0)
                            (setq r fmt-e-decrypt)
                            (setq *romfs-base-sec* base-r *dump-romfs* 1 *dump-romfs-mode* 0
                                  *dump-romfs-at* (at64 (nca-fsh 0 base-r) #x90)
                                  *dump-romfs-size* (at64 (nca-fsh 0 base-r) #x98))))))))))))))
    (keys-forget)
    (when (= r fmt-ok) (setq *program-dump* 1))
    r))

(defun dump-exefs-stage (name nlen)
  "the ExeFS's file named by the NLEN bytes at NAME, decrypted into the staging area -> its address, its size in
   *DUMP-STAGED-SIZE*; 0 when the ExeFS has none, or when it cannot be read (*DUMP-ERROR* then FMT-E-IO, said)"
  (declare (type u32 name nlen))
  (let* ((t2 *exefs-table*) (i (pfs-find t2 name nlen)) (x (if (= *dump-patch* 1) 1 0)))
    (declare (type u32 t2 i x))
    (if (= i (pfs-count t2))
        0
        (let* ((size (pfs-file-size t2 i)) (f (if (< size stage-size) (stage-alloc (wrap 32 size)) 0)))
          (declare (type u64 size) (type u32 f))
          (cond ((= f 0)
                 (say 0 "dump: the ExeFS's " (text name nlen) " is " (udec size) " bytes: the staging area cannot hold it")
                 (setq *dump-error* fmt-e-space)
                 0)
                ((/= (nca-read x *exefs-sec* (+ *exefs-at* (pfs-file-offset t2 i)) f (wrap 32 size)) 0)
                 (setq *dump-error* fmt-e-io)
                 0)
                (t (setq *dump-staged-size* (wrap 32 size)) f))))))

(defun dump-romfs-read (off ea n)
  "N bytes at OFF of the program's RomFS to EA (the caller checked the range) -> 0, or -1 (said)"
  (declare (type u64 off) (type u32 ea n))
  (cond ((= *dump-romfs-mode* 1) (bk-read (+ *dump-romfs-at* off) ea n))
        ((= *dump-romfs-mode* 2) (nca-read 1 *romfs-upd-sec* (+ *dump-romfs-at* off) ea n))
        (t (nca-read 0 *romfs-base-sec* (+ *dump-romfs-at* off) ea n))))
