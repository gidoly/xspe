;;;; nca.lisp - an NCA read in place: its header decrypted (AES-XTS), its key, its sections decrypted (AES-CTR).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The layout ([SWITCHBREW] "NCA"; [HACTOOL] nca.h, nca.c; [SCARLETNX]
;;;; hactool/nca.c): a header of C00h bytes, encrypted with header_key as
;;;; AES-XTS sectors of 200h bytes with the big-endian tweak (lib's AES-XTS).
;;;; An NCA3 numbers the six sectors 0 to 5; an NCA2 encrypts its first 400h
;;;; bytes as sectors 0 and 1 and each section header as sector 0. A header
;;;; whose magic reads at once is a decrypted NCA (a DNSP's or DXCI's): its
;;;; sections are plain too. The fields read here:
;;;;   200h magic ("NCA3", "NCA2"); 205h the content type (0 Program, 1 Meta,
;;;;   2 Control); 206h and 220h the key generation (the larger, less one when
;;;;   it is not 0: the master key's); 207h the key area's key (0
;;;;   application, 1 ocean, 2 system); 210h the title ID; 230h the rights ID
;;;;   (zero: the key is in the key area, else the title key decrypts the
;;;;   sections); 240h the four sections' start and end, in 200h units, from
;;;;   the NCA's start; 300h the key area, four keys (encrypted with the key
;;;;   area's key: the third is the sections' AES-CTR key); 400h + 200h * I
;;;;   section I's header.
;;;;   Section header: 3 its hash type (2 HierarchicalSha256, a PFS0: the
;;;;   PFS0's offset in the section at 40h; 3 HierarchicalIntegrity, a RomFS:
;;;;   the IVFC header at 8, the RomFS at the offset of its sixth level, 90h,
;;;;   its size at 98h); 4 its encryption (1 none, 3 AES-CTR, 4 AES-CTR-EX: an
;;;;   update's, dump.lisp); 100h an update's tables (dump.lisp); 140h the
;;;;   counter's upper half, its 8 bytes reversed.
;;;; AES-CTR: the counter of the block at offset X of the NCA is that upper
;;;; half, then X / 16 big-endian. An NCA0, a section in AES-XTS, a sparse
;;;; section and a compressed one (an NCZ's) are refused by name.
;;;;
;;;; Slots: 0 the program, 1 its update's program, 2 the NCA being looked
;;;; at. Each holds its container's host file, where the NCA starts in it,
;;;; its header (staged) and its sections' key (*NCA-KEY*, which no save
;;;; state holds: the machine's main.lisp leaves it out).

(in-package :sys.horizon)

(defconstant nca-slots 3)
(defconstant nca-header-bytes #xC00)
(defconstant nca-chunk #x10000)       ; a section's read, a piece at a time through the staging area

(declaim (type (simple-array (signed-byte 32) (3)) *nca-h*)
         (type (simple-array u64 (3)) *nca-at* *nca-size*)
         (type (simple-array u32 (3)) *nca-hdr* *nca-plain* *nca-keyed* *nca-name* *nca-name-len*)
         (type (simple-array u8 (48)) *nca-key*)
         (type u32 *nca-said*))
(defparameter *nca-h* (make-array 3 :element-type '(signed-byte 32) :initial-element -1))
(defparameter *nca-at* (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *nca-size* (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *nca-hdr* (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *nca-plain* (make-array 3 :element-type 'u32 :initial-element 0))     ; 1: a decrypted NCA
(defparameter *nca-keyed* (make-array 3 :element-type 'u32 :initial-element 0))     ; 1: *NCA-KEY* holds its key
(defparameter *nca-name* (make-array 3 :element-type 'u32 :initial-element 0))      ; its file's name, staged
(defparameter *nca-name-len* (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *nca-key* (make-array 48 :element-type 'u8 :initial-element 0))       ; 16 bytes a slot
(defparameter *nca-said* 0)           ; 1 once a read that came short was said

(defun nca-reset ()
  "every slot empty, its header's room staged again, no key"
  (dotimes (k nca-slots)
    (setf (aref *nca-h* k) -1 (aref *nca-at* k) 0 (aref *nca-size* k) 0 (aref *nca-plain* k) 0
          (aref *nca-keyed* k) 0 (aref *nca-name-len* k) 0 (aref *nca-hdr* k) (stage-alloc nca-header-bytes)))
  (dotimes (i 48) (setf (aref *nca-key* i) 0))
  (setq *nca-said* 0)
  nil)

(defun say-nca (k)
  "slot K's NCA by its file's name, as part of a line"
  (declare (type u32 k))
  (say-on 0 "the NCA " (text (aref *nca-name* k) (aref *nca-name-len* k))))

(defun nca-fsh (k sec)
  "the address of slot K's section SEC's header"
  (declare (type u32 k sec))
  (+ (aref *nca-hdr* k) #x400 (* #x200 sec)))

(defun nca-sec-start (k sec)
  (declare (type u32 k sec))
  (* #x200 (at32 (aref *nca-hdr* k) (+ #x240 (* #x10 sec)))))

(defun nca-sec-end (k sec)
  (declare (type u32 k sec))
  (* #x200 (at32 (aref *nca-hdr* k) (+ #x244 (* #x10 sec)))))

(defun nca-sec-present (k sec)
  (declare (type u32 k sec))
  (> (nca-sec-end k sec) (nca-sec-start k sec)))

(defun nca-sec-crypt (k sec)
  (declare (type u32 k sec))
  (mem-read 8 (+ (nca-fsh k sec) 4)))

(defun nca-sec-hash (k sec)
  (declare (type u32 k sec))
  (mem-read 8 (+ (nca-fsh k sec) 3)))

(defun nca-type (k)
  (declare (type u32 k))
  (mem-read 8 (+ (aref *nca-hdr* k) #x205)))

(defun nca-title (k)
  (declare (type u32 k))
  (at64 (aref *nca-hdr* k) #x210))

(defun nca-gen (k)
  "the master key generation of slot K's NCA"
  (declare (type u32 k))
  (let* ((h (aref *nca-hdr* k)) (g (max (mem-read 8 (+ h #x206)) (mem-read 8 (+ h #x220)))))
    (declare (type u32 h g))
    (if (> g 0) (- g 1) 0)))

(defun nca-rights-p (k)
  "T when slot K's NCA has a rights ID: its key is a title key"
  (declare (type u32 k))
  (let ((r nil))
    (dotimes (i 16) (when (/= (mem-read 8 (+ (aref *nca-hdr* k) #x230 i)) 0) (setq r t)))
    r))

(defun nca-patch-p (k)
  "T when slot K's NCA is an update's program: its title ID has 800h, or a section is AES-CTR-EX (an update's
   tables, [SCARLETNX] container.c is_patch)"
  (declare (type u32 k))
  (let ((r (/= (logand (nca-title k) #x800) 0)))
    (dotimes (s 4) (when (and (nca-sec-present k s) (= (nca-sec-crypt k s) 4)) (setq r t)))
    r))

;;; ---- the header ---------------------------------------------------------------------------

(defun nca-file-read (h off ea n)
  "N bytes at OFF of host file H to EA -> 0, or -1 when fewer came (said once)"
  (declare (type (signed-byte 32) h) (type u64 off) (type u32 ea n))
  (if (= (host-file-read (wrap 32 (max h 0)) off ea n) n)
      0
      (progn (when (= *nca-said* 0)
               (setq *nca-said* 1)
               (say 0 "dump: a read of " (udec n) " bytes at " (hex off 10)
                    " came short: the dump is cut, or a table in it is wrong"))
             -1)))

(defun nca-open (k h at size name nlen)
  "slot K: the NCA of SIZE bytes at AT of host file H, its file named by the NLEN bytes at NAME, its header read
   and decrypted -> FMT-OK, else FMT-E-NOKEY (prod.keys has no header key), FMT-E-DECRYPT (its header does not
   decrypt with it), FMT-E-UNSUPPORTED (an NCA0) or FMT-E-IO, said"
  (declare (type u32 k name nlen) (type (signed-byte 32) h) (type u64 at size))
  (let ((p (aref *nca-hdr* k)))
    (declare (type u32 p))
    (setf (aref *nca-h* k) h (aref *nca-at* k) at (aref *nca-size* k) size (aref *nca-name* k) name
          (aref *nca-name-len* k) nlen (aref *nca-plain* k) 0 (aref *nca-keyed* k) 0)
    (cond
      ((< size nca-header-bytes)
       (say-on 0 "dump: ") (say-nca k) (say 0 " is " (udec size) " bytes, shorter than its header")
       fmt-e-format)
      ((/= (nca-file-read h at p nca-header-bytes) 0) fmt-e-io)
      ;; UNVERIFIED: derived from ScarletNX snx_hac.c (plain_already) — recognize DNCA as plain NCA3
      ((or (bytes= (+ p #x200) "NCA3") (bytes= (+ p #x200) "NCA2") (bytes= (+ p #x200) "DNCA"))
       (setf (aref *nca-plain* k) 1)
       fmt-ok)
      (t
       (let* ((top *stage-top*) (key (stage-alloc 32)) (r fmt-ok))
         (declare (type u32 top key) (type (signed-byte 32) r))
         (if (= (key-get key-header 0 key) 0)
             (setq r fmt-e-nokey)
             (progn
               (aes-xts key p #x400 0 #x200 1 1)
               (cond ((bytes= (+ p #x200) "NCA3") (aes-xts key (+ p #x400) #x800 2 #x200 1 1))
                     ((bytes= (+ p #x200) "NCA2") (dotimes (s 4) (aes-xts key (nca-fsh k s) #x200 0 #x200 1 1)))
                     ((bytes= (+ p #x200) "NCA0")
                      (say-on 0 "dump: ") (say-nca k) (say 0 " is an NCA0 (a prototype's): not read")
                      (setq r fmt-e-unsupported))
                     (t (say-on 0 "dump: ") (say-nca k)
                        (say 0 "'s header does not decrypt to NCA3 or NCA2 with header_key: the key is not the console's")
                        (setq r fmt-e-decrypt)))))
         (guest-zero key 32)
         (setq *stage-top* top)
         r)))))

;;; ---- its key ----------------------------------------------------------------------------------

(defun nca-any-encrypted-p (k)
  "T when any present section of slot K's NCA is encrypted (crypt /= 1)"
  (declare (type u32 k))
  (let ((enc nil))
    (dotimes (s 4 enc)
      (when (and (nca-sec-present k s) (/= (nca-sec-crypt k s) 1))
        (setq enc t)))))

(defun nca-key-setup (k)
  "slot K's sections' key into *NCA-KEY*: the key area's third key, or the title key of its rights ID -> FMT-OK,
   else FMT-E-NOKEY or FMT-E-UNSUPPORTED (said)"
  (declare (type u32 k))
  ;; UNVERIFIED: derived from ScarletNX snx_hac.c (plain_keys) — no key needed when all sections are unencrypted
  (if (or (= (aref *nca-plain* k) 1) (not (nca-any-encrypted-p k)))
      fmt-ok
      (let* ((top *stage-top*) (w (stage-alloc 32)) (h (aref *nca-hdr* k)) (gen (nca-gen k))
             (kind (mem-read 8 (+ h #x207))) (r fmt-ok))
        (declare (type u32 top w h gen kind) (type (signed-byte 32) r))
        (cond
          ((> gen #x1F)
           (say-on 0 "dump: ") (say-nca k) (say 0 " is of master key generation " (udec gen) ": past the keys' 1Fh")
           (setq r fmt-e-unsupported))
          ((nca-rights-p k)
           (when (= (title-key-get (+ h #x230) gen w) 0) (setq r fmt-e-nokey)))
          ((> kind 2)
           (say-on 0 "dump: ") (say-nca k) (say 0 "'s key area is of key " (udec kind) ": not 0, 1 or 2")
           (setq r fmt-e-unsupported))
          ((= (key-get (+ key-area kind) gen (+ w 16)) 0) (setq r fmt-e-nokey))
          (t (key-dec (+ w 16) (+ h #x320) w 16)))
        (when (= r fmt-ok)
          (dotimes (i 16) (setf (aref *nca-key* (+ (* 16 k) i)) (mem-read 8 (+ w i))))
          (setf (aref *nca-keyed* k) 1))
        (guest-zero w 32)
        (setq *stage-top* top)
        r)))

(defun nca-key-copy (from to)
  "slot FROM's NCA, header and key, into slot TO"
  (declare (type u32 from to))
  (guest-move (aref *nca-hdr* to) (aref *nca-hdr* from) nca-header-bytes)
  (setf (aref *nca-h* to) (aref *nca-h* from) (aref *nca-at* to) (aref *nca-at* from)
        (aref *nca-size* to) (aref *nca-size* from) (aref *nca-name* to) (aref *nca-name* from)
        (aref *nca-name-len* to) (aref *nca-name-len* from) (aref *nca-plain* to) (aref *nca-plain* from)
        (aref *nca-keyed* to) (aref *nca-keyed* from))
  (dotimes (i 16) (setf (aref *nca-key* (+ (* 16 to) i)) (aref *nca-key* (+ (* 16 from) i))))
  nil)

;;; ---- its sections ------------------------------------------------------------------------------

(defun nca-ctr-read (k sec off ea n ex gen)
  "N bytes at OFF of slot K's section SEC to EA, decrypted with the section's AES-CTR key; EX 1: GEN takes the
   place of the generation, the counter's bytes 4 to 7 (an update's run, AES-CTR-EX: dump.lisp) -> 0, or -1 (said)"
  (declare (type u32 k sec ea n ex gen) (type u64 off))
  (let* ((top *stage-top*) (tmp (stage-alloc (+ nca-chunk 16))) (iv (stage-alloc 16))
         (fsh (nca-fsh k sec)) (start (nca-sec-start k sec)) (done 0) (r 0))
    (declare (type u32 top tmp iv fsh done) (type u64 start) (type (signed-byte 32) r))
    (aes-set-key-table *nca-key* (* 16 k) 128)
    (loop while (and (< done n) (= r 0)) do
      (let* ((cur (+ off done)) (a (logand cur (lognot 15))) (pre (wrap 32 (- cur a)))
             (m (min (- n done) (- nca-chunk pre))))
        (declare (type u64 cur a) (type u32 pre m))
        (if (/= (nca-file-read (aref *nca-h* k) (+ (aref *nca-at* k) start a) tmp (+ pre m)) 0)
            (setq r -1)
            (if (= (aref *nca-plain* k) 1)
                (guest-move (+ ea done) (+ tmp pre) m)
                (let ((blk (ash (+ start a) -4)))
                  (declare (type u64 blk))
                  (dotimes (i 8) (mem-write 8 (+ iv i) (mem-read 8 (+ fsh #x147 (- i)))))
                  (when (= ex 1) (dotimes (i 4) (mem-write 8 (+ iv 4 i) (ldb (byte 8 (- 24 (* 8 i))) gen))))
                  (dotimes (i 8) (mem-write 8 (+ iv 8 i) (ldb (byte 8 (- 56 (* 8 i))) blk)))
                  (aes-set-iv iv)
                  (aes-ctr tmp (+ pre m))
                  (guest-move (+ ea done) (+ tmp pre) m))))
        (setq done (+ done m))))
    (guest-zero tmp (+ nca-chunk 16))
    (setq *stage-top* top)
    r))

(defun nca-read (k sec off ea n)
  "N bytes at OFF of slot K's section SEC to EA, decrypted -> 0, or -1 (said): a section of no encryption or
   AES-CTR; an update's (AES-CTR-EX) only through dump.lisp"
  (declare (type u32 k sec ea n) (type u64 off))
  (let ((c (nca-sec-crypt k sec)))
    (declare (type u32 c))
    (cond ((> (+ off n) (- (nca-sec-end k sec) (nca-sec-start k sec)))
           (say-on 0 "dump: ") (say-nca k)
           (say 0 ": a read of " (udec n) " bytes at " (hex off 10) " of section " (udec sec) " passes its end")
           -1)
          ((or (= (aref *nca-plain* k) 1) (= c 1))
           (if (= (aref *nca-plain* k) 1)
               (nca-ctr-read k sec off ea n 0 0)
               (nca-file-read (aref *nca-h* k) (+ (aref *nca-at* k) (nca-sec-start k sec) off) ea n)))
          ((and (= c 3) (= (aref *nca-keyed* k) 1)) (nca-ctr-read k sec off ea n 0 0))
          (t (say-on 0 "dump: ") (say-nca k)
             (cond ((= c 2) (say 0 ": section " (udec sec) " is AES-XTS: not read"))
                   ((= c 4) (say 0 ": section " (udec sec) " is an update's (AES-CTR-EX): it is read over its base"))
                   ((= c 3) (say 0 ": section " (udec sec) " has no key"))
                   (t (say 0 ": section " (udec sec) " is of encryption " (udec c) ": not read")))
             -1))))

(defun nca-check-section (k sec)
  "-> 0 when slot K's section SEC is one this reads (not sparse, not compressed), else -1 (said)"
  (declare (type u32 k sec))
  (let ((fsh (nca-fsh k sec)))
    (declare (type u32 fsh))
    (cond ((/= (at16 fsh #x170) 0)
           (say-on 0 "dump: ") (say-nca k) (say 0 ": section " (udec sec) " is sparse: not read yet")
           -1)
          ((and (/= (at64 fsh #x178) 0) (/= (at64 fsh #x180) 0))
           (say-on 0 "dump: ") (say-nca k) (say 0 ": section " (udec sec) " is compressed (an NCZ's): not read yet")
           -1)
          (t 0))))
