;;;; edat.lisp - NPDRM data files (EDATA, SDATA) read decrypted, block by block, as LV2 opens them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The format and the keys as RPCS3's Crypto/unedat.cpp, unedat.h and key_vault.h have them
;;;; ([RPCS3], facts only). A file begins with the NPD header (0x80 bytes: magic, version,
;;;; licence, type, content id, digest, title hash, dev hash, times) and the EDAT header (flags,
;;;; block size, plain size); its blocks follow from 0x100. The key that decrypts them:
;;;;   SDATA (flag #x01000000)  the dev hash xor SDAT_KEY
;;;;   licence 3                a klicensee the game gave sceNpDrmIsAvailable (lv2 fs.lisp)
;;;;   licence 1 or 2           the RIF key of the content's .rap (RAP-TO-KLICENSEE, self.lisp)
;;;; Block I: its block key (the dev hash's first 12 bytes, or zeros for version 0 and 1, then I
;;;; big-endian) encrypted with that key gives the data key, encrypted again (flag #x10) the hash
;;;; key; with flag 8 both are first decrypted with EDAT_KEY (EDAT_KEY_1 for version 4, IV 0).
;;;; The data is AES-128-CBC with the digest as IV (zeros for version 0 and 1), or plain with
;;;; flag 2; its hash, over the encrypted bytes, is AES-CMAC (no flag #x10), HMAC-SHA1 with a
;;;; 16-byte key (flag #x10) or with a 20-byte key and 20 bytes compared (flags #x10 and #x20).
;;;; With flag #x20 each block's 0x20 bytes of metadata come just before it (the hash, its first
;;;; 16 bytes xored with the next 16); without, the 16-byte hashes of all blocks come first.
;;;; Compressed files (flag 1) are refused, said: their metadata and decompression are not here.
;;;; A wrong key shows as a hash that differs, said with the block.

(in-package :sys.ps3.loader)

(defconstant edat-flag-compressed #x1)
(defconstant edat-flag-plain #x2)
(defconstant edat-flag-encrypted-key #x8)
(defconstant edat-flag-hash-twice #x10)
(defconstant edat-flag-meta-inline #x20)
(defconstant edat-flag-sdat #x01000000)
(defconstant edat-flag-debug #x80000000)
(defconstant edat-scratch-size #x40000)
(defconstant edat-npd-digest #x40)        ; the NPD header's digest (the IV), then its title and dev hashes
(defconstant edat-npd-dev-hash #x60)

(declaim (type (simple-array (unsigned-byte 8) (16)) *edat-key-0* *edat-key-1* *sdat-key*))
(defparameter *edat-key-0* (octet-array "BE959CA8308DEFA2E5E180C63712A9AE"))
(defparameter *edat-key-1* (octet-array "4CA9C14B01C95309969BEC68AA0BC081"))
(defparameter *sdat-key* (octet-array "0D655EF8E674A98AB8505CFA7D012933"))

;; per descriptor slot (lv2 fs.lisp's): the header fields a block needs, the file's key
(declaim (type (simple-array (unsigned-byte 32) (64)) *edat-flags* *edat-bs* *edat-version*)
         (type (simple-array (unsigned-byte 64) (64)) *edat-plain*)
         (type (simple-array (signed-byte 32) (64)) *edat-host*)
         (type (simple-array (unsigned-byte 8) (1024)) *edat-key* *edat-iv*)
         (type (simple-array (unsigned-byte 8) (768)) *edat-dev*)
         (type (simple-array (unsigned-byte 8) (20)) *edat-mac-key* *edat-mac* *edat-want*))
(defparameter *edat-flags* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *edat-bs* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *edat-version* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *edat-plain* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *edat-host* (make-array 64 :element-type '(signed-byte 32) :initial-element -1))
(defparameter *edat-key* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))   ; 16 a slot
(defparameter *edat-iv* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *edat-dev* (make-array 768 :element-type '(unsigned-byte 8) :initial-element 0))    ; 12 a slot
(defparameter *edat-mac-key* (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *edat-mac* (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *edat-want* (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0))
;; *EDAT-SCRATCH* (lv2 fs.lisp, so a reset forgets it): the header, 16-byte work areas, the block

(defun edat-area ()
  "the scratch: 0x100 bytes of work, then a block -> its address, 0 when there is no room (said)"
  (when (= *edat-scratch* 0)
    (setq *edat-scratch* (hle-alloc edat-scratch-size 16))
    (when (= *edat-scratch* 0)
      (say 0 "edat: no room in the HLE's memory for the " (udec edat-scratch-size) " bytes a block is read into")))
  *edat-scratch*)

(defun edat-host-read (h off ea n)
  "N bytes at OFF of host file H to EA -> T when all came"
  (declare (type (signed-byte 32) h) (type (unsigned-byte 64) off n) (type u32 ea))
  (and (= (host-fs-seek h off 0) off) (= (host-fs-read h ea n) n)))

(defun edat-total (slot)
  (declare (type u32 slot))
  (let ((bs (aref *edat-bs* slot)))
    (if (= bs 0) 0 (ceiling (aref *edat-plain* slot) bs))))

(defun edat-ecb (key-slot ea)
  "the 16 bytes at EA encrypted, in place, with slot KEY-SLOT's key"
  (declare (type u32 key-slot ea))
  (dotimes (i 16) (setf (aref *edat-mac-key* i) (aref *edat-key* (+ (* 16 key-slot) i))))
  (aes-set-key-table *edat-mac-key* 0 128)
  (aes-ecb-encrypt ea 16))

(defun edat-block (slot i)
  "block I of SLOT's file decrypted at the scratch + 0x100 -> its plain length, -1 when it cannot
   be read or its hash differs (said)"
  (declare (type u32 slot i))
  (let* ((s (edat-area)) (h (aref *edat-host* slot)) (flags (aref *edat-flags* slot))
         (bs (aref *edat-bs* slot)) (total (edat-total slot)) (v (aref *edat-version* slot))
         (data (+ s #x100)) (work (+ s #x40)) (hkey (+ s #x50))
         (len (if (and (= i (- total 1)) (/= (mod (aref *edat-plain* slot) bs) 0))
                  (mod (aref *edat-plain* slot) bs)
                  bs))
         (padded (* 16 (ceiling len 16)))
         (hash-mode (cond ((= (logand flags edat-flag-hash-twice) 0) 2)
                          ((= (logand flags edat-flag-meta-inline) 0) 4)
                          (t 1)))
         (doff 0))
    (declare (type (unsigned-byte 64) doff len padded))
    (when (= s 0) (return-from edat-block -1))
    ;; the block's hash and where its data is
    (if (/= (logand flags edat-flag-meta-inline) 0)
        (let ((m (+ #x100 (* i (+ #x20 bs)))))
          (unless (edat-host-read h m work #x20) (return-from edat-block -1))
          (dotimes (j 20)
            (setf (aref *edat-want* j) (if (< j 16) (logxor (mem-read 8 (+ work j)) (mem-read 8 (+ work j 16)))
                                           (mem-read 8 (+ work j)))))
          (setq doff (+ m #x20)))
        (progn
          (unless (edat-host-read h (+ #x100 (* i #x10)) work #x10) (return-from edat-block -1))
          (dotimes (j 20) (setf (aref *edat-want* j) (if (< j 16) (mem-read 8 (+ work j)) 0)))
          (setq doff (+ #x100 (* i bs) (* total #x10)))))
    (unless (edat-host-read h doff data padded) (return-from edat-block -1))
    (unless (= (logand flags edat-flag-debug) 0)
      (return-from edat-block len))
    ;; the data key at WORK, the hash key at HKEY
    (dotimes (j 12) (mem-write 8 (+ work j) (if (> v 1) (aref *edat-dev* (+ (* 12 slot) j)) 0)))
    (dotimes (j 4) (mem-write 8 (+ work 12 j) (ldb (byte 8 (* 8 (- 3 j))) i)))
    (edat-ecb slot work)
    (guest-copy hkey work 16)
    (unless (= (logand flags edat-flag-hash-twice) 0) (edat-ecb slot hkey))
    (unless (= (logand flags edat-flag-encrypted-key) 0)
      (if (= v 4) (aes-set-key-table *edat-key-1* 0 128) (aes-set-key-table *edat-key-0* 0 128))
      (aes-ecb-decrypt work 16)                       ; CBC of one block with IV 0
      (aes-ecb-decrypt hkey 16))
    ;; the hash, over the encrypted bytes
    (dotimes (j 20) (setf (aref *edat-mac-key* j) (if (< j 16) (mem-read 8 (+ hkey j)) 0)))
    (case hash-mode
      (2 (aes-cmac *edat-mac-key* data padded *edat-mac*))
      (4 (hmac-sha1 *edat-mac-key* 16 data padded *edat-mac*))
      (otherwise (hmac-sha1 *edat-mac-key* 20 data padded *edat-mac*)))
    (dotimes (j (if (= hash-mode 1) 20 16))
      (unless (= (aref *edat-mac* j) (aref *edat-want* j))
        (say 0 "edat: block " (udec i) " of a data file has a hash that differs: the key does not fit")
        (return-from edat-block -1)))
    (when (= (logand flags edat-flag-plain) 0)
      (aes-set-key work 128)
      (if (<= v 1)
          (aes-set-iv-zero)
          (aes-set-iv-table *edat-iv* (* 16 slot)))
      (aes-cbc-decrypt data padded))
    len))

(defun edat-key-from (slot ea)
  "the 16 bytes at EA as SLOT's key"
  (declare (type u32 slot ea))
  (dotimes (i 16) (setf (aref *edat-key* (+ (* 16 slot) i)) (mem-read 8 (+ ea i)))))

(defun edat-open (slot h sdata)
  (declare (type (unsigned-byte 32) slot sdata) (type (signed-byte 32) h) (ignorable sdata))
  (let ((s (edat-area)))
    (when (= s 0) (return-from edat-open -1))
    ;; a file shorter than the headers, or without "NPD\0", is read as it is, from its start
    (unless (and (edat-host-read h 0 s #x90) (= (guest-ref npd-header magic s) npd-magic))
      (host-fs-seek h 0 0)
      (return-from edat-open edat-not-npd))
    (let* ((version (guest-ref npd-header version s)) (license (guest-ref npd-header license s))
           (flags (mem-read 32 (+ s #x80))) (bs (mem-read 32 (+ s #x84))) (plain (mem-read 64 (+ s #x88)))
           (cid (+ s (guest-offset npd-header content-id))))
      (setf (aref *edat-host* slot) h (aref *edat-flags* slot) flags (aref *edat-bs* slot) bs
            (aref *edat-version* slot) version (aref *edat-plain* slot) plain)
      (dotimes (i 16) (setf (aref *edat-iv* (+ (* 16 slot) i)) (mem-read 8 (+ s edat-npd-digest i))))
      (dotimes (i 12) (setf (aref *edat-dev* (+ (* 12 slot) i)) (mem-read 8 (+ s edat-npd-dev-hash i))))
      (cond ((/= (logand flags edat-flag-compressed) 0)
             (say 0 "edat: " (text cid 36) " is compressed (flags " (hex flags 8)
                  "): compressed data files are not read yet; the open fails")
             (return-from edat-open -1))
            ((or (= bs 0) (> bs (- edat-scratch-size #x100)))
             (say 0 "edat: " (text cid 36) " has blocks of " (udec bs) " bytes; at most "
                  (udec (- edat-scratch-size #x100)) " are read here; the open fails")
             (return-from edat-open -1)))
      ;; the key: SDATA's from its header, licence 3's from the game, the others' from the .rap
      (cond ((/= (logand flags edat-flag-sdat) 0)
             (dotimes (i 16)
               (setf (aref *edat-key* (+ (* 16 slot) i))
                     (logxor (mem-read 8 (+ s edat-npd-dev-hash i)) (aref *sdat-key* i))))
             (when (and (> plain 0) (< (edat-block slot 0) 0)) (return-from edat-open -1)))
            ((= (logand license 3) 3)
             (let ((n (min *np-klic-count* 16)) (found 0))
               (dotimes (k n)
                 (when (= found 0)
                   (let ((at (* 16 (mod (- *np-klic-count* k 1) 16))))
                     (dotimes (i 16) (setf (aref *edat-key* (+ (* 16 slot) i)) (aref *np-klic* (+ at i))))
                     (when (or (= plain 0) (>= (edat-block slot 0) 0)) (setq found 1)))))
               (when (= found 0)
                 (say 0 "edat: none of the " (udec n) " klicensees the game gave sceNpDrmIsAvailable decrypts "
                      (text cid 36) "; the open fails")
                 (return-from edat-open -1))))
            (t
             (let ((klic (+ s #x40)) (kind (host-npdrm-license cid (+ s #x40))))
               (unless (= kind 1)
                 (say 0 "edat: no .rap licence for " (text cid 36) " (licence " (udec license)
                      "); the open fails")
                 (return-from edat-open -1))
               (rap-to-klicensee klic)
               (edat-key-from slot klic)
               (guest-zero klic 16)     ; the user's licence: a state holds the stage
               (when (and (> plain 0) (< (edat-block slot 0) 0)) (return-from edat-open -1)))))
      plain)))

(defun edat-read (slot pos n ea)
  (declare (type (unsigned-byte 32) slot ea) (type (unsigned-byte 64) pos n))
  (let ((done 0) (bs (aref *edat-bs* slot)))
    (declare (type (unsigned-byte 64) done))
    (loop while (< done n) do
      (let* ((at (+ pos done)) (b (floor at bs)) (skip (mod at bs)) (len (edat-block slot b)))
        (when (< len 0) (return-from edat-read -1))
        (let ((k (min (- n done) (- len skip))))
          (when (<= k 0) (return))
          (guest-copy (+ ea done) (+ *edat-scratch* #x100 skip) k)
          (setq done (+ done k)))))
    done))
