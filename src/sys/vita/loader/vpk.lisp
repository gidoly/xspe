;;;; vpk.lisp - a VPK installed into ux0:app/<title ID>, as the console's installers do, before the game loads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A VPK is a zip of a game's folder as app0: shows it (eboot.bin,
;;;; sce_sys/param.sfo, the game's files), its members stored or deflated
;;;; [SCARLETNX src/vita/loader/vpk.h]. The console runs none: an installer
;;;; unpacks it into ux0:app/<title ID>, the TITLE_ID of its param.sfo (four
;;;; capital letters and five digits). (vpk-install path len out) does that in
;;;; the platform's file system, FS-ROOT/vita/ux0/app/<title ID> (hle/io.lisp's
;;;; ux0:), and the game then loads from there (*GAME-FS*, gamefs.lisp).
;;;;
;;;; Every member is checked before one is written: a name that leaves the
;;;; folder (empty, absolute, a ".." part, a ":" or a "\"), an encrypted
;;;; member, a method other than stored or deflated, zip64's sizes, and a
;;;; stored member whose two sizes differ are refused, said with the member's
;;;; name and the value. A member whose data does not inflate to its size or
;;;; fails its CRC-32 stops the install there, the members before it written.
;;;; A member whose file there has its size and its CRC-32 already is not
;;;; written again, so a VPK installed again writes nothing; a file there that
;;;; the VPK does not carry stays. Each member (stored or deflated) is streamed
;;;; through the staging area a piece at a time (up to 2 MiB, as Horizon's
;;;; fs-chunk), its CRC-32 carried along, into a sibling temp file (".new",
;;;; disambiguated if that path already exists) that replaces the destination
;;;; only once its size and CRC-32 match; on any error the partial temp file
;;;; is removed. The existing file's CRC-32 is checked in pieces
;;;; too, so members larger than the staging area (512 MiB) install and verify.
;;;;
;;;; The zip's records [APPNOTE 4.3.7, 4.3.12, 4.3.16]: the end of central
;;;; directory record (50 4B 05 06, 22 bytes and a comment of up to 65535)
;;;; ends the file: its entry count at 10, the central directory's size at 12
;;;; and its offset at 16. A central directory header (50 4B 01 02, 46 bytes,
;;;; then the name, the extra field and the comment): the flags at 8 (bit 0
;;;; encrypted [APPNOTE 4.4.4]), the method at 10 (0 stored, 8 deflated
;;;; [APPNOTE 4.4.5]), the CRC-32 at 16 [APPNOTE 4.4.7], the compressed size at
;;;; 20, the size at 24, the three lengths at 28, 30 and 32, the local header's
;;;; offset at 42. A local header (50 4B 03 04, 30 bytes): the name's and the
;;;; extra field's lengths at 26 and 28, the data after them. FFFFFFFFh in a
;;;; size or an offset, FFFFh in the count, are zip64's [APPNOTE 4.4.8, 4.4.16,
;;;; 4.4.22].

(in-package :sys.vita)

(defconstant +zip-end+ #x06054B50)
(defconstant +zip-entry+ #x02014B50)
(defconstant +zip-local+ #x04034B50)
(defconstant +vpk-chunk+ #x200000)      ; a read/write piece through the staging area (2 MiB, as Horizon's fs-chunk)
(defconstant +vpk-window+ 32768)        ; DEFLATE's 32 KiB sliding window
(defconstant +vpk-in-min+ 1024)         ; minimum compressed input buffer for streaming inflate
(defconstant +vpk-in-max+ #x40000)      ; compressed input buffer when staging allows (256 KiB)
(defconstant +vpk-out-min+ (+ +vpk-window+ 1024)) ; minimum output buffer: 32 KiB window + 1 KiB chunk

(declaim (type u32 *vpk-written* *vpk-same*)
         (type (signed-byte 32) *vpk-err*))
(defparameter *vpk-written* 0)
(defparameter *vpk-same* 0)
(defparameter *vpk-err* fmt-ok)

(defun vpk-stage-free ()
  "bytes free in the staging area, rounded down to 64"
  (let ((end (+ (the u64 stage-base) stage-size)))
    (declare (type u64 end))
    (if (<= end *stage-top*) 0 (logand (wrap 32 (- end *stage-top*)) #xFFFFFFC0))))

(defun vpk-read (h off n)
  "N bytes of the host file H at OFF into the staging area -> their address, 0 when they can't be read (*VPK-ERR* set)"
  (declare (type u32 h n) (type u64 off))
  (setq *vpk-err* fmt-ok)
  (let ((buf (stage-alloc (max n 1))))
    (declare (type u32 buf))
    (cond ((= buf 0) (setq *vpk-err* fmt-e-space) 0)
          ((/= (host-file-read h off buf n) n) (setq *vpk-err* fmt-e-io) 0)
          (t buf))))

(defun vpk-end (h size)
  "the end of central directory record of the zip H (SIZE bytes), its comment reaching the file's end -> its address
   in the staging area, 0 when there is none (*VPK-ERR* set)"
  (declare (type u32 h) (type u64 size))
  (setq *vpk-err* fmt-ok)
  (let ((free (vpk-stage-free)))
    (declare (type u32 free))
    (cond ((< size 22) (setq *vpk-err* fmt-e-format) 0)
          ((< free 64) (setq *vpk-err* fmt-e-space) 0)
          (t
           (let* ((n (wrap 32 (min size (min (+ 22 65535) free))))
                  (buf (vpk-read h (- size n) n))
                  (at 0))
             (declare (type u32 n buf at))
             (when (/= buf 0)
               (dotimes (k (- n 21))
                 (let ((i (- n 22 k)))
                   (when (and (= at 0) (= (mem-read 32 (+ buf i) :le) +zip-end+)
                              (= (+ i 22 (mem-read 16 (+ buf i 20) :le)) n))
                     (setq at (+ buf i)))))
               (when (= at 0) (setq *vpk-err* fmt-e-format)))
             at)))))

(defmacro ze16 (e o) `(mem-read 16 (+ ,e ,o) :le))
(defmacro ze32 (e o) `(mem-read 32 (+ ,e ,o) :le))
(defun vpk-entry-next (e) (declare (type u32 e)) (+ e 46 (ze16 e 28) (ze16 e 30) (ze16 e 32)))

(defun vpk-name-ok (name n)
  "1 when the member name at NAME (N bytes) stays in the game's folder: not empty nor absolute, no \"..\" part, no
   \":\" or \"\\\" or NUL"
  (declare (type u32 name n))
  (let ((ok (if (or (= n 0) (= (mem-read 8 name) 47)) 0 1)) (start 0))
    (declare (type u32 ok start))
    (dotimes (i (+ n 1))
      (let ((c (if (= i n) 47 (mem-read 8 (+ name i)))))
        (when (or (= c 58) (= c 92) (= c 0)) (setq ok 0))
        (when (= c 47)
          (when (and (= (- i start) 2) (= (mem-read 8 (+ name start)) 46) (= (mem-read 8 (+ name start 1)) 46))
            (setq ok 0))
          (setq start (+ i 1)))))
    ok))

(defun vpk-check (path len dir end count)
  "the COUNT central directory entries from DIR to END taken: names, flags, methods and sizes -> 1, or 0 with the
   first refusal said"
  (declare (type u32 path len dir end count))
  (let ((e dir) (ok 1))
    (declare (type u32 e ok))
    (dotimes (i count)
      (when (= ok 1)
        (cond ((or (> (+ e 46) end) (/= (ze32 e 0) +zip-entry+) (> (vpk-entry-next e) end))
               (say 0 "vita: " (text path len) ": its central directory's entry " (udec i) " of " (udec count)
                    " is cut short or has no entry's signature: not a zip")
               (setq ok 0))
              (t
               (let ((name (+ e 46)) (n (ze16 e 28)) (method (ze16 e 10)))
                 (declare (type u32 name n method))
                 (cond ((= (logand (ze16 e 8) 1) 1)
                        (say 0 "vita: " (text path len) ": member " (text name n) " is encrypted, which an installer reads not")
                        (setq ok 0))
                       ((not (or (= method 0) (= method 8)))
                        (say 0 "vita: " (text path len) ": member " (text name n) " is stored with method " (udec method)
                             ": only 0 (stored) and 8 (deflated) are read")
                        (setq ok 0))
                       ((or (= (ze32 e 20) #xFFFFFFFF) (= (ze32 e 24) #xFFFFFFFF) (= (ze32 e 42) #xFFFFFFFF))
                        (say 0 "vita: " (text path len) ": member " (text name n) " has zip64's sizes, which are not read")
                        (setq ok 0))
                       ((= (vpk-name-ok name n) 0)
                        (say 0 "vita: " (text path len) ": member " (text name n)
                             " names a file outside the game's folder")
                        (setq ok 0))
                       ((and (= method 0) (/= (ze32 e 20) (ze32 e 24)))
                        (say 0 "vita: " (text path len) ": member " (text name n) " is stored with " (udec (ze32 e 20))
                             " bytes for a size of " (udec (ze32 e 24)))
                        (setq ok 0))
                       (t (setq e (vpk-entry-next e)))))))))
    ok))

(defun vpk-say-crc (path len name n got want)
  (declare (type u32 path len name n got want))
  (say 0 "vita: " (text path len) ": member " (text name n) "'s CRC-32 is " (hex got 8)
       ", its entry gives " (hex want 8))
  fmt-e-format)

(defun vpk-local-data-off (path len h e)
  "the host file offset of member E's payload after its local header -> >= 30, or 0 with why said and *VPK-ERR* set"
  (declare (type u32 path len h e))
  (let* ((top *stage-top*) (name (+ e 46)) (n (ze16 e 28)) (off (ze32 e 42))
         (local (vpk-read h off 30)) (data-off 0))
    (declare (type u32 top name n off local) (type u64 data-off))
    (cond ((= local 0)
           (if (= *vpk-err* fmt-e-space)
               (say 0 "vita: " (text path len) ": member " (text name n) "'s local header does not fit in the staging area ("
                    (udec (vpk-stage-free)) " bytes free)")
               (say 0 "vita: " (text path len) ": member " (text name n) "'s local header at " (udec off) " can't be read")))
          ((/= (ze32 local 0) +zip-local+)
           (setq *vpk-err* fmt-e-format)
           (say 0 "vita: " (text path len) ": member " (text name n) "'s local header at " (udec off)
                " can't be read or has no signature"))
          (t (setq data-off (+ (the u64 off) 30 (ze16 local 26) (ze16 local 28)))))
    (setq *stage-top* top)
    data-off))

(defun vpk-data (path len h e)
  "the bytes of a small member (param.sfo) whose central directory entry is E, from the VPK H, in the staging area ->
   their address (inflated, their CRC-32 checked), or 0 with why said and *VPK-ERR* set"
  (declare (type u32 path len h e))
  (let* ((name (+ e 46)) (n (ze16 e 28)) (csize (ze32 e 20)) (usize (ze32 e 24))
         (data-off (vpk-local-data-off path len h e)))
    (declare (type u32 name n csize usize) (type u64 data-off))
    (if (= data-off 0)
        0
        (let ((raw (vpk-read h data-off csize)))
          (declare (type u32 raw))
          (cond ((= raw 0)
                 (if (= *vpk-err* fmt-e-space)
                     (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec csize)
                          " bytes do not fit in the staging area (" (udec (vpk-stage-free)) " bytes free)")
                     (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec csize) " bytes can't be read"))
                 0)
                ((= (ze16 e 10) 0)
                 (let ((got (crc32 raw usize)))
                   (declare (type u32 got))
                   (if (= got (ze32 e 16))
                       raw
                       (progn (setq *vpk-err* (vpk-say-crc path len name n got (ze32 e 16))) 0))))
                (t
                 (let* ((out (stage-alloc (max usize 1)))
                        (r (if (= out 0) fmt-e-space (inflate raw csize out usize))))
                   (declare (type u32 out) (type (signed-byte 64) r))
                   (cond ((= out 0)
                          (setq *vpk-err* fmt-e-space)
                          (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec usize)
                               " inflated bytes do not fit in the staging area (" (udec (vpk-stage-free)) " bytes free)")
                          0)
                         ((= r fmt-e-space)
                          (setq *vpk-err* fmt-e-inflate)
                          (say 0 "vita: " (text path len) ": member " (text name n) " inflates to more than the "
                               (udec usize) " bytes its entry gives (" (udec csize) " compressed)")
                          0)
                         ((< r 0)
                          (setq *vpk-err* fmt-e-inflate)
                          (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec csize)
                               " bytes are no DEFLATE stream (inflate's error " (dec r) ")")
                          0)
                         ((/= r usize)
                          (setq *vpk-err* fmt-e-inflate)
                          (say 0 "vita: " (text path len) ": member " (text name n) " inflates to " (udec r)
                               " bytes, not the " (udec usize) " its entry gives (" (udec csize) " compressed)")
                          0)
                         (t
                          (let ((got (crc32 out usize)))
                            (declare (type u32 got))
                            (if (= got (ze32 e 16))
                                out
                                (progn (setq *vpk-err* (vpk-say-crc path len name n got (ze32 e 16))) 0))))))))))))

(defun vpk-same-p (dest dn size crc)
  "1 when the platform's file DEST (DN bytes) has SIZE bytes whose CRC-32 is CRC, checked in pieces through staging"
  (declare (type u32 dest dn size crc))
  (let ((top *stage-top*) (r 0))
    (declare (type u32 top r))
    (when (= (host-fs-stat dest dn) size)
      (if (= size 0)
          (when (= crc 0) (setq r 1))
          (let ((h (host-fs-open dest dn 0)))
            (when (>= h 0)
              (let* ((free (vpk-stage-free))
                     (chunk (min size (min +vpk-chunk+ free)))
                     (buf (if (> chunk 0) (stage-alloc chunk) 0))
                     (done 0) (got-crc 0) (ok 1))
                (declare (type u32 free chunk buf done got-crc ok))
                (when (/= buf 0)
                  (loop while (and (< done size) (= ok 1)) do
                    (let ((k (min chunk (- size done))))
                      (declare (type u32 k))
                      (if (/= (host-fs-read h buf k) k)
                          (setq ok 0)
                          (setq got-crc (crc32-update got-crc buf k) done (+ done k)))))
                  (when (and (= ok 1) (= got-crc crc)) (setq r 1))))
              (host-fs-close h)))))
    (setq *stage-top* top)
    r))

(defun vpk-stream-stored (path len h data-off usize want-crc name n f dest dn)
  "stream USIZE stored bytes from VPK H at DATA-OFF to host-fs file F, checking WANT-CRC -> FMT-OK or negative error"
  (declare (type u32 path len h usize want-crc name n dest dn) (type u64 data-off) (type s32 f))
  (let ((top *stage-top*) (r fmt-ok))
    (declare (type u32 top) (type (signed-byte 32) r))
    (if (= usize 0)
        (when (/= want-crc 0) (setq r (vpk-say-crc path len name n 0 want-crc)))
        (let* ((free (vpk-stage-free))
               (chunk (min usize (min +vpk-chunk+ free)))
               (buf (if (> chunk 0) (stage-alloc chunk) 0))
               (done 0) (crc 0))
          (declare (type u32 free chunk buf done crc))
          (if (= buf 0)
              (progn
                (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec usize)
                     " bytes need buffer space in the staging area (" (udec free) " bytes free)")
                (setq r fmt-e-space))
              (progn
                (loop while (and (< done usize) (= r fmt-ok)) do
                  (let ((k (min chunk (- usize done))))
                    (declare (type u32 k))
                    (if (/= (host-file-read h (+ data-off done) buf k) k)
                        (progn
                          (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec usize)
                               " bytes can't be read")
                          (setq r fmt-e-io))
                        (let ((w (host-fs-write f buf k)))
                          (declare (type (signed-byte 64) w))
                          (if (/= w k)
                              (progn
                                (say 0 "vita: " (text path len) ": member " (text name n) ": " (dec w) " of "
                                     (udec k) " bytes written to " (text dest dn))
                                (setq r fmt-e-io))
                              (setq crc (crc32-update crc buf k) done (+ done k)))))))
                (when (and (= r fmt-ok) (/= crc want-crc))
                  (setq r (vpk-say-crc path len name n crc want-crc)))))))
    (setq *stage-top* top)
    r))

(defun vpk-stream-deflated (path len h data-off csize usize want-crc name n f dest dn)
  "stream-inflate CSIZE compressed bytes from VPK H at DATA-OFF to host-fs file F (USIZE bytes, WANT-CRC) -> FMT-OK or error"
  (declare (type u32 path len h csize usize want-crc name n dest dn) (type u64 data-off) (type s32 f))
  (let* ((top *stage-top*) (free (vpk-stage-free)) (min-need (+ +vpk-in-min+ +vpk-out-min+)) (r fmt-ok))
    (declare (type u32 top free min-need) (type (signed-byte 32) r))
    (if (< free min-need)
        (progn
          (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec usize)
               " bytes need at least " (udec min-need) " bytes in the staging area (" (udec free) " bytes free)")
          (setq r fmt-e-space))
        (let* ((in-budget (min +vpk-in-max+ (max +vpk-in-min+ (logand (ash (- free +vpk-window+) -2) #xFFFFFFC0))))
               (in-cap (min in-budget (logand (- free +vpk-out-min+) #xFFFFFFC0)))
               (out-cap (min (+ +vpk-window+ +vpk-chunk+) (logand (- free in-cap) #xFFFFFFC0)))
               (in-buf (stage-alloc in-cap))
               (out-buf (if (= in-buf 0) 0 (stage-alloc out-cap)))
               (in-done 0) (out-done 0) (flushed 0) (crc 0) (eof 0))
          (declare (type u32 in-budget in-cap out-cap in-buf out-buf in-done out-done flushed crc) (type u8 eof))
          (if (or (= in-buf 0) (= out-buf 0))
              (progn
                (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec usize)
                     " bytes need buffer space in the staging area (" (udec free) " bytes free)")
                (setq r fmt-e-space))
              (progn
                (inflate-stream-init)
                (inflate-stream-in in-buf 0)
                (inflate-stream-out out-buf 0 out-cap)
                (loop
                  (let ((st (inflate-stream-pump eof)))
                    (declare (type (signed-byte 32) st))
                    (cond
                      ((= st inf-more)
                       (let* ((at (inflate-stream-in-at)) (rem (inflate-stream-in-rem))
                              (space (- in-cap rem)) (left (- csize in-done)) (want (min space left)))
                         (declare (type u32 at rem space left want))
                         (when (and (> rem 0) (/= at in-buf)) (guest-move in-buf at rem))
                         (when (> want 0)
                           (when (/= (host-file-read h (+ data-off in-done) (wrap 32 (+ in-buf rem)) want) want)
                             (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec csize)
                                  " compressed bytes can't be read")
                             (setq r fmt-e-io)
                             (return))
                           (setq in-done (+ in-done want) rem (+ rem want)))
                         (when (= in-done csize) (setq eof 1))
                         (inflate-stream-in in-buf rem)))
                      ((or (= st inf-flush) (= st inf-done))
                       (let* ((have (- (inflate-stream-out-at) out-buf)) (produce (- have flushed)))
                         (declare (type u32 have produce))
                         (when (> produce 0)
                           (when (> (+ (the u64 out-done) produce) usize)
                             (say 0 "vita: " (text path len) ": member " (text name n) " inflates to more than the "
                                  (udec usize) " bytes its entry gives (" (udec csize) " compressed)")
                             (setq r fmt-e-inflate)
                             (return))
                           (let ((w (host-fs-write f (wrap 32 (+ out-buf flushed)) produce)))
                             (declare (type (signed-byte 64) w))
                             (when (/= w produce)
                               (say 0 "vita: " (text path len) ": member " (text name n) ": " (dec w) " of "
                                    (udec produce) " bytes written to " (text dest dn))
                               (setq r fmt-e-io)
                               (return)))
                           (setq crc (crc32-update crc (wrap 32 (+ out-buf flushed)) produce)
                                 out-done (+ out-done produce)))
                         (if (= st inf-done)
                             (progn
                               (let ((consumed (- in-done (inflate-stream-in-rem))))
                                 (declare (type u32 consumed))
                                 (cond ((/= out-done usize)
                                        (say 0 "vita: " (text path len) ": member " (text name n) " inflates to " (udec out-done)
                                             " bytes, not the " (udec usize) " its entry gives (" (udec csize) " compressed)")
                                        (setq r fmt-e-inflate))
                                       ((/= consumed csize)
                                        (say 0 "vita: " (text path len) ": member " (text name n) " consumes " (udec consumed)
                                             " of its " (udec csize) " compressed bytes")
                                        (setq r fmt-e-inflate))
                                       ((/= crc want-crc)
                                        (setq r (vpk-say-crc path len name n crc want-crc)))))
                               (return))
                             (let ((keep (min have +vpk-window+)))
                               (declare (type u32 keep))
                               (when (> keep 0) (guest-move out-buf (wrap 32 (- (inflate-stream-out-at) keep)) keep))
                               (inflate-stream-out out-buf keep out-cap)
                               (setq flushed keep)))))
                      (t
                       (say 0 "vita: " (text path len) ": member " (text name n) "'s " (udec csize)
                            " bytes are no DEFLATE stream (inflate's error " (dec st) ")")
                       (setq r fmt-e-inflate)
                       (return)))))))))
    (setq *stage-top* top)
    r))

(defun vpk-path-exists-p (p n)
  "1 when a file or directory exists at host-fs path P (N bytes), 0 otherwise"
  (declare (type u32 p n))
  (let ((s (host-fs-stat p n)))
    (declare (type s64 s))
    (if (or (>= s 0) (= s +host-fs-isdir+)) 1 0)))

(defun vpk-pick-tmp (dest dn tmp)
  "write a non-existing sibling temp path for DEST (DN bytes) into TMP (DN+12 bytes) -> length, or 0 if exhausted"
  (declare (type u32 dest dn tmp))
  (guest-move tmp dest dn)
  (put-literal (+ tmp dn) ".new")
  (let ((base (+ dn 4)))
    (declare (type u32 base))
    (when (= (vpk-path-exists-p tmp base) 0)
      (return-from vpk-pick-tmp base))
    (mem-write 8 (+ tmp base) 46)
    (dotimes (i 1000)
      (let ((pos (+ base 1)))
        (declare (type u32 pos))
        (cond ((< i 10)
               (mem-write 8 (+ tmp pos) (+ 48 i))
               (setq pos (+ pos 1)))
              ((< i 100)
               (mem-write 8 (+ tmp pos) (+ 48 (truncate i 10)))
               (mem-write 8 (+ tmp pos 1) (+ 48 (mod i 10)))
               (setq pos (+ pos 2)))
              (t
               (mem-write 8 (+ tmp pos) (+ 48 (truncate i 100)))
               (mem-write 8 (+ tmp pos 1) (+ 48 (mod (truncate i 10) 10)))
               (mem-write 8 (+ tmp pos 2) (+ 48 (mod i 10)))
               (setq pos (+ pos 3))))
        (when (= (vpk-path-exists-p tmp pos) 0)
          (return-from vpk-pick-tmp pos))))
    0))

(defun vpk-member-write (path len h e folder fn)
  "the member of central directory entry E written below the platform's FOLDER (FN bytes) -> FMT-OK (0), or negative error"
  (declare (type u32 path len h e folder fn))
  (let* ((top *stage-top*) (name (+ e 46)) (n (ze16 e 28)) (dn (+ fn 1 n))
         (dest (stage-alloc (+ dn 2))) (tmp (if (= dest 0) 0 (stage-alloc (+ dn 12))))
         (r fmt-ok))
    (declare (type u32 top name n dn dest tmp) (type (signed-byte 32) r))
    (cond ((or (= dest 0) (= tmp 0))
           (say 0 "vita: " (text path len) ": member " (text name n) "'s path does not fit in the staging area ("
                (udec (vpk-stage-free)) " bytes free)")
           (setq r fmt-e-space))
          (t
           (guest-move dest folder fn)
           (mem-write 8 (+ dest fn) 47)
           (guest-move (+ dest fn 1) name n)
           (cond ((= (mem-read 8 (+ name n -1)) 47) (fs-mkdirs dest dn))
                 ((= (vpk-same-p dest dn (ze32 e 24) (ze32 e 16)) 1) (setq *vpk-same* (+ *vpk-same* 1)))
                 (t
                  (let ((data-off (vpk-local-data-off path len h e)))
                    (declare (type u64 data-off))
                    (if (= data-off 0)
                        (setq r *vpk-err*)
                        (progn
                          (fs-mkdirs dest dn)
                          (let ((tlen (vpk-pick-tmp dest dn tmp)))
                            (declare (type u32 tlen))
                            (if (= tlen 0)
                                (progn
                                  (say 0 "vita: " (text path len) ": member " (text name n) "'s temp file for "
                                       (text dest dn) " collides with existing files")
                                  (setq r fmt-e-io))
                                (let ((f (host-fs-open tmp tlen +host-fs-create+)))
                                  (declare (type s32 f))
                                  (if (< f 0)
                                      (progn
                                        (say 0 "vita: " (text path len) ": member " (text name n) "'s file " (text tmp tlen)
                                             " can't be made (error " (dec f) ")")
                                        (setq r fmt-e-io))
                                      (progn
                                        (setq r (if (= (ze16 e 10) 0)
                                                    (vpk-stream-stored path len h data-off (ze32 e 24) (ze32 e 16) name n f tmp tlen)
                                                    (vpk-stream-deflated path len h data-off (ze32 e 20) (ze32 e 24) (ze32 e 16) name n f tmp tlen)))
                                        (let ((closed (host-fs-close f)))
                                          (declare (type s32 closed))
                                          (when (and (= r fmt-ok) (/= closed 0))
                                            (say 0 "vita: " (text path len) ": member " (text name n) "'s file " (text tmp tlen)
                                                 " can't be closed (error " (dec closed) ")")
                                            (setq r fmt-e-io)))
                                        (if (= r fmt-ok)
                                            (if (= (host-fs-replace tmp tlen dest dn) 0)
                                                (setq *vpk-written* (+ *vpk-written* 1))
                                                (progn
                                                  (host-fs-unlink tmp tlen)
                                                  (say 0 "vita: " (text path len) ": member " (text name n) "'s file " (text dest dn)
                                                       " can't be moved into place")
                                                  (setq r fmt-e-io)))
                                            (host-fs-unlink tmp tlen))))))))))))))
    (setq *stage-top* top)
    r))

(defun title-id-p (at n)
  "1 when the N bytes at AT are a title ID: four capital letters and five digits"
  (declare (type u32 at n))
  (let ((ok (if (= n 9) 1 0)))
    (declare (type u32 ok))
    (dotimes (i (min n 9))
      (let ((c (mem-read 8 (+ at i))))
        (unless (if (< i 4) (<= 65 c 90) (<= 48 c 57)) (setq ok 0))))
    ok))

(defun vpk-install (path len out)
  "the VPK named by the LEN bytes at PATH installed into the platform's ux0:app/<title ID> -> the folder's path's
   length, the path at OUT (64 bytes), or a negative error said"
  (declare (type u32 path len out))
  (let ((h (host-file-open path len)) (r fmt-e-format))
    (declare (type (signed-byte 32) r))
    (if (< h 0)
        (progn (say 0 "vita: " (text path len) " can't be opened") fmt-e-io)
        (let* ((top *stage-top*) (size (wrap 64 (max 0 (host-file-size h)))) (end (vpk-end h size)))
          (declare (type u32 top end) (type u64 size))
          (if (= end 0)
              (progn
                (setq *stage-top* top)
                (if (= *vpk-err* fmt-e-space)
                    (progn
                      (say 0 "vita: " (text path len) "'s zip end record does not fit in the staging area ("
                           (udec (vpk-stage-free)) " bytes free)")
                      (setq r fmt-e-space))
                    (progn
                      (say 0 "vita: " (text path len) " has no zip's end record in its last " (udec (min size 65557))
                           " bytes: not a VPK")
                      (setq r (if (/= *vpk-err* fmt-ok) *vpk-err* fmt-e-format)))))
              (let ((count (ze16 end 10)) (dsize (ze32 end 12)) (doff (ze32 end 16)))
                (declare (type u32 count dsize doff))
                (setq *stage-top* top)
                (let ((dir (if (or (= count #xFFFF) (= doff #xFFFFFFFF)) 0 (vpk-read h doff dsize))))
                  (declare (type u32 dir))
                  (cond ((or (= count #xFFFF) (= doff #xFFFFFFFF))
                         (say 0 "vita: " (text path len) " is a zip64 archive, which is not read")
                         (setq r fmt-e-unsupported))
                        ((= dir 0)
                         (if (= *vpk-err* fmt-e-space)
                             (progn
                               (say 0 "vita: " (text path len) "'s central directory (" (udec dsize)
                                    " bytes) does not fit in the staging area (" (udec (vpk-stage-free)) " bytes free)")
                               (setq r fmt-e-space))
                             (progn
                               (say 0 "vita: " (text path len) "'s central directory (" (udec dsize) " bytes at " (udec doff)
                                    ") can't be read")
                               (setq r fmt-e-io))))
                        ((= (vpk-check path len dir (+ dir dsize) count) 1)
                         (setq r (vpk-install-checked path len h dir count out)))))
                (setq *stage-top* top)))
          (host-file-close h)
          r))))

(defun vpk-install-checked (path len h dir count out)
  "the checked entries' title ID from sce_sys/param.sfo, then each member written -> as VPK-INSTALL"
  (declare (type u32 path len h dir count out))
  (let ((e dir) (sfo 0) (r fmt-e-format))
    (declare (type u32 e sfo) (type (signed-byte 32) r))
    (dotimes (i count)
      (when (and (= sfo 0) (= (ze16 e 28) 17) (bytes= (+ e 46) "sce_sys/param.sfo")) (setq sfo e))
      (setq e (vpk-entry-next e)))
    (let* ((top *stage-top*) (data (if (= sfo 0) 0 (vpk-data path len h sfo))))
      (declare (type u32 top data))
      (cond ((= sfo 0) (say 0 "vita: " (text path len) " has no sce_sys/param.sfo: no title ID names its folder"))
            ((= data 0) (setq r (if (/= *vpk-err* fmt-ok) *vpk-err* fmt-e-format)))
            ((= (sfo-title-at data (ze32 sfo 24)) 0)
             (say 0 "vita: " (text path len) "'s sce_sys/param.sfo has no TITLE_ID"))
            ((= (title-id-p +game-title+ *game-title-len*) 0)
             (say 0 "vita: " (text path len) "'s TITLE_ID is \"" (text +game-title+ *game-title-len*)
                  "\": not four capital letters and five digits, so it names no folder of ux0:app"))
            (t
             (setq *stage-top* top)
             (let ((fn (+ (put-literal out "/vita/ux0/app/") *game-title-len*)) (st fmt-ok))
               (declare (type u32 fn) (type (signed-byte 32) st))
               (guest-move (+ out 14) +game-title+ *game-title-len*)
               (setq *vpk-written* 0 *vpk-same* 0 e dir)
               (dotimes (i count)
                 (when (= st fmt-ok)
                   (setq st (vpk-member-write path len h e out fn) e (vpk-entry-next e))))
               (if (= st fmt-ok)
                   (progn
                     (say 1 "vita: " (text path len) " installed into ux0:app/" (text +game-title+ *game-title-len*) ": "
                          (udec count) " members, " (udec *vpk-written*) " files written, " (udec *vpk-same*)
                          " there already as the VPK has them")
                     (setq r fn))
                   (setq r st)))))
      (setq *stage-top* top)
      r)))

(defun vpk-p (path len)
  "1 when the host file named by the LEN bytes at PATH begins as a zip does, with a local header (a VPK), 0 for
   anything else (a folder)"
  (declare (type u32 path len))
  (let ((h (host-file-open path len)) (r 0))
    (declare (type u32 r))
    (when (>= h 0)
      (let ((top *stage-top*) (b (stage-alloc 4)))
        (declare (type u32 top b))
        (when (and (/= b 0) (= (host-file-read h 0 b 4) 4) (= (mem-read 32 b :le) +zip-local+)) (setq r 1))
        (setq *stage-top* top))
      (host-file-close h))
    r))
