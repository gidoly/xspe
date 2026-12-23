;;;; self.lisp - SCE/SELF containers: headers, metadata and section decryption, the plain ELF.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A SELF wraps an ELF: the SCE header, an extended header pointing at the
;;;; program identification header, the ELF header and program headers (in
;;;; the clear), one segment extension header per program header and the
;;;; supplemental headers (control flags, digests, the NPDRM header); then
;;;; the metadata, and the segments, encrypted and often zlib compressed.
;;;;
;;;; The metadata info (a 128-bit key and IV) is AES-256-CBC encrypted with
;;;; the ERK/RIV of the program type and key revision (keys.lisp), under an
;;;; extra AES-128-CBC layer keyed by the klicensee for NPDRM content. That
;;;; key and IV decrypt (AES-128-CTR) the metadata header, the section
;;;; headers and the data keys; each section is then AES-128-CTR with its
;;;; own key and IV from that table. A debug ("fake") SELF, revision bit
;;;; 0x8000, carries everything in the clear.
;;;;
;;;; (self-to-elf src size) decrypts the SELF image of SIZE bytes at guest
;;;; SRC in place and writes the plain ELF into a fresh staging block: it
;;;; returns the ELF's size and leaves its address in *SELF-ELF*, or returns
;;;; a negative LDR-E- code.
;;;; Facts (layouts, magic numbers, the key rules) follow RPCS3's
;;;; Crypto/unself.h and unself.cpp; no code is taken from it.

(in-package :sys.ps3.loader)

;;; ---- layouts ---------------------------------------------------------------------------

(define-guest-struct sce-header
  (magic u32) (version u32) (revision u16) (type u16) (meta u32) (hsize u64) (esize u64))

(define-guest-struct self-ext-header
  (version u64) (prog-id u64) (ehdr u64) (phdr u64) (shdr u64) (segext u64)
  (version-hdr u64) (supplemental u64) (supplemental-size u64) (pad u64))

(define-guest-struct self-prog-id
  (auth-id u64) (vendor-id u32) (type u32) (sce-version u64) (pad u64))

(define-guest-struct self-segext
  (offset u64) (size u64) (compression u32) (unknown u32) (encryption u64))

(define-guest-struct self-supplemental
  (type u32) (size u32) (next u64))

;; the NPDRM header, 0x10 bytes into a supplemental header of type 3
(define-guest-struct npd-header
  (magic u32) (version s32) (license s32) (type s32) (content-id u8 48))

(define-guest-struct meta-info
  (key u8 16) (key-pad u8 16) (iv u8 16) (iv-pad u8 16))

(define-guest-struct meta-header
  (sig-input-length u64) (unknown1 u32) (section-count u32) (key-count u32)
  (opt-header-size u32) (unknown2 u32) (unknown3 u32))

(define-guest-struct meta-section
  (offset u64) (size u64) (type u32) (program-idx u32) (hashed u32) (sha1-idx u32)
  (encrypted u32) (key-idx u32) (iv-idx u32) (compressed u32))

(defconstant sce-magic #x53434500)            ; "SCE\0"
(defconstant npd-magic #x4E504400)            ; "NPD\0"
(defconstant sce-type-self 1)
(defconstant self-revision-debug #x8000)
(defconstant meta-section-phdr 2)
(defconstant meta-encrypted 3)
(defconstant self-zlib 2)

(defconstant npd-license-network 1)
(defconstant npd-license-local 2)
(defconstant npd-license-free 3)

;;; ---- state of one conversion --------------------------------------------------------------

(declaim (type u32 *self-elf* *self-src* *self-size* *self-scratch*))
(defparameter *self-elf* 0)      ; the plain ELF written
(defparameter *self-src* 0)
(defparameter *self-size* 0)
(defparameter *self-scratch* 0)  ; 64 bytes for keys

;; the program header I of the SELF's (plain) program header table
(defun self-phdr (i)
  (declare (type u32 i))
  (+ *self-src* (guest-ref self-ext-header phdr (+ *self-src* #x20)) (* i (guest-sizeof elf64-phdr))))

(defun self-ehdr ()
  (+ *self-src* (guest-ref self-ext-header ehdr (+ *self-src* #x20))))

(defun self-elf-size ()
  "the size of the ELF the SELF holds: its headers and the file image of
   every segment"
  (let* ((eh (self-ehdr))
         (phnum (guest-ref elf64-ehdr phnum eh))
         (end (max (guest-sizeof elf64-ehdr)
                   (+ (guest-ref elf64-ehdr phoff eh) (* phnum (guest-sizeof elf64-phdr)))
                   (+ (guest-ref elf64-ehdr shoff eh)
                      (* (guest-ref elf64-ehdr shnum eh) elf64-shdr-size)))))
    (declare (type u64 end))
    (dotimes (i phnum)
      (let ((ph (self-phdr i)))
        (setq end (max end (+ (guest-ref elf64-phdr offset ph) (guest-ref elf64-phdr filesz ph))))))
    end))

(defun self-in-image (off n)
  "T when N bytes at offset OFF lie inside the SELF"
  (declare (type u64 off n))
  (<= (+ off n) *self-size*))

;;; ---- NPDRM ------------------------------------------------------------------------------------

;; the NPD header of the SELF's supplemental headers, or 0
(defun self-npd ()
  (let* ((ext (+ *self-src* #x20))
         (p (+ *self-src* (guest-ref self-ext-header supplemental ext)))
         (end (+ p (guest-ref self-ext-header supplemental-size ext)))
         (found 0))
    (declare (type u64 p end) (type u32 found))
    (loop while (and (= found 0) (< p end) (self-in-image (- p *self-src*) 16)) do
      (let ((size (guest-ref self-supplemental size p)))
        (when (and (= (guest-ref self-supplemental type p) 3)
                   (= (guest-ref npd-header magic (+ p 16)) npd-magic))
          (setq found (+ p 16)))
        (if (= size 0) (setq p end) (setq p (+ p size)))))
    found))

;; the first word of the SELF's supplemental control flags (type 1), or 0
(defun self-ctrl-flags ()
  (let* ((ext (+ *self-src* #x20))
         (p (+ *self-src* (guest-ref self-ext-header supplemental ext)))
         (end (+ p (guest-ref self-ext-header supplemental-size ext)))
         (flags 0))
    (declare (type u64 p end) (type u32 flags))
    (loop while (and (= flags 0) (< p end) (self-in-image (- p *self-src*) 20)) do
      (let ((size (guest-ref self-supplemental size p)))
        (when (and (= (guest-ref self-supplemental type p) 1) (>= size 20))
          (setq flags (mem-read 32 (+ p 16))))
        (if (= size 0) (setq p end) (setq p (+ p size)))))
    flags))

(defun rap-to-klicensee (ea)
  "turn the 16 bytes of a .rap license at EA into the klicensee, in place:
   AES-128 with the RAP key, then five rounds of the RAP mixing (a mask,
   a chained XOR and a subtraction with borrow, all in the RAP byte order)"
  (declare (type u32 ea))
  (aes-set-key-table *rap-key* 0 128)
  (aes-ecb-decrypt ea 16)
  (dotimes (round 5)
    (dotimes (i 16)
      (let ((p (aref *rap-pbox* i)))
        (mem-write 8 (+ ea p) (logxor (mem-read 8 (+ ea p)) (aref *rap-e1* p)))))
    (loop for i from 15 downto 1 do
      (let ((p (aref *rap-pbox* i)) (pp (aref *rap-pbox* (- i 1))))
        (mem-write 8 (+ ea p) (logxor (mem-read 8 (+ ea p)) (mem-read 8 (+ ea pp))))))
    (let ((borrow 0))
      (declare (type (unsigned-byte 1) borrow))
      (dotimes (i 16)
        (let* ((p (aref *rap-pbox* i))
               (d (- (mem-read 8 (+ ea p)) (aref *rap-e2* p) borrow)))
          (mem-write 8 (+ ea p) (wrap 8 d))
          (setq borrow (if (< d 0) 1 0)))))))

(defun self-npdrm-layer (npd info)
  "strip the NPDRM layer off the 0x40-byte metadata info at INFO -> 0 or an error"
  (declare (type u32 npd info))
  (let ((license (guest-ref npd-header license npd))
        (klic *self-scratch*))
    (cond ((or (= license npd-license-network) (= license npd-license-local))
           (let ((kind (host-npdrm-license (+ npd (guest-offset npd-header content-id)) klic)))
             (cond ((= kind 1) (rap-to-klicensee klic))
                   ((= kind 2) nil)
                   (t (say 1 "self: no license for "
                           (text (+ npd (guest-offset npd-header content-id)) 36))
                      (return-from self-npdrm-layer ldr-e-nokey)))))
          ((= license npd-license-free)
           (put-table klic *np-klic-free* 0 16))
          (t (return-from self-npdrm-layer ldr-e-format)))
    ;; the klicensee is itself encrypted with the NP klicensee key
    (aes-set-key-table *np-klic-key* 0 128)
    (aes-ecb-decrypt klic 16)
    (aes-set-key klic 128)
    (guest-zero klic 16)                ; the user's licence: a state holds the stage
    (aes-set-iv-zero)
    (aes-cbc-decrypt info 64)
    0))

;;; ---- sections ------------------------------------------------------------------------------------

(defun self-put-section (idx data n compressed)
  "write the N bytes of segment data at DATA (plain now) for program header
   IDX into the ELF -> 0 or an error"
  (declare (type u32 idx data) (type u64 n) (type u32 compressed))
  (let* ((ph (self-phdr idx))
         (out (+ *self-elf* (guest-ref elf64-phdr offset ph)))
         (filesz (guest-ref elf64-phdr filesz ph)))
    (if (= compressed self-zlib)
        (let ((r (zlib-inflate data n out filesz)))
          (cond ((= r ldr-e-space)
                 (say 0 "self: segment " (udec idx) ": its zlib stream of " (udec n)
                      " bytes inflates to more than its " (udec filesz) " bytes (p_filesz)")
                 r)
                ((< r 0)
                 (say 0 "self: segment " (udec idx) ": its zlib stream of " (udec n)
                      " bytes is corrupt (inflating into " (udec filesz) " bytes)")
                 r)
                (t (guest-zero (+ out r) (- filesz r)) 0)))
        (progn (guest-move out data (min n filesz)) 0))))

(defun self-decrypt-sections (headers)
  "decrypt and place every PHDR section listed by the plain metadata at HEADERS"
  (declare (type u32 headers))
  (let* ((count (guest-ref meta-header section-count headers))
         (nkeys (guest-ref meta-header key-count headers))
         (sections (+ headers (guest-sizeof meta-header)))
         (keys (+ sections (* count (guest-sizeof meta-section))))
         (phnum (guest-ref elf64-ehdr phnum (self-ehdr))))
    ;; a wrong key that slipped past the padding check gives absurd counts
    (when (or (> count 256) (> nkeys 1024)
              (> (+ keys (* 16 nkeys)) (+ *self-src* (guest-ref sce-header hsize *self-src*))))
      (say 1 "self: the metadata headers are garbage (wrong key?)")
      (return-from self-decrypt-sections ldr-e-decrypt))
    (dotimes (i count 0)
      (let* ((s (+ sections (* i (guest-sizeof meta-section))))
             (off (guest-ref meta-section offset s))
             (size (guest-ref meta-section size s))
             (idx (guest-ref meta-section program-idx s)))
        (when (= (guest-ref meta-section type s) meta-section-phdr)
          (unless (and (< idx phnum) (self-in-image off size))
            (return ldr-e-format))
          (when (= (guest-ref meta-section encrypted s) meta-encrypted)
            (let ((k (guest-ref meta-section key-idx s)) (v (guest-ref meta-section iv-idx s)))
              (unless (and (< k nkeys) (< v nkeys)) (return ldr-e-format))
              (aes-set-key (+ keys (* 16 k)) 128)
              (aes-set-iv (+ keys (* 16 v)))
              (aes-ctr (+ *self-src* off) size)))
          (let ((r (self-put-section idx (+ *self-src* off) size (guest-ref meta-section compressed s))))
            (when (< r 0) (return r))))))))

(defun self-debug-sections ()
  "place the segments of a debug SELF, which are in the clear"
  (let ((segext (+ *self-src* (guest-ref self-ext-header segext (+ *self-src* #x20))))
        (hsize (guest-ref sce-header hsize *self-src*)))
    (dotimes (i (guest-ref elf64-ehdr phnum (self-ehdr)) 0)
      (let* ((se (+ segext (* i (guest-sizeof self-segext))))
             (off (guest-ref self-segext offset se))
             (size (guest-ref self-segext size se)))
        (when (and (/= size 0) (>= off hsize))
          (unless (self-in-image off size) (return ldr-e-format))
          (let ((r (self-put-section i (+ *self-src* off) size (guest-ref self-segext compression se))))
            (when (< r 0) (return r))))))))

;;; ---- the whole -----------------------------------------------------------------------------------

(defun self-decrypt-metadata ()
  "decrypt the metadata in place -> the address of the metadata header, or
   a negative error"
  (let* ((revision (guest-ref sce-header revision *self-src*))
         (meta (+ (guest-ref sce-header meta *self-src*) (guest-sizeof sce-header)))
         (info (+ *self-src* meta))
         (headers (+ info (guest-sizeof meta-info)))
         (hsize (guest-ref sce-header hsize *self-src*))
         (prog-id (+ *self-src* (guest-ref self-ext-header prog-id (+ *self-src* #x20))))
         (type (guest-ref self-prog-id type prog-id))
         (key (self-key-find type revision))
         (npd (self-npd)))
    (declare (type u64 meta hsize))
    (when (or (> (+ meta (guest-sizeof meta-info) (guest-sizeof meta-header)) hsize)
              (> hsize *self-size*))
      (return-from self-decrypt-metadata ldr-e-format))
    (when (< key 0)
      (say 1 "self: no key for program type " (dec type) " revision " (hex revision 4))
      (return-from self-decrypt-metadata ldr-e-nokey))
    (when (/= npd 0)
      (let ((r (self-npdrm-layer npd info)))
        (when (< r 0) (return-from self-decrypt-metadata r))))
    (if (= type self-type-npdrm)
        (progn (aes-set-key-table *npdrm-erk* (* 32 key) 256)
               (aes-set-iv-table *npdrm-riv* (* 16 key)))
        (progn (aes-set-key-table *app-erk* (* 32 key) 256)
               (aes-set-iv-table *app-riv* (* 16 key))))
    (aes-cbc-decrypt info 64)
    (unless (and (= (mem-read 8 (+ info (guest-offset meta-info key-pad))) 0)
                 (= (mem-read 8 (+ info (guest-offset meta-info iv-pad))) 0))
      (say 1 "self: the metadata did not decrypt (wrong key or license)")
      (return-from self-decrypt-metadata ldr-e-decrypt))
    (aes-set-key (+ info (guest-offset meta-info key)) 128)
    (aes-set-iv (+ info (guest-offset meta-info iv)))
    (aes-ctr headers (- hsize (- headers *self-src*)))
    headers))

(defun self-to-elf (src size)
  "the SELF of SIZE bytes at SRC as a plain ELF -> its size (the ELF is at
   *SELF-ELF*), or a negative error; the SELF is decrypted in place"
  (declare (type u32 src size))
  (setq *self-src* src *self-size* size)
  (unless (and (>= size #x100)
               (= (guest-ref sce-header magic src) sce-magic)
               (= (guest-ref sce-header type src) sce-type-self))
    (return-from self-to-elf ldr-e-format))
  (let ((eh (self-ehdr)))
    (unless (and (self-in-image (- eh src) (guest-sizeof elf64-ehdr))
                 (= (mem-read 32 eh) elf-magic))
      (return-from self-to-elf ldr-e-format))
    (unless (= (mem-read 8 (+ eh 4)) 2)      ; ELFCLASS64 (PPU ELF32 is not used)
      (return-from self-to-elf ldr-e-unsupported))
    (let* ((elf-size (self-elf-size))
           (elf (stage-alloc elf-size))
           (debug (logtest (guest-ref sce-header revision src) self-revision-debug)))
      (setq *self-scratch* (stage-alloc 64))
      (when (or (= elf 0) (= *self-scratch* 0)) (return-from self-to-elf ldr-e-space))
      (setq *self-elf* elf)
      (let ((r (if debug
                   (self-debug-sections)
                   (let ((headers (self-decrypt-metadata)))
                     (if (< headers 0) headers (self-decrypt-sections headers))))))
        (when (< r 0) (return-from self-to-elf r)))
      ;; the headers last, so no segment data covers them
      (let ((phnum (guest-ref elf64-ehdr phnum eh)) (shnum (guest-ref elf64-ehdr shnum eh))
            (shdr (guest-ref self-ext-header shdr (+ src #x20))))
        (guest-move elf eh (guest-sizeof elf64-ehdr))
        (when (and (/= shdr 0) (/= shnum 0) (self-in-image shdr (* shnum elf64-shdr-size)))
          (guest-move (+ elf (guest-ref elf64-ehdr shoff eh)) (+ src shdr) (* shnum elf64-shdr-size)))
        (guest-move (+ elf (guest-ref elf64-ehdr phoff eh)) (self-phdr 0)
                    (* phnum (guest-sizeof elf64-phdr))))
      elf-size)))
