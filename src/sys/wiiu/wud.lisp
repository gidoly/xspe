;;;; wud.lisp - Wii U WUD / WUX0 compressed disc image parser, AES-128-CBC decryptor, and FST loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports raw .wud and sector-deduplicated WUX0 .wux disc images:
;;;;   - WUX0 32-byte little-endian header + 32-bit sector LUT index table -> physical sector lookup;
;;;;   - Disc partition table (TOC at logical 0x18000, magic 0xCCA6E67B) decrypted via AES-128-CBC;
;;;;   - User-supplied keys loaded via lib:keyfile-* (wiiu_common_key, wiiu_disc_key, wiiu_title_key;
;;;;     zero embedded keys); optional title-key decryption from SI partition title.tik;
;;;;   - Game partition FST ("FST\0") parsing (content entries, directory/file tree, string table);
;;;;   - Decrypted extraction of /code/*.rpx into the Cafe OS loader and /vol/content file reads.

(in-package :sys.wiiu)

(defconstant +wux0-magic+        #x30585557) ; "WUX0" little-endian u32
(defconstant +wud-toc-offset+    #x18000)    ; logical byte offset of disc partition table
(defconstant +wud-toc-magic+     #xCCA6E67B) ; big-endian TOC header magic
(defconstant +wud-fst-magic+     #x46535400) ; big-endian "FST\0"
(defconstant +wud-sector-unit+   #x8000)     ; 32 KiB partition LBA unit
(defconstant +wud-hash-block+    #x10000)    ; 64 KiB hashed cluster (0x400 hashes + 0xFC00 data)
(defconstant +wud-hash-hdr+      #x400)      ; 1 KiB hash header per hashed cluster
(defconstant +wud-hash-data+     #xFC00)     ; 63 KiB payload per hashed cluster
(defconstant +wud-keys-max+      65536)      ; max keys file size in bytes
(defconstant +wud-max-parts+     16)
(defconstant +wud-max-contents+  128)
(defconstant +wud-max-fst+       4096)
(defconstant +wud-max-strtab+    65536)
(defconstant +wud-fst-read-max+  131072)     ; 128 KiB FST staging window

(declaim (type u32 *wiiu-wud-active* *wiiu-wud-is-wux* *wiiu-wud-sector-size*
               *wiiu-wud-flags* *wiiu-wud-sector-count* *wiiu-wud-mem-base* *wiiu-wud-mem-size*
               *wiiu-wud-have-common-key* *wiiu-wud-have-disc-key* *wiiu-wud-have-title-key*
               *wiiu-wud-part-count* *wiiu-wud-fst-unit* *wiiu-wud-fst-ncont*
               *wiiu-wud-fst-entries* *wiiu-wud-fst-strtab-len*)
         (type s32 *wiiu-wud-fd*)
         (type u64 *wiiu-wud-file-size* *wiiu-wud-uncomp-size* *wiiu-wud-data-off*
               *wiiu-wud-gm-base* *wiiu-wud-si-base*)
         (type (simple-array (unsigned-byte 8) (16))
               *wiiu-wud-common-key* *wiiu-wud-disc-key* *wiiu-wud-title-key*)
         (type (simple-array (unsigned-byte 32) (16)) *wiiu-wud-part-lba*)
         (type (simple-array (unsigned-byte 8) (16)) *wiiu-wud-part-kind*)
         (type (simple-array (unsigned-byte 32) (128)) *wiiu-wud-cont-off* *wiiu-wud-cont-size*)
         (type (simple-array (unsigned-byte 8) (128)) *wiiu-wud-cont-flags*)
         (type (simple-array (unsigned-byte 8) (4096)) *wiiu-wud-fst-type*)
         (type (simple-array (unsigned-byte 32) (4096))
               *wiiu-wud-fst-name-off* *wiiu-wud-fst-off* *wiiu-wud-fst-size*)
         (type (simple-array (unsigned-byte 16) (4096)) *wiiu-wud-fst-flags* *wiiu-wud-fst-cidx*)
         (type (simple-array (unsigned-byte 8) (65536)) *wiiu-wud-fst-strtab*))

(defparameter *wiiu-wud-active* 0)          ; 0 = unmounted, 1 = host file, 2 = staged bytes
(defparameter *wiiu-wud-is-wux* 0)
(defparameter *wiiu-wud-fd* -1)
(defparameter *wiiu-wud-mem-base* 0)
(defparameter *wiiu-wud-mem-size* 0)
(defparameter *wiiu-wud-file-size* 0)
(defparameter *wiiu-wud-sector-size* +wud-sector-unit+)
(defparameter *wiiu-wud-uncomp-size* 0)
(defparameter *wiiu-wud-flags* 0)
(defparameter *wiiu-wud-sector-count* 0)
(defparameter *wiiu-wud-data-off* 0)

(defparameter *wiiu-wud-common-key* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wiiu-wud-disc-key* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wiiu-wud-title-key* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wiiu-wud-have-common-key* 0)
(defparameter *wiiu-wud-have-disc-key* 0)
(defparameter *wiiu-wud-have-title-key* 0)

(defparameter *wiiu-wud-part-count* 0)
(defparameter *wiiu-wud-part-lba* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-wud-part-kind* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wiiu-wud-gm-base* 0)
(defparameter *wiiu-wud-si-base* 0)

(defparameter *wiiu-wud-fst-unit* +wud-sector-unit+)
(defparameter *wiiu-wud-fst-ncont* 0)
(defparameter *wiiu-wud-cont-off* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-wud-cont-size* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-wud-cont-flags* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))

(defparameter *wiiu-wud-fst-entries* 0)
(defparameter *wiiu-wud-fst-type* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wiiu-wud-fst-name-off* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-wud-fst-off* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-wud-fst-size* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-wud-fst-flags* (make-array 4096 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *wiiu-wud-fst-cidx* (make-array 4096 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *wiiu-wud-fst-strtab* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wiiu-wud-fst-strtab-len* 0)

;;; ---- byte helpers & reset --------------------------------------------------------------------

(defun wud-le32 (ea)
  (declare (type u32 ea))
  (logior (mem-read 8 ea)
          (ash (mem-read 8 (wrap 32 (+ ea 1))) 8)
          (ash (mem-read 8 (wrap 32 (+ ea 2))) 16)
          (ash (mem-read 8 (wrap 32 (+ ea 3))) 24)))

(defun wud-le64 (ea)
  (declare (type u32 ea))
  (logior (the u64 (wud-le32 ea))
          (ash (the u64 (wud-le32 (wrap 32 (+ ea 4)))) 32)))

(defun wud-be16 (ea)
  (declare (type u32 ea))
  (logior (ash (mem-read 8 ea) 8)
          (mem-read 8 (wrap 32 (+ ea 1)))))

(defun wud-be24 (ea)
  (declare (type u32 ea))
  (logior (ash (mem-read 8 ea) 16)
          (ash (mem-read 8 (wrap 32 (+ ea 1))) 8)
          (mem-read 8 (wrap 32 (+ ea 2)))))

(defun wud-be32 (ea)
  (declare (type u32 ea))
  (logior (ash (mem-read 8 ea) 24)
          (ash (mem-read 8 (wrap 32 (+ ea 1))) 16)
          (ash (mem-read 8 (wrap 32 (+ ea 2))) 8)
          (mem-read 8 (wrap 32 (+ ea 3)))))

(defun wud-ascii-lower (b)
  (declare (type u8 b))
  (if (and (>= b 65) (<= b 90)) (wrap 8 (+ b 32)) b))

(defun wiiu-wud-clear-keys ()
  "Zero all user-supplied Wii U disc/common/title keys."
  (dotimes (i 16)
    (setf (aref *wiiu-wud-common-key* i) 0
          (aref *wiiu-wud-disc-key* i) 0
          (aref *wiiu-wud-title-key* i) 0))
  (setq *wiiu-wud-have-common-key* 0
        *wiiu-wud-have-disc-key* 0
        *wiiu-wud-have-title-key* 0)
  nil)

(defun wiiu-wud-unmount ()
  "Close any mounted WUD/WUX disc image and clear parsed TOC/FST metadata."
  (when (and (= *wiiu-wud-active* 1) (>= *wiiu-wud-fd* 0))
    (host-file-close (wrap 32 *wiiu-wud-fd*)))
  (setq *wiiu-wud-active* 0
        *wiiu-wud-is-wux* 0
        *wiiu-wud-fd* -1
        *wiiu-wud-mem-base* 0
        *wiiu-wud-mem-size* 0
        *wiiu-wud-file-size* 0
        *wiiu-wud-sector-size* +wud-sector-unit+
        *wiiu-wud-uncomp-size* 0
        *wiiu-wud-flags* 0
        *wiiu-wud-sector-count* 0
        *wiiu-wud-data-off* 0
        *wiiu-wud-part-count* 0
        *wiiu-wud-gm-base* 0
        *wiiu-wud-si-base* 0
        *wiiu-wud-fst-unit* +wud-sector-unit+
        *wiiu-wud-fst-ncont* 0
        *wiiu-wud-fst-entries* 0
        *wiiu-wud-fst-strtab-len* 0)
  nil)

(defun wiiu-wud-reset ()
  "Reset mounted disc state (preserves user-supplied keys)."
  (wiiu-wud-unmount)
  nil)

;;; ---- user-supplied keys via lib:keyfile-* (zero embedded keys) -------------------------------

(defun wud-copy-key-from-stage (dst src-ea)
  (declare (type (simple-array (unsigned-byte 8) (16)) dst) (type u32 src-ea))
  (dotimes (i 16)
    (setf (aref dst i) (mem-read 8 (wrap 32 (+ src-ea i)))))
  nil)

(defun wud-copy-key-to-stage (src dst-ea)
  (declare (type (simple-array (unsigned-byte 8) (16)) src) (type u32 dst-ea))
  (dotimes (i 16)
    (mem-write 8 (wrap 32 (+ dst-ea i)) (aref src i)))
  nil)

(defun wiiu-wud-load-keys-text (text-ea text-len)
  "Parse user-supplied Wii U keys from staged keyfile text at TEXT-EA -> count of keys loaded."
  (declare (type u32 text-ea text-len))
  (let* ((top *stage-top*)
         (tmp (stage-alloc 16))
         (found 0))
    (declare (type u32 top tmp found))
    (when (= tmp 0) (return-from wiiu-wud-load-keys-text 0))
    (when (= (keyfile-find-name text-ea text-len "wiiu_common_key" tmp 16) 1)
      (wud-copy-key-from-stage *wiiu-wud-common-key* tmp)
      (setq *wiiu-wud-have-common-key* 1 found (1+ found)))
    (when (= (keyfile-find-name text-ea text-len "wiiu_disc_key" tmp 16) 1)
      (wud-copy-key-from-stage *wiiu-wud-disc-key* tmp)
      (setq *wiiu-wud-have-disc-key* 1 found (1+ found)))
    (when (= (keyfile-find-name text-ea text-len "wiiu_title_key" tmp 16) 1)
      (wud-copy-key-from-stage *wiiu-wud-title-key* tmp)
      (setq *wiiu-wud-have-title-key* 1 found (1+ found)))
    (guest-zero tmp 16)
    (setq *stage-top* top)
    found))

(defun wiiu-wud-load-keys-file (path-ea path-len)
  "Stage and parse a user-supplied keys file at PATH-EA -> keys loaded, or negative *KEYFILE-STATE*."
  (declare (type u32 path-ea path-len))
  (let* ((top *stage-top*)
         (text (keyfile-stage path-ea path-len +wud-keys-max+))
         (len *keyfile-len*))
    (declare (type u32 top text len))
    (when (= text 0)
      (setq *stage-top* top)
      (return-from wiiu-wud-load-keys-file *keyfile-state*))
    (let ((n (wiiu-wud-load-keys-text text len)))
      (declare (type u32 n))
      (guest-zero text len)
      (setq *stage-top* top)
      (the s32 n))))

;;; ---- raw & WUX0 logical sector reads ---------------------------------------------------------

(defun wiiu-wud-read-raw (phys-off dst-ea len)
  "Read LEN bytes from raw backing image (host file or staged buffer) at PHYS-OFF into DST-EA -> bytes read."
  (declare (type u64 phys-off) (type u32 dst-ea len))
  (when (or (= *wiiu-wud-active* 0) (= len 0))
    (return-from wiiu-wud-read-raw 0))
  (case *wiiu-wud-active*
    (1
      (if (< *wiiu-wud-fd* 0)
          0
          (let ((got (host-file-read (wrap 32 *wiiu-wud-fd*) phys-off dst-ea len)))
            (declare (type s64 got))
            (if (> got 0) (wrap 32 got) 0))))
    (2
      (let ((msz (the u64 *wiiu-wud-mem-size*)))
        (declare (type u64 msz))
        (when (>= phys-off msz) (return-from wiiu-wud-read-raw 0))
        (let ((avail (wrap 32 (min (the u64 len) (- msz phys-off))))
              (src (wrap 32 (+ *wiiu-wud-mem-base* (wrap 32 phys-off)))))
          (declare (type u32 avail src))
          (guest-move dst-ea src avail)
          avail)))
    (t 0)))

(defun wud-wux-lookup-sector (lsec)
  "Look up physical sector index for logical sector LSEC in the WUX0 LUT -> physical sector or #xFFFFFFFF."
  (declare (type u64 lsec))
  (when (>= lsec (the u64 *wiiu-wud-sector-count*))
    (return-from wud-wux-lookup-sector #xFFFFFFFF))
  (let* ((top *stage-top*)
         (tmp (stage-alloc 4)))
    (declare (type u32 top tmp))
    (when (= tmp 0) (return-from wud-wux-lookup-sector #xFFFFFFFF))
    (let* ((lut-off (+ 32 (* lsec 4)))
           (got (wiiu-wud-read-raw lut-off tmp 4))
           (psec (if (= got 4) (wud-le32 tmp) #xFFFFFFFF)))
      (declare (type u64 lut-off) (type u32 got psec))
      (setq *stage-top* top)
      psec)))

(defun wiiu-wud-read-logical (log-off dst-ea len)
  "Read LEN logical disc bytes at LOG-OFF into DST-EA (translating WUX0 sectors when compressed) -> bytes read."
  (declare (type u64 log-off) (type u32 dst-ea len))
  (when (or (= *wiiu-wud-active* 0) (= len 0) (>= log-off *wiiu-wud-uncomp-size*))
    (return-from wiiu-wud-read-logical 0))
  (let ((want (wrap 32 (min (the u64 len) (- *wiiu-wud-uncomp-size* log-off)))))
    (declare (type u32 want))
    (when (= *wiiu-wud-is-wux* 0)
      (return-from wiiu-wud-read-logical (wiiu-wud-read-raw log-off dst-ea want)))
    (let ((done 0)
          (ssz (the u64 *wiiu-wud-sector-size*)))
      (declare (type u32 done) (type u64 ssz))
      (loop while (< done want) do
        (let* ((cur (+ log-off (the u64 done)))
               (lsec (floor cur ssz))
               (in-sec (wrap 32 (mod cur ssz)))
               (chunk (min (- want done) (- *wiiu-wud-sector-size* in-sec)))
               (psec (wud-wux-lookup-sector lsec)))
          (declare (type u64 cur lsec) (type u32 in-sec chunk psec))
          (when (= psec #xFFFFFFFF) (return))
          (let ((pbytes (* (the u64 psec) ssz)))
            (declare (type u64 pbytes))
            (when (or (> pbytes (- #xFFFFFFFFFFFFFFFF *wiiu-wud-data-off*))
                      (> (the u64 in-sec) (- #xFFFFFFFFFFFFFFFF (+ *wiiu-wud-data-off* pbytes))))
              (return))
            (let ((poff (+ *wiiu-wud-data-off* pbytes (the u64 in-sec))))
              (declare (type u64 poff))
              (when (>= poff *wiiu-wud-file-size*) (return))
              (let ((got (wiiu-wud-read-raw poff (wrap 32 (+ dst-ea done)) chunk)))
                (declare (type u32 got))
                (setq done (+ done got))
                (when (< got chunk) (return)))))))
      done)))

;;; ---- AES-128-CBC helper & ticket title-key decryption ----------------------------------------

(defun wud-aes-cbc-decrypt-with-key (key-arr iv-ea data-ea len)
  "Decrypt LEN bytes (multiple of 16) at DATA-EA with 128-bit KEY-ARR and IV at IV-EA (or zero IV if 0)."
  (declare (type (simple-array (unsigned-byte 8) (16)) key-arr) (type u32 iv-ea data-ea len))
  (let* ((top *stage-top*)
         (kbuf (stage-alloc 16)))
    (declare (type u32 top kbuf))
    (when (= kbuf 0) (return-from wud-aes-cbc-decrypt-with-key 0))
    (wud-copy-key-to-stage key-arr kbuf)
    (aes-set-key kbuf 128)
    (if (= iv-ea 0) (aes-set-iv-zero) (aes-set-iv iv-ea))
    (aes-cbc-decrypt data-ea (logand len #xFFFFFFF0))
    (guest-zero kbuf 16)
    (setq *stage-top* top)
    1))

(defun wiiu-wud-decrypt-title-key-from-tik (tik-ea tik-len)
  "Decrypt 16-byte title key from a ticket at TIK-EA using *WIIU-WUD-COMMON-KEY* -> 1 on ok, 0 otherwise."
  (declare (type u32 tik-ea tik-len))
  (when (or (= *wiiu-wud-have-common-key* 0) (< tik-len #x1E4))
    (return-from wiiu-wud-decrypt-title-key-from-tik 0))
  (let* ((top *stage-top*)
         (buf (stage-alloc 32))) ; 0..15 = encrypted title key, 16..31 = IV (title_id || 8x00)
    (declare (type u32 top buf))
    (when (= buf 0) (return-from wiiu-wud-decrypt-title-key-from-tik 0))
    (guest-zero buf 32)
    (guest-move buf (wrap 32 (+ tik-ea #x1BF)) 16)
    (guest-move (wrap 32 (+ buf 16)) (wrap 32 (+ tik-ea #x1DC)) 8)
    (let ((ok (wud-aes-cbc-decrypt-with-key *wiiu-wud-common-key* (wrap 32 (+ buf 16)) buf 16)))
      (declare (type u32 ok))
      (when (= ok 1)
        (wud-copy-key-from-stage *wiiu-wud-title-key* buf)
        (setq *wiiu-wud-have-title-key* 1))
      (guest-zero buf 32)
      (setq *stage-top* top)
      ok)))

;;; ---- WUX0 header, TOC partition table, and FST parser ----------------------------------------

(defun wud-parse-header ()
  "Inspect the first 32 bytes of the backing image for WUX0 header or raw WUD -> fmt-ok or error."
  (let* ((top *stage-top*)
         (hdr (stage-alloc 32)))
    (declare (type u32 top hdr))
    (when (= hdr 0) (return-from wud-parse-header fmt-e-inflate))
    (let ((got (wiiu-wud-read-raw 0 hdr 32)))
      (declare (type u32 got))
      (when (< got 32)
        (setq *stage-top* top)
        (return-from wud-parse-header fmt-e-format))
      (if (= (wud-le32 hdr) +wux0-magic+)
          (let* ((ssz (wud-le32 (wrap 32 (+ hdr 8))))
                 (usz (wud-le64 (wrap 32 (+ hdr 16))))
                 (fl (wud-le32 (wrap 32 (+ hdr 24)))))
            (declare (type u32 ssz fl) (type u64 usz))
            (setq *stage-top* top)
            ;; Sector size must be a power of 2 in [256, 16 MiB] and uncompressed size > 0.
            (when (or (< ssz 256) (> ssz #x1000000) (/= (logand ssz (1- ssz)) 0) (= usz 0))
              (return-from wud-parse-header fmt-e-format))
            (let ((scount64 (1+ (floor (1- usz) (the u64 ssz))))
                  (fsz *wiiu-wud-file-size*))
              (declare (type u64 scount64 fsz))
              (when (or (> scount64 #xFFFFFFFF)
                        (< fsz 32)
                        (> scount64 (floor (- fsz 32) 4)))
                (return-from wud-parse-header fmt-e-format))
              (let* ((scount (wrap 32 scount64))
                     (lut-end (+ 32 (* scount64 4)))
                     (mask (the u64 (1- ssz))))
                (declare (type u32 scount) (type u64 lut-end mask))
                (when (> mask (- #xFFFFFFFFFFFFFFFF lut-end))
                  (return-from wud-parse-header fmt-e-format))
                (let ((doff (logand (+ lut-end mask) (lognot mask))))
                  (declare (type u64 doff))
                  (when (> doff fsz)
                    (return-from wud-parse-header fmt-e-format))
                  (setq *wiiu-wud-is-wux* 1
                        *wiiu-wud-sector-size* ssz
                        *wiiu-wud-uncomp-size* usz
                        *wiiu-wud-flags* fl
                        *wiiu-wud-sector-count* scount
                        *wiiu-wud-data-off* doff)
                  fmt-ok))))
          (progn
            (setq *stage-top* top
                  *wiiu-wud-is-wux* 0
                  *wiiu-wud-sector-size* +wud-sector-unit+
                  *wiiu-wud-uncomp-size* *wiiu-wud-file-size*
                  *wiiu-wud-flags* 0
                  *wiiu-wud-sector-count* 0
                  *wiiu-wud-data-off* 0)
            fmt-ok)))))

(defun wud-parse-toc ()
  "Read and decrypt disc TOC at logical 0x18000, locating SI and GM partitions -> fmt-ok or error."
  (let* ((top *stage-top*)
         (buf (stage-alloc +wud-sector-unit+)))
    (declare (type u32 top buf))
    (when (= buf 0) (return-from wud-parse-toc fmt-e-inflate))
    (let ((got (wiiu-wud-read-logical +wud-toc-offset+ buf +wud-sector-unit+)))
      (declare (type u32 got))
      (when (< got #x800)
        (setq *stage-top* top)
        (return-from wud-parse-toc fmt-e-format))
      (when (/= *wiiu-wud-have-disc-key* 0)
        (wud-aes-cbc-decrypt-with-key *wiiu-wud-disc-key* 0 buf (logand got #xFFFFFFF0)))
      (when (/= (wud-be32 buf) +wud-toc-magic+)
        (setq *stage-top* top)
        (return-from wud-parse-toc fmt-e-format))
      (let* ((pcount (min +wud-max-parts+ (wud-be32 (wrap 32 (+ buf #x1C)))))
             (need (+ #x800 (* pcount #x80))))
        (declare (type u32 pcount need))
        (when (< got need)
          (setq *stage-top* top)
          (return-from wud-parse-toc fmt-e-format))
        (setq *wiiu-wud-part-count* pcount
              *wiiu-wud-gm-base* 0
              *wiiu-wud-si-base* 0)
        (dotimes (i pcount)
          (let* ((ent (wrap 32 (+ buf #x800 (* i #x80))))
                 (c0 (mem-read 8 ent))
                 (c1 (mem-read 8 (wrap 32 (+ ent 1))))
                 (lba (wud-be32 (wrap 32 (+ ent #x20))))
                 (kind (cond ((and (= c0 83) (= c1 73)) 1)  ; "SI"
                             ((and (= c0 71) (= c1 77)) 2)  ; "GM"
                             ((and (= c0 85) (= c1 80)) 3)  ; "UP"
                             (t 0))))
            (declare (type u32 ent lba) (type u8 c0 c1 kind))
            (setf (aref *wiiu-wud-part-lba* i) lba
                  (aref *wiiu-wud-part-kind* i) kind)
            (when (and (= kind 1) (= *wiiu-wud-si-base* 0))
              (setq *wiiu-wud-si-base* (* (the u64 lba) +wud-sector-unit+)))
            (when (and (= kind 2) (= *wiiu-wud-gm-base* 0))
              (setq *wiiu-wud-gm-base* (* (the u64 lba) +wud-sector-unit+)))))
        (setq *stage-top* top)
        fmt-ok))))

(defun wud-parse-fst (part-base use-title-key-p)
  "Read and decrypt a partition FST at PART-BASE into *WIIU-WUD-FST-** -> fmt-ok or error."
  (declare (type u64 part-base) (type u32 use-title-key-p))
  (let* ((top *stage-top*)
         (buf (stage-alloc +wud-fst-read-max+)))
    (declare (type u32 top buf))
    (when (= buf 0) (return-from wud-parse-fst fmt-e-inflate))
    (let ((got (wiiu-wud-read-logical part-base buf +wud-fst-read-max+)))
      (declare (type u32 got))
      (when (< got #x40)
        (setq *stage-top* top)
        (return-from wud-parse-fst fmt-e-format))
      (cond
        ((and (/= use-title-key-p 0) (/= *wiiu-wud-have-title-key* 0))
         (wud-aes-cbc-decrypt-with-key *wiiu-wud-title-key* 0 buf (logand got #xFFFFFFF0)))
        ((/= *wiiu-wud-have-disc-key* 0)
         (wud-aes-cbc-decrypt-with-key *wiiu-wud-disc-key* 0 buf (logand got #xFFFFFFF0))))
      (when (/= (wud-be32 buf) +wud-fst-magic+)
        (setq *stage-top* top)
        (return-from wud-parse-fst fmt-e-format))
      (let* ((unit (wud-be32 (wrap 32 (+ buf 4))))
             (raw-ncont (wud-be32 (wrap 32 (+ buf 8)))))
        (declare (type u32 unit raw-ncont))
        (when (or (= unit 0) (> raw-ncont +wud-max-contents+))
          (setq *stage-top* top)
          (return-from wud-parse-fst fmt-e-format))
        (let* ((ncont raw-ncont)
               (ent-off (+ #x20 (* ncont #x20))))
          (declare (type u32 ncont ent-off))
          (when (> (+ ent-off 16) got)
            (setq *stage-top* top)
            (return-from wud-parse-fst fmt-e-format))
          (setq *wiiu-wud-fst-unit* unit
                *wiiu-wud-fst-ncont* ncont)
          (dotimes (c ncont)
            (let ((ce (wrap 32 (+ buf #x20 (* c #x20)))))
              (declare (type u32 ce))
              (setf (aref *wiiu-wud-cont-off* c) (wud-be32 ce)
                    (aref *wiiu-wud-cont-size* c) (wud-be32 (wrap 32 (+ ce 4)))
                    (aref *wiiu-wud-cont-flags* c) (mem-read 8 (wrap 32 (+ ce #x14))))))
          (let* ((total (wud-be32 (wrap 32 (+ buf ent-off 8))))
                 (n (min +wud-max-fst+ total))
                 (str-off64 (+ (the u64 ent-off) (* (the u64 total) 16))))
            (declare (type u32 total n) (type u64 str-off64))
            (when (or (= total 0) (> str-off64 (the u64 got)))
              (setq *stage-top* top)
              (return-from wud-parse-fst fmt-e-format))
            (let ((str-off (wrap 32 str-off64)))
              (declare (type u32 str-off))
              (setq *wiiu-wud-fst-entries* n)
              (dotimes (i n)
                (let ((fe (wrap 32 (+ buf ent-off (* i 16)))))
                  (declare (type u32 fe))
                  (setf (aref *wiiu-wud-fst-type* i) (mem-read 8 fe)
                        (aref *wiiu-wud-fst-name-off* i) (wud-be24 (wrap 32 (+ fe 1)))
                        (aref *wiiu-wud-fst-off* i) (wud-be32 (wrap 32 (+ fe 4)))
                        (aref *wiiu-wud-fst-size* i) (wud-be32 (wrap 32 (+ fe 8)))
                        (aref *wiiu-wud-fst-flags* i) (wrap 16 (wud-be16 (wrap 32 (+ fe 12))))
                        (aref *wiiu-wud-fst-cidx* i) (wrap 16 (wud-be16 (wrap 32 (+ fe 14)))))))
              (let ((slen (min +wud-max-strtab+ (- got str-off))))
                (declare (type u32 slen))
                (setq *wiiu-wud-fst-strtab-len* slen)
                (dotimes (i slen)
                  (setf (aref *wiiu-wud-fst-strtab* i) (mem-read 8 (wrap 32 (+ buf str-off i))))))
              (setq *stage-top* top)
              fmt-ok)))))))

;;; ---- FST path lookup & decrypted file reads --------------------------------------------------

(defun wud-fst-name-eq-p (name-off seg-ea seg-len)
  "1 when NUL-terminated FST string at NAME-OFF matches SEG-LEN bytes at SEG-EA (ASCII case-insensitive)."
  (declare (type u32 name-off seg-ea seg-len))
  (when (>= name-off *wiiu-wud-fst-strtab-len*) (return-from wud-fst-name-eq-p 0))
  (dotimes (i seg-len)
    (let ((p (+ name-off i)))
      (declare (type u32 p))
      (when (>= p *wiiu-wud-fst-strtab-len*) (return-from wud-fst-name-eq-p 0))
      (let ((a (aref *wiiu-wud-fst-strtab* p))
            (b (mem-read 8 (wrap 32 (+ seg-ea i)))))
        (declare (type u8 a b))
        (when (or (= a 0) (/= (wud-ascii-lower a) (wud-ascii-lower b)))
          (return-from wud-fst-name-eq-p 0)))))
  (let ((end (+ name-off seg-len)))
    (declare (type u32 end))
    (if (and (< end *wiiu-wud-fst-strtab-len*) (= (aref *wiiu-wud-fst-strtab* end) 0)) 1 0)))

(defun wud-fst-find-child (dir-idx seg-ea seg-len)
  "Find direct child of directory DIR-IDX matching SEG-LEN bytes at SEG-EA -> entry index or -1."
  (declare (type u32 dir-idx seg-ea seg-len))
  (when (>= dir-idx *wiiu-wud-fst-entries*) (return-from wud-fst-find-child -1))
  (let ((end (min *wiiu-wud-fst-entries* (aref *wiiu-wud-fst-size* dir-idx)))
        (i (1+ dir-idx)))
    (declare (type u32 end i))
    (loop while (< i end) do
      (let ((ty (aref *wiiu-wud-fst-type* i)))
        (declare (type u8 ty))
        (when (and (= (logand ty #x80) 0)
                   (= (wud-fst-name-eq-p (aref *wiiu-wud-fst-name-off* i) seg-ea seg-len) 1))
          (return-from wud-fst-find-child (the s32 i)))
        (if (= (logand ty 1) 1)
            (let ((nxt (aref *wiiu-wud-fst-size* i)))
              (declare (type u32 nxt))
              (setq i (if (> nxt i) nxt (1+ i))))
            (setq i (1+ i)))))
    -1))

(defun wiiu-wud-find-file (path-ea path-len)
  "Look up '/'-separated path (PATH-LEN bytes at PATH-EA) in mounted GM FST -> entry index or -1."
  (declare (type u32 path-ea path-len))
  (when (or (= *wiiu-wud-active* 0) (= *wiiu-wud-fst-entries* 0) (= path-len 0))
    (return-from wiiu-wud-find-file -1))
  (let ((pos 0) (cur 0))
    (declare (type u32 pos cur))
    (loop while (< pos path-len) do
      (loop while (and (< pos path-len) (= (mem-read 8 (wrap 32 (+ path-ea pos))) 47)) do
        (setq pos (1+ pos)))
      (when (>= pos path-len) (return))
      (let ((start pos))
        (declare (type u32 start))
        (loop while (and (< pos path-len) (/= (mem-read 8 (wrap 32 (+ path-ea pos))) 47)) do
          (setq pos (1+ pos)))
        (let ((child (wud-fst-find-child cur (wrap 32 (+ path-ea start)) (- pos start))))
          (declare (type s32 child))
          (when (< child 0) (return-from wiiu-wud-find-file -1))
          (setq cur (wrap 32 child)))))
    (if (= (logand (aref *wiiu-wud-fst-type* cur) 1) 0)
        (the s32 cur)
        -1)))

(defun wud-fst-ends-with-rpx-p (name-off)
  "1 when NUL-terminated FST name at NAME-OFF ends with '.rpx' (case-insensitive)."
  (declare (type u32 name-off))
  (let ((p name-off))
    (declare (type u32 p))
    (loop while (and (< p *wiiu-wud-fst-strtab-len*) (/= (aref *wiiu-wud-fst-strtab* p) 0)) do
      (setq p (1+ p)))
    (let ((len (- p name-off)))
      (declare (type u32 len))
      (if (and (>= len 4)
               (= (aref *wiiu-wud-fst-strtab* (- p 4)) 46)
               (= (wud-ascii-lower (aref *wiiu-wud-fst-strtab* (- p 3))) 114)
               (= (wud-ascii-lower (aref *wiiu-wud-fst-strtab* (- p 2))) 112)
               (= (wud-ascii-lower (aref *wiiu-wud-fst-strtab* (- p 1))) 120))
          1 0))))

(defun wiiu-wud-find-rpx ()
  "Find the first .rpx file inside /code/ in the mounted GM FST -> entry index or -1."
  (when (or (= *wiiu-wud-active* 0) (= *wiiu-wud-fst-entries* 0))
    (return-from wiiu-wud-find-rpx -1))
  (let* ((top *stage-top*)
         (seg (stage-alloc 4)))
    (declare (type u32 top seg))
    (when (= seg 0) (return-from wiiu-wud-find-rpx -1))
    ;; "code"
    (mem-write 8 seg 99) (mem-write 8 (+ seg 1) 111)
    (mem-write 8 (+ seg 2) 100) (mem-write 8 (+ seg 3) 101)
    (let ((cdir (wud-fst-find-child 0 seg 4)))
      (declare (type s32 cdir))
      (setq *stage-top* top)
      (when (< cdir 0) (return-from wiiu-wud-find-rpx -1))
      (let ((end (min *wiiu-wud-fst-entries* (aref *wiiu-wud-fst-size* (wrap 32 cdir))))
            (i (1+ (wrap 32 cdir))))
        (declare (type u32 end i))
        (loop while (< i end) do
          (let ((ty (aref *wiiu-wud-fst-type* i)))
            (declare (type u8 ty))
            (when (and (= (logand ty #x81) 0)
                       (= (wud-fst-ends-with-rpx-p (aref *wiiu-wud-fst-name-off* i)) 1))
              (return-from wiiu-wud-find-rpx (the s32 i)))
            (setq i (if (= (logand ty 1) 1) (max (1+ i) (aref *wiiu-wud-fst-size* i)) (1+ i)))))
        -1))))

(defun wud-read-raw-cbc (part-base cidx cont-off file-off dst-ea len use-title-key-p)
  "Read & AES-128-CBC decrypt LEN bytes at FILE-OFF within raw content CIDX -> bytes read."
  (declare (type u64 part-base cont-off file-off) (type u32 cidx dst-ea len use-title-key-p))
  (when (= len 0) (return-from wud-read-raw-cbc 0))
  (let* ((top *stage-top*)
         (blk-off (logand file-off #xFFFFFFFFFFFFFFF0))
         (lead (wrap 32 (- file-off blk-off)))
         (aligned64 (logand (+ (the u64 lead) (the u64 len) 15) #xFFFFFFFFFFFFFFF0))
         (alloc64 (+ aligned64 32)))
    (declare (type u32 top lead) (type u64 blk-off aligned64 alloc64))
    (when (> alloc64 #xFFFFFFFF) (return-from wud-read-raw-cbc 0))
    (when (or (> cont-off (- #xFFFFFFFFFFFFFFFF part-base))
              (> blk-off (- #xFFFFFFFFFFFFFFFF (+ part-base cont-off))))
      (return-from wud-read-raw-cbc 0))
    (let* ((aligned-len (wrap 32 aligned64))
           (alloc-len (wrap 32 alloc64))
           (need-prev (if (> blk-off 0) 1 0))
           (buf (stage-alloc alloc-len))) ; +16 for IV, +16 headroom
      (declare (type u32 aligned-len alloc-len need-prev buf))
      (when (= buf 0) (return-from wud-read-raw-cbc 0))
      (let* ((iv-ea buf)
             (data-ea (wrap 32 (+ buf 16)))
             (disk-off (+ part-base cont-off blk-off)))
        (declare (type u32 iv-ea data-ea) (type u64 disk-off))
        (guest-zero iv-ea 16)
        (if (= need-prev 1)
            (when (< (wiiu-wud-read-logical (- disk-off 16) iv-ea 16) 16)
              (setq *stage-top* top)
              (return-from wud-read-raw-cbc 0))
            (progn
              (mem-write 8 iv-ea (logand (ash cidx -8) #xFF))
              (mem-write 8 (wrap 32 (+ iv-ea 1)) (logand cidx #xFF))))
        (let ((got (wiiu-wud-read-logical disk-off data-ea aligned-len)))
          (declare (type u32 got))
          (when (< got aligned-len)
            (setq *stage-top* top)
            (return-from wud-read-raw-cbc 0))
          (cond
            ((and (/= use-title-key-p 0) (/= *wiiu-wud-have-title-key* 0))
             (wud-aes-cbc-decrypt-with-key *wiiu-wud-title-key* iv-ea data-ea aligned-len))
            ((/= *wiiu-wud-have-disc-key* 0)
             (wud-aes-cbc-decrypt-with-key *wiiu-wud-disc-key* iv-ea data-ea aligned-len)))
          (guest-move dst-ea (wrap 32 (+ data-ea lead)) len)
          (setq *stage-top* top)
          len)))))

(defun wud-read-hashed-cbc (part-base cont-off file-off dst-ea len use-title-key-p)
  "Read & decrypt LEN bytes at FILE-OFF within 0x10000/0xFC00 hashed content -> bytes read."
  (declare (type u64 part-base cont-off file-off) (type u32 dst-ea len use-title-key-p))
  (when (or (= len 0) (> (the u64 len) (- #xFFFFFFFFFFFFFFFF file-off)))
    (return-from wud-read-hashed-cbc 0))
  (let* ((top *stage-top*)
         (blk (stage-alloc +wud-hash-block+))
         (done 0))
    (declare (type u32 top blk done))
    (when (= blk 0) (return-from wud-read-hashed-cbc 0))
    (loop while (< done len) do
      (let* ((cur (+ file-off (the u64 done)))
             (bidx (floor cur (the u64 +wud-hash-data+)))
             (in-blk (wrap 32 (mod cur (the u64 +wud-hash-data+))))
             (chunk (min (- len done) (- +wud-hash-data+ in-blk))))
        (declare (type u64 cur bidx) (type u32 in-blk chunk))
        (when (or (> cont-off (- #xFFFFFFFFFFFFFFFF part-base))
                  (> bidx (floor (- #xFFFFFFFFFFFFFFFF (+ part-base cont-off))
                                 (the u64 +wud-hash-block+))))
          (return))
        (let* ((disk-off (+ part-base cont-off (* bidx (the u64 +wud-hash-block+))))
               (got (wiiu-wud-read-logical disk-off blk +wud-hash-block+)))
          (declare (type u64 disk-off) (type u32 got))
          (when (< got +wud-hash-block+) (return))
          (let ((h0-iv (wrap 32 (+ blk (* (wrap 32 (mod bidx 16)) 20)))))
            (declare (type u32 h0-iv))
            (cond
              ((and (/= use-title-key-p 0) (/= *wiiu-wud-have-title-key* 0))
               (wud-aes-cbc-decrypt-with-key *wiiu-wud-title-key* 0 blk +wud-hash-hdr+)
               (wud-aes-cbc-decrypt-with-key *wiiu-wud-title-key* h0-iv (wrap 32 (+ blk +wud-hash-hdr+)) +wud-hash-data+))
              ((/= *wiiu-wud-have-disc-key* 0)
               (wud-aes-cbc-decrypt-with-key *wiiu-wud-disc-key* 0 blk +wud-hash-hdr+)
               (wud-aes-cbc-decrypt-with-key *wiiu-wud-disc-key* h0-iv (wrap 32 (+ blk +wud-hash-hdr+)) +wud-hash-data+))))
          (guest-move (wrap 32 (+ dst-ea done)) (wrap 32 (+ blk +wud-hash-hdr+ in-blk)) chunk)
          (setq done (+ done chunk)))))
    (setq *stage-top* top)
    done))

(defun wud-read-fst-file-in-part (part-base entry-idx file-off dst-ea len use-title-key-p)
  "Read LEN bytes from FST file ENTRY-IDX at FILE-OFF in partition PART-BASE -> bytes read."
  (declare (type u64 part-base) (type u32 entry-idx file-off dst-ea len use-title-key-p))
  (when (or (= *wiiu-wud-active* 0) (>= entry-idx *wiiu-wud-fst-entries*) (= len 0))
    (return-from wud-read-fst-file-in-part 0))
  (when (/= (logand (aref *wiiu-wud-fst-type* entry-idx) 1) 0)
    (return-from wud-read-fst-file-in-part 0))
  (let* ((fsize (aref *wiiu-wud-fst-size* entry-idx))
         (foff (aref *wiiu-wud-fst-off* entry-idx))
         (cidx (aref *wiiu-wud-fst-cidx* entry-idx)))
    (declare (type u32 fsize foff cidx))
    (when (or (>= file-off fsize) (>= cidx *wiiu-wud-fst-ncont*))
      (return-from wud-read-fst-file-in-part 0))
    (let* ((want (min len (- fsize file-off)))
           (cont-off (* (the u64 (aref *wiiu-wud-cont-off* cidx)) (the u64 *wiiu-wud-fst-unit*)))
           (abs-off (+ (the u64 foff) (the u64 file-off)))
           (cflags (aref *wiiu-wud-cont-flags* cidx)))
      (declare (type u32 want) (type u64 cont-off abs-off) (type u8 cflags))
      (if (/= (logand cflags 2) 0)
          (wud-read-hashed-cbc part-base cont-off abs-off dst-ea want use-title-key-p)
          (wud-read-raw-cbc part-base cidx cont-off abs-off dst-ea want use-title-key-p)))))

(defun wiiu-wud-read-file (entry-idx file-off dst-ea len)
  "Read LEN decrypted bytes from GM FST file ENTRY-IDX at FILE-OFF into backing DST-EA -> bytes read."
  (declare (type u32 entry-idx file-off dst-ea len))
  (wud-read-fst-file-in-part *wiiu-wud-gm-base* entry-idx file-off dst-ea len 1))

(defun wiiu-wud-file-size (entry-idx)
  "Byte size of GM FST file ENTRY-IDX, or 0 if invalid."
  (declare (type u32 entry-idx))
  (if (and (/= *wiiu-wud-active* 0) (< entry-idx *wiiu-wud-fst-entries*))
      (aref *wiiu-wud-fst-size* entry-idx)
      0))

;;; ---- mounting & RPX boot ---------------------------------------------------------------------

(defun wud-try-load-title-key-from-si ()
  "If *WIIU-WUD-TITLE-KEY* is not set and SI partition + common key exist, decrypt title.tik -> 1 or 0."
  (when (or (/= *wiiu-wud-have-title-key* 0)
            (= *wiiu-wud-have-common-key* 0)
            (= *wiiu-wud-si-base* 0))
    (return-from wud-try-load-title-key-from-si 0))
  (when (/= (wud-parse-fst *wiiu-wud-si-base* 0) fmt-ok)
    (return-from wud-try-load-title-key-from-si 0))
  (let* ((top *stage-top*)
         (pbuf (stage-alloc 16)))
    (declare (type u32 top pbuf))
    (when (= pbuf 0) (return-from wud-try-load-title-key-from-si 0))
    ;; "title.tik" (9 bytes)
    (mem-write 8 pbuf 116) (mem-write 8 (+ pbuf 1) 105) (mem-write 8 (+ pbuf 2) 116)
    (mem-write 8 (+ pbuf 3) 108) (mem-write 8 (+ pbuf 4) 101) (mem-write 8 (+ pbuf 5) 46)
    (mem-write 8 (+ pbuf 6) 116) (mem-write 8 (+ pbuf 7) 105) (mem-write 8 (+ pbuf 8) 107)
    (let ((ent (wiiu-wud-find-file pbuf 9)))
      (declare (type s32 ent))
      (setq *stage-top* top)
      (when (< ent 0) (return-from wud-try-load-title-key-from-si 0))
      (let* ((tsize (min 2048 (wiiu-wud-file-size (wrap 32 ent))))
             (tbuf (stage-alloc tsize)))
        (declare (type u32 tsize tbuf))
        (when (= tbuf 0) (return-from wud-try-load-title-key-from-si 0))
        (let* ((got (wud-read-fst-file-in-part *wiiu-wud-si-base* (wrap 32 ent) 0 tbuf tsize 0))
               (ok (if (>= got #x1E4) (wiiu-wud-decrypt-title-key-from-tik tbuf got) 0)))
          (declare (type u32 got ok))
          (guest-zero tbuf tsize)
          (setq *stage-top* top)
          ok)))))

(defun wud-finish-mount ()
  "Parse WUX0/WUD header, TOC partition table, optional SI title.tik, and GM FST -> fmt-ok or error."
  (let ((err (wud-parse-header)))
    (declare (type s32 err))
    (when (/= err fmt-ok) (wiiu-wud-unmount) (return-from wud-finish-mount err)))
  (let ((err (wud-parse-toc)))
    (declare (type s32 err))
    (when (/= err fmt-ok) (wiiu-wud-unmount) (return-from wud-finish-mount err)))
  (when (= *wiiu-wud-gm-base* 0)
    (wiiu-wud-unmount)
    (return-from wud-finish-mount fmt-e-format))
  (wud-try-load-title-key-from-si)
  (let ((err (wud-parse-fst *wiiu-wud-gm-base* 1)))
    (declare (type s32 err))
    (when (/= err fmt-ok) (wiiu-wud-unmount) (return-from wud-finish-mount err)))
  fmt-ok)

(defun wiiu-wud-mount-bytes (base size)
  "Mount a WUD or WUX0 image staged in memory at BASE (SIZE bytes) -> fmt-ok or error."
  (declare (type u32 base size))
  (wiiu-wud-unmount)
  (when (< size 32) (return-from wiiu-wud-mount-bytes fmt-e-format))
  (setq *wiiu-wud-active* 2
        *wiiu-wud-mem-base* base
        *wiiu-wud-mem-size* size
        *wiiu-wud-file-size* (the u64 size))
  (wud-finish-mount))

(defun wiiu-wud-mount-file (path-ea path-len)
  "Open and mount a host .wud or .wux disc image named by PATH-LEN bytes at PATH-EA -> fmt-ok or error."
  (declare (type u32 path-ea path-len))
  (wiiu-wud-unmount)
  (let ((fd (host-file-open path-ea path-len)))
    (declare (type s32 fd))
    (when (< fd 0) (return-from wiiu-wud-mount-file fmt-e-format))
    (let ((sz (host-file-size (wrap 32 fd))))
      (declare (type s64 sz))
      (when (< sz 32)
        (host-file-close (wrap 32 fd))
        (return-from wiiu-wud-mount-file fmt-e-format))
      (setq *wiiu-wud-active* 1
            *wiiu-wud-fd* fd
            *wiiu-wud-file-size* (wrap 64 sz))
      (wud-finish-mount))))

;;; ---- Cafe OS /vol/content disc-FS hooks (called from os.cafe/fs.lisp) ------------------------

(defun cafe-hw-disc-find (rel-ea rel-len)
  "Look up '/content/<rel>' inside a mounted WUD/WUX GM FST -> entry index >= 0 or -1."
  (declare (type u32 rel-ea rel-len))
  (when (= *wiiu-wud-active* 0) (return-from cafe-hw-disc-find -1))
  (let* ((top *stage-top*)
         (plen (+ 9 rel-len))
         (pbuf (stage-alloc plen)))
    (declare (type u32 top plen pbuf))
    (when (= pbuf 0) (return-from cafe-hw-disc-find -1))
    ;; "/content/" (9 bytes)
    (mem-write 8 pbuf 47) (mem-write 8 (+ pbuf 1) 99) (mem-write 8 (+ pbuf 2) 111)
    (mem-write 8 (+ pbuf 3) 110) (mem-write 8 (+ pbuf 4) 116) (mem-write 8 (+ pbuf 5) 101)
    (mem-write 8 (+ pbuf 6) 110) (mem-write 8 (+ pbuf 7) 116) (mem-write 8 (+ pbuf 8) 47)
    (guest-move (wrap 32 (+ pbuf 9)) rel-ea rel-len)
    (let ((ent (wiiu-wud-find-file pbuf plen)))
      (declare (type s32 ent))
      (setq *stage-top* top)
      ent)))

(defun cafe-hw-disc-size (entry-idx)
  "Byte size of disc FST entry ENTRY-IDX."
  (declare (type u32 entry-idx))
  (wiiu-wud-file-size entry-idx))

(defun cafe-hw-disc-read (entry-idx off dst-ea len)
  "Read LEN bytes from disc FST entry ENTRY-IDX at OFF into backing DST-EA -> bytes read."
  (declare (type u32 entry-idx dst-ea len) (type u64 off))
  (wiiu-wud-read-file entry-idx (wrap 32 off) dst-ea len))
