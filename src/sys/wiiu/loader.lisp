;;;; loader.lisp - Cafe OS RPX/RPL (zlib sections, FILEINFO, imports, trampolines, PowerPC relocations) and ELF32 loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loads either:
;;;;   1. Cafe OS RPX / RPL (32-bit big-endian ELF, e_machine=20 EM_PPC, e_type=0xFE01):
;;;;      - Parses SHT_RPL_FILEINFO (0x80000004) for PowerPC EABI SDA bases (r13, r2) and stack size.
;;;;      - Decompresses SHF_RPL_ZLIB (0x08000000) ALLOC sections directly into flat guest RAM via
;;;;        lib:zlib-inflate (skipping the 4-byte big-endian uncompressed size prefix) and zeroes SHT_NOBITS.
;;;;      - Streams SHT_RELA sections one at a time through lib's staging area so peak scratch memory
;;;;        matches the largest relocation section rather than the sum of all unpacked sections.
;;;;      - Resolves SHT_RPL_IMPORTS (0x80000002): executable sections (.fimport_*) bind to Cafe OS HLE
;;;;        (sc; blr) thunks and data-only sections (.dimport_*) bind to Cafe OS HLE data slots.
;;;;      - Applies SHT_RELA PowerPC relocations (R_PPC_ADDR32, R_PPC_ADDR16_LO/HI/HA, R_PPC_REL24 with
;;;;        Cafe OS 16-byte r11/CTR long-branch trampolines when out of +/-32 MiB reach, R_PPC_DTPMOD32,
;;;;        R_PPC_DTPREL32, R_PPC_GHS_REL16_HA/HI/LO).
;;;;   2. Standard 32-bit big-endian PowerPC ELF32 (e_type=2 ET_EXEC, e_machine=20 EM_PPC):
;;;;      - Loads PT_LOAD segments into guest memory.

(in-package :sys.wiiu)

(defconstant +elf32-magic+ #x7F454C46)
(defconstant +et-exec+ 2)
(defconstant +et-cafe-rpl+ #xFE01)
(defconstant +em-ppc+ 20)
(defconstant +sht-progbits+ 1)
(defconstant +sht-symtab+ 2)
(defconstant +sht-strtab+ 3)
(defconstant +sht-rela+ 4)
(defconstant +sht-nobits+ 8)
(defconstant +sht-rpl-exports+ #x80000001)
(defconstant +sht-rpl-imports+ #x80000002)
(defconstant +sht-rpl-fileinfo+ #x80000004)
(defconstant +shf-alloc+ #x00000002)
(defconstant +shf-execinstr+ #x00000004)
(defconstant +shf-tls+ #x00000400)
(defconstant +shf-rpl-tls+ #x04000000)
(defconstant +shf-rpl-zlib+ #x08000000)

;; Relocation types
(defconstant +r-ppc-addr32+ 1)
(defconstant +r-ppc-addr16-lo+ 4)
(defconstant +r-ppc-addr16-hi+ 5)
(defconstant +r-ppc-addr16-ha+ 6)
(defconstant +r-ppc-rel24+ 10)
(defconstant +r-ppc-dtpmod32+ 68)
(defconstant +r-ppc-dtprel32+ 78)
(defconstant +r-ppc-ghs-rel16-ha+ 251)
(defconstant +r-ppc-ghs-rel16-hi+ 252)
(defconstant +r-ppc-ghs-rel16-lo+ 253)

(defconstant +default-stack+ #x10FF0000)
(defconstant +max-sections+ 64)
(defconstant +max-tramps+ 1024)

(declaim (type u32 *wiiu-entry* *wiiu-image-kind* *wiiu-imports-bound*
               *wiiu-sda-base* *wiiu-sda2-base* *wiiu-stack-size*
               *wiiu-code-end* *tramp-cursor* *tramp-count* *wiiu-tramps*)
         (type (simple-array (unsigned-byte 32) (64))
               *sec-off* *sec-fsize* *sec-flags* *sec-buf* *sec-size* *sec-addr* *sec-type* *sec-info*)
         (type (simple-array (unsigned-byte 32) (1024)) *tramp-target* *tramp-addr*))
(defparameter *wiiu-entry* 0)
(defparameter *wiiu-image-kind* 0)      ; 1: ELF32, 2: RPX/RPL
(defparameter *wiiu-imports-bound* 0)
(defparameter *wiiu-sda-base* 0)
(defparameter *wiiu-sda2-base* 0)
(defparameter *wiiu-stack-size* 0)
(defparameter *wiiu-code-end* +code-base+)
(defparameter *tramp-cursor* +code-base+)
(defparameter *tramp-count* 0)
(defparameter *wiiu-tramps* 0)
(defparameter *sec-off* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sec-fsize* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sec-flags* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sec-buf* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sec-size* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sec-addr* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sec-type* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sec-info* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *tramp-target* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *tramp-addr* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))

(defun stage-r8 (base off)
  (declare (type u32 base off))
  (mem-read 8 (wrap 32 (+ base off))))

(defun stage-r16 (base off)
  (declare (type u32 base off))
  (mem-read 16 (wrap 32 (+ base off))))

(defun stage-r32 (base off)
  (declare (type u32 base off))
  (mem-read 32 (wrap 32 (+ base off))))

(defun stage-copy-to-guest (dst-va src-backing n)
  "Copy N bytes from SRC-BACKING in staging memory to guest virtual address DST-VA."
  (declare (type u32 dst-va src-backing n))
  (dotimes (i n)
    (wiiu-write8 (wrap 32 (+ dst-va i)) (mem-read 8 (wrap 32 (+ src-backing i)))))
  nil)

(defun stage-zero-guest (dst-va n)
  (declare (type u32 dst-va n))
  (dotimes (i n)
    (wiiu-write8 (wrap 32 (+ dst-va i)) 0))
  nil)

(defun rpx-guest-range-backing (va len)
  "Return the flat backing address for [VA, VA+LEN) when mapped inside one RAM region, else #xFFFFFFFF."
  (declare (type u32 va len))
  (if (= len 0)
      #xFFFFFFFF
      (let ((end64 (+ (the u64 va) len)))
        (declare (type u64 end64))
        (if (> end64 #x100000000)
            #xFFFFFFFF
            (let ((b0 (ram-backing-addr va))
                  (b1 (ram-backing-addr (wrap 32 (- end64 1)))))
              (declare (type u32 b0 b1))
              (cond ((or (= b0 #xFFFFFFFF) (= b1 #xFFFFFFFF)) #xFFFFFFFF)
                    ((/= (wrap 32 (- b1 b0)) (wrap 32 (1- len))) #xFFFFFFFF)
                    ((and (>= va +code-base+) (< va (+ +code-base+ +code-size+))
                          (> end64 (+ (the u64 +code-base+) +code-size+)))
                     #xFFFFFFFF)
                    ((and (>= va +mem2-base+) (< va (+ +mem2-base+ +mem2-size+))
                          (> end64 (+ (the u64 +mem2-base+) +mem2-size+)))
                     #xFFFFFFFF)
                    (t b0)))))))

(defun rpx-mark-code-range (va len)
  "Notify the recompiler code watch for any bytes written inside the RPX code region."
  (declare (type u32 va len))
  (when (and (> len 0) (>= va +code-base+) (< va (+ +code-base+ +code-size+)))
    (let ((p (logand va #xFFFFFF00))
          (end (wrap 32 (+ va len))))
      (declare (type u32 p end))
      (loop while (< p end) do
        (code-store p)
        (setq p (wrap 32 (+ p 256))))))
  nil)

(defun load-elf32-exec (base size)
  "Load a standard big-endian 32-bit PowerPC ELF32 executable from staging BASE."
  (declare (type u32 base size))
  (let ((entry (stage-r32 base 24))
        (phoff (stage-r32 base 28))
        (phent (stage-r16 base 42))
        (phnum (stage-r16 base 44)))
    (declare (type u32 entry phoff) (type u16 phent phnum))
    (when (or (< phent 32) (> (+ phoff (* phnum phent)) size))
      (return-from load-elf32-exec fmt-e-format))
    (setq *wiiu-sda-base* 0 *wiiu-sda2-base* 0 *wiiu-stack-size* 0
          *wiiu-imports-bound* 0 *wiiu-tramps* 0)
    (dotimes (i phnum)
      (let* ((ph (+ phoff (* i phent)))
             (ptype (stage-r32 base ph))
             (poff (stage-r32 base (+ ph 4)))
             (vaddr (stage-r32 base (+ ph 8)))
             (filesz (stage-r32 base (+ ph 16)))
             (memsz (stage-r32 base (+ ph 20))))
        (declare (type u32 ph ptype poff vaddr filesz memsz))
        (when (and (= ptype 1) (> memsz 0))
          (when (or (> (+ poff filesz) size) (> filesz memsz))
            (return-from load-elf32-exec fmt-e-format))
          (stage-copy-to-guest vaddr (+ base poff) filesz)
          (when (> memsz filesz)
            (stage-zero-guest (wrap 32 (+ vaddr filesz)) (- memsz filesz))))))
    (setq *wiiu-entry* entry *wiiu-image-kind* 1)
    fmt-ok))

(defun rpx-unpack-to-stage (base size sh-off sh-size sh-flags)
  "Return backing address and uncompressed size of a section (inflating SHF_RPL_ZLIB into lib staging)."
  (declare (type u32 base size sh-off sh-size sh-flags))
  (if (= (logand sh-flags +shf-rpl-zlib+) 0)
      (if (> (+ (the u64 sh-off) sh-size) size)
          (values 0 0 fmt-e-format)
          (values (wrap 32 (+ base sh-off)) sh-size fmt-ok))
      (if (or (< sh-size 6) (> (+ (the u64 sh-off) sh-size) size))
          (values 0 0 fmt-e-format)
          (let* ((raw-sz (stage-r32 base sh-off))
                 (dst (stage-alloc raw-sz)))
            (declare (type u32 raw-sz dst))
            (if (= dst 0)
                (values 0 0 fmt-e-inflate)
                (let ((got (zlib-inflate (wrap 32 (+ base sh-off 4)) (- sh-size 4) dst raw-sz)))
                  (declare (type (signed-byte 32) got))
                  (if (< got 0)
                      (values 0 0 fmt-e-inflate)
                      (values dst raw-sz fmt-ok))))))))

(defun rpx-load-progbits (base size saddr sh-off sh-size sh-flags)
  "Load an SHF_ALLOC SHT_PROGBITS section into guest RAM, inflating directly when backed flatly."
  (declare (type u32 base size saddr sh-off sh-size sh-flags))
  (if (= (logand sh-flags +shf-rpl-zlib+) 0)
      (if (> (+ (the u64 sh-off) sh-size) size)
          (values 0 fmt-e-format)
          (let ((ba (rpx-guest-range-backing saddr sh-size)))
            (declare (type u32 ba))
            (when (= ba #xFFFFFFFF)
              (return-from rpx-load-progbits (values 0 fmt-e-format)))
            (stage-copy-to-guest saddr (wrap 32 (+ base sh-off)) sh-size)
            (values sh-size fmt-ok)))
      (if (or (< sh-size 6) (> (+ (the u64 sh-off) sh-size) size))
          (values 0 fmt-e-format)
          (let* ((raw-sz (stage-r32 base sh-off))
                 (ba (rpx-guest-range-backing saddr raw-sz)))
            (declare (type u32 raw-sz ba))
            (cond ((= raw-sz 0) (values 0 fmt-ok))
                  ((= ba #xFFFFFFFF) (values 0 fmt-e-format))
                  (t
                   (let ((got (zlib-inflate (wrap 32 (+ base sh-off 4)) (- sh-size 4) ba raw-sz)))
                     (declare (type (signed-byte 32) got))
                     (if (< got 0)
                         (values 0 fmt-e-inflate)
                         (progn
                           (rpx-mark-code-range saddr raw-sz)
                           (values raw-sz fmt-ok))))))))))

(defun rpx-parse-fileinfo (buf rsz)
  "Read SHT_RPL_FILEINFO (magic CAFE....h) PowerPC EABI SDA bases (r13, r2) and stack size."
  (declare (type u32 buf rsz))
  (when (and (>= rsz 48) (= (ash (mem-read 32 buf) -16) #xCAFE))
    (setq *wiiu-sda-base* (mem-read 32 (wrap 32 (+ buf 36)))
          *wiiu-sda2-base* (mem-read 32 (wrap 32 (+ buf 40)))
          *wiiu-stack-size* (mem-read 32 (wrap 32 (+ buf 44)))))
  nil)

(defun rpx-trampoline (target)
  "Return a 16-byte Cafe OS PowerPC EABI long-branch trampoline (lis/ori r11; mtctr r11; bctr) to TARGET, or 0."
  (declare (type u32 target))
  (dotimes (i *tramp-count*)
    (when (= (aref *tramp-target* i) target)
      (return-from rpx-trampoline (aref *tramp-addr* i))))
  (let ((va *tramp-cursor*))
    (declare (type u32 va))
    (when (or (< va +code-base+)
              (> (+ (the u64 va) 16) (+ (the u64 +code-base+) +code-size+)))
      (return-from rpx-trampoline 0))
    (wiiu-write32 va (logior #x3D600000 (ldb (byte 16 16) target)))         ; lis r11, target@h
    (wiiu-write32 (wrap 32 (+ va 4)) (logior #x616B0000 (ldb (byte 16 0) target))) ; ori r11, r11, target@l
    (wiiu-write32 (wrap 32 (+ va 8)) #x7D6903A6)                            ; mtctr r11
    (wiiu-write32 (wrap 32 (+ va 12)) #x4E800420)                           ; bctr
    (setq *tramp-cursor* (wrap 32 (+ va 16))
          *wiiu-tramps* (+ *wiiu-tramps* 1))
    (when (< *tramp-count* +max-tramps+)
      (setf (aref *tramp-target* *tramp-count*) target
            (aref *tramp-addr* *tramp-count*) va
            *tramp-count* (+ *tramp-count* 1)))
    va))

(defun rpx-apply-rela (shnum rela-buf rela-size target-sec sym-buf sym-size str-buf)
  "Apply SHT_RELA PowerPC relocations for TARGET-SEC."
  (declare (type u32 shnum rela-buf rela-size target-sec sym-buf sym-size str-buf))
  (let ((count (floor rela-size 12))
        (taddr (aref *sec-addr* target-sec)))
    (declare (type u32 count taddr))
    (dotimes (i count fmt-ok)
      (let* ((r (wrap 32 (+ rela-buf (* i 12))))
             (r-off (mem-read 32 r))
             (r-info (mem-read 32 (wrap 32 (+ r 4))))
             (r-add (sext 32 (mem-read 32 (wrap 32 (+ r 8)))))
             (rtype (logand r-info #xFF))
             (sym-idx (ash r-info -8))
             (sym-off (* sym-idx 16)))
        (declare (type u32 r r-off r-info rtype sym-idx sym-off)
                 (type (signed-byte 32) r-add))
        (when (<= (+ sym-off 16) sym-size)
          (let* ((st-name (mem-read 32 (wrap 32 (+ sym-buf sym-off))))
                 (st-val (mem-read 32 (wrap 32 (+ sym-buf sym-off 4))))
                 (st-shndx (mem-read 16 (wrap 32 (+ sym-buf sym-off 14))))
                 (sym-addr 0)
                 (patch-addr (if (>= r-off taddr) r-off (wrap 32 (+ taddr r-off)))))
            (declare (type u32 st-name st-val patch-addr sym-addr) (type u16 st-shndx))
            (cond ((and (< st-shndx shnum) (= (aref *sec-type* st-shndx) +sht-rpl-imports+))
                   (let ((imp-flags (aref *sec-flags* st-shndx)))
                     (declare (type u32 imp-flags))
                     (setq sym-addr
                           (if (and (/= (logand imp-flags +shf-alloc+) 0)
                                    (= (logand imp-flags +shf-execinstr+) 0))
                               (cafe-register-data-import (wrap 32 (+ str-buf st-name)))
                               (cafe-register-import (wrap 32 (+ str-buf st-name))))
                           *wiiu-imports-bound* (+ *wiiu-imports-bound* 1))))
                  ((and (< st-shndx shnum) (/= (aref *sec-addr* st-shndx) 0))
                   (setq sym-addr (if (>= st-val (aref *sec-addr* st-shndx))
                                      st-val
                                      (wrap 32 (+ (aref *sec-addr* st-shndx) st-val)))))
                  (t (setq sym-addr st-val)))
            (let ((val (wrap 32 (+ sym-addr r-add))))
              (declare (type u32 val))
              (case rtype
                (#.+r-ppc-addr32+
                 (wiiu-write32 patch-addr val))
                (#.+r-ppc-addr16-lo+
                 (wiiu-write16 patch-addr (ldb (byte 16 0) val)))
                (#.+r-ppc-addr16-hi+
                 (wiiu-write16 patch-addr (ldb (byte 16 16) val)))
                (#.+r-ppc-addr16-ha+
                 (let ((hi (ldb (byte 16 16) (wrap 32 (+ val #x8000)))))
                   (declare (type u16 hi))
                   (wiiu-write16 patch-addr hi)))
                (#.+r-ppc-rel24+
                 (let* ((d (sext 32 (wrap 32 (- val patch-addr))))
                        (dest val))
                   (declare (type (signed-byte 32) d) (type u32 dest))
                   (when (or (< d #x-02000000) (> d #x01FFFFFC))
                     (setq dest (rpx-trampoline val))
                     (when (= dest 0) (return-from rpx-apply-rela fmt-e-format))
                     (setq d (sext 32 (wrap 32 (- dest patch-addr))))
                     (when (or (< d #x-02000000) (> d #x01FFFFFC))
                       (return-from rpx-apply-rela fmt-e-format)))
                   (let* ((old (wiiu-read32 patch-addr))
                          (nw (logior (logand old #xFC000003) (logand (wrap 32 d) #x03FFFFFC))))
                     (declare (type u32 old nw))
                     (wiiu-write32 patch-addr nw))))
                (#.+r-ppc-dtpmod32+
                 (wiiu-write32 patch-addr 1))
                (#.+r-ppc-dtprel32+
                 ;; DTPREL32 is a TLS-section-relative offset, never section virtual base + offset [WUT]
                 (let* ((tbase (if (< st-shndx shnum) (aref *sec-addr* st-shndx) 0))
                        (toff (if (and (/= tbase 0) (>= st-val tbase))
                                  (wrap 32 (- st-val tbase))
                                  st-val)))
                   (declare (type u32 tbase toff))
                   (wiiu-write32 patch-addr (wrap 32 (+ toff r-add)))))
                (#.+r-ppc-ghs-rel16-lo+
                 (let ((delta (wrap 32 (- val patch-addr))))
                   (declare (type u32 delta))
                   (wiiu-write16 patch-addr (ldb (byte 16 0) delta))))
                (#.+r-ppc-ghs-rel16-hi+
                 (let ((delta (wrap 32 (- val patch-addr))))
                   (declare (type u32 delta))
                   (wiiu-write16 patch-addr (ldb (byte 16 16) delta))))
                (#.+r-ppc-ghs-rel16-ha+
                 (let ((delta (wrap 32 (- val patch-addr))))
                   (declare (type u32 delta))
                   (wiiu-write16 patch-addr (ldb (byte 16 16) (wrap 32 (+ delta #x8000))))))))))))))

(defun load-rpx (base size)
  "Load a Cafe OS RPX/RPL image from staging BASE."
  (declare (type u32 base size))
  (let ((entry (stage-r32 base 24))
        (shoff (stage-r32 base 32))
        (shent (stage-r16 base 46))
        (shnum (stage-r16 base 48))
        (sym-sec 0)
        (str-sec 0)
        (saved-stage *stage-top*))
    (declare (type u32 entry shoff sym-sec str-sec saved-stage) (type u16 shent shnum))
    (when (or (< shent 40) (= shnum 0) (> shnum +max-sections+) (> (+ shoff (* shnum shent)) size))
      (return-from load-rpx fmt-e-format))
    (setq *wiiu-imports-bound* 0 *wiiu-sda-base* 0 *wiiu-sda2-base* 0 *wiiu-stack-size* 0
          *wiiu-code-end* +code-base+ *tramp-cursor* +code-base+ *tramp-count* 0 *wiiu-tramps* 0)
    (dotimes (i +max-sections+)
      (setf (aref *sec-off* i) 0 (aref *sec-fsize* i) 0 (aref *sec-flags* i) 0
            (aref *sec-buf* i) 0 (aref *sec-size* i) 0 (aref *sec-addr* i) 0
            (aref *sec-type* i) 0 (aref *sec-info* i) 0))
    ;; Pass 1: parse FILEINFO, load ALLOC PROGBITS/NOBITS directly into guest RAM, keep SYMTAB/STRTAB
    (dotimes (i shnum)
      (let* ((sh (+ shoff (* i shent)))
             (stype (stage-r32 base (+ sh 4)))
             (sflags (stage-r32 base (+ sh 8)))
             (saddr (stage-r32 base (+ sh 12)))
             (soff (stage-r32 base (+ sh 16)))
             (ssize (stage-r32 base (+ sh 20)))
             (slink (stage-r32 base (+ sh 24)))
             (sinfo (stage-r32 base (+ sh 28))))
        (declare (type u32 sh stype sflags saddr soff ssize slink sinfo))
        (setf (aref *sec-off* i) soff
              (aref *sec-fsize* i) ssize
              (aref *sec-flags* i) sflags
              (aref *sec-addr* i) saddr
              (aref *sec-type* i) stype
              (aref *sec-info* i) sinfo)
        (cond ((= stype +sht-nobits+)
               (when (and (/= (logand sflags +shf-alloc+) 0) (> ssize 0))
                 (when (= (rpx-guest-range-backing saddr ssize) #xFFFFFFFF)
                   (setq *stage-top* saved-stage)
                   (return-from load-rpx fmt-e-format))
                 (stage-zero-guest saddr ssize)))
              ((= stype +sht-rpl-fileinfo+)
               (when (> ssize 0)
                 (let ((fi-top *stage-top*))
                   (declare (type u32 fi-top))
                   (multiple-value-bind (buf rsz err) (rpx-unpack-to-stage base size soff ssize sflags)
                     (declare (type u32 buf rsz) (type (signed-byte 32) err))
                     (when (/= err fmt-ok)
                       (setq *stage-top* saved-stage)
                       (return-from load-rpx err))
                     (rpx-parse-fileinfo buf rsz)
                     (setq *stage-top* fi-top)))))
              ((and (= stype +sht-progbits+) (/= (logand sflags +shf-alloc+) 0) (> ssize 0))
               (multiple-value-bind (rsz err) (rpx-load-progbits base size saddr soff ssize sflags)
                 (declare (type u32 rsz) (type (signed-byte 32) err))
                 (when (/= err fmt-ok)
                   (setq *stage-top* saved-stage)
                   (return-from load-rpx err))
                 (setf (aref *sec-size* i) rsz)
                 (when (/= (logand sflags (logior +shf-tls+ +shf-rpl-tls+)) 0)
                   (cafe-set-tls-template saddr rsz))
                 (when (and (>= saddr +code-base+) (< saddr (+ +code-base+ +code-size+)))
                   (let ((end (wrap 32 (+ saddr rsz))))
                     (declare (type u32 end))
                     (when (> end *wiiu-code-end*)
                       (setq *wiiu-code-end* end))))))
              ((and (or (= stype +sht-symtab+) (= stype +sht-strtab+)) (> ssize 0))
               (multiple-value-bind (buf rsz err) (rpx-unpack-to-stage base size soff ssize sflags)
                 (declare (type u32 buf rsz) (type (signed-byte 32) err))
                 (when (/= err fmt-ok)
                   (setq *stage-top* saved-stage)
                   (return-from load-rpx err))
                 (setf (aref *sec-buf* i) buf (aref *sec-size* i) rsz)
                 (when (= stype +sht-symtab+)
                   (setq sym-sec i str-sec slink)))))))
    ;; Pass 2: stream SHT_RELA sections one at a time, placing R_PPC_REL24 trampolines after loaded code
    (setq *tramp-cursor* (logand (+ *wiiu-code-end* 15) #xFFFFFFF0))
    (when (and (> sym-sec 0) (< str-sec shnum))
      (let ((sym-buf (aref *sec-buf* sym-sec))
            (sym-sz (aref *sec-size* sym-sec))
            (str-buf (aref *sec-buf* str-sec)))
        (declare (type u32 sym-buf sym-sz str-buf))
        (dotimes (i shnum)
          (when (and (= (aref *sec-type* i) +sht-rela+) (> (aref *sec-fsize* i) 0))
            (let ((target (aref *sec-info* i))
                  (rela-top *stage-top*))
              (declare (type u32 target rela-top))
              (when (< target shnum)
                (multiple-value-bind (rbuf rsz err)
                    (rpx-unpack-to-stage base size (aref *sec-off* i) (aref *sec-fsize* i) (aref *sec-flags* i))
                  (declare (type u32 rbuf rsz) (type (signed-byte 32) err))
                  (when (/= err fmt-ok)
                    (setq *stage-top* saved-stage)
                    (return-from load-rpx err))
                  (let ((aerr (rpx-apply-rela shnum rbuf rsz target sym-buf sym-sz str-buf)))
                    (declare (type (signed-byte 32) aerr))
                    (setq *stage-top* rela-top)
                    (when (/= aerr fmt-ok)
                      (setq *stage-top* saved-stage)
                      (return-from load-rpx aerr))))))))))
    (setq *stage-top* saved-stage
          *wiiu-entry* entry
          *wiiu-image-kind* 2)
    fmt-ok))

(defun wiiu-wud-load-rpx ()
  "Extract /code/*.rpx from the mounted WUD/WUX disc into staging memory and load it -> fmt-ok or error."
  (let ((ent (wiiu-wud-find-rpx)))
    (declare (type s32 ent))
    (when (< ent 0) (return-from wiiu-wud-load-rpx fmt-e-format))
    (let* ((sz (wiiu-wud-file-size (wrap 32 ent)))
           (top *stage-top*)
           (buf (stage-alloc sz)))
      (declare (type u32 sz top buf))
      (when (or (< sz 52) (= buf 0))
        (setq *stage-top* top)
        (return-from wiiu-wud-load-rpx fmt-e-inflate))
      (let ((got (wiiu-wud-read-file (wrap 32 ent) 0 buf sz)))
        (declare (type u32 got))
        (if (< got sz)
            (progn (setq *stage-top* top) fmt-e-format)
            (let ((err (wiiu-load-bytes buf sz)))
              (declare (type s32 err))
              (setq *stage-top* top)
              err))))))

(defun wiiu-load-bytes (base size)
  "Load a Cafe OS RPX/RPL, big-endian PowerPC ELF32, or staged WUX0 disc image from BASE."
  (declare (type u32 base size))
  (cond ((< size 32) fmt-e-format)
        ((= (wud-le32 base) +wux0-magic+)
         (let ((err (wiiu-wud-mount-bytes base size)))
           (declare (type s32 err))
           (if (/= err fmt-ok) err (wiiu-wud-load-rpx))))
        ((< size 52) fmt-e-format)
        ((/= (stage-r32 base 0) +elf32-magic+) fmt-e-format)
        ((or (/= (stage-r8 base 4) 1) (/= (stage-r8 base 5) 2) (/= (stage-r16 base 18) +em-ppc+))
         fmt-e-unsupported)
        (t
         (let ((etype (stage-r16 base 16)))
           (declare (type u16 etype))
           (cond ((= etype +et-cafe-rpl+) (load-rpx base size))
                 ((= etype +et-exec+) (load-elf32-exec base size))
                 (t fmt-e-unsupported))))))

(defun wiiu-load-file (path-arg)
  "Read RPX/RPL, ELF32, or WUD/WUX0 disc image from CLI arg PATH-ARG and load it."
  (declare (type u32 path-arg))
  (stage-reset)
  (let* ((path (stage-alloc 4096))
         (plen (if (= path 0) 0 (wrap 32 (max 0 (host-arg path-arg path 4096))))))
    (declare (type u32 path plen))
    (when (> plen 0)
      (let ((fd (host-file-open path plen)))
        (declare (type s32 fd))
        (when (>= fd 0)
          (let* ((hdr (stage-alloc 4))
                 (got (if (/= hdr 0) (host-file-read (wrap 32 fd) 0 hdr 4) 0))
                 (magic-be (if (= got 4) (stage-r32 hdr 0) 0)))
            (declare (type u32 hdr magic-be) (type s64 got))
            (host-file-close (wrap 32 fd))
            (when (and (= got 4) (/= magic-be +elf32-magic+))
              (let ((err (wiiu-wud-mount-file path plen)))
                (declare (type s32 err))
                (return-from wiiu-load-file
                  (if (/= err fmt-ok) err (wiiu-wud-load-rpx))))))))))
  (stage-reset)
  (let ((buf 0))
    (declare (type u32 buf))
    (arg-file-load (size path-arg (setq buf (stage-alloc (wrap 32 size))) 52 stage-size) "wiiu" "the executable"
      (if (= buf 0) fmt-e-inflate (wiiu-load-bytes buf size)))))

(defun init-espresso-core (cpu pir)
  (declare (type ppu cpu) (type u32 pir))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0 (aref (ppu-fpr cpu) i) 0 (aref (ppu-ps1 cpu) i) 0))
  (dotimes (i 1024) (setf (aref (ppu-spr cpu) i) 0))
  (dotimes (i 16) (setf (aref (ppu-sr cpu) i) 0))
  (setf (ppu-cr cpu) 0 (ppu-lr cpu) (cafe-thunk-addr +cafe-exit+) (ppu-ctr cpu) 0
        (ppu-xer cpu) 0 (ppu-fpscr cpu) 0 (ppu-pc cpu) *wiiu-entry* (ppu-npc cpu) *wiiu-entry*
        (ppu-reserve-valid cpu) 0 (ppu-exc cpu) 0
        ;; MSR: FP=1 (bit 13), ME=1 (bit 12), EE=1 (bit 15); HID2: LSQE|WPE|PSE (paired singles enabled by Cafe OS)
        (ppu-msr cpu) #x0000B000 (ppu-hid2 cpu) #xE0000000
        (ppu-tbo cpu) 0 (ppu-dec-tb cpu) 0
        (aref (ppu-spr cpu) +spr-pir+) pir
        (aref (ppu-spr cpu) +spr-upir+) pir
        (aref (ppu-gpr cpu) 1) (- +default-stack+ (* pir #x40000))
        (aref (ppu-gpr cpu) 2) *wiiu-sda2-base*
        (aref (ppu-gpr cpu) 13) *wiiu-sda-base*)
  nil)

(defun wiiu-boot ()
  "Initialise all three Espresso cores (PIR 0, 1, 2) and start on Core 1 at *wiiu-entry*."
  (init-espresso-core *core0* 0)
  (init-espresso-core *core1* 1)
  (init-espresso-core *core2* 2)
  (wiiu-select-core 1)
  nil)
