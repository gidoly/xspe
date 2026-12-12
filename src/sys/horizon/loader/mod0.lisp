;;;; mod0.lisp - a module's MOD0 header and its ELF dynamic table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MOD0 (Switchbrew "NSO", "MOD"): the u32 at offset 4 of the module is the
;;;; offset of its MOD0 header: "MOD0", then the dynamic table, the BSS start
;;;; and end, the .eh_frame_hdr start and end and the module object, each a
;;;; signed 32-bit offset from MOD0. A module without one (small homebrew)
;;;; has no dynamic table. The BSS end alone may be read unsigned: a module
;;;; of several GiB puts it more than 2 GiB past MOD0 (ScarletNX's loader.c,
;;;; mod0_field).
;;;;
;;;; The dynamic table ([ELF] "Dynamic Section", 16-byte entries, ended by
;;;; DT_NULL) gives offsets from the module's base: the first of each tag
;;;; counts. The symbol count is DT_HASH's chain count, else the end of
;;;; DT_GNU_HASH's last chain, else the room between the symbol table and the
;;;; string table after it (ScarletNX's symbol_count).

(in-package :sys.horizon)

(defconstant dt-null 0)
(defconstant dt-pltrelsz 2)
(defconstant dt-hash 4)
(defconstant dt-strtab 5)
(defconstant dt-symtab 6)
(defconstant dt-rela 7)
(defconstant dt-relasz 8)
(defconstant dt-strsz 10)
(defconstant dt-init 12)
(defconstant dt-fini 13)
(defconstant dt-rel 17)
(defconstant dt-relsz 18)
(defconstant dt-pltrel 20)
(defconstant dt-jmprel 23)
(defconstant dt-init-array 25)
(defconstant dt-fini-array 26)
(defconstant dt-init-arraysz 27)
(defconstant dt-fini-arraysz 28)
(defconstant dt-relrsz 35)
(defconstant dt-relr 36)
(defconstant dt-gnu-hash #x6FFFFEF5)
(defconstant +sym-size+ 24)

;; MOD0's field at AT from MOD0, a signed offset (UNSIGNED-OK: a negative one
;; past the module's start is read unsigned; returns #xFFFFFFFFFFFFFFFF when a signed
;; displacement points before the module base)
(defun mod0-field (base mod0 at unsigned-ok)
  (declare (type u64 base mod0 at) (type u8 unsigned-ok))
  (let ((raw (wr32 (+ base mod0 at))))
    (if (not (logbitp 31 raw))
        (+ mod0 raw)
        (let ((mag (- #x100000000 raw)))
          (declare (type u64 mag))
          (cond ((<= mag mod0) (- mod0 mag))
                ((/= unsigned-ok 0) (+ mod0 raw))
                (t #xFFFFFFFFFFFFFFFF))))))

(defun gnu-hash-count (base h image)
  "the symbol count of DT_GNU_HASH at offset H: past the last chain's end, guarded against IMAGE bytes"
  (declare (type u64 base h image))
  (if (> (+ h 16) image)
      0
      (let* ((nbuckets (wr32 (+ base h))) (symoffset (wr32 (+ base h 4))) (bloom (wr32 (+ base h 8)))
             (buckets (+ h 16 (* 8 bloom))) (chains (+ buckets (* 4 nbuckets))) (last 0))
        (declare (type u64 last))
        (if (> (+ buckets (* 4 nbuckets)) image)
            0
            (progn
              (dotimes (i nbuckets) (setq last (max last (wr32 (+ base buckets (* 4 i))))))
              (cond ((= last 0) symoffset)
                    ((< last symoffset) 0)
                    (t (let ((found nil))
                         (loop while (and (not found) (<= (+ chains (* 4 (- last symoffset)) 4) image)) do
                           (if (/= (logand (wr32 (+ base chains (* 4 (- last symoffset)))) 1) 0)
                               (setq found t)
                               (setq last (+ last 1))))
                         (if found (+ last 1) 0)))))))))

(defun mod0-read (m)
  "read module M's MOD0 and dynamic table into its row -> FMT-OK or FMT-E-FORMAT"
  (declare (type u32 m))
  (let* ((base (aref *mod-base* m))
         (image (max (+ (aref *mod-text* m) (aref *mod-text-size* m))
                     (+ (aref *mod-ro* m) (aref *mod-ro-size* m))
                     (+ (aref *mod-data* m) (aref *mod-data-size* m))))
         (mod0 (wr32 (+ base 4))) (hash 0) (gnu 0))
    (declare (type u64 hash gnu))
    (if (or (> (+ mod0 #x18) image) (not (= (wr32 (+ base mod0)) #x30444F4D)))   ; "MOD0"
        fmt-ok
        (let ((dyn (mod0-field base mod0 4 0))
              (bss-s (mod0-field base mod0 8 0))
              (bss-e (mod0-field base mod0 12 1))
              (eh-s (mod0-field base mod0 16 0))
              (eh-e (mod0-field base mod0 20 0)))
          (declare (type u64 dyn bss-s bss-e eh-s eh-e))
          (setf (aref *mod-mod0* m) mod0
                (aref *mod-dynamic* m) dyn
                (aref *mod-bss-start* m) bss-s
                (aref *mod-bss-end* m) bss-e
                (aref *mod-eh-start* m) eh-s
                (aref *mod-eh-end* m) eh-e)
          ;; UNVERIFIED: derived from ScarletNX loader.c (read_mod0) — validate BSS and .eh_frame_hdr bounds
          (if (or (>= dyn image) (> bss-s bss-e) (> bss-e (aref *mod-size* m))
                  (> eh-s eh-e) (> eh-e image))
              fmt-e-format
              (let ((e (+ base dyn)) (seen 0))
                (declare (type u64 e seen))
                (loop
                  (let ((tag (wr64 e)) (v (wr64 (+ e 8))))
                    (when (or (= tag dt-null) (>= (- e base) image)) (return))
                    ;; the first of each tag counts: SEEN has a bit for each tag below 64
                    (when (or (>= tag 64) (not (logbitp tag seen)))
                      (when (< tag 64) (setq seen (logior seen (ash 1 tag))))
                      (cond ((= tag dt-hash) (setq hash (+ v 1)))
                            ((= tag dt-strtab) (setf (aref *mod-strtab* m) v))
                            ((= tag dt-symtab) (setf (aref *mod-symtab* m) v))
                            ((= tag dt-strsz) (setf (aref *mod-strsz* m) v))
                            ((= tag dt-rela) (setf (aref *mod-rela* m) v))
                            ((= tag dt-relasz) (setf (aref *mod-relasz* m) v))
                            ((= tag dt-rel) (setf (aref *mod-rel* m) v))
                            ((= tag dt-relsz) (setf (aref *mod-relsz* m) v))
                            ((= tag dt-relr) (setf (aref *mod-relr* m) v))
                            ((= tag dt-relrsz) (setf (aref *mod-relrsz* m) v))
                            ((= tag dt-jmprel) (setf (aref *mod-jmprel* m) v))
                            ((= tag dt-pltrelsz) (setf (aref *mod-pltrelsz* m) v))
                            ((= tag dt-pltrel) (setf (aref *mod-pltrel* m) v))
                            ((= tag dt-init) (setf (aref *mod-init* m) v))
                            ((= tag dt-fini) (setf (aref *mod-fini* m) v))
                            ((= tag dt-init-array) (setf (aref *mod-init-array* m) v))
                            ((= tag dt-init-arraysz) (setf (aref *mod-init-arraysz* m) v))
                            ((= tag dt-fini-array) (setf (aref *mod-fini-array* m) v))
                            ((= tag dt-fini-arraysz) (setf (aref *mod-fini-arraysz* m) v))
                            ((and (= tag dt-gnu-hash) (= gnu 0)) (setq gnu (+ v 1)))))
                    (setq e (+ e 16))))
                (setf (aref *mod-nsyms* m)
                      (cond ((and (/= hash 0) (<= (+ (- hash 1) 8) image)) (wr32 (+ base (- hash 1) 4)))
                            ((/= gnu 0) (gnu-hash-count base (- gnu 1) image))
                            ((> (aref *mod-strtab* m) (aref *mod-symtab* m))
                             (floor (- (aref *mod-strtab* m) (aref *mod-symtab* m)) +sym-size+))
                            (t 0)))
                fmt-ok))))))
