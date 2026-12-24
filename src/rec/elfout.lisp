;;;; elfout.lisp - an ELF64 relocatable object for x86-64 or AArch64, written into guest memory: code, data, symbols,
;;;; relocations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ahead-of-time output's object file (Liz's C1 (b) on #214: our own
;;;; writer, no assembler): what the cbcx86 pair's code becomes so that the
;;;; system's linker puts it beside the resolutes. One object has .text,
;;;; .data and .bss, a symbol table and the relocations of .text and .data,
;;;; and, where it has unwind tables, .eh_frame, .gcc_except_table and the
;;;; relocations of .eh_frame
;;;; ([ELF64] the System V ABI's gABI, and its AMD64 supplement [X86PSABI] or
;;;; the Arm ELF for the Arm 64-bit Architecture [AAELF64] for the relocation
;;;; types).
;;;;
;;;;   (elf-reset text data strtab text-room data-room strtab-room machine)
;;;;                                        an empty object, its .text, .data and
;;;;                                        string table built in guest memory at
;;;;                                        those addresses, each with its room,
;;;;                                        for MACHINE (+em-x86-64+, +em-aarch64+)
;;;;   (elf-text-byte b) (elf-data-byte b)  append a byte -> its offset
;;;;   (elf-bss n align)                    N zeroed bytes at ALIGN -> their offset
;;;;   (elf-eh-byte b) (elf-lsda-byte b)    append a byte to .eh_frame, to
;;;;                                        .gcc_except_table -> its offset; their
;;;;                                        sections are +elf-eh+ and +elf-lsda+
;;;;   (elf-symbol name len section value size kind global)
;;;;                                        the LEN bytes at guest address NAME its
;;;;                                        name -> its index: SECTION +elf-text+,
;;;;                                        +elf-data+, +elf-bss+ or +elf-undef+
;;;;                                        (a name another object defines: the
;;;;                                        host's); KIND +elf-func+ or +elf-object+
;;;;   (elf-reloc section offset symbol type addend)
;;;;                                        at OFFSET of SECTION (+elf-text+ or
;;;;                                        +elf-data+): +r-x86-64-64+ the symbol's
;;;;                                        address + ADDEND in 8 bytes,
;;;;                                        +r-x86-64-plt32+ a call's 4 bytes,
;;;;                                        +r-x86-64-pc32+ a relative address's;
;;;;                                        AArch64's +r-aarch64-abs64+, a BL's
;;;;                                        +r-aarch64-call26+, an ADRP's page
;;;;                                        +r-aarch64-adr-prel-pg-hi21+ and the
;;;;                                        ADD after it +r-aarch64-add-abs-lo12-nc+
;;;;   (elf-write ea room)                  the object at guest address EA, in ROOM
;;;;                                        bytes -> its size
;;;;
;;;; Every count has its room: the caller's for the bytes, a fixed one for the
;;;; symbols and relocations (+elf-max-...+). Past it nothing more is stored, but
;;;; the count goes on, so that elf-write says once, for each room that was too
;;;; small and for the object's own, what was needed and the room, writes nothing
;;;; and answers 0.

(defpackage :elfout
  (:use :cl :core)
  (:export #:elf-eh-byte #:elf-lsda-byte #:elf-eh-put4 #:+elf-eh+ #:+elf-lsda+ #:*elf-neh* #:*elf-nlsda*
           #:elf-reset #:elf-set-format #:elf-text-byte #:elf-data-byte #:elf-bss #:elf-symbol #:elf-reloc #:elf-write #:elf-exec-write
           #:coff-write #:pe-exec-write #:pe-import-lib-add #:macho-write #:elf-arch-fact
           #:+elf-text+ #:+elf-data+ #:+elf-bss+ #:+elf-undef+ #:+elf-func+ #:+elf-object+
           #:+r-x86-64-64+ #:+r-x86-64-pc32+ #:+r-x86-64-plt32+ #:+r-aarch64-abs64+ #:+r-aarch64-call26+
           #:+r-aarch64-jump26+ #:+r-aarch64-adr-prel-pg-hi21+ #:+r-aarch64-add-abs-lo12-nc+
           #:+r-riscv-64+ #:+r-riscv-call-plt+ #:+r-riscv-pcrel-hi20+ #:+r-riscv-pcrel-lo12-i+
           #:+r-ppc64-addr64+ #:+r-ppc64-rel24+ #:+r-ppc64-rel16-lo+ #:+r-ppc64-rel16-ha+
           #:+em-x86-64+ #:+em-aarch64+ #:+em-riscv+ #:+em-ppc64+
           #:*elf-ntext* #:*elf-ndata*
           #:dwarf-active-p #:dwarf-reset #:dwarf-parse-trailer #:dwarf-record-block
           #:dwarf-record-func #:dwarf-append-exe #:dwarf-append-so))

(in-package :elfout)

(defconstant +elf-text+ 1)
(defconstant +elf-data+ 2)
(defconstant +elf-bss+ 3)
(defconstant +elf-undef+ 0)
(defconstant +elf-eh+ 10 "the section .eh_frame")
(defconstant +elf-lsda+ 11 "the section .gcc_except_table")
(defconstant +elf-eh-room+ (ash 1 23) "the bytes .eh_frame may take, and .gcc_except_table")
(defconstant +elf-func+ 2)
(defconstant +elf-object+ 1)
(defconstant +r-x86-64-64+ 1)
(defconstant +r-x86-64-pc32+ 2)
(defconstant +r-x86-64-plt32+ 4)
(defconstant +r-aarch64-abs64+ 257)
(defconstant +r-aarch64-adr-prel-pg-hi21+ 275)
(defconstant +r-aarch64-add-abs-lo12-nc+ 277)
(defconstant +r-aarch64-jump26+ 282)
(defconstant +r-aarch64-call26+ 283)
(defconstant +r-riscv-64+ 2)
(defconstant +r-riscv-call-plt+ 19)
(defconstant +r-riscv-pcrel-hi20+ 23)
(defconstant +r-riscv-pcrel-lo12-i+ 24)
(defconstant +r-ppc64-rel24+ 10)
(defconstant +r-ppc64-addr64+ 38)
(defconstant +r-ppc64-rel16-lo+ 250)
(defconstant +r-ppc64-rel16-ha+ 252)
(defconstant +em-ppc64+ 21)
(defconstant +em-x86-64+ 62)
(defconstant +em-aarch64+ 183)
(defconstant +em-riscv+ 243)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun elf-arch-fact (host key)
    "the ELF64 fact KEY of recompiler host HOST (derived from core:defabi-relocs via core:abi-of-host)"
    (core:abi-reloc-elf (core:abi-of-host host) key)))

(defconstant +elf-max-syms+ (ash 1 17))
(defconstant +elf-max-relocs+ (ash 1 20))

(defmacro declare-elf-tables ()
  `(declaim (type u64 *elf-text* *elf-data* *elf-strtab* *elf-text-room* *elf-data-room* *elf-strtab-room*
                  *elf-ntext* *elf-ndata* *elf-nstrtab*)
            (type u32 *elf-nbss* *elf-bss-align* *elf-nsyms* *elf-nrel* *elf-flags*)
            (type u16 *elf-machine*) (type u8 *elf-class* *elf-be*)
            (type (simple-array u32 (,+elf-max-syms+)) *elf-sym-name* *elf-sym-file*)
            (type (simple-array u8 (,+elf-max-syms+)) *elf-sym-info* *elf-sym-sec*)
            (type (simple-array u64 (,+elf-max-syms+)) *elf-sym-value* *elf-sym-size*)
            (type (simple-array u32 (,+elf-max-relocs+)) *elf-rel-sym*)
            (type (simple-array u16 (,+elf-max-relocs+)) *elf-rel-type*)
            (type (simple-array u8 (,+elf-max-relocs+)) *elf-rel-sec*)
            (type (simple-array u64 (,+elf-max-relocs+)) *elf-rel-offset* *elf-rel-addend*)
            (type u64 *elf-neh* *elf-nlsda*) (type (simple-array u8 (,+elf-eh-room+)) *elf-eh* *elf-lsda*)))
(declare-elf-tables)
(defparameter *elf-eh* (make-array +elf-eh-room+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *elf-lsda* (make-array +elf-eh-room+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *elf-neh* 0)
(defparameter *elf-nlsda* 0)
(defparameter *elf-text* 0 "the guest address where .text is built")
(defparameter *elf-data* 0 "where .data is")
(defparameter *elf-strtab* 0 "where the string table is")
(defparameter *elf-text-room* 0 "the bytes .text may take from *elf-text*")
(defparameter *elf-data-room* 0)
(defparameter *elf-strtab-room* 0)
(defparameter *elf-ntext* 0)
(defparameter *elf-ndata* 0)
(defparameter *elf-nbss* 0)
(defparameter *elf-bss-align* 1)
(defparameter *elf-nstrtab* 1)
(defparameter *elf-nsyms* 1)
(defparameter *elf-nrel* 0)
(defparameter *elf-machine* +em-x86-64+ "the object's e_machine, and the executable's (elfexe.lisp)")
(defparameter *elf-class* 2 "ELF EI_CLASS: 1 = ELF32, 2 = ELF64")
(defparameter *elf-be* 0 "ELF EI_DATA: 0 = little-endian (ELFDATA2LSB), 1 = big-endian (ELFDATA2MSB)")
(defparameter *elf-flags* 0 "ELF header e_flags, derived from DEFABI-RELOCS")
(declaim (type u8 *elf-failed*))
(defparameter *elf-failed* 0 "1 once something did not fit: elf-write says what and refuses the object")
(defparameter *elf-sym-name* (make-array +elf-max-syms+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *elf-sym-info* (make-array +elf-max-syms+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *elf-sym-sec* (make-array +elf-max-syms+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *elf-sym-value* (make-array +elf-max-syms+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *elf-sym-size* (make-array +elf-max-syms+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *elf-rel-offset* (make-array +elf-max-relocs+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *elf-rel-sym* (make-array +elf-max-relocs+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *elf-rel-type* (make-array +elf-max-relocs+ :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *elf-rel-sec* (make-array +elf-max-relocs+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *elf-rel-addend* (make-array +elf-max-relocs+ :element-type '(unsigned-byte 64) :initial-element 0))

(defun elf-full (what n room)
  "WHAT needed N, and its room is ROOM: said once, by elf-write, when N is past it"
  (declare (type string what) (type u64 n room))
  (when (> n room)
    (host-write-string "elfout: ")
    (host-write-string what)
    (host-write-string " needed ")
    (host-write-udec n)
    (host-write-string ", past their room of ")
    (host-write-udec room)
    (host-newline))
  nil)

(defun elf-reset (text data strtab text-room data-room strtab-room machine)
  (declare (type u64 text data strtab text-room data-room strtab-room) (type u16 machine))
  (setq *elf-machine* machine *elf-class* 2 *elf-be* 0 *elf-flags* 0)
  (setq *elf-text* text *elf-data* data *elf-strtab* strtab
        *elf-text-room* text-room *elf-data-room* data-room *elf-strtab-room* strtab-room)
  (setq *elf-ntext* 0 *elf-ndata* 0 *elf-nbss* 0 *elf-bss-align* 1 *elf-nstrtab* 1 *elf-nsyms* 1 *elf-nrel* 0
        *elf-failed* 0 *elf-neh* 0 *elf-nlsda* 0)
  (mem-write 8 *elf-strtab* 0)
  nil)

(defun elf-set-format (elf-class big-endian flags)
  "configure ELF class (1 = ELF32, 2 = ELF64), byte order (0 = LE, 1 = BE), and e_flags from ABI facts"
  (declare (type u8 elf-class big-endian) (type u32 flags))
  (setq *elf-class* elf-class *elf-be* big-endian *elf-flags* flags)
  nil)

(defun elf-text-byte (b)
  (declare (type u8 b))
  (if (< *elf-ntext* *elf-text-room*)
      (mem-write 8 (+ *elf-text* *elf-ntext*) b)
      (setq *elf-failed* 1))
  (setq *elf-ntext* (+ *elf-ntext* 1))
  (- *elf-ntext* 1))

(defun elf-data-byte (b)
  (declare (type u8 b))
  (if (< *elf-ndata* *elf-data-room*)
      (mem-write 8 (+ *elf-data* *elf-ndata*) b)
      (setq *elf-failed* 1))
  (setq *elf-ndata* (+ *elf-ndata* 1))
  (- *elf-ndata* 1))

(defun elf-eh-byte (b)
  (declare (type u8 b))
  (if (< *elf-neh* +elf-eh-room+) (setf (aref *elf-eh* *elf-neh*) b) (setq *elf-failed* 1))
  (setq *elf-neh* (+ *elf-neh* 1))
  (- *elf-neh* 1))

(defun elf-be-p ()
  "true when the configured ELF object is big-endian (ELFDATA2MSB)"
  (/= *elf-be* 0))

(defun elf-eh-put4 (at v)
  "the 4 bytes of .eh_frame at AT, written before, get V"
  (declare (type u64 at) (type u32 v))
  (when (<= (+ at 4) +elf-eh-room+)
    (if (elf-be-p)
        (dotimes (i 4) (setf (aref *elf-eh* (+ at i)) (ldb (byte 8 (* 8 (- 3 i))) v)))
        (dotimes (i 4) (setf (aref *elf-eh* (+ at i)) (ldb (byte 8 (* 8 i)) v)))))
  nil)

(defun elf-lsda-byte (b)
  (declare (type u8 b))
  (if (< *elf-nlsda* +elf-eh-room+) (setf (aref *elf-lsda* *elf-nlsda*) b) (setq *elf-failed* 1))
  (setq *elf-nlsda* (+ *elf-nlsda* 1))
  (- *elf-nlsda* 1))

(defun elf-bss (n align)
  (declare (type u32 n align))
  (let ((at (* align (ceiling *elf-nbss* align))))
    (setq *elf-nbss* (+ at n) *elf-bss-align* (max *elf-bss-align* align))
    at))

(defun elf-string (ea len)
  "the LEN bytes at guest address EA and a zero into the string table -> their offset"
  (declare (type u64 ea) (type u32 len))
  (let ((at *elf-nstrtab*))
    (if (> (+ at len 1) *elf-strtab-room*)
        (setq *elf-failed* 1)
        (progn (dotimes (i len) (mem-write 8 (+ *elf-strtab* at i) (mem-read 8 (+ ea i))))
               (mem-write 8 (+ *elf-strtab* at len) 0)))
    (setq *elf-nstrtab* (+ at len 1))
    at))

(defun elf-symbol (name len section value size kind global)
  (declare (type u64 name value size) (type u32 len) (type u8 section kind global))
  (let ((k *elf-nsyms*))
    (when (>= k +elf-max-syms+)
      (setq *elf-failed* 1 *elf-nsyms* (+ k 1))
      (return-from elf-symbol 0))
    (setf (aref *elf-sym-name* k) (elf-string name len)
          (aref *elf-sym-info* k) (logior (ash (if (= global 1) 1 0) 4) (if (= section +elf-undef+) 0 kind))
          (aref *elf-sym-sec* k) section
          (aref *elf-sym-value* k) value
          (aref *elf-sym-size* k) size)
    (setq *elf-nsyms* (+ k 1))
    k))

(defun elf-reloc (section offset symbol type addend)
  (declare (type u8 section) (type u16 type) (type u64 offset addend) (type u32 symbol))
  (let ((k *elf-nrel*))
    (when (>= k +elf-max-relocs+)
      (setq *elf-failed* 1 *elf-nrel* (+ k 1))
      (return-from elf-reloc nil))
    (setf (aref *elf-rel-sec* k) section (aref *elf-rel-offset* k) offset (aref *elf-rel-sym* k) symbol
          (aref *elf-rel-type* k) type (aref *elf-rel-addend* k) addend)
    (setq *elf-nrel* (+ k 1))
    nil))

;;; ---- the file --------------------------------------------------------------------------
;;; Sections: 0 null, 1 .text, 2 .data, 3 .bss, 4 .symtab, 5 .strtab, 6 .rela.text, 7 .rela.data,
;;; 8 .shstrtab, 9 .note.GNU-stack (empty: the stack is not executable, which a linker otherwise takes
;;; an object without it to ask); with unwind tables 10 .eh_frame, 11 .gcc_except_table, 12 .rela.eh_frame. The symbol table holds the null symbol, then the locals, then the globals (gABI): the
;;; symbols are written in that order, an index map turning the caller's into the file's.

(defmacro elf-put (n ea v)
  (let ((g-ea (gensym "EA")) (g-v (gensym "V")))
    `(let ((,g-ea ,ea) (,g-v ,v))
       (declare (type u64 ,g-ea ,g-v))
       (if (elf-be-p)
           (dotimes (i ,n) (mem-write 8 (+ ,g-ea i) (ldb (byte 8 (* 8 (- ,n 1 i))) ,g-v)))
           (dotimes (i ,n) (mem-write 8 (+ ,g-ea i) (ldb (byte 8 (* 8 i)) ,g-v)))))))

;; the section names, each | a zero byte: .text at 1, .data 7, .bss 13, .symtab 18, .strtab 26, .rela.text 34,
;; .rela.data 45, .shstrtab 56, .note.GNU-stack 66
(defconstant +elf-shstrtab+ "|.text|.data|.bss|.symtab|.strtab|.rela.text|.rela.data|.shstrtab|.note.GNU-stack|")
(defconstant +elf-shstrtab-len+ (length +elf-shstrtab+))

;; the names' bytes at EA, written out when the writer is built (a string has no run-time form)
(defmacro elf-put-shstrtab (ea)
  `(progn ,@(loop for c across +elf-shstrtab+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

;; the names of the unwind tables' sections after those: .eh_frame at 0, .gcc_except_table 11, .rela.eh_frame 30
(defconstant +elf-shstrtab-eh+ ".eh_frame|.gcc_except_table|.rela.eh_frame|")
(defconstant +elf-shstrtab-eh-len+ (length +elf-shstrtab-eh+))

(defmacro elf-put-shstrtab-eh (ea)
  `(progn ,@(loop for c across +elf-shstrtab-eh+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

(defparameter *elf-sym-file* (make-array +elf-max-syms+ :element-type '(unsigned-byte 32) :initial-element 0))

(defun elf-align (x a) (declare (type u64 x a)) (* a (ceiling x a)))

(defun elf-shdr (ea name type flags off size link info align entsize)
  (declare (type u64 ea name type flags off size link info align entsize))
  (elf-put 4 ea name) (elf-put 4 (+ ea 4) type) (elf-put 8 (+ ea 8) flags) (elf-put 8 (+ ea 16) 0)
  (elf-put 8 (+ ea 24) off) (elf-put 8 (+ ea 32) size) (elf-put 4 (+ ea 40) link) (elf-put 4 (+ ea 44) info)
  (elf-put 8 (+ ea 48) align) (elf-put 8 (+ ea 56) entsize)
  nil)

(defun elf-size ()
  "the object's bytes: the header, the sections' bytes, the symbols, the strings, the relocations, the names and
   the section headers, each at its alignment"
  (let* ((off-data (elf-align (+ 64 *elf-ntext*) 16))
         (off-sym (elf-align (+ off-data *elf-ndata* *elf-neh* *elf-nlsda*) 8))
         (off-rt (elf-align (+ off-sym (* 24 *elf-nsyms*) *elf-nstrtab*) 8))
         (off-sh (+ off-rt (* 24 *elf-nrel*))))
    (declare (type u64 off-data off-sym off-rt off-sh))
    (+ (elf-align (+ off-sh +elf-shstrtab-len+ +elf-shstrtab-eh-len+) 8) (* 13 64))))

(defun elf-write (ea room)
  "the object at guest address EA, in ROOM bytes -> its size in bytes, 0 when something did not fit, said once
   then: each room too small, with what it needed"
  (declare (type u64 ea room))
  (let ((size (elf-size)))
    (declare (type u64 size))
    (when (or (= *elf-failed* 1) (> size room))
      (elf-full ".text's bytes" *elf-ntext* *elf-text-room*)
      (elf-full ".data's bytes" *elf-ndata* *elf-data-room*)
      (elf-full "the string table's bytes" *elf-nstrtab* *elf-strtab-room*)
      (elf-full "the symbols" *elf-nsyms* +elf-max-syms+)
      (elf-full "the relocations" *elf-nrel* +elf-max-relocs+)
      (elf-full ".eh_frame's bytes" *elf-neh* +elf-eh-room+)
      (elf-full ".gcc_except_table's bytes" *elf-nlsda* +elf-eh-room+)
      (elf-full "the object's bytes" size room)
      (return-from elf-write 0)))
  (let* ((ntext *elf-ntext*) (ndata *elf-ndata*) (nsyms *elf-nsyms*)
         (nloc 1) (off-text 64) (off-data (elf-align (+ off-text ntext) 16))
         (neh *elf-neh*) (nlsda *elf-nlsda*) (off-eh (+ off-data ndata)) (off-lsda (+ off-eh neh))
         (off-sym (elf-align (+ off-lsda nlsda) 8)) (off-str (+ off-sym (* 24 nsyms)))
         (nreltext 0) (nreldata 0) (nreleh 0)
         (nsh (if (> neh 0) 13 10)) (nnames (if (> neh 0) (+ +elf-shstrtab-len+ +elf-shstrtab-eh-len+) +elf-shstrtab-len+)))
    (declare (type u64 nloc off-text off-data off-sym off-str nreltext nreldata neh nlsda off-eh off-lsda nreleh nsh
                   nnames))
    ;; the file's order: the null symbol, the locals, the globals
    (setf (aref *elf-sym-file* 0) 0)
    (loop for k from 1 below nsyms
          unless (logbitp 4 (aref *elf-sym-info* k))
            do (setf (aref *elf-sym-file* k) nloc) (setq nloc (+ nloc 1)))
    (let ((g nloc))
      (declare (type u64 g))
      (loop for k from 1 below nsyms
            when (logbitp 4 (aref *elf-sym-info* k))
              do (setf (aref *elf-sym-file* k) g) (setq g (+ g 1))))
    (dotimes (k *elf-nrel*)
      (cond ((= (aref *elf-rel-sec* k) +elf-text+) (setq nreltext (+ nreltext 1)))
            ((= (aref *elf-rel-sec* k) +elf-eh+) (setq nreleh (+ nreleh 1)))
            (t (setq nreldata (+ nreldata 1)))))
    (let* ((off-rt (elf-align (+ off-str *elf-nstrtab*) 8)) (off-rd (+ off-rt (* 24 nreltext)))
           (off-re (+ off-rd (* 24 nreldata)))
           (off-sh (+ off-re (* 24 nreleh))) (off-shdr (elf-align (+ off-sh nnames) 8)))
      (declare (type u64 off-rt off-rd off-re off-sh off-shdr))
      ;; the header
      (dotimes (i (+ off-shdr (* nsh 64))) (mem-write 8 (+ ea i) 0))
      (mem-write 8 ea #x7F) (mem-write 8 (+ ea 1) #x45) (mem-write 8 (+ ea 2) #x4C) (mem-write 8 (+ ea 3) #x46)
      (mem-write 8 (+ ea 4) 2) (mem-write 8 (+ ea 5) (if (elf-be-p) 2 1)) (mem-write 8 (+ ea 6) 1)
      (elf-put 2 (+ ea 16) 1) (elf-put 2 (+ ea 18) *elf-machine*) (elf-put 4 (+ ea 20) 1)
      (elf-put 8 (+ ea 40) off-shdr) (elf-put 2 (+ ea 52) 64) (elf-put 2 (+ ea 58) 64) (elf-put 2 (+ ea 60) nsh)
      (elf-put 4 (+ ea 48) *elf-flags*)
      (elf-put 2 (+ ea 62) 8)
      ;; the sections' bytes
      (dotimes (i ntext) (mem-write 8 (+ ea off-text i) (mem-read 8 (+ *elf-text* i))))
      (dotimes (i ndata) (mem-write 8 (+ ea off-data i) (mem-read 8 (+ *elf-data* i))))
      (dotimes (i neh) (mem-write 8 (+ ea off-eh i) (aref *elf-eh* i)))
      (dotimes (i nlsda) (mem-write 8 (+ ea off-lsda i) (aref *elf-lsda* i)))
      (loop for k from 1 below nsyms
            do (let ((at (+ ea off-sym (* 24 (aref *elf-sym-file* k)))))
                 (declare (type u64 at))
                 (elf-put 4 at (aref *elf-sym-name* k))
                 (mem-write 8 (+ at 4) (aref *elf-sym-info* k))
                 (elf-put 2 (+ at 6) (aref *elf-sym-sec* k))
                 (elf-put 8 (+ at 8) (aref *elf-sym-value* k))
                 (elf-put 8 (+ at 16) (aref *elf-sym-size* k))))
      (dotimes (i *elf-nstrtab*) (mem-write 8 (+ ea off-str i) (mem-read 8 (+ *elf-strtab* i))))
      (let ((t-at off-rt) (d-at off-rd) (e-at off-re))
        (declare (type u64 t-at d-at e-at))
        (dotimes (k *elf-nrel*)
          (let* ((sec (aref *elf-rel-sec* k))
                 (at (cond ((= sec +elf-text+) t-at) ((= sec +elf-eh+) e-at) (t d-at))))
            (declare (type u8 sec) (type u64 at))
            (elf-put 8 (+ ea at) (aref *elf-rel-offset* k))
            (elf-put 8 (+ ea at 8) (logior (ash (aref *elf-sym-file* (aref *elf-rel-sym* k)) 32) (aref *elf-rel-type* k)))
            (elf-put 8 (+ ea at 16) (aref *elf-rel-addend* k))
            (cond ((= sec +elf-text+) (setq t-at (+ t-at 24)))
                  ((= sec +elf-eh+) (setq e-at (+ e-at 24)))
                  (t (setq d-at (+ d-at 24)))))))
      (elf-put-shstrtab (+ ea off-sh))
      (when (> neh 0) (elf-put-shstrtab-eh (+ ea off-sh +elf-shstrtab-len+)))
      (let ((sh (+ ea off-shdr)))
        (declare (type u64 sh))
        (elf-shdr (+ sh 64) 1 1 6 off-text ntext 0 0 16 0)               ; .text, AX
        (elf-shdr (+ sh 128) 7 1 3 off-data ndata 0 0 8 0)               ; .data, WA
        (elf-shdr (+ sh 192) 13 8 3 off-data *elf-nbss* 0 0 *elf-bss-align* 0) ; .bss, WA, no bytes
        (elf-shdr (+ sh 256) 18 2 0 off-sym (* 24 nsyms) 5 nloc 8 24)    ; .symtab
        (elf-shdr (+ sh 320) 26 3 0 off-str *elf-nstrtab* 0 0 1 0)       ; .strtab
        (elf-shdr (+ sh 384) 34 4 #x40 off-rt (* 24 nreltext) 4 1 8 24)  ; .rela.text
        (elf-shdr (+ sh 448) 45 4 #x40 off-rd (* 24 nreldata) 4 2 8 24)  ; .rela.data
        (elf-shdr (+ sh 512) 56 3 0 off-sh nnames 0 0 1 0)              ; .shstrtab
        (elf-shdr (+ sh 576) 66 1 0 off-sh 0 0 0 1 0)                   ; .note.GNU-stack, no flags
        (when (> neh 0)
          (elf-shdr (+ sh 640) +elf-shstrtab-len+ 1 2 off-eh neh 0 0 8 0)             ; .eh_frame, A
          (elf-shdr (+ sh 704) (+ +elf-shstrtab-len+ 10) 1 2 off-lsda nlsda 0 0 1 0)  ; .gcc_except_table, A
          (elf-shdr (+ sh 768) (+ +elf-shstrtab-len+ 28) 4 #x40 off-re (* 24 nreleh) 4 10 8 24)))  ; .rela.eh_frame
      (+ off-shdr (* nsh 64)))))

;; Optional DWARF hooks overridden by tools/cbcaot/dwarf.lisp when loaded.
(declaim (notinline dwarf-active-p dwarf-reset dwarf-parse-trailer dwarf-record-block
                    dwarf-record-func dwarf-append-exe dwarf-append-so))
(defun dwarf-active-p () 0)
(defun dwarf-reset () nil)
(defun dwarf-parse-trailer (at end) (declare (type u64 at end) (ignore at end)) nil)
(defun dwarf-record-block (w0 n text-at block-len ipos)
  (declare (type u32 w0 n text-at block-len) (type (simple-array u32 (64)) ipos)
           (ignore w0 n text-at block-len ipos))
  nil)
(defun dwarf-record-func (name-ea name-len w0 text-off)
  (declare (type u64 name-ea) (type u32 name-len w0 text-off)
           (ignore name-ea name-len w0 text-off))
  nil)
(defun dwarf-append-exe (ea size room text-vaddr ftext ntext)
  (declare (type u64 ea size room text-vaddr ftext) (type u32 ntext)
           (ignore ea room text-vaddr ftext ntext))
  size)
(defun dwarf-append-so (ea off-shstr off-shdr off-text text-size total-size room)
  (declare (type u64 ea off-shstr off-shdr off-text total-size room) (type u32 text-size)
           (ignore ea off-shstr off-shdr off-text text-size room))
  total-size)
