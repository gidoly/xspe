;;;; main.lisp - the CDC 1604 as an executable kit: octal core image, 6 buffered channels, typewriter and paper tape.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cdc1604.main
  (:use :cl :core :lib :isa.cdc48 :sys.cdc1604 :run))

(in-package :sys.cdc1604.main)

(declaim (type u32 *opt-org* *opt-start* *opt-keys* *opt-input* *opt-dump*))
(defparameter *opt-org* 0)
(defparameter *opt-start* #xFFFFFFFF)
(defparameter *opt-keys* 1)
(defparameter *opt-input* arg-none)
(defparameter *opt-dump* #xFFFFFFFF)

(define-machine-options "IMAGE: a CDC 1604 core image, octal 48-bit words (\"*\" starts a comment)"
  (:number "--org" *opt-org* "ADDR" "word address of IMAGE's first word in decimal (default 0)" :range (0 32767))
  (:number "--start" *opt-start* "ADDR" "where execution starts in decimal (default: --org)" :range (0 32767))
  (:number "--keys" *opt-keys* "N" "console switches: bits 0-2 jump keys 1-3, bits 3-5 stop keys 1-3 (default 1)" :range (0 63))
  (:path "--input" *opt-input* "FILE" "paper tape reader input bytes (default: none)")
  (:number "--dump" *opt-dump* "ADDR" "at the end: print 8 48-bit words from ADDR in octal (default: none)" :range (0 32767)))

(defconstant +slice+ 100000)
(defconstant +stage-path+ #x100000)
(defconstant +stage-room+ #xF000)
(defconstant +text-buf+ #x01000000)
(defconstant +text-room+ #x00F00000)

(define-state :packages (:sys.cdc1604 :sys.cdc1604.main))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1
        *tty-host-echo* 1)
  nil)

;; Virtual clock: ~4.8 us storage cycle (~5 us per instruction nominal)
(defun virtual-usec () (* *insns* 5))
(define-machine-counters :frames *slices* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "low 32 bits of the 48-bit core word at word ADDRESS"
  (declare (type u32 address))
  (if (< address 32768) (wrap 32 (c1604-word address)) 0))

(defun open-arg (i)
  (declare (type u32 i))
  (let ((n (host-arg i +stage-path+ +stage-room+)))
    (if (or (<= n 0) (>= n +stage-room+))
        -1
        (host-file-open +stage-path+ (wrap 32 n)))))

(defun load-image-file (i)
  (declare (type u32 i))
  (let ((h (open-arg i)))
    (if (< h 0)
        (progn (say 0 "cdc1604: the image does not open") fmt-e-io)
        (let ((size (host-file-size h)))
          (if (or (< size 0) (> size +text-room+) (/= (host-file-read h 0 +text-buf+ (wrap 32 size)) size))
              (progn (host-file-close h) (say 0 "cdc1604: the image does not read whole") fmt-e-io)
              (progn
                (host-file-close h)
                (c1604-load-octal-bytes +text-buf+ (wrap 32 size) *opt-org*)))))))

(defun load-input-file (i)
  (declare (type u32 i))
  (let ((h (open-arg i)))
    (if (< h 0)
        (progn (say 0 "cdc1604: --input does not open") fmt-e-io)
        (let ((size (host-file-size h)))
          (if (or (< size 0) (> size 1024) (and (> size 0) (/= (host-file-read h 0 +text-buf+ (wrap 32 size)) size)))
              (progn (host-file-close h) (say 0 "cdc1604: --input does not read (max 1024 bytes)") fmt-e-io)
              (progn
                (host-file-close h)
                (c1604-pt-load-bytes +text-buf+ (wrap 32 size))
                fmt-ok))))))

(defun write-octal48 (v)
  "print 48-bit word V as 16 octal digits"
  (declare (type u64 v))
  (dotimes (k 16)
    (let ((d (logand (ash v (- (* 3 (- 15 k)))) 7)))
      (declare (type u8 d))
      (host-write-char (+ 48 d))))
  nil)

(defun write-octal15 (v)
  "print 15-bit address V as 5 octal digits"
  (declare (type u32 v))
  (dotimes (k 5)
    (let ((d (logand (ash v (- (* 3 (- 4 k)))) 7)))
      (declare (type u8 d))
      (host-write-char (+ 48 d))))
  nil)

(defun machine-boot ()
  (apply-options)
  (dotimes (i 32768) (mem-write 64 (* i 8) 0 :be))
  (let ((r (load-image-file *opt-image*)))
    (when (and (= r fmt-ok) (/= *opt-input* arg-none))
      (setq r (load-input-file *opt-input*)))
    (when (= r fmt-ok)
      (say 1 "cdc1604: " (udec *loaded*) " words loaded")
      (let ((start (if (= *opt-start* #xFFFFFFFF) *opt-org* *opt-start*)))
        (declare (type u32 start))
        (c1604-power-on 0 start (logand *opt-keys* 63))))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((cpu *cpu*))
    (declare (type cdc48 cpu))
    (setq *insn-limit* *opt-insns*)
    (c1604-run +slice+)
    (setq *slices* (+ *slices* 1))
    (cond
      ((/= (cdc48-exc cpu) 0)
       (say 0 "cdc1604: instruction refused at P " (hex (ash (cdc48-pc cpu) -1) 4)
            " (refusal " (udec (cdc48-refused cpu)) ")")
       +run-fault+)
      ((/= (cdc48-stop cpu) +stop-run+) +run-exit+)
      (t +run-go+))))

(defun machine-exit-status () 0)

(defun registers ()
  (let ((cpu *cpu*))
    (declare (type cdc48 cpu))
    (host-write-string "cdc1604: P ")
    (write-octal15 (ash (cdc48-pc cpu) -1))
    (host-write-string " A ")
    (write-octal48 (aref (isa.cdc48::cdc48-r cpu) 0))
    (host-write-string " Q ")
    (write-octal48 (aref (isa.cdc48::cdc48-r cpu) 1))
    (host-write-string " B1 ")
    (write-octal15 (aref (cdc48-b cpu) 1))
    (host-write-string " B2 ")
    (write-octal15 (aref (cdc48-b cpu) 2))
    (host-newline))
  nil)

(defun machine-status ()
  (say 0 "ok slice " (udec *slices*) " insns " (udec *insns*))
  (registers))

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: instructions " (udec *insns*))
  (registers)
  (unless (= *opt-dump* #xFFFFFFFF)
    (host-write-string "words")
    (dotimes (i 8)
      (let ((a (+ *opt-dump* i)))
        (declare (type u32 a))
        (when (< a 32768)
          (host-write-string " ")
          (write-octal48 (c1604-word a)))))
    (host-newline))
  nil)

(define-machine-entry)
