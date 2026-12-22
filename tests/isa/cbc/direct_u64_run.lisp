;;;; direct_u64_run.lisp - validate CBCEXE04 header and execute u64 .cbc in isa.cbc.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cbc)

(defconstant +direct-u64-magic+ #x3430455845434243)
(defconstant +direct-u64-head+ 112)
(defconstant +direct-u64-stack+ #x3FF00000)
(defconstant +direct-u64-stop+ #x8000)
(defconstant +direct-u64-expected+ 101)

(defun read-le64-u64 (s)
  (let ((v 0))
    (dotimes (i 8 v)
      (let ((b (read-byte s nil nil)))
        (unless b (error "unexpected EOF reading 64-bit word"))
        (setq v (logior v (ash b (* 8 i))))))))

(defun run-direct-u64-cbc ()
  (let ((path (cl::%setting "CBC_BIN")))
    (unless path
      (error "CBC_BIN setting not provided (--set CBC_BIN=...)"))
    (with-open-file (s path :direction :input :element-type '(unsigned-byte 8))
      (let ((fsize (file-length s)))
        (when (< fsize +direct-u64-head+)
          (error "CBC image too short: ~D bytes" fsize))
        (let* ((magic (read-le64-u64 s))
               (base (read-le64-u64 s))
               (entry (read-le64-u64 s))
               (words (read-le64-u64 s))
               (flags (read-le64-u64 s))
               (tls-size (read-le64-u64 s))
               (tls-init (read-le64-u64 s))
               (tls-init-size (read-le64-u64 s))
               (bss (read-le64-u64 s))
               (hosts (read-le64-u64 s))
               (nhosts (read-le64-u64 s))
               (ncode (read-le64-u64 s))
               (symoff (read-le64-u64 s))
               (nisy (read-le64-u64 s))
               (top (+ base (* 8 words))))
          (declare (ignore tls-size tls-init tls-init-size bss hosts))
          (unless (= magic +direct-u64-magic+)
            (error "bad CBC magic: ~X" magic))
          (unless (>= base #x10000)
            (error "bad CBC base: ~X" base))
          (unless (and (> words 0) (> ncode 0) (<= ncode words))
            (error "bad CBC word counts: words=~D ncode=~D" words ncode))
          (unless (and (>= entry base) (< entry top))
            (error "bad CBC entry: ~X" entry))
          (unless (= flags 0)
            (error "unexpected CBC flags: ~X" flags))
          (unless (= nhosts 0)
            (error "unexpected CBC host table count: ~D" nhosts))
          (unless (and (= symoff (+ +direct-u64-head+ (* 8 words))) (>= fsize symoff))
            (error "bad CBC symoff: ~D (fsize=~D)" symoff fsize))
          (unless (> nisy 0)
            (error "expected non-empty symbol table"))
          ;; Load image words into isa.cbc memory
          (dotimes (i words)
            (cbc-store 64 (+ base (* 8 i)) (read-le64-u64 s)))
          ;; Prepare halt sentinel and CPU state
          (cbc-store 64 +direct-u64-stop+ (ash #x3F 56))
          (let ((cpu (make-cbc)))
            (setf (aref (cbc-r cpu) +reg-lr+) +direct-u64-stop+
                  (aref (cbc-r cpu) +reg-sp+) +direct-u64-stack+
                  (cbc-exc cpu) +exc-none+
                  (cbc-pc cpu) entry)
            (let ((steps (cbc-run cpu 1000000)))
              (unless (= (cbc-exc cpu) +exc-halt+)
                (error "CBC execution did not halt cleanly: exc=~D pc=~X steps=~D"
                       (cbc-exc cpu) (cbc-pc cpu) steps))
              (unless (= (aref (cbc-r cpu) 0) +direct-u64-expected+)
                (error "CBC r0=~D, expected ~D"
                       (aref (cbc-r cpu) 0) +direct-u64-expected+))
              (unless (= (aref (cbc-r cpu) +reg-sp+) +direct-u64-stack+)
                (error "CBC sp=~X, expected ~X"
                       (aref (cbc-r cpu) +reg-sp+) +direct-u64-stack+))
              (format t "OK cbc-direct-u64 r0=~D exc=~D steps=~D~%"
                      (aref (cbc-r cpu) 0) (cbc-exc cpu) steps))))))))

(run-direct-u64-cbc)
