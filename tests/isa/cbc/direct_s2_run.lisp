;;;; direct_s2_run.lisp - validate CBCEXE04 header (with TLS) and execute Slice 2 .cbc in isa.cbc.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cbc)

(defconstant +direct-s2-magic+ #x3430455845434243)
(defconstant +direct-s2-head+ 112)
(defconstant +direct-s2-tls+ #x3FE00000)
(defconstant +direct-s2-stack+ #x3FF00000)
(defconstant +direct-s2-stop+ #x8000)
(defconstant +direct-s2-expected+ 799)

(defun read-le64-s2 (s)
  (let ((v 0))
    (dotimes (i 8 v)
      (let ((b (read-byte s nil nil)))
        (unless b (error "unexpected EOF reading 64-bit word"))
        (setq v (logior v (ash b (* 8 i))))))))

(defun run-direct-s2-cbc ()
  (let ((path (cl::%setting "CBC_BIN")))
    (unless path
      (error "CBC_BIN setting not provided (--set CBC_BIN=...)"))
    (with-open-file (s path :direction :input :element-type '(unsigned-byte 8))
      (let ((fsize (file-length s)))
        (when (< fsize +direct-s2-head+)
          (error "CBC image too short: ~D bytes" fsize))
        (let* ((magic (read-le64-s2 s))
               (base (read-le64-s2 s))
               (entry (read-le64-s2 s))
               (words (read-le64-s2 s))
               (flags (read-le64-s2 s))
               (tls-size (read-le64-s2 s))
               (tls-init (read-le64-s2 s))
               (tls-init-size (read-le64-s2 s))
               (bss (read-le64-s2 s))
               (hosts (read-le64-s2 s))
               (nhosts (read-le64-s2 s))
               (ncode (read-le64-s2 s))
               (symoff (read-le64-s2 s))
               (nisy (read-le64-s2 s))
               (top (+ base (* 8 words))))
          (declare (ignore bss hosts))
          (unless (= magic +direct-s2-magic+)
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
          (unless (and (> tls-size 0) (> tls-init-size 0) (<= tls-init-size tls-size)
                       (>= tls-init base) (<= (+ tls-init tls-init-size) top))
            (error "bad CBC TLS header: size=~D init=~X init-size=~D"
                   tls-size tls-init tls-init-size))
          (unless (and (= symoff (+ +direct-s2-head+ (* 8 words))) (>= fsize symoff))
            (error "bad CBC symoff: ~D (fsize=~D)" symoff fsize))
          (unless (> nisy 0)
            (error "expected non-empty symbol table"))
          ;; Load image words into isa.cbc memory
          (dotimes (i words)
            (cbc-store 64 (+ base (* 8 i)) (read-le64-s2 s)))
          ;; Initialize TLS block at +direct-s2-tls+ from tls-init image bytes
          (dotimes (i tls-size)
            (cbc-store 8 (+ +direct-s2-tls+ i)
                       (if (< i tls-init-size)
                           (cbc-load 8 (+ tls-init i))
                           0)))
          ;; Prepare halt sentinel and CPU state (r252 = TLS base)
          (cbc-store 64 +direct-s2-stop+ (ash #x3F 56))
          (let ((cpu (make-cbc)))
            (setf (aref (cbc-r cpu) +reg-tp+) +direct-s2-tls+
                  (aref (cbc-r cpu) +reg-lr+) +direct-s2-stop+
                  (aref (cbc-r cpu) +reg-sp+) +direct-s2-stack+
                  (cbc-exc cpu) +exc-none+
                  (cbc-pc cpu) entry)
            (let ((steps (cbc-run cpu 1000000)))
              (unless (= (cbc-exc cpu) +exc-halt+)
                (error "CBC execution did not halt cleanly: exc=~D pc=~X steps=~D"
                       (cbc-exc cpu) (cbc-pc cpu) steps))
              (unless (= (aref (cbc-r cpu) 0) +direct-s2-expected+)
                (error "CBC r0=~D, expected ~D"
                       (aref (cbc-r cpu) 0) +direct-s2-expected+))
              (unless (= (aref (cbc-r cpu) +reg-sp+) +direct-s2-stack+)
                (error "CBC sp=~X, expected ~X"
                       (aref (cbc-r cpu) +reg-sp+) +direct-s2-stack+))
              (format t "OK cbc-direct-s2 r0=~D exc=~D steps=~D tls-size=~D~%"
                      (aref (cbc-r cpu) 0) (cbc-exc cpu) steps tls-size))))))))

(run-direct-s2-cbc)
