;;;; put.lisp - xfdtput: a blob's property set, deleted, or its nodes made or removed, as fdtput 1.7.1 does.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; xfdtput [-t TYPE] [-p] FILE NODE PROP [VALUE...]   the property set from the values (made when it is not there)
;;;; xfdtput -c [-p] FILE NODE...                       each node made (its parent there, or made with -p)
;;;; xfdtput -r FILE NODE...                            each node removed with its subtree
;;;; xfdtput -d FILE NODE PROP...                       each property deleted
;;;; The values are joined into one: with -t s each is a string and its NUL, with [hh|b|h|l]i, u or x each is a
;;;; number (C's forms; x hex digits) in an item of 1, 2 or 4 bytes, big-endian. No -t is i. A value that is not a
;;;; number is refused (fdtput 1.7.1 stores something for it). The options come before FILE, so a value may start
;;;; with -. A property made is its node's first and a node made its parent's first child, where libfdt puts them
;;;; ([DTC171], seen by running fdtput). The file is written again whole, laid out as xdtc lays a blob out (its
;;;; version, reservations and boot CPU kept); fdtput keeps libfdt's layout, so the bytes differ, the tree does not.

(in-package :fdt-tools)

(defun put-err (i what)
  (declare (type u32 i) (type u8 what))
  (host-write-string "Error at '") (say-arg i)
  (host-write-string (if (= what 0) "': FDT_ERR_NOTFOUND" "': FDT_ERR_EXISTS")) (host-newline)
  1)

;; fdtput names in its error the part of the path it was at: a node to be made that is there by its own name, a
;; parent that is not by the path up to it, a property that is not by its node's path
(defun put-err-text (ea len what)
  (declare (type u32 ea len) (type u8 what))
  (host-write-string "Error at '") (fdt-say-bytes ea len)
  (host-write-string (if (= what 0) "': FDT_ERR_NOTFOUND" "': FDT_ERR_EXISTS")) (host-newline)
  1)

(defun put-make-path (i auto)
  "the node argument I names, its missing nodes made when AUTO is 1 (each its parent's first child) -> the node,
   0 when it is not there (said)"
  (declare (type u32 i) (type u8 auto))
  (let ((n (node-from-arg i)))
    (declare (type u32 n))
    (when (and (= n 0) (= auto 1))
      (let ((ea (arg-copy i)))
        (declare (type u32 ea))
        (when (and (> *arg-len* 0) (= (mem-read 8 ea) 47)) (setq n (put-make-path-text ea *arg-len*)))))
    (when (= n 0) (put-err i 0))
    n))

(defun put-scan (ea len base)
  "the number the LEN bytes at EA start with, as fdtput 1.7.1 reads one (sscanf's %d or %u: decimal, a sign
   first; %x: hex, 0x first or not), the bytes after it not looked at ([DTC171]) -> its value modulo 2^64;
   *NUM-BAD* 1 when no digit starts them (fdtput would store what it had)"
  (declare (type u32 ea len) (type u8 base))
  (setq *num-bad* 0)
  (let ((i 0) (neg 0) (v 0) (digits 0))
    (declare (type u32 i digits) (type u8 neg) (type u64 v))
    (loop while (and (< i len) (let ((c (mem-read 8 (+ ea i)))) (or (= c 32) (and (>= c 9) (<= c 13))))) do
      (setq i (+ i 1)))
    (when (and (< i len) (or (= (mem-read 8 (+ ea i)) 45) (= (mem-read 8 (+ ea i)) 43)))
      (when (= (mem-read 8 (+ ea i)) 45) (setq neg 1))
      (setq i (+ i 1)))
    (when (and (= base 16) (< (+ i 1) len) (= (mem-read 8 (+ ea i)) 48)
               (or (= (mem-read 8 (+ ea i 1)) 120) (= (mem-read 8 (+ ea i 1)) 88)))
      (setq i (+ i 2)))
    (loop while (< i len) do
      (let* ((c (mem-read 8 (+ ea i)))
             (d (cond ((and (>= c 48) (<= c 57)) (- c 48)) ((and (>= c 97) (<= c 102)) (- c 87))
                      ((and (>= c 65) (<= c 70)) (- c 55)) (t 99))))
        (declare (type u8 c d))
        (when (>= d base) (return))
        (setq v (wrap 64 (+ (* v base) d)) digits (+ digits 1) i (+ i 1))))
    (when (= digits 0) (setq *num-bad* 1))
    (if (= neg 1) (wrap 64 (- 0 v)) v)))

(defun put-value (first n type size)
  "the arguments FIRST to N-1 joined as a value at the heap's top -> its length; *NUM-BAD* 1 for a bad one"
  (declare (type u32 first n) (type u8 type size))
  (setq *num-bad* 0)
  (fdt-val-open)
  (loop for i from first below n do
    (let ((ea (arg-copy i)) (len *arg-len*))
      (declare (type u32 ea len))
      (if (= type 115)
          (progn (fdt-val-bytes ea len) (fdt-val-u8 0))
          (let ((v (put-scan ea len (if (= type 120) 16 10))))
            (declare (type u64 v))
            (when (= *num-bad* 1)
              (host-write-string "xfdtput: ") (say-arg i) (host-write-string " is not a number") (host-newline)
              (return-from put-value 0))
            (case size
              (1 (fdt-val-u8 (ldb (byte 8 0) v)))
              (2 (fdt-val-u16 (ldb (byte 16 0) v)))
              (t (fdt-val-u32 (ldb (byte 32 0) v))))))))
  (fdt-val-close))

(defun put-run ()
  (stage-reset)
  (unless (fdt-init #x4000000 #x4000000) (return-from put-run 1))
  (args-options-first "-t")
  (let ((n (arg-count)) (i 0) (mode 0) (auto 0))
    (declare (type u32 n i) (type u8 mode auto))
    (setq *get-type* 105 *get-size* 4)
    (loop while (and (< i n) (arg-dash-p i)) do
      (cond ((arg= i "-t")
             (unless (and (< (+ i 1) n) (get-parse-type (+ i 1)) (/= *get-type* 114))
               (host-write-string "xfdtput: -t takes [hh|b|h|l]s, i, u or x") (host-newline)
               (return-from put-run 2))
             (setq i (+ i 2)))
            ((arg= i "-c") (setq mode 1 i (+ i 1)))
            ((arg= i "-r") (setq mode 2 i (+ i 1)))
            ((arg= i "-d") (setq mode 3 i (+ i 1)))
            ((arg= i "-p") (setq auto 1 i (+ i 1)))
            (t (host-write-string "xfdtput: the option ") (say-arg i) (host-write-string " is not one it takes")
               (host-newline)
               (return-from put-run 2))))
    (when (or (>= (+ i 1) n) (and (= mode 0) (< (- n i) 3)))
      (host-write-string "usage: xfdtput [-t TYPE] [-p] FILE NODE PROP [VALUE...], -c [-p]|-r FILE NODE..., ")
      (host-write-string "-d FILE NODE PROP...") (host-newline)
      (return-from put-run 2))
    (let* ((file i) (name (arg-copy file)) (name-len *arg-len*) (ea (file-load file)))
      (declare (type u32 file name name-len ea))
      (when (= ea 0) (return-from put-run 1))
      (unless (fdt-dtb-parse ea *file-size*) (return-from put-run 1))
      (setq *fdt-version* (min 17 *fdt-dtb-version*) *fdt-pad* 0 *fdt-align* 0 *fdt-min-size* 0 *fdt-rsv-extra* 0)
      (setq i (+ i 1))
      (case mode
        (0 (let ((node (put-make-path i auto)))
             (declare (type u32 node))
             (when (= node 0) (return-from put-run 1))
             (let* ((pname (arg-copy (+ i 1))) (id (fdt-name-intern pname *arg-len*))
                    (had (fdt-prop-find node id)) (len (put-value (+ i 2) n *get-type* (if (= *get-size* 0) 4 *get-size*))))
               (declare (type u32 pname id had len))
               (when (= *num-bad* 1) (return-from put-run 1))
               (let ((p (fdt-prop-set node id *fdt-val* len)))
                 (declare (type u32 p))
                 (when (= p 0) (return-from put-run 1))
                 (when (= had 0) (fdt-prop-first p))))))
        (1 (loop while (< i n) do
             (let ((ea2 (arg-copy i)) (len *arg-len*) (cut 0))
               (declare (type u32 ea2 len cut))
               (dotimes (k len) (when (= (mem-read 8 (+ ea2 k)) 47) (setq cut k)))
               (when (/= (node-from-arg i) 0)
                 (return-from put-run (put-err-text (+ ea2 cut 1) (- len (min len (+ cut 1))) 1)))
               (let ((parent (cond
                               ((= auto 1)
                                 (mem-write 8 (+ ea2 cut) 0)
                                 (put-make-path-text ea2 cut))
                               ((= cut 0) +fdt-root+)
                               (t (fdt-path-lookup-loose ea2 cut)))))
                 (declare (type u32 parent))
                 (when (or (= parent 0) (= (+ cut 1) len))
                   (return-from put-run (if (= cut 0) (put-err i 0) (put-err-text ea2 cut 0))))
                 (let ((c (fdt-node-add parent (+ ea2 cut 1) (- len cut 1))))
                   (declare (type u32 c))
                   (when (= c 0) (return-from put-run 1))
                   (fdt-node-first c))))
             (setq i (+ i 1))))
        (2 (loop while (< i n) do
             (let ((node (node-from-arg i)))
               (declare (type u32 node))
               (when (or (= node 0) (= node +fdt-root+)) (return-from put-run (put-err i 0)))
               (fdt-node-delete node))
             (setq i (+ i 1))))
        (t (let ((node (node-from-arg i)))
             (declare (type u32 node))
             (when (= node 0) (return-from put-run (put-err i 0)))
             (loop for k from (+ i 1) below n do
               (let ((pname (arg-copy k)))
                 (declare (type u32 pname))
                 (unless (fdt-prop-delete node (fdt-name-intern pname *arg-len*))
                   (return-from put-run (put-err i 0))))))))
      (unless (fdt-dtb-build) (return-from put-run 1))
      (if (out-put name name-len) 0 1))))

(defun put-make-path-text (ea len)
  "the node whose path is the LEN bytes at EA, made with its missing parents (each a first child) -> 0 when it
   cannot be"
  (declare (type u32 ea len))
  (let ((at +fdt-root+) (k 1))
    (declare (type u32 at k))
    (loop while (< k len) do
      (let ((j k))
        (declare (type u32 j))
        (loop while (and (< j len) (/= (mem-read 8 (+ ea j)) 47)) do (setq j (+ j 1)))
        (when (> j k)
          (let ((c (fdt-child-loose at (+ ea k) (- j k))))
            (declare (type u32 c))
            (when (= c 0)
              (setq c (fdt-node-add at (+ ea k) (- j k)))
              (when (= c 0) (return-from put-make-path-text 0))
              (fdt-node-first c))
            (setq at c)))
        (setq k (+ j 1))))
    at))

(define-entry main "main" ()
  (run:host-console-error 1)
  (run:host-exit-status (put-run)))
