;;;; unlink.lisp - O(1) incremental reverse-link unlinking, overflow fallback, and reset state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tests block.lisp's reverse-link intrusive doubly-linked lists (*rec-slot-in-head*,
;;;; *rec-cell-in-prev*, *rec-cell-in-next*) and bounded dropped-slot queue (*rec-dropped-q*):
;;;;   1. Single-block rec-drop unlinks incoming edges via the O(1) incremental path
;;;;      (*rec-dropped-overflow* = 0), including re-linked and idempotently re-linked cells,
;;;;      leaving unrelated live links untouched.
;;;;   2. Overflow (>256 simultaneous drops before rec-unlink-dropped) falls back cleanly to
;;;;      the full scan, unlinks all dropped targets, and preserves live links.
;;;;   3. rec-reset clears pending drop/unlink state and reverse-link heads cleanly so
;;;;      subsequent links and incremental unlinks work from empty.

(in-package :rec)

;; the HLE hooks of the PPU's instructions, stubbed (src/sys/ps3/lv2 defines them)
(defun lv2-syscall (cpu)
  (declare (type ppu cpu) (ignore cpu))
  nil)
(defun hle-trap (cpu index)
  (declare (type ppu cpu) (ignore cpu index))
  nil)

(defun put (key)
  "a block (a RET) of one instruction for KEY in the table -> its slot"
  (declare (type u64 key))
  (setf (aref *rec-code* 0) #xC3)
  (setq *rec-pos* 1)
  (rec-commit-block key 1 0 1))

(define-entry main "main" ()
  ;; ---- 1. Incremental O(1) path (*rec-dropped-overflow* = 0) ----
  (rec-reset)
  (setq *rec-unlinked* 0)
  (let* ((k1 #x10000) (k2 #x10004) (k3 #x10008)
         (s1 (put k1)) (s2 (put k2)) (s3 (put k3))
         (c0 (rec-new-cell)) (c1 (rec-new-cell)) (c2 (rec-new-cell)) (c3 (rec-new-cell)))
    (declare (type u64 k1 k2 k3) (type u32 s1 s2 s3 c0 c1 c2 c3))
    (rec-link-fill c0 s1 k1 1)
    (rec-link-fill c1 s1 k1 1)
    (rec-link-fill c2 s2 k2 1)
    (rec-link-fill c3 s3 k3 1)
    ;; re-link c3 from s3 to s1 (detaches from s3, attaches to s1) and idempotently re-link c2 to s2
    (rec-link-fill c3 s1 k1 1)
    (rec-link-fill c2 s2 k2 1)
    (host-write-string "before drop: s1-head ") (host-write-udec (if (/= (aref *rec-slot-in-head* s1) 0) 1 0))
    (host-write-string ", s2-head ") (host-write-udec (if (/= (aref *rec-slot-in-head* s2) 0) 1 0))
    (host-write-string ", s3-head ") (host-write-udec (if (/= (aref *rec-slot-in-head* s3) 0) 1 0))
    (host-newline)
    (rec-drop k1)
    (host-write-string "after drop k1: due ") (host-write-udec *rec-unlinks-due*)
    (host-write-string ", qn ") (host-write-udec *rec-dropped-qn*)
    (host-write-string ", overflow ") (host-write-udec *rec-dropped-overflow*)
    (host-newline)
    (rec-unlink-dropped)
    (host-write-string "after incremental unlink: due ") (host-write-udec *rec-unlinks-due*)
    (host-write-string ", qn ") (host-write-udec *rec-dropped-qn*)
    (host-write-string ", overflow ") (host-write-udec *rec-dropped-overflow*)
    (host-write-string ", unlinked ") (host-write-udec *rec-unlinked*)
    (host-newline)
    (host-write-string "cells after incremental: c0 ") (host-write-udec (aref *rec-cell-to* c0))
    (host-write-string ", c1 ") (host-write-udec (aref *rec-cell-to* c1))
    (host-write-string ", c3 ") (host-write-udec (aref *rec-cell-to* c3))
    (host-write-string ", c2-live ") (host-write-udec (if (= (aref *rec-cell-to* c2) (+ s2 1)) 1 0))
    (host-write-string ", s1-head ") (host-write-udec (aref *rec-slot-in-head* s1))
    (host-write-string ", s2-head ") (host-write-udec (if (/= (aref *rec-slot-in-head* s2) 0) 1 0))
    (host-newline))

  ;; ---- 2. Overflow fallback (>256 simultaneous drops) ----
  (rec-reset)
  (setq *rec-unlinked* 0)
  (let* ((klive #x30000)
         (slive (put klive))
         (clive (rec-new-cell))
         (cbase 0)
         (stale 0))
    (declare (type u64 klive) (type u32 slive clive cbase stale))
    (rec-link-fill clive slive klive 1)
    (setq cbase *rec-cells*)
    (dotimes (i 300)
      (let* ((k (+ #x20000 (* i 4)))
             (s (put k))
             (c (rec-new-cell)))
        (declare (type u64 k) (type u32 s c))
        (rec-link-fill c s k 1)))
    (dotimes (i 300)
      (rec-drop (+ #x20000 (* i 4))))
    (host-write-string "after 300 drops: due ") (host-write-udec *rec-unlinks-due*)
    (host-write-string ", qn ") (host-write-udec *rec-dropped-qn*)
    (host-write-string ", overflow ") (host-write-udec *rec-dropped-overflow*)
    (host-newline)
    (rec-unlink-dropped)
    (dotimes (i 300)
      (unless (= (aref *rec-cell-to* (+ cbase i)) 0)
        (setq stale (+ stale 1))))
    (host-write-string "after overflow unlink: due ") (host-write-udec *rec-unlinks-due*)
    (host-write-string ", qn ") (host-write-udec *rec-dropped-qn*)
    (host-write-string ", overflow ") (host-write-udec *rec-dropped-overflow*)
    (host-write-string ", unlinked ") (host-write-udec *rec-unlinked*)
    (host-write-string ", stale ") (host-write-udec stale)
    (host-write-string ", live ") (host-write-udec (if (= (aref *rec-cell-to* clive) (+ slive 1)) 1 0))
    (host-newline)

    ;; ---- 3. rec-reset leaves clean state ----
    (rec-drop klive)
    (rec-reset)
    (host-write-string "after reset: due ") (host-write-udec *rec-unlinks-due*)
    (host-write-string ", qn ") (host-write-udec *rec-dropped-qn*)
    (host-write-string ", overflow ") (host-write-udec *rec-dropped-overflow*)
    (host-write-string ", held ") (host-write-udec *rec-held*)
    (host-write-string ", cells ") (host-write-udec *rec-cells*)
    (host-write-string ", old-head ") (host-write-udec (aref *rec-slot-in-head* slive))
    (host-write-string ", old-cell ") (host-write-udec (aref *rec-cell-to* clive))
    (host-newline))

  ;; verify fresh link + incremental unlink after reset
  (let* ((knew #x40000)
         (snew (put knew))
         (cnew (rec-new-cell)))
    (declare (type u64 knew) (type u32 snew cnew))
    (rec-link-fill cnew snew knew 1)
    (rec-drop knew)
    (rec-unlink-dropped)
    (host-write-string "after post-reset unlink: unlinked ") (host-write-udec *rec-unlinked*)
    (host-write-string ", cnew ") (host-write-udec (aref *rec-cell-to* cnew))
    (host-write-string ", snew-head ") (host-write-udec (aref *rec-slot-in-head* snew))
    (host-newline)))

#-ctil (main)
