;;;; mxkit.lisp - multi-entry Vulkan GPU test harness for the 14 pinned Switch/Maxwell present tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after all 14 tests/present/mx*.lisp files so one ctil --emit + C compile/link produces a single
;;;; present(.exe) binary, then each CTest runs `present <case>` with zero recompilation.

(defpackage :present-mx-kit
  (:use :cl :core))

(in-package :present-mx-kit)

;; Byte K of command-line argument I (0 = first after program name)
;; -> 0..255, -1 past its end, -2 when there is no argument I (tools/ctil/resolute/unix/unix.h).
(defhost host-arg-byte ((i u32) (k u32)) s32
  (let ((a (nth i lib:*ref-host-args*)))
    (cond ((null a) -2)
          ((>= k (length a)) -1)
          (t (char-code (char a k))))))

;; Exit status returned by main() when the entry returns (tools/ctil/resolute/unix/unix.h).
(defhost host-exit-status ((status s32)) nil
  (declare (ignore status))
  nil)

(defmacro arg-is (i literal)
  "true when command-line argument I equals string LITERAL"
  `(and ,@(loop for c across literal for k from 0
                collect `(= (host-arg-byte ,i ,k) ,(char-code c)))
        (= (host-arg-byte ,i ,(length literal)) -1)))

;; Each mx*.lisp file registers its own "main" entry for standalone runs; replace them with the dispatcher.
(setq core:*ctil-entries* (remove "main" core:*ctil-entries* :key #'cdr :test #'string=))

(define-entry main "main" ()
  (cond ((arg-is 0 "mxgpu") (present-mxgpu-test:main))
        ((arg-is 0 "mxvi") (present-mxvi-test:main))
        ((arg-is 0 "mxdraw") (present-mxdraw-test:main))
        ((arg-is 0 "mxbindless") (present-mxbindless-test:main))
        ((arg-is 0 "mxdetile") (present-mxdetile-test:main))
        ((arg-is 0 "mxready") (present-mxready-test:main))
        ((arg-is 0 "mxcont") (present-mxcont-test:main))
        ((arg-is 0 "mxclear") (present-mxclear-test:main))
        ((arg-is 0 "mxwriteback") (present-mxwriteback-test:main))
        ((arg-is 0 "mxdecgpu") (present-mxdecgpu-test:main))
        ((arg-is 0 "mxcorner") (present-mxcorner-test:main))
        ((arg-is 0 "mxtopo") (present-mxtopo-test:main))
        ((arg-is 0 "mxvid") (present-mxvid-test:main))
        ((arg-is 0 "mxops") (present-mxops-test:main))
        (t
         (host-write-string "mxkit: unknown or missing test case: ")
         (if (= (host-arg-byte 0 0) -2)
             (host-write-string "(none)")
             (let ((k 0))
               (declare (type (unsigned-byte 32) k))
               (loop (let ((b (host-arg-byte 0 k)))
                       (declare (type (signed-byte 32) b))
                       (when (< b 0) (return))
                       (host-write-char (logand b #xFF))
                       (setq k (+ k 1))))))
         (host-newline)
         (host-exit-status 1))))
