;;;; mxzpass.lisp - the count of samples passed (SET_ZPASS_PIXEL_COUNT) on the Vulkan presenter (src/sys/nx/gpudraw.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each draw covers the 16 x 16 target, 256 samples. A guest enables the count once and may never ask for it: until its
;;;; first clear or report no draw has a query. A report that comes first of the two leaves the draws before it out: said,
;;;; and counted in *MX-REPORTS-UNCOUNTED*. From then on every draw is counted, and a clear begins again at 0.

(defpackage :present-mxzpass-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-method-index #:mx-sph-lo #:*mx-vk-drawn* #:*mx-reports-uncounted*)
  (:export #:main))

(in-package :present-mxzpass-test)

(defmacro mxi (name &rest idx) (apply #'mx-method-index :3d name idx))
(defun mxm (m v) (mx-3d-method 0 m v 1))

(defun gput (offset v)
  "V at OFFSET of the memory that GPU address #x300000 maps"
  (declare (type (unsigned-byte 32) offset v))
  (wmem-write 32 (+ #x2000000000 offset) v))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sph-bits (words kind field n)
    (let ((lo (mx-sph-lo kind field)))
      (dotimes (k n words)
        (let ((b (+ lo k)))
          (setf (nth (ash b -5) words) (logior (nth (ash b -5) words) (ash 1 (logand b 31))))))))

  (defun code-words (items)
    (loop for x across (isa.nvsass::sm53-program
                        (mapcar (lambda (it) (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))) items))
          append (list (ldb (byte 32 0) x) (ldb (byte 32 32) x))))

  (defun mxzpass-programs ()
    "the vertex program copies generic 0 to the position; the pixel program gives 1.0 in four channels"
    (let ((vtg (make-list 20 :initial-element 0)) (ps (make-list 20 :initial-element 0)))
      (setf (nth 0 vtg) (logior 1 (ash 1 10)) (nth 0 ps) (logior 2 (ash 5 10)) (nth 18 ps) #xF)
      (sph-bits vtg :vtg 'generic-imap-x 4)
      (sph-bits vtg :vtg 'omap-position-x 4)
      (list (cons #x000 (append vtg (code-words '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
                                                  (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
                                                  (exit)))))
            (cons #x200 (append ps (code-words '((mov32i :rd 0 :imm32 #x3F800000) (mov32i :rd 1 :imm32 #x3F800000)
                                                 (mov32i :rd 2 :imm32 #x3F800000) (mov32i :rd 3 :imm32 #x3F800000)
                                                 (exit)))))))))

(defmacro mxzpass-put-programs ()
  `(progn ,@(loop for (off . words) in (mxzpass-programs)
                  append (loop for w in words for i from 0 collect `(gput ,(+ off (* 4 i)) ,w)))))

(defun setup ()
  (host-wmem-reserve 39)
  (maxwell-reset)
  (mx-3d-reset 0)
  (gmmu-map #x300000 #x2000000000 #x100000 0)
  (mxzpass-put-programs)
  ;; colour target 0: A8B8G8R8, 16 x 16 at #x100000; the clip and viewport 0 over it
  (mxm #x200 0) (mxm #x201 #x100000) (mxm #x202 16) (mxm #x203 16) (mxm #x204 #xD5) (mxm #x205 0) (mxm #x206 1)
  (mxm (mxi set-ct-select) 1) (mxm (mxi set-ct-write 0) #x1111)
  (mxm (mxi set-surface-clip-horizontal) (ash 16 16)) (mxm (mxi set-surface-clip-vertical) (ash 16 16))
  (mxm (mxi set-viewport-scale-offset) 1)
  (mxm (mxi set-viewport-z-clip) (mxv :3d set-viewport-z-clip range zero-to-positive-w))
  (mxm (mxi set-viewport-scale-x 0) (f32-bits 8.0)) (mxm (mxi set-viewport-offset-x 0) (f32-bits 8.0))
  (mxm (mxi set-viewport-scale-y 0) (f32-bits 8.0)) (mxm (mxi set-viewport-offset-y 0) (f32-bits 8.0))
  (mxm (mxi set-viewport-scale-z 0) (f32-bits 0.5)) (mxm (mxi set-viewport-offset-z 0) (f32-bits 0.5))
  (mxm (mxi set-program-region-a) 0) (mxm (mxi set-program-region-b) #x300000)
  (mxm (mxi set-pipeline-shader 0) 0) (mxm (mxi set-pipeline-program 0) 0)
  (mxm (mxi set-pipeline-shader 1) (logior 1 (ash 1 4))) (mxm (mxi set-pipeline-program 1) #x000)
  (mxm (mxi set-pipeline-shader 5) (logior 1 (ash 5 4))) (mxm (mxi set-pipeline-program 5) #x200)
  ;; stream 0: one triangle over the whole target
  (dotimes (v 3)
    (let ((at (+ #x40000 (* 16 v))))
      (declare (type (unsigned-byte 32) at))
      (gput at (f32-bits (if (= v 1) 3.0 -1.0))) (gput (+ at 4) (f32-bits (if (= v 2) 3.0 -1.0)))
      (gput (+ at 8) 0) (gput (+ at 12) (f32-bits 1.0))))
  (mxm (mxi set-vertex-stream-a-format 0) (logior 16 (ash 1 12)))
  (mxm (mxi set-vertex-stream-a-location-a 0) 0) (mxm (mxi set-vertex-stream-a-location-b 0) #x340000)
  (mxm (mxi set-vertex-stream-limit-a-a 0) 0) (mxm (mxi set-vertex-stream-limit-a-b 0) #x34002F)
  (mxm (mxi set-vertex-attribute-a 0) (logior (ash 1 21) (ash 7 27)))
  (mxm (mxi set-zpass-pixel-count) 1)
  nil)

(defun draws (n)
  "N draws, and the queries that they began"
  (declare (type (unsigned-byte 32) n))
  (let ((drawn *mx-vk-drawn*) (room 0))
    (declare (type (unsigned-byte 64) drawn) (type (unsigned-byte 32) room))
    (present:present-frame present:*present*)
    (setq room (present:present-query-room))
    (dotimes (i n)
      (mxm (mxi set-vertex-array-start) 0) (mxm (mxi begin) 4) (mxm (mxi draw-vertex-array) 3) (mxm (mxi end) 0))
    (host-write-string "drawn ") (host-write-udec (- *mx-vk-drawn* drawn))
    (host-write-string ", queries ") (host-write-udec (- room (present:present-query-room))) (host-newline))
  nil)

(defun clear-count ()
  (mxm (mxi clear-report-value) (mxv :3d clear-report-value type zpass-pixel-cnt))
  (host-write-string "clear") (host-newline)
  nil)

(defun report ()
  "a report of the count at #x360000: what it wrote, and the reports so far that are counted as not right"
  (gput #x60000 #xDEAD)
  (mxm (mxi set-report-semaphore-a) 0) (mxm (mxi set-report-semaphore-b) #x360000) (mxm (mxi set-report-semaphore-c) 0)
  (mxm (mxi set-report-semaphore-d) (logior 2 (ash #xF 12) (ash (mxv :3d set-report-semaphore-d report zpass-pixel-cnt64) 23)))
  (mx-zpass-flush)
  (host-write-string "report ") (host-write-udec (wmem-read 32 #x2000060000))
  (host-write-string ", uncounted ") (host-write-udec *mx-reports-uncounted*) (host-newline)
  nil)

(define-entry main "main" ()
  (setup)
  (if (/= (present:present-open 16 16 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (progn
        (draws 3) (report)              ; asked for with no clear before
        (draws 1) (report)
        (draws 2) (report)
        (clear-count) (draws 1) (report)
        (present:present-close)
        ;; another presenter: a guest that clears first misses nothing
        (when (= (present:present-open 16 16 2) 0)
          (draws 2) (clear-count) (draws 1) (report)
          (present:present-close)))))
