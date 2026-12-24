;;;; pixel.lisp - the GS's pixel on random states: its instructions (src/isa/gs/pixel.lisp) against how it was drawn before (before.lisp: GS-SHADE, GS-PIXEL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each state is random registers of one context: FRAME, ZBUF and TEX0 of every PSM (those the GS does not name too)
;;;; at places that often share pages, both filters, the four wrap modes, the texture functions, fog, every test and
;;;; AFAIL, blending with PABE, DIMX, COLCLAMP, FBA, FBMSK, SCANMSK. A pixel is random as well: some lie outside the
;;;; scissor, some have exactly the alpha that TEST compares with or the depth that is there, or one step beside it.
;;;; Both draw into one local memory, and the word of FRAME's pixel and that of ZBUF's are compared; then the old
;;;; words are put back. At the end the whole local memory is what it was: neither wrote a word beside those two.
;;;; In one state of two the texture may lie where the primitive draws: some pages have other words in BEFORE than in
;;;; local memory, and the old code gets a memory that has those words in these pages.
;;;; Then each instruction is left out in turn, and some pixel must differ: the states reach every one.
;;;; The program is run a third time as a graph, by grv's own meanings (isel/grvrun.lisp): in one state of two its words are
;;;; constants of the graph, in the other the graph reads them from a table, as a shader does.
;;;;
;;;; Before that the reference alone draws 200 states, and its words are hashed: a change of what it draws shows here.
;;;;
;;;; Needs no GPU. The judge is tests/grv/judge.lisp's.

(defpackage :gs-pixel-test
  (:use :cl :core :isa.gs)
  (:import-from :isa.gs #:*gd* #:gd-fbp #:gd-fbw #:gd-fpsm #:gd-zbp #:gd-zpsm #:gd-aref #:gs-setup #:gs-shade
                #:gs-pixel #:gs-pixel-step #:gs-pixel-program #:*gs-pixel-program* #:gs-place-word #:gs-stage
                #:gsm-own #:gsm-owned #:gsm-before #:gsm-vz #:gsm-vc #:gsm-vf #:gsm-vu #:gsm-vv #:gsm-x #:gsm-y)
  (:import-from :isel #:define-judge #:judge-below #:judge-random #:judge-in #:judge-give #:judge-drawn #:judge-left-out-p
                #:judge-input #:judge-load #:judge-table #:judge-give-node))

(in-package :gs-pixel-test)

(declaim (type gsm *g* *texels*) (type u32 *attr* *stages* *filled*))
(defvar *g* (make-gsm))
(defvar *texels* (make-gsm))  ; the texels of a state that may read its own target, for the old code: *G*'s BEFORE in the pages of OWN
(defparameter *attr* 0)       ; the primitive's attributes
(defparameter *stages* 0)     ; the words of the state's program
(defparameter *filled* 0)

;;; ---- the memory: each word a function of its place, so that it can be looked at once more ------------------

(defun memory-word (i)
  "the word I of local memory: no two bytes of it alike by rule; one in eight is 0 (AEM's black)"
  (declare (type u32 i))
  (let* ((a (wrap 32 (* (logxor i #x5BD1) 2654435761))) (b (wrap 32 (* (logxor a (ash a -15)) 2246822519))))
    (declare (type u32 a b))
    (if (= (logand (ash b -5) 7) 0) 0 (logxor b (ash b -13)))))

(defun fill-memory ()
  (when (= *filled* 0)
    (setq *filled* 1)
    (dotimes (i 512) (setf (aref (gsm-own *g*) i) (logand (ash (memory-word (+ i 6000000)) -9) 1)))
    (dotimes (i +gs-words+)
      (setf (aref (gsm-mem *g*) i) (memory-word i) (aref (gsm-before *g*) i) (memory-word (+ i 7000000))
            (aref (gsm-mem *texels*) i) (if (= (aref (gsm-own *g*) (ash i -11)) 1) (memory-word (+ i 7000000)) (memory-word i))))
    (dotimes (i 256) (setf (aref (gsm-clut *g*) i) (memory-word (+ i 5000000)) (aref (gsm-clut *texels*) i) (memory-word (+ i 5000000)))))
  nil)

(defun words-changed ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +gs-words+) (unless (= (aref (gsm-mem *g*) i) (memory-word i)) (setq n (+ n 1))))
    n))

;;; ---- a random state ----------------------------------------------------------------------------------------

(defun bits (n lsb) "N random bits at bit LSB" (declare (type (integer 1 32) n) (type (integer 0 63) lsb))
  (wrap 64 (ash (logand (judge-random) (- (ash 1 n) 1)) lsb)))
(defun chance (n) "true once in N" (declare (type u32 n)) (= (judge-below n) 0))

(defun a-psm (k)
  "a PSM: K 0 a colour's, 1 a depth's low 4 bits, 2 a texture's; once in 8 any number, named or not"
  (declare (type u32 k))
  (if (chance 8)
      (judge-below (if (= k 1) 16 64))
      (case k
        (0 (case (judge-below 4) (0 #x00) (1 #x01) (2 #x02) (t #x0A)))
        (1 (case (judge-below 4) (0 0) (1 1) (2 2) (t 10)))
        (t (case (judge-below 13) (0 #x00) (1 #x01) (2 #x02) (3 #x0A) (4 #x13) (5 #x14) (6 #x1B) (7 #x24) (8 #x2C)
             (9 #x30) (10 #x31) (11 #x32) (t #x3A))))))

(defun random-state ()
  (fill-memory)
  (let ((ctx (judge-below 2)))
    (declare (type (unsigned-byte 1) ctx))
    (macrolet ((put (address value) `(setf (aref (gsm-reg *g*) ,address) ,value)))
      ;; FRAME and ZBUF within 8 pages: one state in some has both on a page
      (put (+ #x4C ctx) (logior (judge-below 8) (ash (judge-below 4) 16) (ash (a-psm 0) 24) (if (chance 3) (bits 32 32) 0)))
      (put (+ #x4E ctx) (logior (judge-below 8) (ash (a-psm 1) 24) (if (chance 4) (ash 1 32) 0)))
      (put (+ #x47 ctx) (logior (bits 1 0) (bits 3 1) (bits 8 4) (bits 2 12) (if (chance 3) (ash 1 14) 0) (bits 1 15)
                                (bits 1 16) (bits 2 17)))
      (put (+ #x42 ctx) (logior (bits 8 0) (bits 8 32)))
      (put (+ #x06 ctx) (logior (if (chance 2) (judge-below 512) (judge-below 16384)) (ash (judge-below 8) 14)
                                (ash (a-psm 2) 20) (ash (if (chance 8) (judge-below 16) (judge-below 9)) 26)
                                (ash (if (chance 8) (judge-below 16) (judge-below 9)) 30) (bits 1 34) (bits 2 35)
                                (ash (case (judge-below 3) (0 0) (1 2) (t 10)) 51) (bits 5 56)))
      (put (+ #x14 ctx) (bits 1 5))
      (put (+ #x08 ctx) (logior (bits 2 0) (bits 2 2) (bits (if (chance 2) 6 10) 4) (bits 10 14) (bits (if (chance 2) 6 10) 24)
                                (bits 10 34)))
      (put (+ #x40 ctx) (logior (bits 4 0) (ash (+ 192 (judge-below 128)) 16) (bits 4 32) (ash (+ 192 (judge-below 128)) 48)))
      (put (+ #x4A ctx) (bits 1 0))
      (put #x3B (logior (bits 8 0) (bits 1 15) (bits 8 32)))
      (put #x3D (bits 24 0)) (put #x45 (bits 1 0)) (put #x44 (logior (bits 32 0) (bits 32 32)))
      (put #x46 (bits 1 0)) (put #x49 (bits 1 0)) (put #x22 (if (chance 4) (bits 2 0) 0)))
    (setq *attr* (logior (wrap 32 (bits 3 4)) (ash ctx 9)))
    (gs-setup *g* *attr*)
    ;; whose texels are read is the primitive's to say (GS-OWN-P): here any state's may be BEFORE's
    (setf (gsm-owned *g*) (ldb (byte 1 40) isel::*judge-seed*))
    (let ((n (gs-pixel-program *g* *attr* 0)) (p *gs-pixel-program*))
      ;; SCISSOR, which a point's row has seen to, after the first word
      (loop for k from n above 1 do (setf (aref p k) (aref p (- k 1))))
      (setf (aref p 1) (logior (ash (the (unsigned-byte 128) (gs-stage gs-pixel isa.gs::scissor)) 64) (aref (gsm-reg *g*) (+ #x40 ctx))))
      (setq *stages* (+ n 1))))
  nil)

;;; ---- a random pixel: inputs 0 x, 1 y, 2 z, 3 the colour, 4 fog, 5 u, 6 v, 7 and 8 its words of local memory ----------------------------------------

(defmacro frame-word (x y) `(gs-place-word (gd-fpsm *gd*) (gd-fbp *gd*) (gd-fbw *gd*) (logand ,x 2047) (logand ,y 2047)))
(defmacro depth-word (x y) `(gs-place-word (gd-zpsm *gd*) (gd-zbp *gd*) (gd-fbw *gd*) (logand ,x 2047) (logand ,y 2047)))

(defun random-pixel (i)
  (declare (type (unsigned-byte 10) i))
  (let* ((x (if (chance 16) (wrap 32 (- (judge-below 4096) 2048)) (judge-below 256)))
         (y (if (chance 16) (wrap 32 (- (judge-below 4096) 2048)) (judge-below 256)))
         (z (if (chance 3)
                (wrap 32 (+ (gs-read-pixel *g* (gd-zpsm *gd*) (gd-zbp *gd*) (gd-fbw *gd*) (logand x 2047) (logand y 2047))
                            (- (judge-below 3) 1)))
                (if (chance 2) (judge-below #x20000) (wrap 32 (judge-random)))))
         (alpha (if (chance 3) (logand (+ (gd-aref *gd*) (judge-below 3) 255) 255) (judge-below 256))))
    (declare (type u32 x y z) (type u8 alpha))
    (setf (judge-in 0 i) x (judge-in 1 i) y (judge-in 2 i) z
          (judge-in 3 i) (logior (judge-below #x1000000) (ash alpha 24)) (judge-in 4 i) (judge-below 256)
          (judge-in 5 i) (wrap 32 (- (judge-below 16384) 4096)) (judge-in 6 i) (wrap 32 (- (judge-below 16384) 4096))
          ;; the graph gives these two words back, which are the same one now and then
          (judge-in 7 i) (frame-word x y) (judge-in 8 i) (depth-word x y)))
  nil)

(defmacro with-pixel-words ((i x y) &body body)
  "BODY draws pixel I, at (X, Y): the words of FRAME's and ZBUF's pixel after it are given, and the old ones put back"
  `(let* ((,x (judge-in 0 ,i)) (,y (judge-in 1 ,i)) (m (gsm-mem *g*)) (f (frame-word ,x ,y)) (d (depth-word ,x ,y))
          (old-f (aref m f)) (old-d (aref m d)))
     (declare (type u32 ,x ,y f d old-f old-d) (type (simple-array u32 (1048576)) m))
     ,@body
     (let ((new-f (aref m f)) (new-d (aref m d)))
       (declare (type u32 new-f new-d))
       (setf (aref m f) old-f (aref m d) old-d)
       (judge-give 1 new-d)
       new-f)))

(defun today (i)
  (declare (type (unsigned-byte 10) i))
  (with-pixel-words (i x y)
    (let ((colours (gsm-pixels *g*)))
      (declare (type u64 colours))
      (gs-pixel *g* *gd* (sext 32 x) (sext 32 y) (judge-in 2 i)
                (gs-shade (if (= (gsm-owned *g*) 1) *texels* *g*) *gd* (judge-in 3 i) (sext 32 (judge-in 5 i)) (sext 32 (judge-in 6 i)))
                (logand (judge-in 4 i) 255))
      (unless (= colours (gsm-pixels *g*)) (judge-drawn)))))

(defmacro instruction-of (stage)
  "the number of STAGE's instruction, in the description's order"
  `(case ,stage ,@(loop for i in (isa-insn-list 'isa.gs::gs-pixel) for k from 0 collect `(,(ash (insn-match i) -64) ,k)) (t 255)))

(defun made (i)
  (declare (type (unsigned-byte 10) i))
  (with-pixel-words (i x y)
    ;; the state's primitive is a point: BEGIN takes the pixel from its vertex
    (setf (gsm-x *g*) x (gsm-y *g*) y (aref (gsm-vz *g*) 0) (judge-in 2 i) (aref (gsm-vc *g*) 0) (judge-in 3 i)
          (aref (gsm-vf *g*) 0) (logand (judge-in 4 i) 255) (aref (gsm-vu *g*) 0) (judge-in 5 i) (aref (gsm-vv *g*) 0) (judge-in 6 i))
    (dotimes (k *stages*)
      (let* ((w (aref *gs-pixel-program* k)) (stage (wrap 8 (ash w -64))))
        (declare (type (unsigned-byte 8) stage))
        (unless (judge-left-out-p (instruction-of stage)) (gs-pixel-step *g* stage (wrap 64 w)))))))

;;; the same as a graph: the memories one after the other, each value a dword

(defun isel::judge-memory (addr)
  "the dword at ADDR: local memory, BEFORE from 1000000h, the CLUT from 2000000h, OWN from 3000000h"
  (declare (type u32 addr))
  (let ((i (ash (logand addr #xFFFFFF) -2)))
    (declare (type u32 i))
    (if (>= i +gs-words+)
        0
        (case (ash addr -24)
          (0 (aref (gsm-mem *g*) i)) (1 (aref (gsm-before *g*) i))
          (2 (if (< i 256) (aref (gsm-clut *g*) i) 0)) (3 (if (< i 512) (aref (gsm-own *g*) i) 0)) (t 0)))))
(defmacro px-word (memory place)
  (flet ((named (&rest names) (member memory names :test #'core::same-name-p)))
    `(judge-load (grv "add" (pixel-const ,(cond ((named 'vram 'target 'depth) 0) ((named 'before) #x1000000) ((named 'clut) #x2000000)
                                                ((named 'own) #x3000000) (t (error "no memory ~S" memory))))
                      (grv "shl" ,place (pixel-const 2))))))
(define-pixel-nodes px-nodes isa.gs::gs-pixel :read px-word)
(defvar *px-nodes* (make-array (pixel-registers px-nodes) :element-type 'u32 :initial-element 0))
(defmacro set-nodes (&rest pairs)
  "(REGISTER [NUMBER] NODE) ..."
  `(setf ,@(loop for p in pairs append `((aref *px-nodes* (pixel-register px-nodes ,@(butlast p))) ,(car (last p))))))
(defun word-after (at)
  "the word of local memory at the node AT, after the program"
  (declare (type u32 at))
  (pixel-seen (pixel-storage px-nodes isa.gs::vram) at (judge-load (grv "shl" at (pixel-const 2)))))
(defun pixel-graph (n)
  "the state's program as a graph -> the node of FRAME's word; ZBUF's is given beside it. N: the state"
  (declare (type u32 n))
  (pixel-begin)
  (dotimes (k (length *px-nodes*)) (setf (aref *px-nodes* k) +pixel-unset+))
  (set-nodes (x (judge-input 0)) (y (judge-input 1)) (vz 0 (judge-input 2)) (vc 0 (judge-input 3)) (vf 0 (judge-input 4)) (vu 0 (judge-input 5))
             (vv 0 (judge-input 6)))
  ;; a point's: BEGIN chooses among the three vertices by a field, which the graph knows only where the word is a constant
  (set-nodes (vz 1 (pixel-const 0)) (vz 2 (pixel-const 0)) (vc 1 (pixel-const 0)) (vc 2 (pixel-const 0)) (vf 1 (pixel-const 0)) (vf 2 (pixel-const 0))
             (vu 1 (pixel-const 0)) (vu 2 (pixel-const 0)) (vv 1 (pixel-const 0)) (vv 2 (pixel-const 0))
             ;; FILTER0 begins the sum, and names it for the other three
             (sum 0 (pixel-const 0)) (sum 1 (pixel-const 0)) (sum 2 (pixel-const 0)) (sum 3 (pixel-const 0)))
  (dotimes (k *stages*)
    (let ((w (aref *gs-pixel-program* k)) (at 0))
      (declare (type (unsigned-byte 128) w) (type u32 at))
      ;; one register is one place of the table, whatever stages read it: a pixel's place in FRAME is one node then
      (loop while (/= (wrap 64 (aref *gs-pixel-program* at)) (wrap 64 w)) do (setq at (+ at 1)))
      (dotimes (i 2) (setf (aref isel::*judge-banks* (+ isel::+gf-bank+ (* 2 at) i)) (wrap 32 (ash w (- (* 32 i))))))
      (setq *pixel-word-n* 0)
      (when (= (logand n 1) 1)
        (dotimes (i 2) (setf (aref *pixel-word-nodes* i) (judge-table (pixel-const (+ (* 2 at) i)))))
        (setq *pixel-word-n* 2))
      (px-nodes (wrap 72 w) *px-nodes*)))
  (setq *pixel-word-n* 0)
  (unless (= *pixel-why* 0)
    (host-write-string "gs-pixel: the program is no graph, ") (host-write-udec *pixel-why*) (host-write-string ", register ") (host-write-udec *pixel-unset*) (host-newline))
  (judge-give-node 1 (word-after (judge-input 8)))
  (word-after (judge-input 7)))

(defun say-state ()
  "the state's program: each word's stage and register"
  (dotimes (k *stages*)
    (host-write-string "  ") (host-write-hex (wrap 32 (ash (aref *gs-pixel-program* k) -64)) 2) (host-write-string " ")
    (host-write-hex (wrap 64 (aref *gs-pixel-program* k)) 16) (host-newline))
  nil)

(defun todays-hash ()
  "the words of 200 random states' pixels by the reference, FNV-1a by words; how many of them it wrote is said"
  (let ((h #xCBF29CE484222325) (before (gsm-pixels *g*)))
    (declare (type u64 h before))
    (dotimes (s 200)
      (random-state)
      (dotimes (i 64) (random-pixel i))
      (dotimes (i 64)
        (setq h (wrap 64 (* (logxor h (today i)) #x100000001B3)))
        (setq h (wrap 64 (* (logxor h (aref isel::*judge-words* (+ isel::*judge-into* 1))) #x100000001B3)))))
    (host-write-string "the reference: 200 states, 12800 pixels, ") (host-write-udec (wrap 32 (- (gsm-pixels *g*) before)))
    (host-write-string " colours written, hash ") (host-write-hex h 16) (host-newline))
  nil)

;; 100 states evaluated; the compiled test has pixelall.lisp before this file, which gives it more
(define-judge gs-pixel-judge :size (64 1)
  :states (if (boundp 'isel::*gs-pixel-states*) (symbol-value 'isel::*gs-pixel-states*) 100) :lines 1 :words 2
  :state ((random-state))
  :line ((y) (dotimes (i 64) (random-pixel i)))
  :today ((x y) (today x))
  :made ((x y) (made x))
  :graph ((pixel-graph isel::n))
  :say ((say-state))
  ;; the pixel's own; BEGIN and those after it are what a primitive gives it, whose test is prim.lisp
  :without (position (find-insn 'isa.gs::gs-pixel 'isa.gs::begin) (isa-insn-list 'isa.gs::gs-pixel)))

;; tests/grv/run.lisp calls it by this name
(define-entry isel::main "main" ()
  (todays-hash)
  (let ((bad (gs-pixel-judge)) (changed (words-changed)))
    (declare (type u32 bad changed))
    (host-write-string "words of local memory that are not what they were: ") (host-write-udec changed) (host-newline)
    (host-write-string "stages of no instruction: ") (host-write-udec (gsm-unknown *g*)) (host-newline)
    (if (= (+ bad changed (gsm-unknown *g*)) 0) 0 1)))
#-ctil (isel::main)
