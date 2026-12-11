;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM86 SPIR-V host support (src/isa/sm86/host.lisp): SPH v4 (32-word)
;; interface mapping, bindless texture handle tracking (GPR and UGPR
;; def-use chains across CFG blocks), btag packing, and modifier combine sets.
(in-package :isa.sm86)

(defvar *fails* 0)

(defun want (what got expected)
  (format t "~40A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun make-sph4 (&rest pairs)
  (let ((w (make-array +sph4-words+ :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for (i v) on pairs by #'cddr do (setf (aref w i) v))
    w))

(defun make-code-buf (items)
  (let* ((words (sm86-program
                 (mapcar (lambda (it)
                           (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.sm86) (cdr it))))
                         items)
                 :code 0))
         (buf (make-array 4096 :element-type '(unsigned-byte 128) :initial-element 0)))
    (dotimes (i (length words)) (setf (aref buf i) (aref words i)))
    (values buf (length words))))

;; 1. Modifier sets and bindless tag round-trip
(want "modifier-sets count" (length *sm86-modifier-sets*) 8)
(let ((tag (sm86-btag-make 4 1 3 12 0 0 #x00100000)))
  (want "btag mode" (sm86-btag-mode tag) 4)
  (want "btag op" (sm86-btag-op tag) 1)
  (want "btag bank1" (sm86-btag-bank1 tag) 3)
  (want "btag off1" (sm86-btag-off1 tag) 12)
  (want "btag imm" (sm86-btag-imm tag) #x00100000))

;; 2. 32-word SPH v4 input, output, dual-VS union, and stage interface mapping
(let ((f (make-shade-iface))
      (in-map (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (in-scale (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (out-word (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (out-reg (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  ;; VS: attr 0 (word 6 #xF), instance-id 0x2F8 & vertex-id 0x2FC (word 10 #xC0000000),
  ;; point-size 0x6C (bit 427 -> word 13 bit 11 = #x800), position 0x70..0x7C (word 13 #xF000),
  ;; varying 0 0x80..0x8C (word 13 #xF0000), clip-distance 0 0x2C0 (word 18 bit 0)
  (let ((vs (make-sph4 0 #x020C0481 6 #xF 10 #xC0000000 13 #x000FF800 18 1)))
    (want "vs4 input attr0.x" (sm86-sph4-input vs #x80) 1)
    (want "vs4 input vertex-id" (sm86-sph4-input vs #x2FC) 1)
    (want "vs4 output point-size" (sm86-sph4-output vs #x6C) 1)
    (want "vs4 output position.x" (sm86-sph4-output vs #x70) 1)
    (want "vs4 output clip0" (sm86-sph4-output vs #x2C0) 1)
    (want "vs4 iface ok" (sm86-sph4-iface vs (gfx-code shade-stage vertex) f in-map in-scale out-word out-reg) 1)
    (want "vs4 in0 attribute" (aref (sif-in-kind f) 0) (gfx-code shade-slot attribute))
    (want "vs4 in2 vertex-id" (aref (sif-in-kind f) 2) (gfx-code shade-slot vertex-id))
    (want "vs4 out0 point-size" (aref (sif-out-kind f) 0) (gfx-code shade-slot point-size))
    (want "vs4 out3 clip0" (aref (sif-out-kind f) 3) (gfx-code shade-slot clip-distance))
    (want "vs4 in-map 0x80" (aref in-map (ash #x80 -2)) 1)
    (want "vs4 in-map 0x2F8" (aref in-map (ash #x2F8 -2)) 5)
    (want "vs4 in-map 0x2FC" (aref in-map (ash #x2FC -2)) 9)
    (want "vs4 out-word clip0" (aref out-word 12) (+ 1 (ash #x2C0 -2))))

  ;; Dual VS: A has attr 0 + position; B has control word + varying 0
  (let ((va (make-sph4 0 #x000C0481 6 #xF 13 #x0000F000))
        (vb (make-sph4 0 #x020C0481 13 #x000F0000))
        (out (make-sph4)))
    (sm86-sph4-dual va vb out)
    (want "dual ctrl word from B" (aref out 0) #x020C0481)
    (want "dual iface ok" (sm86-sph4-iface out (gfx-code shade-stage vertex) f in-map in-scale out-word out-reg) 1)
    (want "dual out1 varying" (aref (sif-out-kind f) 1) (gfx-code shade-slot varying)))

  ;; FS: smooth varying 0 (word 6 = #xAA), flat varying 1 (word 6 bit 16.. = #x550000 -> word 6 = #x005500AA),
  ;; point-coord 0x2E0..0x2E4 (bit 464+8..9 -> word 14 bit 24..25 = #x03000000),
  ;; color RT0 + RT1 (word 18 = #xFF) and depth (word 19 = 2)
  (let ((fs (make-sph4 0 #x000C5482 6 #x005500AA 14 #x03000000 18 #xFF 19 2)))
    (want "fs4 iface ok" (sm86-sph4-iface fs (gfx-code shade-stage fragment) f in-map in-scale out-word out-reg) 1)
    (want "fs4 in0 frag-coord" (aref (sif-in-kind f) 0) (gfx-code shade-slot frag-coord))
    (want "fs4 in1 smooth" (aref (sif-in-interp f) 1) (gfx-code shade-interp smooth))
    (want "fs4 out2 depth" (aref (sif-out-kind f) 2) (gfx-code shade-slot depth))
    (want "fs4 smooth in-scale 0x80" (aref in-scale (ash #x80 -2)) (+ 1 (ash #x7C -2)))
    (want "fs4 flat in-scale 0x90" (aref in-scale (ash #x90 -2)) 0)
    (want "fs4 point-coord in-map" (aref in-map (ash #x2E0 -2)) 13)
    (want "fs4 depth out-reg" (aref out-reg 8) 10))

  ;; SPH4 refusal codes
  (let ((gap-vs (make-sph4 0 #x020C0481 13 1))
        (bad-ps (make-sph4 0 #x000C5482 14 #x00010000))
        (mix-ps (make-sph4 0 #x000C5482 6 #x18))
        (wrong-vs (make-sph4 0 #x000C5482))
        (full-ps (make-sph4 0 #x000C5482 6 #xAAAAAAAA 7 #xAAAAAAAA 8 #xAAAAAAAA 9 #xAAAAAAAA
                            10 #xAAAAAAAA 11 #xAAAAAAAA 12 #xAAAAAAAA 13 #xAAAAAAAA
                            14 #x03000000)))
    (want "refuse output gap" (sm86-sph4-iface gap-vs (gfx-code shade-stage vertex) f in-map in-scale out-word out-reg) 0)
    (want "refuse output kind" (ash *sm86-sph4-refused* -12) +sph4-refused-output+)
    (want "refuse input gap" (sm86-sph4-iface bad-ps (gfx-code shade-stage fragment) f in-map in-scale out-word out-reg) 0)
    (want "refuse input kind" (ash *sm86-sph4-refused* -12) +sph4-refused-input+)
    (want "refuse interp mix" (sm86-sph4-iface mix-ps (gfx-code shade-stage fragment) f in-map in-scale out-word out-reg) 0)
    (want "refuse interp kind" (ash *sm86-sph4-refused* -12) +sph4-refused-interp+)
    (want "refuse wrong stage" (sm86-sph4-iface wrong-vs (gfx-code shade-stage vertex) f in-map in-scale out-word out-reg) 0)
    (want "refuse type kind" (ash *sm86-sph4-refused* -12) +sph4-refused-type+)
    (want "refuse room" (sm86-sph4-iface full-ps (gfx-code shade-stage fragment) f in-map in-scale out-word out-reg) 0)
    (want "refuse room kind" (ash *sm86-sph4-refused* -12) +sph4-refused-room+)))

;; 3. Bindless texture handle tracker
(defun call-track (code n pc reg &optional blocks)
  (let ((i-block (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
        (b-start (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
        (b-end (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
        (i-term (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
        (i-a (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
        (exitb 0))
    (if blocks
        (dolist (blk blocks)
          (destructuring-bind (s e tm tgt) blk
            (setf (aref b-start exitb) s (aref b-end exitb) e
                  (aref i-term e) tm (aref i-a e) tgt)
            (loop for idx from s to e do (setf (aref i-block idx) exitb))
            (incf exitb)))
        (progn
          (setf (aref b-start 0) 0 (aref b-end 0) (max 0 (- n 1)) (aref i-term (max 0 (- n 1))) 3
                exitb 1)))
    (sm86-track-handle code i-block b-start b-end i-term i-a exitb pc reg)))

;; a) mov-cr -> txq-b
(multiple-value-bind (code n)
    (make-code-buf '((mov-cr :rd 2 :cbuf-bank 3 :cbuf-offset #x40 :lanes 15)
                     (txq-b :rd 0 :ra 2 :rd2 255 :query 0 :mask 15)
                     (exit)))
  (let ((tag (call-track code n 1 2)))
    (want "track mov-cr mode" (sm86-btag-mode tag) 1)
    (want "track mov-cr bank1" (sm86-btag-bank1 tag) 3)
    (want "track mov-cr off1" (sm86-btag-off1 tag) #x10)))

;; b) uldc -> mov-ur -> mov-rr -> tex-b
(multiple-value-bind (code n)
    (make-code-buf '((uldc :urd 5 :bank 2 :offset #x20 :type 4)
                     (mov-ur :rd 6 :ub 5 :lanes 15)
                     (mov-rr :rd 7 :rb 6 :lanes 15)
                     (tex-b :rd 0 :ra 4 :rb 7 :rd2 255 :mask 15 :dim 1 :lod 0 :f16 0 :dc 0 :aoffi 0 :scr 0)
                     (exit)))
  (let ((tag (call-track code n 3 7)))
    (want "track uldc+mov-ur mode" (sm86-btag-mode tag) 1)
    (want "track uldc+mov-ur bank1" (sm86-btag-bank1 tag) 2)
    (want "track uldc+mov-ur off1" (sm86-btag-off1 tag) 8)))

;; c) mov-ir -> ldc -> lop3-ri -> lop3-ri (OR+OR), r2ur -> mov-ur -> iadd3-ri (cbuf+ADD),
;;    mixed OR+ADD refusal -> 0, and mov-ir -> shf-ir
(multiple-value-bind (code n)
    (make-code-buf '((mov-ir :rd 8 :imm #x10 :lanes 15)
                     (ldc :rd 9 :ra 8 :f54w5 1 :f38w16 #x10 :f73w3 4 :f78w2 0)
                     (lop3-ri :rd 6 :ra 9 :rb 255 :imm #x00100000 :lut #xFA)
                     (lop3-ri :rd 7 :ra 6 :rb 255 :imm #x00002000 :lut #xFA)
                     (mov-cr :rd 14 :cbuf-bank 2 :cbuf-offset #x1C :lanes 15)
                     (r2ur :urd 3 :ra 14)
                     (mov-ur :rd 10 :ub 3 :lanes 15)
                     (iadd3-ri :rd 11 :ra 10 :rb 255 :imm #x20)
                     (iadd3-ri :rd 15 :ra 6 :rb 255 :imm #x20)
                     (mov-ir :rd 13 :imm #x12 :lanes 15)
                     (shf-ir :rd 12 :ra 13 :imm 4 :rc 255 :dtype 3)
                     (exit)))
  (let ((t6 (call-track code n 3 6))
        (t7 (call-track code n 4 7))
        (t11 (call-track code n 8 11))
        (t15 (call-track code n 9 15))
        (t12 (call-track code n 11 12)))
    (want "track ldc+lop3 mode" (sm86-btag-mode t6) 4)
    (want "track ldc+lop3 bank1" (sm86-btag-bank1 t6) 1)
    (want "track ldc+lop3 off1" (sm86-btag-off1 t6) 8)
    (want "track ldc+lop3 imm" (sm86-btag-imm t6) #x00100000)
    (want "track lop3+lop3 imm" (sm86-btag-imm t7) #x00102000)
    (want "track r2ur+iadd3-ri mode" (sm86-btag-mode t11) 4)
    (want "track r2ur+iadd3-ri op" (sm86-btag-op t11) 1)
    (want "track r2ur+iadd3-ri bank1" (sm86-btag-bank1 t11) 2)
    (want "track r2ur+iadd3-ri off1" (sm86-btag-off1 t11) 7)
    (want "track r2ur+iadd3-ri imm" (sm86-btag-imm t11) #x20)
    (want "track mixed OR+ADD -> 0" t15 0)
    (want "track shf-ir mode" (sm86-btag-mode t12) 3)
    (want "track shf-ir imm" (sm86-btag-imm t12) #x120)))

;; d) CFG predecessor walk across unconditional branch and conditional-guard refusal
(multiple-value-bind (code n)
    (make-code-buf '((mov-cr :rd 4 :cbuf-bank 1 :cbuf-offset #x1C :lanes 15)
                     (bra :target 16 :pred 7 :pred-not 0)
                     (mov-cr :rd 5 :cbuf-bank 2 :cbuf-offset #x08 :lanes 15 :pred 0)
                     (txq-b :rd 0 :ra 4 :rd2 255 :query 0 :mask 15)
                     (exit)))
  (let ((cfg '((0 1 1 3) (2 2 3 0) (3 4 3 0))))
    (want "track cfg pred bank1" (sm86-btag-bank1 (call-track code n 3 4 cfg)) 1)
    (want "track cfg pred off1" (sm86-btag-off1 (call-track code n 3 4 cfg)) 7)
    (want "track guarded write -> 0" (call-track code n 3 5 cfg) 0)
    (want "track unwritten reg -> 0" (call-track code n 3 9 cfg) 0)))

(unless (= *fails* 0)
  (error "~D failure(s) in sm86_host" *fails*))
