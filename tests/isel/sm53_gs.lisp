;;;; sm53_gs.lisp - End-to-end SM53 Geometry Shader translation tests (SPIR-V + DXIL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Assembles real encoded SM53 Geometry Shader programs (per-vertex ALD with RC != 255,
;;;; AST, S2R +sr-invocation-id+, OUT.EMIT / OUT.CUT via out-r / out-c / out-i), lifts them
;;;; through DEFINE-SPV-TRANSLATOR and DEFINE-DXIL-TRANSLATOR (src/isel/grvxl.lisp -> core:grv
;;;; -> grvspv / grvdxil), checks expected refusals in non-GS stages, and writes .spv and .dxo
;;;; outputs for spirv-val --target-env vulkan1.2, dxc -dumpbin, and dxil.dll validation.

(in-package :isel)

(defvar *sm53gs-out-dir* nil)
(defparameter *sm53gs-checks* 0)

(defun sgs-assert (cond msg)
  (unless cond (error "isel_sm53_gs FAIL: ~A" msg))
  (setq *sm53gs-checks* (+ *sm53gs-checks* 1)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sgs-prog (items)
    (isa.nvsass::sm53-program
     (mapcar (lambda (it)
               (if (symbolp it)
                   it
                   (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
             items))))

(define-spv-translator sm53gs-spv :isa isa.nvsass::sm53
  :hosts (:spv-float-flush :spv-float)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th :sv isa.nvsass::sv)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 15))
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::iadd-r isa.nvsass::fadd-r
          isa.nvsass::ald isa.nvsass::ast isa.nvsass::s2r
          isa.nvsass::out-r isa.nvsass::out-c isa.nvsass::out-i))

(define-dxil-translator sm53gs-dxil :isa isa.nvsass::sm53
  :hosts (:dxil-float-flush :dxil-float)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th :sv isa.nvsass::sv)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :banks 15))
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::iadd-r isa.nvsass::fadd-r
          isa.nvsass::ald isa.nvsass::ast isa.nvsass::s2r
          isa.nvsass::out-r isa.nvsass::out-c isa.nvsass::out-i))

(defun sgs-write-spv (name words n)
  (when *sm53gs-out-dir*
    (with-open-file (s (format nil "~A/~A.spv" *sm53gs-out-dir* name)
                       :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (dotimes (i n)
        (let ((w (aref words i)))
          (write-byte (ldb (byte 8 0) w) s) (write-byte (ldb (byte 8 8) w) s)
          (write-byte (ldb (byte 8 16) w) s) (write-byte (ldb (byte 8 24) w) s))))))

(defun sgs-write-dxo (name bytes n)
  (when *sm53gs-out-dir*
    (with-open-file (s (format nil "~A/~A.dxo" *sm53gs-out-dir* name)
                       :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (dotimes (i n) (write-byte (aref bytes i) s)))))

(defun sgs-load-code (dst prog)
  (let ((n (length prog)))
    (dotimes (i n n) (setf (aref dst i) (aref prog i)))))

(defun sgs-map-in (in-map byte-addr slot comp)
  (setf (aref in-map (ash byte-addr -2)) (+ 1 (* 4 slot) comp)))

(defun sgs-map-out (out-word byte-addr slot comp)
  (setf (aref out-word (+ (* 4 slot) comp)) (+ 1 (ash byte-addr -2))))

(defun sgs-clear-maps (in-map in-scale out-word out-reg)
  (dotimes (i 256) (setf (aref in-map i) 0 (aref in-scale i) 0))
  (dotimes (i 128) (setf (aref out-word i) 0 (aref out-reg i) 0)))

;; ---- Program 1: Triangle pass-through GS (3 vertices: ALD.128 per-vertex + AST.128 + OUT.EMIT / OUT.EMIT.CUT) ----
(defparameter *sgs-tri-pass*
  (sgs-prog
   '((mov32i :rd 4 :imm32 0)
     (ald :rd 0 :ra 255 :rc 4 :offset #x70 :size 3)
     (ald :rd 8 :ra 255 :rc 4 :offset #x80 :size 3)
     (ast :rd 0 :ra 255 :rc 255 :offset #x70 :size 3)
     (ast :rd 8 :ra 255 :rc 255 :offset #x80 :size 3)
     (out-i :rd 255 :ra 255 :emit 1 :cut 0 :f20w2 0)
     (mov32i :rd 4 :imm32 1)
     (ald :rd 0 :ra 255 :rc 4 :offset #x70 :size 3)
     (ald :rd 8 :ra 255 :rc 4 :offset #x80 :size 3)
     (ast :rd 0 :ra 255 :rc 255 :offset #x70 :size 3)
     (ast :rd 8 :ra 255 :rc 255 :offset #x80 :size 3)
     (out-r :rd 255 :ra 255 :rb 255 :emit 1 :cut 0)
     (mov32i :rd 4 :imm32 2)
     (ald :rd 0 :ra 255 :rc 4 :offset #x70 :size 3)
     (ald :rd 8 :ra 255 :rc 4 :offset #x80 :size 3)
     (ast :rd 0 :ra 255 :rc 255 :offset #x70 :size 3)
     (ast :rd 8 :ra 255 :rc 255 :offset #x80 :size 3)
     (out-i :rd 255 :ra 255 :emit 1 :cut 1 :f20w2 0)
     (exit))))

(defun sgs-setup-tri-pass (f in-map in-scale out-word out-reg)
  (shade-iface-reset f (gfx-code shade-stage geometry))
  (sgs-clear-maps in-map in-scale out-word out-reg)
  (setf (sif-gs-in-prim f) (gfx-code topology triangle-list)
        (sif-gs-out-prim f) (gfx-code topology triangle-strip)
        (sif-gs-max-verts f) 3 (sif-gs-invocations f) 1 (sif-gs-stream-mask f) 1)
  (shade-iface-input f 0 (gfx-code shade-slot position) 0 0)
  (shade-iface-input f 1 (gfx-code shade-slot varying) 0 0)
  (shade-iface-output f 0 (gfx-code shade-slot position) 0)
  (shade-iface-output f 1 (gfx-code shade-slot varying) 0)
  (dotimes (c 4)
    (sgs-map-in in-map (+ #x70 (* 4 c)) 0 c)
    (sgs-map-in in-map (+ #x80 (* 4 c)) 1 c)
    (sgs-map-out out-word (+ #x70 (* 4 c)) 0 c)
    (sgs-map-out out-word (+ #x80 (* 4 c)) 1 c)))

;; ---- Program 2: Point-to-triangle-strip quad GS with PrimitiveId, S2R InvocationId, Layer, ViewportIndex ----
(defparameter *sgs-point-quad*
  (sgs-prog
   '((mov32i :rd 4 :imm32 0)
     (ald :rd 0 :ra 255 :rc 4 :offset #x70 :size 3)
     (ald :rd 8 :ra 255 :rc 255 :offset #x60 :size 0)
     (s2r :rd 9 :sr #x11)
     (mov32i :rd 10 :imm32 #x3E000000)
     (fadd-r :rd 11 :ra 0 :rb 10)
     (fadd-r :rd 12 :ra 1 :rb 10)
     ;; vertex 0: (px, py, pz, pw)
     (ast :rd 0 :ra 255 :rc 255 :offset #x70 :size 3)
     (ast :rd 8 :ra 255 :rc 255 :offset #x64 :size 0)
     (ast :rd 9 :ra 255 :rc 255 :offset #x68 :size 0)
     (out-i :rd 255 :ra 255 :emit 1 :cut 0 :f20w2 0)
     ;; vertex 1: (px+off, py, pz, pw)
     (ast :rd 11 :ra 255 :rc 255 :offset #x70 :size 0)
     (out-i :rd 255 :ra 255 :emit 1 :cut 0 :f20w2 0)
     ;; vertex 2: (px, py+off, pz, pw)
     (ast :rd 0 :ra 255 :rc 255 :offset #x70 :size 0)
     (ast :rd 12 :ra 255 :rc 255 :offset #x74 :size 0)
     (out-i :rd 255 :ra 255 :emit 1 :cut 0 :f20w2 0)
     ;; vertex 3: (px+off, py+off, pz, pw) + cut
     (ast :rd 11 :ra 255 :rc 255 :offset #x70 :size 0)
     (out-r :rd 255 :ra 255 :rb 255 :emit 1 :cut 1)
     (exit))))

(defun sgs-setup-point-quad (f in-map in-scale out-word out-reg)
  (shade-iface-reset f (gfx-code shade-stage geometry))
  (sgs-clear-maps in-map in-scale out-word out-reg)
  (setf (sif-gs-in-prim f) (gfx-code topology point-list)
        (sif-gs-out-prim f) (gfx-code topology triangle-strip)
        (sif-gs-max-verts f) 4 (sif-gs-invocations f) 2 (sif-gs-stream-mask f) 1)
  (shade-iface-input f 0 (gfx-code shade-slot position) 0 0)
  (shade-iface-input f 1 (gfx-code shade-slot primitive-id) 0 0)
  (shade-iface-input f 2 (gfx-code shade-slot invocation-id) 0 0)
  (shade-iface-output f 0 (gfx-code shade-slot position) 0)
  (shade-iface-output f 1 (gfx-code shade-slot layer) 0)
  (shade-iface-output f 2 (gfx-code shade-slot viewport-index) 0)
  (dotimes (c 4)
    (sgs-map-in in-map (+ #x70 (* 4 c)) 0 c)
    (sgs-map-out out-word (+ #x70 (* 4 c)) 0 c))
  (sgs-map-in in-map #x60 1 0)
  (sgs-map-in in-map #x3f4 2 0)
  (sgs-map-out out-word #x64 1 0)
  (sgs-map-out out-word #x68 2 0))

;; ---- Program 3: Point-to-quad GS using AST with non-RZ vertex handle (rc = R0, e.g. AST.32 [0x78], R1, R0) ----
(defparameter *sgs-ast-handle*
  (sgs-prog
   '((mov32i :rd 0 :imm32 0)
     (mov32i :rd 1 :imm32 #x3F000000)
     (mov32i :rd 2 :imm32 #x3F800000)
     (ast :rd 1 :ra 255 :rc 0 :offset #x70 :size 0)
     (ast :rd 1 :ra 255 :rc 0 :offset #x74 :size 0)
     (ast :rd 1 :ra 255 :rc 0 :offset #x78 :size 0)
     (ast :rd 2 :ra 255 :rc 0 :offset #x7C :size 0)
     (out-i :rd 255 :ra 255 :emit 1 :cut 1 :f20w2 0)
     (exit))))

;; Run SPIR-V and DXIL translations for all GS programs
(let ((xs (make-sm53gs-spv-xl))
      (xd (make-sm53gs-dxil-xl)))
  (dolist (spec (list (list "sm53_gs_tri_pass" *sgs-tri-pass* #'sgs-setup-tri-pass)
                      (list "sm53_gs_point_quad" *sgs-point-quad* #'sgs-setup-point-quad)
                      (list "sm53_gs_ast_handle" *sgs-ast-handle* #'sgs-setup-point-quad)))
    (destructuring-bind (name prog setup-fn) spec
      ;; SPIR-V
      (let ((n (sgs-load-code (sm53gs-spv-code xs) prog)))
        (funcall setup-fn (sm53gs-spv-iface xs)
                 (sm53gs-spv-in-map xs) (sm53gs-spv-in-scale xs)
                 (sm53gs-spv-out-word xs) (sm53gs-spv-out-reg xs))
        (setf (sm53gs-spv-stage xs) (gfx-code shade-stage geometry))
        (let ((nw (sm53gs-spv-translate xs n 0 0)))
          (sgs-assert (> nw 5) (format nil "~A SPV translated (nw=~D why=~D pc=~D)" name nw (sm53gs-spv-why xs) (sm53gs-spv-fail-pc xs)))
          (sgs-assert (= (aref (sm53gs-spv-words xs) 0) #x07230203) (format nil "~A SPV magic" name))
          (when (string= name "sm53_gs_tri_pass")
            ;; Verify vertex ordering and distinct vertex indices (0, 1, 2) in SPIR-V word stream
            (let ((words (sm53gs-spv-words xs)) (consts (make-hash-table)) (vtx-seen 0)
                  (stores-before-emit 0) (emits 0) (cuts 0) (cut-before-emit nil) (i 5))
              (loop while (< i nw) do
                (let* ((hdr (aref words i)) (wc (ash hdr -16)) (op (logand hdr #xFFFF)))
                  (when (and (= op 43) (= wc 4)) ; OpConstant
                    (setf (gethash (aref words (+ i 2)) consts) (aref words (+ i 3))))
                  (when (and (= op 65) (>= wc 5)) ; OpAccessChain: check 1st index for vertex 0/1/2
                    (let ((v (gethash (aref words (+ i 4)) consts)))
                      (when (and v (<= 0 v 2)) (setq vtx-seen (logior vtx-seen (ash 1 v))))))
                  (when (= op 62) (incf stores-before-emit)) ; OpStore
                  (when (= op 218) ; OpEmitVertex
                    (sgs-assert (> stores-before-emit 0) "OpEmitVertex preceded by OpStore")
                    (setq stores-before-emit 0)
                    (incf emits))
                  (when (= op 219) ; OpEndPrimitive
                    (when (< emits 3) (setq cut-before-emit t))
                    (incf cuts))
                  (setq i (+ i (max 1 wc)))))
              (sgs-assert (= vtx-seen #b111) (format nil "tri_pass reads all 3 vertices 0,1,2 (mask=~B)" vtx-seen))
              (sgs-assert (= emits 3) (format nil "tri_pass emits 3 vertices (got ~D)" emits))
              (sgs-assert (= cuts 1) (format nil "tri_pass ends 1 primitive (got ~D)" cuts))
              (sgs-assert (not cut-before-emit) "tri_pass emits all 3 vertices before OpEndPrimitive")))
          (when (string= name "sm53_gs_ast_handle")
            ;; Verify stored #x3F000000 / #x3F800000 constants actually appear in emitted SPIR-V OpStores
            ;; (following OpBitcast / OpCompositeConstruct for vec4 outputs; catches DRY-pass OUT-WR drop).
            (let ((words (sm53gs-spv-words xs)) (consts (make-hash-table)) (vecs (make-hash-table))
                  (stored-3f0 0) (stored-3f8 0) (i 5))
              (loop while (< i nw) do
                (let* ((hdr (aref words i)) (wc (ash hdr -16)) (op (logand hdr #xFFFF)))
                  (when (and (= op 43) (= wc 4)) ; OpConstant
                    (setf (gethash (aref words (+ i 2)) consts) (aref words (+ i 3))))
                  (when (and (= op 124) (= wc 4)) ; OpBitcast
                    (let ((v (gethash (aref words (+ i 3)) consts)))
                      (when v (setf (gethash (aref words (+ i 2)) consts) v))))
                  (when (and (= op 80) (>= wc 4)) ; OpCompositeConstruct
                    (let ((elems nil))
                      (loop for k from 3 below wc do
                        (let ((v (gethash (aref words (+ i k)) consts)))
                          (when v (push v elems))))
                      (when elems (setf (gethash (aref words (+ i 2)) vecs) elems))))
                  (when (and (= op 62) (>= wc 3)) ; OpStore
                    (let ((id (aref words (+ i 2))))
                      (let ((v (gethash id consts)))
                        (when (eql v #x3F000000) (incf stored-3f0))
                        (when (eql v #x3F800000) (incf stored-3f8)))
                      (dolist (v (gethash id vecs))
                        (when (eql v #x3F000000) (incf stored-3f0))
                        (when (eql v #x3F800000) (incf stored-3f8)))))
                  (setq i (+ i (max 1 wc)))))
              (sgs-assert (>= stored-3f0 3) (format nil "ast_handle emits 3x OpStore of 0x3F000000 (got ~D)" stored-3f0))
              (sgs-assert (>= stored-3f8 1) (format nil "ast_handle emits 1x OpStore of 0x3F800000 (got ~D)" stored-3f8))))
          (sgs-write-spv name (sm53gs-spv-words xs) nw)))
      ;; DXIL
      (let ((n (sgs-load-code (sm53gs-dxil-code xd) prog)))
        (funcall setup-fn (sm53gs-dxil-iface xd)
                 (sm53gs-dxil-in-map xd) (sm53gs-dxil-in-scale xd)
                 (sm53gs-dxil-out-word xd) (sm53gs-dxil-out-reg xd))
        (setf (sm53gs-dxil-stage xd) (gfx-code shade-stage geometry))
        (let ((nb (sm53gs-dxil-translate xd n 0 0)))
          (sgs-assert (> nb 64) (format nil "~A DXIL translated (nb=~D why=~D pc=~D)" name nb (sm53gs-dxil-why xd) (sm53gs-dxil-fail-pc xd)))
          (sgs-write-dxo name (sm53gs-dxil-words xd) nb)))))
  ;; Vertex-stage single-vertex AST with rc=0 translates cleanly; non-zero or dynamic rc is refused
  (let* ((vs-prog (sgs-prog '((mov32i :rd 0 :imm32 0)
                              (mov32i :rd 1 :imm32 #x3F000000)
                              (mov32i :rd 2 :imm32 #x3F800000)
                              (ast :rd 1 :ra 255 :rc 0 :offset #x70 :size 0)
                              (ast :rd 1 :ra 255 :rc 0 :offset #x74 :size 0)
                              (ast :rd 1 :ra 255 :rc 0 :offset #x78 :size 0)
                              (ast :rd 2 :ra 255 :rc 0 :offset #x7C :size 0)
                              (exit))))
         (n (sgs-load-code (sm53gs-spv-code xs) vs-prog)))
    (shade-iface-reset (sm53gs-spv-iface xs) (gfx-code shade-stage vertex))
    (sgs-clear-maps (sm53gs-spv-in-map xs) (sm53gs-spv-in-scale xs)
                    (sm53gs-spv-out-word xs) (sm53gs-spv-out-reg xs))
    (shade-iface-output (sm53gs-spv-iface xs) 0 (gfx-code shade-slot position) 0)
    (dotimes (c 4) (sgs-map-out (sm53gs-spv-out-word xs) (+ #x70 (* 4 c)) 0 c))
    (setf (sm53gs-spv-stage xs) (gfx-code shade-stage vertex))
    (sgs-assert (> (sm53gs-spv-translate xs n 0 0) 5) "VS single-vertex AST with rc=0 translates"))
  (dolist (bad (list (list "gs ast nonzero rc=1"
                           (sgs-prog '((mov32i :rd 0 :imm32 1) (mov32i :rd 1 :imm32 #x3F000000)
                                       (ast :rd 1 :ra 255 :rc 0 :offset #x70 :size 0)
                                       (out-i :rd 255 :ra 255 :emit 1 :cut 1 :f20w2 0) (exit))))
                     (list "gs ast dynamic rc"
                           (sgs-prog '((s2r :rd 0 :sr #x11) (mov32i :rd 1 :imm32 #x3F000000)
                                       (ast :rd 1 :ra 255 :rc 0 :offset #x70 :size 0)
                                       (out-i :rd 255 :ra 255 :emit 1 :cut 1 :f20w2 0) (exit))))))
    (let ((n (sgs-load-code (sm53gs-spv-code xs) (second bad))))
      (sgs-setup-point-quad (sm53gs-spv-iface xs)
                            (sm53gs-spv-in-map xs) (sm53gs-spv-in-scale xs)
                            (sm53gs-spv-out-word xs) (sm53gs-spv-out-reg xs))
      (setf (sm53gs-spv-stage xs) (gfx-code shade-stage geometry))
      (sgs-assert (= (sm53gs-spv-translate xs n 0 0) 0) (format nil "~A refused" (first bad)))))
  ;; Refusal check: GS program in vertex stage must fail cleanly (not crash)
  (let ((n (sgs-load-code (sm53gs-spv-code xs) *sgs-tri-pass*)))
    (sgs-setup-tri-pass (sm53gs-spv-iface xs)
                        (sm53gs-spv-in-map xs) (sm53gs-spv-in-scale xs)
                        (sm53gs-spv-out-word xs) (sm53gs-spv-out-reg xs))
    (setf (sm53gs-spv-stage xs) (gfx-code shade-stage vertex))
    (sgs-assert (= (sm53gs-spv-translate xs n 0 0) 0) "GS program refused in vertex stage"))
  ;; Refusal checks: OUT with non-zero or non-provably-zero stream (dynamic rb=5, non-zero rb=5, out-c, out-i :f20w2 1)
  (dolist (bad (list (list "out-r dynamic rb=5" (sgs-prog '((s2r :rd 5 :sr #x11) (out-r :rd 255 :ra 255 :rb 5 :emit 1 :cut 0) (exit))))
                     (list "out-r nonzero rb=5" (sgs-prog '((mov32i :rd 5 :imm32 1) (out-r :rd 255 :ra 255 :rb 5 :emit 1 :cut 0) (exit))))
                     (list "out-c cbuf stream" (sgs-prog '((out-c :rd 255 :ra 255 :cbuf-bank 0 :cbuf-offset 0 :emit 1 :cut 0) (exit))))
                     (list "out-i stream 1" (sgs-prog '((out-i :rd 255 :ra 255 :f20w2 1 :emit 1 :cut 0) (exit))))))
    (let ((n (sgs-load-code (sm53gs-spv-code xs) (second bad))))
      (sgs-setup-tri-pass (sm53gs-spv-iface xs)
                          (sm53gs-spv-in-map xs) (sm53gs-spv-in-scale xs)
                          (sm53gs-spv-out-word xs) (sm53gs-spv-out-reg xs))
      (setf (sm53gs-spv-stage xs) (gfx-code shade-stage geometry))
      (sgs-assert (= (sm53gs-spv-translate xs n 0 0) 0) (format nil "~A refused" (first bad))))))

(format t "isel_sm53_gs: ~D checks PASS~%" *sm53gs-checks*)
