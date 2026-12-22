;;;; decode.lisp - the R700 decoders: a CF instruction's format and opcode, an ALU instruction's, a fetch's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (r700-cf-kind w1)       a CF instruction's format by its second doubleword: 0 CF_WORD, 1 CF_ALU,
;;;;                           2 CF_ALLOC_EXPORT, -1 a value no format has
;;;;   (r700-cf-op w1)         its opcode's index (R700-OPCODES), or -1
;;;;   (r700-alu-op3-p w1)     an ALU instruction of three sources (ALU_WORD1_OP3)
;;;;   (r700-alu-op w1)        its opcode's index, or -1
;;;;   (r700-fetch-op w0 vtx)  a fetch's opcode index: in a vertex-fetch clause (VTX 1) by VTX_INST, and for
;;;;                           VTX_INST_MEM by MEM_OP; in a texture-fetch clause (VTX 0) by TEX_INST
;;;;   (r700-say-op index)     the opcode's name
;;;;
;;;; The three CF formats put their CF_INST at different bits ([29:23] for
;;;; CF_WORD1 and CF_ALLOC_EXPORT_WORD1, [29:26] for CF_ALU_WORD1) with
;;;; values that no two formats share there; the decoder takes the format
;;;; whose field holds one of its own values, and the macro checks at
;;;; compile time that no word matches two. An ALU_WORD1 is OP2 when the top
;;;; three bits of its 11-bit ALU_INST are zero ([R700ISA] 10.2, ALU_WORD1_OP2:
;;;; "The top three bits of this field must be zero"), else OP3. A memory
;;;; fetch (VTX_INST_MEM) reads, writes or reads the local data share by
;;;; MEM_OP: MEM_RD_WORD0's values 0-2, MEM_DSW's 4 (MEM_OP_LOCAL_DS_WRITE),
;;;; MEM_DSR's 5 (MEM_OP_LOCAL_DS_READ) (10.5, 10.6).

(in-package :isa.r700)

(defisa r700-cf :width 32 :endian :little :state r700 :insn-bytes 8
  :doc "AMD R700 Control-Flow (CF_WORD1 / CF_ALU_WORD1 / CF_ALLOC_EXPORT_WORD1)")
(defisa r700-alu :width 32 :endian :little :state r700 :insn-bytes 8
  :doc "AMD R700 ALU (ALU_WORD1_OP2_V2 / ALU_WORD1_OP3)")
(defisa r700-tex :width 32 :endian :little :state r700 :insn-bytes 16
  :doc "AMD R700 Texture Fetch (TEX_WORD0)")
(defisa r700-vtx :width 32 :endian :little :state r700 :insn-bytes 16
  :doc "AMD R700 Vertex & Memory Fetch (VTX_WORD0 / MEM_*_WORD0)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun r700-field-of (format field)
    "(lsb width) of FIELD of FORMAT"
    (let ((f (assoc (symbol-name field) (r7f-fields (find-r700-format format)) :key #'symbol-name :test #'string=)))
      (unless f (error "R700 format ~S has no field ~S" format field))
      (list (second f) (third f))))

  (defun r700-ops-of (format &optional field)
    "the opcodes of FORMAT (of its FIELD): ((value . index) ...)"
    (loop for o in (r700-opcodes)
          when (and (string= (symbol-name (r7o-format o)) (symbol-name format))
                    (or (null field) (string= (symbol-name (r7o-field o)) (symbol-name field))))
            collect (cons (r7o-value o) (r7o-index o))))

  (defun r700-op-structs-of (format &optional field)
    "the r700-opcode structs of FORMAT (of its FIELD)"
    (loop for o in (r700-opcodes)
          when (and (string= (symbol-name (r7o-format o)) (symbol-name format))
                    (or (null field) (string= (symbol-name (r7o-field o)) (symbol-name field))))
            collect o))

  (defparameter *r700-cf-kinds* '((cf_word1 . 0) (cf_alu_word1 . 1) (cf_alloc_export_word1 . 2))
    "the CF formats' second doublewords and their kinds")

  (defun r700-cf-kind-of (w1)
    "the kinds whose CF_INST holds one of their values in W1 (compile time)"
    (loop for (fmt . kind) in *r700-cf-kinds*
          for (lsb w) = (r700-field-of fmt 'cf_inst)
          when (assoc (ldb (byte w lsb) w1) (r700-ops-of fmt 'cf_inst)) collect kind)))

(defmacro define-r700-definsns ()
  ;; no word of bits [29:23] two CF formats take
  (dotimes (v 128)
    (let ((kinds (r700-cf-kind-of (ash v 23))))
      (when (> (length kinds) 1)
        (error "R700 CF_INST bits [29:23] = ~D match the formats ~S" v kinds))))
  (let ((cf-forms nil) (cf-ops nil) (cf-kinds nil)
        (alu-forms nil) (alu-ops nil)
        (tex-forms nil) (tex-ops nil)
        (vtx-forms nil) (vtx-ops nil))
    ;; CF: CF_WORD1 (kind 0), CF_ALU_WORD1 (kind 1), CF_ALLOC_EXPORT_WORD1 (kind 2)
    (dolist (o (r700-op-structs-of 'cf_word1 'cf_inst))
      (push `(definsn r700-cf ,(r7o-name o)
               ,(format nil "b:1 wqm:1 ~7,'0B vpm:1 eop:1 rsv:1 cnt3:1 callcnt:6 cnt:3 cond:2 cfc:5 pop:3" (r7o-value o))
               (:asm ,(string-downcase (symbol-name (r7o-name o))))
               ,(r7o-index o))
            cf-forms)
      (push (r7o-index o) cf-ops)
      (push 0 cf-kinds))
    (dolist (o (r700-op-structs-of 'cf_alu_word1 'cf_inst))
      (push `(definsn r700-cf ,(r7o-name o)
               ,(format nil "b:1 wqm:1 ~4,'0B alt:1 cnt:7 ka1:8 ka0:8 km1:2" (r7o-value o))
               (:asm ,(string-downcase (symbol-name (r7o-name o))))
               ,(r7o-index o))
            cf-forms)
      (push (r7o-index o) cf-ops)
      (push 1 cf-kinds))
    (dolist (o (r700-op-structs-of 'cf_alloc_export_word1 'cf_inst))
      (push `(definsn r700-cf ,(r7o-name o)
               ,(format nil "b:1 wqm:1 ~7,'0B vpm:1 eop:1 burst:4 rest:17" (r7o-value o))
               (:asm ,(string-downcase (symbol-name (r7o-name o))))
               ,(r7o-index o))
            cf-forms)
      (push (r7o-index o) cf-ops)
      (push 2 cf-kinds))
    ;; ALU: ALU_WORD1_OP2_V2 ([17:7], top 3 bits 000) and ALU_WORD1_OP3 ([17:13], top 3 bits nonzero)
    (dolist (o (r700-op-structs-of 'alu_word1_op2_v2 'alu_inst))
      (push `(definsn r700-alu ,(r7o-name o)
               ,(format nil "clamp:1 delem:2 drel:1 dgpr:7 bswz:3 ~11,'0B omod:2 wm:1 upred:1 uexec:1 s1abs:1 s0abs:1" (r7o-value o))
               (:asm ,(string-downcase (symbol-name (r7o-name o))))
               ,(r7o-index o))
            alu-forms)
      (push (r7o-index o) alu-ops))
    (dolist (o (r700-op-structs-of 'alu_word1_op3 'alu_inst))
      (push `(definsn r700-alu ,(r7o-name o)
               ,(format nil "clamp:1 delem:2 drel:1 dgpr:7 bswz:3 ~5,'0B s2neg:1 s2ch:2 s2rel:1 s2sel:9" (r7o-value o))
               (:asm ,(string-downcase (symbol-name (r7o-name o))))
               ,(r7o-index o))
            alu-forms)
      (push (r7o-index o) alu-ops))
    ;; TEX: TEX_WORD0 ([4:0])
    (dolist (o (r700-op-structs-of 'tex_word0 'tex_inst))
      (push `(definsn r700-tex ,(r7o-name o)
               ,(format nil "rsv1:7 alt:1 srel:1 sgpr:7 rid:8 fwq:1 rsv0:1 bc:1 ~5,'0B" (r7o-value o))
               (:asm ,(string-downcase (symbol-name (r7o-name o))))
               ,(r7o-index o))
            tex-forms)
      (push (r7o-index o) tex-ops))
    ;; VTX/MEM: VTX_WORD0 (vtx_inst != 2) + VTX_INST_MEM (vtx_inst = 2) by MEM_OP [10:8]
    (dolist (o (r700-op-structs-of 'vtx_word0 'vtx_inst))
      (unless (= (r7o-value o) 2)
        (push `(definsn r700-vtx ,(r7o-name o)
                 ,(format nil "mfc:6 sx:2 srel:1 sgpr:7 bid:8 fwq:1 ftype:2 ~5,'0B" (r7o-value o))
                 (:asm ,(string-downcase (symbol-name (r7o-name o))))
                 ,(r7o-index o))
              vtx-forms)
        (push (r7o-index o) vtx-ops)))
    (dolist (o (r700-op-structs-of 'mem_rd_word0 'mem_op))
      (when (member (r7o-value o) '(0 1 2))
        (push `(definsn r700-vtx ,(r7o-name o)
                 ,(format nil "rsv1:2 bcnt:4 sx:2 srel:1 sgpr:7 rsv0:1 req:2 idx:1 unc:1 ~3,'0B fwq:1 esz:2 00010" (r7o-value o))
                 (:asm ,(string-downcase (symbol-name (r7o-name o))))
                 ,(r7o-index o))
              vtx-forms)
        (push (r7o-index o) vtx-ops)))
    (dolist (o (r700-op-structs-of 'mem_dsw_word0 'mem_op))
      (when (= (r7o-value o) 4)
        (push `(definsn r700-vtx ,(r7o-name o)
                 "sw:3 sz:3 sy:3 sx:3 srm:2 sgpr:7 100 rsv:3 00010"
                 (:asm ,(string-downcase (symbol-name (r7o-name o))))
                 ,(r7o-index o))
              vtx-forms)
        (push (r7o-index o) vtx-ops)))
    (dolist (o (r700-op-structs-of 'mem_dsr_word0 'mem_op))
      (when (= (r7o-value o) 5)
        (push `(definsn r700-vtx ,(r7o-name o)
                 "rdoff:6 sy:3 sx:3 srm:2 sgpr:7 101 rsv:3 00010"
                 (:asm ,(string-downcase (symbol-name (r7o-name o))))
                 ,(r7o-index o))
              vtx-forms)
        (push (r7o-index o) vtx-ops)))
    (setq cf-forms (nreverse cf-forms) cf-ops (nreverse cf-ops) cf-kinds (nreverse cf-kinds)
          alu-forms (nreverse alu-forms) alu-ops (nreverse alu-ops)
          tex-forms (nreverse tex-forms) tex-ops (nreverse tex-ops)
          vtx-forms (nreverse vtx-forms) vtx-ops (nreverse vtx-ops))
    `(progn
       ,@cf-forms
       ,@alu-forms
       ,@tex-forms
       ,@vtx-forms
       (defparameter *r700-cf-op-map* (coerce ',cf-ops '(simple-array (signed-byte 32) (*))))
       (declaim (type (simple-array (signed-byte 32) (,(length cf-ops))) *r700-cf-op-map*))
       (defparameter *r700-cf-kind-map* (coerce ',cf-kinds '(simple-array (signed-byte 32) (*))))
       (declaim (type (simple-array (signed-byte 32) (,(length cf-kinds))) *r700-cf-kind-map*))
       (defparameter *r700-alu-op-map* (coerce ',alu-ops '(simple-array (signed-byte 32) (*))))
       (declaim (type (simple-array (signed-byte 32) (,(length alu-ops))) *r700-alu-op-map*))
       (defparameter *r700-tex-op-map* (coerce ',tex-ops '(simple-array (signed-byte 32) (*))))
       (declaim (type (simple-array (signed-byte 32) (,(length tex-ops))) *r700-tex-op-map*))
       (defparameter *r700-vtx-op-map* (coerce ',vtx-ops '(simple-array (signed-byte 32) (*))))
       (declaim (type (simple-array (signed-byte 32) (,(length vtx-ops))) *r700-vtx-op-map*)))))

(define-r700-definsns)

(define-decoder r700-cf-decode r700-cf)
(define-decoder r700-alu-decode r700-alu)
(define-decoder r700-tex-decode r700-tex)
(define-decoder r700-vtx-decode r700-vtx)

(defun r700-cf-kind (w1)
  (declare (type (unsigned-byte 32) w1))
  (let ((idx (r700-cf-decode w1)))
    (declare (type (signed-byte 32) idx))
    (if (< idx 0) -1 (aref *r700-cf-kind-map* idx))))

(defun r700-cf-op (w1)
  (declare (type (unsigned-byte 32) w1))
  (let ((idx (r700-cf-decode w1)))
    (declare (type (signed-byte 32) idx))
    (if (< idx 0) -1 (aref *r700-cf-op-map* idx))))

(defun r700-alu-op3-p (w1)
  (declare (type (unsigned-byte 32) w1))
  (/= (ldb (byte 3 15) w1) 0))

(defun r700-alu-op (w1)
  (declare (type (unsigned-byte 32) w1))
  (let ((idx (r700-alu-decode w1)))
    (declare (type (signed-byte 32) idx))
    (if (< idx 0) -1 (aref *r700-alu-op-map* idx))))

(defun r700-fetch-op (w0 vtx)
  (declare (type (unsigned-byte 32) w0) (type (unsigned-byte 1) vtx))
  (if (= vtx 0)
      (let ((idx (r700-tex-decode w0)))
        (declare (type (signed-byte 32) idx))
        (if (< idx 0) -1 (aref *r700-tex-op-map* idx)))
      (let ((idx (r700-vtx-decode w0)))
        (declare (type (signed-byte 32) idx))
        (if (< idx 0) -1 (aref *r700-vtx-op-map* idx)))))

(defmacro define-r700-say-op ()
  `(defun r700-say-op (index)
     (declare (type (signed-byte 32) index))
     (case index
       ,@(mapcar (lambda (o) `(,(r7o-index o) (host-write-string ,(string-downcase (symbol-name (r7o-name o))))))
                 (r700-opcodes))
       (t (host-write-string "?")))
     nil))

(declaim (notinline r700-say-op))
(define-r700-say-op)
