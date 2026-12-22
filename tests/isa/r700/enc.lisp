;; The R700's formats and opcodes (src/isa/r700/gen, from AMD's guide): the table's size, each format's
;; fields within its doubleword, each opcode placed in its doubleword decoded back to itself.
(in-package :isa.r700)

(defvar *fails* 0)
(defun check (what ok)
  (format t "~52A ~:[WRONG~;ok~]~%" what ok)
  (unless ok (incf *fails*)))

(defun ops (format field)
  (remove-if-not (lambda (o) (and (string= (symbol-name (r7o-format o)) format)
                                  (string= (symbol-name (r7o-field o)) field)))
                 (r700-opcodes)))
(defun place (format field value)
  (let ((f (assoc field (r7f-fields (find-r700-format (intern format :isa.r700))) :key #'symbol-name :test #'string=)))
    (dpb value (byte (third f) (second f)) 0)))

(check "28 formats" (= (length (r700-formats)) 28))
(check "no field past bit 31, none overlapping"
       (every (lambda (f)
                (let ((seen 0))
                  (every (lambda (x) (let ((m (ash (1- (ash 1 (third x))) (second x))))
                                       (prog1 (and (<= (+ (second x) (third x)) 32) (= (logand seen m) 0))
                                         (setq seen (logior seen m)))))
                         (r7f-fields f))))
              (r700-formats)))
(dolist (c '(("CF_WORD1" "CF_INST" 26) ("CF_ALU_WORD1" "CF_INST" 7) ("CF_ALLOC_EXPORT_WORD1" "CF_INST" 10)
             ("ALU_WORD1_OP2_V2" "ALU_INST" 115) ("ALU_WORD1_OP3" "ALU_INST" 22) ("VTX_WORD0" "VTX_INST" 3)
             ("TEX_WORD0" "TEX_INST" 29)))
  (check (format nil "~(~A~) ~(~A~): ~D opcodes" (first c) (second c) (third c))
         (= (length (ops (first c) (second c))) (third c))))

(check "each CF opcode decodes to itself"
       (every (lambda (fmt) (every (lambda (o) (= (r700-cf-op (place fmt "CF_INST" (r7o-value o))) (r7o-index o)))
                                   (ops fmt "CF_INST")))
              '("CF_WORD1" "CF_ALU_WORD1" "CF_ALLOC_EXPORT_WORD1")))
(check "each OP2 opcode decodes to itself, not OP3"
       (every (lambda (o) (let ((w (place "ALU_WORD1_OP2_V2" "ALU_INST" (r7o-value o))))
                            (and (not (r700-alu-op3-p w)) (= (r700-alu-op w) (r7o-index o)))))
              (ops "ALU_WORD1_OP2_V2" "ALU_INST")))
(check "each OP3 opcode decodes to itself, as OP3"
       (every (lambda (o) (let ((w (place "ALU_WORD1_OP3" "ALU_INST" (r7o-value o))))
                            (and (r700-alu-op3-p w) (= (r700-alu-op w) (r7o-index o)))))
              (ops "ALU_WORD1_OP3" "ALU_INST")))
(check "each TEX opcode decodes to itself in a texture clause"
       (every (lambda (o) (= (r700-fetch-op (place "TEX_WORD0" "TEX_INST" (r7o-value o)) 0) (r7o-index o)))
              (ops "TEX_WORD0" "TEX_INST")))
(check "VTX_INST_FETCH and _SEMANTIC in a vertex clause"
       (every (lambda (o) (or (= (r7o-value o) 2) (= (r700-fetch-op (place "VTX_WORD0" "VTX_INST" (r7o-value o)) 1) (r7o-index o))))
              (ops "VTX_WORD0" "VTX_INST")))
(check "VTX_INST_MEM: MEM_OP 0 a scratch read, 4 a data share write, 5 its read"
       (and (string= (symbol-name (r7o-name (nth (r700-fetch-op (logior 2 (ash 0 8)) 1) (r700-opcodes)))) "MEM_OP_RD_SCRATCH")
            (string= (symbol-name (r7o-format (nth (r700-fetch-op (logior 2 (ash 4 8)) 1) (r700-opcodes)))) "MEM_DSW_WORD0")
            (string= (symbol-name (r7o-format (nth (r700-fetch-op (logior 2 (ash 5 8)) 1) (r700-opcodes)))) "MEM_DSR_WORD0")))
(check "CF_INST 25 (reserved in CF_WORD1): -1" (= (r700-cf-op (ash 25 23)) -1))

(format t "opcodes: ~D; ALU OP2 0-4: ~{~(~A~)~^ ~}~%" (length (r700-opcodes))
        (mapcar (lambda (o) (r7o-name o)) (subseq (ops "ALU_WORD1_OP2_V2" "ALU_INST") 0 5)))
(format t "~D wrong~%" *fails*)
(unless (= *fails* 0) (error "the R700's encodings differ from the guide's"))

;; core:definsn decoder sanity (CF, ALU OP2/OP3, TEX, VTX/MEM, and illegal encodings)
(unless (and (>= (r700-cf-decode (ash 0 23)) 0)
             (>= (r700-cf-decode (ash 8 26)) 0)
             (/= (r700-cf-decode (ash 0 23)) (r700-cf-decode (ash 8 26)))
             (= (r700-cf-decode (ash 25 23)) -1)
             (>= (r700-alu-decode (ash 0 7)) 0)
             (>= (r700-alu-decode (ash 16 13)) 0)
             (/= (r700-alu-decode (ash 0 7)) (r700-alu-decode (ash 16 13)))
             (>= (r700-tex-decode 16) 0)
             (>= (r700-vtx-decode 0) 0)
             (>= (r700-vtx-decode (logior 2 (ash 5 8))) 0)
             (= (r700-vtx-decode (logior 2 (ash 3 8))) -1))
  (error "r700 core:definsn decoder sanity failed"))
