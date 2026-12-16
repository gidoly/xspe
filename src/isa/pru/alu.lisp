;;;; alu.lisp - TI PRU Format 1 ALU (full 32-bit tiles and sliced register variants),
;;;;            Format 2 LDI and LMBD instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

;;; ---- Format 1 (#b000): Full 32-bit register/imm8 pairs (RSEL = 111) + Sliced fallbacks ----

(defmacro def-pru-alu-plain (name-r name-i sname-r sname-i subop-bits doc-r doc-i expr)
  (let ((body-r   (sublis '((%a . (reg gpr rs1)) (%b . (reg gpr rs2))) expr))
        (body-i   (sublis '((%a . (reg gpr rs1)) (%b . imm8)) expr))
        (sbody-r  (sublis '((%a . (pru-read-slice cpu rs1 rs1sel))
                            (%b . (pru-read-slice cpu rs2 rs2sel))) expr))
        (sbody-i  (sublis '((%a . (pru-read-slice cpu rs1 rs1sel))
                            (%b . imm8)) expr)))
    `(progn
       (defpru ,name-r ,(format nil "000 ~A 0 111 rs2:5 111 rs1:5 111 rd:5" subop-bits)
         (:asm ,(string-downcase name-r) rd rs1 rs2)
         (:doc ,doc-r)
         (set-reg gpr rd ,body-r))
       (defpru ,name-i ,(format nil "000 ~A 1 imm8:8 111 rs1:5 111 rd:5" subop-bits)
         (:asm ,(string-downcase name-i) rd rs1 imm8)
         (:doc ,doc-i)
         (set-reg gpr rd ,body-i))
       (defpru ,sname-r ,(format nil "000 ~A 0 rs2sel:3 rs2:5 rs1sel:3 rs1:5 rdsel:3 rd:5" subop-bits)
         (:asm ,(string-downcase sname-r) rd rdsel rs1 rs1sel rs2 rs2sel)
         (:doc ,(concatenate 'string doc-r " (sliced)"))
         (pru-write-slice cpu rd rdsel ,sbody-r))
       (defpru ,sname-i ,(format nil "000 ~A 1 imm8:8 rs1sel:3 rs1:5 rdsel:3 rd:5" subop-bits)
         (:asm ,(string-downcase sname-i) rd rdsel rs1 rs1sel imm8)
         (:doc ,(concatenate 'string doc-i " (sliced)"))
         (pru-write-slice cpu rd rdsel ,sbody-i)))))

(defmacro def-pru-alu-carry (name-r name-i sname-r sname-i subop-bits doc-r doc-i expr carry-expr)
  (let ((body-r   (sublis '((%a . (reg gpr rs1)) (%b . (reg gpr rs2)) (%w . 32)) expr))
        (carry-r  (sublis '((%a . (reg gpr rs1)) (%b . (reg gpr rs2)) (%w . 32)) carry-expr))
        (body-i   (sublis '((%a . (reg gpr rs1)) (%b . imm8) (%w . 32)) expr))
        (carry-i  (sublis '((%a . (reg gpr rs1)) (%b . imm8) (%w . 32)) carry-expr))
        (sbody-r  (sublis '((%a . a) (%b . b) (%w . w)) expr))
        (scarry-r (sublis '((%a . a) (%b . b) (%w . w)) carry-expr)))
    `(progn
       (defpru ,name-r ,(format nil "000 ~A 0 111 rs2:5 111 rs1:5 111 rd:5" subop-bits)
         (:asm ,(string-downcase name-r) rd rs1 rs2)
         (:doc ,doc-r)
         (let ((res ,body-r)
               (c ,carry-r))
           (set-reg gpr rd res)
           (setf (pru-carry cpu) c)))
       (defpru ,name-i ,(format nil "000 ~A 1 imm8:8 111 rs1:5 111 rd:5" subop-bits)
         (:asm ,(string-downcase name-i) rd rs1 imm8)
         (:doc ,doc-i)
         (let ((res ,body-i)
               (c ,carry-i))
           (set-reg gpr rd res)
           (setf (pru-carry cpu) c)))
       (defpru ,sname-r ,(format nil "000 ~A 0 rs2sel:3 rs2:5 rs1sel:3 rs1:5 rdsel:3 rd:5" subop-bits)
         (:asm ,(string-downcase sname-r) rd rdsel rs1 rs1sel rs2 rs2sel)
         (:doc ,(concatenate 'string doc-r " (sliced)"))
         (let* ((w (pru-rsel-width rdsel))
                (a (pru-read-slice cpu rs1 rs1sel))
                (b (pru-read-slice cpu rs2 rs2sel))
                (res ,sbody-r)
                (c ,scarry-r))
           (pru-write-slice cpu rd rdsel res)
           (setf (pru-carry cpu) c)))
       (defpru ,sname-i ,(format nil "000 ~A 1 imm8:8 rs1sel:3 rs1:5 rdsel:3 rd:5" subop-bits)
         (:asm ,(string-downcase sname-i) rd rdsel rs1 rs1sel imm8)
         (:doc ,(concatenate 'string doc-i " (sliced)"))
         (let* ((w (pru-rsel-width rdsel))
                (a (pru-read-slice cpu rs1 rs1sel))
                (b imm8)
                (res ,sbody-r)
                (c ,scarry-r))
           (pru-write-slice cpu rd rdsel res)
           (setf (pru-carry cpu) c))))))

;;; Arithmetic with carry/borrow (0000..0011, 0110..0111)
(def-pru-alu-carry add addi add_s addi_s "0000"
  "Add registers and update carry: rd = rs1 + rs2"
  "Add imm8 and update carry: rd = rs1 + imm8"
  (wrap 32 (+ %a %b))
  (logand (ash (+ %a %b) (- %w)) 1))

(def-pru-alu-carry adc adci adc_s adci_s "0001"
  "Add registers with carry: rd = rs1 + rs2 + carry"
  "Add imm8 with carry: rd = rs1 + imm8 + carry"
  (wrap 32 (+ %a %b (pru-carry cpu)))
  (logand (ash (+ %a %b (pru-carry cpu)) (- %w)) 1))

(def-pru-alu-carry sub subi sub_s subi_s "0010"
  "Subtract registers and update carry (1=no borrow): rd = rs1 - rs2"
  "Subtract imm8 and update carry (1=no borrow): rd = rs1 - imm8"
  (wrap 32 (- %a %b))
  (logxor (logand (ash (- %a %b) (- %w)) 1) 1))

(def-pru-alu-carry suc suci suc_s suci_s "0011"
  "Subtract with borrow: rd = rs1 - rs2 - !carry"
  "Subtract imm8 with borrow: rd = rs1 - imm8 - !carry"
  (wrap 32 (- %a %b (logxor (pru-carry cpu) 1)))
  (logxor (logand (ash (- %a %b (logxor (pru-carry cpu) 1)) (- %w)) 1) 1))

(def-pru-alu-carry rsb rsbi rsb_s rsbi_s "0110"
  "Reverse subtract registers: rd = rs2 - rs1"
  "Reverse subtract imm8: rd = imm8 - rs1"
  (wrap 32 (- %b %a))
  (logxor (logand (ash (- %b %a) (- %w)) 1) 1))

(def-pru-alu-carry rsc rsci rsc_s rsci_s "0111"
  "Reverse subtract with borrow: rd = rs2 - rs1 - !carry"
  "Reverse subtract imm8 with borrow: rd = imm8 - rs1 - !carry"
  (wrap 32 (- %b %a (logxor (pru-carry cpu) 1)))
  (logxor (logand (ash (- %b %a (logxor (pru-carry cpu) 1)) (- %w)) 1) 1))

;;; Shifts, logic, min/max, bit clr/set (0100..0101, 1000..1111)
(def-pru-alu-plain lsl lsli lsl_s lsli_s "0100"
  "Logical shift left: rd = rs1 << (rs2 & 31)"
  "Logical shift left immediate: rd = rs1 << (imm8 & 31)"
  (wrap 32 (ash %a (logand %b 31))))

(def-pru-alu-plain lsr lsri lsr_s lsri_s "0101"
  "Logical shift right: rd = rs1 >> (rs2 & 31)"
  "Logical shift right immediate: rd = rs1 >> (imm8 & 31)"
  (ash (wrap 32 %a) (- (logand %b 31))))

(def-pru-alu-plain and_r andi and_s andi_s "1000"
  "Bitwise AND: rd = rs1 & rs2"
  "Bitwise AND immediate: rd = rs1 & imm8"
  (wrap 32 (logand %a %b)))

(def-pru-alu-plain or_r ori or_s ori_s "1001"
  "Bitwise OR: rd = rs1 | rs2"
  "Bitwise OR immediate: rd = rs1 | imm8"
  (wrap 32 (logior %a %b)))

(def-pru-alu-plain xor_r xori xor_s xori_s "1010"
  "Bitwise XOR: rd = rs1 ^ rs2"
  "Bitwise XOR immediate: rd = rs1 ^ imm8"
  (wrap 32 (logxor %a %b)))

(defpru not_r "000 1011 1 -------- 111 rs1:5 111 rd:5"
  (:asm "not_r" rd rs1)
  (:doc "Bitwise NOT: rd = ~rs1")
  (set-reg gpr rd (wrap 32 (lognot (reg gpr rs1)))))

(defpru not_s "000 1011 1 -------- rs1sel:3 rs1:5 rdsel:3 rd:5"
  (:asm "not_s" rd rdsel rs1 rs1sel)
  (:doc "Bitwise NOT (sliced)")
  (pru-write-slice cpu rd rdsel (wrap 32 (lognot (pru-read-slice cpu rs1 rs1sel)))))

(def-pru-alu-plain min_r mini min_s mini_s "1100"
  "Unsigned minimum: rd = min(rs1, rs2)"
  "Unsigned minimum immediate: rd = min(rs1, imm8)"
  (if (< (wrap 32 %a) (wrap 32 %b)) (wrap 32 %a) (wrap 32 %b)))

(def-pru-alu-plain max_r maxi max_s maxi_s "1101"
  "Unsigned maximum: rd = max(rs1, rs2)"
  "Unsigned maximum immediate: rd = max(rs1, imm8)"
  (if (> (wrap 32 %a) (wrap 32 %b)) (wrap 32 %a) (wrap 32 %b)))

(def-pru-alu-plain clr clri clr_s clri_s "1110"
  "Clear bit: rd = rs1 & ~(1 << (rs2 & 31))"
  "Clear bit immediate: rd = rs1 & ~(1 << (imm8 & 31))"
  (wrap 32 (logand %a (wrap 32 (lognot (wrap 32 (ash 1 (logand %b 31))))))))

(def-pru-alu-plain set_r seti set_s seti_s "1111"
  "Set bit: rd = rs1 | (1 << (rs2 & 31))"
  "Set bit immediate: rd = rs1 | (1 << (imm8 & 31))"
  (wrap 32 (logior %a (wrap 32 (ash 1 (logand %b 31))))))

;;; ---- Format 2 (#b001): LDI (#b0010) and LMBD (#b0011) ----

(defpru ldi "001 0010 0 imm16:16 111 rd:5"
  (:asm "ldi" rd imm16)
  (:doc "Load 16-bit unsigned immediate into full 32-bit register: rd = imm16")
  (set-reg gpr rd imm16))

(defpru ldi_s "001 0010 0 imm16:16 rdsel:3 rd:5"
  (:asm "ldi_s" rd rdsel imm16)
  (:doc "Load 16-bit immediate into register slice rdsel (used by ldi32)")
  (pru-write-slice cpu rd rdsel imm16))

(defpru lmbd "001 0011 0 rs2sel:3 rs2:5 rs1sel:3 rs1:5 rdsel:3 rd:5"
  (:asm "lmbd" rd rdsel rs1 rs1sel rs2 rs2sel)
  (:doc "Leftmost bit detect in rs1 matching bit 0 of rs2")
  (pru-write-slice cpu rd rdsel
                   (pru-lmbd-calc (pru-read-slice cpu rs1 rs1sel)
                                  (pru-rsel-width rs1sel)
                                  (pru-read-slice cpu rs2 rs2sel))))

(defpru lmbdi "001 0011 1 imm8:8 rs1sel:3 rs1:5 rdsel:3 rd:5"
  (:asm "lmbdi" rd rdsel rs1 rs1sel imm8)
  (:doc "Leftmost bit detect in rs1 matching bit 0 of imm8")
  (pru-write-slice cpu rd rdsel
                   (pru-lmbd-calc (pru-read-slice cpu rs1 rs1sel)
                                  (pru-rsel-width rs1sel)
                                  imm8)))
