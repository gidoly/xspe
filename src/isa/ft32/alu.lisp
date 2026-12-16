;;;; alu.lisp - FTDI FT32 ALU, bitfield, compare/test, LDK, and FFU arithmetic instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

;;; Helper macro for ALUOP register (rimm[10]=0) and signed imm10 (rimm[10]=1) pairs
(defmacro def-ft32-alu (reg-name imm-name al-bits reg-doc imm-doc rhs)
  (let ((reg-body (sublis '((%a . (reg gpr r1)) (%b . (reg gpr r2))) rhs))
        (imm-body (sublis '((%a . (reg gpr r1)) (%b . (wrap 32 (sext 10 k10)))) rhs)))
    `(progn
       (defft32 ,reg-name ,(format nil "01000 -- rd:5 r1:5 0 ----- r2:5 ~A" al-bits)
         (:asm ,(string-downcase reg-name) rd r1 r2)
         (:doc ,reg-doc)
         (set-reg gpr rd ,reg-body))
       (defft32 ,imm-name ,(format nil "01000 -- rd:5 r1:5 1 k10:10 ~A" al-bits)
         (:asm ,(string-downcase imm-name) rd r1 k10)
         (:doc ,imm-doc)
         (set-reg gpr rd ,imm-body)))))

;;; ---- Pattern #x08 (01000): ALUOP ----

(def-ft32-alu add addi "0000"
  "Add registers: rd = r1 + r2"
  "Add signed 10-bit immediate: rd = r1 + sext10(k10)"
  (wrap 32 (+ %a %b)))

(def-ft32-alu ror rori "0001"
  "Rotate right: rd = ror32(r1, r2 & 31)"
  "Rotate right immediate: rd = ror32(r1, k10 & 31)"
  (let ((s (logand %b 31)))
    (if (= s 0)
        (wrap 32 %a)
        (wrap 32 (logior (ash (wrap 32 %a) (- s))
                         (ash (wrap 32 %a) (- 32 s)))))))

(def-ft32-alu sub subi "0010"
  "Subtract registers: rd = r1 - r2"
  "Subtract signed 10-bit immediate: rd = r1 - sext10(k10)"
  (wrap 32 (- %a %b)))

(def-ft32-alu ldl ldli "0011"
  "Load low 10 bits: rd = (r1 << 10) | (r2 & 0x3FF)"
  "Load low 10 bits immediate: rd = (r1 << 10) | (k10 & 0x3FF)"
  (logior (wrap 32 (ash %a 10)) (logand %b #x3FF)))

(def-ft32-alu logand_r andi "0100"
  "Bitwise AND: rd = r1 & r2"
  "Bitwise AND immediate: rd = r1 & sext10(k10)"
  (wrap 32 (logand %a %b)))

(def-ft32-alu logior_r ori "0101"
  "Bitwise OR: rd = r1 | r2"
  "Bitwise OR immediate: rd = r1 | sext10(k10)"
  (wrap 32 (logior %a %b)))

(def-ft32-alu logxor_r xori "0110"
  "Bitwise XOR: rd = r1 ^ r2"
  "Bitwise XOR immediate: rd = r1 ^ sext10(k10)"
  (wrap 32 (logxor %a %b)))

(def-ft32-alu xnor xnori "0111"
  "Bitwise XNOR: rd = ~(r1 ^ r2)"
  "Bitwise XNOR immediate: rd = ~(r1 ^ sext10(k10))"
  (wrap 32 (lognot (logxor %a %b))))

(def-ft32-alu ashl ashli "1000"
  "Shift left: rd = r1 << (r2 & 31)"
  "Shift left immediate: rd = r1 << (k10 & 31)"
  (wrap 32 (ash %a (logand %b 31))))

(def-ft32-alu lshr lshri "1001"
  "Logical shift right: rd = r1 >> (r2 & 31)"
  "Logical shift right immediate: rd = r1 >> (k10 & 31)"
  (ash (wrap 32 %a) (- (logand %b 31))))

(def-ft32-alu ashr ashri "1010"
  "Arithmetic shift right: rd = sext32(r1) >> (r2 & 31)"
  "Arithmetic shift right immediate: rd = sext32(r1) >> (k10 & 31)"
  (wrap 32 (ash (sext 32 %a) (- (logand %b 31)))))

(def-ft32-alu bins binsi "1011"
  "Bitfield insert: replace len bits of r1 at pos with fill from r2"
  "Bitfield insert immediate: replace len bits of r1 at pos with sign fill from k10"
  (let* ((bv %b)
         (pos (logand bv 31))
         (raw-len (logand (ash bv -5) #xF))
         (len (if (= raw-len 0) 16 raw-len))
         (fill (ash (wrap 32 bv) -10))
         (mask (wrap 32 (ash (1- (ash 1 len)) pos))))
    (logior (logand %a (wrap 32 (lognot mask)))
            (logand (wrap 32 (ash fill pos)) mask))))

(def-ft32-alu bexts bextsi "1100"
  "Signed bitfield extract from r1 using descriptor in r2"
  "Signed bitfield extract from r1 using immediate descriptor k10"
  (let* ((bv %b)
         (pos (logand bv 31))
         (raw-len (logand (ash bv -5) #xF))
         (len (if (= raw-len 0) 16 raw-len))
         (sh (- 32 len))
         (shifted (ash (wrap 32 %a) (- pos))))
    (wrap 32 (ash (sext 32 (wrap 32 (ash shifted sh))) (- sh)))))

(def-ft32-alu bextu bextui "1101"
  "Unsigned bitfield extract from r1 using descriptor in r2"
  "Unsigned bitfield extract from r1 using immediate descriptor k10"
  (let* ((bv %b)
         (pos (logand bv 31))
         (raw-len (logand (ash bv -5) #xF))
         (len (if (= raw-len 0) 16 raw-len)))
    (logand (ash (wrap 32 %a) (- pos)) (1- (ash 1 len)))))

(def-ft32-alu flip flipi "1110"
  "Bit-reverse / butterfly flip r1 controlled by low 5 bits of r2"
  "Bit-reverse / butterfly flip r1 controlled by low 5 bits of k10"
  (ft32-flip %a %b))

;;; ---- Pattern #x0B (01011): CMPOP ($cc = r30) ----

(defmacro def-ft32-cmp-width (sfx dw-bits bits dwsiz)
  (let ((addcc-r (intern (format nil "ADDCC~A" sfx) :isa.ft32))
        (addcc-i (intern (format nil "ADDCCI~A" sfx) :isa.ft32))
        (cmp-r   (intern (format nil "CMP~A" sfx) :isa.ft32))
        (cmp-i   (intern (format nil "CMPI~A" sfx) :isa.ft32))
        (tst-r   (intern (format nil "TST~A" sfx) :isa.ft32))
        (tst-i   (intern (format nil "TSTI~A" sfx) :isa.ft32))
        (btst-r  (intern (format nil "BTST~A" sfx) :isa.ft32))
        (btst-i  (intern (format nil "BTSTI~A" sfx) :isa.ft32)))
    `(progn
       (defft32 ,addcc-r ,(format nil "01011 ~A 11110 r1:5 0 ----- r2:5 0000" dw-bits)
         (:asm ,(string-downcase addcc-r) r1 r2)
         (:doc "Add and set $cc flags (without writing result register)")
         (let* ((a (reg gpr r1)) (b (reg gpr r2)) (res (wrap 32 (+ a b))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 0))))
       (defft32 ,addcc-i ,(format nil "01011 ~A 11110 r1:5 1 k10:10 0000" dw-bits)
         (:asm ,(string-downcase addcc-i) r1 k10)
         (:doc "Add signed 10-bit immediate and set $cc flags")
         (let* ((a (reg gpr r1)) (b (wrap 32 (sext 10 k10))) (res (wrap 32 (+ a b))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 0))))
       (defft32 ,cmp-r ,(format nil "01011 ~A 11110 r1:5 0 ----- r2:5 0010" dw-bits)
         (:asm ,(string-downcase cmp-r) r1 r2)
         (:doc "Compare r1 - r2 and set $cc flags")
         (let* ((a (reg gpr r1)) (b (reg gpr r2)) (res (wrap 32 (- a b))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 2))))
       (defft32 ,cmp-i ,(format nil "01011 ~A 11110 r1:5 1 k10:10 0010" dw-bits)
         (:asm ,(string-downcase cmp-i) r1 k10)
         (:doc "Compare r1 - sext10(k10) and set $cc flags")
         (let* ((a (reg gpr r1)) (b (wrap 32 (sext 10 k10))) (res (wrap 32 (- a b))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 2))))
       (defft32 ,tst-r ,(format nil "01011 ~A 11110 r1:5 0 ----- r2:5 0100" dw-bits)
         (:asm ,(string-downcase tst-r) r1 r2)
         (:doc "Test r1 & r2 and set $cc flags")
         (let* ((a (reg gpr r1)) (b (reg gpr r2)) (res (wrap 32 (logand a b))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 4))))
       (defft32 ,tst-i ,(format nil "01011 ~A 11110 r1:5 1 k10:10 0100" dw-bits)
         (:asm ,(string-downcase tst-i) r1 k10)
         (:doc "Test r1 & sext10(k10) and set $cc flags")
         (let* ((a (reg gpr r1)) (b (wrap 32 (sext 10 k10))) (res (wrap 32 (logand a b))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 4))))
       (defft32 ,btst-r ,(format nil "01011 ~A 11110 r1:5 0 ----- r2:5 1100" dw-bits)
         (:asm ,(string-downcase btst-r) r1 r2)
         (:doc "Bitfield extract/test r1 using descriptor r2 and set $cc flags")
         (let* ((a (reg gpr r1)) (b (reg gpr r2))
                (pos (logand b 31))
                (raw-len (logand (ash b -5) #xF))
                (len (if (= raw-len 0) 16 raw-len))
                (sh (- 32 len))
                (res (wrap 32 (ash (sext 32 (wrap 32 (ash (ash a (- pos)) sh))) (- sh)))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 12))))
       (defft32 ,btst-i ,(format nil "01011 ~A 11110 r1:5 1 k10:10 1100" dw-bits)
         (:asm ,(string-downcase btst-i) r1 k10)
         (:doc "Bitfield extract/test r1 using descriptor k10 and set $cc flags")
         (let* ((a (reg gpr r1)) (b (wrap 32 (sext 10 k10)))
                (pos (logand b 31))
                (raw-len (logand (ash b -5) #xF))
                (len (if (= raw-len 0) 16 raw-len))
                (sh (- 32 len))
                (res (wrap 32 (ash (sext 32 (wrap 32 (ash (ash a (- pos)) sh))) (- sh)))))
           (set-reg gpr 30 (ft32-cc-flags ,bits ,dwsiz a b res 12)))))))

(def-ft32-cmp-width ".B" "00" 8  7)
(def-ft32-cmp-width ".S" "01" 16 15)
(def-ft32-cmp-width ".L" "10" 32 31)

;;; ---- Pattern #x0C (01100): LDK (load 20-bit signed immediate) ----

(defft32 ldk "01100 -- rd:5 k20:20"
  (:asm "ldk" rd k20)
  (:doc "Load signed 20-bit immediate: rd = sext20(k20)")
  (set-reg gpr rd (wrap 32 (sext 20 k20))))

;;; ---- Pattern #x1E (11110): FFUOP arithmetic (udiv, umod, div, mod, mul, muluh) ----

(defmacro def-ft32-ffu-arith (reg-name imm-name al-bits reg-doc imm-doc rhs)
  (let ((reg-body (sublis '((%a . (reg gpr r1)) (%b . (reg gpr r2))) rhs))
        (imm-body (sublis '((%a . (reg gpr r1)) (%b . (wrap 32 (sext 10 k10)))) rhs)))
    `(progn
       (defft32 ,reg-name ,(format nil "11110 -- rd:5 r1:5 0 ----- r2:5 ~A" al-bits)
         (:asm ,(string-downcase reg-name) rd r1 r2)
         (:doc ,reg-doc)
         ,reg-body)
       (defft32 ,imm-name ,(format nil "11110 -- rd:5 r1:5 1 k10:10 ~A" al-bits)
         (:asm ,(string-downcase imm-name) rd r1 k10)
         (:doc ,imm-doc)
         ,imm-body))))

(def-ft32-ffu-arith udiv udivi "0000"
  "Unsigned divide: rd = r1 / r2"
  "Unsigned divide immediate: rd = r1 / sext10(k10)"
  (let ((d (wrap 32 %b)))
    (if (= d 0)
        (raise :divzero)
        (set-reg gpr rd (wrap 32 (truncate (wrap 32 %a) d))))))

(def-ft32-ffu-arith umod umodi "0001"
  "Unsigned modulo: rd = r1 % r2"
  "Unsigned modulo immediate: rd = r1 % sext10(k10)"
  (let ((d (wrap 32 %b)))
    (if (= d 0)
        (raise :divzero)
        (set-reg gpr rd (wrap 32 (rem (wrap 32 %a) d))))))

(def-ft32-ffu-arith div divi "0010"
  "Signed divide: rd = sext32(r1) / sext32(r2)"
  "Signed divide immediate: rd = sext32(r1) / sext10(k10)"
  (let ((sa (sext 32 %a)) (sb (sext 32 %b)))
    (if (= sb 0)
        (raise :divzero)
        (if (and (= sa #x-80000000) (= sb -1))
            (set-reg gpr rd #x80000000)
            (set-reg gpr rd (wrap 32 (truncate sa sb)))))))

(def-ft32-ffu-arith mod modi "0011"
  "Signed modulo: rd = sext32(r1) % sext32(r2)"
  "Signed modulo immediate: rd = sext32(r1) % sext10(k10)"
  (let ((sa (sext 32 %a)) (sb (sext 32 %b)))
    (if (= sb 0)
        (raise :divzero)
        (if (and (= sa #x-80000000) (= sb -1))
            (set-reg gpr rd 0)
            (set-reg gpr rd (wrap 32 (rem sa sb)))))))

(def-ft32-ffu-arith mul muli "1000"
  "Multiply low 32 bits: rd = (r1 * r2) & 0xFFFFFFFF"
  "Multiply low 32 bits immediate: rd = (r1 * sext10(k10)) & 0xFFFFFFFF"
  (set-reg gpr rd (wrap 32 (* %a %b))))

(def-ft32-ffu-arith muluh muluhi "1001"
  "Unsigned multiply high 32 bits: rd = ((u64)r1 * (u64)r2) >> 32"
  "Unsigned multiply high 32 bits immediate: rd = ((u64)r1 * (u64)sext10(k10)) >> 32"
  (set-reg gpr rd (wrap 32 (ash (* (wrap 32 %a) (wrap 32 %b)) -32))))
