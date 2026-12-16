;;;; mem.lisp - FTDI FT32 load, store, exchange, stack/frame, and FFU block/string instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

;;; Helper macro defining .b (dw=00), .s (dw=01), .l (dw=10) variants per memory pattern
(defmacro def-ft32-mem-widths (base-name pat-rest asm-fields doc-fmt body)
  `(progn
     ,@(loop for (sfx dw bits) in '((".B" "00" 8) (".S" "01" 16) (".L" "10" 32))
             for insn-sym = (intern (format nil "~A~A" base-name sfx) :isa.ft32)
             for pat = (format nil "~A ~A ~A" (subseq pat-rest 0 5) dw (subseq pat-rest 6))
             collect
             `(defft32 ,insn-sym ,pat
                (:asm ,(string-downcase insn-sym) ,@asm-fields)
                (:doc ,(format nil doc-fmt bits))
                ,(subst bits '%bits body)))))

;;; ---- Indirect offset loads/stores/exchanges: LDI (#x15), STI (#x16), LPMI (#x19), EXI (#x1D) ----

(def-ft32-mem-widths "LDI" "10101 rd:5 r1:5 k15:15" (rd r1 k15)
  "Load ~D-bit little-endian from RAM[r1 + ft32_k15(k15)] into rd"
  (set-reg gpr rd (mem %bits (wrap 32 (+ (reg gpr r1) (ft32-k15 k15))))))

(def-ft32-mem-widths "STI" "10110 rd:5 r1:5 k15:15" (rd r1 k15)
  "Store ~D-bit little-endian r1 to RAM[rd + ft32_k15(k15)]"
  (set-mem %bits (wrap 32 (+ (reg gpr rd) (ft32-k15 k15))) (reg gpr r1)))

(def-ft32-mem-widths "LPMI" "11001 rd:5 r1:5 k15:15" (rd r1 k15)
  "Load ~D-bit little-endian from PM[r1 + ft32_k15(k15)] into rd"
  (set-reg gpr rd (mem %bits (wrap 32 (+ (reg gpr r1) (ft32-k15 k15))))))

(def-ft32-mem-widths "EXI" "11101 rd:5 r1:5 k15:15" (rd r1 k15)
  "Exchange ~D-bit RAM[r1 + ft32_k15(k15)] with rd"
  (let* ((ea (wrap 32 (+ (reg gpr r1) (ft32-k15 k15))))
         (old (mem %bits ea)))
    (set-mem %bits ea (reg gpr rd))
    (set-reg gpr rd old)))

;;; ---- Absolute address loads/stores/exchanges: LDA (#x18), STA (#x17), EXA (#x07) ----

(def-ft32-mem-widths "LDA" "11000 rd:5 --- aa:17" (rd aa)
  "Load ~D-bit little-endian from absolute address aa into rd"
  (set-reg gpr rd (mem %bits aa)))

(def-ft32-mem-widths "STA" "10111 rd:5 --- aa:17" (rd aa)
  "Store ~D-bit little-endian rd to absolute address aa"
  (set-mem %bits aa (reg gpr rd)))

(def-ft32-mem-widths "EXA" "00111 rd:5 --- aa:17" (rd aa)
  "Exchange ~D-bit absolute RAM[aa] with rd"
  (let ((old (mem %bits aa)))
    (set-mem %bits aa (reg gpr rd))
    (set-reg gpr rd old)))

;;; ---- Program memory direct load: LPM (#x0D) ----

(def-ft32-mem-widths "LPM" "01101 rd:5 -- pa:18" (rd pa)
  "Load ~D-bit little-endian from program word address pa<<2 into rd"
  (set-reg gpr rd (mem %bits (wrap 32 (ash pa 2)))))

;;; ---- Stack & frame management: PUSH (#x10), POP (#x11), LINK (#x12), UNLINK (#x13) ----

(defft32 push "10000 -- ----- r1:5 ---------------"
  (:asm "push" r1)
  (:doc "Push 32-bit r1 onto stack: $sp -= 4; mem32[$sp] = r1")
  (ft32-push-word cpu (reg gpr r1)))

(defft32 pop "10001 -- rd:5 --------------------"
  (:asm "pop" rd)
  (:doc "Pop 32-bit word from stack into rd: rd = mem32[$sp]; $sp += 4")
  (set-reg gpr rd (ft32-pop-word cpu)))

(defft32 link "10010 10 rd:5 ---- k16:16"
  (:asm "link" rd k16)
  (:doc "Allocate stack frame: push rd; rd = $sp; $sp -= k16")
  (progn
    (ft32-push-word cpu (reg gpr rd))
    (let ((fp (reg gpr +r-sp+)))
      (set-reg gpr rd fp)
      (set-reg gpr +r-sp+ (wrap 32 (- fp k16))))))

(defft32 unlink "10011 -- rd:5 --------------------"
  (:asm "unlink" rd)
  (:doc "Tear down stack frame: $sp = rd; rd = pop()")
  (progn
    (set-reg gpr +r-sp+ (reg gpr rd))
    (set-reg gpr rd (ft32-pop-word cpu))))

;;; ---- Pattern #x1E (11110): FFU string, block memory, and stream operations ----

(defmacro def-ft32-ffu-rimm (reg-name imm-name al-bits reg-doc imm-doc body)
  `(progn
     (defft32 ,reg-name ,(format nil "11110 -- rd:5 r1:5 0 ----- r2:5 ~A" al-bits)
       (:asm ,(string-downcase reg-name) rd r1 r2)
       (:doc ,reg-doc)
       ,(subst '(reg gpr r2) '%b body :test #'eq))
     (defft32 ,imm-name ,(format nil "11110 -- rd:5 r1:5 1 k10:10 ~A" al-bits)
       (:asm ,(string-downcase imm-name) rd r1 k10)
       (:doc ,imm-doc)
       ,(subst '(wrap 32 (sext 10 k10)) '%b body :test #'eq))))

(def-ft32-ffu-rimm strcmp strcmpi "0100"
  "Compare C-strings at r1 and r2 -> rd"
  "Compare C-strings at r1 and sext10(k10) -> rd"
  (let ((a (reg gpr r1))
        (b %b)
        (i 0))
    (declare (type (unsigned-byte 32) a b i))
    (loop while (and (/= (mem 8 (wrap 32 (+ a i))) 0)
                     (= (mem 8 (wrap 32 (+ a i))) (mem 8 (wrap 32 (+ b i)))))
          do (setq i (wrap 32 (+ i 1))))
    (set-reg gpr rd
             (wrap 32 (- (mem 8 (wrap 32 (+ a i)))
                         (mem 8 (wrap 32 (+ b i))))))))

(def-ft32-ffu-rimm memcpy memcpyi "0101"
  "Copy (r2 & 0x7FFF) bytes from RAM[r1] to RAM[rd]"
  "Copy (sext10(k10) & 0x7FFF) bytes from RAM[r1] to RAM[rd]"
  (let ((src (reg gpr r1))
        (dst (reg gpr rd))
        (cnt (logand %b #x7FFF))
        (i 0))
    (declare (type (unsigned-byte 32) src dst cnt i))
    (loop while (< i cnt) do
      (set-mem 8 (wrap 32 (+ dst i)) (mem 8 (wrap 32 (+ src i))))
      (setq i (+ i 1)))))

(defft32 strlen "11110 -- rd:5 r1:5 1 0000000000 0110"
  (:asm "strlen" rd r1)
  (:doc "Length of null-terminated C-string at r1 -> rd")
  (let ((src (reg gpr r1))
        (i 0))
    (declare (type (unsigned-byte 32) src i))
    (loop while (/= (mem 8 (wrap 32 (+ src i))) 0)
          do (setq i (wrap 32 (+ i 1))))
    (set-reg gpr rd i)))

(def-ft32-ffu-rimm memset memseti "0111"
  "Fill (r2 & 0x7FFF) bytes at RAM[rd] with low byte of r1"
  "Fill (sext10(k10) & 0x7FFF) bytes at RAM[rd] with low byte of r1"
  (let ((dst (reg gpr rd))
        (val (logand (reg gpr r1) #xFF))
        (cnt (logand %b #x7FFF))
        (i 0))
    (declare (type (unsigned-byte 32) dst val cnt i))
    (loop while (< i cnt) do
      (set-mem 8 (wrap 32 (+ dst i)) val)
      (setq i (+ i 1)))))

(defft32 stpcpy "11110 -- rd:5 r1:5 1 0000000000 1010"
  (:asm "stpcpy" rd r1)
  (:doc "Copy null-terminated string from RAM[r1] to RAM[rd], returning pointer to terminating NUL in rd")
  (let ((src (reg gpr r1))
        (dst (reg gpr rd))
        (i 0))
    (declare (type (unsigned-byte 32) src dst i))
    (loop while (/= (mem 8 (wrap 32 (+ src i))) 0)
          do (set-mem 8 (wrap 32 (+ dst i)) (mem 8 (wrap 32 (+ src i))))
             (setq i (wrap 32 (+ i 1))))
    (set-mem 8 (wrap 32 (+ dst i)) 0)
    (set-reg gpr rd (wrap 32 (+ dst i)))))

;;; Stream I/O instructions (#x1E, al = 1100..1111)
(defmacro def-ft32-stream (reg-name imm-name al-bits is-out)
  `(progn
     (defft32 ,reg-name ,(format nil "11110 10 rd:5 r1:5 0 ----- r2:5 ~A" al-bits)
       (:asm ,(string-downcase reg-name) rd r1 r2)
       (:doc "32-bit block stream transfer by register count")
       (let ((dst (reg gpr rd)) (src (reg gpr r1)) (cnt (reg gpr r2)) (i 0))
         (declare (type (unsigned-byte 32) dst src cnt i))
         (loop while (< i cnt) do
           ,(if is-out
                `(progn (set-mem 32 dst (mem 32 (wrap 32 (+ src i)))) (setq i (+ i 4)))
                `(progn (set-mem 32 (wrap 32 (+ dst i)) (mem 32 src)) (setq i (+ i 4)))))))
     (defft32 ,imm-name ,(format nil "11110 10 rd:5 r1:5 1 k10:10 ~A" al-bits)
       (:asm ,(string-downcase imm-name) rd r1 k10)
       (:doc "32-bit block stream transfer by immediate count")
       (let ((dst (reg gpr rd)) (src (reg gpr r1)) (cnt (wrap 32 (sext 10 k10))) (i 0))
         (declare (type (unsigned-byte 32) dst src cnt i))
         (loop while (< i cnt) do
           ,(if is-out
                `(progn (set-mem 32 dst (mem 32 (wrap 32 (+ src i)))) (setq i (+ i 4)))
                `(progn (set-mem 32 (wrap 32 (+ dst i)) (mem 32 src)) (setq i (+ i 4)))))))))

(def-ft32-stream streamin  streamini  "1100" nil)
(def-ft32-stream streamout streamouti "1110" t)
