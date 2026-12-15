(in-package :isa.iq2000)

(defiq add (:r 0 rs rt rd 0 32)
  (:asm rd rs rt)
  (iq-set-gr rd (+ (iq-gr rs) (iq-gr rt))))

(defiq addu (:r 0 rs rt rd 0 33)
  (:asm rd rs rt)
  (iq-set-gr rd (+ (iq-gr rs) (iq-gr rt))))

(defiq sub (:r 0 rs rt rd 0 34)
  (:asm rd rs rt)
  (iq-set-gr rd (- (iq-gr rs) (iq-gr rt))))

(defiq subu (:r 0 rs rt rd 0 35)
  (:asm rd rs rt)
  (iq-set-gr rd (- (iq-gr rs) (iq-gr rt))))

(defiq and (:r 0 rs rt rd 0 36)
  (:asm rd rs rt)
  (iq-set-gr rd (logand (iq-gr rs) (iq-gr rt))))

(defiq or (:r 0 rs rt rd 0 37)
  (:asm rd rs rt)
  (iq-set-gr rd (logior (iq-gr rs) (iq-gr rt))))

(defiq xor (:r 0 rs rt rd 0 38)
  (:asm rd rs rt)
  (iq-set-gr rd (logxor (iq-gr rs) (iq-gr rt))))

(defiq nor (:r 0 rs rt rd 0 39)
  (:asm rd rs rt)
  (iq-set-gr rd (lognot (logior (iq-gr rs) (iq-gr rt)))))

(defiq slt (:r 0 rs rt rd 0 42)
  (:asm rd rs rt)
  (iq-set-gr rd (if (< (iq-s32 (iq-gr rs)) (iq-s32 (iq-gr rt))) 1 0)))

(defiq sltu (:r 0 rs rt rd 0 43)
  (:asm rd rs rt)
  (iq-set-gr rd (if (< (iq-gr rs) (iq-gr rt)) 1 0)))

(defiq sll (:r 0 0 rt rd shamt 0)
  (:asm rd rt shamt)
  (iq-set-gr rd (ash (iq-gr rt) shamt)))

(defiq srl (:r 0 0 rt rd shamt 2)
  (:asm rd rt shamt)
  (iq-set-gr rd (ash (iq-gr rt) (- shamt))))

(defiq sra (:r 0 0 rt rd shamt 3)
  (:asm rd rt shamt)
  (iq-set-gr rd (iq-u32 (ash (iq-s32 (iq-gr rt)) (- shamt)))))

(defiq sllv (:r 0 rs rt rd 0 4)
  (:asm rd rt rs)
  (iq-set-gr rd (ash (iq-gr rt) (logand (iq-gr rs) #x1F))))

(defiq srlv (:r 0 rs rt rd 0 6) (:asm rd rt rs) (iq-set-gr rd (ash (iq-gr rt) (- (logand (iq-gr rs) #x1F)))))

(defiq srav (:r 0 rs rt rd 0 7) (:asm rd rt rs) (iq-set-gr rd (iq-u32 (ash (iq-s32 (iq-gr rt)) (- (logand (iq-gr rs) #x1F))))))

(defiq slmv (:r 0 rs rt rd shamt 1) (:asm rd rt rs shamt) (let* ((s (iq-gr rs)) (m (if (>= s 32) 0 (ash #xFFFFFFFF (- s))))) (iq-set-gr rd (logand (ash (iq-gr rt) shamt) m))))

(defiq srmv (:r 0 rs rt rd shamt 5) (:asm rd rt rs shamt) (let* ((s (iq-gr rs)) (m (if (>= s 32) 0 (iq-u32 (ash #xFFFFFFFF s))))) (iq-set-gr rd (logand (ash (iq-gr rt) (- shamt)) m))))

(defiq ado16 (:r 0 rs rt rd 0 41) (:asm rd rs rt) (let* ((a (iq-gr rs)) (b (iq-gr rt)) (lo (logand (+ (logand a #xFFFF) (logand b #xFFFF)) #xFFFF)) (hi (logand (+ (ash a -16) (ash b -16)) #xFFFF))) (iq-set-gr rd (logior (ash hi 16) lo))))

(defiq ram (:ram 39 maskr rt rd shamt 0 maskl) (:asm rd rt shamt maskl maskr) (let* ((v (iq-gr rt)) (rot (if (= shamt 0) v (logior (ash v (- shamt)) (iq-u32 (ash v (- 32 shamt)))))) (m1 (ash #xFFFFFFFF (- maskl))) (m2 (iq-u32 (ash #xFFFFFFFF maskr)))) (iq-set-gr rd (logand rot m1 m2))))

(defiq addi (:i 8 rs rt lo16) (:asm rt rs lo16) (iq-set-gr rt (+ (iq-gr rs) (iq-sext16 lo16))))

(defiq addiu (:i 9 rs rt lo16) (:asm rt rs lo16) (iq-set-gr rt (+ (iq-gr rs) (iq-sext16 lo16))))

(defiq slti (:i 10 rs rt imm) (:asm rt rs imm) (iq-set-gr rt (if (< (iq-s32 (iq-gr rs)) (iq-sext16 imm)) 1 0)))

(defiq sltiu (:i 11 rs rt imm) (:asm rt rs imm) (iq-set-gr rt (if (< (iq-gr rs) (iq-u32 (iq-sext16 imm))) 1 0)))

(defiq andi (:i 12 rs rt lo16) (:asm rt rs lo16) (iq-set-gr rt (logand (iq-gr rs) lo16)))

(defun iq-mrgb (a b m)
  (declare (type (unsigned-byte 32) a b m))
  (logior (if (logbitp 0 m) (logand b #xFF) (logand a #xFF))
          (if (logbitp 1 m) (logand b #xFF00) (logand a #xFF00))
          (if (logbitp 2 m) (logand b #xFF0000) (logand a #xFF0000))
          (if (logbitp 3 m) (logand b #xFF000000) (logand a #xFF000000))))

(defiq ori (:i 13 rs rt lo16)
  (:asm rt rs lo16)
  (iq-set-gr rt (logior (iq-gr rs) lo16)))

(defiq xori (:i 14 rs rt lo16)
  (:asm rt rs lo16)
  (iq-set-gr rt (logxor (iq-gr rs) lo16)))

(defiq andoi (:i 44 rs rt lo16)
  (:asm rt rs lo16)
  (iq-set-gr rt (logand (iq-gr rs) (logior #xFFFF0000 lo16))))

(defiq lui (:i 15 0 rt hi16)
  (:asm rt hi16)
  (iq-set-gr rt (ash hi16 16)))

(defiq andoui (:i 63 rs rt hi16)
  (:feature :iq2000)
  (:asm rt rs hi16)
  (iq-set-gr rt (logand (iq-gr rs) (logior (ash hi16 16) #xFFFF))))

(defiq orui (:i 47 rs rt hi16)
  (:feature :iq2000)
  (:asm rt rs hi16)
  (iq-set-gr rt (logior (iq-gr rs) (ash hi16 16))))

(defiq mrgb (:mrgb 0 rs rt rd 0 mask 45)
  (:feature :iq2000)
  (:asm rd rs rt mask)
  (iq-set-gr rd (iq-mrgb (iq-gr rs) (iq-gr rt) mask)))

(defiq andoui-q10 (:i 47 rs rt hi16)
  (:feature :iq10)
  (:asm rt rs hi16)
  (iq-set-gr rt (logand (iq-gr rs) (logior (ash hi16 16) #xFFFF))))

(defiq orui-q10 (:i 15 rs rt hi16)
  (:feature :iq10)
  (:asm rt rs hi16)
  (iq-set-gr rt (logior (iq-gr rs) (ash hi16 16))))

(defiq mrgbq10 (:r 0 rs rt rd maskq10 45)
  (:feature :iq10)
  (:asm rd rs rt maskq10)
  (iq-set-gr rd (iq-mrgb (iq-gr rs) (iq-gr rt) maskq10)))
