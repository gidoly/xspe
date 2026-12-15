(in-package :isa.ip2k)

(defip2k jmp
  (:cjp 7 addr16cjp)
  (:asm addr16cjp)
  (setf (ip2k-npc cpu)
        (logior (ash (logand (ash (ip2k-status cpu) -5) 7) 13)
                addr16cjp)))

(defip2k call
  (:cjp 6 addr16cjp)
  (:asm addr16cjp)
  (ip2k-push-pc cpu (ip2k-npc cpu))
  (setf (ip2k-npc cpu)
        (logior (ash (logand (ash (ip2k-status cpu) -5) 7) 13)
                addr16cjp)))

(defip2k ret
  (:sys 0 7)
  (:asm)
  (let ((new-pc (ip2k-pop-pc cpu)))
    (setf (ip2k-status cpu)
          (logior (logand (ip2k-status cpu) #x1F)
                  (logand (ash new-pc -8) #xE0))
          (ip2k-npc cpu) new-pc)))

(defip2k retnp
  (:sys 0 2)
  (:asm)
  (setf (ip2k-npc cpu) (ip2k-pop-pc cpu)))

(defip2k retw_l
  (:lit 7 8 lit8)
  (:asm lit8)
  (set-reg w lit8)
  (let ((new-pc (ip2k-pop-pc cpu)))
    (setf (ip2k-status cpu)
          (logior (logand (ip2k-status cpu) #x1F)
                  (logand (ash new-pc -8) #xE0))
          (ip2k-npc cpu) new-pc)))

(defip2k page
  (:p3 0 2 addr16p)
  (:asm addr16p)
  (setf (ip2k-status cpu)
        (logior (logand (ip2k-status cpu) #x1F)
                (ash addr16p 5))))

(defip2k push_fr
  (:fr 17 0 fr)
  (:asm fr)
  (ip2k-push-byte cpu (ip2k-read-fr cpu fr)))

(defip2k push_l
  (:lit 7 4 lit8)
  (:asm lit8)
  (ip2k-push-byte cpu lit8))

(defip2k pop_fr
  (:fr 17 1 fr)
  (:asm fr)
  (ip2k-write-fr cpu fr (ip2k-pop-byte cpu)))

(defip2k csew_l
  (:lit 7 7 lit8)
  (:asm lit8)
  (when (= (reg w) lit8)
    (setf (ip2k-skip cpu) 1)))

(defip2k csnew_l
  (:lit 7 6 lit8)
  (:asm lit8)
  (when (/= (reg w) lit8)
    (setf (ip2k-skip cpu) 1)))

(defip2k csew_fr
  (:fr 16 1 fr)
  (:asm fr)
  (when (= (reg w) (ip2k-read-fr cpu fr))
    (setf (ip2k-skip cpu) 1)))

(defip2k csnew_fr
  (:fr 16 0 fr)
  (:asm fr)
  (when (/= (reg w) (ip2k-read-fr cpu fr))
    (setf (ip2k-skip cpu) 1)))

(defip2k incsz_fr
  (:fr 15 1 fr)
  (:asm fr)
  (when (= (ip2k-add16-fr cpu fr 1) 0)
    (setf (ip2k-skip cpu) 1)))

(defip2k incszw_fr (:fr 15 0 fr)
  (:asm fr)
  (let ((v (wrap 8 (+ (ip2k-read-fr cpu fr) 1))))
    (set-reg w v)
    (when (= v 0)
      (setf (ip2k-skip cpu) 1))))

(defip2k decsz_fr (:fr 11 1 fr)
  (:asm fr)
  (when (= (ip2k-add16-fr cpu fr -1) 0)
    (setf (ip2k-skip cpu) 1)))

(defip2k decszw_fr (:fr 11 0 fr)
  (:asm fr)
  (let ((v (wrap 8 (- (ip2k-read-fr cpu fr) 1))))
    (set-reg w v)
    (when (= v 0)
      (setf (ip2k-skip cpu) 1))))

(defip2k incsnz_fr (:fr 22 1 fr)
  (:asm fr)
  (when (/= (ip2k-add16-fr cpu fr 1) 0)
    (setf (ip2k-skip cpu) 1)))

(defip2k incsnzw_fr (:fr 22 0 fr)
  (:asm fr)
  (let ((v (wrap 8 (+ (ip2k-read-fr cpu fr) 1))))
    (set-reg w v)
    (when (/= v 0)
      (setf (ip2k-skip cpu) 1))))

(defip2k decsnz_fr (:fr 19 1 fr)
  (:asm fr)
  (when (/= (ip2k-add16-fr cpu fr -1) 0)
    (setf (ip2k-skip cpu) 1)))

(defip2k decsnzw_fr (:fr 19 0 fr)
  (:asm fr)
  (let ((v (wrap 8 (- (ip2k-read-fr cpu fr) 1))))
    (set-reg w v)
    (when (/= v 0)
      (setf (ip2k-skip cpu) 1))))

(defip2k nop (:sys 0 0)
  (:asm)
  nil)

(defip2k break (:sys 0 1)
  (:asm)
  (raise :break))

(defip2k breakx (:sys 0 5)
  (:asm)
  (raise :breakx))

(defip2k cwdt (:sys 0 4)
  (:asm)
  (set-reg-field status wd 0))

(defip2k reti (:p3 0 1 reti3)
  (:asm reti3)
  (setf (ip2k-npc cpu) (ip2k-pop-pc cpu)))

(defip2k speed (:spd 1 lit8)
  (:asm lit8)
  (setf (aref (ip2k-fr cpu) +spr-spdreg+) lit8))

(defip2k int (:sys 0 6)
  (:asm)
  nil)

(defip2k ferase (:sys 0 3)
  (:asm)
  nil)

(defip2k iwrite (:sys 0 24)
  (:asm)
  nil)

(defip2k iread (:sys 0 25)
  (:asm)
  nil)

(defip2k fwrite (:sys 0 26)
  (:asm)
  nil)

(defip2k fread (:sys 0 27)
  (:asm)
  nil)

(defip2k iwritei (:sys 0 28)
  (:asm)
  nil)

(defip2k ireadi (:sys 0 29)
  (:asm)
  nil)

(defip2k system (:sys 0 255)
  (:asm)
  nil)
