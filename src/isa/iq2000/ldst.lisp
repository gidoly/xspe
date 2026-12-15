(in-package :isa.iq2000)

(defiq lb (:i 32 base rt lo16)
  (:asm rt lo16 base)
  (iq-set-gr rt (iq-sext8 (mem 8 (iq-ea base lo16)))))

(defiq lbu (:i 36 base rt lo16)
  (:asm rt lo16 base)
  (iq-set-gr rt (mem 8 (iq-ea base lo16))))

(defiq lh (:i 33 base rt lo16)
  (:asm rt lo16 base)
  (iq-set-gr rt (iq-sext16 (mem 16 (iq-ea base lo16)))))

(defiq lhu (:i 37 base rt lo16)
  (:asm rt lo16 base)
  (iq-set-gr rt (mem 16 (iq-ea base lo16))))

(defiq lw (:i 35 base rt lo16)
  (:asm rt lo16 base)
  (iq-set-gr rt (mem 32 (iq-ea base lo16))))

(defiq sb (:i 40 base rt lo16)
  (:asm rt lo16 base)
  (set-mem 8 (iq-ea base lo16) (logand (iq-gr rt) #xFF)))

(defiq sh (:i 41 base rt lo16)
  (:asm rt lo16 base)
  (set-mem 16 (iq-ea base lo16) (logand (iq-gr rt) #xFFFF)))

(defiq sw (:i 43 base rt lo16)
  (:asm rt lo16 base)
  (set-mem 32 (iq-ea base lo16) (iq-gr rt)))

(defiq ldw (:i 48 base rt lo16)
  (:feature :iq2000)
  (:asm rt lo16 base)
  (let ((addr (logandc2 (iq-ea base lo16) 3)))
    (iq-set-gr (logand (+ rt 1) 31) (mem 32 addr))
    (iq-set-gr rt (mem 32 (logand (+ addr 4) #xFFFFFFFF)))))

(defiq sdw (:i 56 base rt lo16)
  (:feature :iq2000)
  (:asm rt lo16 base)
  (let ((addr (logandc2 (iq-ea base lo16) 3)))
    (set-mem 32 (logand (+ addr 4) #xFFFFFFFF) (iq-gr rt))
    (set-mem 32 addr (iq-gr (logand (+ rt 1) 31)))))
