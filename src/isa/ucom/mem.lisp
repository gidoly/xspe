;;;; mem.lisp - NEC uCOM-4 RAM, data pointer, immediate loads, uCOM-43 registers, and flag bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.ucom)

(defuc s (:b1 0 2)
  (:asm "s")
  (uc-ram-w (ucom-acc cpu)))

(defuc tal (:b1 0 7)
  (:asm "tal")
  (setf (ucom-dpl cpu) (ucom-acc cpu)))

(defuc tla (:b1 1 2)
  (:asm "tla")
  (setf (ucom-acc cpu) (ucom-dpl cpu)))

(defuc ldi (:b2 1 5 arg)
  (:asm "ldi" arg)
  (setf (ucom-dph cpu) (logand (ash arg -4) #xF)
        (ucom-dpl cpu) (logand arg #xF)))

(defuc xm (:b1 2 ((2 2) (x 2)))
  (:asm "xm" x)
  (let ((old (ucom-acc cpu)))
    (setf (ucom-acc cpu) (uc-ram-r))
    (uc-ram-w old)
    (setf (ucom-dph cpu) (logxor (ucom-dph cpu) x))))

(defuc xmd (:b1 2 ((3 2) (x 2)))
  (:asm "xmd" x)
  (let ((old (ucom-acc cpu)))
    (setf (ucom-acc cpu) (uc-ram-r))
    (uc-ram-w old)
    (setf (ucom-dph cpu) (logxor (ucom-dph cpu) x))
    (let ((nd (logand (- (ucom-dpl cpu) 1) #xF)))
      (setf (ucom-dpl cpu) nd
            (ucom-skip cpu) (if (= nd #xF) 1 0)))))

(defuc lm (:b1 3 ((2 2) (x 2)))
  (:asm "lm" x)
  (setf (ucom-acc cpu) (uc-ram-r)
        (ucom-dph cpu) (logxor (ucom-dph cpu) x)))

(defuc xmi (:b1 3 ((3 2) (x 2)))
  (:asm "xmi" x)
  (let ((old (ucom-acc cpu)))
    (setf (ucom-acc cpu) (uc-ram-r))
    (uc-ram-w old)
    (setf (ucom-dph cpu) (logxor (ucom-dph cpu) x))
    (let ((nd (logand (+ (ucom-dpl cpu) 1) #xF)))
      (setf (ucom-dpl cpu) nd
            (ucom-skip cpu) (if (= nd 0) 1 0)))))

(defuc ldz (:b1 8 imm4)
  (:asm "ldz" imm4)
  (setf (ucom-dph cpu) 0
        (ucom-dpl cpu) imm4))

(defuc li (:b1 9 imm4)
  (:asm "li" imm4)
  (when (/= (logand (ucom-prev-op cpu) #xF0) #x90)
    (setf (ucom-acc cpu) imm4)))

(defuc tmb (:b1 5 ((2 2) (b 2)))
  (:asm "tmb" b)
  (setf (ucom-skip cpu) (if (/= (logand (uc-ram-r) (ash 1 b)) 0) 1 0)))

(defuc rmb (:b1 6 ((2 2) (b 2)))
  (:asm "rmb" b)
  (uc-ram-w (logand (uc-ram-r) (lognot (ash 1 b)))))

(defuc smb (:b1 7 ((2 2) (b 2)))
  (:asm "smb" b)
  (uc-ram-w (logior (uc-ram-r) (ash 1 b))))

(defuc fbf (:b1 2 ((0 2) (b 2)))
  (:asm "fbf" b)
  (:feature :ucom43)
  (setf (ucom-skip cpu) (if (= (logand (uc43-reg-r +uc-reg-f+) (ash 1 b)) 0) 1 0)))

(defuc fbt (:b1 5 ((3 2) (b 2)))
  (:asm "fbt" b)
  (:feature :ucom43)
  (setf (ucom-skip cpu) (if (/= (logand (uc43-reg-r +uc-reg-f+) (ash 1 b)) 0) 1 0)))

(defuc rfb (:b1 6 ((3 2) (b 2)))
  (:asm "rfb" b)
  (:feature :ucom43)
  (uc43-reg-w +uc-reg-f+ (logand (uc43-reg-r +uc-reg-f+) (lognot (ash 1 b)))))

(defuc sfb (:b1 7 ((3 2) (b 2)))
  (:asm "sfb" b)
  (:feature :ucom43)
  (uc43-reg-w +uc-reg-f+ (logior (uc43-reg-r +uc-reg-f+) (ash 1 b))))

(defuc taz (:b1 4 2)
  (:asm "taz")
  (:feature :ucom43)
  (uc43-reg-w +uc-reg-z+ (ucom-acc cpu)))

(defuc taw (:b1 4 3)
  (:asm "taw")
  (:feature :ucom43)
  (uc43-reg-w +uc-reg-w+ (ucom-acc cpu)))

(defuc tly (:b1 4 6)
  (:asm "tly")
  (:feature :ucom43)
  (uc43-reg-w +uc-reg-y+ (ucom-dpl cpu)))

(defuc thx (:b1 4 7)
  (:asm "thx")
  (:feature :ucom43)
  (uc43-reg-w +uc-reg-x+ (ucom-dph cpu)))

(defuc xaz (:b1 4 10)
  (:asm "xaz")
  (:feature :ucom43)
  (let ((a (ucom-acc cpu)))
    (setf (ucom-acc cpu) (uc43-reg-r +uc-reg-z+))
    (uc43-reg-w +uc-reg-z+ a)))

(defuc xaw (:b1 4 11)
  (:asm "xaw")
  (:feature :ucom43)
  (let ((a (ucom-acc cpu)))
    (setf (ucom-acc cpu) (uc43-reg-r +uc-reg-w+))
    (uc43-reg-w +uc-reg-w+ a)))

(defuc xls (:b1 4 12)
  (:asm "xls")
  (:feature :ucom43)
  (let ((a (ucom-dpl cpu)))
    (setf (ucom-dpl cpu) (uc43-reg-r +uc-reg-s+))
    (uc43-reg-w +uc-reg-s+ a)))

(defuc xhr (:b1 4 13)
  (:asm "xhr")
  (:feature :ucom43)
  (let ((a (ucom-dph cpu)))
    (setf (ucom-dph cpu) (uc43-reg-r +uc-reg-r+))
    (uc43-reg-w +uc-reg-r+ a)))

(defuc xly (:b1 4 14)
  (:asm "xly")
  (:feature :ucom43)
  (let ((a (ucom-dpl cpu)))
    (setf (ucom-dpl cpu) (uc43-reg-r +uc-reg-y+))
    (uc43-reg-w +uc-reg-y+ a)))

(defuc xhx (:b1 4 15)
  (:asm "xhx")
  (:feature :ucom43)
  (let ((a (ucom-dph cpu)))
    (setf (ucom-dph cpu) (uc43-reg-r +uc-reg-x+))
    (uc43-reg-w +uc-reg-x+ a)))
