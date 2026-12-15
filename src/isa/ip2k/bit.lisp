(in-package :isa.ip2k)

(defip2k clrb (:bit 8 bitno fr)
  (:asm fr bitno)
  (let ((v (logandc2 (ip2k-read-fr cpu fr) (ash 1 bitno))))
    (ip2k-write-fr cpu fr v)))

(defip2k setb (:bit 9 bitno fr)
  (:asm fr bitno)
  (let ((v (logior (ip2k-read-fr cpu fr) (ash 1 bitno))))
    (ip2k-write-fr cpu fr v)))

(defip2k snb (:bit 10 bitno fr)
  (:asm fr bitno)
  (when (not (logbitp bitno (ip2k-read-fr cpu fr)))
    (setf (ip2k-skip cpu) 1)))

(defip2k sb (:bit 11 bitno fr)
  (:asm fr bitno)
  (when (logbitp bitno (ip2k-read-fr cpu fr))
    (setf (ip2k-skip cpu) 1)))
