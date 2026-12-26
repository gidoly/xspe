;;;; e39.lisp - struct type mismatch error parity with btil
(defstruct box-a (v 1))
(defstruct box-b (v 2))
(box-a-v (make-box-b :v 9))
