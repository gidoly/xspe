;; runs the entry of svc_fastpath.lisp under ctil --eval (the lowered program calls it as main)
(in-package :os.horizon.kernel)
#+ctil (main)
