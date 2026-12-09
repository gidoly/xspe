;; runs missing.lisp under ctil --eval and ECL; registers a file in "." so it exists as a folder
;; with no ExeFS modules.
(in-package :sys.horizon)
(ref-host-file-put "./readme.txt" '(1 2 3))
#+ctil (main)
