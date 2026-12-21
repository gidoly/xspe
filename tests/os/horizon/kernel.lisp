;; the kernel's tests in the deterministic mode (kernprog.lisp): the five
;; parts of kern.s, part 4 with 50 increments a thread, part 5 the
;; scheduler's choices (the host mode has none: kernhost.lisp leaves it)
(in-package :os.horizon.kernel)

(ref-host-file-slurp (kern-nro-path))
(kern-part 1 0)
(kern-part 2 0)
(kern-part 3 0)
(kern-part 4 50)
(kern-part 5 0)

;; regression: word-cas must emit runtime (sched-host-mode-p) + wmem-cas, not expand at macro time
(let ((exp (macroexpand-1 '(word-cas a old new))))
  (assert (search "SCHED-HOST-MODE-P" (prin1-to-string exp)) ()
          "word-cas did not defer sched-host-mode-p to runtime: ~S" exp)
  (assert (search "WMEM-CAS" (prin1-to-string exp)) ()
          "word-cas did not emit wmem-cas branch: ~S" exp))
