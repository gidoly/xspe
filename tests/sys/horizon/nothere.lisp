;; The services the kit does not serve, named at the end of a run (src/sys/horizon/ipc/object.lisp,
;; NOT-SERVED-SAY): a program asks sm for a name that no service here serves, the stand-in answers
;; its commands, and the end of the run names what was missing, once for each name, in the order
;; the program asked. This boot asks for a service the kit serves, then for three it does not (one
;; of them twice), and prints the line the end of a run prints; a second launch asks for a served
;; service only and prints nothing. A third asks for more names than the line holds, and the line
;; counts the asks past them; a fourth asks for names whose bytes would blur the line, which it
;; writes in hexadecimal. (A run that ends at the kit's limit: kit_nx_nothere, nothere.s.)
(in-package :sys.horizon.ipc)

(boot)
(defparameter *set* (open-service "set:sys"))
(check "a service the kit serves is not kept" *ipc-nns* 0)
(defparameter *out* (open-service "hid:dbg"))
(defparameter *out2* (open-service "hid:dbg"))
(defparameter *snd* (open-service "snd:ctl"))
(check "three names, one of them twice: two kept, in the order they came" *ipc-nns* 2)
(not-served-say)

(boot)
(defparameter *set2* (open-service "set:sys"))
(check "another launch names nothing to keep" *ipc-nns* 0)
(not-served-say)

;; past the 8 names the line holds: ten names, the tenth twice, keep the first 8, and the line
;; counts the 3 asks past them
(boot)
(dolist (s '("nh:0" "nh:1" "nh:2" "nh:3" "nh:4" "nh:5" "nh:6" "nh:7" "nh:8" "nh:9" "nh:9"))
  (open-service s))
(check "ten names, the tenth twice: the first 8 kept" *ipc-nns* 8)
(check "the asks past the 8: the ninth name once, the tenth twice" *ipc-nns-past* 3)
(not-served-say)

;; names sm takes whose bytes would blur the list (a space, a comma): the line writes their words
;; in hexadecimal, as sm's line at the ask does
(boot)
(defparameter *space* (open-service "a b"))
(defparameter *comma* (open-service "a,b"))
(check "two names, each kept" *ipc-nns* 2)
(not-served-say)
