;;;; otp_state.lisp - the Wii's one-time memory, which holds a console's keys, and the save states (src/sys/wii/lle/nand.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After titles_made.lisp. The words are made up; what is printed is whether they were read and where they are left.

(in-package :sys.gc)

;; It comes from the user's file, is left in no buffer of the stage and in no state; a state made with it is refused in a
;; run without it, and the other way round
(let ((words (loop for i below 32 collect (+ #x5A000000 (* i #x01030507)))))
  (lib::ref-host-file-put "otp.bin" (loop for w in words append (octets 4 w)))
  (put *b* (map 'list #'char-code "otp.bin"))
  (let ((top lib::*stage-top*))
    (format t "--otp: ~D, its words read ~A" (otp-load *b* 7) (equal words (coerce *hw-otp* 'list)))
    (format t ", left in the stage ~A, in a state ~A~%" (notevery #'zerop (get-octets top 1024))
            (not (member '*hw-otp* core::*ctil-state-except*)))))
(dolist (c '((1 1) (0 1) (1 0) (0 0)))
  (setq *otp-given* (first c))
  (gc-media-note)
  (setq *otp-given* (second c))
  (format t "made ~:[without~;with~] it, loaded ~:[without~;with~]: ~D~%" (= (first c) 1) (= (second c) 1) (gc-media-check 0)))
