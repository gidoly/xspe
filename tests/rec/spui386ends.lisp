;; Where the SPU's blocks end on IA-32 (src/rec/spu.lisp, the PS3 on MS-DOS): every instruction
;; that writes npc, that writes the status (a stop, a halt: the run loop reads it after the block) or
;; that calls into the machine (a channel) ends its block, as on x86-64 (spu.lisp); a stop or a
;; halt the block went past would run the next instructions of a stopped SPU.
(in-package :rec)

(let ((npc (getf (find-control 'isa.spu::spu) :npc))
      (status (core::exct-place (find-exceptions 'isa.spu::spu)))
      (isel::*pure-fns* (isel::guest-readers 'isa.spu::spu))
      (ends nil))
  (dolist (i (isa-insn-list 'isa.spu::spu))
    (when (spu-ends-block-p i)
      (let ((places (loop for p in (isel::guest-writes i (isel::guest-assumptions i))
                          when (and (consp (car p)) (eq (caar p) :place)) collect (second (car p)))))
        (push (format nil "~(~A~): ~{~A~^, ~}" (insn-name i)
                      (remove nil (list (and (member npc places :test #'equal) "npc")
                                        (and (member status places :test #'equal) "status")
                                        (and (spu-machine-call-p i) "a call into the machine"))))
              ends))))
  (format t "~D of ~D SPU instructions end a block on IA-32~%" (length ends) (length (isa-insn-list 'isa.spu::spu)))
  (dolist (e (sort ends #'string<)) (format t "  ~A~%" e)))
