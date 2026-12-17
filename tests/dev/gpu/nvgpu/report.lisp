;;;; report.lisp - the report semaphore of the 3D engine and compute, and the samples-passed enable, on hand-built pushbuffers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/dev/gpu/nvgpu/report.lisp: SET_REPORT_SEMAPHORE_D (0x6C3) on the address of _A and _B and the payload of _C. A
;;;; release of one word and of four (the payload as 64 bits, then the timestamp); a report of NONE (the payload);
;;;; a report of a counter the kit does not count (nothing written, said once) after SET_ZPASS_PIXEL_COUNT (0x545),
;;;; which only stores; reductions (add, min/max unsigned & signed, inc, dec, and, or, xor) and a trap (nothing, said once); compute's
;;;; release; an acquire that waits until the CPU writes the value, and one already met (GE); an acquire that a
;;;; macro sends (said once). The values are the class header's fields ([OPENGPUDOC] clb197.h): OPERATION 1:0,
;;;; REDUCTION_ENABLE 3, COMPARISON 16, REPORT 27:23, STRUCTURE_SIZE 28 (1: one word).

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +done+ #x8000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x10000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defun gget (gva) (wmem-read 32 (gmmu-translate gva)))
(defvar *opb* +opb+)
(defvar *runs* 0)
(defvar *words* nil)
(defun w (&rest ws) (setq *words* (append *words* ws)))
(defun h (mode sub m n) (pb-header mode sub m n))
;; the words, then the puller's one-word release of the run's number at DONE
(defun run (ch)
  (setq *runs* (+ *runs* 1))
  (w (h 1 0 4 4) 0 +done+ *runs* (logior 2 (ash 1 24)))
  (let ((va *opb*) (n (length *words*)))
    (loop for x in *words* for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)) *words* nil)
    (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))
(defun pr (what a n)
  (format t "~A:~{ ~X~}~%" what (loop for i below n collect (gget (+ a (* 4 i))))))
(defun sem (sub a payload d) (w (h 1 sub #x6C0 4) 0 a payload d))
(defconstant +one+ (ash 1 28))

(defconstant +ch+ 21)
(w (h 1 0 0 1) #xB197 (h 1 1 0 1) #xB1C0)
(dotimes (i 32) (gput (+ #x9000 (* 4 i)) #xEEEEEEEE))
(setq *maxwell-ticks* #x123456789A)
(sem 0 #x9000 #x1111 +one+)                                ; release, one word
(sem 0 #x9010 #x2222 0)                                    ; release, four words
(sem 0 #x9020 #x3333 (logior 2 +one+))                     ; report NONE: the payload
(w (h 1 0 #x545 1) 1)                                      ; SET_ZPASS_PIXEL_COUNT on: stored
(sem 0 #x9030 #x4444 (logior 2 (ash 2 23) +one+))          ; report ZPASS_PIXEL_CNT: not counted
(sem 0 #x9040 #x5555 (logior (ash 1 3) +one+))             ; a release with a reduction
(sem 0 #x9050 #x6666 (logior 3 +one+))                     ; trap
(sem 1 #x9060 #x7777 +one+)                                ; compute's release
(run +ch+)
(pr "release" #x9000 2)
(pr "release4" #x9010 4)
(pr "report none" #x9020 2)
(pr "report zpass" #x9030 1)
(pr "reduction" #x9040 1)
(pr "trap" #x9050 1)
(pr "compute release" #x9060 2)
(format t "zpass enable: ~D~%" (reg-3d +ch+ set-zpass-pixel-count))

;; an acquire (EQ) of 5 at 0x9070, then a release: the channel waits until the CPU writes 5
(gput #x9070 0)
(sem 0 #x9070 5 1)
(sem 0 #x9074 #x8888 +one+)
(run +ch+)
(pr "acquire, waiting" #x9074 1)
(format t "done ~D, parked ~D~%" (gget +done+) (mx-parked +ch+))
(gput #x9070 5)
(maxwell-run 0)
(pr "acquire, met" #x9074 1)
(format t "done ~D, parked ~D~%" (gget +done+) (mx-parked +ch+))
;; an acquire (GE) of 3, which 5 has reached: no wait
(sem 0 #x9070 3 (logior 1 (ash 1 16)))
(sem 0 #x9078 #x9999 +one+)
(run +ch+)
(pr "acquire ge" #x9078 1)
(format t "done ~D, parked ~D~%" (gget +done+) (mx-parked +ch+))

;; macro 0 sends its parameter to 0x6C3 (the MME's words, as tests/isa/sm53/engines.lisp makes them): an acquire
;; of 5, met, from a macro
(defun addi (rop d a imm x) (logior 1 (ash rop 4) (ash x 7) (ash d 8) (ash a 11) (ash (logand imm #x3FFFF) 14)))
(w (h 1 0 #x45 1) 0 (h 3 0 #x46 3) (addi 2 0 0 #x6C3 0) (addi 4 0 1 0 1) (addi 1 0 0 0 0))
(w (h 1 0 #x47 1) 0 (h 1 0 #x48 1) 0)
(w (h 1 0 #x6C0 3) 0 #x9070 5 (h 4 0 #xE00 1))
(run +ch+)
(format t "done ~D, parked ~D~%" (gget +done+) (mx-parked +ch+))

(defun red (op signed) (logior +one+ (ash 1 3) (ash op 9) (if signed (ash 1 17) 0)))
(gput #x9080 #x80000000)
(sem 0 #x9080 5 (red 1 nil))                                 ; red-min unsigned: min(0x80000000, 5) = 5
(gput #x9084 #x80000000)
(sem 0 #x9084 5 (red 1 t))                                   ; red-min signed: min(-0x80000000, 5) = 0x80000000
(gput #x9088 10)
(sem 0 #x9088 #x80000000 (red 2 nil))                        ; red-max unsigned: max(10, 0x80000000) = 0x80000000
(gput #x908C 10)
(sem 0 #x908C #x80000000 (red 2 t))                          ; red-max signed: max(10, -0x80000000) = 10
(gput #x9090 4)
(sem 0 #x9090 5 (red 3 nil))                                 ; red-inc(5): 4 -> 5 -> 0
(sem 0 #x9090 5 (red 3 nil))
(gput #x9094 0)
(sem 0 #x9094 5 (red 4 nil))                                 ; red-dec(5): 0 -> 5 -> 4
(sem 0 #x9094 5 (red 4 nil))
(gput #x9098 #xFF0F)
(sem 0 #x9098 #x0FF0 (red 5 nil))                            ; red-and -> 0xF00
(sem 0 #x9098 #x000A (red 6 nil))                            ; red-or  -> 0xF0A
(sem 0 #x9098 #xFFFF (red 7 nil))                            ; red-xor -> 0xF0F5
(run +ch+)
(pr "red ops" #x9080 7)

(format t "reports ~D, uncounted ~D, skipped ~D, unrun ~D, timeouts ~D~%" *mx-reports* *mx-reports-uncounted*
        *mx-skipped* *mx-unrun* *mx-timeouts*)
