;; The GPU's channels (src/dev/gpu/nvgpu/puller.lisp) on hand-built pushbuffers, with the cases and the values of
;; ScarletNX's tests/gpu_park.c ([SCARLETNX]): the marks are the 3D engine's ClearBuffers (0x674) written inline, as
;; there, and the sink records them. Then the decoder's modes, and the GPU's address space (mmu.lisp) on its own.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

;;; the system's part, as the test stands in for it: the virtual time, the sink keeps the marks. The syncpoints are
;;; the GPU's (syncpt.lisp): the CPU's increment runs the queue after it, as nvdrv's SYNCPT_INCR does.
(defvar *now* 0)
(defun cpu-incr (id) (maxwell-syncpt-incr id) (maxwell-run *now*))
(defvar *marks* nil)
(defvar *engine-calls* nil)             ; every engine call: (ch sub class method value last)
(defun maxwell-method (ch sub class method value last)
  (setq *engine-calls* (append *engine-calls* (list (list ch sub class method value last))))
  (when (= method #x674) (setq *marks* (append *marks* (list value)))))
(defun mx-burst-pool (ch cls m mode pool-idx n ends-header)
  (declare (ignore ch cls m mode pool-idx n ends-header)) 0)
(defun mx-burst-pa (ch cls m mode src-pa n ends-header)
  (declare (ignore ch cls m mode src-pa n ends-header)) 0)

;;; gpu_park.c's helpers: the GPU's pages 0x0000-0xFFFF show guest memory at 0x10_0000_0000 (as its gmmu_map does
;;; for its own array); the pushbuffers 256 bytes apart from PUSH, the semaphores at SEM
(defconstant +guest+ #x1000000000)
(defconstant +push+ #x1000)
(defconstant +sem+ #x8000)
(defconstant +clear+ #x674)
(defvar *npush* 0)
(maxwell-reset)
(gmmu-map 0 +guest+ #x10000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defun gget (gva) (wmem-read 32 (gmmu-translate gva)))
(defun pbuf (&rest ws)
  (let ((va (+ +push+ (* 256 *npush*))))
    (setq *npush* (+ *npush* 1))
    (loop for w in ws for i from 0 do (gput (+ va (* 4 i)) w))
    (logior va (ash (length ws) 42))))
(defun inc (m n) (pb-header 1 0 m n))
(defun imm (m v) (pb-header 4 0 m v))
(defun sem-then (addr v op mark) (pbuf (inc 4 4) (ash addr -32) (logand addr #xFFFFFFFF) v op (imm +clear+ mark)))
(defun mark (m) (pbuf (imm +clear+ m)))
(defun submit-wait (es ch wait-id wait-val)
  (maxwell-submit-begin ch (length es) 0 wait-id wait-val)
  (dolist (e es) (maxwell-submit-entry e))
  (maxwell-run *now*))
(defun submit (es ch) (submit-wait es ch +no-syncpt+ 0))
(defun marks () (prog1 (format nil "~{~X~^ ~}" *marks*) (setq *marks* nil)))
(defun check (what got want)
  (format t "~A ~A: ~A~@[ (want ~A)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))

;; channel 21's job waits for SEM to reach 1 (ACQ_GEQ, op 4), a mark after it, a second entry with another; its next
;; job comes after; channel 22's job, queued last, releases it (op 2, bit 24: one word)
(submit (list (sem-then +sem+ 1 4 #xA1) (mark #xA2)) 21)
(submit (list (mark #xA3)) 21)
(check "channel 21 waits for its acquire" (list (marks) (mx-parked 21)) '("" 1))
(submit (list (sem-then +sem+ 1 (logior 2 (ash 1 24)) #xB1)) 22)
(check "the releasing channel, then the waiting one's entries and jobs" (marks) "B1 A1 A2 A3")
(check "the release wrote one word" (list (gget +sem+) (gget (+ +sem+ 4))) '(1 0))

;; an equal acquire (op 1) waits while the value differs; a job of another channel runs; the CPU's write ends it
(submit (list (sem-then (+ +sem+ 16) 7 1 #xD1)) 21)
(submit (list (mark #xD2)) 22)
(check "an equal acquire waits, another channel runs" (marks) "D2")
(gput (+ +sem+ 16) 7)
(maxwell-run *now*)
(check "the CPU's release ended the wait" (marks) "D1")
(submit (list (sem-then (+ +sem+ 16) 7 1 #xDD)) 22)
(check "an acquire already met does not wait" (marks) "DD")

;; a submission that waits for a syncpoint's fence (syncpoint 30 to reach 1), and the increment that starts it
(submit-wait (list (mark #xE1)) 23 30 1)
(check "a submission waits for its fence" (marks) "")
(cpu-incr 30)
(check "the syncpoint increment started the submission" (marks) "E1")

;; the puller's syncpoint wait in the middle of an incrementing batch: 0x1C the threshold 1, 0x1D a wait for
;; syncpoint 31, then 0x1E and 0x1F, puller registers whose words would read as marks if the stream resumed in the
;; wrong place; a mark in the job's next entry
(submit (list (pbuf (imm +clear+ #xF1) (inc #x1C 4) 1 (ash 31 8) (imm +clear+ #x666) (imm +clear+ #x667))
              (pbuf (imm +clear+ #xF2)))
        24)
(check "the stream stops at the puller's syncpoint wait" (marks) "F1")
(cpu-incr 31)
(check "it resumes after the wait, in the middle of the batch" (list (marks) (mx-puller 24 #x1E) (mx-puller 24 #x1F))
       (list "F2" (imm +clear+ #x666) (imm +clear+ #x667)))

;; SYNCPOINTB with bit 0: an increment of syncpoint 40; a job's host increments (two) of its channel's syncpoint
(submit (list (pbuf (inc #x1D 1) (logior (ash 40 8) 1))) 25)
(maxwell-submit-begin 26 1 2 +no-syncpt+ 0)
(maxwell-submit-entry (mark #xC1))
(maxwell-run *now*)
(check "SYNCPOINTB increments; a job ends with its increments" (list (marks) (maxwell-syncpt-read 40) (maxwell-syncpt-read 26))
       '("C1" 1 2))

;; a 16-byte release: the payload, 0, the GPU's timestamp (ScarletNX's ticks of 16014034169 ns, nvdrv_service.c)
(setq *maxwell-ticks* 9839022593)
(gput (+ +sem+ #x44) #xFFFFFFFF)
(submit (list (sem-then (+ +sem+ #x40) #x51 2 #xC2)) 25)
(check "a 16-byte release" (list (marks) (gget (+ +sem+ #x40)) (gget (+ +sem+ #x44))
                                 (logior (gget (+ +sem+ #x48)) (ash (gget (+ +sem+ #x4C)) 32)))
       '("C2" #x51 0 9839022593))

;; a wait nothing ends goes on after 2 s of the virtual time, counted (gpu.c's WAIT_LIMIT_NS)
(submit (list (sem-then (+ +sem+ 48) 9 1 #x7A1)) 27)
(setq *now* 1999999)
(maxwell-run *now*)
(check "a wait nothing ends still waits at 2 s less 1 us" (list (marks) *mx-timeouts*) '("" 0))
(setq *now* 2000000)
(maxwell-run *now*)
(check "and goes on at 2 s" (list (marks) *mx-timeouts*) '("7A1" 1))

;; the modes of a command header (pushbuffer.h): BIND_OBJECT on subchannel 3, increasing (3 words), non-increasing
;; (2), increase once (3), inline; a count that runs past its entry into the next; a header of mode 0 is skipped
(setq *engine-calls* nil)
(submit (list (pbuf (pb-header 1 3 0 1) +class-3d+
                    (pb-header 1 3 #x100 3) 10 11 12
                    (pb-header 3 3 #x200 2) 20 21
                    (pb-header 5 3 #x300 3) 30 31 32
                    (pb-header 4 3 #x400 #x1FFF)
                    (pb-header 1 3 #x500 2) 50)
              (pbuf 51 #x00000123))
        28)
(check "the calls of each mode" *engine-calls*
       (list '(28 3 #xB197 #x100 10 0) '(28 3 #xB197 #x101 11 0) '(28 3 #xB197 #x102 12 1)
             '(28 3 #xB197 #x200 20 0) '(28 3 #xB197 #x200 21 1)
             '(28 3 #xB197 #x300 30 0) '(28 3 #xB197 #x301 31 0) '(28 3 #xB197 #x301 32 1)
             '(28 3 #xB197 #x400 #x1FFF 1)
             '(28 3 #xB197 #x500 50 0) '(28 3 #xB197 #x501 51 1)))
(check "the subchannel's class, the old-mode header skipped" (list (mx-sub-class 28 3) *mx-skipped*) '(#xB197 1))
(check "the counts" (list *mx-jobs* *mx-unmapped*) '(13 0))

;; a submitter passing an older timestamp (e.g. 0) must not rewind *mx-now* and cause a premature 2 s timeout
(gput (+ +sem+ 52) 7)
(maxwell-submit-begin 27 1 0 +no-syncpt+ 0)
(maxwell-submit-entry (sem-then (+ +sem+ 52) 9 1 #x7A2))
(maxwell-run 0)
(setq *now* 2500000)
(maxwell-run *now*)
(check "older submit timestamp keeps wait parked across 500 ms" (list (marks) (mx-parked 27) *mx-timeouts*) '("" 1 1))
(gput (+ +sem+ 52) 9)
(maxwell-run *now*)
(check "monotonic wait finishes when event reaches target" (list (marks) (mx-parked 27) *mx-timeouts*) '("7A2" 0 1))

;; a closed channel's queued job goes, its state with it
(submit (list (sem-then (+ +sem+ 96) 1 1 #x99)) 29)
(maxwell-channel-close 29)
(maxwell-run *now*)
(check "a closed channel's job goes" (list (marks) (mx-parked 29) *mx-skipped*) '("" 0 2))

;; GPFIFO prefetching: a non-SYNC entry is copied at submission so overwriting its buffer before maxwell-run does
;; not corrupt it, while a SYNC entry (bit 63) defers its fetch and sees the later write
(let* ((e0 (pbuf (imm +clear+ #x311)))
       (e1 (logior (pbuf (imm +clear+ #x312)) (ash 1 63))))
  (maxwell-submit-begin 30 2 0 +no-syncpt+ 0)
  (maxwell-submit-entry e0)
  (maxwell-submit-entry e1)
  (gput (gpfifo-addr e0) (imm +clear+ #xBAD))
  (gput (gpfifo-addr e1) (imm +clear+ #x322))
  (maxwell-run *now*)
  (check "non-SYNC prefetches at submit while SYNC sees later write" (marks) "311 322"))

;;; the GPU's address space alone: a mapping over another, a kind set on part of one, an unmap of one buffer only
(gmmu-reset)
(gmmu-map #x100000 #x2000000 #x10000 0)                 ; 16 pages
(gmmu-map #x104000 #x3000000 #x2000 #xFE)               ; 2 pages over the middle, block linear
(check "a mapping over another splits it" (list (gmmu-translate #x103FFC) (gmmu-translate #x104010)
                                                (gmmu-translate #x106000) (gmmu-kind #x105000) (gmmu-kind #x106000))
       '(#x2003FFC #x3000010 #x2006000 #xFE 0))
(gmmu-unmap #x100000 #x10000 1 #x2000000)               ; the first buffer's own pages only
(check "an own unmap leaves what was mapped over it" (list (gmmu-translate #x100000) (gmmu-translate #x104000))
       '(0 #x3000000))
(gmmu-set-kind #x105000 #x1000 #xDB)
(check "a kind set on one page of a run" (list (gmmu-kind #x104000) (gmmu-kind #x105000)) '(#xFE #xDB))
(gmmu-unmap #x104000 #x2000 0 0)
(check "an unmap of the range" (list (gmmu-translate #x105000) (gmmu-kind #x105000)) '(0 0))
(gmmu-map #xFFFFFFF000 #x5000 #x1000 0)
(check "the last page of the 40 bits" (gmmu-translate #xFFFFFFFFFC) #x5FFC)

;;; the syncpoints and the channels' numbers (syncpt.lisp): the GPU's own, after the question 2 of PR #221
(maxwell-reset)
(defparameter *chans* (loop repeat 110 collect (maxwell-channel-open)))
(check "a channel's number is its syncpoint's id, 20 to 127, then none"
       (list (first *chans*) (nth 107 *chans*) (count 0 *chans*) (length (remove-duplicates *chans*))) '(20 127 2 109))
(maxwell-channel-close 50)
(check "a closed channel's id is the next one taken" (maxwell-channel-open) 50)
(check "a fence promises from the value: 2, then 3 more"
       (list (maxwell-syncpt-promise 50 2) (maxwell-syncpt-promise 50 3) (maxwell-syncpt-max 50)) '(2 5 5))
(cpu-incr 50)
(check "an increment of the CPU, the value reached and not the next"
       (list (maxwell-syncpt-read 50) (maxwell-syncpt-reached-p 50 1) (maxwell-syncpt-reached-p 50 2)) '(1 t nil))
(check "an id past the table: no increment, it reads 0" (list (maxwell-syncpt-incr 256) (maxwell-syncpt-read 256))
       '(nil 0))
