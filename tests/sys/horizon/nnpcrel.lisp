;;;; nnpcrel.lisp - end-to-end execution of relocated A64 PC-relative first-instruction hook trampolines.
(in-package :sys.horizon.nn)

(defvar *fails* 0)

(defun check-eq (what got want)
  (let ((ok (equal got want)))
    (format t "~A: ~:[FAIL (~S /= ~S)~;ok~]~%" what ok got want)
    (unless ok (incf *fails*))))

;;; Instruction encoders for the six A64 PC-relative classes + helpers
(defun enc-svc (imm16) (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun enc-ret () #xD65F03C0)
(defun enc-movz (rd imm16) (logior #xD2800000 (ash (logand imm16 #xFFFF) 5) (logand rd 31)))

(defun enc-adr (op rd byte-off)
  (let ((immlo (logand byte-off 3))
        (immhi (logand (ash byte-off -2) #x7FFFF)))
    (logior (ash op 31) #x10000000 (ash immlo 29) (ash immhi 5) (logand rd 31))))

(defun enc-adrp (rd page-off)
  (enc-adr 1 rd page-off))

(defun enc-b (bl-p byte-off)
  (logior (if bl-p #x94000000 #x14000000)
          (logand (ash byte-off -2) #x3FFFFFF)))

(defun enc-bcond (cond-code byte-off)
  (logior #x54000000 (ash (logand (ash byte-off -2) #x7FFFF) 5) (logand cond-code 15)))

(defun enc-cbz (sf op rt byte-off)
  (logior (ash sf 31) #x34000000 (ash op 24)
          (ash (logand (ash byte-off -2) #x7FFFF) 5) (logand rt 31)))

(defun enc-tbz (bit op rt byte-off)
  (let ((b5 (logand (ash bit -5) 1))
        (b40 (logand bit 31)))
    (logior (ash b5 31) #x36000000 (ash op 24) (ash b40 19)
            (ash (logand (ash byte-off -2) #x3FFF) 5) (logand rt 31))))

(defun enc-ldr-lit (opc v rt byte-off)
  (logior (ash opc 30) #x18000000 (ash v 26)
          (ash (logand (ash byte-off -2) #x7FFFF) 5) (logand rt 31)))

;;; Setup: use CentralHeap::Free, which delegates to (hook-original cpu) when p is not in malloc's window.
(defconstant +code+ #x71004000)
(defconstant +lit+  #x71008000)

(defparameter *free-entry*
  (let ((sym "_ZN2nn7nlibsdk4heap11CentralHeap4FreeEPv"))
    (hook-select (hook-find (hook-fnv sym) (length sym)) 0)))
(check-eq "free hook entry present" (>= *free-entry* 0) t)

(defun setup-guest ()
  (kernel-reset)
  (sys.horizon.ipc:ipc-reset)
  (hook-install)
  (sys.horizon.kernel::vm-boot +code-base+)
  (sys.horizon.kernel::vm-change +code-base+ #x20000 7
                                 sys.horizon.kernel::ms-normal
                                 (logior sys.horizon.kernel::perm-rx sys.horizon.kernel::perm-w)
                                 sys.horizon.kernel::ma-all 0))

(defun run-hooked (addr insn fall-insns &key branches setup-fn)
  "Write INSN at ADDR, FALL-INSNS at ADDR+4.., optional BRANCHES ((va . words)...), install hook, run SETUP-FN on CPU, and execute."
  (ww32 addr insn)
  (loop for w in fall-insns for off from 4 by 4 do (ww32 (+ addr off) w))
  (dolist (br branches)
    (loop for w in (cdr br) for off from 0 by 4 do (ww32 (+ (car br) off) w)))
  (let ((site *hook-sites*))
    (hook-site-add addr *free-entry*)
    (when (= *hook-sites* site)
      (return-from run-hooked (list :refused site)))
    (kernel-reset)
    (sys.horizon.kernel::vm-boot +code-base+)
    (sys.horizon.kernel::vm-change +code-base+ #x20000 7
                                   sys.horizon.kernel::ms-normal
                                   (logior sys.horizon.kernel::perm-rx sys.horizon.kernel::perm-w)
                                   sys.horizon.kernel::ma-all 0)
    (kernel-boot addr 0 +code-base+ 44 0)
    (let* ((slot *thr-current*)
           (cpu (aref *k-cpu* slot)))
      (sys.horizon.kernel::os-setup slot)
      (setf (aref sys.horizon.kernel::*thr-fresh* slot) 0)
      (when setup-fn (funcall setup-fn cpu))
      (kernel-run 1000)
      (list :ok *sched-stop* cpu))))

(setup-guest)

;; Seed literal values at +lit+
(ww32 (+ +lit+ #x00) #x12345678)
(ww64 (+ +lit+ #x08) #xFEDCBA9876543210)
(ww64 (+ +lit+ #x10) #x1122334455667788)
(ww32 (+ +lit+ #x18) #x80000001)
(ww32 (+ +lit+ #x20) #x3F800000)
(ww64 (+ +lit+ #x28) #x400921FB54442D18)
(ww64 (+ +lit+ #x30) #x8899AABBCCDDEEFF)
(ww64 (+ +lit+ #x38) #x0011223344556677)
;; Negative-offset literal before (+ +code+ #x500)
(ww32 (+ +code+ #x4E0) #xCAFEBABE)

;; 1. ADR (Rd=9, Rd=17 with X16 trampoline scratch, Rd=31 XZR)
(let* ((a (+ +code+ #x000))
       (r (run-hooked a (enc-adr 0 9 #x100) (list (enc-svc 7)))))
  (check-eq "ADR X9 stop" (second r) sched-stop-exit)
  (check-eq "ADR X9 value" (aref (a64-x (third r)) 9) (+ a #x100)))

(let* ((a (+ +code+ #x020))
       (r (run-hooked a (enc-adr 0 17 -32) (list (enc-svc 7)))))
  (check-eq "ADR X17 stop" (second r) sched-stop-exit)
  (check-eq "ADR X17 preserved over jmp" (aref (a64-x (third r)) 17) (- a 32)))

(let* ((a (+ +code+ #x040))
       (sp-before 0)
       (r (run-hooked a (enc-adr 0 31 #x20) (list (enc-svc 7))
                      :setup-fn (lambda (cpu) (setq sp-before (aref (a64-x cpu) 31))))))
  (check-eq "ADR XZR stop" (second r) sched-stop-exit)
  (check-eq "ADR XZR keeps SP intact" (aref (a64-x (third r)) 31) sp-before))

;; 2. ADRP (mid-page PC: #x71004124, +2 pages -> #x71006000; -3 pages -> #x71001000)
(let* ((a (+ +code+ #x124))
       (r (run-hooked a (enc-adrp 10 2) (list (enc-svc 7)))))
  (check-eq "ADRP +2 pages" (aref (a64-x (third r)) 10) #x71006000))

(let* ((a (+ +code+ #x144))
       (r (run-hooked a (enc-adrp 11 -3) (list (enc-svc 7)))))
  (check-eq "ADRP -3 pages" (aref (a64-x (third r)) 11) #x71001000))

;; 3. B (forward and backward) + X30 unchanged
(let* ((a (+ +code+ #x200))
       (tgt (+ a #x40))
       (r (run-hooked a (enc-b nil #x40) (list (enc-movz 0 #xBAD) (enc-svc 7))
                      :branches (list (cons tgt (list (enc-movz 0 #x77) (enc-svc 7))))
                      :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 30) #xCAFE0001)))))
  (check-eq "B forward reached target" (aref (a64-x (third r)) 0) #x77)
  (check-eq "B leaves X30 untouched" (aref (a64-x (third r)) 30) #xCAFE0001))

(let* ((a (+ +code+ #x280))
       (tgt (- a #x40))
       (r (run-hooked a (enc-b nil -64) (list (enc-movz 0 #xBAD) (enc-svc 7))
                      :branches (list (cons tgt (list (enc-movz 0 #x88) (enc-svc 7)))))))
  (check-eq "B backward reached target" (aref (a64-x (third r)) 0) #x88))

;; 4. BL: X30 = addr + 4, callee sets X0=#x42 and RETs to addr+4 which sets X2=#x55 & SVC #7
(let* ((a (+ +code+ #x300))
       (tgt (+ a #x40))
       (r (run-hooked a (enc-b t #x40) (list (enc-movz 2 #x55) (enc-svc 7))
                      :branches (list (cons tgt (list (enc-movz 0 #x42) (enc-ret)))))))
  (check-eq "BL stop" (second r) sched-stop-exit)
  (check-eq "BL callee X0" (aref (a64-x (third r)) 0) #x42)
  (check-eq "BL returned to addr+4 (X2)" (aref (a64-x (third r)) 2) #x55)
  (check-eq "BL set X30 = addr+4" (aref (a64-x (third r)) 30) (+ a 4)))

;; 5. Conditional branches: B.cond, CBZ/CBNZ, TBZ/TBNZ (both taken and not-taken)
(let* ((a (+ +code+ #x380))
       (tgt (+ a #x20)))
  (let ((rt (run-hooked a (enc-bcond 0 #x20) (list (enc-movz 0 #x10) (enc-svc 7))
                        :branches (list (cons tgt (list (enc-movz 0 #x20) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (a64-nzcv cpu) #x4)))))
    (check-eq "B.EQ taken" (aref (a64-x (third rt)) 0) #x20))
  (let ((rn (run-hooked (+ a #x40) (enc-bcond 0 #x20) (list (enc-movz 0 #x10) (enc-svc 7))
                        :branches (list (cons (+ a #x60) (list (enc-movz 0 #x20) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (a64-nzcv cpu) 0)))))
    (check-eq "B.EQ not taken" (aref (a64-x (third rn)) 0) #x10)))

(let* ((a (+ +code+ #x400))
       (tgt (+ a #x20)))
  (let ((rt (run-hooked a (enc-cbz 1 0 17 #x20) (list (enc-movz 0 #x11) (enc-svc 7))
                        :branches (list (cons tgt (list (enc-movz 0 #x21) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 17) 0)))))
    (check-eq "CBZ X17 taken" (aref (a64-x (third rt)) 0) #x21))
  (let ((rn (run-hooked (+ a #x40) (enc-cbz 1 0 17 #x20) (list (enc-movz 0 #x11) (enc-svc 7))
                        :branches (list (cons (+ a #x60) (list (enc-movz 0 #x21) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 17) 1)))))
    (check-eq "CBZ X17 not taken" (aref (a64-x (third rn)) 0) #x11)))

(let* ((a (+ +code+ #x480))
       (tgt (- a #x10)))
  ;; sf=0 (32-bit W3): upper 32 bits #x1_0000_0000 means W3 == 0 (not taken for CBNZ)
  (let ((rn (run-hooked a (enc-cbz 0 1 3 -16) (list (enc-movz 0 #x12) (enc-svc 7))
                        :branches (list (cons tgt (list (enc-movz 0 #x22) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 3) #x100000000)))))
    (check-eq "CBNZ W3 not taken when low32=0" (aref (a64-x (third rn)) 0) #x12))
  (let ((rt (run-hooked (+ a #x30) (enc-cbz 0 1 3 -16) (list (enc-movz 0 #x12) (enc-svc 7))
                        :branches (list (cons (+ a #x20) (list (enc-movz 0 #x22) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 3) 5)))))
    (check-eq "CBNZ W3 taken backward" (aref (a64-x (third rt)) 0) #x22)))

(let* ((a (+ +code+ #x4D0))
       (tgt (+ a #x18)))
  (let ((rt (run-hooked a (enc-tbz 35 0 17 #x18) (list (enc-movz 0 #x13) (enc-svc 7))
                        :branches (list (cons tgt (list (enc-movz 0 #x23) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 17) #x100)))))
    (check-eq "TBZ X17 #35 taken" (aref (a64-x (third rt)) 0) #x23))
  (let ((rn (run-hooked (+ a #x30) (enc-tbz 35 0 17 #x18) (list (enc-movz 0 #x13) (enc-svc 7))
                        :branches (list (cons (+ a #x48) (list (enc-movz 0 #x23) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 17) (ash 1 35))))))
    (check-eq "TBZ X17 #35 not taken" (aref (a64-x (third rn)) 0) #x13)))

(let* ((a (+ +code+ #x560))
       (tgt (- a #x18)))
  (let ((rt (run-hooked a (enc-tbz 5 1 4 -24) (list (enc-movz 0 #x14) (enc-svc 7))
                        :branches (list (cons tgt (list (enc-movz 0 #x24) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 4) #x20)))))
    (check-eq "TBNZ W4 #5 taken" (aref (a64-x (third rt)) 0) #x24))
  (let ((rn (run-hooked (+ a #x30) (enc-tbz 5 1 4 -24) (list (enc-movz 0 #x14) (enc-svc 7))
                        :branches (list (cons (+ a #x18) (list (enc-movz 0 #x24) (enc-svc 7))))
                        :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 4) #x1F)))))
    (check-eq "TBNZ W4 #5 not taken" (aref (a64-x (third rn)) 0) #x14)))

;; 6. Literal loads (W, W negative offset, X, X17, SW sign-extend, PRFM nop, S, D, Q)
(let* ((a (+ +code+ #x600))
       (r (run-hooked a (enc-ldr-lit 0 0 5 (- (+ +lit+ #x00) a)) (list (enc-svc 7)))))
  (check-eq "LDR W5 literal" (aref (a64-x (third r)) 5) #x12345678))

(let* ((a (+ +code+ #x620))
       (r (run-hooked a (enc-ldr-lit 0 0 5 (- (+ +code+ #x4E0) a)) (list (enc-svc 7)))))
  (check-eq "LDR W5 negative literal offset" (aref (a64-x (third r)) 5) #xCAFEBABE))

(let* ((a (+ +code+ #x640))
       (r (run-hooked a (enc-ldr-lit 1 0 6 (- (+ +lit+ #x08) a)) (list (enc-svc 7)))))
  (check-eq "LDR X6 literal" (aref (a64-x (third r)) 6) #xFEDCBA9876543210))

(let* ((a (+ +code+ #x660))
       (r (run-hooked a (enc-ldr-lit 1 0 17 (- (+ +lit+ #x10) a)) (list (enc-svc 7)))))
  (check-eq "LDR X17 literal preserved over jmp=X16" (aref (a64-x (third r)) 17) #x1122334455667788))

(let* ((a (+ +code+ #x680))
       (r (run-hooked a (enc-ldr-lit 2 0 7 (- (+ +lit+ #x18) a)) (list (enc-svc 7)))))
  (check-eq "LDRSW X7 literal sign-extended" (aref (a64-x (third r)) 7) #xFFFFFFFF80000001))

(let* ((a (+ +code+ #x6A0))
       (r (run-hooked a (enc-ldr-lit 3 0 0 (- (+ +lit+ #x08) a)) (list (enc-movz 0 #x99) (enc-svc 7)))))
  (check-eq "PRFM literal -> fallthrough ok" (list (second r) (aref (a64-x (third r)) 0)) (list sched-stop-exit #x99)))

(let* ((a (+ +code+ #x6C0))
       (r (run-hooked a (enc-ldr-lit 0 1 2 (- (+ +lit+ #x20) a)) (list (enc-svc 7)))))
  (check-eq "LDR S2 literal" (aref (a64-v (third r)) 2) #x3F800000))

(let* ((a (+ +code+ #x6E0))
       (r (run-hooked a (enc-ldr-lit 1 1 3 (- (+ +lit+ #x28) a)) (list (enc-svc 7)))))
  (check-eq "LDR D3 literal" (aref (a64-v (third r)) 3) #x400921FB54442D18))

(let* ((a (+ +code+ #x700))
       (r (run-hooked a (enc-ldr-lit 2 1 4 (- (+ +lit+ #x30) a)) (list (enc-svc 7)))))
  (check-eq "LDR Q4 literal (128-bit)"
            (aref (a64-v (third r)) 4)
            #x00112233445566778899AABBCCDDEEFF))

;; 7. Unallocated SIMD literal opc=3 V=1 -> hook-write-tramp returns 0, hook-site-add increments *hook-no-original*
;;    and writes fallback RET (#xD65F03C0) into the trampoline slot while still trapping the entry.
(let* ((a (+ +code+ #x720))
       (ret-landing (+ +code+ #x740))
       (no-before *hook-no-original*)
       (sites-before *hook-sites*)
       (unalloc (enc-ldr-lit 3 1 5 16)))
  (check-eq "Unallocated SIMD literal hook-write-tramp returns 0"
            (hook-write-tramp (+ +code+ #x780) a unalloc) 0)
  (let ((r (run-hooked a unalloc (list (enc-movz 0 #xBAD) (enc-svc 7))
                       :branches (list (cons ret-landing (list (enc-movz 0 #x5A) (enc-svc 7))))
                       :setup-fn (lambda (cpu) (setf (aref (a64-x cpu) 30) ret-landing)))))
    (check-eq "Unallocated increments *hook-no-original*" (- *hook-no-original* no-before) 1)
    (check-eq "Unallocated installs hook site" (- *hook-sites* sites-before) 1)
    (check-eq "Unallocated leaves tramp slot empty" (wr32 (hook-tramp-at sites-before)) 0)
    (check-eq "Unallocated returns cleanly via X30" (list (second r) (aref (a64-x (third r)) 0))
              (list sched-stop-exit #x5A))))

(format t "pcrel_fails=~D~%" *fails*)
