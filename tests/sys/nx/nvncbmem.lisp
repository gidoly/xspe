;;;; nvncbmem.lisp - end-to-end A64 callback test for NVNcommandBuffer out-of-memory callbacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies synchronous A64 callback invocation via hook-call-guest:
;;;;   - OUT_OF_COMMAND_MEMORY (event 0, minSize max(need, 0x200)), multi-word packet atomicity,
;;;;   - OUT_OF_CONTROL_MEMORY (event 1, minSize 0x100) and control buffer jump-link chaining,
;;;;   - A64 register/SIMD/NZCV/SP preservation across guest callback execution,
;;;;   - callback enable switches and zero-growth infinite-loop guard.

(in-package :sys.nx.nvn)

(defun put-name (at s)
  (dotimes (i (length s)) (nw8 (+ at i) (char-code (char s i))))
  (nw8 (+ at (length s)) 0)
  at)

(defun lookup (name)
  (nvn-device-get-proc-address 0 (put-name (+ +t-obj-base+ #xF000) name)))

;; minimal A64 instruction encoders for the guest callback and caller
(defun asm-stp-pre (rt1 rt2 rn off) (logior #xA9800000 (ash (logand (ash off -3) #x7F) 15) (ash rt2 10) (ash rn 5) rt1))
(defun asm-ldp-post (rt1 rt2 rn off) (logior #xA8C00000 (ash (logand (ash off -3) #x7F) 15) (ash rt2 10) (ash rn 5) rt1))
(defun asm-stp (rt1 rt2 rn off) (logior #xA9000000 (ash (logand (ash off -3) #x7F) 15) (ash rt2 10) (ash rn 5) rt1))
(defun asm-ldp (rt1 rt2 rn off) (logior #xA9400000 (ash (logand (ash off -3) #x7F) 15) (ash rt2 10) (ash rn 5) rt1))
(defun asm-mov (xd xm) (logior #xAA0003E0 (ash xm 16) xd))
(defun asm-movz (xd imm16) (logior #xD2800000 (ash (logand imm16 #xFFFF) 5) xd))
(defun asm-add-imm (xd xn imm12) (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash xn 5) xd))
(defun asm-ldr (xt xn off) (logior #xF9400000 (ash (ash off -3) 10) (ash xn 5) xt))
(defun asm-str (xt xn off) (logior #xF9000000 (ash (ash off -3) 10) (ash xn 5) xt))
(defun asm-fmov-d-x (dd xn) (logior #x9E670000 (ash xn 5) dd))
(defun asm-cbz (xt words) (logior #xB4000000 (ash (logand words #x7FFFF) 5) xt))
(defun asm-cbnz (xt words) (logior #xB5000000 (ash (logand words #x7FFFF) 5) xt))
(defun asm-b (words) (logior #x14000000 (logand words #x3FFFFFF)))
(defun asm-blr (xn) (logior #xD63F0000 (ash xn 5)))
(defun asm-ret () #xD65F03C0)
(defun asm-brk () #xD4200000)

(defun emit-code (at words)
  (loop for w in words for i from 0 do (nw32 (+ at (* 4 i)) w))
  at)

(defun run-guest-hook (cpu fn a0 a1 a2 a3)
  "execute a BLR X16 -> RET -> BRK guest snippet invoking FN(A0..A3) via real SVC dispatch"
  (let ((caller (+ +t-obj-base+ #x8200)))
    (emit-code caller (list (asm-blr 16) (asm-brk)))
    (setf (aref (a64-x cpu) 0) a0
          (aref (a64-x cpu) 1) a1
          (aref (a64-x cpu) 2) a2
          (aref (a64-x cpu) 3) a3
          (aref (a64-x cpu) 16) fn
          (a64-pc cpu) caller
          (a64-npc cpu) caller
          (a64-exc cpu) +exc-none+)
    (loop for step from 0 below 64 do
      (os.horizon.kernel:os-run cpu 100000)
      (cond ((= (a64-exc cpu) +exc-breakpoint+) (return t))
            ((= (a64-exc cpu) +exc-syscall+)
             (let* ((pc (a64-pc cpu))
                    (n (ldb (byte 16 5) (nr32 pc))))
               (setf (a64-exc cpu) +exc-none+ (a64-pc cpu) (wrap 64 (+ pc 4)))
               (when (/= (os.horizon.kernel:hook-trap cpu n) 0) (return nil))))
            (t (return nil))))))

(t-reset)
(let* ((base (t-setup-basic))
       (mp (second base))
       (q (third base))
       (cb (fourth base))
       (data (+ +t-obj-base+ #x2000))
       (rgba (+ +t-obj-base+ #x2200))
       (handles (+ +t-obj-base+ #x2300))
       (fn (+ +t-obj-base+ #x8000))
       (stub-add-cmd (lookup "nvnCommandBufferAddCommandMemory"))
       (stub-add-ctl (lookup "nvnCommandBufferAddControlMemory"))
       (stub-clear (lookup "nvnCommandBufferClearColor"))
       (stub-barrier (lookup "nvnCommandBufferBarrier"))
       (stub-set-cb (lookup "nvnCommandBufferSetMemoryCallback"))
       (stub-set-data (lookup "nvnCommandBufferSetMemoryCallbackData"))
       (stub-cb-on (lookup "nvnCommandBufferSetCommandMemoryCallbackEnabled"))
       (cpu (aref os.horizon.kernel:*k-cpu* sched:*thr-current*)))
  ;; Guest callback layout at DATA:
  ;;   0x00 count, 0x08 last_event, 0x10 last_min_size, 0x18 last_cb,
  ;;   0x20 stub_add_cmd, 0x28 stub_add_ctl, 0x30 pool, 0x38 cmd_off, 0x40 cmd_size,
  ;;   0x48 ctl_mem, 0x50 ctl_size, 0x58 last_data
  (emit-code fn
             (list
               ;; 0: prologue & save caller-args
               (asm-stp-pre 29 30 31 -32)
               (asm-stp 19 20 31 16)
               (asm-mov 19 0)
               (asm-mov 20 3)
               ;; 4: record count++, event, min_size, cb, data
               (asm-ldr 9 20 0)
               (asm-add-imm 9 9 1)
               (asm-str 9 20 0)
               (asm-str 1 20 #x08)
               (asm-str 2 20 #x10)
               (asm-str 0 20 #x18)
               (asm-str 3 20 #x58)
               ;; 11: clobber scratch X9 and D0 to verify caller register restore
               (asm-movz 9 #xBEEF)
               (asm-fmov-d-x 0 9)
               ;; 13: if event != 0 -> branch +9 to ctl branch (insn 22)
               (asm-cbnz 1 9)
               ;; 14: cmd branch
               (asm-ldr 16 20 #x20)
               (asm-ldr 1 20 #x30)
               (asm-ldr 2 20 #x38)
               (asm-ldr 3 20 #x40)
               (asm-cbz 3 9)         ; -> 27 (done)
               (asm-mov 0 19)
               (asm-blr 16)
               (asm-b 6)             ; -> 27 (done)
               ;; 22: ctl branch
               (asm-ldr 16 20 #x28)
               (asm-ldr 1 20 #x48)
               (asm-ldr 2 20 #x50)
               (asm-cbz 2 2)         ; -> 27 (done)
               (asm-mov 0 19)
               (asm-blr 16)
               ;; 27: done
               (asm-ldp 19 20 31 16)
               (asm-ldp-post 29 30 31 32)
               (asm-ret)))
  (dotimes (i 12) (nw64 (+ data (* 8 i)) 0))
  (nw64 (+ data #x20) stub-add-cmd)
  (nw64 (+ data #x28) stub-add-ctl)
  (nw64 (+ data #x30) mp)
  (nw64 (+ data #x38) #x20000)
  (nw64 (+ data #x40) #x400)
  (nw64 (+ data #x48) (+ +t-ctl-mem+ #x1000))
  (nw64 (+ data #x50) #x400)

  (nw32 rgba #x11111111)
  (nw32 (+ rgba 4) #x22222222)
  (nw32 (+ rgba 8) #x33333333)
  (nw32 (+ rgba 12) #x44444444)

  ;; 1. OUT_OF_COMMAND_MEMORY: 8 bytes free -> ClearColor (5-word inc packet + clear) triggers pre-flight grow
  (setf (aref (a64-x cpu) 31) (+ +t-pool-mem+ #x3F000))
  (run-guest-hook cpu stub-set-cb cb fn 0 0)
  (run-guest-hook cpu stub-set-data cb data 0 0)
  (nvn-cmd-add-command-memory cb mp #x10000 8)
  (nvn-cmd-add-control-memory cb +t-ctl-mem+ #x80)
  (nvn-cmd-begin-recording cb)
  (setf (aref (a64-x cpu) 9) #xCAFEBABEDEADBEEF
        (aref (a64-x cpu) 19) #x1122334455667788
        (aref (a64-v cpu) 0) #x0123456789ABCDEF0123456789ABCDEF
        (a64-nzcv cpu) #xA)
  (let ((ok (run-guest-hook cpu stub-clear cb 0 rgba #xF)))
    (t-check "cbmem cmd: returned, preserved X9/X19/V0/NZCV/SP"
             (list ok
                   (= (aref (a64-x cpu) 9) #xCAFEBABEDEADBEEF)
                   (= (aref (a64-x cpu) 19) #x1122334455667788)
                   (= (aref (a64-v cpu) 0) #x0123456789ABCDEF0123456789ABCDEF)
                   (a64-nzcv cpu)
                   (= (aref (a64-x cpu) 31) (+ +t-pool-mem+ #x3F000)))
             '(t t t t #xA t)))
  (t-check "cbmem cmd: event 0 args & contiguous new segment"
           (list (nr64 data) (nr64 (+ data #x08)) (nr64 (+ data #x10))
                 (= (nr64 (+ data #x18)) cb) (= (nr64 (+ data #x58)) data)
                 (> (nvn-cmd-get-command-memory-used cb) 0)
                 (= (nr32 (+ +t-pool-mem+ #x10000)) 0)
                 (= *nvn-refused* 0))
           '(1 0 #x200 t t t t t))
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (let ((ch (nr32 (+ q +q-channel+))))
    (t-check "cbmem cmd: GPU saw intact clear packet"
             (list (mx-r3d ch (mxr :3d set-color-clear-value 0))
                   (mx-r3d ch (mxr :3d set-color-clear-value 3)))
             '(#x11111111 #x44444444)))

  ;; 2. OUT_OF_CONTROL_MEMORY: 32-byte control buffer chains to ctl2 via +nvn-ctl-jump+
  (nw64 data 0)
  (nw32 (+ rgba #x10) #xAAAABBBB)
  (nw32 (+ rgba #x14) #x22222222)
  (nw32 (+ rgba #x18) #x33333333)
  (nw32 (+ rgba #x1C) #x44444444)
  (nw32 (+ rgba #x20) #x55555555)
  (nw32 (+ rgba #x24) #x66666666)
  (nw32 (+ rgba #x28) #xCCCCDDDD)
  (nw32 (+ rgba #x2C) #x88888888)
  (nvn-cmd-add-command-memory cb mp #x12000 #x400)
  (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x200) 32)
  (nvn-cmd-begin-recording cb)
  (run-guest-hook cpu stub-clear cb 0 (+ rgba #x10) #x1)
  ;; flushes segment 1 into ctl1 (16 bytes used, 16 reserved left)
  (run-guest-hook cpu stub-add-cmd cb mp #x24000 #x400)
  (run-guest-hook cpu stub-clear cb 0 (+ rgba #x20) #x4)
  ;; flushes segment 2 -> ctl1 needs 32 -> triggers event 1 -> jumps to ctl2!
  (run-guest-hook cpu stub-add-cmd cb mp #x28000 #x400)
  (t-check "cbmem ctl: event 1 minSize 0x100 and jump written"
           (list (nr64 data) (nr64 (+ data #x08)) (nr64 (+ data #x10))
                 (nr32 (+ +t-ctl-mem+ #x210))
                 (= (nr64 (+ +t-ctl-mem+ #x218)) (+ +t-ctl-mem+ #x1000))
                 (= *nvn-refused* 0))
           '(1 1 #x100 3 t t))
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (let ((ch (nr32 (+ q +q-channel+))))
    (t-check "cbmem ctl: both linked segments executed"
             (list dev.gpu.nvgpu::*mx-clears*
                   (mx-r3d ch (mxr :3d set-color-clear-value 0))
                   (mx-r3d ch (mxr :3d set-color-clear-value 2)))
             '(3 #x55555555 #xCCCCDDDD)))

  ;; 3. Disabled callback + zero-growth infinite loop guard
  (nw64 data 0)
  (nvn-cmd-add-command-memory cb mp #x2C000 0)
  (run-guest-hook cpu stub-cb-on cb 0 0 0)
  (run-guest-hook cpu stub-barrier cb +nvn-barrier-inv-zcull+ 0 0)
  (t-check "cbmem disabled: callback skipped and refused once"
           (list (nr64 data) (> *nvn-refused* 0))
           '(0 t))
  (nw64 (+ data #x40) 0)
  (run-guest-hook cpu stub-cb-on cb 1 0 0)
  (run-guest-hook cpu stub-barrier cb +nvn-barrier-inv-zcull+ 0 0)
  (t-check "cbmem zero-growth: invoked once without hang"
           (list (nr64 data) (> *nvn-refused* 1))
           '(1 t))

  ;; 4. Per-command-buffer active-callback isolation & per-slot hook-call-guest depth isolation:
  ;; While cb's control-memory callback active bit (bit 3 of +cb-callback-on+) is set (as if another
  ;; host thread yielded inside cb's callback), a second command buffer cb2 still invokes its own
  ;; control-memory callback cleanly without interfering with cb or slot 0's callback depth.
  (let ((cb2 (+ +t-obj-base+ #x2600))
        (ref0 *nvn-refused*))
    (nvn-cmd-initialize cb2 (first base))
    (run-guest-hook cpu stub-set-cb cb2 fn 0 0)
    (run-guest-hook cpu stub-set-data cb2 data 0 0)
    (nw64 data 0)
    (nw64 (+ data #x48) (+ +t-ctl-mem+ #x1800))
    (nw64 (+ data #x50) #x400)
    (nw32 (+ cb +cb-callback-on+) (logior (nr32 (+ cb +cb-callback-on+)) (ash 1 3)))
    (nvn-cmd-add-command-memory cb2 mp #x30000 #x400)
    (nvn-cmd-add-control-memory cb2 (+ +t-ctl-mem+ #x400) 32)
    (nvn-cmd-begin-recording cb2)
    (run-guest-hook cpu stub-clear cb2 0 (+ rgba #x10) #x1)
    (run-guest-hook cpu stub-add-cmd cb2 mp #x32000 #x400)
    (run-guest-hook cpu stub-clear cb2 0 (+ rgba #x20) #x4)
    (run-guest-hook cpu stub-add-cmd cb2 mp #x34000 #x400)
    (t-check "cbmem per-cb isolation: cb2 grows while cb active bit set"
             (list (nr64 data) (nr64 (+ data #x08))
                   (= (nr64 (+ +t-ctl-mem+ #x418)) (+ +t-ctl-mem+ #x1800))
                   (= *nvn-refused* ref0)
                   (logbitp 3 (nr32 (+ cb +cb-callback-on+)))
                   (logbitp 3 (nr32 (+ cb2 +cb-callback-on+)))
                   (aref os.horizon.nn::*hook-call-depth* sched:*thr-current*))
             '(1 1 t t t nil 0))
    (nw32 (+ cb +cb-callback-on+) (logand (nr32 (+ cb +cb-callback-on+)) (lognot (ash 1 3))))
    (nvn-cmd-finalize cb2))

  ;; 5. Zero-byte EndRecording termination (no callback, no refusal, +nvn-ctl-last+ / scratch end)
  (let ((ref0 *nvn-refused*))
    ;; 5a. Empty recording with 0 bytes of control memory free
    (nw64 data 0)
    (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x1C00) 0)
    (nvn-cmd-begin-recording cb)
    (let ((h-empty (nvn-cmd-end-recording cb)))
      (nw64 handles h-empty)
      (nvn-queue-submit-commands q 1 handles)
      (nvn-queue-finish q)
      (t-check "cbmem end empty: 0 bytes free uses scratch end without callback"
               (list (nr64 data) (= *nvn-refused* ref0) (/= h-empty 0) (= (nr32 h-empty) +nvn-ctl-end+))
               '(0 t t t)))

    ;; 5b. Non-empty segment ending with 0 bytes free (poison word immediately past record)
    (nw64 data 0)
    (nw32 (+ rgba #x30) #x13572468)
    (nw32 (+ rgba #x34) #x24681357)
    (nw32 (+ rgba #x38) #x35792468)
    (nw32 (+ rgba #x3C) #x46801357)
    (nvn-cmd-add-command-memory cb mp #x38000 #x400)
    (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x1C00) 32)
    (nvn-cmd-begin-recording cb)
    (run-guest-hook cpu stub-clear cb 0 (+ rgba #x30) #x1)
    (nvn-ctl-flush-seg cb)
    (nw32 (+ +t-ctl-mem+ #x1C10) #xDEAD0001)
    (nw64 (+ cb +cb-ctl-end+) (+ +t-ctl-mem+ #x1C10))
    (let ((h-last (nvn-cmd-end-recording cb))
          (ch (nr32 (+ q +q-channel+))))
      (nw64 handles h-last)
      (nvn-queue-submit-commands q 1 handles)
      (nvn-queue-finish q)
      (t-check "cbmem end seg: flags +nvn-ctl-last+ and submits cleanly"
               (list (nr64 data) (= *nvn-refused* ref0)
                     (= h-last (+ +t-ctl-mem+ #x1C00))
                     (logtest (nr32 (+ +t-ctl-mem+ #x1C00)) +nvn-ctl-last+)
                     (mx-r3d ch (mxr :3d set-color-clear-value 0)))
               '(0 t t t #x13572468))
      ;; Verify CopyCommands stops at +nvn-ctl-last+ (does not read poison word)
      (let ((cb3 (+ +t-obj-base+ #x2700)))
        (nvn-cmd-initialize cb3 (first base))
        (nvn-cmd-add-command-memory cb3 mp #x39000 #x400)
        (nvn-cmd-add-control-memory cb3 (+ +t-ctl-mem+ #x1D00) #x100)
        (nvn-cmd-begin-recording cb3)
        (nvn-cmd-copy-commands cb3 1 handles)
        (nw64 handles (nvn-cmd-end-recording cb3))
        (nvn-cmd-finalize cb3)
        (t-check "cbmem end copy: CopyCommands stops at +nvn-ctl-last+"
                 (= *nvn-refused* ref0) t)))

    ;; 5c. Call record marked +nvn-ctl-last+ tail-calls cleanly without pushing/reading address 0
    (let ((cb-callee (+ +t-obj-base+ #x2780))
          (ch (nr32 (+ q +q-channel+)))
          (old0 (nr32 0)))
      (nw32 (+ rgba #x40) #xCAFEBABE)
      (nvn-cmd-initialize cb-callee (first base))
      (nvn-cmd-add-command-memory cb-callee mp #x3A000 #x400)
      (nvn-cmd-add-control-memory cb-callee (+ +t-ctl-mem+ #x1E00) #x100)
      (nvn-cmd-begin-recording cb-callee)
      (run-guest-hook cpu stub-clear cb-callee 0 (+ rgba #x40) #x1)
      (let ((h-callee (nvn-cmd-end-recording cb-callee)))
        (nw64 data 0)
        (nvn-cmd-add-command-memory cb mp #x3B000 #x400)
        (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x1F00) 32)
        (nvn-cmd-begin-recording cb)
        (nvn-ctl-write cb +nvn-ctl-call+ 0 h-callee)
        (nw32 (+ +t-ctl-mem+ #x1F10) #xDEAD0002)
        (nw64 (+ cb +cb-ctl-end+) (+ +t-ctl-mem+ #x1F10))
        (nw64 handles (nvn-cmd-end-recording cb))
        (nw32 0 99)
        (nvn-queue-submit-commands q 1 handles)
        (nvn-queue-finish q)
        (nw32 0 old0)
        (nvn-cmd-finalize cb-callee)
        (t-check "cbmem end call: +nvn-ctl-last+ ends caller after callee returns"
                 (list (nr64 data) (= *nvn-refused* ref0)
                       (logtest (nr32 (+ +t-ctl-mem+ #x1F00)) +nvn-ctl-last+)
                       (mx-r3d ch (mxr :3d set-color-clear-value 0)))
                 '(0 t t #xCAFEBABE))))

    ;; 5d. AddControlMemory to a < 8-byte piece after a segment flags prev (not the jump)
    (let ((ch (nr32 (+ q +q-channel+))))
      (nw64 data 0)
      (nw32 (+ rgba #x50) #x11223344)
      (nvn-cmd-add-command-memory cb mp #x3C000 #x400)
      (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x2000) 32)
      (nvn-cmd-begin-recording cb)
      (run-guest-hook cpu stub-clear cb 0 (+ rgba #x50) #x1)
      (nvn-ctl-flush-seg cb)
      (nw32 (+ +t-ctl-mem+ #x2040) #xDEAD0003)
      (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x2040) 4)
      (let ((h-jump-prev (nvn-cmd-end-recording cb)))
        (nw64 handles h-jump-prev)
        (nvn-queue-submit-commands q 1 handles)
        (nvn-queue-finish q)
        (t-check "cbmem end jump prev: AddControlMemory < 8B flags prev seg"
                 (list (nr64 data) (= *nvn-refused* ref0)
                       (= h-jump-prev (+ +t-ctl-mem+ #x2000))
                       (logtest (nr32 (+ +t-ctl-mem+ #x2000)) +nvn-ctl-last+)
                       (not (logtest (nr32 (+ +t-ctl-mem+ #x2010)) +nvn-ctl-last+))
                       (mx-r3d ch (mxr :3d set-color-clear-value 0)))
                 '(0 t t t t #x11223344))))

    ;; 5e. AddControlMemory to a < 8-byte piece with no prior record flags the jump itself
    (nw64 data 0)
    (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x2100) 16)
    (nvn-cmd-begin-recording cb)
    (nw32 (+ +t-ctl-mem+ #x2140) #xDEAD0004)
    (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x2140) 4)
    (let ((h-jump-self (nvn-cmd-end-recording cb)))
      (nw64 handles h-jump-self)
      (nvn-queue-submit-commands q 1 handles)
      (nvn-queue-finish q)
      (t-check "cbmem end jump self: AddControlMemory < 8B flags jump"
               (list (nr64 data) (= *nvn-refused* ref0)
                     (= h-jump-self (+ +t-ctl-mem+ #x2100))
                     (= (logand (nr32 (+ +t-ctl-mem+ #x2100)) #x7FFFFFFF) +nvn-ctl-jump+)
                     (logtest (nr32 (+ +t-ctl-mem+ #x2100)) +nvn-ctl-last+))
               '(0 t t t t))))

  ;; 6. Direct CPU-backed command memory fast path:
  ;; CPU-backed pool sets +cb-cmd-cpu-base+/+cb-cmd-cpu-cur+ and nvn-emit-word writes directly into guest memory
  ;; while advancing both CPU and GPU cursors; virtual pool zeroes both CPU fields.
  (let ((off #x36000)
        (mp-cpu (nr64 (+ mp +mp-memory+)))
        (vpool (+ +t-obj-base+ #x2800)))
    (nvn-cmd-add-command-memory cb mp off #x100)
    (let ((cbase (nr64 (+ cb +cb-cmd-cpu-base+)))
          (ccur0 (nr64 (+ cb +cb-cmd-cpu-cur+)))
          (gcur0 (nr64 (+ cb +cb-cmd-gpu-cur+))))
      (nvn-emit-word cb #xDEADBEEF)
      (t-check "cbmem direct cpu: cursor advance and guest write"
               (list (= cbase (+ mp-cpu off))
                     (= ccur0 cbase)
                     (= (nr64 (+ cb +cb-cmd-cpu-cur+)) (+ ccur0 4))
                     (= (nr64 (+ cb +cb-cmd-gpu-cur+)) (+ gcur0 4))
                     (nr32 cbase))
               '(t t t t #xDEADBEEF)))
    (nw64 (+ vpool +mp-memory+) (+ mp-cpu off))
    (nw64 (+ vpool +mp-gpu+) (nr64 (+ mp +mp-gpu+)))
    (nw32 (+ vpool +mp-flags+) +nvn-pool-virtual+)
    (nvn-cmd-add-command-memory cb vpool 0 #x100)
    (t-check "cbmem direct cpu: virtual pool clears cpu base/cur"
             (list (nr64 (+ cb +cb-cmd-cpu-base+))
                   (nr64 (+ cb +cb-cmd-cpu-cur+)))
             '(0 0)))

  ;; 7. Weak-hook dispatch triggering guest memory callback (hook-call-guest from :weak t hook):
  ;; Weak hooks bypass hook-enter (*hook-depth* = 0, *hook-on-kcpu* = 0); nvn-cb-ensure must establish
  ;; and restore callback depth/kcpu state around hook-call-guest so command-memory growth succeeds.
  (let ((stub-vp (lookup "nvnCommandBufferSetViewport"))
        (ref0 *nvn-refused*)
        (ret (+ +t-obj-base+ #x8300)))
    (nw64 data 0)
    (nw64 (+ data #x38) #x38000)
    (nw64 (+ data #x40) #x400)
    (nvn-cmd-add-command-memory cb mp #x3A000 8)
    (nvn-cmd-add-control-memory cb (+ +t-ctl-mem+ #x2200) #x80)
    (nvn-cmd-begin-recording cb)
    (setf (aref (a64-x cpu) 0) cb
          (aref (a64-x cpu) 1) 0
          (aref (a64-x cpu) 2) 0
          (aref (a64-x cpu) 3) 1280
          (aref (a64-x cpu) 4) 720
          (aref (a64-x cpu) 30) ret
          (a64-pc cpu) stub-vp
          (a64-npc cpu) stub-vp
          (a64-exc cpu) +exc-none+
          os.horizon.nn::*hook-depth* 0
          os.horizon.nn::*hook-on-kcpu* 0)
    (let ((r (os.horizon.kernel:hook-trap-weak sched:*thr-current* cpu stub-vp (ldb (byte 16 5) (nr32 stub-vp)))))
      (t-check "cbmem weak: callback ran and restored hook depth/kcpu"
               (list r
                     (nr64 data)
                     (= *nvn-refused* ref0)
                     os.horizon.nn::*hook-depth*
                     os.horizon.nn::*hook-on-kcpu*)
               '(0 1 t 0 0))))

  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  (nvn-memory-pool-finalize mp)
  (nvn-device-finalize (first base)))
