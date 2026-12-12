;;;; low.lisp - the Wii machine as a program, evaluated and lowered to C: a Broadway DOL boots, runs code in MEM2, uses Hollywood IPC with IRQs, and renders an XFB in MEM2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *wii-asm-sizes* nil "((name . words) ...)"))
(defmacro def-wii-words (name program org)
  (let ((w (ppu-assemble program org)))
    (push (cons name (length w)) *wii-asm-sizes*)
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length w))) ,name))
       (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

;; A small helper routine placed in MEM2 (90010000h, executed via IBAT4): returns r3 * 3 + 7
(def-wii-words *mem2-fn*
   ((add 4 3 3)
    (add 3 4 3)
    (addi 3 3 7)
    (blr))
   #x90010000)

;; Main Broadway DOL code in MEM1 (80003000h):
;; - Reads PVR (SPR 287) -> stores at MEM2 90200000h (phys 10200000h)
;; - Calls *MEM2-FN* at 90010000h with r3 = 10 -> stores 37 (0x25) at 90200004h
;; - Enables Hollywood IPC IRQ (HW_PPCIRQMASK bit 30, PI mask +INT-ACR+ | +INT-VI+, MSR[EE])
;; - Opens "/dev/es" over Hollywood IPC at CD000000h, runs ES_GETDEVICEID, closes fd;
;;   stores device ID at 90200008h and IPC IRQ count (from 500h handler) at 9020000Ch
;; - Draws 4 colour bars into an XFB in MEM2 (D0100000h -> phys 10100000h) and programmes VI to scan it out
(def-wii-words *wii-main*
   (;; results buffer in MEM2 (cached via DBAT4)
    (lis 31 #x9020)
    ;; 1. PVR (Broadway = 00087102h)
    (mfspr 3 287)
    (stw 3 0 31)
    ;; 2. Call function in MEM2 via IBAT4: f(10) = 37
    (li 3 10)
    (lis 4 #x9001)
    (mtctr 4)
    (bctrl)
    (stw 3 4 31)
    ;; 3. Set up PI (VI + ACR/Hollywood) and Hollywood IPC IRQ, enable MSR[EE]
    (lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 #x4100) (stw 4 4 3)                               ; PI INTMR: +INT-ACR+ | +INT-VI+
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)                           ; HW_PPCIRQMASK: bit 30 (IPC)
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)                    ; MSR[EE] = 1
    ;; Write "/dev/es\0" to MEM2 uncached D0002000h (phys 10002000h)
    (lis 5 #xD000) (ori 5 5 #x2000)
    (lis 6 #x2F64) (ori 6 6 #x6576) (stw 6 0 5)             ; "/dev"
    (lis 6 #x2F65) (ori 6 6 #x7300) (stw 6 4 5)             ; "/es\0"
    ;; IOS_OPEN "/dev/es" at phys 10002100h (D0002100h)
    (lis 5 #xD000) (ori 5 5 #x2100)
    (li 6 1) (stw 6 0 5)                                    ; cmd = IOS_OPEN
    (li 6 -1) (stw 6 4 5)                                   ; result sentinel
    (li 6 0) (stw 6 8 5)
    (lis 6 #x1000) (ori 6 6 #x2000) (stw 6 12 5)            ; arg0 = phys "/dev/es"
    (li 6 0) (stw 6 16 5)
    (lis 6 #x1000) (ori 6 6 #x2100) (stw 6 0 3)             ; HW_IPC_PPCMSG
    (li 6 #x11) (stw 6 4 3)                                 ; HW_IPC_PPCCTRL: X1 | IY1
    (lwz 10 4 5)                                            ; r10 = fd
    ;; IOS_IOCTLV ES_GETDEVICEID (#x07): vec at 10002180h, out buf at 10002200h
    (lis 7 #xD000) (ori 7 7 #x2180)
    (lis 6 #x1000) (ori 6 6 #x2200) (stw 6 0 7)             ; vec[0].ptr
    (li 6 4) (stw 6 4 7)                                    ; vec[0].len
    (li 6 7) (stw 6 0 5)                                    ; cmd = IOS_IOCTLV
    (li 6 -1) (stw 6 4 5)
    (stw 10 8 5)                                            ; fd
    (li 6 #x07) (stw 6 12 5)                                ; ES_GETDEVICEID
    (li 6 0) (stw 6 16 5)                                   ; in_cnt
    (li 6 1) (stw 6 20 5)                                   ; out_cnt
    (lis 6 #x1000) (ori 6 6 #x2180) (stw 6 24 5)            ; vec phys
    (lis 6 #x1000) (ori 6 6 #x2100) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    (lis 8 #xD000) (ori 8 8 #x2200)
    (lwz 9 0 8)                                             ; device ID
    (stw 9 8 31)                                            ; store at 90200008h
    ;; IOS_CLOSE
    (li 6 2) (stw 6 0 5)
    (stw 10 8 5)
    (lis 6 #x1000) (ori 6 6 #x2100) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    ;; Read IPC IRQ count written by external handler at 80000108h -> store at 9020000Ch
    (lis 8 #x8000)
    (lwz 9 #x108 8)
    (stw 9 12 31)
    ;; 4. Configure VI: 64x96 interlaced, XFB in MEM2 at phys 10100000h (10100000h >> 5 = 00808000h)
    (lis 3 #xCC00) (ori 3 3 #x2000)
    (li 4 #x306) (sth 4 0 3)                                ; VTR: ACV 48, EQU 6
    (li 4 40) (stw 4 4 3)                                   ; HTR0: HLW 40
    (lis 4 2) (ori 4 4 2) (stw 4 #xC 3)                     ; VTO: PSB 2, PRB 2
    (lis 4 3) (ori 4 4 2) (stw 4 #x10 3)                    ; VTE: PSB 3, PRB 2
    (lis 4 #x1080) (ori 4 4 #x8000) (stw 4 #x1C 3)          ; TFBL: POFF (bit 28) | (10100000h >> 5)
    (li 4 #x0408) (sth 4 #x48 3)                            ; WPL 4, STD 8
    (lis 4 #x0080) (ori 4 4 #x8004) (stw 4 #x24 3)          ; BFBL: (10100000h + 128) >> 5
    (li 4 1) (sth 4 #x6C 3)                                 ; 54 MHz
    (lis 4 #x1001) (ori 4 4 1) (stw 4 #x30 3)               ; DI0: mask, VCT 1, HCT 1
    (li 4 0) (stw 4 #x34 3) (stw 4 #x38 3) (stw 4 #x3C 3)
    ;; Fill 4 colour bars in MEM2 XFB at D0100000h (96 lines x 32 words)
    (lis 5 #xD010)
    (li 6 96)
    line
    (lis 7 #xEB80) (ori 7 7 #xEB80) (li 8 8) (mtctr 8)
    w1 (stw 7 0 5) (addi 5 5 4) (bdnz w1)
    (lis 7 #x515A) (ori 7 7 #x51F0) (li 8 8) (mtctr 8)
    w2 (stw 7 0 5) (addi 5 5 4) (bdnz w2)
    (lis 7 #x9136) (ori 7 7 #x9122) (li 8 8) (mtctr 8)
    w3 (stw 7 0 5) (addi 5 5 4) (bdnz w3)
    (lis 7 #x29F0) (ori 7 7 #x296E) (li 8 8) (mtctr 8)
    w4 (stw 7 0 5) (addi 5 5 4) (bdnz w4)
    (addic. 6 6 -1) (bne line)
    spin (b spin))
   #x80004000)

;; External interrupt handler (real mode, 500h): handles both VI (+INT-VI+) and Hollywood IPC (+INT-ACR+)
(def-wii-words *wii-ext-handler*
   ((mtspr 272 3) (mtspr 273 4) (mtspr 274 5) (mfcr 3) (mtspr 275 3)
    ;; Read PI INTSR (0C003000h)
    (lis 3 #x0C00) (ori 3 3 #x3000)
    (lwz 5 0 3)
    ;; Check +INT-ACR+ (0x4000)
    (andi. 4 5 #x4000)
    (beq check-vi)
    (lwz 4 #x108 0) (addi 4 4 1) (stw 4 #x108 0)
    (lis 3 #x0D00)
    (li 4 #x16) (stw 4 4 3)                                 ; clear Y1/Y2, keep IY1
    (lis 4 #x4000) (stw 4 #x30 3)                           ; W1C HW_PPCIRQFLAG bit 30
    check-vi
    (andi. 4 5 #x100)
    (beq done)
    (lwz 4 #x100 0) (addi 4 4 1) (stw 4 #x100 0)
    (lis 3 #x0C00) (ori 3 3 #x2030) (li 4 #x1001) (sth 4 0 3)
    done
    (mfspr 3 275) (mtcrf #xFF 3)
    (mfspr 3 272) (mfspr 4 273) (mfspr 5 274) (rfi))
   #x500)

(defmacro put-wii-section (d k off addr words)
  (let ((n (cdr (assoc words *wii-asm-sizes*))))
    `(progn
       (mem-write 32 (+ ,d (* 4 ,k)) ,off)
       (mem-write 32 (+ ,d #x48 (* 4 ,k)) ,addr)
       (mem-write 32 (+ ,d #x90 (* 4 ,k)) ,(* 4 n))
       (dotimes (i ,n) (mem-write 32 (+ ,d ,off (* 4 i)) (aref ,words i))))))

(define-entry main "main" ()
  (setq *fmt-verbose* 1)
  (gc-reset)
  (let ((d (stage-alloc #x1000)))
    (dotimes (i 64) (mem-write 32 (+ d (* 4 i)) 0))
    (put-wii-section d 0 #x100 #x80004000 *wii-main*)
    (put-wii-section d 1 #x800 #x80000500 *wii-ext-handler*)
    (put-wii-section d 2 #xA00 #x90010000 *mem2-fn*)
    (mem-write 32 (+ d #xE0) #x80004000)
    (setq *dol-ea* d)
    (host-write-string "parse ")
    (host-write-dec (dol-parse #x1000))
    (host-newline))
  (dol-boot)
  (setq *frame-limit* 4 *hash-every* 2)
  (loop while (= *gc-stop* 0) do (gc-run))
  (say 0 "stop " (udec *gc-stop*) ", fields " (udec *frames*)
       ", pvr " (hex (mem-read 32 #x10200000) 8)
       ", mem2fn " (udec (mem-read 32 #x10200004))
       ", devid " (hex (mem-read 32 #x10200008) 8)
       ", ipc irqs " (udec (mem-read 32 #x1020000C))
       ", vi irqs " (udec (mem-read 32 #x100)))
  (say 0 "pixels " (hex (xfb-pixel 8 10) 8) " " (hex (xfb-pixel 24 11) 8) " " (hex (xfb-pixel 40 50) 8) " "
       (hex (xfb-pixel 56 95) 8))
  (say 0 "unknown accesses " (udec *io-unknown-count*) ", unmapped " (udec *gc-unmapped*)))
