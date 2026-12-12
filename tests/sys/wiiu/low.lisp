;;;; low.lisp - Wii U machine evaluated and lowered to C: assembled Espresso code runs via
;;;; Cafe OS HLE thunks, pings Starbuck IPC, draws a 64x48 TV framebuffer and flips cleanly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wiiu-intern-ppc (forms)
    (mapcar (lambda (f)
              (if (and (consp f) (symbolp (car f)) (not (keywordp (car f))))
                  (cons (intern (symbol-name (car f)) :isa.ppc) (cdr f))
                  f))
            forms)))

(defmacro def-wiiu-words (name program org)
  (let ((w (ppu-assemble (wiiu-intern-ppc program) org)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length w))) ,name))
       (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

;; Espresso main program loaded at 02000000h:
;;   - Saves LR, sets up results buffer at 10200000h (r31)
;;   - Stores PVR (70010201h) at [r31+0], LT_CHIPREVID (CAFE0021h) at [r31+4]
;;   - Calls Cafe OS HLE thunks via MTCTR/BCTRL:
;;       OSGetCoreId() -> [r31+8] = 1
;;       OSGetCoreCount() -> [r31+12] = 3
;;       OSAllocFromSystem(64*48*4, 64) -> r30 (12000000h), stored at [r31+16]
;;   - Configures Latte D1GRPH 64x48 pitch 64, calls OSScreenSetBufferEx(0, r30),
;;     OSScreenEnableEx(0, 1), OSScreenClearBufferEx(0, 0x112233FF),
;;     OSScreenPutPixelEx for 4 corners (R, G, B, W), OSScreenFlipBuffersEx(0)
;;   - Sends 0x0000BEEF over LT_IPC_PPCMSG1/CTRL1, stores Starbuck reply (CAFEBEEFh) at [r31+20]
;;   - Writes sentinel 600D600Dh at [r31+24], restores LR and returns 0 (hits _Exit thunk!)
(def-wiiu-words *wiiu-prog*
   ((mflr 0)
    (stwu 1 -32 1)
    (stw 0 36 1)
    ;; r31 = 10200000h results buffer
    (lis 31 #x1020)
    ;; [0] PVR
    (mfspr 3 287)
    (stw 3 0 31)
    ;; [4] LT_CHIPREVID at 0D8005A0h
    (lis 4 #x0D80)
    (lwz 3 #x05A0 4)
    (stw 3 4 31)
    ;; [8] OSGetCoreId() at thunk 03F00008h
    (lis 12 #x03F0) (ori 12 12 8) (mtctr 12) (bctrl)
    (stw 3 8 31)
    ;; [12] OSGetCoreCount() at thunk 03F00010h
    (lis 12 #x03F0) (ori 12 12 16) (mtctr 12) (bctrl)
    (stw 3 12 31)
    ;; [16] r30 = OSAllocFromSystem(12288, 64) at thunk 03F00030h (id 6 * 8 = 48)
    (li 3 12288) (li 4 64)
    (lis 12 #x03F0) (ori 12 12 48) (mtctr 12) (bctrl)
    (mr 30 3)
    (stw 30 16 31)
    ;; Configure Latte 64x48 display geometry (0C206120h..0C206138h)
    (lis 5 #x0C20)
    (li 6 64) (stw 6 #x6120 5) (stw 6 #x6134 5)
    (li 6 48) (stw 6 #x6138 5)
    ;; OSScreenSetBufferEx(0, r30) at thunk id 9 (72)
    (li 3 0) (mr 4 30)
    (lis 12 #x03F0) (ori 12 12 72) (mtctr 12) (bctrl)
    ;; OSScreenEnableEx(0, 1) at thunk id 10 (80)
    (li 3 0) (li 4 1)
    (lis 12 #x03F0) (ori 12 12 80) (mtctr 12) (bctrl)
    ;; OSScreenClearBufferEx(0, 0x112233FF) at thunk id 11 (88)
    (li 3 0) (lis 4 #x1122) (ori 4 4 #x33FF)
    (lis 12 #x03F0) (ori 12 12 88) (mtctr 12) (bctrl)
    ;; Four corner pixels via OSScreenPutPixelEx (id 12 -> 96)
    (li 3 0) (li 4 0) (li 5 0) (lis 6 #xFF00) (ori 6 6 #x00FF)
    (lis 12 #x03F0) (ori 12 12 96) (mtctr 12) (bctrl)
    (li 3 0) (li 4 63) (li 5 0) (lis 6 #x00FF) (ori 6 6 #x00FF)
    (lis 12 #x03F0) (ori 12 12 96) (mtctr 12) (bctrl)
    (li 3 0) (li 4 0) (li 5 47) (lis 6 #x0000) (ori 6 6 #xFFFF)
    (lis 12 #x03F0) (ori 12 12 96) (mtctr 12) (bctrl)
    (li 3 0) (li 4 63) (li 5 47) (lis 6 #xFFFF) (ori 6 6 #xFFFF)
    (lis 12 #x03F0) (ori 12 12 96) (mtctr 12) (bctrl)
    ;; OSScreenFlipBuffersEx(0) at thunk id 13 (104)
    (li 3 0)
    (lis 12 #x03F0) (ori 12 12 104) (mtctr 12) (bctrl)
    ;; Starbuck IPC ping on Core 1 (0D800410h..0D800418h)
    (lis 4 #x0D80)
    (li 5 0) (ori 5 5 #xBEEF)
    (stw 5 #x0410 4)
    (li 5 1)
    (stw 5 #x0414 4)
    (lwz 3 #x0418 4)
    (stw 3 20 31)
    ;; Sentinel 600D600Dh at [24]
    (lis 5 #x600D) (ori 5 5 #x600D)
    (stw 5 24 31)
    ;; Epilogue: return 0 -> jumps to LR = _Exit thunk (0F000000h)
    (li 3 0)
    (lwz 0 36 1)
    (addi 1 1 32)
    (mtlr 0)
    (blr))
   #x02000000)

(define-entry main "main" ()
  (wiiu-reset)
  (let ((n (length *wiiu-prog*)))
    (declare (type u32 n))
    (dotimes (i n)
      (wiiu-write32 (+ #x02000000 (* i 4)) (aref *wiiu-prog* i))))
  (setq *wiiu-entry* #x02000000 *frame-limit* 0 *insn-limit* 20000)
  (wiiu-boot)
  (loop while (= *wiiu-stop* 0) do (wiiu-run))
  (let ((sz (wiiu-size))
        (h (wiiu-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "wiiu: stop " (udec *wiiu-stop*) " exit " (udec *exit-code*)
         " frames " (udec *frames*) " cafe " (udec *cafe-calls*))
    (say 0 "size " (udec (ldb (byte 16 0) sz)) "x" (udec (ldb (byte 16 16) sz))
         " hash " (hex h 16))
    (say 0 "pvr " (hex (wiiu-peek32 #x10200000) 8)
         " chip " (hex (wiiu-peek32 #x10200004) 8)
         " core " (udec (wiiu-peek32 #x10200008)) "/" (udec (wiiu-peek32 #x1020000C)))
    (say 0 "fb " (hex (wiiu-peek32 #x10200010) 8)
         " ipc " (hex (wiiu-peek32 #x10200014) 8)
         " sentinel " (hex (wiiu-peek32 #x10200018) 8))
    (say 0 "pixels " (hex (tv-pixel 0 0) 6) " " (hex (tv-pixel 63 0) 6) " "
         (hex (tv-pixel 0 47) 6) " " (hex (tv-pixel 63 47) 6) " "
         (hex (tv-pixel 10 10) 6))
    (say 0 "unmapped " (udec *wiiu-unmapped*)))
  0)
