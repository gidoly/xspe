;;;; exi.lisp - the expansion interface: three channels, their transfers, and the IPL device's RTC, SRAM and UART.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/EXI/EXI_Channel.cpp, EXI.cpp,
;;;; EXI_DeviceIPL.cpp and .h, Sram.cpp and .h. Each channel n has five
;;;; 32-bit registers at 0C006800h + 14h * n:
;;;;
;;;;   00 CSR   EXIINTMASK (0), EXIINT (1), TCINTMASK (2), TCINT (3), CLK
;;;;            (4-6), CS (7-9: one bit a device), EXTINTMASK (10), EXTINT
;;;;            (11), EXT (12: a device in the slot, read only), ROMDIS (13,
;;;;            channel 0); a written status bit set clears it
;;;;   04 MAR, 08 LENGTH  a DMA's memory address and length
;;;;   0C CR    TSTART (0), DMA (1), RW (2-3: 0 read, 1 write, 2 both),
;;;;            TLEN (4-5: 1 to 4 bytes, immediate)
;;;;   10 DATA  the immediate bytes, the first in the high byte
;;;;
;;;; A transfer is done at once: TSTART reads 0, TCINT is set, and the
;;;; channel's line to the PI is any status bit with its mask. The devices:
;;;; channel 0's device 1 is the IPL's ("mask ROM"): a transfer's first 4
;;;; bytes are a command, bit 31 a write and (bits 6-30) an address, and
;;;; the bytes after it go to or come from that address on: the ROM below
;;;; 200000h (not described: no IPL image is loaded, it reads 0, said
;;;; once), the RTC (4 bytes, big-endian) and the SRAM (64 bytes) at
;;;; 800000h and 800004h, the UART at 800400h (what a program prints:
;;;; the console's log: one stream of bytes across transfers, each line said
;;;; at its newline or carriage return, or at 255 bytes). No other device is in a slot or on
;;;; a channel (EXT 0; a transfer to an empty place reads 0): no memory
;;;; cards, no network adapter.
;;;;
;;;; The RTC counts seconds since 2000-01-01 from 0 at power on with the
;;;; machine's time, so a run is the same each time (the console's would
;;;; be the date). The SRAM is [DOLPHIN]'s template (Sram.cpp sram_dump):
;;;; everything 0 but its flags (#x2C: stereo, the settings done, and bit
;;;; 5), with its two checksums over the RTC bias to the flags.

(in-package :sys.gc)

(declaim (type (simple-array (unsigned-byte 32) (15)) *exi-regs*)
         (type (simple-array (unsigned-byte 8) (64)) *sram*)
         (type (simple-array (unsigned-byte 8) (#x20000)) *memcard-data*)
         (type (simple-array (unsigned-byte 8) (2)) *memcard-attached* *memcard-status* *memcard-got* *memcard-cmd-op*)
         (type (simple-array (unsigned-byte 32) (2)) *memcard-addr* *memcard-cursor*)
         (type u32 *ipl-command* *ipl-cursor* *uart-bytes* *ipl-said* *rtc-base*
               *ad16-cmd* *ad16-cursor* *ad16-data*)
         (type u8 *ipl-got* *ad16-got*))
(defparameter *exi-regs* (make-array 15 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sram* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *memcard-data* (make-array #x20000 :element-type '(unsigned-byte 8) :initial-element #xFF))
(defparameter *memcard-attached* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *memcard-status* (make-array 2 :element-type '(unsigned-byte 8) :initial-element #x41))
(defparameter *memcard-got* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *memcard-cmd-op* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *memcard-addr* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *memcard-cursor* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipl-command* 0)         ; the command being received
(defparameter *ipl-got* 0)             ; its bytes received, 0 to 4
(defparameter *ipl-cursor* 0)          ; the bytes moved since
(defparameter *uart-bytes* 0)          ; bytes the program printed through the UART
(defparameter *ipl-said* 0)
(defparameter *rtc-base* 0)            ; RTC base offset added to (floor *now* +cpu-hz+)
(defparameter *ad16-cmd* 0)
(defparameter *ad16-got* 0)
(defparameter *ad16-cursor* 0)
(defparameter *ad16-data* 0)

;; the UART's line being written (in staging memory, 256 bytes), then said
(declaim (type u32 *uart-ea* *uart-len*) (type u8 *uart-cr*))
(defparameter *uart-ea* 0)
(defparameter *uart-len* 0)
(defparameter *uart-cr* 0)              ; 1: the last byte was a carriage return

(defmacro exi-reg (ch r) `(aref *exi-regs* (+ (* 5 ,ch) ,r)))

(defun sram-reset ()
  "[DOLPHIN]'s template: flags #x2C at 19, the checksum (#x2C) and its inverse (#xFFD0) at 0 and 2"
  (dotimes (i 64) (setf (aref *sram* i) 0))
  (setf (aref *sram* 19) #x2C)
  (let ((sum 0) (inv 0))
    (declare (type u32 sum inv))
    ;; 16-bit big-endian words from the RTC bias (12) to the flags (19)
    (dotimes (k 4)
      (let ((w (logior (ash (aref *sram* (+ 12 (* 2 k))) 8) (aref *sram* (+ 13 (* 2 k))))))
        (setq sum (wrap 16 (+ sum w)) inv (wrap 16 (+ inv (logxor w #xFFFF))))))
    (setf (aref *sram* 0) (ash sum -8) (aref *sram* 1) (logand sum #xFF)
          (aref *sram* 2) (ash inv -8) (aref *sram* 3) (logand inv #xFF)))
  nil)

(defun exi-card-reset (ch)
  "reset command parser state for memory card slot CH (0=A, 1=B)"
  (declare (type u8 ch))
  (setf (aref *memcard-got* ch) 0
        (aref *memcard-cmd-op* ch) 0
        (aref *memcard-addr* ch) 0
        (aref *memcard-cursor* ch) 0)
  nil)

(defun exi-card-attach (ch)
  "attach a 64 KiB memory card stub to EXI slot CH (0=A, 1=B) and assert EXTINT"
  (declare (type u8 ch))
  (when (< ch 2)
    (setf (aref *memcard-attached* ch) 1
          (aref *memcard-status* ch) #x41)
    (exi-card-reset ch)
    (setf (exi-reg ch 0) (logior (exi-reg ch 0) #x800))
    (exi-update-interrupts))
  nil)

(defun exi-card-detach (ch)
  "detach memory card from EXI slot CH (0=A, 1=B) and assert EXTINT"
  (declare (type u8 ch))
  (when (< ch 2)
    (setf (aref *memcard-attached* ch) 0)
    (exi-card-reset ch)
    (setf (exi-reg ch 0) (logior (exi-reg ch 0) #x800))
    (exi-update-interrupts))
  nil)

(defun exi-reset ()
  (dotimes (i 15) (setf (aref *exi-regs* i) 0))
  (dotimes (ch 2)
    (setf (aref *memcard-attached* ch) 0
          (aref *memcard-status* ch) #x41)
    (exi-card-reset ch))
  (dotimes (i #x20000) (setf (aref *memcard-data* i) #xFF))
  (setq *ipl-command* 0 *ipl-got* 0 *ipl-cursor* 0 *uart-len* 0 *uart-cr* 0 *ipl-said* 0
        *rtc-base* 0 *ad16-cmd* 0 *ad16-got* 0 *ad16-cursor* 0 *ad16-data* 0)
  (when (= *uart-ea* 0) (setq *uart-ea* (stage-alloc 256)))
  (sram-reset)
  nil)

(defun rtc-now ()
  "seconds since 2000-01-01: *rtc-base* plus the machine's elapsed seconds"
  (wrap 32 (+ *rtc-base* (floor *now* +cpu-hz+))))

(defun uart-say ()
  "the UART's line so far, said, empty or not"
  (host-write-string "exi uart: ")
  (host-write-bytes *uart-ea* *uart-len*)
  (host-newline)
  (setq *uart-len* 0)
  nil)

(defun uart-byte (b)
  "a byte to the UART: a carriage return, a newline, or the two together end a line, an empty one
   too; a line full at 255 bytes is said and the byte starts the next"
  (declare (type u8 b))
  (setq *uart-bytes* (+ *uart-bytes* 1))
  (cond ((= b 13) (uart-say) (setq *uart-cr* 1))
        ((= b 10) (if (= *uart-cr* 1) (setq *uart-cr* 0) (uart-say)))
        (t (setq *uart-cr* 0)
           (when (/= b 0)
             (when (>= *uart-len* 255) (uart-say))
             (mem-write 8 (+ *uart-ea* *uart-len*) b)
             (setq *uart-len* (+ *uart-len* 1)))))
  nil)

(defun ipl-byte (in)
  "one byte through the IPL device: the command's while it comes, then data -> the byte it gives"
  (declare (type u8 in))
  (if (< *ipl-got* 4)
      (progn (setq *ipl-command* (wrap 32 (logior (ash *ipl-command* 8) in)) *ipl-got* (+ *ipl-got* 1)) #xFF)
      (let* ((write (logbitp 31 *ipl-command*)) (addr (logand (ash *ipl-command* -6) #x1FFFFFF))
             (at (+ addr *ipl-cursor*)))
        (declare (type u32 addr at))
        (setq *ipl-cursor* (+ *ipl-cursor* 1))
        (cond ((< addr #x200000)
               (when (and (not write)
                          (not (logbitp 13 (exi-reg 0 0)))
                          (= (logand *ipl-said* 1) 0))
                 (setq *ipl-said* (logior *ipl-said* 1))
                 (say 1 "exi: the IPL ROM is not loaded (no image is described): its bytes from "
                      (hex addr 6) " read 0"))
               0)
              ((and (>= addr #x800000) (< addr #x800044))
               (let ((i (mod (- at #x800000) #x44)))
                 (declare (type u32 i))
                 (if (< i 4)
                     (if write
                         (let* ((shift (* 8 (- 3 i)))
                                (cur (rtc-now))
                                (next (wrap 32 (logior (logandc2 cur (ash #xFF shift)) (ash in shift)))))
                           (declare (type u32 shift cur next))
                           (setq *rtc-base* (wrap 32 (- next (floor *now* +cpu-hz+))))
                           0)
                         (ldb (byte 8 (* 8 (- 3 i))) (rtc-now)))
                     (if write
                         (progn (setf (aref *sram* (- i 4)) in) 0)
                         (aref *sram* (- i 4))))))
              ((and (>= addr #x800400) (< addr #x800450))
               (when (and write (= addr #x800400)) (uart-byte in))
               0)
              (t (when (= (logand *ipl-said* 2) 0)
                   (setq *ipl-said* (logior *ipl-said* 2))
                   (say 1 "exi: the IPL device's address " (hex addr 7) " is not described: it reads 0"))
                 0)))))

(defun exi-update-interrupts ()
  (let ((on 0))
    (declare (type u8 on))
    (dotimes (ch 3)
      (let ((s (exi-reg ch 0)))
        (when (or (and (logbitp 1 s) (logbitp 0 s)) (and (logbitp 3 s) (logbitp 2 s))
                  (and (logbitp 11 s) (logbitp 10 s)))
          (setq on 1))))
    (pi-set +int-exi+ on))
  nil)

(defun memcard-byte (ch in)
  "one byte through memory card slot CH (0=A, 1=B); UNVERIFIED exact hardware timing/ECC"
  (declare (type u8 ch in))
  (let ((base (if (= ch 0) 0 #x10000))
        (got (aref *memcard-got* ch))
        (op (aref *memcard-cmd-op* ch)))
    (declare (type u32 base) (type u8 got op))
    (cond
      ((= got 0)
       (setf (aref *memcard-cmd-op* ch) in
             (aref *memcard-got* ch) 1
             (aref *memcard-addr* ch) 0
             (aref *memcard-cursor* ch) 0)
       (cond
         ((= in #x89)
          (setf (aref *memcard-status* ch) #x41))
         ((= in #xF4)
          (dotimes (i #x10000) (setf (aref *memcard-data* (+ base i)) #xFF))
          (setf (aref *memcard-status* ch) #x41)))
       #xFF)
      ((= op #x00)
       (if (< got 2)
           (progn (setf (aref *memcard-got* ch) (+ got 1)) #xFF)
           (let ((c (aref *memcard-cursor* ch)))
             (declare (type u32 c))
             (setf (aref *memcard-cursor* ch) (+ c 1))
             (if (= c 3) #x04 0))))
      ((= op #x83) (aref *memcard-status* ch))
      ((= op #x89) (aref *memcard-status* ch))
      ((= op #x52)
       (if (< got 5)
           (let ((a (aref *memcard-addr* ch)))
             (declare (type u32 a))
             (setf (aref *memcard-addr* ch)
                   (logand (case got
                             (1 (logior a (ash in 17)))
                             (2 (logior a (ash in 9)))
                             (3 (logior a (ash (logand in 3) 7)))
                             (t (logior a (logand in #x7F))))
                           #xFFFF)
                   (aref *memcard-got* ch) (+ got 1))
             #xFF)
           (let* ((c (aref *memcard-cursor* ch))
                  (idx (+ base (logand (+ (aref *memcard-addr* ch) c) #xFFFF))))
             (declare (type u32 c idx))
             (setf (aref *memcard-cursor* ch) (+ c 1))
             (aref *memcard-data* idx))))
      ((= op #xF2)
       (if (< got 5)
           (let ((a (aref *memcard-addr* ch)))
             (declare (type u32 a))
             (setf (aref *memcard-addr* ch)
                   (logand (case got
                             (1 (logior a (ash in 17)))
                             (2 (logior a (ash in 9)))
                             (3 (logior a (ash (logand in 3) 7)))
                             (t (logior a (logand in #x7F))))
                           #xFFFF)
                   (aref *memcard-got* ch) (+ got 1))
             #xFF)
           (let* ((c (aref *memcard-cursor* ch))
                  (idx (+ base (logand (+ (aref *memcard-addr* ch) c) #xFFFF))))
             (declare (type u32 c idx))
             (setf (aref *memcard-data* idx) (logand (aref *memcard-data* idx) in)
                   (aref *memcard-cursor* ch) (+ c 1))
             0)))
      ((= op #xF1)
       (if (< got 3)
           (let ((a (aref *memcard-addr* ch)))
             (declare (type u32 a))
             (setq a (logand (logior (ash a 8) in) #xFFFF))
             (setf (aref *memcard-addr* ch) a
                   (aref *memcard-got* ch) (+ got 1))
             (when (= got 2)
               (let ((blk (logand (ash a 13) #xE000)))
                 (declare (type u32 blk))
                 (dotimes (i #x2000)
                   (setf (aref *memcard-data* (+ base blk i)) #xFF))))
             #xFF)
           0))
      (t 0))))

(defun ad16-byte (in)
  "one byte through EXI2 device 0 (AD16 scratchpad/ID stub)"
  (declare (type u8 in))
  (if (< *ad16-got* 4)
      (progn
        (setq *ad16-cmd* (wrap 32 (logior (ash *ad16-cmd* 8) in))
              *ad16-got* (+ *ad16-got* 1))
        #xFF)
      (let ((c *ad16-cursor*)
            (hi (ldb (byte 8 24) *ad16-cmd*)))
        (declare (type u32 c) (type u8 hi))
        (setq *ad16-cursor* (+ c 1))
        (cond
          ((= *ad16-cmd* 0)
           (ldb (byte 8 (* 8 (- 3 (logand c 3)))) #x04120000))
          ((= hi #xA0)
           (when (< c 4)
             (let ((shift (* 8 (- 3 c))))
               (declare (type u32 shift))
               (setq *ad16-data* (wrap 32 (logior (logandc2 *ad16-data* (ash #xFF shift)) (ash in shift))))))
           0)
          ((= hi #xA2)
           (ldb (byte 8 (* 8 (- 3 (logand c 3)))) *ad16-data*))
          (t 0)))))

(defun exi-device-byte (ch in)
  "a byte through channel CH's selected device"
  (declare (type u8 ch in))
  (cond
    ((and (= ch 0) (logbitp 8 (exi-reg 0 0))) (ipl-byte in))
    ((and (< ch 2) (logbitp 7 (exi-reg ch 0)) (= (aref *memcard-attached* ch) 1))
     (memcard-byte ch in))
    ((and (= ch 2) (logbitp 7 (exi-reg 2 0))) (ad16-byte in))
    (t 0)))

(defun exi-ram-span-ok (addr len)
  "true when [ADDR, ADDR + LEN) fits inside MEM1 (or MEM2 on Wii) without u32 wraparound"
  (declare (type u32 addr len))
  (let ((end (+ (the u64 addr) (the u64 len))))
    (declare (type u64 end))
    (or (<= end +mem1-size+)
        (and (= +gc-wii+ 1)
             (>= addr +mem2-base+)
             (<= end (+ +mem2-base+ +mem2-size+))))))

(defun exi-transfer (ch)
  "the transfer channel CH's CR asks for, done at once"
  (declare (type u8 ch))
  (let* ((cr (exi-reg ch 3)) (rw (logand (ash cr -2) 3)))
    (declare (type u32 cr rw))
    (if (logbitp 1 cr)
        ;; DMA: LENGTH bytes between memory at MAR and the device
        (let ((mar (logand (exi-reg ch 1) (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0)))
              (len (logand (exi-reg ch 2) #x03FFFFE0)))
          (declare (type u32 mar len))
          ;; UNVERIFIED exact hardware DMA behavior on out-of-range EXI_MAR / EXI_LENGTH
          (cond ((and (> len 0) (not (exi-ram-span-ok mar len)))
                 (when (= (logand *ipl-said* 4) 0)
                   (setq *ipl-said* (logior *ipl-said* 4))
                   (say 1 "exi: DMA (" (udec len) " bytes at " (hex mar 8)
                        ") outside valid RAM range: skipped")))
                ((= rw 0)
                 (dotimes (i len)
                   (gc-write8 (+ mar i) (exi-device-byte ch 0))))
                ((= rw 1)
                 (dotimes (i len)
                   (exi-device-byte ch (gc-read8 (+ mar i)))))
                (t
                 (io-unknown +dev-exi+ (+ (* ch #x14) #xC) 32 1 cr))))
        ;; immediate: TLEN + 1 bytes of DATA, the first in the high byte
        (let ((n (+ 1 (logand (ash cr -4) 3))) (data (exi-reg ch 4)) (out 0))
          (declare (type u32 n data out))
          (dotimes (i n)
            (let ((b (exi-device-byte ch (if (= rw 0) 0 (ldb (byte 8 (- 24 (* 8 i))) data)))))
              (setq out (logior out (ash b (- 24 (* 8 i)))))))
          (when (or (= rw 0) (= rw 2)) (setf (exi-reg ch 4) out))))
    (setf (exi-reg ch 3) (logandc2 cr 1)
          (exi-reg ch 0) (logior (exi-reg ch 0) 8))
    (exi-update-interrupts))
  nil)

(defun exi-read32 (off)
  (declare (type u32 off))
  (let ((ch (floor off #x14)) (r (floor (mod off #x14) 4)))
    (declare (type u32 ch r))
    (if (and (< ch 3) (= (mod off 4) 0))
        (if (= r 0)
            (if (and (< ch 2) (= (aref *memcard-attached* ch) 1))
                (logior (exi-reg ch 0) #x1000)
                (logandc2 (exi-reg ch 0) #x1000))
            (exi-reg ch r))
        (progn (io-unknown +dev-exi+ off 32 0 0) 0))))

(defun exi-write32 (off v)
  (declare (type u32 off v))
  (let ((ch (floor off #x14)) (r (floor (mod off #x14) 4)))
    (declare (type u32 ch r))
    (cond ((or (>= ch 3) (/= (mod off 4) 0)) (io-unknown +dev-exi+ off 32 1 v))
          ((= r 0)
           (let* ((old (exi-reg ch 0))
                  ;; the masks, CLK, CS and (channel 0) ROMDIS as written; a status bit written 1 cleared
                  (keep (logior #x5 (ash 7 4) (ash 7 7) (if (< ch 2) #x400 0) (if (= ch 0) #x2000 0)))
                  (status (logandc2 (logand old (logior #x2 #x8 #x800)) (logand v (logior #x2 #x8 #x800)))))
             (declare (type u32 old keep status))
             ;; a device deselected: its command ends ([DOLPHIN] CEXIIPL::SetCS); the UART's line goes on,
             ;; its bytes one stream across transfers
             (when (and (= ch 0) (logbitp 8 old) (not (logbitp 8 v)))
               (setq *ipl-got* 0 *ipl-cursor* 0 *ipl-command* 0))
             (when (and (< ch 2) (logbitp 7 old) (not (logbitp 7 v)))
               (exi-card-reset ch))
             (when (and (= ch 2) (logbitp 7 old) (not (logbitp 7 v)))
               (setq *ad16-got* 0 *ad16-cursor* 0 *ad16-cmd* 0))
             (setf (exi-reg ch 0) (logior (logand v keep) status))
             (exi-update-interrupts)))
          ((= r 3)
           (setf (exi-reg ch 3) v)
           (when (logbitp 0 v) (exi-transfer ch)))
          (t (setf (exi-reg ch r) v))))
  nil)
