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
;;;; at its newline or carriage return, or at 255 bytes). Channels 0 and 1's
;;;; device 0 (CS bit 7) are memory card Slots A and B (memcard.lisp; with
;;;; --cards EXT reads 1 and insertion/removal latches EXTINT). An empty slot
;;;; has EXT 0 and pulls MISO high (FFh); no network adapter is described.
;;;;
;;;; The RTC counts seconds since 2000-01-01 from 0 at power on with the
;;;; machine's time, so a run is the same each time (the console's would
;;;; be the date). The SRAM is [DOLPHIN]'s template (Sram.cpp sram_dump):
;;;; everything 0 but its flags (#x2C: stereo, the settings done, and bit
;;;; 5), with its two checksums over the RTC bias to the flags.

(in-package :sys.gc)

(declaim (type (simple-array (unsigned-byte 32) (15)) *exi-regs*)
         (type (simple-array (unsigned-byte 8) (64)) *sram*)
         (type u32 *ipl-command* *ipl-cursor* *uart-bytes* *ipl-said*) (type u8 *ipl-got*))
(defparameter *exi-regs* (make-array 15 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sram* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ipl-command* 0)         ; the command being received
(defparameter *ipl-got* 0)             ; its bytes received, 0 to 4
(defparameter *ipl-cursor* 0)          ; the bytes moved since
(defparameter *uart-bytes* 0)          ; bytes the program printed through the UART
(defparameter *ipl-said* 0)

;; the UART's line being written (in staging memory, 256 bytes), then said
(declaim (type u32 *uart-ea* *uart-len*) (type u8 *uart-cr*))
(defparameter *uart-ea* 0)
(defparameter *uart-len* 0)
(defparameter *uart-cr* 0)              ; 1: the last byte was a carriage return

(defmacro exi-reg (ch r) `(aref *exi-regs* (+ (* 5 ,ch) ,r)))

;; (no offset wraps: an offset with no register is counted)
(defdevice exi :size #x100000000 :aligned t :order :be :lanes t
  :rest (progn (io-unknown +dev-exi+ off 32 0 0) 0)
  :rest-write ((io-unknown +dev-exi+ off 32 1 v)))
;; the masks, CLK and CS as written, a status bit written 1 cleared; EXT (bit 12) reads 1 when a card is in slot A or B
(defdevreg exi csr (#x00 :count 3 :stride #x14) :place (exi-reg i 0)
  :read (if (and (< i 2) (= (mc-present-p (wrap 8 i)) 1))
            (logior (exi-reg i 0) #x1000)
            (logandc2 (exi-reg i 0) #x1000))
  :fields ((exiintmsk 0) (exiint 1 1 :w1c) (tcintmsk 2) (tcint 3 1 :w1c) (clk 4 3) (cs 7 3) (extintmsk 10) (extint 11 1 :w1c)
           (romdis 13))
  ;; a device deselected: its command ends ([DOLPHIN] CEXIIPL::SetCS, CEXIMemoryCard::SetCS); the UART's line goes on,
  ;; its bytes one stream across transfers. Channel 2 has no slot's mask, and ROMDIS is channel 0's alone.
  :write ((when (and (= i 0) (logbitp 8 old) (not (logbitp 8 v)))
            (setq *ipl-got* 0 *ipl-cursor* 0 *ipl-command* 0))
          (when (and (< i 2) (/= (logand old #x80) (logand v #x80)))
            (mc-set-cs (wrap 8 i) (if (logbitp 7 v) 1 0)))
          (setf (exi-reg i 0) (logandc2 (exi-reg i 0) (case i (0 0) (1 #x2000) (t #x2400))))
          (exi-update-interrupts)))
(defdevreg exi mar    (#x04 :count 3 :stride #x14) :place (exi-reg i 1))
(defdevreg exi length (#x08 :count 3 :stride #x14) :place (exi-reg i 2))
(defdevreg exi cr     (#x0C :count 3 :stride #x14) :place (exi-reg i 3)
  :write ((when (logbitp 0 written) (exi-transfer (wrap 8 i)))))
(defdevreg exi data   (#x10 :count 3 :stride #x14) :place (exi-reg i 4))
(define-device-access exi :read exi-read32 :write exi-write-masked :parts (exi-part-read exi-part-write))
(defun exi-write32 (off v) (declare (type u32 off v)) (exi-write-masked off v #xFFFFFFFF))

(declaim (type u8 *gc-sram-language*))
(defparameter *gc-sram-language* 0)    ; GameCube SRAM language byte (0=EN..5=NL)
(define-run-variables *gc-sram-language*)

(defun sram-reset ()
  "[DOLPHIN]'s template: language at 18, flags #x2C at 19, the checksum and its inverse at 0 and 2"
  (dotimes (i 64) (setf (aref *sram* i) 0))
  (setf (aref *sram* 18) *gc-sram-language*
        (aref *sram* 19) #x2C)
  (let ((sum 0) (inv 0))
    (declare (type u32 sum inv))
    ;; 16-bit big-endian words from the RTC bias (12) to the flags (19)
    (dotimes (k 4)
      (let ((w (logior (ash (aref *sram* (+ 12 (* 2 k))) 8) (aref *sram* (+ 13 (* 2 k))))))
        (setq sum (wrap 16 (+ sum w)) inv (wrap 16 (+ inv (logxor w #xFFFF))))))
    (setf (aref *sram* 0) (ash sum -8) (aref *sram* 1) (logand sum #xFF)
          (aref *sram* 2) (ash inv -8) (aref *sram* 3) (logand inv #xFF)
          ;; valid flash_id_checksum (~sum(flash_id[0..11]) & FFh) for empty 12-byte flash IDs
          (aref *sram* 58) #xFF (aref *sram* 59) #xFF))
  nil)

(defun exi-reset ()
  (dotimes (i 15) (setf (aref *exi-regs* i) 0))
  (setq *ipl-command* 0 *ipl-got* 0 *ipl-cursor* 0 *uart-len* 0 *uart-cr* 0 *ipl-said* 0)
  (when (= *uart-ea* 0) (setq *uart-ea* (stage-alloc 256)))
  (sram-reset)
  nil)

;; the date, as the other consoles here have it (src/sys/nds/rtc.lisp, src/sys/gba/gpio.lisp)
(declaim (type u8 *gc-deterministic*))
(defparameter *gc-deterministic* 1)     ; 1: a fixed date and the machine's time (--deterministic, and the tests)

(defun utc-now ()
  "the seconds since 1970-01-01 00:00:00 UTC: the host's, or with --deterministic 2026-01-01 and the machine's time"
  (if (= *gc-deterministic* 1)
      (+ +unix-deterministic-epoch+ (floor *now* +cpu-hz+))
      (host-unix-time)))

(defun rtc-now ()
  "the clock chip's count: the seconds since 2000-01-01 (host local time, or UTC with --deterministic)"
  (let ((u (utc-now)))
    (declare (type u64 u))
    (wrap 32 (- (if (= *gc-deterministic* 1) u (wrap 64 (local-seconds (sext 64 u)))) 946684800))))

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
               (when (and (not write) (= (logand *ipl-said* 1) 0))
                 (setq *ipl-said* (logior *ipl-said* 1))
                 (say 1 "exi: the IPL ROM is not loaded (no image is described): its bytes from "
                      (hex addr 6) " read 0"))
               0)
              ((and (>= addr #x800000) (< addr #x800044))
               (let ((i (mod (- at #x800000) #x44)))
                 (declare (type u32 i))
                 (if (< i 4)
                     (if write 0 (ldb (byte 8 (* 8 (- 3 i))) (rtc-now)))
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

(defun exi-raise-exiint (ch)
  "latch EXIINT (bit 1) on channel CH and update PI +int-exi+"
  (declare (type u8 ch))
  (setf (exi-reg ch 0) (logior (exi-reg ch 0) 2))
  (exi-update-interrupts))

(defun exi-raise-extint (ch)
  "latch EXTINT (bit 11) on channel CH (0 or 1) and update PI +int-exi+"
  (declare (type u8 ch))
  (when (< ch 2)
    (setf (exi-reg ch 0) (logior (exi-reg ch 0) #x800))
    (exi-update-interrupts))
  nil)

(defun exi-device-byte (ch in)
  "a byte through channel CH's selected device; an empty slot pulls MISO high (FFh)"
  (declare (type u8 ch in))
  (let ((csr (exi-reg ch 0)))
    (declare (type u32 csr))
    (cond ((and (= ch 0) (logbitp 8 csr)) (ipl-byte in))
          ((and (< ch 2) (logbitp 7 csr) (= (mc-present-p ch) 1)) (mc-byte ch in))
          (t #xFF))))

(defun exi-transfer (ch)
  "the transfer channel CH's CR asks for, done at once"
  (declare (type u8 ch))
  (let* ((cr (exi-reg ch 3)) (rw (logand (ash cr -2) 3)))
    (declare (type u32 cr rw))
    (if (logbitp 1 cr)
        ;; DMA: LENGTH bytes between memory at MAR and the device
        (let ((mar (logand (exi-reg ch 1) (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0)))
              (len (logand (exi-reg ch 2) #x03FFFFE0))
              (mc (and (< ch 2) (logbitp 7 (exi-reg ch 0)) (= (mc-present-p ch) 1))))
          (declare (type u32 mar len))
          (cond ((= rw 0)
                 (if mc
                     (mc-dma-read ch mar len)
                     (dotimes (i len)
                       (gc-write8 (+ mar i) (exi-device-byte ch 0)))))
                ((= rw 1)
                 (if mc
                     (mc-dma-write ch mar len)
                     (dotimes (i len)
                       (exi-device-byte ch (gc-read8 (+ mar i))))))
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

