;;;; pwm_serial.lisp - tests for T210 PWM (7000_A000h, 4 channels),
;;;; UART-A..D (7000_6000h/6040h/6200h/6300h), and SPI1..4 (7000_D400h/D600h/D800h/DA00h)
;;;; (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +pwm+ #x7000A000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun test-pwm ()
  (check "PWM channels 0..3 reset to 0"
         (list (r32 (+ +pwm+ #x00)) (r32 (+ +pwm+ #x10))
               (r32 (+ +pwm+ #x20)) (r32 (+ +pwm+ #x30)))
         '(0 0 0 0))
  (w32 (+ +pwm+ #x00) #x80010010)
  (w32 (+ +pwm+ #x10) #x80020020)
  (w32 (+ +pwm+ #x20) #x80030030)
  (w32 (+ +pwm+ #x30) #x80040040)
  (check "PWM channels 0..3 retain distinct values"
         (list (r32 (+ +pwm+ #x00)) (r32 (+ +pwm+ #x10))
               (r32 (+ +pwm+ #x20)) (r32 (+ +pwm+ #x30)))
         '(#x80010010 #x80020020 #x80030030 #x80040040))
  (soc-write32 (+ +pwm+ #x00) #x0000AA00 #x0000FF00)
  (check "PWM channel 0 byte-masked write preserves other bytes and channels"
         (list (r32 (+ +pwm+ #x00)) (r32 (+ +pwm+ #x10))
               (r32 (+ +pwm+ #x20)) (r32 (+ +pwm+ #x30)))
         '(#x8001AA10 #x80020020 #x80030030 #x80040040))
  (soc-reset)
  (check "PWM channels 0..3 clear on soc-reset"
         (list (r32 (+ +pwm+ #x00)) (r32 (+ +pwm+ #x10))
               (r32 (+ +pwm+ #x20)) (r32 (+ +pwm+ #x30)))
         '(0 0 0 0)))

(defun test-uarts ()
  (let ((bases '(#x70006000 #x70006040 #x70006200 #x70006300))
        (iers  '(#x02 #x01 #x04 #x08))
        (lcrs  '(#x03 #x07 #x0B #x0F))
        (scrs  '(#xA1 #xB2 #xC3 #xD4)))
    (check "UART-A..D LSR reset TX-ready flags"
           (mapcar (lambda (b) (logand (r32 (+ b #x14)) #x260)) bases)
           '(#x260 #x260 #x260 #x260))
    (mapc (lambda (b ier lcr scr)
            (w32 (+ b #x0C) lcr)
            (w32 (+ b #x04) ier)
            (w32 (+ b #x1C) scr))
          bases iers lcrs scrs)
    (check "UART-A..D IER independence"
           (mapcar (lambda (b) (r32 (+ b #x04))) bases)
           iers)
    (check "UART-A..D LCR independence"
           (mapcar (lambda (b) (r32 (+ b #x0C))) bases)
           lcrs)
    (check "UART-A..D SCR independence"
           (mapcar (lambda (b) (logand (r32 (+ b #x1C)) #xFF)) bases)
           scrs)
    (check "UART-A..D LSR TX-ready flags after config"
           (mapcar (lambda (b) (logand (r32 (+ b #x14)) #x260)) bases)
           '(#x260 #x260 #x260 #x260))))

(defun test-spis ()
  (let ((bases '(#x7000D400 #x7000D600 #x7000D800 #x7000DA00))
        (cmds  '(#x43D00807 #x43D0100F #x43D01817 #x43D0181F))
        (blks  '(#x11 #x22 #x33 #x44)))
    (check "SPI1..4 reset COMMAND1"
           (mapcar (lambda (b) (r32 (+ b #x00))) bases)
           '(#x43D00000 #x43D00000 #x43D00000 #x43D00000))
    (check "SPI1..4 reset FIFO_STATUS TX-empty/RX-empty"
           (mapcar (lambda (b) (r32 (+ b #x14))) bases)
           '(#x00400005 #x00400005 #x00400005 #x00400005))
    (mapc (lambda (b cmd blk)
            (w32 (+ b #x00) cmd)
            (w32 (+ b #x24) blk))
          bases cmds blks)
    (check "SPI1..4 COMMAND1 independence"
           (mapcar (lambda (b) (r32 (+ b #x00))) bases)
           cmds)
    (check "SPI1..4 DMA_BLK_SIZE independence"
           (mapcar (lambda (b) (r32 (+ b #x24))) bases)
           blks)
    (check "SPI1..4 FIFO_STATUS stays TX-empty/RX-empty"
           (mapcar (lambda (b) (r32 (+ b #x14))) bases)
           '(#x00400005 #x00400005 #x00400005 #x00400005))))

(soc-reset)
(test-pwm)
(test-uarts)
(test-spis)
(check "zero unmapped accesses" *soc-unmapped* 0)
