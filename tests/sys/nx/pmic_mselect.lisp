;;;; pmic_mselect.lisp - tests for T210 MSELECT (5006_0000h) and I2C5 PMIC
;;;; MAX77620 (3Ch) / MAX77621 (1Bh/1Ch) regulators, IRQTOP RTC, and ONOFFCNFG1
;;;; (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +mselect+ #x50060000)
(defconstant +i2c5+ #x7000D000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun i2c5-pkt-write2 (addr b0 b1 rep-start)
  (let ((hdr (logior (ash addr 1) (if (= rep-start 1) #x10000 0))))
    (w32 (+ +i2c5+ #x50) 4)
    (w32 (+ +i2c5+ #x50) 1)
    (w32 (+ +i2c5+ #x50) hdr)
    (w32 (+ +i2c5+ #x50) (logior (logand b0 #xFF) (ash (logand b1 #xFF) 8)))))

(defun i2c5-pkt-write1 (addr b0 rep-start)
  (let ((hdr (logior (ash addr 1) (if (= rep-start 1) #x10000 0))))
    (w32 (+ +i2c5+ #x50) 4)
    (w32 (+ +i2c5+ #x50) 0)
    (w32 (+ +i2c5+ #x50) hdr)
    (w32 (+ +i2c5+ #x50) (logand b0 #xFF))))

(defun i2c5-read-reg (addr reg)
  (i2c5-pkt-write1 addr reg 1)
  (w32 (+ +i2c5+ #x50) 4)
  (w32 (+ +i2c5+ #x50) 0)
  (w32 (+ +i2c5+ #x50) (logior (ash addr 1) #x80000))
  (logand (r32 (+ +i2c5+ #x54)) #xFF))

(defun i2c5-write-reg (addr reg val)
  (i2c5-pkt-write2 addr reg val 0))

(defun i2c5-noack ()
  (logand (r32 (+ +i2c5+ #x1C)) #xF))

(defun test-mselect ()
  (soc-reset)
  (check "MSELECT_CONFIG_0 reset default is 0"
         (r32 (+ +mselect+ #x00))
         0)
  ;; WRAP_TO_INCR_SLAVE0/1 (bits 25:24) + ERR_RESP_EN_SLAVE1/2 (bits 28:27)
  (w32 (+ +mselect+ #x00) #x1B000000)
  (check "MSELECT_CONFIG_0 R/W preserves configured bits"
         (r32 (+ +mselect+ #x00))
         #x1B000000)
  ;; MSELECT_ERROR_STATUS_0 (+5Ch) W1C semantics
  (setf (dev-reg *mselect* #x5C) #x00000005)
  (let ((before (r32 (+ +mselect+ #x5C))))
    (w32 (+ +mselect+ #x5C) #x00000001)
    (let ((mid (r32 (+ +mselect+ #x5C))))
      (w32 (+ +mselect+ #x5C) #x00000004)
      (check "MSELECT_ERROR_STATUS_0 W1C clears written bits only"
             (list before mid (r32 (+ +mselect+ #x5C)))
             '(#x00000005 #x00000004 0))))
  ;; Reset clears MSELECT state
  (setf (dev-reg *mselect* #x5C) #x0000000A)
  (soc-reset)
  (check "soc-reset clears MSELECT_CONFIG_0 and MSELECT_ERROR_STATUS_0"
         (list (r32 (+ +mselect+ #x00)) (r32 (+ +mselect+ #x5C)))
         '(0 0)))

(defun test-i2c5-pmic ()
  (soc-reset)
  ;; Enable I2C5 packet mode with NEW_MASTER_FSM
  (w32 (+ +i2c5+ #x00) #xC00)
  ;; MAX77620 (3Ch): CID4 (5Ch) == 35h
  (let ((cid4 (i2c5-read-reg #x3C #x5C)))
    (check "MAX77620 CID4 = 35h with NOACK=0"
           (list cid4 (i2c5-noack))
           '(#x35 0)))
  ;; MAX77620 LDO1 CNFG1 (25h) / CNFG2 (26h) POK status tracking
  (i2c5-write-reg #x3C #x25 #x00)
  (let ((pok-off (i2c5-read-reg #x3C #x26)))
    (i2c5-write-reg #x3C #x25 #xEA)
    (let ((pok-on (i2c5-read-reg #x3C #x26)))
      (i2c5-write-reg #x3C #x26 #x50)
      (check "MAX77620 LDO1 CNFG1/CNFG2 updates POK bit 3"
             (list pok-off pok-on (i2c5-read-reg #x3C #x26))
             '(#x00 #x08 #x58))))
  ;; MAX77620 SD0..1 (16h..17h) update STATSD (14h)
  (i2c5-write-reg #x3C #x16 #x00)
  (i2c5-write-reg #x3C #x17 #x00)
  (let ((st-off (i2c5-read-reg #x3C #x14)))
    (i2c5-write-reg #x3C #x16 #x2A)
    (i2c5-write-reg #x3C #x17 #x30)
    (check "MAX77620 SD0/SD1 writes update STATSD and read back"
           (list st-off
                 (i2c5-read-reg #x3C #x14)
                 (i2c5-read-reg #x3C #x16)
                 (i2c5-read-reg #x3C #x17))
           '(#x03 #x00 #x2A #x30)))
  ;; MAX77620 IRQTOP (05h) read-to-clear
  (i2c5-write-reg #x3C #x05 #x15)
  (check "MAX77620 IRQTOP read-to-clear returns latched bits then 0"
         (list (i2c5-read-reg #x3C #x05) (i2c5-read-reg #x3C #x05))
         '(#x15 #x00))
  ;; MAX77620 ONOFFCNFG1 (41h): SFT_RST (bit 7 self-clears) and PWR_OFF (bit 1)
  (i2c5-write-reg #x3C #x41 #x80)
  (let ((sft-reg (i2c5-read-reg #x3C #x41))
        (sft-lat *max77620-sft-rst*)
        (pwr-before *max77620-pwr-off*))
    (i2c5-write-reg #x3C #x41 #x02)
    (check "MAX77620 ONOFFCNFG1 SFT_RST self-clears and PWR_OFF latches"
           (list sft-reg sft-lat pwr-before (i2c5-read-reg #x3C #x41) *max77620-pwr-off*)
           '(#x00 1 0 #x02 1)))
  ;; MAX77621 CPU (1Bh) and GPU (1Ch): CHIPID1 (05h) = 21h, CHIPID2 (06h) = 01h, VOUT_REG (00h) R/W
  (let ((cpu-id1 (i2c5-read-reg #x1B #x05))
        (cpu-id2 (i2c5-read-reg #x1B #x06))
        (gpu-id1 (i2c5-read-reg #x1C #x05))
        (gpu-id2 (i2c5-read-reg #x1C #x06)))
    (check "MAX77621 CPU/GPU CHIPID1=21h CHIPID2=01h with NOACK=0"
           (list cpu-id1 cpu-id2 gpu-id1 gpu-id2 (i2c5-noack))
           '(#x21 #x01 #x21 #x01 0)))
  (i2c5-write-reg #x1B #x00 #xAA)
  (i2c5-write-reg #x1C #x00 #x9C)
  (check "MAX77621 CPU/GPU VOUT_REG independent R/W"
         (list (i2c5-read-reg #x1B #x00) (i2c5-read-reg #x1C #x00) (i2c5-noack))
         '(#xAA #x9C 0))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-mselect)
(test-i2c5-pmic)
(format t "nx_pmic_mselect: all passed~%")
