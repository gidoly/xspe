;;;; sdhci_tz_diag.lisp - tests of SDHCI no-answer and TrustZone denied diagnostics (Issue #4058 item 2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +sdmmc1+ #x700B0000)
(defconstant +sdmmc4+ #x700B0600)
(defconstant +mc+ #x70019000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun attach-synthetic-emmc ()
  (let* ((card (sdhci-card *sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 3 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) +sd-overlay-base+
          (sd-mmc card) 1
          (sd-window card) 0
          (sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    card))

(defun test-sdhci-no-answer ()
  (soc-reset)
  ;; 1. Bus power / SD clock off on SDMMC1: CMD8 says so once, repeat is silenced
  (w32 (+ +sdmmc1+ #x34) +all+)
  (w32 (+ +sdmmc1+ #x08) #x000001AA)
  (w32 (+ +sdmmc1+ #x0C) (logior (ash 8 24) (ash 2 16)))
  (w32 (+ +sdmmc1+ #x30) +all+)
  (w32 (+ +sdmmc1+ #x0C) (logior (ash 8 24) (ash 2 16)))
  (check "SDMMC1 CMD8 timeout sets said-cmd-lo bit 8"
         (logbitp 8 (sdhci-said-cmd-lo *sdmmc1*)) t)

  ;; 2. Bus power + SD clock on, no card in SDMMC1: CMD55 says so once, repeat silenced
  (w32 (+ +sdmmc1+ #x28) #x00000F00)
  (w32 (+ +sdmmc1+ #x2C) #x00000005)
  (w32 (+ +sdmmc1+ #x30) +all+)
  (w32 (+ +sdmmc1+ #x08) #x00000000)
  (w32 (+ +sdmmc1+ #x0C) (logior (ash 55 24) (ash 2 16)))
  (w32 (+ +sdmmc1+ #x30) +all+)
  (w32 (+ +sdmmc1+ #x0C) (logior (ash 55 24) (ash 2 16)))
  (check "SDMMC1 CMD55 timeout sets said-cmd-hi bit 23"
         (logbitp 23 (sdhci-said-cmd-hi *sdmmc1*)) t)

  ;; 3. Card present on SDMMC4, unhandled CMD60: says so once, survives SW_RESET_ALL without spamming
  (attach-synthetic-emmc)
  (w32 (+ +sdmmc4+ #x28) #x00000F00)
  (w32 (+ +sdmmc4+ #x2C) #x00000005)
  (w32 (+ +sdmmc4+ #x34) +all+)
  (w32 (+ +sdmmc4+ #x08) #x12345678)
  (w32 (+ +sdmmc4+ #x0C) (logior (ash 60 24) (ash 2 16)))
  ;; Guest SW_RESET_ALL + re-enable power/clock + retry CMD60: must not re-print
  (w32 (+ +sdmmc4+ #x2C) #x01000000)
  (w32 (+ +sdmmc4+ #x28) #x00000F00)
  (w32 (+ +sdmmc4+ #x2C) #x00000005)
  (w32 (+ +sdmmc4+ #x34) +all+)
  (w32 (+ +sdmmc4+ #x08) #x12345678)
  (w32 (+ +sdmmc4+ #x0C) (logior (ash 60 24) (ash 2 16)))
  (check "SDMMC4 CMD60 timeout sets said-cmd-hi bit 28 across SW_RESET_ALL"
         (logbitp 28 (sdhci-said-cmd-hi *sdmmc4*)) t))

(defun test-tz-denied-diag ()
  (soc-reset)
  ;; Configure TZDRAM [0x80100000, 0x80200000) under Secure
  (setq *soc-ns* 0)
  (w32 (+ +mc+ #x070) #x80100000)
  (w32 (+ +mc+ #x074) 1)
  ;; Switch to Non-Secure
  (setq *soc-ns* 1)
  ;; 1. TZRAM read + write denied once each, repeats still counted
  (r32 #x7C010000)
  (r32 #x7C010000)
  (w32 #x7C010000 #xDEAD0001)
  (w32 #x7C010000 #xDEAD0002)
  (check "TZRAM denied counter tracks all 4 accesses" *soc-tzram-denied* 4)
  ;; 2. TZDRAM read + write denied once each, repeats still counted
  (r32 #x80100000)
  (r32 #x80100000)
  (w32 #x80100000 #xCAFE0001)
  (w32 #x80100000 #xCAFE0002)
  ;; 3. 64-bit read + write at new TZDRAM address denied once each
  (soc-read64 #x80100010)
  (soc-write64 #x80100010 #x1122334455667788)
  (check "TZDRAM denied counter tracks all 6 accesses" *soc-tzdram-denied* 6)
  ;; 4. Non-secure writes to MC_SECURITY_CFG0/1/3 denied and said once
  (w32 (+ +mc+ #x070) #x80500000)
  (w32 (+ +mc+ #x074) 0)
  (w32 (+ +mc+ #x9BC) 1)
  (check "MC_SECURITY_CFG0 unchanged after NS write" (r32 (+ +mc+ #x070)) #x80100000)
  (check "TZ denied diag test unmapped count is 0" *soc-unmapped* 0))

(test-sdhci-no-answer)
(test-tz-denied-diag)
(format t "nx_sdhci_tz_diag: all passed~%")
