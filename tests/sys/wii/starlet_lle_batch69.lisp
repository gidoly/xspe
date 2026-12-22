;;;; starlet_lle_batch69.lisp - Wii LLE Batch 69: SDHC0/1 multi-block CMD25/CMD18
;;;; SDMA with AUTO_CMD12_ERR_STATUS (3Ch) RO zero, SW_RESET_CMD / SW_RESET_DATA
;;;; selective clearing, SDMA boundary retention, BLK_CNT=0 guard, and 8 KiB card
;;;; buffer wrap-around isolation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood SDHC0/1 silicon timing and Auto-CMD12 flags.
(gc-reset)
(starlet-reset)

;; 1. SDHC0 multi-block CMD25 write (3 x 512B) + AUTO_CMD12_ERR_STATUS (3Ch) RO
;;    + SW_RESET_CMD/DATA selective clear + CMD18 readback (3 x 512B).
(let ((wbuf #x10002000)
      (rbuf #x10003000)
      (eq18 1)
      (zbuf #x10004000)
      (wrbuf #x10004800)
      (wrap-eq 1)
      (iso-ok 1))
  ;; Clear MEM2 buffers and seed 3-sector write pattern at 10002000h.
  (dotimes (i 1536)
    (sys.gc::gc-write8 (+ wbuf i) (logand (+ #x20 i) #xFF))
    (sys.gc::gc-write8 (+ rbuf i) 0))

  ;; Enable CMD_COMPLETE | XFER_COMPLETE status & signal on SDHC0.
  (arm-bus-write32 #x0D070034 #x00000003)
  (arm-bus-write32 #x0D070038 #x00000003)
  (arm-bus-write32 #x0D070000 wbuf)
  (arm-bus-write32 #x0D070004 #x00037200) ; BLK_CNT=3, SDMA_BOUNDARY=7, BLK_SIZE=512
  (arm-bus-write32 #x0D070008 #x00000001) ; sector 1
  (arm-bus-write32 #x0D07000C #x19200027) ; CMD25 | DATA_PRESENT | MULTI_BLK | AUTO_CMD12 | BLK_CNT_EN | DMA_EN

  (let ((sa25 (arm-bus-read32 #x0D070000))
        (br25 (arm-bus-read32 #x0D070004))
        (st25 (arm-bus-read32 #x0D070030))
        (ac12-r (arm-bus-read32 #x0D07003C))
        (irq0 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-sd0+) 0) 1 0)))
    ;; AUTO_CMD12_ERR_STATUS (3Ch) is read-only zero.
    (arm-bus-write32 #x0D07003C #xFFFFFFFF)
    (let ((ac12-w (arm-bus-read32 #x0D07003C)))
      ;; Issue CMD8 to populate RESP0, then test SW_RESET_CMD clears RESP0 + bit 0 only.
      (arm-bus-write32 #x0D070008 #x000001AA)
      (arm-bus-write32 #x0D07000C #x08000000) ; CMD8
      (let ((c8-r0 (arm-bus-read32 #x0D070010)))
        (arm-bus-write32 #x0D07002C #x02000001) ; SW_RESET_CMD | INTERNAL_CLK_EN
        (let ((cmdrst-r0 (arm-bus-read32 #x0D070010))
              (cmdrst-st (arm-bus-read32 #x0D070030))
              (cmdrst-sa (arm-bus-read32 #x0D070000))
              (cmdrst-iq (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-sd0+) 0) 1 0)))
          ;; Test SW_RESET_DATA clears XFER_COMPLETE (bit 1) and drops +hw-irq-sd0+.
          (arm-bus-write32 #x0D07002C #x04000001) ; SW_RESET_DATA | INTERNAL_CLK_EN
          (let ((datrst-st (arm-bus-read32 #x0D070030))
                (datrst-iq (if (or (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-sd0+) 0)
                                   (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-sd0+) 0))
                               1 0)))
            ;; CMD18 readback 3 x 512B from sector 1 -> 10003000h.
            (arm-bus-write32 #x0D070000 rbuf)
            (arm-bus-write32 #x0D070004 #x00037200)
            (arm-bus-write32 #x0D070008 #x00000001)
            (arm-bus-write32 #x0D07000C #x12200037) ; CMD18 | DATA_PRESENT | MULTI_BLK | DIR_READ | AUTO_CMD12 | BLK_CNT_EN | DMA_EN
            (dotimes (i 1536)
              (when (/= (sys.gc::gc-read8 (+ rbuf i)) (logand (+ #x20 i) #xFF))
                (setq eq18 0)))
            (let ((sa18 (arm-bus-read32 #x0D070000))
                  (br18 (arm-bus-read32 #x0D070004)))
              (arm-bus-write32 #x0D070030 #x00000003)
              (let ((ack0 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-sd0+) 0) 1 0)))
                ;; 2. SDHC1 BLK_CNT=0 guard & 8 KiB card buffer wrap-around (sector 15, 2 x 512B).
                (arm-bus-write32 #x0D080034 #x00000003)
                (arm-bus-write32 #x0D080038 #x00000003)
                (arm-bus-write32 #x0D080000 zbuf)
                (arm-bus-write32 #x0D080004 #x00005200) ; BLK_CNT=0, SDMA_BOUNDARY=5, BLK_SIZE=512
                (arm-bus-write32 #x0D080008 #x00000000)
                (arm-bus-write32 #x0D08000C #x12200037) ; CMD18 with BLK_CNT=0
                (let ((z-sa (arm-bus-read32 #x0D080000))
                      (z-br (arm-bus-read32 #x0D080004))
                      (z-st (arm-bus-read32 #x0D080030)))
                  (arm-bus-write32 #x0D080030 #x00000003)
                  ;; Seed 2-sector pattern at 10004000h, write to sector 15 (wraps to sector 0).
                  (dotimes (i 1024)
                    (sys.gc::gc-write8 (+ zbuf i) (logand (+ #x70 i) #xFF))
                    (sys.gc::gc-write8 (+ wrbuf i) 0))
                  (arm-bus-write32 #x0D080000 zbuf)
                  (arm-bus-write32 #x0D080004 #x00025200) ; BLK_CNT=2, SDMA_BOUNDARY=5, BLK_SIZE=512
                  (arm-bus-write32 #x0D080008 #x0000000F) ; sector 15 (wraps into sector 0)
                  (arm-bus-write32 #x0D08000C #x19200027) ; CMD25
                  (arm-bus-write32 #x0D080030 #x00000003)
                  (arm-bus-write32 #x0D080000 wrbuf)
                  (arm-bus-write32 #x0D080004 #x00025200)
                  (arm-bus-write32 #x0D080008 #x0000000F)
                  (arm-bus-write32 #x0D08000C #x12200037) ; CMD18
                  (dotimes (i 1024)
                    (when (/= (sys.gc::gc-read8 (+ wrbuf i)) (logand (+ #x70 i) #xFF))
                      (setq wrap-eq 0)))
                  ;; SDHC0 sector 0 must remain untouched (all 0) after SDHC1 wrap-around.
                  (dotimes (i 512)
                    (when (/= (aref sys.gc::*hw-sdhc-data* i) 0)
                      (setq iso-ok 0)))
                  (format t "sdhc-multi: c25 ~8,'0X/~8,'0X/~X ac ~X/~X iq ~D c8 ~X crst ~X/~X/~8,'0X/~D drst ~X/~D c18 ~D/~8,'0X/~8,'0X/~D s1z ~8,'0X/~8,'0X/~X wrap ~D iso ~D faults ~D unknown ~D~%"
                          sa25 br25 st25 ac12-r ac12-w irq0
                          c8-r0 cmdrst-r0 cmdrst-st cmdrst-sa cmdrst-iq
                          datrst-st datrst-iq
                          eq18 sa18 br18 ack0
                          z-sa z-br z-st wrap-eq iso-ok
                          *starlet-mmu-faults*
                          sys.gc::*io-unknown-count*))))))))))
