;;;; package.lisp - the SYS.CTR.LLE package: Nintendo 3DS Low-Level Emulation (ARM11 + ARM9 + CEVA DSP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ctr.lle
  (:use :cl :core :lib :isa.a32 :isa.ceva :dev :dev.irq.gic :dev.bus.i2c
        :dev.storage.blk :dev.storage.sdcard :dev.storage.sdhci
        :dev.timer.rtc :sys.ctr)
  (:export
   ;; Memory window constants & processor/device state (state.lisp)
   #:+dsp-code+ #:+arm9-itcm+ #:+arm9-dtcm+ #:+boot9+ #:+boot11+ #:+otp+
   #:+dsp-data+ #:+crypto-buf+ #:+tmio-buf+ #:+arm9-wram+ #:+axi-wram+
   #:*arm11-0* #:*arm11-1* #:*arm11-2* #:*arm11-3* #:*arm9* #:*dsp*
   #:*bus-master* #:*arm11-1-awake* #:*arm11-2-awake* #:*arm11-3-awake*
   #:*gic* #:*i2c0* #:*i2c1* #:*i2c2* #:*sdmmc* #:*rtc*
   #:*lle-insns* #:*lle-arm9-insns* #:*lle-dsp-insns*
   #:*lle-frames* #:*lle-ticks* #:*lle-stop* #:*lle-fault* #:*lle-unmapped*
   ;; CFG / IRQ / PXI / Crypto / DSP / IO / Bus
   #:cfg-read #:cfg-write
   #:lle-irq9 #:lle-irq11 #:lle-timer9-tick #:lle-priv-timer-tick #:lle-wake-arm11-1 #:lle-wake-arm11-core #:*irq9-ie* #:*irq9-if*
   #:pxi-read #:pxi-write #:*pxi-sync9* #:*pxi-sync11*
   #:sha-read #:sha-write #:aes-read #:aes-write #:rsa-read #:rsa-write
   #:dsp-read #:dsp-write #:dsp-step-tick #:*dsp-pcfg* #:*dsp-psts*
   #:dsp-raise-sem #:dsp-post-reply #:dsp-consume-cmd #:dsp-clear-psem #:csnd-step-channels
   #:io-read #:io-write #:*hid-pad* #:hid-set-buttons #:hid-clear-buttons #:ndma-trigger #:ndma-pump #:lle-ndma-tick
   #:lle-poll-gpu-irq #:*gpu-irq-latch* #:pdc-raise-irq #:pdc-on-vblank #:pdc-on-hblank
   #:card-reset #:card-load-rom #:card-eject #:card-set-chip-id
   #:*card-rom* #:*card-rom-len* #:*card-inserted* #:*card-chip-id* #:*card-is-ctr*
   #:mic-push-sample #:cam-push-word #:ir-push-rx-byte #:mcu-set-shell-open
   #:i2c-gyro-set-raw #:i2c-accel-set-raw #:i2c-cstick-set
   #:*codec-touch-x* #:*codec-touch-y* #:*codec-touch-down*
   #:*codec-cpad-x* #:*codec-cpad-y* #:gpio-set-input
   #:tmio-reset #:tmio-read #:tmio-write #:tmio-nand-clear #:tmio-nand-write-byte
   #:tmio-load-nand #:tmio-load-nand-file #:tmio-close-nand
   #:*tmio-nand-len* #:*tmio-nand-fh* #:*tmio-nand-size*
   #:tmio-sd-clear #:tmio-sd-write-byte #:tmio-load-sd #:tmio-load-sd-file #:tmio-close-sd
   #:tmio-sd-set-inserted #:tmio-sd-set-absent-quiet
   #:*tmio-sd-len* #:*tmio-sd-fh* #:*tmio-sd-size* #:*tmio-sd-inserted*
   #:tmio-read-sector #:tmio-write-sector #:tmio-sdio-raise-irq
   #:lle-io-read #:lle-io-write #:lle-read8 #:lle-read16 #:lle-read32
   #:lle-write8 #:lle-write16 #:lle-write32
   #:lle-phys-read8 #:lle-phys-read16 #:lle-phys-read32
   #:lle-phys-write8 #:lle-phys-write16 #:lle-phys-write32
   ;; Boot & Execution Loop
   #:lle-reset #:lle-coldboot-reset #:lle-parse-firm #:lle-verify-firm-hashes
   #:lle-load-firm-mem #:lle-verify-and-load-firm-mem
   #:*firm-arm11-entry* #:*firm-arm9-entry*
   #:lle-boot #:lle-step #:lle-run))
