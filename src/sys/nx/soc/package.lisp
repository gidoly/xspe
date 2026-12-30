;;;; package.lisp - the SYS.NX.SOC package: the Switch's T210 SoC and board as a bus, in a build with devices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.nx.soc
  (:use :cl :core :lib :dev :dev.bus.i2c :dev.bus.spi :dev.io.serial :dev.net.bt :dev.input.joycon :dev.storage.sdcard :dev.storage.sdhci :dev.video.fb :dev.soc.tegra :dev.irq.gic :sys.nx)
  (:import-from :dev.audio.hda #:hda #:make-hda #:hda-reset #:hda-read #:hda-write #:hda-iova #:hda-cad #:hda-codec-id)
  (:import-from :dev.storage.blk #:blk-state-note #:blk-state-forget #:blk-state-check)
  (:export
    #:soc-state-note #:soc-state-forget #:soc-state-check #:soc-state-resume
    #:+iram+ #:+iram-size+ #:+dram+ #:*dram-size* #:+irom+ #:+irom-size+ #:+irom-vec-size+
    #:*soc-irom* #:*soc-irom-loaded* #:*soc-strap-opt-a* #:*usb1-rcm-entered*
    #:soc-irom-disabled-p #:soc-load-irom #:soc-load-fuse-word #:soc-load-fuses #:soc-sbk
    #:*soc-us* #:*soc-unmapped* #:*soc-last-unmapped* #:*soc-last-read* #:soc-say-accesses
    #:*soc-tzram-denied* #:*soc-tzdram-denied*
    #:*mc* #:*emc0* #:*emc1* #:*dc* #:*dcb* #:*dsi* #:*se* #:*tsec* #:*gpio* #:*i2c1* #:*i2c5* #:*spi4* #:*sdmmc1*
    #:*car* #:*tmr* #:*rtc* #:*pmc* #:*misc* #:*gic* #:*mselect* #:mselect-read #:mselect-write
    #:*sor1* #:*dpaux1* #:*soctherm*
    #:*mipi-cal* #:*res-sema* #:*arb-sema* #:*ipatch* #:*usb1* #:*actmon* #:*qspi*
    #:*flow* #:*sb* #:*sysctr* #:*soc-cpu* #:*soc-ns*
    #:*evp-regs* #:evp-read #:evp-write #:evp-cop-vector
    #:*flow-cop-halt-reg* #:*flow-cop-halted* #:flow-cop-halted-p #:flow-cop-wake
    #:*flow-cpu-halted* #:*flow-cpu-pwrgated* #:flow-read #:flow-cpu-halted-p #:flow-cpu-sync
    #:*soc-pmc-reset-req* #:*soc-pmc-reset-src* #:soc-pmc-reboot #:*tsec-keys*
    #:lic-cop-irq-pending-p #:lic-cop-fiq-pending-p #:*lic-cpu-irq-line* #:*lic-cpu-fiq-line*
    #:soc-cpu-reset-vector #:soc-cpu-running #:soc-counter #:soc-counter-gen #:*soc-touch-gen*
    #:*soc-watch-gen* #:soc-watch #:soc-watched-p #:soc-watch-added #:soc-watch-store #:soc-watch-drop
    #:soc-code-written
    #:+bpmp-insns-per-us+ #:*soc-halt-gen* #:soc-halt-bump #:soc-next-event-us #:*soc-next-frame*
    #:*soc-wait-hint* #:soc-wait-quiet #:soc-ram-fetch-word #:soc-ram-fetch-half
    #:soc-ram-fetch-direct-p #:soc-ram-changed #:soc-ram-replaced
    #:*ape-master* #:*amisc* #:*amc* #:*adma* #:*agic* #:*adsp-gic* #:*adsp-scu* #:*pl310* #:*aram*
    #:ape-lines #:ape-adsp-wfi #:ape-read32 #:ape-read32-lines #:ape-write32 #:aram-read32 #:aram-write32 #:*xusb* #:*hda* #:*hda-ipfs*
    #:*host1x* #:soc-gpu-reset #:soc-gpu-advance #:soc-gpu-next-us #:soc-gpu-loaded
    #:*rail-want* #:soc-reset #:soc-insert-sd #:soc-insert-emmc #:soc-share-emmc #:soc-advance #:soc-read32 #:soc-write32 #:soc-read64 #:soc-write64 #:soc-read #:soc-write))
