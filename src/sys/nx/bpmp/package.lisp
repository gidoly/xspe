;;;; package.lisp - the SYS.NX.BPMP package: the T210's boot and power processor, an ARM7TDMI on the SoC's bus (lle).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.nx.bpmp
  (:use :cl :core :lib :isa.a32 :dev :dev.video.fb :dev.storage.sdcard :dev.storage.sdhci :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.adsp)
  (:export #:*bpmp* #:*bpmp-insns* #:*bpmp-stop* #:bpmp-reset #:bpmp-sync-lines #:bpmp-evp-dispatch #:bpmp-run-frame #:bpmp-say-summary))
