;;;; package.lisp - the SYS.NX.ADSP package: the APE's audio DSP, a Cortex-A9, on the APE's bus (lle).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.nx.adsp
  (:use :cl :core :lib :isa.a32 :dev :dev.irq.gic :dev.soc.tegra :sys.nx :sys.nx.soc)
  (:export #:*adsp* #:*adsp-insns* #:adsp-reset #:adsp-power-reset #:adsp-step #:adsp-read-any #:adsp-write-any #:adsp-say-summary))
