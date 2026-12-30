;;;; package.lisp - the DEV.STORAGE.SDHCI package: an SD host controller of the standard register set.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.sdhci
  (:use :cl :core :lib :dev :dev.storage.sdcard)
  (:export
    #:sdhci #:make-sdhci #:sdhci-card #:sdhci-attach #:sdhci-read #:sdhci-write #:sdhci-reset
    #:sdhci-present #:sdhci-paused #:sdhci-p #:sdhci-iova #:sdhci-client #:sdhci-flat #:sdhci-own-supply #:sdhci-data #:sdhci-pio-start
    #:sdhci-timed #:sdhci-advance #:sdhci-due-bits #:sdhci-due-us
    #:sdhci-said-cmd-lo #:sdhci-said-cmd-hi))
