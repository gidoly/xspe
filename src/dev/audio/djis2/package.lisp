;;;; package.lisp - the DEV.AUDIO.DJIS2 package: DJI Sparrow 2 DSP/audio device.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.audio.djis2
  (:use :cl :core :lib :dev)
  (:export
   #:djis2 #:make-djis2 #:djis2-p
   #:djis2-pmem #:djis2-dmem
   #:djis2-ctrl #:djis2-irq-stat #:djis2-irq-mask
   #:djis2-rate #:djis2-master-gain
   #:djis2-ch-ctrl #:djis2-ch-base #:djis2-ch-len #:djis2-ch-pos #:djis2-ch-gain
   #:djis2-last-out #:djis2-samples-out
   #:djis2-reset #:djis2-read32 #:djis2-write32 #:djis2-tick #:djis2-raise-trap3
   #:+djis2-id-value+ #:+djis2-reg-id+ #:+djis2-reg-ctrl+
   #:+djis2-reg-pdma-ext+ #:+djis2-reg-pdma-int+ #:+djis2-reg-pdma-ctrl+
   #:+djis2-reg-ddma-ext+ #:+djis2-reg-ddma-int+ #:+djis2-reg-ddma-ctrl+
   #:+djis2-reg-irq-stat+ #:+djis2-reg-irq-mask+
   #:+djis2-reg-rate+ #:+djis2-reg-master-gain+))
