;;;; package.lisp - the DEV.BUS.I2C package: an I2C bus, the register-addressed slave, and the parts that derive from it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.i2c
  (:use :cl :core :lib :dev)
  (:export
    #:+i2c-slaves+ #:i2c-bus #:make-i2c-bus #:i2c-addr #:i2c-kind #:i2c-mem #:i2c-ptr
    #:i2c-attach #:i2c-find #:i2c-start #:i2c-put #:i2c-get #:i2c-stop #:i2c-reg8 #:i2c-reg16
    #:+i2c-generic+ #:+max77620+ #:+max77620-rtc+ #:+max77621+ #:+bq24193+ #:+max17050+ #:+tmp451+ #:+bm92t36+
    #:max77620-reset #:max77620-written #:max77620-read #:*max77620-sft-rst* #:*max77620-pwr-off*
    #:max77620-rtc-reset #:max77621-reset #:bq24193-reset #:max17050-reset #:tmp451-reset #:bm92t36-reset #:bm92t36-written #:bm92t36-read))
