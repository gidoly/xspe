;;;; package.lisp - HOSTISA.D3DKMT and HOSTISA.D3DKMT.NV: host-only Windows WDDM D3DKMT interfaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :hostisa.d3dkmt
  (:use :cl :core)
  (:export
    #:*d3dkmt-structs* #:*d3dkmt-constants* #:d3dkmt-const #:d3dkmt-const-value
    #:d3dkmt-sizeof #:d3dkmt-off #:d3dkmt-put #:d3dkmt-get
    #:*d3dkmt-ref-mode* #:*d3dkmt-ref-vendor* #:*d3dkmt-ref-device* #:*d3dkmt-ref-subsys*
    #:*d3dkmt-ref-rev* #:*d3dkmt-ref-qai-fn* #:*d3dkmt-ref-escape-fn*
    #:d3dkmt-ref-get #:d3dkmt-ref-set #:d3dkmt-ref-set-ascii #:*d3dkmt-ref-status*
    #:d3dkmt-adapter #:make-d3dkmt-adapter
    #:d3da-hadapter #:d3da-hdevice #:d3da-vendor #:d3da-device #:d3da-subsys #:d3da-rev
    #:d3da-bustype #:d3da-luid-lo #:d3da-luid-hi
    #:d3dkmt-open-vendor #:d3dkmt-close #:d3dkmt-query-adapter-info
    #:d3dkmt-escape-on #:d3dkmt-escape
    #:host-d3dkmt-arg-clear #:host-d3dkmt-arg-set8 #:host-d3dkmt-arg-set16
    #:host-d3dkmt-arg-set32 #:host-d3dkmt-arg-set64
    #:host-d3dkmt-arg-get8 #:host-d3dkmt-arg-get16 #:host-d3dkmt-arg-get32 #:host-d3dkmt-arg-get64
    #:host-d3dkmt-arg-addr #:host-d3dkmt-arg-is #:host-d3dkmt-say-arg
    #:host-d3dkmt-open #:host-d3dkmt-close
    #:host-d3dkmt-adapter-luid-lo #:host-d3dkmt-adapter-luid-hi
    #:host-d3dkmt-adapter-vendor #:host-d3dkmt-adapter-device
    #:host-d3dkmt-adapter-subsys #:host-d3dkmt-adapter-rev #:host-d3dkmt-adapter-bustype
    #:host-d3dkmt-query-adapter-info #:host-d3dkmt-create-device #:host-d3dkmt-destroy-device
    #:host-d3dkmt-escape #:host-d3dkmt-last-status #:host-d3dkmt-last-error #:host-d3dkmt-last-bytes
    #:host-d3dkmt-now-ns))

(defpackage :hostisa.d3dkmt.nv
  (:use :cl :core :hostisa.d3dkmt)
  (:export
    #:*d3dkmt-nv-structs* #:*d3dkmt-nv-constants* #:d3dkmt-nv-const #:d3dkmt-nv-const-value
    #:d3dkmt-nv-sizeof #:d3dkmt-nv-off #:d3dkmt-nv-put #:d3dkmt-nv-get
    #:*d3dkmt-nv-ref-device* #:*d3dkmt-nv-ref-arch* #:d3dkmt-nv-ref-enable
    #:d3dkmt-nv #:make-d3dkmt-nv #:d3dnv-adapter
    #:d3dnv-hadapter #:d3dnv-hdevice #:d3dnv-vendor #:d3dnv-device
    #:d3dnv-rev #:d3dnv-luid-lo #:d3dnv-luid-hi
    #:d3dnv-arch-id #:d3dnv-impl-id #:d3dnv-sm #:d3dnv-drv-ver
    #:d3dnv-total-vram-kb #:d3dnv-free-vram-kb #:d3dnv-temp-c #:d3dnv-power-mw #:d3dnv-rm-client
    #:d3dkmt-nv-arch-sm-code #:d3dkmt-nv-say-sm
    #:d3dkmt-nv-open #:d3dkmt-nv-close #:d3dkmt-nv-esc-init #:d3dkmt-nv-escape-on #:d3dkmt-nv-escape
    #:d3dkmt-nv-query-umdriverprivate #:d3dkmt-nv-query-adapter-info-kmd
    #:d3dkmt-nv-query-vram #:d3dkmt-nv-query-telemetry
    #:d3dkmt-nv-rm-alloc-root #:d3dkmt-nv-rm-control-inline #:d3dkmt-nv-rm-free
    #:host-d3dkmt-nv-admin-open #:host-d3dkmt-nv-admin-close #:host-d3dkmt-nv-admin-ioctl))
