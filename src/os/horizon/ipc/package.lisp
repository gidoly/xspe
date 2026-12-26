;;;; package.lisp - the OS.HORIZON.IPC package: Horizon's IPC and its sessions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A request in a client's message buffer, parsed as the kernel parses its
;;;; HIPC part and as the system's service framework (sf) parses its CMIF
;;;; part, served by the object its session or domain names, and answered
;;;; over the request (src/os/horizon/ipc/README.md). Sessions are objects
;;;; of the kernel's handle table (src/os/horizon/kernel); the services'
;;;; interfaces are declared in ifaces.lisp, their commands with their
;;;; bodies in DEFIPC-COMMAND forms in the service area
;;;; (src/os/horizon/service).

(defpackage :os.horizon.ipc
  (:use :cl :core :lib :isa.a64 :os.horizon :sched :os.horizon.kernel)
  (:export
    ;; the results (object.lisp)
    #:rc-sf-not-supported #:rc-sf-invalid-header-size #:rc-sf-invalid-in-header #:rc-sf-unknown-method
    #:rc-sf-invalid-in-objects #:rc-sf-target-not-found #:rc-hipc-out-of-domains #:rc-hipc-invalid-request
    #:rc-hipc-target-not-domain #:rc-hipc-object-not-found
    ;; objects, domains and sessions (object.lisp)
    #:ipc-reset #:services-reset #:services-tick #:services-slice-begin #:services-drain #:ipc-say #:obj-new #:obj-ref #:obj-unref #:obj-freed #:obj-max #:session-new
    #:*obj-iface* #:*obj-data* #:*obj-refs* #:*obj-name*
    #:*ipc-todo* #:*ipc-unknown* #:ipc-not-served-record #:not-served-say #:*ipc-nns*
    #:dom-max #:dom-objects
    ;; a request (hipc.lisp, cmif.lisp): what a service's body reads and writes
    #:ipc-request #:+msg-size+ #:+process-id+ #:*rq-tipc* #:*rq-raw* #:*rq-raw-size* #:*rq-ncopy* #:*rq-nbuf*
    #:buf-a #:buf-b #:buf-w #:buf-x #:buf-c #:raw-read #:out-put #:*rp-size* #:ipc-say-once #:ipc-bad-request
    #:rq-buf #:rq-buf-size #:rq-buf-flags #:rq-buf-auto #:rq-buf-auto-size #:rq-buf-auto-flags
    #:rq-copy-h #:ipc-in-obj
    ;; the interfaces (iface.lisp, ifaces.lisp, dispatch.lisp)
    #:defipc-interface #:defipc-command #:defipc-type #:iface-of #:service-iface #:iface-say-name #:+iface-count+
    ;; a service's other names and the fallbacks of its interfaces (iface.lisp, cmif.lisp)
    #:defipc-alias #:defipc-fallback #:ipc-stub-ok #:ipc-unknown #:*rq-cmd*))
