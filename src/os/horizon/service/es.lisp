;;;; es.lisp - Horizon es IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for es promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-es-invalid-ticket #x48C)       ; 140-2 InvalidTicket (UNVERIFIED)
(defconstant rc-es-rights-id-not-found #xC8C)  ; 140-6 RightsIdNotFound (UNVERIFIED)

(defconstant es-tkt-max 16)
(defconstant es-tkt-data-max 768)
(defconstant es-pp-max 16)

(declaim (type (simple-array (unsigned-byte 8) (16)) *es-tkt-used* *es-tkt-pers* *es-pp-used*)
         (type (simple-array (unsigned-byte 8) (256)) *es-tkt-rights* *es-pp-rights*)
         (type (simple-array (unsigned-byte 32) (16)) *es-tkt-size* *es-tkt-cert-size*)
         (type (simple-array (unsigned-byte 8) (12288)) *es-tkt-data*)
         (type (simple-array (unsigned-byte 64) (16)) *es-pp-naid*)
         (type (unsigned-byte 32) *es-ev-202* *es-ev-210* *es-ev-213* *es-ev-214*
               *es-ev-216* *es-ev-1014* *es-ev-2502*))
(defparameter *es-tkt-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *es-tkt-pers* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *es-tkt-rights* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *es-tkt-size* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *es-tkt-cert-size* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *es-tkt-data* (make-array 12288 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *es-pp-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *es-pp-rights* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *es-pp-naid* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *es-ev-202* event-max)
(defparameter *es-ev-210* event-max)
(defparameter *es-ev-213* event-max)
(defparameter *es-ev-214* event-max)
(defparameter *es-ev-216* event-max)
(defparameter *es-ev-1014* event-max)
(defparameter *es-ev-2502* event-max)

(defun es-reset ()
  "reset es ticket and prepurchase record state at boot (services-reset, hooks.lisp)"
  (setq *es-ev-202* event-max *es-ev-210* event-max *es-ev-213* event-max
        *es-ev-214* event-max *es-ev-216* event-max
        *es-ev-1014* event-max *es-ev-2502* event-max)
  (dotimes (i es-tkt-max)
    (setf (aref *es-tkt-used* i) 0 (aref *es-tkt-pers* i) 0
          (aref *es-tkt-size* i) 0 (aref *es-tkt-cert-size* i) 0
          (aref *es-pp-used* i) 0 (aref *es-pp-naid* i) 0))
  (dotimes (i 256) (setf (aref *es-tkt-rights* i) 0 (aref *es-pp-rights* i) 0))
  (dotimes (i 12288) (setf (aref *es-tkt-data* i) 0))
  nil)

(defun es-rights-match (arr slot guest)
  (declare (type (simple-array (unsigned-byte 8) (256)) arr) (type (unsigned-byte 32) slot) (type (unsigned-byte 64) guest))
  (let ((base (* slot 16)))
    (dotimes (i 16 t)
      (unless (= (aref arr (+ base i)) (wr8 (+ guest i))) (return nil)))))

(defun es-find-tkt (guest &optional (pers -1))
  (declare (type (unsigned-byte 64) guest) (type (signed-byte 32) pers))
  (dotimes (i es-tkt-max es-tkt-max)
    (when (and (= (aref *es-tkt-used* i) 1)
               (or (< pers 0) (= (aref *es-tkt-pers* i) pers))
               (es-rights-match *es-tkt-rights* i guest))
      (return i))))

(defun es-count-tkt (pers)
  (declare (type (signed-byte 32) pers))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i es-tkt-max n)
      (when (and (= (aref *es-tkt-used* i) 1) (or (< pers 0) (= (aref *es-tkt-pers* i) pers)))
        (setq n (+ n 1))))))

(defun es-list-tkt (pers buf buf-size out-raw)
  (declare (type (signed-byte 32) pers) (type (unsigned-byte 64) buf buf-size) (type (unsigned-byte 32) out-raw))
  (let ((cap (floor buf-size 16)) (written 0))
    (declare (type (unsigned-byte 32) cap written))
    (sysmisc-zero-buf buf buf-size)
    (dotimes (i es-tkt-max)
      (when (and (= (aref *es-tkt-used* i) 1)
                 (or (< pers 0) (= (aref *es-tkt-pers* i) pers))
                 (< written cap))
        (let ((base (* i 16)) (dst (+ buf (* written 16))))
          (dotimes (j 16) (ww8 (+ dst j) (aref *es-tkt-rights* (+ base j)))))
        (setq written (+ written 1))))
    (out-put out-raw 4 written))
  rc-ok)

(defmacro es-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-interface "nn::es::IActiveRightsContext" :prefix "si-es-iactiverig" :fallback "stub_ok")
(defipc-interface "nn::es::detail::IAsyncValue" :prefix "si-es-iasyncvalu" :fallback "stub_ok")
(defipc-alias "es" "nn::es::IETicketService")

(defipc-command "nn::es::IETicketService" 9 "CountCommonTicket"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (es-count-tkt 0)) rc-ok)

(defipc-command "nn::es::IETicketService" 10 "CountPersonalizedTicket"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (es-count-tkt 1)) rc-ok)

(defipc-command "nn::es::IETicketService" 11 "ListCommonTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (es-list-tkt 0 buf0 buf0-size out-raw))

(defipc-command "nn::es::IETicketService" 12 "ListPersonalizedTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (es-list-tkt 1 buf0 buf0-size out-raw))

(defipc-command "nn::es::IActiveRightsContext" 1 "Cmd1"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 2 "Cmd2"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 3 "Cmd3"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 4 "Cmd4"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 6 "Cmd6"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 7 "Cmd7"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 8 "Cmd8"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 9 "Cmd9"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 10 "Cmd10"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 11 "Cmd11"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 12 "Cmd12"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 13 "Cmd13"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 14 "Cmd14"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 15 "Cmd15"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 16 "Cmd16"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 17 "Cmd17"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 18 "Cmd18"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 19 "Cmd19"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 100 "Cmd100"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 101 "Cmd101"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 102 "Cmd102"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 200 "Cmd200"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 201 "Cmd201"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 202 "Cmd202"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (es-give-event *es-ev-202*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::es::IActiveRightsContext" 203 "Cmd203"
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 210 "Cmd210"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (es-give-event *es-ev-210*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::es::IActiveRightsContext" 211 "Cmd211"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 213 "Cmd213"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (es-give-event *es-ev-213*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::es::IActiveRightsContext" 214 "Cmd214"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (es-give-event *es-ev-214*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::es::IActiveRightsContext" 215 "Cmd215"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 216 "Cmd216"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (es-give-event *es-ev-216*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::es::IActiveRightsContext" 300 "Cmd300"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 900 "Cmd900"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 901 "Cmd901"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 1000 "Cmd1000"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 1001 "Cmd1001"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1 "ImportTicket"
  :buffers ((buf0 #x5) (buf1 #x5))
  (if (or (= buf0 0) (< buf0-size 16))
      rc-es-invalid-ticket
      (let* ((roff (if (>= buf0-size #x2B0) #x2A0 0))
             (pers (if (and (>= buf0-size #x2B0) (/= (wr64 (+ buf0 #x288)) 0)) 1 0))
             (existing (es-find-tkt (+ buf0 roff)))
             (slot (if (< existing es-tkt-max)
                       existing
                       (dotimes (i es-tkt-max es-tkt-max)
                         (when (= (aref *es-tkt-used* i) 0) (return i))))))
        (declare (type (unsigned-byte 32) roff pers existing slot))
        (if (= slot es-tkt-max)
            rc-out-of-resource
            (let ((n (min buf0-size es-tkt-data-max))
                  (base (* slot es-tkt-data-max))
                  (rbase (* slot 16)))
              (declare (type (unsigned-byte 32) n base rbase))
              (setf (aref *es-tkt-used* slot) 1
                    (aref *es-tkt-pers* slot) pers
                    (aref *es-tkt-size* slot) n
                    (aref *es-tkt-cert-size* slot) buf1-size)
              (dotimes (i 16) (setf (aref *es-tkt-rights* (+ rbase i)) (wr8 (+ buf0 roff i))))
              (dotimes (i n) (setf (aref *es-tkt-data* (+ base i)) (wr8 (+ buf0 i))))
              rc-ok)))))

(defipc-command "nn::es::IETicketService" 2 "ImportTicketCertificateSet"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 3 "DeleteTicket"
  :buffers ((buf0 #x5))
  (if (< buf0-size 16)
      rc-es-invalid-ticket
      (let ((slot (es-find-tkt buf0)))
        (if (= slot es-tkt-max)
            rc-es-rights-id-not-found
            (progn (setf (aref *es-tkt-used* slot) 0 (aref *es-tkt-size* slot) 0) rc-ok)))))

(defipc-command "nn::es::IETicketService" 5 "DeleteAllCommonTicket"
  (dotimes (i es-tkt-max)
    (when (and (= (aref *es-tkt-used* i) 1) (= (aref *es-tkt-pers* i) 0))
      (setf (aref *es-tkt-used* i) 0 (aref *es-tkt-size* i) 0)))
  rc-ok)

(defipc-command "nn::es::IETicketService" 6 "DeleteAllPersonalizedTicket"
  (dotimes (i es-tkt-max)
    (when (and (= (aref *es-tkt-used* i) 1) (= (aref *es-tkt-pers* i) 1))
      (setf (aref *es-tkt-used* i) 0 (aref *es-tkt-size* i) 0)))
  rc-ok)

(defipc-command "nn::es::IETicketService" 7 "DeleteAllPersonalizedTicketEx"
  :buffers ((buf0 #x5))
  (dotimes (i es-tkt-max)
    (when (and (= (aref *es-tkt-used* i) 1) (= (aref *es-tkt-pers* i) 1))
      (setf (aref *es-tkt-used* i) 0 (aref *es-tkt-size* i) 0)))
  rc-ok)

(defipc-command "nn::es::IETicketService" 13 "ListMissingPersonalizedTicket"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 14 "GetCommonTicketSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((slot (es-find-tkt in-raw 0)))
    (if (= slot es-tkt-max)
        (progn (out-put out-raw 8 0) rc-es-rights-id-not-found)
        (progn (out-put out-raw 8 (aref *es-tkt-size* slot)) rc-ok))))

(defipc-command "nn::es::IETicketService" 16 "GetCommonTicketData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (let ((slot (es-find-tkt in-raw 0)))
    (if (= slot es-tkt-max)
        (progn (out-put out-raw 8 0) rc-es-rights-id-not-found)
        (let ((n (min buf0-size (aref *es-tkt-size* slot)))
              (base (* slot es-tkt-data-max)))
          (dotimes (i n) (ww8 (+ buf0 i) (aref *es-tkt-data* (+ base i))))
          (out-put out-raw 8 n)
          rc-ok))))

(defipc-command "nn::es::IETicketService" 18 "OwnTicket"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 19 "GetTicketInfo"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 20 "ListLightTicketInfo"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 22 "GetCommonTicketAndCertificateSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (let ((slot (es-find-tkt in-raw 0)))
    (if (= slot es-tkt-max)
        (progn (sysh-zero-out out-raw 16) rc-es-rights-id-not-found)
        (progn
          (out-put out-raw 8 (aref *es-tkt-size* slot))
          (out-put (+ out-raw 8) 8 (aref *es-tkt-cert-size* slot))
          rc-ok))))

(defipc-command "nn::es::IETicketService" 23 "GetCommonTicketAndCertificateData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysmisc-zero-buf buf1 buf1-size)
  (let ((slot (es-find-tkt in-raw 0)))
    (if (= slot es-tkt-max)
        (progn (sysh-zero-out out-raw 16) rc-es-rights-id-not-found)
        (let ((n (min buf0-size (aref *es-tkt-size* slot)))
              (base (* slot es-tkt-data-max)))
          (dotimes (i n) (ww8 (+ buf0 i) (aref *es-tkt-data* (+ base i))))
          (out-put out-raw 8 n)
          (out-put (+ out-raw 8) 8 (min buf1-size (aref *es-tkt-cert-size* slot)))
          rc-ok))))

(defipc-command "nn::es::IETicketService" 24 "ImportPrepurchaseRecord"
  :buffers ((buf0 #x15))
  (if (< buf0-size 16)
      rc-es-invalid-ticket
      (let ((slot (dotimes (i es-pp-max es-pp-max)
                    (when (or (= (aref *es-pp-used* i) 0) (es-rights-match *es-pp-rights* i buf0))
                      (return i)))))
        (if (= slot es-pp-max)
            rc-out-of-resource
            (let ((rbase (* slot 16)))
              (setf (aref *es-pp-used* slot) 1
                    (aref *es-pp-naid* slot) (if (>= buf0-size 24) (wr64 (+ buf0 16)) 0))
              (dotimes (i 16) (setf (aref *es-pp-rights* (+ rbase i)) (wr8 (+ buf0 i))))
              rc-ok)))))

(defipc-command "nn::es::IETicketService" 25 "DeletePrepurchaseRecord"
  :buffers ((buf0 #x15))
  (if (< buf0-size 16)
      rc-es-invalid-ticket
      (dotimes (i es-pp-max rc-es-rights-id-not-found)
        (when (and (= (aref *es-pp-used* i) 1) (es-rights-match *es-pp-rights* i buf0))
          (setf (aref *es-pp-used* i) 0)
          (return rc-ok)))))

(defipc-command "nn::es::IETicketService" 26 "DeleteAllPrepurchaseRecord"
  (dotimes (i es-pp-max) (setf (aref *es-pp-used* i) 0 (aref *es-pp-naid* i) 0))
  rc-ok)

(defipc-command "nn::es::IETicketService" 27 "CountPrepurchaseRecord"
  :outs ((out-raw (bytes #x4 4)))
  (let ((n 0))
    (dotimes (i es-pp-max) (when (= (aref *es-pp-used* i) 1) (setq n (+ n 1))))
    (out-put out-raw 4 n))
  rc-ok)

(defipc-command "nn::es::IETicketService" 28 "ListPrepurchaseRecordRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((cap (floor buf0-size 16)) (written 0))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i es-pp-max)
      (when (and (= (aref *es-pp-used* i) 1) (< written cap))
        (let ((base (* i 16)) (dst (+ buf0 (* written 16))))
          (dotimes (j 16) (ww8 (+ dst j) (aref *es-pp-rights* (+ base j)))))
        (setq written (+ written 1))))
    (out-put out-raw 4 written))
  rc-ok)

(defipc-command "nn::es::IETicketService" 29 "ListPrepurchaseRecordInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 30 "CountTicket"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (es-count-tkt -1)) rc-ok)

(defipc-command "nn::es::IETicketService" 31 "ListTicketRightsIds"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (es-list-tkt -1 buf0 buf0-size out-raw))

(defipc-command "nn::es::IETicketService" 32 "CountPrepurchaseRecordEx"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((n 0))
    (dotimes (i es-pp-max) (when (= (aref *es-pp-used* i) 1) (setq n (+ n 1))))
    (out-put out-raw 4 n))
  rc-ok)

(defipc-command "nn::es::IETicketService" 34 "GetEncryptedTicketSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 35 "GetEncryptedTicketData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 37 "OwnTicket2"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 38 "OwnTicket3"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 39 "DeleteAllInactivePersonalizedTicket"
  rc-ok)

(defipc-command "nn::es::IETicketService" 40 "DeletePrepurchaseRecordByNintendoAccountId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::es::IETicketService" 101 "Cmd101"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 102 "Cmd102"
  rc-ok)

(defipc-command "nn::es::IETicketService" 103 "Cmd103"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 104 "Cmd104"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 105 "Cmd105"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 201 "Cmd201"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 202 "Cmd202"
  rc-ok)

(defipc-command "nn::es::IETicketService" 203 "Cmd203"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 204 "Cmd204"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 501 "Cmd501"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 502 "Cmd502"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 503 "GetTitleKey_503"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 504 "Cmd504"
  rc-ok)

(defipc-command "nn::es::IETicketService" 508 "Cmd508"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 509 "Cmd509"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 510 "Cmd510"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 511 "Cmd511"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1001 "Cmd1001"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::es::IETicketService" 1004 "Cmd1004"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1005 "Cmd1005"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1006 "Cmd1006"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1007 "Cmd1007"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1009 "Cmd1009"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1010 "Cmd1010"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1011 "Cmd1011"
  rc-ok)

(defipc-command "nn::es::IETicketService" 1012 "Cmd1012"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1013 "Cmd1013"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1014 "Cmd1014"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (es-give-event *es-ev-1014*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::es::IETicketService" 1015 "Cmd1015"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1017 "Cmd1017"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1018 "Cmd1018"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1019 "Cmd1019"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1020 "Cmd1020"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1021 "Cmd1021"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1022 "Cmd1022"
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 1023 "Cmd1023"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1024 "Cmd1024"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1025 "Cmd1025"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1026 "Cmd1026"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1027 "Cmd1027"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1029 "Cmd1029"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1030 "Cmd1030"
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5) (buf3 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1031 "Cmd1031"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x28 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::es::IETicketService" 1032 "Cmd1032"
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1033 "Cmd1033"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1034 "Cmd1034"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1035 "Cmd1035"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::es::IETicketService" 1036 "Cmd1036"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1037 "Cmd1037"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5) (buf3 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1038 "Cmd1038"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1501 "Cmd1501"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1502 "Cmd1502"
  :buffers ((buf0 #x16) (buf1 #x15) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1503 "Cmd1503"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1504 "Cmd1504"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1505 "Cmd1505"
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::es::IETicketService" 1506 "Cmd1506"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 1601 "Cmd1601"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1602 "Cmd1602"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1603 "Cmd1603"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1604 "Cmd1604"
  :buffers ((buf0 #x16) (buf1 #x15))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1605 "Cmd1605"
  :buffers ((buf0 #x16) (buf1 #x15))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1606 "Cmd1606"
  rc-ok)

(defipc-command "nn::es::IETicketService" 2000 "CreateActiveRightsContext"
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 2001 "Cmd2001"
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 2100 "Cmd2100"
  :outs ((out-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext") (out-obj1 "xspe::stub::IObject") (out-obj2 "xspe::stub::IObject") (out-obj3 "xspe::stub::IObject") (out-obj4 "xspe::stub::IObject") (out-obj5 "xspe::stub::IObject"))
  (sysh-zero-out out-raw 4) (si-seq (sysmisc-give out-obj0 "nn::es::IActiveRightsContext") (sysmisc-give out-obj1 "xspe::stub::IObject") (sysmisc-give out-obj2 "xspe::stub::IObject") (sysmisc-give out-obj3 "xspe::stub::IObject") (sysmisc-give out-obj4 "xspe::stub::IObject") (sysmisc-give out-obj5 "xspe::stub::IObject")))

(defipc-command "nn::es::IETicketService" 2501 "Cmd2501"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 2502 "Cmd2502"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (es-give-event *es-ev-2502*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::es::IETicketService" 2601 "Cmd2601"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 3001 "Cmd3001"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::detail::IAsyncValue" 0 "Cmd0"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::detail::IAsyncValue" 1 "Cmd1"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::detail::IAsyncValue" 2 "Cmd2"
  rc-ok)
