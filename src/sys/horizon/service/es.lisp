;;;; es.lisp - Horizon es IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for es promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::es::IActiveRightsContext" :prefix "si-es-iactiverig" :fallback "stub_ok")
(defipc-interface "nn::es::detail::IAsyncValue" :prefix "si-es-iasyncvalu" :fallback "stub_ok")

(defipc-command "nn::es::IETicketService" 9 "CountCommonTicket"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::es::IETicketService" 10 "CountPersonalizedTicket"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::es::IETicketService" 11 "ListCommonTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::es::IETicketService" 12 "ListPersonalizedTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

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
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 203 "Cmd203"
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 210 "Cmd210"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 211 "Cmd211"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 213 "Cmd213"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 214 "Cmd214"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 215 "Cmd215"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 216 "Cmd216"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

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
  rc-ok)

(defipc-command "nn::es::IETicketService" 2 "ImportTicketCertificateSet"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 3 "DeleteTicket"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 5 "DeleteAllCommonTicket"
  rc-ok)

(defipc-command "nn::es::IETicketService" 6 "DeleteAllPersonalizedTicket"
  rc-ok)

(defipc-command "nn::es::IETicketService" 7 "DeleteAllPersonalizedTicketEx"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 13 "ListMissingPersonalizedTicket"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 14 "GetCommonTicketSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 16 "GetCommonTicketData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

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
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 23 "GetCommonTicketAndCertificateData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 24 "ImportPrepurchaseRecord"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IETicketService" 25 "DeletePrepurchaseRecord"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IETicketService" 26 "DeleteAllPrepurchaseRecord"
  rc-ok)

(defipc-command "nn::es::IETicketService" 27 "CountPrepurchaseRecord"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 28 "ListPrepurchaseRecordRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 29 "ListPrepurchaseRecordInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 30 "CountTicket"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 31 "ListTicketRightsIds"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 32 "CountPrepurchaseRecordEx"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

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
  (sysmisc-event out-handle0 0))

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
  (sysmisc-event out-handle0 0))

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
