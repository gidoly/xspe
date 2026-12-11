;;;; es.lisp - the IPC declarations of es's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::es::IActiveRightsContext" :fallback "stub_ok")
(defipc-interface "nn::es::IETicketService" :fallback "stub_ok")
(defipc-interface "nn::es::detail::IAsyncValue" :fallback "stub_ok")

(defipc-command "nn::es::IActiveRightsContext" 5 "Cmd5"
  :unserved t :nosig t :firmware "6.0.0-14.1.2")

(defipc-command "nn::es::IActiveRightsContext" 212 "Cmd212"
  :unserved t :nosig t :firmware "13.0.0-16.1.0")

(defipc-command "nn::es::IETicketService" 4 "DeletePersonalizedTicket"
  :unserved t :nosig t :firmware "1.0.0-13.2.1")

(defipc-command "nn::es::IETicketService" 8 "GetTitleKey"
  :unserved t :nosig t :firmware "2.0.0-5.1.0")

(defipc-command "nn::es::IETicketService" 9 "CountCommonTicket"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::es::IETicketService" 10 "CountPersonalizedTicket"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::es::IETicketService" 11 "ListCommonTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "ListCommonTicket 2.0.0-5.1.0; ListCommonTicketRightsIds 6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::es::IETicketService" 12 "ListPersonalizedTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "ListPersonalizedTicket 2.0.0-5.1.0; ListPersonalizedTicketRightsIds 6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::es::IETicketService" 15 "GetPersonalizedTicketSize"
  :unserved t :nosig t :firmware "2.0.0-4.1.0")

(defipc-command "nn::es::IETicketService" 17 "GetPersonalizedTicketData"
  :unserved t :nosig t :firmware "2.0.0-4.1.0")

(defipc-command "nn::es::IETicketService" 21 "SignData"
  :unserved t :nosig t :firmware "2.0.0-6.2.0")

(defipc-command "nn::es::IETicketService" 33 "ListPrepurchaseRecordRightsIdsEx"
  :unserved t :nosig t :firmware "5.0.0-6.2.0")

(defipc-command "nn::es::IETicketService" 36 "DeleteAllInactiveELicenseRequiredPersonalizedTicket"
  :unserved t :nosig t :firmware "6.0.0-12.1.0")

(defipc-command "nn::es::IETicketService" 1002 "Cmd1002"
  :unserved t :nosig t :firmware "6.0.0+")

(defipc-command "nn::es::IETicketService" 1003 "IAsyncValue"
  :unserved t :nosig t :firmware "6.0.0+")

(defipc-command "nn::es::IETicketService" 1016 "Cmd1016"
  :unserved t :nosig t :firmware "6.0.0+")

(defipc-command "nn::es::IETicketService" 1028 "Cmd1028"
  :unserved t :nosig t :firmware "18.0.0+")

(defipc-command "nn::es::IETicketService" 2002 "Cmd2002"
  :unserved t :nosig t :firmware "13.0.0-16.1.0")

(defipc-command "nn::es::IETicketService" 2003 "Cmd2003"
  :unserved t :nosig t :firmware "13.0.0-16.1.0")

(defipc-command "nn::es::IETicketService" 3002 "Cmd3002"
  :unserved t :nosig t :firmware "7.0.0-15.0.1")
