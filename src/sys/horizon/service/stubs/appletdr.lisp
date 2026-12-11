;;;; appletdr.lisp - the IPC declarations of appletdraw's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::appletdraw::sfif::IAppletRoot" :services ("adraw:a") :fallback "stub_ok") ; ounceOnly
(defipc-interface "nn::appletdraw::sfif::IAppletSession" :fallback "stub_ok")
(defipc-interface "nn::appletdraw::sfif::IResourceSession" :fallback "stub_ok")

(defipc-command "nn::appletdraw::sfif::IAppletRoot" 1 "OpenResourceSession"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::appletdraw::sfif::IResourceSession"))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletRoot" 2 "OpenAppletSession"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::appletdraw::sfif::IAppletSession"))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 1 "Ping"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 2 "GetEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 3 "Cmd3"
  :handles ((handle0 copy))
  :unserved t :firmware "20.1.1+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 11 "Cmd11"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 12 "Cmd12"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 13 "Cmd13"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 15 "Cmd15"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #xC 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 16 "Cmd16"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "20.1.1+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 17 "Cmd17"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "20.1.1+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 18 "Cmd18"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "20.1.1+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 19 "Cmd19"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "20.1.1+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 21 "Cmd21"
  :outs ((out-raw (bytes #x40 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 22 "Cmd22"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 23 "Cmd23"
  :outs ((out-raw (bytes #xC8 8)))
  :unserved t :firmware "20.1.1+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 24 "Cmd24"
  :buffers ((buf0 #x16))
  :unserved t :firmware "20.1.1+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 31 "GetFrameBufferInfo"
  :outs ((out-raw (bytes #x28 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8001 "GetFrameBufferInfoForDebug"
  :outs ((out-raw (bytes #x28 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8003 "Cmd8003"
  :unserved t :nosig t :firmware "19.0.0-19.1.0")

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8004 "Cmd8004"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IResourceSession" 1 "Ping"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IResourceSession" 10 "Cmd10"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::appletdraw::sfif::IResourceSession" 11 "Cmd11"
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")
