;;;; wchar.lisp - host-dependent WCHAR (wchar_t) layout check for Direct3D 12 structs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(format t "~D ~D ~D~%"
        (nth-value 0 (dx12-type-layout "WCHAR"))
        (dx12-sizeof D3D12_FEATURE_DATA_SHADERCACHE_ABI_SUPPORT)
        (dx12-offsetof D3D12_FEATURE_DATA_SHADERCACHE_ABI_SUPPORT :minimum-abi-support-version))
