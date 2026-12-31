;;;; space.lisp - the address spaces of the hosts: what a process may not use, and what of the kit itself lies there.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The form is src/core/addrspace.lisp's; the sources are in docs/refs.md. A processor is not one host: three
;;;; systems on IA-32 leave a process three different spaces.

(in-package :core)

;; any host of 64-bit addresses with a dynamic C runtime / OS loader: the guest's space over a base register (:identity nil)
(defspace wide (:bits 64 :sum 2 :disp t :identity nil))

;; static xcc kits that control their own high-VA layout (no dynamic loader / shared libraries): identity mapping (:same)
;; is admissible when the guest's declared lines (plus trailing host guard page) miss the host's :kept regions and leave
;; room for :ours image/code.
;; [LNX-ASPACE] Linux x86-64 / ARM64 48-bit user VA: vm.mmap_min_addr (64 KiB), top guard page below TASK_SIZE_MAX, kernel half.
(defspace linux-x64-xcc (:bits 48 :page #x1000 :sum 2 :disp t :twice t :identity t)
  (null      #x000000000000 #x000000010000 :kept)
  (top-guard #x7FFFFFFFF000 #x000000001000 :kept)
  (kernel    #x800000000000 #x800000000000 :kept)
  (image     #x010000000000 #x24000000     :ours :align #x200000)
  (code      #x010040000000 #x08000000     :ours :align #x200000))

;; [OSGEN-FREEBSD] FreeBSD amd64 48-bit user VA: low guard, top guard page below VM_MAXUSER_ADDRESS, kernel half.
(defspace freebsd-x64-xcc (:bits 48 :page #x1000 :sum 2 :disp t :twice t :identity t)
  (null      #x000000000000 #x000000010000 :kept)
  (top-guard #x7FFFFFFFF000 #x000000001000 :kept)
  (kernel    #x800000000000 #x800000000000 :kept)
  (image     #x010000000000 #x24000000     :ours :align #x200000)
  (code      #x010040000000 #x08000000     :ours :align #x200000))

;; [LNX-ASPACE] Linux ARM64 48-bit user VA (4 KiB or 16 KiB host pages; gated on >= 48-bit host VA in guestspace.cmake).
(defspace linux-a64-xcc (:bits 48 :page #x4000 :sum 2 :disp t :twice t :identity t)
  (null      #x000000000000 #x000000010000 :kept)
  (top-guard #x7FFFFFFFC000 #x000000004000 :kept)
  (kernel    #x800000000000 #x800000000000 :kept)
  (image     #x010000000000 #x24000000     :ours :align #x200000)
  (code      #x010040000000 #x08000000     :ours :align #x200000))

;; [W32-9XSPACE] Windows x64 static xcc kit: 47-bit user VA, 64 KiB allocation granularity, KUSER_SHARED_DATA at
;; 0x7FFE0000, unmappable 64 KiB guard at [0x7FFF0000, 0x80000000), and top reserved bands [0x7FF800000000, 0x800000000000).
(defspace win64-xcc (:bits 47 :page #x10000 :sum 2 :disp t :twice t :identity t)
  (null         #x000000000000 #x000000010000 :kept)
  (kuser-shared #x00007FFE0000 #x000000010000 :kept)
  (win32-high   #x00007FFF0000 #x000000010000 :kept)
  (win64-guard  #x7FF800000000 #x000700000000 :kept)
  (win64-high   #x7FFF00000000 #x000100000000 :kept)
  (image        #x000140000000 #x24000000     :ours :align #x200000)
  (code         #x000164000000 #x08000000     :ours :align #x200000))

;; [LNX-ASPACE] A 32-bit process on Linux: 3 GiB under a 32-bit kernel, 4 GiB less 8 KiB under a 64-bit one; this
;; row holds for both. vm.mmap_min_addr is 65536 in the distributions' kernels. The loader, the libraries, the vDSO and
;; the stack come down from the top of the 3 GiB (from the top of the 4 where those are the process's). IMAGE is the most
;; a kit may be (its start says so when it is more): the PS3's largest, with the software rasterizer, is 551 MiB of .bss on
;; x86-64
(defspace linux-i386 (:bits 32 :sum 2 :disp t :twice t)
  (null    #x00000000 #x00010000 :kept)
  (libs    #xB0010000 #x0FFF0000 :kept)
  (kernel  #xC0000000 #x40000000 :kept)
  (image   nil        #x24000000 :ours :align #x10000)
  (code    nil        #x08000000 :ours :align #x10000))

;; [W32-9X] measured on Windows 98 SE, [W32-9XSPACE] the arenas: below 4 MiB nobody's, to 2 GiB the process's, to 3 the
;; shared arena, above it the system's. Of the shared arena 9 and A were free. A place is a multiple of 64 KiB. No kit
;; takes this row yet (#4415), so its IMAGE is not measured
(defspace win98 (:bits 32 :page #x10000 :sum 2 :disp t)
  (compat   #x00000000 #x00400000 :kept)
  (msvcrt   #x78000000 #x08000000 :kept)
  (shared-8 #x80000000 #x10000000 :kept)
  (shared-b #xB0000000 #x10000000 :kept)
  (system   #xC0000000 #x40000000 :kept)
  (image    nil        #x08000000 :ours)
  (code     nil        #x08000000 :ours))

;; tools/dosload/README.md: MS-DOS under XSPE.COM, which owns the MMU. It keeps its own above 2 GiB
(defspace xspe-com (:bits 32 :sum 2 :disp t :twice t)
  (loader  #x80000000 #x00400000 :kept)
  (image   #x80400000 #x0FC00000 :fixed)
  (log     #x90000000 #x10000000 :kept)
  (stack   #xA0000000 #x10000000 :kept)
  (code    #xB0000000 #x10000000 :fixed)
  (mapped  #xF0000000 #x10000000 :kept))
