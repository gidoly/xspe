;;;; files_vm_ldr.lisp - win32_5176: file data-loss fixes, transitive LoadLibrary,
;;;; unaligned VirtualAlloc(MEM_COMMIT), and CreateWindowEx(WS_POPUP) (Refs #5176).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.win32)

(defvar *t-fail* 0)
(defun t-check (what got want)
  (unless (eql got want)
    (incf *t-fail*)
    (format t "FAIL: ~A: got ~X, want ~X~%" what got want)))

(defun t-put-narrow (addr str)
  (dotimes (i (length str))
    (mem-write 8 (+ addr i) (char-code (char str i))))
  (mem-write 8 (+ addr (length str)) 0)
  addr)

(defun t-put-wide (addr str)
  (dotimes (i (length str))
    (mem-write 16 (+ addr (* 2 i)) (char-code (char str i)) :le))
  (mem-write 16 (+ addr (* 2 (length str))) 0 :le)
  addr)

(defun t-host-string (path)
  (let ((v (gethash path lib::*ref-host-files*)))
    (if (null v)
        nil
        (let ((s (make-string (length v))))
          (dotimes (i (length v) s)
            (setf (char s i) (code-char (aref v i))))))))

;; Initialize subsystems and seed synthetic C:\ drive at /jail/drive
(obj-reset)
(file-reset)
(vm-reset)
(stage-reset)
(pe-reset)
(wnd-reset)
(setf (isa.x86:x86-gsbase *cpu*) +teb-base+)
(mem-write 64 (+ +teb-base+ #x30) +teb-base+ :le)

(let ((prog "/jail/drive/app.exe"))
  (setq *prog-path* +buf-base+
        *prog-len* (length prog)
        *prog-dir-len* 11)
  (dotimes (i (length prog))
    (mem-write 8 (+ +buf-base+ i) (char-code (char prog i)))))

;;; ---- 1. MoveFileEx(a, a, REPLACE_EXISTING) preserves content -------------------

(lib:ref-host-file-put "/jail/drive/same.txt" (map 'vector #'char-code "KEEP-ME-MOVE"))
(let ((w1 #x240000) (w2 #x240200) (w3 #x240300) (w4 #x240380))
  (t-put-wide w1 "C:\\same.txt")
  (t-put-wide w2 "c:/SAME.TXT")
  (t-put-wide w3 "\\\\?\\C:\\same.txt")
  (t-put-wide w4 "C:\\sub\\..\\same.txt")
  (t-check "MoveFileEx same exact" (kb-move-file-w w1 w1 1) 1)
  (t-check "MoveFileEx same exact content"
           (if (string= (t-host-string "/jail/drive/same.txt") "KEEP-ME-MOVE") 1 0) 1)
  (t-check "MoveFileEx same diff case/slash" (kb-move-file-w w1 w2 1) 1)
  (t-check "MoveFileEx same diff case content"
           (if (string= (t-host-string "/jail/drive/same.txt") "KEEP-ME-MOVE") 1 0) 1)
  (t-check "MoveFileEx same \\\\?\\ prefix alias" (kb-move-file-w w1 w3 1) 1)
  (t-check "MoveFileEx same \\\\?\\ prefix content"
           (if (string= (t-host-string "/jail/drive/same.txt") "KEEP-ME-MOVE") 1 0) 1)
  (t-check "MoveFileEx same dotdot alias" (kb-move-file-w w1 w4 1) 1)
  (t-check "MoveFileEx same dotdot content"
           (if (string= (t-host-string "/jail/drive/same.txt") "KEEP-ME-MOVE") 1 0) 1))

;;; ---- 2. rename(a, a) preserves content; rename(a, existing) -> EEXIST ----------

(lib:ref-host-file-put "/jail/drive/rsrc.txt" (map 'vector #'char-code "SRC-DATA"))
(lib:ref-host-file-put "/jail/drive/rdst.txt" (map 'vector #'char-code "DST-DATA"))
(let ((p1 #x240400) (p2 #x240600) (p3 #x240800))
  (t-put-narrow p1 "C:\\rsrc.txt")
  (t-put-narrow p2 "c:/RSRC.TXT")
  (t-put-narrow p3 "C:\\rdst.txt")
  (t-check "rename self exact" (crt-rename p1 p1 0) 0)
  (t-check "rename self exact content"
           (if (string= (t-host-string "/jail/drive/rsrc.txt") "SRC-DATA") 1 0) 1)
  (t-check "rename self case-insensitive" (crt-rename p1 p2 0) 0)
  (t-check "rename self case content"
           (if (string= (t-host-string "/jail/drive/rsrc.txt") "SRC-DATA") 1 0) 1)
  (crt-set-errno 0)
  (t-check "rename onto existing fails" (crt-rename p1 p3 0) (wrap 64 -1))
  (t-check "rename onto existing errno EEXIST" (crt-get-errno) +crt-eexist+)
  (t-check "rename onto existing preserves src"
           (if (string= (t-host-string "/jail/drive/rsrc.txt") "SRC-DATA") 1 0) 1)
  (t-check "rename onto existing preserves dst"
           (if (string= (t-host-string "/jail/drive/rdst.txt") "DST-DATA") 1 0) 1))

;;; ---- 3. WriteFile access check, FILE_APPEND_DATA, SetEndOfFile shrink ----------

(lib:ref-host-file-put "/jail/drive/rwtest.txt" (map 'vector #'char-code "HELLO"))
(let ((wp #x240A00) (wbuf #x240C00) (cnt #x240E00))
  (t-put-wide wp "C:\\rwtest.txt")
  (t-put-narrow wbuf "WORLD")
  ;; Open read-only (GENERIC_READ = #x80000000): WriteFile must fail with ERROR_ACCESS_DENIED (5)
  (let ((hro (kb-create-file-w wp #x80000000 7 3 0)))
    (t-check "open ro handle valid" (if (/= hro #xFFFFFFFFFFFFFFFF) 1 0) 1)
    (w32-set-last-error 0)
    (t-check "WriteFile on ro fails" (kb-write-file hro wbuf 5 cnt 0) 0)
    (t-check "WriteFile on ro ERROR_ACCESS_DENIED" (w32-get-last-error) 5)
    (t-check "WriteFile on ro preserves content"
             (if (string= (t-host-string "/jail/drive/rwtest.txt") "HELLO") 1 0) 1)
    (obj-close hro))
  ;; Open append-only (FILE_APPEND_DATA = 4): WriteFile appends to EOF even when pos == 0
  (let ((happ (kb-create-file-w wp 4 7 3 0)))
    (t-check "open append handle valid" (if (/= happ #xFFFFFFFFFFFFFFFF) 1 0) 1)
    (t-check "WriteFile append succeeds" (kb-write-file happ wbuf 5 cnt 0) 1)
    (t-check "WriteFile append count" (mem-read 32 cnt :le) 5)
    (t-check "WriteFile append content"
             (if (string= (t-host-string "/jail/drive/rwtest.txt") "HELLOWORLD") 1 0) 1)
    (t-check "WriteFile append pos" (aref *fo-pos* (file-of happ)) 10)
    ;; SetEndOfFile on append-only handle (no FILE_WRITE_DATA) must fail with ERROR_ACCESS_DENIED (5)
    (w32-set-last-error 0)
    (t-check "SetEndOfFile on append-only fails" (kb-set-eof happ) 0)
    (t-check "SetEndOfFile on append-only ERROR_ACCESS_DENIED" (w32-get-last-error) 5)
    (obj-close happ))
  ;; SetEndOfFile shrinks file (small <= 16 KiB) + FILE_WRITE_TO_END_OF_FILE (-1) appends to EOF
  (let ((hrw (kb-create-file-w wp #xC0000000 7 3 0))
        (eof-off #x240E10)
        (io #x240E20))
    (t-check "open rw handle valid" (if (/= hrw #xFFFFFFFFFFFFFFFF) 1 0) 1)
    (mem-write 64 eof-off #xFFFFFFFFFFFFFFFF :le)
    (t-check "NtWriteFile FILE_WRITE_TO_END_OF_FILE" (file-io hrw 0 io wbuf 2 eof-off 1) 0)
    (t-check "FILE_WRITE_TO_END_OF_FILE content"
             (if (string= (t-host-string "/jail/drive/rwtest.txt") "HELLOWORLDWO") 1 0) 1)
    (t-check "seek to 4" (kb-set-file-pointer-ex hrw 4 0 0) 1)
    (t-check "SetEndOfFile shrink to 4" (kb-set-eof hrw) 1)
    (t-check "SetEndOfFile shrunk content"
             (if (string= (t-host-string "/jail/drive/rwtest.txt") "HELL") 1 0) 1)
    (t-check "seek to 0" (kb-set-file-pointer-ex hrw 0 0 0) 1)
    (t-check "SetEndOfFile shrink to 0" (kb-set-eof hrw) 1)
    (t-check "SetEndOfFile shrunk to 0 len"
             (length (gethash "/jail/drive/rwtest.txt" lib::*ref-host-files*)) 0)
    (obj-close hrw)))

;; SetEndOfFile shrinks a larger file (> 16 KiB: 20 KiB -> 17 KiB) without clobbering pre-existing .~trunc0
(let ((big (make-array 20480 :element-type '(unsigned-byte 8))))
  (dotimes (i 20480) (setf (aref big i) (logand i #xFF)))
  (lib:ref-host-file-put "/jail/drive/big.bin" big)
  (lib:ref-host-file-put "/jail/drive/big.bin.~trunc0" (map 'vector #'char-code "KEEP-TRUNC0"))
  (let ((wp #x240A00))
    (t-put-wide wp "C:\\big.bin")
    (let ((hrw (kb-create-file-w wp #xC0000000 7 3 0)))
      (t-check "big seek to 17408" (kb-set-file-pointer-ex hrw 17408 0 0) 1)
      (t-check "big SetEndOfFile shrink" (kb-set-eof hrw) 1)
      (let ((got (gethash "/jail/drive/big.bin" lib::*ref-host-files*)))
        (t-check "big shrunk len" (length got) 17408)
        (t-check "big byte 0" (aref got 0) 0)
        (t-check "big byte 17407" (aref got 17407) (logand 17407 #xFF)))
      (t-check "big pre-existing .~trunc0 untouched"
               (if (string= (t-host-string "/jail/drive/big.bin.~trunc0") "KEEP-TRUNC0") 1 0) 1)
      (obj-close hrw))))

;;; ---- 4. Unaligned VirtualAlloc(MEM_COMMIT) commits both pages ------------------

(let ((ret #x241000) (szp #x241008))
  ;; Reserve 64 KiB
  (mem-write 64 ret 0 :le)
  (mem-write 64 szp #x10000 :le)
  (t-check "VirtualAlloc MEM_RESERVE" (vm-allocate ret szp 0 +vm-reserve-flag+ 4) 0)
  (let ((base (mem-read 64 ret :le)))
    (t-check "reserve base nonzero" (if (/= base 0) 1 0) 1)
    ;; Commit at unaligned base + 0xF00 with size 0x200 -> crosses into second page
    (mem-write 64 ret (+ base #xF00) :le)
    (mem-write 64 szp #x200 :le)
    (t-check "VirtualAlloc unaligned MEM_COMMIT" (vm-allocate ret szp 0 +vm-commit-flag+ 4) 0)
    (t-check "unaligned commit returned base" (mem-read 64 ret :le) base)
    (t-check "unaligned commit returned size 2 pages" (mem-read 64 szp :le) #x2000)
    (t-check "unaligned commit page 0 committed" (if (vm-committed-p base #x1000) 1 0) 1)
    (t-check "unaligned commit page 1 committed" (if (vm-committed-p (+ base #x1000) #x1000) 1 0) 1)
    (t-check "unaligned commit page 2 still reserved" (if (vm-committed-p (+ base #x2000) #x1000) 1 0) 0)
    ;; Overflow / above +vm-hi+ guard in vm-allocate-at (both req == 0 and req != 0)
    (mem-write 64 ret 0 :le)
    (mem-write 64 szp #xFFFFFFFFFFFFFFFF :le)
    (t-check "VirtualAlloc req=0 u64 wraparound rejected"
             (vm-allocate ret szp 0 +vm-reserve-flag+ 4) +status-invalid-parameter+)
    (mem-write 64 ret base :le)
    (mem-write 64 szp #xFFFFFFFFFFFFFFFF :le)
    (t-check "VirtualAlloc req!=0 u64 wraparound rejected"
             (vm-allocate ret szp 0 +vm-commit-flag+ 4) +status-invalid-parameter+)
    ;; Unaligned MEM_RESERVE at (base + 0x20000 + 0xF00) with size 0x200 reserves 2 pages from gran-aligned base
    (let ((rbase (+ base #x20000)))
      (mem-write 64 ret (+ rbase #xF00) :le)
      (mem-write 64 szp #x200 :le)
      (t-check "VirtualAlloc unaligned MEM_RESERVE" (vm-allocate ret szp 0 +vm-reserve-flag+ 4) 0)
      (t-check "unaligned reserve returned base" (mem-read 64 ret :le) rbase)
      (t-check "unaligned reserve returned size 2 pages" (mem-read 64 szp :le) #x2000))))

;;; ---- 5. CreateWindowEx with WS_POPUP and no parent -----------------------------

(let ((cls-buf #x241100) (cls-us #x241160) (wnd-buf #x241180) (wnd-us #x2411E0) (wcx #x241200))
  (t-put-wide cls-buf "TestPopupCls")
  (ustr-set cls-us cls-buf (* 2 12))
  (t-put-wide wnd-buf "PopupWin")
  (ustr-set wnd-us wnd-buf (* 2 8))
  ;; Register class (WNDCLASSEXW: cbSize=80 at +0, lpfnWndProc at +8, hInstance at +24)
  (guest-zero wcx 80)
  (mem-write 32 wcx 80 :le)
  (mem-write 64 (+ wcx 8) #x140001000 :le)
  (mem-write 64 (+ wcx 24) #x140000000 :le)
  (let ((atom (wnd-register wcx cls-us cls-us 0 0 0)))
    (t-check "register class atom nonzero" (if (/= atom 0) 1 0) 1))
  ;; WS_POPUP with hwndParent == 0 must succeed
  (let ((hp (wnd-create 0 +wnd-ws-popup+ cls-us wnd-us 0 0 320 240 0 0 #x140000000 #x140000000 0)))
    (t-check "CreateWindowEx WS_POPUP no parent succeeds" (if (/= hp 0) 1 0) 1)
    (when (/= hp 0)
      (let ((s (wnd-slot hp)))
        (t-check "WS_POPUP parent is desktop" (aref *wn-parent* s) +wnd-desktop+)
        (t-check "WS_POPUP owner is 0" (aref *wn-owner* s) 0)))
    ;; WS_POPUP with non-zero hwndParent sets owner, not child parent
    (let ((ho (wnd-create 0 +wnd-ws-popup+ cls-us wnd-us 0 0 160 120 hp 0 #x140000000 #x140000000 0)))
      (t-check "CreateWindowEx WS_POPUP with owner succeeds" (if (/= ho 0) 1 0) 1)
      (when (/= ho 0)
        (let ((s (wnd-slot ho)))
          (t-check "WS_POPUP owned parent is desktop" (aref *wn-parent* s) +wnd-desktop+)
          (t-check "WS_POPUP owned owner is hp" (aref *wn-owner* s) hp)))))
  ;; WS_CHILD with hwndParent == 0 must still fail with ERROR_TLW_WITH_WSCHILD (1406)
  (wnd-err 0)
  (let ((hc (wnd-create 0 +wnd-ws-child+ cls-us wnd-us 0 0 100 100 0 0 #x140000000 #x140000000 0)))
    (t-check "CreateWindowEx WS_CHILD no parent fails" hc 0)
    (t-check "CreateWindowEx WS_CHILD no parent err 1406" *wnd-last-error* +wnd-err-tlw-with-wschild+)))

;;; ---- 6. Transitive LoadLibrary links and attaches in bottom-up order -----------

(defun t-wr16 (v off val)
  (setf (aref v off) (logand val #xFF)
        (aref v (+ off 1)) (logand (ash val -8) #xFF)))

(defun t-wr32 (v off val)
  (dotimes (i 4)
    (setf (aref v (+ off i)) (logand (ash val (* -8 i)) #xFF))))

(defun t-wr64 (v off val)
  (dotimes (i 8)
    (setf (aref v (+ off i)) (logand (ash val (* -8 i)) #xFF))))

(defun t-wrstr (v off str)
  (dotimes (i (length str))
    (setf (aref v (+ off i)) (char-code (char str i))))
  (setf (aref v (+ off (length str))) 0))

(defun t-make-dll (img-base export-p import-dep-p)
  (let ((v (make-array #x1400 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; DOS header
    (t-wr16 v 0 #x5A4D)
    (t-wr32 v #x3C #x80)
    ;; PE signature
    (t-wr32 v #x80 #x00004550)
    ;; COFF header at 0x84
    (t-wr16 v #x84 #x8664)          ; AMD64
    (t-wr16 v #x86 1)               ; 1 section
    (t-wr16 v #x94 #xF0)            ; SizeOfOptionalHeader
    (t-wr16 v #x96 #x2022)          ; EXECUTABLE | LARGE_ADDRESS | DLL
    ;; PE32+ Optional header at 0x98
    (t-wr16 v #x98 #x20B)           ; PE32+
    (t-wr32 v (+ #x98 16) #x1000)   ; AddressOfEntryPoint
    (t-wr64 v (+ #x98 24) img-base) ; ImageBase
    (t-wr32 v (+ #x98 32) #x1000)   ; SectionAlignment
    (t-wr32 v (+ #x98 36) #x200)    ; FileAlignment
    (t-wr32 v (+ #x98 56) #x2000)   ; SizeOfImage
    (t-wr32 v (+ #x98 60) #x400)    ; SizeOfHeaders
    (t-wr32 v (+ #x98 108) 16)      ; NumberOfRvaAndSizes
    (when export-p
      (t-wr32 v (+ #x98 112) #x1100) ; Export dir RVA
      (t-wr32 v (+ #x98 116) #x60))  ; Export dir Size
    (when import-dep-p
      (t-wr32 v (+ #x98 120) #x1200) ; Import dir RVA
      (t-wr32 v (+ #x98 124) 40))    ; Import dir Size
    ;; Section header .text at 0x188
    (t-wrstr v #x188 ".text")
    (t-wr32 v (+ #x188 8) #x1000)   ; VirtualSize
    (t-wr32 v (+ #x188 12) #x1000)  ; VirtualAddress
    (t-wr32 v (+ #x188 16) #x1000)  ; SizeOfRawData
    (t-wr32 v (+ #x188 20) #x400)   ; PointerToRawData
    (t-wr32 v (+ #x188 36) #x60000020)
    ;; .text raw data at 0x400 (RVA 0x1000)
    (setf (aref v #x400) #xC3)
    (when export-p
      ;; Export directory at RVA 0x1100 (file 0x500)
      (t-wr32 v (+ #x500 16) 1)       ; Base
      (t-wr32 v (+ #x500 20) 1)       ; NumberOfFunctions
      (t-wr32 v (+ #x500 24) 1)       ; NumberOfNames
      (t-wr32 v (+ #x500 28) #x1140)  ; AddressOfFunctions
      (t-wr32 v (+ #x500 32) #x1144)  ; AddressOfNames
      (t-wr32 v (+ #x500 36) #x1148)  ; AddressOfNameOrdinals
      (t-wr32 v #x540 #x1010)         ; dep_fn RVA
      (t-wr32 v #x544 #x1150)         ; name RVA
      (t-wr16 v #x548 0)              ; ordinal 0
      (t-wrstr v #x550 "dep_fn"))
    (when import-dep-p
      ;; Import directory at RVA 0x1200 (file 0x600)
      (t-wr32 v (+ #x600 0) #x1240)   ; OriginalFirstThunk (ILT)
      (t-wr32 v (+ #x600 12) #x1260)  ; Name
      (t-wr32 v (+ #x600 16) #x1250)  ; FirstThunk (IAT)
      (t-wr64 v #x640 #x1270)         ; ILT[0] (ILT[1] at 0x648 is 0)
      (t-wr64 v #x650 #x1270)         ; IAT[0] (IAT[1] at 0x658 is 0)
      (t-wrstr v #x660 "dep.dll")
      (t-wr16 v #x670 0)              ; Hint
      (t-wrstr v #x672 "dep_fn"))
    v))

(defvar *t-attach-bases* nil)
(defun guest-call (entry a1 a2 a3 a4)
  (declare (ignore entry a3 a4))
  (when (= a2 1)
    (push a1 *t-attach-bases*))
  1)

(lib:ref-host-file-put "/jail/drive/dep.dll" (t-make-dll #x00600000 t nil))
(lib:ref-host-file-put "/jail/drive/top.dll" (t-make-dll #x00500000 nil t))

(let ((name-a #x241400))
  (t-put-narrow name-a "top.dll")
  (let ((top-base (kb-find-or-vdll-a name-a 1)))
    (t-check "LoadLibrary top.dll base nonzero" (if (/= top-base 0) 1 0) 1)
    (t-check "LoadLibrary loaded both modules" *mod-count* 2)
    (let ((dep-base (aref *mod-base* 1)))
      (t-check "LoadLibrary dep.dll base nonzero" (if (/= dep-base 0) 1 0) 1)
      ;; top.dll IAT[0] at RVA 0x1250 must be bound to dep.dll!dep_fn (dep-base + 0x1010)
      (t-check "LoadLibrary top.dll IAT bound to dep_fn"
               (mem-read 64 (+ top-base #x1250) :le) (+ dep-base #x1010))
      ;; Attach order (bottom-up): dep.dll first, then top.dll
      (let ((order (nreverse *t-attach-bases*)))
        (t-check "LoadLibrary attach count" (length order) 2)
        (t-check "LoadLibrary attach 0 is dep.dll" (first order) dep-base)
        (t-check "LoadLibrary attach 1 is top.dll" (second order) top-base)))))

(if (= *t-fail* 0)
    (format t "PASS: win32 5176 files/vm/wnd/ldr~%")
    (format t "~D failed~%" *t-fail*))
