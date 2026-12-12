;; Wave 4 Switch 1 Horizon regression tests: codemem, shmem, svc_extra, libcfmt, prepo, alloc.
(in-package :sys.horizon.nn)

(defparameter *w4-fails* 0)

(defun w4-check (label got expected)
  (let ((ok (equal got expected)))
    (format t "~48A ~S~:[  FAIL (want ~S)~;~]~%" label got ok expected)
    (unless ok (incf *w4-fails*))))

(defun w4-put-cstr (addr s)
  (dotimes (i (length s)) (ww8 (+ addr i) (char-code (char s i))))
  (ww8 (+ addr (length s)) 0))

(defun w4-get-cstr (addr)
  (map 'string #'code-char
       (loop for i below 256 for c = (wr8 (+ addr i)) until (= c 0) collect c)))

(defun w4-find-svc (name)
  (loop for nr from 0 below #xC0
        for d = (sys.horizon::svc-decl nr)
        when (and d (string= (third d) name))
        return nr))

(defun w4-svc (cpu name &optional (x0 0) (x1 0) (x2 0) (x3 0) (x4 0))
  (let ((nr (w4-find-svc name))
        (x (a64-x cpu)))
    (setf (aref x 0) (logand x0 #xFFFFFFFFFFFFFFFF)
          (aref x 1) (logand x1 #xFFFFFFFFFFFFFFFF)
          (aref x 2) (logand x2 #xFFFFFFFFFFFFFFFF)
          (aref x 3) (logand x3 #xFFFFFFFFFFFFFFFF)
          (aref x 4) (logand x4 #xFFFFFFFFFFFFFFFF))
    (sys.horizon.kernel:svc-dispatch cpu nr)
    (values (aref x 0) (aref x 1) (aref x 2))))

;; Minimal A64 instruction encoders (unsigned 32-bit words)
(defun a64-u26 (imm) (logand imm #x3FFFFFF))
(defun a64-b (pc target) (logior #x14000000 (a64-u26 (ash (- target pc) -2))))
(defun a64-bl (pc target) (logior #x94000000 (a64-u26 (ash (- target pc) -2))))
(defun a64-beq (pc target) (logior #x54000000 (ash (logand (ash (- target pc) -2) #x7FFFF) 5)))
(defun a64-cbnz (rt pc target) (logior #xB5000000 (ash (logand (ash (- target pc) -2) #x7FFFF) 5) (logand rt 31)))
(defun a64-adrp (rd pc target)
  (let* ((delta (- (logand target (lognot #xFFF)) (logand pc (lognot #xFFF))))
         (pages (ash delta -12))
         (lo (logand pages 3))
         (hi (logand (ash pages -2) #x7FFFF)))
    (logior #x90000000 (ash lo 29) (ash hi 5) (logand rd 31))))
(defun a64-add-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash (logand rn 31) 5) (logand rd 31)))
(defun a64-ldr-x (rt rn byte-off)
  (logior #xF9400000 (ash (logand (ash byte-off -3) #xFFF) 10) (ash (logand rn 31) 5) (logand rt 31)))
(defun a64-br (rn) (logior #xD61F0000 (ash (logand rn 31) 5)))
(defun a64-blr (rn) (logior #xD63F0000 (ash (logand rn 31) 5)))
(defun a64-ret () #xD65F03C0)
(defun a64-movz-w (rd imm16) (logior #x52800000 (ash (logand imm16 #xFFFF) 5) (logand rd 31)))

;; ============================================================
;; 1. Kernel: codemem, shmem, svc_extra
;; ============================================================
(kernel-reset)
(sys.horizon.kernel::vm-boot sys.horizon::+code-base+)
(sys.horizon.kernel:pl-reset)
(setf (aref *k-handle* 0) #x00001001
      (aref sys.horizon.kernel::*k-cpu* 0) (make-a64))
(let* ((cpu (aref sys.horizon.kernel::*k-cpu* 0))
       (self-proc #xFFFF8001))
  (multiple-value-bind (rc-heap heap-base) (w4-svc cpu "SetHeapSize" 0 #x200000)
    (w4-check "svc SetHeapSize(2 MiB) rc" rc-heap 0)

    ;; 1a. CreateCodeMemory + ControlCodeMemory + SetProcessMemoryPermission
    ;; SetMemoryAttribute uncached lock prevents CreateCodeMemory on locked source, then cleared allows it
    (let ((src1 (+ heap-base #x10000))
          (src2 (+ heap-base #x20000)))
      (w4-check "svc SetMemoryAttribute uncached rc"
                (w4-svc cpu "SetMemoryAttribute" src1 #x2000 #x8 #x8) 0)
      (w4-check "svc CreateCodeMemory on uncached source rc"
                (w4-svc cpu "CreateCodeMemory" 0 src1 #x2000)
                sys.horizon.kernel:rc-invalid-current-memory)
      (w4-check "svc SetMemoryAttribute clear uncached rc"
                (w4-svc cpu "SetMemoryAttribute" src1 #x2000 #x8 0) 0)

      (multiple-value-bind (rc-cm cm-h) (w4-svc cpu "CreateCodeMemory" 0 src2 #x2000)
        (w4-check "svc CreateCodeMemory rc" rc-cm 0)
        ;; MapToOwner (op=0, perm=RW=3) at #x20000000
        (w4-check "svc ControlCodeMemory MapToOwner rc"
                  (w4-svc cpu "ControlCodeMemory" cm-h 0 #x20000000 #x2000 3) 0)
        ;; MapToSlave (op=1, perm=RX=5) at #x20100000
        (w4-check "svc ControlCodeMemory MapToSlave rc"
                  (w4-svc cpu "ControlCodeMemory" cm-h 1 #x20100000 #x2000 5) 0)
        ;; SetProcessMemoryPermission: refuse execute-alone (4), write-alone (2), w+x (6)
        (w4-check "svc SetProcessMemoryPermission(X=4) rc"
                  (w4-svc cpu "SetProcessMemoryPermission" self-proc #x20100000 #x1000 4)
                  sys.horizon.kernel:rc-invalid-new-memory-permission)
        (w4-check "svc SetProcessMemoryPermission(W=2) rc"
                  (w4-svc cpu "SetProcessMemoryPermission" self-proc #x20100000 #x1000 2)
                  sys.horizon.kernel:rc-invalid-new-memory-permission)
        (w4-check "svc SetProcessMemoryPermission(WX=6) rc"
                  (w4-svc cpu "SetProcessMemoryPermission" self-proc #x20100000 #x1000 6)
                  sys.horizon.kernel:rc-invalid-new-memory-permission)
        ;; Valid RX (5) on code view (cm-map-code creates ms-alias-code; ControlCodeMemory MapToSlave is AliasCodeData/CodeOut)
        (let ((cv-src #x18000000)
              (cv-dst #x22000000))
          (sys.horizon.kernel:vm-alloc-map cv-src #x200000)
          (w4-check "cm-map-code 3 pages rc"
                    (sys.horizon.kernel:cm-map-code cv-dst cv-src #x3000) 0)
          (w4-check "svc SetProcessMemoryPermission(RX=5) on code view rc"
                    (w4-svc cpu "SetProcessMemoryPermission" self-proc cv-dst #x1000 5) 0)
          ;; Partial middle unmap splits/shrinks cleanly
          (w4-check "cm-unmap-code middle page rc"
                    (sys.horizon.kernel:cm-unmap-code (+ cv-dst #x1000) (+ cv-src #x1000) #x1000) 0)
          (w4-check "cm-set-code-perm split first page rc"
                    (sys.horizon.kernel:cm-set-code-perm cv-dst #x1000 sys.horizon.kernel:perm-r) 0)
          (w4-check "cm-set-code-perm split last page rc"
                    (sys.horizon.kernel:cm-set-code-perm (+ cv-dst #x2000) #x1000 sys.horizon.kernel:perm-r) 0)
          (sys.horizon.kernel:cm-unmap-code cv-dst cv-src #x1000)
          (sys.horizon.kernel:cm-unmap-code (+ cv-dst #x2000) (+ cv-src #x2000) #x1000)
          ;; Stale code view pruning: create > cv-max views then free underlying page via vm-change
          (let ((ok t))
            (dotimes (i 140)
              (let ((s (+ cv-src (* (+ 4 i) #x1000)))
                    (d (+ #x24000000 (* i #x2000))))
                (when (/= (sys.horizon.kernel:cm-map-code d s #x1000) 0)
                  (setq ok nil))
                ;; Free underlying page without calling cm-unmap-code so the code-view slot goes stale
                (sys.horizon.kernel::vm-change d #x1000 7 0 0 0 0)))
            (w4-check "cv-views-prune across 140 stale views" ok t)))
        ;; Non-code region (free ASLR) refused
        (w4-check "svc SetProcessMemoryPermission on free addr rc"
                  (w4-svc cpu "SetProcessMemoryPermission" self-proc #x28000000 #x1000 5)
                  sys.horizon.kernel:rc-invalid-current-memory)
        ;; Clean up ControlCodeMemory mappings and handle
        (w4-check "svc ControlCodeMemory UnmapFromSlave rc"
                  (w4-svc cpu "ControlCodeMemory" cm-h 3 #x20100000 #x2000 0) 0)
        (w4-check "svc ControlCodeMemory UnmapFromOwner rc"
                  (w4-svc cpu "ControlCodeMemory" cm-h 2 #x20000000 #x2000 0) 0)
        (w4-svc cpu "CloseHandle" cm-h)))

    ;; 1c. shmem.lisp: MapSharedMemory & UnmapSharedMemory region/range checks
    (let* ((slot (sys.horizon.kernel:pl-make))
           (shm-h (if (= slot 0) 0 (sys.horizon.kernel:shm-new-handle sys.horizon.kernel:*pl-shm*)))
           (pl-sz sys.horizon.kernel:+pl-shm-size+))
      (w4-check "pl-make gave shm handle" (/= shm-h 0) t)
      (w4-check "svc MapSharedMemory below ASLR rc"
                (w4-svc cpu "MapSharedMemory" shm-h #x01000000 pl-sz 1)
                #xDC01)
      (w4-check "svc MapSharedMemory in heap rc"
                (w4-svc cpu "MapSharedMemory" shm-h heap-base pl-sz 1)
                #xDC01)
      (w4-check "svc MapSharedMemory valid ASLR rc"
                (w4-svc cpu "MapSharedMemory" shm-h #x30000000 pl-sz 1) 0)
      (w4-check "svc MapSharedMemory same handle twice rc"
                (w4-svc cpu "MapSharedMemory" shm-h #x30000000 pl-sz 1)
                sys.horizon.kernel:rc-invalid-state)
      (w4-check "svc UnmapSharedMemory below ASLR rc"
                (w4-svc cpu "UnmapSharedMemory" shm-h #x01000000 pl-sz)
                #xDC01)
      (w4-check "svc UnmapSharedMemory valid ASLR rc"
                (w4-svc cpu "UnmapSharedMemory" shm-h #x30000000 pl-sz) 0)
      (w4-check "svc MapSharedMemory occupied ASLR page rc"
                (progn (sys.horizon.kernel:vm-alloc-map #x31000000 #x1000)
                       (w4-svc cpu "MapSharedMemory" shm-h #x31000000 pl-sz 1))
                sys.horizon.kernel:rc-invalid-current-memory)
      (w4-svc cpu "CloseHandle" shm-h))

    ;; 1d. svc_extra.lisp: MapPhysicalMemoryUnsafe & MapInsecureMemory region & overflow checks
    (w4-check "svc MapPhysicalMemoryUnsafe below ASLR rc"
              (w4-svc cpu "MapPhysicalMemoryUnsafe" #x02000000 #x1000) #xDC01)
    (w4-check "svc MapInsecureMemory below ASLR rc"
              (w4-svc cpu "MapInsecureMemory" #x02000000 #x1000) #xDC01)
    (w4-check "svc MapPhysicalMemoryUnsafe overflow rc"
              (/= (w4-svc cpu "MapPhysicalMemoryUnsafe" #x40000000 #xFFFFFFFFFFFFF000) 0) t)
    (w4-check "svc MapPhysicalMemoryUnsafe above limit=0 rc"
              (w4-svc cpu "MapPhysicalMemoryUnsafe" #x40000000 #x1000) 67585)
    (let ((saved-lim sys.horizon.kernel::*unsafe-limit*))
      (setq sys.horizon.kernel::*unsafe-limit* #x100000)
      (w4-check "svc MapPhysicalMemoryUnsafe valid rc"
                (w4-svc cpu "MapPhysicalMemoryUnsafe" #x40000000 #x1000) 0)
      (w4-check "svc UnmapPhysicalMemoryUnsafe valid rc"
                (w4-svc cpu "UnmapPhysicalMemoryUnsafe" #x40000000 #x1000) 0)
      (setq sys.horizon.kernel::*unsafe-limit* saved-lim))
    (w4-check "svc MapInsecureMemory valid rc"
              (w4-svc cpu "MapInsecureMemory" #x41000000 #x1000) 0)
    (w4-check "svc UnmapInsecureMemory valid rc"
              (w4-svc cpu "UnmapInsecureMemory" #x41000000 #x1000) 0)))

;; ============================================================
;; 2. nn/libcfmt: INT32_MIN dynamic %* width & C locale floats
;; ============================================================
(let* ((cpu (make-a64))
       (base #x50000000)
       (buf (+ base #x100))
       (fmt (+ base #x200)))
  (w4-put-cstr fmt "%*d|")
  (setf (aref (a64-x cpu) 3) #xFFFFFFFF80000000
        (aref (a64-x cpu) 4) 7)
  (w4-check "snprintf %*d with INT32_MIN rc"
            (hk/libc-snprintf cpu buf 64 fmt) -1)
  (w4-put-cstr fmt "%*d|")
  (setf (aref (a64-x cpu) 3) #xFFFFFFFFFFFFFFFB  ; -5 (left-align width 5)
        (aref (a64-x cpu) 4) 7)
  (let ((n (hk/libc-snprintf cpu buf 64 fmt)))
    (w4-check "snprintf %*d negative width -5"
              (list n (w4-get-cstr buf)) '(6 "7    |")))
  (w4-put-cstr fmt "  -12.5")
  (w4-check "strtod C-locale -12.5"
            (hk/libc-strtod cpu fmt 0) #xC029000000000000)
  (w4-put-cstr fmt "0.25")
  (w4-check "strtof C-locale 0.25"
            (hk/libc-strtof cpu fmt 0) #x3E800000))

;; ============================================================
;; 3 & 4. nn/prepo & nn/alloc synthetic module tests
;; ============================================================
(defun w4-build-synth-mod (mod-base sym-specs)
  "Write ELF64 symtab + strtab into MOD-BASE and populate module 0 globals.
SYM-SPECS is a list of (name offset size)."
  (let ((strtab-off #x1000)
        (symtab-off #x3000)
        (spos 1)
        (idx 0))
    (ww8 (+ mod-base strtab-off) 0)
    ;; zero sym 0
    (dotimes (i 24) (ww8 (+ mod-base symtab-off i) 0))
    (setq idx 1)
    (dolist (spec sym-specs)
      (destructuring-bind (name off sz) spec
        (let ((nlen (length name))
              (sent (+ mod-base symtab-off (* idx sys.horizon:+sym-size+))))
          (w4-put-cstr (+ mod-base strtab-off spos) name)
          (ww32 sent spos)                       ; st_name
          (ww8 (+ sent 4) #x12)                  ; STB_GLOBAL | STT_FUNC
          (ww8 (+ sent 5) 0)
          (ww16 (+ sent 6) 1)                    ; non-SHN_UNDEF
          (ww64 (+ sent 8) off)                  ; st_value (module-relative)
          (ww64 (+ sent 16) sz)                  ; st_size
          (incf spos (1+ nlen))
          (incf idx))))
    (setq sys.horizon:*mod-count* 1)
    (setf (aref sys.horizon:*mod-base* 0) mod-base
          (aref sys.horizon:*mod-size* 0) #x40000
          (aref sys.horizon:*mod-text* 0) 0
          (aref sys.horizon:*mod-text-size* 0) #x1000
          (aref sys.horizon:*mod-symtab* 0) symtab-off
          (aref sys.horizon:*mod-strtab* 0) strtab-off
          (aref sys.horizon:*mod-strsz* 0) (+ spos 16)
          (aref sys.horizon:*mod-nsyms* 0) idx)))

(let* ((mod #x51000000)
       (off-znwm #x100)
       (off-zdl #x110)
       (off-zda #x120)
       (off-free #x130)
       (off-getalloc #x140)
       (off-prepo-add #x150)
       ;; test code locations in .text
       (off-direct #x200)
       (off-tail1 #x220)
       (off-tail2 #x240)
       (off-tail3 #x260)
       (off-chain #x280)
       (off-bad-ind #x2C0)
       (off-vec-dir #x300)
       (off-vec-plt #x320)
       (off-vec-loop #x340)
       (off-plt-got #x8000)
       (off-global-ptr #x9000)
       (off-vtable #x9100)
       (off-heap-wrap #x380)
       (off-kept-caller #x3C0))
  (w4-build-synth-mod mod
    (list (list "_Znwm" off-znwm 16)
          (list "_ZdlPv" off-zdl 16)
          (list "_ZdaPv" off-zda 16)
          (list "free" off-free 16)
          (list "_ZN2nn4init19GetAllocatorAddressEv" off-getalloc 16)
          (list "_ZN2nn5prepo10PlayReport3AddEPKcRKNS0_10Any64BitIdE" off-prepo-add 16)
          (list "w4_direct" off-direct 16)
          (list "w4_tail1" off-tail1 16)
          (list "w4_tail2" off-tail2 16)
          (list "w4_tail3" off-tail3 16)
          (list "w4_chained" off-chain 32)
          (list "w4_bad_ind" off-bad-ind 16)
          (list "w4_vec_dir" off-vec-dir 16)
          (list "w4_vec_plt" off-vec-plt 16)
          (list "w4_vec_loop" off-vec-loop 20)
          (list "w4_heap_wrap" off-heap-wrap 32)
          (list "w4_kept_caller" off-kept-caller 16)))

  ;; 3. prepo.lisp check (Verify SDK >= 9.0.0 AddSessionId decl + hook-install resolves PlayReport::Add)
  (prepo-reset)
  (let ((decl (find "_ZN2nn5prepo12AddSessionIdEPNS0_10PlayReportEPKc"
                    *hook-decls*
                    :test (lambda (k d) (member k d :test #'equal)))))
    (w4-check "prepo AddSessionId hook decl sdk range"
              (list (not (null decl))
                    (some (lambda (x) (and (listp x) (getf x :lo))) decl)
                    (some (lambda (x) (and (listp x) (getf x :hi))) decl))
              '(t #x090000 #xFFFFFFFF)))
  (let ((sys.horizon::*program-sdk-ver* #x0A0000))
    (hook-install)
    (w4-check "hook-install resolves *hook-sym-prepo-add*"
              *hook-sym-prepo-add* (+ mod off-prepo-add)))

  ;; 4. alloc.lisp checks
  (alloc-reset)
  ;; Negative page offset ADRP
  (let* ((pc (+ mod #x5000))
         (target (+ mod #x3000))
         (insn (a64-adrp 0 pc target)))
    (w4-check "alloc-adrp-page negative offset"
              (alloc-adrp-page pc insn) (+ mod #x3000)))

  ;; Leaf allocator / vtable object call:
  ;; w4_direct: ldr x8, [x0, #0]; ldr x8, [x8, #0x10]; blr x8; ret
  (ww32 (+ mod off-direct 0) (a64-ldr-x 8 0 0))
  (ww32 (+ mod off-direct 4) (a64-ldr-x 8 8 #x10))
  (ww32 (+ mod off-direct 8) (a64-blr 8))
  (ww32 (+ mod off-direct 12) (a64-ret))
  ;; w4_tail1: b w4_direct (depth 1 -> succeeds)
  (ww32 (+ mod off-tail1 0) (a64-b (+ mod off-tail1 0) (+ mod off-direct)))
  ;; w4_tail2: b w4_tail1 (depth 2 -> succeeds)
  (ww32 (+ mod off-tail2 0) (a64-b (+ mod off-tail2 0) (+ mod off-tail1)))
  ;; w4_tail3: b w4_tail2 (depth 3 -> rejected because +alloc-tail-depth+ is 2)
  (ww32 (+ mod off-tail3 0) (a64-b (+ mod off-tail3 0) (+ mod off-tail2)))
  ;; w4_chained: adrp x0, off-global-ptr; ldr x0, [x0, #0]; ldr x8, [x0, #0]; ldr x8, [x8, #0x10]; blr x8; ret
  (ww32 (+ mod off-chain 0) (a64-adrp 0 (+ mod off-chain 0) (+ mod off-global-ptr)))
  (ww32 (+ mod off-chain 4) (a64-ldr-x 0 0 0))
  (ww32 (+ mod off-chain 8) (a64-ldr-x 8 0 0))
  (ww32 (+ mod off-chain 12) (a64-ldr-x 8 8 #x10))
  (ww32 (+ mod off-chain 16) (a64-blr 8))
  (ww32 (+ mod off-chain 20) (a64-ret))
  ;; w4_bad_ind: ldr x8, [x0, #0x10]; blr x8; ret (no [x0, #0] vtable load -> rejected)
  (ww32 (+ mod off-bad-ind 0) (a64-ldr-x 8 0 #x10))
  (ww32 (+ mod off-bad-ind 4) (a64-blr 8))
  (ww32 (+ mod off-bad-ind 8) (a64-ret))

  (w4-check "alloc-object-call direct vtable call" (alloc-object-call (+ mod off-direct) 16) t)
  (w4-check "alloc-object-call tail depth 1" (alloc-object-call (+ mod off-tail1) 16) t)
  (w4-check "alloc-object-call tail depth 2" (alloc-object-call (+ mod off-tail2) 16) t)
  (w4-check "alloc-object-call tail depth 3 rejected" (alloc-object-call (+ mod off-tail3) 16) nil)
  (w4-check "alloc-object-call chained loads (da73815b8)" (alloc-object-call (+ mod off-chain) 32) t)
  (w4-check "alloc-object-call non-vtable indirect rejected" (alloc-object-call (+ mod off-bad-ind) 16) nil)

  ;; Vector delete shape tests
  ;; w4_vec_dir: bl _ZdlPv; ret
  (ww32 (+ mod off-vec-dir 0) (a64-bl (+ mod off-vec-dir 0) (+ mod off-zdl)))
  (ww32 (+ mod off-vec-dir 4) (a64-ret))
  ;; w4_vec_plt: calls 4-insn PLT stub (adrp x16, got; ldr x17, [x16]; add x16, x16, #0; br x17 -> _ZdlPv)
  (let ((off-plt #x360))
    (ww64 (+ mod off-plt-got) (+ mod off-zdl))
    (ww32 (+ mod off-plt 0) (a64-adrp 16 (+ mod off-plt 0) (+ mod off-plt-got)))
    (ww32 (+ mod off-plt 4) (a64-ldr-x 17 16 0))
    (ww32 (+ mod off-plt 8) (a64-add-imm 16 16 0))
    (ww32 (+ mod off-plt 12) (a64-br 17))
    (ww32 (+ mod off-vec-plt 0) (a64-bl (+ mod off-vec-plt 0) (+ mod off-plt)))
    (ww32 (+ mod off-vec-plt 4) (a64-ret)))
  ;; w4_vec_loop: bl _ZdlPv; cbnz x0, w4_vec_loop; ret (backward branch rejected)
  (ww32 (+ mod off-vec-loop 0) (a64-bl (+ mod off-vec-loop 0) (+ mod off-zdl)))
  (ww32 (+ mod off-vec-loop 4) (a64-cbnz 0 (+ mod off-vec-loop 4) (+ mod off-vec-loop 0)))
  (ww32 (+ mod off-vec-loop 8) (a64-ret))

  (w4-check "alloc-vector-shape direct _ZdlPv" (alloc-vector-shape (+ mod off-vec-dir)) t)
  (w4-check "alloc-vector-shape PLT stub _ZdlPv" (alloc-vector-shape (+ mod off-vec-plt)) t)
  (w4-check "alloc-vector-shape loop rejected" (alloc-vector-shape (+ mod off-vec-loop)) nil)

  ;; New shape & heap-by-block & alloc-kept
  (w4-check "alloc-new-shape direct _Znwm" (alloc-new-shape (+ mod off-direct)) t)
  ;; alloc-kept "off" when malloc is plain leaf
  (ww32 (+ mod off-kept-caller 0) (a64-movz-w 0 0))
  (ww32 (+ mod off-kept-caller 4) (a64-ret))
  (w4-check "alloc-kept without malloc sym returns 0" (alloc-kept) 0)

  ;; Second synthetic module: _Znwm makes object call, _ZdlPv asks heap by block, malloc kept-allocator -> 1
  (let ((mod2 #x52000000)
        (m2-malloc #x100)
        (m2-new #x140)
        (m2-del #x180)
        (m2-get #x1C0))
    (w4-build-synth-mod mod2
      (list (list "malloc" m2-malloc 32)
            (list "_Znwm" m2-new 32)
            (list "_ZdlPv" m2-del 32)
            (list "m2_get_heap" m2-get 16)))
    ;; malloc & _Znwm make vtable object call: ldr x8, [x0]; ldr x8, [x8, #0x10]; blr x8; ret
    (dolist (off (list m2-malloc m2-new))
      (ww32 (+ mod2 off 0) (a64-ldr-x 8 0 0))
      (ww32 (+ mod2 off 4) (a64-ldr-x 8 8 #x10))
      (ww32 (+ mod2 off 8) (a64-blr 8))
      (ww32 (+ mod2 off 12) (a64-ret)))
    ;; _ZdlPv asks heap by block: mov x1, x0; bl m2_get_heap; ldr x8, [x0]; ldr x8, [x8, #0x10]; blr x8; ret
    (ww32 (+ mod2 m2-del 0) (logior #xAA0003E0 (ash 0 16) 1)) ; mov x1, x0
    (ww32 (+ mod2 m2-del 4) (a64-bl (+ mod2 m2-del 4) (+ mod2 m2-get)))
    (ww32 (+ mod2 m2-del 8) (a64-ldr-x 8 0 0))
    (ww32 (+ mod2 m2-del 12) (a64-ldr-x 8 8 #x10))
    (ww32 (+ mod2 m2-del 16) (a64-blr 8))
    (ww32 (+ mod2 m2-del 20) (a64-ret))
    (ww32 (+ mod2 m2-get 0) (a64-ret))
    (alloc-reset)
    (w4-check "alloc-heap-by-block detected" (alloc-heap-by-block 0) t)
    (w4-check "alloc-new-shape refuses heap-by-block module" (alloc-new-shape (+ mod2 m2-new)) nil)
    (w4-check "alloc-kept detects malloc object-call (1)" (alloc-kept) 1)))

(format t "w4 fails=~D~%" *w4-fails*)
(when (> *w4-fails* 0) (error "horizon_bringup_w4 failed (~D)" *w4-fails*))
