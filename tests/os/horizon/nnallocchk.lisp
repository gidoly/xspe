;;;; nnallocchk.lisp - end-to-end tests for nn :pattern 1, :check alloc-vector-shape, :check alloc-new-shape, and alloc-kept.
(in-package :os.horizon.nn)

(defvar *fails* 0)

(defun check-eq (what got want)
  (let ((ok (equal got want)))
    (format t "~A: ~:[FAIL (~S /= ~S)~;ok~]~%" what ok got want)
    (unless ok (incf *fails*))))

(defun enc-svc (imm16) (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun enc-ret () #xD65F03C0)
(defun enc-movz (rd imm16) (logior #xD2800000 (ash (logand imm16 #xFFFF) 5) (logand rd 31)))
(defun enc-movr (rd rm) (logior #xAA0003E0 (ash (logand rm 31) 16) (logand rd 31)))
(defun enc-b (bl-p byte-off)
  (logior (if bl-p #x94000000 #x14000000) (logand (ash byte-off -2) #x3FFFFFF)))
(defun enc-cbz (sf op rt byte-off)
  (logior (ash sf 31) #x34000000 (ash op 24)
          (ash (logand (ash byte-off -2) #x7FFFF) 5) (logand rt 31)))
(defun enc-adrp (rd pc target)
  (let* ((p0 (logand pc (lognot #xFFF)))
         (p1 (logand target (lognot #xFFF)))
         (pages (ash (- p1 p0) -12))
         (immlo (logand pages 3))
         (immhi (logand (ash pages -2) #x7FFFF)))
    (logior #x90000000 (ash immlo 29) (ash immhi 5) (logand rd 31))))
(defun enc-ldr-uoff (rt rn imm-bytes)
  (logior #xF9400000 (ash (logand (ash imm-bytes -3) #xFFF) 10) (ash (logand rn 31) 5) (logand rt 31)))
(defun enc-str-uoff (rt rn imm-bytes)
  (logior #xF9000000 (ash (logand (ash imm-bytes -3) #xFFF) 10) (ash (logand rn 31) 5) (logand rt 31)))

(defconstant +mod-base+ +code-base+)
(defconstant +mod-size+ #x10000)
(defconstant +text-off+ #x1000)
(defconstant +text-size+ #x2000)
(defconstant +ro-off+ #x3000)
(defconstant +symtab-off+ #x4000)
(defconstant +strtab-off+ #x5000)
(defconstant +vec-slot+ (+ +mod-base+ #x8000))

(defun put-cstr (va s)
  (loop for ch across s for i from 0 do (ww8 (+ va i) (char-code ch)))
  (ww8 (+ va (length s)) 0)
  (+ (length s) 1))

(defun put-sym (idx nidx value size)
  (let ((s (+ +mod-base+ +symtab-off+ (* idx +sym-size+))))
    (ww32 s nidx)
    (ww8 (+ s 4) #x12)   ; STB_GLOBAL | STT_FUNC
    (ww8 (+ s 5) 0)
    (ww16 (+ s 6) 1)     ; defined section 1
    (ww64 (+ s 8) value)
    (ww64 (+ s 16) size)))

(defun setup-synth-module (syms)
  "Write module 0 metadata at +MOD-BASE+ for SYMS ((name val size insns)...), mapping code RWX."
  (kernel-reset)
  (os.horizon.ipc:ipc-reset)
  (os.horizon::module-reset)
  (os.horizon.kernel::vm-boot +mod-base+)
  (os.horizon.kernel::vm-change +mod-base+ +mod-size+ 7
                                 os.horizon.kernel::ms-normal
                                 (logior os.horizon.kernel::perm-rx os.horizon.kernel::perm-w)
                                 os.horizon.kernel::ma-all 0)
  (dotimes (i (/ +mod-size+ 4)) (ww32 (+ +mod-base+ (* i 4)) 0))
  (let ((str-pos 1))
    (loop for spec in syms for idx from 0 do
      (destructuring-bind (name val size insns) spec
        (put-sym idx str-pos val size)
        (incf str-pos (put-cstr (+ +mod-base+ +strtab-off+ str-pos) name))
        (loop for w in insns for off from 0 by 4 do (ww32 (+ +mod-base+ val off) w))))
    (setf *mod-count* 1
          (aref *mod-base* 0) +mod-base+
          (aref *mod-size* 0) +mod-size+
          (aref *mod-text* 0) +text-off+
          (aref *mod-text-size* 0) +text-size+
          (aref *mod-ro* 0) +ro-off+
          (aref *mod-ro-size* 0) #x100
          (aref *mod-symtab* 0) +symtab-off+
          (aref *mod-strtab* 0) +strtab-off+
          (aref *mod-strsz* 0) str-pos
          (aref *mod-nsyms* 0) (length syms))))

(defun run-at (entry x0 &optional (x28 0))
  (kernel-boot entry 0 +mod-base+ 44 0)
  (let* ((slot *thr-current*)
         (cpu (aref *k-cpu* slot)))
    (os.horizon.kernel::os-setup slot)
    (setf (aref os.horizon.kernel::*thr-fresh* slot) 0
          (aref (a64-x cpu) 0) x0
          (aref (a64-x cpu) 28) x28
          (aref (a64-x cpu) 30) (+ +mod-base+ #x1800))
    ;; svcExitProcess clears x0..x7: x22 keeps x0 for the checks
    (ww32 (+ +mod-base+ #x1800) (enc-movr 22 0))
    (ww32 (+ +mod-base+ #x1804) (enc-svc 7))
    (kernel-run 1000)
    cpu))

;; Case 1: :pattern 1 (TlsHeapCache + vector D1Ev), :check alloc-vector-shape (D1Ev ok, D2Ev loop rejected), :check alloc-new-shape (ok)
(setup-synth-module
  (list (list "_ZdlPv" #x1100 4 (list (enc-ret)))
        (list "_Znwm" #x1120 8 (list (enc-movz 0 #xBEEF) (enc-ret)))
        (list "_ZnwmRKSt9nothrow_t" #x1140 8 (list (enc-movz 0 #xDEAD) (enc-ret)))
        (list "_ZN2nn7nlibsdk4heap12TlsHeapCache13FreeFuncMode0IiEEiPS2_Pv" #x1160 8 (list (enc-movz 0 99) (enc-ret)))
        (list "_ZNSt3__113__vector_baseIiNS_9allocatorIiEEED1Ev" #x1180 16
              (list (enc-ldr-uoff 0 0 0) (enc-cbz 1 0 0 8) (enc-b t (- #x1100 #x1188)) (enc-ret)))
        (list "_ZNSt3__113__vector_baseIiNS_9allocatorIiEEED2Ev" #x11A0 12
              (list (enc-cbz 1 0 0 8) (enc-b nil -4) (enc-ret)))))

(check-eq "case1 hook-install sites" (hook-install) 5)
(check-eq "case1 undescribed (looping D2Ev rejected)" *hook-undescribed* 1)

(loop for w in (list (enc-movz 0 32)
                     (enc-b t (- #x1120 #x1904))
                     (enc-movr 19 0)
                     (enc-str-uoff 0 28 0)
                     (enc-movr 0 28)
                     (enc-b t (- #x1180 #x1914))
                     (enc-movz 0 48)
                     (enc-movz 1 0)
                     (enc-b t (- #x1140 #x1920))
                     (enc-movr 20 0)
                     (enc-movz 0 0)
                     (enc-movr 1 20)
                     (enc-b t (- #x1160 #x1930))
                     (enc-movr 21 0)
                     (enc-movz 0 0)
                     (enc-b t (- #x11A0 #x193C))
                     (enc-movr 22 0)
                     (enc-svc 7))
      for off from 0 by 4
      do (ww32 (+ +mod-base+ #x1900 off) w))

(let* ((cpu (run-at (+ +mod-base+ #x1900) 0 +vec-slot+))
       (p (aref (a64-x cpu) 19))
       (q (aref (a64-x cpu) 20)))
  (check-eq "case1 _Znwm + vector D1Ev pattern hook freed" (alloc-own p) 3)
  (check-eq "case1 TlsHeapCache FreeFuncMode0 returns 0" (aref (a64-x cpu) 21) 0)
  (check-eq "case1 _Znwm nothrow + TlsHeapCache freed" (alloc-own q) 3)
  (check-eq "case1 unhooked looping D2Ev runs own code" (aref (a64-x cpu) 22) 0))

;; Case 2: :check alloc-new-shape rejects _Znwm when module copies operator delete's lookup (even with _ZdlPv earlier in symtab)
(setup-synth-module
  (list (list "_ZdlPv" #x1200 28
              (list (enc-adrp 8 (+ +mod-base+ #x1200) (+ +mod-base+ #x6000))
                    (enc-ldr-uoff 8 8 8)
                    (enc-adrp 9 (+ +mod-base+ #x1208) (+ +mod-base+ #x7000))
                    (enc-ldr-uoff 9 9 16)
                    #xCB010002   ; sub x2, x0, x1
                    #xF8626903   ; ldr x3, [x8, x2]
                    (enc-ret)))
        (list "_Znwm" #x1240 8 (list (enc-movz 0 #x1234) (enc-ret)))))
;; Duplicate the two delete loads in .text outside _ZdlPv/_Znwm
(ww32 (+ +mod-base+ #x1300) (enc-adrp 10 (+ +mod-base+ #x1300) (+ +mod-base+ #x6000)))
(ww32 (+ +mod-base+ #x1304) (enc-ldr-uoff 10 10 8))
(ww32 (+ +mod-base+ #x1308) (enc-adrp 11 (+ +mod-base+ #x1308) (+ +mod-base+ #x7000)))
(ww32 (+ +mod-base+ #x130C) (enc-ldr-uoff 11 11 16))

(alloc-reset)
(check-eq "case2 alloc-new-shape rejects copied delete" (alloc-new-shape (+ +mod-base+ #x1240)) nil)
(check-eq "case2 hook-install leaves _Znwm unhooked" (list (hook-install) *hook-undescribed*) '(1 1))
(check-eq "case2 unhooked _Znwm runs own code" (aref (a64-x (run-at (+ +mod-base+ #x1240) 16)) 22) #x1234)

;; Case 3: alloc-kept disables family ALLOC when malloc dispatches through an allocator object
(setup-synth-module
  (list (list "malloc" #x1400 16
              (list (enc-ldr-uoff 1 0 0)
                    (enc-ldr-uoff 2 1 8)
                    #xD63F0040   ; blr x2
                    (enc-ret)))
        (list "_ZdlPv" #x1420 4 (list (enc-ret)))))

(alloc-reset)
(check-eq "case3 alloc-kept detects object call" (/= (alloc-kept) 0) t)
(check-eq "case3 hook-install disables alloc hooks" (list (hook-install) *hook-undescribed*) '(0 2))

;; Case 4: alloc-kept disables family ALLOC when free (kind 5) dispatches through an allocator object
;; even if malloc itself only branches through a global function pointer.
(setup-synth-module
  (list (list "malloc" #x1500 12
              (list (enc-adrp 8 (+ +mod-base+ #x1500) (+ +mod-base+ #x6000))
                    (enc-ldr-uoff 2 8 16)
                    #xD61F0040)) ; br x2
        (list "free" #x1520 16
              (list (enc-ldr-uoff 8 0 0)
                    (enc-ldr-uoff 2 8 #x48)
                    #xD61F0040   ; br x2
                    (enc-ret)))))

(alloc-reset)
(check-eq "case4 alloc-kept detects free object call (kind 5)" (alloc-kept) 5)
(check-eq "case4 hook-install disables alloc hooks" (list (hook-install) *hook-undescribed*) '(0 2))

;; Case 5: direct-call / leaf free leaves alloc-kept at 0 and keeps alloc hooks active.
(setup-synth-module
  (list (list "malloc" #x1600 8 (list (enc-movz 0 0) (enc-ret)))
        (list "free" #x1620 8 (list (enc-b t (- #x1600 #x1620)) (enc-ret)))))

(alloc-reset)
(check-eq "case5 alloc-kept returns 0 for direct-call free" (alloc-kept) 0)
(check-eq "case5 hook-install keeps alloc hooks" (list (hook-install) *hook-undescribed*) '(2 0))

;; Case 6: os-sync-ready gates family OS-SYNC on all 7 InternalCriticalSection/InternalConditionVariable writers.
(let ((writers '("_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv"
                 "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv"
                 "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv"
                 "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv"
                 "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv"
                 "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE"
                 "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE")))
  ;; 6a: missing one writer disables all os-sync hooks (including LockMutex and SleepThread)
  (setup-synth-module
    (append (loop for w in (butlast writers) for i from 0
                  collect (list w (+ #x1100 (* i 8)) 4 (list (enc-ret))))
            (list (list "_ZN2nn2os9LockMutexEPNS0_9MutexTypeE" #x1200 4 (list (enc-ret)))
                  (list "_ZN2nn2os11SleepThreadENS_8TimeSpanE" #x1208 4 (list (enc-ret))))))
  (check-eq "case6a os-sync-ready false when 1 writer missing" (os-sync-ready) nil)
  (check-eq "case6a hook-install disables all os-sync hooks" (list (hook-install) *hook-undescribed*) '(0 8))
  ;; 6b: all 7 writers present enables os-sync hooks
  (setup-synth-module
    (append (loop for w in writers for i from 0
                  collect (list w (+ #x1100 (* i 8)) 4 (list (enc-ret))))
            (list (list "_ZN2nn2os9LockMutexEPNS0_9MutexTypeE" #x1200 4 (list (enc-ret)))
                  (list "_ZN2nn2os11SleepThreadENS_8TimeSpanE" #x1208 4 (list (enc-ret))))))
  (check-eq "case6b os-sync-ready true when all 7 writers present" (os-sync-ready) t)
  (check-eq "case6b hook-install installs all 9 os-sync hooks" (list (hook-install) *hook-undescribed*) '(9 0)))

;; Case 7: pacibsp prologue + large inlined _ZdlPvm (> 128 insns before vtable call) alongside vtable-calling _Znwm
;; disables the full alloc family (malloc, _Znwm, _ZdlPvm) via alloc-kept = 6.
(let ((big-del (append (list #xD503237F)                      ; pacibsp
                       (make-list 180 :initial-element #xD503201F) ; 180 nops (past old 128-insn scan cap)
                       (list (enc-ldr-uoff 0 8 0)             ; ldr x0, [x8]
                             (enc-ldr-uoff 8 0 0)             ; ldr x8, [x0]
                             (enc-ldr-uoff 3 8 48)            ; ldr x3, [x8, #48]
                             #xD63F0060                       ; blr x3
                             #xD65F0FFF))))                   ; retab
  (setup-synth-module
    (list (list "malloc" #x10E0 8 (list (enc-movz 0 0) (enc-ret)))
          (list "_Znwm" #x1100 24
                (list #xD503237F                              ; pacibsp
                      (enc-ldr-uoff 0 8 0)                    ; ldr x0, [x8]
                      (enc-ldr-uoff 8 0 0)                    ; ldr x8, [x0]
                      (enc-ldr-uoff 3 8 48)                   ; ldr x3, [x8, #48]
                      #xD61F0060                              ; br x3
                      #xD65F0FFF))                            ; retab
          (list "_ZdlPvm" #x1200 (* (length big-del) 4) big-del)))
  (alloc-reset)
  (check-eq "case7 alloc-new-shape rejects pacibsp + large inlined _ZdlPvm" (alloc-new-shape (+ +mod-base+ #x1100)) nil)
  (check-eq "case7 alloc-kept detects block-indexed heap (kind 6)" (alloc-kept) 6)
  (check-eq "case7 hook-install disables full alloc family" (list (hook-install) *hook-undescribed*) '(0 3)))

(format t "nnalloc_check_fails=~D~%" *fails*)
