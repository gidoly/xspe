;;;; Regression test for ext_skyline mod detour invalidation (hook-restore)
;;;; and trampoline takeover (hook-trampoline-p / hook-trampoline-attach).
(in-package :os.horizon.nn)

(defconstant +sky-base+  #x71000000)
(defconstant +addr1+     #x71004000)
(defconstant +addr2+     #x71004100)
(defconstant +tramp0+    #x71006000)
(defconstant +tramp1+    #x71006100)
(defconstant +tramp2+    #x71006200)
(defconstant +ret-addr+  #x71008000)

(defun enc-svc (imm16) (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun enc-b (byte-off) (logior #x14000000 (logand (ash byte-off -2) #x3FFFFFF)))

(kernel-reset)
(os.horizon.ipc:ipc-reset)
(hook-install)
(os.horizon.kernel::vm-boot +sky-base+)
(os.horizon.kernel::vm-change +sky-base+ #x20000 7
                               os.horizon.kernel::ms-normal
                               (logior os.horizon.kernel::perm-rx os.horizon.kernel::perm-w)
                               os.horizon.kernel::ma-all 0)

(let* ((sym "_ZN2nn2fs16IsSdCardInsertedEv")
       (entry (hook-select (hook-find (hook-fnv sym) (length sym)) 0)))
  (format t "entry>=0=~S~%" (>= entry 0))

  ;; Stage two 5-instruction guest functions
  (dotimes (j 5)
    (ww32 (+ +addr1+ (* 4 j)) (+ #xD2800020 j))
    (ww32 (+ +addr2+ (* 4 j)) (+ #xD2800100 j)))

  ;; Install hook sites
  (let ((s1 *hook-sites*))
    (hook-site-add +addr1+ entry)
    (let ((s2 *hook-sites*))
      (hook-site-add +addr2+ entry)
      (format t "sites=(~D ~D) orig=(~8,'0X ~8,'0X) inv0=(~D ~D)~%"
              s1 s2 (aref *hook-site-orig-word* s1) (aref *hook-site-orig-word* s2)
              (aref *hook-site-invalid* s1) (aref *hook-site-invalid* s2))

      ;; Untouched restore leaves both valid
      (hook-restore +addr1+ #x200)
      (format t "after untouched inv=(~D ~D)~%"
              (aref *hook-site-invalid* s1) (aref *hook-site-invalid* s2))

      ;; Mod overwrites addr1 with `B #x1000`
      (ww32 +addr1+ (enc-b #x1000))
      (hook-restore (+ +addr1+ #x200) #x100) ; disjoint range
      (format t "after disjoint inv1=~D~%" (aref *hook-site-invalid* s1))
      (hook-restore +addr1+ #x10)
      (format t "after overwrite inv=(~D ~D)~%"
              (aref *hook-site-invalid* s1) (aref *hook-site-invalid* s2))

      ;; hook-enter on invalidated site redirects PC back to +addr1+ (mod detour)
      (let ((cpu (make-a64)))
        (setf (a64-pc cpu) (+ +addr1+ 4))
        (hook-enter cpu s1 0)
        (format t "invalidated hook-enter pc=~X~%" (a64-pc cpu)))

      ;; Bogus trampoline rejected
      (ww32 +tramp0+ #xD503201F)
      (ww32 (+ +tramp0+ 4) #xD503201F)
      (format t "bogus p=~S attach=~D~%"
              (hook-trampoline-p s1 +tramp0+ (+ +tramp0+ #x40))
              (hook-trampoline-attach s1 +tramp0+ (+ +tramp0+ #x40)))

      ;; k=1 short B trampoline attached and executed end-to-end
      (ww32 +tramp1+ (aref *hook-site-orig-word* s1))
      (ww32 (+ +tramp1+ 4) (enc-b (- (+ +addr1+ 4) (+ +tramp1+ 4))))
      (let* ((p1 (hook-trampoline-p s1 +tramp1+ (+ +tramp1+ #x40)))
             (ns1 (hook-trampoline-attach s1 +tramp1+ (+ +tramp1+ #x40))))
        (format t "t1 p=~S ns=~D same-entry=~S tramp-pc=~X~%"
                p1 ns1 (= (aref *hook-site-entry* ns1) entry)
                (aref *hook-site-tramp-pc* s1)))

      ;; Mod overwrites addr2 and triggers svcFlushProcessDataCache, then builds k=4 aligned And64InlineHook trampoline
      (ww32 +addr2+ (enc-b #x2000))
      (os.horizon.kernel::hook-restore +addr2+ #x10)
      (dotimes (j 4)
        (ww32 (+ +tramp2+ (* 4 j))
              (if (= j 0) (aref *hook-site-orig-word* s2) (wr32 (+ +addr2+ (* 4 j))))))
      (ww32 (+ +tramp2+ 16) #xD503201F) ; nop
      (ww32 (+ +tramp2+ 20) #x58000051) ; ldr x17, #8
      (ww32 (+ +tramp2+ 24) #xD61F0220) ; br x17
      (ww64 (+ +tramp2+ 28) (+ +addr2+ 16))
      (let* ((p2 (hook-trampoline-p s2 +tramp2+ (+ +tramp2+ #x40)))
             (ns2 (hook-trampoline-attach s2 +tramp2+ (+ +tramp2+ #x40))))
        (format t "t2 inv2=~D p=~S ns=~D tramp-pc=~X~%"
                (aref *hook-site-invalid* s2) p2 ns2 (aref *hook-site-tramp-pc* s2)))

      ;; Execute attached trampoline t1 on guest A64 CPU -> native IsSdCardInserted returns X0=1 at ret sentinel
      (ww32 +ret-addr+ (enc-svc 7))
      (kernel-boot +tramp1+ 0 +sky-base+ 44 0)
      (let* ((slot *thr-current*)
             (cpu (aref *k-cpu* slot)))
        (os.horizon.kernel::os-setup slot)
        (setf (aref os.horizon.kernel::*thr-fresh* slot) 0
              (aref (a64-x cpu) 30) +ret-addr+
              (aref (a64-x cpu) 0) 99)
        (kernel-run 1000)
        (format t "run t1 stop=~D x0=~D~%" *sched-stop* (aref (a64-x cpu) 0))))))
