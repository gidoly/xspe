;;;; audit5165.lisp - win32_audit5165: post-merge audit regression tests (issue #5165).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.win32)

(defvar *a5165-fail* 0)
(defun a5165-check (what got want)
  (unless (eql got want)
    (incf *a5165-fail*)
    (format t "FAIL: ~A: got ~X, want ~X~%" what got want)))

(defun a5165-put-narrow (addr str)
  (dotimes (i (length str))
    (mem-write 8 (+ addr i) (char-code (char str i))))
  (mem-write 8 (+ addr (length str)) 0)
  addr)

(defun a5165-put-wide (addr str)
  (dotimes (i (length str))
    (mem-write 16 (+ addr (* 2 i)) (char-code (char str i)) :le))
  (mem-write 16 (+ addr (* 2 (length str))) 0 :le)
  addr)

(obj-reset)
(sy-reset)
(file-reset)
(vm-reset)
(stage-reset)
(setf (isa.x86:x86-gsbase *cpu*) +teb-base+)

;; 1. kernel32!CreateSemaphoreA/W/ExA/ExW argument order -> kb-create-sem-w(initial, max, name, access)
(let ((name-w #x250000) (prev #x250100))
  (a5165-put-wide name-w "audit5165_sem")
  (let ((h (kb-create-sem-w 1 3 name-w #x1F0003)))
    (a5165-check "kb-create-sem-w valid handle" (if (/= h 0) 1 0) 1)
    (a5165-check "kb-release-sem +1 ok" (kb-release-sem h 1 prev) 1)
    (a5165-check "kb-release-sem prev=1" (mem-read 32 prev :le) 1)
    (a5165-check "kb-release-sem +2 exceeds max" (kb-release-sem h 2 prev) 0)
    (a5165-check "kb-release-sem ERROR_TOO_MANY_POSTS" (w32-get-last-error) 298)
    (obj-close h))
  ;; Verify kernel32 export body passes initial/max before name
  (let ((e (win32-find-export "kernel32.dll" "CreateSemaphoreW")))
    (a5165-check "kernel32!CreateSemaphoreW body arg order"
                 (if (and e (equal (car (getf e :body))
                                   '(kb-create-sem-w (sext 32 (wrap 32 initial))
                                                     (sext 32 (wrap 32 max))
                                                     name #x1F0003)))
                     1 0)
                 1)))

;; 2. shlwapi!StrToIntExA/W hex parsing terminates (ws-hex-digit returns 16, not 255)
(let ((s-hex #x250200) (w-hex #x250240) (out #x250280))
  (a5165-put-narrow s-hex "0x1A2B")
  (a5165-put-wide w-hex "0XFF01")
  (a5165-check "shlw-str-to-int-ex narrow hex ok" (shlw-str-to-int-ex s-hex 1 out 0) 1)
  (a5165-check "shlw-str-to-int-ex narrow hex val" (mem-read 32 out :le) #x1A2B)
  (a5165-check "shlw-str-to-int-ex wide hex ok" (shlw-str-to-int-ex w-hex 1 out 1) 1)
  (a5165-check "shlw-str-to-int-ex wide hex val" (mem-read 32 out :le) #xFF01))

;; 3. shlwapi negative count handling (shlw-strcat-buff with negative s32)
(let ((dst #x250300) (src #x250340))
  (a5165-put-narrow dst "abc")
  (a5165-put-narrow src "xyz")
  (a5165-check "shlw-strcat-buff neg count no-op" (shlw-strcat-buff dst src -1 0) dst)
  (a5165-check "shlw-strcat-buff neg count unchanged" (mem-read 8 (+ dst 3)) 0))

;; 4. +buf-base+ layout: u32-scratch (#xD0000) does not collide with kb-wconv2 (#x9E000) or kb-env-buf (#xA6000..#xAFFFF)
(a5165-check "u32-scratch above kb-env-buf" (if (>= (u32-scratch) (+ +buf-base+ #xD0000)) 1 0) 1)
(a5165-check "u32-scratch below +apiset-base+" (if (< (+ (u32-scratch) #x10000) +apiset-base+) 1 0) 1)

;; 5. mfplat!MFllMulDiv 128-bit intermediate + INT64_MIN/-1 + denom=0
(a5165-check "mfp-muldiv 2^62 * 4 / 4" (mfp-muldiv-i64 (ash 1 62) 4 4 0) (ash 1 62))
(a5165-check "mfp-muldiv INT64_MIN / -1 saturates"
             (mfp-muldiv-i64 #x8000000000000000 1 #xFFFFFFFFFFFFFFFF 0) #x7FFFFFFFFFFFFFFF)
(a5165-check "mfp-muldiv denom=0 saturates" (mfp-muldiv-i64 100 2 0 0) #x7FFFFFFFFFFFFFFF)
(a5165-check "mfp-muldiv 0 * -1 / 0 -> INT64_MAX" (mfp-muldiv-i64 0 #xFFFFFFFFFFFFFFFF 0 0) #x7FFFFFFFFFFFFFFF)
(a5165-check "mfp-muldiv (-5 * 1 + 5) / 0 -> INT64_MAX"
             (mfp-muldiv-i64 (wrap 64 -5) 1 0 5) #x7FFFFFFFFFFFFFFF)
(a5165-check "mfp-muldiv negative exact"
             (mfp-muldiv-i64 (wrap 64 -1000000000000) 1000000000 1000000000 0)
             (wrap 64 -1000000000000))
;; Verify all 10 $mfp$Smp$* methods guard this=0 before dereference
(dolist (fn '("$mfp$Smp$GetSampleFlags" "$mfp$Smp$SetSampleFlags"
              "$mfp$Smp$GetSampleTime" "$mfp$Smp$SetSampleTime"
              "$mfp$Smp$GetSampleDuration" "$mfp$Smp$SetSampleDuration"
              "$mfp$Smp$GetBufferCount" "$mfp$Smp$RemoveBufferByIndex"
              "$mfp$Smp$RemoveAllBuffers" "$mfp$Smp$GetTotalLength"))
  (let* ((e (win32-find-export "mfplat.dll" fn))
         (head (and e (car (getf e :body)))))
    (a5165-check (format nil "mfplat!~A guards this=0 first" fn)
                 (if (and (consp head) (member (car head) '(if when))) 1 0) 1)))

;; 6. kernelbase!kb-find-first-w empty pattern -> INVALID_HANDLE_VALUE, ERROR_PATH_NOT_FOUND (no u32 underflow)
(let ((empty-w #x250400) (fdata #x250420))
  (mem-write 16 empty-w 0 :le)
  (a5165-check "kb-find-first-w empty pattern" (kb-find-first-w empty-w fdata 1) #xFFFFFFFFFFFFFFFF)
  (a5165-check "kb-find-first-w empty errno=3" (w32-get-last-error) 3))

;; 7. Overflow guards: crt-malloc(-1), crt-aligned-malloc(-1, 16), w32-heap-alloc(h, 0, -1)
(a5165-check "crt-malloc(-1) -> 0" (crt-malloc #xFFFFFFFFFFFFFFFF) 0)
(a5165-check "crt-aligned-malloc(-1, 16) -> 0" (crt-aligned-malloc #xFFFFFFFFFFFFFFFF 16) 0)
(let ((h (w32-process-heap)))
  (a5165-check "w32-heap-alloc(-1) -> 0" (w32-heap-alloc h 0 #xFFFFFFFFFFFFFFFF) 0))

;; 8. crt-abs64(INT64_MIN) & crt-lldiv(INT64_MIN, -1) without s64 trap
(let ((sret #x250500))
  (a5165-check "crt-abs64(INT64_MIN)" (crt-abs64 #x8000000000000000) #x8000000000000000)
  (crt-lldiv sret #x8000000000000000 #xFFFFFFFFFFFFFFFF)
  (a5165-check "crt-lldiv(INT64_MIN, -1) quot" (mem-read 64 sret :le) #x8000000000000000)
  (a5165-check "crt-lldiv(INT64_MIN, -1) rem" (mem-read 64 (+ sret 8) :le) 0))

;; 9. crt-controlfp does NOT clobber +crt-off-apptype+
(let ((b (crt-ensure-init)))
  (mem-write 32 (+ b +crt-off-apptype+) #x12345678 :le)
  (crt-controlfp 0 0)
  (a5165-check "crt-controlfp preserves apptype" (mem-read 32 (+ b +crt-off-apptype+) :le) #x12345678))

;; 10. crt-vscanf honors field width ("%2d%d" on "12345" -> 12, 345)
(let ((src #x250600) (fmt #x250620) (va #x250640) (out1 #x250680) (out2 #x250688))
  (a5165-put-narrow src "12345")
  (a5165-put-narrow fmt "%2d%d")
  (mem-write 64 va out1 :le)
  (mem-write 64 (+ va 8) out2 :le)
  (mem-write 32 out1 0 :le)
  (mem-write 32 out2 0 :le)
  (a5165-check "crt-vscanf %2d%d count" (crt-vscanf src 5 fmt va 0) 2)
  (a5165-check "crt-vscanf %2d%d first=12" (mem-read 32 out1 :le) 12)
  (a5165-check "crt-vscanf %2d%d second=345" (mem-read 32 out2 :le) 345))

;; 11. ws2_32!ws-parse-ipv4 / ws-parse-ipv6 overflow strings return 0 without u32 trap
(let ((bad4 #x250700) (bad6 #x250740) (dst6 #x250780))
  (a5165-put-narrow bad4 "99999999999999999999.1.1.1")
  (a5165-put-narrow bad6 "123456789abcdef0::1")
  (a5165-check "ws-parse-ipv4 overflow -> 0" (ws-parse-ipv4 bad4 0 1) 0)
  (a5165-check "ws-parse-ipv6 overflow -> 0" (ws-parse-ipv6 bad6 dst6 0) 0))

;; 12. ntdll!w32-verify-version lexicographical + strict equal + invalid condition rejection
;; VER_MAJORVERSION(2) | VER_MINORVERSION(1) = 3; VER_GREATER_EQUAL(3) in bits [5:3] and [2:0] -> #x1B
(a5165-check "w32-verify-version 10.0 >= 6.2" (w32-verify-version 6 2 0 0 0 0 0 0 3 #x1B) 0)
(a5165-check "w32-verify-version 10.0 >= 10.1 fails" (w32-verify-version 10 1 0 0 0 0 0 0 3 #x1B) #xC0000059)
;; VER_MAJORVERSION(VER_EQUAL=1) | VER_MINORVERSION(VER_GREATER=2): bits [5:3]=1, [2:0]=2 -> #x0A
(a5165-check "w32-verify-version 10.0 ==10 & >0 fails" (w32-verify-version 10 0 0 0 0 0 0 0 3 #x0A) #xC0000059)
;; Invalid condition codes 0, 6, 7 rejected
(a5165-check "w32-verify-version invalid cond 0 fails" (w32-verify-version 10 0 0 0 0 0 0 0 2 0) #xC0000059)
(a5165-check "w32-verify-version invalid cond 6 fails" (w32-verify-version 10 0 0 0 0 0 0 0 2 (ash 6 3)) #xC0000059)
(a5165-check "w32-verify-version invalid cond 7 fails" (w32-verify-version 10 0 0 0 0 0 0 0 2 (ash 7 3)) #xC0000059)

;; 13. ntdll!w32-veh-add stable handles when inserting first=1
(let* ((h1 (w32-veh-add 0 #x1111))
       (h2 (w32-veh-add 1 #x2222)))
  (a5165-check "w32-veh-add distinct handles" (if (and (/= h1 0) (/= h2 0) (/= h1 h2)) 1 0) 1)
  (a5165-check "w32-veh-add order[0] is h2" (aref *w32-veh-fn* (aref *w32-veh-order* 0)) #x2222)
  (a5165-check "w32-veh-add order[1] is h1" (aref *w32-veh-fn* (aref *w32-veh-order* 1)) #x1111)
  (a5165-check "w32-veh-remove h1" (w32-veh-remove h1) 1)
  (a5165-check "w32-veh-remove h2" (w32-veh-remove h2) 1))

;; 14. combase!com-realloc small pointer underflow guard
(a5165-check "com-realloc(8, 32) -> 0" (com-realloc 8 32) 0)

;; 15. oleaut32!oa-var-to-i64 negative VT_I4 returns u64 two's complement without trap
(let ((pv #x250800))
  (guest-zero pv 24)
  (mem-write 16 pv 3 :le) ; VT_I4
  (mem-write 32 (+ pv 8) (wrap 32 -5) :le)
  (a5165-check "oa-var-to-i64(-5)" (oa-var-to-i64 pv) #xFFFFFFFFFFFFFFFB))

;; 16. crypt32!cr32-bin-to-str huge cb overflow guard
(let ((pcch #x250840))
  (mem-write 32 pcch 16 :le)
  (a5165-check "cr32-bin-to-str huge cb -> 0" (cr32-bin-to-str #x250800 #x80000000 12 0 pcch 0) 0))

;; 17. user32!u32-fmt "%I6" (no past-NUL read) and huge width (no u32 overflow)
(let ((dst #x250900) (fmt1 #x250980) (fmt2 #x2509A0))
  (a5165-put-narrow fmt1 "%I6")
  (a5165-put-narrow fmt2 "%999999999999d")
  (u32-fmt dst fmt1 0 1 0)
  (a5165-check "u32-fmt %I6 terminates" 1 1)
  (let ((va #x2509C0))
    (mem-write 64 va 7 :le)
    (a5165-check "u32-fmt huge width bounded" (if (<= (u32-fmt dst fmt2 0 1 va) 1024) 1 0) 1)))

;; 18. dinput8!di-scale-trigger maps 0..32767 to rmin..rmax
(a5165-check "di-scale-trigger 0 -> 0" (di-scale-trigger 0 0 65535) 0)
(a5165-check "di-scale-trigger 32767 -> 65535" (di-scale-trigger 32767 0 65535) 65535)

;; 19. concrt140!concrt-cv-wait-for: notify/wake, non-zero gen no-self-deadlock, CS contention survival
(let ((cv #x250A00) (cs #x250A40))
  (mem-write 64 cv 0 :le)
  (mem-write 64 cs 0 :le)
  (concrt-cv-alloc cv)
  (concrt-cs-alloc cs)
  ;; Non-zero *concrt-cv-gen* on entry must NOT self-deadlock
  (setf (aref *concrt-cv-gen* (concrt-cv-slot cv)) 8)
  (a5165-check "concrt-cs-lock before cv-wait" (concrt-cs-try-lock cs 0) 1)
  (let ((*cpu-nested* 1))
    (a5165-check "concrt-cv-wait-for refused block returns 0" (concrt-cv-wait-for cv cs 10) 0))
  (a5165-check "concrt-cv-wait-for refused block re-locked CS"
               (aref *concrt-cs-count* (concrt-cs-slot cs)) 1)
  ;; Simulate waiting thread woken by concrt-cv-notify, surviving CS contention
  (let ((w (concrt-wt-alloc (thread-current) cv)))
    (concrt-cv-notify cv 0)
    (a5165-check "concrt-cv-notify marks waiter woken=1" (aref *concrt-wt-woken* w) 1)
    ;; CS currently held -> re-entry sees contention; unlock CS and re-enter -> returns 1 and re-locks CS
    (concrt-cs-unlock cs)
    (a5165-check "concrt-cv-wait-for re-entry woken returns 1" (concrt-cv-wait-for cv cs 10) 1)
    (a5165-check "concrt-cv-wait-for re-entry re-locked CS"
                 (aref *concrt-cs-count* (concrt-cs-slot cs)) 1))
  (concrt-cs-unlock cs))

;; 20. bcrypt!bcr-aes-crypt: 12-byte AES-GCM round-trip + bad-tag rejection + CBC overflow/NULL guards
(let ((kslot 0) (pad #x250B00) (nonce #x250B80) (aad #x250BA0)
      (pt #x250BC0) (ct #x250BE0) (dec #x250C00) (tag #x250C20) (rlen #x250C40))
  (setf (aref *bcr-key-used* kslot) 1
        (aref *bcr-key-bits* kslot) 128
        (aref *bcr-key-mode* kslot) 3) ; AES-GCM
  (dotimes (i 16) (setf (aref *bcr-key-bytes* i) (+ #x10 i)))
  (dotimes (i 12) (mem-write 8 (+ nonce i) (+ #x20 i)))
  (a5165-put-narrow aad "header")
  (a5165-put-narrow pt "hello-gcm-12byte")
  (guest-zero pad 64)
  (mem-write 64 (+ pad 8) nonce :le)  (mem-write 32 (+ pad 16) 12 :le)
  (mem-write 64 (+ pad 24) aad :le)   (mem-write 32 (+ pad 32) 6 :le)
  (mem-write 64 (+ pad 40) tag :le)   (mem-write 32 (+ pad 48) 12 :le)
  (a5165-check "bcrypt GCM-12 encrypt ok"
               (bcr-aes-crypt kslot 1 pt 16 pad 0 0 ct 16 rlen 0) +bcr-status-ok+)
  (a5165-check "bcrypt GCM-12 decrypt ok"
               (bcr-aes-crypt kslot 0 ct 16 pad 0 0 dec 16 rlen 0) +bcr-status-ok+)
  (a5165-check "bcrypt GCM-12 roundtrip byte0" (mem-read 8 dec) (char-code #\h))
  ;; Corrupt tag byte -> must fail with STATUS_AUTH_TAG_MISMATCH
  (mem-write 8 tag (logxor (mem-read 8 tag) #xFF))
  (a5165-check "bcrypt GCM-12 bad tag rejected"
               (bcr-aes-crypt kslot 0 ct 16 pad 0 0 dec 16 rlen 0) +bcr-status-auth-mismatch+)
  ;; CBC overflow (input-len >= #xFFFFFFF0) and NULL input guard
  (setf (aref *bcr-key-mode* kslot) 1) ; AES-CBC
  (a5165-check "bcrypt CBC huge len rejected"
               (bcr-aes-crypt kslot 1 pt #xFFFFFFF0 0 0 0 ct 16 rlen 1) +bcr-status-invalid-param+)
  (a5165-check "bcrypt CBC NULL input rejected"
               (bcr-aes-crypt kslot 1 0 16 0 0 0 ct 16 rlen 0) +bcr-status-invalid-param+))

;; 21. ucrtbase: crt-fread overflow, crt-vscanf huge width & short %c, O_EXCL, com-alloc & w32-heap-create overflow
(let ((src #x250D00) (fmt1 #x250D20) (fmt2 #x250D40) (va #x250D60) (out #x250D80))
  (a5165-put-narrow src "ab")
  (a5165-put-narrow fmt1 "%5c")
  (a5165-put-narrow fmt2 "%999999999999d")
  (mem-write 64 va out :le)
  (a5165-check "crt-vscanf %5c on short input -> 0" (crt-vscanf src 2 fmt1 va 0) 0)
  (a5165-put-narrow src "42")
  (a5165-check "crt-vscanf huge width -> 1" (crt-vscanf src 2 fmt2 va 0) 1)
  (a5165-check "crt-vscanf huge width val=42" (mem-read 32 out :le) 42)
  ;; O_EXCL refuses existing file with EEXIST
  (let ((prog "/jail/drive/app.exe") (p #x250DC0))
    (lib:ref-host-file-put "/jail/drive/excl.txt" (map 'vector #'char-code "X"))
    (setq *prog-path* +buf-base+ *prog-len* (length prog) *prog-dir-len* 11)
    (dotimes (i (length prog)) (mem-write 8 (+ +buf-base+ i) (char-code (char prog i))))
    (a5165-put-narrow p "C:\\excl.txt")
    (crt-set-errno 0)
    (a5165-check "crt-open O_CREAT|O_EXCL existing -> -1"
                 (crt-open p (logior +crt-o-rdwr+ +crt-o-creat+ +crt-o-excl+) 0) (wrap 64 -1))
    (a5165-check "crt-open O_CREAT|O_EXCL errno=EEXIST" (crt-get-errno) +crt-eexist+))
  ;; com-alloc and w32-heap-create overflow guards
  (a5165-check "com-alloc(-1) -> 0" (com-alloc #xFFFFFFFFFFFFFFFF) 0)
  (a5165-check "w32-heap-create(-1) -> 0" (w32-heap-create 0 #xFFFFFFFFFFFFFFFF 0) 0)
  ;; kernelbase!kb-output-debug-a stages into kb-wconv2
  (a5165-put-narrow src "dbg-ok")
  (kb-output-debug-a src)
  (a5165-check "kb-output-debug-a staged into kb-wconv2" (mem-read 8 (kb-wconv2)) (char-code #\d)))

;; 22. Export-body checks for InitOnceExecuteOnce, ws2_32, crypt32, dinput8, mfplat GetTotalLength
(let ((e-io (win32-find-export "kernelbase.dll" "InitOnceExecuteOnce"))
      (e-send (win32-find-export "ws2_32.dll" "send"))
      (e-sendto (win32-find-export "ws2_32.dll" "sendto"))
      (e-bind (win32-find-export "ws2_32.dll" "bind"))
      (e-conn (win32-find-export "ws2_32.dll" "connect"))
      (e-sopt (win32-find-export "ws2_32.dll" "setsockopt"))
      (e-prot (win32-find-export "crypt32.dll" "CryptProtectData")))
  (a5165-check "kernelbase!InitOnceExecuteOnce present" (if (and e-io (getf e-io :body)) 1 0) 1)
  (a5165-check "ws2_32!send guards slen"
               (if (and e-send (eq (caadr (second (car (getf e-send :body)))) 'slen)) 1 0) 1)
  (a5165-check "ws2_32!sendto guards stolen"
               (if (and e-sendto (eq (car (third (second (car (getf e-sendto :body))))) 'stolen)) 1 0) 1)
  (a5165-check "ws2_32!bind guards slen"
               (if (and e-bind (eq (caadr (second (car (getf e-bind :body)))) 'slen)) 1 0) 1)
  (a5165-check "ws2_32!connect guards slen"
               (if (and e-conn (eq (caadr (second (car (getf e-conn :body)))) 'slen)) 1 0) 1)
  (a5165-check "ws2_32!setsockopt guards slen"
               (if (and e-sopt (eq (caar (second (car (getf e-sopt :body)))) 'slen)) 1 0) 1)
  (a5165-check "crypt32!CryptProtectData present" (if (and e-prot (getf e-prot :body)) 1 0) 1))
(dolist (fn '("$di8dev$Acquire" "$di8dev$Unacquire" "$di8dev$Poll" "$di8dev$SetCooperativeLevel"))
  (let* ((e (win32-find-export "dinput8.dll" fn))
         (head (and e (car (getf e :body)))))
    (a5165-check (format nil "dinput8!~A guards this=0" fn)
                 (if (and (consp head) (eq (car head) 'if)) 1 0) 1)))

(if (= *a5165-fail* 0)
    (format t "PASS: win32 audit 5165~%")
    (format t "~D failed~%" *a5165-fail*))
