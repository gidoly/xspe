;;;; w32p4.lisp - win32_5176_p4: stub one-time notices, strtod ERANGE,
;;;; abandoned mutexes, and file share modes (issue #5176).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.win32)

(defvar *p4-fail* 0)
(defun p4-check (what got want)
  (unless (eql got want)
    (incf *p4-fail*)
    (format t "FAIL: ~A: got ~X, want ~X~%" what got want)))

(defun p4-put-narrow (addr str)
  (dotimes (i (length str))
    (mem-write 8 (+ addr i) (char-code (char str i))))
  (mem-write 8 (+ addr (length str)) 0)
  addr)

(defun p4-put-wide (addr str)
  (dotimes (i (length str))
    (mem-write 16 (+ addr (* 2 i)) (char-code (char str i)) :le))
  (mem-write 16 (+ addr (* 2 (length str))) 0 :le)
  addr)

(defun p4-substr-p (needle haystack)
  (if (search needle haystack) 1 0))

;; 1. Verify expected DLL exports have bodies (and _access/_stat64 remain real implementations)
(flet ((has-body (dll name)
         (let ((e (win32-find-export dll name)))
           (if (and e (getf e :body)) 1 0))))
  (dolist (fn '("fflush" "_dup" "_mkdir" "_access" "_stat64"))
    (p4-check (format nil "ucrtbase.dll!~A has body" fn) (has-body "ucrtbase.dll" fn) 1))
  (dolist (fn '("SHFileOperationA" "SHFileOperationW"))
    (p4-check (format nil "shell32.dll!~A has body" fn) (has-body "shell32.dll" fn) 1))
  (p4-check "opengl32.dll!wglSwapBuffers has body" (has-body "opengl32.dll" "wglSwapBuffers") 1))

;; Reset state
(obj-reset)
(file-reset)
(vm-reset)
(sy-reset)
(thread-reset)
(setf (isa.x86:x86-gsbase *cpu*) (thread-teb 0))
(stage-reset)
(setq *crt-stub-said* 0 *sh32-stub-said* 0 *wgl-stub-said* 0)

;; 2. Stub one-time notices: fire once on first call, silent on second call
(let ((s1 (with-output-to-string (*standard-output*) (p4-check "fflush #1" (crt-fflush 0) 0)))
      (s2 (with-output-to-string (*standard-output*) (p4-check "fflush #2" (crt-fflush 0) 0))))
  (p4-check "fflush logs once" (p4-substr-p "fflush" s1) 1)
  (p4-check "fflush silent #2" (length s2) 0))

(let ((s1 (with-output-to-string (*standard-output*) (p4-check "_mkdir #1" (crt-stub-mkdir 0) 0)))
      (s2 (with-output-to-string (*standard-output*) (p4-check "_mkdir #2" (crt-stub-mkdir 0) 0))))
  (p4-check "_mkdir logs once" (p4-substr-p "_mkdir" s1) 1)
  (p4-check "_mkdir silent #2" (length s2) 0))

(let ((s1 (with-output-to-string (*standard-output*) (p4-check "_dup #1" (crt-stub-dup 0) 0)))
      (s2 (with-output-to-string (*standard-output*) (p4-check "_dup #2" (crt-stub-dup 0) 0))))
  (p4-check "_dup logs once" (p4-substr-p "_dup" s1) 1)
  (p4-check "_dup silent #2" (length s2) 0))

(let ((s1 (with-output-to-string (*standard-output*) (p4-check "wglSwapBuffers #1" (wgl-swap-buffers #x100) 1)))
      (s2 (with-output-to-string (*standard-output*) (p4-check "wglSwapBuffers #2" (wgl-swap-buffers #x100) 1))))
  (p4-check "wglSwapBuffers logs once" (p4-substr-p "wglSwapBuffers" s1) 1)
  (p4-check "wglSwapBuffers silent #2" (length s2) 0))

;; SHFileOperation with unimplemented wFunc = 2 (FO_COPY) logs once and returns 0
(let ((op #x240000))
  (guest-zero op 64)
  (mem-write 32 (+ op 8) 2 :le) ; FO_COPY
  (let ((s1 (with-output-to-string (*standard-output*) (p4-check "SHFileOperation #1" (sh32-file-op op 0 +fs-out+) 0)))
        (s2 (with-output-to-string (*standard-output*) (p4-check "SHFileOperation #2" (sh32-file-op op 0 +fs-out+) 0))))
    (p4-check "SHFileOperation logs once" (p4-substr-p "SHFileOperation" s1) 1)
    (p4-check "SHFileOperation silent #2" (length s2) 0)))

;; 3. strtod / wcstod / strtof / wcstof exact IEEE-754 bits, endptr, and ERANGE
(crt-ensure-init)
(let ((sb #x241000) (wb #x241200) (ep #x241400))
  ;; Normal value + endptr
  (p4-put-narrow sb "3.5xyz")
  (crt-set-errno 0)
  (p4-check "strtod 3.5 bits" (crt-strtod sb ep 0 0) #x400C000000000000)
  (p4-check "strtod 3.5 endptr" (mem-read 64 ep :le) (+ sb 3))
  (p4-check "strtod 3.5 errno" (crt-get-errno) 0)

  ;; Zero with huge negative exponent: 0e-400 -> 0.0, no ERANGE
  (p4-put-narrow sb "0e-400")
  (crt-set-errno 0)
  (p4-check "strtod 0e-400 bits" (crt-strtod sb 0 0 0) 0)
  (p4-check "strtod 0e-400 errno" (crt-get-errno) 0)

  ;; Literal inf -> +Inf, no ERANGE
  (p4-put-narrow sb "inf")
  (crt-set-errno 0)
  (p4-check "strtod inf bits" (crt-strtod sb 0 0 0) #x7FF0000000000000)
  (p4-check "strtod inf errno" (crt-get-errno) 0)

  ;; Exact DBL_MAX boundary (single-rounded, no double-rounding)
  (p4-put-narrow sb "1.7976931348623157e308")
  (crt-set-errno 0)
  (p4-check "strtod DBL_MAX bits" (crt-strtod sb 0 0 0) #x7FEFFFFFFFFFFFFF)
  (p4-check "strtod DBL_MAX errno" (crt-get-errno) 0)

  (p4-put-narrow sb "1.7976931348623158e308")
  (crt-set-errno 0)
  (p4-check "strtod DBL_MAX+eps bits" (crt-strtod sb 0 0 0) #x7FEFFFFFFFFFFFFF)
  (p4-check "strtod DBL_MAX+eps errno" (crt-get-errno) 0)

  (p4-put-narrow sb "1.7976931348623159e308")
  (crt-set-errno 0)
  (p4-check "strtod DBL_MAX overflow bits" (crt-strtod sb 0 0 0) #x7FF0000000000000)
  (p4-check "strtod DBL_MAX overflow errno" (crt-get-errno) +crt-erange+)

  (p4-put-narrow sb "1.8e308")
  (crt-set-errno 0)
  (p4-check "strtod 1.8e308 bits" (crt-strtod sb 0 0 0) #x7FF0000000000000)
  (p4-check "strtod 1.8e308 errno" (crt-get-errno) +crt-erange+)

  ;; Overflow & negative overflow
  (p4-put-narrow sb "1e400")
  (crt-set-errno 0)
  (p4-check "strtod 1e400 bits" (crt-strtod sb 0 0 0) #x7FF0000000000000)
  (p4-check "strtod 1e400 errno" (crt-get-errno) +crt-erange+)

  (p4-put-narrow sb "-1e400")
  (crt-set-errno 0)
  (p4-check "strtod -1e400 bits" (crt-strtod sb 0 0 0) #xFFF0000000000000)
  (p4-check "strtod -1e400 errno" (crt-get-errno) +crt-erange+)

  ;; Exact DBL_MIN, negative exponents, and subnormals
  (p4-put-narrow sb "2.2250738585072014e-308")
  (crt-set-errno 0)
  (p4-check "strtod DBL_MIN bits" (crt-strtod sb 0 0 0) #x0010000000000000)
  (p4-check "strtod DBL_MIN errno" (crt-get-errno) 0)

  (p4-put-narrow sb "5e-324")
  (crt-set-errno 0)
  (p4-check "strtod DBL_TRUE_MIN bits" (crt-strtod sb 0 0 0) #x0000000000000001)
  (p4-check "strtod DBL_TRUE_MIN errno" (crt-get-errno) +crt-erange+)

  (p4-put-narrow sb "1e-50")
  (crt-set-errno 0)
  (p4-check "strtod 1e-50 bits" (crt-strtod sb 0 0 0) #x358DEE7A4AD4B81F)
  (p4-check "strtod 1e-50 errno" (crt-get-errno) 0)

  (p4-put-narrow sb "3e-308")
  (crt-set-errno 0)
  (p4-check "strtod 3e-308 bits" (crt-strtod sb 0 0 0) #x00159283684DBA77)
  (p4-check "strtod 3e-308 errno" (crt-get-errno) 0)

  ;; Underflow (+0.0 and -0.0)
  (p4-put-narrow sb "1e-400")
  (crt-set-errno 0)
  (p4-check "strtod 1e-400 bits" (crt-strtod sb 0 0 0) 0)
  (p4-check "strtod 1e-400 errno" (crt-get-errno) +crt-erange+)

  (p4-put-narrow sb "-1e-400")
  (crt-set-errno 0)
  (p4-check "strtod -1e-400 bits" (crt-strtod sb 0 0 0) #x8000000000000000)
  (p4-check "strtod -1e-400 errno" (crt-get-errno) +crt-erange+)

  ;; Hex float boundaries & subnormals
  (p4-put-narrow sb "0x1p1023")
  (crt-set-errno 0)
  (p4-check "strtod 0x1p1023 bits" (crt-strtod sb 0 0 0) #x7FE0000000000000)
  (p4-check "strtod 0x1p1023 errno" (crt-get-errno) 0)

  (p4-put-narrow sb "0x1p1024")
  (crt-set-errno 0)
  (p4-check "strtod 0x1p1024 bits" (crt-strtod sb 0 0 0) #x7FF0000000000000)
  (p4-check "strtod 0x1p1024 errno" (crt-get-errno) +crt-erange+)

  (p4-put-narrow sb "0x1p-1022")
  (crt-set-errno 0)
  (p4-check "strtod 0x1p-1022 bits" (crt-strtod sb 0 0 0) #x0010000000000000)
  (p4-check "strtod 0x1p-1022 errno" (crt-get-errno) 0)

  (p4-put-narrow sb "0x1p-1074")
  (crt-set-errno 0)
  (p4-check "strtod 0x1p-1074 bits" (crt-strtod sb 0 0 0) #x0000000000000001)
  (p4-check "strtod 0x1p-1074 errno" (crt-get-errno) +crt-erange+)

  ;; Long digit string ("1" + 200 zeros + "e108" == 1e308) stays within 1023-bit limit
  (let ((long-str (concatenate 'string "1" (make-string 200 :initial-element #\0) "e108")))
    (p4-put-narrow sb long-str)
    (crt-set-errno 0)
    (p4-check "strtod 1+200z+e108 bits" (crt-strtod sb 0 0 0) #x7FE1CCF385EBC8A0)
    (p4-check "strtod 1+200z+e108 errno" (crt-get-errno) 0))

  ;; Wide overflow + endptr: L"1e400!"
  (p4-put-wide wb "1e400!")
  (crt-set-errno 0)
  (p4-check "wcstod 1e400 bits" (crt-strtod wb ep 0 1) #x7FF0000000000000)
  (p4-check "wcstod 1e400 endptr" (mem-read 64 ep :le) (+ wb 10))
  (p4-check "wcstod 1e400 errno" (crt-get-errno) +crt-erange+)

  ;; Single-precision (strtof / wcstof): overflow, hex overflow, subnormal, underflow
  (p4-put-narrow sb "1e39")
  (crt-set-errno 0)
  (p4-check "strtof 1e39 bits" (crt-strtod sb 0 1 0) #x7F800000)
  (p4-check "strtof 1e39 errno" (crt-get-errno) +crt-erange+)

  (p4-put-narrow sb "0x1.ffffffp127")
  (crt-set-errno 0)
  (p4-check "strtof 0x1.ffffffp127 bits" (crt-strtod sb 0 1 0) #x7F800000)
  (p4-check "strtof 0x1.ffffffp127 errno" (crt-get-errno) +crt-erange+)

  (p4-put-narrow sb "1e-40")
  (crt-set-errno 0)
  (p4-check "strtof 1e-40 subnormal bits" (crt-strtod sb 0 1 0) #x000116C2)
  (p4-check "strtof 1e-40 subnormal errno" (crt-get-errno) +crt-erange+)

  (p4-put-wide wb "1e-50")
  (crt-set-errno 0)
  (p4-check "wcstof 1e-50 bits" (crt-strtod wb 0 1 1) 0)
  (p4-check "wcstof 1e-50 errno" (crt-get-errno) +crt-erange+))

;; 4. Mutex create/release/abandon & WFMO (waitAll=0 and waitAll=1, sync-only and mixed thread+sync)
(thread-reset)
(sy-reset)
(setq *thr-count* 4)
(setf (aref *thr-state* 0) +thr-run+
      (aref *thr-state* 1) +thr-run+
      (aref *thr-state* 2) +thr-run+
      (aref *thr-state* 3) +thr-run+)
;; 4a. CreateMutexW(owned=1) on thread 1, release, and verify thread 0 can acquire it
(setq *thr-cur* 1 *thr-current-id* (thread-id-of 1))
(let ((mh (kb-create-mutex-w 0 1 #x1F0001)))
  (p4-check "CreateMutexW(owned=1) non-null" (if (/= mh 0) 1 0) 1)
  (let ((idx (obj-payload mh)))
    (p4-check "CreateMutexW(owned=1) state=1" (aref *sy-state* idx) 1)
    (p4-check "CreateMutexW(owned=1) owner=thr1" (aref *sy-aux* idx) (thread-id-of 1))
    ;; Thread 0 cannot acquire while owned by thread 1, and cannot release it
    (setq *thr-cur* 0 *thr-current-id* (thread-id-of 0))
    (p4-check "owned by thr1 -> thr0 timeout" (kb-wait-single mh 0 0) #x102)
    (p4-check "thr0 release fails" (kb-release-mutex mh) 0)
    (p4-check "thr0 release last-error=288" (w32-get-last-error) 288)
    ;; Thread 1 releases it -> state=0, owner=0 -> thread 0 acquires cleanly with WAIT_0
    (setq *thr-cur* 1 *thr-current-id* (thread-id-of 1))
    (p4-check "thr1 release succeeds" (kb-release-mutex mh) 1)
    (p4-check "after thr1 release state=0" (aref *sy-state* idx) 0)
    (p4-check "after thr1 release owner=0" (aref *sy-aux* idx) 0)
    (setq *thr-cur* 0 *thr-current-id* (thread-id-of 0))
    (p4-check "thr0 acquires after release" (kb-wait-single mh 0 0) +status-wait-0+)
    (p4-check "thr0 release succeeds" (kb-release-mutex mh) 1)
    (obj-close mh)))

;; 4b. CreateMutexW(owned=1) on thread 1, thread 1 exits -> abandoned -> thread 0 gets WAIT_ABANDONED
(setq *thr-cur* 1 *thr-current-id* (thread-id-of 1))
(let ((mh (kb-create-mutex-w 0 1 #x1F0001)))
  (let ((idx (obj-payload mh)))
    (setq *thr-cur* 0 *thr-current-id* (thread-id-of 0))
    (p4-check "mutex owned by thr1 -> timeout" (kb-wait-single mh 0 0) #x102)
    ;; Thread 1 exits while holding the mutex
    (thread-exit 1 0)
    (p4-check "mutant state cleared on exit" (aref *sy-state* idx) 0)
    (p4-check "mutant owner cleared on exit" (aref *sy-aux* idx) 0)
    (p4-check "mutant abandoned flag set" (aref *sy-aux2* idx) 1)
    ;; Thread 0 acquires it -> STATUS_ABANDONED_WAIT_0 (#x80)
    (p4-check "wait acquires abandoned mutex" (kb-wait-single mh 0 0) +status-abandoned-wait-0+)
    (p4-check "mutant now owned by thr0" (aref *sy-aux* idx) (thread-id-of 0))
    (p4-check "mutant abandoned flag cleared" (aref *sy-aux2* idx) 0)
    ;; Release and re-acquire cleanly -> STATUS_WAIT_0 (0)
    (p4-check "release after abandon" (kb-release-mutex mh) 1)
    (p4-check "re-acquire is normal WAIT_0" (kb-wait-single mh 0 0) +status-wait-0+)
    (p4-check "final release" (kb-release-mutex mh) 1)
    (obj-close mh)))

;; 4c. WFMO sync-only (waitAll=0 and waitAll=1) with abandoned mutex from thread 2
(setq *thr-cur* 2 *thr-current-id* (thread-id-of 2))
(let ((m-ab1 (kb-create-mutex-w 0 1 #x1F0001))
      (m-ab2 (kb-create-mutex-w 0 1 #x1F0001))
      (m-held (kb-create-mutex-w 0 0 #x1F0001))
      (harr #x242100))
  (setq *thr-cur* 0 *thr-current-id* (thread-id-of 0))
  (let ((ev (kb-create-event-w 0 1 0 #x1F0003)))
    (thread-exit 2 0)
    ;; waitAll=0: [ev (unsignalled), m-ab1 (abandoned)] -> STATUS_ABANDONED_WAIT_0 + 1 (#x81)
    (mem-write 64 harr ev :le)
    (mem-write 64 (+ harr 8) m-ab1 :le)
    (p4-check "WFMO waitAll=0 abandoned idx 1" (kb-wait-multiple 2 harr 0 0 0) (+ +status-abandoned-wait-0+ 1))
    (p4-check "WFMO waitAll=0 release m-ab1" (kb-release-mutex m-ab1) 1)
    ;; waitAll=1: [m-held (free), m-ab2 (abandoned)] -> STATUS_ABANDONED_WAIT_0 (#x80)
    (mem-write 64 harr m-held :le)
    (mem-write 64 (+ harr 8) m-ab2 :le)
    (p4-check "WFMO waitAll=1 abandoned" (kb-wait-multiple 2 harr 1 0 0) +status-abandoned-wait-0+)
    (p4-check "WFMO waitAll=1 release m-held" (kb-release-mutex m-held) 1)
    (p4-check "WFMO waitAll=1 release m-ab2" (kb-release-mutex m-ab2) 1)
    (obj-close ev))
  (obj-close m-ab1)
  (obj-close m-ab2)
  (obj-close m-held))

;; 4d. WFMO mixed thread+sync (has-thr=1) for BOTH waitAll=0 and waitAll=1
(setq *thr-cur* 3 *thr-current-id* (thread-id-of 3))
(let ((m-mix1 (kb-create-mutex-w 0 1 #x1F0001))
      (m-mix2 (kb-create-mutex-w 0 1 #x1F0001))
      (h-thr0 (obj-new +obj-thread+ (thread-id-of 0) #x1F03FF)) ; still running -> NOT ready
      (h-thr3 (obj-new +obj-thread+ (thread-id-of 3) #x1F03FF)) ; will exit -> ready
      (harr #x242200))
  (setq *thr-cur* 0 *thr-current-id* (thread-id-of 0))
  (thread-exit 3 0)
  ;; waitAll=0: [h-thr0 (running, not ready), m-mix1 (abandoned)] -> STATUS_ABANDONED_WAIT_0 + 1 (#x81)
  (mem-write 64 harr h-thr0 :le)
  (mem-write 64 (+ harr 8) m-mix1 :le)
  (p4-check "WFMO mixed waitAll=0 abandoned idx 1" (kb-wait-multiple 2 harr 0 0 0) (+ +status-abandoned-wait-0+ 1))
  (p4-check "WFMO mixed waitAll=0 release" (kb-release-mutex m-mix1) 1)
  ;; waitAll=1: [h-thr3 (exited, ready), m-mix2 (abandoned)] -> STATUS_ABANDONED_WAIT_0 (#x80)
  (mem-write 64 harr h-thr3 :le)
  (mem-write 64 (+ harr 8) m-mix2 :le)
  (p4-check "WFMO mixed waitAll=1 abandoned" (kb-wait-multiple 2 harr 1 0 0) +status-abandoned-wait-0+)
  (p4-check "WFMO mixed waitAll=1 release" (kb-release-mutex m-mix2) 1)
  (obj-close h-thr0)
  (obj-close h-thr3)
  (obj-close m-mix1)
  (obj-close m-mix2))

;; 5. File share modes
(let ((data (map 'vector #'char-code "SHARE-TEST-DATA"))
      (nested (map 'vector #'char-code "NESTED"))
      (p-low #x243000) (p-up #x243200) (p-dir #x243400)
      (inv #xFFFFFFFFFFFFFFFF))
  (lib:ref-host-file-put "/jail/drive/share.txt" data)
  (lib:ref-host-file-put "/jail/drive/sub/nested.txt" nested)
  (let ((prog "/jail/drive/app.exe"))
    (setq *prog-path* +buf-base+
          *prog-len* (length prog)
          *prog-dir-len* 11)
    (dotimes (i (length prog))
      (mem-write 8 (+ +buf-base+ i) (char-code (char prog i)))))
  (p4-put-wide p-low "C:\\share.txt")
  (p4-put-wide p-up "C:\\SHARE.TXT")
  (p4-put-wide p-dir "C:\\sub")

  ;; Exclusive open (share = 0) rejects second conflicting open (including case-insensitive path)
  (let ((h1 (kb-create-file-w p-low #x80000000 0 3 0))) ; GENERIC_READ, share=0, OPEN_EXISTING
    (p4-check "exclusive open succeeds" (if (/= h1 inv) 1 0) 1)
    (p4-check "second open rejected (exact)" (kb-create-file-w p-low #x80000000 1 3 0) inv)
    (p4-check "second open last-error=32" (w32-get-last-error) 32)
    (p4-check "second open rejected (case-insensitive)" (kb-create-file-w p-up #x80000000 1 3 0) inv)
    (p4-check "case-insensitive last-error=32" (w32-get-last-error) 32)
    ;; Read-attributes-only open (#x80 = FILE_READ_ATTRIBUTES) succeeds even with share=0
    (let ((ha (kb-create-file-w p-low #x80 0 3 0)))
      (p4-check "read-attributes-only allowed" (if (/= ha inv) 1 0) 1)
      (when (/= ha inv) (obj-close ha)))
    ;; MAXIMUM_ALLOWED (#x02000000) does not bypass sharing checks
    (p4-check "MAXIMUM_ALLOWED rejected on exclusive" (kb-create-file-w p-low #x02000000 7 3 0) inv)
    (p4-check "MAXIMUM_ALLOWED last-error=32" (w32-get-last-error) 32)
    (obj-close h1))

  ;; After closing h1, reopen with FILE_SHARE_READ (1) allows concurrent readers, rejects writer & exclusive reader
  (let ((h2 (kb-create-file-w p-low #x80000000 1 3 0)))
    (p4-check "reopen FILE_SHARE_READ succeeds" (if (/= h2 inv) 1 0) 1)
    (let ((h3 (kb-create-file-w p-up #x80000000 1 3 0)))
      (p4-check "concurrent reader succeeds" (if (/= h3 inv) 1 0) 1)
      ;; Writer conflicts with h2/h3 (they do not share write)
      (p4-check "writer rejected on FILE_SHARE_READ" (kb-create-file-w p-low #x40000000 1 3 0) inv)
      (p4-check "writer last-error=32" (w32-get-last-error) 32)
      ;; Exclusive reader conflicts with h2/h3 (new open has share=0 while existing has READ)
      (p4-check "exclusive reader rejected" (kb-create-file-w p-low #x80000000 0 3 0) inv)
      (p4-check "exclusive reader last-error=32" (w32-get-last-error) 32)
      (when (/= h3 inv) (obj-close h3)))
    (obj-close h2))

  ;; After closing all readers, exclusive writer succeeds
  (let ((h4 (kb-create-file-w p-low #x40000000 0 3 0)))
    (p4-check "reopen exclusive writer after close" (if (/= h4 inv) 1 0) 1)
    (when (/= h4 inv) (obj-close h4)))

  ;; Directory handles (FILE_FLAG_BACKUP_SEMANTICS = #x02000000) never spuriously conflict
  (let ((d1 (kb-create-file-w p-dir #x80000000 0 3 #x02000000))
        (d2 (kb-create-file-w p-dir #x80000000 0 3 #x02000000)))
    (p4-check "dir open #1" (if (/= d1 inv) 1 0) 1)
    (p4-check "dir open #2 no sharing conflict" (if (/= d2 inv) 1 0) 1)
    (when (/= d2 inv) (obj-close d2))
    (when (/= d1 inv) (obj-close d1))))

(if (= *p4-fail* 0)
    (format t "PASS: win32 stubs, mutex, share modes~%")
    (format t "~D failed~%" *p4-fail*))
