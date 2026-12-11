;; Regression test for libcfp, libcfmt, libcxxstr, condvar, audioapplet, and audiodev hooks.
(in-package :sys.horizon.nn)

(defconstant +base+ #x06100000)
(defparameter *cpu* (make-a64))

(defun put-cstr (addr s)
  (dotimes (i (length s)) (ww8 (+ addr i) (char-code (char s i))))
  (ww8 (+ addr (length s)) 0))

(defun get-cstr (addr)
  (map 'string #'code-char (loop for i below 256 for c = (wr8 (+ addr i)) until (= c 0) collect c)))

(kernel-reset)
(audiodev-reset)
(setf (aref *k-handle* 0) #x00001001)

;; 1. libcfp: IEEE-754 float math, __fpclassifyf, strtod/strtof/atof
(let ((ep (+ +base+ #x10))
      (ip (+ +base+ #x18))
      (fstr (+ +base+ #x20))
      (fend (+ +base+ #x60)))
  (format t "fp fabs=~16,'0X cls=(~D ~D ~D ~D ~D)~%"
          (hk/libc-fabs *cpu* #xC00C000000000000)                  ; -3.5 -> 3.5 (#x400C...)
          (hk/libc-fpclassifyf *cpu* #x7FC00000)                    ; NaN -> 0
          (hk/libc-fpclassifyf *cpu* #xFF800000)                    ; -Inf -> 1
          (hk/libc-fpclassifyf *cpu* #x80000000)                    ; -0.0 -> 2
          (hk/libc-fpclassifyf *cpu* #x00000001)                    ; subnormal -> 3
          (hk/libc-fpclassifyf *cpu* #x3F800000))                   ; 1.0f -> 4
  (let ((fr1 (hk/libc-frexp *cpu* #x4018000000000000 ep))           ; 6.0 -> 0.75 (#x3FE8...), e=3
        (e1 (sext 32 (wr32 ep)))
        (fr2 (hk/libc-frexp *cpu* #x0000000000000001 ep))           ; 2^-1074 -> 0.5 (#x3FE0...), e=-1073
        (e2 (sext 32 (wr32 ep))))
    (format t "fp frexp=(~16,'0X ~D) (~16,'0X ~D)~%" fr1 e1 fr2 e2)
    (format t "fp ldexp=(~16,'0X ~16,'0X)~%"
            (hk/libc-ldexp *cpu* fr1 e1)
            (hk/libc-ldexp *cpu* fr2 e2)))
  (let ((mf (hk/libc-modf *cpu* #xC00A000000000000 ip)))            ; -3.25 -> ip=-3.0, frac=-0.25
    (format t "fp modf=(~16,'0X ~16,'0X)~%" (wr64 ip) mf))
  (put-cstr fstr "  -12.5! ")
  (let ((d (hk/libc-strtod *cpu* fstr fend)))
    (format t "fp strtod=~16,'0X end=~C~%" d (code-char (wr8 (wr64 fend)))))
  (put-cstr fstr "0.25")
  (format t "fp strtof=~8,'0X atof=~16,'0X~%"
          (hk/libc-strtof *cpu* fstr 0)
          (hk/libc-atof *cpu* fstr)))

;; 2. libcfmt: snprintf, vsnprintf, puts, sscanf
(let ((buf (+ +base+ #x100))
      (fmt (+ +base+ #x200))
      (s1 (+ +base+ #x280))
      (s2 (+ +base+ #x2A0))
      (va (+ +base+ #x2C0))
      (gr (+ +base+ #x2E0))
      (n1 (+ +base+ #x320))
      (n2 (+ +base+ #x328))
      (nout (+ +base+ #x330)))
  (put-cstr fmt "%d %#x %-4s %p %%")
  (put-cstr s1 "hi")
  (setf (aref (a64-x *cpu*) 3) #xFFFFFFFFFFFFFFD6)                   ; -42
  (setf (aref (a64-x *cpu*) 4) #x2A)
  (setf (aref (a64-x *cpu*) 5) s1)
  (setf (aref (a64-x *cpu*) 6) #x1234)
  (let ((rc (hk/libc-snprintf *cpu* buf 64 fmt)))
    (format t "fmt snprintf=(~D ~S)~%" rc (get-cstr buf)))
  ;; va_list with gr_offs = -16, gr_top = gr + 16
  (ww64 gr 99)
  (ww64 (+ gr 8) s1)
  (ww64 va (+ +base+ #x300)) (ww64 (+ va 8) (+ gr 16)) (ww64 (+ va 16) 0)
  (ww32 (+ va 24) #xFFFFFFF0) (ww32 (+ va 28) 0)
  (put-cstr fmt "v=%d/%s")
  (format t "fmt vsnprintf=(~D ~S)~%" (hk/libc-vsnprintf *cpu* buf 64 fmt va) (get-cstr buf))
  (format t "fmt puts=")
  (hk/libc-puts *cpu* s1)
  (put-cstr s1 "42 abc -0x10")
  (put-cstr fmt "%d %s %i%n")
  (setf (aref (a64-x *cpu*) 2) n1
        (aref (a64-x *cpu*) 3) s2
        (aref (a64-x *cpu*) 4) n2
        (aref (a64-x *cpu*) 5) nout)
  (format t "fmt sscanf=~D vals=(~D ~S ~D n=~D)~%"
          (hk/libc-sscanf *cpu* s1 fmt)
          (sext 32 (wr32 n1)) (get-cstr s2) (sext 32 (wr32 n2)) (wr32 nout)))

;; 3. libcxxstr: std::string SSO + in-capacity long layout
(let ((so (+ +base+ #x400))
      (lo (+ +base+ #x420))
      (lbuf (+ +base+ #x440))
      (c1 (+ +base+ #x4A0))
      (c2 (+ +base+ #x4C0))
      (out (+ +base+ #x4E0)))
  (dotimes (i 24) (ww8 (+ so i) 0))
  (put-cstr c1 "abc")
  (put-cstr c2 "DEF")
  (hk/string-init *cpu* so c1 3)
  (hk/string-append-cstr *cpu* so c2)
  (hk/string-insert-cstr *cpu* so 3 c1)
  (hk/string-replace-cstr *cpu* so 3 3 c2)
  (hk/string-erase *cpu* so 6 3)
  (format t "str sso=~S cmp=~D find=~D at0=~C~%"
          (get-cstr (+ so 1))
          (hk/string-compare-cstr *cpu* so c1)
          (hk/string-find *cpu* so c2 0 3)
          (code-char (wr8 (hk/string-at *cpu* so 0))))
  ;; long string with capacity 63 at lbuf
  (ww64 lo (logior 64 1)) (ww64 (+ lo 8) 0) (ww64 (+ lo 16) lbuf) (ww8 lbuf 0)
  (hk/string-assign-cstr *cpu* lo c1)
  (hk/string-append-fill *cpu* lo 4 (char-code #\x))
  (let ((copied (hk/string-copy-out *cpu* lo out 20 1)))
    (ww8 (+ out copied) 0)
    (format t "str long=~S copied=(~D ~S) rfind=~D~%"
            (get-cstr lbuf) copied (get-cstr out)
            (hk/string-rfind-char *cpu* lo (char-code #\x) +str-npos+))))

;; 4. condvar: std::mutex, recursive_mutex, expired pthread_cond_timedwait
(let ((mx (+ +base+ #x500))
      (rm (+ +base+ #x540))
      (cv (+ +base+ #x580))
      (ts (+ +base+ #x5C0)))
  (dotimes (i #x40) (ww8 (+ mx i) 0) (ww8 (+ rm i) 0) (ww8 (+ cv i) 0))
  (hk/sync-mutex-lock *cpu* mx)
  (let ((try1 (hk/sync-mutex-try-lock *cpu* mx))
        (tag (wr32 (+ mx 4))))
    (ww64 ts 0) (ww64 (+ ts 8) 0)
    (let ((tw (hk/sync-pthread-cond-timedwait *cpu* cv mx ts)))
      (hk/sync-mutex-unlock *cpu* mx)
      (let ((try2 (hk/sync-mutex-try-lock *cpu* mx)))
        (hk/sync-mutex-unlock *cpu* mx)
        (hk/sync-cond-notify-one *cpu* cv)
        (hk/sync-cond-notify-all *cpu* cv)
        (format t "cv mutex try=(~D ~D) tag=~8,'0X timed=~D post=~8,'0X~%"
                try1 try2 tag tw (wr32 mx)))))
  (hk/sync-recursive-init *cpu* rm)
  (hk/sync-recursive-lock *cpu* rm)
  (hk/sync-recursive-lock *cpu* rm)
  (let ((rt (hk/sync-recursive-try-lock *cpu* rm))
        (cnt (wr32 (+ rm 4))))
    (dotimes (i 3) (hk/sync-recursive-unlock *cpu* rm))
    (format t "cv rec try=~D cnt=~D after=~8,'0X/~D~%" rt cnt (wr32 rm) (wr32 (+ rm 4)))))

;; 5. audioapplet & audiodev
(let ((vol (+ +base+ #x600))
      (devs (+ +base+ #x620))
      (act (+ +base+ #x720))
      (bad (+ +base+ #x820)))
  (ww32 vol 0)
  (put-cstr bad "OtherDevice")
  (let ((u0 (hk/nnaudio-get-dsp-usage *cpu*))
        (r0 (hk/nnaudio-applet-user *cpu* 1))
        (gv (hk/nnaudio-applet-get-volume *cpu* vol 1))
        (nd (hk/nnaudio-list-device-names *cpu* devs 4))
        (ch (hk/nnaudio-get-active-device-channel-count *cpu*)))
    (hk/nnaudio-get-active-device-name *cpu* act)
    (hk/nnaudio-set-device-output-volume *cpu* devs #x3F000000)
    (hk/nnaudio-set-device-auto-tune *cpu* 1)
    (format t "aud app=(~D ~D ~D ~8,'0X) dev=(~D ~S ch=~D ~S v=~8,'0X/~8,'0X tune=~D)~%"
            u0 r0 gv (wr32 vol) nd (get-cstr devs) ch (get-cstr act)
            (hk/nnaudio-get-device-output-volume *cpu* devs)
            (hk/nnaudio-get-device-output-volume *cpu* bad)
            (hk/nnaudio-is-device-auto-tune *cpu*)))
  (let ((fe (hk/nnaudio-applet-fade-event *cpu* 1 0 0))
        (evbuf (+ +base+ #x860)))
    (hk/nnaudio-acquire-device-notification *cpu* evbuf)
    (hk/nnaudio-acquire-device-output-event *cpu* evbuf)
    (hk/nnaudio-release-device-notification *cpu* evbuf)
    (format t "aud ev=(fade=~D attach-fn=~D destroy-fn=~D)~%"
            fe *hook-attach-event-fn* *hook-destroy-event-fn*)))
