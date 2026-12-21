;; Regression test for the ScarletNX Horizon nn batch:
;; nn::ngc, nn::pctl, nn::nsd, nn::prepo, and nn::libcwide.
(in-package :os.horizon.nn)

(defconstant +base+ #x06100000)
(defparameter *cpu* (make-a64))

(defun put-cstr (addr s)
  (dotimes (i (length s)) (ww8 (+ addr i) (char-code (char s i))))
  (ww8 (+ addr (length s)) 0))

(defun get-cstr (addr)
  (map 'string #'code-char (loop for i below 256 for c = (wr8 (+ addr i)) until (= c 0) collect c)))

(defun put-wstr (addr s)
  (dotimes (i (length s)) (ww32 (+ addr (* i 4)) (char-code (char s i))))
  (ww32 (+ addr (* (length s) 4)) 0))

(defun get-wstr (addr)
  (map 'string #'code-char (loop for i below 64 for c = (wr32 (+ addr (* i 4))) until (= c 0) collect c)))

(kernel-reset)
(prepo-reset)

;; 1. nn::ngc::ProfanityFilter
(let ((obj (+ +base+ #x800))
      (work (+ +base+ #x900))
      (txt (+ +base+ #x920))
      (cnt (+ +base+ #x960))
      (wptrs (+ +base+ #x970))
      (out (+ +base+ #x990)))
  (dotimes (i #x40) (ww8 (+ obj i) 0))
  (format t "ngc small=~X null=~X ok=~X again=~X ver=~D~%"
          (hk/nnngc-initialize *cpu* obj work #x1000 0)
          (hk/nnngc-initialize *cpu* obj 0 #x20000 0)
          (hk/nnngc-initialize *cpu* obj work #x20000 1)
          (hk/nnngc-initialize *cpu* obj work #x20000 0)
          (hk/nnngc-get-content-version *cpu* obj))
  (put-cstr txt "hello")
  (ww32 cnt 99)
  (format t "ngc mask utf8=~X count=~D~%" (hk/nnngc-mask *cpu* obj cnt txt 0) (wr32 cnt))
  (ww8 txt #xFF) (ww8 (+ txt 1) 0)
  (format t "ngc mask bad-utf8=~X~%" (hk/nnngc-mask *cpu* obj cnt txt 0))
  (ww8 txt #x00) (ww8 (+ txt 1) #xDC) (ww8 (+ txt 2) 0) (ww8 (+ txt 3) 0)
  (format t "ngc mask bad-utf16=~X~%" (hk/nnngc-mask16 *cpu* obj cnt txt 0))
  (put-cstr txt "ok")
  (ww64 wptrs txt)
  (ww32 out 5)
  (format t "ngc check=~X out0=~D~%" (hk/nnngc-check *cpu* obj out 0 wptrs 1) (wr32 out))
  ;; Overlong UTF-8 lead (0xC0 0x80), >U+10FFFF lead (0xF5), null word element, and null self
  (ww8 txt #xC0) (ww8 (+ txt 1) #x80) (ww8 (+ txt 2) 0)
  (let ((r-c0 (hk/nnngc-mask *cpu* obj cnt txt 0)))
    (ww8 txt #xF5) (ww8 (+ txt 1) #x80) (ww8 (+ txt 2) #x80) (ww8 (+ txt 3) #x80) (ww8 (+ txt 4) 0)
    (let ((r-f5 (hk/nnngc-mask *cpu* obj cnt txt 0)))
      (ww64 wptrs 0)
      (format t "ngc edge=(~X ~X word0=~X self=~X)~%"
              r-c0 r-f5
              (hk/nnngc-check *cpu* obj out 0 wptrs 1)
              (hk/nnngc-initialize *cpu* 0 work #x20000 0))))
  (hk/nnngc-finalize *cpu* 0)
  (hk/nnngc-finalize *cpu* obj)
  (format t "ngc after-fin=~X~%" (hk/nnngc-mask *cpu* obj cnt txt 0)))

;; 2. nn::pctl & nn::nsd
(let ((info (+ +base+ #xA00))
      (in (+ +base+ #xA40))
      (fqdn (+ +base+ #xB40))
      (env (+ +base+ #xC40)))
  (dotimes (i #x18) (ww8 (+ info i) #xAA))
  (hk/nnpctl-play-timer-display-info *cpu* info)
  (hk/nnpctl-play-timer-display-info *cpu* 0)
  (format t "pctl init=~D perm=~D rest=~D disp=~D,~D~%"
          (hk/nnpctl-initialize *cpu*) (hk/nnpctl-permitted *cpu* 1)
          (hk/nnpctl-no *cpu*) (wr8 info) (wr8 (+ info 1)))
  (put-cstr in "accounts.%.ndas.srv.nintendo.net")
  (format t "nsd resolve=~D fqdn=~S env-type=~D~%"
          (hk/nnnsd-resolve *cpu* fqdn in) (get-cstr fqdn) (hk/nnnsd-server-environment-type *cpu*))
  (hk/nnnsd-get-environment-identifier *cpu* env)
  (format t "nsd ident=~S~%" (get-cstr env))
  ;; In-place (out == in) '%' expansion must not corrupt following bytes; null pointers must not trap
  (put-cstr fqdn "a.%.%.z")
  (hk/nnnsd-resolve *cpu* fqdn fqdn)
  (hk/nnnsd-resolve *cpu* 0 in)
  (hk/nnnsd-resolve *cpu* fqdn 0)
  (hk/nnnsd-get-environment-identifier *cpu* 0)
  (format t "nsd inplace=~S~%" (get-cstr fqdn)))

;; 3. nn::prepo
(let ((rep (+ +base+ #xD00))
      (buf (+ +base+ #xD80))
      (ctx (+ +base+ #xDC0))
      (st (+ +base+ #xDE0)))
  (dotimes (i #x40) (ww8 (+ rep i) 0))
  (put-cstr rep "Bad_Event")
  (format t "prepo bad-id=~X~%" (hk/nnprepo-save/nn-prepo-play-report-0 *cpu* rep))
  (put-cstr rep "boot_ok")
  (ww64 (+ rep #x20) buf) (ww64 (+ rep #x28) 16) (ww64 (+ rep #x30) 12)
  (format t "prepo save=~X used=~D map=~2,'0X~2,'0X~2,'0X~%"
          (hk/nnprepo-save/nn-prepo-play-report-0 *cpu* rep)
          (wr64 (+ rep #x30)) (wr8 buf) (wr8 (+ buf 1)) (wr8 (+ buf 2)))
  (setf (aref (a64-x *cpu*) 8) ctx)
  (ww64 (+ rep #x28) buf) (ww64 (+ rep #x30) 16) (ww64 (+ rep #x38) 8)
  (hk/nnprepo-send/nn-prepo-play-report-1/nn-prepo-async-context-0 *cpu* rep 0)
  (hk/nnprepo-get-transmission-status *cpu* st)
  (format t "prepo send ctx=(~D ~D) status=~D~%" (wr64 ctx) (wr32 (+ ctx 8)) (wr32 st))
  ;; Null-pointer guards
  (setf (aref (a64-x *cpu*) 8) 0)
  (hk/nnprepo-send/nn-prepo-play-report-1/nn-prepo-async-context-0 *cpu* rep 0)
  (format t "prepo null=(~X ~D)~%"
          (hk/nnprepo-save/nn-prepo-play-report-0 *cpu* 0)
          (hk/nnprepo-get-transmission-status *cpu* 0)))

;; 4. nn::libcwide
(let ((wa (+ +base+ #xE00))
      (wb (+ +base+ #xE80))
      (wc (+ +base+ #xF00))
      (end (+ +base+ #xF80)))
  (put-wstr wa "AbC")
  (put-wstr wb "abc")
  (format t "wide class=(~D ~D ~D) case=~D cmp=~D len=~D~%"
          (hk/libc-iswalpha *cpu* (char-code #\A))
          (hk/libc-iswdigit *cpu* (char-code #\7))
          (hk/libc-iswspace *cpu* 32)
          (hk/libc-wcscasecmp *cpu* wa wb)
          (hk/libc-wcscmp *cpu* wa wb)
          (hk/libc-wcslen *cpu* wa))
  (hk/libc-wcscpy *cpu* wc wa)
  (hk/libc-wcscat *cpu* wc wb)
  (format t "wide cat=~S tol=~C tou=~C~%"
          (get-wstr wc) (code-char (hk/libc-towlower *cpu* 65)) (code-char (hk/libc-towupper *cpu* 122)))
  (put-wstr wa "  -0x2a!")
  (let ((v (hk/libc-wcstol *cpu* wa end 0)))
    (format t "wide wcstol=~D rem=~C~%"
            (if (logbitp 63 v) (- v #x10000000000000000) v)
            (code-char (wr32 (wr64 end)))))
  (put-wstr wa "  -12.5! ")
  (let ((wd (hk/libc-wcstod *cpu* wa end)))
    (put-wstr wb "0.25")
    (format t "wide wcstod=~16,'0X rem=~C wcstof=~8,'0X~%"
            wd (code-char (wr32 (wr64 end))) (hk/libc-wcstof *cpu* wb 0))))

;; 5. Address-keyed nn::os::MutexType / nn::os::Mutex & ConditionVariableType
(sync-mtx-reset)
(let ((m1 (+ +base+ #x1000))
      (m2 (+ +base+ #x1040))
      (m3 (+ +base+ #x1080))
      (cv (+ +base+ #x10C0)))
  (dotimes (i #x40) (ww8 (+ m1 i) 0) (ww8 (+ m2 i) 0) (ww8 (+ m3 i) 0))
  ;; Normal recursive mutex
  (hk/os-mutex-init *cpu* m1 1 0)
  (hk/os-mutex-lock *cpu* m1)
  (let ((try-rec (hk/os-mutex-trylock *cpu* m1))
        (mine1 (hk/os-mutex-mine *cpu* m1)))
    (hk/os-mutex-unlock *cpu* m1)
    (let ((mine-mid (hk/os-mutex-mine *cpu* m1)))
      (hk/os-mutex-unlock *cpu* m1)
      (format t "mtx rec try=~D mine=(~D ~D ~D)~%"
              try-rec mine1 mine-mid (hk/os-mutex-mine *cpu* m1))))
  ;; Statically-zeroed mutex without InitializeMutex, plus moved address m2, plus unowned unlock
  (hk/os-mutex-lock *cpu* m2)
  (let ((zero-mine (hk/os-mutex-mine *cpu* m2))
        (zero-try (hk/os-mutex-trylock *cpu* m2))
        (m2-bytes-zero (loop for i below 32 always (= (wr8 (+ m2 i)) 0))))
    (hk/os-mutex-unlock *cpu* m2)
    (hk/os-mutex-unlock *cpu* m2) ; unowned unlock does not abort
    (hk/os-mutex-unlock *cpu* m3) ; uninitialized unlock does not abort
    (hk/os-mutex-lock *cpu* m3)   ; moved / new address works cleanly
    (let ((moved-mine (hk/os-mutex-mine *cpu* m3)))
      (hk/os-mutex-unlock *cpu* m3)
      (hk/os-mutex-fini *cpu* m1)
      (hk/os-mutex-fini *cpu* m2)
      (hk/os-mutex-fini *cpu* m3)
      (format t "mtx zero mine=~D try=~D untouched=~A moved=~D after-fini=~D~%"
              zero-mine zero-try m2-bytes-zero moved-mine (hk/os-mutex-mine *cpu* m3))))
  ;; Two-thread contention & CV wake across thread slots 0 and 1
  (let ((cpu1 (make-a64)))
    (setf (aref *k-cpu* 0) *cpu* (aref *k-cpu* 1) cpu1
          (aref *thr-state* 0) thread-ready (aref *thr-state* 1) thread-ready)
    (setq *thr-current* 0)
    (hk/os-mutex-init *cpu* m1 0 0)
    (hk/os-mutex-lock *cpu* m1)
    (setq *thr-current* 1)
    (let ((t1-try-busy (hk/os-mutex-trylock cpu1 m1)))
      (hk/os-mutex-lock cpu1 m1)
      (let ((t1-blocked (= (aref *thr-state* 1) thread-waiting)))
        (setq *thr-current* 0)
        (hk/os-mutex-unlock *cpu* m1)
        (let ((t1-woken (= (aref *thr-state* 1) thread-ready))
              (t1-owns (progn (setq *thr-current* 1) (hk/os-mutex-mine cpu1 m1))))
          ;; Thread 1 waits on CV (releasing m1), thread 0 signals CV, thread 1 reacquires m1
          (hk/os-cv-type-timed-wait cpu1 cv m1 1000000)
          (let ((t1-cv-wait (= (aref *thr-state* 1) thread-waiting))
                (t1-released (progn (setq *thr-current* 0) (hk/os-mutex-mine *cpu* m1))))
            (hk/os-cv-type-signal *cpu* cv)
            (let ((t1-cv-woken (= (aref *thr-state* 1) thread-ready)))
              (setq *thr-current* 1)
              (setf (aref (a64-x cpu1) 0) rc-ok)
              (setq *hook-resumed* 1 *hook-woke* rc-ok)
              (let ((cv-ret (hk/os-cv-type-timed-wait cpu1 cv m1 1000000)))
                (setq *hook-resumed* 0)
                (let ((t1-reacq (hk/os-mutex-mine cpu1 m1)))
                  (hk/os-mutex-unlock cpu1 m1)
                  (hk/os-mutex-fini cpu1 m1)
                  (setq *thr-current* 0)
                  (format t "mtx contend busy=~D blk=~A wake=~A owns=~D cv=(~A ~D ~A ~D ~D)~%"
                          t1-try-busy t1-blocked t1-woken t1-owns
                          t1-cv-wait t1-released t1-cv-woken cv-ret t1-reacq))))))))))
