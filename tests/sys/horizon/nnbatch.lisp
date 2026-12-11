;; Regression test for the ScarletNX Horizon nn batch:
;; nn::ngc, nn::pctl, nn::nsd, nn::prepo, and nn::libcwide.
(in-package :sys.horizon.nn)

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
  (hk/nnngc-finalize *cpu* obj)
  (format t "ngc after-fin=~X~%" (hk/nnngc-mask *cpu* obj cnt txt 0)))

;; 2. nn::pctl & nn::nsd
(let ((info (+ +base+ #xA00))
      (in (+ +base+ #xA40))
      (fqdn (+ +base+ #xB40))
      (env (+ +base+ #xC40)))
  (dotimes (i #x18) (ww8 (+ info i) #xAA))
  (hk/nnpctl-play-timer-display-info *cpu* info)
  (format t "pctl init=~D perm=~D rest=~D disp=~D,~D~%"
          (hk/nnpctl-initialize *cpu*) (hk/nnpctl-permitted *cpu* 1)
          (hk/nnpctl-no *cpu*) (wr8 info) (wr8 (+ info 1)))
  (put-cstr in "accounts.%.ndas.srv.nintendo.net")
  (format t "nsd resolve=~D fqdn=~S env-type=~D~%"
          (hk/nnnsd-resolve *cpu* fqdn in) (get-cstr fqdn) (hk/nnnsd-server-environment-type *cpu*))
  (hk/nnnsd-get-environment-identifier *cpu* env)
  (format t "nsd ident=~S~%" (get-cstr env)))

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
  (format t "prepo send ctx=(~D ~D) status=~D~%" (wr64 ctx) (wr32 (+ ctx 8)) (wr32 st)))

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
