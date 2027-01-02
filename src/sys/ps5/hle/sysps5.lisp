;;;; sysps5.lisp - Prospero OS (PS5) MLE syscall extensions (676..707) over src/os/orbis/hle/syscall.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Overrides the notinline hook ORBIS-PS5-SYSCALL (src/os/orbis/hle/syscall.lisp) with the PS5-only
;;;; Prospero kernel syscalls: FreeBSD 11 additions (wait6, Capsicum cap_*, bindat/connectat/chflagsat,
;;;; accept4, pipe2, aio_mlock, procctl, ppoll, futimens/utimensat, NUMA affinity) and Sony Prospero
;;;; extensions (cpumode_yield, APR 700..704 wired to ampr.lisp/kapr.lisp, get_phys_page_size 705,
;;;; begin/end_app_mount 706..707).
;;;;
;;;; Syscall numbers and semantics cross-referenced from [PROSPERITY]
;;;; (*(unverified: from [PROSPERITY])*), FreeBSD 11 sys/syscall.h, and [KYTYPS5].

(in-package :os.orbis)

(defun utimens-one-ok (ts)
  "one struct timespec for futimens/utimensat: valid nsec, or FreeBSD UTIME_NOW (-1) / UTIME_OMIT (-2)"
  (declare (type u64 ts))
  (let ((nsec (mem-read 64 (+ ts 8) :le)))
    (or (= nsec #xFFFFFFFFFFFFFFFF) (= nsec #xFFFFFFFFFFFFFFFE)
        (and (not (logbitp 63 (mem-read 64 ts :le))) (< nsec 1000000000)))))

(defun utimens-valid-p (ts)
  "times[2] for futimens/utimensat"
  (declare (type u64 ts))
  (and (utimens-one-ok ts) (utimens-one-ok (+ ts 16))))

(defun orbis-ps5-syscall (num a0 a1 a2 a3 a4 a5)
  "PS5 Prospero syscalls (676..707) -> non-negative result, SCE_KERNEL_ERROR_, or +ORBIS-NOSYS+"
  (declare (type u64 num a0 a1 a2 a3 a4 a5) (ignorable a0 a1 a2 a3 a4 a5))
  (case (wrap 32 num)
    ;; 676: sys_cpumode_yield
    (676 (orbis-syscall-yield))
    ;; 677: sys_wait6(idtype, id, *status, options, *wrusage, *info) -> ECHILD
    (677 (kerr -10))
    ;; 678..682: Capsicum capability limits (cap_rights_limit, cap_ioctls_limit/get, cap_fcntls_limit/get)
    ((678 679 681) (if (or (< a0 3) (fd-ok a0)) 0 (kerr -9)))
    (680 (cond ((not (or (< a0 3) (fd-ok a0))) (kerr -9))
               ((and (= a1 0) (> a2 0)) (kerr -14))
               (t 0)))
    (682 (cond ((not (or (< a0 3) (fd-ok a0))) (kerr -9))
               ((= a1 0) (kerr -14))
               (t (mem-write 32 a1 #x7FFFFFFF :le) 0)))
    ;; 683..685: *at socket & flag operations
    (683 (sock-bind a1 a2 a3))                                  ; bindat(fd, s, addr, len)
    (684 (sock-connect a1 a2 a3))                               ; connectat(fd, s, addr, len)
    (685 (if (= a1 0) (kerr -14) (path-there a1)))              ; chflagsat(fd, path, flags, atflag)
    ;; 686: accept4(s, addr, *len, flags) - SOCK_CLOEXEC #x10000000, SOCK_NONBLOCK #x20000000
    (686 (if (/= (logand a3 (lognot #x30000000)) 0)
             (kerr -22)
             (let ((r (sock-accept a0 a1 a2)))
               (declare (type u64 r))
               (when (and (< r #x80020000) (logbitp 29 a3))
                 (let ((s (sock-of r)))
                   (when (< s +net-sockets+) (net-set-nonblock s 1))))
               r)))
    ;; 687: pipe2(fds[2], flags) -> EMFILE (no pipes)
    (687 (cond ((= a0 0) (kerr -14))
               ((/= (logand a1 (lognot #x100004)) 0) (kerr -22))
               (t (kerr -24))))
    ;; 688: aio_mlock(iocb) (all guest memory resident)
    (688 (if (= a0 0) (kerr -14) 0))
    ;; 689: procctl(idtype, id, cmd, data)
    (689 (if (and (= (wrap 32 a0) 0) (not (self-pid-p a1))) (kerr -3) 0))
    ;; 690: ppoll(fds, nfds, *ts, *sigmask)
    (690 (cond ((= a2 0) (ko-poll-us a0 a1 0 1))
               ((not (timespec-valid-p a2)) (kerr -22))
               (t (let ((sec (mem-read 64 a2 :le)) (nsec (mem-read 64 (+ a2 8) :le)))
                    (if (and (= sec 0) (= nsec 0))
                        (ko-poll-us a0 a1 0 0)
                        (ko-poll-us a0 a1 (max 1 (timespec-usec a2)) 0))))))
    ;; 691..692: futimens / utimensat
    (691 (if (and (/= a1 0) (not (utimens-valid-p a1))) (kerr -22) (fd-chmod a0)))
    (692 (cond ((= a1 0) (kerr -14))
               ((/= (logand a3 (lognot #x200)) 0) (kerr -22))
               ((and (/= a2 0) (not (utimens-valid-p a2))) (kerr -22))
               (t (path-there a1))))
    ;; 693..694: numa_getaffinity / numa_setaffinity (single NUMA domain 0)
    (693 (if (= a2 0) (kerr -14) (progn (mem-write 64 a2 1 :le) 0)))
    (694 (cond ((= a2 0) (kerr -14))
               ((= (logand (mem-read 64 a2 :le) 1) 0) (kerr -22))
               (t 0)))
    ;; 700..704: Prospero Asynchronous Page Reader (APR) kernel syscalls (*(unverified: from [PROSPERITY])*)
    (700 (if (> (wrap 32 a1) 6) (kerr -22) (apr-run a0 a2 a3))) ; apr_submit(cb, prio, result, out_id)
    (701 (kapr-each a0 a1 a2 a3 a4 a5 0))                       ; apr_resolve(prefix, paths, n, ids, sizes, err)
    (702 (cond ((= a1 0) (kerr -22))
               ((or (= a0 0) (> a0 *apr-count*)) (kerr -2))
               (t (let* ((top *stage-top*) (p (stage-alloc (+ +apr-path-max+ 1))))
                    (apr-path-to (wrap 32 a0) p)
                    (prog1 (path-stat p a1) (setq *stage-top* top)))))) ; apr_stat(id, *stat)
    (703 0)                                                     ; apr_wait(id): synchronous in apr-run
    (704 0)                                                     ; apr_ctrl(op, ...)
    ;; 705: get_phys_page_size(addr) -> 16 KiB Prospero page size (*(unverified: from [PROSPERITY])*)
    (705 #x4000)
    ;; 706..707: begin_app_mount / end_app_mount (*(unverified: from [PROSPERITY])*)
    (706 0)
    (707 0)
    (otherwise +orbis-nosys+)))
