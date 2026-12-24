;;;; hurd.lisp - os_hurd: a Hurd program's traps and messages served: the requests are the bytes of MIG's own stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each request below is what the user stub that [MIG] makes from the pinned .defs passes to mach_msg (x86-64),
;;;; with the reply port 0x103 and the destinations that this file names; the string of dir_lookup is written apart,
;;;; its 1024 bytes being the name and then zeros.

(defpackage :os.hurd.test
  (:use :cl :core :lib :os.unix :os.hurd))

(in-package :os.hurd.test)

(defparameter *opened* 0 "the flags that reached the host's open")
(defparameter *path0* 0 "the first byte of the name that reached it")

;; a machine's files: the working folder of the test, which is also its root
(defun os.unix:unix-path-open (path len flags)
  (declare (type u32 path len flags))
  (setq *opened* flags *path0* (mem-read 8 path))
  (if (= *path0* 47)
      (lib::host-fs-open (wrap 32 (+ path 1)) (wrap 32 (- len 1)) flags)
      (lib::host-fs-open path len flags)))

(define-hurd-dispatch hurd)

;; the declarations, checked as the file is read
(defmacro expect (form want)
  (let ((got (eval form)))
    (unless (equal got want)
      (error "os_hurd: ~S is ~S, not ~S" form got want)))
  nil)

;; a request's id is its subsystem's base and its place there (skip counts)
(expect (mapcar (lambda (n) (third (os.hurd:mig-routine n)))
                '("io_write" "io_read" "dir_lookup" "proc_getpids" "mach_port_deallocate" "task_terminate"))
        (21000 21001 20018 24016 3206 2008))
(expect (os.hurd:hurd-call-rpcs "_exit") ("proc_mark_exit" "task_terminate"))
(expect (os.hurd:hurd-call-rpcs "open") ("dir_lookup"))
(expect (list (os.unix:unix-const 'os.hurd::hurd-x86-64 :open "O_RDONLY")
              (os.unix:unix-const 'os.hurd::hurd-x86-64 :errno "ENOENT"))
        (1 #x40000002))

(defconstant +msg+ #x10000)

(defmacro bytes (ea text)
  `(progn ,@(loop for i below (floor (length text) 2)
                  collect `(mem-write 8 (+ ,ea ,i) ,(parse-integer text :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun put-name ()
  (mem-write 8 #x20000 97) (mem-write 8 #x20001 46) (mem-write 8 #x20002 116) (mem-write 8 #x20003 120)
  (mem-write 8 #x20004 116) (mem-write 8 #x20005 0)
  5)

(defun clear ()
  (dotimes (i 2200)
    (mem-write 8 (+ +msg+ i) 0)))

;; the reply's SIZE bytes, or nothing when there is none
(defun show (what r)
  (declare (type u32 what) (type s64 r))
  (let ((size (mem-read 32 (+ +msg+ 4) :le)))
    (declare (type u32 size))
    (say 0 (udec what) ": " (hex (wrap 32 r) 8) " id " (udec (mem-read 32 (+ +msg+ 28) :le)))
    (when (= r 0)
      (say-on 0 " ")
      (dotimes (i size)
        ;; a zero run of dir_lookup's empty name is left out
        (unless (and (>= i 96) (< i 1088) (> size 1000))
          (say-on 0 (hex (mem-read 8 (+ +msg+ i)) 2))))
      (say 0 ""))))

(defmacro call (what &key send (rcv 2104))
  `(show ,what (hurd (wrap 64 -25) +msg+ 3 ,send ,rcv #x103 0)))

(define-entry main "main" ()
  (unix-reset)
  ;; the self traps
  (say 0 "ports " (hex (wrap 32 (hurd (wrap 64 -26) 0 0 0 0 0 0)) 4) " " (hex (wrap 32 (hurd (wrap 64 -28) 0 0 0 0 0 0)) 4))
  ;; io_write(stdout, "hi", offset -1)
  (clear)
  (bytes +msg+ "1315000040000000030900000000000003010000000000000000000008520000")
  (bytes (+ +msg+ 32) "08080060020000006869000000000000")
  (bytes (+ +msg+ 48) "0b40002001000000ffffffffffffffff")
  (call 1 :send 64)
  ;; the same with the data out of line, as a write of more than 2048 bytes is
  (mem-write 8 #x20100 121) (mem-write 8 #x20101 111)
  (clear)
  (bytes +msg+ "1315008040000000030900000000000003010000000000000000000008520000080800400200000000010200000000000b40002001000000ffffffffffffffff")
  (call 20 :send 64)
  ;; dir_lookup from the root: O_WRONLY | O_CREAT | O_TRUNC, mode 0644, which is fd 3
  (clear)
  (bytes +msg+ "13150000480400000306000000000000030100000000000000000000324e0000")
  (bytes (+ +msg+ 32) "0c08002000040000612e747874")
  (bytes (+ +msg+ 1064) "02200020010000001200010000000000")
  (bytes (+ +msg+ 1080) "0220002001000000a401000000000000")
  (call 2 :send 1096 :rcv 1112)
  (say 0 "host flags " (oct *opened* 6) " first " (udec *path0*))
  ;; io_write(fd 3, "ok"); file_set_size(fd 3) to the size it has, and to another
  (clear)
  (bytes +msg+ "1315000040000000030b00000000000003010000000000000000000008520000")
  (bytes (+ +msg+ 32) "08080060020000006f6b000000000000")
  (bytes (+ +msg+ 48) "0b40002001000000ffffffffffffffff")
  (call 3 :send 64)
  (clear)
  (bytes +msg+ "1315000030000000030b000000000000030100000000000000000000264e00000b400020010000000200000000000000")
  (call 4 :send 48 :rcv 48)
  (clear)
  (bytes +msg+ "1315000030000000030b000000000000030100000000000000000000264e00000b400020010000000000000000000000")
  (call 5 :send 48 :rcv 48)
  ;; dir_lookup from the working directory, O_RDONLY, which is fd 4; io_read(5 bytes), io_seek(1, SEEK_SET), io_read
  (clear)
  (bytes +msg+ "13150000480400000307000000000000030100000000000000000000324e0000")
  (bytes (+ +msg+ 32) "0c08002000040000612e747874")
  (bytes (+ +msg+ 1064) "02200020010000000100000000000000")
  (bytes (+ +msg+ 1080) "02200020010000000000000000000000")
  (call 6 :send 1096 :rcv 1112)
  (say 0 "host flags " (oct *opened* 6) " first " (udec *path0*))
  (clear)
  (bytes +msg+ "1315000040000000030c000000000000030100000000000000000000095200000b40002001000000ffffffffffffffff0b400020010000000500000000000000")
  (call 7 :send 64)
  (clear)
  (bytes +msg+ "1315000040000000030c0000000000000301000000000000000000000a5200000b40002001000000010000000000000002200020010000000000000000000000")
  (call 8 :send 64)
  (clear)
  (bytes +msg+ "1315000040000000030c000000000000030100000000000000000000095200000b40002001000000ffffffffffffffff0b400020010000000500000000000000")
  (call 9 :send 64)
  ;; a name that is not there
  (lib::host-fs-unlink #x20000 (put-name))
  (clear)
  (bytes +msg+ "13150000480400000307000000000000030100000000000000000000324e0000")
  (bytes (+ +msg+ 32) "0c08002000040000612e747874")
  (bytes (+ +msg+ 1064) "02200020010000000100000000000000")
  (bytes (+ +msg+ 1080) "02200020010000000000000000000000")
  (call 10 :send 1096 :rcv 1112)
  (say 0 "host flags " (oct *opened* 6) " first " (udec *path0*))
  ;; dir_lookup from the root with its name out of line, which no stub sends: refused, no file is opened, and the
  ;; byte before the name, the guest's own, stays
  (mem-write 8 #x201FF 85) (mem-write 8 #x20200 97) (mem-write 8 #x20201 0)
  (clear)
  (bytes +msg+ "13150080500000000306000000000000030100000000000000000000324e0000")
  (bytes (+ +msg+ 32) "0c080000000400000002020000000000")
  (bytes (+ +msg+ 48) "02200020010000001200010000000000")
  (bytes (+ +msg+ 64) "0220002001000000a401000000000000")
  (call 21 :send 80 :rcv 1112)
  (say 0 "host flags " (oct *opened* 6) " before " (udec (mem-read 8 #x201FF)))
  ;; proc_getpids, then mach_port_deallocate(task, fd 3's port) twice
  (clear)
  (bytes +msg+ "13150000200000000305000000000000030100000000000000000000d05d0000")
  (call 11 :send 32 :rcv 96)
  (dotimes (i 2)
    (clear)
    (bytes +msg+ "13150000300000000303000000000000030100000000000000000000860c00000f20002001000000030b000000000000")
    (call 12 :send 48 :rcv 48))
  ;; refusals: a routine not served (io_stat), a type that is not the routine's, a port that is none, no receive,
  ;; a trap not served
  (clear)
  (bytes +msg+ "1315000020000000030900000000000003010000000000000000000015520000")
  (call 13 :send 32 :rcv 224)
  (clear)
  (bytes +msg+ "13150000300000000303000000000000030100000000000000000000860c00000220002001000000030b000000000000")
  (call 14 :send 48 :rcv 48)
  (clear)
  (bytes +msg+ "13150000200000000363000000000000030100000000000000000000860c0000")
  (say 0 "15: " (hex (wrap 32 (hurd (wrap 64 -25) +msg+ 3 32 48 #x103 0)) 8))
  (say 0 "16: " (hex (wrap 32 (hurd (wrap 64 -25) +msg+ 1 32 0 0 0)) 8))
  (say 0 "17: " (udec (wrap 32 (hurd (wrap 64 -64) 0 0 0 0 0 0))))
  ;; _exit(7): proc_mark_exit(7 << 8, 0), task_terminate
  (clear)
  (bytes +msg+ "13150000400000000305000000000000030100000000000000000000d95d00000220002001000000000700000000000002200020010000000000000000000000")
  (call 18 :send 64 :rcv 48)
  (clear)
  (bytes +msg+ "13150000200000000303000000000000030100000000000000000000d8070000")
  (show 19 (hurd (wrap 64 -25) +msg+ 3 32 48 #x103 0))
  (say 0 "stopped " (udec *unix-stopped*) " status " (udec *unix-status*)))
