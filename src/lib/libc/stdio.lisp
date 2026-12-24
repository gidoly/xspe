;;;; stdio.lisp - <stdio.h>'s streams and files ([C23] 7.23); the formatted ones are in printf.lisp and scanf.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A stream has one buffer; it reads or writes, and a flush or a seek between the two empties it. stderr is
;;;; not buffered; the others are fully buffered until setvbuf says otherwise, and are written when the program
;;;; ends. A file is the system's: the sys call of <xcc/sys.h>, which each host's resolute answers.

(in-package :libc)

;;; ---- the stream ------------------------------------------------------------------------------------------------

;; the flags of a stream
(defcdecl "__lc_flags" :enum
  ("__lc_read" 1) ("__lc_write" 2) ("__lc_eof" 4) ("__lc_error" 8) ("__lc_unbuffered" 16) ("__lc_append" 32)
  ("__lc_allocated" 64)                 ; the stream is malloc's
  ("__lc_line_buffered" 128))

(defcdecl "__FILE"
  (fd :int) (flags :int) (writing :int) (orient :int)
  (pos "size_t") (len "size_t") (size "size_t")
  (buf (* :uchar))                       ; the user's (setvbuf) or own
  (back :int) (has-back :int)            ; ungetc's character
  (next (* "FILE"))                      ; the streams that were opened
  (own (array :uchar "BUFSIZ")))

(defcvar "__lc_stdin" "FILE" (list 0 "__lc_read"))
(defcvar "__lc_stdout" "FILE" (list 1 "__lc_write"))
(defcvar "__lc_stderr" "FILE" (list 2 (logior "__lc_write" "__lc_unbuffered")))
(defcvar "stdin" (* "FILE") (addr "__lc_stdin") :extern t)
(defcvar "stdout" (* "FILE") (addr "__lc_stdout") :extern t)
(defcvar "stderr" (* "FILE") (addr "__lc_stderr") :extern t)
(defcvar "__lc_streams" (* "FILE"))

;; the library's hook for the program's end (tools/xcc/libc/sys.c)
(defcvar "__xcc_at_exit_flush" (fnptr :void) nil :extern t)

(defcfun "__lc_result" ((r :llong)) :llong (:static t)
  (when (< r 0)
    (setf errno (cast :int (- r)))
    (return -1))
  (return r))

(defcfun "__lc_address" ((p (const (* :void)))) :llong (:static t)
  (return (cast :llong (cast "uintptr_t" p))))

(defcfun "__lc_buffer" ((f (* "FILE"))) (* :uchar) (:static t)
  (when (= (-> f buf) 0)
    (setf (-> f buf) (-> f own))
    (setf (-> f size) "BUFSIZ"))
  (return (-> f buf)))

;; the bytes the buffer holds to write, written; 0 or EOF
(defcfun "__lc_drain" ((f (* "FILE"))) :int (:static t)
  (let ((at "size_t" 0))
    (while (and (-> f writing) (< at (-> f len)))
      (let ((n :llong (__xcc-sys "XCC_SYS_WRITE" (-> f fd) (__lc-address (+ (-> f buf) at))
                                (cast :llong (- (-> f len) at)) 0 0 0)))
        (when (<= n 0)
          (setf (-> f flags) (logior (-> f flags) "__lc_error"))
          (setf errno (? (< n 0) (cast :int (- n)) "EIO"))
          (return "EOF"))
        (incf at (cast "size_t" n))))
    (setf (-> f len) 0)
    (setf (-> f writing) 0)
    (return 0)))

(defcfun "__lc_flush_all" () :void (:static t)
  (fflush "stdout")
  (for ((f (* "FILE") "__lc_streams") f (setf f (-> f next)))
    (fflush f)))

;; the bytes of N characters at P, written to F; 0 or EOF
(defcfun "__lc_put" ((f (* "FILE")) (p (const (* :void))) (n "size_t")) :int (:static t)
  (let ((b (const (* :uchar)) p) (line :int 0))
    (__lc-buffer f)
    (setf "__xcc_at_exit_flush" "__lc_flush_all")
    (unless (logand (-> f flags) "__lc_write")
      (setf (-> f flags) (logior (-> f flags) "__lc_error"))
      (setf errno "EBADF")
      (return "EOF"))
    (when (= (-> f orient) 0) (setf (-> f orient) -1))
    (when (logand (-> f flags) "__lc_line_buffered")
      (setf line (/= (memchr b #\Newline n) 0)))
    (unless (-> f writing)
      (fflush f)
      (setf (-> f writing) 1)
      (setf (-> f len) 0))
    (while (> n 0)
      (let ((k "size_t" (? (< (- (-> f size) (-> f len)) n) (- (-> f size) (-> f len)) n)))
        (memcpy (+ (-> f buf) (-> f len)) b k)
        (incf (-> f len) k)
        (incf b k)
        (decf n k)
        (when (and (= (-> f len) (-> f size)) (= (__lc-drain f) "EOF"))
          (return "EOF"))
        (setf (-> f writing) 1)))
    (when (or (logand (-> f flags) "__lc_unbuffered") line)
      (return (__lc-drain f)))
    (return 0)))

;; the buffer filled from the file -> 0, or EOF at the end or on an error
(defcfun "__lc_fill" ((f (* "FILE"))) :int (:static t)
  (unless (logand (-> f flags) "__lc_read")
    (setf (-> f flags) (logior (-> f flags) "__lc_error"))
    (setf errno "EBADF")
    (return "EOF"))
  (when (= (-> f orient) 0) (setf (-> f orient) -1))
  (when (and (-> f writing) (= (__lc-drain f) "EOF"))
    (return "EOF"))
  (let ((buf (* :uchar) (__lc-buffer f))
        (n :llong (__xcc-sys "XCC_SYS_READ" (-> f fd) (__lc-address buf)
                            (cast :llong (? (logand (-> f flags) "__lc_unbuffered") (cast "size_t" 1) (-> f size))) 0 0 0)))
    (when (<= n 0)
      (setf (-> f flags) (logior (-> f flags) (? (= n 0) "__lc_eof" "__lc_error")))
      (when (< n 0) (setf errno (cast :int (- n))))
      (return "EOF"))
    (setf (-> f pos) 0)
    (setf (-> f len) (cast "size_t" n))
    (return 0)))

;;; ---- characters (7.23.7) ---------------------------------------------------------------------------------------

(defcfun "fgetc" ((f (* "FILE"))) :int (:clause "7.23.7.1")
  (when (-> f has-back)
    (setf (-> f has-back) 0)
    (return (-> f back)))
  (when (and (or (-> f writing) (= (-> f pos) (-> f len))) (= (__lc-fill f) "EOF"))
    (return "EOF"))
  (return (aref (-> f buf) (post++ (-> f pos)))))

(defcfun "getc" ((f (* "FILE"))) :int (:clause "7.23.7.5")
  (return (fgetc f)))

(defcfun "getchar" () :int (:clause "7.23.7.6")
  (return (fgetc "stdin")))

;; one character of pushback is guaranteed; a second one before it is read fails
(defcfun "ungetc" ((c :int) (f (* "FILE"))) :int (:clause "7.23.7.10")
  (when (or (= c "EOF") (-> f has-back) (not (logand (-> f flags) "__lc_read")))
    (return "EOF"))
  (when (and (-> f writing) (= (__lc-drain f) "EOF"))
    (return "EOF"))
  (setf (-> f back) (cast :uchar c))
  (setf (-> f has-back) 1)
  (setf (-> f flags) (logand (-> f flags) (lognot "__lc_eof")))
  (return (-> f back)))

(defcfun "fgets" ((s (* :char)) (n :int) (f (* "FILE"))) (* :char) (:clause "7.23.7.2")
  (let ((i :int 0) (c :int 0))
    (when (<= n 0) (return 0))
    (while (< (+ i 1) n)
      (setf c (fgetc f))
      (when (= c "EOF") (break))
      (setf (aref s (post++ i)) (cast :char c))
      (when (= c #\Newline) (break)))
    ;; nothing read at the end of the file or on a read error; n == 1 reads nothing and is no failure
    (when (or (and (= i 0) (> n 1)) (and (= c "EOF") (ferror f))) (return 0))
    (setf (aref s i) 0)
    (return s)))

(defcfun "fputc" ((c :int) (f (* "FILE"))) :int (:clause "7.23.7.3")
  (let ((b :uchar (cast :uchar c)))
    (return (? (= (__lc-put f (addr b) 1) "EOF") "EOF" (cast :int b)))))

(defcfun "putc" ((c :int) (f (* "FILE"))) :int (:clause "7.23.7.7")
  (return (fputc c f)))

(defcfun "putchar" ((c :int)) :int (:clause "7.23.7.8")
  (return (fputc c "stdout")))

(defcfun "fputs" ((s (const (* :char))) (f (* "FILE"))) :int (:clause "7.23.7.4")
  (return (? (= (__lc-put f s (strlen s)) "EOF") "EOF" 0)))

(defcfun "puts" ((s (const (* :char)))) :int (:clause "7.23.7.9")
  (when (= (fputs s "stdout") "EOF") (return "EOF"))
  (return (? (= (fputc #\Newline "stdout") "EOF") "EOF" 0)))

;;; ---- blocks (7.23.8) -------------------------------------------------------------------------------------------

(defcfun "fread" ((p (* :void)) (s "size_t") (n "size_t") (f (* "FILE"))) "size_t" (:clause "7.23.8.1")
  (let ((b (* :uchar) p) (want "size_t" (* s n)) (got "size_t" 0))
    (when (or (= s 0) (= n 0)) (return 0))
    (when (-> f has-back)
      (setf (aref b (post++ got)) (cast :uchar (-> f back)))
      (setf (-> f has-back) 0))
    (while (< got want)
      (when (and (or (-> f writing) (= (-> f pos) (-> f len))) (= (__lc-fill f) "EOF"))
        (break))
      (let ((k "size_t" (- (-> f len) (-> f pos))))
        (when (> k (- want got)) (setf k (- want got)))
        (memcpy (+ b got) (+ (-> f buf) (-> f pos)) k)
        (incf (-> f pos) k)
        (incf got k)))
    (return (/ got s))))

(defcfun "fwrite" ((p (const (* :void))) (s "size_t") (n "size_t") (f (* "FILE"))) "size_t" (:clause "7.23.8.2")
  (when (or (= s 0) (= n 0)) (return 0))
  (return (? (= (__lc-put f p (* s n)) "EOF") (cast "size_t" 0) n)))

;;; ---- opening and closing (7.23.5) ------------------------------------------------------------------------------

;; "r", "w" or "a", then "+", "b" (which changes nothing) and "x" (C11: not an existing file); the open flags
;; are Linux's, the ones the sys call takes
(defcfun "__lc_mode" ((m (const (* :char))) (flags (* :int)) (oflags (* :int))) :int (:static t)
  (let ((fl :int 0) (of :int 0))
    (switch (aref m 0)
      (#\r (setf fl "__lc_read"))
      (#\w (setf fl "__lc_write") (setf of (logior 1 64 512)))
      (#\a (setf fl (logior "__lc_write" "__lc_append")) (setf of (logior 1 64 1024)))
      (t (setf errno "EINVAL") (return -1)))
    (when (strchr m #\+)
      (setf fl (logior fl "__lc_read" "__lc_write"))
      (setf of (logior (logand of (lognot 3)) 2)))
    (when (strchr m #\x) (setf of (logior of 128)))   ; O_EXCL
    (setf (deref flags) fl)
    (setf (deref oflags) of)
    (return 0)))

(defcfun "__lc_link" ((f (* "FILE")) (fd :int) (flags :int)) :void (:static t)
  (memset f 0 (sizeof "FILE"))
  (setf (-> f fd) fd)
  (setf (-> f flags) (logior flags "__lc_allocated"))
  (setf (-> f next) "__lc_streams")
  (setf "__lc_streams" f)
  (setf "__xcc_at_exit_flush" "__lc_flush_all"))

(defcfun "__lc_open_file" ((p (const (* :char))) (oflags :int)) :llong (:static t)
  (return (__lc-result (__xcc-sys "XCC_SYS_OPEN" (__lc-address p) oflags 438 0 0 0))))   ; 0666

(defcfun "fopen" ((p (const (* :char))) (m (const (* :char)))) (* "FILE") (:clause "7.23.5.3")
  (let ((flags :int) (oflags :int) (fd :llong) (f (* "FILE")))
    (when (< (__lc-mode m (addr flags) (addr oflags)) 0) (return 0))
    (setf fd (__lc-open-file p oflags))
    (when (< fd 0) (return 0))
    (setf f (malloc (sizeof "FILE")))
    (when (= f 0)
      (__xcc-sys "XCC_SYS_CLOSE" fd 0 0 0 0 0)
      (return 0))
    (__lc-link f (cast :int fd) flags)
    (return f)))

(defcfun "freopen" ((p (const (* :char))) (m (const (* :char))) (f (* "FILE"))) (* "FILE") (:clause "7.23.5.4")
  (let ((flags :int) (oflags :int) (fd :llong))
    (fflush f)
    (when (>= (-> f fd) 0) (__xcc-sys "XCC_SYS_CLOSE" (-> f fd) 0 0 0 0 0))
    (setf (-> f fd) -1)
    (setf (-> f writing) 0)
    (setf (-> f pos) 0)
    (setf (-> f len) 0)
    (setf (-> f has-back) 0)
    (setf (-> f orient) 0)
    ;; a change of mode with no name is what the system does not offer
    (when (= p 0)
      (setf errno "EBADF")
      (return 0))
    (when (< (__lc-mode m (addr flags) (addr oflags)) 0) (return 0))
    (setf fd (__lc-open-file p oflags))
    (when (< fd 0) (return 0))
    (setf (-> f fd) (cast :int fd))
    (setf (-> f flags) (logior flags (logand (-> f flags) (logior "__lc_allocated" "__lc_unbuffered"))))
    (return f)))

(defcfun "fflush" ((f (* "FILE"))) :int (:clause "7.23.5.2")
  (when (= f 0)
    (__lc-flush-all)
    (return 0))
  (when (-> f writing) (return (__lc-drain f)))
  ;; what was read ahead is given back to the file
  (let ((ahead :llong (+ (cast :llong (- (-> f len) (-> f pos))) (-> f has-back))))
    (when (> ahead 0) (__xcc-sys "XCC_SYS_SEEK" (-> f fd) (- ahead) 1 0 0 0)))
  (setf (-> f pos) 0)
  (setf (-> f len) 0)
  (setf (-> f has-back) 0)
  (return 0))

(defcfun "fclose" ((f (* "FILE"))) :int (:clause "7.23.5.1")
  (let ((r :int (fflush f)))
    (when (< (__lc-result (__xcc-sys "XCC_SYS_CLOSE" (-> f fd) 0 0 0 0 0)) 0) (setf r "EOF"))
    (for ((p (* (* "FILE")) (addr "__lc_streams")) (deref p) (setf p (addr (-> (deref p) next))))
      (when (= (deref p) f)
        (setf (deref p) (-> f next))
        (break)))
    (if (logand (-> f flags) "__lc_allocated")
        (free f)
        (progn (setf (-> f fd) -1) (setf (-> f flags) 0)))
    (return r)))

(defcfun "setvbuf" ((f (* "FILE")) (b (* :char)) (mode :int) (n "size_t")) :int (:clause "7.23.5.6")
  (when (and (/= mode "_IOFBF") (/= mode "_IOLBF") (/= mode "_IONBF"))
    (setf errno "EINVAL")
    (return -1))
  (when (= (fflush f) "EOF") (return -1))
  (setf (-> f flags) (logand (-> f flags) (lognot (logior "__lc_unbuffered" "__lc_line_buffered"))))
  (cond ((= mode "_IONBF") (setf (-> f flags) (logior (-> f flags) "__lc_unbuffered")))
        ((= mode "_IOLBF") (setf (-> f flags) (logior (-> f flags) "__lc_line_buffered"))))
  (if (and (/= mode "_IONBF") b (> n 0))
      (progn (setf (-> f buf) (cast (* :uchar) b)) (setf (-> f size) n))
      (progn (setf (-> f buf) (-> f own)) (setf (-> f size) "BUFSIZ")))
  (return 0))

(defcfun "setbuf" ((f (* "FILE")) (b (* :char))) :void (:clause "7.23.5.5")
  (setvbuf f b (? b "_IOFBF" "_IONBF") "BUFSIZ"))

;;; ---- positioning (7.23.9) --------------------------------------------------------------------------------------

(defcfun "fseek" ((f (* "FILE")) (o :long) (whence :int)) :int (:clause "7.23.9.2")
  ;; the flush gives back what was read ahead, so a relative seek is from the stream's position
  (when (= (fflush f) "EOF") (return -1))
  (when (< (__lc-result (__xcc-sys "XCC_SYS_SEEK" (-> f fd) o whence 0 0 0)) 0) (return -1))
  (setf (-> f flags) (logand (-> f flags) (lognot "__lc_eof")))
  (return 0))

(defcfun "ftell" ((f (* "FILE"))) :long (:clause "7.23.9.4")
  (let ((at :llong (__lc-result (__xcc-sys "XCC_SYS_SEEK" (-> f fd) 0 1 0 0 0))))
    (when (< at 0) (return -1))
    (when (-> f writing) (return (cast :long (+ at (cast :llong (-> f len))))))
    (return (cast :long (- at (cast :llong (- (-> f len) (-> f pos))) (-> f has-back))))))

(defcfun "fgetpos" ((f (* "FILE")) (pos (* "fpos_t"))) :int (:clause "7.23.9.1")
  (let ((at :long (ftell f)))
    (when (< at 0) (return -1))
    (setf (deref pos) at)
    (return 0)))

(defcfun "fsetpos" ((f (* "FILE")) (pos (const (* "fpos_t")))) :int (:clause "7.23.9.3")
  (return (fseek f (deref pos) "SEEK_SET")))

(defcfun "rewind" ((f (* "FILE"))) :void (:clause "7.23.9.5")
  (fseek f 0 "SEEK_SET")
  (setf (-> f flags) (logand (-> f flags) (lognot "__lc_error"))))

;;; ---- errors (7.23.10) ------------------------------------------------------------------------------------------

(defcfun "clearerr" ((f (* "FILE"))) :void (:clause "7.23.10.1")
  (setf (-> f flags) (logand (-> f flags) (lognot (logior "__lc_eof" "__lc_error")))))

(defcfun "feof" ((f (* "FILE"))) :int (:clause "7.23.10.2")
  (return (/= (logand (-> f flags) "__lc_eof") 0)))

(defcfun "ferror" ((f (* "FILE"))) :int (:clause "7.23.10.3")
  (return (/= (logand (-> f flags) "__lc_error") 0)))

(defcfun "perror" ((s (const (* :char)))) :void (:clause "7.23.10.4")
  (let ((text (* :char) (strerror errno)))
    (when (and s (deref s))
      (fputs s "stderr")
      (fputs (str ": ") "stderr"))
    (fputs text "stderr")
    (fputc #\Newline "stderr")))

;;; ---- files (7.23.4) --------------------------------------------------------------------------------------------

(defcfun "remove" ((p (const (* :char)))) :int (:clause "7.23.4.1")
  (return (cast :int (__lc-result (__xcc-sys "XCC_SYS_UNLINK" (__lc-address p) 0 0 0 0 0)))))

(defcfun "rename" ((a (const (* :char))) (b (const (* :char)))) :int (:clause "7.23.4.2")
  (return (cast :int (__lc-result (__xcc-sys "XCC_SYS_RENAME" (__lc-address a) (__lc-address b) 0 0 0 0)))))

;; a name in /tmp that the process has not used and that no file has
(defcfun "__lc_temp_name" ((name (* :char))) :int (:static t)
  (let ((serial (static :uint)) (tries :int))
    (for ((setf tries 0) (< tries "TMP_MAX") (post++ tries))
      (snprintf name "L_tmpnam" (str "/tmp/xcc-tmp-%lld-%u")
                (__xcc-sys "XCC_SYS_GETPID" 0 0 0 0 0 0) (post++ serial))
      (let ((fd :llong (__xcc-sys "XCC_SYS_OPEN" (__lc-address name) 0 0 0 0 0)))
        (when (< fd 0) (return 1))
        (__xcc-sys "XCC_SYS_CLOSE" fd 0 0 0 0 0)))
    (return 0)))

(defcfun "tmpnam" ((s (* :char))) (* :char) (:clause "7.23.4.4")
  (let ((own (static (array :char "L_tmpnam"))))
    (when (= s 0) (setf s own))
    (return (? (__lc-temp-name s) s (cast (* :char) 0)))))

;; a file of its own that is gone once closed: made, opened, and its name removed at once
(defcfun "tmpfile" () (* "FILE") (:clause "7.23.4.3")
  (let ((name (array :char "L_tmpnam")) (f (* "FILE")))
    (unless (__lc-temp-name name) (return 0))
    (setf f (fopen name (str "w+x")))
    (when f (remove name))
    (return f)))

;;; ---- POSIX's ([POSIX]) -----------------------------------------------------------------------------------------

(defcfun "fdopen" ((fd :int) (m (const (* :char)))) (* "FILE") (:clause "POSIX")
  (let ((flags :int) (oflags :int) (f (* "FILE")))
    (when (< fd 0)
      (setf errno "EBADF")
      (return 0))
    (when (< (__lc-mode m (addr flags) (addr oflags)) 0) (return 0))
    (setf f (malloc (sizeof "FILE")))
    (when f (__lc-link f fd flags))
    (return f)))

(defcfun "fileno" ((f (* "FILE"))) :int (:clause "POSIX")
  (return (-> f fd)))

(defcfun "fseeko" ((f (* "FILE")) (o "off_t") (whence :int)) :int (:clause "POSIX")
  (return (fseek f (cast :long o) whence)))

(defcfun "ftello" ((f (* "FILE"))) "off_t" (:clause "POSIX")
  (return (cast "off_t" (ftell f))))
