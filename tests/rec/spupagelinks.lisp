;; SPU block links (src/rec/spu.lisp, src/rec/emitx86.lisp): links survive a write to another code
;; page and break when either page (p0 or p1) of their target block is written.
(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defmacro defprogram (name origin &rest program)
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn (eval-when (:compile-toplevel :load-toplevel :execute) (setf (get ',name 'words) ,(length w)))
            (declaim (type (simple-array u32 (,(length w))) ,name))
            (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

;; code on page 2, so writing page 2 bumps the epoch without touching pages 0 or 1
(defprogram *other* #x2000 (il 1 1) (stop #x10))

;; two linked blocks on page 0: top <-> body (4 laps -> r4 = 4)
(defprogram *loop* 0
  (il 3 4) (il 4 0)
  top (ai 3 3 -1) (br body)
  (:align 16)
  body (ai 4 4 1) (brnz 3 top)
  (stop #x11))
(defprogram *body-new* #x10 (ai 4 4 10) (brnz 3 8))

;; cross-page target block at 0x0FFC (p0 = 0, p1 = 1): xtop -> xbody (3 laps -> r4 = 9)
(defprogram *xloop* #x40
  (il 3 3) (il 4 0)
  xtop (ai 3 3 -1) (br #xFFC))
(defprogram *xbody* #xFFC
  (ai 4 4 1) (ai 4 4 2) (brnz 3 #x48) (stop #x12))
(defprogram *xbody-p1-new* #x1000 (ai 4 4 10))

(declaim (type isa.spu:spu *ref* *rec* *zero*))
(defparameter *ref* (isa.spu:make-spu))
(defparameter *rec* (isa.spu:make-spu))
(defparameter *zero* (isa.spu:make-spu))

(defmacro put-words (addr words)
  (let ((n (get words 'words)))
    `(progn
       (dotimes (i ,n)
         (isa.spu:spu-ls-store *ref* (+ ,addr (* 4 i)) 4 (aref ,words i))
         (isa.spu:spu-ls-store *rec* (+ ,addr (* 4 i)) 4 (aref ,words i)))
       (lcode-wrote 0 ,addr ,(* 4 n))
       nil)))

(defun run-case (label pc)
  (declare (type u32 pc))
  (isa.spu:spu-start *ref* pc)
  (isa.spu:spu-start *rec* pc)
  (let* ((e0 (lcode-entered))
         (l0 (lcode-linked))
         (rref (isa.spu:spu-run *ref* 1000))
         (rrec (spu-rec-run *rec* 0 1000)))
    (host-write-string label)
    (host-write-string ": ran ") (host-write-udec rrec)
    (host-write-string " r4 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr *rec*) 4)))
    (host-write-string " entered ") (host-write-udec (- (lcode-entered) e0))
    (host-write-string " linked ") (host-write-udec (- (lcode-linked) l0))
    (host-write-string (if (and (= rref rrec) (spu-mirror-same *rec* *ref*)) " same" " DIFF"))
    (host-newline))
  nil)

(define-entry main "main" ()
  (spu-mirror-copy *ref* *zero*)
  (spu-mirror-copy *rec* *zero*)
  (lcode-wrote 0 0 #x40000)
  (put-words #x2000 *other*)
  (put-words 0 *loop*)
  (put-words #x40 *xloop*)
  (put-words #xFFC *xbody*)
  ;; make page 2 a code page
  (run-case "other warm" #x2000)
  ;; warm up page-0 loop links
  (run-case "page0 warm" 0)
  ;; write to page 2 (bumps epoch, leaves page 0 stamps untouched): page-0 links survive
  (let ((b0 (lcode-bumps)))
    (lcode-wrote 0 #x2000 4)
    (host-write-string "write page2 bumps ") (host-write-udec (- (lcode-bumps) b0)) (host-newline))
  (run-case "page0 after page2 write" 0)
  ;; overwrite body on page 0: link breaks, new code runs
  (put-words #x10 *body-new*)
  (run-case "page0 after page0 write" 0)
  ;; warm up cross-page target block (0x0FFC: p0=0, p1=1)
  (run-case "other warm2" #x2000)
  (run-case "xpage warm" #x40)
  ;; write to page 2: cross-page links survive
  (let ((b0 (lcode-bumps)))
    (lcode-wrote 0 #x2000 4)
    (host-write-string "write page2 bumps ") (host-write-udec (- (lcode-bumps) b0)) (host-newline))
  (run-case "xpage after page2 write" #x40)
  ;; overwrite second page (p1=1 at 0x1000) of cross-page block: link breaks, new code runs
  (put-words #x1000 *xbody-p1-new*)
  (run-case "xpage after page1 write" #x40))

#-ctil (main)
