;;;; patch.lisp - ExeFS code patcher (IPS, IPS32, PCHTXT / IPSwitch) and multi-mod root table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ports ScarletNX's patches.c (IPS, IPS32, PCHTXT) onto Horizon's wide module space:
;;;;   * IPS:   "PATCH" header, 24-bit big-endian offsets, 16-bit big-endian lengths (0 = RLE), "EOF" end.
;;;;   * IPS32: "IPS32" header, 32-bit big-endian offsets, 16-bit big-endian lengths (0 = RLE), "EEOF" end.
;;;;   * PCHTXT (IPSwitch): @nsobid-<hex>, @enabled, @disabled, @flag offset_shift <n>,
;;;;     @flag print_values, @little, @big, @stop, hex & quoted-string records, // and # comments.
;;;;
;;;; Patch offsets include the 0x100-byte NSO header (+PATCH-HEADER+): writes inside 0..0xFF are skipped;
;;;; writes at >= 0x100 target base + (off - 0x100) via ww8. Writes past base + size are refused.

(in-package :os.horizon)

(defconstant +patch-header+ #x100)
(defconstant +max-mod-dirs+ 4096)
(defconstant +mod-path-max+ 512)
(defconstant +mod-arena-bytes+ 524288)

;; Packed variable-length path arena (up to 4,096 active mod roots / 512 KiB packed bytes, zero wasted padding).
(declaim (type (simple-array u8 (524288)) *mod-dirs*)
         (type (simple-array u32 (4096)) *mod-dir-offs* *mod-dir-lens*)
         (type u32 *mod-dir-count* *mod-dir-used*))
(defvar *mod-dirs* (make-array 524288 :element-type 'u8 :initial-element 0))
(defvar *mod-dir-offs* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *mod-dir-lens* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *mod-dir-count* 0)
(defparameter *mod-dir-used* 0)

;; Scratch build-ID buffers and parse state (avoids runtime allocation)
(declaim (type (simple-array u8 (32)) *patch-mod-bid* *patch-file-bid*)
         (type u32 *patch-staged-size* *patch-parse-ok* *patch-line-start* *patch-line-len* *patch-line-next*))
(defvar *patch-mod-bid* (make-array 32 :element-type 'u8 :initial-element 0))
(defvar *patch-file-bid* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *patch-staged-size* 0)
(defparameter *patch-parse-ok* 0)
(defparameter *patch-line-start* 0)
(defparameter *patch-line-len* 0)
(defparameter *patch-line-next* 0)

(defun patch-sep-p (c)
  "T when byte C is '/' or '\\'"
  (declare (type u32 c))
  (or (= c 47) (= c 92)))

(defun patch-space-p (c)
  "T when byte C is ASCII whitespace"
  (declare (type u32 c))
  (or (= c 32) (and (>= c 9) (<= c 13))))

(defun patch-hex-val (c)
  "hex digit value 0..15 for ASCII byte C, or -1"
  (declare (type u32 c))
  (let ((r -1))
    (declare (type (signed-byte 32) r))
    (cond ((and (>= c 48) (<= c 57)) (setq r (- c 48)))
          ((and (>= c 65) (<= c 70)) (setq r (+ (- c 65) 10)))
          ((and (>= c 97) (<= c 102)) (setq r (+ (- c 97) 10))))
    r))

(defun patch-stage-file (path len)
  "stage host file at flat PATH (LEN bytes) -> flat address (*PATCH-STAGED-SIZE* set), or 0"
  (declare (type u32 path len))
  (let ((h (host-file-open path len)))
    (declare (type (signed-byte 32) h))
    (if (< h 0)
        0
        (let* ((size (host-file-size (wrap 32 h)))
               (f (if (and (> size 0) (< size stage-size)) (stage-alloc (wrap 32 size)) 0)))
          (declare (type (signed-byte 64) size) (type u32 f))
          (when (/= f 0)
            (if (= (host-file-read (wrap 32 h) 0 f (wrap 32 size)) size)
                (setq *patch-staged-size* (wrap 32 size))
                (setq f 0)))
          (host-file-close (wrap 32 h))
          f))))

(defun patch-place-check (size at n)
  "0 when N bytes at NSO-header-relative AT fit within +PATCH-HEADER+ + SIZE, else -1"
  (declare (type u64 size at n))
  (let ((lim (+ +patch-header+ size)))
    (declare (type u64 lim))
    (if (or (> n lim) (> at (- lim n))) -1 0)))

(defun patch-place (base size at data-p data-ea fill n)
  "write N bytes at NSO-header-relative AT into module BASE (SIZE bytes); bytes in 0..0xFF skipped -> 0 or -1"
  (declare (type u64 base size at n) (type u32 data-p data-ea) (type u8 fill))
  (if (/= (patch-place-check size at n) 0)
      -1
      (if (<= (+ at n) +patch-header+)
          0
          (let ((off at) (cnt n) (src data-ea))
            (declare (type u64 off cnt) (type u32 src))
            (when (< off +patch-header+)
              (let ((skip (- +patch-header+ off)))
                (declare (type u64 skip))
                (when (= data-p 1) (setq src (wrap 32 (+ src skip))))
                (setq cnt (- cnt skip) off +patch-header+)))
            (let ((dst (+ base (- off +patch-header+))))
              (declare (type u64 dst))
              (if (= data-p 1)
                  (dotimes (i cnt) (ww8 (+ dst i) (mem-read 8 (+ src (wrap 32 i)))))
                  (dotimes (i cnt) (ww8 (+ dst i) fill))))
            0))))

(defun patch-be16 (p)
  (declare (type u32 p))
  (logior (ash (mem-read 8 p) 8) (mem-read 8 (+ p 1))))

(defun patch-be24 (p)
  (declare (type u32 p))
  (logior (ash (mem-read 8 p) 16) (ash (mem-read 8 (+ p 1)) 8) (mem-read 8 (+ p 2))))

(defun patch-be32 (p)
  (declare (type u32 p))
  (logior (ash (mem-read 8 p) 24) (ash (mem-read 8 (+ p 1)) 16)
          (ash (mem-read 8 (+ p 2)) 8) (mem-read 8 (+ p 3))))

(defun ips-apply (f fsize base size)
  "apply IPS (PATCH..EOF) or IPS32 (IPS32..EEOF) staged at F (FSIZE bytes) to module BASE (SIZE bytes) -> 0 or -1"
  (declare (type u32 f fsize) (type u64 base size))
  (let ((wide 0) (w 3))
    (declare (type u32 wide w))
    (cond ((and (>= fsize 5) (bytes= f "PATCH")) (setq wide 0 w 3))
          ((and (>= fsize 5) (bytes= f "IPS32")) (setq wide 1 w 4))
          (t (return-from ips-apply -1)))
    (let ((at 5))
      (declare (type u32 at))
      (loop
        (when (> (+ at w) fsize) (return -1))
        (when (if (= wide 0) (bytes= (+ f at) "EOF") (bytes= (+ f at) "EEOF"))
          (return 0))
        (let ((off (if (= wide 0) (patch-be24 (+ f at)) (patch-be32 (+ f at)))))
          (declare (type u64 off))
          (setq at (+ at w))
          (when (> (+ at 2) fsize) (return -1))
          (let ((n (patch-be16 (+ f at))))
            (declare (type u32 n))
            (setq at (+ at 2))
            (if (= n 0)
                (progn
                  (when (> (+ at 3) fsize) (return -1))
                  (let ((rle-n (patch-be16 (+ f at))) (fill (mem-read 8 (+ f at 2))))
                    (declare (type u32 rle-n) (type u8 fill))
                    (when (/= (patch-place base size off 0 0 fill rle-n) 0) (return -1))
                    (setq at (+ at 3))))
                (progn
                  (when (> (+ at n) fsize) (return -1))
                  (when (/= (patch-place base size off 1 (+ f at) 0 n) 0) (return -1))
                  (setq at (+ at n))))))))))

;;; ---- PCHTXT (IPSwitch text patches) ------------------------------------------------------------------

(defun patch-next-line (f fsize pos)
  "scan next line from POS in [F, F+FSIZE), trimming spaces and // or # comments outside quotes.
   Sets *PATCH-LINE-START*, *PATCH-LINE-LEN*, *PATCH-LINE-NEXT* -> 1 if a line was read, 0 at EOF."
  (declare (type u32 f fsize pos))
  (if (>= pos fsize)
      0
      (let ((end pos))
        (declare (type u32 end))
        (loop while (and (< end fsize)
                         (/= (mem-read 8 (+ f end)) 10)
                         (/= (mem-read 8 (+ f end)) 13))
              do (setq end (+ end 1)))
        (let ((nxt (+ end 1)))
          (declare (type u32 nxt))
          (when (and (< end fsize) (= (mem-read 8 (+ f end)) 13)
                     (< (+ end 1) fsize) (= (mem-read 8 (+ f end 1)) 10))
            (setq nxt (+ end 2)))
          (let ((p pos))
            (declare (type u32 p))
            (loop while (and (< p end) (patch-space-p (mem-read 8 (+ f p))))
                  do (setq p (+ p 1)))
            (let ((start p) (last p) (quote 0))
              (declare (type u32 start last quote))
              (loop while (< p end) do
                (let ((c (mem-read 8 (+ f p))))
                  (declare (type u32 c))
                  (cond ((patch-space-p c) (setq p (+ p 1)))
                        ((and (= quote 0) (or (= c 47) (= c 35))) (return))
                        ((or (= c 34) (= c 39))
                         (setq quote (if (= c quote) 0 c) p (+ p 1) last p))
                        ((and (= c 92) (< (+ p 1) end))
                         (setq p (+ p 2) last p))
                        (t (setq p (+ p 1) last p)))))
              (setq *patch-line-start* (+ f start)
                    *patch-line-len* (- last start)
                    *patch-line-next* nxt)
              1))))))

(defun patch-parse-build-id (p len out)
  "parse up to 64 hex digits at flat P (LEN bytes) into 32-byte array OUT (zero-padded) -> 0 or -1"
  (declare (type u32 p len) (type (simple-array u8 (32)) out))
  (if (or (= len 0) (> len 64))
      -1
      (progn
        (dotimes (i 32) (setf (aref out i) 0))
        (dotimes (i len)
          (let ((v (patch-hex-val (mem-read 8 (+ p i)))))
            (declare (type (signed-byte 32) v))
            (when (< v 0) (return-from patch-parse-build-id -1))
            (let ((idx (ash i -1)))
              (declare (type u32 idx))
              (setf (aref out idx)
                    (logior (aref out idx)
                            (if (= (logand i 1) 0) (ash (wrap 8 v) 4) (wrap 8 v)))))))
        0)))

(defun pchtxt-build-id (f fsize out)
  "extract @nsobid- build ID from PCHTXT staged at F (FSIZE bytes) into 32-byte OUT -> 1 if found, 0 else"
  (declare (type u32 f fsize) (type (simple-array u8 (32)) out))
  (let ((pos 0))
    (declare (type u32 pos))
    (loop
      (when (= (patch-next-line f fsize pos) 0) (return 0))
      (setq pos *patch-line-next*)
      (let ((ls *patch-line-start*) (ll *patch-line-len*))
        (declare (type u32 ls ll))
        (when (and (>= ll 2) (= (mem-read 8 ls) 64))
          (let ((c1 (upcase8 (mem-read 8 (+ ls 1)))))
            (declare (type u32 c1))
            (when (= c1 83) (return 0))
            (when (and (= c1 78) (> ll 8)
                       (= (patch-parse-build-id (+ ls 8) (- ll 8) out) 0))
              (return 1))))))))

(defun patch-parse-s64 (p len)
  "parse signed 64-bit integer (optional +/-, 0x hex, 0 octal, or decimal) -> value, *PATCH-PARSE-OK* 1/0"
  (declare (type u32 p len))
  (setq *patch-parse-ok* 0)
  (let ((i 0) (neg 0) (base 10) (acc 0) (digits 0))
    (declare (type u32 i neg base digits) (type (signed-byte 64) acc))
    (loop while (and (< i len) (patch-space-p (mem-read 8 (+ p i)))) do (setq i (+ i 1)))
    (when (>= i len) (return-from patch-parse-s64 0))
    (let ((c (mem-read 8 (+ p i))))
      (declare (type u32 c))
      (cond ((= c 45) (setq neg 1 i (+ i 1)))
            ((= c 43) (setq i (+ i 1)))))
    (when (>= i len) (return-from patch-parse-s64 0))
    (when (and (= (mem-read 8 (+ p i)) 48) (< (+ i 1) len))
      (let ((c1 (mem-read 8 (+ p i 1))))
        (declare (type u32 c1))
        (cond ((or (= c1 120) (= c1 88)) (setq base 16 i (+ i 2)))
              ((and (>= c1 48) (<= c1 55)) (setq base 8 i (+ i 1))))))
    (loop while (< i len) do
      (let ((v (patch-hex-val (mem-read 8 (+ p i)))))
        (declare (type (signed-byte 32) v))
        (when (or (< v 0) (>= (wrap 32 v) base)) (return-from patch-parse-s64 0))
        (setq acc (+ (* acc base) v)
              digits (+ digits 1)
              i (+ i 1))))
    (when (= digits 0) (return-from patch-parse-s64 0))
    (setq *patch-parse-ok* 1)
    (if (= neg 1) (- acc) acc)))

(defun patch-string-len (p end quote)
  "length of decoded C-escaped string starting at flat P before closing QUOTE (< END), or -1 if unclosed"
  (declare (type u32 p end quote))
  (let ((cur p) (n 0))
    (declare (type u32 cur) (type (signed-byte 32) n))
    (loop while (< cur end) do
      (let ((c (mem-read 8 cur)))
        (declare (type u32 c))
        (when (= c quote) (return-from patch-string-len n))
        (if (and (= c 92) (< (+ cur 1) end))
            (setq cur (+ cur 2) n (+ n 1))
            (setq cur (+ cur 1) n (+ n 1)))))
    -1))

(defun patch-write-string (base at p end quote)
  "write C-escaped string starting at flat P before closing QUOTE to module BASE at NSO offset AT"
  (declare (type u64 base at) (type u32 p end quote))
  (let ((cur p) (off at))
    (declare (type u32 cur) (type u64 off))
    (loop while (< cur end) do
      (let ((c (mem-read 8 cur)))
        (declare (type u32 c))
        (when (= c quote) (return))
        (setq cur (+ cur 1))
        (when (and (= c 92) (< cur end))
          (let ((e (mem-read 8 cur)))
            (declare (type u32 e))
            (setq cur (+ cur 1))
            (setq c (cond ((= e 97) 7)    ; \a
                          ((= e 98) 8)    ; \b
                          ((= e 101) 27)  ; \e
                          ((= e 102) 12)  ; \f
                          ((= e 110) 10)  ; \n
                          ((= e 114) 13)  ; \r
                          ((= e 116) 9)   ; \t
                          ((= e 118) 11)  ; \v
                          (t e)))))
        (when (>= off +patch-header+)
          (ww8 (+ base (- off +patch-header+)) (wrap 8 c)))
        (setq off (+ off 1))))
    nil))

(defun patch-check-hex (p len)
  "0 when flat P (LEN bytes) is a non-empty even-length hex string, else -1"
  (declare (type u32 p len))
  (if (or (= len 0) (/= (logand len 1) 0))
      -1
      (progn
        (dotimes (i len)
          (when (< (patch-hex-val (mem-read 8 (+ p i))) 0)
            (return-from patch-check-hex -1)))
        0)))

(defun patch-write-hex (base at p len)
  "write decoded hex bytes from flat P (even LEN) to module BASE at NSO offset AT"
  (declare (type u64 base at) (type u32 p len))
  (let ((n (ash len -1)) (off at))
    (declare (type u32 n) (type u64 off))
    (dotimes (i n)
      (let ((hi (patch-hex-val (mem-read 8 (+ p (* i 2)))))
            (lo (patch-hex-val (mem-read 8 (+ p (* i 2) 1)))))
        (declare (type (signed-byte 32) hi lo))
        (when (>= off +patch-header+)
          (ww8 (+ base (- off +patch-header+)) (logior (ash (wrap 8 hi) 4) (wrap 8 lo))))
        (setq off (+ off 1))))
    nil))

(defun pchtxt-pass (f fsize base size do-write)
  "one pass over PCHTXT staged at F (FSIZE bytes); DO-WRITE 0 validates only, 1 writes -> 0 or -1"
  (declare (type u32 f fsize do-write) (type u64 base size))
  (let ((pos 0) (has-block 0) (enabled 0) (shift 0))
    (declare (type u32 pos has-block enabled) (type (signed-byte 64) shift))
    (loop
      (when (= (patch-next-line f fsize pos) 0) (return 0))
      (setq pos *patch-line-next*)
      (let ((ls *patch-line-start*) (ll *patch-line-len*))
        (declare (type u32 ls ll))
        (when (> ll 0)
          (if (and (= (mem-read 8 ls) 64) (> ll 2))
              (let ((c1 (upcase8 (mem-read 8 (+ ls 1)))))
                (declare (type u32 c1))
                (cond ((= c1 78) ; @nsobid-
                       (when (or (<= ll 8) (/= (patch-parse-build-id (+ ls 8) (- ll 8) *patch-file-bid*) 0))
                         (return -1)))
                      ((= c1 83) ; @stop
                       (return 0))
                      ((= c1 69) ; @enabled
                       (setq has-block 1 enabled 1))
                      ((= c1 68) ; @disabled
                       (setq has-block 1 enabled 0))
                      ((= c1 70) ; @flag
                       (cond ((and (>= ll 18) (bytes= ls "@flag offset_shift"))
                              (let ((v (patch-parse-s64 (+ ls 18) (- ll 18))))
                                (declare (type (signed-byte 64) v))
                                (when (= *patch-parse-ok* 0) (return -1))
                                (setq shift v)))
                             ((and (= ll 18) (bytes= ls "@flag print_values")) nil)
                             (t (return -1))))
                      ((or (= c1 76) (= c1 66)) nil) ; @little / @big
                      (t (return -1))))
              (progn
                (when (= has-block 0) (return -1))
                (when (< (patch-hex-val (mem-read 8 ls)) 0) (return -1))
                ;; Parse hex offset
                (let ((i 0) (offset 0))
                  (declare (type u32 i) (type u64 offset))
                  (loop while (< i ll) do
                    (let ((v (patch-hex-val (mem-read 8 (+ ls i)))))
                      (declare (type (signed-byte 32) v))
                      (when (< v 0) (return))
                      (when (> offset #x07FFFFFFFFFFFFFF) (return-from pchtxt-pass -1))
                      (setq offset (logior (ash offset 4) (wrap 64 v)) i (+ i 1))))
                  ;; Apply offset_shift with overflow / negative check
                  (let ((at 0))
                    (declare (type u64 at))
                    (when (> offset #x7FFFFFFFFFFFFFFF) (return -1))
                    (if (>= shift 0)
                        (let ((us (wrap 64 shift)))
                          (declare (type u64 us))
                          (when (> offset (- #x7FFFFFFFFFFFFFFF us)) (return -1))
                          (setq at (+ offset us)))
                        (progn
                          (when (= shift #x-8000000000000000) (return -1))
                          (let ((neg (wrap 64 (- shift))))
                            (declare (type u64 neg))
                            (when (< offset neg) (return -1))
                            (setq at (- offset neg)))))
                    ;; Find quoted string or last space/tab-delimited hex value
                    (let ((qpos ll) (qch 0) (k i))
                      (declare (type u32 qpos qch k))
                      (loop while (< k ll) do
                        (let ((c (mem-read 8 (+ ls k))))
                          (declare (type u32 c))
                          (when (or (= c 34) (= c 39))
                            (setq qpos k qch c)
                            (return))
                          (setq k (+ k 1))))
                      (if (< qpos ll)
                          (let ((slen (patch-string-len (+ ls qpos 1) (+ ls ll) qch)))
                            (declare (type (signed-byte 32) slen))
                            (when (< slen 0) (return -1))
                            (when (= enabled 1)
                              (when (/= (patch-place-check size at (wrap 64 slen)) 0) (return -1))
                              (when (= do-write 1)
                                (patch-write-string base at (+ ls qpos 1) (+ ls ll) qch))))
                          (let ((vpos 0) (found 0))
                            (declare (type u32 vpos found))
                            (dotimes (j ll)
                              (let ((c (mem-read 8 (+ ls j))))
                                (declare (type u32 c))
                                (when (or (= c 32) (= c 9) (= c 47))
                                  (setq vpos (+ j 1) found 1))))
                            (when (= found 0) (return -1))
                            (let ((vlen (- ll vpos)))
                              (declare (type u32 vlen))
                              (when (/= (patch-check-hex (+ ls vpos) vlen) 0) (return -1))
                              (when (= enabled 1)
                                (when (/= (patch-place-check size at (ash vlen -1)) 0) (return -1))
                                (when (= do-write 1)
                                  (patch-write-hex base at (+ ls vpos) vlen))))))))))))))))

(defun pchtxt-apply (f fsize base size)
  "validate then apply PCHTXT staged at F (FSIZE bytes) to module BASE (SIZE bytes) -> 0 or -1"
  (declare (type u32 f fsize) (type u64 base size))
  (if (/= (pchtxt-pass f fsize base size 0) 0)
      -1
      (pchtxt-pass f fsize base size 1)))

;;; ---- Build-ID matching and mod scanning ---------------------------------------------------------------

(defun patch-ends-with-ips-p (p len)
  (declare (type u32 p len))
  (and (>= len 4)
       (= (mem-read 8 (+ p (- len 4))) 46)
       (= (upcase8 (mem-read 8 (+ p (- len 3)))) 73)
       (= (upcase8 (mem-read 8 (+ p (- len 2)))) 80)
       (= (upcase8 (mem-read 8 (+ p (- len 1)))) 83)))

(defun patch-ends-with-pchtxt-p (p len)
  (declare (type u32 p len))
  (and (>= len 7)
       (= (mem-read 8 (+ p (- len 7))) 46)
       (= (upcase8 (mem-read 8 (+ p (- len 6)))) 80)
       (= (upcase8 (mem-read 8 (+ p (- len 5)))) 67)
       (= (upcase8 (mem-read 8 (+ p (- len 4)))) 72)
       (= (upcase8 (mem-read 8 (+ p (- len 3)))) 84)
       (= (upcase8 (mem-read 8 (+ p (- len 2)))) 88)
       (= (upcase8 (mem-read 8 (+ p (- len 1)))) 84)))

(defun patch-ips-named-p (name len bid)
  "1 when .ips filename NAME (LEN bytes) matches 32-byte build ID BID (case-insensitive, trailing zeros optional)"
  (declare (type u32 name len) (type (simple-array u8 (32)) bid))
  (let ((stem (if (> len 4) (- len 4) 0)))
    (declare (type u32 stem))
    (if (or (= stem 0) (> stem 64))
        0
        (progn
          (dotimes (i 64)
            (let* ((b (aref bid (ash i -1)))
                   (want (if (= (logand i 1) 1) (logand b #xF) (ash b -4)))
                   (got (if (< i stem) (patch-hex-val (mem-read 8 (+ name i))) 0)))
              (declare (type u8 b) (type (signed-byte 32) want got))
              (when (/= got want)
                (return-from patch-ips-named-p 0))))
          1))))

(defun patch-bid-eq-p (a b)
  "1 when 32-byte build IDs A and B are equal, else 0"
  (declare (type (simple-array u8 (32)) a b))
  (dotimes (i 32)
    (when (/= (aref a i) (aref b i)) (return-from patch-bid-eq-p 0)))
  1)

(defun patch-load-mod-bid (m out)
  "copy module M's 32-byte build ID from *MOD-BUILD-ID-0..3* into OUT"
  (declare (type u32 m) (type (simple-array u8 (32)) out))
  (let ((w0 (aref *mod-build-id-0* m)) (w1 (aref *mod-build-id-1* m))
        (w2 (aref *mod-build-id-2* m)) (w3 (aref *mod-build-id-3* m)))
    (declare (type u64 w0 w1 w2 w3))
    (dotimes (k 8)
      (setf (aref out k) (ldb (byte 8 (* 8 k)) w0)
            (aref out (+ 8 k)) (ldb (byte 8 (* 8 k)) w1)
            (aref out (+ 16 k)) (ldb (byte 8 (* 8 k)) w2)
            (aref out (+ 24 k)) (ldb (byte 8 (* 8 k)) w3))))
  nil)

(defun mod-apply-patches (m)
  "scan <mod>/exefs/*.ips and *.pchtxt across all active mods in order and apply matches to module M -> count"
  (declare (type u32 m))
  (when (= *mod-dir-count* 0) (return-from mod-apply-patches 0))
  (patch-load-mod-bid m *patch-mod-bid*)
  (let ((base (aref *mod-base* m)) (size (aref *mod-size* m)) (applied 0))
    (declare (type u64 base size) (type u32 applied))
    (dotimes (mi *mod-dir-count*)
      (let* ((top *stage-top*)
             (mbase (aref *mod-dir-offs* mi))
             (mlen (aref *mod-dir-lens* mi)))
        (declare (type u32 top mbase mlen))
        (loop while (and (> mlen 1) (patch-sep-p (aref *mod-dirs* (+ mbase (- mlen 1)))))
              do (setq mlen (- mlen 1)))
        (when (> mlen 0)
          (let* ((sep (if (patch-sep-p (aref *mod-dirs* (+ mbase (- mlen 1)))) 0 1))
                 (dlen (+ mlen sep 5))
                 (dir (stage-alloc dlen))
                 (ent (stage-alloc 256)))
            (declare (type u32 sep dlen dir ent))
            (when (and (/= dir 0) (/= ent 0))
              (dotimes (i mlen) (mem-write 8 (+ dir i) (aref *mod-dirs* (+ mbase i))))
              (when (= sep 1) (mem-write 8 (+ dir mlen) 47))
              (put-literal (+ dir mlen sep) "exefs")
              (let ((idx 0))
                (declare (type u32 idx))
                (loop
                  (let ((e (host-file-dirent dir dlen idx ent 256)))
                    (declare (type (signed-byte 32) e))
                    (when (< e 0) (return))
                    (let ((is-dir (if (/= (logand e #x10000) 0) 1 0))
                          (elen (logand (wrap 32 e) #xFFFF)))
                      (declare (type u32 is-dir elen))
                      (when (and (= is-dir 0) (> elen 0) (/= (mem-read 8 ent) 46))
                        (let ((is-ips (and (patch-ends-with-ips-p ent elen)
                                           (= (patch-ips-named-p ent elen *patch-mod-bid*) 1)))
                              (is-pch (patch-ends-with-pchtxt-p ent elen)))
                          (when (or is-ips is-pch)
                            (let* ((top2 *stage-top*)
                                   (plen (+ dlen 1 elen))
                                   (fp (stage-alloc plen)))
                              (declare (type u32 top2 plen fp))
                              (when (/= fp 0)
                                (guest-move fp dir dlen)
                                (mem-write 8 (+ fp dlen) 47)
                                (guest-move (+ fp dlen 1) ent elen)
                                (let ((f (patch-stage-file fp plen)))
                                  (declare (type u32 f))
                                  (when (/= f 0)
                                    (if is-ips
                                        (when (= (ips-apply f *patch-staged-size* base size) 0)
                                          (setq applied (+ applied 1)))
                                        (when (and (= (pchtxt-build-id f *patch-staged-size* *patch-file-bid*) 1)
                                                   (= (patch-bid-eq-p *patch-file-bid* *patch-mod-bid*) 1)
                                                   (= (pchtxt-apply f *patch-staged-size* base size) 0))
                                          (setq applied (+ applied 1)))))))
                              (setq *stage-top* top2)))))))
                  (setq idx (+ idx 1)))))))
        (setq *stage-top* top)))
    applied))
