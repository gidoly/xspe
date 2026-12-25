;;;; cmd.lisp - the geometry commands as an ISA, the command FIFO and ports, the registers, the swap.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A geometry command is a byte (10h-72h) and 0 to 32 parameter words
;;;; ([GBATEK] "DS 3D Geometry Commands" *(unverified)*; the table of
;;;; parameter counts is [SCARLETNX-NDSGPU] gpu3d.c's command_params). DEFGX
;;;; is DEFINSN on the command byte plus the parameters it takes; GX-PARAMS
;;;; (the count) and GX-EXECUTE (run it) are decision trees made from the
;;;; table. A command of one parameter has it in (PARAM); a command of more
;;;; in (PRM gx i), the exec-params, signed.
;;;;
;;;; The ports ([GBATEK] "DS 3D Geometry Engine FIFO"): GXFIFO (4000400h)
;;;; takes a word of up to four packed command bytes, then their parameters
;;;; in order; 4000440h-40005CBh take one command each, its port the
;;;; command byte times 4 plus 4000400h. The console's engine takes the
;;;; commands at its own pace; here each runs when it arrives, so the FIFO
;;;; is empty, except after SWAP_BUFFERS: the commands after it wait for
;;;; the swap at the vertical blank, as the console's do ([SCARLETNX-NDSGPU]
;;;; keeps them in a queue too). GXSTAT's FIFO level is that queue's.

(in-package :isa.ndsgx)

(defisa gx :width 8 :endian :little :state gx
  :doc "the DS geometry engine's commands (the command byte), [GBATEK] \"DS 3D Geometry Commands\"")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *gx-params* nil "((name . count) ...): the parameter words of each geometry command"))

(defmacro defgx (name encoding (&key (params 0)) &body body)
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *gx-params* (cons (cons ',name ,params) (remove ',name *gx-params* :key #'car))))
     (definsn gx ,name ,encoding
       ,@(loop for b in body while (and (consp b) (keywordp (car b))) collect b)
       (let ((gfx (gx-gfx cpu)))
         (declare (ignorable gfx))
         ,@(loop for b on body unless (and (consp (car b)) (keywordp (caar b))) return b)))))

(defmacro param () `(gx-param cpu))

(defmacro on-matrix ((m &key (vec t)) &body body)
  "BODY on the matrix of the matrix mode as M: projection (0), position (1), position and vector
   (2: the vector matrix too where VEC), texture (3); the clip matrix is made again"
  `(case (gx-matrix-mode cpu)
     (0 (let ((,m (gx-proj cpu))) ,@body) (setf (gx-clip-dirty cpu) 1))
     (3 (let ((,m (gx-tex cpu))) ,@body))
     (t (let ((,m (gx-pos cpu))) ,@body)
        ,@(when vec `((when (= (gx-matrix-mode cpu) 2) (let ((,m (gx-vec cpu))) ,@body))))
        (setf (gx-clip-dirty cpu) 1))))

(defmacro stack-error () `(setf (gx-gxstat cpu) (logior (gx-gxstat cpu) #x8000)))

;;; ---- matrices ------------------------------------------------------------------------------

(defgx nop "00000000" ()
  (:doc "00h NOP")
  nil)

(defgx mtx-mode "00010000" (:params 1)
  (:doc "10h MTX_MODE: 0 projection, 1 position, 2 position and vector, 3 texture")
  (setf (gx-matrix-mode cpu) (logand (param) 3)))

(defgx mtx-push "00010001" ()
  (:doc "11h MTX_PUSH: the current matrix onto its stack (GXSTAT bit 15 on an overflow)")
  (case (gx-matrix-mode cpu)
    (0 (when (> (gx-proj-sp cpu) 0) (stack-error))
       (mat-copy (gx-proj-stk cpu) (gx-proj cpu))
       (setf (gx-proj-sp cpu) (logand (+ (gx-proj-sp cpu) 1) 1)))
    (3 (when (> (gx-tex-sp cpu) 0) (stack-error))
       (mat-copy (gx-tex-stk cpu) (gx-tex cpu))
       (setf (gx-tex-sp cpu) (logand (+ (gx-tex-sp cpu) 1) 1)))
    (t (when (> (gx-pos-sp cpu) 30) (stack-error))
       (mat-stack-put (gx-pos-stk cpu) (logand (gx-pos-sp cpu) 31) (gx-pos cpu))
       (mat-stack-put (gx-vec-stk cpu) (logand (gx-pos-sp cpu) 31) (gx-vec cpu))
       (setf (gx-pos-sp cpu) (logand (+ (gx-pos-sp cpu) 1) 63)))))

(defgx mtx-pop "00010010" (:params 1)
  (:doc "12h MTX_POP: the matrix from its stack; the position stack by a signed 6-bit count")
  (case (gx-matrix-mode cpu)
    (0 (when (= (gx-proj-sp cpu) 0) (stack-error))
       (setf (gx-proj-sp cpu) (logand (- (gx-proj-sp cpu) 1) 1))
       (mat-copy (gx-proj cpu) (gx-proj-stk cpu))
       (setf (gx-clip-dirty cpu) 1))
    (3 (when (= (gx-tex-sp cpu) 0) (stack-error))
       (setf (gx-tex-sp cpu) (logand (- (gx-tex-sp cpu) 1) 1))
       (mat-copy (gx-tex cpu) (gx-tex-stk cpu)))
    (t (setf (gx-pos-sp cpu) (logand (- (gx-pos-sp cpu) (sext 6 (logand (param) 63))) 63))
       (when (> (gx-pos-sp cpu) 30) (stack-error))
       (mat-stack-get (gx-pos cpu) (gx-pos-stk cpu) (logand (gx-pos-sp cpu) 31))
       (mat-stack-get (gx-vec cpu) (gx-vec-stk cpu) (logand (gx-pos-sp cpu) 31))
       (setf (gx-clip-dirty cpu) 1))))

(defgx mtx-store "00010011" (:params 1)
  (:doc "13h MTX_STORE: the matrix into stack entry n (5 bits)")
  (case (gx-matrix-mode cpu)
    (0 (mat-copy (gx-proj-stk cpu) (gx-proj cpu)))
    (3 (mat-copy (gx-tex-stk cpu) (gx-tex cpu)))
    (t (let ((at (logand (param) 31)))
         (when (> at 30) (stack-error))
         (mat-stack-put (gx-pos-stk cpu) at (gx-pos cpu))
         (mat-stack-put (gx-vec-stk cpu) at (gx-vec cpu))))))

(defgx mtx-restore "00010100" (:params 1)
  (:doc "14h MTX_RESTORE: the matrix from stack entry n (5 bits)")
  (case (gx-matrix-mode cpu)
    (0 (mat-copy (gx-proj cpu) (gx-proj-stk cpu)) (setf (gx-clip-dirty cpu) 1))
    (3 (mat-copy (gx-tex cpu) (gx-tex-stk cpu)))
    (t (let ((at (logand (param) 31)))
         (when (> at 30) (stack-error))
         (mat-stack-get (gx-pos cpu) (gx-pos-stk cpu) at)
         (mat-stack-get (gx-vec cpu) (gx-vec-stk cpu) at)
         (setf (gx-clip-dirty cpu) 1)))))

(defgx mtx-identity "00010101" ()
  (:doc "15h MTX_IDENTITY")
  (on-matrix (m) (mat-identity m)))

(defgx mtx-load-4x4 "00010110" (:params 16)
  (:doc "16h MTX_LOAD_4x4")
  (on-matrix (m) (mat-load4x4 cpu m)))

(defgx mtx-load-4x3 "00010111" (:params 12)
  (:doc "17h MTX_LOAD_4x3")
  (on-matrix (m) (mat-load4x3 cpu m)))

(defgx mtx-mult-4x4 "00011000" (:params 16)
  (:doc "18h MTX_MULT_4x4")
  (on-matrix (m) (mat-mult cpu m 4 4)))

(defgx mtx-mult-4x3 "00011001" (:params 12)
  (:doc "19h MTX_MULT_4x3")
  (on-matrix (m) (mat-mult cpu m 4 3)))

(defgx mtx-mult-3x3 "00011010" (:params 9)
  (:doc "1Ah MTX_MULT_3x3")
  (on-matrix (m) (mat-mult cpu m 3 3)))

(defgx mtx-scale "00011011" (:params 3)
  (:doc "1Bh MTX_SCALE: not the vector matrix")
  (on-matrix (m :vec nil) (mat-scale cpu m)))

(defgx mtx-trans "00011100" (:params 3)
  (:doc "1Ch MTX_TRANS")
  (on-matrix (m) (mat-translate cpu m)))

;;; ---- vertices ------------------------------------------------------------------------------

(defgx color "00100000" (:params 1)
  (:doc "20h COLOR: the vertex colour, 5 bits a channel")
  (setf (aref (gx-vcolor cpu) 0) (bit-field (param) 0 5) (aref (gx-vcolor cpu) 1) (bit-field (param) 5 5)
        (aref (gx-vcolor cpu) 2) (bit-field (param) 10 5)))

(defgx normal "00100001" (:params 1)
  (:doc "21h NORMAL: a 10-bit (s.9) normal; the vertex colour lit")
  (setf (aref (gx-normal cpu) 0) (sext 10 (bit-field (param) 0 10))
        (aref (gx-normal cpu) 1) (sext 10 (bit-field (param) 10 10))
        (aref (gx-normal cpu) 2) (sext 10 (bit-field (param) 20 10)))
  (calculate-lighting cpu))

(defgx texcoord "00100010" (:params 1)
  (:doc "22h TEXCOORD: S and T (12.4); through the texture matrix in transform mode 1")
  (let ((s (sext 16 (bit-field (param) 0 16))) (u (sext 16 (bit-field (param) 16 16))))
    (declare (type s64 s u))
    (setf (aref (gx-raw-tcoord cpu) 0) s (aref (gx-raw-tcoord cpu) 1) u)
    (if (= (bit-field (gx-tex-param cpu) 30 2) 1)
        (let ((tm (gx-tex cpu)))
          (setf (aref (gx-tcoord cpu) 0) (sext 16 (wrap 16 (ash (+ (* s (aref tm 0)) (* u (aref tm 4)) (aref tm 8) (aref tm 12)) -12)))
                (aref (gx-tcoord cpu) 1) (sext 16 (wrap 16 (ash (+ (* s (aref tm 1)) (* u (aref tm 5)) (aref tm 9) (aref tm 13)) -12)))))
        (setf (aref (gx-tcoord cpu) 0) s (aref (gx-tcoord cpu) 1) u))))

(defgx vtx-16 "00100011" (:params 2)
  (:doc "23h VTX_16: x y z, 4.12 each")
  (setf (gx-cur-x cpu) (sext 16 (bit-field (aref (gx-exec-params cpu) 0) 0 16))
        (gx-cur-y cpu) (sext 16 (bit-field (aref (gx-exec-params cpu) 0) 16 16))
        (gx-cur-z cpu) (sext 16 (bit-field (aref (gx-exec-params cpu) 1) 0 16)))
  (submit-vertex cpu))

(defgx vtx-10 "00100100" (:params 1)
  (:doc "24h VTX_10: x y z, 4.6 each")
  (setf (gx-cur-x cpu) (sext 16 (ash (bit-field (param) 0 10) 6))
        (gx-cur-y cpu) (sext 16 (ash (bit-field (param) 10 10) 6))
        (gx-cur-z cpu) (sext 16 (ash (bit-field (param) 20 10) 6)))
  (submit-vertex cpu))

(defgx vtx-xy "00100101" (:params 1)
  (:doc "25h VTX_XY: x y, z as before")
  (setf (gx-cur-x cpu) (sext 16 (bit-field (param) 0 16)) (gx-cur-y cpu) (sext 16 (bit-field (param) 16 16)))
  (submit-vertex cpu))

(defgx vtx-xz "00100110" (:params 1)
  (:doc "26h VTX_XZ: x z, y as before")
  (setf (gx-cur-x cpu) (sext 16 (bit-field (param) 0 16)) (gx-cur-z cpu) (sext 16 (bit-field (param) 16 16)))
  (submit-vertex cpu))

(defgx vtx-yz "00100111" (:params 1)
  (:doc "27h VTX_YZ: y z, x as before")
  (setf (gx-cur-y cpu) (sext 16 (bit-field (param) 0 16)) (gx-cur-z cpu) (sext 16 (bit-field (param) 16 16)))
  (submit-vertex cpu))

(defgx vtx-diff "00101000" (:params 1)
  (:doc "28h VTX_DIFF: the last vertex plus three 10-bit differences (.12)")
  (setf (gx-cur-x cpu) (sext 16 (wrap 16 (+ (gx-cur-x cpu) (sext 10 (bit-field (param) 0 10)))))
        (gx-cur-y cpu) (sext 16 (wrap 16 (+ (gx-cur-y cpu) (sext 10 (bit-field (param) 10 10)))))
        (gx-cur-z cpu) (sext 16 (wrap 16 (+ (gx-cur-z cpu) (sext 10 (bit-field (param) 20 10))))))
  (submit-vertex cpu))

(defgx polygon-attr "00101001" (:params 1)
  (:doc "29h POLYGON_ATTR: taken by the next BEGIN_VTXS")
  (setf (gx-polygon-attr cpu) (param)))

(defgx teximage-param "00101010" (:params 1)
  (:doc "2Ah TEXIMAGE_PARAM: address, repeat, flip, size, format, colour 0, transform mode")
  (setf (gx-tex-param cpu) (param)))

(defgx pltt-base "00101011" (:params 1)
  (:doc "2Bh PLTT_BASE: the texture palette's base (13 bits)")
  (setf (gx-tex-palette cpu) (logand (param) #x1FFF)))

;;; ---- lighting ------------------------------------------------------------------------------

(defgx dif-amb "00110000" (:params 1)
  (:doc "30h DIF_AMB: diffuse and ambient reflection; bit 15 the diffuse as the vertex colour")
  (let ((m (gx-mat cpu)) (p (param)))
    (dotimes (c 3)
      (setf (aref m c) (bit-field p (* 5 c) 5) (aref m (+ 3 c)) (bit-field p (+ 16 (* 5 c)) 5)))
    (when (logbitp 15 p)
      (dotimes (c 3) (setf (aref (gx-vcolor cpu) c) (aref m c))))))

(defgx spe-emi "00110001" (:params 1)
  (:doc "31h SPE_EMI: specular reflection and emission; bit 15 the shininess table on")
  (let ((m (gx-mat cpu)) (p (param)))
    (dotimes (c 3)
      (setf (aref m (+ 6 c)) (bit-field p (* 5 c) 5) (aref m (+ 9 c)) (bit-field p (+ 16 (* 5 c)) 5)))
    (setf (gx-use-shininess cpu) (bit-at p 15))))

(defgx light-vector "00110010" (:params 1)
  (:doc "32h LIGHT_VECTOR: light n's direction through the vector matrix")
  (set-light-direction cpu (param)))

(defgx light-color "00110011" (:params 1)
  (:doc "33h LIGHT_COLOR: light n's colour")
  (let ((l (ash (param) -30)))
    (dotimes (c 3) (setf (aref (gx-light-color cpu) (+ (* 3 l) c)) (bit-field (param) (* 5 c) 5)))))

(defgx shininess "00110100" (:params 32)
  (:doc "34h SHININESS: the 128 entries of the specular table, four a word")
  (dotimes (i 128)
    (setf (aref (gx-shininess cpu) i) (bit-field (aref (gx-exec-params cpu) (ash i -2)) (* 8 (logand i 3)) 8))))

;;; ---- polygons and the rest -----------------------------------------------------------------

(defgx begin-vtxs "01000000" (:params 1)
  (:doc "40h BEGIN_VTXS: triangles (0), quads (1), triangle strips (2), quad strips (3); POLYGON_ATTR taken")
  (setf (gx-polygon-mode cpu) (logand (param) 3) (gx-vertex-num cpu) 0 (gx-vertex-in-poly cpu) 0
        (gx-consecutive cpu) 0 (gx-last-strip cpu) #xFFFF (gx-cur-polygon-attr cpu) (gx-polygon-attr cpu)))

(defgx end-vtxs "01000001" ()
  (:doc "41h END_VTXS: nothing ([SCARLETNX-NDSGPU]: no effect is known)")
  nil)

(defgx swap-buffers "01010000" (:params 1)
  (:doc "50h SWAP_BUFFERS: the banks swap at the next vertical blank; bit 0 translucent polygons not sorted, bit 1 W-buffer")
  (setf (gx-flush-request cpu) 1 (gx-flush-attr cpu) (logand (param) 3)))

(defgx viewport "01100000" (:params 1)
  (:doc "60h VIEWPORT: x1 y1 x2 y2, y upwards from the screen's bottom")
  (let ((vp (gx-viewport cpu)) (p (param)))
    (setf (aref vp 0) (bit-field p 0 8)
          (aref vp 1) (logand (- 191 (bit-field p 8 8)) #xFF)
          (aref vp 2) (bit-field p 16 8)
          (aref vp 3) (logand (- 191 (bit-field p 24 8)) #xFF))
    (setf (aref vp 4) (logand (+ (- (aref vp 2) (aref vp 0)) 1) #x1FF)
          (aref vp 5) (logand (+ (- (aref vp 1) (aref vp 3)) 1) #xFF))))

(defgx box-test "01110000" (:params 3)
  (:doc "70h BOX_TEST")
  (box-test cpu))

(defgx pos-test "01110001" (:params 2)
  (:doc "71h POS_TEST: the vertex (as VTX_16, which it also sets) through the clip matrix")
  (setf (gx-cur-x cpu) (sext 16 (bit-field (aref (gx-exec-params cpu) 0) 0 16))
        (gx-cur-y cpu) (sext 16 (bit-field (aref (gx-exec-params cpu) 0) 16 16))
        (gx-cur-z cpu) (sext 16 (bit-field (aref (gx-exec-params cpu) 1) 0 16)))
  (pos-test cpu))

(defgx vec-test "01110010" (:params 1)
  (:doc "72h VEC_TEST")
  (vec-test cpu (param)))

(defun gx-unknown (cpu insn)
  "a command byte that is no command: ignored, a gap"
  (declare (type gx cpu) (type u8 insn) (ignore insn))
  (gx-gap cpu +gap-command+)
  nil)

(define-executor gx-execute gx :illegal gx-unknown)

(defmacro define-gx-params ()
  `(defun gx-params (insn)
     "the parameter words of the geometry command INSN (0 for one that is no command)"
     (declare (type u8 insn))
     ,(decode-tree (isa-insn-list 'gx) 0 (lambda (i) (cdr (assoc (insn-name i) *gx-params*))) 0)))

(define-gx-params)

;;; ---- the FIFO and the ports ----------------------------------------------------------------

(declaim (type u8 *gx-trace*))
(defparameter *gx-trace* 0)            ; 1: every command is printed

(defun gx-command (gx cmd val)
  "parameter VAL of command CMD (or the command word, for one of none): a command with all its
   parameters runs"
  (declare (type gx gx) (type u8 cmd) (type u32 val))
  (let ((n (gx-params cmd)))
    (if (<= n 1)
        (progn (setf (gx-param gx) val)
               (when (= *gx-trace* 1)
                 (host-write-string "gx: ") (host-write-hex cmd 2) (host-write-string " ") (host-write-hex val 8)
                 (host-newline))
               (gx-execute gx cmd))
        (let ((k (gx-exec-count gx)))
          (setf (aref (gx-exec-params gx) k) val (gx-exec-count gx) (+ k 1))
          (when (>= (+ k 1) n)
            (setf (gx-exec-count gx) 0)
            (when (= *gx-trace* 1)
              (host-write-string "gx: ") (host-write-hex cmd 2) (host-write-string " +") (host-write-hex n 2)
              (host-newline))
            (gx-execute gx cmd)))))
  nil)

(defun command-entry (gx cmd val)
  "a command's parameter: run now, or kept while the banks wait to swap"
  (declare (type gx gx) (type u8 cmd) (type u32 val))
  (if (= (gx-flush-request gx) 0)
      (gx-command gx cmd val)
      (let ((n (gx-wait-count gx)))
        (if (>= n +gx-waits+)
            (gx-gap gx +gap-queue+)
            (setf (aref (gx-wait-cmd gx) n) cmd (aref (gx-wait-param gx) n) val (gx-wait-count gx) (+ n 1)))))
  nil)

(defun gx-fifo-write (gx val)
  "a word at GXFIFO: up to four packed command bytes (the first in the low byte), then their
   parameters; a word of four zero bytes is one NOP"
  (declare (type gx gx) (type u32 val))
  (block port
    (if (= (gx-num-commands gx) 0)
        (progn
          (setf (gx-num-commands gx) 4 (gx-cur-command gx) val (gx-param-count gx) 0
                (gx-total-params gx) (gx-params (logand val #xFF)))
          (when (> (gx-total-params gx) 0) (return-from port nil)))
        (setf (gx-param-count gx) (+ (gx-param-count gx) 1)))
    (loop
      (when (or (/= (logand (gx-cur-command gx) #xFF) 0) (and (= (gx-num-commands gx) 4) (= (gx-cur-command gx) 0)))
        (command-entry gx (logand (gx-cur-command gx) #xFF) val))
      (when (>= (gx-param-count gx) (gx-total-params gx))
        (setf (gx-cur-command gx) (ash (gx-cur-command gx) -8) (gx-num-commands gx) (- (gx-num-commands gx) 1))
        (when (= (gx-num-commands gx) 0) (return-from port nil))
        (setf (gx-param-count gx) 0 (gx-total-params gx) (gx-params (logand (gx-cur-command gx) #xFF))))
      (when (< (gx-param-count gx) (gx-total-params gx))
        (return-from port nil))))
  nil)

(defun gx-fifo-level (gx)
  "the FIFO's level as GXSTAT shows it: the commands waiting for the swap, at most 256"
  (declare (type gx gx))
  (min 256 (gx-wait-count gx)))

(defun gx-irq-level (gx)
  "1 while GXSTAT's interrupt condition holds (bits 30-31: 1 less than half full, 2 empty): the
   machine raises IRQ 21 (GXFIFO) for it, a level"
  (declare (type gx gx))
  (let ((mode (ash (gx-gxstat gx) -30)) (level (gx-fifo-level gx)))
    (if (or (and (= mode 1) (< level 128)) (and (= mode 2) (= level 0))) 1 0)))

(defun gx-wants-dma (gx)
  "1 while a DMA in the geometry FIFO start mode is to send: the FIFO less than half full"
  (declare (type gx gx))
  (if (< (gx-fifo-level gx) 128) 1 0))

;;; ---- the registers -------------------------------------------------------------------------
;;; ADDR is the register's offset from 4000000h: 060h DISP3DCNT, 320h-6A3h ([GBATEK] "DS 3D I/O Map").

(defun gx-io-read (gx width addr)
  "a read of WIDTH (8, 16, 32) bits of the 3D engine's registers at ADDR (offset from 4000000h)"
  (declare (type gx gx) (type u8 width) (type u32 addr))
  (let ((at (logand addr #xFFC)) (v 0))
    (declare (type u32 v))
    (cond ((and (>= addr #x330) (< addr #x3C0))
           (dotimes (i (ash width -3))
             (when (< (+ addr i) #x3C0)
               (setq v (logior v (ash (aref (gx-raw gx) (+ (- addr #x330) i)) (* 8 i))))))
           (return-from gx-io-read v))
          ((= at #x060) (setq v (gx-disp-cnt gx)))
          ((= at #x320) (setq v 46))           ; RDLINES_COUNT: the lines drawn ahead, always the most
          ((= at #x600)
           (let ((level (gx-fifo-level gx)))
             (setq v (logior (gx-gxstat gx) (ash (logand (gx-pos-sp gx) 31) 8) (ash (logand (gx-proj-sp gx) 1) 13)
                             (ash level 16) (if (< level 128) (ash 1 25) 0) (if (= level 0) (ash 1 26) 0)
                             (ash (gx-flush-request gx) 27)))))
          ((= at #x604) (setq v (logior (gx-num-polygons gx) (ash (gx-num-vertices gx) 16))))
          ((and (>= at #x620) (< at #x630)) (setq v (wrap 32 (aref (gx-pos-test gx) (ash (- at #x620) -2)))))
          ((= at #x630) (setq v (logior (aref (gx-vec-test gx) 0) (ash (aref (gx-vec-test gx) 1) 16))))
          ((= at #x634) (setq v (aref (gx-vec-test gx) 2)))
          ((and (>= at #x640) (< at #x680))
           (gx-update-clip gx)
           (setq v (wrap 32 (aref (gx-clip gx) (ash (logand at #x3C) -2)))))
          ((and (>= at #x680) (< at #x6A4))
           ;; the vector matrix's 3 x 3 part, by rows
           (let ((k (ash (- at #x680) -2)))
             (setq v (wrap 32 (aref (gx-vec gx) (+ (* 4 (floor k 3)) (mod k 3))))))))
    (setq v (ash v (- (* 8 (logand addr 3)))))
    (case width (8 (logand v #xFF)) (16 (logand v #xFFFF)) (t v))))

(defun gx-io-write (gx width addr val)
  "a write of WIDTH bits of VAL to the 3D engine's registers at ADDR (offset from 4000000h);
   the rendering registers only while POWCNT1 bit 2 is on, the geometry's while bit 3 is"
  (declare (type gx gx) (type u8 width) (type u32 addr val))
  (cond ((or (= addr #x060) (= addr #x061))
         ;; DISP3DCNT: bits 12 and 13 are acknowledged by writing 1
         (let ((v val))
           (declare (type u32 v))
           (cond ((= addr #x061) (setq v (logior (ash (logand val #xFF) 8) (logand (gx-disp-cnt gx) #xFF))))
                 ((= width 8) (setq v (logior (logand val #xFF) (logand (gx-disp-cnt gx) #xFF00)))))
           (setf (gx-disp-cnt gx) (logior (logand v #x4FFF) (logand (gx-disp-cnt gx) #x3000)))
           (when (logbitp 12 v) (setf (gx-disp-cnt gx) (logand (gx-disp-cnt gx) (lognot #x1000))))
           (when (logbitp 13 v) (setf (gx-disp-cnt gx) (logand (gx-disp-cnt gx) (lognot #x2000))))))
        ((< addr #x320) nil)
        ((and (= (bit-at (gx-powcnt gx) 2) 0) (< addr #x400)) nil)
        ((and (= (bit-at (gx-powcnt gx) 3) 0) (>= addr #x400)) nil)
        ((and (>= addr #x330) (< addr #x3C0))
         (dotimes (i (ash width -3))
           (when (< (+ addr i) #x3C0)
             (setf (aref (gx-raw gx) (+ (- addr #x330) i)) (logand (ash val (- (* 8 i))) #xFF)))))
        ((and (>= addr #x400) (< addr #x440))
         (when (= width 32) (gx-fifo-write gx val)))
        ((and (>= addr #x440) (< addr #x5CC))
         (when (= width 32) (command-entry gx (ash (logand addr #x1FC) -2) val)))
        ((and (>= addr #x600) (< addr #x604))
         (let* ((sh (* 8 (logand addr 3)))
                (mask (wrap 32 (ash (case width (8 #xFF) (16 #xFFFF) (t #xFFFFFFFF)) sh)))
                (v (wrap 32 (ash val sh))))
           (declare (type u32 mask v))
           (when (/= (logand v mask #x8000) 0)
             (setf (gx-gxstat gx) (logand (gx-gxstat gx) (lognot #x8000)) (gx-proj-sp gx) 0 (gx-tex-sp gx) 0))
           (when (/= (logand mask #xC0000000) 0)
             (setf (gx-gxstat gx) (logior (logand (gx-gxstat gx) #x3FFFFFFF) (logand v #xC0000000))))))
        ((= addr #x610)
         (setf (gx-zero-dot-w gx) (+ (* (logand val #x7FFF) #x200) #x1FF))))
  nil)

;;; ---- the swap ------------------------------------------------------------------------------

(defun y-sort (gx count)
  "the first COUNT polygons of the render list sorted by key, stably (a merge sort)"
  (declare (type gx gx) (type u32 count))
  (let ((list (gx-rlist gx)) (tmp (gx-sort-tmp gx)) (keys (gx-p-key gx)) (width 1))
    (declare (type u32 width))
    (loop while (< width count) do
      (let ((at 0))
        (declare (type u32 at))
        (loop while (< at count) do
          (let* ((mid (min (+ at width) count)) (end (min (+ at (* 2 width)) count))
                 (a at) (b mid) (o at))
            (declare (type u32 mid end a b o))
            (loop while (and (< a mid) (< b end)) do
              (if (< (aref keys (aref list b)) (aref keys (aref list a)))
                  (setf (aref tmp o) (aref list b) b (+ b 1))
                  (setf (aref tmp o) (aref list a) a (+ a 1)))
              (setq o (+ o 1)))
            (loop while (< a mid) do (setf (aref tmp o) (aref list a) a (+ a 1) o (+ o 1)))
            (loop while (< b end) do (setf (aref tmp o) (aref list b) b (+ b 1) o (+ o 1))))
          (setq at (+ at (* 2 width)))))
      (dotimes (i count) (setf (aref list i) (aref tmp i)))
      (setq width (* 2 width))))
  nil)

(defun gx-swap (gx)
  "the vertical blank's swap of the banks after SWAP_BUFFERS: the bank's polygons become the
   render list (opaque first, sorted; translucent sorted unless SWAP_BUFFERS bit 0), the
   rendering registers latched"
  (declare (type gx gx))
  (when (and (= (bit-at (gx-powcnt gx) 3) 1) (= (gx-flush-request gx) 1))
    (when (= (bit-at (gx-powcnt gx) 2) 1)
      (let ((io 0) (it (gx-num-opaque gx)) (pb (* +poly-bank+ (gx-bank gx))))
        (declare (type u32 io it pb))
        (dotimes (i (gx-num-polygons gx))
          (if (logbitp 2 (aref (gx-p-flags gx) (+ pb i)))
              (setf (aref (gx-rlist gx) it) (+ pb i) it (+ it 1))
              (setf (aref (gx-rlist gx) io) (+ pb i) io (+ io 1))))
        (y-sort gx (if (= (bit-at (gx-flush-attr gx) 0) 1) (gx-num-opaque gx) (gx-num-polygons gx)))
        (setf (gx-render-count gx) (gx-num-polygons gx) (gx-render-changed gx) 1)))
    (setf (gx-bank gx) (- 1 (gx-bank gx)) (gx-num-vertices gx) 0 (gx-num-polygons gx) 0 (gx-num-opaque gx) 0
          (gx-flush-request gx) 0 (gx-frames gx) (wrap 64 (+ (gx-frames gx) 1)))
    ;; the commands that waited, up to the next swap among them
    (let ((done 0) (n (gx-wait-count gx)))
      (declare (type u32 done n))
      (loop while (and (< done n) (= (gx-flush-request gx) 0)) do
        (gx-command gx (aref (gx-wait-cmd gx) done) (aref (gx-wait-param gx) done))
        (setq done (+ done 1)))
      (dotimes (i (- n done))
        (setf (aref (gx-wait-cmd gx) i) (aref (gx-wait-cmd gx) (+ i done))
              (aref (gx-wait-param gx) i) (aref (gx-wait-param gx) (+ i done))))
      (setf (gx-wait-count gx) (- n done))))
  nil)

(defun gx-vblank (gx)
  "the vertical blank (line 192): a waiting swap happens and, with the rendering engine on, it takes the rendering
   registers for the next frame *(unverified: [GBATEK] does not say when they are read)*"
  (declare (type gx gx))
  (gx-swap gx)
  (when (= (bit-at (gx-powcnt gx) 2) 1)
    (let ((changed (gx-render-changed gx)))
      (declare (type u8 changed))
      (unless (= (gx-render-disp-cnt gx) (gx-disp-cnt gx)) (setq changed 1))
      (dotimes (i 144)
        (unless (= (aref (gx-raw gx) i) (aref (gx-rraw gx) i))
          (setq changed 1)
          (setf (aref (gx-rraw gx) i) (aref (gx-raw gx) i))))
      (setf (gx-render-disp-cnt gx) (gx-disp-cnt gx) (gx-render-changed gx) changed)
      (when (logbitp 4 (gx-render-disp-cnt gx)) (gx-gap gx +gap-antialias+))))
  nil)

(defun gx-draw-frame (gx textures)
  "line 214, where the rendering engine starts on the next frame ([GBATEK] \"RDLINES_COUNT\"): when it is on, the
   picture is drawn again if its polygons or registers changed, or, TEXTURES 1, its textures or their palettes may
   have (the console draws every frame, line by line while it shows it: here at once)"
  (declare (type prim gx) (type u8 textures))
  (when (= textures 1) (setf (gx-render-changed gx) 1 (gx-bound gx) 0))
  (when (and (= (bit-at (gx-powcnt gx) 2) 1) (= (gx-render-changed gx) 1))
    (setf (gx-render-changed gx) 0)
    (gx-render gx))
  nil)

(defun gx-reset (gx)
  "power on: identity matrices, the clear registers' polygon ID 3Fh and depth 7FFFh"
  (declare (type gx gx))
  (mat-identity (gx-proj gx)) (mat-identity (gx-pos gx)) (mat-identity (gx-vec gx)) (mat-identity (gx-tex gx))
  (setf (gx-clip-dirty gx) 1)
  (gx-update-clip gx)
  (dotimes (i 144) (setf (aref (gx-raw gx) i) 0))
  (setf (aref (gx-raw gx) (- #x353 #x330)) #x3F (aref (gx-raw gx) (- #x354 #x330)) #xFF
        (aref (gx-raw gx) (- #x355 #x330)) #x7F)
  (dotimes (i 144) (setf (aref (gx-rraw gx) i) (aref (gx-raw gx) i)))
  (setf (gx-zero-dot-w gx) #xFFFFFF (gx-bank gx) 0 (gx-num-vertices gx) 0 (gx-num-polygons gx) 0
        (gx-num-opaque gx) 0 (gx-render-count gx) 0 (gx-flush-request gx) 0 (gx-wait-count gx) 0
        (gx-num-commands gx) 0 (gx-exec-count gx) 0 (gx-gxstat gx) 0 (gx-disp-cnt gx) 0
        (gx-render-disp-cnt gx) 0 (gx-render-changed gx) 1 (gx-last-strip gx) #xFFFF (gx-bound gx) 0)
  (gx-init-gfx gx)
  nil)
