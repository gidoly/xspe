;;;; cmd.lisp - the PICA200's command lists: headers, byte masks, consecutive writes, and the writes that act.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A command list is pairs of words in memory, 8-byte aligned: a value,
;;;; then a header [SCARLETNX] (pica.c, snx_ctr_pica_run, Azahar's
;;;; ProcessCmdList) [3DBREW] *(unverified)*:
;;;;
;;;;   header bits 0-15   the register written
;;;;   header bits 16-19  the byte enable: which bytes of the value are written
;;;;   header bits 20-27  the count of extra values that follow
;;;;   header bit 31      the extra values go to consecutive registers (else
;;;;                      all to the same one)
;;;;
;;;; and the extra values, padded to 8 bytes. A write past the 0x300
;;;; registers does nothing. A register write stores the masked value, then
;;;; acts on the whole value (Azahar's WriteInternalReg) where the register
;;;; acts:
;;;;
;;;;   IRQ_REQUEST          the P3D interrupt when a byte of it equals the
;;;;                        same byte of IRQ_COMPARE; with IRQ_AUTOSTOP the
;;;;                        list stops there
;;;;   TOPOLOGY, RESTART    the primitive assembler starts again
;;;;   CMDBUF_TRIGGER0/1    a jump: the list of channel 0 or 1 replaces this one
;;;;   DRAW, DRAW_INDEXED   a draw (draw.lisp)
;;;;   DEFAULT_ATTR_*       default attributes, or with index 15 immediate
;;;;                        mode's vertices (draw.lisp)
;;;;   the shader units'    bool and int uniforms, float uniforms (three
;;;;   blocks               float24 words or four f32 words a vector, the
;;;;                        index advancing), program words and operand
;;;;                        descriptors at an offset that advances; a vertex
;;;;                        unit's write also goes to the geometry unit unless
;;;;                        the geometry shader is in use or unit 3 is set
;;;;                        exclusive
;;;;   *_LUT_DATA           the lighting, fog and procedural-texture tables
;;;;
;;;; Guest memory is read through PICA-READ32 at a physical address, which
;;;; the machine defines again (src/sys/ctr/gpu.lisp: through
;;;; CTR-PADDR->VADDR); here it is guest memory at that address.

(in-package :isa.pica)

(defconstant +pica-list-limit+ (* 16 1024 1024)) ; a larger list is refused, not run (ScarletNX's bound)

(declaim (notinline pica-read32 pica-write32))
(defun pica-read32 (pa)
  "the little-endian word at physical address PA (the machine defines this again)"
  (declare (type u32 pa))
  (mem-read 32 pa :le))
(defun pica-write32 (pa v)
  "V at physical address PA, little-endian (the machine defines this again)"
  (declare (type u32 pa v))
  (mem-write 32 pa v :le)
  nil)

(defun pica-refuse (g why)
  "a draw or setting not described yet: counted, named once (PICA-SAY-WHY)"
  (declare (type pica-gpu g) (type (unsigned-byte 8) why))
  (setf (pg-why g) why (aref (pg-refused g) (min why 7)) (wrap 32 (+ (aref (pg-refused g) (min why 7)) 1)))
  (unless (logbitp why (pg-said g))
    (setf (pg-said g) (logior (pg-said g) (ash 1 why)))
    (host-write-string "pica: not described yet: ")
    (case why
      (1 (host-write-string "a draw through the geometry shader"))
      (2 (host-write-string "fragment lighting's shadows or bump maps"))
      (3 (host-write-string "the procedural texture unit"))
      (4 (host-write-string "a cube, shadow or projected texture"))
      (5 (host-write-string "a texture format the presenter cannot sample (ETC1, ETC1A4, I4, A4)"))
      (6 (host-write-string "a command list larger than 16 MiB"))
      (7 (host-write-string "a vertex shader instruction (DST, DSTI, LITP)"))
      (otherwise (host-write-string "?")))
    (host-write-string " (counted, said once)")
    (host-newline))
  nil)

;;; ---- uploads ------------------------------------------------------------------------------------

(defun pica-unpack (q float32)
  "the vec4 of a packed attribute: three float24 words (w, z, y, x packed from the first word's top) or four
   f32 words (x the last) [SCARLETNX] (pica.c pack, Azahar's PackedAttribute)"
  (declare (type (simple-array (unsigned-byte 32) (4)) q) (type (unsigned-byte 1) float32))
  (if (= float32 1)
      (vec4-bits (aref q 3) (aref q 2) (aref q 1) (aref q 0))
      (vec4-bits (pica-f24->f32 (ldb (byte 24 0) (aref q 2)))
                 (pica-f24->f32 (logior (ash (ldb (byte 16 0) (aref q 1)) 8) (ldb (byte 8 24) (aref q 2))))
                 (pica-f24->f32 (logior (ash (ldb (byte 8 0) (aref q 0)) 16) (ldb (byte 16 16) (aref q 1))))
                 (pica-f24->f32 (ldb (byte 24 8) (aref q 0))))))

(defun pica-shared-gs-p (g)
  "the units share their set-up: unit 3 not exclusive and no geometry shader in use"
  (declare (type pica-gpu g))
  (and (= (ldb (byte 1 0) (pg-reg g +r-gs-exclusive+)) 0) (= (ldb (byte 2 0) (pg-reg g +r-use-gs+)) 0)))

(defun pica-uniform-float (g block value)
  "a word of a float uniform for the unit of BLOCK: a whole vector goes to the index the setup register holds,
   which advances; past c95 it is dropped -> the index written, or -1"
  (declare (type pica-gpu g) (type u32 block value))
  (let* ((vs (= block +r-vs+))
         (q (if vs (pg-vs-queue g) (pg-gs-queue g)))
         (n (if vs (pg-vs-queued g) (pg-gs-queued g)))
         (setup (pg-reg g (+ block +sh-uniform-setup+)))
         (float32 (ldb (byte 1 31) setup)))
    (declare (type (unsigned-byte 8) n))
    (setf (aref q n) value)
    (setq n (+ n 1))
    (if (< n (if (= float32 1) 4 3))
        (progn (if vs (setf (pg-vs-queued g) n) (setf (pg-gs-queued g) n)) -1)
        (let ((index (ldb (byte 7 0) setup)))
          (if vs (setf (pg-vs-queued g) 0) (setf (pg-gs-queued g) 0))
          (if (>= index +pica-uniforms+)
              -1
              (progn
                (pica-set-unif (if vs (pg-vs g) (pg-gs g)) index (pica-unpack q float32))
                (setf (pg-reg g (+ block +sh-uniform-setup+))
                      (logior (logand setup (lognot #x7F)) (ldb (byte 7 0) (+ index 1))))
                index))))))

(defun pica-unit-write (g id value)
  "a write to a shader unit's block that acts (uniforms, program, descriptors); the vertex unit's go to the
   geometry unit too while they share"
  (declare (type pica-gpu g) (type u32 id value))
  (let ((share (pica-shared-gs-p g)))
    (cond
      ((and (>= id (+ +r-gs+ +sh-int+)) (< id (+ +r-gs+ +sh-int+ 4)))
       (setf (aref (pica-ints (pg-gs g)) (- id +r-gs+ +sh-int+)) (pg-reg g id)))
      ((and (>= id (+ +r-vs+ +sh-int+)) (< id (+ +r-vs+ +sh-int+ 4)))
       (setf (aref (pica-ints (pg-vs g)) (- id +r-vs+ +sh-int+)) (pg-reg g id))
       (when share (setf (aref (pica-ints (pg-gs g)) (- id +r-vs+ +sh-int+)) (pg-reg g id))))
      ((= id (+ +r-gs+ +sh-uniform-setup+))
       (setf (pg-gs-queued g) 0))
      ((= id (+ +r-vs+ +sh-uniform-setup+))
       (setf (pg-vs-queued g) 0))
      ((and (>= id (+ +r-gs+ +sh-uniform-value+)) (< id (+ +r-gs+ +sh-uniform-value+ 8)))
       (pica-uniform-float g +r-gs+ value))
      ((and (>= id (+ +r-vs+ +sh-uniform-value+)) (< id (+ +r-vs+ +sh-uniform-value+ 8)))
       (let ((index (pica-uniform-float g +r-vs+ value)))
         (when (and share (>= index 0))
           (pica-set-unif (pg-gs g) index (pica-unif-ref (pg-vs g) index)))))
      ((and (>= id (+ +r-gs+ +sh-program-word+)) (< id (+ +r-gs+ +sh-program-word+ 8)))
       (let ((offset (pg-reg g (+ +r-gs+ +sh-program-offset+))))
         (when (< offset +pica-code-words+)
           (setf (aref (pica-code (pg-gs g)) offset) value
                 (pg-reg g (+ +r-gs+ +sh-program-offset+)) (+ offset 1)))))
      ((and (>= id (+ +r-vs+ +sh-program-word+)) (< id (+ +r-vs+ +sh-program-word+ 8)))
       ;; the vertex units hold 512 words [SCARLETNX]
       (let ((offset (pg-reg g (+ +r-vs+ +sh-program-offset+))))
         (setf (pg-vs-version g) (wrap 32 (+ (pg-vs-version g) 1)))
         (when (< offset 512)
           (setf (aref (pica-code (pg-vs g)) offset) value)
           (when share (setf (aref (pica-code (pg-gs g)) offset) value))
           (setf (pg-reg g (+ +r-vs+ +sh-program-offset+)) (+ offset 1)))))
      ((and (>= id (+ +r-gs+ +sh-opdesc-word+)) (< id (+ +r-gs+ +sh-opdesc-word+ 8)))
       (let ((offset (pg-reg g (+ +r-gs+ +sh-opdesc-offset+))))
         (when (< offset +pica-opdescs+)
           (setf (aref (pica-opdesc (pg-gs g)) offset) value))
         (setf (pg-reg g (+ +r-gs+ +sh-opdesc-offset+)) (wrap 32 (+ offset 1)))))
      ((and (>= id (+ +r-vs+ +sh-opdesc-word+)) (< id (+ +r-vs+ +sh-opdesc-word+ 8)))
       (let ((offset (pg-reg g (+ +r-vs+ +sh-opdesc-offset+))))
         (setf (pg-vs-version g) (wrap 32 (+ (pg-vs-version g) 1)))
         (when (< offset +pica-opdescs+)
           (setf (aref (pica-opdesc (pg-vs g)) offset) value)
           (when share (setf (aref (pica-opdesc (pg-gs g)) offset) value)))
         (setf (pg-reg g (+ +r-vs+ +sh-opdesc-offset+)) (wrap 32 (+ offset 1)))))))
  nil)

(defun pica-lut-write (g id value)
  "a word of a table: the lighting (its index advances in LIGHTING_LUT_CONFIG), fog or procedural texture's"
  (declare (type pica-gpu g) (type u32 id value))
  (cond
    ((and (>= id +r-lighting-lut-data+) (< id (+ +r-lighting-lut-data+ 8)))
     (let* ((config (pg-reg g +r-lighting-lut-config+)) (index (ldb (byte 8 0) config)) (table (ldb (byte 5 8) config)))
       (when (< table 24) (setf (aref (pg-lut-light g) (+ (* 256 table) index)) value))
       (setf (pg-reg g +r-lighting-lut-config+) (logior (logand config (lognot #xFF)) (ldb (byte 8 0) (+ index 1))))
       (setf (pg-lut-writes g) (wrap 32 (+ (pg-lut-writes g) 1)))))
    ((and (>= id +r-fog-lut-data+) (< id (+ +r-fog-lut-data+ 8)))
     (let ((offset (pg-reg g +r-fog-lut-offset+)))
       (setf (aref (pg-lut-fog g) (ldb (byte 7 0) offset)) value
             (pg-reg g +r-fog-lut-offset+) (logior (logand offset (lognot #xFFFF)) (ldb (byte 16 0) (+ offset 1)))
             (pg-lut-writes g) (wrap 32 (+ (pg-lut-writes g) 1)))))
    ((and (>= id +r-proctex-lut-data+) (< id (+ +r-proctex-lut-data+ 8)))
     (let* ((config (pg-reg g +r-proctex-lut-config+)) (index (ldb (byte 8 0) config)))
       (case (ldb (byte 4 8) config)
         (0 (setf (aref (pg-lut-proctex g) (ldb (byte 7 0) index)) value))
         (2 (setf (aref (pg-lut-proctex g) (+ 128 (ldb (byte 7 0) index))) value))
         (3 (setf (aref (pg-lut-proctex g) (+ 256 (ldb (byte 7 0) index))) value))
         (4 (setf (aref (pg-lut-proctex g) (+ 384 index)) value))
         (5 (setf (aref (pg-lut-proctex g) (+ 640 index)) value))
         (otherwise nil))
       (setf (pg-reg g +r-proctex-lut-config+) (logior (logand config (lognot #xFF)) (ldb (byte 8 0) (+ index 1)))
             (pg-lut-writes g) (wrap 32 (+ (pg-lut-writes g) 1))))))
  nil)

;;; ---- jumps and interrupts -----------------------------------------------------------------------

(defun pica-jump (g channel)
  "CMDBUF_TRIGGER of CHANNEL: the list at its address and size replaces the one being run"
  (declare (type pica-gpu g) (type (unsigned-byte 1) channel))
  (let ((address (* 8 (ldb (byte 28 0) (pg-reg g (+ +r-cmdbuf-addr+ channel)))))
        (size (* 8 (ldb (byte 20 0) (pg-reg g (+ +r-cmdbuf-size+ channel))))))
    (if (> size +pica-list-limit+)
        (progn (pica-refuse g +gwhy-list+) (setf (pg-result g) +pica-unsupported+ (pg-stop g) 1))
        (setf (pg-list-addr g) (wrap 32 address) (pg-list-words g) (floor size 4) (pg-list-index g) 0
              (pg-jumped g) 1)))
  nil)

(defun pica-any-byte-match (a b)
  "1 when a byte of A equals the same byte of B"
  (declare (type u32 a b))
  (if (or (= (ldb (byte 8 0) a) (ldb (byte 8 0) b)) (= (ldb (byte 8 8) a) (ldb (byte 8 8) b))
          (= (ldb (byte 8 16) a) (ldb (byte 8 16) b)) (= (ldb (byte 8 24) a) (ldb (byte 8 24) b)))
      1 0))

;;; ---- one register write -------------------------------------------------------------------------

(defun pica-byte-mask (mask)
  "the bits the 4-bit byte enable MASK writes"
  (declare (type (unsigned-byte 4) mask))
  (logior (if (logbitp 0 mask) #xFF 0) (if (logbitp 1 mask) #xFF00 0)
          (if (logbitp 2 mask) #xFF0000 0) (if (logbitp 3 mask) #xFF000000 0)))

(defun pica-act (g id value)
  "what a write of VALUE (unmasked) to register ID does besides storing it"
  (declare (type pica-gpu g) (type u32 id value))
  (cond
    ((= id +r-irq-request+)
     (when (= (pica-any-byte-match (pg-reg g id) (pg-reg g +r-irq-compare+)) 1)
       (setf (pg-irq g) (logior (pg-irq g) (ash 1 5)))          ; P3D
       (when (/= (pg-reg g +r-irq-autostop+) 0) (setf (pg-stop g) 1))))
    ((= id +r-topology+)
     (setf (pg-asm-index g) 0 (pg-asm-strip-ready g) 0 (pg-asm-winding g) 0
           (pg-asm-topology g) (ldb (byte 2 8) (pg-reg g id))))
    ((= id +r-restart-primitive+)
     (setf (pg-asm-index g) 0 (pg-asm-strip-ready g) 0 (pg-asm-winding g) 0))
    ((= id +r-default-attr-index+)
     (setf (pg-imm-queued g) 0 (pg-imm-attr g) 0 (pg-imm-reset g) 1))
    ((and (>= id +r-default-attr-value+) (< id (+ +r-default-attr-value+ 3)))
     (pica-default-attr-word g value))
    ((or (= id +r-cmdbuf-trigger+) (= id (+ +r-cmdbuf-trigger+ 1)))
     (pica-jump g (- id +r-cmdbuf-trigger+)))
    ((or (= id +r-draw+) (= id +r-draw-indexed+))
     (pica-draw g (if (= id +r-draw-indexed+) 1 0)))
    ((= id (+ +r-gs+ +sh-bool+))
     (setf (pica-bools (pg-gs g)) (ldb (byte 16 0) (pg-reg g id))))
    ((= id (+ +r-vs+ +sh-bool+))
     (setf (pica-bools (pg-vs g)) (ldb (byte 16 0) (pg-reg g id)))
     (when (pica-shared-gs-p g) (setf (pica-bools (pg-gs g)) (ldb (byte 16 0) (pg-reg g id)))))
    ((= id (+ +r-vs+ +sh-output-mask+))
     (when (pica-shared-gs-p g)
       (let ((r (+ +r-gs+ +sh-output-mask+)))
         (setf (pg-reg g r) (logior (logand (pg-reg g r) #xFFFF0000) (ldb (byte 16 0) value))))))
    ((or (and (>= id +r-gs+) (< id (+ +r-gs+ #x30))) (and (>= id +r-vs+) (< id (+ +r-vs+ #x30))))
     (pica-unit-write g id value))
    (t (pica-lut-write g id value)))
  nil)

(defun pica-reg-write (g id value mask)
  "one register write as a command list makes it: MASK the header's byte enable"
  (declare (type pica-gpu g) (type u32 id value) (type (unsigned-byte 4) mask))
  (when (< id #x300)
    ;; the immediate vertices given are drawn with the state they were given in
    (when (and (= (pg-imm-given g) 1) (or (< id +r-default-attr-value+) (> id (+ +r-default-attr-value+ 2))))
      (pica-vertices-end g))
    (let ((m (pica-byte-mask mask)))
      (setf (pg-reg g id) (logior (logand (pg-reg g id) (lognot m)) (logand value m))))
    (pica-act g id value))
  nil)

;;; ---- a list's run -------------------------------------------------------------------------------

(defun pica-list-word (g)
  "the next word of the list"
  (declare (type pica-gpu g))
  (let ((w (pica-read32 (wrap 32 (+ (pg-list-addr g) (* 4 (pg-list-index g)))))))
    (setf (pg-list-index g) (+ (pg-list-index g) 1))
    w))

(defun pica-cmd-run (g address size)
  "run the command list of SIZE bytes at physical ADDRESS -> +pica-ok+ (its end, or an interrupt with
   autostop), +pica-unsupported+ or +pica-fault+"
  (declare (type pica-gpu g) (type u32 address size))
  (setf (pg-result g) +pica-ok+ (pg-stop g) 0 (pg-lists g) (wrap 32 (+ (pg-lists g) 1)))
  (when (> size +pica-list-limit+)
    (pica-refuse g +gwhy-list+)
    (return-from pica-cmd-run +pica-unsupported+))
  (setf (pg-list-addr g) address (pg-list-words g) (floor size 4) (pg-list-index g) 0)
  (loop
    (when (or (= (pg-stop g) 1) (>= (pg-list-index g) (pg-list-words g))) (return))
    (when (= (ldb (byte 1 0) (pg-list-index g)) 1)               ; commands are 8-byte aligned
      (setf (pg-list-index g) (+ (pg-list-index g) 1)))
    (when (>= (+ (pg-list-index g) 1) (pg-list-words g)) (return))
    (let* ((value (pica-list-word g)) (header (pica-list-word g))
           (id (ldb (byte 16 0) header)) (mask (ldb (byte 4 16) header))
           (count (ldb (byte 8 20) header)) (group (ldb (byte 1 31) header)))
      (setf (pg-jumped g) 0)
      (pica-reg-write g id value mask)
      (when (= (pg-jumped g) 0)
        (setq count (min count (- (pg-list-words g) (pg-list-index g))))
        (dotimes (i count)
          (when (and (= (pg-stop g) 0) (= (pg-jumped g) 0))
            (pica-reg-write g (+ id (if (= group 1) (+ i 1) 0)) (pica-list-word g) mask))))
      (when (/= (pg-result g) +pica-ok+)
        (setf (pg-stop-register g) id)
        (return))))
  (when (= (pg-imm-given g) 1) (pica-vertices-end g))
  (pg-result g))
