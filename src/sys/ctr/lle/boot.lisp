;;;; boot.lisp - Nintendo 3DS LLE reset, FIRM parser/loader, and file loading.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(defun lle-reset ()
  "Reset all LLE subsystems and CPUs."
  (lle-zero-range +dsp-code+ #x80000)
  (lle-zero-range +arm9-itcm+ #x8000)
  (lle-zero-range +arm9-dtcm+ #x4000)
  (lle-zero-range +dsp-data+ #x40000)
  (lle-zero-range +arm9-wram+ #x180000)
  (lle-zero-range +axi-wram+ #x80000)
  (lle-zero-range +fcram-phys+ #x10000)
  (setq *linear-base* +fcram-phys+)
  (cfg-reset)
  (irq-reset)
  (pxi-reset)
  (crypto-reset)
  (dsp-reset)
  (io-reset)
  (arm-reset *arm11-0*)
  (arm-reset *arm11-1*)
  (arm-reset *arm11-2*)
  (arm-reset *arm11-3*)
  (arm-reset *arm9*)
  (dotimes (i 32)
    (setf (aref (arm-cp15 *arm11-0*) i) 0
          (aref (arm-cp15 *arm11-1*) i) 0
          (aref (arm-cp15 *arm11-2*) i) 0
          (aref (arm-cp15 *arm11-3*) i) 0
          (aref (arm-cp15 *arm9*) i) 0))
  (setf (arm-halted *arm11-0*) 0
        (arm-halted *arm11-1*) 0
        (arm-halted *arm11-2*) 0
        (arm-halted *arm11-3*) 0
        (arm-halted *arm9*) 0
        (arm-fetching *arm11-0*) 0
        (arm-fetching *arm11-1*) 0
        (arm-fetching *arm11-2*) 0
        (arm-fetching *arm11-3*) 0
        (arm-fetching *arm9*) 0
        (arm-vbase *arm11-0*) 0
        (arm-vbase *arm11-1*) 0
        (arm-vbase *arm11-2*) 0
        (arm-vbase *arm11-3*) 0
        (arm-vbase *arm9*) 0
        (aref (arm-cp15 *arm11-0*) +cp15-mpidr+) 0
        (aref (arm-cp15 *arm11-1*) +cp15-mpidr+) 1
        (aref (arm-cp15 *arm11-2*) +cp15-mpidr+) 2
        (aref (arm-cp15 *arm11-3*) +cp15-mpidr+) 3
        ;; Default all 16 VMSA domains to Manager (11) until software writes DACR
        ;; (UNVERIFIED: hardware reset DACR is unpredictable/0; preserves MMU tests that omit DACR).
        (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #xFFFFFFFF
        (aref (arm-cp15 *arm11-1*) +cp15-dacr+) #xFFFFFFFF
        (aref (arm-cp15 *arm11-2*) +cp15-dacr+) #xFFFFFFFF
        (aref (arm-cp15 *arm11-3*) +cp15-dacr+) #xFFFFFFFF
        ;; ARM946E-S reset TCM defaults: ITCM [0, 128 MiB) and DTCM [#xFFF00000, 16 KiB)
        (aref (arm-cp15 *arm9*) +cp15-control+) #x00050000
        (aref (arm-cp15 *arm9*) +cp15-itcm+) #x00000024
        (aref (arm-cp15 *arm9*) +cp15-dtcm+) #xFFF0000A)
  (setq *bus-master* 0 *arm11-1-awake* 0 *arm11-2-awake* 0 *arm11-3-awake* 0 *lle-stop* 0 *lle-fault* 0 *lle-cpu-bus* 0
        *lle-insns* 0 *lle-arm9-insns* 0 *lle-dsp-insns* 0
        *cpu-insns* 0 *ticks* 0 *vblanks* 0
        *lle-ticks* 0 *lle-next-vblank* +frame-ticks+
        *lle-frames* 0 *lle-unmapped* 0
        *firm-arm11-entry* 0 *firm-arm9-entry* 0 *firm-ok* 0)
  nil)

(defmacro lle-set-hivecs (cpu)
  (if (a32-has :cp15)
      `(progn
         (setf (aref (arm-cp15 ,cpu) +cp15-control+)
               (logior (aref (arm-cp15 ,cpu) +cp15-control+) #x2000))
         (setf (arm-vbase ,cpu) #xFFFF0000))
      'nil))

(defun lle-coldboot-reset ()
  "Initialize ARM9/ARM11 reset vectors to #xFFFF0000 (SVC mode, IRQ+FIQ masked, CP15 HIVECS) and wake Core 1."
  (setf (arm-pc *arm11-0*) #xFFFF0000
        (arm-cpsr *arm11-0*) #xD3
        (arm-halted *arm11-0*) 0
        (arm-pc *arm11-1*) #xFFFF0000
        (arm-cpsr *arm11-1*) #xD3
        (arm-halted *arm11-1*) 0
        (arm-pc *arm11-2*) #xFFFF0000
        (arm-cpsr *arm11-2*) #xD3
        (arm-halted *arm11-2*) 0
        (arm-pc *arm11-3*) #xFFFF0000
        (arm-cpsr *arm11-3*) #xD3
        (arm-halted *arm11-3*) 0
        (arm-pc *arm9*) #xFFFF0000
        (arm-cpsr *arm9*) #xD3
        (arm-halted *arm9*) 0
        (aref (arm-cp15 *arm11-0*) +cp15-mpidr+) 0
        (aref (arm-cp15 *arm11-1*) +cp15-mpidr+) 1
        (aref (arm-cp15 *arm11-2*) +cp15-mpidr+) 2
        (aref (arm-cp15 *arm11-3*) +cp15-mpidr+) 3)
  (lle-set-hivecs *arm11-0*)
  (lle-set-hivecs *arm11-1*)
  (lle-set-hivecs *arm11-2*)
  (lle-set-hivecs *arm11-3*)
  (lle-set-hivecs *arm9*)
  (when (and (< *tmio-sd-fh* 0) (= *tmio-sd-size* 0))
    (tmio-sd-set-absent-quiet))
  (setq *bus-master* 0 *arm11-1-awake* 1 *arm11-2-awake* 0 *arm11-3-awake* 0)
  nil)

(defun lle-parse-firm (ea size)
  "Validate FIRM header at EA of SIZE bytes; -> 1 on valid header, else 0."
  (declare (type u32 ea size))
  (if (or (< size #x200) (/= (mem-read 32 ea :le) #x4D524946))
      (progn
        (setq *firm-arm11-entry* 0 *firm-arm9-entry* 0 *firm-ok* 0)
        0)
      (progn
        (setq *firm-arm11-entry* (mem-read 32 (+ ea #x08) :le)
              *firm-arm9-entry*  (mem-read 32 (+ ea #x0C) :le)
              *firm-ok* 1)
        1)))

(declaim (type (simple-array u32 (8)) *firm-sha-h*))
(defparameter *firm-sha-h* (make-array 8 :element-type 'u32 :initial-element 0))

(defun lle-verify-firm-hashes (ea size)
  "Verify FIRM magic, section bounds, and SHA-256 digests of all non-empty FIRM sections at flat EA; -> 1 or 0."
  (declare (type u32 ea size))
  (when (or (< size #x200) (/= (mem-read 32 ea :le) #x4D524946))
    (return-from lle-verify-firm-hashes 0))
  (let ((buf (+ +crypto-buf+ #x300)))
    (declare (type u32 buf))
    (dotimes (s 4)
      (let* ((hdr (+ ea #x40 (* s #x30)))
             (off (mem-read 32 hdr :le))
             (sz  (mem-read 32 (+ hdr #x08) :le)))
        (declare (type u32 hdr off sz))
        (when (> sz 0)
          (when (or (< off #x200) (> off size) (> sz (- size off)))
            (return-from lle-verify-firm-hashes 0))
          (sha256-init *firm-sha-h*)
          (let ((pos 0)
                (src (+ ea off)))
            (declare (type u32 pos src))
            (loop while (>= (- sz pos) 64) do
              (dotimes (i 64)
                (mem-write 8 (+ buf i) (mem-read 8 (+ src pos i))))
              (sha256-block *firm-sha-h* buf)
              (setq pos (+ pos 64)))
            (let* ((rem (- sz pos))
                   (sz64 sz)
                   (bits (* sz64 8))
                   (hi (wrap 32 (ash bits -32)))
                   (lo (wrap 32 bits)))
              (declare (type u32 rem hi lo) (type u64 sz64 bits))
              (dotimes (i rem)
                (mem-write 8 (+ buf i) (mem-read 8 (+ src pos i))))
              (mem-write 8 (+ buf rem) #x80)
              (let ((p (+ rem 1)))
                (declare (type u32 p))
                (when (> p 56)
                  (loop while (< p 64) do
                    (mem-write 8 (+ buf p) 0)
                    (setq p (+ p 1)))
                  (sha256-block *firm-sha-h* buf)
                  (setq p 0))
                (loop while (< p 56) do
                  (mem-write 8 (+ buf p) 0)
                  (setq p (+ p 1)))
                (mem-write 32 (+ buf 56) hi :be)
                (mem-write 32 (+ buf 60) lo :be)
                (sha256-block *firm-sha-h* buf))))
          (dotimes (wi 8)
            (when (/= (aref *firm-sha-h* wi)
                      (mem-read 32 (+ hdr #x10 (* wi 4)) :be))
              (return-from lle-verify-firm-hashes 0)))))))
  1)

(defun lle-load-firm-mem (ea size)
  "Parse and load FIRM sections from flat EA into ARM11/ARM9 physical memory; -> 1 or 0."
  (declare (type u32 ea size))
  (if (= (lle-parse-firm ea size) 0)
      0
      (progn
        ;; Validate all 4 section bounds before mutating memory or CPU entry PCs.
        (dotimes (s 4)
          (let* ((hdr (+ ea #x40 (* s #x30)))
                 (off (mem-read 32 hdr :le))
                 (sz (mem-read 32 (+ hdr #x08) :le)))
            (declare (type u32 hdr off sz))
            (when (and (> sz 0)
                       (or (< off #x200) (> off size) (> sz (- size off))))
              (setq *firm-arm11-entry* 0 *firm-arm9-entry* 0 *firm-ok* 0)
              (return-from lle-load-firm-mem 0))))
        (dotimes (s 4)
          (let* ((hdr (+ ea #x40 (* s #x30)))
                 (off (mem-read 32 hdr :le))
                 (addr (mem-read 32 (+ hdr #x04) :le))
                 (sz (mem-read 32 (+ hdr #x08) :le))
                 (cm (mem-read 32 (+ hdr #x0C) :le))
                 (arm9-p (if (= cm 1) 1 0)))
            (declare (type u32 hdr off addr sz cm) (type u8 arm9-p))
            (when (> sz 0)
              (dotimes (j sz)
                (lle-phys-write8 arm9-p (wrap 32 (+ addr j)) (mem-read 8 (+ ea off j)))))))
        (setf (arm-pc *arm11-0*) *firm-arm11-entry*
              (arm-cpsr *arm11-0*) #xD3
              (arm-halted *arm11-0*) 0
              (arm-pc *arm9*) *firm-arm9-entry*
              (arm-cpsr *arm9*) #xD3
              (arm-halted *arm9*) 0)
        (setq *cfg9-bootenv* 1 *bus-master* 0)
        1)))

(defun lle-verify-and-load-firm-mem (ea size)
  "Verify FIRM magic, section bounds, and SHA-256 digests before loading into ARM11/ARM9 memory; -> 1 or 0."
  (declare (type u32 ea size))
  (if (= (lle-verify-firm-hashes ea size) 0)
      0
      (lle-load-firm-mem ea size)))

(defun lle-load-file (path len dst max-bytes)
  "Load binary file PATH (length LEN) into flat DST up to MAX-BYTES; -> bytes read or < 0."
  (declare (type u32 path len dst max-bytes))
  (let ((fd (host-file-open path len)))
    (declare (type s32 fd))
    (if (< fd 0)
        -1
        (let* ((fsz (host-file-size fd))
               (to-read (if (<= fsz 0) 0 (if (< fsz max-bytes) fsz max-bytes)))
               (off 0))
          (declare (type s64 fsz to-read) (type u32 off))
          (loop while (< off to-read)
                do (let* ((rem (- to-read off))
                          (chunk (if (< rem #x4000) rem #x4000))
                          (rd (host-file-read fd off (+ dst off) chunk)))
                     (declare (type s64 rem chunk rd))
                     (when (<= rd 0) (return))
                     (setq off (+ off rd))))
          (host-file-close fd)
          to-read))))
