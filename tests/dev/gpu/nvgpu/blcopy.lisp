;; Block linear operands of the inline-to-memory upload (src/dev/gpu/nvgpu/upload.lisp) and of the copy engine
;; (dma.lisp) on hand-built pushbuffers. Each case (CASE-OF ADDR WORDS (SUB METHOD VALUE...)...) sends each group's
;; values to METHOD, METHOD + 1 and on (but LOAD_INLINE_DATA, #x6D, which takes them all), then prints WORDS words
;; at ADDR. The lines before "kit:" are those that bxref.c prints from ScarletNX's i2m_launch and
;; gpu_i2m_block_now (gpu.c) and dma_decode_launch (dma.c) with dma_ref.c's copy, for the same words
;; (maxwell_blcopy_scarletnx); the rest are this test's own.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +done+ #x8000)
(maxwell-reset)
;; GPU addresses below #x60000 have the pitch PTE kind, #x60000 to #x6FFFF a block linear kind (#xFE), the rest pitch
(gmmu-map 0 +guest+ #x60000 0)
(gmmu-map #x60000 (+ +guest+ #x60000) #x10000 #xFE)
(gmmu-map #x70000 (+ +guest+ #x70000) #x90000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defun gget (gva) (wmem-read 32 (gmmu-translate gva)))
(defvar *opb* +opb+)
(defvar *runs* 0)
(defvar *words* nil)
(defun w (&rest ws) (setq *words* (append *words* ws)))
(defun h (mode sub m n) (pb-header mode sub m n))
(defconstant +ch+ 25)
(defun run ()
  (setq *runs* (+ *runs* 1))
  (w (h 1 0 4 4) 0 +done+ *runs* (logior 2 (ash 1 24)))
  (let ((va *opb*) (n (length *words*)))
    (loop for x in *words* for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)) *words* nil)
    (maxwell-submit-begin +ch+ 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))

;;; the source: 16 KiB of bytes (i * 29 + 7) mod 256 at #x10000 (bxref.c writes the same)
(dotimes (k 4096)
  (let ((b (lambda (i) (logand (+ (* i 29) 7) 255))) (i (* 4 k)))
    (gput (+ #x10000 i) (logior (funcall b i) (ash (funcall b (+ i 1)) 8) (ash (funcall b (+ i 2)) 16)
                                (ash (funcall b (+ i 3)) 24)))))

;;; the inline-to-memory class on subchannel 2, the copy engine on 4, as NVN binds them
(w (h 1 2 0 1) #xA140 (h 1 4 0 1) #xB0B5)
(run)

(defvar *case* 0)
(defmacro case-of (addr n &rest sends)
  `(progn
     (dolist (s ',sends)
       (w (h (if (= (second s) #x6D) 3 1) (first s) (second s) (length (cddr s))))
       (dolist (v (cddr s)) (w v)))
     (run)
     (setq *case* (+ *case* 1))
     (format t "case ~D:" *case*)
     (dotimes (k ,n)
       (when (= (mod k 8) 0) (terpri))
       (format t " ~8,'0X" (gget (+ ,addr (* 4 k)))))
     (terpri)))

;;; the registers. Inline to memory (subchannel 2): LINE_LENGTH_IN #x60, LINE_COUNT #x61, OFFSET_OUT_UPPER #x62,
;;; OFFSET_OUT #x63, PITCH_OUT #x64, SET_DST_BLOCK_SIZE #x65, _WIDTH #x66 (bytes), _HEIGHT #x67, _DEPTH #x68, _LAYER
;;; #x69, _ORIGIN_BYTES_X #x6A, _ORIGIN_SAMPLES_Y #x6B, LAUNCH_DMA #x6C (bit 0: pitch), LOAD_INLINE_DATA #x6D. The
;;; copy engine (subchannel 4): OFFSET_IN_UPPER #x100, _LOWER #x101, OFFSET_OUT_UPPER #x102, _LOWER #x103, PITCH_IN
;;; #x104, PITCH_OUT #x105, LINE_LENGTH_IN #x106, LINE_COUNT #x107, the remap #x1C0 to #x1C2, SET_DST_BLOCK_SIZE
;;; #x1C3, _WIDTH #x1C4 (elements), _HEIGHT #x1C5, _DEPTH #x1C6, _LAYER #x1C7, _ORIGIN #x1C8 (x 15:0 in elements, y
;;; 31:16), SET_SRC_* #x1CA to #x1CF the same, LAUNCH_DMA #xC0 (bit 7 the source pitch, 8 the destination's, 9
;;; multi-line, 10 the remap)

;;; the cases {
;; 1: an upload of 6 lines of 40 bytes to a block linear surface 128 bytes by 32 rows, 2 slices, in blocks two GOBs
;; high, at #x80000: slice 1, from byte 20 of row 5
(case-of #x80000 2048 (2 #x60 40 6 0 #x80000 0 #x10 128 32 2 1 20 5) (2 #x6C 0)
         (2 #x6D #x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C #x13121110 #x17161514 #x1B1A1918 #x1F1E1D1C
            #x23222120 #x27262524 #x2B2A2928 #x2F2E2D2C #x33323130 #x37363534 #x3B3A3938 #x3F3E3D3C
            #x43424140 #x47464544 #x4B4A4948 #x4F4E4D4C #x53525150 #x57565554 #x5B5A5958 #x5F5E5D5C
            #x63626160 #x67666564 #x6B6A6968 #x6F6E6D6C #x73727170 #x77767574 #x7B7A7978 #x7F7E7D7C
            #x83828180 #x87868584 #x8B8A8988 #x8F8E8D8C #x93929190 #x97969594 #x9B9A9998 #x9F9E9D9C
            #xA3A2A1A0 #xA7A6A5A4 #xABAAA9A8 #xAFAEADAC #xB3B2B1B0 #xB7B6B5B4 #xBBBAB9B8 #xBFBEBDBC
            #xC3C2C1C0 #xC7C6C5C4 #xCBCAC9C8 #xCFCECDCC #xD3D2D1D0 #xD7D6D5D4 #xDBDAD9D8 #xDFDEDDDC
            #xE3E2E1E0 #xE7E6E5E4 #xEBEAE9E8 #xEFEEEDEC #xF3F2F1F0 #xF7F6F5F4))
;; 2: pitch to block linear, the remap with 4-byte elements (one component, source x): 5 lines of 10 elements, 64
;; bytes apart, to a surface 32 elements by 24 rows in blocks two GOBs high at #x90000, from element 3 of row 2
(case-of #x90000 1024 (4 #x1C2 #x00030000) (4 #x1C3 #x10 32 24 1 0 #x00020003)
         (4 #x100 0 #x10000 0 #x90000 64 0 10 5) (4 #xC0 #x680))
;; 3: block linear to pitch, one byte an element: case 2's surface taken as 6 rows high (its rows below 16 lie where
;; they lie at 24), from byte 12 of row 2, 6 lines of 40 bytes (rows 6 and 7 past its 6: zeros), to #xA0000, 64
;; bytes apart
(case-of #xA0000 96 (4 #x1CA #x10 128 6 1 0 #x0002000C)
         (4 #x100 0 #x90000 0 #xA0000 0 64 40 6) (4 #xC0 #x300))
;; 4: block linear to block linear, the remap with 2-byte components, 2 in and 3 out (source y, constant A, source x):
;; case 2's surface as 64 x 24 elements of 2 x 2 bytes from 1 3, to a 3D surface 48 x 16 x 4 (6-byte elements) in
;; blocks one GOB high and two slices deep at #xB0000, slice 3 (its slab of two at #xB2800), from 2 1; 8 lines of 12
;; elements
(case-of #xB2800 2560 (4 #x1C0 #x0000BEEF) (4 #x1C2 #x02110041) (4 #x1CA #x10 32 24 1 0 #x00030001)
         (4 #x1C3 #x100 48 16 4 3 #x00010002)
         (4 #x100 0 #x90000 0 #xB0000 0 0 12 8) (4 #xC0 #x600))
;; 5: one line of 256 bytes from pitch memory (#x10100) to block linear memory (#x60080, a block linear PTE kind,
;; row 2 of its GOB): the copy engine walks the GOB rows, 64 bytes each
(case-of #x60000 256 (4 #x100 0 #x10100 0 #x60080 0 0 256 1) (4 #xC0 #x180))
;; 6: the way back, from block linear memory to #xC0000: the same bytes, back to back
(case-of #xC0000 64 (4 #x100 0 #x60080 0 #xC0000 0 0 256 1) (4 #xC0 #x180))
;;; }

;;; past ScarletNX's lines: what only the kit has. Blocks 64 GOBs high: the upload and the copy refused (ScarletNX
;;; cuts them to 32), nothing written
(format t "kit:~%")
(case-of #xD0000 4 (2 #x60 4 1 0 #xD0000 0 #x60 64 8 1 0 0 0) (2 #x6C 0) (2 #x6D #x11111111))
(case-of #xD0000 4 (4 #x1C3 #x60) (4 #x100 0 #x10000 0 #xD0000 0 0 4 1) (4 #xC0 #x280))
;; 9: unaligned non-16-byte copy from pitch (#x10003, pitch 32) to block linear (#xE0000, ox=5, oy=0), 21x3
(case-of #xE0000 32 (4 #x1C3 #x10 32 16 1 0 #x00000005) (4 #x100 0 #x10003 0 #xE0000 32 0 21 3) (4 #xC0 #x280))
;; 10: overlapping backward copy (#x10FF8 -> #x10FF9, 24 bytes) crossing the #x11000 page boundary
(case-of #x10FF8 8 (4 #x100 0 #x10FF8 0 #x10FF9 0 0 24 1) (4 #xC0 #x180))
;; 11: multi-page pitch (#x10000, 512B/line) -> block-linear (#xD0000, 512x16, bh=1) crossing 4 KiB pages,
;;     then roundtrip back to pitch (#xE4000) and verify exact byte-for-byte recovery
(case-of #xD0000 16 (4 #x1C3 #x10 512 16 1 0 0) (4 #x100 0 #x10000 0 #xD0000 512 0 512 16) (4 #xC0 #x280))
(case-of #xE4000 32 (4 #x1CA #x10 512 16 1 0 0) (4 #x100 0 #xD0000 0 #xE4000 0 512 512 16) (4 #xC0 #x300))
;; 13: sparse/unmapped page boundary fallback: source crosses #xFF000 (mapped) -> #x100000 (unmapped)
(case-of #xE8000 16 (4 #x100 0 #xFFFE0 0 #xE8000 0 0 64 1) (4 #xC0 #x180))
;; 14: overlapping 16-byte copy within a single 16B aligned region (#x12000 -> #x12004, 16 bytes)
(case-of #x12000 8 (4 #x100 0 #x12000 0 #x12004 0 0 16 1) (4 #xC0 #x180))
(format t "copies ~D, refused ~D, unrun ~D~%" *mx-dma-copies* *mx-refused* *mx-unrun*)
