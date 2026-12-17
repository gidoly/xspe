;;;; sm53corp.lisp - the build's SM53 translator (src/sys/nx/gpuvk.lisp MXSPV) on a local ScarletNX shader corpus: counts only.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Local only (sm53spv_corpus, step 9f): the cache variable
;;;; XSPE_TEST_SM53_CORPUS names a folder of ScarletNX corpus files
;;;; (<key>_<stage>.snxs: [SCARLETNX] src/nx/gpu/shader/corpus.c). Its
;;;; programs come from games: nothing of them, no module, no word and no
;;;; hash, goes into git. corpus.cmake gives the files' paths (*CORPUS-FILES*)
;;;; and the folder for the modules (*CORPUS-OUT*). Each file's header (the
;;;; magic SNXS, the version, the size of its ShaderInfo, the stage, the
;;;; code's length) and its code are read; the ShaderInfo, whose layout is
;;;; one ScarletNX version's, is skipped. A vertex (stage 0) or pixel (4)
;;;; program is translated as one part: its header by MX-SPH-IFACE, its
;;;; code from byte 80. Prints the counts: translated, refused by the
;;;; header (by *MX-SPH-REFUSED*: its kind and word), refused by the
;;;; translator's reason and the instruction it stopped at (by its name in
;;;; the description, or - for none), other stages, files that
;;;; are not corpus files, and files whose first bundle (bytes 80 to 111)
;;;; is zeros (no SM53 code: an Ounce's SM86 program). Each module goes
;;;; to *CORPUS-OUT* for spirv-val.

(in-package :dev.gpu.nvgpu)

(defun corpus-bytes (path)
  (with-open-file (f path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length f) :element-type '(unsigned-byte 8))))
      (dotimes (i (length v) v) (setf (aref v i) (read-byte f))))))

(defun corpus-u32 (v at)
  (if (> (+ at 4) (length v)) 0
      (logior (aref v at) (ash (aref v (+ at 1)) 8) (ash (aref v (+ at 2)) 16) (ash (aref v (+ at 3)) 24))))

(defvar *corpus-why* (make-hash-table :test 'equal))      ; (reason instruction) -> count
(defvar *corpus-header* (make-hash-table :test 'eql))     ; *MX-SPH-REFUSED* -> count
(defvar *corpus-counts* (list :translated 0 :header 0 :other-stage 0 :not-corpus 0 :no-sm53-code 0))

(defun corpus-one (path n)
  (let* ((v (corpus-bytes path)) (x isa.nvsass::*mx-xl*))
    (unless (and (> (length v) 24) (= (corpus-u32 v 0) #x53584E53) (= (corpus-u32 v 4) 1))
      (incf (getf *corpus-counts* :not-corpus))
      (return-from corpus-one nil))
    (let* ((info (corpus-u32 v 8)) (st (corpus-u32 v 12)) (len (corpus-u32 v 16)) (base (+ 24 info))
           (stage (case st (0 (gfx-code shade-stage vertex)) (4 (gfx-code shade-stage fragment)) (t nil))))
      (unless stage (incf (getf *corpus-counts* :other-stage)) (return-from corpus-one nil))
      ;; an SM53 program's code starts after the 80 bytes of its header with a scheduling word and three
      ;; instructions; an SM86 program (an Ounce's: [SCARLETNX] docs/platforms/nx/ounce.md) has zeros there
      (when (loop for at from (+ base 80) below (+ base 112) by 4 always (= (corpus-u32 v at) 0))
        (incf (getf *corpus-counts* :no-sm53-code))
        (return-from corpus-one nil))
      (dotimes (i 20) (setf (aref dev.gpu.nvgpu::*mx-sph* i) (corpus-u32 v (+ base (* 4 i)))))
      (setf (isel::mxspv-stage x) stage (isel::mxspv-array-base x) (if (= st 0) 0 72))
      (when (= (mx-sph-iface dev.gpu.nvgpu::*mx-sph* stage (isel::mxspv-iface x) (isel::mxspv-in-map x) (isel::mxspv-in-scale x)
                             (isel::mxspv-out-word x) (isel::mxspv-out-reg x))
               0)
        (incf (getf *corpus-counts* :header))
        (incf (gethash *mx-sph-refused* *corpus-header* 0))
        (return-from corpus-one nil))
      (let ((words (min 4096 (floor (max 0 (- len 80)) 8))))
        (dotimes (i words)
          (setf (aref (isel::mxspv-code x) i)
                (logior (corpus-u32 v (+ base 80 (* 8 i))) (ash (corpus-u32 v (+ base 84 (* 8 i))) 32))))
        (setf (isel::mxspv-parts x) 1 (aref (isel::mxspv-part-entry x) 0) 0 (aref (isel::mxspv-part-end x) 0) words)
        (let ((m (isel::mxspv-translate-parts x 0)))
          (if (= m 0)
              (let ((op (isel::mxspv-fail-op x)))
                (incf (gethash (list (isel::mxspv-why x)
                                     (if (< op 0) "-" (string-downcase (insn-name (nth op (isa-insn-list 'sm53))))))
                               *corpus-why* 0)))
              (progn
                (incf (getf *corpus-counts* :translated))
                (with-open-file (f (format nil "~A/~D.spv" *corpus-out* n) :direction :output
                                   :element-type '(unsigned-byte 8) :if-exists :supersede)
                  (dotimes (i m)
                    (let ((w (aref (isel::mxspv-words x) i)))
                      (dotimes (b 4) (write-byte (ldb (byte 8 (* 8 b)) w) f))))))))))))

(let ((n 0))
  (dolist (path *corpus-files*) (corpus-one path n) (incf n))
  (format t "corpus: ~D files~%" n)
  (loop for (k c) on *corpus-counts* by #'cddr do (format t "  ~(~A~) ~D~%" k c))
  (let (l)
    (maphash (lambda (k c) (push (cons k c) l)) *corpus-header*)
    (dolist (e (sort l #'< :key #'car))
      (format t "  refused, the header's kind ~D at word 0x~3,'0X: ~D~%" (ash (car e) -12) (logand (car e) #xFFF) (cdr e))))
  (let (l)
    (maphash (lambda (k c) (push (cons k c) l)) *corpus-why*)
    (dolist (e (sort l #'> :key #'cdr))
      (format t "  refused, the translator's reason ~D at ~A: ~D~%" (first (car e)) (second (car e)) (cdr e)))))
