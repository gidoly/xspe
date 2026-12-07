;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM89's encodings: every encoding parses at 128 bits, has a unique name,
;; fixes bits 0-11, and includes Ada's QMMA (0x27A).
(in-package :isa.sm89)

(let ((names (mapcar #'first (sm89-encodings))) (fails 0))
  (dolist (e (sm89-encodings))
    (let ((mask (parse-encoding (second e) 128)))
      (unless (= (ldb (byte 12 0) mask) #xFFF)
        (format t "~A does not fix bits 0-11~%" (first e))
        (incf fails))))
  (format t "~D encodings, ~D names~%" (length (sm89-encodings)) (length (remove-duplicates names)))
  (format t "iadd3-rr: ~A~%" (sm89-encoding 'iadd3-rr))
  (format t "qmma: ~A~%" (sm89-encoding 'qmma))
  (format t "~:[FAIL~;PASS~]~%" (and (= fails 0) (= (length names) (length (remove-duplicates names))))))

;; warp step: undecoded opcode (#x000) raises :illegal in first active lane; @!PT skips all lanes;
;; QMMA decodes and raises :not-described (+exc-refused+ = 2)
(let ((w (make-sm89-warp)))
  (with-isa (sm89)
    (set-mem 128 #x4000 (logior #x000 (ash 7 12)))
    (set-mem 128 #x4010 (logior #x000 (ash 7 12) (ash 1 15)))
    (set-mem 128 #x4020 (sm89-assemble 'qmma :rd 1 :ra 2 :rb 3 :rc 4)))
  (setf (sm89-warp-pc w) #x4000 (sm89-warp-mask w) 6)
  (sm89-warp-step w)
  (format t "illegal: exc ~D pc ~X lane1 exc ~D lane2 exc ~D~%"
          (sm89-warp-exc w) (sm89-warp-pc w)
          (sm89-exc (aref (sm89-warp-lanes w) 1))
          (sm89-exc (aref (sm89-warp-lanes w) 2)))
  (setf (sm89-warp-exc w) 0 (sm89-warp-pc w) #x4010)
  (sm89-warp-step w)
  (format t "@!PT: exc ~D pc ~X~%" (sm89-warp-exc w) (sm89-warp-pc w))
  (setf (sm89-warp-exc w) 0 (sm89-warp-pc w) #x4020)
  (sm89-warp-step w)
  (format t "qmma refused: exc ~D pc ~X~%" (sm89-warp-exc w) (sm89-warp-pc w)))
