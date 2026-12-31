;; helpers for the RSX tests: a machine with its memory windows, command
;; buffers in guest memory, and printing the abstract state

(in-package :isa.rsx)

(setq *print-pretty* nil)

(defconstant +io-base+ #x10000000)      ; IO offset 0
(defconstant +control+ #x0FFFF000)      ; put, get, ref
(defconstant +labels+ #x0FF00000)       ; the label (semaphore) area

(defun new-rsx ()
  (let ((r (make-rsx)))
    (setf (rsx-io-base r) +io-base+ (rsx-io-size r) #x01000000
          (rsx-control r) +control+ (rsx-label-base r) +labels+)
    r))

(defun load-commands (origin words)
  "WORDS at IO offset ORIGIN; GET and PUT there"
  (let ((a origin))
    (dolist (w words)
      (mem-write 32 (+ +io-base+ a) w)
      (incf a 4)))
  (mem-write 32 (+ +control+ 4) origin)
  (mem-write 32 +control+ origin))

(defun set-put (offset) (mem-write 32 +control+ offset))

(defun status-name (s)
  (case s (0 "running") (1 "idle") (2 "spin") (3 "blocked") (4 "limit") (5 "error") (t s)))

(defun run (r &optional (limit 1000))
  (let ((n (rsx-run r limit)))
    (format t "ran ~D commands: ~A, get ~X put ~X~%" n (status-name (rsx-status r))
            (mem-read 32 (+ +control+ 4)) (mem-read 32 +control+))))

;; a deep copy of a state (COPY-GFX shares the arrays)
(defmacro define-snapshot ()
  `(defun snapshot (g)
     (let ((s (make-gfx)))
       ,@(mapcar (lambda (f)
                   (let ((acc (gfx-sym 'gfx (gff-slot f))))
                     (if (and (gff-index f) (not (gff-count f)))
                         `(replace (,acc s) (,acc g))
                         `(setf (,acc s) (,acc g)))))
                 *gfx-fields*)
       s)))
(define-snapshot)

;; the fields of a state that differ from a fresh one, as (group [i] field value)
(defun gfx-changes (g &optional (base (make-gfx)))
  (let ((out nil))
    (dolist (f *gfx-fields* (nreverse out))
      (unless (gff-cache f)
        (let* ((acc (gfx-sym 'gfx (gff-slot f)))
               (x (funcall acc g)) (y (funcall acc base)))
          (if (and (gff-index f) (not (gff-count f)))
              (dotimes (i (gff-index f))
                (unless (eql (aref x i) (aref y i))
                  (push (list (gff-group f) i (gff-name f) (aref x i)) out)))
              (unless (eql x y)
                (push (list (gff-group f) (gff-name f) x) out))))))))

(defun show-changes (title g &optional (base (make-gfx)))
  (format t "~A:~%" title)
  (dolist (c (gfx-changes g base))
    (let ((v (car (last c))))
      (format t "  ~(~{~A~^ ~}~) ~A~%" (butlast c) (if (integerp v) (format nil "#x~X" v) v)))))

(defun changed-fields (g base)
  "the (group field) pairs that differ, each once"
  (let ((out nil))
    (dolist (c (gfx-changes g base) (nreverse out))
      (pushnew (list (first c) (car (last (butlast c)))) out :test #'equal))))
