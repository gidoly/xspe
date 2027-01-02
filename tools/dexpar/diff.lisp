;;;; diff.lisp - whether two forms of src/os/android/java mean the same (JAVA-DIFFERENCE, JAVA-EXPANDED)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Only the numbers of the names the generator and the macros make (%new-3, break-1) may differ.

(in-package :os.android)

(defun java-made-name-p (x)
  "A name the tool makes and numbers, or a macro makes: %new-3 or %new, and the blocks and tags break-1, case-4."
  (and (symbolp x) x (not (keywordp x))
       (let ((s (symbol-name x)))
         (or (char= (char s 0) #\%)
             (some (lambda (p) (and (>= (length s) (length p)) (string= p (subseq s 0 (length p)))))
                   '("BREAK" "CONTINUE" "SWITCH-" "CASE-" "END-"))))))

(defun java-pair (a b env)
  "ENV with the binding A of the one side and B of the other; :differ unless both are the same or both are made."
  (cond ((and (java-made-name-p a) (java-made-name-p b)) (acons a b env))
        ((eq a b) env)
        (t :differ)))

(defun java-difference (a b &optional env)
  "NIL when A and B are the same form but for the numbers of the names the tool makes, else (A-part B-part). ENV has
the made names bound here, innermost first: a name must be bound by the same binding on both sides."
  (cond
    ((and (atom a) (atom b))
     (cond
       ((or (java-made-name-p a) (java-made-name-p b))
         (let ((x (assoc a env)) (y (rassoc b env)))
           (if (or (and x (eq x y)) (and (null x) (null y) (eq a b))) nil (list a b))))
       ((equal a b) nil)
       (t (list a b))))
    ((or (atom a) (atom b)) (list a b))
    ((not (and (symbolp (car a)) (eq (car a) (car b)))) (java-rest-difference a b env))
    ((and (member (car a) '(let let* dex-try-with)) (= (length (cadr a)) (length (cadr b))))
     (let ((inner env))
       (or (some (lambda (x y)
                   (prog1 (java-difference (cdr x) (cdr y) (if (eq (car a) 'let) env inner))
                     (unless (eq inner :differ) (setq inner (java-pair (car x) (car y) inner)))))
                 (cadr a) (cadr b))
           (if (eq inner :differ) (list (cadr a) (cadr b)) (java-rest-difference (cddr a) (cddr b) inner)))))
    ((eq (car a) 'block)
     (let ((inner (java-pair (cadr a) (cadr b) env)))
       (if (eq inner :differ) (list a b) (java-rest-difference (cddr a) (cddr b) inner))))
    ((and (eq (car a) 'tagbody) (= (length a) (length b)))
     (let ((inner env))
       (mapc (lambda (x y) (when (and (atom x) (atom y) (not (eq inner :differ))) (setq inner (java-pair x y inner))))
             (cdr a) (cdr b))
       (if (eq inner :differ) (list a b) (java-rest-difference (cdr a) (cdr b) inner))))
    (t (java-rest-difference (cdr a) (cdr b) env))))

(defun java-rest-difference (a b env)
  "JAVA-DIFFERENCE of two lists of forms, element by element."
  (loop
    (when (or (atom a) (atom b)) (return (if (or a b) (list a b) nil)))
    (let ((d (java-difference (car a) (car b) env)))
      (when d (return d)))
    (setq a (cdr a) b (cdr b))))

(defun java-expanded (form)
  "The long forms of the JAVA-CLASS FORM, each body's JAVA-BODY expanded."
  (mapcar (lambda (f)
            (let ((end (car (last f))))
              (if (and (consp end) (eq (car end) 'java-body)) (append (butlast f) (list (macroexpand-1 end))) f)))
          (cdr (macroexpand-1 form))))
