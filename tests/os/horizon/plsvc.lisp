;; pl:u (src/os/horizon/service/pl.lisp) through sm, as Amberlith's pl case
;; and a game's text library ask it: the shared memory's handle and its map,
;; each font's load state, size and offset, its header and its first bytes,
;; the fonts in order of priority, and the built-in font commands. The fonts
;; are the reference's small stand-ins (HOST-PL-FONT-SIZE: 10 + the type's
;; bytes). Each "ok" line checks a value against the layout of ScarletNX's
;; pl.c at 9d371eb8^: each font behind 8 bytes, padded to words, type 2 the
;; same font as type 1.
(in-package :os.horizon.ipc)

(defconstant +shm-va+ #x20000000)      ; where the program maps the fonts' memory
(defconstant +pl-memory+ #x1100000)

(defun be32 (a) (logior (ash (wr8 a) 24) (ash (wr8 (+ a 1)) 16) (ash (wr8 (+ a 2)) 8) (wr8 (+ a 3))))

(boot)
(defparameter *pl* (open-service "pl:u"))

(format t "~%---- the shared memory~%")
(request 4 4 '())
(ask *pl* "GetSharedMemoryNativeHandle" 0)
(defparameter *shm* (or (first *handles*) 0))
(check "a handle" (/= *shm* 0) t)
(defparameter *slot* os.horizon.service::*pl-shm*)
(check "the kernel's large slot, of the console's size, read only"
       (list *slot* (aref os.horizon.kernel::*shm-size* *slot*) (aref os.horizon.kernel::*shm-perm* *slot*))
       (list 8 +pl-memory+ 1))
(defparameter *base* (os.horizon.kernel::shm-backing *slot*))

(format t "~%---- the fonts one by one~%")
(defparameter *offsets* nil)
(defparameter *sizes* nil)
(dotimes (type 7)
  (request 4 0 (list type))
  (ask *pl* (format nil "RequestLoad ~D" type) 0)
  (request 4 1 (list type))
  (ask *pl* (format nil "GetLoadState ~D" type) 1)
  (check "loaded" (reply32 0) 1)
  (request 4 2 (list type))
  (ask *pl* (format nil "GetSize ~D" type) 1)
  (push (reply32 0) *sizes*)
  (request 4 3 (list type))
  (ask *pl* (format nil "GetSharedMemoryAddressOffset ~D" type) 1)
  (push (reply32 0) *offsets*))
(setq *sizes* (reverse *sizes*) *offsets* (reverse *offsets*))
(check "the sizes: the stand-ins', type 2 type 1's, none past the six" *sizes* '(10 11 11 13 14 15 0))
(check "the offsets: each past its header, after the one before padded to words" *offsets* '(8 28 28 48 72 96 0))
(dotimes (type 6)
  (let ((at (+ *base* (nth type *offsets*))))
    (check (format nil "font ~D: the header's magic, its padded size, a TrueType file's first word" type)
           (list (wr32 (- at 8)) (logxor (be32 (- at 4)) #x49621806) (be32 at) (wr8 (+ at 4)))
           (list #x18029A7F (* 4 (ceiling (nth type *sizes*) 4)) #x00010000 (if (= type 2) 1 type)))))
(check "zeros to the next word" (list (wr8 (+ *base* 8 10)) (wr8 (+ *base* 8 11))) '(0 0))

(format t "~%---- in order of priority~%")
(defparameter *codes* (+ +buf+ #x100))
(defparameter *offs* (+ +buf+ #x200))
(defparameter *lens* (+ +buf+ #x300))
(defun in-order (cmd what n)
  (dotimes (i 6) (ww32 (+ *codes* (* 4 i)) #xFF) (ww32 (+ *offs* (* 4 i)) #xFF) (ww32 (+ *lens* (* 4 i)) #xFF))
  (request 4 cmd (words64 #x53552D6E65)                ; "en-US"
           :b (list (list *codes* 24) (list *offs* 24) (list *lens* (* 4 n))))
  (ask *pl* what 2)
  (list (logand (reply32 0) #xFF) (reply32 1)
        (loop for i below 6 collect (wr32 (+ *codes* (* 4 i))))
        (loop for i below 6 collect (wr32 (+ *offs* (* 4 i))))
        (loop for i below 6 collect (wr32 (+ *lens* (* 4 i))))))
(check "every type in order, with its offset and size"
       (in-order 5 "GetSharedFontInOrderOfPriority" 6)
       (list 1 6 '(0 1 2 3 4 5) (subseq *offsets* 0 6) (subseq *sizes* 0 6)))
(check "as many as the smallest buffer holds"
       (in-order 6 "GetSharedFontInOrderOfPriorityForSystem, a buffer of 4" 4)
       (list 1 4 '(0 1 2 3 #xFF #xFF) '(8 28 28 48 #xFF #xFF) '(10 11 11 13 #xFF #xFF)))
(check "pl-in-order with null buffer returns 0"
       (list (os.horizon.service::pl-in-order 0 24 *offs* 24 *lens* 24)
             (os.horizon.service::pl-in-order *codes* 24 0 24 *lens* 24)
             (os.horizon.service::pl-in-order *codes* 24 *offs* 24 0 24))
       '(0 0 0))

(format t "~%---- the built-in fonts~%")
(request 4 2000 '())
(ask *pl* "GetBuiltInFontSharedMemory" 1)
(check "the memory's size and a handle" (list (reply32 0) (/= (or (first *handles*) 0) 0)) (list +pl-memory+ t))
(request 4 2010 (list 3))
(ask *pl* "GetBuiltInFontData 3" 4)
(check "found: 1, 0, the offset, the size" (list (logand (reply32 0) #xFF) (reply32 1) (reply32 2) (reply32 3)) '(1 1 48 13))
(request 4 2010 (list 6))
(ask *pl* "GetBuiltInFontData 6" 4)
(check "a type past the six: not found" (logand (reply32 0) #xFF) 0)

(format t "~%---- the map~%")
(format t "MapSharedMemory: ~X~%" (map-shm *shm* +shm-va+ +pl-memory+ 1))
(check "the first font's header and bytes at the mapping" (list (wr32 +shm-va+) (be32 (+ +shm-va+ 8)))
       '(#x18029A7F #x00010000))

(format t "~%---- IPlatformServiceManagerForSystem built-in fonts~%")
(let* ((plsys-obj (obj-new (iface-of "nn::pl::detail::IPlatformServiceManagerForSystem") 0))
       (plsys (session-new plsys-obj)))
  (request 4 2000 '())
  (ask plsys "ForSystem GetBuiltInFontSharedMemory" 1)
  (check "ForSystem: the memory's size and a handle"
         (list (reply32 0) (/= (or (first *handles*) 0) 0)) (list +pl-memory+ t))
  (request 4 2010 (list 3))
  (ask plsys "ForSystem GetBuiltInFontData 3" 4)
  (check "ForSystem found 3: 1, 1, the offset, the size"
         (list (logand (reply32 0) #xFF) (reply32 1) (reply32 2) (reply32 3)) '(1 1 48 13))
  (request 4 2010 (list 2))
  (ask plsys "ForSystem GetBuiltInFontData 2" 4)
  (check "ForSystem found 2: matches type 1"
         (list (logand (reply32 0) #xFF) (reply32 1) (reply32 2) (reply32 3)) '(1 1 28 11))
  (request 4 2010 (list 6))
  (ask plsys "ForSystem GetBuiltInFontData 6" 4)
  (check "ForSystem past six: not found and zeroed"
         (list (logand (reply32 0) #xFF) (reply32 1) (reply32 2) (reply32 3)) '(0 0 0 0)))
(format t "requests with no body here: ~D, to undeclared commands: ~D~%" *ipc-todo* *ipc-unknown*)
