;;;; dos.lisp - FM Towns flat protected-mode GDT/IDT setup and Towns OS / Phar Lap HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sets up a standard flat 32-bit protected-mode environment matching Phar Lap 386|DOS-Extender
;;;; under Towns OS:
;;;; - GDT at 00000800h: 00h null, 08h flat 32-bit code (base 0, limit 4 GiB),
;;;;                     10h flat 32-bit data/stack (base 0, limit 4 GiB).
;;;; - IDT at 00001000h: 256 32-bit interrupt gates (selector 08h, offset FFFE0000h + 4*vec).
;;;;   When guest code runs INT 21h (DOS/Phar Lap) or INT 90h (TBIOS), IA-32 delivers through
;;;;   the real IDT to the trap page; the run loop dispatches DOS-HANDLE-INT and performs IRETD.

(in-package :sys.towns)

(defconstant +gdt-base+  #x00000800)
(defconstant +idt-base+  #x00001000)
(defconstant +heap-init+ #x00180000)
(defconstant +heap-top+  #x003C0000)

(declaim (type u32 *heap-ptr* *gdt-base* *idt-base*))
(defparameter *heap-ptr* +heap-init+)
(defparameter *gdt-base* +gdt-base+)
(defparameter *idt-base* +idt-base+)

(defun dos-reset ()
  (setq *heap-ptr* +heap-init+ *gdt-base* +gdt-base+ *idt-base* +idt-base+)
  nil)

(defun write-gdt-entry (idx base limit access flags)
  (declare (type u32 idx base limit) (type u8 access flags))
  (let ((a (+ +gdt-base+ (* idx 8)))
        (lo (logior (logand limit #xFFFF)
                    (ash (logand base #xFFFF) 16)))
        (hi (logior (logand (ash base -16) #xFF)
                    (ash access 8)
                    (ash (logand (ash limit -16) #xF) 16)
                    (ash (logand flags #xF) 20)
                    (ash (logand (ash base -24) #xFF) 24))))
    (declare (type u32 a lo hi))
    (phys-write a 4 lo)
    (phys-write (+ a 4) 4 hi))
  nil)

(defun write-idt-gate (vec sel offset type-attr)
  (declare (type u32 vec offset) (type u16 sel) (type u8 type-attr))
  (let ((a (+ +idt-base+ (* vec 8)))
        (lo (logior (logand offset #xFFFF) (ash sel 16)))
        (hi (logior (ash type-attr 8) (logand offset #xFFFF0000))))
    (declare (type u32 a lo hi))
    (phys-write a 4 lo)
    (phys-write (+ a 4) 4 hi))
  nil)

(defun dos-setup-pmode (cpu entry sp)
  "Initialise CPU in flat 32-bit protected mode with GDT/IDT and Towns OS trap gates."
  (declare (type i386 cpu) (type u32 entry sp))
  ;; GDT: 0=null, 1(08h)=flat 32-bit code (P=1 DPL=0 S=1 E=1 R=1; G=1 D=1),
  ;;      2(10h)=flat 32-bit data (P=1 DPL=0 S=1 W=1; G=1 B=1)
  (write-gdt-entry 0 0 0 0 0)
  (write-gdt-entry 1 0 #xFFFFF #x9A #xC)
  (write-gdt-entry 2 0 #xFFFFF #x92 #xC)
  ;; IDT: 256 32-bit interrupt gates (P=1, DPL=3, type=0xE -> 0xEE) pointing into trap page
  (dotimes (v 256)
    (write-idt-gate v #x0008 (+ +trap-base+ (* v 4)) #xEE))
  ;; Reset CPU registers and load flat 32-bit protected-mode segment caches
  (i386-reset cpu)
  (setf (i386-cr0 cpu) #x00000011            ; PE=1, ET=1, PG=0
        (i386-eflags cpu) #x00000202         ; reserved bit 1 + IF=1
        (i386-gdtb cpu) +gdt-base+
        (i386-gdtl cpu) 23
        (i386-idtb cpu) +idt-base+
        (i386-idtl cpu) 2047
        (i386-eip cpu) entry
        (i386-neip cpu) entry
        (i386-halted cpu) 0)
  ;; Segment order in isa.i386: ES=0 CS=1 SS=2 DS=3 FS=4 GS=5
  (dotimes (s 6)
    (setf (aref (i386-sel cpu) s) (if (= s 1) #x0008 #x0010)
          (aref (i386-sbase cpu) s) 0
          (aref (i386-slimit cpu) s) #xFFFFFFFF
          (aref (i386-sattr cpu) s) (if (= s 1) #xC09B #xC093)))
  ;; Zero GPRs and set ESP
  (dotimes (r 8) (setf (aref (i386-gprs cpu) r) 0))
  (setf (aref (i386-gprs cpu) 4) sp)
  nil)

(defun console-putc (ch)
  (declare (type u8 ch))
  (when (< *console-len* 4096)
    (setf (aref *console-buf* *console-len*) ch)
    (setq *console-len* (+ *console-len* 1)))
  nil)

(defun dos-iretd (cpu carry)
  "Pop EIP, CS and EFLAGS from stack (32-bit IRETD) and set/clear CF according to CARRY."
  (declare (type i386 cpu) (type u8 carry))
  (let* ((esp (aref (i386-gprs cpu) 4))
         (ret-eip (lin-read esp 4))
         (ret-eflags (lin-read (wrap 32 (+ esp 8)) 4))
         (new-eflags (if (= carry 0)
                         (logand ret-eflags #xFFFFFFFE)
                         (logior ret-eflags 1))))
    (declare (type u32 esp ret-eip ret-eflags new-eflags))
    (setf (aref (i386-gprs cpu) 4) (wrap 32 (+ esp 12))
          (i386-eip cpu) ret-eip
          (i386-neip cpu) ret-eip
          (i386-eflags cpu) (logior new-eflags 2)))
  nil)

;;; ---- declarative INT 21h / INT 90h HLE hooks (src/core/hook.lisp) -----------------------------
;;; Each Towns OS / Phar Lap (INT 21h) and TBIOS (INT 90h) service is declared with DEFTOWNS-INT
;;; in core's shared hook grammar (:abi :sysv-i386, :via :address at the IDT trap gate address,
;;; :selector ("EAX" (ash ah 8)) with :selector-mask #xFF00). DEFINE-TOWNS-INT-DISPATCH generates
;;; DOS-INT21 and DOS-INT90 from HOOK-SYSCALLS.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *towns-int-entries*
    `((:dos   ,(+ +trap-base+ (* #x21 4)) #x21)
      (:tbios ,(+ +trap-base+ (* #x90 4)) #x90))
    "(TABLE ENTRY VECTOR): each HLE interrupt table's IDT trap gate address and vector number")
  (defparameter *towns-int-outcomes* '(:go :error :exit)
    "outcomes of an HLE interrupt body: :go (CF=0), :error (CF=1), :exit (process terminated)")

  (defun towns-int-handler (table ah)
    (intern (format nil "HLE-~A-~2,'0X" (symbol-name table) ah) :sys.towns)))

(defmacro deftowns-int (table ah name &rest proto-and-body)
  "Declare Towns OS / TBIOS interrupt handler NAME for AH on TABLE (:dos = INT 21h, :tbios = INT 90h)
   in the shared hook grammar (src/core/hook.lisp) and define its body."
  (multiple-value-bind (plist body) (hook-split proto-and-body)
    (let* ((spec (or (assoc table *towns-int-entries*)
                     (error "deftowns-int ~A: unknown table ~S" name table)))
           (entry (second spec))
           (vec (third spec))
           (where (format nil "~A (INT ~2,'0Xh AH=~2,'0Xh)" name vec ah))
           (h (towns-int-handler table ah))
           (full (list* :abi :sysv-i386 :via :address :at entry
                        :selector (list "EAX" (ash ah 8)) :selector-mask #xFF00
                        :handler h :ret (or (getf plist :ret) :void) :args (getf plist :args)
                        :effects (or (getf plist :effects) :any)
                        :install (hook-check-install where plist '(:thunk) :thunk)
                        :outcomes (hook-check-outcomes where plist *towns-int-outcomes*)
                        (hook-clobbers-given plist))))
      (hook-check-proto where full)
      (hook-check-via where (list :via :address) '(:address) :address)
      (hook-check-at where full :sysv-i386 nil)
      (hook-declare name full)
      `(defun ,h (cpu)
         (declare (type i386 cpu) (ignorable cpu))
         (let ((eax (aref (i386-gprs cpu) 0))
               (ecx (aref (i386-gprs cpu) 1))
               (edx (aref (i386-gprs cpu) 2))
               (ebx (aref (i386-gprs cpu) 3)))
           (declare (type u32 eax ecx edx ebx) (ignorable eax ecx edx ebx))
           (macrolet ((int-error () '(return-from ,h 1))
                      (int-exit (code)
                        (list 'progn (list 'setq '*exit-code* code '*towns-stop* 2) '(return-from ,h 0))))
             ,@body))
         0))))

;;; ---- Towns OS / Phar Lap INT 21h services -----------------------------------------------------

(deftowns-int :dos #x02 "dos.putchar" :ret :u32
  ;; Write character in DL to console; return character in AL.
  (console-putc (logand edx #xFF))
  (setf (aref (i386-gprs cpu) 0) (logior (logand eax #xFFFFFF00) (logand edx #xFF))))

(deftowns-int :dos #x09 "dos.puts" :ret :void
  ;; Write '$'-terminated string at EDX.
  (let ((p edx))
    (declare (type u32 p))
    (dotimes (i 1024)
      (let ((c (lin-read p 1)))
        (declare (type u8 c))
        (when (or (= c #x24) (= c 0)) (return))
        (console-putc c)
        (setq p (wrap 32 (+ p 1)))))))

(deftowns-int :dos #x2C "dos.get_time" :ret :void :clobbers ("ECX" "EDX")
  ;; Get time (deterministic from frame count).
  (let* ((sec (mod (floor *frames* +frame-hz+) 60))
         (cs (floor (* (mod *frames* +frame-hz+) 100) +frame-hz+)))
    (declare (type u32 sec cs))
    (setf (aref (i386-gprs cpu) 1) 0
          (aref (i386-gprs cpu) 2) (logior (ash sec 8) (logand cs #xFF)))))

(deftowns-int :dos #x30 "dos.get_version" :ret :u32 :clobbers ("EAX" "EBX" "ECX")
  ;; Get DOS / Towns OS version (5.0, OEM "TO").
  (setf (aref (i386-gprs cpu) 0) #x00000005
        (aref (i386-gprs cpu) 3) #x0000544F
        (aref (i386-gprs cpu) 1) 0))

(deftowns-int :dos #x40 "dos.write" :ret :u32 :outcomes (:error)
  ;; Write ECX bytes from EDX to handle EBX (stdout=1 / stderr=2).
  (if (or (= ebx 1) (= ebx 2))
      (let ((n (min ecx 1024)))
        (declare (type u32 n))
        (dotimes (i n)
          (console-putc (lin-read (wrap 32 (+ edx i)) 1)))
        (setf (aref (i386-gprs cpu) 0) n))
      (progn
        (setf (aref (i386-gprs cpu) 0) 6)
        (int-error))))

(deftowns-int :dos #x48 "dos.alloc" :ret :u32 :clobbers ("EAX" "EBX") :outcomes (:error)
  ;; Allocate EBX paragraphs (16 bytes each) from extended heap.
  (let* ((bytes (wrap 32 (ash (max ebx 1) 4)))
         (aligned (logand (+ *heap-ptr* 15) #xFFFFFFF0)))
    (declare (type u32 bytes aligned))
    (if (<= (+ aligned bytes) +heap-top+)
        (progn
          (setq *heap-ptr* (+ aligned bytes))
          (setf (aref (i386-gprs cpu) 0) aligned))
        (progn
          (setf (aref (i386-gprs cpu) 0) 8
                (aref (i386-gprs cpu) 3) (ash (- +heap-top+ *heap-ptr*) -4))
          (int-error)))))

(deftowns-int :dos #x4C "dos.exit" :ret :void :outcomes (:exit)
  ;; Terminate process with return code AL.
  (int-exit (logand eax #xFF)))

;;; ---- FM Towns TBIOS INT 90h services ----------------------------------------------------------

(deftowns-int :tbios #x00 "tbios.query_screen" :ret :u32 :clobbers ("EAX" "EBX" "ECX" "EDX")
  ;; Query screen geometry and VRAM/Sprite RAM bases.
  (setf (aref (i386-gprs cpu) 0) *fb-w*
        (aref (i386-gprs cpu) 3) *fb-h*
        (aref (i386-gprs cpu) 1) +vram-base+
        (aref (i386-gprs cpu) 2) +sram-base+))

(deftowns-int :tbios #x01 "tbios.present" :ret :u32
  ;; Present frame / wait VBlank -> return frame count in EAX.
  (setq *frames* (+ *frames* 1) *vblanks* (+ *vblanks* 1))
  (towns-present-frame)
  (setf (aref (i386-gprs cpu) 0) (wrap 32 *vblanks*)))

(deftowns-int :tbios #x02 "tbios.read_pads" :ret :u32
  ;; Read joypads -> AL=pad1, AH=pad2.
  (setf (aref (i386-gprs cpu) 0) (logior *pad1* (ash *pad2* 8))))

;;; ---- Generated dispatch tables from HOOK-SYSCALLS ---------------------------------------------

(defmacro define-towns-int-dispatch ()
  "Generate DOS-INT21 and DOS-INT90 from the declared :sysv-i386 hooks (HOOK-SYSCALLS)."
  (let ((dos-entry (second (assoc :dos *towns-int-entries*)))
        (tbios-entry (second (assoc :tbios *towns-int-entries*))))
    `(progn
       (defun dos-int21 (cpu)
         "Handle Towns OS / Phar Lap DOS-Extender INT 21h service calls."
         (declare (type i386 cpu))
         (let* ((sel (logand (aref (i386-gprs cpu) 0) #xFF00))
                (cf (the u8
                         (case sel
                           ,@(loop for (v nil p) in (hook-syscalls :sysv-i386 dos-entry)
                                   collect `((,v) (,(getf p :handler) cpu)))
                           (t (setf (aref (i386-gprs cpu) 0) 1) 1)))))
           (declare (type u32 sel) (type u8 cf))
           (dos-iretd cpu cf))
         nil)
       (defun dos-int90 (cpu)
         "Handle FM Towns TBIOS INT 90h minimal HLE services."
         (declare (type i386 cpu))
         (let* ((sel (logand (aref (i386-gprs cpu) 0) #xFF00))
                (cf (the u8
                         (case sel
                           ,@(loop for (v nil p) in (hook-syscalls :sysv-i386 tbios-entry)
                                   collect `((,v) (,(getf p :handler) cpu)))
                           (t (setf (aref (i386-gprs cpu) 0) 0) 0)))))
           (declare (type u32 sel) (type u8 cf))
           (dos-iretd cpu cf))
         nil))))

(define-towns-int-dispatch)

(defun dos-handle-int (cpu vec)
  "Dispatch IDT trap gate for interrupt vector VEC."
  (declare (type i386 cpu) (type u32 vec))
  (setq *int-calls* (+ *int-calls* 1))
  (cond
    ((= vec #x21) (dos-int21 cpu))
    ((= vec #x90) (dos-int90 cpu))
    (t (dos-iretd cpu 0)))
  nil)
