;;;; irom_boot.lisp - T210 iROM mapping, PIROM_DISABLE gating, OSC_CTRL/FUSE coldboot state, and BPMP iROM execution.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-irom-boot
  (:use :cl :core :lib :isa.a32 :sys.nx :sys.nx.soc :sys.nx.bpmp))
(in-package :test-nx-irom-boot)

(defconstant +all+ #xFFFFFFFF)
(defconstant +sb-csr+ #x6000C200)
(defconstant +car-osc-ctrl+ #x60006050)
(defconstant +evp+ #x6000F000)
(defconstant +fuse+ #x7000F800)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun stage-str (s)
  (let* ((n (length s))
         (p (stage-alloc (+ n 1))))
    (dotimes (i n)
      (mem-write 8 (+ p i) (char-code (char s i))))
    (mem-write 8 (+ p n) 0)
    p))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun load-synth-irom ()
  ;; Synthetic ARM7TDMI coldboot program at 0010_0000h (and aliased at 0000_0000h):
  ;;   00h: MOV R0, #0x40000000      (E3A00101)
  ;;   04h: ORR R0, R0, #0x00010000  (E3800801) -> R0 = 0x40010000 (IRAM)
  ;;   08h: MOV R1, #0x5A            (E3A0105A)
  ;;   0Ch: STR R1, [R0]             (E5801000)
  ;;   10h: MOV R2, #0x2A            (E3A0202A)
  ;;   14h: ADD R1, R1, R2           (E0811002) -> R1 = 0x84
  ;;   18h: STR R1, [R0, #4]         (E5801004)
  ;;   1Ch: B .                      (EAFFFFFE)
  (stage-reset)
  (let ((buf (stage-alloc 64)))
    (mem-write 32 (+ buf #x00) #xE3A00101 :le)
    (mem-write 32 (+ buf #x04) #xE3800801 :le)
    (mem-write 32 (+ buf #x08) #xE3A0105A :le)
    (mem-write 32 (+ buf #x0C) #xE5801000 :le)
    (mem-write 32 (+ buf #x10) #xE3A0202A :le)
    (mem-write 32 (+ buf #x14) #xE0811002 :le)
    (mem-write 32 (+ buf #x18) #xE5801004 :le)
    (mem-write 32 (+ buf #x1C) #xEAFFFFFE :le)
    (soc-load-irom buf 32)))

(defun run-irom-boot-tests ()
  (soc-reset)
  ;; CAR OSC_CTRL reset value is 0x50000000 (5 << 28, 38.4 MHz Switch T210 crystal)
  (check "CAR OSC_CTRL reset value is 0x50000000"
         (r32 +car-osc-ctrl+)
         #x50000000)
  ;; PP_STRAPPING_OPT_A default is 0 and read-only
  (w32 #x70000008 #x12345678)
  (check "PP_STRAPPING_OPT_A default 0 and RO"
         (r32 #x70000008)
         0)
  ;; Load synthetic iROM
  (check "soc-load-irom returns 1" (load-synth-irom) 1)
  (check "iROM loaded flag set" *soc-irom-loaded* 1)
  ;; EVP CPU and COP vectors initialize to T210 hardware iROM defaults 0010_0000h..0010_001Ch
  (check "EVP CPU/COP reset vectors default to 0010_0000h..0010_001Ch"
         (list (r32 (+ +evp+ #x100))
               (r32 (+ +evp+ #x11C))
               (r32 (+ +evp+ #x200))
               (r32 (+ +evp+ #x20C))
               (r32 (+ +evp+ #x210))
               (r32 (+ +evp+ #x21C)))
         (list #x00100000 #x0010001C #x00100000 #x0010000C #x00100010 #x0010001C))
  ;; Readback at 0010_0000h and ARM vector alias at 0000_0000h
  (check "iROM 32-bit readback and 0000_0000h vector alias"
         (list (r32 +irom+)
               (r32 (+ +irom+ #x1C))
               (r32 #x00000000)
               (r32 #x0000001C)
               (soc-read (+ +irom+ 0) 2)
               (soc-read (+ +irom+ 2) 1))
         (list #xE3A00101 #xEAFFFFFE #xE3A00101 #xEAFFFFFE #x0101 #xA0))
  ;; Writes to iROM and vector alias are ignored (read-only)
  (w32 +irom+ #xDEADBEEF)
  (w32 #x00000000 #xCAFEBABE)
  (check "iROM and vector alias are read-only"
         (list (r32 +irom+) (r32 #x00000000) *soc-unmapped*)
         (list #xE3A00101 #xE3A00101 0))
  ;; BPMP starts at 0010_0000h via nx-cpu-direct-reset when iROM is loaded
  (nx-cpu-direct-reset)
  (check "nx-cpu-direct-reset starts BPMP at iROM 0010_0000h"
         (arm-pc *bpmp*)
         +irom+)
  ;; Execute 7 instructions from iROM writing into IRAM at 4001_0000h
  (bpmp-run-frame 7)
  (check "BPMP executes iROM code into IRAM"
         (list (aref (arm-r *bpmp*) 0)
               (aref (arm-r *bpmp*) 1)
               (aref (arm-r *bpmp*) 2)
               (r32 #x40010000)
               (r32 #x40010004)
               (arm-pc *bpmp*))
         (list #x40010000 #x84 #x2A #x5A #x84 (+ +irom+ #x1C)))
  ;; Prefetch abort (EVP kind 3) dispatches via EVP_COP_PREFETCH_ABORT_VECTOR (default 0010_000Ch)
  (setq *bpmp-stop* 0)
  (setf (arm-pc *bpmp*) (+ +irom+ #x20)
        (arm-exc *bpmp*) +exc-breakpoint+)
  (sys.nx.bpmp::bpmp-handle-exception *bpmp*)
  (check "BPMP prefetch abort dispatches via EVP kind 3 default 0010_000Ch"
         (list *bpmp-stop* (arm-mode *bpmp*) (aref (arm-r *bpmp*) 14) (arm-pc *bpmp*) (arm-exc *bpmp*))
         (list 0 +mode-abt+ (+ +irom+ #x24) #x0010000C 0))
  ;; Data/alignment abort (EVP kind 4) dispatches via custom EVP_COP_DATA_ABORT_VECTOR
  (w32 (+ +evp+ #x210) #x40010200)
  (setf (arm-pc *bpmp*) (+ +irom+ #x40)
        (arm-exc *bpmp*) +exc-alignment+)
  (sys.nx.bpmp::bpmp-handle-exception *bpmp*)
  (check "BPMP data abort dispatches via EVP kind 4 custom vector"
         (list *bpmp-stop* (arm-mode *bpmp*) (aref (arm-r *bpmp*) 14) (arm-pc *bpmp*) (arm-exc *bpmp*))
         (list 0 +mode-abt+ (+ +irom+ #x48) #x40010200 0))
  ;; Zero EVP vectors with iROM loaded fall back to hardware low vectors 0000_000Ch / 0000_0010h
  (w32 (+ +evp+ #x20C) 0)
  (w32 (+ +evp+ #x210) 0)
  (setf (arm-pc *bpmp*) (+ +irom+ #x60)
        (arm-exc *bpmp*) +exc-breakpoint+)
  (sys.nx.bpmp::bpmp-handle-exception *bpmp*)
  (let ((pabt-pc (arm-pc *bpmp*)))
    (setf (arm-pc *bpmp*) (+ +irom+ #x80)
          (arm-exc *bpmp*) +exc-alignment+)
    (sys.nx.bpmp::bpmp-handle-exception *bpmp*)
    (check "BPMP zero EVP vectors fall back to low vectors 0Ch/10h when iROM loaded"
           (list *bpmp-stop* pabt-pc (arm-pc *bpmp*))
           (list 0 #x0000000C #x00000010)))
  ;; SB_CSR.PIROM_DISABLE (bit 4) gates both 0010_0000h and 0000_0000h to 0
  (w32 +sb-csr+ #x10)
  (check "SB_CSR.PIROM_DISABLE gates iROM and vector alias to 0"
         (list (r32 +irom+) (r32 #x00000000) (soc-irom-disabled-p))
         (list 0 0 t))
  ;; FUSE coldboot helpers: soc-load-fuse-word + PRIVATEKEYDISABLE masking
  (soc-reset)
  (soc-load-fuse-word #x100 1)           ; PRODUCTION_MODE
  (soc-load-fuse-word #x1A0 1)           ; SECURITY_MODE
  (soc-load-fuse-word #x164 #x11223344)  ; PUBLIC_KEY0
  (soc-load-fuse-word #x180 #xAABBCCDD)  ; PUBLIC_KEY7
  (soc-load-fuse-word #x1A4 #x01020304)  ; PRIVATE_KEY0 (SBK word 0)
  (soc-load-fuse-word #x1B0 #x0D0E0F10)  ; PRIVATE_KEY3 (SBK word 3)
  (soc-load-fuse-word #x1B4 #x11121314)  ; PRIVATE_KEY4 (Device Key)
  (check "FUSE coldboot readback before PRIVATEKEYDISABLE"
         (list (r32 (+ +fuse+ #x100))
               (r32 (+ +fuse+ #x1A0))
               (r32 (+ +fuse+ #x164))
               (r32 (+ +fuse+ #x180))
               (r32 (+ +fuse+ #x1A4))
               (r32 (+ +fuse+ #x1B0))
               (r32 (+ +fuse+ #x1B4)))
         (list 1 1 #x11223344 #xAABBCCDD #x01020304 #x0D0E0F10 #x11121314))
  ;; Existing PRIVATEKEYDISABLE (bit 0) masks FUSE_PRIVATE_KEY0..4 to 0xFFFFFFFF
  (w32 (+ +fuse+ #x028) 1)
  (check "FUSE_PRIVATEKEYDISABLE masks private key readback"
         (list (r32 (+ +fuse+ #x1A4)) (r32 (+ +fuse+ #x1B0)) (r32 (+ +fuse+ #x1B4)))
         (list #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF))
  ;; nx-boot-direct loads --fuse alongside payload
  (stage-reset)
  (let* ((p-name "nx-direct-payload.bin")
         (f-name "nx-direct-fuses.txt")
         (p-path (stage-str p-name))
         (f-path (stage-str f-name))
         (p-buf (stage-alloc 4))
         (f-text (format nil "production_mode = 00000001~%private_key4 = 55667788~%"))
         (f-buf (stage-str f-text))
         (hp (host-file-create p-path (length p-name)))
         (hf (host-file-create f-path (length f-name))))
    (mem-write 32 p-buf #xEAFFFFFE :le)
    (host-file-write hp 0 p-buf 4)
    (host-file-close hp)
    (host-file-write hf 0 f-buf (length f-text))
    (host-file-close hf)
    (let ((rc (nx-boot-direct p-path (length p-name) 0 0 0 0 0 0 f-path (length f-name))))
      (check "nx-boot-direct loads payload and --fuse"
             (list rc
                   (r32 #x40010000)
                   (r32 (+ +fuse+ #x100))
                   (r32 (+ +fuse+ #x1B4)))
             (list 0 #xEAFFFFFE 1 #x55667788)))
    (host-file-remove p-path (length p-name))
    (host-file-remove f-path (length f-name)))
  ;; soc-reset clears loaded iROM
  (soc-reset)
  (check "soc-reset clears *soc-irom-loaded*" *soc-irom-loaded* 0)
  (check "nx_irom_boot: zero unmapped accesses" *soc-unmapped* 0))

(run-irom-boot-tests)
(host-write-string "nx_irom_boot: all passed")
(host-newline)
