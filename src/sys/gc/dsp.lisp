;;;; dsp.lisp - the DSP's interface: the mailboxes, the control register, ARAM and its DMA, the audio DMA's registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/DSP.cpp and .h and
;;;; HW/DSPHLE/DSPHLE.cpp, UCodes/INIT.cpp. The registers at 0C005000h, 16
;;;; bits each:
;;;;
;;;;   00, 02 the CPU's mailbox to the DSP (bit 15 of 00: not read yet)
;;;;   04, 06 the DSP's mailbox to the CPU (bit 15 of 04: mail there); a
;;;;          read of 06 takes the mail
;;;;   0A     DSPCR: RES (0), PIINT (1), HALT (2), AIDINT (3) and its mask
;;;;          (4), ARINT (5) and its mask (6), DSPINT (7) and its mask (8),
;;;;          the ARAM DMA busy (9), DSPInitCode (10), DSPInit (11); an
;;;;          interrupt bit written 1 is cleared
;;;;   12, 16, 1A  ARAM's size, mode and refresh, kept as written; the mode's
;;;;          bit 0 reads 1, the ARAM ready (libogc's aram.c waits for it before
;;;;          its first DMA; no ARAM controller's start is described)
;;;;   20/22, 24/26, 28/2A  an ARAM DMA's main memory address, ARAM address
;;;;          and count (its bit 31 the direction, 1 from ARAM); the write
;;;;          of 2A starts it
;;;;   30/32, 36, 3A  the audio DMA's start, control and length (bit 15 its
;;;;          enable), blocks left
;;;;
;;;; There is no DSP: its instructions (src/isa/gcdsp) are not run yet, so
;;;; what the DSP's ROM and the IPL's init microcode do is described here
;;;; at the level of the mailboxes, as [DOLPHIN]'s DSP HLE does: a reset
;;;; (RES) is done at once; DSPInit going from 1 to 0 starts the init
;;;; microcode, which sets DSPInitCode for 130 time base ticks and, once
;;;; HALT is clear, sends the mail #x80544348 (INITUCode::Initialize). A
;;;; mail the CPU sends is taken at once (its bit 15 cleared) and counted:
;;;; no microcode reads it, said once. ARAM (16 MiB) is kept apart from
;;;; the CPU's memory map; its addresses wrap at 16 MiB *(unverified)*. An
;;;; ARAM DMA copies at once and ends (ARINT) a core cycle per byte later
;;;; (its time is not described, a gap). The audio DMA reads 32-byte blocks
;;;; of 8 big-endian stereo s16 PCM frames from main memory at 48 or 32 kHz
;;;; (AICR.AIDFR) into the host audio ring (src/lib/audout.lisp), raising
;;;; AIDINT and reloading from *AID-START* / *AID-CONTROL* at block 0.

(in-package :sys.gc)

(defconstant +aram-base+ #x02000000)    ; ARAM in guest memory, behind MEM1, apart from the CPU's map
(defconstant +aram-size+ #x01000000)
(own-memory (+aram-base+ +aram-size+))

(declaim (type (simple-array u32 (16)) *dsp-mail-fifo*)
         (type (simple-array u16 (16)) *dsp-ac-coef*)
         (type gcdsp *dsp*)
         (type (simple-array u32 (8)) *dsp-unknown-crcs*)
         (type u32 *dsp-cpu-mail* *dsp-mail-latched* *dsp-pending-mail* *dsp-mails-sent* *dsp-said*
               *dsp-acsa* *dsp-acea* *dsp-acca*)
         (type u32 *ar-mm* *ar-ar* *ar-cnt* *aid-start* *aid-cur-addr* *aid-rs-rate*
               *dsp-iram-mm* *dsp-iram-len* *dsp-iram-dst*
               *dsp-dram-mm* *dsp-dram-len* *dsp-dram-dst*
               *dsp-zelda-mm* *dsp-zelda-ar*)
         (type u8 *dsp-mail-head* *dsp-mail-count* *dsp-init-mail* *dsp-mail-state* *dsp-ucode-kind*
               *dsp-init-slot* *dsp-zelda-left* *dsp-lle-active* *dsp-unknown-said* *audio-on*)
         (type u64 *dsp-initcode-until*))
(defparameter *dsp* (make-gcdsp))
(defparameter *dsp-lle-active* 0)       ; 1: run isa.gcdsp guest instructions via dsp-lle-step
(defparameter *dsp-ac-coef* (make-array 16 :element-type 'u16 :initial-element 0)) ; IFX #xFFA0..#xFFAF
(defparameter *dsp-acsa* 0)             ; IFX #xFFD4/D5: ARAM accelerator start nibble address
(defparameter *dsp-acea* 0)             ; IFX #xFFD6/D7: ARAM accelerator end nibble address
(defparameter *dsp-acca* 0)             ; IFX #xFFD8/D9: ARAM accelerator current nibble address
(defparameter *dsp-mail-fifo* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *dsp-mail-head* 0)
(defparameter *dsp-mail-count* 0)
(defparameter *dsp-cpu-mail* 0)        ; the CPU's mailbox
(defparameter *dsp-mail-latched* 0)     ; last DSP->CPU mail word (low 16 bits read at #x06)
(defparameter *dsp-pending-mail* 0)     ; deferred DSP->CPU mail word delivered on ev-dsp-mail
(defparameter *dsp-init-mail* 0)       ; 1: the init microcode's mail waits for HALT clear
(defparameter *dsp-mail-state* 0)      ; 1: INIT PC; 2: AX cmdlist; 3: INIT param; 4: Zelda ARAM-DMA; 5: Zelda 1-param
(defparameter *dsp-ucode-kind* 0)      ; 0: unknown/INIT, 1: AX, 2: Zelda/JAudio, 3: CARD, 4: GBA
(defparameter *dsp-init-slot* 0)       ; 1..6: IRAM mm/len/dst, DRAM mm/len/dst
(defparameter *dsp-zelda-left* 0)      ; remaining parameter words in Zelda ARAM-DMA sequence
(defparameter *dsp-iram-mm* 0)
(defparameter *dsp-iram-len* 0)
(defparameter *dsp-iram-dst* 0)
(defparameter *dsp-dram-mm* 0)
(defparameter *dsp-dram-len* 0)
(defparameter *dsp-dram-dst* 0)
(defparameter *dsp-zelda-mm* 0)
(defparameter *dsp-zelda-ar* 0)
(defparameter *dsp-mails-sent* 0)
(defparameter *dsp-said* 0)
(defparameter *dsp-unknown-crcs* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *dsp-unknown-said* 0)
(defparameter *dsp-initcode-until* 0)  ; the time base tick DSPInitCode clears at
(defparameter *ar-mm* 0)
(defparameter *ar-ar* 0)
(defparameter *ar-cnt* 0)
(defparameter *aid-start* 0)
(defparameter *aid-cur-addr* 0)
(defparameter *audio-on* 1)
(defvar *aid-rs* (make-aud-rs) "the audio DMA's stream from its rate to the ring's")
(defparameter *aid-rs-rate* 0)          ; the rate *AID-RS* was set for (0: not yet)

;;; The CPU's side, 0C005000h. (No offset wraps: one with no register, or inside a word, is counted.)
(defdevice dsp :size #x100000000 :width 16 :aligned t :order :be :lanes t
  :rest (progn (io-unknown +dev-dsp+ off 16 0 0) 0)
  :rest-write ((io-unknown +dev-dsp+ off 16 1 v)))
(defdevreg dsp mail-in-hi #x00 :place (ldb (byte 16 16) *dsp-cpu-mail*))
(defdevreg dsp mail-in-lo #x02 :place (ldb (byte 16 0) *dsp-cpu-mail*) :write ((dsp-mail-sent *dsp-cpu-mail*)))
(defdevreg dsp mail-out-hi #x04 :access :ro :read (dsp-mail-waiting) :write ((io-unknown +dev-dsp+ off 16 1 v)))
(defdevreg dsp mail-out-lo #x06 :access :ro :read (dsp-mail-take) :read-acts t
  :write ((io-unknown +dev-dsp+ off 16 1 v)))
;; bits 0 and 1 are done at once and read 0
(defdevreg dsp control #x0A :var *dspcr* :reset #x804 :read (dsp-control-read) :read-acts t :moves t
  :fields ((res 0 1 :act ((dsp-res))) (piint 1 1 :act ((when (/= *dsp-lle-active* 0) (gcdsp-request *dsp* 7))))
           (halt 2) (aidint 3 1 :w1c) (aidint-mask 4) (arint 5 1 :w1c) (arint-mask 6) (dspint 7 1 :w1c) (dspint-mask 8)
           (dma-busy 9 1 :ro) (initcode 10) (init 11))
  :write ((dsp-control-written old v written)))
(defdevreg dsp ar-info #x12 :var *ar-info* :keep #x7F)
(defdevreg dsp ar-mode #x16 :var *ar-mode* :ones 1)
(defdevreg dsp ar-refresh #x1A :var *ar-refresh* :keep #x7FF)
(defdevreg dsp ar-mm-hi #x20 :place (ldb (byte 16 16) *ar-mm*) :keep #x3FF)
(defdevreg dsp ar-mm-lo #x22 :place (ldb (byte 16 0) *ar-mm*) :keep #xFFE0)
(defdevreg dsp ar-ar-hi #x24 :place (ldb (byte 16 16) *ar-ar*) :keep #x3FF)
(defdevreg dsp ar-ar-lo #x26 :place (ldb (byte 16 0) *ar-ar*) :keep #xFFE0)
(defdevreg dsp ar-cnt-hi #x28 :place (ldb (byte 16 16) *ar-cnt*) :keep #x83FF)
(defdevreg dsp ar-cnt-lo #x2A :place (ldb (byte 16 0) *ar-cnt*) :keep #xFFE0 :write ((aram-dma)))
;; the Wii's reaches its second memory
(defdevreg dsp aid-start-hi-wii #x30 :when (= +gc-wii+ 1) :place (ldb (byte 16 16) *aid-start*) :keep #x1FFF)
(defdevreg dsp aid-start-hi #x30 :place (ldb (byte 16 16) *aid-start*) :keep #x3FF)
(defdevreg dsp aid-start-lo #x32 :place (ldb (byte 16 0) *aid-start*) :keep #xFFE0)
(defdevreg dsp aid-control #x36 :var *aid-control* :write ((aid-control-written old v)))
(defdevreg dsp aid-left #x3A :var *aid-left* :access :ro :write ((io-unknown +dev-dsp+ off 16 1 v)))
(define-device-access dsp :read dsp-read16 :write dsp-write-masked :parts (dsp-part-read dsp-part-write))
(defun dsp-write16 (off v) (declare (type u32 off) (type u16 v)) (dsp-write-masked off v #xFFFF))

;;; The DSP's own side, FFA0h up in its data memory: an address is a word's (:ports, so that no offset is doubled)
(defdevice dsp-ifx :size #x10000 :width 16 :ports t)
(defdevreg dsp-ifx coef (#xFFA0 :count 16) :var *dsp-ac-coef*)      ; the ADPCM predictors' pairs
(defdevreg dsp-ifx dscr #xFFC9 :var *dsp-dscr*)                     ; bit 0: 1 to RAM, bit 1: 1 the IRAM
(defdevreg dsp-ifx acdat2 #xFFCA :keep 0 :read (dsp-ac-read-dat2) :read-acts t :write ((dsp-ac-write-dat v)))
(defdevreg dsp-ifx dsbl #xFFCB :var *dsp-dsbl* :write ((dsp-ifx-dma v)))   ; the bytes; the write starts the DMA
(defdevreg dsp-ifx dspa #xFFCD :var *dsp-dspa*)                     ; the DSP's word address
(defdevreg dsp-ifx dsmah #xFFCE :var *dsp-dsmah*)                   ; the main memory's, two halves
(defdevreg dsp-ifx dsmal #xFFCF :var *dsp-dsmal*)
;; the ARAM accelerator: the samples' format, the start, end and present nibble addresses (28 bits), the ADPCM's
;; predictor and scale and its last two samples, the data
(defdevreg dsp-ifx acfmt #xFFD1 :var *dsp-acfmt*)
(defdevreg dsp-ifx acsah #xFFD4 :place (ldb (byte 16 16) *dsp-acsa*) :reset 0 :keep #x0FFF)
(defdevreg dsp-ifx acsal #xFFD5 :place (ldb (byte 16 0) *dsp-acsa*) :reset 0)
(defdevreg dsp-ifx aceah #xFFD6 :place (ldb (byte 16 16) *dsp-acea*) :reset 0 :keep #x0FFF)
(defdevreg dsp-ifx aceal #xFFD7 :place (ldb (byte 16 0) *dsp-acea*) :reset 0)
(defdevreg dsp-ifx accah #xFFD8 :place (ldb (byte 16 16) *dsp-acca*) :reset 0 :keep #x0FFF)
(defdevreg dsp-ifx accal #xFFD9 :place (ldb (byte 16 0) *dsp-acca*) :reset 0)
(defdevreg dsp-ifx acpds #xFFDA :var *dsp-acpds*)
(defdevreg dsp-ifx acyn1 #xFFDB :var *dsp-acyn1*)
(defdevreg dsp-ifx acyn2 #xFFDC :var *dsp-acyn2*)
(defdevreg dsp-ifx acdat #xFFDD :keep 0 :read (dsp-ac-read-dat) :read-acts t :write ((dsp-ac-write-dat v)))
(defdevreg dsp-ifx dirq #xFFFB :access :wo
  :fields ((dirq 0 1 :act ((setq *dspcr* (logior *dspcr* #x80)) (dsp-update-interrupts)))))
;; the mailboxes from this side: a write of the low half sends the mail, a read of the CPU's takes it
(defdevreg dsp-ifx dmbh #xFFFC :var *dsp-out-hi* :read (if (> *dsp-mail-count* 0) #x8000 0))
(defdevreg dsp-ifx dmbl #xFFFD :access :wo :keep 0
  :write ((dsp-mail-push (logior (ash (the u32 *dsp-out-hi*) 16) (the u32 v)))))
(defdevreg dsp-ifx cmbh #xFFFE :access :ro :place (ldb (byte 16 16) *dsp-cpu-mail*))
(defdevreg dsp-ifx cmbl #xFFFF :access :ro :read (dsp-cpu-mail-take) :read-acts t)
(define-device-access dsp-ifx)

(defun dsp-reset ()
  "the interface after power on: the DSP halted, DSPInit set ([DOLPHIN] DSPHLE::Initialize)"
  (dotimes (i 16) (setf (aref *dsp-mail-fifo* i) 0))
  (dsp-registers-reset)
  (dsp-ifx-registers-reset)
  (dotimes (i 8) (setf (aref *dsp-unknown-crcs* i) 0))
  (setq *dsp-cpu-mail* 0 *dsp-mail-head* 0 *dsp-mail-count* 0 *dsp-mail-latched* 0
        *dsp-pending-mail* 0
        *dsp-init-mail* 0 *dsp-mail-state* 0 *dsp-ucode-kind* 0 *dsp-init-slot* 0 *dsp-zelda-left* 0
        *dsp-iram-mm* 0 *dsp-iram-len* 0 *dsp-iram-dst* 0
        *dsp-dram-mm* 0 *dsp-dram-len* 0 *dsp-dram-dst* 0
        *dsp-zelda-mm* 0 *dsp-zelda-ar* 0
        *dsp-mails-sent* 0 *dsp-said* 0 *dsp-unknown-said* 0
        *dsp-lle-active* 0 *dsp-initcode-until* 0
        *ar-mm* 0 *ar-ar* 0 *ar-cnt* 0 *aid-start* 0 *aid-cur-addr* 0 *aid-rs-rate* 0)
  (gcdsp-reset *dsp*)
  (sched-cancel ev-aid)
  (sched-cancel ev-dsp-mail)
  nil)

(defun aid-rate ()
  "the DSP audio DMA sample rate in Hz: AICR bit 6 (AIDFR) 1 = 32 kHz, 0 = 48 kHz"
  (if (logbitp 6 *aicr*) 32000 48000))

(defun aid-block-cycles ()
  "core cycles for one 32-byte audio DMA block (8 stereo 16-bit samples; UNVERIFIED against live games)"
  (max 1 (floor (* 8 +cpu-hz+) (aid-rate))))

(defun aid-schedule ()
  "schedule the next audio DMA block completion tick (UNVERIFIED against live games)"
  (if (and (logbitp 15 *aid-control*) (> *aid-left* 0))
      (sched-in ev-aid (aid-block-cycles))
      (sched-cancel ev-aid))
  nil)

(defun dsp-update-interrupts ()
  (let ((c *dspcr*))
    (declare (type u16 c))
    (pi-set +int-dsp+ (if (or (and (logbitp 3 c) (logbitp 4 c)) (and (logbitp 5 c) (logbitp 6 c))
                              (and (logbitp 7 c) (logbitp 8 c)))
                          1 0)))
  nil)

(defun dsp-mail-push (v)
  "push 32-bit mail V into the 16-entry DSP->CPU mailbox FIFO"
  (declare (type u32 v))
  (when (< *dsp-mail-count* 16)
    (let ((tail (logand (+ *dsp-mail-head* *dsp-mail-count*) 15)))
      (setf (aref *dsp-mail-fifo* tail) v)
      (setq *dsp-mail-count* (+ *dsp-mail-count* 1))))
  nil)

(defun dsp-send-mail (v)
  "deliver 32-bit mail V from DSP to CPU FIFO and raise DSPINT (bit 7)"
  (declare (type u32 v))
  (dsp-mail-push v)
  (setq *dspcr* (logior *dspcr* #x80))
  (dsp-update-interrupts)
  nil)

(defun dsp-mail-event ()
  "deliver deferred DSP->CPU mail or re-raise DSPINT for remaining queued mail"
  (cond
    ((/= *dsp-pending-mail* 0)
     (let ((m *dsp-pending-mail*))
       (declare (type u32 m))
       (setq *dsp-pending-mail* 0)
       (dsp-send-mail m)))
    ((> *dsp-mail-count* 0)
     (setq *dspcr* (logior *dspcr* #x80))
     (dsp-update-interrupts)))
  nil)

(defun dsp-deliver-init-mail ()
  "the init microcode's mail, once the DSP runs (HALT clear)"
  (when (and (= *dsp-init-mail* 1) (not (logbitp 2 *dspcr*)))
    (setq *dsp-init-mail* 0)
    (dsp-mail-push #x80544348))
  nil)

(defun dsp-control-read ()
  (when (and (logbitp 10 *dspcr*) (>= (ppu-timebase) *dsp-initcode-until*))
    (setq *dspcr* (logandc2 *dspcr* #x400)))
  *dspcr*)

(defun dsp-res ()
  "the control's RES: done at once"
  (dsp-ifx-registers-reset)
  (setq *aid-control* 0 *aid-left* 0 *aid-cur-addr* 0 *aid-rs-rate* 0 *dsp-mail-state* 0 *dsp-ucode-kind* 0
        *dsp-init-slot* 0 *dsp-zelda-left* 0
        *dsp-iram-mm* 0 *dsp-iram-len* 0 *dsp-iram-dst* 0
        *dsp-dram-mm* 0 *dsp-dram-len* 0 *dsp-dram-dst* 0
        *dsp-zelda-mm* 0 *dsp-zelda-ar* 0
        *dsp-mail-head* 0 *dsp-mail-count* 0 *dsp-mail-latched* 0 *dsp-pending-mail* 0)
  (gcdsp-reset *dsp*)
  (sched-cancel ev-aid)
  (sched-cancel ev-dsp-mail)
  nil)

(defun dsp-control-written (old v written)
  "the control is stored: RES, or DSPInit going from 1 to 0, starts the init microcode"
  (declare (type u16 old v written))
  (when (or (logbitp 0 written) (and (logbitp 11 old) (not (logbitp 11 v))))
    (setq *dspcr* (logior *dspcr* #x400) *dsp-initcode-until* (+ (ppu-timebase) 130))
    (when (= *dsp-lle-active* 0)
      (setq *dsp-init-mail* 1)))
  (when (= *dsp-lle-active* 0)
    (dsp-deliver-init-mail))
  (dsp-update-interrupts)
  nil)

(defun dsp-ifx-dma (len)
  "execute a DSP IFX DMA transfer of LEN bytes between guest RAM and IRAM/DRAM"
  (declare (type u16 len))
  (let* ((n (ash len -1))
         (bytes (ash (the u32 n) 1))
         (mm (logior (ash (the u32 *dsp-dsmah*) 16) (the u32 *dsp-dsmal*)))
         (dspa (logand *dsp-dspa* #x0FFF))
         (to-ram (logbitp 0 *dsp-dscr*))
         (mem (if (logbitp 1 *dsp-dscr*) (gcdsp-iram *dsp*) (gcdsp-dram *dsp*)))
         (ram (gc-ram-span-p mm bytes)))
    (declare (type u32 bytes mm) (type u16 n dspa) (type u8 ram)
             (type (simple-array (unsigned-byte 16) (4096)) mem))
    (if (/= ram 0)
        (progn
          (gc-gx-touch-range mm bytes)
          (if to-ram
              (progn
                (dotimes (i n)
                  (mem-write 16 (+ mm (ash i 1)) (aref mem (logand (+ dspa i) #x0FFF))))
                (when (= ram 1) (gc-code-range mm bytes)))
              (dotimes (i n)
                (setf (aref mem (logand (+ dspa i) #x0FFF)) (mem-read 16 (+ mm (ash i 1)))))))
        (if to-ram
            (dotimes (i n)
              (let ((w (aref mem (logand (+ dspa i) #x0FFF)))
                    (ma (+ mm (ash i 1))))
                (declare (type u16 w) (type u32 ma))
                (gc-write8 ma (logand (ash w -8) #xFF))
                (gc-write8 (+ ma 1) (logand w #xFF))))
            (dotimes (i n)
              (let* ((ma (+ mm (ash i 1)))
                     (hi (gc-read8 ma))
                     (lo (gc-read8 (+ ma 1))))
                (declare (type u32 ma) (type u16 hi lo))
                (setf (aref mem (logand (+ dspa i) #x0FFF)) (logior (ash hi 8) lo)))))))
  nil)

(defun dsp-aram-read8 (byte-addr)
  "read one byte from ARAM, wrapping at +aram-size+"
  (declare (type u32 byte-addr))
  (mem-read 8 (+ +aram-base+ (logand byte-addr (- +aram-size+ 1)))))

(defun dsp-aram-write8 (byte-addr v)
  "write one byte to ARAM, wrapping at +aram-size+"
  (declare (type u32 byte-addr) (type u8 v))
  (mem-write 8 (+ +aram-base+ (logand byte-addr (- +aram-size+ 1))) v)
  nil)

(defun dsp-ac-advance (nibbles)
  "advance the 28-bit ARAM accelerator nibble address; wrap to ACSA and raise level-4 exception if past ACEA"
  (declare (type u32 nibbles))
  (setq *dsp-acca* (logand (+ *dsp-acca* nibbles) #x0FFFFFFF))
  (when (> *dsp-acca* *dsp-acea*)
    (setq *dsp-acca* *dsp-acsa*)
    (gcdsp-request *dsp* 4))
  nil)

(defun dsp-ac-read-dat2 ()
  "raw 16-bit big-endian read from ARAM at ACCA (IFX #xFFCA ACDAT2)"
  (let* ((ba (ash *dsp-acca* -1))
         (hi (dsp-aram-read8 ba))
         (lo (dsp-aram-read8 (+ ba 1))))
    (declare (type u32 ba) (type u16 hi lo))
    (dsp-ac-advance 4)
    (logior (ash hi 8) lo)))

(defun dsp-ac-read-dat ()
  "decode and return the next 16-bit sample from ARAM via ACFMT (IFX #xFFDD ACDAT)"
  (case *dsp-acfmt*
    (#x0000
     (when (= (logand *dsp-acca* #xF) 0)
       (setq *dsp-acpds* (dsp-aram-read8 (ash *dsp-acca* -1)))
       (dsp-ac-advance 2))
     (let* ((b (dsp-aram-read8 (ash *dsp-acca* -1))) (code (if (logbitp 0 *dsp-acca*) b (ash b -4)))
            (pair (* 2 (logand (ash *dsp-acpds* -4) 7)))
            (yn1 (sext 16 *dsp-acyn1*)) (yn2 (sext 16 *dsp-acyn2*)))
       (declare (type u8 b code) (type u32 pair) (type s32 yn1 yn2))
       (dsp-ac-advance 1)
       (with-adpcm (dsp *dsp-acpds* ((sext 16 (aref *dsp-ac-coef* pair)) (sext 16 (aref *dsp-ac-coef* (+ pair 1)))))
           (yn1 yn2)
         (adpcm-next code))
       (setq *dsp-acyn2* (wrap 16 yn2) *dsp-acyn1* (wrap 16 yn1))))
    ((#x0005 #x0019)
     (let ((b (dsp-aram-read8 (ash *dsp-acca* -1))))
       (declare (type u8 b))
       (dsp-ac-advance 2)
       (wrap 16 (ash (sext 8 b) 8))))
    ((#x0006 #x000A)
     (let* ((ba (ash *dsp-acca* -1))
            (hi (dsp-aram-read8 ba))
            (lo (dsp-aram-read8 (+ ba 1))))
       (declare (type u32 ba) (type u16 hi lo))
       (dsp-ac-advance 4)
       (logior (ash hi 8) lo)))
    (t (dsp-ac-read-dat2))))

(defun dsp-ac-write-dat (v)
  "write a big-endian 16-bit word to ARAM at ACCA and advance by 4 nibbles (ACDAT / ACDAT2)"
  (declare (type u16 v))
  (let ((ba (ash *dsp-acca* -1)))
    (declare (type u32 ba))
    (dsp-aram-write8 ba (logand (ash v -8) #xFF))
    (dsp-aram-write8 (+ ba 1) (logand v #xFF))
    (dsp-ac-advance 4))
  nil)

(defun dsp-load-irom (buf bytes)
  "copy up to 4096 big-endian 16-bit words from flat guest address BUF into DSP IROM, zero-filling the rest"
  (declare (type u32 buf bytes))
  (let ((n (min (ash bytes -1) 4096))
        (irom (gcdsp-irom *dsp*)))
    (declare (type u32 n)
             (type (simple-array (unsigned-byte 16) (4096)) irom))
    (dotimes (i n)
      (setf (aref irom i) (mem-read 16 (+ buf (ash i 1)))))
    (let ((i n))
      (declare (type u32 i))
      (loop while (< i 4096) do
        (setf (aref irom i) 0)
        (setq i (+ i 1)))))
  nil)

(defun dsp-load-coef (buf bytes)
  "copy up to 2048 big-endian 16-bit words from flat guest address BUF into DSP COEF, zero-filling the rest"
  (declare (type u32 buf bytes))
  (let ((n (min (ash bytes -1) 2048))
        (coef (gcdsp-coef *dsp*)))
    (declare (type u32 n)
             (type (simple-array (unsigned-byte 16) (2048)) coef))
    (dotimes (i n)
      (setf (aref coef i) (mem-read 16 (+ buf (ash i 1)))))
    (let ((i n))
      (declare (type u32 i))
      (loop while (< i 2048) do
        (setf (aref coef i) 0)
        (setq i (+ i 1)))))
  nil)

(defun dsp-cpu-mail-take ()
  "the CPU's mail, its low half: read, and so taken"
  (let ((lo (logand *dsp-cpu-mail* #xFFFF)))
    (setq *dsp-cpu-mail* (logand *dsp-cpu-mail* #x7FFFFFFF))
    lo))

(defun gcdsp-ifx-read (cpu a)
  (declare (type gcdsp cpu) (type (unsigned-byte 16) a) (ignore cpu))
  (dsp-ifx-read a 2))

(defun gcdsp-ifx-write (cpu a v)
  (declare (type gcdsp cpu) (type (unsigned-byte 16) a v) (ignore cpu))
  (dsp-ifx-write a 2 v))

(defun dsp-lle-step (budget)
  "run the DSP guest for up to BUDGET instructions when LLE is active and HALT is clear"
  (declare (type u32 budget))
  (with-time-bucket (:audio)
    (if (and (/= *dsp-lle-active* 0) (= (logand *dspcr* #x04) 0))
        (gcdsp-run *dsp* budget)
        0)))

(defun dsp-aram-copy-span (mm ar len to-mm)
  "copy LEN (32-byte aligned, non-wrapping) bytes between flat guest RAM MM and ARAM offset AR"
  (declare (type u32 mm ar len) (type u8 to-mm))
  (let ((src (if (/= to-mm 0) (+ +aram-base+ ar) mm))
        (dst (if (/= to-mm 0) mm (+ +aram-base+ ar)))
        (off 0))
    (declare (type u32 src dst off))
    (loop while (< off len) do
      (mem-write 64 (+ dst off) (mem-read 64 (+ src off)))
      (mem-write 64 (+ dst off 8) (mem-read 64 (+ src off 8)))
      (mem-write 64 (+ dst off 16) (mem-read 64 (+ src off 16)))
      (mem-write 64 (+ dst off 24) (mem-read 64 (+ src off 24)))
      (setq off (+ off 32))))
  nil)

(defun dsp-aram-copy (mm ar n to-mm)
  "copy N (32-byte aligned) bytes between physical MM and ARAM AR (wrapping at +aram-size+)"
  (declare (type u32 mm ar n) (type u8 to-mm))
  (when (> n 0)
    (let ((ram (gc-ram-span-p mm n)))
      (declare (type u8 ram))
      (if (/= ram 0)
          (let* ((ar0 (logand ar (- +aram-size+ 1)))
                 (first (min n (- +aram-size+ ar0)))
                 (rem (- n first)))
            (declare (type u32 ar0 first rem))
            (gc-gx-touch-range mm n)
            (dsp-aram-copy-span mm ar0 first to-mm)
            (let ((off first))
              (declare (type u32 off))
              (loop while (> rem 0) do
                (let ((chunk (min rem +aram-size+)))
                  (declare (type u32 chunk))
                  (dsp-aram-copy-span (+ mm off) 0 chunk to-mm)
                  (setq off (+ off chunk) rem (- rem chunk)))))
            (when (and (/= to-mm 0) (= ram 1))
              (gc-code-range mm n)))
          (if (/= to-mm 0)
              (dotimes (i n)
                (gc-write8 (+ mm i) (mem-read 8 (+ +aram-base+ (logand (+ ar i) (- +aram-size+ 1))))))
              (dotimes (i n)
                (mem-write 8 (+ +aram-base+ (logand (+ ar i) (- +aram-size+ 1))) (gc-read8 (+ mm i))))))))
  nil)

(defun aram-dma ()
  "the DMA the count's write starts: at once, its end (ARINT) a cycle per byte later"
  (with-time-bucket-void (:audio)
    (let* ((n (logand *ar-cnt* #x03FFFFE0)) (to-mm (if (logbitp 31 *ar-cnt*) 1 0))
           (mm (logand *ar-mm* #x03FFFFE0)) (ar (logand *ar-ar* #x03FFFFE0)))
      (declare (type u32 n mm ar) (type u8 to-mm))
      (dsp-aram-copy mm ar n to-mm)
      (setq *ar-cnt* (logand *ar-cnt* #x80000000) *dspcr* (logior *dspcr* #x200))
      (sched-in ev-aram (max 1 n))))
  nil)

(defun aram-dma-event ()
  (with-time-bucket-void (:audio)
    (setq *dspcr* (logior (logandc2 *dspcr* #x200) #x20))
    (dsp-update-interrupts))
  nil)

(defun aid-deliver-block (addr)
  "read one 32-byte audio DMA block (8 big-endian RL-ordered stereo s16 PCM frames) from physical ADDR
   and feed them into the host audio ring via the audio state resampler"
  (declare (type u32 addr))
  (when (and (= *audio-on* 1) (= (aout-start 0) 1))
    (let ((rate (aid-rate)))
      (declare (type u32 rate))
      (unless (= rate *aid-rs-rate*)
        (aud-rs-set *aid-rs* rate (aout-rate) (aout-rule (aud-code aud-interp linear)))
        (setq *aid-rs-rate* rate)))
    (let ((ram (gc-ram-span-p addr 32)))
      (declare (type u8 ram))
      (if (/= ram 0)
          (progn
            (gc-gx-touch-range addr 32)
            (dotimes (i 8)
              (let ((w (mem-read 32 (+ addr (ash i 2)))))
                (declare (type u32 w))
                ;; GC/Wii AI DMA stores big-endian RL-ordered stereo pairs: high 16 = Right, low 16 = Left
                (aud-rs-feed (*aid-rs* (sext 16 (logand w #xFFFF)) (sext 16 (ash w -16)) l r)
                  (aout-frame l r)))))
          (dotimes (i 8)
            (aud-rs-feed (*aid-rs* 0 0 l r)
              (aout-frame l r))))))
  nil)

(defun aid-dma-event ()
  "one 32-byte audio DMA block finished: read and output 8 stereo PCM frames,
   decrement remaining blocks, raise AIDINT when *aid-left* hits 0 and re-arm while enabled"
  (with-time-bucket-void (:audio)
    (when (logbitp 15 *aid-control*)
      (when (> *aid-left* 0)
        (aid-deliver-block *aid-cur-addr*)
        (setq *aid-cur-addr* (wrap 32 (+ *aid-cur-addr* 32))
              *aid-left* (- *aid-left* 1)))
      (when (= *aid-left* 0)
        (setq *dspcr* (logior *dspcr* #x8))
        (dsp-update-interrupts)
        (setq *aid-left* (logand *aid-control* #x7FFF)
              *aid-cur-addr* *aid-start*))
      (when (> *aid-left* 0)
        (sched-in ev-aid (aid-block-cycles)))))
  nil)

(defun dsp-iram-crc32 (mm len)
  "Dolphin HashEctor over LEN bytes of guest RAM at physical address MM (capped at 8 KiB IRAM)"
  (declare (type u32 mm len))
  (let ((n (min len 8192))
        (addr (logand mm (if (= +gc-wii+ 1) #x1FFFFFFF #x03FFFFFF)))
        (crc 0))
    (declare (type u32 n addr crc))
    (if (/= (gc-ram-span-p addr n) 0)
        (progn
          (gc-gx-touch-range addr n)
          (dotimes (i n)
            (setq crc (logxor crc (the u32 (mem-read 8 (+ addr i)))))
            (setq crc (logior (wrap 32 (ash crc 3)) (ash crc -29)))))
        (dotimes (i n)
          (setq crc (logxor crc (the u32 (gc-read8 (+ addr i)))))
          (setq crc (logior (wrap 32 (ash crc 3)) (ash crc -29)))))
    crc))

(defun dsp-iram-has-word16 (target)
  "return 1 if aligned 16-bit big-endian word TARGET appears in IRAM at *dsp-iram-mm* (clamped to MEM1)"
  (declare (type u16 target))
  (let* ((addr (logand *dsp-iram-mm* (if (= +gc-wii+ 1) #x1FFFFFFF #x03FFFFFF)))
         (avail (if (< addr #x01800000) (- #x01800000 addr) 0))
         (n (ash (min (min *dsp-iram-len* 8192) avail) -1))
         (bytes (ash n 1)))
    (declare (type u32 addr avail n bytes))
    (when (> n 0)
      (gc-gx-touch-range addr bytes)
      (dotimes (i n)
        (when (= (mem-read 16 (+ addr (ash i 1))) target)
          (return-from dsp-iram-has-word16 1))))
    0))

(defun dsp-zelda-init-mail ()
  "choose JAudio boot-ready mail by scanning IRAM for #xF355 vs #x8888 protocol"
  (if (and (/= (dsp-iram-has-word16 #xF355) 0)
           (= (dsp-iram-has-word16 #x8888) 0))
      #xF3551111
      #x88881111))

(defun dsp-identify-ucode (crc)
  "classify a DSP ucode by its HashEctor CRC (0 = unknown);
   table from [DOLPHIN] Source/Core/Core/HW/DSPHLE/UCodes/UCodes.cpp (UCodeFactory)"
  (declare (type u32 crc))
  (if (= *dsp-iram-len* 0)
      0
      (cond
        ((= crc #x65D6CC6F) 3) ; CARD
        ((= crc #xDD7E72D5) 4) ; GBA
        ((or (= crc #x86840740) (= crc #x6CA33A6D) (= crc #xD643001F) (= crc #x6BA3B3EA)
             (= crc #x24B22038) (= crc #x2FCDF1EC) (= crc #xDF059F68) (= crc #x4BE6A5CB)
             (= crc #x267FD05A) (= crc #x42F64AC4) (= crc #x56D36052) (= crc #x6C3F6F94)
             (= crc #xB7EB9A9C) (= crc #xEAEB38CC)) 2) ; Zelda / JAudio
        ((or (= crc #x3AD3B7AC) (= crc #x3DAF59B9) (= crc #x4E8A8B21) (= crc #x07F88145)
             (= crc #xE2136399) (= crc #x3389A79E)
             (= crc #x2EA36CE6) (= crc #x5EF56DA3) (= crc #x347112BA) (= crc #xFA450138)
             (= crc #xADBC06BD) (= crc #x4CC52064) (= crc #xD9C4BF34) (= crc #x7699AF32)) 1) ; AX / AXWii
        (t 0))))

(defun dsp-note-unknown-ucode (crc iram-len dram-len)
  "report an unknown DSP ucode CRC and length once per program (up to 8 distinct CRCs) at level 1"
  (declare (type u32 crc iram-len dram-len))
  (dotimes (i *dsp-unknown-said*)
    (when (= (aref *dsp-unknown-crcs* i) crc)
      (return-from dsp-note-unknown-ucode nil)))
  (when (< *dsp-unknown-said* 8)
    (setf (aref *dsp-unknown-crcs* *dsp-unknown-said*) crc
          *dsp-unknown-said* (+ *dsp-unknown-said* 1))
    (say 1 "dsp: unknown ucode crc=" (hex crc 8)
         " iram=" (hex iram-len 4)
         " dram=" (hex dram-len 4)))
  nil)

(defun dsp-mail-waiting ()
  "the DSP's mail, its high half: bit 15 while there is one, else the last one's"
  (if (> *dsp-mail-count* 0)
      (logior #x8000 (logand (ash (aref *dsp-mail-fifo* *dsp-mail-head*) -16) #x7FFF))
      (logand (ash *dsp-mail-latched* -16) #x7FFF)))

(defun dsp-mail-take ()
  "the DSP's mail, its low half: read, and so taken"
  (if (> *dsp-mail-count* 0)
      (let ((w (aref *dsp-mail-fifo* *dsp-mail-head*)))
        (declare (type u32 w))
        (setq *dsp-mail-latched* w
              *dsp-mail-head* (logand (+ *dsp-mail-head* 1) 15)
              *dsp-mail-count* (- *dsp-mail-count* 1))
        (when (and (= *dsp-lle-active* 0) (= *dsp-mail-count* 0))
          (setq *dspcr* (logandc2 *dspcr* #x80))
          (dsp-update-interrupts))
        (when (or (> *dsp-mail-count* 0) (/= *dsp-pending-mail* 0))
          (sched-in ev-dsp-mail 4000))
        (logand w #xFFFF))
      (logand *dsp-mail-latched* #xFFFF)))

(defun aid-control-written (old v)
  "the audio DMA's control: bit 15 going to 1 starts it, 0 stops it"
  (declare (type u16 old v))
  (let ((was-en (logbitp 15 old))
        (len (logand v #x7FFF)))
    (declare (type u16 len))
    (if (logbitp 15 v)
        (progn
          (when (or (not was-en) (= *aid-left* 0))
            (setq *aid-left* len
                  *aid-cur-addr* *aid-start*))
          (when (and (> *aid-left* 0) (or (not was-en) (= (aref *ev-at* ev-aid) ev-never)))
            (aid-schedule)))
        (sched-cancel ev-aid)))
  nil)

(defun dsp-mail-sent (m)
  "the CPU's mail M is whole; an interpreted DSP reads it itself, and bit 31 is set until then"
  (declare (type u32 m))
  (setq *dsp-mails-sent* (+ *dsp-mails-sent* 1))
  (if (/= *dsp-lle-active* 0)
      (setq *dsp-cpu-mail* (logior m #x80000000))
      (progn
        (setq *dsp-cpu-mail* (logand m #x7FFFFFFF))
        (when (= (logand *dsp-said* 1) 0)
          (setq *dsp-said* (logior *dsp-said* 1))
          (say 1 "dsp: the mail " (hex *dsp-cpu-mail* 8)
               " goes to no microcode (the DSP's are not run): taken at once, each counted"))
        (when (< *dsp-mails-sent* 32)
          (say 2 "dsp: cpu->dsp mail " (hex m 8)))
        (cond
          ((= *dsp-mail-state* 1)
           (let ((crc (if (= *dsp-iram-len* 0) 0 (dsp-iram-crc32 *dsp-iram-mm* *dsp-iram-len*))))
             (declare (type u32 crc))
             (setq *dsp-mail-state* 0
                   *dsp-zelda-left* 0
                   *dsp-ucode-kind* (dsp-identify-ucode crc))
             (when (and (= *dsp-ucode-kind* 0) (/= *dsp-iram-len* 0))
               (dsp-note-unknown-ucode crc *dsp-iram-len* *dsp-dram-len*))
             (say 2 "dsp: boot ucode kind=" (udec *dsp-ucode-kind*)
                  " crc=" (hex crc 8)
                  " iram=" (hex *dsp-iram-len* 4)
                  " dram=" (hex *dsp-dram-len* 4))
             (dsp-send-mail #xDCD10000)
             (when (= *dsp-ucode-kind* 2)
               (setq *dsp-pending-mail* (dsp-zelda-init-mail)))
             (setq *dsp-iram-mm* 0 *dsp-iram-len* 0 *dsp-iram-dst* 0
                   *dsp-dram-mm* 0 *dsp-dram-len* 0 *dsp-dram-dst* 0)))
          ((= *dsp-mail-state* 2)
           (setq *dsp-mail-state* 0)
           (dsp-send-mail #xDCD10002))
          ((= *dsp-mail-state* 3)
           (case *dsp-init-slot*
             (1 (setq *dsp-iram-mm* m))
             (2 (setq *dsp-iram-len* m))
             (3 (setq *dsp-iram-dst* m))
             (4 (setq *dsp-dram-mm* m))
             (5 (setq *dsp-dram-len* m))
             (6 (setq *dsp-dram-dst* m)))
           (setq *dsp-mail-state* 0 *dsp-init-slot* 0))
          ((= *dsp-mail-state* 4)
           (cond
             ((= *dsp-zelda-left* 3)
              (setq *dsp-zelda-mm* m *dsp-zelda-left* 2))
             ((= *dsp-zelda-left* 2)
              (setq *dsp-zelda-ar* m *dsp-zelda-left* 1))
             (t
              (let* ((n (logand m #x03FFFFE0))
                     (to-mm (if (logbitp 31 m) 1 0))
                     (mm (logand *dsp-zelda-mm* (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0)))
                     (ar (logand *dsp-zelda-ar* #x03FFFFE0)))
                (declare (type u32 n mm ar) (type u8 to-mm))
                (dsp-aram-copy mm ar n to-mm))
              (setq *dsp-mail-state* 0 *dsp-zelda-left* 0)
              (dsp-send-mail #xDCD10001))))
          ((= *dsp-mail-state* 5)
           (setq *dsp-mail-state* 0)
           (dsp-send-mail #xDCD10001))
          ((= m #x80F3A001)
           (setq *dsp-mail-state* 3 *dsp-init-slot* 1))
          ((= m #x80F3A002)
           (setq *dsp-mail-state* 3 *dsp-init-slot* 2))
          ((= m #x80F3C002)
           (setq *dsp-mail-state* 3 *dsp-init-slot* 3))
          ((= m #x80F3C001)
           (setq *dsp-mail-state* 3 *dsp-init-slot* 4))
          ((= m #x80F3B002)
           (setq *dsp-mail-state* 3 *dsp-init-slot* 5))
          ((= m #x80F3B001)
           (setq *dsp-mail-state* 3 *dsp-init-slot* 6))
          ((= m #x80F3D001)
           (setq *dsp-mail-state* 1))
          ((= m #xCDD10001)
           ;; MAIL_RESUME: acknowledge silently; replying #xDCD10002 causes an infinite DSPINT storm
           nil)
          ((= m #xCDD10002)
           (setq *dsp-ucode-kind* 0 *dsp-zelda-left* 0)
           (dsp-send-mail #xDCD10003))
          ((= m #xCDD10003)
           (dsp-send-mail #xDCD10004))
          ((= (logand m #xFFFF0000) #xBABE0000)
           (setq *dsp-mail-state* 2 *dsp-ucode-kind* 1))
          ((= (logand m #xFFFF0000) #xF3550000)
           (setq *dsp-ucode-kind* 2)
           (dsp-send-mail (if (= (logand m #xFFFF) 0) #xF3551111 m)))
          ((= (logand m #xFFFF0000) #x88880000)
           (setq *dsp-ucode-kind* 2)
           (dsp-send-mail (if (= (logand m #xFFFF) 0) #x88881111 m)))
          ((and (= *dsp-ucode-kind* 3) (= m #xFF000000))
           (dsp-send-mail #x00000001))
          ((and (= *dsp-ucode-kind* 4) (= m #x00000000))
           (setq *dsp-ucode-kind* 0)
           (dsp-send-mail #xDCD10003))
          ((= *dsp-ucode-kind* 2)
           (cond
             ((or (= (logand m #xFFFF0000) #x8BF60000)
                  (= (logand m #xFFFF0000) #x00010000))
              (setq *dsp-mail-state* 4 *dsp-zelda-left* 3))
             ((= (logand m #xFFFF0000) #x80000000)
              (setq *dsp-mail-state* 5))
             (t
              (dsp-send-mail #xDCD10001)))))))
  nil)
