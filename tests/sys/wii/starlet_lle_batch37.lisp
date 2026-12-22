;;;; starlet_lle_batch37.lisp - Wii LLE Batch 37: Hollywood EHCI PORTSC and OHCI
;;;; HcRhStatus/HcRhPortStatus W1C/W1S semantics and subword write safety.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. EHCI PORTSC[0] (#x0D840054) sibling subword write preserves CSC/PEC/OCC (#x2A); W1C clears only targeted bits.
(setf (aref sys.gc::*hw-ehci-portsc* 0) #x0000102F) ; PP | OCC | PEC | PED | CSC | CCS
(let ((pre (arm-bus-read32 #x0D840054)))
  (arm-bus-write8 #x0D840055 #x11)      ; byte 1 write: PR=1|PP=1 (must NOT W1C CSC/PEC/OCC)
  (let ((b1 (arm-bus-read32 #x0D840054)))
    (arm-bus-write8 #x0D840054 #x03)    ; byte 0 write: W1C CSC, keep CCS
    (let ((b0 (arm-bus-read32 #x0D840054)))
      (arm-bus-write32 #x0D840054 #x00001128) ; 32-bit W1C OCC|PEC
      (format t "ehci-portsc: pre ~8,'0X b1 ~8,'0X b0 ~8,'0X w32 ~8,'0X~%"
              pre b1 b0 (arm-bus-read32 #x0D840054)))))

;; 2. OHCI0 HcRhStatus (#x0D850050): OCIC (17) W1C, DRWE (15) W1S cleared by CRWE (31), sibling subword safe.
(setf (aref sys.gc::*hw-ohci-rhstatus* 0) #x00020001) ; OCIC | LPS
(let ((pre (arm-bus-read32 #x0D850050)))
  (arm-bus-write8 #x0D850050 #x01)      ; byte 0 write must NOT W1C OCIC
  (let ((b0 (arm-bus-read32 #x0D850050)))
    (arm-bus-write32 #x0D850050 #x00008001) ; W1S DRWE, keep LPS & OCIC
    (let ((drwe (arm-bus-read32 #x0D850050)))
      (arm-bus-write8 #x0D850051 #x00)  ; byte 1 write must NOT clear DRWE or OCIC
      (let ((b1 (arm-bus-read32 #x0D850050)))
        (arm-bus-write32 #x0D850050 #x80020001) ; CRWE clears DRWE, W1C clears OCIC
        (format t "ohci0-rhsts: pre ~8,'0X b0 ~8,'0X drwe ~8,'0X b1 ~8,'0X clr ~8,'0X~%"
                pre b0 drwe b1 (arm-bus-read32 #x0D850050))))))

;; 3. OHCI1 HcRhPortStatus[0] (#x0D860054): change bits 20:16 W1C, sibling byte write safe.
(setf (aref sys.gc::*hw-ohci-rhport* 2) #x00130101) ; PRSC | PESC | CSC | PPS | CCS
(let ((pre (arm-bus-read32 #x0D860054)))
  (arm-bus-write8 #x0D860054 #x01)      ; byte 0 write must NOT W1C bits 20:16
  (let ((b0 (arm-bus-read32 #x0D860054)))
    (arm-bus-write8 #x0D860056 #x01)    ; byte 2 write: W1C CSC only, keep PRSC|PESC
    (let ((b2 (arm-bus-read32 #x0D860054)))
      (arm-bus-write32 #x0D860054 #x00120101) ; 32-bit W1C PRSC|PESC
      (format t "ohci1-rhp0: pre ~8,'0X b0 ~8,'0X b2 ~8,'0X w32 ~8,'0X~%"
              pre b0 b2 (arm-bus-read32 #x0D860054)))))

;; 4. OHCI0 HcRhPortStatus[1] (#x0D850058): halfword write safety for change bits 20:16.
(setf (aref sys.gc::*hw-ohci-rhport* 1) #x000C0103) ; OCIC | PSSC | PPS | PES | CCS
(arm-bus-write16 #x0D850058 #x0103)     ; low halfword write must NOT W1C OCIC|PSSC
(let ((h0 (arm-bus-read32 #x0D850058)))
  (arm-bus-write16 #x0D85005A #x0004)   ; high halfword write: W1C PSSC only, keep OCIC
  (format t "ohci0-rhp1: h0 ~8,'0X h1 ~8,'0X~%"
          h0 (arm-bus-read32 #x0D850058)))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
