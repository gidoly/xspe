;;;; ops.lisp - DXBC SM 5.0/5.1 opcode, register, swizzle, and token tables ([DXBCSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tokenized program format (D3D10/D3D11/D3D12 Shader Model 4.0 / 5.0 / 5.1)
;;;; opcodes, version headers, operand tokens, swizzle/write-mask encodings,
;;;; extended opcode/operand modifier tokens, and DXBC container chunk FourCCs.
;;;; Every opcode and token encoding is cross-checked against Windows SDK
;;;; 10.0.26100.0 fxc.exe 10.1 and d3dcompiler_47.dll D3DDisassemble.

(in-package :isa.dxbc)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; ---- DXBC container & chunk FourCCs ([DXBCSPEC]) ----
  (defconstant +dxbc-magic+       #x43425844) ; "DXBC"
  (defconstant +dxbc-fourcc-rdef+ #x46454452) ; "RDEF"
  (defconstant +dxbc-fourcc-isgn+ #x4E475349) ; "ISGN"
  (defconstant +dxbc-fourcc-osgn+ #x4E47534F) ; "OSGN"
  (defconstant +dxbc-fourcc-shdr+ #x52444853) ; "SHDR" (SM 4.0)
  (defconstant +dxbc-fourcc-shex+ #x58454853) ; "SHEX" (SM 5.0 / 5.1)
  (defconstant +dxbc-fourcc-stat+ #x54415453) ; "STAT"
  (defconstant +dxbc-fourcc-sfi0+ #x30494653) ; "SFI0"

  ;; ---- Shader program types & SM version tokens ----
  (defconstant +dxbc-prog-ps+ 0)
  (defconstant +dxbc-prog-vs+ 1)
  (defconstant +dxbc-prog-gs+ 2)
  (defconstant +dxbc-prog-hs+ 3)
  (defconstant +dxbc-prog-ds+ 4)
  (defconstant +dxbc-prog-cs+ 5)

  (defconstant +dxbc-ver-cs50+ #x00050050)
  (defconstant +dxbc-ver-cs51+ #x00050051)

  ;; ---- Instruction opcode token flags ----
  (defconstant +dxbc-insn-sat+  #x00002000) ; bit 13: _sat
  (defconstant +dxbc-insn-nz+   #x00040000) ; bit 18: _nz (vs _z)
  (defconstant +dxbc-insn-ext+  #x80000000) ; bit 31: extended opcode token follows

  ;; Extended opcode token types (bits 5:0)
  (defconstant +dxbc-extop-empty+           0)
  (defconstant +dxbc-extop-sample-controls+ 1)
  (defconstant +dxbc-extop-resource-dim+    2)
  (defconstant +dxbc-extop-resource-ret+    3)

  ;; sync instruction flags (bits 18:11 of opcode token -> shifted by 11)
  (defconstant +dxbc-sync-threads+    #x01) ; _t
  (defconstant +dxbc-sync-tgsm+       #x02) ; _g
  (defconstant +dxbc-sync-uav-group+  #x04) ; _ugroup
  (defconstant +dxbc-sync-uav-global+ #x08) ; _uglobal

  ;; dcl_globalFlags control bits (bits 23:11)
  (defconstant +dxbc-gf-refactoring+  #x00000800)

  ;; ---- Operand token component counts, selection modes, masks, swizzles ----
  (defconstant +dxbc-comp-0+ 0)
  (defconstant +dxbc-comp-1+ 1)
  (defconstant +dxbc-comp-4+ 2)

  (defconstant +dxbc-sel-mask+    0)
  (defconstant +dxbc-sel-swizzle+ 1)
  (defconstant +dxbc-sel-scalar+  2)

  (defconstant +dxbc-mask-x+    #x1)
  (defconstant +dxbc-mask-y+    #x2)
  (defconstant +dxbc-mask-z+    #x4)
  (defconstant +dxbc-mask-w+    #x8)
  (defconstant +dxbc-mask-xyzw+ #xF)

  (defconstant +dxbc-swizzle-xyzw+ #xE4) ; (3<<6)|(2<<4)|(1<<2)|0
  (defconstant +dxbc-swizzle-xxxx+ #x00)

  ;; ---- Operand register types (D3D10_SB_OPERAND_TYPE, bits 19:12) ----
  (defconstant +dxbc-reg-temp+           0)
  (defconstant +dxbc-reg-input+          1)
  (defconstant +dxbc-reg-output+         2)
  (defconstant +dxbc-reg-indexable-temp+ 3)
  (defconstant +dxbc-reg-imm32+          4)
  (defconstant +dxbc-reg-imm64+          5)
  (defconstant +dxbc-reg-sampler+        6)
  (defconstant +dxbc-reg-resource+       7)
  (defconstant +dxbc-reg-cbuffer+        8)
  (defconstant +dxbc-reg-icbuffer+       9)
  (defconstant +dxbc-reg-label+          10)
  (defconstant +dxbc-reg-null+           13)
  (defconstant +dxbc-reg-uav+            30)
  (defconstant +dxbc-reg-tgsm+           31)
  (defconstant +dxbc-reg-tid+            32) ; vThreadID
  (defconstant +dxbc-reg-gid+            33) ; vThreadGroupID
  (defconstant +dxbc-reg-gtid+           34) ; vThreadIDInGroup
  (defconstant +dxbc-reg-gidx+           36) ; vThreadIDInGroupFlattened

  ;; Operand index dimensions (bits 21:20) and representations (bits 24:22, ...)
  (defconstant +dxbc-dim-0+ 0)
  (defconstant +dxbc-dim-1+ 1)
  (defconstant +dxbc-dim-2+ 2)
  (defconstant +dxbc-dim-3+ 3)

  (defconstant +dxbc-idx-imm32+     0)
  (defconstant +dxbc-idx-imm64+     1)
  (defconstant +dxbc-idx-rel+       2)
  (defconstant +dxbc-idx-imm32-rel+ 3)

  ;; Extended operand modifiers (bits 13:6 of extended operand token, type 1)
  (defconstant +dxbc-opmod-none+   0)
  (defconstant +dxbc-opmod-neg+    1)
  (defconstant +dxbc-opmod-abs+    2)
  (defconstant +dxbc-opmod-absneg+ 3)

  ;; ---- SM 5.0 / 5.1 Opcodes ([DXBCSPEC]) ----
  (defconstant +dxbc-op-add+                 #x000)
  (defconstant +dxbc-op-and+                 #x001)
  (defconstant +dxbc-op-break+               #x002)
  (defconstant +dxbc-op-breakc+              #x003)
  (defconstant +dxbc-op-continue+            #x007)
  (defconstant +dxbc-op-continuec+           #x008)
  (defconstant +dxbc-op-div+                 #x00E)
  (defconstant +dxbc-op-dp2+                 #x00F)
  (defconstant +dxbc-op-dp3+                 #x010)
  (defconstant +dxbc-op-dp4+                 #x011)
  (defconstant +dxbc-op-else+                #x012)
  (defconstant +dxbc-op-endif+               #x015)
  (defconstant +dxbc-op-endloop+             #x016)
  (defconstant +dxbc-op-eq+                  #x018)
  (defconstant +dxbc-op-exp+                 #x019)
  (defconstant +dxbc-op-frc+                 #x01A)
  (defconstant +dxbc-op-ftoi+                #x01B)
  (defconstant +dxbc-op-ftou+                #x01C)
  (defconstant +dxbc-op-ge+                  #x01D)
  (defconstant +dxbc-op-iadd+                #x01E)
  (defconstant +dxbc-op-if+                  #x01F)
  (defconstant +dxbc-op-ieq+                 #x020)
  (defconstant +dxbc-op-ige+                 #x021)
  (defconstant +dxbc-op-ilt+                 #x022)
  (defconstant +dxbc-op-imad+                #x023)
  (defconstant +dxbc-op-imax+                #x024)
  (defconstant +dxbc-op-imin+                #x025)
  (defconstant +dxbc-op-imul+                #x026)
  (defconstant +dxbc-op-ine+                 #x027)
  (defconstant +dxbc-op-ineg+                #x028)
  (defconstant +dxbc-op-ishl+                #x029)
  (defconstant +dxbc-op-ishr+                #x02A)
  (defconstant +dxbc-op-itof+                #x02B)
  (defconstant +dxbc-op-log+                 #x02F)
  (defconstant +dxbc-op-loop+                #x030)
  (defconstant +dxbc-op-lt+                  #x031)
  (defconstant +dxbc-op-mad+                 #x032)
  (defconstant +dxbc-op-min+                 #x033)
  (defconstant +dxbc-op-max+                 #x034)
  (defconstant +dxbc-op-mov+                 #x036)
  (defconstant +dxbc-op-movc+                #x037)
  (defconstant +dxbc-op-mul+                 #x038)
  (defconstant +dxbc-op-ne+                  #x039)
  (defconstant +dxbc-op-not+                 #x03B)
  (defconstant +dxbc-op-or+                  #x03C)
  (defconstant +dxbc-op-ret+                 #x03E)
  (defconstant +dxbc-op-retc+                #x03F)
  (defconstant +dxbc-op-round-ne+            #x040)
  (defconstant +dxbc-op-round-ni+            #x041)
  (defconstant +dxbc-op-round-pi+            #x042)
  (defconstant +dxbc-op-round-z+             #x043)
  (defconstant +dxbc-op-rsq+                 #x044)
  (defconstant +dxbc-op-sqrt+                #x04B)
  (defconstant +dxbc-op-sincos+              #x04D)
  (defconstant +dxbc-op-udiv+                #x04E)
  (defconstant +dxbc-op-ult+                 #x04F)
  (defconstant +dxbc-op-uge+                 #x050)
  (defconstant +dxbc-op-umul+                #x051)
  (defconstant +dxbc-op-umad+                #x052)
  (defconstant +dxbc-op-umax+                #x053)
  (defconstant +dxbc-op-umin+                #x054)
  (defconstant +dxbc-op-ushr+                #x055)
  (defconstant +dxbc-op-utof+                #x056)
  (defconstant +dxbc-op-xor+                 #x057)
  (defconstant +dxbc-op-dcl-cbuffer+         #x059)
  (defconstant +dxbc-op-dcl-input+           #x05F)
  (defconstant +dxbc-op-dcl-output+          #x065)
  (defconstant +dxbc-op-dcl-temps+           #x068)
  (defconstant +dxbc-op-dcl-globalflags+     #x06A)
  (defconstant +dxbc-op-rcp+                 #x081)
  (defconstant +dxbc-op-f32tof16+            #x082)
  (defconstant +dxbc-op-f16tof32+            #x083)
  (defconstant +dxbc-op-countbits+           #x086)
  (defconstant +dxbc-op-firstbit-hi+         #x087)
  (defconstant +dxbc-op-firstbit-lo+         #x088)
  (defconstant +dxbc-op-firstbit-shi+        #x089)
  (defconstant +dxbc-op-ubfe+                #x08A)
  (defconstant +dxbc-op-ibfe+                #x08B)
  (defconstant +dxbc-op-bfi+                 #x08C)
  (defconstant +dxbc-op-bfrev+               #x08D)
  (defconstant +dxbc-op-dcl-thread-group+    #x09B)
  (defconstant +dxbc-op-dcl-uav-raw+         #x09D)
  (defconstant +dxbc-op-dcl-uav-structured+  #x09E)
  (defconstant +dxbc-op-dcl-tgsm-raw+        #x09F)
  (defconstant +dxbc-op-dcl-tgsm-structured+ #x0A0)
  (defconstant +dxbc-op-dcl-res-raw+         #x0A1)
  (defconstant +dxbc-op-dcl-res-structured+  #x0A2)
  (defconstant +dxbc-op-ld-raw+              #x0A5)
  (defconstant +dxbc-op-store-raw+           #x0A6)
  (defconstant +dxbc-op-ld-structured+       #x0A7)
  (defconstant +dxbc-op-store-structured+    #x0A8)
  (defconstant +dxbc-op-atomic-and+          #x0A9)
  (defconstant +dxbc-op-atomic-or+           #x0AA)
  (defconstant +dxbc-op-atomic-xor+          #x0AB)
  (defconstant +dxbc-op-atomic-cmp-store+    #x0AC)
  (defconstant +dxbc-op-atomic-iadd+         #x0AD)
  (defconstant +dxbc-op-atomic-imax+         #x0AE)
  (defconstant +dxbc-op-atomic-imin+         #x0AF)
  (defconstant +dxbc-op-atomic-umax+         #x0B0)
  (defconstant +dxbc-op-atomic-umin+         #x0B1)
  (defconstant +dxbc-op-imm-atomic-iadd+     #x0B4)
  (defconstant +dxbc-op-imm-atomic-and+      #x0B5)
  (defconstant +dxbc-op-imm-atomic-or+       #x0B6)
  (defconstant +dxbc-op-imm-atomic-xor+      #x0B7)
  (defconstant +dxbc-op-imm-atomic-exch+     #x0B8)
  (defconstant +dxbc-op-imm-atomic-cmp-exch+ #x0B9)
  (defconstant +dxbc-op-imm-atomic-imax+     #x0BA)
  (defconstant +dxbc-op-imm-atomic-imin+     #x0BB)
  (defconstant +dxbc-op-imm-atomic-umax+     #x0BC)
  (defconstant +dxbc-op-imm-atomic-umin+     #x0BD)
  (defconstant +dxbc-op-sync+                #x0BE))

;;; ---- Token field encode/decode helpers (static subset) ----

(defun dxbc-version-token (prog-type major minor)
  (declare (type (unsigned-byte 16) prog-type) (type (unsigned-byte 8) major minor))
  (logior (ash (ldb (byte 16 0) prog-type) 16)
          (ash (ldb (byte 4 0) major) 4)
          (ldb (byte 4 0) minor)))

(defun dxbc-version-type (tok)
  (declare (type (unsigned-byte 32) tok))
  (ldb (byte 16 16) tok))

(defun dxbc-version-major (tok)
  (declare (type (unsigned-byte 32) tok))
  (ldb (byte 4 4) tok))

(defun dxbc-version-minor (tok)
  (declare (type (unsigned-byte 32) tok))
  (ldb (byte 4 0) tok))

(defun dxbc-opcode-token (opcode len &optional (controls 0) (ext 0))
  (declare (type (unsigned-byte 16) opcode)
           (type (unsigned-byte 8) len ext)
           (type (unsigned-byte 32) controls))
  (logior (ldb (byte 11 0) opcode)
          (logand controls #x00FFF800)
          (ash (ldb (byte 7 0) len) 24)
          (if (/= ext 0) +dxbc-insn-ext+ 0)))

(defun dxbc-opcode-of (tok)
  (declare (type (unsigned-byte 32) tok))
  (ldb (byte 11 0) tok))

(defun dxbc-insn-length-of (tok)
  (declare (type (unsigned-byte 32) tok))
  (ldb (byte 7 24) tok))

(defun dxbc-insn-sat-p (tok)
  (declare (type (unsigned-byte 32) tok))
  (/= (logand tok +dxbc-insn-sat+) 0))

(defun dxbc-insn-nz-p (tok)
  (declare (type (unsigned-byte 32) tok))
  (/= (logand tok +dxbc-insn-nz+) 0))

(defun dxbc-insn-ext-p (tok)
  (declare (type (unsigned-byte 32) tok))
  (/= (logand tok +dxbc-insn-ext+) 0))

(defun dxbc-swizzle (x y z w)
  (declare (type (unsigned-byte 8) x y z w))
  (logior (ldb (byte 2 0) x)
          (ash (ldb (byte 2 0) y) 2)
          (ash (ldb (byte 2 0) z) 4)
          (ash (ldb (byte 2 0) w) 6)))

(defun dxbc-swizzle-comp (swz lane)
  (declare (type (unsigned-byte 8) swz lane))
  (ldb (byte 2 (* 2 (ldb (byte 2 0) lane))) swz))

(defun dxbc-operand-token (num-comp sel-mode sel-bits reg-type
                           &optional (dim 0) (rep0 0) (rep1 0) (ext 0))
  (declare (type (unsigned-byte 8) num-comp sel-mode sel-bits reg-type dim rep0 rep1 ext))
  (logior (ldb (byte 2 0) num-comp)
          (ash (ldb (byte 2 0) sel-mode) 2)
          (ash (ldb (byte 8 0) sel-bits) 4)
          (ash (ldb (byte 8 0) reg-type) 12)
          (ash (ldb (byte 2 0) dim) 20)
          (ash (ldb (byte 3 0) rep0) 22)
          (ash (ldb (byte 3 0) rep1) 25)
          (if (/= ext 0) #x80000000 0)))

(defun dxbc-opmod-token (mod)
  (declare (type (unsigned-byte 8) mod))
  (logior 1 (ash (ldb (byte 8 0) mod) 6)))

;;; ---- DXBC Instruction Registry ----

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defstruct (dxbc-inst (:conc-name dxbci-))
    name          ; canonical mnemonic, e.g. "iadd", "ieq", "firstbit_hi", "mad"
    class         ; "Arithmetic", "Bit", "Comparison", "Select", "Conversion", "Float", "Math", "Memory", "Atomic", "Sync", "Control"
    params        ; operand parameter list
    opcode        ; SM 5.0/5.1 opcode constant
    dst-count     ; 0, 1, or 2 (or :hi/:lo/:q/:r/:sin/:cos sub-slot for 2-dst ops)
    dst-slot      ; 0 (normal or first dst), 1 (second dst), nil (void)
    result-class  ; :same :int :float :void
    sem)          ; dxbc-sem struct once DEFDXBC defines it

  (defvar *dxbc-insts* (make-hash-table :test 'equal))
  (defvar *dxbc-inst-list* nil)

  (defun dxbc-norm-name (x)
    (string-downcase (if (symbolp x) (symbol-name x) x)))

  (defun dxbc-register-inst (name class params opcode &key (dst-count 1) (dst-slot 0) (result-class :same))
    (let* ((k (dxbc-norm-name name))
           (existing (gethash k *dxbc-insts*))
           (inst (or existing
                     (make-dxbc-inst :name k :class class :params params
                                     :opcode opcode :dst-count dst-count
                                     :dst-slot dst-slot :result-class result-class))))
      (setf (dxbci-class inst) class
            (dxbci-params inst) params
            (dxbci-opcode inst) opcode
            (dxbci-dst-count inst) dst-count
            (dxbci-dst-slot inst) dst-slot
            (dxbci-result-class inst) result-class)
      (unless existing
        (setf (gethash k *dxbc-insts*) inst)
        (push inst *dxbc-inst-list*))
      inst))

  (defun dxbc-find-inst (name &optional (errorp t))
    (let ((i (gethash (dxbc-norm-name name) *dxbc-insts*)))
      (or i (and errorp (error "unknown DXBC instruction ~S" name)))))

  (defun dxbc-inst-list ()
    "All registered DXBC instructions, sorted by name."
    (sort (copy-list *dxbc-inst-list*) #'string< :key #'dxbci-name))

  (dolist (spec
           `(;; Integer arithmetic
             ("iadd"         "Arithmetic" (a b)       ,+dxbc-op-iadd+         1 0 :same)
             ("ineg"         "Arithmetic" (a)         ,+dxbc-op-ineg+         1 0 :same)
             ("imul.lo"      "Arithmetic" (a b)       ,+dxbc-op-imul+         2 1 :same)
             ("imul.hi"      "Arithmetic" (a b)       ,+dxbc-op-imul+         2 0 :same)
             ("umul.lo"      "Arithmetic" (a b)       ,+dxbc-op-umul+         2 1 :same)
             ("umul.hi"      "Arithmetic" (a b)       ,+dxbc-op-umul+         2 0 :same)
             ("udiv.q"       "Arithmetic" (a b)       ,+dxbc-op-udiv+         2 0 :same)
             ("udiv.r"       "Arithmetic" (a b)       ,+dxbc-op-udiv+         2 1 :same)
             ("imad"         "Arithmetic" (a b c)     ,+dxbc-op-imad+         1 0 :same)
             ("umad"         "Arithmetic" (a b c)     ,+dxbc-op-umad+         1 0 :same)
             ("imin"         "Arithmetic" (a b)       ,+dxbc-op-imin+         1 0 :same)
             ("imax"         "Arithmetic" (a b)       ,+dxbc-op-imax+         1 0 :same)
             ("umin"         "Arithmetic" (a b)       ,+dxbc-op-umin+         1 0 :same)
             ("umax"         "Arithmetic" (a b)       ,+dxbc-op-umax+         1 0 :same)
             ;; Bitwise, shifts, bitfields
             ("and"          "Bit"        (a b)       ,+dxbc-op-and+          1 0 :same)
             ("or"           "Bit"        (a b)       ,+dxbc-op-or+           1 0 :same)
             ("xor"          "Bit"        (a b)       ,+dxbc-op-xor+          1 0 :same)
             ("not"          "Bit"        (a)         ,+dxbc-op-not+          1 0 :same)
             ("ishl"         "Bit"        (a b)       ,+dxbc-op-ishl+         1 0 :same)
             ("ushr"         "Bit"        (a b)       ,+dxbc-op-ushr+         1 0 :same)
             ("ishr"         "Bit"        (a b)       ,+dxbc-op-ishr+         1 0 :same)
             ("ubfe"         "Bit"        (w o a)     ,+dxbc-op-ubfe+         1 0 :same)
             ("ibfe"         "Bit"        (w o a)     ,+dxbc-op-ibfe+         1 0 :same)
             ("bfi"          "Bit"        (w o ins b) ,+dxbc-op-bfi+          1 0 :same)
             ("bfrev"        "Bit"        (a)         ,+dxbc-op-bfrev+        1 0 :same)
             ("countbits"    "Bit"        (a)         ,+dxbc-op-countbits+    1 0 :same)
             ("firstbit_lo"  "Bit"        (a)         ,+dxbc-op-firstbit-lo+  1 0 :same)
             ("firstbit_hi"  "Bit"        (a)         ,+dxbc-op-firstbit-hi+  1 0 :same)
             ("firstbit_shi" "Bit"        (a)         ,+dxbc-op-firstbit-shi+ 1 0 :same)
             ;; Integer comparisons (produce #xFFFFFFFF or 0)
             ("ieq"          "Comparison" (a b)       ,+dxbc-op-ieq+          1 0 :int)
             ("ine"          "Comparison" (a b)       ,+dxbc-op-ine+          1 0 :int)
             ("uge"          "Comparison" (a b)       ,+dxbc-op-uge+          1 0 :int)
             ("ult"          "Comparison" (a b)       ,+dxbc-op-ult+          1 0 :int)
             ("ige"          "Comparison" (a b)       ,+dxbc-op-ige+          1 0 :int)
             ("ilt"          "Comparison" (a b)       ,+dxbc-op-ilt+          1 0 :int)
             ;; Move & conditional select
             ("mov"          "Select"     (a)         ,+dxbc-op-mov+          1 0 :same)
             ("movc"         "Select"     (c a b)     ,+dxbc-op-movc+         1 0 :same)
             ;; Float arithmetic & math
             ("add"          "Float"      (a b)       ,+dxbc-op-add+          1 0 :same)
             ("mul"          "Float"      (a b)       ,+dxbc-op-mul+          1 0 :same)
             ("div"          "Float"      (a b)       ,+dxbc-op-div+          1 0 :same)
             ("mad"          "Float"      (a b c)     ,+dxbc-op-mad+          1 0 :same)
             ("min"          "Float"      (a b)       ,+dxbc-op-min+          1 0 :same)
             ("max"          "Float"      (a b)       ,+dxbc-op-max+          1 0 :same)
             ("dp2"          "Float"      (ax ay bx by)          ,+dxbc-op-dp2+ 1 0 :same)
             ("dp3"          "Float"      (ax ay az bx by bz)    ,+dxbc-op-dp3+ 1 0 :same)
             ("dp4"          "Float"      (ax ay az aw bx by bz bw) ,+dxbc-op-dp4+ 1 0 :same)
             ("sqrt"         "Math"       (a)         ,+dxbc-op-sqrt+         1 0 :same)
             ("rsq"          "Math"       (a)         ,+dxbc-op-rsq+          1 0 :same)
             ("rcp"          "Math"       (a)         ,+dxbc-op-rcp+          1 0 :same)
             ("exp"          "Math"       (a)         ,+dxbc-op-exp+          1 0 :same)
             ("log"          "Math"       (a)         ,+dxbc-op-log+          1 0 :same)
             ("sincos.sin"   "Math"       (a)         ,+dxbc-op-sincos+       2 0 :same)
             ("sincos.cos"   "Math"       (a)         ,+dxbc-op-sincos+       2 1 :same)
             ("frc"          "Math"       (a)         ,+dxbc-op-frc+          1 0 :same)
             ("round_ne"     "Math"       (a)         ,+dxbc-op-round-ne+     1 0 :same)
             ("round_ni"     "Math"       (a)         ,+dxbc-op-round-ni+     1 0 :same)
             ("round_pi"     "Math"       (a)         ,+dxbc-op-round-pi+     1 0 :same)
             ("round_z"      "Math"       (a)         ,+dxbc-op-round-z+      1 0 :same)
             ;; Float comparisons (produce #xFFFFFFFF or 0)
             ("eq"           "Comparison" (a b)       ,+dxbc-op-eq+           1 0 :int)
             ("ne"           "Comparison" (a b)       ,+dxbc-op-ne+           1 0 :int)
             ("lt"           "Comparison" (a b)       ,+dxbc-op-lt+           1 0 :int)
             ("ge"           "Comparison" (a b)       ,+dxbc-op-ge+           1 0 :int)
             ;; Conversions
             ("ftoi"         "Conversion" (a)         ,+dxbc-op-ftoi+         1 0 :int)
             ("ftou"         "Conversion" (a)         ,+dxbc-op-ftou+         1 0 :int)
             ("itof"         "Conversion" (a)         ,+dxbc-op-itof+         1 0 :float)
             ("utof"         "Conversion" (a)         ,+dxbc-op-utof+         1 0 :float)
             ("f32tof16"     "Conversion" (a)         ,+dxbc-op-f32tof16+     1 0 :int)
             ("f16tof32"     "Conversion" (a)         ,+dxbc-op-f16tof32+     1 0 :float)
             ;; Memory, atomics & sync
             ("ld_structured"       "Memory" (idx off)      ,+dxbc-op-ld-structured+       1 0 :int)
             ("store_structured"    "Memory" (idx off val)  ,+dxbc-op-store-structured+    0 nil :void)
             ("ld_raw"              "Memory" (addr)         ,+dxbc-op-ld-raw+              1 0 :int)
             ("store_raw"           "Memory" (addr val)     ,+dxbc-op-store-raw+           0 nil :void)
             ("imm_atomic_iadd"     "Atomic" (addr val)     ,+dxbc-op-imm-atomic-iadd+     1 0 :int)
             ("imm_atomic_and"      "Atomic" (addr val)     ,+dxbc-op-imm-atomic-and+      1 0 :int)
             ("imm_atomic_or"       "Atomic" (addr val)     ,+dxbc-op-imm-atomic-or+       1 0 :int)
             ("imm_atomic_xor"      "Atomic" (addr val)     ,+dxbc-op-imm-atomic-xor+      1 0 :int)
             ("imm_atomic_imin"     "Atomic" (addr val)     ,+dxbc-op-imm-atomic-imin+     1 0 :int)
             ("imm_atomic_imax"     "Atomic" (addr val)     ,+dxbc-op-imm-atomic-imax+     1 0 :int)
             ("imm_atomic_umin"     "Atomic" (addr val)     ,+dxbc-op-imm-atomic-umin+     1 0 :int)
             ("imm_atomic_umax"     "Atomic" (addr val)     ,+dxbc-op-imm-atomic-umax+     1 0 :int)
             ("imm_atomic_exch"     "Atomic" (addr val)     ,+dxbc-op-imm-atomic-exch+     1 0 :int)
             ("imm_atomic_cmp_exch" "Atomic" (addr cmp val) ,+dxbc-op-imm-atomic-cmp-exch+ 1 0 :int)
             ("sync"                "Sync"   (flags)        ,+dxbc-op-sync+                0 nil :void)))
    (destructuring-bind (name class params op dst-count dst-slot rclass) spec
      (dxbc-register-inst name class params op
                          :dst-count dst-count :dst-slot dst-slot :result-class rclass))))
