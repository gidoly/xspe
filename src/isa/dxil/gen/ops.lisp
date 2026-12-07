;;;; ops.lisp - DXIL and LLVM 3.7 bitcode opcode and instruction tables ([DXILSPEC], [LLVM37BC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Compile-time tables for DXIL (DirectX Intermediate Language, SM 6.0+)
;;;; operations, LLVM 3.7 bitcode block IDs, record codes, binop/cast/cmp
;;;; encodings, and dx.op.* intrinsic opcodes.
;;;;
;;;; Sources:
;;;;   [DXILSPEC] DirectXShaderCompiler include/dxc/DXIL/DxilConstants.h, docs/DXIL.rst
;;;;   [LLVM37BC] LLVM 3.7 include/llvm/Bitcode/LLVMBitCodes.h, IR/InstrTypes.h

(in-package :isa.dxil)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; ---- LLVM 3.7 Bitstream / Bitcode Constants ([LLVM37BC]) ----

  (defconstant +dxil-bc-magic+        #xDEC04342) ; "BC\xC0\xDE" little-endian
  (defconstant +dxil-dxbc-magic+      #x43425844) ; "DXBC"
  (defconstant +dxil-part-magic+      #x4C495844) ; "DXIL"

  ;; Block IDs
  (defconstant +bc-blockinfo+         0)
  (defconstant +bc-module+            8)
  (defconstant +bc-paramattr+         9)
  (defconstant +bc-paramattr-group+   10)
  (defconstant +bc-constants+         11)
  (defconstant +bc-function+          12)
  (defconstant +bc-value-symtab+      14)
  (defconstant +bc-metadata+          15)
  (defconstant +bc-metadata-attach+   16)
  (defconstant +bc-type+              17)

  ;; Module block record codes
  (defconstant +mod-version+          1)
  (defconstant +mod-triple+           2)
  (defconstant +mod-datalayout+       3)
  (defconstant +mod-function+         8)

  ;; Type block record codes
  (defconstant +type-numentry+        1)
  (defconstant +type-void+            2)
  (defconstant +type-float+           3)
  (defconstant +type-double+          4)
  (defconstant +type-label+           5)
  (defconstant +type-integer+         7)
  (defconstant +type-pointer+         8)
  (defconstant +type-half+            10)
  (defconstant +type-array+           11)
  (defconstant +type-metadata+        16)
  (defconstant +type-struct-anon+     18)
  (defconstant +type-struct-name+     19)
  (defconstant +type-struct-named+    20)
  (defconstant +type-function+        21)

  ;; Constants block record codes
  (defconstant +cst-settype+          1)
  (defconstant +cst-null+             2)
  (defconstant +cst-undef+            3)
  (defconstant +cst-integer+          4)
  (defconstant +cst-float+            6)
  (defconstant +cst-data+             22)

  ;; Function block record codes
  (defconstant +func-declareblocks+   1)
  (defconstant +func-inst-binop+      2)
  (defconstant +func-inst-cast+       3)
  (defconstant +func-inst-ret+        10)
  (defconstant +func-inst-br+         11)
  (defconstant +func-inst-alloca+     19)
  (defconstant +func-inst-load+       20)
  (defconstant +func-inst-extractval+ 26)
  (defconstant +func-inst-cmp2+       28)
  (defconstant +func-inst-vselect+    29)
  (defconstant +func-inst-call+       34)
  (defconstant +func-inst-store+      44)

  ;; Metadata block record codes
  (defconstant +md-string+            1)
  (defconstant +md-value+             2)
  (defconstant +md-node+              3)
  (defconstant +md-name+              4)
  (defconstant +md-named-node+        10)

  ;; Value symbol table record codes
  (defconstant +vst-entry+            1)

  ;; ParamAttr record codes
  (defconstant +pa-entry+             2)
  (defconstant +pa-grp-entry+         3)

  ;; LLVM binary operator codes (LLVMBitCodes.h BinaryOpcodes)
  (defconstant +binop-add+            0)
  (defconstant +binop-sub+            1)
  (defconstant +binop-mul+            2)
  (defconstant +binop-udiv+           3)
  (defconstant +binop-sdiv+           4)  ; also fdiv for float operands
  (defconstant +binop-urem+           5)
  (defconstant +binop-srem+           6)  ; also frem for float operands
  (defconstant +binop-shl+            7)
  (defconstant +binop-lshr+           8)
  (defconstant +binop-ashr+           9)
  (defconstant +binop-and+            10)
  (defconstant +binop-or+             11)
  (defconstant +binop-xor+            12)

  ;; LLVM cast operator codes (LLVMBitCodes.h CastOpcodes)
  (defconstant +cast-trunc+           0)
  (defconstant +cast-zext+            1)
  (defconstant +cast-sext+            2)
  (defconstant +cast-fptoui+          3)
  (defconstant +cast-fptosi+          4)
  (defconstant +cast-uitofp+          5)
  (defconstant +cast-sitofp+          6)
  (defconstant +cast-fptrunc+         7)
  (defconstant +cast-fpext+           8)
  (defconstant +cast-bitcast+         11)

  ;; LLVM comparison predicates (InstrTypes.h CmpInst::Predicate)
  (defconstant +fcmp-false+           0)
  (defconstant +fcmp-oeq+             1)
  (defconstant +fcmp-ogt+             2)
  (defconstant +fcmp-oge+             3)
  (defconstant +fcmp-olt+             4)
  (defconstant +fcmp-ole+             5)
  (defconstant +fcmp-one+             6)
  (defconstant +fcmp-ord+             7)
  (defconstant +fcmp-uno+             8)
  (defconstant +fcmp-ueq+             9)
  (defconstant +fcmp-ugt+             10)
  (defconstant +fcmp-uge+             11)
  (defconstant +fcmp-ult+             12)
  (defconstant +fcmp-ule+             13)
  (defconstant +fcmp-une+             14)
  (defconstant +fcmp-true+            15)

  (defconstant +icmp-eq+              32)
  (defconstant +icmp-ne+              33)
  (defconstant +icmp-ugt+             34)
  (defconstant +icmp-uge+             35)
  (defconstant +icmp-ult+             36)
  (defconstant +icmp-ule+             37)
  (defconstant +icmp-sgt+             38)
  (defconstant +icmp-sge+             39)
  (defconstant +icmp-slt+             40)
  (defconstant +icmp-sle+             41)

  ;; DXIL dx.op.* opcodes ([DXILSPEC] DxilConstants.h CoreOps::OpCode)
  (defconstant +dxop-loadinput+       4)
  (defconstant +dxop-storeoutput+     5)
  (defconstant +dxop-fabs+            6)
  (defconstant +dxop-isnan+           8)
  (defconstant +dxop-isinf+           9)
  (defconstant +dxop-cos+             12)
  (defconstant +dxop-sin+             13)
  (defconstant +dxop-exp+             21)
  (defconstant +dxop-frc+             22)
  (defconstant +dxop-log+             23)
  (defconstant +dxop-sqrt+            24)
  (defconstant +dxop-rsqrt+           25)
  (defconstant +dxop-round-ne+        26)
  (defconstant +dxop-round-ni+        27)
  (defconstant +dxop-round-pi+        28)
  (defconstant +dxop-round-z+         29)
  (defconstant +dxop-bfrev+           30)
  (defconstant +dxop-countbits+       31)
  (defconstant +dxop-firstbitlo+      32)
  (defconstant +dxop-firstbithi+      33)
  (defconstant +dxop-firstbitshi+     34)
  (defconstant +dxop-fmax+            35)
  (defconstant +dxop-fmin+            36)
  (defconstant +dxop-imax+            37)
  (defconstant +dxop-imin+            38)
  (defconstant +dxop-umax+            39)
  (defconstant +dxop-umin+            40)
  (defconstant +dxop-fmad+            46)
  (defconstant +dxop-fma+             47)
  (defconstant +dxop-imad+            48)
  (defconstant +dxop-umad+            49)
  (defconstant +dxop-ibfe+            51)
  (defconstant +dxop-ubfe+            52)
  (defconstant +dxop-bfi+             53)
  (defconstant +dxop-dot2+            54)
  (defconstant +dxop-dot3+            55)
  (defconstant +dxop-dot4+            56)
  (defconstant +dxop-createhandle+    57)
  (defconstant +dxop-cbufferloadlegacy+ 59)
  (defconstant +dxop-sample+          60)
  (defconstant +dxop-samplebias+      61)
  (defconstant +dxop-samplelevel+     62)
  (defconstant +dxop-samplegrad+      63)
  (defconstant +dxop-samplecmp+       64)
  (defconstant +dxop-samplecmplz+     65)
  (defconstant +dxop-bufferload+      68)
  (defconstant +dxop-bufferstore+     69)
  (defconstant +dxop-atomicbinop+     78)
  (defconstant +dxop-atomiccmpxchg+   79)
  (defconstant +dxop-barrier+         80)
  (defconstant +dxop-discard+         82)
  (defconstant +dxop-derivx+          83)
  (defconstant +dxop-derivy+          84)
  (defconstant +dxop-threadid+        93)
  (defconstant +dxop-groupid+         94)
  (defconstant +dxop-threadidingroup+ 95)
  (defconstant +dxop-flatthreadid+    96)

  ;; ---- DXIL Instruction Registry ----

  (defstruct (dxil-inst (:conc-name dxili-))
    name          ; canonical mnemonic, e.g. "add", "icmp.ult", "firstbithi", "fmad"
    class         ; category: "Arithmetic", "Bit", "Comparison", "Select", "Conversion", "Float", "Math", "Memory", "Atomic", "Sync", "SysVal"
    params        ; operand list
    kind          ; :binop :icmp :fcmp :select :cast :dxop-unary :dxop-unarybits :dxop-binary :dxop-tertiary :dxop-quaternary :dxop-special :dxop-dot :dxop-mem :dxop-atomic :dxop-barrier :dxop-sysval
    code          ; LLVM opcode / cmp pred / dx.op number
    subcode       ; optional sub-opcode (e.g. atomicBinOp subop)
    result-class  ; :same :bool :int :float :void
    sem)          ; dxil-sem struct once DEFDXIL defines it

  (defvar *dxil-insts* (make-hash-table :test 'equal))
  (defvar *dxil-inst-list* nil)

  (defun dxil-norm-name (x)
    (string-downcase (if (symbolp x) (symbol-name x) x)))

  (defun dxil-register-inst (name class params kind code &key subcode (result-class :same))
    (let* ((k (dxil-norm-name name))
           (existing (gethash k *dxil-insts*))
           (inst (or existing
                     (make-dxil-inst :name k :class class :params params
                                     :kind kind :code code :subcode subcode
                                     :result-class result-class))))
      (setf (dxili-class inst) class
            (dxili-params inst) params
            (dxili-kind inst) kind
            (dxili-code inst) code
            (dxili-subcode inst) subcode
            (dxili-result-class inst) result-class)
      (unless existing
        (setf (gethash k *dxil-insts*) inst)
        (push inst *dxil-inst-list*))
      inst))

  (defun dxil-find-inst (name &optional (errorp t))
    (let ((i (gethash (dxil-norm-name name) *dxil-insts*)))
      (or i (and errorp (error "unknown DXIL instruction ~S" name)))))

  (defun dxil-inst-list ()
    "All registered DXIL instructions, sorted by name."
    (sort (copy-list *dxil-inst-list*) #'string< :key #'dxili-name))

  ;; Register LLVM 3.7 core instructions & DXIL dx.op.* intrinsics
  (dolist (spec
           `(;; Integer binary operations (LLVM 3.7)
             ("add"         "Arithmetic" (a b)     :binop ,+binop-add+  nil :same)
             ("sub"         "Arithmetic" (a b)     :binop ,+binop-sub+  nil :same)
             ("mul"         "Arithmetic" (a b)     :binop ,+binop-mul+  nil :same)
             ("udiv"        "Arithmetic" (a b)     :binop ,+binop-udiv+ nil :same)
             ("sdiv"        "Arithmetic" (a b)     :binop ,+binop-sdiv+ nil :same)
             ("urem"        "Arithmetic" (a b)     :binop ,+binop-urem+ nil :same)
             ("srem"        "Arithmetic" (a b)     :binop ,+binop-srem+ nil :same)
             ("shl"         "Bit"        (a b)     :binop ,+binop-shl+  nil :same)
             ("lshr"        "Bit"        (a b)     :binop ,+binop-lshr+ nil :same)
             ("ashr"        "Bit"        (a b)     :binop ,+binop-ashr+ nil :same)
             ("and"         "Bit"        (a b)     :binop ,+binop-and+  nil :same)
             ("or"          "Bit"        (a b)     :binop ,+binop-or+   nil :same)
             ("xor"         "Bit"        (a b)     :binop ,+binop-xor+  nil :same)
             ;; DXIL integer intrinsics
             ("imin"        "Arithmetic" (a b)     :dxop-binary ,+dxop-imin+ nil :same)
             ("imax"        "Arithmetic" (a b)     :dxop-binary ,+dxop-imax+ nil :same)
             ("umin"        "Arithmetic" (a b)     :dxop-binary ,+dxop-umin+ nil :same)
             ("umax"        "Arithmetic" (a b)     :dxop-binary ,+dxop-umax+ nil :same)
             ("imad"        "Arithmetic" (a b c)   :dxop-tertiary ,+dxop-imad+ nil :same)
             ("umad"        "Arithmetic" (a b c)   :dxop-tertiary ,+dxop-umad+ nil :same)
             ("bfrev"       "Bit"        (a)       :dxop-unary ,+dxop-bfrev+ nil :same)
             ("countbits"   "Bit"        (a)       :dxop-unarybits ,+dxop-countbits+ nil :int)
             ("firstbitlo"  "Bit"        (a)       :dxop-unarybits ,+dxop-firstbitlo+ nil :int)
             ("firstbithi"  "Bit"        (a)       :dxop-unarybits ,+dxop-firstbithi+ nil :int)
             ("firstbitshi" "Bit"        (a)       :dxop-unarybits ,+dxop-firstbitshi+ nil :int)
             ("ibfe"        "Bit"        (w o a)   :dxop-tertiary ,+dxop-ibfe+ nil :same)
             ("ubfe"        "Bit"        (w o a)   :dxop-tertiary ,+dxop-ubfe+ nil :same)
             ("bfi"         "Bit"        (w o ins base) :dxop-quaternary ,+dxop-bfi+ nil :same)
             ;; Integer comparisons (LLVM 3.7 icmp)
             ("icmp.eq"     "Comparison" (a b)     :icmp ,+icmp-eq+  nil :bool)
             ("icmp.ne"     "Comparison" (a b)     :icmp ,+icmp-ne+  nil :bool)
             ("icmp.ugt"    "Comparison" (a b)     :icmp ,+icmp-ugt+ nil :bool)
             ("icmp.uge"    "Comparison" (a b)     :icmp ,+icmp-uge+ nil :bool)
             ("icmp.ult"    "Comparison" (a b)     :icmp ,+icmp-ult+ nil :bool)
             ("icmp.ule"    "Comparison" (a b)     :icmp ,+icmp-ule+ nil :bool)
             ("icmp.sgt"    "Comparison" (a b)     :icmp ,+icmp-sgt+ nil :bool)
             ("icmp.sge"    "Comparison" (a b)     :icmp ,+icmp-sge+ nil :bool)
             ("icmp.slt"    "Comparison" (a b)     :icmp ,+icmp-slt+ nil :bool)
             ("icmp.sle"    "Comparison" (a b)     :icmp ,+icmp-sle+ nil :bool)
             ;; Selection & casts (LLVM 3.7)
             ("select"      "Select"     (c a b)   :select 29 nil :same)
             ("trunc"       "Conversion" (a)       :cast ,+cast-trunc+   nil :int)
             ("zext"        "Conversion" (a)       :cast ,+cast-zext+    nil :int)
             ("sext"        "Conversion" (a)       :cast ,+cast-sext+    nil :int)
             ("bitcast"     "Conversion" (a)       :cast ,+cast-bitcast+ nil :same)
             ;; Float binary operations (LLVM 3.7)
             ("fadd"        "Float"      (a b)     :binop ,+binop-add+  nil :same)
             ("fsub"        "Float"      (a b)     :binop ,+binop-sub+  nil :same)
             ("fmul"        "Float"      (a b)     :binop ,+binop-mul+  nil :same)
             ("fdiv"        "Float"      (a b)     :binop ,+binop-sdiv+ nil :same)
             ("frem"        "Float"      (a b)     :binop ,+binop-srem+ nil :same)
             ;; DXIL float & math intrinsics
             ("fabs"        "Float"      (a)       :dxop-unary ,+dxop-fabs+     nil :same)
             ("fmin"        "Float"      (a b)     :dxop-binary ,+dxop-fmin+    nil :same)
             ("fmax"        "Float"      (a b)     :dxop-binary ,+dxop-fmax+    nil :same)
             ("fmad"        "Float"      (a b c)   :dxop-tertiary ,+dxop-fmad+  nil :same)
             ("fma"         "Float"      (a b c)   :dxop-tertiary ,+dxop-fma+   nil :same)
             ("sqrt"        "Math"       (a)       :dxop-unary ,+dxop-sqrt+     nil :same)
             ("rsqrt"       "Math"       (a)       :dxop-unary ,+dxop-rsqrt+    nil :same)
             ("exp"         "Math"       (a)       :dxop-unary ,+dxop-exp+      nil :same)
             ("log"         "Math"       (a)       :dxop-unary ,+dxop-log+      nil :same)
             ("sin"         "Math"       (a)       :dxop-unary ,+dxop-sin+      nil :same)
             ("cos"         "Math"       (a)       :dxop-unary ,+dxop-cos+      nil :same)
             ("frc"         "Float"      (a)       :dxop-unary ,+dxop-frc+      nil :same)
             ("round_ne"    "Float"      (a)       :dxop-unary ,+dxop-round-ne+ nil :same)
             ("round_ni"    "Float"      (a)       :dxop-unary ,+dxop-round-ni+ nil :same)
             ("round_pi"    "Float"      (a)       :dxop-unary ,+dxop-round-pi+ nil :same)
             ("round_z"     "Float"      (a)       :dxop-unary ,+dxop-round-z+  nil :same)
             ("isnan"       "Comparison" (a)       :dxop-special ,+dxop-isnan+  nil :bool)
             ("isinf"       "Comparison" (a)       :dxop-special ,+dxop-isinf+  nil :bool)
             ("dot2"        "Math"       (ax ay bx by)             :dxop-dot ,+dxop-dot2+ nil :same)
             ("dot3"        "Math"       (ax ay az bx by bz)       :dxop-dot ,+dxop-dot3+ nil :same)
             ("dot4"        "Math"       (ax ay az aw bx by bz bw) :dxop-dot ,+dxop-dot4+ nil :same)
             ;; Float comparisons (LLVM 3.7 fcmp)
             ("fcmp.oeq"    "Comparison" (a b)     :fcmp ,+fcmp-oeq+ nil :bool)
             ("fcmp.one"    "Comparison" (a b)     :fcmp ,+fcmp-one+ nil :bool)
             ("fcmp.olt"    "Comparison" (a b)     :fcmp ,+fcmp-olt+ nil :bool)
             ("fcmp.ole"    "Comparison" (a b)     :fcmp ,+fcmp-ole+ nil :bool)
             ("fcmp.ogt"    "Comparison" (a b)     :fcmp ,+fcmp-ogt+ nil :bool)
             ("fcmp.oge"    "Comparison" (a b)     :fcmp ,+fcmp-oge+ nil :bool)
             ("fcmp.ueq"    "Comparison" (a b)     :fcmp ,+fcmp-ueq+ nil :bool)
             ("fcmp.une"    "Comparison" (a b)     :fcmp ,+fcmp-une+ nil :bool)
             ("fcmp.ult"    "Comparison" (a b)     :fcmp ,+fcmp-ult+ nil :bool)
             ("fcmp.ule"    "Comparison" (a b)     :fcmp ,+fcmp-ule+ nil :bool)
             ("fcmp.ugt"    "Comparison" (a b)     :fcmp ,+fcmp-ugt+ nil :bool)
             ("fcmp.uge"    "Comparison" (a b)     :fcmp ,+fcmp-uge+ nil :bool)
             ("fcmp.ord"    "Comparison" (a b)     :fcmp ,+fcmp-ord+ nil :bool)
             ("fcmp.uno"    "Comparison" (a b)     :fcmp ,+fcmp-uno+ nil :bool)
             ;; Float <-> Int / Float conversions (LLVM 3.7)
             ("fptoui"      "Conversion" (a)       :cast ,+cast-fptoui+  nil :int)
             ("fptosi"      "Conversion" (a)       :cast ,+cast-fptosi+  nil :int)
             ("uitofp"      "Conversion" (a)       :cast ,+cast-uitofp+  nil :float)
             ("sitofp"      "Conversion" (a)       :cast ,+cast-sitofp+  nil :float)
             ("fptrunc"     "Conversion" (a)       :cast ,+cast-fptrunc+ nil :float)
             ("fpext"       "Conversion" (a)       :cast ,+cast-fpext+   nil :float)
             ;; Memory, atomics, barriers, system values
             ("bufferload"  "Memory"     (addr)     :dxop-mem ,+dxop-bufferload+  nil :same)
             ("bufferstore" "Memory"     (addr val) :dxop-mem ,+dxop-bufferstore+ nil :void)
             ("atomic.add"  "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 0 :same)
             ("atomic.and"  "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 1 :same)
             ("atomic.or"   "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 2 :same)
             ("atomic.xor"  "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 3 :same)
             ("atomic.imin" "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 4 :same)
             ("atomic.imax" "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 5 :same)
             ("atomic.umin" "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 6 :same)
             ("atomic.umax" "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 7 :same)
             ("atomic.exch" "Atomic"     (addr val) :dxop-atomic ,+dxop-atomicbinop+ 8 :same)
             ("atomic.cas"  "Atomic"     (addr cmp val) :dxop-atomic ,+dxop-atomiccmpxchg+ nil :same)
             ("barrier"     "Sync"       (mode)     :dxop-barrier ,+dxop-barrier+ nil :void)))
    (destructuring-bind (name class params kind code subcode rclass) spec
      (dxil-register-inst name class params kind code :subcode subcode :result-class rclass))))
