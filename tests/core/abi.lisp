;; the calling conventions as data (src/core/abi.lisp): each ABI's stack pointer (its encoding and DWARF numbers),
;; frame pointer, link, arguments, results, callee-saved and fixed registers, as the HLEs, the CFI reader and the
;; recompiler's register map read them; a host's ABI by its key

(in-package :core)

(dolist (name '(sysv-x86-64 sysv-i386 aapcs64 mips-o32 mips-eabi32 mips-eabi64 ppc64-elf aapcs32 ppc32-eabi sh-elf))
  (format t "~(~A~) (~A): sp ~A = ~D, dwarf ~D, align ~D, red zone ~D; fp ~A~:[~; optional~]; link ~A~%"
          name (abi name :isa) (abi name :sp) (abi-reg-number name (abi name :sp)) (abi-reg-dwarf name (abi name :sp))
          (abi name :align) (abi name :red-zone) (abi name :fp) (abi name :fp-optional) (abi name :link))
  (format t "  args ~{~A~^ ~} / ~{~A~^ ~}; results ~{~A~^ ~}~%"
          (abi-args name :int) (abi-args name :float) (abi-results name :int))
  (format t "  callee-saved ~{~A~^ ~}; fixed ~{~A~^ ~}~%" (abi name :callee-saved) (abi-fixed-regs name)))
(format t "the integer arguments by number (sysv-x86-64): ~{~D~^ ~}~%"
        (mapcar (lambda (r) (abi-reg-number 'sysv-x86-64 r)) (abi-args 'sysv-x86-64 :int)))
(format t "hosts: ~(~{~A~^ ~}~)~%" (mapcar #'abi-of-host '(:x86-64 :i386 :a64)))
(format t "abi-dwarf sysv-x86-64 :sp ~D, abi-number aapcs64 :link ~D~%"
        (abi-dwarf sysv-x86-64 :sp) (abi-number aapcs64 :link))
;; none: no facts, so nothing a register map, a hook or the stack would take
(format t "none: sp ~A, fp ~A, link ~A, args ~A, results ~A, callee-saved ~A, fixed ~A, align ~A~%"
        (abi 'none :sp) (abi 'none :fp) (abi 'none :link) (abi-args 'none :int) (abi-results 'none :int)
        (abi 'none :callee-saved) (abi-fixed-regs 'none) (abi 'none :align))
(format t "a build model that names no ABI: ~(~A~)~%" (abi-of-build))
(format t "float results: sysv-i386 ~{~A~^ ~}; ppc32-eabi ~{~A~^ ~}; sh-elf ~{~A~^ ~}~%"
        (abi-results 'sysv-i386 :float) (abi-results 'ppc32-eabi :float) (abi-results 'sh-elf :float))
