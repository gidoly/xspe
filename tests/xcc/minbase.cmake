# SPDX-License-Identifier: GPL-3.0-or-later
# Tests cbcaot --min-base header, relocation, and error checks on PE32+ and standalone ELF64:
#   1. PE32+ DYNAMICBASE template slides ImageBase to --min-base and clears DYNAMIC_BASE | HIGH_ENTROPY_VA.
#   2. PE32+ /FIXED template below --min-base is rejected explicitly.
#   3. Standalone ELF64 with --base >= --min-base places every PT_LOAD segment at or above --min-base.
#   4. Standalone ELF64 with image below --min-base is rejected explicitly.
#   5. u64 overflow in --min-base is rejected by aot-parse-u64.
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")
set(bad)

file(GLOB libc_srcs "${SRC}/tools/xcc/libc/*.c")
list(SORT libc_srcs)

# 1. PE32+ DYNAMICBASE sliding + clearing DYNAMIC_BASE & HIGH_ENTROPY_VA
set(img_x64 "${OUT}/exec_x64.img")
execute_process(COMMAND "${XCC}" -t x86_64-win64 --native --exe "${img_x64}" "${SRC}/tests/xcc/exec.c" ${libc_srcs}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t x86_64-win64 --native --exe exec.c failed (${rc}):\n${o}${e}")
endif()

set(pepy "${SRC}/tests/xcc/peexec.py")
execute_process(COMMAND "${PYTHON}" "${pepy}" make "${OUT}/tpl_dyn.exe" x64 export dyn 0
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "peexec.py make tpl_dyn failed:\n${o}${e}")
endif()
execute_process(COMMAND "${PYTHON}" "${pepy}" make "${OUT}/tpl_fix.exe" x64 coff fixed 0
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "peexec.py make tpl_fix failed:\n${o}${e}")
endif()

execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_dyn.exe" --min-base 0x10000000000
    --exec "${OUT}/out_pe.exe" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    string(APPEND bad "cbcaot --format=coff --min-base failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND "${PYTHON}" -c [=[
import struct, sys
b = open(sys.argv[1], "rb").read()
pe = struct.unpack_from("<I", b, 0x3C)[0]
nsec = struct.unpack_from("<H", b, pe + 6)[0]
optsz = struct.unpack_from("<H", b, pe + 20)[0]
opt = pe + 24
ib = struct.unpack_from("<Q", b, opt + 24)[0]
dc = struct.unpack_from("<H", b, opt + 70)[0]
assert ib >= 0x10000000000, f"ImageBase 0x{ib:x} < 0x10000000000"
assert (dc & 0x0040) == 0, f"DYNAMIC_BASE still set: 0x{dc:04x}"
assert (dc & 0x0020) == 0, f"HIGH_ENTROPY_VA still set: 0x{dc:04x}"
sh = opt + optsz
names = [b[sh + 40 * i : sh + 40 * i + 8].rstrip(b"\0") for i in range(nsec)]
assert b".aottxt" in names and b".aotdat" in names and b".aotrel" in names, names
]=] "${OUT}/out_pe.exe" OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
    if(NOT vrc EQUAL 0)
        string(APPEND bad "PE --min-base header check failed (${vrc}):\n${vo}${ve}\n")
    endif()
endif()

# 2. PE32+ /FIXED below --min-base must fail explicitly
execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_fix.exe" --min-base 0x10000000000
    --exec "${OUT}/out_pe_fix.exe" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "is below --min-base")
    string(APPEND bad "cbcaot accepted /FIXED PE below --min-base (${rc}):\n${o}${e}\n")
endif()

# 3. Standalone ELF64 with --base 0x20000000 and --min-base 0x20000000
set(tiny_c "${OUT}/tiny.c")
file(WRITE "${tiny_c}" "static int g = 42; int main(void) { return g; } int __xcc_start(void) { return main(); }\n")
set(img_elf "${OUT}/tiny_elf.img")
execute_process(COMMAND "${XCC}" -t x86_64-sysv --base 0x20000000 --native --exe "${img_elf}" "${tiny_c}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t x86_64-sysv --base 0x20000000 failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND "${CBCAOT}" --format=elf --standalone --min-base 0x20000000
    --exec "${OUT}/out_elf_ok" "${img_elf}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    string(APPEND bad "cbcaot --format=elf --standalone --min-base failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND "${PYTHON}" -c [=[
import struct, sys
e = open(sys.argv[1], "rb").read()
assert e[:4] == b"\x7fELF"
phoff = struct.unpack_from("<Q", e, 32)[0]
phent = struct.unpack_from("<H", e, 54)[0]
phnum = struct.unpack_from("<H", e, 56)[0]
loads = [struct.unpack_from("<Q", e, phoff + i * phent + 16)[0]
         for i in range(phnum) if struct.unpack_from("<I", e, phoff + i * phent)[0] == 1]
assert len(loads) >= 2, loads
assert all(v >= 0x20000000 for v in loads), [hex(v) for v in loads]
]=] "${OUT}/out_elf_ok" OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
    if(NOT vrc EQUAL 0)
        string(APPEND bad "ELF --min-base PT_LOAD check failed (${vrc}):\n${vo}${ve}\n")
    endif()
endif()

# 4. Standalone ELF64 with image base below --min-base must fail explicitly
execute_process(COMMAND "${CBCAOT}" --format=elf --standalone --min-base 0x40000000
    --exec "${OUT}/out_elf_fail" "${img_elf}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "below --min-base")
    string(APPEND bad "cbcaot accepted standalone ELF below --min-base (${rc}):\n${o}${e}\n")
endif()

# 5. u64 overflow in --min-base must be rejected
execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_dyn.exe" --min-base 0x10000000000000000
    --exec "${OUT}/out_ovf.exe" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "--min-base")
    string(APPEND bad "cbcaot accepted overflowing --min-base (${rc}):\n${o}${e}\n")
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
