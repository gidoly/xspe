# SPDX-License-Identifier: GPL-3.0-or-later
# Regression test for Windows PE32+ cbcaot_exe above-image sliding: cbcaot keeps its PE32+ runtime at
# 0x70000000 for small images and slides ImageBase + template base relocations cleanly above large
# images (> 0x70000000), preserving DYNAMIC_BASE and .aotrel DIR64 base relocations, and runs live on Windows.
# cmake -DXCC=... -DSRC=tests/xcc/pe_runtime_above_image.c -DPYTHON=... -DOUT=... -P pe_runtime_above_image.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")

function(check_case name extra_flag min_base max_base want_out)
    set(exe "${OUT}/${name}.exe")
    execute_process(COMMAND "${XCC}" ${extra_flag} -o "${exe}" "${SRC}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 180)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${name}: xcc -o failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${PYTHON}" -c [=[
import struct, sys
from pathlib import Path

b = Path(sys.argv[1]).read_bytes()
min_base = int(sys.argv[2], 0)
max_base = int(sys.argv[3], 0)
assert b[:2] == b"MZ", "missing MZ header"
pe_off = struct.unpack_from("<I", b, 0x3C)[0]
assert b[pe_off:pe_off + 4] == b"PE\0\0", "missing PE signature"
mach, nsec, _, _, _, opt_sz, chars = struct.unpack_from("<HHIIIHH", b, pe_off + 4)
assert chars & 0x0002, "missing IMAGE_FILE_EXECUTABLE_IMAGE"
opt = pe_off + 24
assert struct.unpack_from("<H", b, opt)[0] == 0x020B, "not PE32+"
img_base, sec_align, file_align = struct.unpack_from("<QII", b, opt + 24)
size_of_image, size_of_headers = struct.unpack_from("<II", b, opt + 56)
dll_chars = struct.unpack_from("<H", b, opt + 70)[0]
ndirs = struct.unpack_from("<I", b, opt + 108)[0]
assert dll_chars & 0x0040, "missing IMAGE_DLLCHARACTERISTICS_DYNAMIC_BASE"
assert img_base % 0x10000 == 0, f"ImageBase 0x{img_base:x} not 64 KiB aligned"
assert min_base <= img_base <= max_base, f"ImageBase 0x{img_base:x} outside [0x{min_base:x}, 0x{max_base:x}]"
assert ndirs >= 6, f"expected >= 6 DataDirectories, got {ndirs}"
rel_rva, rel_sz = struct.unpack_from("<II", b, opt + 112 + 8 * 5)
assert rel_rva != 0 and rel_sz >= 12, f"missing/empty BaseRelocationTable rva=0x{rel_rva:x} sz={rel_sz}"

sh_off = opt + opt_sz
secs = {}
for i in range(nsec):
    sh = sh_off + 40 * i
    nm = b[sh:sh + 8].rstrip(b"\x00").decode("ascii", errors="replace")
    vsz, vrva, rsz, roff = struct.unpack_from("<IIII", b, sh + 8)
    secs[nm] = (vsz, vrva, rsz, roff)
for req in (".aottxt", ".aotdat", ".aotrel"):
    assert req in secs, f"missing {req} section"

def rva_to_file(rva):
    for _, vrva, rsz, roff in secs.values():
        if roff != 0 and vrva <= rva < vrva + rsz:
            return roff + (rva - vrva)
    return None

# Walk BaseRelocationTable and confirm DIR64 entries are well-formed and every relocated 64-bit
# pointer in the image falls inside [img_base, img_base + size_of_image)
rf = rva_to_file(rel_rva)
assert rf is not None and rf + rel_sz <= len(b), "BaseRelocationTable outside file"
pos = 0
dir64_cnt = 0
while pos + 8 <= rel_sz:
    pg, bsz = struct.unpack_from("<II", b, rf + pos)
    if bsz == 0:
        break
    assert bsz >= 8 and pos + bsz <= rel_sz and (bsz % 2) == 0, f"bad reloc block size {bsz}"
    for off in range(8, bsz, 2):
        ent = struct.unpack_from("<H", b, rf + pos + off)[0]
        rtype = ent >> 12
        roff = ent & 0xFFF
        if rtype == 0:
            continue
        assert rtype == 10, f"unexpected reloc type {rtype}"
        tf = rva_to_file(pg + roff)
        assert tf is not None and tf + 8 <= len(b), f"DIR64 RVA 0x{pg + roff:x} not mapped"
        val = struct.unpack_from("<Q", b, tf)[0]
        assert img_base <= val < img_base + size_of_image, (
            f"DIR64 at RVA 0x{pg + roff:x} has 0x{val:x} outside [0x{img_base:x}, 0x{img_base + size_of_image:x})"
        )
        dir64_cnt += 1
    pos += bsz
assert dir64_cnt >= 6, f"expected >= 6 DIR64 entries, got {dir64_cnt}"
print(f"OK {sys.argv[1]}: PE32+ ImageBase=0x{img_base:x} SizeOfImage=0x{size_of_image:x} dir64={dir64_cnt}")
]=] "${exe}" "${min_base}" "${max_base}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${name}: PE32+ inspection failed (${rc}):\n${o}${e}")
    endif()
    message(STATUS "${o}")
    execute_process(COMMAND "${exe}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    string(REPLACE "\r\n" "\n" o "${o}")
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "${want_out}" OR NOT e STREQUAL "")
        message(FATAL_ERROR "${name}: run failed (rc=${rc}):\nstdout: ${o}\nstderr: ${e}\nwant: ${want_out}")
    endif()
endfunction()

check_case(small_img "-DSMALL_IMG" "0x70000000" "0x70000000"
    "pe_runtime_above_image: ok words=1024 tail=deadbeef87654321 qsort=10,40\n")
check_case(big_194g "" "0x78E00000" "0xFFFFFFFF0000"
    "pe_runtime_above_image: ok words=220000000 tail=deadbeef87654321 qsort=10,40\n")
