#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Synthetic PE32+ runtime template builder and PE32+ output verifier for xcc_pe_exec (N4)."""

import struct
import sys

MZ_MAGIC = 0x5A4D
PE_SIG = 0x00004550
PE32PLUS_MAGIC = 0x020B
MACHINE_AMD64 = 0x8664
MACHINE_ARM64 = 0xAA64
CBCLINK1_MAGIC = 0x314B4E494C434243
DLL_DYNAMIC_BASE = 0x0040
IMAGE_REL_BASED_ABSOLUTE = 0
IMAGE_REL_BASED_DIR64 = 10


def align_up(v, a):
    return (v + a - 1) & ~(a - 1)


def make_template(out_path, machine, mode="export", dynbase=True, bss_mb=0, tight_hdr=False):
    """Build a minimal valid PE32+ executable template with aot_rec_step, aot_cbc_sys, cbc_aot_call, cbc_aot_link."""
    sec_align = 0x1000
    file_align = 0x200
    img_base = 0x70000000
    pe_off = 0x80
    opt_sz = 240  # 112 + 16 * 8

    # Sections: .text, .rdata (exports), .data (CBCLINK1), optional .bss, optional .reloc
    secs = []
    # 1. .text: 5 tiny stub functions (16 bytes each)
    text_raw = bytearray(80)
    if machine == MACHINE_AMD64:
        for i in range(5):
            text_raw[16 * i] = 0xC3  # ret
    else:
        for i in range(5):
            struct.pack_into("<I", text_raw, 16 * i, 0xD65F03C0)  # ret
    text_rva = 0x1000
    syms = [
        ("aot_rec_step", 1, 0),
        ("aot_cbc_sys", 1, 16),
        ("cbc_aot_call", 1, 32),
        ("__xcc_errno", 1, 48),
        ("mainCRTStartup", 1, 64),
    ]
    secs.append((b".text\x00\x00\x00", len(text_raw), text_rva, text_raw, 0x60000020))

    # 2. .data: CBCLINK1 struct (56 bytes) + one dummy pointer for template .reloc
    data_rva = 0x2000
    data_raw = bytearray(64)
    struct.pack_into("<Q", data_raw, 0, CBCLINK1_MAGIC)
    struct.pack_into("<Q", data_raw, 56, img_base + text_rva)
    syms.append(("cbc_aot_link", 2, 0))
    secs.append((b".data\x00\x00\x00", len(data_raw), data_rva, data_raw, 0xC0000040))

    next_rva = 0x3000
    exp_rva = 0
    exp_sz = 0
    if mode == "export":
        # Build IMAGE_EXPORT_DIRECTORY in .rdata
        exp_names = sorted([
            ("__xcc_errno", text_rva + 48),
            ("aot_cbc_sys", text_rva + 16),
            ("aot_rec_step", text_rva + 0),
            ("cbc_aot_call", text_rva + 32),
            ("cbc_aot_link", data_rva + 0),
        ])
        rdata = bytearray(512)
        exp_rva = next_rva
        n = len(exp_names)
        addr_off = 40
        name_off = addr_off + 4 * n
        ord_off = name_off + 4 * n
        str_off = ord_off + 2 * n
        dll_name_off = str_off
        dll_name = b"cbcaot_exe.exe\x00"
        rdata[dll_name_off:dll_name_off + len(dll_name)] = dll_name
        str_off += len(dll_name)
        for idx, (nm, rva) in enumerate(exp_names):
            struct.pack_into("<I", rdata, addr_off + 4 * idx, rva)
            struct.pack_into("<I", rdata, name_off + 4 * idx, exp_rva + str_off)
            struct.pack_into("<H", rdata, ord_off + 2 * idx, idx)
            nb = nm.encode("ascii") + b"\x00"
            rdata[str_off:str_off + len(nb)] = nb
            str_off += len(nb)
        struct.pack_into("<IIIIIIIIII", rdata, 0,
                         0, 0, 0, exp_rva + dll_name_off, 1, n, n,
                         exp_rva + addr_off, exp_rva + name_off, exp_rva + ord_off)
        exp_sz = str_off
        secs.append((b".rdata\x00\x00", exp_sz, exp_rva, bytes(rdata[:exp_sz]), 0x40000040))
        next_rva = align_up(exp_rva + exp_sz, sec_align)

    if bss_mb > 0:
        bss_vsize = bss_mb * 1024 * 1024
        secs.append((b".bss\x00\x00\x00\x00", bss_vsize, next_rva, b"", 0xC0000080))
        next_rva = align_up(next_rva + bss_vsize, sec_align)

    rel_rva = 0
    rel_sz = 0
    if dynbase:
        rel_rva = next_rva
        # One template base reloc entry for the dummy pointer at data_rva + 56
        rel_bytes = struct.pack("<IIHH", data_rva, 12, IMAGE_REL_BASED_DIR64 << 12 | 56, 0)
        rel_sz = len(rel_bytes)
        secs.append((b".reloc\x00\x00", rel_sz, rel_rva, rel_bytes, 0x42000040))
        next_rva = align_up(rel_rva + rel_sz, sec_align)

    nsec = len(secs)
    sh_off = pe_off + 24 + opt_sz
    min_hdr = sh_off + 40 * nsec
    # tight_hdr: SizeOfHeaders barely fits existing sections, forcing peexe.lisp to shift sections
    hdr_sz = align_up(min_hdr, file_align) if tight_hdr else max(0x400, align_up(min_hdr, file_align))

    cur_off = hdr_sz
    sec_file_offs = []
    for _, _, _, raw, _ in secs:
        if len(raw) > 0:
            sec_file_offs.append(cur_off)
            cur_off += align_up(len(raw), file_align)
        else:
            sec_file_offs.append(0)

    sym_off = 0
    nsyms = 0
    sym_blob = b""
    if mode == "coff":
        sym_off = cur_off
        sym_buf = bytearray()
        str_buf = bytearray(4)
        for nm, sec_idx, val in syms:
            nb = nm.encode("ascii")
            rec = bytearray(18)
            if len(nb) <= 8:
                rec[:len(nb)] = nb
            else:
                struct.pack_into("<II", rec, 0, 0, len(str_buf))
                str_buf.extend(nb + b"\x00")
            struct.pack_into("<IHHBB", rec, 8, val, sec_idx, 0x20 if sec_idx == 1 else 0, 2, 0)
            sym_buf.extend(rec)
            nsyms += 1
        struct.pack_into("<I", str_buf, 0, len(str_buf))
        sym_blob = bytes(sym_buf + str_buf)

    total = cur_off + len(sym_blob)
    buf = bytearray(total)
    # DOS header
    struct.pack_into("<H", buf, 0, MZ_MAGIC)
    struct.pack_into("<I", buf, 0x3C, pe_off)
    # PE signature + COFF header
    struct.pack_into("<I", buf, pe_off, PE_SIG)
    chars = 0x0022 if dynbase else 0x0023
    struct.pack_into("<HHIIIHH", buf, pe_off + 4, machine, nsec, 0, sym_off, nsyms, opt_sz, chars)
    # PE32+ optional header
    opt = pe_off + 24
    struct.pack_into("<HBBIIIII", buf, opt, PE32PLUS_MAGIC, 14, 0, file_align, file_align, 0, text_rva + 64, text_rva)
    struct.pack_into("<QIIHHHHHHIIIIHHQQQQII", buf, opt + 24,
                     img_base, sec_align, file_align, 6, 0, 0, 0, 6, 0, 0,
                     next_rva, hdr_sz, 0, 3, 0x8160 if dynbase else 0x8100,
                     0x100000, 0x1000, 0x100000, 0x1000, 0, 16)
    if exp_rva:
        struct.pack_into("<II", buf, opt + 112, exp_rva, exp_sz)
    if rel_rva:
        struct.pack_into("<II", buf, opt + 112 + 8 * 5, rel_rva, rel_sz)

    for idx, (name8, vsize, vaddr, raw, flags) in enumerate(secs):
        sh = sh_off + 40 * idx
        rsize = align_up(len(raw), file_align) if len(raw) > 0 else 0
        roff = sec_file_offs[idx]
        buf[sh:sh + 8] = name8
        struct.pack_into("<IIIIIIHHI", buf, sh + 8, vsize, vaddr, rsize, roff, 0, 0, 0, 0, flags)
        if len(raw) > 0:
            buf[roff:roff + len(raw)] = raw

    if sym_blob:
        buf[sym_off:sym_off + len(sym_blob)] = sym_blob

    with open(out_path, "wb") as f:
        f.write(buf)


def rva_to_file(secs, rva):
    for _, vsize, vaddr, rsize, roff, _ in secs:
        if roff != 0 and vaddr <= rva < vaddr + rsize:
            return roff + (rva - vaddr)
    return None


def verify_pe(pe_path, want_machine, expect_dynbase, expect_veneers=False):
    with open(pe_path, "rb") as f:
        data = f.read()
    assert len(data) >= 0x200, f"PE too small: {len(data)}"
    assert struct.unpack_from("<H", data, 0)[0] == MZ_MAGIC, "bad MZ magic"
    pe_off = struct.unpack_from("<I", data, 0x3C)[0]
    assert struct.unpack_from("<I", data, pe_off)[0] == PE_SIG, "bad PE signature"
    mach, nsec, _, sym_off, nsyms, opt_sz, chars = struct.unpack_from("<HHIIIHH", data, pe_off + 4)
    assert mach == want_machine, f"machine 0x{mach:x} != 0x{want_machine:x}"
    assert chars & 0x0002, "missing IMAGE_FILE_EXECUTABLE_IMAGE"
    if sym_off != 0:
        assert sym_off + 18 * nsyms <= len(data), "shifted COFF symbol table past EOF"
    opt = pe_off + 24
    assert struct.unpack_from("<H", data, opt)[0] == PE32PLUS_MAGIC, "not PE32+"
    img_base, sec_align, file_align = struct.unpack_from("<QII", data, opt + 24)
    size_of_image, size_of_headers, checksum = struct.unpack_from("<III", data, opt + 56)
    dll_chars = struct.unpack_from("<H", data, opt + 70)[0]
    ndirs = struct.unpack_from("<I", data, opt + 108)[0]
    assert size_of_image % sec_align == 0, f"SizeOfImage 0x{size_of_image:x} not aligned to 0x{sec_align:x}"
    assert size_of_headers % file_align == 0, f"SizeOfHeaders 0x{size_of_headers:x} not aligned"
    assert checksum == 0, f"expected checksum 0, got 0x{checksum:x}"

    sh_off = opt + opt_sz
    assert sh_off + 40 * nsec <= size_of_headers, "section headers exceed SizeOfHeaders"
    secs = []
    sec_by_name = {}
    prev_end_rva = 0
    for i in range(nsec):
        sh = sh_off + 40 * i
        nm = data[sh:sh + 8].rstrip(b"\x00").decode("ascii", errors="replace")
        vsize, vaddr, rsize, roff, _, _, _, _, flags = struct.unpack_from("<IIIIIIHHI", data, sh + 8)
        assert vaddr >= prev_end_rva, f"section {nm} RVA 0x{vaddr:x} overlaps previous 0x{prev_end_rva:x}"
        assert vaddr % sec_align == 0, f"section {nm} RVA 0x{vaddr:x} unaligned"
        if roff != 0:
            assert roff >= size_of_headers, f"section {nm} raw offset 0x{roff:x} < SizeOfHeaders 0x{size_of_headers:x}"
            assert roff % file_align == 0, f"section {nm} raw offset 0x{roff:x} unaligned"
            assert roff + rsize <= len(data), f"section {nm} raw data past EOF"
        prev_end_rva = align_up(vaddr + max(vsize, rsize), sec_align)
        entry = (nm, vsize, vaddr, rsize, roff, flags)
        secs.append(entry)
        sec_by_name[nm] = entry

    assert size_of_image == prev_end_rva, f"SizeOfImage 0x{size_of_image:x} != last section end 0x{prev_end_rva:x}"
    assert ".aottxt" in sec_by_name, "missing .aottxt section"
    assert ".aotdat" in sec_by_name, "missing .aotdat section"
    t_nm, t_vsz, t_rva, t_rsz, t_roff, t_fl = sec_by_name[".aottxt"]
    d_nm, d_vsz, d_rva, d_rsz, d_roff, d_fl = sec_by_name[".aotdat"]
    assert (t_fl & 0x60000020) == 0x60000020, f"bad .aottxt flags 0x{t_fl:x}"
    assert (d_fl & 0xC0000040) == 0xC0000040, f"bad .aotdat flags 0x{d_fl:x}"
    assert t_vsz > 0 and d_vsz > 0

    # Find CBCLINK1 magic in .data and verify all 6 pointers point into .aottxt / .aotdat
    _, _, data_rva, data_rsz, data_roff, _ = sec_by_name[".data"]
    link_off = data.find(struct.pack("<Q", CBCLINK1_MAGIC), data_roff, data_roff + data_rsz)
    assert link_off >= 0, "CBCLINK1 magic not found in .data"
    link_rva = data_rva + (link_off - data_roff)
    ptrs = struct.unpack_from("<6Q", data, link_off + 8)
    p_image, p_desc, p_table, p_text, p_home, p_fns = ptrs
    t_lo, t_hi = img_base + t_rva, img_base + t_rva + t_vsz
    d_lo, d_hi = img_base + d_rva, img_base + d_rva + d_vsz
    assert t_lo <= p_text < t_hi, f"cbc_aot_text 0x{p_text:x} outside .aottxt [0x{t_lo:x}, 0x{t_hi:x})"
    for label, p in [("image", p_image), ("desc", p_desc), ("table", p_table), ("home", p_home), ("fns", p_fns)]:
        assert d_lo <= p < d_hi, f"cbc_aot_{label} 0x{p:x} outside .aotdat [0x{d_lo:x}, 0x{d_hi:x})"

    # Verify cbc_aot_desc sanity (base == 0x10000 or 0x10000000 on Win64, words > 0, ncode > 0)
    desc_f = rva_to_file(secs, p_desc - img_base)
    assert desc_f is not None
    d_base, d_entry, d_words, d_ncode = struct.unpack_from("<4Q", data, desc_f)
    assert d_base in (0x10000, 0x10000000) and d_words > 0 and d_ncode > 0, f"bad desc: {d_base:#x}, {d_entry:#x}, {d_words}, {d_ncode}"

    # Verify .aotrel base relocations when DYNAMIC_BASE is set
    rel_dir_rva, rel_dir_sz = struct.unpack_from("<II", data, opt + 112 + 8 * 5) if ndirs >= 6 else (0, 0)
    if expect_dynbase:
        assert dll_chars & DLL_DYNAMIC_BASE, "expected DYNAMIC_BASE"
        assert ".aotrel" in sec_by_name, "missing .aotrel section for DYNAMIC_BASE PE"
        _, r_vsz, r_rva, r_rsz, r_roff, r_fl = sec_by_name[".aotrel"]
        assert (r_fl & 0x42000040) == 0x42000040, f"bad .aotrel flags 0x{r_fl:x}"
        assert rel_dir_rva == r_rva and rel_dir_sz == r_vsz and r_vsz >= 16
        # Parse every base relocation block and confirm all 6 CBCLINK1 pointers are relocated
        relocated = set()
        pos = 0
        while pos < rel_dir_sz:
            assert pos + 8 <= rel_dir_sz, "truncated base reloc block header"
            pg, bsz = struct.unpack_from("<II", data, r_roff + pos)
            assert bsz >= 8 and bsz % 4 == 0 and pos + bsz <= rel_dir_sz, f"bad reloc block size {bsz} at {pos}"
            for eoff in range(8, bsz, 2):
                ent = struct.unpack_from("<H", data, r_roff + pos + eoff)[0]
                rtype, ro = ent >> 12, ent & 0xFFF
                if rtype == IMAGE_REL_BASED_ABSOLUTE:
                    assert ro == 0
                elif rtype == IMAGE_REL_BASED_DIR64:
                    relocated.add(pg + ro)
                else:
                    raise AssertionError(f"unexpected base reloc type {rtype}")
            pos += bsz
        for i in range(1, 7):
            want_rva = link_rva + 8 * i
            assert want_rva in relocated, f"CBCLINK1 pointer RVA 0x{want_rva:x} missing from .aotrel"
        if expect_veneers:
            # Confirm at least one veneer stub (ldr x16, .+8; br x16; .quad target) in .aottxt AND relocated
            ven_hits = 0
            for off in range(0, t_vsz - 12, 4):
                w0, w1 = struct.unpack_from("<II", data, t_roff + off)
                if w0 == 0x58000050 and w1 == 0xD61F0200:
                    ven_hits += 1
                    assert (t_rva + off + 8) in relocated, f"AArch64 veneer target at 0x{t_rva + off + 8:x} not in .aotrel"
            assert ven_hits >= 1, "expected AArch64 long-branch veneer(s) past 128 MiB .bss"
    else:
        assert ".aotrel" not in sec_by_name, "unexpected .aotrel in /FIXED PE"
        assert not (dll_chars & DLL_DYNAMIC_BASE)

    print(f"OK {pe_path}: mach=0x{mach:x} nsec={nsec} ImageSize=0x{size_of_image:x} "
          f".aottxt=0x{t_rva:x}(0x{t_vsz:x}) .aotdat=0x{d_rva:x}(0x{d_vsz:x}) dyn={expect_dynbase}")


def ar_member(name, body):
    hdr = f"{name:<16}{0:<12}{0:<6}{0:<6}{100644:<8}{len(body):<10}`\n".encode("ascii")
    assert len(hdr) == 60
    return hdr + body + (b"\n" if (len(body) & 1) else b"")


def make_short_import_lib(out_path, machine, dll_name, syms):
    """Build a COFF Short Import archive (00 00 FF FF, llvm-mingw/MSVC format)."""
    out = bytearray(b"!<arch>\n")
    dll_b = dll_name.encode("ascii") + b"\x00"
    for idx, sym in enumerate(syms):
        sym_b = sym.encode("ascii") + b"\x00"
        payload = sym_b + dll_b
        # sig1=0, sig2=0xFFFF, version=0, machine, timestamp=0, sizeOfData, hint, type=(name_type=1<<2 | code=0)
        hdr = struct.pack("<HHHHIIHH", 0, 0xFFFF, 0, machine, 0, len(payload), idx + 1, 1 << 2)
        out += ar_member(f"s{idx}.o/", hdr + payload)
    with open(out_path, "wb") as f:
        f.write(out)


def make_long_import_lib(out_path, machine, dll_name, syms):
    """Build a GNU dlltool Long COFF Import archive (.idata$7 trailer + .idata$6 stubs)."""
    out = bytearray(b"!<arch>\n")
    # Trailer object with .idata$7 containing DLL name
    dll_b = dll_name.encode("ascii") + b"\x00"
    if len(dll_b) & 1:
        dll_b += b"\x00"
    t_coff = struct.pack("<HHIIIHH", machine, 1, 0, 0, 0, 0, 0)
    t_sh = struct.pack("<8sIIIIIIHHI", b".idata$7", len(dll_b), 0, len(dll_b), 60, 0, 0, 0, 0, 0xC0300040)
    out += ar_member("dllt.o/", t_coff + t_sh + dll_b)
    # One stub object per symbol with .idata$6 = [u16 hint][name\0]
    for idx, sym in enumerate(syms):
        imp = struct.pack("<H", idx + 10) + sym.encode("ascii") + b"\x00"
        if len(imp) & 1:
            imp += b"\x00"
        s_coff = struct.pack("<HHIIIHH", machine, 1, 0, 0, 0, 0, 0)
        s_sh = struct.pack("<8sIIIIIIHHI", b".idata$6", len(imp), 0, len(imp), 60, 0, 0, 0, 0, 0xC0300040)
        out += ar_member(f"d{idx}.o/", s_coff + s_sh + imp)
    with open(out_path, "wb") as f:
        f.write(out)


def verify_imports(pe_path, want_pairs):
    """Verify PE32+ DataDirectory[1] Import Directory, ILT/IAT, Hint/Name table, and .aottxt thunks."""
    with open(pe_path, "rb") as f:
        data = f.read()
    pe_off = struct.unpack_from("<I", data, 0x3C)[0]
    mach, nsec, _, _, _, opt_sz, _ = struct.unpack_from("<HHIIIHH", data, pe_off + 4)
    opt = pe_off + 24
    ndirs = struct.unpack_from("<I", data, opt + 108)[0]
    assert ndirs >= 2, "missing Import Directory"
    imp_rva, imp_sz = struct.unpack_from("<II", data, opt + 112 + 8)
    assert imp_rva != 0 and imp_sz >= 40, f"bad Import Directory rva=0x{imp_rva:x} sz={imp_sz}"

    sh_off = opt + opt_sz
    secs = []
    sec_by_name = {}
    for i in range(nsec):
        sh = sh_off + 40 * i
        nm = data[sh:sh + 8].rstrip(b"\x00").decode("ascii", errors="replace")
        vsize, vaddr, rsize, roff, _, _, _, _, flags = struct.unpack_from("<IIIIIIHHI", data, sh + 8)
        entry = (nm, vsize, vaddr, rsize, roff, flags)
        secs.append(entry)
        sec_by_name[nm] = entry

    imp_f = rva_to_file(secs, imp_rva)
    assert imp_f is not None, f"Import Directory RVA 0x{imp_rva:x} unmapped"

    found = {}
    iat_rvas = set()
    pos = 0
    while pos + 20 <= imp_sz:
        ilt_rva, ts, fwd, name_rva, iat_rva = struct.unpack_from("<IIIII", data, imp_f + pos)
        if ilt_rva == 0 and name_rva == 0 and iat_rva == 0:
            break
        nf = rva_to_file(secs, name_rva)
        assert nf is not None
        end = data.index(b"\x00", nf)
        dll = data[nf:end].decode("ascii")
        ilt_f = rva_to_file(secs, ilt_rva)
        iat_f = rva_to_file(secs, iat_rva)
        assert ilt_f is not None and iat_f is not None
        k = 0
        while True:
            iv = struct.unpack_from("<Q", data, ilt_f + 8 * k)[0]
            av = struct.unpack_from("<Q", data, iat_f + 8 * k)[0]
            assert iv == av, f"ILT != IAT for {dll} slot {k}"
            if iv == 0:
                break
            assert (iv >> 63) == 0, "expected import by name"
            hnf = rva_to_file(secs, iv)
            assert hnf is not None and (iv & 1) == 0, "Hint/Name entry must be 2-byte aligned"
            nend = data.index(b"\x00", hnf + 2)
            sym = data[hnf + 2:nend].decode("ascii")
            found.setdefault(dll.lower(), set()).add(sym)
            iat_rvas.add(iat_rva + 8 * k)
            k += 1
        pos += 20

    for pair in want_pairs:
        dll, sym = pair.split(":", 1)
        assert sym in found.get(dll.lower(), set()), f"missing import {dll}:{sym} (got {found})"

    # Verify .aottxt contains FF 25 <rel32> thunks targeting the IAT slots on x86-64
    if mach == MACHINE_AMD64:
        _, t_vsz, t_rva, _, t_roff, _ = sec_by_name[".aottxt"]
        hit_iat = set()
        for off in range(0, t_vsz - 6):
            if data[t_roff + off] == 0xFF and data[t_roff + off + 1] == 0x25:
                disp = struct.unpack_from("<i", data, t_roff + off + 2)[0]
                target_rva = (t_rva + off + 6 + disp) & 0xFFFFFFFF
                if target_rva in iat_rvas:
                    hit_iat.add(target_rva)
        assert len(hit_iat) >= len(want_pairs), f"expected >= {len(want_pairs)} FF 25 IAT thunks, found {len(hit_iat)}"

    print(f"OK imports {pe_path}: {sorted((d, sorted(s)) for d, s in found.items())}")


def main():
    cmd = sys.argv[1]
    if cmd == "make":
        out_path = sys.argv[2]
        mach = MACHINE_AMD64 if sys.argv[3] == "x64" else MACHINE_ARM64
        mode = sys.argv[4]
        dynbase = sys.argv[5] == "dyn"
        bss_mb = int(sys.argv[6]) if len(sys.argv) > 6 else 0
        tight_hdr = (len(sys.argv) > 7 and sys.argv[7] == "tight")
        make_template(out_path, mach, mode=mode, dynbase=dynbase, bss_mb=bss_mb, tight_hdr=tight_hdr)
    elif cmd == "make-short-lib":
        mach = MACHINE_AMD64 if sys.argv[3] == "x64" else MACHINE_ARM64
        make_short_import_lib(sys.argv[2], mach, sys.argv[4], sys.argv[5:])
    elif cmd == "make-long-lib":
        mach = MACHINE_AMD64 if sys.argv[3] == "x64" else MACHINE_ARM64
        make_long_import_lib(sys.argv[2], mach, sys.argv[4], sys.argv[5:])
    elif cmd == "verify":
        pe_path = sys.argv[2]
        mach = MACHINE_AMD64 if sys.argv[3] == "x64" else MACHINE_ARM64
        expect_dynbase = sys.argv[4] == "dyn"
        expect_veneers = (len(sys.argv) > 5 and sys.argv[5] == "veneers")
        verify_pe(pe_path, mach, expect_dynbase, expect_veneers=expect_veneers)
    elif cmd == "verify-imports":
        verify_imports(sys.argv[2], sys.argv[3:])
    else:
        raise SystemExit(f"unknown cmd: {cmd}")


if __name__ == "__main__":
    main()
