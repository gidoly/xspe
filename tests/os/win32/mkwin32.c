/* mkwin32.c - minimal Win32 x86-64 PE32+ executables for the win32 kit smoke test.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Writes two tiny PE32+ images into DIR:
 *   wsmoke.exe: imports strlen via api-ms-win-crt-string-l1-1-0.dll and
 *               GetStdHandle/WriteFile from kernel32.dll, writes "hello win32\n"
 *               to stdout, and returns 42.
 *   wfault.exe: reads from address 0 to trigger an unhandled #PF (fault 15),
 *               verifying the kit exits with a non-zero status.
 *
 * usage: mkwin32 DIR
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define IMAGE_SIZE 0x4000
static uint8_t img[IMAGE_SIZE];
static uint32_t pc;

static void w16(uint32_t at, uint16_t v) { img[at] = (uint8_t)v; img[at + 1] = (uint8_t)(v >> 8); }
static void w32(uint32_t at, uint32_t v) { w16(at, (uint16_t)v); w16(at + 2, (uint16_t)(v >> 16)); }
static void w64(uint32_t at, uint64_t v) { w32(at, (uint32_t)v); w32(at + 4, (uint32_t)(v >> 32)); }
static void put(const char *bytes, int n) { memcpy(img + pc, bytes, (size_t)n); pc += (uint32_t)n; }
static void b1(uint8_t v) { img[pc++] = v; }
static void d32(uint32_t v) { w32(pc, v); pc += 4; }

enum { RAX, RCX, RDX, RBX, RSP, RBP, RSI, RDI, R8, R9 };
static void rex(int r, int b) { b1((uint8_t)(0x48 | (r >= 8 ? 4 : 0) | (b >= 8 ? 1 : 0))); }
static void movi(int r, uint64_t v) { rex(0, r); b1((uint8_t)(0xB8 + (r & 7))); w64(pc, v); pc += 8; }
static void lea(int r, uint32_t rva) { rex(r, 0); b1(0x8D); b1((uint8_t)(0x05 | ((r & 7) << 3))); d32(rva - (pc + 4)); }
static void call_slot(uint32_t slot) { b1(0xFF); b1(0x15); d32(slot - (pc + 4)); }
static void fail(uint32_t code) { b1(0xB8); d32(code); put("\x48\x83\xC4\x28\xC3", 5); }
static void unless_z(uint32_t code) { b1(0x74); b1(10); fail(code); }

struct imp { const char *dll; const char *name; uint32_t slot; };

static void headers(void)
{
    memset(img, 0, sizeof img);
    img[0] = 'M'; img[1] = 'Z';
    w32(0x3C, 0x40);
    memcpy(img + 0x40, "PE\0\0", 4);
    uint32_t c = 0x44;
    w16(c, 0x8664); w16(c + 2, 3); w16(c + 16, 240); w16(c + 18, 0x0022);
    uint32_t o = c + 20;
    w16(o, 0x20B);
    w32(o + 16, 0x1000);
    w32(o + 20, 0x1000);
    w64(o + 24, 0x00400000ull);
    w32(o + 32, 0x1000); w32(o + 36, 0x1000);
    w16(o + 40, 10); w16(o + 48, 10);
    w32(o + 56, IMAGE_SIZE); w32(o + 60, 0x1000);
    w16(o + 68, 3);
    w16(o + 70, 0x0160);
    w64(o + 72, 0x100000); w64(o + 80, 0x1000); w64(o + 88, 0x100000); w64(o + 96, 0x1000);
    w32(o + 108, 16);
    uint32_t s = o + 240;
    static const char *names[3] = { ".text", ".idata", ".data" };
    static const uint32_t flags[3] = { 0x60000020, 0xC0000040, 0xC0000040 };
    for (int i = 0; i < 3; i++) {
        uint32_t h = s + 40 * (uint32_t)i;
        memcpy(img + h, names[i], strlen(names[i]));
        w32(h + 8, 0x1000); w32(h + 12, 0x1000u * (uint32_t)(i + 1));
        w32(h + 16, 0x1000); w32(h + 20, 0x1000u * (uint32_t)(i + 1));
        w32(h + 36, flags[i]);
    }
}

static void imports(struct imp *imps, int n)
{
    uint32_t o = 0x44 + 20;
    int ndll = 0;
    for (int i = 0; i < n; i++)
        if (i == 0 || strcmp(imps[i].dll, imps[i - 1].dll) != 0) ndll++;
    uint32_t desc = 0x2000;
    uint32_t lookup = 0x2000 + 20u * (uint32_t)(ndll + 1);
    uint32_t iat = lookup + 8u * (uint32_t)(n + ndll);
    uint32_t str = iat + 8u * (uint32_t)(n + ndll);
    w32(o + 112 + 8 * 1, desc); w32(o + 112 + 8 * 1 + 4, 20u * (uint32_t)(ndll + 1));
    w32(o + 112 + 8 * 12, iat); w32(o + 112 + 8 * 12 + 4, 8u * (uint32_t)(n + ndll));
    for (int i = 0; i < n; i++) {
        if (i == 0 || strcmp(imps[i].dll, imps[i - 1].dll) != 0) {
            if (i > 0) { lookup += 8; iat += 8; }
            w32(desc, lookup); w32(desc + 12, str); w32(desc + 16, iat);
            desc += 20;
            strcpy((char *)img + str, imps[i].dll);
            str += ((uint32_t)strlen(imps[i].dll) + 2u) & ~1u;
        }
        w16(str, 0);
        strcpy((char *)img + str + 2, imps[i].name);
        w64(lookup, str); w64(iat, str);
        imps[i].slot = iat;
        str += ((uint32_t)strlen(imps[i].name) + 4u) & ~1u;
        lookup += 8; iat += 8;
    }
}

static void save(const char *dir, const char *name)
{
    char path[4096];
    snprintf(path, sizeof path, "%s/%s", dir, name);
    FILE *f = fopen(path, "wb");
    if (!f || fwrite(img, 1, sizeof img, f) != sizeof img || fclose(f) != 0) {
        fprintf(stderr, "mkwin32: cannot write %s\n", path);
        exit(1);
    }
}

static void make_smoke(const char *dir)
{
    struct imp imps[] = {
        { "api-ms-win-crt-string-l1-1-0.dll", "strlen", 0 },
        { "kernel32.dll", "GetStdHandle", 0 },
        { "kernel32.dll", "WriteFile", 0 },
    };
    headers();
    imports(imps, 3);
    const char *msg = "hello win32\n";
    uint32_t msg_rva = 0x3000;
    uint32_t written_rva = 0x3040;
    memcpy(img + msg_rva, msg, strlen(msg) + 1);

    pc = 0x1000;
    /* sub rsp, 40 (0x28): 32-byte home + 8-byte 5th arg, RSP aligned 16 */
    put("\x48\x83\xEC\x28", 4);
    /* rax = strlen("hello win32\n"); check == 12 */
    lea(RCX, msg_rva);
    call_slot(imps[0].slot);
    b1(0x48); b1(0x3D); d32(12);
    unless_z(1);
    /* rax = GetStdHandle((DWORD)-11) */
    movi(RCX, (uint64_t)(int64_t)-11);
    call_slot(imps[1].slot);
    /* WriteFile(rax, msg, 12, &written, NULL) */
    put("\x48\x89\xC1", 3);                     /* mov rcx, rax */
    lea(RDX, msg_rva);
    movi(R8, 12);
    lea(R9, written_rva);
    put("\x48\xC7\x44\x24\x20", 5); d32(0);     /* mov qword [rsp + 32], 0 */
    call_slot(imps[2].slot);
    b1(0x85); b1(0xC0);                         /* test eax, eax */
    b1(0x75); b1(10); fail(2);                  /* jnz +10; fail(2) */
    /* return 42 */
    b1(0xB8); d32(42);
    put("\x48\x83\xC4\x28\xC3", 5);
    save(dir, "wsmoke.exe");
}

static void make_fault(const char *dir)
{
    headers();
    pc = 0x1000;
    /* xor eax, eax; mov eax, [rax]; ret -> unhandled #PF (fault 15) */
    put("\x31\xC0\x8B\x00\xC3", 5);
    save(dir, "wfault.exe");
}

int main(int argc, char **argv)
{
    if (argc != 2) {
        fprintf(stderr, "usage: mkwin32 DIR\n");
        return 2;
    }
    make_smoke(argv[1]);
    make_fault(argv[1]);
    return 0;
}
