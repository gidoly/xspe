/* SPDX-License-Identifier: GPL-3.0-or-later */
/* mkfw - the test tools_emummc's firmware and its checker; no content of a console or of a firmware.

     mkfw make DIR        DIR/test.keys (made-up keys), the NCAs in DIR/fw (a synthetic firmware: the normal and the safe
                          mode BootImagePackage, SystemVersion, a program and a meta NCA, each RomFS at a non-zero
                          IVFC offset), DIR/sd.img (an MBR and a FAT32 first partition, raw)
     mkfw check DIR OUT   OUT (emummc's sparse image of DIR/sd.img) read back on its own: emummc/emummc.ini on the
                          SD card's FAT32 and its sector; BOOT0's BCTs and package1, BOOT1's; the GPT (its CRCs, the
                          backup, the names); BCPKG2-1 to -4; PRODINFO's calibration binary decrypted with BIS key 0
                          (its header, CRC-16 blocks and hashes, the eTicket device key and certificate:
                          check_cal0) and PRODINFOF's empty FAT12; SYSTEM's FAT32 decrypted with the derived BIS
                          key, every NCA at
                          Contents/registered/<id>.nca (flat, as ncm's BuiltInSystem storage has it),
                          its bytes the firmware's; USER's boot sector with it too. Prints PASS, or what failed.
     mkfw prodinfo OUT SECTOR KEY [EKEK]  the same PRODINFO and PRODINFOF checks of the emuMMC at SECTOR of the
                          sparse image OUT, with BIS key 0 KEY (64 hex digits) and eticket_rsa_kek EKEK (32), for an
                          image made from a console's keys

   The ciphers are tools/emummc's; they are checked first against known answers: FIPS 197's appendix C.1, the
   SHA-256 of "abc" (FIPS 180-4's example), and an XTS sector pair (key 00..1Fh, sectors 5 and 6 of 200h bytes, the
   Switch's big-endian tweak) as pyca/cryptography 50.0.1 computes it; GMAC (key and 16-byte IV 00..0Fh, 30h bytes
   3i of additional data) and a 2048-bit modular exponentiation (byte i of the modulus 7i+3 with its top and low bit
   set, of the base 13i+5 with its first byte 12h, of the exponent 31i+11; the SHA-256 of the result) as pyca and
   Python's pow compute them. */
#include "crypt.h"
#include "rsa.h"
#include "fat32.h"
#include "image.h"
#include "nca.h"

#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <dirent.h>
#include <sys/stat.h>
#ifdef _WIN32
#include <direct.h>
#define mkfw_mkdir(p) _mkdir(p)
#else
#define mkfw_mkdir(p) mkdir((p), 0755)
#endif

static int fails;
#define CHECK(c, ...)                                                                                                  \
    do {                                                                                                               \
        if (!(c)) {                                                                                                    \
            printf("FAIL: ");                                                                                          \
            printf(__VA_ARGS__);                                                                                       \
            printf("\n");                                                                                              \
            fails++;                                                                                                   \
        }                                                                                                              \
    } while (0)

static void w16(uint8_t *p, uint32_t v) { p[0] = (uint8_t)v; p[1] = (uint8_t)(v >> 8); }
static void w32(uint8_t *p, uint32_t v) { w16(p, v & 0xFFFF); w16(p + 2, v >> 16); }
static void w64(uint8_t *p, uint64_t v) { w32(p, (uint32_t)v); w32(p + 4, (uint32_t)(v >> 32)); }
static uint32_t r16(const uint8_t *p) { return (uint32_t)p[0] | (uint32_t)p[1] << 8; }
static uint32_t r32(const uint8_t *p) { return r16(p) | r16(p + 2) << 16; }
static uint64_t r64(const uint8_t *p) { return r32(p) | (uint64_t)r32(p + 4) << 32; }

/* the made-up keys: byte i of key K is K*16+i */
static void key_of(int k, uint8_t *out, int n)
{
    for (int i = 0; i < n; i++)
        out[i] = (uint8_t)(k * 16 + i);
}

static void hex(FILE *f, const uint8_t *p, int n)
{
    for (int i = 0; i < n; i++)
        fprintf(f, "%02x", p[i]);
}

/* the fixed contents of a boot file: SEED's bytes */
static uint8_t *pattern(uint32_t seed, size_t n)
{
    uint8_t *b = malloc(n);
    for (size_t i = 0; i < n; i++)
        b[i] = (uint8_t)((i * 31 + seed * 7) ^ (i >> 8));
    return b;
}

typedef struct {
    const char *path; /* "nx/bct", or "file" */
    const uint8_t *data;
    uint32_t size;
} rfile;

static uint32_t pad4(uint32_t n) { return (n + 3) & ~3u; }

/* a RomFS of FILES (in the root, or one folder deep, the folders in order) */
static uint8_t *make_romfs(const rfile *fs, int n, uint32_t *size)
{
    uint8_t dmeta[4096] = {0}, fmeta[4096] = {0};
    uint32_t dn = 0x18, fn = 0, data = 0;
    uint32_t prev_file_in[8] = {0}, has_prev[8] = {0};
    char dirs[8][32];
    int ndirs = 0;
    uint32_t doff[8];
    /* the root */
    w32(dmeta + 0, 0);
    w32(dmeta + 4, 0xFFFFFFFF);
    w32(dmeta + 8, 0xFFFFFFFF);
    w32(dmeta + 12, 0xFFFFFFFF);
    w32(dmeta + 16, 0xFFFFFFFF);
    w32(dmeta + 20, 0);
    uint32_t last_dir = 0xFFFFFFFF;
    for (int i = 0; i < n; i++) {
        const char *sl = strchr(fs[i].path, '/');
        int d = -1; /* the root: slot 7 */
        if (sl) {
            for (int j = 0; j < ndirs; j++)
                if (!strncmp(dirs[j], fs[i].path, (size_t)(sl - fs[i].path)) && !dirs[j][sl - fs[i].path])
                    d = j;
            if (d < 0) {
                d = ndirs++;
                memcpy(dirs[d], fs[i].path, (size_t)(sl - fs[i].path));
                dirs[d][sl - fs[i].path] = 0;
                doff[d] = dn;
                uint8_t *e = dmeta + dn;
                uint32_t nl = (uint32_t)strlen(dirs[d]);
                w32(e, 0);
                w32(e + 4, 0xFFFFFFFF);
                w32(e + 8, 0xFFFFFFFF);
                w32(e + 12, 0xFFFFFFFF);
                w32(e + 16, 0xFFFFFFFF);
                w32(e + 20, nl);
                memcpy(e + 24, dirs[d], nl);
                if (last_dir == 0xFFFFFFFF)
                    w32(dmeta + 8, dn);
                else
                    w32(dmeta + last_dir + 4, dn);
                last_dir = dn;
                dn += 24 + pad4(nl);
            }
        }
        const char *name = sl ? sl + 1 : fs[i].path;
        int slot = d < 0 ? 7 : d;
        uint32_t parent = d < 0 ? 0 : doff[d], nl = (uint32_t)strlen(name);
        uint8_t *e = fmeta + fn;
        w32(e, parent);
        w32(e + 4, 0xFFFFFFFF);
        w64(e + 8, data);
        w64(e + 16, fs[i].size);
        w32(e + 24, 0xFFFFFFFF);
        w32(e + 28, nl);
        memcpy(e + 32, name, nl);
        if (has_prev[slot])
            w32(fmeta + prev_file_in[slot] + 4, fn);
        else
            w32(dmeta + parent + 12, fn);
        prev_file_in[slot] = fn;
        has_prev[slot] = 1;
        fn += 32 + pad4(nl);
        data += pad4(fs[i].size);
    }
    uint32_t hdr = 0x50, dmo = 0x200, fmo = dmo + dn, dao = (fmo + fn + 0xF) & ~0xFu;
    *size = dao + data;
    uint8_t *r = calloc(1, *size);
    w64(r, hdr);
    w64(r + 0x18, dmo);
    w64(r + 0x20, dn);
    w64(r + 0x38, fmo);
    w64(r + 0x40, fn);
    w64(r + 0x48, dao);
    memcpy(r + dmo, dmeta, dn);
    memcpy(r + fmo, fmeta, fn);
    for (int i = 0, at = 0; i < n; i++) {
        memcpy(r + dao + at, fs[i].data, fs[i].size);
        at += (int)pad4(fs[i].size);
    }
    return r;
}

/* write an NCA in DIR of TITLE and TYPE holding FILES; its name the first 16 bytes of its SHA-256 */
static void make_nca(const char *dir, uint64_t title, uint8_t type, const rfile *fs, int n, const char *suffix,
                     char *idout)
{
    uint32_t rsz;
    uint8_t *romfs = make_romfs(fs, n, &rsz);
    const uint32_t ivfc_data = 0x400; /* the RomFS after 400h bytes of (made-up) hash levels */
    uint64_t sec_len = (ivfc_data + rsz + 0x1FF) & ~0x1FFull, total = 0xC00 + sec_len;
    uint8_t *f = calloc(1, total);
    uint8_t *h = f;
    memcpy(h + 0x200, "NCA3", 4);
    h[0x205] = type;
    h[0x207] = 2;
    w64(h + 0x208, total);
    w64(h + 0x210, title);
    w32(h + 0x240, 0xC00 / 0x200);
    w32(h + 0x244, (uint32_t)(total / 0x200));
    uint8_t ctrkey[16], kak[16];
    key_of(9, ctrkey, 16);
    ctrkey[0] ^= (uint8_t)title;
    key_of(2, kak, 16);
    aes128 a;
    aes128_init(&a, kak);
    memcpy(h + 0x300 + 32, ctrkey, 16);
    aes128_enc(&a, h + 0x300 + 32);
    uint8_t *fh = h + 0x400;
    w16(fh, 2);
    fh[2] = 0;
    fh[3] = 3;
    fh[4] = 3;
    memcpy(fh + 8, "IVFC", 4);
    w64(fh + 0x18 + 5 * 0x18, ivfc_data);
    w64(fh + 0x18 + 5 * 0x18 + 8, rsz);
    for (int i = 0; i < 8; i++)
        fh[0x140 + i] = (uint8_t)(0xA0 + i);
    memcpy(f + 0xC00 + ivfc_data, romfs, rsz);
    uint8_t ctr[16];
    for (int j = 0; j < 8; j++)
        ctr[j] = fh[0x140 + 7 - j];
    uint64_t q = 0xC00 >> 4;
    for (int j = 0; j < 8; j++)
        ctr[15 - j] = (uint8_t)(q >> (8 * j));
    aes128 ck;
    aes128_init(&ck, ctrkey);
    aes128_ctr(&ck, ctr, f + 0xC00, sec_len);
    uint8_t hk[32];
    key_of(1, hk, 32);
    xts128 x;
    xts128_init(&x, hk);
    xts128_enc(&x, 0, 0x200, f, 0xC00);
    uint8_t sum[32];
    sha256(f, total, sum);
    char path[1024];
    for (int i = 0; i < 16; i++)
        snprintf(idout + 2 * i, 3, "%02x", sum[i]);
    snprintf(path, sizeof path, "%s/%s%s", dir, idout, suffix);
    if (!strcmp(suffix, ".nca/00")) {
        char dpath[1024];
        snprintf(dpath, sizeof dpath, "%s/%s.nca", dir, idout);
        mkfw_mkdir(dpath);
    }
    FILE *o = fopen(path, "wb");
    fwrite(f, 1, total, o);
    fclose(o);
    free(f);
    free(romfs);
}

/* the boot files as make puts them in the BootImagePackages: SAFE's or the normal one's BCT (0), package1 (1) and
   package2 (2); the checker compares with these, not with what it reads back through nca.c */
static uint8_t *boot_file(int safe, int which, uint32_t *n)
{
    static const uint32_t sizes[2][3] = {{0x2800, 0x1000, 0x5100}, {0x2800, 0x1000, 0x6100}};
    *n = sizes[safe][which];
    uint8_t *b = pattern((uint32_t)(3 + safe + 2 * which), *n);
    if (which == 1)
        memcpy(b + 0x10, safe ? "20260730654321" : "20260730123456", 14);
    return b;
}

static int make(const char *dir)
{
    char p[1024], id[40];
    mkfw_mkdir(dir);
    snprintf(p, sizeof p, "%s/test.keys", dir);
    FILE *k = fopen(p, "w");
    uint8_t b[32];
    key_of(1, b, 32);
    fprintf(k, "header_key = ");
    hex(k, b, 32);
    key_of(2, b, 16);
    fprintf(k, "\nkey_area_key_system_00 = ");
    hex(k, b, 16);
    /* bis_key_02 and _03 that are not the derived key: the sources come first */
    key_of(3, b, 32);
    fprintf(k, "\nbis_key_02 = ");
    hex(k, b, 32);
    key_of(5, b, 32);
    fprintf(k, "\nbis_key_03 = ");
    hex(k, b, 32);
    static const char *const src[] = {"tsec_key", "keyblob_key_source_00", "per_console_key_source",
                                      "aes_kek_generation_source", "aes_key_generation_source", "bis_kek_source"};
    for (int i = 0; i < 6; i++) {
        key_of(6 + i, b, 16);
        fprintf(k, "\n%s = ", src[i]);
        hex(k, b, 16);
    }
    key_of(12, b, 32);
    fprintf(k, "\nbis_key_source_02 = ");
    hex(k, b, 32);
    key_of(14, b, 16);
    fprintf(k, "\neticket_rsa_kek = ");
    hex(k, b, 16);
    fprintf(k, "\n");
    fclose(k);
    snprintf(p, sizeof p, "%s/fw", dir);
    mkfw_mkdir(p);
    rfile normal[4] = {{"a/bct", pattern(9, 0x2800), 0x2800}, {"nx/bct", 0, 0}, {"nx/package1", 0, 0},
                       {"nx/package2", 0, 0}};
    rfile safe[3] = {{"nx/bct", 0, 0}, {"nx/package1", 0, 0}, {"nx/package2", 0, 0}};
    for (int i = 0; i < 3; i++) {
        normal[1 + i].data = boot_file(0, i, &normal[1 + i].size);
        safe[i].data = boot_file(1, i, &safe[i].size);
    }
    uint8_t ver[0x100] = {23, 0, 0};
    rfile sv[] = {{"file", ver, sizeof ver}};
    rfile prog[] = {{"main", pattern(7, 0x9000), 0x9000}, {"exefs/x", pattern(8, 0x10), 0x10}};
    make_nca(p, 0x0100000000000819ull, 4, normal, 4, ".nca", id);
    make_nca(p, 0x010000000000081Aull, 4, safe, 3, ".nca", id);
    make_nca(p, 0x0100000000000809ull, 4, sv, 1, ".nca", id);
    make_nca(p, 0x0100000000000006ull, 0, prog, 2, ".nca/00", id);
    make_nca(p, 0x0100000000000006ull, 1, sv, 1, ".cnmt.nca", id);

    /* the SD card: an MBR, a FAT32 of 40 MiB with clusters of 512 bytes from 1 MiB, a file on it */
    image img;
    memset(&img, 0, sizeof img);
    img.size = 41 << 20;
    uint8_t *mbr = calloc(1, 4096);
    mbr[446 + 4] = 0x0C;
    w32(mbr + 446 + 8, 2048);
    w32(mbr + 446 + 12, 40 << 11);
    mbr[510] = 0x55;
    mbr[511] = 0xAA;
    img_mem(&img, 0, mbr, 4096, NULL, 0);
    snprintf(p, sizeof p, "%s/test.keys", dir);
    fat_node *root = fat_root();
    struct stat st;
    stat(p, &st);
    fat_file(fat_dir(root, "atmosphere"), "keys.txt", strdup(p), (uint64_t)st.st_size);
    char err[256] = "";
    snprintf(p, sizeof p, "%s/sd.img", dir);
    if (fat_make(&img, 1 << 20, 40 << 20, 512, NULL, root, "XSPE", err, sizeof err) ||
        img_write_raw(&img, p, err, sizeof err)) {
        printf("FAIL: %s\n", err);
        return 1;
    }
    printf("made %s\n", dir);
    return 0;
}

/* the sparse image, read back */
typedef struct {
    uint64_t off, n, file; /* FILE: its bytes in the image file, or ~0 for zeros */
} schunk;

static FILE *sf;
static schunk *sc;
static size_t nsc;

static int simg_open(const char *path)
{
    sf = fopen(path, "rb");
    uint8_t h[28];
    if (!sf || fread(h, 1, 28, sf) != 28 || r32(h) != 0xED26FF3Au || r16(h + 8) != 28 || r16(h + 10) != 12)
        return -1;
    uint32_t bs = r32(h + 12), nch = r32(h + 20);
    uint64_t at = 0, fpos = 28;
    sc = calloc(nch, sizeof *sc);
    for (uint32_t i = 0; i < nch; i++) {
        uint8_t c[12];
        if (fseeko(sf, (off_t)fpos, SEEK_SET) || fread(c, 1, 12, sf) != 12)
            return -1;
        uint64_t n = (uint64_t)r32(c + 4) * bs;
        sc[nsc++] = (schunk){at, n, r16(c) == 0xCAC1 ? fpos + 12 : ~0ull};
        if (r16(c) != 0xCAC1 && r16(c) != 0xCAC3)
            return -1;
        at += n;
        fpos += r32(c + 8);
    }
    return at == (uint64_t)r32(h + 16) * bs ? 0 : -1;
}

static void sread(uint64_t off, void *buf, size_t n)
{
    uint8_t *b = buf;
    memset(b, 0, n);
    for (size_t i = 0; i < nsc; i++) {
        if (sc[i].file == ~0ull || sc[i].off + sc[i].n <= off || sc[i].off >= off + n)
            continue;
        uint64_t lo = sc[i].off > off ? sc[i].off : off, hi = sc[i].off + sc[i].n < off + n ? sc[i].off + sc[i].n : off + n;
        fseeko(sf, (off_t)(sc[i].file + (lo - sc[i].off)), SEEK_SET);
        if (fread(b + (lo - off), 1, (size_t)(hi - lo), sf) != hi - lo)
            fails++;
    }
}

/* a FAT32 volume at BASE, its sectors decrypted with KEY (4000h-byte XTS sectors) when KEY is not NULL */
typedef struct {
    uint64_t base, fat, data;
    uint32_t clus, root;
    const uint8_t *key;
} vol;

static void vread(const vol *v, uint64_t off, void *buf, size_t n)
{
    if (!v->key) {
        sread(v->base + off, buf, n);
        return;
    }
    uint64_t lo = off & ~0x3FFFull, hi = (off + n + 0x3FFF) & ~0x3FFFull;
    uint8_t *t = malloc(hi - lo);
    sread(v->base + lo, t, hi - lo);
    xts128 x;
    xts128_init(&x, v->key);
    xts128_dec(&x, lo / 0x4000, 0x4000, t, hi - lo);
    memcpy(buf, t + (off - lo), n);
    free(t);
}

/* the whole FAT: its two copies equal, its used clusters (each chain ends in the volume) as many as the FSInfo
   does not count free */
static int vfat_ok(const vol *v)
{
    uint8_t b[512];
    vread(v, 0, b, 512);
    uint64_t sz = 512ull * r32(b + 36);
    uint32_t nclus = (uint32_t)((r32(b + 32) - r16(b + 14) - 2ull * r32(b + 36)) / b[13]);
    uint8_t fi[512];
    vread(v, 512ull * r16(b + 48), fi, 512);
    uint8_t *f1 = malloc(sz), *f2 = malloc(sz);
    vread(v, v->fat, f1, sz);
    vread(v, v->fat + sz, f2, sz);
    int ok = !memcmp(f1, f2, sz) && r32(f1) == 0x0FFFFFF8 && r32(f1 + 4) == 0x0FFFFFFF;
    uint32_t used = 0;
    for (uint64_t c = 2; ok && c < sz / 4; c++) {
        uint32_t e = r32(f1 + 4 * c) & 0x0FFFFFFF;
        if (!e)
            continue;
        used++;
        ok = c < nclus + 2 && (e >= 0x0FFFFFF8 || (e >= 2 && e < nclus + 2));
    }
    free(f1);
    free(f2);
    return ok && r32(fi + 488) == nclus - used;
}

static int vopen(vol *v, uint64_t base, const uint8_t *key)
{
    v->base = base;
    v->key = key;
    uint8_t b[512];
    vread(v, 0, b, 512);
    if (b[510] != 0x55 || b[511] != 0xAA || memcmp(b + 82, "FAT32   ", 8) || r16(b + 11) != 512)
        return -1;
    v->clus = 512u * b[13];
    v->fat = 512ull * r16(b + 14);
    v->data = v->fat + 512ull * b[16] * r32(b + 36);
    v->root = r32(b + 44);
    return 0;
}

static uint32_t vnext(const vol *v, uint32_t c)
{
    uint8_t b[4];
    vread(v, v->fat + 4ull * c, b, 4);
    return r32(b) & 0x0FFFFFFF;
}

/* NAME in the folder at cluster DIR (its long name, else its short one, compared without case): the entry */
static int vfind(const vol *v, uint32_t dir, const char *name, uint8_t ent[32])
{
    char lfn[256] = {0};
    for (uint32_t c = dir, k = 0; c >= 2 && c < 0x0FFFFFF8 && k < 100000; c = vnext(v, c), k++) {
        uint8_t *buf = malloc(v->clus);
        vread(v, v->data + (uint64_t)(c - 2) * v->clus, buf, v->clus);
        for (uint32_t i = 0; i < v->clus; i += 32) {
            uint8_t *e = buf + i;
            if (e[0] == 0) {
                free(buf);
                return -1;
            }
            if (e[0] == 0xE5)
                continue;
            if (e[11] == 0x0F) {
                static const int pos[13] = {1, 3, 5, 7, 9, 14, 16, 18, 20, 22, 24, 28, 30};
                int ord = (e[0] & 0x1F) - 1;
                if (e[0] & 0x40)
                    memset(lfn, 0, sizeof lfn);
                for (int j = 0; j < 13 && ord >= 0 && ord < 19; j++) {
                    uint32_t ch = r16(e + pos[j]);
                    if (ch && ch != 0xFFFF)
                        lfn[13 * ord + j] = (char)ch;
                }
                continue;
            }
            char sfn[13];
            int k2 = 0;
            for (int j = 0; j < 8 && e[j] != ' '; j++)
                sfn[k2++] = (char)e[j];
            if (e[8] != ' ')
                sfn[k2++] = '.';
            for (int j = 8; j < 11 && e[j] != ' '; j++)
                sfn[k2++] = (char)e[j];
            sfn[k2] = 0;
            int hit = lfn[0] ? !strcmp(lfn, name) : !strcasecmp(sfn, name);
            lfn[0] = 0;
            if (hit) {
                memcpy(ent, e, 32);
                free(buf);
                return 0;
            }
        }
        free(buf);
    }
    return -1;
}

static uint8_t *vfile(const vol *v, const char *path, uint32_t *size)
{
    uint8_t e[32];
    uint32_t dir = v->root;
    char buf[512];
    snprintf(buf, sizeof buf, "%s", path);
    for (char *s = strtok(buf, "/"); s; s = strtok(NULL, "/")) {
        if (vfind(v, dir, s, e))
            return NULL;
        dir = r16(e + 20) << 16 | r16(e + 26);
    }
    *size = r32(e + 28);
    uint8_t *out = malloc(*size + 1);
    uint32_t at = 0;
    for (uint32_t c = dir; at < *size && c >= 2 && c < 0x0FFFFFF8; c = vnext(v, c), at += v->clus)
        vread(v, v->data + (uint64_t)(c - 2) * v->clus, out + at, *size - at < v->clus ? *size - at : v->clus);
    out[*size] = 0;
    return out;
}

static uint8_t *readall(const char *path, uint32_t *n)
{
    FILE *f = fopen(path, "rb");
    if (!f)
        return NULL;
    fseeko(f, 0, SEEK_END);
    *n = (uint32_t)ftello(f);
    fseeko(f, 0, SEEK_SET);
    uint8_t *b = malloc(*n + 1);
    if (fread(b, 1, *n, f) != *n)
        *n = 0;
    fclose(f);
    return b;
}

/* the calibration's CRC-16 as [SWITCHBREW] "Calibration" lists it: a table over nibbles, the low one first, 55AAh in */
static uint16_t crc16_nibbles(const uint8_t *p, size_t n)
{
    static const uint16_t t[16] = {0x0000, 0xCC01, 0xD801, 0x1400, 0xF001, 0x3C00, 0x2800, 0xE401,
                                   0xA001, 0x6C00, 0x7800, 0xB401, 0x5000, 0x9C01, 0x8801, 0x4400};
    uint16_t crc = 0x55AA;
    while (n--) {
        crc = (uint16_t)(((crc >> 4) & 0x0FFF) ^ t[crc & 0xF] ^ t[*p & 0xF]);
        crc = (uint16_t)(((crc >> 4) & 0x0FFF) ^ t[crc & 0xF] ^ t[(*p >> 4) & 0xF]);
        p++;
    }
    return crc;
}

/* a calibration binary C (8000h bytes, decrypted) checked as its readers check it, written from [SWITCHBREW]
   "Calibration" and [AMS] (amsmitm_prodinfo_utils.cpp, cal_battery_api.cpp), not from tools/emummc's cal0.c: the
   header (magic, its CRC, the body's size and SHA-256), the CRC-16 blocks Atmosphère and settings read (offset and
   size, the CRC in the last two bytes), the SHA-256 blocks, the serial number's characters, and the values
   tools/emummc chose for the region, the product model and the serial number */
static void check_cal0(const uint8_t *c)
{
    CHECK(!memcmp(c, "CAL0", 4), "PRODINFO: the magic CAL0");
    CHECK(crc16_nibbles(c, 0x1E) == r16(c + 0x1E), "PRODINFO: the header's CRC-16");
    uint32_t body = r32(c + 8);
    uint8_t h[32];
    CHECK(body >= 0x4350 - 0x40 && body <= 0x8000 - 0x40, "PRODINFO: the body's size %Xh", body);
    if (body <= 0x8000 - 0x40) {
        sha256(c + 0x40, body, h);
        CHECK(!memcmp(h, c + 0x20, 32), "PRODINFO: the body's SHA-256");
    }
    static const struct {
        uint16_t off, size;
        const char *what;
    } crcb[] = {{0x0040, 0x20, "ConfigurationId1"}, {0x0080, 0x190, "WlanCountryCodes"},
                {0x0210, 0x08, "WlanMacAddress"}, {0x0220, 0x08, "BdAddress"}, /* 8 bytes: settings' check */
                {0x0230, 0x08, "AccelerometerOffset"}, {0x0238, 0x08, "AccelerometerScale"},
                {0x0240, 0x08, "GyroscopeOffset"}, {0x0248, 0x08, "GyroscopeScale"}, {0x0250, 0x20, "SerialNumber"},
                {0x0480, 0x190, "EccB233DeviceCertificate"}, {0x09B0, 0x120, "SslKey"},
                {0x0AD0, 0x10, "SslCertificateSize"}, {0x2CE0, 0x20, "BatteryLot"},
                {0x2D00, 0x810, "SpeakerCalibrationValue"}, {0x3510, 0x10, "RegionCode"},
                {0x35A0, 0x80, "AmiiboEcdsaCertificate"}, {0x36A0, 0xA0, "AmiiboEcqvBlsRootCertificate"},
                {0x3740, 0x10, "ProductModel"}, {0x3750, 0x10, "ColorVariation"},
                {0x3760, 0x10, "LcdBacklightBrightnessMapping"}, {0x3AE0, 0x140, "ExtendedSslKey"},
                {0x3D60, 0x10, "LcdVendorId"}, {0x3D70, 0x250, "ExtendedRsa2048DeviceKey"},
                {0x3FC0, 0x250, "Rsa2048DeviceCertificate"}, {0x4220, 0x10, "HousingSubColor"},
                {0x4230, 0x10, "HousingBezelColor"}, {0x4240, 0x10, "HousingMainColor1"},
                {0x4310, 0x10, "BatteryVersion"}};
    for (size_t i = 0; i < sizeof crcb / sizeof crcb[0]; i++)
        CHECK(crc16_nibbles(c + crcb[i].off, crcb[i].size - 2u) == r16(c + crcb[i].off + crcb[i].size - 2),
              "PRODINFO: %s's CRC-16", crcb[i].what);
    uint32_t ssl = r32(c + 0xAD0);
    CHECK(ssl <= 0x800, "PRODINFO: SslCertificateSize %Xh", ssl);
    sha256(c + 0xAE0, ssl <= 0x800 ? ssl : 0, h);
    CHECK(!memcmp(h, c + 0x12E0, 32), "PRODINFO: the SSL certificate's SHA-256 (over SslCertificateSize bytes)");
    sha256(c + 0xAE0, 0x800, h);
    CHECK(!memcmp(h, c + 0x12E0, 32), "PRODINFO: the SSL certificate's SHA-256 (over 800h bytes, Atmosphere's)");
    sha256(c + 0x1300, 0x1000, h);
    CHECK(!memcmp(h, c + 0x2300, 32), "PRODINFO: RandomNumber's SHA-256");
    sha256(c + 0x2440, 0x400, h);
    CHECK(!memcmp(h, c + 0x2840, 32), "PRODINFO: GameCardCertificate's SHA-256");
    int alnum = 1;
    for (int i = 0; i < 14; i++)
        alnum &= (c[0x250 + i] >= '0' && c[0x250 + i] <= '9') || (c[0x250 + i] >= 'A' && c[0x250 + i] <= 'Z');
    CHECK(alnum && c[0x250 + 14] == 0 && !memcmp(c + 0x250, "XAW", 3), "PRODINFO: the serial number %.14s",
          (const char *)c + 0x250);
    CHECK(r32(c + 0x3510) == 1, "PRODINFO: RegionCode 1 (USA)");
    CHECK(r32(c + 0x3740) == 1, "PRODINFO: ProductModel 1 (Nx)");
    CHECK(crc16_nibbles(c + 0x2A90, 0x24E) == r16(c + 0x2A90 + 0x24E), "PRODINFO: Rsa2048ETicketCertificate's CRC-16");
    CHECK(crc16_nibbles(c + 0x3890, 0x24E) == r16(c + 0x3890 + 0x24E), "PRODINFO: ExtendedRsa2048ETicketKey's CRC-16");
}

static uint32_t be32r(const uint8_t *p)
{
    return (uint32_t)p[0] << 24 | (uint32_t)p[1] << 16 | (uint32_t)p[2] << 8 | p[3];
}

/* the eTicket device key of C as Exosphère imports it ([AMS] secmon_smc_device_unique_data.cpp: the IV, AES-CTR
   over 220h bytes, the GMAC of the plain bytes after them; d, n, e, zeros, the device id 0 in its last 8 bytes),
   decrypted with KEK: the GMAC, the layout, an RSA key that undoes itself (m^e^d = m for two m), and the
   certificate's modulus and exponent the same ([3DBREW] "Certificates", the ECDSA-signed layout) */
static void check_es(const uint8_t *c, const uint8_t kek[16])
{
    const uint8_t *k = c + 0x3890, *iv = k;
    uint8_t p[0x220], tag[16];
    memcpy(p, k + 16, sizeof p);
    aes128 a;
    aes128_init(&a, kek);
    aes128_ctr(&a, iv, p, sizeof p);
    aes128_gmac(&a, iv, p, sizeof p, tag);
    CHECK(!memcmp(tag, k + 0x230, 16), "eTicket key: its GMAC");
    int zero = 1;
    for (int i = 0x204; i < 0x220; i++)
        zero &= p[i] == 0;
    CHECK(be32r(p + 0x200) == 65537 && zero, "eTicket key: e 65537, the padding and the device id 0");
    const uint8_t *d = p, *n = p + 0x100;
    CHECK(n[0] & 0x80 && n[255] & 1, "eTicket key: a 2048-bit odd modulus");
    static const uint8_t e[3] = {0x01, 0x00, 0x01};
    for (int t = 0; t < 2; t++) {
        uint8_t m[256], x[256], y[256];
        for (int i = 0; i < 256; i++)
            m[i] = (uint8_t)(t ? 0x5A ^ i : i * 37 + 1);
        m[0] = 0x01;
        rsa_modexp(x, m, e, 3, n, 256);
        rsa_modexp(y, x, d, 256, n, 256);
        CHECK(memcmp(x, m, 256) && !memcmp(y, m, 256), "eTicket key: (m^e)^d = m, m %d", t);
    }
    const uint8_t *cert = c + 0x2A90;
    CHECK(be32r(cert) == 0x10005 && be32r(cert + 0xC0) == 1 && !memcmp(cert + 0xC4, "NX0000000000000000-0", 21),
          "eTicket certificate: ECDSA-SHA256 signed, an RSA-2048 key, the name");
    CHECK(!memcmp(cert + 0x108, n, 256) && be32r(cert + 0x208) == 65537, "eTicket certificate: the key's n and e");
}

/* PRODINFO and PRODINFOF of the user area at U (GPT entries ENTS) decrypted with BIS key 0 */
static void check_prodinfo(uint64_t U, const uint8_t *ents, const uint8_t bis0[32], const uint8_t *ekek)
{
    xts128 x;
    xts128_init(&x, bis0);
    uint8_t *c = malloc(0x8000);
    sread(U + 512 * r64(ents + 32), c, 0x8000);
    xts128_dec(&x, 0, 0x4000, c, 0x8000);
    check_cal0(c);
    if (ekek)
        check_es(c, ekek);
    sread(U + 512 * r64(ents + 128 + 32), c, 0x4000);
    xts128_dec(&x, 0, 0x4000, c, 0x4000);
    CHECK(r16(c + 510) == 0xAA55 && r16(c + 11) == 512 && !memcmp(c + 54, "FAT12", 5) &&
              r16(c + 19) == (r64(ents + 128 + 40) - r64(ents + 128 + 32) + 1),
          "PRODINFOF: a FAT12 boot sector over the partition");
    const uint8_t *fat = c + 512 * r16(c + 14);
    CHECK(fat[0] == c[21] && fat[1] == 0xFF && fat[2] == 0xFF && fat[3] == 0 && !memcmp(fat, fat + 512 * r16(c + 22), 512),
          "PRODINFOF: its FATs empty");
    free(c);
}

/* mkfw prodinfo OUT.simg SECTOR KEY: an emuMMC at SECTOR of OUT, its PRODINFO and PRODINFOF with BIS key 0 KEY (64
   hex digits) */
static int check_image(const char *out, const char *sector, const char *key, const char *ekeys)
{
    uint8_t bis0[32], ekek[16];
    for (int i = 0; ekeys && i < 16; i++) {
        unsigned v;
        sscanf(ekeys + 2 * i, "%2x", &v);
        ekek[i] = (uint8_t)v;
    }
    if (simg_open(out) || strlen(key) != 64) {
        printf("FAIL: cannot read %s, or the key is not 64 hex digits\n", out);
        return 1;
    }
    for (int i = 0; i < 32; i++) {
        unsigned v;
        sscanf(key + 2 * i, "%2x", &v);
        bis0[i] = (uint8_t)v;
    }
    const uint64_t U = 512 * strtoull(sector, NULL, 0) + (8 << 20);
    uint8_t g[512], ents[128 * 128];
    sread(U + 512, g, 512);
    CHECK(!memcmp(g, "EFI PART", 8), "the GPT");
    sread(U + 512 * r64(g + 72), ents, sizeof ents);
    check_prodinfo(U, ents, bis0, ekeys ? ekek : NULL);
    printf(fails ? "FAILED\n" : "PASS\n");
    return fails != 0;
}

static int check(const char *dir, const char *out)
{
    /* the ciphers' known answers */
    uint8_t k16[16], b[16];
    for (int i = 0; i < 16; i++)
        k16[i] = (uint8_t)i;
    static const uint8_t pt[16] = {0x00, 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88, 0x99, 0xaa, 0xbb, 0xcc, 0xdd, 0xee, 0xff};
    static const uint8_t ct[16] = {0x69, 0xc4, 0xe0, 0xd8, 0x6a, 0x7b, 0x04, 0x30, 0xd8, 0xcd, 0xb7, 0x80, 0x70, 0xb4, 0xc5, 0x5a};
    aes128 a;
    aes128_init(&a, k16);
    memcpy(b, pt, 16);
    aes128_enc(&a, b);
    CHECK(!memcmp(b, ct, 16), "AES-128: FIPS 197 C.1");
    aes128_dec(&a, b);
    CHECK(!memcmp(b, pt, 16), "AES-128 decryption: FIPS 197 C.1");
    uint8_t h[32];
    static const uint8_t abc[32] = {0xba, 0x78, 0x16, 0xbf, 0x8f, 0x01, 0xcf, 0xea, 0x41, 0x41, 0x40, 0xde, 0x5d, 0xae, 0x22, 0x23, 0xb0, 0x03, 0x61, 0xa3, 0x96, 0x17, 0x7a, 0x9c, 0xb4, 0x10, 0xff, 0x61, 0xf2, 0x00, 0x15, 0xad};
    sha256("abc", 3, h);
    CHECK(!memcmp(h, abc, 32), "SHA-256 of abc");
    uint8_t xk[32], xb[0x400];
    for (int i = 0; i < 32; i++)
        xk[i] = (uint8_t)i;
    for (int i = 0; i < 0x400; i++)
        xb[i] = (uint8_t)i;
    xts128 x;
    xts128_init(&x, xk);
    xts128_enc(&x, 5, 0x200, xb, sizeof xb);
    static const uint8_t xh[32] = {0x55, 0xe7, 0x27, 0xa0, 0x27, 0xc7, 0x2c, 0x10, 0x5b, 0x20, 0x2a, 0xc5, 0xcc, 0xc3, 0xc1, 0xd8, 0x5a, 0x4f, 0x44, 0x74, 0xa7, 0x35, 0x72, 0x36, 0x2e, 0xe3, 0x6a, 0xea, 0xdd, 0x34, 0xd3, 0x23};
    sha256(xb, sizeof xb, h);
    CHECK(!memcmp(h, xh, 32), "AES-XTS with the big-endian tweak: pyca/cryptography's answer");
    uint8_t aad[0x30], tag[16];
    for (int i = 0; i < 0x30; i++)
        aad[i] = (uint8_t)(3 * i);
    aes128_gmac(&a, k16, aad, sizeof aad, tag);
    static const uint8_t gt[16] = {0x3b, 0xff, 0x81, 0x98, 0x4e, 0xab, 0xd4, 0x8c,
                                   0x2c, 0x7e, 0xf1, 0x03, 0x29, 0x0e, 0x2e, 0x1a};
    CHECK(!memcmp(tag, gt, 16), "GMAC with a 16-byte IV: pyca/cryptography's answer");
    uint8_t mn[256], ma[256], me[256], mr[256];
    for (int i = 0; i < 256; i++) {
        mn[i] = (uint8_t)(i * 7 + 3);
        ma[i] = (uint8_t)(i * 13 + 5);
        me[i] = (uint8_t)(i * 31 + 11);
    }
    mn[0] |= 0x80;
    mn[255] |= 1;
    ma[0] = 0x12;
    rsa_modexp(mr, ma, me, 256, mn, 256);
    sha256(mr, 256, h);
    static const uint8_t mh[32] = {0x34, 0x9d, 0x2d, 0x4c, 0x20, 0x18, 0x3f, 0xce, 0x94, 0xe8, 0x20,
                                   0x71, 0x6e, 0xef, 0x88, 0x78, 0x93, 0x1a, 0x41, 0x4b, 0xba, 0x8c,
                                   0x43, 0xf7, 0x8b, 0xf4, 0xba, 0x8f, 0xeb, 0x07, 0x3f, 0xb4};
    CHECK(!memcmp(h, mh, 32), "a 2048-bit modular exponentiation: Python's pow");

    char p[1024];
    keyset k;
    snprintf(p, sizeof p, "%s/test.keys", dir);
    if (keys_load(&k, p) || simg_open(out)) {
        printf("FAIL: cannot read %s or %s\n", p, out);
        return 1;
    }
    /* the SD card's emummc.ini */
    uint8_t mbr[512];
    sread(0, mbr, 512);
    vol sd;
    CHECK(!vopen(&sd, 512ull * r32(mbr + 446 + 8), NULL), "the SD card's FAT32");
    uint32_t n;
    char *ini = (char *)vfile(&sd, "emummc/emummc.ini", &n);
    CHECK(ini && strstr(ini, "[emummc]\nenabled=1\nsector=0x"), "emummc/emummc.ini on the SD card");
    uint8_t *kt = vfile(&sd, "atmosphere/keys.txt", &n);
    CHECK(kt && n > 100, "the SD card's own files kept");
    uint64_t E = ini ? 512 * strtoull(strstr(ini, "sector=") + 7, NULL, 16) : 0;
    CHECK(E >= (41 << 20) && E % (16 << 20) == 0, "the emuMMC after the SD card's bytes, at 16 MiB");
    const uint64_t U = E + (8 << 20), USER = 0x747C00000ull;
    CHECK(sc[nsc - 1].off + sc[nsc - 1].n == U + USER, "the card ends where the user area does");

    /* BOOT0, BOOT1 */
    uint8_t *nf[3], *sf3[3];
    uint32_t nn[3], sn[3];
    for (int i = 0; i < 3; i++) {
        nf[i] = boot_file(0, i, &nn[i]);
        sf3[i] = boot_file(1, i, &sn[i]);
    }
    uint8_t *t = malloc(0x800000);
    static const struct {
        uint64_t at;
        int safe, file;
        const char *what;
    } boot[] = {{0, 0, 0, "BOOT0 normal BCT"}, {0x4000, 1, 0, "BOOT0 safe BCT"}, {0x8000, 0, 0, "BOOT0 normal BCT backup"},
                {0xC000, 1, 0, "BOOT0 safe BCT backup"}, {0x100000, 0, 1, "BOOT0 package1"},
                {0x140000, 0, 1, "BOOT0 package1 backup"}, {0x400000, 1, 1, "BOOT1 safe package1"},
                {0x440000, 1, 1, "BOOT1 safe package1 backup"}};
    for (size_t i = 0; i < sizeof boot / sizeof boot[0]; i++) {
        uint8_t *want = boot[i].safe ? sf3[boot[i].file] : nf[boot[i].file];
        uint64_t wn = boot[i].safe ? sn[boot[i].file] : nn[boot[i].file], slot = boot[i].file ? 0x40000 : 0x4000;
        sread(E + boot[i].at, t, slot);
        int pad0 = 1;
        for (uint64_t j = wn; j < slot; j++)
            pad0 &= t[j] == 0;
        CHECK(want && !memcmp(t, want, wn) && pad0, "%s", boot[i].what);
    }

    /* the GPT */
    uint8_t g[512], ents[128 * 128], bk[512];
    sread(U + 512, g, 512);
    uint32_t hc = r32(g + 16);
    memset(g + 16, 0, 4);
    CHECK(!memcmp(g, "EFI PART", 8) && crc32(g, 92) == hc, "the GPT header and its CRC");
    sread(U + 512 * r64(g + 72), ents, sizeof ents);
    CHECK(crc32(ents, sizeof ents) == r32(g + 88), "the GPT entries' CRC");
    sread(U + 512 * r64(g + 32), bk, 512);
    CHECK(r64(g + 32) == USER / 512 - 1 && !memcmp(bk, "EFI PART", 8) && r64(bk + 24) == r64(g + 32), "the backup GPT header");
    uint8_t bents[128 * 128];
    sread(U + 512 * r64(bk + 72), bents, sizeof bents);
    CHECK(!memcmp(bents, ents, sizeof ents), "the backup GPT entries");
    static const char *const names[] = {"PRODINFO", "PRODINFOF", "BCPKG2-1-Normal-Main", "BCPKG2-2-Normal-Sub",
                                        "BCPKG2-3-SafeMode-Main", "BCPKG2-4-SafeMode-Sub", "BCPKG2-5-Repair-Main",
                                        "BCPKG2-6-Repair-Sub", "SAFE", "SYSTEM", "USER"};
    uint64_t poff[11] = {0};
    for (int i = 0; i < 11; i++) {
        char nm[40] = {0};
        for (int c = 0; c < 36; c++)
            nm[c] = (char)ents[128 * i + 56 + 2 * c];
        CHECK(!strcmp(nm, names[i]), "GPT entry %d is %s", i, names[i]);
        poff[i] = 512 * r64(ents + 128 * i + 32);
    }
    for (int i = 0; i < 4; i++) {
        uint8_t *want = i < 2 ? nf[2] : sf3[2];
        uint32_t wn = i < 2 ? nn[2] : sn[2];
        sread(U + poff[2 + i], t, 0x4000 + wn);
        int zero = 1;
        for (int j = 0; j < 0x4000; j++)
            zero &= t[j] == 0;
        CHECK(want && zero && !memcmp(t + 0x4000, want, wn), "%s: BootConfig empty, package2", names[2 + i]);
    }

    /* PRODINFO and PRODINFOF: BIS key 0 of the made-up keys with a zero SBK as Exosphère answers it on fuses below
       patch version 7Fh, worked out apart from tools/emummc (pyca/cryptography: the device key by the chain of
       emummc.c's header, then AES-CTR with it over 16 zero bytes from [AMS]'s calibration counter, the second half
       XORed with its tweak) */
    static const uint8_t bis0[32] = {
        0xC2, 0x27, 0x79, 0xA7, 0x65, 0x42, 0xCC, 0xE0, 0xAD, 0xC5, 0x82, 0x86, 0x3A, 0xDA, 0x00, 0x13,
        0x6E, 0xED, 0xE3, 0x6D, 0x9A, 0x6C, 0x75, 0xC2, 0x61, 0xDA, 0xCD, 0x2B, 0xE7, 0xAD, 0x21, 0x0D};
    uint8_t ekek[16];
    key_of(14, ekek, 16);
    check_prodinfo(U, ents, bis0, ekek);

    /* SYSTEM and USER */
    /* the BIS key of the made-up keys with a zero SBK, worked out apart from tools/emummc (pyca/cryptography's
       AES-ECB, the chain of emummc.c's header) */
    static const uint8_t bis[32] = {
        0xE2, 0xC3, 0xC2, 0x68, 0x47, 0xF0, 0x4B, 0xBD, 0xF7, 0xFE, 0xBD, 0xE2, 0x5C, 0x77, 0x95, 0x4E,
        0xCF, 0x27, 0xDD, 0xD4, 0xAF, 0xFD, 0x48, 0x2C, 0x74, 0x04, 0x21, 0x88, 0xC2, 0x44, 0x82, 0x65};
    vol sys, user;
    CHECK(!vopen(&sys, U + poff[9], bis), "SYSTEM's FAT32 with the derived BIS key");
    CHECK(!vopen(&user, U + poff[10], bis), "USER's FAT32 with the derived BIS key");
    CHECK(vfat_ok(&sys), "SYSTEM's FAT: its copies, chains and free count");
    CHECK(vfat_ok(&user), "USER's FAT: its copies, chains and free count");
    int nnca = 0;
    snprintf(p, sizeof p, "%s/fw", dir);
    DIR *l = opendir(p);
    struct dirent *de;
    while (l && (de = readdir(l))) {
        const char *name = de->d_name;
        if (name[0] == '.')
            continue;
        uint8_t id[16];
        for (int i = 0; i < 16; i++) {
            unsigned v;
            sscanf(name + 2 * i, "%2x", &v);
            id[i] = (uint8_t)v;
        }
        char path[300], fp[1400];
        snprintf(path, sizeof path, "Contents/registered/%.32s.nca", name);
        snprintf(fp, sizeof fp, "%s/fw/%s", dir, name);
        uint32_t want_n = 0, got_n = 0;
        uint8_t *want = readall(fp, &want_n);
        if (!want) {
            snprintf(fp, sizeof fp, "%s/fw/%s/00", dir, name);
            want = readall(fp, &want_n);
        }
        uint8_t *got = vfile(&sys, path, &got_n);
        CHECK(want && got && got_n == want_n && !memcmp(got, want, want_n), "SYSTEM:/%s", path);
        nnca++;
        free(want);
        free(got);
    }
    if (l)
        closedir(l);
    CHECK(nnca == 5, "the five NCAs");
    uint8_t e[32];
    CHECK(!vfind(&sys, sys.root, "Contents", e), "SYSTEM:/Contents");
    printf(fails ? "FAILED\n" : "PASS\n");
    return fails != 0;
}

int main(int argc, char **argv)
{
    if (argc == 3 && !strcmp(argv[1], "make"))
        return make(argv[2]);
    if (argc == 4 && !strcmp(argv[1], "check"))
        return check(argv[2], argv[3]);
    if ((argc == 5 || argc == 6) && !strcmp(argv[1], "prodinfo"))
        return check_image(argv[2], argv[3], argv[4], argc == 6 ? argv[5] : NULL);
    fprintf(stderr, "usage: mkfw make DIR | mkfw check DIR OUT.simg | mkfw prodinfo OUT.simg SECTOR KEY [EKEK]\n");
    return 2;
}
