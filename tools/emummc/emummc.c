/* SPDX-License-Identifier: GPL-3.0-or-later */
/* emummc - a synthetic emuMMC for Atmosphère from a "stripped firmware": a folder of a firmware's NCAs (the files
   of a system update, not an image of a console's eMMC) and a keys file.

     emummc --fw DIR --keys FILE -o OUT.simg [--sd SD.img] [--mariko] [--exfat]

   OUT is an Android sparse image ([SIMG]). With --sd it is that SD card image (an MBR, FAT32 first partition)
   followed, at the first 16 MiB boundary after it, by the emuMMC as Atmosphère's partition-based emuMMC lays it out
   ([AMS] fusee_emummc.cpp: BOOT0's 4 MiB, then 4 MiB (BOOT1), then the user area to the card's end), with
   emummc/emummc.ini on the FAT32 naming its sector. Without --sd OUT is the emuMMC alone (BOOT0, BOOT1, the user
   area), to put at a sector of a card.

   What is made ([SWITCHBREW] "Flash Filesystem", the 32 GB eMMC):
   - BOOT0: the BCT of the normal (0100000000000819) and the safe mode (010000000000081A) BootImagePackage, each with
     its backup (0, 4000h, 8000h, C000h), and the normal package1 and its backup (100000h, 140000h); fusee reads
     package1 at 100000h for the firmware's version ([AMS] fusee_setup_horizon.cpp). The keyblobs (180000h) are
     console-unique and are not made: fusee does not read them for 6.2.0 and later.
   - BOOT1: the safe mode package1 and its backup (0, 40000h).
   - The user area: a GPT (a protective MBR, the header and 128 entries, a backup at the end) with the eleven
     partitions; BCPKG2-1/-2 hold the normal package2 after an empty BootConfig (4000h), BCPKG2-3/-4 the safe mode
     one; SYSTEM (BIS key 2) and USER (BIS key 3, the same key) are FAT32 volumes, AES-XTS with the BIS key
     (4000h-byte sectors, the Switch's tweak), clusters of 16 KiB; SYSTEM holds every NCA of the
     firmware at Contents/registered/<content id>.nca: the built-in system storage is flat ([AMS]
     ncm_content_manager_impl.cpp: BuiltInSystem's MakeFlatContentFilePath, ncm_make_path.cpp), and an
     empty Contents/placehld; no save data: Atmosphère's ncm builds the content meta database from the registered
     contents when its save is missing or empty ([AMS] ncm_content_manager_impl.cpp,
     IsNeedRebuildSystemContentMetaDatabase).
   - PRODINFO: a synthetic calibration binary (CAL0) of a console of its own, its header's CRC-16 and body hash and
     every block's CRC-16 or SHA-256 valid, the values in cal0.c (serial number XAW00000000000, region USA, product
     model Nx; no key, certificate or signature: those blocks are zeros); PRODINFOF: an empty FAT12. Both are AES-XTS
     with BIS key 0 (bis0_key()), 4000h-byte sectors; only their first 8000h bytes are written, the rest stays zeros.
   - Not made, each a named gap: SAFE (64 MiB holds too few clusters of 16 KiB for FAT32), BCPKG2-5/-6 (repair), the
     keyblobs.

   The BIS key is the one the console xspe models derives (bis_key()): fusee makes the device key from the TSEC key
   and the SBK in the SE's key slot 14 ([AMS] fusee_key_derivation.cpp, DeriveKeysErista: keyblob key = AES-D(SBK,
   AES-D(tsec_key, keyblob_key_source_00)), device key = AES-D(keyblob key, per_console_key_source)), and FS the BIS
   key from the device key ([SWITCHBREW] "Cryptosystem": kek = AES-D(AES-D(device key, aes_kek_generation_source),
   bis_kek_source), key = AES-D(AES-D(kek, aes_key_generation_source), bis_key_source_02), ECB). The SBK is the
   keys file's secure_boot_key, zeros without one: then the image is for a console of its own, as xspe's --keys
   with no secure_boot_key makes it (src/sys/nx/soc/boot.lisp), and differs from the file's bis_key_02. A keys
   file without the sources gives bis_key_02 and bis_key_03 as they are.

   The firmware, the keys and the output are a console's content: they stay on this machine (CLAUDE.md). */
#include "cal0.h"
#include "crypt.h"
#include "fat32.h"
#include "image.h"
#include "nca.h"

#include <ctype.h>
#include <dirent.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#define MiB (1ull << 20)
#define USER_SIZE 0x747C00000ull /* the 32 GB eMMC's user area: its backup GPT header at 747BFFE00h */

static const char *const usage =
    "usage: emummc --fw DIR --keys FILE -o OUT.simg [--sd SD.img] [--mariko] [--exfat] [--fuse-patched]\n"
    "  DIR     a firmware's NCAs (a system update's files, \"stripped firmware\")\n"
    "  FILE    a keys file (name = hex): header_key, key_area_key_system_NN; tsec_key, [secure_boot_key] and the\n"
    "          BIS key sources (keyblob_key_source_00, per_console_key_source, aes_kek_generation_source,\n"
    "          aes_key_generation_source, bis_kek_source, bis_key_source_02), or bis_key_02 and bis_key_03\n"
    "  --sd    an SD card image (MBR, FAT32 first partition) to put the emuMMC after, with emummc/emummc.ini\n"
    "  --mariko  package1 and the BCT for Mariko (a/), not Erista (nx/)\n"
    "  --exfat   the exFAT BootImagePackages (081B, 081C)\n"
    "  --fuse-patched  BIS key 0 (PRODINFO's) as Exosphère makes it on fuses of patch version 7Fh or later, from\n"
    "          retail_specific_aes_key_source and bis_key_source_00; without it, as on xspe's console (no such fuse)\n";

/* AES-128 ECB decryption of N bytes (whole blocks) of IN with KEY into OUT */
static void ecb_dec(const uint8_t key[16], const uint8_t *in, uint8_t *out, size_t n)
{
    aes128 a;
    aes128_init(&a, key);
    for (size_t i = 0; i < n; i += 16) {
        memcpy(out + i, in + i, 16);
        aes128_dec(&a, out + i);
    }
}

/* the BIS key of SYSTEM and USER as the modelled console derives it (the header's comment) into OUT, the device key
   into DK -> 2 with the file's secure_boot_key, 1 with a zero SBK, 0 when the file lacks tsec_key or a source */
static int bis_key(const keyset *k, uint8_t out[32], uint8_t dk[16])
{
    static const uint8_t zero[16];
    const uint8_t *tsec = keys_get(k, "tsec_key", 16), *sbk = keys_get(k, "secure_boot_key", 16),
                  *kbs = keys_get(k, "keyblob_key_source_00", 16), *pcs = keys_get(k, "per_console_key_source", 16),
                  *kgs = keys_get(k, "aes_kek_generation_source", 16), *ygs = keys_get(k, "aes_key_generation_source", 16),
                  *bks = keys_get(k, "bis_kek_source", 16), *bs2 = keys_get(k, "bis_key_source_02", 32);
    if (!tsec || !kbs || !pcs || !kgs || !ygs || !bks || !bs2)
        return 0;
    uint8_t t[16], kb[16], kek[16], kg[16];
    ecb_dec(tsec, kbs, t, 16);
    ecb_dec(sbk ? sbk : zero, t, kb, 16);
    ecb_dec(kb, pcs, dk, 16);
    ecb_dec(dk, kgs, t, 16);
    ecb_dec(t, bks, kek, 16);
    ecb_dec(kek, ygs, kg, 16);
    ecb_dec(kg, bs2, out, 32);
    return sbk ? 2 : 1;
}

/* BIS key 0, PRODINFO's and PRODINFOF's, from the device key DK into OUT: FS asks spl's GenerateSpecificAesKey for
   each half, and Exosphère answers by the fuses' patch version ([AMS] secmon_smc_aes.cpp, GenerateSpecificAesKeyImpl;
   fuse_api.cpp, GetPatchVersion: FUSE_SOC_SPEEDO_1_CALIB, fuse 138h). Below Odnx02A2 (7Fh), as xspe's console reads
   it (0, src/sys/nx/soc/soc.lisp sets no such fuse), each half is the secure data of the calibration: AES-CTR with
   the device key over 16 zero bytes from the counter below, i.e. AES-E(DK, counter), the second half XORed with the
   tweak below; the key sources are not used. From Odnx02A2 (FUSED != NULL: the file's
   retail_specific_aes_key_source then bis_key_source_00), each half is AES-D(AES-D(DK, retail_specific_aes_key_source),
   its half of bis_key_source_00); a console's keys file (Lockpick_RCM's) gives its bis_key_00 that way, checked
   2026-12-08 on one Erista's file. */
static void bis0_key(const uint8_t dk[16], const uint8_t *rsks, const uint8_t *bks0, uint8_t out[32])
{
    if (rsks && bks0) {
        uint8_t kek[16];
        ecb_dec(dk, rsks, kek, 16);
        ecb_dec(kek, bks0, out, 32);
        return;
    }
    /* [AMS] secmon_smc_aes.cpp: SecureDataCounters and SecureDataTweaks, SecureData_Calibration */
    static const uint8_t counter[16] = {0x3C, 0xD5, 0x92, 0xEC, 0x68, 0x31, 0x4A, 0x06,
                                        0xD4, 0x1B, 0x0C, 0xD9, 0xF6, 0x2E, 0xD9, 0xE9},
                         tweak[16] = {0xAC, 0xCA, 0x9A, 0xCA, 0xFF, 0x2E, 0xB9, 0x22,
                                      0xCC, 0x1F, 0x4F, 0xAD, 0xDD, 0x77, 0x21, 0x1E};
    aes128 a;
    aes128_init(&a, dk);
    memcpy(out, counter, 16);
    aes128_enc(&a, out);
    for (int i = 0; i < 16; i++)
        out[16 + i] = out[i] ^ tweak[i];
}

static void die(const char *fmt, const char *a)
{
    fprintf(stderr, "emummc: ");
    fprintf(stderr, fmt, a);
    fprintf(stderr, "\n");
    exit(1);
}

typedef struct {
    char path[1024];
    uint8_t id[16];
    uint64_t size;
    uint64_t title;
    uint8_t type;
} content;

typedef struct {
    const char *want; /* the file in the RomFS */
    uint64_t off, size;
} romfs_pick;

static void pick_fn(void *ud, const char *path, uint64_t off, uint64_t size)
{
    for (romfs_pick *p = ud; p->want; p++)
        if (!strcmp(p->want, path)) {
            p->off = off;
            p->size = size;
        }
}

typedef struct {
    uint8_t *bct, *pk1, *pk2;
    uint64_t nbct, npk1, npk2;
} bootpkg;

static uint8_t *read_section_file(nca *c, uint64_t off, uint64_t n)
{
    uint8_t *b = malloc(n ? n : 1);
    if (!b || nca_read(c, 0, off, b, n))
        die("%s: cannot read a RomFS file", c->path);
    return b;
}

static void load_bootpkg(const content *ct, const keyset *k, int mariko, bootpkg *out)
{
    nca c;
    char err[256];
    if (nca_open(&c, ct->path, k, err, sizeof err))
        die("%s", err);
    romfs_pick p[] = {{mariko ? "a/bct" : "nx/bct", 0, 0}, {mariko ? "a/package1" : "nx/package1", 0, 0},
                      {"nx/package2", 0, 0}, {NULL, 0, 0}};
    if (romfs_walk(&c, 0, pick_fn, p, err, sizeof err))
        die("%s", err);
    for (int i = 0; i < 3; i++)
        if (!p[i].size)
            die("the BootImagePackage has no %s", p[i].want);
    if (p[0].size > 0x4000 || p[1].size > 0x40000 || p[2].size > 0x800000 - 0x4000)
        die("%s: a boot file is larger than its place", ct->path);
    out->bct = read_section_file(&c, p[0].off, out->nbct = p[0].size);
    out->pk1 = read_section_file(&c, p[1].off, out->npk1 = p[1].size);
    out->pk2 = read_section_file(&c, p[2].off, out->npk2 = p[2].size);
    nca_close(&c);
}

static int content_id(const char *name, uint8_t id[16])
{
    for (int i = 0; i < 16; i++) {
        int hi = name[2 * i], lo = name[2 * i + 1];
        if (!isxdigit(hi) || !isxdigit(lo))
            return -1;
        id[i] = (uint8_t)((isdigit(hi) ? hi - '0' : tolower(hi) - 'a' + 10) << 4 |
                          (isdigit(lo) ? lo - '0' : tolower(lo) - 'a' + 10));
    }
    return strcmp(name + 32, ".nca") && strcmp(name + 32, ".cnmt.nca") ? -1 : 0;
}

static int content_cmp(const void *a, const void *b)
{
    return memcmp(((const content *)a)->id, ((const content *)b)->id, 16);
}

/* a GPT partition entry: the type GUID as switchbrew writes it */
typedef struct {
    const char *name, *type;
    uint64_t off, size;
} gpt_part;

static const gpt_part parts[] = {
    {"PRODINFO", "98109E25-64E2-4C95-8A77-414916F5BCEB", 0x4400, 0x3FBC00},
    {"PRODINFOF", "F3056AEC-5449-494C-9F2C-5FDCB75B6E6E", 0x400000, 0x400000},
    {"BCPKG2-1-Normal-Main", "5365DE36-911B-4BB4-8FF9-AA1EBCD73990", 0x800000, 0x800000},
    {"BCPKG2-2-Normal-Sub", "8455717B-BD2B-4162-8454-91695218FC38", 0x1000000, 0x800000},
    {"BCPKG2-3-SafeMode-Main", "8ED6C9A6-9C48-490B-BBEB-001D17A4C0F7", 0x1800000, 0x800000},
    {"BCPKG2-4-SafeMode-Sub", "5E99751C-56C9-47CC-AA30-B65039888917", 0x2000000, 0x800000},
    {"BCPKG2-5-Repair-Main", "C447D9A2-24B7-468A-98C8-595CD077165A", 0x2800000, 0x800000},
    {"BCPKG2-6-Repair-Sub", "9586E1A1-3AA2-4C90-91B3-2F4A5195B4D2", 0x3000000, 0x800000},
    {"SAFE", "A44F9F6B-4ED3-441F-A34A-56AAA136BC6A", 0x3800000, 0x4000000},
    {"SYSTEM", "ACB0CDF0-4F72-432D-AA0D-5388C733B224", 0x7800000, 0xA0000000},
    {"USER", "2B777F63-E842-47AF-94C4-25A7F18B2280", 0xA7800000, 0x680000000},
};
#define NPARTS (sizeof parts / sizeof parts[0])

static void w16(uint8_t *p, uint32_t v) { p[0] = (uint8_t)v; p[1] = (uint8_t)(v >> 8); }
static void w32(uint8_t *p, uint32_t v) { w16(p, v & 0xFFFF); w16(p + 2, v >> 16); }
static void w64(uint8_t *p, uint64_t v) { w32(p, (uint32_t)v); w32(p + 4, (uint32_t)(v >> 32)); }

/* a GUID's text to its 16 bytes: the first three fields little-endian ([UEFI] appendix A) */
static void guid_bytes(const char *s, uint8_t g[16])
{
    uint8_t raw[16];
    int n = 0;
    for (const char *p = s; *p && n < 16; p++)
        if (isxdigit((unsigned char)p[0]) && isxdigit((unsigned char)p[1])) {
            unsigned v;
            sscanf(p, "%2x", &v);
            raw[n++] = (uint8_t)v;
            p++;
        }
    static const int order[16] = {3, 2, 1, 0, 5, 4, 7, 6, 8, 9, 10, 11, 12, 13, 14, 15};
    for (int i = 0; i < 16; i++)
        g[i] = raw[order[i]];
}

/* a unique GUID made from a name: repeatable, version 4's bits set */
static void guid_made(const char *name, uint8_t g[16])
{
    uint8_t h[32];
    char buf[128];
    snprintf(buf, sizeof buf, "xspe emummc %s", name);
    sha256(buf, strlen(buf), h);
    memcpy(g, h, 16);
    g[7] = (uint8_t)((g[7] & 0x0F) | 0x40);
    g[8] = (uint8_t)((g[8] & 0x3F) | 0x80);
}

/* the GPT ([UEFI] chapter 5): the protective MBR and the primary header and entries (34 sectors) in PRI, the
   backup entries and header (33 sectors) in BAK */
static void make_gpt(uint8_t *pri, uint8_t *bak)
{
    const uint64_t lbas = USER_SIZE / 512;
    uint8_t *mbr = pri;
    mbr[446 + 4] = 0xEE;
    w32(mbr + 446 + 8, 1);
    w32(mbr + 446 + 12, lbas - 1 > 0xFFFFFFFFull ? 0xFFFFFFFFu : (uint32_t)(lbas - 1));
    mbr[446 + 2] = 0x02;
    mbr[446 + 5] = mbr[446 + 6] = mbr[446 + 7] = 0xFF;
    mbr[510] = 0x55;
    mbr[511] = 0xAA;
    uint8_t *ents = pri + 1024;
    for (size_t i = 0; i < NPARTS; i++) {
        uint8_t *e = ents + 128 * i;
        guid_bytes(parts[i].type, e);
        guid_made(parts[i].name, e + 16);
        w64(e + 32, parts[i].off / 512);
        w64(e + 40, (parts[i].off + parts[i].size) / 512 - 1);
        for (size_t c = 0; parts[i].name[c]; c++)
            w16(e + 56 + 2 * c, (uint8_t)parts[i].name[c]);
    }
    uint32_t ecrc = crc32(ents, 128 * 128);
    memcpy(bak, ents, 128 * 128);
    for (int b = 0; b < 2; b++) {
        uint8_t *h = b ? bak + 32 * 512 : pri + 512;
        memcpy(h, "EFI PART", 8);
        w32(h + 8, 0x00010000);
        w32(h + 12, 92);
        w64(h + 24, b ? lbas - 1 : 1);
        w64(h + 32, b ? 1 : lbas - 1);
        w64(h + 40, 34);
        w64(h + 48, lbas - 34);
        guid_made("disk", h + 56);
        w64(h + 72, b ? lbas - 33 : 2);
        w32(h + 80, 128);
        w32(h + 84, 128);
        w32(h + 88, ecrc);
        w32(h + 16, crc32(h, 92));
    }
}

static uint8_t *copy_at(uint64_t len, const void *src, uint64_t n)
{
    uint8_t *b = calloc(1, len);
    memcpy(b, src, n);
    return b;
}

static uint64_t up4k(uint64_t n) { return (n + 4095) & ~4095ull; }

int main(int argc, char **argv)
{
    const char *fw = NULL, *keysf = NULL, *out = NULL, *sd = NULL;
    int mariko = 0, exfat = 0, fused = 0;
    for (int i = 1; i < argc; i++) {
        if (!strcmp(argv[i], "--fw") && i + 1 < argc)
            fw = argv[++i];
        else if (!strcmp(argv[i], "--keys") && i + 1 < argc)
            keysf = argv[++i];
        else if (!strcmp(argv[i], "-o") && i + 1 < argc)
            out = argv[++i];
        else if (!strcmp(argv[i], "--sd") && i + 1 < argc)
            sd = argv[++i];
        else if (!strcmp(argv[i], "--mariko"))
            mariko = 1;
        else if (!strcmp(argv[i], "--exfat"))
            exfat = 1;
        else if (!strcmp(argv[i], "--fuse-patched"))
            fused = 1;
        else {
            fputs(usage, stderr);
            return 2;
        }
    }
    if (!fw || !keysf || !out) {
        fputs(usage, stderr);
        return 2;
    }
    keyset k;
    if (keys_load(&k, keysf))
        die("cannot read the keys file %s", keysf);
    uint8_t bisd[32], dk[16], bis0d[32];
    const uint8_t *bis2, *bis3, *bis0 = bis0d;
    const uint8_t *rsks = keys_get(&k, "retail_specific_aes_key_source", 16),
                  *bks0 = keys_get(&k, "bis_key_source_00", 32);
    if (fused && (!rsks || !bks0))
        die("--fuse-patched: %s lacks retail_specific_aes_key_source or bis_key_source_00", keysf);
    switch (bis_key(&k, bisd, dk)) {
    case 2:
        printf("emummc: the BIS key derived from secure_boot_key and tsec_key (the console's own)\n");
        bis2 = bis3 = bisd;
        bis0_key(dk, fused ? rsks : NULL, fused ? bks0 : NULL, bis0d);
        break;
    case 1:
        printf("emummc: the BIS key derived from tsec_key with no secure_boot_key (zeros): a console of its own\n");
        bis2 = bis3 = bisd;
        bis0_key(dk, fused ? rsks : NULL, fused ? bks0 : NULL, bis0d);
        break;
    default:
        bis2 = keys_get(&k, "bis_key_02", 32), bis3 = keys_get(&k, "bis_key_03", 32);
        bis0 = keys_get(&k, "bis_key_00", 32);
        if (!bis2 || !bis3)
            die("%s has neither the BIS key sources nor bis_key_02 and bis_key_03 (32 bytes each)", keysf);
        if (!bis0)
            printf("emummc: no bis_key_00 in %s: PRODINFO and PRODINFOF are not made\n", keysf);
    }
    printf("emummc: BIS key 0 %s\n", bis0 != bis0d ? "the file's bis_key_00"
                                     : fused ? "from bis_key_source_00 (fuses of patch version 7Fh or later)"
                                             : "the calibration's secure data (fuses below patch version 7Fh)");

    /* the firmware's contents */
    DIR *d = opendir(fw);
    if (!d)
        die("cannot open the firmware folder %s", fw);
    content *cs = NULL;
    size_t ncs = 0, cap = 0;
    struct dirent *de;
    while ((de = readdir(d))) {
        size_t l = strlen(de->d_name);
        if (l < 4 || strcmp(de->d_name + l - 4, ".nca"))
            continue;
        if (ncs == cap)
            cs = realloc(cs, (cap = cap ? 2 * cap : 256) * sizeof *cs);
        content *c = &cs[ncs];
        snprintf(c->path, sizeof c->path, "%s/%s", fw, de->d_name);
        if (content_id(de->d_name, c->id))
            die("%s: not named <content id>.nca", de->d_name);
        struct stat st;
        if (stat(c->path, &st) == 0 && S_ISDIR(st.st_mode)) {
            size_t pl = strlen(c->path);
            if (pl + 4 > sizeof c->path)
                die("%s: path too long", c->path);
            memcpy(c->path + pl, "/00", 4);
        }
        nca n;
        char err[256];
        if (nca_open(&n, c->path, &k, err, sizeof err)) {
            fprintf(stderr, "emummc: %s: %s\n", c->path, err);
            exit(1);
        }
        fstat(fileno(n.f), &st);
        c->size = (uint64_t)st.st_size;
        c->title = n.title;
        c->type = n.type;
        nca_close(&n);
        ncs++;
    }
    closedir(d);
    if (!ncs)
        die("%s holds no NCA", fw);
    qsort(cs, ncs, sizeof *cs, content_cmp);
    const content *normal = NULL, *safe = NULL, *sysver = NULL;
    for (size_t i = 0; i < ncs; i++) {
        if (cs[i].type != 4)
            continue;
        if (cs[i].title == (exfat ? 0x010000000000081Bull : 0x0100000000000819ull))
            normal = &cs[i];
        if (cs[i].title == (exfat ? 0x010000000000081Cull : 0x010000000000081Aull))
            safe = &cs[i];
        if (cs[i].title == 0x0100000000000809ull)
            sysver = &cs[i];
    }
    if (!normal || !safe)
        die("the firmware has no %s BootImagePackage (data NCAs 0100000000000819/081A, or 081B/081C)",
            exfat ? "exFAT" : "normal or safe mode");
    bootpkg bn, bs;
    load_bootpkg(normal, &k, mariko, &bn);
    load_bootpkg(safe, &k, mariko, &bs);

    /* the image: the SD card's bytes first when there is one */
    image img;
    memset(&img, 0, sizeof img);
    uint64_t E = 0, fat_base = 0;
    if (sd) {
        img.base = fopen(sd, "rb");
        if (!img.base)
            die("cannot open the SD card image %s", sd);
        struct stat st;
        fstat(fileno(img.base), &st);
        img.base_size = (uint64_t)st.st_size;
        uint8_t mbr[512];
        if (img_read_base(&img, 0, mbr, 512) || mbr[510] != 0x55 || mbr[511] != 0xAA ||
            (mbr[446 + 4] != 0x0B && mbr[446 + 4] != 0x0C))
            die("%s: no MBR with a FAT32 first partition (type 0Bh or 0Ch)", sd);
        fat_base = 512ull * (mbr[446 + 8] | mbr[446 + 9] << 8 | mbr[446 + 10] << 16 | (uint32_t)mbr[446 + 11] << 24);
        E = (img.base_size + 16 * MiB - 1) / (16 * MiB) * (16 * MiB);
    }
    const uint64_t U = E + 8 * MiB;
    img.size = U + USER_SIZE;

    /* BOOT0 and BOOT1 */
    uint8_t *bct = calloc(1, 0x10000);
    memcpy(bct, bn.bct, bn.nbct);
    memcpy(bct + 0x4000, bs.bct, bs.nbct);
    memcpy(bct + 0x8000, bn.bct, bn.nbct);
    memcpy(bct + 0xC000, bs.bct, bs.nbct);
    img_mem(&img, E, bct, 0x10000, NULL, 0);
    uint8_t *pk1 = calloc(1, 0x80000);
    memcpy(pk1, bn.pk1, bn.npk1);
    memcpy(pk1 + 0x40000, bn.pk1, bn.npk1);
    img_mem(&img, E + 0x100000, pk1, 0x80000, NULL, 0);
    uint8_t *spk1 = calloc(1, 0x80000);
    memcpy(spk1, bs.pk1, bs.npk1);
    memcpy(spk1 + 0x40000, bs.pk1, bs.npk1);
    img_mem(&img, E + 4 * MiB, spk1, 0x80000, NULL, 0);

    /* the GPT; BCPKG2-1 to -4 */
    /* the GPT's 34 sectors, then PRODINFO's first 8000h bytes (the calibration binary, AES-XTS with BIS key 0, its
       4000h-byte sectors numbered from the partition's start) to the next 4 KiB */
    const uint64_t npri = up4k(parts[0].off + CAL0_SIZE);
    uint8_t *pri = calloc(1, npri), *bak = calloc(1, 0x5000);
    make_gpt(pri, bak + 0x5000 - 33 * 512);
    if (bis0) {
        xts128 x;
        xts128_init(&x, bis0);
        /* the eTicket device key, with the file's eticket_rsa_kek (cal0.c) */
        const uint8_t *ekek = keys_get(&k, "eticket_rsa_kek", 16);
        rsa2048 rk;
        cal0_es es = {&rk, {0}, {0}, 0};
        if (ekek) {
            uint8_t h[32];
            rsa2048_make(&rk, CAL0_ES_SEED, strlen(CAL0_ES_SEED));
            sha256(CAL0_ES_SEED, strlen(CAL0_ES_SEED), h);
            memcpy(es.kek, ekek, 16);
            memcpy(es.iv, h, 16);
        }
        cal0_make(pri + parts[0].off, ekek ? &es : NULL);
        printf("emummc: PRODINFO's eTicket device key %s\n",
               ekek ? "made (RSA-2048 from the fixed seed, encrypted with eticket_rsa_kek)"
                    : "left zeros: the keys file has no eticket_rsa_kek");
        xts128_enc(&x, 0, 0x4000, pri + parts[0].off, CAL0_SIZE);
        uint8_t *calf = malloc(CALF_META);
        calf_make(calf, (uint32_t)parts[1].size);
        xts128_enc(&x, 0, 0x4000, calf, CALF_META);
        img_mem(&img, U + parts[1].off, calf, CALF_META, NULL, 0);
    }
    img_mem(&img, U, pri, npri, NULL, 0);
    img_mem(&img, U + USER_SIZE - 0x5000, bak, 0x5000, NULL, 0);
    for (int i = 0; i < 4; i++) {
        const bootpkg *b = i < 2 ? &bn : &bs;
        img_mem(&img, U + parts[2 + i].off + 0x4000, copy_at(up4k(b->npk2), b->pk2, b->npk2), up4k(b->npk2), NULL,
                0);
    }

    /* SYSTEM and USER */
    char err[256] = "";
    fat_node *sys = fat_root();
    fat_node *contents = fat_dir(sys, "Contents");
    fat_node *reg = fat_dir(contents, "registered");
    fat_dir(contents, "placehld");
    for (size_t i = 0; i < ncs; i++) {
        char fn[48];
        for (int j = 0; j < 16; j++)
            snprintf(fn + 2 * j, 3, "%02x", cs[i].id[j]);
        strcat(fn, ".nca");
        fat_file(reg, fn, cs[i].path, cs[i].size);
    }
    if (fat_make(&img, U + parts[9].off, parts[9].size, 0x4000, bis2, sys, "SYSTEM", err, sizeof err) ||
        fat_make(&img, U + parts[10].off, parts[10].size, 0x4000, bis3, fat_root(), "USER", err, sizeof err))
        die("%s", err);

    /* the SD card's emummc.ini */
    char ini[256];
    snprintf(ini, sizeof ini,
             "[emummc]\nenabled=1\nsector=0x%llx\npath=emuMMC/SYN1\nid=0x0000\nnintendo_path=emuMMC/SYN1/Nintendo\n",
             (unsigned long long)(E / 512));
    if (sd && fat_put(&img, fat_base, "emummc", "emummc.ini", ini, (uint32_t)strlen(ini), err, sizeof err))
        die("%s", err);

    if (img_write_simg(&img, out, err, sizeof err))
        die("%s", err);

    /* what was made */
    const uint8_t *h1 = bn.pk1 + (mariko ? 0x170 : 0);
    printf("emummc: %zu NCAs from %s", ncs, fw);
    if (sysver) {
        nca n;
        uint8_t v[3];
        romfs_pick p[] = {{"file", 0, 0}, {NULL, 0, 0}};
        if (!nca_open(&n, sysver->path, &k, err, sizeof err) && !romfs_walk(&n, 0, pick_fn, p, err, sizeof err) &&
            p[0].size >= 3 && !nca_read(&n, 0, p[0].off, v, 3))
            printf(" (system version %u.%u.%u)", v[0], v[1], v[2]);
        if (n.f)
            nca_close(&n);
    }
    printf("; %s package1 %.14s\n", mariko ? "Mariko" : "Erista", (const char *)h1 + 0x10);
    printf("emummc: %s: %s%llu MiB, the emuMMC at sector 0x%llx\n", out, sd ? "the SD card, " : "",
           (unsigned long long)(img.size / MiB), (unsigned long long)(E / 512));
    if (sd)
        printf("emummc: emummc/emummc.ini written on the SD card's FAT32\n");
    else
        printf("emummc: put it at a sector S of a card, then emummc/emummc.ini:\n%s", ini);
    if (bis0)
        printf("emummc: PRODINFO a synthetic calibration (CAL0, serial number XAW00000000000, region USA), PRODINFOF "
               "an empty FAT12\n");
    printf("emummc: not made: %sSAFE, BCPKG2-5/-6, the keyblobs\n", bis0 ? "" : "PRODINFO, PRODINFOF, ");
    return 0;
}
