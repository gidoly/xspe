/* SPDX-License-Identifier: GPL-3.0-or-later */
/* fat32.c - FAT32 as Microsoft's FAT specification gives it ([FATGEN]): the boot sector's BPB (512-byte sectors,
   sectors per cluster, reserved sectors, two FATs, no root entries, media F8h, the 32-bit sizes, the root cluster
   2, the FSInfo sector 1 and the backup boot sector 6; the extended boot signature 29h, "FAT32   ", 55AAh), the
   FSInfo sector (41615252h, 61417272h, the free count and the next free cluster, AA550000h), the FAT's 28-bit
   entries (0FFFFFF8h and 0FFFFFFFh in the first two, 0FFFFFFFh for a chain's end), 32-byte directory entries (an
   8.3 name, the attributes: 10h a folder, 0Fh a long-name entry; the cluster's high half at 20, its low half at 26,
   the size at 28; the case bits of byte 12: 08h the name lower case, 10h the extension) and the long names (13
   UCS-2 characters an entry at 1, 14 and 28; the order at 0, 40h on the last; the short name's checksum at 13).
   A volume made here keeps its metadata in 16 KiB units, so that each 4000h-byte XTS sector of a Switch partition
   ([SWITCHBREW] "Flash Filesystem") holds one cluster of 16 KiB. */
#include "fat32.h"

#include <ctype.h>
#include <stdlib.h>
#include <string.h>

/* every entry made here: 2026-01-01 00:00 */
#define FAT_DATE (((2026 - 1980) << 9) | (1 << 5) | 1)

static void w16(uint8_t *p, uint32_t v) { p[0] = (uint8_t)v; p[1] = (uint8_t)(v >> 8); }
static void w32(uint8_t *p, uint32_t v) { w16(p, v & 0xFFFF); w16(p + 2, v >> 16); }
static uint32_t r16(const uint8_t *p) { return (uint32_t)p[0] | (uint32_t)p[1] << 8; }
static uint32_t r32(const uint8_t *p) { return r16(p) | r16(p + 2) << 16; }

fat_node *fat_root(void)
{
    fat_node *n = calloc(1, sizeof *n);
    n->dir = 1;
    n->name = strdup("");
    return n;
}

static fat_node *fat_child(fat_node *parent, const char *name, int dir)
{
    for (fat_node *k = parent->kids; k; k = k->next)
        if (!strcmp(k->name, name))
            return k;
    fat_node *n = calloc(1, sizeof *n);
    n->name = strdup(name);
    n->dir = dir;
    n->parent = parent;
    if (parent->last)
        parent->last->next = n;
    else
        parent->kids = n;
    parent->last = n;
    return n;
}

fat_node *fat_dir(fat_node *parent, const char *name) { return fat_child(parent, name, 1); }

fat_node *fat_file(fat_node *parent, const char *name, const char *src, uint64_t size)
{
    fat_node *n = fat_child(parent, name, 0);
    n->src = src;
    n->size = size;
    return n;
}

/* NAME as an upper-case 8.3 name in OUT, when it is one */
static int sfn_exact(const char *name, uint8_t out[11])
{
    memset(out, ' ', 11);
    const char *dot = strchr(name, '.');
    size_t bl = dot ? (size_t)(dot - name) : strlen(name), el = dot ? strlen(dot + 1) : 0;
    if (bl == 0 || bl > 8 || el > 3 || (dot && (el == 0 || strchr(dot + 1, '.'))))
        return 0;
    for (const char *p = name; *p; p++)
        if (p != dot && !(isupper((unsigned char)*p) || isdigit((unsigned char)*p) || *p == '_' || *p == '-'))
            return 0;
    memcpy(out, name, bl);
    if (dot)
        memcpy(out + 8, dot + 1, el);
    return 1;
}

/* a short name for a long one: the first characters, upper case, then ~N */
static void sfn_tail(const char *name, unsigned n, uint8_t out[11])
{
    memset(out, ' ', 11);
    char tail[12];
    int tl = snprintf(tail, sizeof tail, "~%u", n);
    const char *dot = strrchr(name, '.');
    size_t k = 0;
    for (const char *p = name; *p && p != dot && k < (size_t)(8 - tl); p++)
        if (isalnum((unsigned char)*p))
            out[k++] = (uint8_t)toupper((unsigned char)*p);
    memcpy(out + k, tail, (size_t)tl);
    if (dot)
        for (size_t e = 0; dot[1 + e] && e < 3; e++)
            out[8 + e] = (uint8_t)toupper((unsigned char)dot[1 + e]);
}

static uint8_t sfn_sum(const uint8_t s[11])
{
    uint8_t sum = 0;
    for (int i = 0; i < 11; i++)
        sum = (uint8_t)(((sum & 1) << 7) + (sum >> 1) + s[i]);
    return sum;
}

static unsigned lfn_count(const char *name)
{
    uint8_t s[11];
    return sfn_exact(name, s) ? 0 : (unsigned)((strlen(name) + 12) / 13);
}

static void put_entry(uint8_t *e, const uint8_t sfn[11], uint8_t attr, uint8_t ntres, uint32_t clus, uint32_t size)
{
    memset(e, 0, 32);
    memcpy(e, sfn, 11);
    e[11] = attr;
    e[12] = ntres;
    w16(e + 16, FAT_DATE);
    w16(e + 18, FAT_DATE);
    w16(e + 20, clus >> 16);
    w16(e + 24, FAT_DATE);
    w16(e + 26, clus & 0xFFFF);
    w32(e + 28, size);
}

/* the entries of NAME at E (its long-name entries, then its short one); the count */
static unsigned put_named(uint8_t *e, const char *name, unsigned *tailn, uint8_t attr, uint32_t clus, uint32_t size)
{
    uint8_t s[11];
    unsigned nl = lfn_count(name);
    if (!nl) {
        sfn_exact(name, s);
        put_entry(e, s, attr, 0, clus, size);
        return 1;
    }
    sfn_tail(name, ++*tailn, s);
    uint8_t sum = sfn_sum(s);
    size_t len = strlen(name);
    static const int pos[13] = {1, 3, 5, 7, 9, 14, 16, 18, 20, 22, 24, 28, 30};
    for (unsigned i = 0; i < nl; i++) {
        uint8_t *l = e + 32 * (nl - 1 - i); /* the last part first */
        memset(l, 0, 32);
        l[0] = (uint8_t)((i + 1) | (i + 1 == nl ? 0x40 : 0));
        l[11] = 0x0F;
        l[13] = sum;
        for (int c = 0; c < 13; c++) {
            size_t at = 13 * i + (size_t)c;
            uint32_t ch = at < len ? (uint8_t)name[at] : at == len ? 0 : 0xFFFF;
            w16(l + pos[c], ch);
        }
    }
    put_entry(e + 32 * nl, s, attr, 0, clus, size);
    return nl + 1;
}

typedef struct {
    uint32_t clus_bytes, next;
    uint32_t *fat;
    uint32_t nclus; /* the data clusters */
    uint32_t used;
} fat_vol;

/* the clusters of a 4 KiB block: each folder and file starts a block, so that its bytes are whole blocks of the
   image (the clusters up to the next block stay free) */
static uint32_t per_blk(const fat_vol *v) { return v->clus_bytes < 4096 ? 4096 / v->clus_bytes : 1; }

static uint64_t blk_bytes(const fat_vol *v, uint32_t n) { return ((uint64_t)n * v->clus_bytes + 4095) & ~4095ull; }

static int place(fat_vol *v, uint32_t n, uint32_t *first)
{
    if (!n) {
        *first = 0;
        return 0;
    }
    uint32_t m = per_blk(v), at = 2 + (v->next - 2 + m - 1) / m * m;
    if (at - 2 + n > v->nclus)
        return -1;
    *first = at;
    for (uint32_t i = 0; i < n; i++)
        v->fat[at + i] = i + 1 < n ? at + i + 1 : 0x0FFFFFFF;
    v->next = at + n;
    v->used += n;
    return 0;
}

static int place_dirs(fat_vol *v, fat_node *d)
{
    uint64_t cnt = d->parent ? 2 : 0;
    for (fat_node *k = d->kids; k; k = k->next) {
        for (const char *p = k->name; *p; p++)
            if ((unsigned char)*p >= 0x80)
                return -1;
        cnt += lfn_count(k->name) + 1;
    }
    d->nclus = (uint32_t)((cnt * 32 + v->clus_bytes - 1) / v->clus_bytes);
    if (!d->nclus)
        d->nclus = 1;
    if (place(v, d->nclus, &d->clus))
        return -1;
    for (fat_node *k = d->kids; k; k = k->next)
        if (k->dir && place_dirs(v, k))
            return -1;
    return 0;
}

static int place_files(fat_vol *v, fat_node *d)
{
    for (fat_node *k = d->kids; k; k = k->next) {
        if (k->dir) {
            if (place_files(v, k))
                return -1;
        } else {
            if (k->size > 0xFFFFFFFFull)
                return -1;
            k->nclus = (uint32_t)((k->size + v->clus_bytes - 1) / v->clus_bytes);
            if (place(v, k->nclus, &k->clus))
                return -1;
        }
    }
    return 0;
}

static void fill_dirs(fat_vol *v, fat_node *d)
{
    d->buf = calloc(1, blk_bytes(v, d->nclus));
    uint8_t *e = d->buf;
    unsigned tailn = 0;
    if (d->parent) {
        static const uint8_t dot[11] = {'.', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' '};
        static const uint8_t dotdot[11] = {'.', '.', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' '};
        put_entry(e, dot, 0x10, 0, d->clus, 0);
        put_entry(e + 32, dotdot, 0x10, 0, d->parent->parent ? d->parent->clus : 0, 0);
        e += 64;
    }
    for (fat_node *k = d->kids; k; k = k->next)
        e += 32 * put_named(e, k->name, &tailn, k->dir ? 0x10 : 0x20, k->clus, k->dir ? 0 : (uint32_t)k->size);
    for (fat_node *k = d->kids; k; k = k->next)
        if (k->dir)
            fill_dirs(v, k);
}

static void emit(image *img, fat_vol *v, uint64_t data, fat_node *d, const uint8_t *key, uint64_t base)
{
    uint64_t at = data + (uint64_t)(d->clus - 2) * v->clus_bytes;
    img_mem(img, at, d->buf, blk_bytes(v, d->nclus), key, base);
    for (fat_node *k = d->kids; k; k = k->next) {
        if (k->dir)
            emit(img, v, data, k, key, base);
        else if (k->nclus)
            img_file(img, data + (uint64_t)(k->clus - 2) * v->clus_bytes, k->src, 0, k->size,
                     blk_bytes(v, k->nclus), key, base);
    }
}

int fat_make(image *img, uint64_t base, uint64_t size, uint32_t clus, const uint8_t *key, fat_node *root,
             const char *label, char *err, size_t errn)
{
    const uint32_t rsvd = 32, unit = 32; /* sectors: 16 KiB */
    uint64_t ts = size / 512;
    uint32_t spc = clus / 512;
    if (size % 0x4000 || (key && clus % 0x4000) || clus % 512 || !spc || spc > 128 || ts > 0xFFFFFFFFull) {
        snprintf(err, errn, "a volume of %llx bytes with clusters of %u bytes is not made here",
                 (unsigned long long)size, clus);
        return -1;
    }
    uint64_t fatsz = (((ts - rsvd) / spc + 2) * 4 + 511) / 512;
    fatsz = (fatsz + unit - 1) / unit * unit;
    uint64_t data_sec = rsvd + 2 * fatsz;
    fat_vol v = {clus, 2, NULL, (uint32_t)((ts - data_sec) / spc), 0};
    if (v.nclus < 65525) {
        snprintf(err, errn, "%llx bytes hold too few clusters for FAT32", (unsigned long long)size);
        return -1;
    }
    v.fat = calloc(fatsz * 512 / 4, 4);
    v.fat[0] = 0x0FFFFFF8;
    v.fat[1] = 0x0FFFFFFF;
    if (place_dirs(&v, root) || place_files(&v, root)) {
        snprintf(err, errn, "the files do not fit the volume (or a name is not ASCII, or a file is 4 GiB or more)");
        return -1;
    }
    fill_dirs(&v, root);

    uint8_t *r = calloc(rsvd, 512);
    uint8_t *b = r;
    b[0] = 0xEB;
    b[1] = 0x58;
    b[2] = 0x90;
    memcpy(b + 3, "MSWIN4.1", 8);
    w16(b + 11, 512);
    b[13] = (uint8_t)spc;
    w16(b + 14, rsvd);
    b[16] = 2;
    b[21] = 0xF8;
    w16(b + 24, 63);
    w16(b + 26, 255);
    w32(b + 32, (uint32_t)ts);
    w32(b + 36, (uint32_t)fatsz);
    w32(b + 44, root->clus);
    w16(b + 48, 1);
    w16(b + 50, 6);
    b[64] = 0x80;
    b[66] = 0x29;
    w32(b + 67, crc32(label, strlen(label))); /* the serial: made from the label, so a run is repeatable */
    memset(b + 71, ' ', 11);
    memcpy(b + 71, label, strlen(label) < 11 ? strlen(label) : 11);
    memcpy(b + 82, "FAT32   ", 8);
    b[510] = 0x55;
    b[511] = 0xAA;
    uint8_t *fi = r + 512;
    w32(fi, 0x41615252);
    w32(fi + 484, 0x61417272);
    w32(fi + 488, v.nclus - v.used);
    w32(fi + 492, v.next);
    w32(fi + 508, 0xAA550000);
    r[2 * 512 + 510] = 0x55; /* sector 2 ends as a boot sector does, as formatters write it and fsck_msdosfs reads it */
    r[2 * 512 + 511] = 0xAA;
    memcpy(r + 6 * 512, r, 3 * 512); /* the backup boot sector, its FSInfo and the sector after it */

    img_mem(img, base, r, rsvd * 512, key, base);
    for (int i = 0; i < 2; i++) {
        uint8_t *f = malloc(fatsz * 512);
        for (uint64_t c = 0; c < fatsz * 128; c++)
            w32(f + 4 * c, v.fat[c]);
        img_mem(img, base + (rsvd + i * fatsz) * 512, f, fatsz * 512, key, base);
    }
    free(v.fat);
    emit(img, &v, base + data_sec * 512, root, key, base);
    return 0;
}

/* fat_put: one existing volume, read through the image's patches */
typedef struct {
    image *img;
    uint64_t base, fat, data;
    uint32_t spc, nfats, fatsz, nclus, root;
} fat_ex;

static uint32_t ex_get(fat_ex *x, uint32_t c)
{
    uint8_t b[4];
    if (img_read_base(x->img, x->fat + 4ull * c, b, 4))
        return 0x0FFFFFFF;
    return r32(b) & 0x0FFFFFFF;
}

static int ex_set(fat_ex *x, uint32_t c, uint32_t v)
{
    for (uint32_t i = 0; i < x->nfats; i++) {
        uint64_t at = x->fat + (uint64_t)i * x->fatsz * 512 + 4ull * c;
        uint8_t *s = img_patch(x->img, at & ~511ull);
        if (!s)
            return -1;
        uint32_t old = r32(s + (at & 511));
        w32(s + (at & 511), (old & 0xF0000000) | v);
    }
    return 0;
}

static uint64_t ex_clus(fat_ex *x, uint32_t c) { return x->data + (uint64_t)(c - 2) * x->spc * 512; }

static int ex_alloc(fat_ex *x, uint32_t *out)
{
    for (uint32_t c = 2; c < x->nclus + 2; c++)
        if (ex_get(x, c) == 0) {
            if (ex_set(x, c, 0x0FFFFFFF))
                return -1;
            for (uint32_t s = 0; s < x->spc; s++) {
                uint8_t *p = img_patch(x->img, ex_clus(x, c) + 512ull * s);
                if (!p)
                    return -1;
                memset(p, 0, 512);
            }
            *out = c;
            return 0;
        }
    return -1;
}

/* the entry of the short name S in the folder at cluster DIR: its place, or 0; FREE gets a free slot's, or 0 */
static uint64_t ex_find(fat_ex *x, uint32_t dir, const uint8_t s[11], uint64_t *free_slot)
{
    *free_slot = 0;
    for (uint32_t c = dir, n = 0; c >= 2 && c < 0x0FFFFFF8 && n < x->nclus; c = ex_get(x, c), n++)
        for (uint32_t i = 0; i < x->spc * 16; i++) {
            uint64_t at = ex_clus(x, c) + 32ull * i;
            uint8_t e[32];
            if (img_read_base(x->img, at, e, 32))
                return 0;
            if (e[0] == 0 || e[0] == 0xE5) {
                if (!*free_slot)
                    *free_slot = at;
                if (e[0] == 0)
                    return 0;
                continue;
            }
            if (e[11] != 0x0F && !memcmp(e, s, 11))
                return at;
        }
    return 0;
}

static uint8_t *ex_entry(fat_ex *x, uint64_t at)
{
    uint8_t *s = img_patch(x->img, at & ~511ull);
    return s ? s + (at & 511) : NULL;
}

/* a free slot in the folder at DIR, the folder grown by a cluster when it has none */
static int ex_slot(fat_ex *x, uint32_t dir, uint64_t free_slot, uint64_t *out)
{
    if (free_slot) {
        *out = free_slot;
        return 0;
    }
    uint32_t last = dir, c;
    for (uint32_t n = 0; ex_get(x, last) < 0x0FFFFFF8 && n < x->nclus; n++)
        last = ex_get(x, last);
    if (ex_alloc(x, &c) || ex_set(x, last, c))
        return -1;
    *out = ex_clus(x, c);
    return 0;
}

static void name83(const char *name, uint8_t s[11], uint8_t *ntres)
{
    memset(s, ' ', 11);
    *ntres = 0;
    const char *dot = strchr(name, '.');
    for (size_t i = 0; name[i] && name + i != dot && i < 8; i++) {
        if (islower((unsigned char)name[i]))
            *ntres |= 0x08;
        s[i] = (uint8_t)toupper((unsigned char)name[i]);
    }
    for (size_t i = 0; dot && dot[1 + i] && i < 3; i++) {
        if (islower((unsigned char)dot[1 + i]))
            *ntres |= 0x10;
        s[8 + i] = (uint8_t)toupper((unsigned char)dot[1 + i]);
    }
}

int fat_put(image *img, uint64_t base, const char *dir, const char *name, const void *data, uint32_t n, char *err,
            size_t errn)
{
    uint8_t b[512];
    if (img_read_base(img, base, b, 512) || b[510] != 0x55 || b[511] != 0xAA || r16(b + 11) != 512 ||
        r16(b + 17) != 0 || r16(b + 22) != 0 || !b[13] || !b[16]) {
        snprintf(err, errn, "the SD card's first partition is not FAT32 with 512-byte sectors");
        return -1;
    }
    fat_ex x = {img, base, 0, 0, b[13], b[16], r32(b + 36), 0, r32(b + 44)};
    uint32_t rsvd = r16(b + 14);
    x.fat = base + rsvd * 512ull;
    x.data = x.fat + (uint64_t)x.nfats * x.fatsz * 512;
    x.nclus = (uint32_t)((r32(b + 32) - rsvd - (uint64_t)x.nfats * x.fatsz) / x.spc);
    if (n > x.spc * 512u) {
        snprintf(err, errn, "%s is larger than a cluster", name);
        return -1;
    }
    uint8_t s[11], nt;
    uint64_t slot, at;
    name83(dir, s, &nt);
    uint32_t dc;
    at = ex_find(&x, x.root, s, &slot);
    if (at) {
        uint8_t e[32];
        img_read_base(img, at, e, 32);
        if (!(e[11] & 0x10)) {
            snprintf(err, errn, "%s on the SD card is a file, not a folder", dir);
            return -1;
        }
        dc = r16(e + 20) << 16 | r16(e + 26);
    } else {
        uint64_t es;
        if (ex_alloc(&x, &dc) || ex_slot(&x, x.root, slot, &es))
            goto full;
        uint8_t *ce = ex_entry(&x, ex_clus(&x, dc));
        uint8_t *de = ex_entry(&x, es);
        if (!ce || !de)
            goto full;
        static const uint8_t dot[11] = {'.', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' '};
        static const uint8_t dotdot[11] = {'.', '.', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' ', ' '};
        put_entry(ce, dot, 0x10, 0, dc, 0);
        put_entry(ce + 32, dotdot, 0x10, 0, 0, 0);
        put_entry(de, s, 0x10, nt, dc, 0);
    }
    name83(name, s, &nt);
    uint32_t fc;
    at = ex_find(&x, dc, s, &slot);
    if (at) {
        uint8_t e[32];
        img_read_base(img, at, e, 32);
        fc = r16(e + 20) << 16 | r16(e + 26);
        if (fc < 2) {
            if (ex_alloc(&x, &fc))
                goto full;
        } else {
            for (uint32_t c = ex_get(&x, fc), k = 0; c >= 2 && c < 0x0FFFFFF8 && k < x.nclus; k++) {
                uint32_t nx = ex_get(&x, c);
                ex_set(&x, c, 0);
                c = nx;
            }
            ex_set(&x, fc, 0x0FFFFFFF);
        }
    } else {
        if (ex_alloc(&x, &fc) || ex_slot(&x, dc, slot, &at))
            goto full;
    }
    uint8_t *fe = ex_entry(&x, at);
    if (!fe)
        goto full;
    put_entry(fe, s, 0x20, nt, fc, n);
    for (uint32_t i = 0; i < x.spc; i++) {
        uint8_t *p = img_patch(img, ex_clus(&x, fc) + 512ull * i);
        if (!p)
            goto full;
        memset(p, 0, 512);
        if (512u * i < n)
            memcpy(p, (const uint8_t *)data + 512u * i, n - 512u * i < 512 ? n - 512u * i : 512);
    }
    /* the FSInfo's counts: unknown now */
    uint8_t *fi = img_patch(img, base + 512ull * r16(b + 48));
    if (fi && r32(fi) == 0x41615252) {
        w32(fi + 488, 0xFFFFFFFF);
        w32(fi + 492, 0xFFFFFFFF);
    }
    return 0;
full:
    snprintf(err, errn, "the SD card's FAT32 has no free cluster");
    return -1;
}
