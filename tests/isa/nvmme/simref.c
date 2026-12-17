/* SPDX-License-Identifier: GPL-3.0-or-later */
/* mme2_sim: our macros through Mesa's own simulator of the Turing macro unit ([MESAMME] mme_tu104_sim.c, MIT),
   which Mesa's hardware tests check against a Turing GPU. It reads mme2_sem's golden output up to "kit:": each
   case's "code" words and "params". Mesa's mme_tu104_decode takes the words apart, and mme_tu104_sim_core runs them
   on the AMPERE_B class (0xC797) with these state hooks, the same as sem.lisp's:

     a parameter       the case's next one (Mesa asserts that there is one)
     a register read   0x10000 + the method
     a method          printed "send MMMM VVVVVVVV" (the method's number, not its byte address)
     the barrier       printed "barrier"
     the data RAM      0xC00 words, then each word that is not 0 printed "dram IIII VVVVVVVV"

   It prints the cases in the golden file's form; simref.cmake compares the two. A case that breaks a rule of Mesa's
   simulator (an assert) stops it: sem.lisp's cases before "kit:" keep to them.
   Usage: simref mme2_sem.out */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "mme_tu104.h"
#include "mme_tu104_sim.h"

#define MAX_WORDS 1024
#define MAX_PARAMS 64
#define DRAM_WORDS 0xC00

static uint32_t params[MAX_PARAMS];
static unsigned nparams, next_param;
static uint32_t dram[DRAM_WORDS];

static uint32_t load(void* h) {
    (void)h;
    if (next_param >= nparams) {
        fprintf(stderr, "simref: a parameter past the case's last\n");
        exit(1);
    }
    return params[next_param++];
}

static uint32_t state(void* h, uint16_t addr) {
    (void)h;
    return 0x10000u + addr / 4u;
}

static void mthd(void* h, uint16_t addr, uint32_t data) {
    (void)h;
    printf("send %04X %08X\n", (unsigned)(addr / 4u), (unsigned)data);
}

static void barrier(void* h) {
    (void)h;
    printf("barrier\n");
}

static uint32_t* map_dram(void* h, uint32_t idx) {
    (void)h;
    if (idx >= DRAM_WORDS) {
        fprintf(stderr, "simref: a data RAM index past its end\n");
        exit(1);
    }
    return &dram[idx];
}

static const struct mme_sim_state_ops ops = {
    .load = load, .state = state, .mthd = mthd, .barrier = barrier, .map_dram = map_dram};

static unsigned hex_list(const char* s, uint32_t* out, unsigned max) {
    unsigned n = 0;
    char* e;
    for (;;) {
        unsigned long v;
        while (*s == ' ') s++;
        if (!*s || *s == '\n') return n;
        v = strtoul(s, &e, 16);
        if (e == s || n == max) {
            fprintf(stderr, "simref: a bad list: %s", s);
            exit(1);
        }
        out[n++] = (uint32_t)v;
        s = e;
    }
}

int main(int argc, char** argv) {
    static char line[16384];
    static uint32_t words[MAX_WORDS];
    static struct mme_tu104_inst insts[MAX_WORDS / 3];
    unsigned nwords = 0;
    FILE* f;
    if (argc != 2) {
        fprintf(stderr, "usage: simref mme2_sem.out\n");
        return 2;
    }
    f = fopen(argv[1], "r");
    if (!f) {
        fprintf(stderr, "simref: cannot read %s\n", argv[1]);
        return 1;
    }
    while (fgets(line, sizeof line, f)) {
        if (!strcmp(line, "kit:\n")) break;
        if (!strncmp(line, "case ", 5)) {
            fputs(line, stdout);
        } else if (!strncmp(line, "code", 4)) {
            nwords = hex_list(line + 4, words, MAX_WORDS);
            if (nwords % 3) {
                fprintf(stderr, "simref: %u words, not whole instructions\n", nwords);
                return 1;
            }
            fputs(line, stdout);
        } else if (!strncmp(line, "params", 6)) {
            nparams = hex_list(line + 6, params, MAX_PARAMS);
            next_param = 0;
            fputs(line, stdout);
            memset(dram, 0, sizeof dram);
            mme_tu104_decode(insts, words, nwords / 3);
            mme_tu104_sim_core(nwords / 3, insts, &ops, NULL, 0xC797);
            for (unsigned i = 0; i < DRAM_WORDS; i++)
                if (dram[i]) printf("dram %04X %08X\n", i, (unsigned)dram[i]);
        }
    }
    fclose(f);
    return 0;
}
