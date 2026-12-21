/* amdgpu_wddm_test.c - compile and runtime smoke test for the Windows D3DKMT (amdgpu-wddm) shim.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Build on Windows (MSYS2 UCRT64 / MinGW):
 *   gcc -std=c11 -O2 -Wall -Wextra -Werror \
 *     -Itools/ctil/resolute/amdgpu -Itools/ctil/resolute/common -Itools/ctil/resolute/unix \
 *     tests/isa/rdna/amdgpu_wddm_test.c -o amdgpu_wddm_test.exe
 */
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "amdgpu.c"

uint8_t *kit_mem = NULL;
void kit_trap(const char *msg, const char *where)
{
    fprintf(stderr, "TRAP[%s]: %s\n", where, msg);
    abort();
}
void kit_host_write_string(const char *s) { fputs(s, stdout); }
const char *kit_setting(const char *name)
{
    (void)name;
    return NULL;
}

int main(void)
{
    int failures = 0;

    /* 1. Argument block round-trip */
    kit_host_amdgpu_arg_clear();
    kit_host_amdgpu_arg_set32(0, 0x12345678u);
    kit_host_amdgpu_arg_set64(8, 0x0123456789ABCDEFull);
    if (kit_host_amdgpu_arg_get32(0) != 0x12345678u ||
        kit_host_amdgpu_arg_get64(8) != 0x0123456789ABCDEFull) {
        fprintf(stderr, "FAIL: arg block round-trip\n");
        failures++;
    }

    /* 2. is_ref must be 0 */
    if (kit_host_amdgpu_is_ref() != 0u) {
        fprintf(stderr, "FAIL: is_ref != 0\n");
        failures++;
    }

#if defined(_WIN32)
    /* 3. Monotonic clock */
    uint64_t t0 = kit_host_amdgpu_now_ns();
    uint64_t t1 = kit_host_amdgpu_now_ns();
    if (t1 < t0 || t0 == 0u) {
        fprintf(stderr, "FAIL: now_ns non-monotonic (%llu -> %llu)\n",
                (unsigned long long)t0, (unsigned long long)t1);
        failures++;
    }

    /* 4. open_env unset -> -ENOENT */
    int32_t env_rc = kit_host_amdgpu_open_env();
    if (env_rc != -ENOENT || kit_host_amdgpu_errno() != ENOENT) {
        fprintf(stderr, "FAIL: open_env expected -ENOENT (%d), got %d (errno=%d)\n",
                -ENOENT, env_rc, kit_host_amdgpu_errno());
        failures++;
    }

    /* 5. open() on live Windows adapters: succeeds only when bc250kmd (BC25 magic) is active;
     * otherwise returns -ENOSYS or -ENODEV cleanly without crashing or fabricating caps. */
    int32_t fd = kit_host_amdgpu_open("/dev/dri/renderD", 128);
    if (fd >= 0) {
        printf("PASS: opened BC25 amdgpu-wddm adapter (fd=%d)\n", fd);
        kit_host_amdgpu_close(fd);
    } else if (fd == -ENOSYS || fd == -ENODEV) {
        printf("PASS: clean %d on host without bc250kmd (BC25)\n", fd);
    } else {
        fprintf(stderr, "FAIL: unexpected open rc=%d errno=%d\n", fd, kit_host_amdgpu_errno());
        failures++;
    }
#endif

    if (failures == 0)
        printf("OK: amdgpu_wddm_test passed\n");
    return failures ? 1 : 0;
}
