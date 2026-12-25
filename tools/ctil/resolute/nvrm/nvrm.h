/* nvrm.h - the nvrm resolute's functions (nvrm.c): src/hostisa/nvrm/linux.lisp's defhosts.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The system calls Linux's NVIDIA kernel module (/dev/nvidiactl, /dev/nvidiaN) takes, with no
 * libcuda, no libnvidia-ml and no Vulkan loader: open, close, ioctl, mmap, over a static 16 KiB
 * aligned block of bytes this file owns (the argument block). What the ioctls are and what their
 * structs hold is the description's (src/hostisa/nvrm/linux.lisp). Off Linux every open and ioctl
 * answers -ENOSYS.
 */
#ifndef CTIL_NVRM_H
#define CTIL_NVRM_H

#include <stdint.h>

#include "ctilrt.h"

/* open PATH (followed by N in decimal when N >= 0) read-write, close-on-exec: an fd, or -errno */
int32_t CTIL_N(host_nvrm_open)(const char *path, int32_t n);
void CTIL_N(host_nvrm_close)(int32_t fd);
/* ioctl(FD, REQUEST, the argument block): 0, or -errno (EINTR and EAGAIN retried) */
int32_t CTIL_N(host_nvrm_ioctl)(int32_t fd, uint64_t request);
/* the argument block (16 KiB): cleared, written, read little-endian at a byte offset */
void CTIL_N(host_nvrm_arg_clear)(void);
void CTIL_N(host_nvrm_arg_set8)(uint32_t off, uint8_t v);
void CTIL_N(host_nvrm_arg_set16)(uint32_t off, uint16_t v);
void CTIL_N(host_nvrm_arg_set32)(uint32_t off, uint32_t v);
void CTIL_N(host_nvrm_arg_set64)(uint32_t off, uint64_t v);
uint8_t CTIL_N(host_nvrm_arg_get8)(uint32_t off);
uint16_t CTIL_N(host_nvrm_arg_get16)(uint32_t off);
uint32_t CTIL_N(host_nvrm_arg_get32)(uint32_t off);
uint64_t CTIL_N(host_nvrm_arg_get64)(uint32_t off);
/* the block's address plus OFF: a pointer an argument struct holds */
uint64_t CTIL_N(host_nvrm_arg_addr)(uint32_t off);
/* 1 when the block holds TEXT and a 0 at OFF */
uint32_t CTIL_N(host_nvrm_arg_is)(uint32_t off, const char *text);
/* up to MAX_BYTES of the NUL-terminated string at OFF printed as text */
void CTIL_N(host_nvrm_say_arg)(uint32_t off, uint32_t max_bytes);
/* mmap(FD, OFFSET, SIZE), read-write, shared: a map number from 1, 0 when it fails (see _errno) */
uint32_t CTIL_N(host_nvrm_map)(int32_t fd, uint64_t offset, uint64_t size);
void CTIL_N(host_nvrm_unmap)(uint32_t map);
void CTIL_N(host_nvrm_map_write32)(uint32_t map, uint64_t off, uint32_t v);
void CTIL_N(host_nvrm_map_write64)(uint32_t map, uint64_t off, uint64_t v);
uint32_t CTIL_N(host_nvrm_map_read32)(uint32_t map, uint64_t off);
uint64_t CTIL_N(host_nvrm_map_read64)(uint32_t map, uint64_t off);
/* bulk copy between the argument block and a mapped buffer, or zero a range of a mapped buffer */
void CTIL_N(host_nvrm_map_write_arg)(uint32_t map, uint64_t dst_off, uint32_t arg_off, uint32_t bytes);
void CTIL_N(host_nvrm_map_read_arg)(uint32_t map, uint64_t src_off, uint32_t arg_off, uint32_t bytes);
void CTIL_N(host_nvrm_map_zero)(uint32_t map, uint64_t dst_off, uint32_t bytes);
void CTIL_N(host_nvrm_map_from_guest)(uint32_t map, uint64_t dst_off, uint32_t ea, uint32_t bytes);
void CTIL_N(host_nvrm_map_to_guest)(uint32_t map, uint64_t src_off, uint32_t ea, uint32_t bytes);
/* full memory fence (flushes write-combining stores and orders writes before a doorbell write) */
void CTIL_N(host_nvrm_fence)(void);
/* the last failure's errno, and an errno's text printed (strerror) */
int32_t CTIL_N(host_nvrm_errno)(void);
void CTIL_N(host_nvrm_say_errno)(int32_t e);
/* CLOCK_MONOTONIC in nanoseconds */
uint64_t CTIL_N(host_nvrm_now_ns)(void);

#endif
