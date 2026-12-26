/* connone.h - what a run on a console's host has none of: each answers as a run without it, or refuses by name.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, after conhost.h, by the system's own file, which gives CON_REFUSE(what).
 */
#ifndef CTIL_CONNONE_H
#define CTIL_CONNONE_H

/* an N64's RDP lists are not recorded here (--rdp-record): said once, when asked for */
uint32_t CTIL_N(host_n64_rdp_recorded)(uint32_t frame)
{
	static uint8_t said;
	const char *path = said ? NULL : CTIL_N(setting)("N64_RDP_RECORD");
	(void)frame;
	said = 1;
	if (path && *path)
		text_puts(CTIL_NAME ": --rdp-record: " CON_SYSTEM " records none\n");
	return 0;
}
void CTIL_N(host_n64_rdp_record)(uint32_t kind, uint32_t a, uint32_t b) { (void)kind, (void)a, (void)b; }

/* nor the words that a PS1's program gives its GPU (--gpu-record) */
void CTIL_N(host_ps1_gpu_record)(uint32_t port, uint32_t w)
{
	static uint8_t said;
	const char *path = said ? NULL : CTIL_N(setting)("PS1_GPU_RECORD");
	(void)port, (void)w;
	said = 1;
	if (path && *path)
		text_puts(CTIL_NAME ": --gpu-record: " CON_SYSTEM " records none\n");
}

/* no library routine has machine code of its own here (a system's host functions in Lisp may), so none has to be made again */
#ifndef CTIL_HOST_BODY_HOST_CODE_EPOCH_KERN
uint32_t CTIL_N(host_code_epoch_kern)(void) { return 0; }
#endif

/* there is no auxiliary vector, so no feature of the host is known, and the core's kernels of the host's crypto
 * instructions (src/core/crypto) are not made: the portable code runs. A kernel that is asked for all the same is
 * refused: the region is full, and nothing ran */
uint32_t CTIL_N(host_auxv_ok)(void) { return 0; }
uint64_t CTIL_N(host_auxv_hwcap)(uint32_t which) { (void)which; return 0; }
uint64_t CTIL_N(host_a64_features)(void) { return 0; }
uint32_t CTIL_N(host_code_commit_kern)(const uint8_t *buf, uint32_t len) { (void)buf, (void)len; return 0xFFFFFFFFu; }
uint32_t CTIL_N(host_code_run_mem)(uint32_t entry, uint32_t ea, uint32_t blocks, const uint8_t *rk, uint8_t *iv)
{
	(void)entry, (void)ea, (void)blocks, (void)rk, (void)iv;
	return 0;
}
uint32_t CTIL_N(host_code_run_wmem)(uint32_t entry, uint64_t ea, uint32_t blocks, const uint8_t *rk, uint8_t *iv)
{
	(void)entry, (void)ea, (void)blocks, (void)rk, (void)iv;
	return 0;
}

/* a fresh, empty directory for a setting: a console has no temporary directory that is emptied, so the run asks for
 * --fs-root */
int32_t CTIL_N(host_setting_fresh_dir)(const char *name)
{
	(void)name;
	CON_REFUSE("a fresh directory for one run (host_setting_fresh_dir)");
	return -1;
}

/* each console runs one program of the user's at a time: the root is always this run's */
#ifndef CTIL_HOST_BODY_HOST_FS_ROOT_HOLD
int32_t CTIL_N(host_fs_root_hold)(uint32_t alone)
{
	(void)alone;
	return 0;
}
#endif

/* ---- what a run on this host has none of ---- */

/* the control mode (a front end's hand on the run) */
#ifndef CTIL_HOST_BODY_HOST_CONTROL_READ
uint32_t CTIL_N(host_control_read)(uint64_t frame) { (void)frame; return 0; }
#endif
#ifndef CTIL_HOST_BODY_HOST_CONTROL_ARG
uint64_t CTIL_N(host_control_arg)(void) { return 0; }
#endif
#ifndef CTIL_HOST_BODY_HOST_CONTROL_WAIT
uint32_t CTIL_N(host_control_wait)(uint64_t frame, uint32_t usec) { (void)frame; (void)usec; return 1; }
#endif
#ifndef CTIL_HOST_BODY_HOST_HAND_CLOSE
uint8_t CTIL_N(host_hand_close)(void) { return 0; }
#endif

#ifdef CTIL_AUDIO_NONE
static void con_audio_out_refuse(void)
{
	static int said;
	const char *path = CTIL_N(setting)("AUDIO_OUT");
	if (!said && path && *path) {
		said = 1;
		text_puts("audio: --audio-out is not on the " CON_SYSTEM " host: no file is written\n");
	}
}
/* a build with no audio host drops the sound that a machine gives in blocks (a system's audio file plays it)
 * and opens no audio state ring; aout-start queries host_audio_info first and stops on 0, so
 * refuse --audio-out once from info, open, and block alike (#4196) */
uint32_t CTIL_N(host_audio_info)(uint32_t what) { (void)what; con_audio_out_refuse(); return 0; }
uint32_t CTIL_N(host_audio_open)(uint32_t ea, uint32_t rate)
{
	(void)ea, (void)rate;
	con_audio_out_refuse();
	return 0;
}
uint64_t CTIL_N(host_audio_commit)(uint32_t ea, uint32_t frames, uint64_t end) { (void)ea, (void)frames; return end; }
uint64_t CTIL_N(host_audio_played)(void) { return 0; }
uint64_t CTIL_N(host_audio_wait)(uint64_t frames) { return frames; }
void CTIL_N(host_audio_block)(uint32_t port, uint32_t ea, uint32_t channels, uint32_t level)
{
	(void)port, (void)ea, (void)channels, (void)level;
	con_audio_out_refuse();
}
void CTIL_N(host_audio_period)(uint64_t counter) { (void)counter; }
#endif

/* the host network (src/lib/nethost.lisp): no sockets are opened yet, so none is left to close */
#ifndef CTIL_HOST_BODY_HOST_NET_RESET
void CTIL_N(host_net_reset)(void) {}
#endif

#ifndef CTIL_HOST_BODY_HOST_STATE_GIVEN
uint8_t CTIL_N(host_state_given)(void) { return 0; }
#endif
int32_t CTIL_N(host_state_save)(void)
{
	CON_REFUSE("save states");
	return -1;
}
/* 1: no state was given, as unix.c answers then */
#ifndef CTIL_HOST_BODY_HOST_STATE_LOAD
int32_t CTIL_N(host_state_load)(void) { return 1; }
#endif

#endif
