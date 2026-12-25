# SPDX-License-Identifier: GPL-3.0-or-later
# The Amberlith releases the amberlith_* tests boot (tests/amberlith/tests.cmake). The disc tests:
# scarletnx/amberlith's v1.30.0, at commit cd3fc0f, which carries each image with its .sha256, its files
# named by the version alone. Each test holds the image it is given to these, a file's name then its
# sha256; the PS1's release file is a zip of its CUE and its BIN, which the test takes unpacked.
set(XSPE_AMBERLITH_RELEASE "https://github.com/scarletnx/amberlith/releases/tag/v1.30.0")
# amberlith-ps1-disc-1.30.0.zip, 54a7230706b189bee18af267116980b2d9fa812c1a3683ecfab8c6ad159396d5
set(XSPE_AMBERLITH_PS1 "amberlith.cue=2addde44bee6857e768af3817500b27a5d247359c8a86cb1a15c68541833fd33"
    "amberlith.bin=0ad5b5ac41f4120b5b45309fc12c403bac2b34413375e20966ab17fdefef9b72")
set(XSPE_AMBERLITH_PS2 "amberlith-ps2-1.30.0.iso=f45aff8f106e28f9350464fe6bb7fd1227478e11096cb6153d6005ee4008e76c")
set(XSPE_AMBERLITH_PS3 "amberlith-ps3-1.30.0.iso=c56d8f3457d951fbea9e0246f9b18d6d689024aa8640ec060dea2253f58441ef")
# The Vita's VPK: the same release v1.30.0, which carries it with its .sha256.
set(XSPE_AMBERLITH_VITA_RELEASE "https://github.com/scarletnx/amberlith/releases/tag/v1.30.0")
set(XSPE_AMBERLITH_VPK "amberlith-1.30.0.vpk=7c65152aed9736071ae3ca98e32deec5323c70de22dce999738af40cf87c9440")
# Where amberlith_ps3_disc cuts the PS3's run: its 722nd case, "wimsy: level 2 as asked passes near and far,
# ...", one of the judge's Wimsy references, ends after 50 and before 55 billion instructions, and the 723rd
# is still running at 100 billion: at 60 billion, about two minutes of CPU, the run has reported the first 722.
set(XSPE_AMBERLITH_PS3_INSNS 60000000000)
# Where amberlith_vita_vpk cuts the Vita's run: at 15 billion instructions it has reported its first 716
# cases, the last "wimsy: sprites cover one another in order, ..."; the judge's Wimsy references after it take
# longer: 719 cases are reported at 20 billion, 721 at 30, 722 at 60. 15 billion is about a minute of CPU
# recompiled, under three interpreted.
set(XSPE_AMBERLITH_VITA_INSNS 15000000000)
# The 3DS's build amberlith_ctr_3dsx runs: the same release v1.30.0, which carries the 3DSX with its .sha256
# (the 3DS's kernel suite, ctr-svc, is in every release since v1.11.0).
set(XSPE_AMBERLITH_CTR_RELEASE "https://github.com/scarletnx/amberlith/releases/tag/v1.30.0")
set(XSPE_AMBERLITH_3DSX "amberlith-1.30.0.3dsx=4d3c2993795ac7bffb04b0e11070ca23e1f37e8c49e988d308026e25373c018c")
# Where amberlith_ctr_3dsx cuts the 3DS's run: at 20 billion instructions it has reported its first 715 cases,
# the last "wimsy: level 2's world, view and textures are where and what worked out by hand", every 3DS family
# still after the judge's Wimsy references; about two minutes of CPU recompiled, four interpreted.
set(XSPE_AMBERLITH_CTR_INSNS 20000000000)
# The families the 3DS's test names in the mode file: all the 3DS frontend has
set(XSPE_AMBERLITH_CTR_MODE "quick libc clocks kernel")
# The Switch's builds the amberlith_nx_nro and amberlith_ounce_exefs tests run: the same release v1.30.0, which
# carries each file with its .sha256. The Switch 2's release file is a zip of its ExeFS folder, exefs/main
# and exefs/main.npdm, which the test takes unpacked.
set(XSPE_AMBERLITH_SWITCH_RELEASE "https://github.com/scarletnx/amberlith/releases/tag/v1.30.0")
set(XSPE_AMBERLITH_NRO "amberlith-1.30.0.nro=fd0b6de64dc200913ec35a3fdc99e8e685f7a16d4e60ae6f9fc7a61eeaf3472a")
# amberlith-ounce-1.30.0.zip, 044f68be227df18ce0c07154469c363791541455443e32fd3e199607431accc4
set(XSPE_AMBERLITH_OUNCE "exefs/main=898161ce144eb2a00637c091d3efb6943dc63bd3aa077e487d93701a77bcc49c"
    "exefs/main.npdm=9f62f6ac44877e03984f59f5c107da1666bcccf10cc5da176cefdcb6263c5593")
# The families the Switch's tests name in the mode file: those that need neither NVN nor the hooks mode,
# the processor (cpu), the kernel (its sched and svc suites), the services (service) and the display's
# binder (display: vi, nvdrv's buffers and nvflinger). Amberlith 1.30.0 has no suite of nvdrv's own.
set(XSPE_AMBERLITH_SWITCH_MODE "quick cpu kernel service display")
# Where amberlith_nx_nro and amberlith_ounce_exefs cut the Switch's runs: at 20 billion instructions each
# build has reported its first 722 cases, the last "wimsy: level 2's world, view and textures are where and
# what worked out by hand", every family of the mode file still after the judge's Wimsy references; about
# two minutes of CPU in each of the four builds. The whole run (nx hle) reports 861 cases before the families
# and reaches them after about 410 billion instructions, close to an hour of CPU.
set(XSPE_AMBERLITH_SWITCH_INSNS 20000000000)
# Scoped per-bottleneck Switch perf suites (tests/amberlith/tests.cmake): each runs a single Amberlith
# family with 'quick notime' and a 10x tighter instruction cap (2B default, overrideable via cache) so
# individual CPU, kernel, audio, display, or GPU-presenter bottlenecks can be baselined in seconds across
# any host GPU backend (XSPE_GPU=vk, dx12, mtl, sw).
set(XSPE_AMBERLITH_SWITCH_PERF_INSNS 2000000000 CACHE STRING
    "Instruction budget for scoped amberlith_*_perf_* bottleneck suites")
set(XSPE_AMBERLITH_PERF_CPU_MODE "quick notime cpu")
set(XSPE_AMBERLITH_PERF_KERNEL_MODE "quick notime kernel")
set(XSPE_AMBERLITH_PERF_AUDIO_MODE "quick notime audio")
set(XSPE_AMBERLITH_PERF_DISPLAY_MODE "quick notime display")
set(XSPE_AMBERLITH_PERF_GRAPHICS_MODE "quick notime graphics")
# The DS's card image and the GBA's ROM: the same release v1.30.0, which carries both with their .sha256.
set(XSPE_AMBERLITH_NDS "amberlith-1.30.0.nds=91d5b323af32726d6e5c467de7df40a71d2e156f65c2b336814ccc756fd83a67")
set(XSPE_AMBERLITH_GBA "amberlith-1.30.0.gba=90fe6853c697b356a7fe0aa93e65b3aa260d71c47aebd47b7a4e206f7f2e4e2b")
