# SPDX-License-Identifier: GPL-3.0-or-later
# Host options (XSPE_WINDOW_HOST, XSPE_INPUT_HOST, XSPE_AUDIO_HOST, XSPE_MEDIA_HOST, XSPE_NET_HOST, XSPE_FILE_HOST,
# XSPE_WAIT_HOST) default to auto: raw/lightweight first on native builds (e.g. FreeBSD x11_raw + x11_raw_xi2 + oss +
# kevent), widest coverage on CI/dynamic builds, never ending the build when optional libraries are missing.
# cmake -DSRC=<source tree> -DOUT=<scratch dir> -P hostauto.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

set(proj ${OUT}/proj)
file(MAKE_DIRECTORY ${proj})
file(WRITE ${proj}/CMakeLists.txt "cmake_minimum_required(VERSION 3.28)
project(hostauto NONE)
if(DEFINED TEST_SYS)
    set(CMAKE_SYSTEM_NAME \"\${TEST_SYS}\")
endif()
if(TEST_SYS STREQUAL \"Windows\")
    set(WIN32 TRUE)
    set(APPLE FALSE)
elseif(TEST_SYS MATCHES \"^(Darwin|iOS)$\")
    set(WIN32 FALSE)
    set(APPLE TRUE)
else()
    set(WIN32 FALSE)
    set(APPLE FALSE)
endif()
set(XSPE_MACHINE test)
set(XSPE_HOST \"\${TEST_CPU}\")
set(XSPE_GPU \"\${TEST_GPU}\")
set(XSPE_MACHINE_MODES hle)
if(NOT DEFINED TEST_NO_PARTS)
    set(XSPE_MACHINE_MEM_PARTS 0x00000000+1)
endif()
set(XSPE_BUILD_MODEL \"\${TEST_MODEL}\")
set(XSPE_WINDOW_MODEL \"\${TEST_WIN_MODEL}\")
set(XSPE_CPU_MODEL \"\${TEST_MODEL}\")
if(DEFINED TEST_CC_ID)
    set(CMAKE_C_COMPILER_ID \"\${TEST_CC_ID}\")
endif()
if(DEFINED TEST_KIT_CC)
    set(XSPE_KIT_CC \"\${TEST_KIT_CC}\")
endif()
if(TEST_NO_SYS_SDL OR TEST_NO_SYS_VK)
    set(CMAKE_FIND_USE_SYSTEM_ENVIRONMENT_PATH OFF)
    set(CMAKE_FIND_USE_CMAKE_SYSTEM_PATH OFF)
    set(CMAKE_IGNORE_PATH
        /usr/include /usr/local/include /opt/homebrew/include
        /usr/lib /usr/lib64 /usr/local/lib /usr/lib/x86_64-linux-gnu /usr/lib/aarch64-linux-gnu /opt/homebrew/lib)
endif()
include(\"\${XSPE_SRC}/cmake/switch.cmake\")
message(STATUS \"HOSTS: win=\${XSPE_WINDOW_HOST_IS} in=\${XSPE_INPUT_HOST_IS} aud=\${XSPE_AUDIO_HOST_IS} med=\${XSPE_MEDIA_HOST_IS} net=\${XSPE_NET_HOST_IS} file=\${XSPE_FILE_HOST_IS} wait=\${XSPE_WAIT_HOST_IS}\")
message(STATUS \"SHM_ALIAS: \${XSPE_SHM_ALIAS}\")
message(STATUS \"CACHE: win=\${XSPE_WINDOW_HOST} in=\${XSPE_INPUT_HOST} aud=\${XSPE_AUDIO_HOST} med=\${XSPE_MEDIA_HOST} net=\${XSPE_NET_HOST} file=\${XSPE_FILE_HOST} wait=\${XSPE_WAIT_HOST}\")
")

set(fake_sdl_inc ${OUT}/sdl/include)
set(fake_sdl_lib ${OUT}/sdl/libSDL3.a)
file(MAKE_DIRECTORY ${fake_sdl_inc}/SDL3)
file(WRITE ${fake_sdl_inc}/SDL3/SDL.h "")
file(WRITE ${fake_sdl_lib} "")

set(failed "")
macro(check_hosts name args want)
    set(dir ${OUT}/${name})
    file(REMOVE_RECURSE ${dir})
    file(MAKE_DIRECTORY ${dir})
    execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY --unset=VULKAN_SDK
            ${CMAKE_COMMAND} -S ${proj} -B ${dir} -DXSPE_SRC=${SRC} ${args}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    set(all "${out}${err}")
    if(NOT rc EQUAL 0)
        string(APPEND failed "\n  ${name}: configure failed (${rc}): ${all}")
    elseif(NOT all MATCHES "${want}")
        string(APPEND failed "\n  ${name}: missing \"${want}\" in:\n${all}")
    elseif(NOT all MATCHES "CACHE: win=auto in=auto aud=auto med=auto net=auto file=auto wait=auto")
        string(APPEND failed "\n  ${name}: defaults are not all auto:\n${all}")
    endif()
    message(STATUS "${name}: ok")
endmacro()

# a configure that must stop, saying WANT (its line breaks read as spaces)
macro(check_refused name args want)
    set(dir ${OUT}/${name})
    file(REMOVE_RECURSE ${dir})
    file(MAKE_DIRECTORY ${dir})
    execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY --unset=VULKAN_SDK
            ${CMAKE_COMMAND} -S ${proj} -B ${dir} -DXSPE_SRC=${SRC} ${args}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    string(REGEX REPLACE "[ \n]+" " " all "${out}${err}")
    if(rc EQUAL 0)
        string(APPEND failed "\n  ${name}: configured, where \"${want}\" was due")
    elseif(NOT all MATCHES "${want}")
        string(APPEND failed "\n  ${name}: missing \"${want}\" in:\n${all}")
    endif()
    message(STATUS "${name}: refused")
endmacro()

# a NOTFOUND alone is searched for again, and found on a machine that has SDL 3
set(no_sdl "-DXSPE_WITH_SDL3=OFF;-DXSPE_SDL3_INCLUDE=XSPE_SDL3_INCLUDE-NOTFOUND;-DXSPE_SDL3_LIBRARY=XSPE_SDL3_LIBRARY-NOTFOUND")
# no SDL 3 on the system, where the archive's may still be taken: the folders are not searched
set(no_sys_sdl "-DXSPE_SDL3_INCLUDE=XSPE_SDL3_INCLUDE-NOTFOUND;-DXSPE_SDL3_LIBRARY=XSPE_SDL3_LIBRARY-NOTFOUND;-DTEST_NO_SYS_SDL=ON")
set(yes_sdl "-DXSPE_SDL3_INCLUDE=${fake_sdl_inc};-DXSPE_SDL3_LIBRARY=${fake_sdl_lib}")
set(fake_bundle ${OUT}/pkg/sdl3)
file(MAKE_DIRECTORY ${fake_bundle}/include/SDL3 ${fake_bundle}/lib)
file(WRITE ${fake_bundle}/include/SDL3/SDL.h "")
file(WRITE ${fake_bundle}/lib/libSDL3.dll.a "")
file(WRITE ${OUT}/pkg/SDL3.dll "fake-dll")
set(fake_wl_lib ${OUT}/wl/libwayland-client.so)
file(MAKE_DIRECTORY ${OUT}/wl)
file(WRITE ${fake_wl_lib} "")
set(no_wl "-DXSPE_WAYLAND_CLIENT_LIB=XSPE_WAYLAND_CLIENT_LIB-NOTFOUND")
set(yes_wl "-DXSPE_WAYLAND_CLIENT_LIB=${fake_wl_lib}")
set(fake_vkvideo_inc ${OUT}/vkvideo/include)
file(MAKE_DIRECTORY ${fake_vkvideo_inc}/vk_video ${fake_vkvideo_inc}/vulkan)
file(WRITE ${fake_vkvideo_inc}/vk_video/vulkan_video_codec_h264std.h "")
file(WRITE ${fake_vkvideo_inc}/vulkan/vulkan.h "")
set(fake_vkvideo_only_inc ${OUT}/vkvideo-only/include)
file(MAKE_DIRECTORY ${fake_vkvideo_only_inc}/vk_video)
file(WRITE ${fake_vkvideo_only_inc}/vk_video/vulkan_video_codec_h264std.h "")
set(no_vkvideo "-DXSPE_VKVIDEO_INCLUDE=XSPE_VKVIDEO_INCLUDE-NOTFOUND;-DXSPE_VKVIDEO_VK_INCLUDE=XSPE_VKVIDEO_VK_INCLUDE-NOTFOUND;-DTEST_NO_SYS_VK=ON")
set(yes_vkvideo "-DXSPE_VKVIDEO_INCLUDE=${fake_vkvideo_inc};-DXSPE_VKVIDEO_VK_INCLUDE=${fake_vkvideo_inc}")
set(vkvideo_no_vkh "-DXSPE_VKVIDEO_INCLUDE=${fake_vkvideo_only_inc};-DXSPE_VKVIDEO_VK_INCLUDE=XSPE_VKVIDEO_VK_INCLUDE-NOTFOUND;-DTEST_NO_SYS_VK=ON")

# FreeBSD native (raw GPU: x11_raw + x11_raw_xi2 + oss + kevent, even when SDL3/Wayland are installed)
check_hosts(fbsd-native
    "-DTEST_SYS=FreeBSD;-DTEST_CPU=x86;-DTEST_GPU=amdgpu;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${yes_sdl};${yes_wl}"
    "HOSTS: win=x11_raw in=x11_raw_xi2 aud=oss med=lisp net=sockets file=mmap wait=kevent")

# FreeBSD native with Vulkan: raw wire protocol (x11_raw, zero-copy dma-buf without WSI) ahead of x11_xcb/x11_xlib/sdl3
check_hosts(fbsd-native-vk
    "-DTEST_SYS=FreeBSD;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${yes_sdl};${no_vkvideo}"
    "HOSTS: win=x11_raw in=x11_raw_xi2 aud=oss med=lisp net=sockets file=mmap wait=kevent")

# FreeBSD native with Vulkan + vk_video headers: auto selects vkvideo ahead of lisp
check_hosts(fbsd-native-vk-vkvideo
    "-DTEST_SYS=FreeBSD;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${yes_sdl};${yes_vkvideo}"
    "HOSTS: win=x11_raw in=x11_raw_xi2 aud=oss med=vkvideo net=sockets file=mmap wait=kevent")

# FreeBSD CI (dynamic): sdl3 window+input when SDL3 exists, oss audio (universal on FreeBSD)
check_hosts(fbsd-ci-sdl
    "-DTEST_SYS=FreeBSD;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;${yes_sdl};${no_vkvideo}"
    "HOSTS: win=sdl3 in=sdl3 aud=oss med=lisp net=sockets file=mmap wait=kevent")

# Linux native default (XSPE_WITH_SDL3 defaults to OFF on Linux): prioritizes wayland_raw + wayland_raw_hidraw + native audio
check_hosts(linux-native-wayland
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=amdgpu;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${yes_wl}"
    "SDL 3: disabled .XSPE_WITH_SDL3=OFF..*HOSTS: win=wayland_raw in=wayland_raw_hidraw aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=(io_uring_raw|sockets) file=(io_uring_raw|mmap) wait=(io_uring|epoll)")

# Linux native without Wayland library: falls back to x11_raw + x11_raw_hidraw
check_hosts(linux-native-nowayland
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=amdgpu;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${no_wl}"
    "HOSTS: win=x11_raw in=x11_raw_hidraw aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=(io_uring_raw|sockets) file=(io_uring_raw|mmap) wait=(io_uring|epoll)")

# Linux native with Intel i915 GPU (no Wayland): XSPE_MEDIA_HOST=auto selects native HW MFX (i915) ahead of lisp
check_hosts(linux-native-i915
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=i915;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${no_wl}"
    "HOSTS: win=x11_raw in=x11_raw_hidraw aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=i915 net=(io_uring_raw|sockets) file=(io_uring_raw|mmap) wait=(io_uring|epoll)")

# Linux native with Vulkan and Wayland present (even with XSPE_WITH_SDL3=ON): puts wayland_raw ahead of x11_raw and sdl3
check_hosts(linux-native-vk
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DXSPE_WITH_SDL3=ON;${yes_sdl};${yes_wl};${no_vkvideo}"
    "HOSTS: win=wayland_raw in=(wayland_raw_hidraw|wayland_raw_evdev|wayland_raw|hidraw|evdev|none) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=(io_uring_raw|sockets) file=(io_uring_raw|mmap) wait=(io_uring|epoll)")

# Linux native with Vulkan + vk_video headers: auto selects vkvideo ahead of lisp
check_hosts(linux-native-vk-vkvideo
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DXSPE_WITH_SDL3=ON;${yes_sdl};${yes_wl};${yes_vkvideo}"
    "HOSTS: win=wayland_raw in=(wayland_raw_hidraw|wayland_raw_evdev|wayland_raw|hidraw|evdev|none) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=vkvideo net=(io_uring_raw|sockets) file=(io_uring_raw|mmap) wait=(io_uring|epoll)")

# Linux native with Vulkan without Wayland: puts x11_raw ahead of x11_xcb/x11_xlib/sdl3 (zero-copy dma-buf, no WSI)
check_hosts(linux-native-vk-nowayland
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DXSPE_WITH_SDL3=ON;${yes_sdl};${no_wl};${no_vkvideo}"
    "HOSTS: win=x11_raw in=(x11_raw_hidraw|x11_raw_evdev|x11_raw_xi2|x11_raw) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=(io_uring_raw|sockets) file=(io_uring_raw|mmap) wait=(io_uring|epoll)")

# Linux in a pure X11 session (DISPLAY set, WAYLAND_DISPLAY unset, libwayland-client installed):
# must pick x11_raw rather than wayland_raw so auto builds work on X11 desktops (contrasts linux-ci-nosdl-wl)
set(_x11s_dir ${OUT}/linux-vk-x11-session)
file(REMOVE_RECURSE ${_x11s_dir})
file(MAKE_DIRECTORY ${_x11s_dir})
execute_process(COMMAND ${CMAKE_COMMAND} -E env DISPLAY=:0 --unset=WAYLAND_DISPLAY
        ${CMAKE_COMMAND} -S ${proj} -B ${_x11s_dir} -DXSPE_SRC=${SRC}
        -DTEST_SYS=Linux -DTEST_CPU=x86 -DTEST_GPU=vk -DTEST_MODEL=dynamic -DTEST_WIN_MODEL=dynamic ${no_sdl} ${yes_wl}
    OUTPUT_VARIABLE _x11s_out ERROR_VARIABLE _x11s_err RESULT_VARIABLE _x11s_rc)
if(NOT _x11s_rc EQUAL 0 OR NOT "${_x11s_out}${_x11s_err}" MATCHES "HOSTS: win=x11_raw ")
    string(APPEND failed "\n  linux-vk-x11-session: expected win=x11_raw (${_x11s_rc}):\n${_x11s_out}${_x11s_err}")
endif()

# Linux CI (dynamic) even with XSPE_WITH_SDL3=ON: native-first Linux defaults pick raw hosts ahead of sdl3
check_hosts(linux-ci-sdl
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DXSPE_WITH_SDL3=ON;${yes_sdl};${no_wl};${no_vkvideo}"
    "HOSTS: win=x11_raw in=(x11_raw_hidraw|x11_raw_evdev|x11_raw) aud=(pipewire|alsa|tinyalsa|pulse|oss|sdl3|none) med=lisp net=sockets file=mmap wait=poll")

# Linux CI (dynamic) without SDL3: falls back cleanly to raw X11 host ahead of x11_xcb/x11_xlib
check_hosts(linux-ci-nosdl
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;${no_sdl};${no_wl};${no_vkvideo}"
    "HOSTS: win=x11_raw in=(x11_raw_hidraw|x11_raw_evdev|x11_raw) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=sockets file=mmap wait=poll")

# Linux CI (dynamic) without SDL3 with Wayland present: picks wayland_raw ahead of x11_raw
check_hosts(linux-ci-nosdl-wl
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;${no_sdl};${yes_wl};${no_vkvideo}"
    "HOSTS: win=wayland_raw in=(wayland_raw_hidraw|wayland_raw_evdev|wayland_raw|hidraw|evdev|none) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=sockets file=mmap wait=poll")

# Explicit linux_kms with Vulkan on Linux: pairs with evdev/hidraw/none, refused on non-Linux and with sdl3 input
set(_kms_dir ${OUT}/linux-kms-vk)
file(REMOVE_RECURSE ${_kms_dir})
file(MAKE_DIRECTORY ${_kms_dir})
execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY
        ${CMAKE_COMMAND} -S ${proj} -B ${_kms_dir} -DXSPE_SRC=${SRC}
        -DTEST_SYS=Linux -DTEST_CPU=x86 -DTEST_GPU=vk -DTEST_MODEL=dynamic -DTEST_WIN_MODEL=dynamic
        -DXSPE_WINDOW_HOST=linux_kms ${no_sdl}
    OUTPUT_VARIABLE _kms_out ERROR_VARIABLE _kms_err RESULT_VARIABLE _kms_rc)
if(NOT _kms_rc EQUAL 0 OR NOT "${_kms_out}${_kms_err}" MATCHES "HOSTS: win=linux_kms in=(evdev|hidraw|none)")
    string(APPEND failed "\n  linux-kms-vk: unexpected result (${_kms_rc}):\n${_kms_out}${_kms_err}")
endif()
check_refused(linux-kms-fbsd
    "-DTEST_SYS=FreeBSD;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DXSPE_WINDOW_HOST=linux_kms;${no_sdl}"
    "XSPE_WINDOW_HOST=linux_kms does not build here")
check_refused(linux-kms-sdl-in
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DXSPE_WINDOW_HOST=linux_kms;-DXSPE_INPUT_HOST=sdl3;-DXSPE_WITH_SDL3=ON;${yes_sdl}"
    "XSPE_INPUT_HOST=sdl3 with XSPE_WINDOW_HOST=linux_kms")

# Windows native (dx12) default (XSPE_WITH_SDL3 defaults to OFF on Windows): raw Win32 window + rawinput_hid_xinput + wasapi + d3d12video + iocp + wsapoll
check_hosts(win-native-dx12
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=dx12;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${no_sys_sdl}"
    "SDL 3: disabled .XSPE_WITH_SDL3=OFF..*HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=d3d12video net=wsapoll file=iocp wait=native")

# Windows native (dx12) WITH SDL3 explicitly enabled: Win32-first auto still picks win_raw + rawinput_hid_xinput + wasapi + d3d12video ahead of sdl3
check_hosts(win-native-dx12-with-sdl
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=dx12;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DXSPE_WITH_SDL3=ON;${yes_sdl}"
    "HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=d3d12video net=wsapoll file=iocp wait=native")

# Windows native (dx12) with SDL 3 present and disabled (XSPE_WITH_SDL3=OFF): native WASAPI + win_raw + rawinput_hid_xinput + d3d12video
check_hosts(win-native-dx12-sdl-off
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=dx12;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${yes_sdl};-DXSPE_WITH_SDL3=OFF"
    "SDL 3: disabled .XSPE_WITH_SDL3=OFF..*HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=d3d12video net=wsapoll file=iocp wait=native")

# Windows native (dx12) with xcc as kit compiler: native Win32 hosts, pure-Lisp media (d3d12video unavailable on xcc)
check_hosts(win-native-dx12-xcc
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=dx12;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${yes_sdl};-DXSPE_KIT_CC=xcc"
    "HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=lisp net=wsapoll file=iocp wait=native")

# Windows native (dx12) without d3d12video.h (older MinGW-w64): falls back cleanly to lisp
check_hosts(win-native-dx12-no-hdr
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=dx12;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${no_sys_sdl};-DXSPE_HAVE_D3D12VIDEO_H=OFF"
    "HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=lisp net=wsapoll file=iocp wait=native")

# Windows native (sw) with archive SDL 3 bundle and XSPE_WITH_SDL3=ON: finds archive SDL 3 while auto still prefers native Win32
check_hosts(win-native-sw-bundle
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=sw;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DXSPE_WITH_SDL3=ON;${no_sys_sdl};-DXSPE_SDL3_BUNDLE=${fake_bundle}"
    "SDL 3 .archive.:.*HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=lisp net=wsapoll file=iocp wait=native")

# Windows CI (vk, dynamic) without vk_video headers: falls back cleanly to lisp
check_hosts(win-ci-vk-sdl
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DXSPE_WITH_SDL3=ON;${yes_sdl};${no_vkvideo}"
    "HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=lisp net=wsapoll file=iocp wait=native")

# Windows CI (vk, dynamic) with vk_video headers: selects vkvideo
check_hosts(win-ci-vk-vkvideo
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DXSPE_WITH_SDL3=ON;${yes_sdl};${yes_vkvideo}"
    "HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=vkvideo net=wsapoll file=iocp wait=native")

# Windows CI (vk, xcc) even with vk_video headers: xcc forces pure-Lisp media
check_hosts(win-ci-vk-xcc
    "-DTEST_SYS=Windows;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DXSPE_KIT_CC=xcc;${yes_sdl};${yes_vkvideo}"
    "HOSTS: win=win_raw in=rawinput_hid_xinput aud=wasapi med=lisp net=wsapoll file=iocp wait=native")

# Vulkan with XSPE_WITH_VULKAN=OFF even with vk_video headers: must not select vkvideo
check_hosts(linux-vk-novulkan
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DXSPE_WITH_VULKAN=OFF;${no_sdl};${no_wl};${yes_vkvideo}"
    "HOSTS: win=x11_raw in=(x11_raw_hidraw|x11_raw_evdev|x11_raw) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=sockets file=mmap wait=poll")

# Vulkan with vk_video header only (missing vulkan/vulkan.h): falls back to lisp
check_hosts(linux-vk-missing-vkh
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;${no_sdl};${no_wl};${vkvideo_no_vkh}"
    "HOSTS: win=x11_raw in=(x11_raw_hidraw|x11_raw_evdev|x11_raw) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=lisp net=sockets file=mmap wait=poll")

# Compound Vulkan GPU (vk-cuda) with headers: selects vkvideo
check_hosts(linux-vk-cuda-vkvideo
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=vk-cuda;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;${no_sdl};${no_wl};${yes_vkvideo}"
    "HOSTS: win=x11_raw in=(x11_raw_hidraw|x11_raw_evdev|x11_raw) aud=(pipewire|alsa|tinyalsa|pulse|oss|none) med=vkvideo net=sockets file=mmap wait=poll")

check_refused(linux-cocoa
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=sw;-DXSPE_WINDOW_HOST=cocoa;${no_sdl}"
    "XSPE_WINDOW_HOST=cocoa does not build here")

check_refused(mac-xcc-cocoa
    "-DTEST_SYS=Darwin;-DTEST_CPU=a64;-DTEST_GPU=sw;-DTEST_CC_ID=XCC;-DXSPE_WINDOW_HOST=cocoa;${no_sdl}"
    "XSPE_WINDOW_HOST=cocoa needs a system window library")

check_refused(mac-cocoa-sdl-in
    "-DTEST_SYS=Darwin;-DTEST_CPU=a64;-DTEST_GPU=mtl;-DXSPE_WITH_SDL3=ON;-DXSPE_WINDOW_HOST=cocoa;-DXSPE_INPUT_HOST=sdl3;${yes_sdl}"
    "XSPE_INPUT_HOST=sdl3 with XSPE_WINDOW_HOST=cocoa")

# Native macOS defaults prefer Cocoa + cocoa_iokit + CoreAudio ahead of SDL 3; iOS has no AppKit.
check_hosts(mac-native-mtl
    "-DTEST_SYS=Darwin;-DTEST_CPU=a64;-DTEST_GPU=mtl;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${yes_sdl}"
    "HOSTS: win=cocoa in=cocoa_iokit aud=coreaudio med=lisp net=sockets file=mmap wait=kevent")
foreach(gpu mtl vk sw)
    check_hosts(mac-${gpu}-nosdl
        "-DTEST_SYS=Darwin;-DTEST_CPU=a64;-DTEST_GPU=${gpu};-DTEST_MODEL=native;-DTEST_WIN_MODEL=dynamic;${no_sdl}"
        "HOSTS: win=cocoa in=cocoa_iokit aud=coreaudio med=lisp net=sockets file=mmap wait=kevent")
endforeach()
check_hosts(ios-nosdl
    "-DTEST_SYS=iOS;-DTEST_CPU=a64;-DTEST_GPU=sw;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${no_sdl}"
    "HOSTS: win=none in=none aud=none med=lisp net=sockets file=mmap wait=kevent")

# arm64 Apple has 16 KiB pages: no shared-memory alias by default, on iOS as on macOS
foreach(s Darwin iOS)
    check_hosts(shm-${s}-a64
        "-DTEST_SYS=${s};-DTEST_CPU=a64;-DTEST_GPU=sw;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;${no_sdl}"
        "SHM_ALIAS: OFF")
endforeach()

# MS-DOS: direct display, dos input, pcm audio, no media/net, int21 file, native wait
check_hosts(dos-native
    "-DTEST_SYS=Linux;-DTEST_CPU=i386;-DTEST_GPU=sw;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DXSPE_PLATFORM=dos;${no_sdl}"
    "HOSTS: win=none in=dos aud=pcm med=none net=none file=int21 wait=native")

# the PS3's GameOS: its own files and waits, its window through cellGcmSys, its pads and its sound
set(lv2 "-DTEST_SYS=Linux;-DTEST_CPU=ppc;-DTEST_GPU=sw;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DXSPE_PLATFORM=lv2;${no_sdl}")
check_hosts(lv2-native "${lv2}"
    "HOSTS: win=lv2_rsx in=lv2_pad aud=lv2_audio med=lisp net=none file=lv2_fs wait=native")
check_hosts(lv2-threads "${lv2};-DXSPE_THREADS_HOST=ON"
    "HOSTS: win=lv2_rsx in=lv2_pad aud=lv2_audio med=lisp net=none file=lv2_fs wait=native")
check_refused(lv2-cpu "${lv2};-DTEST_CPU=x86" "XSPE_PLATFORM=lv2 needs XSPE_HOST=ppc.*not x86")
check_refused(lv2-gpu "${lv2};-DTEST_GPU=vk" "XSPE_PLATFORM=lv2 needs XSPE_GPU=sw or rsx, not vk")
check_refused(lv2-parts "${lv2};-DTEST_NO_PARTS=1" "does not say which parts of guest memory the machine uses")

# Linux with CMAKE_C_COMPILER_ID=XCC (Wayland present): self-contained hosts (pure-Lisp media!), and raw X11, as the raw Wayland
# window includes <drm/drm.h>, which xcc does not have
check_hosts(linux-xcc-raw
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=amdgpu;-DTEST_MODEL=native;-DTEST_WIN_MODEL=native;-DTEST_CC_ID=XCC;${yes_sdl};${yes_wl}"
    "HOSTS: win=x11_raw in=(x11_raw_evdev|x11_raw_xi2|x11_raw) aud=(tinyalsa|oss|none) med=lisp net=(io_uring_raw|sockets) file=(io_uring_raw|mmap) wait=(io_uring|poll)")

# Linux with XSPE_KIT_CC=xcc (dynamic model with SDL3 installed, no Wayland): still resolves exclusively to self-contained backends
check_hosts(linux-kitcc-xcc-raw
    "-DTEST_SYS=Linux;-DTEST_CPU=x86;-DTEST_GPU=sw;-DTEST_MODEL=dynamic;-DTEST_WIN_MODEL=dynamic;-DTEST_KIT_CC=xcc;${yes_sdl};${no_wl}"
    "HOSTS: win=x11_raw in=x11_raw_hidraw aud=(tinyalsa|oss|none) med=lisp net=sockets file=mmap wait=poll")

if(failed)
    message(FATAL_ERROR "hostauto:${failed}")
endif()
message(STATUS "cmake_host_auto: every platform and model case and every refusal passed")
