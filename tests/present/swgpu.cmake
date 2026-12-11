# SPDX-License-Identifier: GPL-3.0-or-later
# The software rasterizer (XSPE_GPU=sw, src/present/sw*.lisp) on swscene.lisp's frame, and that frame
# cross-verified with Vulkan's:
#   1. SWINPUT (the sw presenter, the PS3's pair, swscene.lisp, swscene_sw.lisp) lowered with the unix and
#      screen resolutes, run offscreen: its output (counts, pixels, the frame's hash) must be EXPECTED
#      exactly (the rasterizer is exact and its tiles disjoint: the same on any count of workers)
#   2. with VKINPUT and a Vulkan ICD named by VK_ICD (lavapipe's, or NVIDIA's: never another device, the
#      loader sees only it), the frame drawn by the Vulkan presenter; ppmdiff compares the two frames: no
#      pixel may differ by more than TOL (1: Vulkan's float-to-unorm conversion and its interpolation are
#      not exact: [VKSPEC] "Conversion from Floating-Point to Normalized Fixed-Point", "Basic Polygon Rasterization"),
#      and the coverage must be the same (a pixel one host draws and the other not differs by more)
# Prints "SKIP: ..." for the second part without an ICD.
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DSWINPUT="files" -DEXPECTED=swgpu.out -DOUT=dir -DT=tests/present
#       [-DVKINPUT="files" -DVKINC=... -DVKLIB=... -DVK_ICD=<icd json> -DTOL=1] -P swgpu.cmake
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT}/sw ${OUT}/vk)
set(flags -std=c99 -ffp-contract=off -O2 -w ${cc_prefix})
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
xspe_write_rsp(${OUT}/sw/sw.rsp ${SWINPUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/sw/sw.c -R unix,screen ${ctil_prefix} @${OUT}/sw/sw.rsp
    ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE ${OUT}/sw/sw.rsp)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit (sw) failed: ${err}")
endif()
execute_process(COMMAND ${CC} ${flags} -DCTIL_SDL3_NO_VULKAN ${host_inc} -I${RT}/screen
        ${OUT}/sw/sw.c ${host_src} ${RT}/screen/screen.c ${host_libs} -o ${OUT}/sw/sw${host_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling the sw frame failed: ${err}")
endif()
execute_process(COMMAND ${OUT}/sw/sw${host_exe} WORKING_DIRECTORY ${OUT}/sw
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the sw frame failed (${rc})")
endif()
file(READ ${EXPECTED} want)
if(NOT out STREQUAL want)
    file(WRITE ${OUT}/sw/swscene.got "${out}")
    message(FATAL_ERROR "the sw frame's output differs from ${EXPECTED}; see ${OUT}/sw/swscene.got")
endif()

if(NOT VKINPUT OR NOT VK_ICD OR NOT EXISTS "${VK_ICD}")
    message("SKIP: no Vulkan ICD named (VK_ICD=${VK_ICD}): the frame is not cross-verified")
    return()
endif()
if(NOT TOL)
    set(TOL 1)
endif()
xspe_write_rsp(${OUT}/vk/vk.rsp ${VKINPUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/vk/vk.c -R unix,vulkan ${ctil_prefix} @${OUT}/vk/vk.rsp
    ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE ${OUT}/vk/vk.rsp)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit (vk) failed: ${err}")
endif()
execute_process(COMMAND ${CC} ${flags} ${host_inc} -I${RT}/vulkan -I${VKINC}
        ${OUT}/vk/vk.c ${host_src} ${RT}/vulkan/vulkan.c ${RT}/vulkan/present.c ${VKLIB} ${host_libs}
        -o ${OUT}/vk/vk${host_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling the vk frame failed: ${err}")
endif()
# the loader sees the named ICD only, and its first device
execute_process(COMMAND ${CMAKE_COMMAND} -E env VK_DRIVER_FILES=${VK_ICD} VK_ICD_FILENAMES=${VK_ICD}
        ${prefix_env}_VK_DEVICE=0 ${OUT}/vk/vk${host_exe}
    WORKING_DIRECTORY ${OUT}/vk OUTPUT_VARIABLE vout ERROR_VARIABLE verr RESULT_VARIABLE rc)
message("${vout}${verr}")
if(vout MATCHES "SKIP: ")
    return()
endif()
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the vk frame failed (${rc})")
endif()
execute_process(COMMAND ${CC} -O2 ${T}/ppmdiff.c -o ${OUT}/ppmdiff${host_exe} ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling ppmdiff failed: ${err}")
endif()
execute_process(COMMAND ${OUT}/ppmdiff${host_exe} ${OUT}/sw/swscene.ppm ${OUT}/vk/swscene.ppm ${TOL} 32 ${OUT}/diff.ppm
    OUTPUT_VARIABLE dout RESULT_VARIABLE rc)
message("sw against vk (${VK_ICD}): ${dout}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the sw and vk frames differ by more than ${TOL} (see ${OUT}/diff.ppm)")
endif()
