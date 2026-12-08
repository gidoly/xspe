# SPDX-License-Identifier: GPL-3.0-or-later
# The device layer built with the window (CTIL_HAVE_SDL3), the unix resolute
# with SDL3 audio and the sdl3 resolute compile; the audio out runs on SDL's
# dummy driver (sdlaudio.c): its cushion, its rate and its cap. With rsvg-convert (RSVG), the window's icon is
# drawn from dist/mascot.svg as a build does (cmake/icon.cmake) and SDL
# decodes it (sdlicon.c).
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(sdl_link -L${SDLLIB} -lSDL3)
else()
    set(sdl_link -L${SDLLIB} -lSDL3 -lm -Wl,-rpath,${SDLLIB})
endif()
foreach(src ${RT}/vulkan/present.c ${RT}/sdl3/sdl3.c ${host_src})
    get_filename_component(name ${src} NAME_WE)
    execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -Wall -Wextra -Werror -DCTIL_HAVE_SDL3 ${cc_prefix} -c ${src}
            ${host_inc} -I${RT}/vulkan -I${RT}/sdl3 -I${VKINC} -I${SDLINC} -o ${OUT}/${name}_sdl3.o
        ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${src} with SDL3: ${err}")
    endif()
endforeach()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -Wall -Wextra -Werror ${T}/sdlaudio.c ${OUT}/sdl3_sdl3.o ${cc_prefix}
        -I${RT}/common -I${RT}/sdl3 -I${VKINC} -I${SDLINC} ${sdl_link} -o ${OUT}/sdlaudio${host_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "sdlaudio: ${err}")
endif()
execute_process(COMMAND ${OUT}/sdlaudio${host_exe} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
# its last line is the sink's own, said at the end of a run that lost sound or changed the stream's rate
if(NOT rc EQUAL 0 OR NOT out MATCHES "^audio ok\n[a-z0-9_]+: audio out: 3[0-9][0-9] blocks dropped with over 200 ms queued; the device found the queue short [0-9]+ times \\([0-9]+ ms of silence\\), its target went from 40 up to 160 ms; the stream played at [01]\\.[0-9][0-9][0-9] to 1\\.050 of its rate \\([0-9]+ ms queued, target 1[0-9][0-9] ms at the end\\)\n$")
    message(FATAL_ERROR "sdlaudio (${rc}): ${out} ${err}")
endif()
if(NOT RSVG)
    message(STATUS "no rsvg-convert (RSVG=${RSVG}): the window's icon is not checked")
    return()
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -DRSVG=${RSVG} -DSVG=${SVG} -DSIZE=256 -DOUT=${OUT}/xspe_icon.h -P ${ICON}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "icon.cmake: ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -Wall -Wextra -Werror -DCTIL_HAVE_SDL3 -DCTIL_SDL3_ICON ${cc_prefix}
        -c ${RT}/sdl3/sdl3.c ${host_inc} -I${RT}/vulkan -I${RT}/sdl3 -I${VKINC} -I${SDLINC} -I${OUT}
        -o ${OUT}/sdl3_icon.o
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "sdl3.c with the icon: ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -Wall -Wextra -Werror ${T}/sdlicon.c ${OUT}/sdl3_icon.o ${cc_prefix}
        -I${RT}/common -I${RT}/sdl3 -I${VKINC} -I${SDLINC} ${sdl_link} -o ${OUT}/sdlicon${host_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "sdlicon: ${err}")
endif()
execute_process(COMMAND ${OUT}/sdlicon${host_exe} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "icon 256x256, corner alpha 0, eye 255 255 255 255, over 10000 opaque: yes\n")
    message(FATAL_ERROR "sdlicon (${rc}): ${out} ${err}")
endif()
