# SPDX-License-Identifier: GPL-3.0-or-later
find_path(CTIL_VULKAN_INCLUDE vulkan/vulkan.h HINTS "$ENV{VULKAN_SDK}/Include")
if(WIN32)
    find_library(CTIL_VULKAN_LIB NAMES vulkan-1 vulkan HINTS "$ENV{VULKAN_SDK}/Lib")
else()
    find_library(CTIL_VULKAN_LIB vulkan)
endif()
find_program(CTIL_GLSLANG glslangValidator)
find_program(CTIL_GLSLC glslc)

set(ctil_stoke_spv_deps)
if(CTIL_VULKAN_INCLUDE AND CTIL_VULKAN_LIB AND (CTIL_GLSLANG OR CTIL_GLSLC))
    set(CTIL_STOKE_SPV "${CMAKE_CURRENT_BINARY_DIR}/stoke.spv" CACHE INTERNAL "Compiled STOKE compute SPIR-V")
    set(CTIL_STOKE_SPV_H "${CMAKE_CURRENT_BINARY_DIR}/stoke_spv.h" CACHE INTERNAL "Compiled STOKE SPIR-V header")
    set(CTIL_STOKE_SPV_DIR "${CMAKE_CURRENT_BINARY_DIR}" CACHE INTERNAL "Directory of stoke_spv.h")
    set(CTIL_STOKE_HAVE_VULKAN ON CACHE INTERNAL "ctil STOKE Vulkan GPU backend enabled")
    add_custom_command(
        OUTPUT ${CTIL_STOKE_SPV} ${CTIL_STOKE_SPV_H}
        COMMAND ${CMAKE_COMMAND}
            -DGLSLANG=${CTIL_GLSLANG}
            -DGLSLC=${CTIL_GLSLC}
            -DIN_COMP=${CMAKE_CURRENT_SOURCE_DIR}/src/stoke.comp
            -DOUT_SPV=${CTIL_STOKE_SPV}
            -DOUT_H=${CTIL_STOKE_SPV_H}
            -P ${CMAKE_CURRENT_SOURCE_DIR}/stoke_spv.cmake
        DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/src/stoke.comp ${CMAKE_CURRENT_SOURCE_DIR}/stoke_spv.cmake
        COMMENT "ctil: compiling STOKE Vulkan compute shader (stoke.comp -> SPIR-V)"
        VERBATIM)
    add_custom_target(ctil_stoke_spv_gen DEPENDS ${CTIL_STOKE_SPV} ${CTIL_STOKE_SPV_H})
    set(ctil_stoke_spv_deps ${CTIL_STOKE_SPV_H})
    message(STATUS "ctil STOKE Vulkan backend: ON (headers=${CTIL_VULKAN_INCLUDE}, lib=${CTIL_VULKAN_LIB})")
else()
    set(CTIL_STOKE_HAVE_VULKAN OFF CACHE INTERNAL "ctil STOKE Vulkan GPU backend enabled")
    message(STATUS "ctil STOKE Vulkan backend: OFF (CTIL_VULKAN_INCLUDE=${CTIL_VULKAN_INCLUDE}, CTIL_VULKAN_LIB=${CTIL_VULKAN_LIB}, CTIL_GLSLANG=${CTIL_GLSLANG}, CTIL_GLSLC=${CTIL_GLSLC})")
endif()

# Every source but the one that says where the tree's Lisp files are (src/paths.c), compiled once: ctil is
# these and its paths, and ctil_moved the same ctil with the Lisp files somewhere else, as another tree's
# ctil is (eval_digest, eval_runcache: a cache serves both)
add_library(ctil_objs OBJECT
    src/main.c
    src/obj.c
    src/ival.c
    src/reader.c
    src/print.c
    src/eval.c
    src/builtin.c
    src/lower.c
    src/sat.c
    src/mca.c
    src/feg.c
    src/fuse.c
    src/rules.c
    src/poly.c
    src/holes.c
    src/stoke.c
    src/stoke_vk.c
    src/egraph.c
    src/synth.c src/blast.c
    src/worker.c
    src/digest.c
    src/runcache.c
    ${ctil_stoke_spv_deps})
target_compile_options(ctil_objs PRIVATE -Wall -Wextra -Wno-unused-parameter)
if(CTIL_STOKE_HAVE_VULKAN)
    target_compile_definitions(ctil_objs PRIVATE CTIL_HAVE_VULKAN=1)
    target_include_directories(ctil_objs PRIVATE ${CTIL_VULKAN_INCLUDE} ${CTIL_STOKE_SPV_DIR})
    add_dependencies(ctil_objs ctil_stoke_spv_gen)
endif()
# ctil_program(name dir): the ctil that loads DIR's prelude.lisp and clsyms.lisp first
function(ctil_program name dir)
    add_executable(${name} $<TARGET_OBJECTS:ctil_objs> src/paths.c)
    target_compile_options(${name} PRIVATE -Wall -Wextra)
    target_compile_definitions(${name} PRIVATE CTIL_PRELUDE="${dir}/prelude.lisp" CTIL_CLSYMS="${dir}/clsyms.lisp")
    if(WIN32)
        # Match POSIX 8 MiB default stack; Windows defaults to 1 MiB, which
        # overflows during deep recursive tree-cover searches (e.g. SPU FREST).
        if(MSVC)
            target_link_options(${name} PRIVATE /STACK:8388608)
        else()
            target_link_options(${name} PRIVATE -Wl,--stack,8388608)
        endif()
    else()
        target_link_libraries(${name} PRIVATE m)
    endif()
    if(CTIL_STOKE_HAVE_VULKAN)
        target_link_libraries(${name} PRIVATE ${CTIL_VULKAN_LIB})
    endif()
endfunction()
ctil_program(ctil ${CMAKE_CURRENT_SOURCE_DIR}/lisp)
configure_file(lisp/prelude.lisp moved/prelude.lisp COPYONLY)
configure_file(lisp/clsyms.lisp moved/clsyms.lisp COPYONLY)
ctil_program(ctil_moved ${CMAKE_CURRENT_BINARY_DIR}/moved)

if(XSPE_ENABLE_TESTING)
    # the value word's encoding (src/value.h, src/config.h): each range's ends and a stride both ways
    add_executable(ctil_value_test tests/value_test.c)
    add_test(NAME ctil_value COMMAND ctil_value_test)

    # a frame's hand-over to the display's thread (resolute/vulkan/handover.h): a put never waits for the display,
    # and the frames put while one is shown are one show
    find_package(Threads)
    if(Threads_FOUND)
        add_executable(present_handover_test ${PROJECT_SOURCE_DIR}/tests/present/handover_test.c)
        target_include_directories(present_handover_test PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/resolute/vulkan)
        target_link_libraries(present_handover_test PRIVATE Threads::Threads)
        add_test(NAME present_handover COMMAND present_handover_test)
    endif()
endif()
