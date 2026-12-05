# SPDX-License-Identifier: GPL-3.0-or-later
# vkcost: the GPU and CPU price of Vulkan commands on this machine's GPU, for the
# rows of a GPU cost model (README.md). Built with -DXSPE_BUILD_VKCOST=ON, or on its
# own: cmake -S tools/vkcost -B build-vkcost && cmake --build build-vkcost
cmake_minimum_required(VERSION 3.21)
if(PROJECT_IS_TOP_LEVEL OR NOT DEFINED PROJECT_NAME)
    project(vkcost C)
endif()
find_package(Vulkan REQUIRED COMPONENTS glslc)

set(vkcost_shaders tri.vert trivial.frag medium.frag heavy.frag trivial.comp medium.comp heavy.comp)
set(vkcost_gen ${CMAKE_CURRENT_BINARY_DIR}/vkcost-spv)
set(vkcost_incs)
foreach(s ${vkcost_shaders})
    add_custom_command(OUTPUT ${vkcost_gen}/${s}.inc
        COMMAND ${CMAKE_COMMAND} -E make_directory ${vkcost_gen}
        COMMAND Vulkan::glslc --target-env=vulkan1.3 -O -mfmt=c -o ${vkcost_gen}/${s}.inc
            ${CMAKE_CURRENT_SOURCE_DIR}/${s}
        DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/${s}
        COMMENT "glslc ${s}")
    list(APPEND vkcost_incs ${vkcost_gen}/${s}.inc)
endforeach()

add_executable(vkcost vkcost.c ${vkcost_incs})
set_target_properties(vkcost PROPERTIES C_STANDARD 99 C_STANDARD_REQUIRED ON C_EXTENSIONS OFF)
target_include_directories(vkcost PRIVATE ${vkcost_gen})
target_compile_options(vkcost PRIVATE -Wall -Wextra -Wno-missing-field-initializers)
target_link_libraries(vkcost PRIVATE Vulkan::Vulkan)
if(NOT WIN32)
    target_link_libraries(vkcost PRIVATE m)
endif()
