# SPDX-License-Identifier: GPL-3.0-or-later
# mfmtgen.cmake: generate mfmt.h (the derived media format parsers from src/lib/mediafmt/ via
# tools/isagen/mfmt.lisp) into DIR without pulling in any GPU-specific command tables.
include_guard(GLOBAL)
include(${PROJECT_SOURCE_DIR}/src/lib/mediafmt/files.cmake)
function(xspe_mfmtgen dir target)
    set(fmt_in ${PROJECT_SOURCE_DIR}/src/core/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${XSPE_MEDIAFMT}
        ${PROJECT_SOURCE_DIR}/tools/isagen/mfmt.lisp)
    list(JOIN fmt_in "|" in_list)
    add_custom_command(OUTPUT ${dir}/mfmt.h
        COMMAND ${CMAKE_COMMAND} -E make_directory ${dir}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${in_list}" -DOUT=${dir}/mfmt.h
            -P ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
        DEPENDS ctil ${fmt_in} ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
        COMMENT "tools/isagen: the media formats' parsers (mfmt.h)" VERBATIM)
    add_custom_target(${target} DEPENDS ${dir}/mfmt.h)
endfunction()
