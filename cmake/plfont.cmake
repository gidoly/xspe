# SPDX-License-Identifier: GPL-3.0-or-later
# Copyright 2026 the ScarletNX contributors
# Horizon's shared fonts (pl:u, src/sys/horizon/service/pl.lisp): no console's, but the stand-ins ScarletNX compiles
# in (docs/refs.md [NXFONTS]): NotoSansJP-Subset.ttf, NotoSansSC-Subset.ttf, NotoSansTC-Subset.ttf,
# NotoSansKR-Subset.ttf and yuzu's font_nintendo_extended.cpp, each pinned in cpmfile.json (noto-sans-*-subset,
# yuzu-oss-extension). The build reads them from XSPE_PL_FONT_DIR when set, from ScarletNX's package cache
# (<XSPE_SCARLETNX_DIR>/.cache/cpm) when set, or otherwise fetches them at configure time into the package cache
# (cmake/cpmfile.cmake); a file in a folder is taken from the folder itself or from two levels below it (CPM's
# <package>/<version>/). tools/plfont gives each cmap the console fonts' private-use characters and writes the bytes
# as <build>/gen/xspe_plfont.c, which the binary compiles with CTIL_PL_FONTS (the unix resolute's host_pl_font_size
# and host_pl_font_copy, unix.h). Neither the files nor their bytes go into git.
#
# A file that is not there (no network and no cache, or missing from XSPE_PL_FONT_DIR) is a warning, and the configure
# goes on: pl:u gives the types of that file no font, and says so once. With none of them, the binary has no font at
# all. The dos platform and lle have none.
set(XSPE_PL_FONT_DIR "" CACHE PATH
    "the folder of Horizon's shared font stand-ins (NotoSans{JP,SC,TC,KR}-Subset.ttf, font_nintendo_extended.cpp); empty: XSPE_SCARLETNX_DIR/.cache/cpm or cpmfile.json")
set(XSPE_PL_FONTS_C "")
if((XSPE_MACHINE STREQUAL "nx" OR XSPE_MACHINE STREQUAL "ounce") AND NOT XSPE_MODE STREQUAL "lle"
        AND NOT XSPE_PLATFORM STREQUAL "dos")
    include(${CMAKE_CURRENT_LIST_DIR}/cpmfile.cmake)
    file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" pl_cpm_json)
    set(pl_font_dir "${XSPE_PL_FONT_DIR}")
    if(pl_font_dir STREQUAL "" AND XSPE_SCARLETNX_DIR)
        set(pl_font_dir "${XSPE_SCARLETNX_DIR}/.cache/cpm")
    endif()
    set(pl_font_args "")
    set(pl_font_deps "")
    set(pl_font_missing "")
    foreach(pl_font_spec
            "noto-sans-jp-subset;NotoSansJP-Subset.ttf;Japanese (FontStandard)"
            "noto-sans-sc-subset;NotoSansSC-Subset.ttf;Simplified Chinese (FontChineseSimplified, FontExtendedChineseSimplified)"
            "noto-sans-tc-subset;NotoSansTC-Subset.ttf;Traditional Chinese (FontChineseTraditional)"
            "noto-sans-kr-subset;NotoSansKR-Subset.ttf;Korean (FontKorean)"
            "yuzu-oss-extension;font_nintendo_extended.cpp;Nintendo Extended (FontNintendoExtended)")
        list(GET pl_font_spec 0 pl_font_key)
        list(GET pl_font_spec 1 pl_font_name)
        list(GET pl_font_spec 2 pl_font_types)
        set(pl_font_file "")
        if(NOT pl_font_dir STREQUAL "")
            file(GLOB pl_font_hits LIST_DIRECTORIES false "${pl_font_dir}/${pl_font_name}"
                "${pl_font_dir}/*/*/${pl_font_name}")
            if(pl_font_hits)
                list(SORT pl_font_hits)
                list(GET pl_font_hits 0 pl_font_file)
            else()
                list(APPEND pl_font_missing ${pl_font_name})
            endif()
        else()
            xspe_cpm_file("${pl_cpm_json}" ${pl_font_key} pl_font_file
                "pl:u will give the ${pl_font_types} font none")
        endif()
        if(pl_font_file STREQUAL "")
            list(APPEND pl_font_args -)
        else()
            list(APPEND pl_font_args ${pl_font_file})
            list(APPEND pl_font_deps ${pl_font_file})
        endif()
    endforeach()
    if(pl_font_missing)
        list(JOIN pl_font_missing ", " pl_font_missing)
        message(WARNING "Horizon's shared font stand-ins ${pl_font_missing}: not in ${pl_font_dir}. pl:u will give "
            "the fonts of those files none.")
    endif()
    if(pl_font_deps)
        add_executable(plfont ${PROJECT_SOURCE_DIR}/tools/plfont/plfont.c)
        set(XSPE_PL_FONTS_C ${XSPE_GEN_DIR}/xspe_plfont.c)
        add_custom_command(OUTPUT ${XSPE_PL_FONTS_C}
            COMMAND plfont ${XSPE_PL_FONTS_C} ${pl_font_args}
            DEPENDS plfont ${pl_font_deps}
            COMMENT "plfont: Horizon's shared font stand-ins"
            VERBATIM)
    endif()
endif()
