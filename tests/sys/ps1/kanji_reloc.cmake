# SPDX-License-Identifier: GPL-3.0-or-later
# Verify the PS1 kit embeds the Kanji font with no build-machine path and serves B(51h) Krom2RawAdd
# when the kit binary is copied into a fresh folder with no sibling font files.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
file(REMOVE "${OUT}/kanji_reloc.exe")
execute_process(COMMAND ${CTIL} ${CTIL_OPTS} --eval ${INPUT} ${CMAKE_CURRENT_LIST_DIR}/kanji_reloc.lisp
    WORKING_DIRECTORY "${OUT}" COMMAND_ERROR_IS_FATAL ANY)

# No build-machine font path in the kit binary.
file(STRINGS "${KIT}" path_hits REGEX "openbiosfont|font1\\.raw|font2\\.raw")
if(path_hits)
    message(FATAL_ERROR "PS1 kit binary contains build-machine Kanji font path(s): ${path_hits}")
endif()

# Copy the kit binary alone into a fresh folder and run it from there.
set(moved_dir "${OUT}/moved")
file(REMOVE_RECURSE "${moved_dir}")
file(MAKE_DIRECTORY "${moved_dir}")
get_filename_component(kit_name "${KIT}" NAME)
set(moved_kit "${moved_dir}/${kit_name}")
file(COPY_FILE "${KIT}" "${moved_kit}")

execute_process(COMMAND "${moved_kit}" --headless --deterministic --frames 1 --exe "${OUT}/kanji_reloc.exe"
    WORKING_DIRECTORY "${moved_dir}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
file(WRITE "${OUT}/log.txt" "${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "Moved PS1 kit failed (${rc}), see ${OUT}/log.txt\n${err}")
endif()
if("${out}${err}" MATCHES "is not in this build|does not open")
    message(FATAL_ERROR "Moved PS1 kit reported missing Kanji font, see ${OUT}/log.txt\n${out}${err}")
endif()
if(NOT out MATCHES "KROM2 bfc67266 0fe0")
    message(FATAL_ERROR "Expected charset 2 glyph (KROM2 bfc67266 0fe0) from moved kit, see ${OUT}/log.txt\n${out}")
endif()
if(NOT out MATCHES "KROM3 bfc69d68 7ff8")
    message(FATAL_ERROR "Expected charset 3 glyph (KROM3 bfc69d68 7ff8) from moved kit, see ${OUT}/log.txt\n${out}")
endif()
