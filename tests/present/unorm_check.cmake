# SPDX-License-Identifier: GPL-3.0-or-later
# Verify gpu.cmake's -DUNORM_TOL=1 pixel-probe comparison helper: exact non-pixel/count lines,
# interior +-1 per-channel tolerance on the (x,y) hex pixel lines UNORM_LINES names (the float-to-UNORM
# conversions), exact on any other, and rejection of endpoint flips or >= 2 diffs.
# Each case also names the text its message must hold: the line refused with both values, or the lines taken.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")

function(_run_check name got_text want_text tol lines want_pass said)
    set(gfile "${OUT}/${name}.got")
    set(wfile "${OUT}/${name}.want")
    file(WRITE "${gfile}" "${got_text}")
    file(WRITE "${wfile}" "${want_text}")
    set(args -DCHECK_ONLY=ON -DGOT=${gfile} -DEXPECTED=${wfile})
    if(NOT tol STREQUAL "")
        list(APPEND args -DUNORM_TOL=${tol})
    endif()
    if(NOT lines STREQUAL "")
        list(APPEND args "-DUNORM_LINES=${lines}")
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} ${args} -P "${GPU_CMAKE}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(want_pass)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "${name}: expected PASS, got rc=${rc}: ${o}${e}")
        endif()
    else()
        if(rc EQUAL 0)
            message(FATAL_ERROR "${name}: expected FAIL, got PASS")
        endif()
    endif()
    # cmake wraps a FATAL_ERROR's text: each run of spaces and line ends read as one space
    string(REGEX REPLACE "[ \n]+" " " flat "${o}${e}")
    string(FIND "${flat}" "${said}" at)
    if(at EQUAL -1)
        message(FATAL_ERROR "${name}: the message does not say '${said}': ${o}${e}")
    endif()
endfunction()

# the three pixel lines of want_base, as a test that computes their colours names them
set(conv "^(masked half|r1 bottom right|corner) ")
set(want_base "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n")

# 1. UNORM_TOL off must reject 0x7F vs 0x80
_run_check(strict_reject_half
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF7FBF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "" "" FALSE
    "line 3: 'masked half (8,8) FF7FBF00', the golden 'masked half (8,8) FF80BF00' (UNORM_TOL is not given")

# 2. UNORM_TOL=1 must accept interior +-1 (0x7F vs 0x80 and 0x7C vs 0x7D)
_run_check(tol_accept_interior
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF7FBF00\nr1 bottom right, implied (126,62) 7E7D00FF\ncorner (1,1), draw 3 7F000000\n"
    "${want_base}" "1" "${conv}" TRUE
    "UNORM_TOL=1 took line 3 FF7FBF00 for FF80BF00, line 4 7E7D00FF for 7E7C00FF, line 5 7F000000 for 80000000")

# 3. Non-pixel count line mismatch must fail even with UNORM_TOL=1
_run_check(tol_reject_count
    "draws 3\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" "${conv}" FALSE "line 1: 'draws 3', the golden 'draws 2': not a pixel line")

# 4. Non-coordinate hex line (buf DWORD) mismatch must fail even with UNORM_TOL=1
_run_check(tol_reject_buf
    "draws 2\nbuf 127 DEAD0080\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" "${conv}" FALSE "line 2: 'buf 127 DEAD0080', the golden 'buf 127 DEAD007F': not a pixel line")

# 5. Channel difference >= 2 must fail
_run_check(tol_reject_diff2
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF7EBF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" "${conv}" FALSE "channel 1 is 0x7E, the golden's 0x80, 2 apart, past UNORM_TOL=1")

# 6. Endpoint flip 00<->01 must fail
_run_check(tol_reject_zero_flip
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80010000\n"
    "${want_base}" "1" "${conv}" FALSE "channel 1 is 0x01, the golden's 0x00: 0x00 and 0xFF are exact")

# 7. Endpoint flip FE<->FF must fail
_run_check(tol_reject_ff_flip
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FE80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" "${conv}" FALSE "channel 0 is 0xFE, the golden's 0xFF: 0x00 and 0xFF are exact")

# 8. Extra or missing line must fail
_run_check(tol_reject_line_count
    "${want_base}extra 0\n"
    "${want_base}" "1" "${conv}" FALSE "the output has 7 lines and the golden 6")

# 9. A +-1 on a pixel line UNORM_LINES does not name (a texel carried through, say) must fail
_run_check(tol_reject_unlisted_line
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 7F000000\n"
    "${want_base}" "1" "^(masked half|r1 bottom right) " FALSE
    "line 5: 'corner (1,1), draw 3 7F000000', the golden 'corner (1,1), draw 3 80000000': not one of UNORM_LINES")

# 10. The same +-1 on a line UNORM_LINES names passes, and is said
_run_check(tol_accept_listed_line
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 7F000000\n"
    "${want_base}" "1" "^(masked half|r1 bottom right|corner) " TRUE "UNORM_TOL=1 took line 5 7F000000 for 80000000")

# 11. UNORM_TOL without UNORM_LINES, and UNORM_LINES without UNORM_TOL, are refused by name
_run_check(tol_without_lines "${want_base}" "${want_base}" "1" "" FALSE "UNORM_TOL=1 is given without UNORM_LINES")
_run_check(lines_without_tol "${want_base}" "${want_base}" "" "${conv}" FALSE "is given without UNORM_TOL")

# 12. ACCEPT=ON writes EXPECTED from GOT and prints "accepted <path>"
set(acc_got "${OUT}/accept_case.got")
set(acc_exp "${OUT}/accept_case.want")
file(WRITE "${acc_got}" "${want_base}")
file(WRITE "${acc_exp}" "TAMPERED\n")
execute_process(COMMAND ${CMAKE_COMMAND} -DCHECK_ONLY=ON -DGOT=${acc_got} -DEXPECTED=${acc_exp} -DACCEPT=ON -P "${GPU_CMAKE}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "accept_case: expected PASS, got rc=${rc}: ${o}${e}")
endif()
file(READ "${acc_exp}" acc_after)
if(NOT acc_after STREQUAL want_base)
    message(FATAL_ERROR "accept_case: EXPECTED was not written with GOT")
endif()
string(FIND "${o}${e}" "accepted ${acc_exp}" at)
if(at EQUAL -1)
    message(FATAL_ERROR "accept_case: output did not say 'accepted ${acc_exp}': ${o}${e}")
endif()
