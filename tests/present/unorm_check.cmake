# SPDX-License-Identifier: GPL-3.0-or-later
# Verify gpu.cmake's -DUNORM_TOL=1 pixel-probe comparison helper: exact non-pixel/count lines,
# interior +-1 per-channel tolerance on (x,y) hex pixels, and rejection of endpoint flips or >= 2 diffs.
file(MAKE_DIRECTORY "${OUT}")

function(_run_check name got_text want_text tol want_pass)
    set(gfile "${OUT}/${name}.got")
    set(wfile "${OUT}/${name}.want")
    file(WRITE "${gfile}" "${got_text}")
    file(WRITE "${wfile}" "${want_text}")
    set(args -DCHECK_ONLY=ON -DGOT=${gfile} -DEXPECTED=${wfile})
    if(NOT tol STREQUAL "")
        list(APPEND args -DUNORM_TOL=${tol})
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
endfunction()

set(want_base "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n")

# 1. UNORM_TOL off must reject 0x7F vs 0x80
_run_check(strict_reject_half
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF7FBF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "" FALSE)

# 2. UNORM_TOL=1 must accept interior +-1 (0x7F vs 0x80 and 0x7C vs 0x7D)
_run_check(tol_accept_interior
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF7FBF00\nr1 bottom right, implied (126,62) 7E7D00FF\ncorner (1,1), draw 3 7F000000\n"
    "${want_base}" "1" TRUE)

# 3. Non-pixel count line mismatch must fail even with UNORM_TOL=1
_run_check(tol_reject_count
    "draws 3\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" FALSE)

# 4. Non-coordinate hex line (buf DWORD) mismatch must fail even with UNORM_TOL=1
_run_check(tol_reject_buf
    "draws 2\nbuf 127 DEAD0080\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" FALSE)

# 5. Channel difference >= 2 must fail
_run_check(tol_reject_diff2
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF7EBF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" FALSE)

# 6. Endpoint flip 00<->01 must fail
_run_check(tol_reject_zero_flip
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FF80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80010000\n"
    "${want_base}" "1" FALSE)

# 7. Endpoint flip FE<->FF must fail
_run_check(tol_reject_ff_flip
    "draws 2\nbuf 127 DEAD007F\nmasked half (8,8) FE80BF00\nr1 bottom right, implied (126,62) 7E7C00FF\ncorner (1,1), draw 3 80000000\n"
    "${want_base}" "1" FALSE)

# 8. Extra or missing line must fail
_run_check(tol_reject_line_count
    "${want_base}extra 0\n"
    "${want_base}" "1" FALSE)
