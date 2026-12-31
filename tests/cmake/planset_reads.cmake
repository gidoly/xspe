# SPDX-License-Identifier: GPL-3.0-or-later
# Plan-set content matching via reads.tsv (cmake/planset.cmake, #6197):
#   a. A squashed/unrelated branch set whose reads.tsv hashes match the current tree is chosen over an older ancestor.
#   b. An unrelated branch set whose reads.tsv has a different file hash is rejected.
#   c. When no set's reads.tsv matches, selection falls back to the nearest ancestor of HEAD.
#   cmake -DSRC=<source> -DOUT=<folder> -P planset_reads.cmake
cmake_minimum_required(VERSION 3.28)
if(STEP)
    set(CMAKE_BINARY_DIR ${OUT}/build)
    set(PROJECT_SOURCE_DIR ${OUT}/tree)
    set(XSPE_GEN_DIR ${OUT}/build/gen)
    set(XSPE_MACHINE m)
    set(XSPE_MODE hle)
    set(xspe_x86_level_3 avx2)
    set(xspe_x86_level_4 avx2 avx512f)
    set(xspe_search_cache ${OUT}/cache)
    set(xspe_ctil_rsp_text "--set \"a=b\"\n")
    if(NOT DEFINED xspe_plan_set_judges)
        set(xspe_plan_set_judges ${OUT}/tree/src/tiles.lisp ${OUT}/tree/src/ctil.lisp)
        if(NEW_JUDGE)
            list(APPEND xspe_plan_set_judges ${OUT}/tree/src/newjudge.lisp)
        endif()
        if(NORM_JUDGES)
            set(xspe_plan_set_judges src/tiles.lisp ${OUT}/tree/src/../src/ctil.lisp)
        endif()
        set(xspe_plan_set_guests ${OUT}/tree/src/guest.lisp)
    endif()
    include(${SRC}/cmake/planset.cmake)
    return()
endif()

file(REMOVE_RECURSE ${OUT})
find_package(Git REQUIRED)
function(git)
    execute_process(COMMAND ${GIT_EXECUTABLE} -C ${OUT}/tree -c user.name=t -c user.email=t@t -c commit.gpgsign=false ${ARGN}
        OUTPUT_VARIABLE out OUTPUT_STRIP_TRAILING_WHITESPACE COMMAND_ERROR_IS_FATAL ANY)
    set(out "${out}" PARENT_SCOPE)
endfunction()

# build a small git tree with three ancestor commits on main plus an unrelated branch commit
file(WRITE ${OUT}/tree/src/tiles.lisp "v1\n")
file(WRITE ${OUT}/tree/src/guest.lisp "g1\n")
file(WRITE ${OUT}/tree/src/ctil.lisp "c1\n")
file(WRITE ${OUT}/tree/src/notes.txt "n1\n")
git(init -q)
git(add -A)
git(commit -q -m old)
git(rev-parse HEAD)
set(c_old ${out})

file(WRITE ${OUT}/tree/src/tiles.lisp "v2\n")
git(commit -q -a -m mid)
git(rev-parse HEAD)
set(c_mid ${out})

file(WRITE ${OUT}/tree/src/guest.lisp "g2\n")
git(commit -q -a -m head)
git(rev-parse HEAD)
set(c_head ${out})
git(update-ref refs/remotes/origin/main HEAD)

# unrelated branch commit (not an ancestor of HEAD) whose searched files match HEAD
git(checkout -q --orphan grp)
file(WRITE ${OUT}/tree/src/notes.txt "n2\n")
git(add -A)
git(commit -q -m grp)
git(rev-parse HEAD)
set(c_grp ${out})
git(checkout -q -f ${c_head})

set(url file://${OUT}/release)
if(CMAKE_HOST_WIN32)
    set(url file:///${OUT}/release)
endif()
set(index ${OUT}/release/plan-sets/index.tsv)
set(reads ${OUT}/release/plan-sets/reads.tsv)

function(publish commit name)
    file(MAKE_DIRECTORY ${OUT}/release/plans-${commit} ${OUT}/files ${OUT}/release/plan-sets)
    file(GLOB old_files ${OUT}/files/*)
    if(old_files)
        file(REMOVE ${old_files})
    endif()
    foreach(f ${ARGN})
        file(WRITE ${OUT}/files/${f} [[(((ISA.M::ADD (1 ((:CALL ISA.M::F "f" 16))))) (ISA.M::SUB "no"))]])
    endforeach()
    set(a ${OUT}/release/plans-${commit}/${name}.tar.xz)
    execute_process(COMMAND ${CMAKE_COMMAND} -E tar cJf ${a} ${ARGN} WORKING_DIRECTORY ${OUT}/files COMMAND_ERROR_IS_FATAL ANY)
    file(SHA256 ${a} sha)
    file(SIZE ${a} size)
    file(APPEND ${index} "${commit}\t${name}\t${sha}\t${size}\n")
endfunction()

function(configure_check what clean)
    if(clean)
        file(REMOVE_RECURSE ${OUT}/build)
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} -DSTEP=1 -DSRC=${SRC} -DOUT=${OUT} -DXSPE_PLAN_SET_URL=${url} ${ARGN}
        -P ${CMAKE_CURRENT_FUNCTION_LIST_FILE} OUTPUT_VARIABLE out ERROR_VARIABLE out RESULT_VARIABLE rc)
    if(rc)
        message(FATAL_ERROR "${what}: configure exited ${rc}:\n${out}")
    endif()
    set(cfg_out "${out}" PARENT_SCOPE)
endfunction()

function(expect_substr what text substr)
    string(FIND "${text}" "${substr}" at)
    if(at LESS 0)
        message(FATAL_ERROR "${what}: expected \"${substr}\" in:\n${text}")
    endif()
endfunction()

function(expect_not_substr what text substr)
    string(FIND "${text}" "${substr}" at)
    if(at GREATER_EQUAL 0)
        message(FATAL_ERROR "${what}: did not expect \"${substr}\" in:\n${text}")
    endif()
endfunction()

function(step what expect_text set)
    execute_process(COMMAND ${CMAKE_COMMAND} -DVARS=${OUT}/build/gen/planset-vars.cmake -P ${SRC}/cmake/plansetuse.cmake
        OUTPUT_VARIABLE out ERROR_VARIABLE out RESULT_VARIABLE rc)
    if(rc)
        message(FATAL_ERROR "${what}: plansetuse exited ${rc}:\n${out}")
    endif()
    if(expect_text)
        expect_substr("${what}" "${out}" "${expect_text}")
    elseif(NOT out STREQUAL "")
        message(FATAL_ERROR "${what}: expected empty output, got:\n${out}")
    endif()
    file(READ ${OUT}/build/ctilp.rsp rsp)
    file(READ ${OUT}/build/gen/planset.lisp lisp)
    if(set)
        set(wrsp "--set \"a=b\"\n--set \"plan-set=${OUT}/cache/plan-sets/${set}\"\n")
        if(set MATCHES "-x86-64-v3-")
            string(APPEND wrsp "--set \"plan-set-features=avx2\"\n")
        elseif(set MATCHES "-x86-64-v4-")
            string(APPEND wrsp "--set \"plan-set-features=avx2 avx512f\"\n")
        endif()
        if(ARGN)
            string(APPEND wrsp "--set \"plan-set-drop-refusals=1\"\n")
        endif()
        set(wlisp ":name \"${set}\")")
    else()
        set(wrsp "--set \"a=b\"\n")
        set(wlisp ":name nil)")
    endif()
    string(FIND "${lisp}" "${wlisp}" at)
    if(NOT rsp STREQUAL wrsp OR at LESS 0)
        message(FATAL_ERROR "${what}: wanted ${wrsp}and ${wlisp}, got:\n${rsp}${lisp}")
    endif()
endfunction()

file(SHA256 ${OUT}/tree/src/tiles.lisp h_tiles)
file(SHA256 ${OUT}/tree/src/guest.lisp h_guest)
file(SHA256 ${OUT}/tree/src/ctil.lisp h_ctil)

set(c_bad1 aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa)
set(c_bad2 bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb)
set(c_sq1  cccccccccccccccccccccccccccccccccccccccc)
set(c_sq2  dddddddddddddddddddddddddddddddddddddddd)
string(SUBSTRING ${c_mid} 0 9 s_mid)
string(SUBSTRING ${c_bad1} 0 9 s_bad1)
string(SUBSTRING ${c_bad2} 0 9 s_bad2)
string(SUBSTRING ${c_sq1} 0 9 s_sq1)
string(SUBSTRING ${c_sq2} 0 9 s_sq2)
string(SUBSTRING ${c_grp} 0 9 s_grp)

set(v3 -DXSPE_CPU_LEVEL=x86-64-v3)
set(v4 -DXSPE_CPU_LEVEL=x86-64-v4)

# 1. Fallback to nearest ancestor when an unrelated branch's reads.tsv hash differs
publish(${c_old}  m-hle-x86-64-v3 a.lisp)
publish(${c_mid}  m-hle-x86-64-v3 a.lisp b.lisp)
publish(${c_bad1} m-hle-x86-64-v3 a.lisp b.lisp c.lisp)
file(WRITE ${reads}
    "m-hle-x86-64-v3\t# ${c_bad1}\n"
    "m-hle-x86-64-v3\tsrc/tiles.lisp\t0000000000000000000000000000000000000000000000000000000000000000\n"
    "m-hle-x86-64-v3\tsrc/guest.lisp\t${h_guest}\n"
    "m-hle-x86-64-v3\tsrc/ctil.lisp\t${h_ctil}\n")
configure_check("case c: reject mismatching branch, fall back to nearest ancestor" TRUE ${v3})
expect_substr("case c" "${cfg_out}" "m-hle-x86-64-v3-${s_mid}, the plans of 2 searches")
expect_substr("case c" "${cfg_out}" "1 commit behind this tree")
expect_substr("case c" "${cfg_out}" "files differ (fallback)")
expect_substr("case c" "${cfg_out}" "src/guest.lisp changed since")
expect_not_substr("case c" "${cfg_out}" "${s_bad1}")
file(READ ${OUT}/build/ctilp.rsp rsp_c)
expect_substr("case c rsp features" "${rsp_c}" "--set \"plan-set-features=avx2\"")
expect_substr("case c rsp drop-refusals" "${rsp_c}" "--set \"plan-set-drop-refusals=1\"")
message(STATUS "ok case c: mismatched unrelated branch rejected, fell back to nearest ancestor with drop-refusals")

# 2. Unrelated branch with different hash and no ancestor -> rejected as content match, falls back with files differ
publish(${c_bad2} m-hle-x86-64-v4 a.lisp)
file(APPEND ${reads}
    "m-hle-x86-64-v4\t# ${c_bad2}\n"
    "m-hle-x86-64-v4\tsrc/tiles.lisp\t${h_tiles}\n"
    "m-hle-x86-64-v4\tsrc/ctil.lisp\tffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff\n")
configure_check("case b: unrelated branch hash mismatch with no ancestor" TRUE ${v4})
expect_substr("case b" "${cfg_out}" "m-hle-x86-64-v4-${s_bad2}")
expect_substr("case b" "${cfg_out}" "branch/group commit")
expect_substr("case b" "${cfg_out}" "files differ (fallback)")
file(READ ${OUT}/build/ctilp.rsp rsp_b)
expect_substr("case b rsp features" "${rsp_b}" "--set \"plan-set-features=avx2 avx512f\"")
message(STATUS "ok case b: unrelated branch hash mismatch flagged as files differ (fallback) with v4 features")

# 3. Squashed/unrelated branch set with matching reads.tsv hashes -> chosen over older ancestor
publish(${c_sq1} m-hle-x86-64-v3 a.lisp b.lisp c.lisp)
file(WRITE ${reads}
    "m-hle-x86-64-v3\t# ${c_sq1}\n"
    "m-hle-x86-64-v3\tsrc/tiles.lisp\t${h_tiles}\n"
    "m-hle-x86-64-v3\tsrc/guest.lisp\t${h_guest}\n"
    "m-hle-x86-64-v3\tsrc/ctil.lisp\t${h_ctil}\n")
configure_check("case a: squashed matching set chosen over older ancestor" TRUE ${v3})
expect_substr("case a" "${cfg_out}" "m-hle-x86-64-v3-${s_sq1}, the plans of 3 searches")
expect_substr("case a" "${cfg_out}" "branch/group commit, files match")
expect_not_substr("case a" "${cfg_out}" "${s_mid}")
step("case a build step accepts squashed match" "" m-hle-x86-64-v3-${s_sq1})

# Cached re-configure (same build dir, no network) keeps the squashed set and status
file(RENAME ${OUT}/release ${OUT}/away)
configure_check("case a cached reconfigure offline" FALSE ${v3})
expect_substr("case a cached" "${cfg_out}" "m-hle-x86-64-v3-${s_sq1}, the plans of 3 searches")
expect_substr("case a cached" "${cfg_out}" "branch/group commit, files match")
file(RENAME ${OUT}/away ${OUT}/release)

# Editing a judge file drops the squashed set at build time; restoring brings it back
file(WRITE ${OUT}/tree/src/tiles.lisp "edited\n")
step("case a judge edit drops set" "none now, every plan is searched here: src/tiles.lisp:" "")
file(WRITE ${OUT}/tree/src/tiles.lisp "v2\n")
step("case a judge restored" "" m-hle-x86-64-v3-${s_sq1})
message(STATUS "ok case a: squashed matching branch chosen over ancestor and respected at build time")

# 4. Newest matching set wins when multiple matching sets exist
publish(${c_sq2} m-hle-x86-64-v3 a.lisp b.lisp c.lisp d.lisp)
file(APPEND ${reads}
    "m-hle-x86-64-v3\t# ${c_sq2}\n"
    "m-hle-x86-64-v3\tsrc/tiles.lisp\t${h_tiles}\n"
    "m-hle-x86-64-v3\tsrc/guest.lisp\t${h_guest}\n"
    "m-hle-x86-64-v3\tsrc/ctil.lisp\t${h_ctil}\n")
configure_check("newest matching set wins" TRUE ${v3})
expect_substr("newest match" "${cfg_out}" "m-hle-x86-64-v3-${s_sq2}, the plans of 4 searches")
expect_substr("newest match" "${cfg_out}" "branch/group commit, files match")
message(STATUS "ok newest matching set wins")

# 5. 2-column reads.tsv (without sha256) matches a local non-ancestor branch commit via git
publish(${c_grp} m-hle-x86-64-v4 a.lisp b.lisp)
file(WRITE ${reads}
    "m-hle-x86-64-v4\t# ${c_grp}\n"
    "m-hle-x86-64-v4\tsrc/tiles.lisp\n"
    "m-hle-x86-64-v4\tsrc/guest.lisp\n"
    "m-hle-x86-64-v4\tsrc/ctil.lisp\n")
configure_check("2-col reads.tsv matches local group commit" TRUE ${v4})
expect_substr("2-col match" "${cfg_out}" "m-hle-x86-64-v4-${s_grp}, the plans of 2 searches")
expect_substr("2-col match" "${cfg_out}" "branch/group commit, files match")
message(STATUS "ok 2-col reads.tsv matches local non-ancestor branch commit")

# 5b. Normalized/relative judge paths in xspe_plan_set_judges still match reads.tsv entries
configure_check("normalized judge paths match reads.tsv" TRUE ${v4} -DNORM_JUDGES=1)
expect_substr("norm judges match" "${cfg_out}" "m-hle-x86-64-v4-${s_grp}, the plans of 2 searches")
expect_substr("norm judges match" "${cfg_out}" "branch/group commit, files match")
message(STATUS "ok normalized/relative judge paths match reads.tsv")

# 6. Malformed 3rd column (tab with empty / - / non-hex / short-hex) MUST NOT match even when commit is a matching git commit
foreach(bad_col IN ITEMS "" "-" "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz" "deadbeef")
    file(WRITE ${reads}
        "m-hle-x86-64-v4\t# ${c_grp}\n"
        "m-hle-x86-64-v4\tsrc/tiles.lisp\t${bad_col}\n"
        "m-hle-x86-64-v4\tsrc/guest.lisp\n"
        "m-hle-x86-64-v4\tsrc/ctil.lisp\n")
    configure_check("malformed 3rd col (${bad_col}) rejected" TRUE ${v4})
    expect_substr("malformed 3rd col (${bad_col})" "${cfg_out}" "files differ (fallback)")
    expect_not_substr("malformed 3rd col (${bad_col})" "${cfg_out}" "branch/group commit, files match")
endforeach()
message(STATUS "ok malformed 3rd column (empty, -, non-hex, short-hex) rejected")

# 7. Truncated section missing an existing judge or guest file MUST NOT match
file(WRITE ${reads}
    "m-hle-x86-64-v3\t# ${c_sq2}\n"
    "m-hle-x86-64-v3\tsrc/tiles.lisp\t${h_tiles}\n"
    "m-hle-x86-64-v3\tsrc/guest.lisp\t${h_guest}\n")
configure_check("truncated 3-col missing judge rejected" TRUE ${v3})
expect_substr("truncated missing judge" "${cfg_out}" "m-hle-x86-64-v3-${s_mid}")
expect_substr("truncated missing judge" "${cfg_out}" "files differ (fallback)")
expect_not_substr("truncated missing judge" "${cfg_out}" "${s_sq2}")

file(WRITE ${reads}
    "m-hle-x86-64-v3\t# ${c_sq2}\n"
    "m-hle-x86-64-v3\tsrc/tiles.lisp\t${h_tiles}\n"
    "m-hle-x86-64-v3\tsrc/ctil.lisp\t${h_ctil}\n")
configure_check("truncated 3-col missing guest rejected" TRUE ${v3})
expect_substr("truncated missing guest" "${cfg_out}" "m-hle-x86-64-v3-${s_mid}")
expect_substr("truncated missing guest" "${cfg_out}" "files differ (fallback)")
expect_not_substr("truncated missing guest" "${cfg_out}" "${s_sq2}")

file(WRITE ${reads}
    "m-hle-x86-64-v4\t# ${c_grp}\n"
    "m-hle-x86-64-v4\tsrc/tiles.lisp\n"
    "m-hle-x86-64-v4\tsrc/ctil.lisp\n")
configure_check("truncated 2-col missing guest rejected" TRUE ${v4})
expect_substr("truncated 2-col missing guest" "${cfg_out}" "files differ (fallback)")
expect_not_substr("truncated 2-col missing guest" "${cfg_out}" "branch/group commit, files match")
message(STATUS "ok truncated sections missing judge or guest rejected")

# 8. Missing reads.tsv logs "no reads.tsv" in configure status
file(REMOVE ${reads})
configure_check("missing reads.tsv logs no reads.tsv" TRUE ${v3})
expect_substr("missing reads.tsv" "${cfg_out}" "m-hle-x86-64-v3-${s_mid}")
expect_substr("missing reads.tsv" "${cfg_out}" "no reads.tsv")
message(STATUS "ok missing reads.tsv logged clearly")

# 9. 3-col section when a new judge file exists in the tree (committed on branch, then on main) MUST NOT match
file(WRITE ${OUT}/tree/src/newjudge.lisp "nj1\n")
git(add src/newjudge.lisp)
git(commit -q -m "add new judge")
file(WRITE ${reads}
    "m-hle-x86-64-v3\t# ${c_sq2}\n"
    "m-hle-x86-64-v3\tsrc/tiles.lisp\t${h_tiles}\n"
    "m-hle-x86-64-v3\tsrc/guest.lisp\t${h_guest}\n"
    "m-hle-x86-64-v3\tsrc/ctil.lisp\t${h_ctil}\n")
configure_check("new judge file on branch rejects old 3-col reads.tsv" TRUE ${v3} -DNEW_JUDGE=1)
expect_substr("new judge on branch" "${cfg_out}" "none, every plan is searched here: src/newjudge.lisp")
expect_not_substr("new judge on branch" "${cfg_out}" "${s_sq2}")

git(update-ref refs/remotes/origin/main HEAD)
configure_check("new judge file on main drops stale fallback ancestor" TRUE ${v3} -DNEW_JUDGE=1)
expect_substr("new judge on main" "${cfg_out}" "none, every plan is searched here: src/newjudge.lisp changed since ${s_mid}, so every plan is searched here")
expect_not_substr("new judge on main" "${cfg_out}" "${s_mid}, the plans of")
expect_not_substr("new judge on main" "${cfg_out}" "${s_sq2}")
message(STATUS "ok new committed judge file (branch and main) rejects 3-col section and drops stale ancestor")
