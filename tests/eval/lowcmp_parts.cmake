# SPDX-License-Identifier: GPL-3.0-or-later
# eval_lowcmp_parts: per-part lowering cache in tests/lowcmp.cmake (-DPARTS):
# (a) cold run populates ${RUN_CACHE}/parts/*.out and matches expected combined output,
# (b) second run from a different source/include/resolute/output tree sharing RUN_CACHE hits every part,
# (c) editing one part's Lisp input invalidates only that part while the other part still hits,
# (d) editing a header in a -I include directory invalidates both parts cleanly.
# cmake -DCTIL=<ctil> -DCTIL_OPTS=@<rsp> -DPREFIX=<prefix> "-DCC=<cc>" -DRT=<resolute>
#       -DLOWCMP=<lowcmp.cmake> "-DCORE=<src/core files>" -DOUT=<dir> -P lowcmp_parts.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/cache)

set(helper_h_text "#define PART_CAT_(a, b) a##_##b
#define PART_CAT(a, b) PART_CAT_(a, b)
unsigned PART_CAT(CTIL_PREFIX, host_part_helper)(unsigned x);
")
set(helper_c_text "#include \"cfg.h\"
#include \"unix.h\"
unsigned CTIL_N(host_part_helper)(unsigned x) { return x + LOWCMP_PART_TAG; }
")
set(host_text "(in-package :core)
(defhost part-helper ((x u32)) u32 0)
")
set(alpha_text "(in-package :core)
(defun run-alpha ()
  (host-write-string \"alpha=\")
  (host-write-udec (part-helper 10))
  (host-newline)
  nil)
")
set(beta_text "(in-package :core)
(defun run-beta ()
  (host-write-string \"beta=\")
  (host-write-udec (part-helper 20))
  (host-newline)
  nil)
")
set(prog_text "(in-package :core)
(defmacro emit-part-body ()
  (let ((part (%setting \"rec-part\")))
    (cond
      ((string= part \"alpha\") '(run-alpha))
      ((string= part \"beta\") '(run-beta))
      (t (error \"unknown rec-part ~S\" part)))))
(define-entry main \"main\" ()
  (emit-part-body)
  nil)
")

foreach(tree tree_a tree_b)
    file(MAKE_DIRECTORY ${OUT}/${tree}/src ${OUT}/${tree}/inc ${OUT}/${tree}/out)
    file(COPY ${RT} DESTINATION ${OUT}/${tree})
    file(WRITE ${OUT}/${tree}/inc/cfg.h "#define LOWCMP_PART_TAG 7\n")
    file(WRITE ${OUT}/${tree}/src/helper.h "${helper_h_text}")
    file(WRITE ${OUT}/${tree}/src/helper.c "${helper_c_text}")
    file(WRITE ${OUT}/${tree}/src/host_decls.lisp "${host_text}")
    file(WRITE ${OUT}/${tree}/src/part_alpha.lisp "${alpha_text}")
    file(WRITE ${OUT}/${tree}/src/part_beta.lisp "${beta_text}")
    file(WRITE ${OUT}/${tree}/src/prog.lisp "${prog_text}")
endforeach()

file(WRITE ${OUT}/expected_1.out "alpha=17\nbeta=27\n")
file(WRITE ${OUT}/expected_2.out "alpha=17\nbeta=37\n")
file(WRITE ${OUT}/expected_3.out "alpha=19\nbeta=39\n")

function(run_lowcmp tree expected out_var)
    set(src_dir "${OUT}/${tree}/src")
    set(cc_tree ${CC} "-I${OUT}/${tree}/inc")
    set(ctil_opts_arg)
    if(CTIL_OPTS)
        set(ctil_opts_arg "-DCTIL_OPTS=${CTIL_OPTS}")
    endif()
    execute_process(
        COMMAND ${CMAKE_COMMAND}
            -DCTIL=${CTIL}
            ${ctil_opts_arg}
            -DPREFIX=${PREFIX}
            "-DCC=${cc_tree}"
            -DRT=${OUT}/${tree}/resolute
            -DOUT=${OUT}/${tree}/out
            "-DINPUT=${CORE};${src_dir}/helper.h;${src_dir}/helper.c;${src_dir}/host_decls.lisp;${src_dir}/part_alpha.lisp;${src_dir}/part_beta.lisp;${src_dir}/prog.lisp"
            -DNAME=lowcmp_parts
            -DEXPECTED=${expected}
            -DACCEPT=OFF
            -DPARTS=alpha,beta
            -DRUN_CACHE=${OUT}/cache
            -DRUN_CACHE_MAX=64
            -P ${LOWCMP}
        OUTPUT_VARIABLE p_out
        ERROR_VARIABLE p_err
        RESULT_VARIABLE p_rc)
    if(NOT p_rc EQUAL 0)
        message(FATAL_ERROR "${tree} lowcmp.cmake failed (${p_rc}):\n${p_out}\n${p_err}")
    endif()
    set(${out_var} "${p_out}\n${p_err}" PARENT_SCOPE)
endfunction()

# (a) Cold run populates RUN_CACHE/parts/*.out and matches expected combined output
run_lowcmp(tree_a ${OUT}/expected_1.out run_a)
if(run_a MATCHES "lowcmp part [^:]+: run-cache hit")
    message(FATAL_ERROR "cold run unexpectedly reported a part cache hit:\n${run_a}")
endif()
file(GLOB part_outs "${OUT}/cache/parts/*.out")
list(LENGTH part_outs n_outs)
if(NOT n_outs EQUAL 2)
    message(FATAL_ERROR "expected 2 cached part outputs after cold run, got ${n_outs}")
endif()
message("cold run: populated 2 part cache entries")

# (b) Second run from a different source/include/resolute/output tree hits every part
run_lowcmp(tree_b ${OUT}/expected_1.out run_b)
if(NOT run_b MATCHES "lowcmp part alpha: run-cache hit" OR NOT run_b MATCHES "lowcmp part beta: run-cache hit")
    message(FATAL_ERROR "cross-tree warm run missed part cache:\n${run_b}")
endif()
file(GLOB part_outs "${OUT}/cache/parts/*.out")
list(LENGTH part_outs n_outs)
if(NOT n_outs EQUAL 2)
    message(FATAL_ERROR "expected still 2 cached part outputs after cross-tree hit, got ${n_outs}")
endif()
message("cross-tree run: both alpha and beta hit parts cache")

# (c) Editing one part's input invalidates only that part while the other part still hits
string(REPLACE "20" "30" beta_edited "${beta_text}")
file(WRITE ${OUT}/tree_b/src/part_beta.lisp "${beta_edited}")
run_lowcmp(tree_b ${OUT}/expected_2.out run_c)
if(NOT run_c MATCHES "lowcmp part alpha: run-cache hit")
    message(FATAL_ERROR "alpha unexpectedly missed after editing only part_beta.lisp:\n${run_c}")
endif()
if(run_c MATCHES "lowcmp part beta: run-cache hit")
    message(FATAL_ERROR "beta unexpectedly hit after editing part_beta.lisp:\n${run_c}")
endif()
file(GLOB part_outs "${OUT}/cache/parts/*.out")
list(LENGTH part_outs n_outs)
if(NOT n_outs EQUAL 3)
    message(FATAL_ERROR "expected 3 cached part outputs after single-part edit, got ${n_outs}")
endif()
message("single-part edit: alpha hit, beta rebuilt (3 entries)")

# (d) Editing a -I header invalidates both parts cleanly
file(WRITE ${OUT}/tree_b/inc/cfg.h "#define LOWCMP_PART_TAG 9\n")
run_lowcmp(tree_b ${OUT}/expected_3.out run_d)
if(run_d MATCHES "lowcmp part [^:]+: run-cache hit")
    message(FATAL_ERROR "parts unexpectedly hit after editing cfg.h:\n${run_d}")
endif()
file(GLOB part_outs "${OUT}/cache/parts/*.out")
list(LENGTH part_outs n_outs)
if(NOT n_outs EQUAL 5)
    message(FATAL_ERROR "expected 5 cached part outputs after cfg.h edit, got ${n_outs}")
endif()
message("header edit: both parts invalidated cleanly (5 entries)")
