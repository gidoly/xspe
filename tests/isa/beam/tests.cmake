# SPDX-License-Identifier: GPL-3.0-or-later
# Erlang BEAM VM (src/isa/beam): opcode table validation (beam_optab), semantic checks
# (beam_sem), and a recursive list/tuple/arithmetic BEAM program under eval & lowered C.

set(beam_t ${CMAKE_CURRENT_LIST_DIR})
xspe_beam_files(beam_l "otp24;otp27")
xspe_eval_test(beam_optab ${XSPE_CORE} ${beam_l} ${beam_t}/optab.lisp)
xspe_eval_test(beam_sem ${XSPE_CORE} ${beam_l} ${beam_t}/sem.lisp)
xspe_eval_test(beam_prog ${XSPE_CORE} ${beam_l} ${beam_t}/prog.lisp ${beam_t}/run.lisp)
xspe_lower_test(beam ${XSPE_CORE} ${beam_l} ${beam_t}/prog.lisp)
