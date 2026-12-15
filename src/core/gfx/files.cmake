# SPDX-License-Identifier: GPL-3.0-or-later
# Abstract graphics state and host-agnostic presenter support (README.md).
#
# Package split and load order:
#   - gfx.lisp (package :core) is the canonical abstract graphics state
#     (defgfxstate, defgfxenum, gs, gfx-draw, gfx-clear, gfx-flip); XSPE_CORE
#     loads it here (after core/sigmatch.lisp, before core/callplan.lisp).
#   - gpustate.lisp (package :core) is loaded later in XSPE_CORE (after
#     core/passplan.lisp, before core/bus.lisp) so the cost and pass-planner
#     machinery is already defined.
#   - bufplan.lisp (package :core) and the host-agnostic presenter state files
#     (state.lisp, common.lisp, texcache.lisp, progs.lisp, input.lisp,
#     detilebody.lisp, texdeck.lisp, gputrack.lisp, bake.lisp, line.lisp,
#     noraster.lisp — packages :present and :gputrack) are loaded in exact
#     order by src/present/files.cmake once the active GPU host's package and
#     host definitions are established.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/gfx.lisp)
