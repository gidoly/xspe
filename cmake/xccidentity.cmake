# SPDX-License-Identifier: GPL-3.0-or-later
# xccidentity.cmake: query src/core/addrspace.lisp for static xcc identity-map admissibility.
# When (build-identity-admissible-p) is true (plan-map is (:same)) AND the CBC image can be placed
# outside [lo, hi) within cbcaot's current 31-bit *aot-base* range (< 2 GiB), emits:
#   CRSP: -DCTIL_WMEM_IDENTITY_LO=0x<lo>ULL -DCTIL_WMEM_IDENTITY_HI=0x<hi>ULL
#   LRSP: [--base 0x<cbc_base>] --min-base 0x<high_base>
# Otherwise writes empty response files so the kit falls back cleanly to (:base) without colliding
# the CBC image (.data/.bss/ways_in) with [lo, hi).
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
set(probe_lisp "${CRSP}.probe.lisp")
file(WRITE "${probe_lisp}"
"(in-package :core)
(let ((p (build-plan)))
  (when (and p (build-identity-admissible-p))
    (multiple-value-bind (lo hi) (space-guest-va-bounds p)
      (let* ((ip (plan-place p 'image))
             (img (and ip (fourth ip)))
             (img-sz (and ip (third ip)))
             (cbc-lim #x80000000)
             (cbc-base (cond
                         ;; Guest lies entirely above the low CBC image window (#x10000 .. #x10000 + img-sz).
                         ((and lo img-sz (>= lo (+ #x10000 img-sz))) #x10000)
                         ;; Relocate CBC image above guest hi while staying within 31-bit *aot-base*.
                         ((and hi img-sz (< (+ (logand (+ hi #xFFFF) (lognot #xFFFF)) img-sz) cbc-lim))
                          (logand (+ hi #xFFFF) (lognot #xFFFF)))
                         (t nil))))
        (when (and lo hi img (>= img hi) cbc-base)
          (format t \"IDENTITY LO=0x~X HI=0x~X CBC=0x~X BASE=0x~X~%\" lo hi cbc-base img))))))
")
execute_process(COMMAND ${CTIL} --eval ${INPUT} "${probe_lisp}"
    OUTPUT_VARIABLE text ERROR_VARIABLE err RESULT_VARIABLE res)
if(NOT res EQUAL 0)
    message(FATAL_ERROR "xccidentity.cmake: address-space check failed (${res})\n${text}${err}")
endif()
if(text MATCHES "IDENTITY LO=(0x[0-9A-Fa-f]+) HI=(0x[0-9A-Fa-f]+) CBC=(0x[0-9A-Fa-f]+) BASE=(0x[0-9A-Fa-f]+)")
    file(WRITE "${CRSP}" "-DCTIL_WMEM_IDENTITY_LO=${CMAKE_MATCH_1}ULL -DCTIL_WMEM_IDENTITY_HI=${CMAKE_MATCH_2}ULL\n")
    file(WRITE "${LRSP}" "--base ${CMAKE_MATCH_3} --min-base ${CMAKE_MATCH_4}\n")
else()
    file(WRITE "${CRSP}" "")
    file(WRITE "${LRSP}" "")
endif()
