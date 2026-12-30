# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_NVGPU_HOST_CLASSES: the tables of the 3D classes of the host's NVIDIA card, and what they load on. A host back
# end that drives such a card (src/hostisa/nvrm) puts them in its list, whether the guest has an NVIDIA GPU or not.
#
# The methods are in gen/ once, as the guest's DEFINE-MX-CLASS forms. xspe_nvgpu_host_class reads a gen/ file and
# writes its 3D form to <build>/gen/nvhost-<table>.lisp as a DEFINE-MX-HOST-CLASS (mxcls.lisp). It is a file of its own
# since a build whose guest is the same GPU loads the gen/ file too, and a file is in a build's list once.

function(xspe_nvgpu_host_class var table)
    set(src ${CMAKE_CURRENT_FUNCTION_LIST_DIR}/gen/${table}.lisp)
    set(out ${CMAKE_BINARY_DIR}/gen/nvhost-${table}.lisp)
    set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS ${src})
    file(READ ${src} text)
    # the header's notice: the comment after the file's first line, up to the package
    string(FIND "${text}" "\n" line)
    string(FIND "${text}" "\n(in-package " pkg)
    string(FIND "${text}" "\n(define-mx-class :3d " at)
    if(line LESS 0 OR pkg LESS 0 OR at LESS pkg)
        message(FATAL_ERROR "${src} has no (define-mx-class :3d ...) form after its IN-PACKAGE")
    endif()
    math(EXPR len "${pkg} - ${line}")
    string(SUBSTRING "${text}" ${line} ${len} notice)
    # the form, up to the next class's
    math(EXPR at "${at} + 1")
    string(SUBSTRING "${text}" ${at} -1 form)
    string(FIND "${form}" "\n(define-mx-class " end)
    string(SUBSTRING "${form}" 0 ${end} form)
    string(LENGTH "(define-mx-class :3d " len)
    string(SUBSTRING "${form}" ${len} -1 form)
    string(CONCAT t ";;;; nvhost-${table}.lisp - the 3D class of gen/${table}.lisp as a host class (written by "
        "src/dev/gpu/nvgpu/hostcls.cmake, do not edit).${notice}\n(in-package :dev.gpu.nvgpu)\n\n"
        "(define-mx-host-class ${form}\n")
    set(old "")
    if(EXISTS ${out})
        file(READ ${out} old)
    endif()
    if(NOT "${old}" STREQUAL "${t}")
        file(WRITE ${out} "${t}")
    endif()
    set(${var} ${out} PARENT_SCOPE)
endfunction()

xspe_nvgpu_host_class(xspe_nvhost_b197 methods)
xspe_nvgpu_host_class(xspe_nvhost_c797 ga10f)
# the LIB package is there because this device's package uses it; the paths are those of the other lists (no ..), so
# that a build that loads a file for the guest too has it once
get_filename_component(xspe_nvhost_src ${CMAKE_CURRENT_LIST_DIR}/../../.. ABSOLUTE)
set(XSPE_NVGPU_HOST_CLASSES
    ${XSPE_CORE_ERRATA}
    ${xspe_nvhost_src}/lib/package.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/package.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/errata.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/mxcls.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/fmtdef.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/gen/formats.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/format.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/gen/sph.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/gen/tex.lisp
    ${xspe_nvhost_b197}
    ${xspe_nvhost_c797}
    ${xspe_nvhost_src}/dev/gpu/nvgpu/fmtname.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/state3d.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/headmap.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/input3d.lisp
    ${xspe_nvhost_src}/dev/gpu/nvgpu/texture3d.lisp)
