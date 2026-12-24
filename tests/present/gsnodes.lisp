;;;; gsnodes.lisp - the nodes of the PS2 GS's rows and pixels, as a kit's build writes them (cmake/kit.cmake), for the tests of its hosts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)
(dump-pixel-nodes 'core::gs-gs-row-nodes 'isa.gs::gs-row)
(dump-pixel-nodes 'core::gs-gs-pixel-nodes 'isa.gs::gs-pixel)
