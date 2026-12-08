;; SPDX-License-Identifier: GPL-3.0-or-later
;; THE checks its value(s) against the declared type (#915)
(format t "ok ~D~%" (the (unsigned-byte 5) 31))
(the (signed-byte 32) (expt 2 40))
