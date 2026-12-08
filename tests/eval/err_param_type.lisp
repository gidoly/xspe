;; SPDX-License-Identifier: GPL-3.0-or-later
;; parameter type declarations are checked on entry (#915)
(defun clamp5 (x) (declare (type (unsigned-byte 5) x)) x)
(format t "ok ~D~%" (clamp5 31))
(clamp5 40)
