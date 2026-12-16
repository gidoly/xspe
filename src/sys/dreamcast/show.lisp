;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(define-picture-show dreamcast-show
    (dreamcast-size)
    (x y)
    (logior (ash (screen-pixel x y) 8) #xFF))
