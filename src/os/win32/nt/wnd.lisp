;;;; wnd.lisp - windows and classes: the class table, the window table, and the window calls' bodies
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The user side of win32u, from Wine 27c3907d5438 (dlls/win32u/class.c, window.c, sysparams.c, input.c; facts
;;;; only: the code is ours). A class is made by NtUserRegisterClassExWOW and found by its name (or its integral
;;;; atom) and its instance. A window is made by NtUserCreateWindowEx: of a class, under a parent (the desktop
;;;; when none), with a rectangle, a style, a text and extra bytes. The first top-level window shown is host
;;;; window 0 (src/lib/window.lisp): it opens at its logical client size, takes its title, and the client size
;;;; and the DPI come back from HOST-WIN-GET.
;;;;
;;;; Handles: window slot S is the HWND (2 * S) + 20h, the server's user handle with generation 0
;;;; ([WINESRC] server/user.c, entry_to_handle; FIRST_USER_HANDLE 0x20 in include/wine/server_protocol.h). The
;;;; desktop is slot 0. Its class and window are made by WND-RESET (Wine's register_desktop_class, of init_user).
;;;;
;;;; The window procedure is not called: there is no user callback yet (KiUserCallbackDispatcher). Where Wine
;;;; sends a message to it, the call takes the value Wine's default gives (TRUE for WM_NCCREATE, 0 for
;;;; WM_CREATE: continue) and goes on. Each such gap is said once (WND-GAP). The gaps not made, named the same way:
;;;; the non-client area and the track sizes, the minimised and maximised states, the z order, the activation,
;;;; the builtin classes, the message-only windows, the menus, the icons, the monitors' DPI, the work area.
;;;;
;;;; The last error (Wine's RtlSetLastWin32Error) is kept in WND-LAST-ERROR; the lead writes it to the TEB's
;;;; LastErrorValue (x64 offset 68h, [WINESRC] include/winternl.h, TEB).

(in-package :os.win32)

;;; ---- the sizes and the constants ------------------------------------------------------------------------

(defconstant +wnd-class-max+ 128)
(defconstant +wnd-max+ 256)
(defconstant +wnd-name-max+ 256)      ; a class name's UTF-16 units: MAX_ATOM_LEN (255) and its NUL ([WINESRC] dlls/win32u/class.c)
(defconstant +wnd-text-max+ 256)      ; a window's text in UTF-16 units; a longer text is cut and said
(defconstant +wnd-extra-max+ 40)      ; extra bytes of a window and of a class; class.c warns above 40, this refuses above
(defconstant +wnd-procs+ 17)          ; NTUSER_NB_PROCS ([WINESRC] include/ntuser.h, enum ntuser_client_procs)
(defconstant +wnd-workers+ 11)        ; NTUSER_NB_WORKERS ([WINESRC] include/ntuser.h)
(defconstant +wnd-atom-base+ #xC000)  ; a class's atom: this plus its slot (xspe's choice; the server's atoms are not read)
(defconstant +wnd-desktop+ #x20)      ; the desktop window's HWND (slot 0)
(defconstant +wnd-gaps+ 32)

;; [WINESRC] include/winerror.h (facts)
(defconstant +wnd-err-insufficient-buffer+ 122)
(defconstant +wnd-err-call-not-implemented+ 120)
(defconstant +wnd-err-tlw-with-wschild+ 1406)
(defconstant +wnd-err-cannot-find-class+ 1407)
(defconstant +wnd-err-class-already-exists+ 1410)
(defconstant +wnd-err-class-does-not-exist+ 1411)
(defconstant +wnd-err-class-has-windows+ 1412)
(defconstant +wnd-err-invalid-index+ 1413)
(defconstant +wnd-err-invalid-window-handle+ 1400)
(defconstant +wnd-err-access-denied+ 5)
(defconstant +wnd-err-invalid-parameter+ 87)
(defconstant +wnd-err-bad-arguments+ 160)
(defconstant +wnd-err-invalid-address+ 487)
(defconstant +wnd-err-not-enough-memory+ 8)

;; [WINESRC] include/winuser.rh (facts): the window styles, the show commands, the SWP flags, GWL/GWLP, GA
(defconstant +wnd-ws-popup+ #x80000000)
(defconstant +wnd-ws-child+ #x40000000)
(defconstant +wnd-ws-minimize+ #x20000000)
(defconstant +wnd-ws-visible+ #x10000000)
(defconstant +wnd-ws-maximize+ #x01000000)
(defconstant +wnd-ws-clipsiblings+ #x04000000)
(defconstant +wnd-ws-clipchildren+ #x02000000)
(defconstant +wnd-ws-border+ #x00800000)
(defconstant +wnd-ws-dlgframe+ #x00400000)
(defconstant +wnd-ws-thickframe+ #x00040000)
(defconstant +wnd-ws-sysmenu+ #x00080000)
(defconstant +wnd-ws-caption+ (logior #x00800000 #x00400000))   ; WS_CAPTION = WS_BORDER | WS_DLGFRAME
(defconstant +wnd-ws-ex-windowedge+ #x00000100)
(defconstant +wnd-ws-ex-topmost+ #x00000008)
(defconstant +wnd-ws-ex-layered+ #x00080000)
(defconstant +wnd-cs-globalclass+ #x00004000)
(defconstant +wnd-cw-usedefault+ #x80000000)                   ; CW_USEDEFAULT ((INT)0x80000000)
(defconstant +wnd-sw-hide+ 0)
(defconstant +wnd-sw-shownormal+ 1)
(defconstant +wnd-sw-showminimized+ 2)
(defconstant +wnd-sw-showmaximized+ 3)
(defconstant +wnd-sw-shownoactivate+ 4)
(defconstant +wnd-sw-show+ 5)
(defconstant +wnd-sw-minimize+ 6)
(defconstant +wnd-sw-showminnoactive+ 7)
(defconstant +wnd-sw-showna+ 8)
(defconstant +wnd-sw-restore+ 9)
(defconstant +wnd-sw-showdefault+ 10)
(defconstant +wnd-sw-forceminimize+ 11)
(defconstant +wnd-swp-nosize+ 1)
(defconstant +wnd-swp-nomove+ 2)
(defconstant +wnd-swp-nozorder+ 4)
(defconstant +wnd-swp-noactivate+ 16)
(defconstant +wnd-swp-hidewindow+ #x80)
(defconstant +wnd-swp-showwindow+ #x40)
(defconstant +wnd-gwl-style+ -16)
(defconstant +wnd-gwl-exstyle+ -20)
(defconstant +wnd-gwlp-userdata+ -21)
(defconstant +wnd-gwlp-id+ -12)
(defconstant +wnd-gwlp-hwndparent+ -8)
(defconstant +wnd-gwlp-hinstance+ -6)
(defconstant +wnd-gwlp-wndproc+ -4)
(defconstant +wnd-ga-parent+ 1)
(defconstant +wnd-ga-root+ 2)
(defconstant +wnd-ga-rootowner+ 3)

;; the DPI awareness contexts ([WINESRC] include/ntuser.h, MAKE_NTUSER_DPI_CONTEXT(awareness, version, dpi, flags)):
;; the awareness values are PROCESS_DPI_AWARENESS: unaware 0 ([WINESRC] include/windef.h, DPI_AWARENESS_UNAWARE),
;; system aware 1 and per-monitor aware 2 (*(unverified)*: the Microsoft PROCESS_DPI_AWARENESS values)
(defconstant +wnd-dpi-unaware+ #x6010)     ; MAKE(0, 1, USER_DEFAULT_SCREEN_DPI 96, 0)
(defconstant +wnd-dpi-aware-system+ 1)
(defconstant +wnd-dpi-aware-monitor+ 2)
(defconstant +wnd-dpi-default+ 96)         ; USER_DEFAULT_SCREEN_DPI ([WINESRC] include/winuser.h)

;; the gaps, said once each (WND-GAP)
(defconstant +wnd-g-init+ 0)
(defconstant +wnd-g-class-builtin+ 1)
(defconstant +wnd-g-class-small-icon+ 2)
(defconstant +wnd-g-class-integral+ 3)
(defconstant +wnd-g-class-extra+ 4)
(defconstant +wnd-g-create-proc+ 5)
(defconstant +wnd-g-create-nc+ 6)
(defconstant +wnd-g-create-work+ 7)
(defconstant +wnd-g-create-msg+ 8)
(defconstant +wnd-g-create-text+ 9)
(defconstant +wnd-g-create-class+ 10)
(defconstant +wnd-g-show-minmax+ 11)
(defconstant +wnd-g-show-proc+ 12)
(defconstant +wnd-g-show-host+ 13)
(defconstant +wnd-g-show-refused+ 14)
(defconstant +wnd-g-hide+ 15)
(defconstant +wnd-g-destroy-proc+ 16)
(defconstant +wnd-g-zorder+ 17)
(defconstant +wnd-g-setpos-proc+ 18)
(defconstant +wnd-g-repaint+ 19)
(defconstant +wnd-g-long-proc+ 20)
(defconstant +wnd-g-long-parent+ 21)
(defconstant +wnd-g-focus-proc+ 22)
(defconstant +wnd-g-active-proc+ 23)
(defconstant +wnd-g-foreground+ 24)
(defconstant +wnd-g-dpi-monitor+ 25)
(defconstant +wnd-g-dpi-system+ 26)
(defconstant +wnd-g-screen+ 27)
(defconstant +wnd-g-text+ 28)

;;; ---- the state ------------------------------------------------------------------------------------------

;; the classes: each in use (USED), its atom, its name (NAME-LEN units, NAME-OFFSET units of its version prefix),
;; its style, its extra bytes, its instance, its window procedure, its icons, cursor, background, menu names
;; (one client_menu_name pointer: user32's block of the wide name and the ANSI name, [WINE1123] dlls/user32/class.c,
;; alloc_menu_nameW), whether it is local, and the windows made of it (REFS)
(declaim (type (simple-array u8 (#.+wnd-class-max+)) *wc-used* *wc-local*)
         (type (simple-array u32 (#.+wnd-class-max+)) *wc-atom* *wc-name-len* *wc-name-offset* *wc-style*
               *wc-cls-extra* *wc-win-extra* *wc-refs*)
         (type (simple-array u64 (#.+wnd-class-max+)) *wc-instance* *wc-proc* *wc-icon* *wc-icon-sm* *wc-cursor*
               *wc-bg* *wc-menu*)
         (type (simple-array u16 (#.(* +wnd-class-max+ +wnd-name-max+))) *wc-name*))
(defparameter *wc-used* (make-array +wnd-class-max+ :element-type 'u8 :initial-element 0))
(defparameter *wc-local* (make-array +wnd-class-max+ :element-type 'u8 :initial-element 0))
(defparameter *wc-atom* (make-array +wnd-class-max+ :element-type 'u32 :initial-element 0))
(defparameter *wc-name-len* (make-array +wnd-class-max+ :element-type 'u32 :initial-element 0))
(defparameter *wc-name-offset* (make-array +wnd-class-max+ :element-type 'u32 :initial-element 0))
(defparameter *wc-style* (make-array +wnd-class-max+ :element-type 'u32 :initial-element 0))
(defparameter *wc-cls-extra* (make-array +wnd-class-max+ :element-type 'u32 :initial-element 0))
(defparameter *wc-win-extra* (make-array +wnd-class-max+ :element-type 'u32 :initial-element 0))
(defparameter *wc-refs* (make-array +wnd-class-max+ :element-type 'u32 :initial-element 0))
(defparameter *wc-instance* (make-array +wnd-class-max+ :element-type 'u64 :initial-element 0))
(defparameter *wc-proc* (make-array +wnd-class-max+ :element-type 'u64 :initial-element 0))
(defparameter *wc-icon* (make-array +wnd-class-max+ :element-type 'u64 :initial-element 0))
(defparameter *wc-icon-sm* (make-array +wnd-class-max+ :element-type 'u64 :initial-element 0))
(defparameter *wc-cursor* (make-array +wnd-class-max+ :element-type 'u64 :initial-element 0))
(defparameter *wc-bg* (make-array +wnd-class-max+ :element-type 'u64 :initial-element 0))
(defparameter *wc-menu* (make-array +wnd-class-max+ :element-type 'u64 :initial-element 0))
(defparameter *wc-name* (make-array (* +wnd-class-max+ +wnd-name-max+) :element-type 'u16 :initial-element 0))

;; the windows: each in use (USED), host window 0 (HOST), its class slot, style (without WS_VISIBLE, which is the
;; visible bit below), extended style, parent and owner (HWNDs), menu, instance, window procedure, user data, id,
;; its rectangle (LEFT TOP RIGHT BOTTOM: the window's, the client's is the same), whether ANSI, its extra bytes
;; (EXTRA-N of them), its text (TEXT-LEN units)
(declaim (type (simple-array u8 (#.+wnd-max+)) *wn-used* *wn-host* *wn-ansi*)
         (type (simple-array u32 (#.+wnd-max+)) *wn-class* *wn-style* *wn-exstyle* *wn-extra-n* *wn-text-len*)
         (type (simple-array u64 (#.+wnd-max+)) *wn-parent* *wn-owner* *wn-menu* *wn-instance* *wn-proc*
               *wn-user* *wn-id*)
         (type (simple-array s32 (#.+wnd-max+)) *wn-left* *wn-top* *wn-right* *wn-bottom*)
         (type (simple-array u16 (#.(* +wnd-max+ +wnd-text-max+))) *wn-text*)
         (type (simple-array u8 (#.(* +wnd-max+ +wnd-extra-max+))) *wn-extra*))
(defparameter *wn-used* (make-array +wnd-max+ :element-type 'u8 :initial-element 0))
(defparameter *wn-host* (make-array +wnd-max+ :element-type 'u8 :initial-element 0))
(defparameter *wn-ansi* (make-array +wnd-max+ :element-type 'u8 :initial-element 0))
(defparameter *wn-class* (make-array +wnd-max+ :element-type 'u32 :initial-element 0))
(defparameter *wn-style* (make-array +wnd-max+ :element-type 'u32 :initial-element 0))
(defparameter *wn-exstyle* (make-array +wnd-max+ :element-type 'u32 :initial-element 0))
(defparameter *wn-extra-n* (make-array +wnd-max+ :element-type 'u32 :initial-element 0))
(defparameter *wn-text-len* (make-array +wnd-max+ :element-type 'u32 :initial-element 0))
(defparameter *wn-parent* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))
(defparameter *wn-owner* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))
(defparameter *wn-menu* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))
(defparameter *wn-instance* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))
(defparameter *wn-proc* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))
(defparameter *wn-user* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))
(defparameter *wn-id* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))
(defparameter *wn-left* (make-array +wnd-max+ :element-type 's32 :initial-element 0))
(defparameter *wn-top* (make-array +wnd-max+ :element-type 's32 :initial-element 0))
(defparameter *wn-right* (make-array +wnd-max+ :element-type 's32 :initial-element 0))
(defparameter *wn-bottom* (make-array +wnd-max+ :element-type 's32 :initial-element 0))
(defparameter *wn-text* (make-array (* +wnd-max+ +wnd-text-max+) :element-type 'u16 :initial-element 0))
(defparameter *wn-extra* (make-array (* +wnd-max+ +wnd-extra-max+) :element-type 'u8 :initial-element 0))

;; the process's and the thread's: the foreground, focus and active windows (HWNDs), the last error, the process's
;; DPI context (0: unset), the host window's slot (+WND-MAX+: none), the procedures' tables, the user32 module,
;; and the gaps said
(declaim (type u64 *wnd-foreground* *wnd-focus* *wnd-active* *wnd-user-module*)
         (type u32 *wnd-last-error* *wnd-dpi-process* *wnd-host*)
         (type (simple-array u8 (#.+wnd-gaps+)) *wnd-said*)
         (type (simple-array u64 (#.+wnd-procs+)) *wnd-pfn-a* *wnd-pfn-w*)
         (type (simple-array u64 (#.+wnd-workers+)) *wnd-pfn-workers*))
(defparameter *wnd-foreground* 0)
(defparameter *wnd-focus* 0)
(defparameter *wnd-active* 0)
(defparameter *wnd-user-module* 0)
(defparameter *wnd-last-error* 0)
(defparameter *wnd-dpi-process* 0)
(defparameter *wnd-host* +wnd-max+)
(defparameter *wnd-said* (make-array +wnd-gaps+ :element-type 'u8 :initial-element 0))
(defparameter *wnd-pfn-a* (make-array +wnd-procs+ :element-type 'u64 :initial-element 0))
(defparameter *wnd-pfn-w* (make-array +wnd-procs+ :element-type 'u64 :initial-element 0))
(defparameter *wnd-pfn-workers* (make-array +wnd-workers+ :element-type 'u64 :initial-element 0))

;; a gap: said the first time (K is its +WND-G-...+ number); the call goes on with Wine's default
(defmacro wnd-gap (k what)
  `(when (= (aref *wnd-said* ,k) 0)
     (setf (aref *wnd-said* ,k) 1)
     (say 0 ,what)))

;; [WINESRC] dlls/win32u/class.c, NtUserUnregisterClass (RtlSetLastWin32Error: the last error kept here)
(defun wnd-err (code)
  "Wine's SetLastError: the code in the current thread's TEB, LastErrorValue at 68h ([WINESRC]
   include/winternl.h, TEB, x64)"
  (declare (type u32 code))
  (setq *wnd-last-error* code)
  (mem-write 32 (+ (thread-teb *thr-cur*) #x68) code :le)
  nil)

;; [WINESRC] dlls/win32u/class.c, init_user (register_desktop_class: the desktop class and window)
(defun wnd-reset ()
  "no class and no window but the desktop (class and window, slot 0: Wine's register_desktop_class, of init_user),
   no focus, no foreground, no active window, the procedures unset, no host window (a boot)"
  (dotimes (c +wnd-class-max+)
    (setf (aref *wc-used* c) 0 (aref *wc-refs* c) 0 (aref *wc-local* c) 0))
  (dotimes (w +wnd-max+)
    (setf (aref *wn-used* w) 0 (aref *wn-host* w) 0 (aref *wn-extra-n* w) 0))
  (dotimes (k +wnd-gaps+) (setf (aref *wnd-said* k) 0))
  (dotimes (i +wnd-procs+) (setf (aref *wnd-pfn-a* i) 0 (aref *wnd-pfn-w* i) 0))
  (dotimes (i +wnd-workers+) (setf (aref *wnd-pfn-workers* i) 0))
  (setq *wnd-foreground* 0 *wnd-focus* 0 *wnd-active* 0 *wnd-user-module* 0 *wnd-last-error* 0
        *wnd-dpi-process* 0 *wnd-host* +wnd-max+)
  ;; the desktop class "#32769" (is_desktop_class in class.c: the UTF-16 units 23h 33h 32h 37h 36h 39h)
  (setf (aref *wc-used* 0) 1 (aref *wc-atom* 0) (+ +wnd-atom-base+ 0) (aref *wc-name-len* 0) 6
        (aref *wc-name-offset* 0) 0 (aref *wc-style* 0) 0 (aref *wc-local* 0) 0)
  (setf (aref *wc-name* 0) #x23 (aref *wc-name* 1) #x33 (aref *wc-name* 2) #x32
        (aref *wc-name* 3) #x37 (aref *wc-name* 4) #x36 (aref *wc-name* 5) #x39)
  ;; the desktop window, slot 0: a popup with its clip flags, visible (Wine's get_window_long of the desktop)
  (setf (aref *wn-used* 0) 1 (aref *wn-class* 0) 0 (aref *wn-parent* 0) 0 (aref *wn-owner* 0) 0
        (aref *wn-style* 0) (logior +wnd-ws-popup+ +wnd-ws-clipsiblings+ +wnd-ws-clipchildren+ +wnd-ws-visible+)
        (aref *wn-exstyle* 0) 0 (aref *wn-text-len* 0) 0 (aref *wn-extra-n* 0) 0
        (aref *wn-left* 0) 0 (aref *wn-top* 0) 0 (aref *wn-right* 0) 0 (aref *wn-bottom* 0) 0)
  (setf (aref *wc-refs* 0) 1)
  nil)

;;; ---- handles, the class table, the window table ---------------------------------------------------------

(defun wnd-handle (s)
  "the HWND of window slot S: (2 * S) + 20h ([WINESRC] server/user.c, entry_to_handle, generation 0)"
  (declare (type u32 s))
  (wrap 64 (+ (* 2 s) +wnd-desktop+)))

;; the window the host's window 0 shows, for the input (nt/msg.lisp): the first window in use (past the desktop)
;; that is visible and not a child, top-level, as host window 0 opens for it
(defun wnd-main ()
  "the HWND of the first visible top-level window, 0 when none"
  (let ((r 0))
    (declare (type u64 r))
    (loop for i of-type u32 from 1 below +wnd-max+
          while (= r 0)
          do (when (and (= (aref *wn-used* i) 1)
                        (/= (logand (aref *wn-style* i) +wnd-ws-visible+) 0)
                        (= (logand (aref *wn-style* i) +wnd-ws-child+) 0))
               (setq r (wnd-handle i))))
    r))

;; [WINESRC] server/user.c, handle_to_entry (the slot of a user handle, generation 0)
(defun wnd-slot (h)
  "the window slot of HWND H, +WND-MAX+ when H names no window in use ([WINESRC] server/user.c, handle_to_entry)"
  (declare (type u64 h))
  (if (and (< h #x10000) (>= h +wnd-desktop+) (= (logand h 1) 0)
           (< (ash (- h +wnd-desktop+) -1) +wnd-max+)
           (= (aref *wn-used* (ash (- h +wnd-desktop+) -1)) 1))
      (ash (- h +wnd-desktop+) -1)
      +wnd-max+))

;; [WINESRC] dlls/win32u/window.c, NtUserGetAncestor (GA_PARENT: the parent of a window)
(defun wnd-parent-slot (s)
  "the slot of window S's parent, +WND-MAX+ for none"
  (declare (type u32 s))
  (wnd-slot (aref *wn-parent* s)))

;; [WINESRC] dlls/win32u/window.c, show_window (WS_VISIBLE of the dwStyle)
(defun wnd-visible (s)
  "1 when window S has WS_VISIBLE"
  (declare (type u32 s))
  (if (/= (logand (aref *wn-style* s) +wnd-ws-visible+) 0) 1 0))

;; [WINESRC] dlls/win32u/class.c, find_class (the instance of a class)
(defun wnd-instance-ok (c instance)
  "1 when class C is for INSTANCE: no instance asked, a global class, the same instance, or for a 32-bit module
   the same high bits ([WINESRC] dlls/win32u/class.c, find_class)"
  (declare (type u32 c) (type u64 instance))
  (let ((ci (aref *wc-instance* c)))
    (declare (type u64 ci))
    (if (or (= instance 0) (= (aref *wc-local* c) 0) (= ci instance)
            (and (/= (ash ci -16) 0)
                 (= (logand ci #xFFFFFFFFFFFF0000) (logand instance #xFFFFFFFFFFFF0000))))
        1 0)))

;; [WINESRC] dlls/win32u/class.c, class_name_matches (the name compared, case ignored)
(defun wnd-name-eq (c buf units)
  "1 when class C's name is the UTF-16 string of UNITS units at BUF (case ignored)"
  (declare (type u32 c units) (type u64 buf))
  (if (/= (aref *wc-name-len* c) units)
      0
      (let ((same 1))
        (declare (type u32 same))
        (dotimes (i units)
          (when (/= (wchar-lower (aref *wc-name* (+ (* c +wnd-name-max+) i)))
                    (wchar-lower (mem-read 16 (+ buf (* 2 i)) :le)))
            (setq same 0)))
        same)))

;; [WINESRC] dlls/win32u/class.c, find_class and get_int_atom_value (the atom or the name)
(defun wnd-class-find (instance name)
  "the class slot of the UNICODE_STRING at NAME for INSTANCE, +WND-CLASS-MAX+ for none. A Buffer below 10000h is an
   integral atom and matches the class's atom ([WINESRC] dlls/win32u/class.c, IS_INTRESOURCE and find_class)"
  (declare (type u64 instance name))
  (let* ((buf (ustr-buf name))
         (atomp (< buf #x10000))
         (units (ash (ustr-len name) -1))
         (r +wnd-class-max+))
    (declare (type u64 buf) (type u32 units r))
    (dotimes (c +wnd-class-max+)
      (when (and (= r +wnd-class-max+) (= (aref *wc-used* c) 1) (= (wnd-instance-ok c instance) 1)
                 (if atomp
                     (= (aref *wc-atom* c) buf)
                     (= (wnd-name-eq c buf units) 1)))
        (setq r c)))
    r))

;; [WINESRC] dlls/win32u/class.c, NtUserRegisterClassExWOW (the name given to the server)
(defun wnd-class-copy-name (c buf units)
  "class C's name: UNITS UTF-16 units read at BUF"
  (declare (type u32 c units) (type u64 buf))
  (dotimes (i units)
    (setf (aref *wc-name* (+ (* c +wnd-name-max+) i)) (mem-read 16 (+ buf (* 2 i)) :le)))
  (setf (aref *wc-name-len* c) units)
  nil)

;; [WINESRC] dlls/win32u/class.c, NtUserRegisterClassExWOW (a new class in the table)
(defun wnd-class-free-slot ()
  "a class slot not in use, +WND-CLASS-MAX+ when none"
  (let ((r +wnd-class-max+))
    (declare (type u32 r))
    (dotimes (c +wnd-class-max+)
      (when (and (= r +wnd-class-max+) (= (aref *wc-used* c) 0)) (setq r c)))
    r))

;; [WINESRC] dlls/win32u/window.c, NtUserCreateWindowEx (create_window_handle: a new window)
(defun wnd-free-slot ()
  "a window slot not in use (not the desktop's), +WND-MAX+ when none"
  (let ((r +wnd-max+))
    (declare (type u32 r))
    (dotimes (w +wnd-max+)
      (when (and (= r +wnd-max+) (/= w 0) (= (aref *wn-used* w) 0)) (setq r w)))
    r))

;; [WINESRC] dlls/win32u/window.c, NtUserCreateWindowEx (the window rectangle, the wraparound clamp)
(defun wnd-rect-set (s left top width height)
  "window S's rectangle: its left and top, its width and height (not below 0; the right and bottom not past 7FFFFFFFh)"
  (declare (type u32 s) (type s32 left top width height))
  (let ((w (max 0 width)) (h (max 0 height)))
    (declare (type s32 w h))
    ;; the sums in 64 bits: a left near 7FFFFFFFh and a width overflow 32
    (let ((r (+ (sext 64 (wrap 32 left)) w)) (b (+ (sext 64 (wrap 32 top)) h)))
      (declare (type (signed-byte 64) r b))
      (setf (aref *wn-left* s) left (aref *wn-top* s) top
            (aref *wn-right* s) (sext 32 (wrap 32 (min #x7FFFFFFF r)))
            (aref *wn-bottom* s) (sext 32 (wrap 32 (min #x7FFFFFFF b)))))
    nil))

;; [WINESRC] dlls/win32u/window.c, NtUserCreateWindowEx (the client size of the window)
(defun wnd-logical-size (s)
  "window S's client size as a logical size packed w | h << 16 (the window system's: win-size, host window 0 only)"
  (declare (type u32 s))
  (let ((w (max 0 (- (aref *wn-right* s) (aref *wn-left* s))))
        (h (max 0 (- (aref *wn-bottom* s) (aref *wn-top* s)))))
    (declare (type s32 w h))
    (logior (ldb (byte 16 0) w) (ash (ldb (byte 16 0) h) 16))))

;;; ---- the host window (host window 0, src/lib/window.lisp) -------------------------------------------------

(defun wnd-dpi-host ()
  "the DPI of host window 0 (HOST-WIN-GET's win-dpi), USER_DEFAULT_SCREEN_DPI 96 when no window is open"
  (if (= *wnd-host* +wnd-max+) +wnd-dpi-default+ (host-win-get 0 win-dpi)))

;; xspe: src/lib/window.lisp, host-win-title (the title given to the window system)
(defun wnd-host-title (s)
  "window S's title to host window 0: its units as characters, then the end (HOST-WIN-TITLE)"
  (declare (type u32 s))
  (dotimes (i (aref *wn-text-len* s))
    (host-win-title 0 (aref *wn-text* (+ (* s +wnd-text-max+) i))))
  (host-win-title 0 0)
  nil)

;; xspe: src/lib/window.lisp, host-win-want (the size asked of the window system)
(defun wnd-host-want-size (s)
  "when window S is host window 0, its logical size asked of the window system (HOST-WIN-WANT, win-want-fit)"
  (declare (type u32 s))
  (when (= *wnd-host* s)
    (host-win-want 0 win-want-fit (wnd-logical-size s)))
  nil)

;; [WINESRC] dlls/win32u/window.c, show_window (the first top-level window shown); xspe: src/lib/window.lisp, host-win-open
(defun wnd-host-open (s)
  "window S shown: when it is a top-level window and host window 0 is free, it opens at its logical client size and
   takes its title -> 1 when it is host window 0. A child, or a second top-level window, gets no host window (said)
   ([WINESRC] dlls/win32u/window.c, show_window; the reference window system opens one window)"
  (declare (type u32 s))
  (cond ((= *wnd-host* s) 1)
        ((/= *wnd-host* +wnd-max+) (wnd-gap +wnd-g-show-host+ "win32: NtUserShowWindow: only host window 0 is made (the first top-level window shown)") 0)
        ((/= (wnd-parent-slot s) 0) 0)
        (t (let ((r (host-win-open 0 (max 0 (- (aref *wn-right* s) (aref *wn-left* s)))
                                   (max 0 (- (aref *wn-bottom* s) (aref *wn-top* s))) 0)))
             (declare (type s32 r))
             (cond ((= r 0)
                    (setq *wnd-host* s)
                    (setf (aref *wn-host* s) 1)
                    (wnd-host-title s)
                    1)
                   (t (wnd-gap +wnd-g-show-refused+ "win32: NtUserShowWindow: host window 0 is not open (the window system opened none)")
                      0))))))

;;; ---- show, hide, free --------------------------------------------------------------------------------------

(defun wnd-set-visible (s)
  (declare (type u32 s))
  (setf (aref *wn-style* s) (logior (aref *wn-style* s) +wnd-ws-visible+))
  nil)

;; [WINESRC] dlls/win32u/window.c, show_window (SW_HIDE clears WS_VISIBLE)
(defun wnd-hide (s)
  "window S hidden: its visible bit cleared; a host window stays shown (said: the window state has no hide)"
  (declare (type u32 s))
  (setf (aref *wn-style* s) (logand (aref *wn-style* s) (lognot +wnd-ws-visible+)))
  (when (= *wnd-host* s)
    (wnd-gap +wnd-g-hide+ "win32: NtUserShowWindow: the host window is not hidden (the window state has no hide)"))
  nil)

;; [WINESRC] dlls/win32u/window.c, show_window (the cases of the show commands)
(defun wnd-show-slot (s cmd)
  "window S shown or hidden by CMD (a show command, SW_*): -> its visibility before ([WINESRC] dlls/win32u/window.c,
   show_window: the cases of the commands made here). The minimised and maximised states are not made (said, 0)"
  (declare (type u32 s) (type s32 cmd))
  (let ((was (wnd-visible s)))
    (declare (type u32 was))
    (cond ((or (= cmd +wnd-sw-showminimized+) (= cmd +wnd-sw-showmaximized+) (= cmd +wnd-sw-minimize+)
               (= cmd +wnd-sw-showminnoactive+) (= cmd +wnd-sw-forceminimize+))
           (wnd-gap +wnd-g-show-minmax+ "win32: NtUserShowWindow: the minimised and maximised states are not made")
           0)
          ((= cmd +wnd-sw-hide+)
           (when (= was 1) (wnd-hide s))
           was)
          ((or (= cmd +wnd-sw-shownormal+) (= cmd +wnd-sw-shownoactivate+) (= cmd +wnd-sw-show+)
               (= cmd +wnd-sw-showna+) (= cmd +wnd-sw-restore+) (= cmd +wnd-sw-showdefault+))
           (when (= was 0)
             (wnd-set-visible s)
             (wnd-gap +wnd-g-show-proc+ "win32: NtUserShowWindow: the window proc is not called (no user callback yet)")
             (wnd-host-open s))
           was)
          (t was))))

;; [WINESRC] dlls/win32u/window.c, user_destroy_window (the handle and the class count released)
(defun wnd-free (s)
  "window S's slot freed: its class's count down, the host window closed when it is host window 0, the focus, active
   and foreground windows cleared when they name it"
  (declare (type u32 s))
  (let ((c (aref *wn-class* s)) (h (wnd-handle s)))
    (declare (type u32 c) (type u64 h))
    (when (and (< c +wnd-class-max+) (> (aref *wc-refs* c) 0))
      (setf (aref *wc-refs* c) (- (aref *wc-refs* c) 1)))
    (when (= *wnd-host* s)
      (host-win-close 0)
      (setq *wnd-host* +wnd-max+)
      (setf (aref *wn-host* s) 0))
    (when (= *wnd-focus* h) (setq *wnd-focus* 0))
    (when (= *wnd-active* h) (setq *wnd-active* 0))
    (when (= *wnd-foreground* h) (setq *wnd-foreground* 0))
    (setf (aref *wn-used* s) 0)
    nil))

;; [WINESRC] dlls/win32u/window.c, destroy_thread_windows (the windows with this parent)
(defun wnd-has-child (s)
  "1 when some window has S as its parent"
  (declare (type u32 s))
  (let ((h (wnd-handle s)) (r 0))
    (declare (type u64 h) (type u32 r))
    (dotimes (w +wnd-max+)
      (when (and (= (aref *wn-used* w) 1) (= (aref *wn-parent* w) h)) (setq r 1)))
    r))

;; [WINESRC] dlls/win32u/window.c, user_destroy_window (the windows below a window)
(defun wnd-under (w s)
  "1 when window W is S or below it (its parents up to S)"
  (declare (type u32 w s))
  (let ((cur w) (r 0) (done 0))
    (declare (type u32 cur r done))
    (dotimes (k +wnd-max+)
      (when (= done 0)
        (cond ((= cur s) (setq r 1 done 1))
              ((= cur 0) (setq done 1))
              (t (let ((p (wnd-parent-slot cur)))
                   (declare (type u32 p))
                   (if (>= p +wnd-max+) (setq done 1) (setq cur p)))))))
    r))

;; [WINESRC] dlls/win32u/window.c, user_destroy_window (the children first)
(defun wnd-destroy-tree (s)
  "window S and its windows below it freed: a leaf below S at a time, then S ([WINESRC] dlls/win32u/window.c,
   user_destroy_window: the children first)"
  (declare (type u32 s))
  (let ((go 1))
    (declare (type u32 go))
    (dotimes (k +wnd-max+)
      (when (= go 1)
        (let ((leaf +wnd-max+))
          (declare (type u32 leaf))
          (dotimes (w +wnd-max+)
            (when (and (= leaf +wnd-max+) (/= w s) (/= w 0) (= (aref *wn-used* w) 1)
                       (= (wnd-under w s) 1) (= (wnd-has-child w) 0))
              (setq leaf w)))
          (if (= leaf +wnd-max+)
              (setq go 0)
              (progn
                (wnd-gap +wnd-g-destroy-proc+ "win32: NtUserDestroyWindow: the window proc is not called (no user callback yet)")
                (wnd-free leaf))))))
    (wnd-free s)
    nil))

;;; ---- classes -------------------------------------------------------------------------------------------------

(defun wnd-get-u32 (at) (declare (type u64 at)) (mem-read 32 at :le))
;; [WINESRC] include/winuser.h, WNDCLASSEXW (the x64 field offsets, read from the guest)
(defun wnd-get-u64 (at) (declare (type u64 at)) (mem-read 64 at :le))

;; [WINESRC] dlls/win32u/class.c, NtUserRegisterClassExWOW: the WNDCLASSEXW (x64: cbSize 0, style 4, lpfnWndProc 8,
;; cbClsExtra 16, cbWndExtra 20, hInstance 24, hIcon 32, hCursor 40, hbrBackground 48, lpszMenuName 56,
;; lpszClassName 64, hIconSm 72; 80 bytes, [WINESRC] include/winuser.h, WNDCLASSEXW) and the server's create_class
;; (a class of the same name and instance is refused: ERROR_CLASS_ALREADY_EXISTS)
(defun wnd-register (wc name version menu fnid flags)
  (declare (type u64 wc name version menu) (type u32 fnid flags))
  (let* ((cbsize (wnd-get-u32 wc))
         (style (wnd-get-u32 (+ wc 4)))
         (proc (wnd-get-u64 (+ wc 8)))
         (cls-extra (wnd-get-u32 (+ wc 16)))
         (win-extra (wnd-get-u32 (+ wc 20)))
         ;; a zero hInstance is the process's image base (class.c: NtCurrentTeb()->Peb->ImageBaseAddress), the PEB's
         ;; ImageBaseAddress at 10h (nt/layout.lisp's +peb-base+, nt/process.lisp)
         (instance (let ((hi (wnd-get-u64 (+ wc 24))))
                     (declare (type u64 hi))
                     (if (= hi 0) (mem-read 64 (+ +peb-base+ #x10) :le) hi)))
         (icon (wnd-get-u64 (+ wc 32)))
         (cursor (wnd-get-u64 (+ wc 40)))
         (bg (wnd-get-u64 (+ wc 48)))
         (icon-sm (wnd-get-u64 (+ wc 72)))
         (buf (ustr-buf name))
         (units (ash (ustr-len name) -1))
         (atomp (< buf #x10000))
         (slot (wnd-class-free-slot))
         (existing +wnd-class-max+))
    (declare (type u32 cbsize style cls-extra win-extra units slot existing) (type u64 proc instance icon cursor bg icon-sm buf))
    (cond
      ((/= fnid 0)
       (wnd-gap +wnd-g-class-builtin+ "win32: NtUserRegisterClassExWOW: a builtin class (fnid) is not registered")
       0)
      ((or (/= cbsize 80) (>= cls-extra #x80000000) (>= win-extra #x80000000)
           (= instance *wnd-user-module*))
       (wnd-err +wnd-err-invalid-parameter+)
       0)
      ((or (> cls-extra +wnd-extra-max+) (> win-extra +wnd-extra-max+))
       (wnd-gap +wnd-g-class-extra+ "win32: NtUserRegisterClassExWOW: more than 40 extra bytes are refused")
       (wnd-err +wnd-err-invalid-parameter+)
       0)
      ((= slot +wnd-class-max+)
       (wnd-err +wnd-err-not-enough-memory+)
       0)
      (t
       (dotimes (c +wnd-class-max+)
         (when (and (= existing +wnd-class-max+) (= (aref *wc-used* c) 1) (= (aref *wc-instance* c) instance)
                    (if atomp (= (aref *wc-atom* c) buf) (= (wnd-name-eq c buf units) 1)))
           (setq existing c)))
       (cond
         ((/= existing +wnd-class-max+)
          (wnd-err +wnd-err-class-already-exists+)
          0)
         (t
          (setf (aref *wc-used* slot) 1
                (aref *wc-local* slot) (if (= (logand style +wnd-cs-globalclass+) 0) 1 0)
                (aref *wc-instance* slot) instance
                (aref *wc-style* slot) style
                (aref *wc-cls-extra* slot) cls-extra
                (aref *wc-win-extra* slot) win-extra
                (aref *wc-proc* slot) proc
                (aref *wc-icon* slot) icon
                (aref *wc-icon-sm* slot) icon-sm
                (aref *wc-cursor* slot) cursor
                (aref *wc-bg* slot) bg
                (aref *wc-refs* slot) 0
                (aref *wc-name-offset* slot) (if (= version 0) 0 (ash (ustr-len version) -1))
                (aref *wc-atom* slot) (if atomp buf (+ +wnd-atom-base+ slot)))
          (if atomp
              (progn
                (setf (aref *wc-name-len* slot) 0)
                (wnd-gap +wnd-g-class-integral+ "win32: NtUserRegisterClassExWOW: an integral atom's class name is not kept"))
              (wnd-class-copy-name slot buf units))
          ;; the client_menu_name pointer itself ([WINE1123] dlls/win32u/class.c, NtUserRegisterClassExWOW)
          (setf (aref *wc-menu* slot) menu)
          (when (/= icon 0)
            (wnd-gap +wnd-g-class-small-icon+ "win32: NtUserRegisterClassExWOW: the small icon copy (CopyImage) is not made"))
          (wrap 32 (+ +wnd-atom-base+ slot))))))))

;; [WINE1123] dlls/win32u/class.c, NtUserUnregisterClass (the server's destroy_class: a class with windows is refused;
;; *MENU, a struct client_menu_name **, the class's one pointer)
(defun wnd-unregister (name instance menu)
  (declare (type u64 name instance menu))
  (let ((c (if (= name 0) +wnd-class-max+ (wnd-class-find instance name))))
    (declare (type u32 c))
    (cond ((= c +wnd-class-max+) (wnd-err +wnd-err-class-does-not-exist+) 0)
          ((> (aref *wc-refs* c) 0) (wnd-err +wnd-err-class-has-windows+) 0)
          (t (when (/= menu 0)
               (put-u64 menu (aref *wc-menu* c)))
             (setf (aref *wc-used* c) 0)
             1))))

;; [WINE1123] dlls/win32u/class.c, NtUserGetClassInfoEx: the WNDCLASSEXW's fields as the class has them (hInstance 0
;; for user32's); lpszMenuName and *MENU (a struct client_menu_name **: one pointer, 8 bytes) the class's
;; client_menu_name pointer, for ANSI and wide alike (user32 reads the name it wants from that block). The small
;; icon's copy (CopyImage) is not made: the class's own is given
(defun wnd-class-info (instance name wc menu ansi)
  (declare (type u64 instance name wc menu) (type u32 ansi) (ignorable ansi))
  (let ((c (if (= name 0) +wnd-class-max+ (wnd-class-find instance name))))
    (declare (type u32 c))
    (if (= c +wnd-class-max+)
        0
        (progn
          (when (/= wc 0)
            (put-u32 (+ wc 4) (aref *wc-style* c))
            (put-u64 (+ wc 8) (aref *wc-proc* c))
            (put-u32 (+ wc 16) (aref *wc-cls-extra* c))
            (put-u32 (+ wc 20) (aref *wc-win-extra* c))
            (put-u64 (+ wc 24) (if (= instance *wnd-user-module*) 0 instance))
            (put-u64 (+ wc 32) (aref *wc-icon* c))
            (put-u64 (+ wc 40) (aref *wc-cursor* c))
            (put-u64 (+ wc 48) (aref *wc-bg* c))
            (put-u64 (+ wc 56) (aref *wc-menu* c))
            (put-u64 (+ wc 64) (ustr-buf name))
            (put-u64 (+ wc 72) (aref *wc-icon-sm* c)))
          (when (/= menu 0)
            (put-u64 menu (aref *wc-menu* c)))
          (wrap 32 (aref *wc-atom* c))))))

;; [WINESRC] dlls/win32u/class.c, NtUserGetClassName: the class name after its version prefix, at most MaximumLength - 2
;; bytes and a NUL; a MaximumLength of 2 or less is ERROR_INSUFFICIENT_BUFFER. An invalid window gives an empty name
(defun wnd-class-name-get (hwnd name)
  (declare (type u64 hwnd name))
  (let ((maxlen (mem-read 16 (+ name 2) :le)) (buf (ustr-buf name)) (s (wnd-slot hwnd)))
    (declare (type u32 maxlen s) (type u64 buf))
    (cond ((<= maxlen 2) (wnd-err +wnd-err-insufficient-buffer+) 0)
          ((= s +wnd-max+) (mem-write 16 buf 0 :le) 0)
          (t (let* ((c (aref *wn-class* s))
                    (off (aref *wc-name-offset* c))
                    (units (max 0 (- (aref *wc-name-len* c) off)))
                    (n (min (ash (- maxlen 2) -1) units)))
               (declare (type u32 c off units n))
               (dotimes (i n)
                 (mem-write 16 (+ buf (* 2 i)) (aref *wc-name* (+ (* c +wnd-name-max+) off i)) :le))
               (mem-write 16 (+ buf (* 2 n)) 0 :le)
               n)))))

;; the text of window S from the UNICODE_STRING at US (MAXIMUM units, the rest cut and said); a host window's title follows
(defun wnd-text-copy (s us)
  (declare (type u32 s) (type u64 us))
  (let* ((units (if (= us 0) 0 (ash (ustr-len us) -1)))
         (n (min units +wnd-text-max+)))
    (declare (type u32 units n))
    (when (> units +wnd-text-max+)
      (wnd-gap +wnd-g-text+ "win32: NtUserCreateWindowEx: the window's text is cut at 256 units"))
    (setf (aref *wn-text-len* s) n)
    (dotimes (i n)
      (setf (aref *wn-text* (+ (* s +wnd-text-max+) i)) (mem-read 16 (+ (ustr-buf us) (* 2 i)) :le)))
    (when (= *wnd-host* s) (wnd-host-title s))
    nil))

;; the text of a window, from the UNICODE_STRING at US, without a message: the lead's (Wine's SetWindowText is
;; WM_SETTEXT through DefWindowProc, which is not made) -> 1 when set
(defun wnd-text-set (hwnd us)
  (declare (type u64 hwnd us))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          (t (wnd-text-copy s us) 1))))

;; [WINESRC] dlls/win32u/window.c, NtUserInternalGetWindowText: at most COUNT - 1 units and a NUL; the units given
(defun wnd-text-get (hwnd text count)
  (declare (type u64 hwnd text) (type s32 count))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((<= count 0) 0)
          ((= s +wnd-max+) 0)
          ((= s 0) (mem-write 16 text 0 :le) 0)
          (t (let ((n (min (- count 1) (aref *wn-text-len* s))))
               (declare (type s32 n))
               (dotimes (i n)
                 (mem-write 16 (+ text (* 2 i)) (aref *wn-text* (+ (* s +wnd-text-max+) i)) :le))
               (mem-write 16 (+ text (* 2 n)) 0 :le)
               n)))))

;; the rectangle of CreateWindowEx's default coordinates: the work area's size (host window 0's logical size, 0 with no
;; host window: no monitor model; said), packed w | h << 16
(defun wnd-work-size ()
  (wnd-gap +wnd-g-create-work+ "win32: NtUserCreateWindowEx: the work area is host window 0's size, 0 with no host window (no monitor model)")
  (if (= *wnd-host* +wnd-max+) 0 (host-win-get 0 win-size)))

;; [WINESRC] dlls/win32u/window.c, is_default_coord (CW_USEDEFAULT and 8000h)
(defun wnd-default-coord-p (v)
  "1 when the coordinate V is CW_USEDEFAULT (80000000h) or 8000h ([WINESRC] dlls/win32u/window.c, is_default_coord)"
  (declare (type s32 v))
  (if (or (= (ldb (byte 32 0) v) +wnd-cw-usedefault+) (= (ldb (byte 32 0) v) #x8000)) 1 0))

;; [WINESRC] dlls/win32u/window.c, create_window_handle and the rest of NtUserCreateWindowEx from the window's slot W
;; made: the fields, the coordinates (fix_cs_coordinates), the class's extra bytes zeroed, the class counted. The
;; window proc's messages (WM_NCCREATE, WM_NCCALCSIZE, WM_CREATE, WM_SIZE, WM_MOVE) are not sent; the gap says so.
;; fix_exstyle is not ported (no bits are changed beyond WS_EX_WINDOWEDGE and WS_EX_LAYERED's removal).
(defun wnd-make (w cls ex-style style window-name x y cx cy parent menu class-instance instance ansi)
  (declare (type u32 w cls ex-style style ansi) (type u64 window-name parent menu class-instance instance)
           (type s32 x y cx cy))
  (let* ((child (= (logand style (logior +wnd-ws-popup+ +wnd-ws-child+)) +wnd-ws-child+))
         (par (if (and (/= parent 0) child) parent +wnd-desktop+))
         (own (if (and (/= parent 0) (not child)) parent 0))
         (sw +wnd-sw-show+)
         (xx x) (yy y) (cxx cx) (cyy cy)
         (minmax (logand style (logior +wnd-ws-maximize+ +wnd-ws-minimize+)))
         (st1 (logand style (lognot (logior +wnd-ws-visible+ +wnd-ws-maximize+ +wnd-ws-minimize+))))
         (st2 (if (/= (logand st1 (logior +wnd-ws-popup+ +wnd-ws-child+)) +wnd-ws-child+)
                  (let ((q (logior st1 +wnd-ws-clipsiblings+)))
                    (if (= (logand q +wnd-ws-popup+) 0) (logior q +wnd-ws-caption+) q))
                  st1))
         (ex1 (logand ex-style (lognot +wnd-ws-ex-layered+)))
         (ex2 (if (and (/= (logand st2 (logior +wnd-ws-dlgframe+ +wnd-ws-thickframe+)) 0)
                       (= (logand st2 (logior +wnd-ws-popup+ +wnd-ws-child+)) 0))
                  (logior ex1 +wnd-ws-ex-windowedge+)
                  ex1)))
    (declare (type u32 par own minmax st1 st2 ex1 ex2) (type s32 sw xx yy cxx cyy))
    ;; the default coordinates (fix_cs_coordinates): a child or popup takes 0, an overlapped window the work area
    (if (/= (logand style (logior +wnd-ws-popup+ +wnd-ws-child+)) 0)
        (progn
          (when (= (wnd-default-coord-p xx) 1) (setq xx 0 yy 0))
          (when (= (wnd-default-coord-p cxx) 1) (setq cxx 0 cyy 0)))
        (when (or (= (wnd-default-coord-p xx) 1) (= (wnd-default-coord-p cxx) 1) (= (wnd-default-coord-p cyy) 1))
          (let* ((ws (wnd-work-size))
                 (ww (ldb (byte 16 0) ws))
                 (wh (ldb (byte 16 16) ws)))
            (declare (type u32 ws ww wh))
            (when (and (= (wnd-default-coord-p xx) 1) (= (wnd-default-coord-p yy) 0)) (setq sw yy))
            (when (= (wnd-default-coord-p xx) 1) (setq xx 0 yy 0))
            (cond ((= (wnd-default-coord-p cxx) 1)
                   (setq cxx (- (floor (* ww 3) 4) xx) cyy (- (floor (* wh 3) 4) yy)))
                  ((= (wnd-default-coord-p cyy) 1)
                   (setq cyy (- (floor (* wh 3) 4) yy)))))))
    (when (/= minmax 0)
      (wnd-gap +wnd-g-show-minmax+ "win32: NtUserShowWindow: the minimised and maximised states are not made"))
    (setf (aref *wn-used* w) 1
          (aref *wn-host* w) 0
          (aref *wn-ansi* w) (if (/= ansi 0) 1 0)
          (aref *wn-class* w) cls
          (aref *wn-style* w) st2
          (aref *wn-exstyle* w) ex2
          (aref *wn-parent* w) par
          (aref *wn-owner* w) own
          (aref *wn-menu* w) (if child 0 menu)
          (aref *wn-id* w) (if child menu 0)
          (aref *wn-instance* w) (if (/= instance 0) instance class-instance)
          (aref *wn-proc* w) (aref *wc-proc* cls)
          (aref *wn-user* w) 0
          (aref *wn-extra-n* w) (aref *wc-win-extra* cls)
          (aref *wn-text-len* w) 0)
    (wnd-rect-set w xx yy cxx cyy)
    (dotimes (k +wnd-extra-max+) (setf (aref *wn-extra* (+ (* w +wnd-extra-max+) k)) 0))
    (setf (aref *wc-refs* cls) (+ (aref *wc-refs* cls) 1))
    (wnd-text-copy w window-name)
    (wnd-gap +wnd-g-create-proc+ "win32: NtUserCreateWindowEx: the window proc is not called (no user callback yet)")
    (wnd-gap +wnd-g-create-nc+ "win32: NtUserCreateWindowEx: the non-client area and the track sizes are not made (the client is the window)")
    (when (/= (logand style +wnd-ws-visible+) 0)
      (wnd-show-slot w sw))
    (wnd-handle w)))

;; [WINESRC] dlls/win32u/window.c, NtUserCreateWindowEx: the parent (the desktop when none, or the owner of a top-level
;; window); a child of no parent is ERROR_TLW_WITH_WSCHILD; a class not found is ERROR_CANNOT_FIND_WND_CLASS
(defun wnd-create (ex-style style class-name window-name x y cx cy parent menu class-instance instance ansi)
  (declare (type u32 ex-style style ansi) (type u64 class-name window-name parent menu class-instance instance)
           (type s32 x y cx cy))
  (let* ((child (= (logand style (logior +wnd-ws-popup+ +wnd-ws-child+)) +wnd-ws-child+))
         (pslot (wnd-slot parent))
         (cls (if (= class-name 0) +wnd-class-max+ (wnd-class-find class-instance class-name)))
         (w +wnd-max+))
    (declare (type u32 pslot cls w))
    (cond
      ((= parent #xFFFFFFFFFFFFFFFD)
       (wnd-gap +wnd-g-create-msg+ "win32: NtUserCreateWindowEx: message-only windows (HWND_MESSAGE) are not made")
       (wnd-err +wnd-err-call-not-implemented+)
       0)
      ((and (/= parent 0) (= pslot +wnd-max+))
       (say 2 "win32: NtUserCreateWindowEx: the parent " (hex parent 16) " is not a window: ERROR_INVALID_WINDOW_HANDLE")
       (wnd-err +wnd-err-invalid-window-handle+)
       0)
      ((and (= parent 0) child)
       (say 2 "win32: NtUserCreateWindowEx: style " (hex style 8) " is a child with no parent: ERROR_TLW_WITH_WSCHILD")
       (wnd-err +wnd-err-tlw-with-wschild+)
       0)
      ((= cls +wnd-class-max+)
       (say 2 "win32: NtUserCreateWindowEx: no class of the name at " (hex class-name 16) " for instance "
            (hex class-instance 16) ": ERROR_CANNOT_FIND_WND_CLASS")
       (wnd-err +wnd-err-cannot-find-class+)
       0)
      ((= cls 0)
       (wnd-gap +wnd-g-create-class+ "win32: NtUserCreateWindowEx: the desktop class makes the desktop only: a second desktop is refused")
       (wnd-err +wnd-err-access-denied+)
       0)
      ((= (setq w (wnd-free-slot)) +wnd-max+)
       (say 2 "win32: NtUserCreateWindowEx: the window table is full: ERROR_NOT_ENOUGH_MEMORY")
       (wnd-err +wnd-err-not-enough-memory+)
       0)
      (t (wnd-make w cls ex-style style window-name x y cx cy parent menu class-instance instance ansi)))))

;;; ---- show, destroy, position ---------------------------------------------------------------------------------

;; [WINESRC] dlls/win32u/window.c, NtUserShowWindow (show_window's cases: wnd-show-slot)
(defun wnd-show (hwnd cmd)
  (declare (type u64 hwnd) (type s32 cmd))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          ((= s 0) (wnd-err +wnd-err-access-denied+) 0)
          (t (wnd-show-slot s cmd)))))

;; [WINESRC] dlls/win32u/window.c, NtUserDestroyWindow (user_destroy_window: the children first; the desktop is refused)
(defun wnd-destroy (hwnd)
  (declare (type u64 hwnd))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          ((= s 0) (wnd-err +wnd-err-access-denied+) 0)
          (t (wnd-destroy-tree s) 1))))

;; [WINESRC] dlls/win32u/window.c, NtUserSetWindowPos: the rectangle (SWP_NOMOVE, SWP_NOSIZE), the show and the hide
;; (SWP_SHOWWINDOW, SWP_HIDEWINDOW). The z order (after) is not kept, and the messages are not sent: said
(defun wnd-set-pos (hwnd after x y cx cy flags)
  (declare (type u64 hwnd after) (ignorable after) (type s32 x y cx cy) (type u32 flags))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          ((= s 0) (wnd-err +wnd-err-access-denied+) 0)
          (t
           (let* ((nomove (/= (logand flags +wnd-swp-nomove+) 0))
                  (nosize (/= (logand flags +wnd-swp-nosize+) 0))
                  (left (if nomove (aref *wn-left* s) x))
                  (top (if nomove (aref *wn-top* s) y))
                  (width (if nosize (- (aref *wn-right* s) (aref *wn-left* s)) cx))
                  (height (if nosize (- (aref *wn-bottom* s) (aref *wn-top* s)) cy)))
             (declare (type s32 left top width height))
             (when (= (logand flags +wnd-swp-nozorder+) 0)
               (wnd-gap +wnd-g-zorder+ "win32: NtUserSetWindowPos: the z order is not kept (no stacking model)"))
             (wnd-rect-set s left top width height)
             (wnd-gap +wnd-g-setpos-proc+ "win32: NtUserSetWindowPos: the window proc is not called (no user callback yet)")
             (wnd-host-want-size s)
             (when (/= (logand flags +wnd-swp-hidewindow+) 0) (wnd-hide s))
             (when (/= (logand flags +wnd-swp-showwindow+) 0) (wnd-show-slot s +wnd-sw-show+))
             1)))))

;; [WINESRC] dlls/win32u/window.c, NtUserMoveWindow: NtUserSetWindowPos with SWP_NOZORDER | SWP_NOACTIVATE, and
;; SWP_NOREDRAW (0008h, [WINESRC] include/winuser.h) unless repaint; the repaint is not made (said)
(defun wnd-move (hwnd x y cx cy repaint)
  (declare (type u64 hwnd) (type s32 x y cx cy repaint))
  (let ((flags (logior +wnd-swp-nozorder+ +wnd-swp-noactivate+)))
    (declare (type u32 flags))
    (if (= repaint 0)
        (setq flags (logior flags #x0008))
        (wnd-gap +wnd-g-repaint+ "win32: NtUserMoveWindow: the repaint is not made (no paint model)"))
    (wnd-set-pos hwnd 0 x y cx cy flags)))

;;; ---- ancestors, the window longs, focus, foreground ------------------------------------------------------

;; [WINESRC] dlls/win32u/window.c, NtUserGetAncestor: GA_PARENT is the parent; GA_ROOT the top-level window above it;
;; GA_ROOTOWNER the end of the owner chain. The desktop has no parent
(defun wnd-ancestor (hwnd type)
  (declare (type u64 hwnd) (type u32 type))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          ((= s 0) 0)
          ((= type +wnd-ga-parent+) (aref *wn-parent* s))
          ((= type +wnd-ga-root+)
           (let ((cur s) (done 0))
             (declare (type u32 cur done))
             (dotimes (k +wnd-max+)
               (when (= done 0)
                 (let ((p (wnd-parent-slot cur)))
                   (declare (type u32 p))
                   (if (or (>= p +wnd-max+) (= p 0)) (setq done 1) (setq cur p)))))
             (wnd-handle cur)))
          ((= type +wnd-ga-rootowner+)
           (let ((cur s) (done 0))
             (declare (type u32 cur done))
             (dotimes (k +wnd-max+)
               (when (= done 0)
                 (let ((o (wnd-slot (aref *wn-owner* cur))))
                   (declare (type u32 o))
                   (if (>= o +wnd-max+) (setq done 1) (setq cur o)))))
             (wnd-handle cur)))
          (t 0))))

;; the extra bytes of window S at OFF, SIZE bytes, little-endian ([WINESRC] dlls/win32u/window.c, get_win_data)
(defun wnd-extra-get (s off size)
  (declare (type u32 s) (type u32 off size))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (i size)
      (setq v (logior v (ash (aref *wn-extra* (+ (* s +wnd-extra-max+) off i)) (* 8 i)))))
    v))

;; [WINESRC] dlls/win32u/window.c, set_window_long (the extra bytes, little-endian)
(defun wnd-extra-set (s off size v)
  (declare (type u32 s off size) (type u64 v))
  (dotimes (i size)
    (setf (aref *wn-extra* (+ (* s +wnd-extra-max+) off i)) (ldb (byte 8 (* 8 i)) v)))
  nil)

;; [WINESRC] dlls/win32u/window.c, get_window_long_size: the offsets' cases; the extra bytes at offsets from 0 (a
;; bound beyond cbWndExtra is ERROR_INVALID_INDEX). The desktop's are its own (its style, zeros, no proc)
(defun wnd-get-long (hwnd offset size)
  (declare (type u64 hwnd) (type s32 offset) (type u32 size))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          ((= offset +wnd-gwlp-hwndparent+)
           (if (= (aref *wn-parent* s) +wnd-desktop+) (aref *wn-owner* s) (aref *wn-parent* s)))
          ((= s 0)
           (cond ((= offset +wnd-gwl-style+) (aref *wn-style* 0))
                 ((or (= offset +wnd-gwl-exstyle+) (= offset +wnd-gwlp-userdata+) (= offset +wnd-gwlp-id+)
                      (= offset +wnd-gwlp-hinstance+))
                  0)
                 ((= offset +wnd-gwlp-wndproc+) (wnd-err +wnd-err-access-denied+) 0)
                 (t (wnd-err +wnd-err-invalid-index+) 0)))
          ((>= offset 0)
           (if (> offset (- (aref *wn-extra-n* s) size))
               (progn (wnd-err +wnd-err-invalid-index+) 0)
               (wnd-extra-get s offset size)))
          ((= offset +wnd-gwlp-userdata+) (aref *wn-user* s))
          ((= offset +wnd-gwl-style+) (aref *wn-style* s))
          ((= offset +wnd-gwl-exstyle+) (aref *wn-exstyle* s))
          ((= offset +wnd-gwlp-id+) (aref *wn-id* s))
          ((= offset +wnd-gwlp-hinstance+) (aref *wn-instance* s))
          ((= offset +wnd-gwlp-wndproc+) (aref *wn-proc* s))
          (t (wnd-err +wnd-err-invalid-index+) 0))))

;; [WINESRC] dlls/win32u/window.c, set_window_long: the old value is returned. The style keeps WS_CLIPSIBLINGS on a
;; top-level window and no min or max bit (said); a change of WS_VISIBLE is a show or hide. The owner of a top-level
;; window is set; a child's parent is not changed (NtUserSetParent is not made: said). The proc's messages are a gap
(defun wnd-set-long (hwnd offset size newval)
  (declare (type u64 hwnd newval) (type s32 offset) (type u32 size))
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          ((= s 0) (wnd-err +wnd-err-access-denied+) 0)
          ((= offset +wnd-gwl-style+)
           (let* ((was (wnd-visible s))
                  (old (aref *wn-style* s))
                  (nv (ldb (byte 32 0) newval))
                  (top (= (aref *wn-parent* s) +wnd-desktop+))
                  (keep (logand nv (lognot (logior +wnd-ws-visible+ +wnd-ws-maximize+ +wnd-ws-minimize+))))
                  (vis (if (/= (logand nv +wnd-ws-visible+) 0) 1 0)))
             (declare (type u32 was old nv keep vis))
             (wnd-gap +wnd-g-long-proc+ "win32: NtUserSetWindowLong: WM_STYLECHANGING and WM_STYLECHANGED are not sent (no user callback yet)")
             (when (/= (logand nv (logior +wnd-ws-maximize+ +wnd-ws-minimize+)) 0)
               (wnd-gap +wnd-g-show-minmax+ "win32: NtUserShowWindow: the minimised and maximised states are not made"))
             ;; the visible bit keeps its state here; a change of it is a show or a hide
             (setf (aref *wn-style* s) (logior (if top (logior keep +wnd-ws-clipsiblings+) keep)
                                               (* was +wnd-ws-visible+)))
             (cond ((and (= vis 1) (= was 0)) (wnd-show-slot s +wnd-sw-show+))
                   ((and (= vis 0) (= was 1)) (wnd-show-slot s +wnd-sw-hide+)))
             old))
          ((= offset +wnd-gwl-exstyle+)
           (let ((old (aref *wn-exstyle* s)))
             (declare (type u32 old))
             (wnd-gap +wnd-g-long-proc+ "win32: NtUserSetWindowLong: WM_STYLECHANGING and WM_STYLECHANGED are not sent (no user callback yet)")
             (setf (aref *wn-exstyle* s)
                   (logior (logand (ldb (byte 32 0) newval) (lognot +wnd-ws-ex-topmost+))
                           (logand old +wnd-ws-ex-topmost+)))
             old))
          ((= offset +wnd-gwlp-hwndparent+)
           (if (= (aref *wn-parent* s) +wnd-desktop+)
               (let ((old (aref *wn-owner* s)))
                 (setf (aref *wn-owner* s) newval)
                 old)
               (progn
                 (wnd-gap +wnd-g-long-parent+ "win32: NtUserSetWindowLong: a child's parent is not changed (NtUserSetParent is not made)")
                 0)))
          ((= offset +wnd-gwlp-wndproc+)
           (let ((old (aref *wn-proc* s)))
             (setf (aref *wn-proc* s) newval)
             old))
          ((= offset +wnd-gwlp-userdata+)
           (let ((old (aref *wn-user* s)))
             (setf (aref *wn-user* s) newval)
             old))
          ((= offset +wnd-gwlp-id+)
           (let ((old (aref *wn-id* s)))
             (setf (aref *wn-id* s) newval)
             old))
          ((= offset +wnd-gwlp-hinstance+)
           (let ((old (aref *wn-instance* s)))
             (setf (aref *wn-instance* s) newval)
             old))
          ((or (< offset 0) (> offset (- (aref *wn-extra-n* s) size)))
           (wnd-err +wnd-err-invalid-index+)
           0)
          (t (let ((old (wnd-extra-get s offset size)))
               (wnd-extra-set s offset size newval)
               old)))))

;; [WINESRC] dlls/win32u/input.c, NtUserSetFocus: the focus moves to HWND (an invalid one is refused); the previous focus
;; is returned. WM_KILLFOCUS and WM_SETFOCUS are not sent (said)
(defun wnd-focus-set (hwnd)
  (declare (type u64 hwnd))
  (let ((prev *wnd-focus*))
    (declare (type u64 prev))
    (cond ((and (/= hwnd 0) (= (wnd-slot hwnd) +wnd-max+))
           (wnd-err +wnd-err-invalid-window-handle+)
           0)
          ((= hwnd prev) prev)
          (t (wnd-gap +wnd-g-focus-proc+ "win32: NtUserSetFocus: WM_KILLFOCUS and WM_SETFOCUS are not sent (no user callback yet)")
             (setq *wnd-focus* hwnd)
             prev))))

;; [WINESRC] dlls/win32u/input.c, NtUserSetActiveWindow: a child window gives the active window back; the previous one
;; is returned. WM_ACTIVATE is not sent (said)
(defun wnd-active-set (hwnd)
  (declare (type u64 hwnd))
  (let ((prev *wnd-active*) (s (wnd-slot hwnd)))
    (declare (type u64 prev) (type u32 s))
    (cond ((and (/= hwnd 0) (= s +wnd-max+))
           (wnd-err +wnd-err-invalid-window-handle+)
           0)
          ((and (/= hwnd 0) (= (logand (aref *wn-style* s) (logior +wnd-ws-popup+ +wnd-ws-child+)) +wnd-ws-child+))
           prev)
          (t (wnd-gap +wnd-g-active-proc+ "win32: NtUserSetActiveWindow: WM_ACTIVATE is not sent (no user callback yet)")
             (setq *wnd-active* hwnd)
             prev))))

;; [WINESRC] dlls/win32u/input.c, NtUserSetForegroundWindow (the foreground lock is not checked, and the activation
;; messages are not sent: said); an invalid window is refused
(defun wnd-foreground-set (hwnd)
  (declare (type u64 hwnd))
  (if (= (wnd-slot hwnd) +wnd-max+)
      0
      (progn
        (wnd-gap +wnd-g-foreground+ "win32: NtUserSetForegroundWindow: the foreground lock is not checked and WM_ACTIVATE is not sent (no user callback yet)")
        (setq *wnd-foreground* hwnd)
        1)))

;;; ---- the DPI and the DPI awareness ([WINESRC] dlls/win32u/sysparams.c) --------------------------------------

;; the DPI of the window system: host window 0's (the window's DPI from HOST-WIN-GET), 96 when no window is open
(defun wnd-system-dpi (process)
  (declare (type u64 process))
  (cond ((and (/= process 0) (/= process +h-process+)) 0)
        (t (when (/= *wnd-host* +wnd-max+)
             (wnd-gap +wnd-g-dpi-system+ "win32: NtUserGetSystemDpiForProcess: the system DPI is host window 0's (the LogPixels value is not read)"))
           (wnd-dpi-host))))

;; the process's DPI context, unset (0) is unaware: MAKE_NTUSER_DPI_CONTEXT(0, 1, 96, 0)
(defun wnd-process-dpi-value ()
  (if (= *wnd-dpi-process* 0) +wnd-dpi-unaware+ *wnd-dpi-process*))

;; [WINESRC] dlls/win32u/sysparams.c, NtUserGetProcessDpiAwarenessContext: another process is unaware (WARN in Wine)
(defun wnd-dpi-process-get (process)
  (declare (type u64 process))
  (if (and (/= process 0) (/= process +h-process+)) +wnd-dpi-unaware+ (wnd-process-dpi-value)))

;; [WINESRC] dlls/win32u/sysparams.c, is_valid_dpi_awareness_context: the flags outside the valid mask, the version,
;; the DPI and the GDI-scaled flag, by the awareness
(defun wnd-dpi-valid (ctx dpi)
  (declare (type u32 ctx dpi))
  (let* ((aw (logand ctx #xF))
         (flags (logand ctx #xFFFE0000))
         (ver (logand (ash ctx -4) #xF))
         (cdpi (logand (ash ctx -8) #x1FF))
         (badflags (/= (logand flags #x3FFE0000) 0))
         (gdi (/= (logand flags #x40000000) 0)))
    (declare (type u32 aw flags ver cdpi))
    (cond ((= aw 0) (if (or badflags (/= ver 1) (/= cdpi +wnd-dpi-default+)) 0 1))
          ((= aw 1) (if (or badflags gdi (/= ver 1) (and (/= dpi 0) (/= cdpi dpi))) 0 1))
          ((= aw 2) (if (or badflags gdi (and (/= ver 1) (/= ver 2)) (/= cdpi 0)) 0 1))
          (t 0))))

;; [WINESRC] dlls/win32u/sysparams.c, NtUserSetProcessDpiAwarenessContext: a valid context, set once (else access denied)
(defun wnd-dpi-process-set (ctx unknown)
  (declare (type u32 ctx) (ignorable unknown))
  (cond ((= (wnd-dpi-valid ctx (wnd-dpi-host)) 0) (wnd-err +wnd-err-invalid-parameter+) 0)
        ((/= *wnd-dpi-process* 0) (wnd-err +wnd-err-access-denied+) 0)
        (t (setq *wnd-dpi-process* ctx) 1)))

;; [WINESRC] dlls/win32u/sysparams.c, NtUserGetDpiForMonitor: an unaware thread has 96, a system-aware one the system
;; DPI; a per-monitor one takes the monitor's DPI, which is host window 0's (no monitor model: said)
(defun wnd-dpi-monitor (monitor type x y)
  (declare (ignorable monitor) (type u64 monitor x y) (type u32 type))
  (cond ((> type 2) (wnd-err +wnd-err-bad-arguments+) 0)
        ((or (= x 0) (= y 0)) (wnd-err +wnd-err-invalid-address+) 0)
        (t (let* ((aw (logand (wnd-process-dpi-value) #xF))
                  (dpi (cond ((= aw 0) +wnd-dpi-default+)
                             ((= aw +wnd-dpi-aware-system+) (wnd-dpi-host))
                             (t (when (/= *wnd-host* +wnd-max+)
                                  (wnd-gap +wnd-g-dpi-monitor+ "win32: NtUserGetDpiForMonitor: the monitor's DPI is host window 0's (no monitor model)"))
                                (wnd-dpi-host)))))
             (declare (type u32 aw dpi))
             (put-u32 x dpi)
             (put-u32 y dpi)
             1))))

;;; ---- the client's procedures, the rectangles, the metrics ---------------------------------------------------

;; [WINESRC] dlls/win32u/class.c, NtUserInitializeClientPfnArrays: the procedures of the A and W tables (8 bytes each,
;; NTUSER_NB_PROCS) and the workers, and user32's module, are kept. init_user (the window station, the shared session,
;; GDI and sysparams) is not run: said, and STATUS_NOT_IMPLEMENTED
(defun wnd-init-procs (procs-a procs-w workers module)
  (declare (type u64 procs-a procs-w workers module))
  (if (or (= procs-a 0) (= procs-w 0) (= workers 0))
      +status-invalid-parameter+
      (progn
        (dotimes (i +wnd-procs+)
          (setf (aref *wnd-pfn-a* i) (mem-read 64 (+ procs-a (* 8 i)) :le)
                (aref *wnd-pfn-w* i) (mem-read 64 (+ procs-w (* 8 i)) :le)))
        (dotimes (i +wnd-workers+)
          (setf (aref *wnd-pfn-workers* i) (mem-read 64 (+ workers (* 8 i)) :le)))
        (setq *wnd-user-module* module)
        (wnd-gap +wnd-g-init+ "win32: NtUserInitializeClientPfnArrays: init_user is not run (the window station, the shared session, GDI and sysparams): the procedures are kept")
        +status-not-implemented+)))

;; [WINESRC] include/windef.h, RECT (four 32-bit fields: left, top, right, bottom)
(defun wnd-put-rect (at l tp r b)
  "the RECT at AT: left, top, right, bottom (32-bit, little-endian), when AT is not 0"
  (declare (type u64 at) (type s32 l tp r b))
  (when (/= at 0)
    (mem-write 32 at (ldb (byte 32 0) l) :le)
    (mem-write 32 (+ at 4) (ldb (byte 32 0) tp) :le)
    (mem-write 32 (+ at 8) (ldb (byte 32 0) r) :le)
    (mem-write 32 (+ at 12) (ldb (byte 32 0) b) :le))
  nil)

;; [WINESRC] dlls/win32u/window.c, NtUserGetWindowRect and NtUserGetClientRect (win32u's CallHwndParam: the parameter
;; is get_window_rects_params, a RECT pointer then a DPI). The client rectangle is the window's own from (0, 0); a host
;; window's is host window 0's logical size (HOST-WIN-GET win-size)
(defun wnd-rect-of (hwnd params client)
  (declare (type u64 hwnd params) (type u32 client))
  (let ((s (wnd-slot hwnd)) (rect (mem-read 64 params :le)))
    (declare (type u32 s) (type u64 rect))
    (cond ((= s +wnd-max+) (wnd-err +wnd-err-invalid-window-handle+) 0)
          ((and (/= client 0) (= *wnd-host* s))
           (let ((sz (host-win-get 0 win-size)))
             (wnd-put-rect rect 0 0 (ldb (byte 16 0) sz) (ldb (byte 16 16) sz))
             1))
          ((/= client 0)
           (let ((sz (wnd-logical-size s)))
             (wnd-put-rect rect 0 0 (ldb (byte 16 0) sz) (ldb (byte 16 16) sz))
             1))
          (t (wnd-put-rect rect (aref *wn-left* s) (aref *wn-top* s) (aref *wn-right* s) (aref *wn-bottom* s))
             1))))

;; [WINESRC] dlls/win32u/sysparams.c, NtUserGetSystemMetrics (win32u's CallOneParam): SM_CXSCREEN (0) and SM_CYSCREEN (1)
;; are host window 0's logical size (no monitor model: said); -1 for an index not made here (the caller's)
(defun wnd-sysmetric (index)
  (declare (type s32 index))
  (cond ((or (= index 0) (= index 1))
         (if (= *wnd-host* +wnd-max+)
             (progn (wnd-gap +wnd-g-screen+ "win32: NtUserGetSystemMetrics: the screen is host window 0's size, 0 with no host window (no monitor model)") 0)
             (let ((sz (host-win-get 0 win-size)))
               (if (= index 0) (ldb (byte 16 0) sz) (ldb (byte 16 16) sz)))))
        (t -1)))
