;; nvndlss.lisp - the Switch 2's DLSS: the network builder, the network and the parameters
;; (src/sys/nx/nvn/dlss.lisp), each called through its hook's trap.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - the builder's SetDefaults keeps the device, sets one evaluation entry and clears the rest; each setter's
;;    value comes back from its getter, a negative flags value as its 32-bit pattern; the 128 bytes of texture IDs
;;    come back as they were given;
;;  - the render sizes of a 1920x1080 output: method 0 (0.58) optimal 1114x626 (1113.6 and 626.4 rounded),
;;    smallest 960x540, largest 1920x1080; method 1 (a third) 640x360 for all three; method 2 optimal and largest
;;    1920x1080, smallest 1901x1069 (0.99); a 5x1 output with method 0 has the smallest 3x1 (2.5 rounds away
;;    from zero, and a size is 1 or more);
;;  - the storage size of 3 entries is 1 MiB and 3 * 64 KiB, #x130000;
;;  - Initialize from a builder of 1920x1080, method 0, preset 4, flags #xFF: the device, the method twice, the
;;    preset, the flags #x4E, the builder's flags #xFF, the output, its largest and the second size 1920x1080,
;;    and the render sizes as above; it says once that no network runs;
;;  - Resize to 1280x720 gives 1, and render sizes 742x418, smallest 640x360, largest 1280x720; to 2000x720 gives
;;    0 and changes nothing; Finalize clears the network;
;;  - the parameters' SetDefaults: all 0 but the motion vector scale 1, 1, the pre-exposure 1 and the four
;;    overlays -1; the floats (in V0 and V1) come back with their bits; each texture pair, base and size is kept
;;    at its offset.
(in-package :sys.nx.nvn)

(t-reset)

(defun put-name (at s)
  (dotimes (i (length s)) (nw8 (+ at i) (char-code (char s i))))
  (nw8 (+ at (length s)) 0)
  at)
(defun lookup (name) (nvn-device-get-proc-address 0 (put-name (+ +t-obj-base+ #xF000) name)))
(defun trap (name xs vs)
  "call the stub that NAME's lookup gave, with XS in X0.. and VS in V0.., from 0x400000 -> (X0 V0)"
  (let ((cpu (make-a64)) (stub (lookup name)))
    (loop for a in xs for i from 0 do (setf (aref (a64-x cpu) i) a))
    (loop for a in vs for i from 0 do (setf (aref (a64-v cpu) i) a))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (list (aref (a64-x cpu) 0) (ldb (byte 32 0) (aref (a64-v cpu) 0)))))
(defun nvn (name &rest args) (first (trap (concatenate 'string "nvnDlss" name) args nil)))
(defun nvnf (name xs vs) (trap (concatenate 'string "nvnDlss" name) xs vs))
(defun words (at n) (loop for i below n collect (nr32 (+ at (* 4 i)))))
(defun two (name obj outs)
  "a getter's two 32-bit outputs"
  (nw64 outs 0)
  (trap name (list obj outs (+ outs 4)) nil)
  (words outs 2))

(let* ((dev (+ +t-obj-base+ #x40))
       (b (+ +t-obj-base+ #x800))
       (n (+ +t-obj-base+ #x900))
       (p (+ +t-obj-base+ #xC00))
       (ids (+ +t-obj-base+ #xD00))
       (ids2 (+ +t-obj-base+ #xD80))
       (outs (+ +t-obj-base+ #xE00)))
  ;; the builder
  (dotimes (i 24) (nw64 (+ b (* 8 i)) #xAAAAAAAAAAAAAAAA))
  (nvn "NetworkBuilderSetDevice" b dev)
  (nvn "NetworkBuilderSetDefaults" b)
  (t-check "builder defaults: device, max entries, the rest 0"
           (list (= (nvn "NetworkBuilderGetDevice" b) dev) (nvn "NetworkBuilderGetMaxEvaluationEntries" b)
                 (loop for i from 8 below #xC0 by 8 sum (if (= i #x30) 0 (nr64 (+ b i)))) (nr32 (+ b #x30)))
           '(t 1 0 0))
  (nvn "NetworkBuilderSetFlags" b #xFFFFFFFF)
  (nvn "NetworkBuilderSetMethod" b 2)
  (nvn "NetworkBuilderSetPreset" b 4)
  (nvn "NetworkBuilderSetMaxEvaluationEntries" b 3)
  (nvn "NetworkBuilderSetStorage" b #x123000 #x40000)
  (nvn "NetworkBuilderSetOutputResolution" b 1920 1080)
  (dotimes (i 128) (nw8 (+ ids i) i))
  (nvn "NetworkBuilderSetTextureIDs" b #x5550 ids)
  (nvn "NetworkBuilderGetTextureIDs" b ids2)
  (t-check "builder fields"
           (list (ldb (byte 32 0) (nvn "NetworkBuilderGetFlags" b)) (nvn "NetworkBuilderGetMethod" b)
                 (nvn "NetworkBuilderGetPreset" b) (nvn "NetworkBuilderGetMaxEvaluationEntries" b)
                 (nvn "NetworkBuilderGetMemory" b) (nvn "NetworkBuilderGetMemorySize" b)
                 (two "nvnDlssNetworkBuilderGetOutputResolution" b outs)
                 (nvn "NetworkBuilderGetTexturePool" b)
                 (loop for i below 128 always (= (nr8 (+ ids2 i)) i)))
           '(#xFFFFFFFF 2 4 3 #x123000 #x40000 (1920 1080) #x5550 t))
  (t-check "storage size of 3 entries" (nvn "NetworkBuilderGetStorageSize" b) #x130000)
  (flet ((optimal ()
           (dotimes (i 6) (nw32 (+ outs (* 4 i)) 0))
           (list (nvn "NetworkBuilderGetOptimalSettings" b outs (+ outs 4) (+ outs 8) (+ outs 12) (+ outs 16)
                      (+ outs 20))
                 (words outs 6))))
    (t-check "method 2: optimal, smallest, largest" (optimal) '(1 (1920 1080 1901 1069 1920 1080)))
    (nvn "NetworkBuilderSetMethod" b 1)
    (t-check "method 1" (optimal) '(1 (640 360 640 360 640 360)))
    (nvn "NetworkBuilderSetMethod" b 0)
    (nvn "NetworkBuilderSetOutputResolution" b 5 1)
    (t-check "method 0 of 5x1" (optimal) '(1 (3 1 3 1 5 1)))
    (nvn "NetworkBuilderSetOutputResolution" b 1920 1080)
    (t-check "method 0" (optimal) '(1 (1114 626 960 540 1920 1080)))
    (nvn "NetworkBuilderGetOptimalSettings" b outs 0 0 0 0 0)
    (t-check "only the optimal width" (words outs 2) '(1114 626)))

  ;; the network
  (nvn "NetworkBuilderSetFlags" b #xFF)
  (dotimes (i (/ #x258 8)) (nw64 (+ n (* 8 i)) #xAAAAAAAAAAAAAAAA))
  (t-check "initialize" (nvn "NetworkInitialize" n b) 1)
  (t-check "network: device, method, flags, method, preset, render, size"
           (list (= (nr64 (+ n 8)) dev) (words (+ n #x20C) 8) (nr32 (+ n #x22C)))
           '(t (0 #x4E 0 4 1114 626 1920 1080) 0))
  (t-check "network: smallest, largest, output, its largest, builder flags"
           (words (+ n #x230) 9) '(960 540 1920 1080 1920 1080 1920 1080 #xFF))
  (t-check "the rest cleared" (list (nr64 n) (nr64 (+ n #x10)) (nr64 (+ n #x200))) '(0 0 0))
  (nvn "NetworkInitialize" n b)
  (t-check "resize to 1280x720" (nvn "NetworkResize" n 1280 720) 1)
  (t-check "resized: render, size, smallest, largest, output, its largest"
           (list (words (+ n #x21C) 4) (words (+ n #x230) 8))
           '((742 418 1280 720) (640 360 1280 720 1280 720 1920 1080)))
  (t-check "resize past the largest" (list (nvn "NetworkResize" n 2000 720) (words (+ n #x240) 2)) '(0 (1280 720)))
  (t-check "resize rejects non-positive or null"
           (list (nvn "NetworkResize" n 0 720) (nvn "NetworkResize" n 1280 #xFFFFFFFF)
                 (nvn "NetworkResize" 0 640 360) (words (+ n #x240) 2))
           '(0 0 0 (1280 720)))
  (t-check "null init and optimal settings refused"
           (list (nvn "NetworkInitialize" 0 b) (nvn "NetworkInitialize" n 0)
                 (nvn "NetworkBuilderGetOptimalSettings" 0 outs (+ outs 4) 0 0 0 0))
           '(0 0 0))
  (nw64 outs 0)
  (nvn "NetworkBuilderGetOutputResolution" b outs 0)
  (t-check "partial-null pair getter writes only non-null output" (words outs 2) '(1920 0))
  (nvn "NetworkBuilderSetTextureIDs" b #x7770 0)
  (nvn "NetworkBuilderGetTextureIDs" b 0)
  (t-check "SetTextureIDs with null ids still updates pool" (nvn "NetworkBuilderGetTexturePool" b) #x7770)
  (nvn "NetworkFinalize" n)
  (t-check "finalized" (loop for i below #x258 by 8 sum (nr64 (+ n i))) 0)

  ;; the parameters
  (dotimes (i 25) (nw64 (+ p (* 8 i)) #xAAAAAAAAAAAAAAAA))
  (nvn "ParametersSetDefaults" p)
  (t-check "parameters defaults: motion scale, pre-exposure, overlays, the rest"
           (list (two "nvnDlssParametersGetMotionVectorScale" p outs)
                 (second (nvnf "ParametersGetPreExposure" (list p) nil))
                 (words (+ p #xB0) 4)
                 (+ (loop for i below #x58 by 8 sum (nr64 (+ p i))) (nr32 (+ p #x64))
                    (loop for i from #x68 below #xB0 by 8 sum (nr64 (+ p i))) (nr64 (+ p #xC0))))
           (list (list #x3F800000 #x3F800000) #x3F800000 '(#xFFFFFFFF #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF) 0))
  (nvnf "ParametersSetJitterOffset" (list p) (list (f32-bits 0.25) (f32-bits -0.5)))
  (nvnf "ParametersSetMotionVectorScale" (list p) (list (f32-bits 2.0) (f32-bits -3.0)))
  (nvnf "ParametersSetPreExposure" (list p) (list (f32-bits 1.5)))
  (t-check "floats: jitter, motion scale, pre-exposure"
           (list (two "nvnDlssParametersGetJitterOffset" p outs) (two "nvnDlssParametersGetMotionVectorScale" p outs)
                 (second (nvnf "ParametersGetPreExposure" (list p) nil)))
           (list (list (f32-bits 0.25) (f32-bits -0.5)) (list (f32-bits 2.0) (f32-bits -3.0)) (f32-bits 1.5)))
  (nvn "ParametersSetInputColor" p #x10 #x11)
  (nvn "ParametersSetOutputColor" p #x20 #x21)
  (nvn "ParametersSetMotionVectors" p #x30 #x31)
  (nvn "ParametersSetDepth" p #x40 #x41)
  (nvn "ParametersSetBiasCurrentColorMask" p #x50 #x51)
  (nvn "ParametersSetExposureTexture" p #x60 #x61)
  (t-check "texture pairs"
           (list (loop for i below #x50 by 8 collect (nr64 (+ p i))) (nr64 (+ p #x68)) (nr64 (+ p #x70)))
           '((#x10 #x11 #x20 #x21 #x30 #x31 #x40 #x41 #x50 #x51) #x60 #x61))
  (nvn "ParametersSetHistoryReset" p 1)
  (nvn "ParametersSetEvaluationIndex" p #xFFFFFFFE)
  (nvn "ParametersSetInputSubrectangleSize" p 640 360)
  (nvn "ParametersSetInputColorSubrectangleBase" p 1 2)
  (nvn "ParametersSetDepthSubrectangleBase" p 3 4)
  (nvn "ParametersSetMotionVectorSubrectangleBase" p 5 6)
  (nvn "ParametersSetBiasCurrentColorSubrectangleBase" p 7 8)
  (nvn "ParametersSetOutputSubrectangleBase" p 9 #xFFFFFFFF)
  (t-check "reset, index, size, bases"
           (list (nvn "ParametersGetHistoryReset" p) (ldb (byte 32 0) (nvn "ParametersGetEvaluationIndex" p))
                 (two "nvnDlssParametersGetInputSubrectangleSize" p outs)
                 (two "nvnDlssParametersGetInputColorSubrectangleBase" p outs)
                 (two "nvnDlssParametersGetDepthSubrectangleBase" p outs)
                 (two "nvnDlssParametersGetMotionVectorSubrectangleBase" p outs)
                 (two "nvnDlssParametersGetBiasCurrentColorSubrectangleBase" p outs)
                 (two "nvnDlssParametersGetOutputSubrectangleBase" p outs))
           '(1 #xFFFFFFFE (640 360) (1 2) (3 4) (5 6) (7 8) (9 #xFFFFFFFF)))
  (nvn "ParametersSetOverlayDebugLayer" p 1)
  (nvn "ParametersSetOverlayFullScreen" p 0)
  (nvn "ParametersSetOverlayShowNans" p 2)
  (nvn "ParametersSetOverlayJitterDebug" p 3)
  (t-check "overlays" (words (+ p #xB0) 4) '(1 0 2 3)))
