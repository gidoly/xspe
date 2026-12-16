;;;; structs.lisp - the families of the nn hooks and the layouts of the structs they read.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; DEFHOOK-FAMILY and DEFHOOK-STRUCT (hook.lisp): each struct once for each of its layouts, the versions
;;;; that hold it. First taken from ScarletNX's .hook files ([SCARLETNX]).

(in-package :os.horizon.nn)

(defhook-family libc)
(defhook-family libc-str)
(defhook-family libc-wide)
(defhook-family libc-fmt)
(defhook-family alloc)
(defhook-family sync)
(defhook-family cond-var)
(defhook-family os-sync)
(defhook-family os-light)
(defhook-family os-core)
(defhook-family diag)
(defhook-family gs)
(defhook-family codec)
(defhook-family audio-stream)
(defhook-family string)
(defhook-family nn-pl)
(defhook-family nn-audio-out)
(defhook-family nn-audio-device)
(defhook-family nn-audio-in)
(defhook-family nn-audio-applet)
(defhook-family nn-ngc)
(defhook-family nn-pctl)
(defhook-family nn-nsd)
(defhook-family nn-prepo)
(defhook-family nn-fs)
(defhook-family nn-ro)
(defhook-family nn-time)
(defhook-family ext-skyline)
(defhook-family device)
(defhook-family memory-pool)
(defhook-family buffer)
(defhook-family texture)
(defhook-family sampler)
(defhook-family program)
(defhook-family event)
(defhook-family queue)
(defhook-family window)
(defhook-family command-buffer)
(defhook-family state)
(defhook-family dlss)
(defhook-family debug)

(defhook-struct "nn::os::LightEventType" nn-os-light-event-type 0 :key :sdk :lo #x060500 :hi #x0C0302 :size #xC
  :fields ((waiter :u32 #x0) (auto-clear :bool #x4) (initialized :bool #x5)))
(defhook-struct "nn::os::LightEventType" nn-os-light-event-type 1 :key :sdk :lo #x0D0300 :hi #xFFFFFFFF :size #x8
  :fields ((auto-clear :bool #x0) (initialized :bool #x1) (waiter :u32 #x4)))
(defhook-struct "nn::audio::AudioOut" nn-audio-audio-out 0 :key :any :lo #x000000 :hi #xFFFFFFFF :size #x110
  :fields ((sample-rate :u32 #x0) (channel-count :u32 #x4) (sample-format :u32 #x8) (state :u32 #xC) (name :u8 #x10)))
(defhook-struct "nn::prepo::PlayReport" nn-prepo-play-report 0 :key :sdk :lo #x000000 :hi #x0F0000 :size #x38
  :fields ((buffer :addr #x20) (capacity :u64 #x28) (used :u64 #x30)))
(defhook-struct "nn::prepo::PlayReport" nn-prepo-play-report 1 :key :sdk :lo #x0F0000 :hi #xFFFFFFFF :size #x40
  :fields ((buffer :addr #x28) (capacity :u64 #x30) (used :u64 #x38)))
(defhook-struct "nn::prepo::AsyncContext" nn-prepo-async-context 0 :key :sdk :lo #x0F0000 :hi #xFFFFFFFF :size #x10
  :fields ((object :addr #x0) (result :u32 #x8)))
