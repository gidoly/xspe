;; Build model for a host without hardware 16-byte CAS (e.g. riscv64):
;; :a64-cas is on, :host-cas128 is off, so A64 store-exclusives and LSE atomics
;; keep line-locked to serialize 128-bit fallback CAS with narrower atomics.
(in-package :core)

(defmodel build :family build :role :build :machine :test :mode :hle
  :features (:a64-cas :ppc-cas :spu-cas))
