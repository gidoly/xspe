;; the build model of a test of the CAS switches (cmake/switch.cmake: a64-cas,
;; ppc-cas, spu-cas, on with XSPE_THREADS_HOST): each ISA's store-exclusives as host
;; compare-and-swaps. A test loads it right after core, as a build loads
;; <build>/gen/build.lisp; with one thread the results are those without it.
(in-package :core)

(defmodel build :family build :role :build :machine :test :mode :hle
  :features (:a64-cas :host-cas128 :ppc-cas :spu-cas))
