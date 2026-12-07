;; The build model of an hle build of the Switch, for the GPU's choices that differ by mode (cmake/switch.cmake): the
;; GMMU's page tables in the sparse form (pt-sparse) and the macro unit's ALU (mme-alu-zero). Loaded right after
;; core, as <build>/gen/build.lisp is. The tests without it have no build model: every switch off, as in mle.
(in-package :core)
(defmodel build :family build :role :build :machine :nx :mode :hle :features (:hle :pt-sparse :mme-alu-zero))
