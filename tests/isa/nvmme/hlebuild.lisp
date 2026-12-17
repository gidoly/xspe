;; The build model of an hle build of the Switch for nvmme (the mme-alu-zero switch, cmake/switch.cmake):
;; loaded right after core, as <build>/gen/build.lisp is.
(in-package :core)
(defmodel build :family build :role :build :machine :nx :mode :hle :features (:mme-alu-zero))
