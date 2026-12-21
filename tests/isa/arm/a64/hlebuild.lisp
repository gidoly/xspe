;; an hle build of the Switch, as configure writes <build>/gen/build.lisp (docs/design.md, "Build switches")
(in-package :core)
(defmodel build :family build :role :build :machine :nx :mode :hle :features (:hle))
