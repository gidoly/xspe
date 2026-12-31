;; HLE Switch build model with :threads-host enabled for async GPU unit tests.
(in-package :core)
(defmodel build :family build :role :build :machine :nx :mode :hle :features (:shm-alias :threads-host :gpu-thread :nv-short-wait :pt-sparse))
