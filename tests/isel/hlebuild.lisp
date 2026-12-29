;; A build model whose one switch is XSPE_HLE (cmake/switch.cmake), loaded before A64's description:
;; FP operations omit cumulative FPSR flag writes, as in HLE machine builds.
(in-package :core)

(defmodel build :family build :role :build :features (:hle))
