
(defpackage #:translator
  (:use #:cl)
  (:export valid-length-p
           process-and-split-line
           get-command-type
           arg1
           arg2
           numbered-label
           function-label
           format-label
           cc
           a-find))

(in-package #:translator)
