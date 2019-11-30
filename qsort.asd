 ;;;   -*- Mode: LISP; Package: COMMON-LISP-USER; BASE: 10; Syntax: ANSI-Common-Lisp; -*-

(in-package :cl-user)

(asdf:defsystem :qsort
  :name "qsort"
  :author "Paul Meurer <paul.meurer@uni.no>"
  :maintainer "Paul Meurer <paul.meurer@uni.no>"
  :licence "Lesser Lisp General Public License"
  :description "Multikey quicksort implementation, from SARY)"
  :depends-on (:mmap)
  :serial t
  :components ((:file "mkqsort")))

:eof
