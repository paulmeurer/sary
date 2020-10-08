 ;;;   -*- Mode: LISP; Package: COMMON-LISP-USER; BASE: 10; Syntax: ANSI-Common-Lisp; -*-

(in-package :cl-user)

(asdf:defsystem :sary
  :name "sary"
  :author "Paul Meurer <paul.meurer@uni.no>"
  :maintainer "Paul Meurer <paul.meurer@uni.no>"
  :licence "Lesser Lisp General Public License"
  :description "Common Lisp API to SARY (suffix arrays implementation)"
  :depends-on (:utilities :encoding :mmap :bitmap :zebu :zebu-compiler :cl-ppcre :qsort :acl-compat)
  :serial t
  :components ((:file "package")
	       (:file "zebu-special-lex-cats")
	       (:file "searcher")
	       (:file "bsearch")
	       (:file "sary-regexp")
	       (:file "regexp-parser")
	       (:file "cl-ppcre-mmap")))

:eof
