(in-package "CL-USER")

;; for debugging
(proclaim '(optimize (safety 3) (debug 3)))

(defpackage "SARY"
  (:use common-lisp u #+allegro "MP" #-allegro "ACL-COMPAT.MP"
	zebu bitmap mmap qsort)
  (:export #:sary-regexp #:regexp #:evaluated-p #:match-bitmap #:string-cache
	   #:sary-search #:sary-searcher #:sary-get-line/ucs2
	   #:patterns #:flag #:scanner #:searcher #:exactp #:negatedp #:mmap-regexp-matches-p
	   #:sary-multikey-qsort
	   #:build-query-chain #:eval-query-chain))

:eof
