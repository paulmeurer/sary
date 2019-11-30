;; -*- Mode: lisp; Syntax: ansi-common-lisp; Package: CL-SARY; Base: 10 -*-
;;
;; License: LLGPL
;;
;; paul.meurer@uni.no
;; Uni Research
;; http://www.uni.no/

(in-package :sary)

#+test
(time
 (make-instance 'korpuskel::sary-regexp :searcher (korpuskel::searcher (aref (korpuskel::attributes (korpuskel::get-corpus "avis-old")) 0))
		:regexp "G.*a.a.a.a.ay*"))

#+test
(print (getf (korpuskel::analyze-regexp (korpuskel::read-parser ".*a.b.c.*" :grammar (korpuskel::find-grammar "regexp-parser")) 3) :patterns))

#+test
(print (korpuskel::read-parser ".*ac-b.c.*" :grammar (korpuskel::find-grammar "regexp-parser")))

#+test
(let ((query1 (sary-search *searcher* :string "hal"))
      (query2 (sary-search *searcher* :string "fi"))
      (count 0))
  (sort-matches query1)
  (sort-matches query2)
  (with-slots (searcher first last sorted-matches) query1
    (with-slots (array text) searcher
      (loop for text-pos across sorted-matches
	   with start and end and cursor = 0
	 do (multiple-value-setq (start end) (sary-line-start-end-pos text text-pos))
	   (loop while (and (< cursor (length (sorted-matches query2)))
			    (< (aref (sorted-matches query2) cursor) (+ text-pos (length (pattern query1)))))
	      do (incf cursor))
	 while (< cursor (length (sorted-matches query2)))
	 when (<= (aref (sorted-matches query2) cursor) end)
	 do (print (sary-get-line text text-pos))
	   (incf count))))
  (print count))

(defmethod sary-query-p ((q t)) nil)
(defmethod sary-query-p ((q sary-query)) t)

;; pattern is a(n ordered) list of strings
;; fix threshold
;; called from regexp-parser.lisp
(defmethod build-query-chain ((searcher sary-searcher) pattern &key (threshold 1000) exactp (max-length 2) flag)
  ;; query-chain is a list of sary-queries corresponding to list of strings in pattern 
  #+debug(debug pattern)
  (let ((query-chain (mapcar (lambda (p)
			       (cond ((consp p)
				      (assert (eq (car p) :not))
				      (sary-search searcher
						   :string (cadr p)
						   :case-insensitive-mode (eq flag :case-insensitive)
						   :invertedp t))
				     (t
				      (sary-search searcher
						   :string p
						   :case-insensitive-mode (eq flag :case-insensitive)))))
			     pattern)))
    #+debug(debug query-chain)
    (if exactp
	query-chain
	(let ((sorted-query-chain (sort (copy-seq query-chain) #'< :key #'count-occurrences)))
	  (loop for q in query-chain
	     when (or (eq q (car sorted-query-chain))
		      (and (or (null threshold)
			       #+orig(> (count-occurrences (car query-chain)) threshold)
			       (< (count-occurrences q)
				  (* 4 (count-occurrences (car sorted-query-chain))))
			       )
			   (< (position q (cdr sorted-query-chain)) (1- max-length))))
	     collect q)))))

#+test
(eval-query-chain korpuskel::*searcher*
		  (print (build-query-chain korpuskel::*searcher* (list "syk" "fly" "ger") :exactp t))
		  #'print)

;; If there is more than one query in the query chain, matches for each query are sorted according
;; to text position (in sort-matches()).
;; Then, the matches of the pivot query (the one with fewest matches) are looped through and the other
;; queries are checked whether there is a match in the correct distance from the pivot query match.
;; Here, it is crucial that matches are sorted (which is costly), making it possible to loop through
;; the query matches in parallel.
;; If there is a common match, fun() is called on the matching line.
;; TODO: Alternative implementation: use a bitmap for each query; thus, the sorting step is unnecessary.
;; Bitmaps can be traversed efficiently using the the techniques in bitmap.lisp (#_memcmp etc.).
(defmethod eval-query-chain ((searcher sary-searcher) query-chain fun &key &allow-other-keys)
  (with-slots (array text) searcher
    ;;(print (list :sorting query-chain))
    (mapc (lambda (q) (sort-matches q :sortp (cdr query-chain))) query-chain)
    ;;(print :sorted)
    (let ((pivot nil)
	  (right-chain nil)
	  (left-chain nil)
	  (count 0)
	  ;;(bitmap (korpuskel::get-bitmap ... 
	  )
      (loop for (q . right) on query-chain
	 when (and (sary-query-p q)
		   (or (null pivot)
		       (> (count-occurrences pivot)
			  (count-occurrences q))))
	 do (setf pivot q
		  right-chain right))
      (loop for q in query-chain
	 until (eq q pivot)
	 do (push q left-chain))
      ;;(describe pivot)
      ;;(print (list left-chain pivot right-chain))
      (loop for text-pos across (sorted-matches pivot)
	 with start
	 and end
	 and right-cursors = (mapcar (lambda (q) (declare (ignore q)) 0) right-chain)
	 and left-cursors = (mapcar (lambda (q) (declare (ignore q)) 0) left-chain)
	 do (multiple-value-setq (start end) (sary-line-start-end-pos text text-pos))
	 (when (loop with right-pmp = (+ text-pos (length (pattern pivot)))
		  for q in right-chain
		  and rc on right-cursors
		  do (loop while (and (< (car rc) (length (sorted-matches q)))
				      (< (aref (sorted-matches q) (car rc))
					 right-pmp))
			do (incf (car rc)))
		  always (and (< (car rc) (length (sorted-matches q)))
			      (<= (aref (sorted-matches q) (car rc)) end))
		  while (< (car rc) (length (sorted-matches q)))
		  do (setf right-pmp (+ (aref (sorted-matches q) (car rc)) (length (pattern q)))))
	   (when (loop with left-pmp = text-pos
		    for q in left-chain
		    and rc on left-cursors
		    do (loop while (and (< (car rc) (length (sorted-matches q)))
					(< (aref (sorted-matches q) (car rc)) start))
			  do (incf (car rc)))
		    always (and (< (car rc) (length (sorted-matches q)))
				(<= (+ (aref (sorted-matches q) (car rc)) (length (pattern q)))
				    left-pmp))
		    while (< (car rc) (length (sorted-matches q)))
		    do (setf left-pmp (aref (sorted-matches q) (car rc))))
	     ;;(format t "~&start: ~d, end: ~d, l: ~d, rpos: ~d " start end (length (sorted-matches (car right-chain))) (car right-cursors))
	     (funcall fun (sary-get-line/ucs2 text text-pos))
	     (incf count))))
      count)))

#+test
(defparameter *searcher* (make-instance 'sary-searcher :text-file "projects:korpuskel;data;avis-old;word.vert"))

#+test
(eval-query-chain *searcher* (list (sary-search *searcher* :string "fl")
				   (sary-search *searcher* :string "rfø")
				   (sary-search *searcher* :string "se"))
		  #'print)

#+test
(eval-query-chain *searcher* (list (sary-search *searcher* :string "axa")))

#+test
(print (sary-search *searcher* :string "axa"))

;; (export '(build-query-chain eval-query-chain))

:eof
