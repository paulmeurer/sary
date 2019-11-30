;; -*- Mode: lisp; Syntax: ansi-common-lisp; Package: TIGER-SEARCH; Base: 10; Readtable: sql-readtable -*-
;;
;; Copyright (c) 2014, Paul Meurer, Uni Research AS; University of Bergen
;; http://www.computing.uni.no/units/clu
;; http://clarino.uib.no
;; All rights reserved.
;; 
;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:
;;     * Redistributions of source code must retain the above copyright
;;       notice, this list of conditions and the following disclaimer.
;;     * Redistributions in binary form must reproduce the above copyright
;;       notice, this list of conditions and the following disclaimer in the
;;       documentation and/or other materials provided with the distribution.
;;     * Neither the name of Uni Research AS or University of Bergen nor the
;;       names of its contributors may be used to endorse or promote products
;;       derived from this software without specific prior written permission.
;; 
;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
;; ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
;; WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL UNI RESEARCH AS OR THE UNIVERSITY OF BERGEN BE LIABLE
;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
;; (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
;; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
;; ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;; SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;;
;; Parser for Korpuskel string regexp

(in-package :sary)

(use-package :zebu)

;; see also initialize-instance() for this class
(defclass sary-regexp ()
  ((regexp :initform nil :initarg :regexp #-sbcl :reader #+sbcl :accessor regexp)
   (flag :initform nil :initarg :flag :reader flag)
   (exactp :initform nil :initarg :exactp :reader exactp) ;; no need to run regexp filter on sary matches?
   (patterns :initform nil :initarg :patterns :reader patterns)
   (searcher :initform nil :initarg :searcher :reader searcher)
   (scanner :initform nil :initarg :scanner :reader scanner)
   ;; list of matches
   (string-cache :initform (dat::make-tree-set) :accessor string-cache)
   (bitmap :initform nil :accessor match-bitmap) ;; bitmap of lexicon size; match id positions are set to 1
   (evaluated-p :initform nil :reader evaluated-p)
   (count :initform nil :reader matches-count)
   (negatedp :initform nil :initarg :negatedp :reader negatedp)
   ))

;; TODO: cf. korpuskel::regchar-p()
(defun regchar-p (c prev-c)
  ;;(print (list prev-c c))
  (or #+ignore(and (eq prev-c #\\) ;; escape char
	   (find c "^()[].+*\\"))
      (and (not prev-c)
	   (not (find c "^()[].+*\\")))))

(defun escaped-char-p (c prev-c)
  ;;(print (list :prev-c prev-c :c c ))
  ;;(declare (ignore c))
  (or (and (not prev-c)
	   (eq c #\\))
      (and (eq prev-c #\\))))

#+test
(print (read-parser "a[x-z]\\w*" :grammar (find-grammar "sary-regexp-parser")))
#+test
(print (read-parser "\\*\\w\\w" :grammar (find-grammar "sary-regexp-parser")))
#+test
(print (read-parser "\\w" :grammar (find-grammar "sary-regexp-parser")))

(defun build-regular-expression (list)
  (cond ((not (cdr list))
	 (car list))
	(t
	 (let ((disjunct ())
	       (disjuncts ())
	       (conjunct ())
	       (conjuncts ())
	       (summand ())
	       (difference ()))
	   (loop for (elt . rest) on list by #'cddr
	      do (case (car rest)
		   (:seq
		    (push elt conjunct))
		   (:and
		    (push elt conjunct)
		    (cond ((cdr conjunct)
			   (push (cons :seq (nreverse conjunct)) conjuncts)
			   (setf conjunct ()))
			  (t
			   (push (car conjunct) conjuncts)
			   (setf conjunct ()))))
		   (:or
		    (push elt conjunct)
		    (cond ((cdr conjunct)
			   (push (cons :seq (nreverse conjunct)) conjuncts)
			   (setf conjunct ()))
			  (t
			   (push (car conjunct) conjuncts)
			   (setf conjunct ())))
		    (setf disjunct conjuncts
			  conjuncts ())
		    (cond ((cdr disjunct)
			   (push (cons :and (nreverse disjunct)) disjuncts)
			   (setf disjunct ()))
			  (t
			   (push (car disjunct) disjuncts)
			   (setf disjunct ()))))
		   (otherwise
		    (push elt conjunct)
		    (cond ((cdr conjunct)
			   (push (cons :seq (nreverse conjunct)) conjuncts)
			   (setf conjunct ()))
			  (t
			   (push (car conjunct) conjuncts)
			   (setf conjunct ())))
		    (setf disjunct conjuncts
			  conjuncts ())
		    (cond ((cdr disjunct)
			   (push (cons :and (nreverse disjunct)) disjuncts)
			   (setf disjunct ()))
			  (t
			   (push (car disjunct) disjuncts)
			   (setf disjunct ())))
		    (setf summand disjuncts
			  disjuncts ())
		    (cond ((cdr summand)
			   (push (cons :or (nreverse summand)) difference)
			   (setf summand ()))
			  (t
			   (push (car summand) difference)
			   (setf summand ()))))))
	   (if (cdr difference)
	       (cons :minus (nreverse difference))
	       (car difference))))))

(defun compile-regexp-parser ()
  (let ((*warn-conflicts* t)
	(*allow-conflicts* t)
	(zb-file (translate-logical-pathname "projects:sary;regexp-parser.zb"))
	(tab-file (translate-logical-pathname"projects:sary;regexp-parser.tab")))    
    (zebu-compile-file zb-file :output-file tab-file)
    (zebu-load-file tab-file)))

(compile-regexp-parser)

#+test
(print (read-parser "a[^b-csd]d" :grammar (find-grammar "sary-regexp-parser")))


#+test
(print (parse-cqp-expression "'a[^xazA-Z]d'"))

#+test
(pprint (parse-regular-expression "a(bv|cv)"))

#+test
(pprint (read-parser "a(b|c)(d(i|j|k))" :grammar (find-grammar "sary-regexp-parser")))
#+test
(pprint (build-or-graph (read-parser "a+(b|c)d*(1(2|3|4)|f)" :grammar (find-grammar "sary-regexp-parser"))))
#+test
(pprint (expand-kleene-plus (build-or-graph (read-parser "(a|b)+f(d|b)+" :grammar (find-grammar "sary-regexp-parser")))))
#+test
(pprint (expand-kleene-plus (print (build-or-graph (read-parser "\\w\\w" :grammar (find-grammar "sary-regexp-parser"))))))

(defun flatten (list-or-atom op)
  (if (atom list-or-atom)
      list-or-atom
      (let ((flat-list (collecting
			 (dolist (e list-or-atom)
			   (if (or (atom e) (not (eq (car e) op)))
			       (collect e)
			       (collect-append (cdr e)))))))
	(if (cdr flat-list)
	    (cons op flat-list)
	    (car flat-list)))))

;; X+a -> X*Xa, aX+ -> aXX*
(defun expand-kleene-plus (parse-tree)
  ;;(print parse-tree)
  (let ((expanded-p nil))
    (labels ((right-char-count (list)
	       (or (position-if-not #'characterp list)
		   (length list)))
	     (walk (branch lcc rcc)
	       ;;(print (list :lcc lcc :rcc rcc :branch branch))
	       (cond ((atom branch)
		      branch)
		     ((eq (car branch) :or)
		      (cons :or (mapcar (lambda (disj)
					  (walk disj 1 1))
					(cdr branch))))
		     ((eq (car branch) :+)
		      (setf expanded-p t)
		      (flatten (if (> lcc rcc) 
				   (list (copy-tree (cadr branch))
					 (list :* (cadr branch)))
				   (list (list :* (cadr branch))
					 (copy-tree (cadr branch))))
			       :seq))
		     ((eq (car branch) :*)
		      branch)
		     ((eq (car branch) :char-class)
		      ;;(debug branch)
		      (setf expanded-p t)
		      :dot)
		     (t
		      (flatten (let ((left-char-count 1)) 
				 (loop for (e . rest) on (cdr branch)
				    collect (cond ((characterp e)
						   (prog1 e
						     (incf left-char-count)))
						  (t
						   (prog1 (walk e
								left-char-count
								(if rest (right-char-count rest) rcc))
						     (setf left-char-count 0))))))
			       (car branch))))))
      (let* ((expanded-tree (walk parse-tree 1 1))
	     (res (if expanded-p
		      (expand-kleene-plus (build-or-graph expanded-tree))
		      parse-tree)))
	;;(debug res)
	(assert (and (eq (car res) :or)
		     (loop for disj in (cdr res)
			always (eq (car disj) :seq))))
	res))))

#+test
(print (analyze-regexp '(:OR (:SEQ :dot-star #\a #\a (:* (:seq :dot-star #\c)) #\b :dot-star)) 3))

;; X*a -> (X*X|e)a, aX* -> a(XX*|e)
;; iteratively until longest expanded acyclic substring has length >= level
;; could be refined for cases like aa(.*c)*b -> aa.*c(.*c)*b|aab where (..)* is expanded in wrong direction
(defun expand-kleene-star (disjunct level)
  (let ((expanded-p nil)
	(msl (max-substring-length disjunct)))
    ;;(print (list :level level :msl msl :disjunct disjunct))
    (if (< level msl)
	disjunct
	(labels ((right-char-count (list)
		   (position-if-not #'characterp list))
		 (walk (branch lcc rcc)
		   ;;(print (list :lcc lcc :rcc rcc :branch branch))
		   (cond ((atom branch)
			  branch)
			 (expanded-p
			  branch)
			 ((eq (car branch) :or)
			  (cons :or (mapcar (lambda (disj)
					      (walk disj 1 1))
					    (cdr branch))))
			 ((and (eq (car branch) :*)
			       (or (= lcc msl) (= rcc msl)) ;; only expand if it is worth while!
			       (or (> lcc 0) (> rcc 0)) (< lcc level) (< rcc level)
			       )
			  ;;(print (list msl lcc rcc))
			  (setf expanded-p t)
			  ;;(print :expanded)
			  (flatten (list (flatten (if (> lcc rcc) 
						      (list (copy-tree (cadr branch))
							    branch)
						      (list branch
							    (copy-tree (cadr branch))))
						  :seq)
					 :epsilon)
				   :or))
			 ((eq (car branch) :*)
			  branch)
			 ((eq (car branch) :?) ;; should be handled like :*
			  branch)
			 ((eq (car branch) :not)
			  ;; this could be refined. `[^abc]' is replaced by `.'
			  :dot)
			 ((eq (car branch) :range) ;; expand char range to distjunction of chars, or to :dot if too many chars
			  (let ((start-code (char-code (cadr branch)))
				(end-code (char-code (caddr branch))))
			    (if (< (- end-code start-code) 10)
				(cons :or (loop for code from start-code to end-code
					     collect (code-char code)))
				:dot)))
			 ((eq (car branch) :char-class) ;; hand over to cl-ppcre
			  :dot)
			 (t
			  (flatten (let ((left-char-count 1)) 
				     (collecting
				       (loop for (e . rest) on (cdr branch)
					  do (cond ((characterp e)
						    (collect e)
						    (incf left-char-count))
						   ((and (eq e :epsilon)
							 (eq (car branch) :seq))
						    nil)
						   (t
						    (collect (walk e
								   left-char-count
								   (cond ((null rest)
									  rcc)
									 (t
									  (or (right-char-count rest)
									      (+ (length rest) rcc))))))
						    (setf left-char-count 0))))))
				   (car branch))))))
	  (values (walk disjunct 1 1)
		  expanded-p)))))

;; max(s_i)
(defun max-substring-length (disjunct)
  (let ((max 0)
	(count 1)
	(strictp t))
    (dolist (e disjunct)
      (cond ((characterp e)
	     (incf count))
	    ((eq e :dot)
	     (setf max (max max count)
		   strictp nil
		   count 0))
	    ((eq e :dot-star)
	     (setf max (max max count)
		   count 0))
	    (t
	     (setf max (max max count)
		   strictp nil
		   count 0))))
    (incf count)
    (setf max (max max count))
    (values max strictp)))

(defparameter +left-boundary-char+ #\newline)
(defparameter +right-boundary-char+ #\null)

#+test
(:DISJUNCTIONS
 ((:SEQ :DOT (:* (:NOT (:OR #\! #\?))) :DOT)
  (:SEQ :DOT)
  (:SEQ NIL)))

(defun maximal-string-pattern (disjunct)
  (assert (eq (car disjunct) :seq))
  #+debug(print (list :disjunct disjunct))
  (let* ((max 0)
	 (count 1)
	 (strictp t)
	 (chars (list +left-boundary-char+))
	 (pattern
	  (collecting
	    (dolist (e (cdr disjunct))
	      (cond ((null e)
		     nil)
		    ((characterp e)
		     (push e chars)
		     (incf count))
		    ((eq e :dot)
		     (unless (or (null chars)
				 (and (= (length chars) 1)
				      (or (eq (car chars) +left-boundary-char+)
					  (eq (car chars) +right-boundary-char+))))
		       (collect (coerce (nreverse chars) 'string)))
		     (setf chars ()
			   max (max max count)
			   strictp nil
			   count 0))
		    ((eq e :dot-star)
		     (unless (or (null chars)
				 (and (= (length chars) 1)
				      (or (eq (car chars) +left-boundary-char+)
					  (eq (car chars) +right-boundary-char+))))
		       (collect (coerce (nreverse chars) 'string)))
		     (setf chars ()
			   max (max max count)
			   count 0))
		    (t
		     (unless (or (null chars)
				 (and (= (length chars) 1)
				      (or (eq (car chars) +left-boundary-char+)
					  (eq (car chars) +right-boundary-char+))))
		       (collect (coerce (nreverse chars) 'string)))
		     (setf chars ()
			   max (max max count)
			   strictp nil
			   count 0))))
	    (incf count)
	    (push +right-boundary-char+ chars)
	    (unless (and (= (length chars) 1)
			 (or (eq (car chars) +left-boundary-char+)
			     (eq (car chars) +right-boundary-char+)))
	      (collect (coerce (nreverse chars) 'string)))
	    (setf max (max max count)))))
    (list pattern strictp)))

(defun analyze-regexp (parse-tree level)
  ;;(debug parse-tree) (debug level)
  (labels ((walk (disjunctions)
	     (collecting
	       (dolist (disj disjunctions) ;; disj is (:seq ...)
		 (multiple-value-bind (expansion expanded-p)
		     (expand-kleene-star disj level)
		   #+debug (print (list :expanded-p expanded-p :expansion expansion))
		   (let ((expansion (cdr (expand-kleene-plus (build-or-graph expansion)))))
		     (if expanded-p
			 (collect-append (walk expansion))
			 (collect-append expansion))))))))
    (let ((disjunctions (walk (cdr (expand-kleene-plus (build-or-graph parse-tree))))))
      (list :disjunctions disjunctions
	    :patterns (delete-duplicates (mapcar #'maximal-string-pattern disjunctions)
					 :test (lambda (p1 p2) (tree-equal p1 p2 :test #'equal)))))))

#+test
(print (analyze-regexp '(:* (:OR (:RANGE #\a #\k))) 3))
#+test
(print (analyze-regexp '(:not "<@det") 3))

#+test
(print (expand-kleene-plus '(:OR (:SEQ #\a (:NOT (:OR #\x (:RANGE #\a #\d) #\c)) #\d))))
#+test
(print (analyze-regexp '(:OR (:SEQ #\a (:NOT (:OR #\x (:RANGE #\a #\d) #\c)) #\d)) 3))
#+test
(print (analyze-regexp '(:OR (:SEQ :dot-star #\a (:* #\b) #\c :dot-star)) 4))
#+test
(print (analyze-regexp '(:OR (:SEQ :dot-star #\a #\a (:* (:seq :dot-star #\c)) :dot-star)) 6))

#+test
(defparameter *searcher* (make-instance 'sary-searcher :text-file "projects:korpuskel;data;avis-old;word.vert"))

#+test
(eval-query-chain *searcher* (list (sary-search *searcher* :string "axa")
				   (sary-search *searcher* :string "fla")
				   (sary-search *searcher* :string "ske"))
		  #'print)

(defmethod sary-regexp-p ((obj t)) nil)

(defmethod sary-regexp-p ((obj sary-regexp)) t)

(defmethod print-object ((sr sary-regexp) stream)
  (with-slots (regexp string-cache evaluated-p count) sr
    (print-unreadable-object (sr stream :type t :identity t)
      (format stream "~s (length=~a; count=~a)"
	      regexp
	      (if evaluated-p (dat::string-set-length string-cache) "-")
	      count))))

;".* (fem|eint) ([^|]+ )?(fem|eint) .*" 
;(:SEQ (:* :DOT) #\  (:OR (:SEQ #\f #\e #\m) (:SEQ #\e #\i #\n #\t)) #\  (:? (:SEQ (:+ (:NOT (:OR #\|))) #\ )) (:OR (:SEQ #\f #\e #\m) (:SEQ #\e #\i #\n #\t)) #\  (:* :DOT)) 

#+test
(let* ((corpus (get-corpus "ask"))
       (query (compile-regexp corpus (parse-cqp-expression "[features = ('dem' | !'mask')]")))
       (count 0))
  (time (run-query query corpus (lambda (&rest rest) (declare (dynamic-extent rest)) rest (incf count))))
  (print count))

;; TODO: put into Zebu package/system
(defvar *zebu-lock* (make-process-lock :name "Zebu Parse Lock"))

(defmethod initialize-instance :after ((sr sary-regexp) &key (evalp t) attribute-size &allow-other-keys)
  (with-slots (regexp flag exactp searcher scanner patterns bitmap evaluated-p count) sr
    ;;;(print (list :patterns patterns :exactp exactp))
    (unless patterns
      (setf scanner (cl-ppcre::mmap-create-scanner (concat "^(" regexp ")$")
						   :case-insensitive-mode (eq flag :case-insensitive))
	    patterns (getf (analyze-regexp
			    (with-process-lock (*zebu-lock*)
			      (read-parser regexp :grammar (find-grammar "sary-regexp-parser")))
			    3)
			   :patterns)))
    #+debug(print (list :evalp evalp :patterns patterns :flag flag))
    ;;(describe scanner)
    (when evalp
      (let ((query-chain-list
	     (mapcar (lambda (pattern+strictp)
		       (build-query-chain searcher (remove-duplicates (car pattern+strictp) :test #'equal)
					  :exactp exactp :flag flag))
		     patterns)))
	#+debug(debug query-chain-list)
	(unless nil ;;(> complexity complexity-threshold)
	  (dolist (query-chain query-chain-list)
	    ;;(debug query-chain)
	    (when t ;; query-chain ;; new
	      (let ((partial-bitmap (eval-sary-regexp sr query-chain :lexicon-size attribute-size)))
		(cond ((null partial-bitmap)
		       nil)
		      (bitmap
		       (bitmap-or bitmap partial-bitmap))
		      (t
		       (setf bitmap partial-bitmap))))))
	  (when (negatedp sr)
	    (let ((temp-bitmap (make-bitmap attribute-size :fill t :alignment 14)))
	      (bitmap-map-bits bitmap (lambda (i) (setf (get-bit temp-bitmap i) 0)))
	      (setf bitmap temp-bitmap)))
	  (setf count (if bitmap (bitmap-count-bits bitmap) 0))
	  (setf evaluated-p t))))))

(defmethod eval-sary-regexp ((sr sary-regexp) query-chain &key lexicon-size)
  #+debug(print (list :query-chain query-chain :lexicon-size lexicon-size))
  (with-slots (regexp flag searcher scanner exactp evaluated-p) sr
    (cond ((null query-chain) ;; means full lexicon
	   (let ((bitmap (make-bitmap lexicon-size :alignment 14 :fill t))) ;; new
	     (unless exactp
	       (with-slots (array text) searcher
		 (loop with start and end and val-id
		    for pos from 0 below (bm::bitmap-size bitmap)
		    for text-pos = (text-pos array (* pos +elt-size+))
		    do (multiple-value-setq (start end val-id) (sary-line-start-end-pos text text-pos))
		    unless (mmap-regexp-matches-p scanner text start end)
		    do (setf (get-bit bitmap val-id) 0))))
	     bitmap))
	  ((not (loop for q in query-chain
		   always (or (searcher-first q)
			      (and (eq flag :case-insensitive) (match-list q)))))
	   nil)
	  (t
	   #+orig
	   (unless (loop for q in query-chain
		      always (or (searcher-first q)
				 (and (eq flag :case-insensitive) (match-list q))))
	     (return-from eval-sary-regexp nil))
	   #+debug(print (list :query-chain query-chain :exactp exactp))
	   (with-slots (array text) searcher
	     (let* ((first-query (car query-chain)) 
		    (bitmap (make-bitmap lexicon-size :alignment 14 :fill (invertedp first-query)))
		    (temp-bitmap (make-bitmap lexicon-size :clear nil :alignment 14))
		    (bit (if (invertedp first-query) 0 1)))
	       (if (and (eq flag :case-insensitive) (match-list first-query))
		   (loop with start and end and val-id and val-count
		      for (match first last) in (match-list (car query-chain))
		      do (loop for pos from first to last
			    for text-pos = (text-pos array (* pos +elt-size+))
			    do (multiple-value-setq (start end val-id val-count)
				 (sary-line-start-end-pos text text-pos))
			    when (or (cdr query-chain)
				     exactp
				     (mmap-regexp-matches-p scanner text start end))
			    do (setf (get-bit bitmap val-id) bit)))
		   (loop with start and end and val-id and val-count
		      for pos
		      from (searcher-first (car query-chain))
		      to (searcher-last (car query-chain))
		      for text-pos = (text-pos array (* pos +elt-size+))
		      do (multiple-value-setq (start end val-id val-count)
			   (sary-line-start-end-pos text text-pos))
			#+debug(print (list :pos pos :text-pos text-pos :start start :end end
					    :line (sary-get-line/ucs2 text (1+ text-pos)))) 
		      when (or (cdr query-chain)
			       exactp
			       (mmap-regexp-matches-p scanner text start end))
		      do (setf (get-bit bitmap val-id) bit)
			#+debug(print (list val-id bit))))
	       ;; test
	       #+why
	       (when (invertedp first-query)
		 (set-bit bitmap (debug (1- lexicon-size)) 0)
		 ;(set-bit bitmap (- lexicon-size 2) 0)
		 ) ;; why?
	       (when (cdr query-chain)
		 (loop 
		    for (q . rest) on (cdr query-chain)
		    for invertedp = (invertedp q)
		    do (clear-bitmap temp-bitmap)
		    (if (and (eq flag :case-insensitive) (match-list q))
			(loop with start and end and val-id
			   for (match first last) in (match-list q)
			   do (loop for pos from first to last
				 for text-pos = (text-pos array (* pos +elt-size+))
				 do (multiple-value-setq (start end val-id) (sary-line-start-end-pos text text-pos))
				 when (and (= (get-bit bitmap val-id) 1)
					   (or rest
					       exactp
					       ;; strictp
					       (mmap-regexp-matches-p scanner text start end)
					       ))
				 do (setf (get-bit temp-bitmap val-id) 1)))
			(loop with start and end and val-id
			   for pos from (searcher-first q) to (searcher-last q)
			   for text-pos = (text-pos array (* pos +elt-size+))
			   do (multiple-value-setq (start end val-id) (sary-line-start-end-pos text text-pos))
			   (when (and (= (get-bit bitmap val-id) 1)
				      (or rest
					  exactp
					  ;; strictp
					  (mmap-regexp-matches-p scanner text start end)))
			     (if invertedp
				 (setf (get-bit bitmap val-id) 0) ;; when q is inverted we only need to set bits to zero where q has a match
				 (setf (get-bit temp-bitmap val-id) 1)))))
		    (unless invertedp
		      (let ((tmp temp-bitmap)) ;; swap the bitmaps
			(setf temp-bitmap bitmap bitmap tmp)))))
	       bitmap))))))

#+test
(let* ((corpus (get-corpus "elev-test"))
       (query (compile-regexp corpus (parse-cqp-expression "/.*e.*/"))))
  (run-query query corpus (lambda (&rest rest) (declare (dynamic-extent rest)) rest)))

(defmethod regexp-matches-p ((sr sary-regexp) (key string))
  (regexp-matches-p (scanner sr) key))

(defmethod mmap-regexp-matches-p ((sr sary-regexp) mmap text-pos &optional text-end-pos)
  (mmap-regexp-matches-p (scanner sr) mmap text-pos text-end-pos))

;; see http://www.weitz.de/cl-ppcre/
(defmethod mmap-regexp-matches-p ((scanner t) mmap text-pos &optional text-end-pos)
  (let ((text-end-pos (or text-end-pos (mmap-vector-size mmap))))
    #+debug(print (list :scanner scanner))
    (cl-ppcre::mmap-scan scanner (mmap-vector-address mmap)
			 :start text-pos
			 :end text-end-pos)))

;; returns (:or (:seq ...) ... (:seq ...))
(defun build-or-graph (parse-tree)
  ;;(print (list :parse-tree parse-tree))
  (labels ((distribute-or (branch)
	     ;;(print (list :branch branch))
	     (cond ((null branch)
		    (list ()))
		   ((and (consp (car branch))
			 (eq (caar branch) :or))
		    (let ((children (distribute-or (cdr branch))))
		      (collecting
			(dolist (disj (cdar branch))
			  ;;(print (list :disj disj))
			  (cond ((and (consp disj)
				      (eq (car disj) :or))
				 (dolist (d (distribute-or (list disj)))
				   (dolist (child children)
				     (collect (append d child)))))
				((and (consp disj)
				      (eq (car disj) :seq))
				 (dolist (child children)
				   (dolist (d (distribute-or (cdr disj)))
				     (collect (append d child)))))
				((eq disj :epsilon)
				 (collect-append children))
				(t
				 (dolist (child children)
				   (collect (cons disj child)))))))))
		   ((find (car branch) '(:* :+ :?))
		    (list branch))
		   (t
		    (let ((children (distribute-or (cdr branch))))
		      (collecting
			(dolist (child children)
			  (collect (cons (car branch) child)))))))))
    (if (or (atom parse-tree)
	    (not (find (car parse-tree) '(:or :seq))))
	`(:or (:seq ,parse-tree))
	(let* ((res (flatten (distribute-or (if (eq (car parse-tree) :or)
					       (list :seq parse-tree)
					       parse-tree))
			    :or))
	       (res (if (eq (car res) :seq)
			(list :or res)
			res)))
	  (assert (and (eq (car res) :or)
		       (loop for disj in (cdr res)
			    always (eq (car disj) :seq))))
	  res))))

#+test
(pprint (build-or-graph (read-parser "x(x|y)?a|s" :grammar (find-grammar "sary-regexp-parser"))))
#+test
(pprint (build-or-graph (read-parser "lllf+(d|(br)*s)(x|4)" :grammar (find-grammar "sary-regexp-parser"))))
#+test
(pprint (build-or-graph (read-parser "(a|b)+(m|n)(c|d)+" :grammar (find-grammar "sary-regexp-parser"))))



#+test
(pprint (expand-kleene-plus (print (build-or-graph (read-parser "xxxx*xxxx(a|b)+cc" :grammar (find-grammar "sary-regexp-parser"))))))

#+test
(pprint (expand-kleene-star (build-or-graph (read-parser "y*(a|b)*x" :grammar (find-grammar "sary-regexp-parser"))) 2))
#+test
(pprint (expand-kleene-star (build-or-graph (read-parser "x(a|b)*" :grammar (find-grammar "sary-regexp-parser"))) 3))

#+test
(:OR (:SEQ #\y (:* #\y) (:* (:OR #\a #\b)) #\a #\x)
     (:SEQ #\y (:* #\y) (:* (:OR #\a #\b)) #\b #\x)
     (:SEQ #\y (:* #\y) #\x)
     (:SEQ (:* (:OR #\a #\b)) #\a #\x)
     (:SEQ (:* (:OR #\a #\b)) #\b #\x) #\x)
#+test
(:OR (:SEQ #\y (:* #\y) (:* (:OR #\a #\b)) #\x)
     (:SEQ (:* (:OR #\a #\b)) #\x))


:eof
