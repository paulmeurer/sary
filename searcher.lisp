;; -*- Mode: lisp; Syntax: ansi-common-lisp; Package: SARY; Base: 10 -*-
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

(in-package :sary)

(defparameter +elt-size+ 1)

(defclass sary-searcher ()
  ((text-file :initform nil :initarg :text-file :reader text-file)
   (text :initform nil :initarg :text :reader text-mmap)
   (array :initform nil :reader sary-array)
   (search-fun :initform nil :initarg :search-fun)
   (query-cache :initform (make-hash-table :test #'equal) :reader query-cache)
   (case-insensitive-query-cache :initform (make-hash-table :test #'equal) :reader case-insensitive-query-cache)
   ))

(defclass sary-query ()
  ((searcher :initform nil :initarg :searcher :reader searcher)
   (first :initform nil :accessor searcher-first)
   (last :initform nil :accessor searcher-last)
   (string :initform "" :initarg :string :reader query-string)
   (pattern :initform #() :reader pattern)
   (skip :initform 0 :accessor skip) 
   (cursor :initform nil :initarg :cursor)
   ;; array of match positions in text order
   (sorted-matches :initform nil :accessor sorted-matches)
   (sortedp :initform nil :accessor sortedp)
   (allocatedp :initform nil :accessor allocatedp)
   (invertedp :initform nil :initarg :invertedp :reader invertedp)))

(defclass sary-case-insensitive-query (sary-query)
  ((match-list :initform () :reader match-list) ;; in case-insensitive-mode: list of (match first last)
   ))

(defmethod initialize-instance :after ((query sary-query) &key string &allow-other-keys)
  (with-slots (pattern invertedp) query
    (setf pattern (map 'vector #'char-code string)))) 

(defmethod print-object ((query sary-query) stream)
  (with-slots (string invertedp) query
    (print-unreadable-object (query stream :type t :identity nil)
      (format stream "~:[~;! ~]~s #=~d"
	      invertedp
	      (substitute #\¶ #\newline string)
	      (count-occurrences query)))))

(defmethod initialize-instance :after ((searcher sary-searcher) &key &allow-other-keys)
  (with-slots (text-file text array) searcher
    (setf text (mmap:mmap-file text-file 16)
	  array (mmap:mmap-file (concatenate 'string (namestring (translate-logical-pathname text-file)) "-ary")
				32))))

(defmethod close-searcher ((searcher sary-searcher))
  (with-slots (text array) searcher
    (mmap:munmap-file text)
    (mmap:munmap-file array)))

(defmethod count-occurrences ((query sary-query))
  (with-slots (first last) query
    (if first
	(- last first -1)
	0)))

(defmethod count-occurrences ((query sary-case-insensitive-query))
  (with-slots (match-list) query
    (loop for (str first last) in match-list
	 sum (if first
		 (- last first -1)
		 0))))

;; adapted from l0-io.lisp
(defun utf-8-length-of-array-encoding (array noctets start)
  (do* ((i start)
        (end (+ start noctets))
        (nchars 0 (1+ nchars)))
       ((= i end) (values nchars i))
    (let* ((code (mmap::mmap-ref array i))
           (nexti (+ i (cond ((< code #x80) 1)
                             ((< code #xe0) 2)
                             ((< code #xf0) 3)
                             (t 4)))))
      (declare (type (unsigned-byte 8) code))
      (if (> nexti end)
	  (return (values nchars i))
	  (setq i nexti)))))

;; adapted from l0-io.lisp
(defun utf-8-array-decode (array noctets idx string)
  (declare (fixnum noctets idx))
  (do* ((i 0 (1+ i))
        (end (+ idx noctets))
        (index idx (1+ index)))
       ((>= index end) (if (= index end) index 0))
    (let* ((1st-unit (mmap::mmap-ref array index)))
      (declare (type (unsigned-byte 8) 1st-unit))
      (let* ((char (if (< 1st-unit #x80)
		       (code-char 1st-unit)
		       (if (>= 1st-unit #xc2)
			   (let* ((2nd-unit (mmap::mmap-ref array (incf index))))
			     (declare (type (unsigned-byte 8) 2nd-unit))
			     (if (< 1st-unit #xe0)
				 (if (< (the fixnum (logxor 2nd-unit #x80)) #x40)
				     (code-char
				      (logior
				       (the fixnum (ash (the fixnum (logand #x1f 1st-unit)) 6))
				       (the fixnum (logxor 2nd-unit #x80)))))
				 (let* ((3rd-unit (mmap::mmap-ref array (incf index))))
				   (declare (type (unsigned-byte 8) 3rd-unit))
				   (if (< 1st-unit #xf0)
				       (if (and (< (the fixnum (logxor 2nd-unit #x80)) #x40)
						(< (the fixnum (logxor 3rd-unit #x80)) #x40)
						(or (>= 1st-unit #xe1)
						    (>= 2nd-unit #xa0)))
					   (code-char (the fixnum
							(logior (the fixnum
								  (ash (the fixnum (logand 1st-unit #xf))
								       12))
								(the fixnum
								  (logior
								   (the fixnum
								     (ash (the fixnum (logand 2nd-unit #x3f))
									  6))
								   (the fixnum (logand 3rd-unit #x3f))))))))
				       (if (< 1st-unit #xf8)
					   (let* ((4th-unit (mmap::mmap-ref array (incf index))))
					     (declare (type (unsigned-byte 8) 4th-unit))
					     (if (and (< (the fixnum (logxor 2nd-unit #x80)) #x40)
						      (< (the fixnum (logxor 3rd-unit #x80)) #x40)
						      (< (the fixnum (logxor 4th-unit #x80)) #x40)
						      (or (>= 1st-unit #xf1)
							  (>= 2nd-unit #x90)))
						 (code-char
						  (logior
						   (the fixnum
						     (logior
						      (the fixnum
							(ash (the fixnum (logand 1st-unit 7)) 18))
						      (the fixnum
							(ash (the fixnum (logxor 2nd-unit #x80)) 12))))
						   (the fixnum
						     (logior
						      (the fixnum
							(ash (the fixnum (logxor 3rd-unit #x80)) 6))
						      (the fixnum (logxor 4th-unit #x80)))))))))))))))))
        (setf (schar string i) (or char #\Replacement_Character))))))

(defun sary-get-line (text text-pos)
  (let* ((mmap (mmap::mmap-vector-address text))
	 (start (loop for i from text-pos downto -1
		   until (or (< i 0)
			     (= (mmap::mmap-ref text i) #.(char-code #\newline)))
		   finally (return (1+ i))))
	 (str-end nil)
	 (end (loop for i from (1+ text-pos) below (mmap::mmap-vector-size text)
		 for oct = (mmap::mmap-ref8a mmap i)
		 until (= oct #.(char-code #\newline))
		 when (and (not str-end) (zerop oct))
		 do (setf str-end i) ;; string may end at #\Null
		 finally (return i)))
	 (len (utf-8-length-of-array-encoding text (- (or str-end end) start) start))
	 (string (make-string len)))
    (utf-8-array-decode text (- (or str-end end) start) start string)
    (values string (1+ end)))) ;; string & next line pos

(defun sary-get-line/ucs2 (text text-pos)
  (let* ((mmap (mmap::mmap-vector-address text))
	 (start (loop for i from text-pos downto -1
		   until (or (< i 0)
			     (= (mmap::mmap-ref text i) #.(char-code #\newline)))
		   finally (return (1+ i))))
	 (str-end nil)
	 (end (loop for i from (+ 0 text-pos) ;; sic! (1+ text-pos) is wrong because value might be = ""
		 below (mmap::mmap-vector-size text)
		 for cc = (mmap::mmap-ref16a mmap i)
		 until (= cc #.(char-code #\newline)) ;; do (print (list :cc cc))
		 when (and (not str-end) (zerop cc))
		 do (setf str-end i) ;; string may end at #\Null
		 finally (return i)))
	 (len (- (or str-end end) start))
	 (string (make-string len)))
    (loop for i from start below (or str-end end) for j from 0
	  do (setf (char string j) (or (code-char (mmap::mmap-ref16a mmap i)) #\?)))
    (values string (1+ end))))

;; checks whether line at text-pos contains pos
(defun sary-line-contains-pos-p (text text-pos pos)
  (if (< pos text-pos)
      (loop for i from (1- text-pos) downto pos
	 until (= (mmap::mmap-ref text i) #.(char-code #\newline))
	 finally (return (= i pos)))
      (loop for i from (1+ text-pos) to pos
	 until (find (mmap::mmap-ref text i) '(#.(char-code #\newline) 0)) ;; (= (mmap::mmap-ref text i) #.(char-code #\newline))
	 finally (return (= i pos)))))

;; copied from index.lisp
(defun mmap-read-32-bit/16 (mmap i)
  (let ((n (mmap::mmap-ref16a mmap i)))
    (incf n (ash (mmap::mmap-ref16a mmap (incf i)) 16))
    n))

(defun sary-line-start-end-pos (text text-pos)
  (let ((start nil))
    (values (setf start (loop for i from text-pos downto 0
			   until (= (mmap::mmap-ref text i) #.(char-code #\newline))
			   finally (return (1+ i)))) ;; excludes #\Newline
	    (loop for i from (1+ text-pos) to (mmap::mmap-vector-size text)
	       until (find (mmap::mmap-ref text i) '(#.(char-code #\newline) 0))
	       finally (return i))
	    (mmap-read-32-bit/16 (mmap::mmap-vector-address text) (+ start -3)) ;; id
	    (mmap-read-32-bit/16 (mmap::mmap-vector-address text) (+ start -7)) ;; count
	    )))

;; obs: caching does not work if offset and range are non-default. Not used (yet).
;; Thread safe? Have to do locking??
(defmethod sary-search ((searcher sary-searcher)
			&key string (offset 0)
			  (range (/ (mmap::mmap-vector-size (sary-array searcher)) +elt-size+))
			  case-insensitive-mode invertedp)
  (with-slots (query-cache case-insensitive-query-cache) searcher
    (cond ((not case-insensitive-mode)
	   #-debug(clrhash query-cache) ;; debugging
	   (or (gethash (cons string invertedp) query-cache)
	       (setf (gethash (cons string invertedp) query-cache)
		     (let ((query (make-instance 'sary-query :string
						 string :searcher searcher
						 :invertedp invertedp)))
		       (sary-search query :offset offset :range range)))))
	  (t
	   #-debug(clrhash case-insensitive-query-cache) ;; debugging
	   (or (gethash (cons string invertedp) case-insensitive-query-cache)
	       (setf (gethash (cons string invertedp) case-insensitive-query-cache)
		     (let ((query (make-instance 'sary-case-insensitive-query
						 :string string
						 :searcher searcher
						 :invertedp invertedp)))
		       (sary-ci-search query :string string)
		       query)))))))

(defmethod sary-search ((query sary-query)
			&key string (offset 0)
			  (range (/ (mmap::mmap-vector-size (sary-array (searcher query))) +elt-size+)))
  (with-slots (searcher first last pattern) query
    (when string (setf pattern (map 'vector #'char-code string)))
    ;;(setf first nil last nil) ;; orig
    #+debug(print (list :pattern pattern :string string :offset offset :range range :skip (skip query)))
    (multiple-value-bind (first1 next-low next-high)
	(bsearch-first query offset range #'bsearch-cmp)
      ;;(print (list :first1 first1 :next-low next-low :next-high next-high))
      (values query
	      (when first1
		(let ((last1 (bsearch-last query offset range #'bsearch-cmp next-low next-high)))
		  ;;(print (list :first first1 :last last1))
		  (setf first (+ offset first1)
			last (+ offset last1))
		  t))))))

(defmethod sary-ci-search ((query sary-case-insensitive-query)
			   &key string (len (length string))
			     (step 0) (pattern-step 0) result &allow-other-keys)
  (with-slots (searcher first last pattern match-list) query
    (let* ((cand-l (char-downcase (char string step)))
	   (cand-u (char-upcase (char string step))))
      (loop with c = cand-l
	    while c
	    do (let ((orig-first first)
		     (orig-last last)
		     (string (copy-seq string))
		     (next-pattern-step (1+ pattern-step)))
		 (setf (char string step) c)
		 ;;(print (list :string string :len len :step step :first first :last last))
		 (setf pattern (map 'vector #'char-code
				    (subseq string 0 (1+ step))))
		 ;;(print pattern)
		 (when (sary-isearch query :len next-pattern-step)
		   (cond ((< (1+ step) len)
			  (setf result (sary-ci-search query
						       :string string
						       :len len
						       :step (1+ step)
						       :pattern-step next-pattern-step
						       :result result)))
			 ((= (1+ step) len)
			  (push (list string first last) match-list)
			  (setf result (cons string result)))
			 (t
			  (error "Should not happen"))))
		 (setf first orig-first
		       last orig-last)
		 (decf (skip query)))
	    until (eq c cand-u)
	    do (setf c cand-u))
      result)))

(defmethod sary-isearch ((query sary-query) &key len)
  (with-slots (searcher first last pattern) query
    (let ((offset 0)
	  (range (/ (mmap::mmap-vector-size (sary-array searcher)) +elt-size+))) ;; ??
      (cond ((zerop (skip query))
	     (setf first nil last nil))
	    (t
	     (setf offset first
		   range (- last first -1))))
      ;; Search the range of the previous search results.
      ;; Don't use sary_searcher_sort_occurrences together.
      ;;(print (list :search pattern :offset offset :range range))
      (when (> range 0)
	(let ((result (nth-value 1 (sary-search query :offset offset :range range))))
	  ;;(print (list :result result))
	  (setf (skip query) len)
	  result)))))

(defmethod sary-map-lines ((query sary-query) fun)
  (with-slots (searcher first last) query
    ;;(print (list first last))
    (with-slots (array text) searcher
      (loop for k from first to last
	 do (funcall fun (sary-get-line text (text-pos array (* k +elt-size+))))))))
		     
(defmethod sort-matches ((query t) &key &allow-other-keys) nil)

(defmethod sort-matches ((query sary-query) &key (sortp t))
  (with-slots (searcher sorted-matches sortedp first last) query
    (let ((matches-fetched-p sorted-matches))
      (unless matches-fetched-p (setf sorted-matches (make-array (count-occurrences query)))) 
      (when (and first last)
	(with-slots (array text) searcher
	  (unless matches-fetched-p
	    (loop for pos from first to last for i from 0
	       do (setf (aref sorted-matches i)
			(text-pos array (* pos +elt-size+)))))
	  (when (and sortp (not sortedp))
	    (setf sorted-matches (sort sorted-matches #'<)))
	  sorted-matches)))))

(defmethod sort-matches ((query sary-case-insensitive-query) &key (sortp t))
  (with-slots (searcher sorted-matches sortedp match-list) query
    (let ((matches-fetched-p sorted-matches))
      (unless matches-fetched-p (setf sorted-matches (make-array (count-occurrences query)))) 
      (when match-list
	(with-slots (array text) searcher
	  (unless matches-fetched-p
	    (loop with i = -1
	       for (string first last) in match-list
		 do (loop for pos from first to last
		       do (setf (aref sorted-matches (incf i))
				(text-pos array (* pos +elt-size+))))))
	  (when (and sortp (not sortedp))
	    (setf sorted-matches (sort sorted-matches #'<)))
	  sorted-matches)))))
		  

#+test
(defparameter *searcher* (make-instance 'sary-searcher :text-file "projects:korpuskel;data;avis-old;word.vert"))
#+test
(defparameter *query* (sary-search *searcher* :string "
galskap
"))
#+test
(print (count-occurrences *query*))
#+test
(print (length (sary-array *searcher*)))
#+test
(time
 (let ((count 0))
   (sary-map-lines *query* (lambda (str) (print str) (incf count)))
   (print count)))

#+test
(describe (sary-search (korpuskel::searcher (aref (korpuskel::attributes (korpuskel::get-corpus :elev-test)) 0))
		       :string "han"))

(defun vector-cmp (v1 v2 start1 start2 len)
  (if (zerop len)
      0
      (loop for i1 from start1 below (min (+ start1 len) (length v1))
	 and i2 from start2 below (min (+ start2 len) (mmap::mmap-vector-size v2))
	 for c1 = (aref v1 i1) and c2 = (mmap::mmap-ref v2 i2)
	 ;; do (print (list (code-char c1) (code-char c2)))
	 while (= c1 c2)
	 finally (return (cond ((= c1 c2)
				0)
			       ((> c1 c2)
				1)
			       (t
				-1))))))

(defun text-pos (array obj-ptr)
  (mmap::mmap-ref array obj-ptr))

(defmethod bsearch-cmp ((query sary-query) obj-ptr)
  (with-slots (pattern skip searcher) query
    (with-slots (array text) searcher
      (let* ((eof (mmap::mmap-vector-size text))
	     (pos (text-pos array obj-ptr))
	     (len1 (- (length pattern) skip))
	     (len2 (- eof pos skip)))
	;;(print (list :skip skip :obj-ptr obj-ptr :len1 len1 :len2 len2 :pos pos :eof eof))
	(when (< len2 0) (setf len2 0))
	(vector-cmp pattern text skip (+ pos skip) (min len1 len2))))))

;;(export '(sary-search sary-searcher))

:eof
