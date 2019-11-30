;;;   -*- Mode: LISP; Package: ZEBU; BASE: 10; Syntax: ANSI-Common-Lisp; -*-

;; Copyright Paul Meurer LLGPL.
;; paul.meurer@uni.no
;; UniComputing
;;

(in-package :zebu)

#+openmcl
(defun xtrue (c)
  (declare (ignore c))
  t)

;; supersedes definition in zebu-regex.lisp
(defun def-regex-parser (name pattern)
  (labels ((xtrue (c)
	     (declare (ignore c))
	     t))
    (when (and (eql (symbol-package name) (find-package "LISP"))
	       (fboundp name))
      (error "A lexical category should not name a Lisp function: ~s"
	     name))
    (if (consp pattern)
	(destructuring-bind (&key (charset-fn 'xtrue)
				  first-char-fn
				  exclude-substring
				  exclude-substrings
				  exclude-strings
				  exclude-at-start
				  (min-length 0)
				  max-length
				  (append-newline-p t))
	    pattern
	  `(defun ,name (STRING &optional (START 0) (END (length STRING)))
	     (SPECIAL-LEX-CAT-PARSE string
				    start end
				    (function ,charset-fn)
				    ,(when first-char-fn
				       `(function ,first-char-fn))
				    ,exclude-substring
				    ,exclude-substrings
				    ,exclude-strings
				    ,exclude-at-start
				    ,min-length
				    ,max-length
				    ,append-newline-p)))
      (let* ((body (regex-compile pattern)))
	`(defun ,name (STRING &optional (START 0) (END (length STRING)))
	   ,@(when *regex-debug*
	       '((info "~%Looking at: ~S..."
		       (subseq string START (min (+ 10 START) END)))))
	   (when (progn .,body)
	     (second (SVREF *REGEX-GROUPS* 0))))))))


#+test
(print (funcall (eval (def-regex-parser
			  'S '(:charset-fn lxml::xml-space-p :min-length 1)))
		"x"))

#+test
(Print (special-lex-cat-parse "sdfaxbcd" 0 8 'lxml::xml-char-p nil nil
		       '("ab" "cd") nil nil 0 nil))

#+test
(Print (special-lex-cat-parse "sdfaxbc" 0 7 'lxml::xml-char-p nil "cd"
		       nil nil nil 0 nil))

;; OBS: no newline chars might be included in the strings since STRING
;; always is one line or less! Works for XML.
#+test
(defun special-lex-cat-parse (string
			      start end
			      charset-fn
			      first-char-fn
			      exclude-substring
			      exclude-substrings
			      exclude-strings
			      exclude-at-start
			      min-length
			      append-newline-p)
  (declare (string string)
	   (fixnum start end)
	   (function charset-fn)
	   (optimize (speed 3) (safety 1)))
  #+debug
  (print (list :string string :start start :end end :min-length min-length :app-p append-newline-p))
  (labels ((encode (pos)
	     (when pos
	       (length (encoding::utf-8-encode (subseq string 0 pos))))))
    (let* ((start (length (encoding::utf-8-decode (subseq string 0 start))))
	   (end (length (encoding::utf-8-decode (subseq string start end))))
	   (string (encoding::utf-8-decode string)) ;; fix for utf-8
	   (ex-len (when exclude-substring (length exclude-substring)))
	   (ex-pos 0)
	   (result
	    (block result
	      (when (and exclude-at-start
			 (<= (length exclude-at-start) (- end start))
			 (string= string exclude-at-start
				  :start1 start
				  :end1 (+ start (length exclude-at-start))))
		(return-from special-lex-cat-parse (when (zerop min-length) (encode start))))
	      (loop for i fixnum from start to (if append-newline-p end (1- end))
		    for c = (if (= i end) #\Newline (schar string i))
		    with ess = exclude-substrings
		    do (cond ((and first-char-fn
				   (= i start)
				   (not (funcall first-char-fn c)))
			      (return-from result (when (zerop min-length) (encode start))))
			     ((not (funcall charset-fn c))
			      (return-from result
				(when (>= (- i start) min-length) (encode i))))
			     ((and (null exclude-substring)
				   (null ess))
			      t)
			     ((and exclude-substring
				   (char= c (schar exclude-substring ex-pos)))
			      (when (and exclude-substring
					 (= ex-pos (1- ex-len)))
				(return-from result (encode (- i ex-pos))))
			      (incf ex-pos))
			     ((let ((%ess
				     (loop for es in ess
					   when (char= c (schar es ex-pos))
					   collect es)))
				(when %ess (setf ess %ess)))
			      (when (loop for es in ess
					  thereis (= ex-pos (1- (length es))))
				(return-from result (encode (- i ex-pos))))
			      (incf ex-pos))
			     (t
			      (setf ex-pos 0 ess exclude-substrings)))
		    finally (return-from result
			      (when (>= (- i start) min-length) (encode i)))))))
      (when (and result
		 (loop for es in exclude-strings
		       thereis
		       (and (= (- result start) (length es))
			    (string= string es :start1 start :end1 result))))
	(return-from special-lex-cat-parse (when (zerop min-length) (encode start))))
      (encode result))))

(defun special-lex-cat-parse (string
			      start end
			      charset-fn
			      first-char-fn
			      exclude-substring
			      exclude-substrings
			      exclude-strings
			      exclude-at-start
			      min-length max-length
			      append-newline-p)
  (declare (string string)
	   (fixnum start end)
	   (function charset-fn)
	   ;;(optimize (speed 3) (safety 1))
	   )
  #+debug
  (print (list string (length string) 
	       :sub (subseq string start end)
	       :start start :end end :min-length min-length :app-p append-newline-p))
  (let* ((ex-len (when exclude-substring (length exclude-substring)))
	 (ex-pos 0)
	 (result
	  (block result
	    (when (and exclude-at-start
		       (<= (length exclude-at-start) (- end start))
		       (string= string exclude-at-start
				:start1 start
				:end1 (+ start (length exclude-at-start))))
	      (return-from special-lex-cat-parse (when (zerop min-length) start)))
	    (loop with prev-c = nil
	       for i fixnum from start to (if append-newline-p end (1- end))
		for c = (if (= i end) #\Newline (schar string i))
		with ess = exclude-substrings
		do (cond ((and first-char-fn
			       (= i start)
			       (not (funcall first-char-fn c)))
			  (return-from result (when (zerop min-length) start)))
			 ((and max-length (>= (- i start) max-length))
			  (return-from result i))
			 ((not (funcall charset-fn c prev-c))
			  (return-from result
			    (when (>= (- i start) min-length) i)))
			 ((and (null exclude-substring)
			       (null ess))
			  t)
			 ((and exclude-substring
			       (char= c (schar exclude-substring ex-pos)))
			  (when (and exclude-substring
				     (= ex-pos (1- ex-len)))
			    (return-from result (- i ex-pos)))
			  (incf ex-pos))
			 ((let ((%ess
				 (loop for es in ess
				    when (char= c (schar es ex-pos))
				    collect es)))
			    (when %ess (setf ess %ess)))
			  (when (loop for es in ess
				   thereis (= ex-pos (1- (length es))))
			    (return-from result (- i ex-pos)))
			  (incf ex-pos))
			 (t
			  (setf ex-pos 0 ess exclude-substrings)))
		 (setf prev-c c)
	       finally (return-from result
			 (when (>= (- i start) min-length) i))))))
    (when (and result
	       (loop for es in exclude-strings
		   thereis
		     (and (= (- result start) (length es))
			  (string= string es :start1 start :end1 result))))
      (return-from special-lex-cat-parse (when (zerop min-length) start)))
    ;;(print (list :result result))
    result))

:eof
