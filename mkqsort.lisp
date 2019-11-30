;; -*- Mode: lisp; Syntax: ansi-common-lisp; Package: SARY; Base: 10 -*-
;;
;; License: LLGPL
;;
;; paul.meurer@uni.no
;; Uni Computing
;; http://www.uni.no

(in-package "CL-USER")

(defpackage "QSORT"
  (:use common-lisp)
  (:export #:sary-multikey-qsort))

(in-package :qsort)

#|
/* 
 * sary - a suffix array library
 *
 * $Id: mkqsort.c,v 1.1.1.1 2004/06/11 18:57:27 satoru-t Exp $
 *
 * Copyright (C) 2000  Satoru Takabayashi <satoru@namazu.org>
 * All rights reserved.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License as published by the Free Software Foundation; either
 * version 2 of the License, or (at your option) any later version.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.	 See the GNU
 * Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public
 * License along with this library; if not, write to the
 * Free Software Foundation, Inc., 59 Temple Place - Suite 330,
 * Boston, MA 02111-1307, USA.
 */

#include "config.h"
#include <glib.h>
#include <stdio.h>
#include <stdlib.h>
#include <sary.h>

/*
 * Multikey Quicksort:
 * Jon L. Bentley, Robert Sedgewick: "Fast Algorithms for Sorting and
 * Searching Strings," Proceedings of the Eighth Annual ACM-SIAM
 * Symposium on Discrete Algorithms, 1997.
 * <http://www.cs.princeton.edu/~rs/strings/>
 */

static void		insertion_sort	(SaryInt *array, 
					 gint len, 
					 gint depth, 
					 const gchar *bof, 
					 const gchar *eof);

static inline void	swap		(SaryInt *array, 
					 SaryInt a, 
					 SaryInt b);
					
static inline void	vecswap 	(SaryInt i,
					 SaryInt j, 
					 SaryInt n, 
					 SaryInt *array);
					
static inline gint	ref		(const gchar *bof, 
					 SaryInt offset, 
					 SaryInt depth, 
					 const gchar *eof);

static inline void	swap2		(SaryInt *a, SaryInt *b);
|#

(defmacro reverse-byte-order (i)
  `,i
  #+ignore
  `(+ (ash (ldb (byte 8 0) ,i) 24)
      (ash (ldb (byte 8 8) ,i) 16)
      (ash (ldb (byte 8 16) ,i) 8)
      (ash (ldb (byte 8 24) ,i) 0)))

#+ccl
(declaim (inline ref maref swap vecswap))

(defun ref (text offset depth eof)
  (let ((pointer (+ offset depth)))
    ;;(format t "~&depth: ~a, pointer: ~a, eof: ~a~%" depth pointer eof)
    (if (< pointer eof)
	(mmap:mmap-ref16a text pointer)
	-1)))

(defun maref (array pos)
  (declare ((unsigned-byte 32) pos) (optimize (speed 3)))
  (the (unsigned-byte 32) (mmap::mmap-ref32a array (the (unsigned-byte 32) pos))))

(defsetf maref (array pos) (value)
  #-sbcl(declare ((unsigned-byte 32) pos value) (optimize (speed 3)))
  `(the fixnum (mmap::set-mmap-ref32a ,value ,array (the fixnum ,pos)))) 

(defun swap (array a b)
  #+sbcl(declare ((unsigned-byte 32) a b) (optimize (speed 3)))
  (let ((c (maref array a)))
    (setf (maref array a) (maref array b)
	  (maref array b) c)))

(defun vecswap (i j n array)
  (declare ((unsigned-byte 32) i j n) (optimize (speed 3)))
  (dotimes (k n)
    (swap array i j)
    (incf i)
    (incf j)))

#+test
(time ;; 109 sec vs. 10 sec sary; 55 sec w/o reverse-byte-order; 53; 50; 48.4; 47; 46.4
 (progn
   (write-text-index "projects:korpuskel;data;word.vert"
		     "projects:korpuskel;data;word.vert-array"
		     ;;:index-points :line
		     :byte-size 32)
   (print :written)
   (let* ((array-file "projects:korpuskel;data;word.vert-array")
	  (text-file "projects:korpuskel;data;word.vert"))
     (with-mmapped-file (array-mmap array-file array-size :byte-size 32 :writep t)
       (with-mmapped-file (text-mmap text-file text-size :byte-size 8)
	 (sary-multikey-qsort array-mmap text-mmap 0 array-size 0 text-size))))))

;; array and text are macptrs to mmapped files
(defun sary-multikey-qsort (array text delta len depth eof)
  ;;(print (list delta len depth eof))
  ;;(declare (optimize (speed 3)) ((unsigned-byte 32) delta len depth eof))
  (cond ((<= len 10)
	 (insertion-sort array text delta len depth eof))
	(t
	 (let ((a (random len)))
	   (declare ((unsigned-byte 32) a))
	   ;;(print (list :swapping :a a :delta delta :len len))
	   (swap array delta (+ delta a))
	   ;;(print :swapped)
	   (let* ((v (ref text (reverse-byte-order (maref array delta)) depth eof))
		  (b 1)
		  (c (1- len))
		  (d c)
		  (r 0))
	     (declare ((unsigned-byte 32) b c d))
	     #+debug(format t "~&len: ~d, depth: ~d, a: ~d, b: ~d, c: ~d, d: ~d, r: ~d, v: ~d~%" len depth a b c d r (code-char v))
	     (setf a 1)
	     (loop do
		  (loop while (and (<= b c)
				   (<= (setf r (- (ref text (the (unsigned-byte 32)
							      (reverse-byte-order
							       (maref array (the (unsigned-byte 32) (+ delta b)))))
						       depth eof) v)) 0))
		     when (zerop r)
		     do (swap array
			      (the (unsigned-byte 32) (+ delta a))
			      (the (unsigned-byte 32) (+ delta b)))
		     (incf a)
		     do (incf b))
		  (loop while (and (<= b c)
				   (>= (setf r (- (ref text (the (unsigned-byte 32)
							      (reverse-byte-order
							       (maref array (the (unsigned-byte 32) (+ delta c)))))
						       depth eof) v)) 0))
		     when (zerop r)
		     do (swap array
			      (the (unsigned-byte 32) (+ delta c))
			      (the (unsigned-byte 32) (+ delta d)))
		     (decf d)
		     do (decf c))
		  until (> b c)
		  do (swap array
			   (the (unsigned-byte 32) (+ delta b))
			   (the (unsigned-byte 32) (+ delta c)))
		  (incf b)
		  (decf c))
	     (setf r (min a (- b a)))
	     (vecswap delta (the (unsigned-byte 32) (+ delta (- b r))) r array)
	     (setf r (min (- d c) (- len d 1)))
	     (vecswap (the (unsigned-byte 32) (+ delta b)) (the (unsigned-byte 32) (+ delta (- len r))) r array)
	     (setf r (- b a))
	     (sary-multikey-qsort array text delta r depth eof)
	     (unless (eq (ref text (reverse-byte-order (maref array (+ delta r))) depth eof) -1)
	       (sary-multikey-qsort array text (+ delta r) (- (+ a len) d 1) (1+ depth) eof))
	     (setf r (the (unsigned-byte 32) (- d c)))
	     (sary-multikey-qsort array text (the (unsigned-byte 32) (+ delta (- len r))) r depth eof))))))

#||
void
sary_multikey_qsort (SaryProgress *progress,
		     SaryInt *array,
		     SaryInt len,
		     SaryInt depth,
		     const gchar *bof,
		     const gchar *eof)
{
    SaryInt  a, b, c, d, r, v;

    if (len <= 10) {
	insertion_sort(array, len, depth, bof, eof);
	if (progress != NULL) {
	    sary_progress_set_count(progress, progress->current + len);
	}
	return;
    }

    a = rand() % len;
    swap(array, 0, a);

    v = ref(bof, array[0], depth, eof);
    a = b = 1;
    c = d = len - 1;

    g_print("len: %d, depth: %d, a: %d, b: %d, c: %d, d: %d, r: %d, v: %d\n", len, depth, a, b, c, d, r, v); // pm

    while (1) {
        while (b <= c && (r = ref(bof, array[b], depth, eof) - v) <= 0) {
            if (r == 0) {
		swap(array, a, b); 
		a++;
	    }
            b++;
        }
        while (b <= c && (r = ref(bof, array[c], depth, eof) - v) >= 0) {
            if (r == 0) {
		swap(array, c, d); 
		d--;
	    }
            c--;
        }
        if (b > c) {
	    break;
	}
        swap(array, b, c);
        b++;
        c--;
    }

    r = MIN(a, b - a);
    vecswap(0, b - r, r, array);

    r = MIN(d - c, len - d - 1);
    vecswap(b, len - r, r, array);

    r = b - a;
    sary_multikey_qsort(progress, array, r, depth, bof, eof);

    if (ref(bof, array[r], depth, eof) != EOF) {
        sary_multikey_qsort(progress, array + r, 
			    a + len - d - 1, depth + 1, bof, eof);
    }
    r = d - c;
    sary_multikey_qsort(progress, array + len - r, r, depth, bof, eof);
}
||#

(defun insertion-sort (array text delta len depth eof)
  ;;(declare (optimize (speed 3)) ((unsigned-byte 32) delta len depth eof))
  (loop for i from 1
     do (decf len)
     while (> len 0)
     do ;;(print (list :len len))
       (loop for j from i downto 1
	  for s = (the (unsigned-byte 32) (+ (reverse-byte-order (maref array (+ delta (- j 1)))) depth))
	  and u = (the (unsigned-byte 32) (+ (reverse-byte-order (maref array (+ delta j))) depth))
	  do (loop while (and (< s eof)
			      (< u eof)
			      (= (mmap:mmap-ref16a text s)
				 (mmap:mmap-ref16a text u)))
		do (incf s)
		(incf u))
	  ;;(Print (list :j j :s s  (mmap:mmap-ref8a text s) :u u (mmap:mmap-ref8a text u))) ;;  :eof eof))
	  until (or (= s eof)
		    (and (/= u eof)
			 (<= (the (unsigned-byte 32) (mmap:mmap-ref16a text s))
			     (the (unsigned-byte 32) (mmap:mmap-ref16a text u)))))
	  do (swap array
		   (the (unsigned-byte 32) (+ delta j))
		   (the (unsigned-byte 32) (+ delta j -1)))
	    #+ignore(print (list :swapping j)))))

#||
static void
insertion_sort(SaryInt *array, gint len, gint depth, 
	       const gchar *bof, const gchar *eof)
{
    SaryInt *pi, *pj;

    g_assert(len <= 10);

    for (pi = array + 1; --len > 0; pi++) {
        for (pj = pi; pj > array; pj--) {
	    const gchar *s = bof + GINT_FROM_BE(*(pj - 1)) + depth;
	    const gchar *t = bof + GINT_FROM_BE(*pj) + depth;

	    for (; s < eof && t < eof && *s == *t; s++, t++)
		;
	    if (s == eof || (t != eof && (guchar)*s <= (guchar)*t)) {
		break;
	    }
	    swap2(pj, pj - 1);
	}
    }
}
||#



#||
static inline void
swap (SaryInt *array, SaryInt a, SaryInt b)
{
    SaryInt t = array[a];
    array[a]  = array[b]; 
    array[b]  = t;
}
||#

#||
static inline void
vecswap (SaryInt i, SaryInt j, SaryInt n, SaryInt *array)
{
    while (n-- > 0) {
	swap(array, i, j);
	i++;
	j++;
    }
}
||#

;; (ref text (maref array delta) depth eof)


#||
/*
 * If pos exceeds eof, return EOF. Avoid referencing pos out
 * of the `mmap'ed area.
 */
static inline gint
ref (const gchar *bof, 
     SaryInt offset, 
     SaryInt depth, 
     const gchar *eof)
{
    const gchar *pos = bof + GINT_FROM_BE(offset) + depth;
    return pos < eof ? (guchar)*pos : EOF;
}
||#

(defun swap2 (array a b)
  ;;(print (list :swap array a b))
  (declare ((unsigned-byte 32) a b) (optimize (speed 3)))
  (swap array a b))

#||
static inline void
swap2 (SaryInt *a, SaryInt *b)
{
    SaryInt t = *a;
    *a = *b;
    *b = t;
}

||#

:eof