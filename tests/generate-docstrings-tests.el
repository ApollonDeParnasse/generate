;;; generate-primitives-tests.el --- Tests for primitive generators  -*- lexical-binding: t; -*-

;; Author: Earl Chase
;; Maintainer: Earl Chase
;; Version: 0.0
;; Keywords: testing
;; Package-Requires: ((emacs "30") (dash "2.20.0") (s "1.13.1"))
;; Homepage: https://github.com/ApollonDeParnasse/generate

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;;

;;; Code:

(require 'generate)
(require 'ert)

(generate-ert-deftest-n-times generate--remove-variable-word ()
  :num-runs 100
  (-let* ((test-start-index (generate--random-nat-number-in-range-0-10))
	  (test-end-index (+ test-start-index (generate-random-nat-number-in-range-10)))
	  (test-word-count (+ test-end-index (generate-random-nat-number-in-range-10)))
	  (test-words-at-beginning-count test-start-index)
	  (test-words-in-between-count (- test-end-index test-start-index))
	  (test-words-at-end-count (- test-word-count test-end-index))
	  (test-variable-word (generate-random-word))
	  (test-marker (concat "<" test-variable-word ">"))
	  ((test-words-in-between test-words-at-beginning
				  test-words-at-end)
	   (mapcar #'generate-list-of-n-words
		   (list test-words-in-between-count
			 test-words-at-beginning-count
			 test-words-at-end-count)))
	  (test-sentence-with-markers
	   (s-join " "
		   (flatten-tree
		    (list test-words-at-beginning
			  test-marker
			  test-words-in-between
			  test-marker
			  test-words-at-end))))
	 (expected-result (s-join " "
		    (append test-words-at-beginning
			    test-words-in-between
			    test-words-at-end)))
	 (actual-result (generate--remove-variable-word
			 test-sentence-with-markers
			 test-marker)))
    (should (equal actual-result (s-trim expected-result)))))

(generate-ert-deftest-n-times generate--remove-all-words-between ()
  :num-runs 100
  (-let* ((test-start-index (generate--random-nat-number-in-range-0-10))
	  (test-end-index (+ test-start-index (generate-random-nat-number-in-range-10)))
	  (test-word-count (+ test-end-index (generate-random-nat-number-in-range-10)))
	  (test-words-at-beginning-count test-start-index)
	  (test-words-in-between-count (- test-end-index test-start-index))
	  (test-words-at-end-count (- test-word-count test-end-index))
	  (test-marker (funcall (-compose (lambda (x) (format "<%s>" x))
					   #'generate-random-word)))
	  ((test-words-in-between test-words-at-beginning
				  test-words-at-end)
	   (mapcar #'generate-list-of-n-words
		   (list test-words-in-between-count
			 test-words-at-beginning-count
			 test-words-at-end-count)))
	  (test-sentence-with-markers
	   (s-join " "
		   (flatten-tree
		    (list test-words-at-beginning
			  test-marker
			  test-words-in-between
			  test-marker
			  test-words-at-end))))
	 (expected-result (s-join " "
		    (append test-words-at-beginning
			    test-words-at-end)))
	 (actual-result (generate--remove-all-words-between
			 test-sentence-with-markers
			 test-marker)))
    (should (equal actual-result (s-trim expected-result)))))

(generate-ert-deftest-n-times generate--keep-all-words-between ()
  :num-runs 100
  (-let* ((test-start-index (generate--random-nat-number-in-range-0-10))
	  (test-end-index (+ test-start-index (generate-random-nat-number-in-range-10)))
	  (test-word-count (+ test-end-index (generate-random-nat-number-in-range-10)))
	  (test-words-at-beginning-count test-start-index)
	  (test-words-in-between-count (- test-end-index test-start-index))
	  (test-words-at-end-count (- test-word-count test-end-index))
	  (test-marker (funcall (-compose (lambda (x) (format "<%s>" x))
					   #'generate-random-word)))
	  ((test-words-in-between test-words-at-beginning
				  test-words-at-end)
	   (mapcar #'generate-list-of-n-words
		   (list test-words-in-between-count
			 test-words-at-beginning-count
			 test-words-at-end-count)))
	  (test-sentence-with-markers
	   (s-join " "
		   (flatten-tree
		    (list test-words-at-beginning
			  test-marker
			  test-words-in-between
			  test-marker
			  test-words-at-end))))
	 (expected-result (s-join " "
		    (append test-words-at-beginning
			  test-words-in-between
			  test-words-at-end)))
	 (actual-result (generate--keep-all-words-between
			 test-sentence-with-markers
			 test-marker)))
    (should (equal actual-result (s-trim expected-result)))))

(defconst generate--TEST-DOCSTRING
  "Returns a <random> list of <N> sentences.
<mv> Also returns <random-mv> the sentence count,
<random-mv> a list that contains each individual word in
each sentence, a list of the words that were generated by
the function itself and a list of the words that were generated
by the functions in EXTRA-GENERATORS. <mv>

The optional argument EXTRA-GENERATORS takes a list of generators.
Each generator must take no arguments and a return a string.
Each generator will be called a random number of times.")

(defconst generate--EXPECTED-DOCSTRING-MV-REGULAR
  "Returns a list of N sentences.
Also returns a list that contains each individual word in
each sentence, a list of the words that were generated by the
function itself and a list of the words that were generated
by the functions in EXTRA-GENERATORS.

The optional argument EXTRA-GENERATORS takes a list of generators.
Each generator must take no arguments and a return a string.  Each
generator will be called a random number of times.")

(defconst generate--EXPECTED-DOCSTRING-MV-RANDOM
  "Returns a random list of sentences.
Also returns the sentence count, a list that contains each individual
word in each sentence, a list of the words that were generated by the
function itself and a list of the words that were generated by the
functions in EXTRA-GENERATORS.

The optional argument EXTRA-GENERATORS takes a list of generators.
Each generator must take no arguments and a return a string.  Each
generator will be called a random number of times.")

(defconst generate--EXPECTED-DOCSTRING-SV-REGULAR
  "Returns a list of N sentences.

The optional argument EXTRA-GENERATORS takes a list of generators.
Each generator must take no arguments and a return a string.  Each
generator will be called a random number of times.")

(defconst generate--EXPECTED-DOCSTRING-SV-RANDOM
  "Returns a random list of sentences.

The optional argument EXTRA-GENERATORS takes a list of generators.
Each generator must take no arguments and a return a string.  Each
generator will be called a random number of times.")

(defconst generate--DOCSTRING-TESTCASES
  (list (cons
	 #'generate--create-mv-regular-docstring
	 generate--EXPECTED-DOCSTRING-MV-REGULAR)
	(cons
	 #'generate--create-sv-regular-docstring
	 generate--EXPECTED-DOCSTRING-SV-REGULAR)
	(cons
	 #'generate--create-mv-random-docstring
	 generate--EXPECTED-DOCSTRING-MV-RANDOM)
	(cons
	 #'generate--create-sv-random-docstring
	 generate--EXPECTED-DOCSTRING-SV-RANDOM)))


;; confirm the content matches
;; confirm start of every line is not blank
(generate-ert-deftest-n-times generate--create-docstring-for-gen-type-x ()
  :num-runs 1
  (cl-flet ((remove-all-spaces (str)
	      (print str)
	      (s-replace-all (list (cons "\n" "")
				   (cons " " ""))
			     str)))
    (mapc (-lambda ((creator . expected))
	    (let* ((expected-minus-spaces (remove-all-spaces expected))
		   (actual (funcall creator generate--TEST-DOCSTRING))
		   (actual-minus-spaces (remove-all-spaces actual))
		   (actual-lines (->> actual
				      (s-split "\n" )
				      ;; remove newlines in between paragraphs
				      (seq-filter (-rpartial #'length> 0))))
		   (SPACE-CHAR 32))
	      (should (equal actual-minus-spaces
			     expected-minus-spaces))
	      (mapc (lambda (line)
		      (should-not (equal (seq-elt line 0) SPACE-CHAR)))
		    actual-lines)))
	  generate--DOCSTRING-TESTCASES)))

(provide 'generate-docstrings-tests)
;;; generate-docstrings-tests.el ends here
