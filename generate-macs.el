;;; generate-macs.el --- Random testing utilities for Emacs Lisp -*- lexical-binding: t -*-

;; Author: Earl Chase
;; Maintainer: Earl Chase
;; Version: 0.0.0
;; Keywords: tools, maint
;; Package-Requires: ((emacs "30.1") (dash "2.20.0") (s "1.13.1"))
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

;; Macros for generate.el

;;; Code:

(require 'seq)
(require 'cl-lib)
(require 'gv)
(require 'dash)
(require 's)

(defmacro generate--plural! (macro args)
  "Use ARGS to create a plural verson of MACRO."
  `(progn
     ,@(seq-map (lambda (p) `(,macro ,p))
		(symbol-value args))))

(defun generate--defun-partition-body (body)
  "Return ARGS as a list like (DOCSTRING DECLS BODY).
DOCSTRING is the first string in BODY if present and it succeeded by
more forms.  DECLS is a list of declarations in the DECLARE statement
if present after the docstring.   Everything else is BODY.
Shamelessly stolen from org-ml."
  (cl-flet
      ((is-declare
         (form)
         (eq 'declare (car form))))
    (let ((first (car body))
          (second (cadr body))
          (rest (cddr body)))
      (cond
       ((and (stringp first) (is-declare second))
        (list first (cdr second) rest))
       ((and (stringp first) second)
        (list first nil (cons second rest)))
       ((and (is-declare first) second)
        (list nil (cdr first) (cons second rest)))
       (t
        (list nil nil body))))))

(defconst generate--GEN-REPLACEMENTS-ALIST
  (list (cons "list-of-n" "random-list-of")))

(cl-defun generate--create-random-name-for-def (symbol &optional
						       (replacements-alist
							generate--GEN-REPLACEMENTS-ALIST))

  (-let* ((name (symbol-name symbol))
	  ((val-to-replace . new-val) (-first
				       (-compose
					(-rpartial #'s-contains-p name)
					#'car)
				       replacements-alist)))
    (->> name
	 (s-replace val-to-replace new-val)
	 (intern))))

(defun generate--split-def!-docstring (docstring)
  "Split DOCSTRING into two docstrings."
  (let* ((docstring-divider (s-index-of "\\" docstring))
	 (docstring-one (substring docstring 0 docstring-divider))
	 (docstring-two (substring docstring
				   (+ docstring-divider 1))))
    (list docstring-one docstring-two)))

(defun generate--convert-mv-name-into-sv-name (name)
  "Convert multiple value NAME into single value NAME."
  (->> name
       (symbol-name)
       (s-replace "-mv" "")
       (intern)))

(defmacro generate--defalias-mv! (symbol definition &optional docstring)
  "Create a single value and multiple values defalias for SYMBOL.
Set SYMBOL’s function definition to DEFINITION.  The optional third
argument DOCSTRING specifies the documentation string for SYMBOL."
  (declare (doc-string 3) (indent 2))
  (-let* (((mv-docstring single-docstring) (generate--split-def!-docstring docstring))
	  (single-symbol (generate--convert-mv-name-into-sv-name symbol)))
    `(progn
       (defalias ',symbol ,definition
	 ,mv-docstring)
       (defalias ',single-symbol
	 (-compose #'car #',symbol)
         ,single-docstring))))

(defalias 'generate--remove-arg-modifiers-from-argslist
  (-partial #'-remove (lambda (x) (memq x (list '&optional '&rest))))
  "Remove &optional and &rest symbols from ARGSLIST.

\(fn ARGSLIST)")

(defmacro generate--defun-mv! (name argslist &rest args)
  "Return the multiple values version and the regular version of a generator."
  (declare (doc-string 3) (indent 2))
  (-let* (((docstring decls body) (generate--defun-partition-body args))
	  ((mv-docstring regular-docstring) (generate--split-def!-docstring docstring))
	  (regular-name (generate--convert-mv-name-into-sv-name name))
	  (argslist-minus-arg-mods (generate--remove-arg-modifiers-from-argslist argslist)))
    `(progn
       (defun ,name ,argslist
         ,mv-docstring
	 ,decls
         ,@body)
       (defun ,regular-name ,argslist
         ,regular-docstring
	 ,decls
	 (car (,name ,@argslist-minus-arg-mods))))))

(defmacro generate--defun-random! (name argslist &rest args)
  "Return a generator function and a randomized version of the function."
  (declare (doc-string 3) (indent 2))
  (-let* (((docstring decls body) (generate--defun-partition-body args))
	  ((regular-docstring random-docstring) (generate--split-def!-docstring docstring))
	  (random-name (generate--create-random-name-for-def name))
          (random-argslist (cdr argslist)))
    `(progn
       (defun ,name ,argslist
         ,regular-docstring
	 ,decls
         ,@body)
       (defun ,random-name ,random-argslist
         ,random-docstring
	 ,decls
	 (funcall (generate-default-convert-n-gen-to-random #',name)
		  ,@random-argslist)))))

(defun generate--get-mv-and-sv-random-name (docstring)
  (->> docstring
       (s-split "\n")
       (-last-item)
       (s-split ": ")
       (-last-item)
       (funcall
	(-juxt #'intern
	       (-compose #'intern
			 (-partial #'s-replace "-mv" ""))))))

(defun generate--normalize-spacing (str)
  (->> str
       (s-replace "  " " ")
       (s-trim)))

(defun generate--keep-variable-word (str marker)
  (let ((variable-word (->> marker
			    (s-chop-right 1)
			    (s-chop-left 1))))
    (->> str
	 (s-replace marker variable-word)
	 (generate--normalize-spacing))))

(defun generate--remove-variable-word (str marker)
  (->> str
       (s-replace marker "")
       (generate--normalize-spacing)))

(defun generate--remove-all-words-between (str marker)
  (-let* ((((start . _) (_ . end))
	   (s-matched-positions-all (regexp-quote marker) str))
	  (subseq-to-remove (substring str start end)))
    (->> str
     (s-replace subseq-to-remove "")
     (generate--normalize-spacing))))

(defun generate--keep-all-words-between (str marker)
  (->> str
   (s-replace marker "")
   (generate--normalize-spacing)))

(defun generate--maybe-trim-string (str)
  "Trim STR if STR is not just whitespace"
  (if (s-match "\\w" str)
      (s-trim str)
    str))

(cl-defun generate--create-docstring-for-gen-type-x (&key keep-between
							  remove-between
							  keep
							  remove)
  (lambda (docstring)
    (-let* (((docstring-head docstring-tail)
	     (->> docstring
		  (seq-reduce #'generate--remove-all-words-between
			      remove-between)
		  (seq-reduce #'generate--keep-all-words-between
			      keep-between)
		  (seq-reduce #'generate--remove-variable-word
			      remove)
		  (seq-reduce #'generate--keep-variable-word
			      keep)
		  (s-split (regexp-quote "."))
		  (funcall (-juxt #'car #'cdr))))
	    (formatted-tail (with-temp-buffer
			      (insert (s-join "." docstring-tail))
			      (repunctuate-sentences)
			      (fill-paragraph)
			      (buffer-string)))
	    (trimmed-tail (->> formatted-tail
			       (s-split "\n")
			       (mapcar #'generate--maybe-trim-string)
			       (s-join "\n")
			       (s-trim))))
      (format "%s.\n%s" docstring-head
	      trimmed-tail))))

(defalias 'generate--create-mv-regular-docstring
  (generate--create-docstring-for-gen-type-x
   :keep-between (list "<mv>")
   :remove-between (list "<random-mv>")
   :keep (list "<N>")
   :remove (list "<random>")))

(defalias 'generate--create-sv-regular-docstring
  (generate--create-docstring-for-gen-type-x
   :remove-between (list "<mv>")
   :keep (list "<N>")
   :remove (list "<random>")))

(defalias 'generate--create-mv-random-docstring
  (generate--create-docstring-for-gen-type-x
   :keep-between (list "<mv>" "<random-mv>")
   :keep (list "<random>")
   :remove (list "<N>")))

(defalias 'generate--create-sv-random-docstring
  (generate--create-docstring-for-gen-type-x
   :remove-between (list "<mv>")
   :keep (list "<random>")
   :remove (list "<N>")))

(defalias 'generate--create-defun-random-mv-docstrings
  (-juxt #'generate--create-mv-regular-docstring
	    #'generate--create-sv-regular-docstring
	    #'generate--create-sv-random-docstring
	    #'generate--create-mv-random-docstring))

(defmacro generate--defun-random-mv! (name argslist &rest args)
  "Define four different versions of a generator function.
The following versions will be defined:

- The multiple-values/non-random version
- The single-value/non-random version
- The multiple-values/random version
- The single-value/random version"
  (declare (doc-string 3) (indent 2))
  (-let* (((raw-docstring decls body) (generate--defun-partition-body args))
	  (docstring (->> raw-docstring
		      (s-index-of "\nrandom-name")
		      (substring raw-docstring 0)
		      (s-trim)))
	  ((mv-regular-docstring sv-regular-docstring sv-random-docstring mv-random-docstring)
	   (generate--create-defun-random-mv-docstrings docstring))
	  (sv-regular-name (generate--convert-mv-name-into-sv-name name))
	  ((mv-random-name sv-random-name) (generate--get-mv-and-sv-random-name raw-docstring))
	  (random-argslist (cdr argslist))
	  (regular-argslist-minus-arg-mods (generate--remove-arg-modifiers-from-argslist argslist))
	  (random-argslist-minus-arg-mods (generate--remove-arg-modifiers-from-argslist (cdr argslist))))
    `(progn
       (defun ,name ,argslist
         ,mv-regular-docstring
	 ,decls
         ,@body)
       (defun ,sv-regular-name ,argslist
         ,sv-regular-docstring
	 ,decls
	 (car (,name ,@regular-argslist-minus-arg-mods)))
       (defun ,mv-random-name ,random-argslist
         ,mv-random-docstring
	 ,decls
	 (funcall (generate--default-convert-mv-n-gen-to-random #',name)
		  ,@random-argslist-minus-arg-mods))
       (defun ,sv-random-name ,random-argslist
         ,sv-random-docstring
	 ,decls
	 (car (,mv-random-name ,@random-argslist-minus-arg-mods))))))

(provide 'generate-macs)
;;; generate-macs.el ends here
