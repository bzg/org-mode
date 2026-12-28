;;; test-org-colview.el --- Tests for org-colview.el -*- lexical-binding: t; -*-

;; Copyright (C) 2016, 2019  Nicolas Goaziou

;; Author: Nicolas Goaziou <mail@nicolasgoaziou.fr>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Commentary:
;;

;;; Code:

(require 'org-test "../testing/org-test")

;;; Column view

(require 'cl-lib)
(require 'org-colview)
(require 'org-duration)
(require 'org-inlinetask)

(ert-deftest test-org-colview/uncompile-format ()
  "Test `org-columns-uncompile-format' specifications."
  ;; With minimum data, one element
  (should
   (equal "%ITEM"
          (org-columns-uncompile-format '(("ITEM" "ITEM" nil nil nil)))))
  ;; With minimum data, two element
  (should
   (equal "%ITEM %TODO"
          (org-columns-uncompile-format
           `(("ITEM" "ITEM" nil nil nil) ("TODO" "TODO" nil nil nil)))))
  ;; Read width
  (should
   (equal "%10ITEM"
          (org-columns-uncompile-format `(("ITEM" "ITEM" 10 nil nil)))))
  ;; Read title
  (should
   (equal "%ITEM(some title)"
          (org-columns-uncompile-format `(("ITEM" "some title" nil nil nil)))))
  ;; Read operator
  (should
   (equal "%ITEM{+}"
          (org-columns-uncompile-format `(("ITEM" "ITEM" nil "+" nil)))))
  ;; Read operator format
  (should
   (equal "%ITEM{+;%.1f}"
          (org-columns-uncompile-format  `(("ITEM" "ITEM" nil "+" "%.1f"))))))

(ert-deftest test-org-colview/compile-format ()
  "Test `org-columns-compile-format' specifications."
  ;; With minimum data, one element
  (should
   (equal `(("ITEM" "ITEM" nil nil nil))
          (org-columns-compile-format
           "%ITEM")))
  ;; With minimum data, two element
  (should
   (equal `(("ITEM" "ITEM" nil nil nil) ("TODO" "TODO" nil nil nil))
          (org-columns-compile-format
           "%ITEM %TODO")))
  ;; Read width
  (should
   (equal `(("ITEM" "ITEM" 10 nil nil))
          (org-columns-compile-format
           "%10ITEM")))
  ;; Upcase property name
  (should
   (equal `(("ITEM" "item" nil nil nil))
          (org-columns-compile-format
           "%item")))
  ;; Read title
  (should
   (equal `(("ITEM" "some title" nil nil nil))
          (org-columns-compile-format
           "%ITEM(some title)")))
  ;; Read operator
  (should
   (equal `(("ITEM" "ITEM" nil "+" nil))
          (org-columns-compile-format
           "%ITEM{+}")))
  ;; Read operator format
  (should
   (equal `(("ITEM" "ITEM" nil "+" "%.1f"))
          (org-columns-compile-format
           "%ITEM{+;%.1f}")))
  (should
   ;; Bug https://list.orgmode.org/orgmode/877ccczt83.fsf@gmail.com/
   (equal '(("ITEM" "ITEM" nil "X" nil))
          (org-columns-compile-format
           "%ITEM(){X}"))))

(ert-deftest test-org-colview/set-widths ()
  "Test `org-columns--set-widths' specifications."
  ;; WIDTH from TITLE.
  (should
   (equal [3]
          (let ((org-columns-current-fmt-compiled '(("ITEM" "123" nil nil nil))))
            (org-columns--set-widths nil))))
  ;; WIDTH from TITLE and cache.  Should return the wider value.
  (should
   (equal [4]
          (let* ((spec '("ITEM" "123" nil nil nil))
                 (org-columns-current-fmt-compiled (list spec))
                 (cache `((nil . ((,spec "value" "1234"))))))
            (org-columns--set-widths cache))))
  ;; Fixed WIDTH.  WIDTH is wider than DISPLAYED-VALUE.  Should return fixed WIDTH.
  (should
   (equal [5]
          (let* ((spec '("ITEM" "ITEM" 5 nil nil))
                 (org-columns-current-fmt-compiled (list spec))
                 (cache `((nil . ((,spec "value" "1234"))))))
            (org-columns--set-widths cache))))
  ;; Fixed WIDTH.  DISPLAYED-VALUE is wider than WIDTH.  Should return fixed WIDTH.
  (should
   (equal [5]
          (let* ((spec '("ITEM" "ITEM" 5 nil nil))
                 (org-columns-current-fmt-compiled (list spec))
                 (cache `((nil . ((,spec "value" "123456"))))))
            (org-columns--set-widths cache))))
  ;; Multiple columns.
  (should
   (equal [11 4]
          (let* ((spec1 '("ITEM" "ITEM" nil nil nil))
                 (spec2 '("TODO" "TODO" nil nil nil))
                 (org-columns-current-fmt-compiled (list spec1 spec2))
                 (cache `((nil . ((,spec1 "v1" "A") (,spec2 "v2" "DONE")))
                          (nil . ((,spec1 "v3" "Longer Item") (,spec2 "v4" "T"))))))
            (org-columns--set-widths cache)))))

;; "$" currency shorthand — full contract pinned by the test below.
;;
;;   compile     "%COST{$}"      -> ("COST" "COST" nil "$" "%.2f")
;;   compile     "%COST{$;%.3f}" -> ("COST" "COST" nil "$" "%.2f")  ; ;FMT ignored
;;   uncompile   ("$" "%.2f")    -> "%COST{$}"
;;   uncompile   ("$" "%.3f")    -> "%COST{$}"                      ; FMT dropped
;;   leaf value  "3.5"           -> displayed "3.50"
;;   dblock leaf-only            -> single row formatted "3.50"
;;   dblock parent + children    -> parent summary and child leaves all "%.2f"
(ert-deftest test-org-colview/columns-currency-shorthand ()
  "Test the \"$\" currency shorthand for `+;%.2f'.

Reported in
https://list.orgmode.org/bcced759-fae5-4509-a4af-8a6e41812b0e@gmail.com/T/#u."
  ;; compile: "{$}" expands to the canonical ("$" "%.2f")
  (should
   (equal '(("COST" "COST" nil "$" "%.2f"))
          (org-columns-compile-format "%COST{$}")))
  ;; compile: a user-supplied ";FMT" on "$" is ignored
  (should
   (equal '(("COST" "COST" nil "$" "%.2f"))
          (org-columns-compile-format "%COST{$;%.3f}")))
  ;; uncompile: any "$" spec serializes back to bare "{$}"
  (should
   (equal "%COST{$}"
          (org-columns-uncompile-format `(("COST" "COST" nil "$" "%.2f")))))
  (should
   (equal "%COST{$}"
          (org-columns-uncompile-format `(("COST" "COST" nil "$" "%.3f")))))
  ;; leaf values get "%.2f" too, not just summarized parents
  (should
   (equal "3.50"
          (org-test-with-temp-text
              "* H
:PROPERTIES:
:A: 3.5
:END:"
            (let ((org-columns-default-format "%A{$}")) (org-columns))
            (org-trim (get-char-property (point) 'org-columns-value-modified)))))
  ;; dblock: single leaf headline — value formatted as "%.2f"
  (should
   (equal
    "#+BEGIN: columnview :id global :format \"%ITEM(Item) %COST(Cost){$}\"
| Item   | Cost |
|--------+------|
| Item 1 | 3.50 |
#+END:"
    (org-test-with-temp-text
        "* Item 1
:PROPERTIES:
:COST: 3.5
:END:
<point>#+BEGIN: columnview :id global :format \"%ITEM(Item) %COST(Cost){$}\"
#+END:"
      (org-update-dblock)
      (buffer-substring-no-properties (point) (point-max)))))
  ;; dblock: parent + children — parent summary AND child leaves formatted
  (should
   (equal
    "#+BEGIN: columnview :id global :format \"%ITEM(Item) %COST(Cost){$}\"
| Item   | Cost |
|--------+------|
| Item 1 | 3.50 |
| Item 2 | 2.00 |
| Item 3 | 1.50 |
#+END:"
    (org-test-with-temp-text
        "* Item 1
** Item 2
:PROPERTIES:
:COST: 2
:END:
** Item 3
:PROPERTIES:
:COST: 1.5
:END:
<point>#+BEGIN: columnview :id global :format \"%ITEM(Item) %COST(Cost){$}\"
#+END:"
      (org-update-dblock)
      (buffer-substring-no-properties (point) (point-max))))))

(ert-deftest test-org-colview/substring-below-width ()
  "Test `org-columns--truncate-below-width'."
  (cl-flet ((check (string width expect)
              (string= expect (org-columns--truncate-below-width
                               string width))))
    (if (= (char-width ?…) 2)
        (progn (should (check "12…" 3 "12"))
               (should (check "1…2" 1 "1"))
               (should (check "1…2" 2 "1"))
               (should (check "1…2" 3 "1…"))
               (should (check "……………………" 7 "………")))
      (progn (should (check "12…" 4 "12…"))
             (should (check "1…2" 1 "1"))
             (should (check "1…2" 2 "1…"))
             (should (check "1…2" 3 "1…2"))
             (should (check "……………………" 7 "…………………"))))))

(ert-deftest test-org-colview/cell-format-string ()
  "Test `org-columns--cell-format-string'."
  (should (equal "%-3.3s | " (org-columns--cell-format-string 3)))
  (should (equal "%-3.3s |" (org-columns--cell-format-string 3 t))))

(ert-deftest test-org-colview/get-format ()
  "Test `org-columns-get-format' specifications."
  ;; Without any clue, use `org-columns-default-format'.
  (should
   (equal "%A"
	  (org-test-with-temp-text "* H"
	                           (let ((org-columns-default-format "%A"))
	                             (org-columns-get-format)))))
  ;; If COLUMNS keyword is set, use it.
  (should
   (equal "%B"
	  (org-test-with-temp-text "#+COLUMNS: %B\n* H"
	                           (let ((org-columns-default-format "%A"))
	                             (org-columns-get-format)))))
  (should
   (equal "%B"
	  (org-test-with-temp-text "#+columns: %B\n* H"
	                           (let ((org-columns-default-format "%A"))
	                             (org-columns-get-format)))))
  (should
   (equal "%B"
	  (org-test-with-temp-text "* H\n#+COLUMNS: %B"
	                           (let ((org-columns-default-format "%A"))
	                             (org-columns-get-format)))))
  ;; When COLUMNS property is set somewhere in the tree, use it over
  ;; the previous ways.
  (should
   (equal
    "%C"
    (org-test-with-temp-text
     "#+COLUMNS: %B\n* H\n:PROPERTIES:\n:COLUMNS: %C\n:END:\n** S\n<point>"
     (let ((org-columns-default-format "%A"))
       (org-columns-get-format)))))
  ;; When optional argument is provided, prefer it.
  (should
   (equal
    "%D"
    (org-test-with-temp-text
     "#+COLUMNS: %B\n* H\n:PROPERTIES:\n:COLUMNS: %C\n:END:\n** S\n<point>"
     (let ((org-columns-default-format "%A"))
       (org-columns-get-format "%D")))))
  ;; An empty COLUMNS keyword falls back to the default format.
  (should
   (equal "%A"
	  (org-test-with-temp-text "#+COLUMNS:\n* H"
	                           (let ((org-columns-default-format "%A"))
	                             (org-columns-get-format)))))
  ;; A whitespace-only COLUMNS keyword falls back as well.
  (should
   (equal "%A"
	  (org-test-with-temp-text "#+COLUMNS:    \n* H"
	                           (let ((org-columns-default-format "%A"))
	                             (org-columns-get-format)))))
  ;; An empty COLUMNS property falls back to the COLUMNS keyword.
  (should
   (equal
    "%B"
    (org-test-with-temp-text
     "#+COLUMNS: %B\n* H\n:PROPERTIES:\n:COLUMNS:\n:END:\n** S\n<point>"
     (let ((org-columns-default-format "%A"))
       (org-columns-get-format)))))
  ;; An empty optional argument falls back to other sources.
  (should
   (equal "%B"
	  (org-test-with-temp-text "#+COLUMNS: %B\n* H"
	                           (let ((org-columns-default-format "%A"))
	                             (org-columns-get-format ""))))))

(ert-deftest test-org-colview/replace-columns-keyword ()
  "Test `org-columns--replace-columns-keyword'."
  (should
   (equal "#+COLUMNS: %TODO\n* H"
	  (org-test-with-temp-text "#+COLUMNS: %ITEM\n* H"
	    (should (org-columns--replace-columns-keyword "%TODO"))
	    (buffer-string))))
  (should
   (equal "#+columns: %TODO\n* H"
	  (org-test-with-temp-text "#+columns: %ITEM\n* H"
	    (should (org-columns--replace-columns-keyword "%TODO"))
	    (buffer-string))))
  (should
   (equal "#+TITLE: %ITEM\n* H"
	  (org-test-with-temp-text "#+TITLE: %ITEM\n* H"
	    (should-not (org-columns--replace-columns-keyword "%TODO"))
	    (buffer-string)))))

(ert-deftest test-org-colview/insert-columns-keyword ()
  "Test `org-columns--insert-columns-keyword'."
  (should
   (equal "#+COLUMNS: %TODO\n* H"
	  (org-test-with-temp-text "* H"
	    (org-columns--insert-columns-keyword "%TODO")
	    (buffer-string))))
  ;; Preserve the historical behavior of inserting the keyword just
  ;; before the first heading, after any existing preamble.
  (should
   (equal "Intro\n#+COLUMNS: %TODO\n* H"
	  (org-test-with-temp-text "Intro\n* H"
	    (org-columns--insert-columns-keyword "%TODO")
	    (buffer-string)))))

(ert-deftest test-org-colview/columns-scope ()
  "Test `org-columns' scope."
  ;; Before the first headline, view all document.
  (should
   (equal
    '("H1" "H2" "H3")
    (org-test-with-temp-text "Top\n* H1\n** H2\n* H3"
      (let ((org-columns-default-format "%ITEM")) (org-columns))
      (org-map-entries
       (lambda () (get-char-property (point) 'org-columns-value))))))
  ;; When :COLUMNS: is set up in the hierarchy, view tree starting
  ;; there.
  (should
   (equal
    '(nil "H2" "H3" nil)
    (org-test-with-temp-text
	"* H1\n** H2\n:PROPERTIES:\n:COLUMNS: %ITEM\n:END:\n*** <point>H3\n* H4"
      (let ((org-columns-default-format "%ITEM")) (org-columns))
      (org-map-entries
       (lambda () (get-char-property (point) 'org-columns-value))))))
  ;; Otherwise, view tree starting at the current headline.
  (should
   (equal
    '(nil "H2" "H3" nil)
    (org-test-with-temp-text "Top\n* H1\n** <point>H2\n*** H3\n* H4"
      (let ((org-columns-default-format "%ITEM")) (org-columns))
      (org-map-entries
       (lambda () (get-char-property (point) 'org-columns-value))))))
  ;; File-level COLUMNS only provides the format, not the scope.
  (should
   (equal
    '(nil "H2" "H3" nil)
    (org-test-with-temp-text
	"#+COLUMNS: %ITEM
* H1
** <point>H2
*** H3
* H4"
      (org-columns)
      (org-map-entries
       (lambda () (get-char-property (point) 'org-columns-value))))))
  ;; With a non-nil prefix argument, always view all document.
  (should
   (equal
    '("H1" "H2" "H3" "H4")
    (org-test-with-temp-text
	"* H1\n** H2\n:PROPERTIES:\n:COLUMNS: %ITEM\n:END:\n*** <point>H3\n* H4"
      (let ((org-columns-default-format "%ITEM")) (org-columns t))
      (org-map-entries
       (lambda () (get-char-property (point) 'org-columns-value))))))
  (should
   (equal
    '("1" "1")
    (org-test-with-temp-text
	"Top\n* H1\n** <point>H2\n:PROPERTIES:\n:A: 1\n:END:"
      (let ((org-columns-default-format "%A{+}")) (org-columns t))
      (org-map-entries
       (lambda () (get-char-property (point) 'org-columns-value))))))
  ;; Compute summaries separately for each top-level tree when viewing
  ;; the whole document.
  (should
   (equal
    '(("H1" . "1")
      ("S1" . "1")
      ("H2" . "2")
      ("S2" . "2"))
    (org-test-with-temp-text
	"* H1
** S1
:PROPERTIES:
:A: 1
:END:
* H2
** S2
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-default-format "%A{+}"))
	(org-columns t))
      (org-map-entries
       (lambda ()
	 (cons (org-get-heading t t t t)
	       (get-char-property (point) 'org-columns-value))))))))

(ert-deftest test-org-colview/columns-width ()
  "Test `org-columns' column widths."
  ;; When a width is specified in the format, use it.
  (should
   (= 9
      (org-test-with-temp-text "* H"
	(let ((org-columns-default-format "%9ITEM")) (org-columns))
	(aref org-columns-current-maxwidths 0))))
  ;; Otherwise, use the width of the largest value in the column.
  (should
   (= 2
      (org-test-with-temp-text
	  "* H\n:PROPERTIES:\n:P: X\n:END:\n** H2\n:PROPERTIES:\n:P: XX\n:END:"
	(let ((org-columns-default-format "%P")) (org-columns))
	(aref org-columns-current-maxwidths 0))))
  ;; If the title is wider than the widest value, use title width
  ;; instead.
  (should
   (= 4
      (org-test-with-temp-text "* H"
	(let ((org-columns-default-format "%ITEM")) (org-columns))
	(aref org-columns-current-maxwidths 0))))
  ;; Special case: stars do count for ITEM.
  (should
   (= 6
      (org-test-with-temp-text "* Head"
	(let ((org-columns-default-format "%ITEM")) (org-columns))
	(aref org-columns-current-maxwidths 0))))
  ;; Special case: width takes into account link narrowing in ITEM.
  (should
   (equal
    '("* 123" . 5)
    (org-test-with-temp-text "* [[https://orgmode.org][123]]"
      (let ((org-columns-default-format "%ITEM")) (org-columns))
      (cons (get-char-property (point) 'org-columns-value-modified)
	    (aref org-columns-current-maxwidths 0)))))
  ;; When a value is too wide for the current column, add ellipses.
  ;; Take into consideration length of `org-columns-ellipses'.
  (should
   (equal "123.. |"
	  (org-test-with-temp-text "* H\n:PROPERTIES:\n:P: 123456\n:END:"
	    (let ((org-columns-default-format "%5P")
		  (org-columns-ellipses ".."))
	      (org-columns))
	    (org-trim (get-char-property (point) 'display)))))
  (should
   (equal (if (= 1 (char-width ?…)) "1234… |" "123… |")
	  (org-test-with-temp-text "* H\n:PROPERTIES:\n:P: 123456\n:END:"
	    (let ((org-columns-default-format "%5P")
		  (org-columns-ellipses "…"))
	      (org-columns))
	    (org-trim (get-char-property (point) 'display))))))

(ert-deftest test-org-colview/columns-summary-beyond-level-29 ()
  "Summarize headings beyond outline level 29."
  (should
   (equal
    "2"
    (org-test-with-temp-text
	(format "* H
%s S
:PROPERTIES:
:A: 2
:END:"
		(make-string 30 ?*))
      (let ((org-columns-default-format "%A{min}")
	    (org-inlinetask-min-level 31))
	(org-element-update-syntax)
	(org-columns))
      (get-char-property (point-min) 'org-columns-value)))))

(ert-deftest test-org-colview/columns-summary ()
  "Test `org-columns' summary types."
  ;; {+} and {+;format} add numbers.
  (should
   (equal
    "3"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-default-format "%A{+}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "3.0"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-default-format "%A{+;%.1f}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {$} is a shortcut for {+;%.2f}.
  (should
   (equal
    "3.60"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1.50
:END:
** S1
:PROPERTIES:
:A: 2.10
:END:"
      (let ((org-columns-default-format "%A{$}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; Obey to format string even in leaf values.
  (should
   (equal
    "1.0"
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1
:END:"
      (let ((org-columns-default-format "%A{+;%.1f}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {:} sums times.  Plain numbers are minutes.
  (should
   (equal
    "4:10"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1:30
:END:
** S1
:PROPERTIES:
:A: 2:40
:END:"
      (let ((org-columns-default-format "%A{:}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "1:32"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1:30
:END:
** S1
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-default-format "%A{:}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {X}, {X/} and {X%} indicate checkbox status.
  (should
   (equal
    "[ ]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [ ]
:END:
** S1
:PROPERTIES:
:A: [ ]
:END:"
      (let ((org-columns-default-format "%A{X}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "[-]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [ ]
:END:
** S1
:PROPERTIES:
:A: [X]
:END:"
      (let ((org-columns-default-format "%A{X}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "[X]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [X]
:END:
** S1
:PROPERTIES:
:A: [X]
:END:"
      (let ((org-columns-default-format "%A{X}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "[1/2]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [ ]
:END:
** S1
:PROPERTIES:
:A: [X]
:END:"
      (let ((org-columns-default-format "%A{X/}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "[50%]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [ ]
:END:
** S1
:PROPERTIES:
:A: [X]
:END:"
      (let ((org-columns-default-format "%A{X%}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {X/} handles recursive summaries.
  (should
   (equal
    "[1/2]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [ ]
:END:
** S2
*** S21
:PROPERTIES:
:A: [X]
:END:
*** S22
:PROPERTIES:
:A: [X]
:END:"
      (let ((org-columns-default-format "%A{X/}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "[1/2]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [X]
:END:
** S2
*** S21
:PROPERTIES:
:A: [ ]
:END:
*** S22
:PROPERTIES:
:A: [ ]
:END:"
      (let ((org-columns-default-format "%A{X/}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {X%} handles recursive summaries.
  (should
   (equal
    "[50%]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [ ]
:END:
** S2
*** S21
:PROPERTIES:
:A: [X]
:END:
*** S22
:PROPERTIES:
:A: [X]
:END:"
      (let ((org-columns-default-format "%A{X%}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "[50%]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [X]
:END:
** S2
*** S21
:PROPERTIES:
:A: [ ]
:END:
*** S22
:PROPERTIES:
:A: [ ]
:END:"
      (let ((org-columns-default-format "%A{X%}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {X/} handles multi-digit cookies.
  (should
   (equal
    "[1/2]"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: [10/10]
:END:
** S2
:PROPERTIES:
:A: [ ]
:END:"
      (let ((org-columns-default-format "%A{X/}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {min} is the smallest number in column, {max} the largest one.
  ;; {mean} is the arithmetic mean of numbers in column.
  (should
   (equal
    "42"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 99
:END:
** S1
:PROPERTIES:
:A: 42
:END:"
      (let ((org-columns-default-format "%A{min}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "99"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 99
:END:
** S1
:PROPERTIES:
:A: 42
:END:"
      (let ((org-columns-default-format "%A{max}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "51.0"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 60
:END:
** S1
:PROPERTIES:
:A: 42
:END:"
      (let ((org-columns-default-format "%A{mean}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {:min}, {:max} and {:mean} apply to time values.
  (should
   (equal
    "1:20"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 4:40
:END:
** S1
:PROPERTIES:
:A: 1:20
:END:"
      (let ((org-columns-default-format "%A{:min}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "4:40"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 4:40
:END:
** S1
:PROPERTIES:
:A: 1:20
:END:"
      (let ((org-columns-default-format "%A{:max}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "3:00"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 4:40
:END:
** S1
:PROPERTIES:
:A: 1:20
:END:"
      (let ((org-columns-default-format "%A{:mean}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {@min}, {@max} and {@mean} apply to ages.
  (should
   (equal
    "0min"
    (org-test-at-time "<2014-03-04 Tue>"
      (org-test-with-temp-text
	  "* H
** S1
:PROPERTIES:
:A: <2012-03-29 Thu>
:END:
** S1
:PROPERTIES:
:A: <2014-03-04 Tue>
:END:"
	(let ((org-columns-default-format "%A{@min}")) (org-columns))
	(get-char-property (point) 'org-columns-value-modified)))))
  (should
   (equal
    "2d"
    (org-test-at-time "<2014-03-04 Tue>"
      (org-test-with-temp-text
	  "* H
** S1
:PROPERTIES:
:A: <2014-03-03 Mon>
:END:
** S1
:PROPERTIES:
:A: <2014-03-02 Sun>
:END:"
	(let ((org-columns-default-format "%A{@max}")) (org-columns))
	(get-char-property (point) 'org-columns-value-modified)))))
  (should
   (equal
    "1d 12h"
    (org-test-at-time "<2014-03-04 Tue>"
      (org-test-with-temp-text
	  "* H
** S1
:PROPERTIES:
:A: <2014-03-03 Mon>
:END:
** S1
:PROPERTIES:
:A: <2014-03-02 Sun>
:END:"
	(let ((org-columns-default-format "%A{@mean}")) (org-columns))
	(get-char-property (point) 'org-columns-value-modified)))))
  ;; If a time value is expressed as a duration, return a duration.
  ;; If any of them follows H:MM:SS pattern, use it too.  Also handle
  ;; combinations of duration and H:MM:SS patterns.
  (should
   (equal
    "3d 4:20"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 3d 3h
:END:
** S1
:PROPERTIES:
:A: 1:20
:END:"
      (let ((org-columns-default-format "%A{:}")
	    (org-duration-units '(("d" . 1440) ("h" . 60)))
	    (org-duration-format '(("d" . nil) (special . h:mm))))
	(org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "6:00:10"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 4:40:10
:END:
** S1
:PROPERTIES:
:A: 1:20
:END:"
      (let ((org-columns-default-format "%A{:}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  (should
   (equal
    "3d 4:20"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 3d 3h
:END:
** S1
:PROPERTIES:
:A: 0d 1:20
:END:"
      (let ((org-columns-default-format "%A{:}")
	    (org-duration-units '(("d" . 1440) ("h" . 60)))
	    (org-duration-format '(("d" . nil) (special . h:mm))))
	(org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; @min, @max and @mean also accept regular duration.
  (should
   (equal
    "1d 10h"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1d 10h 0min
:END:
** S1
:PROPERTIES:
:A: 5d 3h
:END:"
      (let ((org-columns-default-format "%A{@min}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; {est+} gives a low-high estimate using mean and standard
  ;; deviation.
  (should
   (equal
    "3-17"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 0-10
:END:
** S1
:PROPERTIES:
:A: 0-10
:END:"
      (let ((org-columns-default-format "%A{est+}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; When using {est+} summary, a single number is understood as
  ;; a degenerate range.
  (should
   (equal
    "4-4"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 4
:END:
"
      (let ((org-columns-default-format "%A{est+}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; Allow custom summary types.
  (should
   (equal
    "1|2"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-summary-types
	     `(("custom" . ,(lambda (s _) (mapconcat #'identity s "|")))))
	    (org-columns-default-format "%A{custom}")) (org-columns))
      (get-char-property (point) 'org-columns-value-modified))))
  ;; Allow custom _collect_ for summary types.
  (should
   (equal
    "2"
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 2
:A-OK: 1
:END:"
     (let ((org-columns-summary-types
	    '(("custom" org-columns--summary-sum
	       (lambda (p)
                 (if (equal "1" (org-entry-get nil (format "%s-OK" p)))
		     (org-entry-get nil p)
		   "")))))
	   (org-columns-default-format "%A{custom}")) (org-columns))
     (get-char-property (point) 'org-columns-value-modified))))
  ;; Allow custom collect function to be used for different columns
  (should
   (equal
    '("2" "1")
    (org-test-with-temp-text
     "* H
** S1
:PROPERTIES:
:A: 1
:B: 1
:B-OK: 1
:END:
** S1
:PROPERTIES:
:A: 2
:B: 2
:A-OK: 1
:END:"
     (let ((org-columns-summary-types
	    '(("custom" org-columns--summary-sum
	       (lambda (p)
                 (if (equal "1" (org-entry-get nil (format "%s-OK" p)))
		     (org-entry-get nil p)
		   "")))))
	   (org-columns-default-format "%A{custom} %B{custom}")) (org-columns))
     (list (get-char-property (point) 'org-columns-value-modified)
	   (get-char-property (1+ (point)) 'org-columns-value-modified)))))
  ;; Allow multiple summary types applied to the same property.
  (should
   (equal
    '("42" "99")
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 99
:END:
** S1
:PROPERTIES:
:A: 42
:END:"
      (let ((org-columns-default-format "%A{min} %A{max}")) (org-columns))
      (list (get-char-property (point) 'org-columns-value-modified)
	    (get-char-property (1+ (point)) 'org-columns-value-modified)))))
  ;; Allow mixing both summarized and non-summarized columns for
  ;; a property.  However, the first column takes precedence and
  ;; updates the value.
  (should
   (equal
    '("1000" "42")
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1000
:END:
** S1
:PROPERTIES:
:A: 99
:END:
** S1
:PROPERTIES:
:A: 42
:END:"
      (let ((org-columns-default-format "%A %A{min}")) (org-columns))
      (list (get-char-property (point) 'org-columns-value-modified)
	    (get-char-property (1+ (point)) 'org-columns-value-modified)))))
  (should
   (equal
    '("42" "42")
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1000
:END:
** S1
:PROPERTIES:
:A: 99
:END:
** S1
:PROPERTIES:
:A: 42
:END:"
      (let ((org-columns-default-format "%A{min} %A")) (org-columns))
      (list (get-char-property (point) 'org-columns-value-modified)
	    (get-char-property (1+ (point)) 'org-columns-value-modified))))))

(ert-deftest test-org-colview/columns-custom-summary-hierarchical ()
  "Test custom summary types on hierarchical headings."
  (should
   (equal
    '(("Root" . "1|2|3|4")
      ("Group 1" . "1|2")
      ("Leaf 1" . "1")
      ("Leaf 2" . "2")
      ("Group 2" . "3|4")
      ("Leaf 3" . "3")
      ("Leaf 4" . "4"))
    (org-test-with-temp-text
	"* Root
** Group 1
*** Leaf 1
:PROPERTIES:
:A: 1
:END:
*** Leaf 2
:PROPERTIES:
:A: 2
:END:
** Group 2
*** Leaf 3
:PROPERTIES:
:A: 3
:END:
*** Leaf 4
:PROPERTIES:
:A: 4
:END:"
      (let ((org-columns-summary-types
             `(("join" . ,(lambda (values _)
                            (mapconcat #'identity values "|")))))
	    (org-columns-default-format "%A{join}"))
	(org-columns))
      (let (results)
	(org-map-entries
	 (lambda ()
	   (push (cons (org-get-heading t t t t)
		       (get-char-property (point) 'org-columns-value-modified))
		 results)))
	(nreverse results))))))

(ert-deftest test-org-colview/columns-new ()
  "Test `org-columns-new' specifications."
  ;; Insert new column at the left of the current one.
  (should
   (equal '("FOO" "ITEM")
	  (org-test-with-temp-text "* H"
	    (let ((org-columns-default-format "%ITEM")) (org-columns))
	    (org-columns-new nil "FOO" "FOO" nil nil nil)
	    (list (get-char-property (point) 'org-columns-key)
		  (get-char-property (1+ (point)) 'org-columns-key)))))
  (should
   (equal '("ITEM" "FOO" "BAR")
	  (org-test-with-temp-text "* H"
	    (let ((org-columns-default-format "%ITEM %BAR")) (org-columns))
	    (forward-char)
	    (org-columns-new nil "FOO" "FOO" nil nil nil)
	    (list (get-char-property (1- (point)) 'org-columns-key)
		  (get-char-property (point) 'org-columns-key)
		  (get-char-property (1+ (point)) 'org-columns-key)))))
  ;; Update #+COLUMNS keyword if needed.
  (should
   (equal "#+COLUMNS: %FOO %ITEM"
	  (org-test-with-temp-text "#+COLUMNS: %ITEM\n<point>* H"
	    (let ((org-columns-default-format "%ITEM")) (org-columns))
	    (org-columns-new nil "FOO" "FOO" nil nil nil)
	    (goto-char (point-min))
	    (buffer-substring-no-properties (point) (line-end-position)))))
  (should
   (equal "#+COLUMNS: %ITEM %FOO %BAR"
	  (org-test-with-temp-text "#+COLUMNS: %ITEM %BAR\n<point>* H"
	    (let ((org-columns-default-format "%ITEM %BAR")) (org-columns))
	    (forward-char)
	    (org-columns-new nil "FOO" "FOO" nil nil nil)
	    (goto-char (point-min))
	    (buffer-substring-no-properties (point) (line-end-position)))))
  ;; Mind case when updating #+COLUMNS.
  (should
   (equal "#+COLUMNS: %ITEM %Foo %BAR"
	  (org-test-with-temp-text "#+COLUMNS: %ITEM %BAR\n<point>* H"
	    (let ((org-columns-default-format "%ITEM %BAR")) (org-columns))
	    (forward-char)
	    (org-columns-new nil "Foo" "Foo" nil nil nil)
	    (goto-char (point-min))
	    (buffer-substring-no-properties (point) (line-end-position)))))
  (should
   (equal "#+columns: %ITEM %Foo %BAR"
	  (org-test-with-temp-text "#+columns: %ITEM %BAR\n<point>* H"
	    (let ((org-columns-default-format "%ITEM %BAR")) (org-columns))
	    (forward-char)
	    (org-columns-new nil "Foo" "Foo" nil nil nil)
	    (goto-char (point-min))
	    (buffer-substring-no-properties (point) (line-end-position)))))
  ;; Also update :COLUMNS: properties.
  (should
   (equal "%FOO %ITEM"
	  (org-test-with-temp-text "* H\n:PROPERTIES:\n:COLUMNS: %ITEM\n:END:"
	    (let ((org-columns-default-format "%ITEM")) (org-columns))
	    (org-columns-new nil "FOO" "FOO" nil nil nil)
	    (org-entry-get nil "COLUMNS"))))
  ;; If no keyword nor any property is available, insert one.
  (should
   (string-match-p (regexp-quote "#+COLUMNS: %FOO %ITEM")
		   (org-test-with-temp-text "* H"
		     (let ((org-columns-default-format "%ITEM")) (org-columns))
		     (org-columns-new nil "FOO" "FOO" nil nil nil)
		     (buffer-string)))))

(ert-deftest test-org-colview/columns-update ()
  "Test `org-columns-update' specifications."
  ;; Update display.
  (should
   (equal
    "12    |"
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1
:END:
"
      (let ((org-columns-default-format "%5A")) (org-columns))
      (search-forward "1")
      (insert "2")
      (org-columns-update "A")
      (get-char-property (point-min) 'display))))
  ;; Update is case-insensitive.
  (should
   (equal
    "12    |"
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1
:END:
"
      (let ((org-columns-default-format "%5A")) (org-columns))
      (search-forward "1")
      (insert "2")
      (org-columns-update "a")
      (get-char-property (point-min) 'display))))
  ;; Update stored values.
  (should
   (equal
    '("12" "12")
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1
:END:
"
      (let ((org-columns-default-format "%5A")) (org-columns))
      (search-forward "1")
      (insert "2")
      (org-columns-update "A")
      (list (get-char-property (point-min) 'org-columns-value)
	    (get-char-property (point-min) 'org-columns-value-modified)))))
  ;; When multiple columns are using the same property, value is
  ;; updated according to the specifications of the first one.
  (should
   (equal
    "2"
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1
:END:
** S
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-default-format "%A{min} %A")) (org-columns))
      (org-columns-update "A")
      (org-entry-get nil "A"))))
  (should
   (equal
    "1"
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: 1
:END:
** S
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-default-format "%A %A{min}")) (org-columns))
      (org-columns-update "A")
      (org-entry-get nil "A"))))
  ;; Ensure modifications propagate in upper levels even when multiple
  ;; summary types apply to the same property.
  (should
   (equal
    '("1" "22")
    (org-test-with-temp-text
	"* H
** S1
:PROPERTIES:
:A: 1
:END:
** S2
:PROPERTIES:
:A: <point>2
:END:"
      (save-excursion
	(goto-char (point-min))
	(let ((org-columns-default-format "%A{min} %A{max}")) (org-columns)))
      (insert "2")
      (org-columns-update "A")
      (list (get-char-property 1 'org-columns-value)
	    (get-char-property 2 'org-columns-value-modified)))))
  ;; Ensure additional processing is done (e.g., ellipses, special
  ;; keywords fontification...).
  (should
   (equal
    "ve.. |"
    (org-test-with-temp-text
	"* H
:PROPERTIES:
:A: text
:END:
"
      (let ((org-columns-default-format "%4A")
	    (org-columns-ellipses ".."))
	(org-columns))
      (search-forward ":A: ")
      (insert "very long ")
      (org-columns-update "A")
      (get-char-property (point-min) 'display))))
  ;; Values obtained from inline tasks at the minimum inline task level
  ;; or deeper are at the same level as those obtained from children of
  ;; the current node.
  (when (featurep 'org-inlinetask)
    (dolist (stars '("***************" "****************"))
      (should
       (equal
	"2"
	(org-test-with-temp-text
	    (format "* H
%s Inline task
:PROPERTIES:
:A: 2
:END:
%s END
** Children
:PROPERTIES:
:A: 3
:END:
"
		    stars
		    stars)
	  (let ((org-columns-default-format "%A{min}")
		(org-columns-ellipses "..")
		(org-inlinetask-min-level 15))
	    (org-element-update-syntax)
	    (org-columns))
	  (get-char-property (point-min) 'org-columns-value))))))
  ;; An entry gets a summary even when its only deeper heading is an
  ;; inline task at the deepest supported level.
  (when (featurep 'org-inlinetask)
    (should
     (equal
      "2"
      (org-test-with-temp-text
	  (let ((stars (make-string 29 ?*)))
	    (format "* A
** B
%s Inline task
:PROPERTIES:
:A: 2
:END:
%s END
** C
"
		    stars
		    stars))
	(let ((org-columns-default-format "%A{min}")
	      (org-inlinetask-min-level 15))
	  (org-element-update-syntax)
	  (org-columns))
	(search-forward "** B")
	(get-char-property (line-beginning-position) 'org-columns-value)))))
  ;; Handle `org-columns-modify-value-for-display-function', even with
  ;; multiple titles for the same property.
  (should
   (equal '("foo" "bar")
	  (org-test-with-temp-text "* H"
	    (let ((org-columns-default-format "%ITEM %ITEM(Name)")
		  (org-columns-modify-value-for-display-function
		   (lambda (title _value)
		     (pcase title ("ITEM" "foo") ("Name" "bar") (_ "baz")))))
	      (org-columns))
	    (list (get-char-property 1 'org-columns-value-modified)
		  (get-char-property 2 'org-columns-value-modified))))))

(ert-deftest test-org-colview/columns-move-row-down ()
  "Test `org-columns-move-row-down' specifications."
  (should
   (equal "* H
** B
** A
"
          (org-test-with-temp-text "* H
** A
** B
"
            (let ((org-columns-default-format "%ITEM")) (org-columns)
                 (forward-line 1)
                 (org-columns-move-row-down)
                 (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest test-org-colview/columns-move-row-up ()
  "Test `org-columns-move-row-up' specifications."
  (should
   (equal "* H
** B
** A
"
          (org-test-with-temp-text "* H
** A
** B
"
            (let ((org-columns-default-format "%ITEM")) (org-columns)
                 (forward-line 2)
                 (org-columns-move-row-up)
                 (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest test-org-colview/columns--move-row-stay-at-the-same-column ()
  "After function call 'org-columns--move-row' point should stay at the same column."
  ;; `current-column' did not return _visual_ column prior to Emacs 29.
  (skip-unless (version<= "29" emacs-version))
  (should
   (equal 35
          (org-test-with-temp-text "* H
** A
** B
"
            (org-columns)
            (forward-line 1)
            (forward-char 2)
            (org-columns--move-row)
            (current-column)))))

(ert-deftest test-org-colview/columns-move-row-down-with-subheading ()
  "Test `org-columns-move-row-up' specifications with subheading."
  (should
   (equal "* H
** B
** A
*** A1
"

                    (org-test-with-temp-text "* H
** A
*** A1
** B
"
          (let ((org-columns-default-format "%ITEM")) (org-columns)
               (forward-line 1)
               (org-columns-move-row-down)
               (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest test-org-colview/columns-move-left ()
  "Test `org-columns-move-left' specifications."
  ;; Error when trying to move the left-most column.
  (should-error
   (org-test-with-temp-text "* H"
     (let ((org-columns-default-format "%ITEM")) (org-columns))
     (org-columns-move-left)))
  ;; Otherwise, move column to left and update display.
  (should
   (equal '("2" "1")
	  (org-test-with-temp-text "* H\n:PROPERTIES:\n:A: 1\n:B: 2\n:END:"
	    (let ((org-columns-default-format "%A %B")) (org-columns))
	    (forward-char)
	    (org-columns-move-left)
	    (list (get-char-property (point) 'org-columns-value)
		  (get-char-property (1+ (point)) 'org-columns-value)))))
  ;; Handle multiple columns with the same property.
  (should
   (equal '("2" "1")
	  (org-test-with-temp-text
	      "* H
** S1
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 2
:END:"
	    (let ((org-columns-default-format "%ITEM %A{min} %A{max}"))
	      (org-columns))
	    (forward-char 2)
	    (org-columns-move-left)
	    (list (get-char-property (point) 'org-columns-value)
		  (get-char-property (1+ (point)) 'org-columns-value)))))
  ;; Special case: do not update values even if move entails changing
  ;; them.
  (should
   (equal "1"
	  (org-test-with-temp-text
	      "* H
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 99
:END:"
	    (let ((org-columns-default-format "%A %A{max}"))
	      (org-columns))
	    (forward-char)
	    (org-columns-move-left)
	    ;; Since the first column matching a given property
	    ;; determines how a value is computed, the following
	    ;; should return "99" instead.  However, this behavior is
	    ;; in practice surprising so we just ignore the value
	    ;; change.  It can be computed later.
	    (org-entry-get (point) "A")))))

(ert-deftest test-org-colview/columns-move-right ()
  "Test `org-columns-move-right' specifications."
  ;; Error when trying to move the right-most column.
  (should-error
   (org-test-with-temp-text "* H"
     (let ((org-columns-default-format "%ITEM")) (org-columns))
     (org-columns-move-right)))
  ;; Otherwise, move column to left and update display.
  (should
   (equal '("2" "1")
	  (org-test-with-temp-text "* H\n:PROPERTIES:\n:A: 1\n:B: 2\n:END:"
	    (let ((org-columns-default-format "%A %B")) (org-columns))
	    (org-columns-move-right)
	    (list (get-char-property (1- (point)) 'org-columns-value)
		  (get-char-property (point) 'org-columns-value)))))
  ;; Handle multiple columns with the same property.
  (should
   (equal '("2" "1")
	  (org-test-with-temp-text
	      "* H
** S1
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 2
:END:"
	    (let ((org-columns-default-format "%ITEM %A{min} %A{max}"))
	      (org-columns))
	    (forward-char)
	    (org-columns-move-right)
	    (list (get-char-property (1- (point)) 'org-columns-value)
		  (get-char-property (point) 'org-columns-value)))))
  ;; Special case: do not update values even if move entails changing
  ;; them.
  (should
   (equal "1"
	  (org-test-with-temp-text
	      "* H
:PROPERTIES:
:A: 1
:END:
** S1
:PROPERTIES:
:A: 99
:END:"
	    (let ((org-columns-default-format "%A %A{max}"))
	      (org-columns))
	    (org-columns-move-right)
	    ;; See `test-org-colview/columns-move-left' for an
	    ;; explanation.
	    (org-entry-get (point) "A")))))

(ert-deftest test-org-colview/columns-next-allowed-value ()
  "Test `org-columns-next-allowed-value' specifications."
  ;; Cannot shift "ITEM" property.
  (should-error
   (org-test-with-temp-text "* H"
     (let ((org-columns-default-format "%ITEM")) (org-columns))
     (org-columns-next-allowed-value)))
  ;; Throw an error when allowed values are not defined.
  (should-error
   (org-test-with-temp-text "* H\n:PROPERTIES:\n:A: 1\n:END:"
     (let ((org-columns-default-format "%A")) (org-columns))
     (org-columns-next-allowed-value)))
  ;; Throw an error when there's only one value to select.
  (should-error
   (org-test-with-temp-text "* H\n:PROPERTIES:\n:A: 1\n:A_ALL: 1\n:END:"
     (let ((org-columns-default-format "%A")) (org-columns))
     (org-columns-next-allowed-value)))
  ;; By default select the next allowed value.  Where there is no more
  ;; value, start again from first possible one.
  (should
   (equal "2"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 1\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value)
	    (org-entry-get (point) "A"))))
  (should
   (equal "3"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 2\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value)
	    (org-entry-get (point) "A"))))
  (should
   (equal "1"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 3\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value)
	    (org-entry-get (point) "A"))))
  ;; PREVIOUS argument moves backward.
  (should
   (equal "1"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 2\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value 'previous)
	    (org-entry-get (point) "A"))))
  (should
   (equal "2"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 3\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value 'previous)
	    (org-entry-get (point) "A"))))
  (should
   (equal "3"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 1\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value 'previous)
	    (org-entry-get (point) "A"))))
  ;; Select Nth element with optional argument NTH.
  (should
   (equal "1"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 2\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value nil 1)
	    (org-entry-get (point) "A"))))
  ;; If NTH is negative, go backwards, 0 being the last one and -1 the
  ;; penultimate.
  (should
   (equal "3"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 2\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value nil 0)
	    (org-entry-get (point) "A"))))
  (should
   (equal "2"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 2\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (org-columns-next-allowed-value nil -1)
	    (org-entry-get (point) "A"))))
  ;; Throw an error if NTH is greater than the number of allowed
  ;; values.
  (should-error
   (org-test-with-temp-text
       "* H\n:PROPERTIES:\n:A: 2\n:A_ALL: 1 2 3\n:END:"
     (let ((org-columns-default-format "%A")) (org-columns))
     (org-columns-next-allowed-value nil 4)
     (org-entry-get (point) "A")))
  ;; Pathological case: when shifting the value alters the current
  ;; heading, make sure all columns are still at their correct
  ;; location.
  (should
   (equal '("H" "" "" "" "TODO")
	  (let ((org-todo-keywords '((sequence "TODO" "DONE"))))
	    (org-test-with-temp-text "* H"
	      (let ((org-columns-default-format "%ITEM %A %B %C %TODO"))
		(org-columns)
		(forward-char 4)
		(org-columns-next-allowed-value)
		(list (get-char-property (- (point) 4) 'org-columns-value)
		      (get-char-property (- (point) 3) 'org-columns-value)
		      (get-char-property (- (point) 2) 'org-columns-value)
		      (get-char-property (- (point) 1) 'org-columns-value)
		      (get-char-property (point) 'org-columns-value)))))))
  (should
   (equal '("H" "VERYLONGTODO")
	  (let ((org-todo-keywords '((sequence "TODO" "VERYLONGTODO"))))
	    (org-test-with-temp-text "* TODO H"
	      (let ((org-columns-default-format "%ITEM %TODO"))
		(org-columns)
		(forward-char)
		(org-columns-next-allowed-value)
		(list (get-char-property (- (point) 1) 'org-columns-value)
		      (get-char-property (point) 'org-columns-value))))))))

(ert-deftest test-org-colview/columns-edit-value ()
  "Test `org-columns-edit-value' specifications."
  ;; Cannot edit CLOCKSUM column.
  (should-error
   (org-test-with-temp-text "* H"
     (let ((org-columns-default-format "%CLOCKSUM")) (org-columns))
     (org-columns-edit-value "CLOCKSUM")))
  ;; Edit a property with allowed values: pick one via completing-read.
  (should
   (equal "2"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: 1\n:A_ALL: 1 2 3\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (cl-letf (((symbol-function 'completing-read)
		       (lambda (&rest _) "2")))
	      (org-columns-edit-value))
	    (org-entry-get (point) "A"))))
  ;; Edit an unrestricted property: read the new value with read-string.
  (should
   (equal "new"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: old\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (cl-letf (((symbol-function 'read-string)
		       (lambda (&rest _) "new")))
	      (org-columns-edit-value))
	    (org-entry-get (point) "A"))))
  ;; When the new value matches the current one, the property is
  ;; left untouched.
  (should
   (equal "same"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: same\n:END:"
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (cl-letf (((symbol-function 'read-string)
		       (lambda (&rest _) "same")))
	      (org-columns-edit-value))
	    (org-entry-get (point) "A"))))
  ;; Edit a property when the headline is on line 1 (point-min):
  ;; exercises the lower bound of the read-only-property reset in
  ;; `org-columns--execute-and-update' and verifies read-only is restored.
  (should
   (equal "y"
	  (org-test-with-temp-text
	      "* H\n:PROPERTIES:\n:A: x\n:END:"
	    (should (= (line-beginning-position) (point-min)))
	    (let ((org-columns-default-format "%A")) (org-columns))
	    (cl-letf (((symbol-function 'read-string)
		       (lambda (&rest _) "y")))
	      (org-columns-edit-value))
	    (should (get-text-property (point) 'read-only))
	    (org-entry-get (point) "A"))))
  ;; Preserve narrowing while reading an ITEM value when the edited
  ;; heading is visible.
  (should
   (equal "* New\n** Child\n* Other"
	  (org-test-with-temp-text "* Old\n** Child\n* Other"
	    (narrow-to-region (point-min)
			      (save-excursion (org-end-of-subtree t t)))
	    (let ((beg (point-min))
		  (end (point-max)))
	      (let ((org-columns-default-format "%ITEM")) (org-columns))
	      (cl-letf (((symbol-function 'read-string)
			 (lambda (_prompt initial &rest _)
			   (should (equal initial "Old"))
			   (should (= beg (point-min)))
			   (should (= end (point-max)))
			   "New")))
		(org-columns-edit-value "ITEM")))
	    (save-restriction (widen) (buffer-string))))))

(ert-deftest test-org-colview/column-property/clocksum ()
  "Test `org-columns' display of the CLOCKSUM property."
  (org-test-with-temp-text
      "* H
CLOCK: [2022-11-03 06:00]--[2022-11-03 06:03] =>  0:03
** S1
CLOCK: [2022-11-03 06:03]--[2022-11-03 06:05] =>  0:02
** S2
empty
** S3
CLOCK: [2022-11-03 06:05]--[2022-11-03 06:06] =>  0:01"
    (let ((org-columns-default-format "%CLOCKSUM"))
      (org-columns))
    (should
     (equal
      '("0:06" "0:02" "" "0:01")
      (org-map-entries
       (lambda ()
         (get-char-property (point) 'org-columns-value-modified)))))))

(ert-deftest test-org-colview/column-property/clocksum_t ()
  "Test `org-columns' display of the CLOCKSUM_T property."
  (org-test-at-time "<2022-11-03>"
    (org-test-with-temp-text
        "* H
CLOCK: [2022-11-02 12:00]--[2022-11-03 02:00] =>  14:00
** S1
CLOCK: [2022-11-03 23:50]--[2022-11-04 01:50] =>  2:00
** S2
empty
** S3
CLOCK: [2022-11-03 06:05]--[2022-11-03 06:06] =>  0:01
"
      (let ((org-columns-default-format "%CLOCKSUM_T"))
        (org-columns))
      (should
       (equal
        '("2:11" "0:10" "" "0:01")
        (org-map-entries
         (lambda ()
           (get-char-property (point) 'org-columns-value-modified))))))))


;;; Dynamic block

(defun test-org-colview/dblock-formatter (ipos table params)
  "User-defined columnview dblock formatting function."
  (goto-char ipos)
  (insert-before-markers "Hello columnview!" "\n")
  (insert-before-markers (format "table has %d rows" (length table)) "\n")
  (insert-before-markers (format "there are %d parameters" (/ (length params) 2))))

(ert-deftest test-org-colview/dblock ()
  "Test the column view table."
  (should
   (equal
    "#+BEGIN: columnview
| ITEM |
|------|
| H    |
#+END:"
    (org-test-with-temp-text
        "* H\n<point>#+BEGIN: columnview\n#+END:"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  (should
   (equal
    "#+BEGIN: columnview
| ITEM | A |
|------+---|
| H    | 1 |
#+END:"
    (org-test-with-temp-text
        "* H\n:PROPERTIES:\n:A: 1\n:END:\n<point>#+BEGIN: columnview\n#+END:"
      (let ((org-columns-default-format "%ITEM %A")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  ;; Test column widths.
  (should
   (equal
    "#+BEGIN: columnview
| <5>  |
| ITEM |
|------|
| H    |
#+END:"
    (org-test-with-temp-text
        "* H\n<point>#+BEGIN: columnview\n#+END:"
      (let ((org-columns-default-format "%5ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  ;; Properties are case insensitive.
  (should
   (equal
    "#+BEGIN: columnview
| a |
|---|
| 1 |
#+END:"
    (org-test-with-temp-text
        "* H\n:PROPERTIES:\n:A: 1\n:END:\n<point>#+BEGIN: columnview\n#+END:"
      (let ((org-columns-default-format "%a")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  ;; Test titles given to columns.
  (should
   (equal
    "#+BEGIN: columnview
| Name | Prop |
|------+------|
| H    |    1 |
#+END:"
    (org-test-with-temp-text
        "* H\n:PROPERTIES:\n:A: 1\n:END:\n<point>#+BEGIN: columnview\n#+END:"
      (let ((org-columns-default-format "%ITEM(Name) %A(Prop)"))
        (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  ;; Test `:id' parameter
  (should
   (equal
    "#+BEGIN: columnview :id local
| ITEM |
|------|
| H1   |
| H1.1 |
#+END:
"
    (org-test-with-temp-text
        "* H1\n<point>#+BEGIN: columnview :id local\n#+END:\n** H1.1\n* H2"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Inherited COLUMNS makes capture start at "P", not at the block under "C".
  (should
   (equal
    "#+BEGIN: columnview
| ITEM |
|------|
| P    |
| C    |
#+END:"
    (org-test-with-temp-text
        "* P
:PROPERTIES:
:COLUMNS: %ITEM
:END:
** C
<point>#+BEGIN: columnview
#+END:"
      (org-update-dblock)
      (buffer-substring-no-properties (point) (point-max)))))
  (should
   (equal
    "#+BEGIN: columnview :id global
| ITEM |
|------|
| H1   |
| H1.1 |
| H2   |
#+END:
"
    (org-test-with-temp-text
        "\n* H1\n<point>#+BEGIN: columnview :id global\n#+END:\n** H1.1\n* H2"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Test `:hlines' parameter.
  (should
   (equal
    "#+BEGIN: columnview :hlines t :id global
| ITEM |
|------|
| H    |
|------|
| H2   |
|------|
| H2.1 |
#+END:\n"
    (org-test-with-temp-text
        "
* H
<point>#+BEGIN: columnview :hlines t :id global
#+END:
* H2
** H2.1"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  (should
   (equal
    "#+BEGIN: columnview :hlines 1 :id global
| ITEM |
|------|
| H    |
|------|
| H2   |
| H2.1 |
#+END:\n"
    (org-test-with-temp-text
        "
* H
<point>#+BEGIN: columnview :hlines 1 :id global
#+END:
* H2
** H2.1"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  (should
   (equal
    "#+BEGIN: columnview :hlines 1 :id \"id\"
| ITEM |
|------|
| H2   |
| H2.1 |
#+END:
"
    (org-test-with-temp-text
	"
* H
<point>#+BEGIN: columnview :hlines 1 :id \"id\"
#+END:
* H2
:PROPERTIES:
:ID: id
:END:
** H2.1"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  (should
   (equal
    "#+BEGIN: columnview :hlines 1 :id id
| ITEM |
|------|
| H2   |
| H2.1 |
#+END:
"
    (org-test-with-temp-text
	"
* H
<point>#+BEGIN: columnview :hlines 1 :id id
#+END:
* H2
:PROPERTIES:
:ID: id
:END:
** H2.1"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; File-level COLUMNS does not change the captured subtree.
  (should
   (equal
    "#+BEGIN: columnview :id id
| ITEM |
|------|
| H2   |
#+END:
"
    (org-test-with-temp-text
	"#+COLUMNS: %ITEM
* H
<point>#+BEGIN: columnview :id id
#+END:
* H2
:PROPERTIES:
:ID: id
:END:"
      (org-update-dblock)
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Test `:indent' parameter.
  (should
   (equal
    "#+BEGIN: columnview :indent t
| ITEM     |
|----------|
| H1       |
| \\_  H1.1 |
#+END:
"
    (org-test-with-temp-text
        "* H1\n<point>#+BEGIN: columnview :indent t\n#+END:\n** H1.1"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  (should
   (equal
    "#+BEGIN: columnview :indent t
| Prop | Name     |
|------+----------|
|      | H1       |
|      | \\_  H1.1 |
#+END:
"
    (org-test-with-temp-text
        "* H1\n<point>#+BEGIN: columnview :indent t\n#+END:\n** H1.1"
      (let ((org-columns-default-format "%A(Prop) %ITEM(Name)"))
        (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Test `:vlines' parameter.
  (should
   (equal
    "#+BEGIN: columnview :vlines t
|   | ITEM | A  |
|---+------+----|
|   | H    | 1  |
| / | <>   | <> |
#+END:"
    (org-test-with-temp-text
        "* H\n:PROPERTIES:\n:A: 1\n:END:\n<point>#+BEGIN: columnview :vlines t\n#+END:"
      (let ((org-columns-default-format "%ITEM %A")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  ;; Test `:skip-empty-rows' parameter.
  (should
   (equal
    "#+BEGIN: columnview :skip-empty-rows t
| ITEM | A |
|------+---|
| H1.1 | 1 |
#+END:
"
    (org-test-with-temp-text
        "
* H1
<point>#+BEGIN: columnview :skip-empty-rows t
#+END:
** H1.1
:PROPERTIES:
:A: 1
:END:"
      (let ((org-columns-default-format "%ITEM %A")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Test `:exclude-tags' parameter.
  (should
   (equal
    "#+BEGIN: columnview :exclude-tags (\"excludeme\")
| ITEM | A |
|------+---|
| H1   |   |
#+END:
"
    (org-test-with-temp-text
        "
* H1
<point>#+BEGIN: columnview :exclude-tags (\"excludeme\")
#+END:
** H1.1 :excludeme:
:PROPERTIES:
:A: 1
:END:"
      (let ((org-columns-default-format "%ITEM %A")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Test `:match' parameter.
  (should
   (equal
    "#+BEGIN: columnview :match \"A=1\"
| ITEM | A |
|------+---|
| H1.1 | 1 |
#+END:
"
    (org-test-with-temp-text
        "
* H1
<point>#+BEGIN: columnview :match \"A=1\"
#+END:
** H1.1
:PROPERTIES:
:A: 1
:END:
** H1.2
:PROPERTIES:
:A: 2
:END:"
      (let ((org-columns-default-format "%ITEM %A")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Test `:maxlevel' parameter.
  (should
   (equal
    "#+BEGIN: columnview :maxlevel 1 :id global
| ITEM |
|------|
| H1   |
| H2   |
#+END:
"
    (org-test-with-temp-text
        "
* H1
<point>#+BEGIN: columnview :maxlevel 1 :id global
#+END:
** H1.1
* H2"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Skip archived and commented trees.
  (should
   (equal
    "#+BEGIN: columnview
| ITEM |
|------|
| H1   |
| H1.3 |
#+END:
"
    (org-test-with-temp-text
        "
* H1
<point>#+BEGIN: columnview
#+END:
** H1.1 :ARCHIVE:
** COMMENT H1.2
** H1.3"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (outline-next-heading)))))
  ;; Test `:format' parameter.
  (should
   (equal
    "#+BEGIN: columnview :format \"%ITEM(Name)\"
| Name |
|------|
| H    |
#+END:"
    (org-test-with-temp-text
        "* H\n<point>#+BEGIN: columnview :format \"%ITEM(Name)\"\n#+END:"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  ;; When inserting ITEM values, make sure to clean sensitive
  ;; contents, like unique targets or forbidden inline src-blocks.
  (should
   (equal
    "#+BEGIN: columnview
| ITEM |
|------|
| H 1  |
#+END:"
    (org-test-with-temp-text
        "* H <<target>> 1\n<point>#+BEGIN: columnview\n#+END:"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  (should
   (equal
    "#+BEGIN: columnview
| ITEM |
|------|
| H 1  |
#+END:"
    (org-test-with-temp-text
        "* H src_emacs-lisp{(+ 1 1)} 1\n<point>#+BEGIN: columnview\n#+END:"
      (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
      (buffer-substring-no-properties (point) (point-max)))))
  ;; Active time stamps are displayed as inactive.
  (should
   (equal
    "#+BEGIN: columnview
| ITEM | d                | s                | t                |
|------+------------------+------------------+------------------|
| H    | [2020-05-14 Thu] | [2020-05-11 Mon] | [2020-06-10 Wed] |
#+END:"
    (org-test-with-temp-text
     "* H
SCHEDULED: <2020-05-11 Mon> DEADLINE: <2020-05-14 Thu>
<2020-06-10 Wed>
<point>#+BEGIN: columnview\n#+END:"
     (let ((org-columns-default-format
	    "%ITEM %DEADLINE(d) %SCHEDULED(s) %TIMESTAMP(t)"))
       (org-update-dblock))
     (buffer-substring-no-properties (point) (point-max)))))
  ;; custom formatting function
  (should
   (equal
    "#+BEGIN: columnview :formatter test-org-colview/dblock-formatter
Hello columnview!
table has 3 rows
there are 4 parameters
#+END:"
    (org-test-with-temp-text
     "* H\n<point>#+BEGIN: columnview :formatter test-org-colview/dblock-formatter\n#+END:"
     (let ((org-columns-default-format "%ITEM"))
       (org-update-dblock))
     (buffer-substring-no-properties (point) (point-max)))))
  ;; test headline linkification
  (should
   (equal
    "#+BEGIN: columnview :link t
| ITEM |
|------|
| [[*H][H]]    |
#+END:"
    (org-test-with-temp-text
     "* H\n<point>#+BEGIN: columnview :link t\n#+END:"
     (let ((org-columns-default-format "%ITEM")) (org-update-dblock))
     (buffer-substring-no-properties (point) (point-max))))))

(ert-deftest test-org-colview/priorities ()
  "Test that column view properly handles priorities."
  ;; test alphabetic priorities
  (should
   (equal "B"
          (org-test-with-temp-text
           "* [#B] Test"
           (let ((org-columns-default-format "%PRIORITY"))
             (org-columns)
             (get-char-property (point) 'org-columns-value)))))
  ;; test numeric single-digit priorities
  (should
   (equal "6"
          (org-test-with-temp-text
           "* [#6] Test"
           (let ((org-columns-default-format "%PRIORITY"))
             (org-columns)
             (get-char-property (point) 'org-columns-value)))))
  ;; test numeric double-digit priorities
  (should
   (equal "15"
          (org-test-with-temp-text
           "* [#15] Test"
           (let ((org-columns-default-format "%PRIORITY"))
             (org-columns)
             (get-char-property (point) 'org-columns-value)))))
  ;; test default numeric priority
  (should
   (equal "15"
          (org-test-with-temp-text
           "* Test"
           (let ((org-columns-default-format "%PRIORITY")
                 (org-default-priority 15))
             (org-columns)
             (get-char-property (point) 'org-columns-value))))))

(ert-deftest test-org-colview/quit-leaves-buffer-editable ()
  "Test that the buffer is editable again after exiting column view.
Column view restricts editing of the buffer text it covers to prevent
accidental edits while column view is active.  After `org-columns-quit'
the buffer must accept edits as normal."
  (should
   (org-test-with-temp-text "* H"
     (let ((org-columns-default-format "%ITEM")) (org-columns))
     (org-columns-quit)
     ;; Insert inside the heading text would error with `text-read-only'
     ;; if column view's protection were still active.
     (goto-char 2)
     (insert "X")
     (string= "*X H" (buffer-string)))))

(ert-deftest test-org-colview/quit-does-not-modify-buffer ()
  "Test that exiting column view does not leave the buffer marked as modified.
Column view is a read-only display layered over the buffer. It does not
change buffer content, so entering and exiting it must not be visible as
a buffer modification.  Exiting must leave the modified flag clean."
  (should-not
   (org-test-with-temp-text "* H"
     (set-buffer-modified-p nil)
     (let ((org-columns-default-format "%ITEM")) (org-columns))
     (org-columns-quit)
     (buffer-modified-p))))

(ert-deftest test-org-colview/org-columns-suspends-conflicting-modes ()
  "`org-columns' turns off `flyspell-mode' / `org-num-mode' while active."
  (dolist (mode '(flyspell-mode org-num-mode))
    (cl-letf (((symbol-function mode)
               (lambda (&optional arg)
                 (set (make-local-variable mode)
                      (and (numberp arg) (> arg 0))))))
      (org-test-with-temp-text "* H"
        (funcall mode 1)
        (let ((org-columns-default-format "%ITEM")) (org-columns))
        (should-not (symbol-value mode))))))

(ert-deftest test-org-colview/org-columns-quit-restores-conflicting-modes ()
  "`org-columns-quit' re-enables modes that were on before `org-columns'."
  (dolist (mode '(flyspell-mode org-num-mode))
    (cl-letf (((symbol-function mode)
               (lambda (&optional arg)
                 (set (make-local-variable mode)
                      (and (numberp arg) (> arg 0))))))
      (org-test-with-temp-text "* H"
        (funcall mode 1)
        (let ((org-columns-default-format "%ITEM")) (org-columns))
        (org-columns-quit)
        (should (symbol-value mode))))))

(provide 'test-org-colview)
;;; test-org-colview.el ends here
