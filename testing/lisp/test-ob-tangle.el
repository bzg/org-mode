;;; test-ob-tangle.el --- tests for ob-tangle.el  -*- lexical-binding: t; -*-

;; Copyright (c) 2010-2016, 2019 Eric Schulte
;; Authors: Eric Schulte

;; This file is not part of GNU Emacs.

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

;; Template test file for Org tests


;;; Code:

(require 'org-test "../testing/org-test")

(require 'subr-x)
(require 'ob-tangle)

(defvar org-capture-templates)

;; TODO
;; (ert-deftest ob-tangle/noweb-on-tangle ()
;;   "Noweb header arguments tangle correctly.
;; - yes      expand on both export and tangle
;; - no       expand on neither export or tangle
;; - tangle   expand on only tangle not export"
;;   (let ((target-file (make-temp-file "ob-tangle-test-")))
;;     (org-test-at-id "eb1f6498-5bd9-45e0-9c56-50717053e7b7"
;;       (org-narrow-to-subtree)
;;       (org-babel-tangle target-file))
;;     (let ((tang (with-temp-buffer
;;                (insert-file-contents target-file)
;;                (buffer-string))))
;;       (flet ((exp-p (arg)
;;                  (and
;;                   (string-match
;;                    (format "noweb-%s-start\\([^z-a]*\\)noweb-%s-end" arg arg)
;;                    tang)
;;                   (string-match "expanded" (match-string 1 tang)))))
;;      (should (exp-p "yes"))
;;      (should-not (exp-p "no"))
;;      (should (exp-p "tangle"))))))

(ert-deftest ob-tangle/tangle-preserve-trailing-empty-lines ()
  "Test tangle with trailing empty lines."
  (should
   (equal
    "1

"
    (org-test-with-temp-text-in-file
    "
#+header: :tangle \"test-ob-tangle.el\"
#+begin_src emacs-lisp
1

#+end_src"
    (unwind-protect
        (progn
          (org-babel-tangle)
          (with-temp-buffer
            (insert-file-contents "test-ob-tangle.el")
            (buffer-string)))
      (delete-file "test-ob-tangle.el"))))))

(ert-deftest ob-tangle/no-excessive-id-insertion-on-tangle ()
  "Don't add IDs to headings without tangling code blocks."
  (org-test-at-id "ef06fd7f-012b-4fde-87a2-2ae91504ea7e"
    (org-babel-next-src-block)
    (org-narrow-to-subtree)
    (org-babel-tangle)
    (should (null (org-id-get)))))

(ert-deftest ob-tangle/continued-code-blocks-w-noweb-ref ()
  "Test that the :noweb-ref header argument is used correctly."
  (org-test-at-id "54d68d4b-1544-4745-85ab-4f03b3cbd8a0"
    (let ((tangled
           "df|sed '1d'|awk '{print $5 \" \" $6}'|sort -n |tail -1|awk '{print $2}'"))
      (org-narrow-to-subtree)
      (org-babel-tangle)
      (should (unwind-protect
		  (with-temp-buffer
		    (insert-file-contents "babel.sh")
		    (goto-char (point-min))
		    (re-search-forward (regexp-quote tangled) nil t))
		(when (file-exists-p "babel.sh") (delete-file "babel.sh")))))))

(ert-deftest ob-tangle/expand-headers-as-noweb-references ()
  "Test that references to headers are expanded during noweb expansion."
  (org-test-at-id "2409e8ba-7b5f-4678-8888-e48aa02d8cb4"
    (org-babel-next-src-block 2)
    (let ((expanded (org-babel-expand-noweb-references nil nil :tangle)))
      (should (string-match (regexp-quote "simple") expanded))
      (should (string-match (regexp-quote "length 14") expanded)))))

(ert-deftest ob-tangle/comment-links-at-left-margin ()
  "Test commenting of links at left margin."
  (should
   (string-match
    (regexp-quote "# [[https://orgmode.org][Org mode]]")
    (org-test-with-temp-text-in-file
        "[[https://orgmode.org][Org mode]]
#+header: :comments org :results output :tangle \"test-ob-tangle.sh\"
#+begin_src sh
echo 1
#+end_src"
      (unwind-protect
          (progn (org-babel-tangle)
                 (with-temp-buffer (insert-file-contents "test-ob-tangle.sh")
                                   (buffer-string)))
        (delete-file "test-ob-tangle.sh"))))))

(ert-deftest ob-tangle/comment-org ()
  "Test :comments org."
  (should
   (string-match
    (regexp-quote ";; Function heading")
    (org-test-with-temp-text-in-file
        "* Function heading

  #+begin_src elisp :tangle \"test-ob-tange.el\" :comments org
    (message \"FOO\")
  #+end_src"
      (unwind-protect
          (progn (org-babel-tangle)
                 (with-temp-buffer (insert-file-contents "test-ob-tange.el")
                                   (buffer-string)))
        (delete-file "test-ob-tange.el"))))))

(ert-deftest ob-tangle/comment-links-numbering ()
  "Test numbering of source blocks when commenting with links."
  (should
   (org-test-with-temp-text-in-file
       "* H
#+header: :tangle \"test-ob-tangle.el\" :comments link
#+begin_src emacs-lisp
1
#+end_src

#+header: :tangle \"test-ob-tangle.el\" :comments link
#+begin_src emacs-lisp
2
#+end_src"
     (unwind-protect
         (progn
           (org-babel-tangle)
           (with-temp-buffer
             (insert-file-contents "test-ob-tangle.el")
             (goto-char (point-min))
             (and (search-forward "[H:1]]" nil t)
                  (search-forward "[H:2]]" nil t))))
       (delete-file "test-ob-tangle.el")))))

(ert-deftest ob-tangle/comment-links-relative-file ()
  "Test relative file name handling when commenting with links."
  (should
   (org-test-with-temp-text-in-file
       "* H
#+header: :tangle \"test-ob-tangle.el\" :comments link
#+begin_src emacs-lisp
1
#+end_src"
     (unwind-protect
	 (let ((org-babel-tangle-use-relative-file-links t)
               (file buffer-file-name))
	   (org-babel-tangle)
	   (with-temp-buffer
	     (insert-file-contents "test-ob-tangle.el")
	     (goto-char (point-min))
	     (search-forward
	      (concat "[file:" (file-name-nondirectory file))
	      nil t)))
       (delete-file "test-ob-tangle.el"))))
  (should
   (org-test-with-temp-text-in-file
       "* H
#+header: :tangle \"test-ob-tangle.el\" :comments link
#+begin_src emacs-lisp
1
#+end_src"
     (unwind-protect
	 (let ((org-babel-tangle-use-relative-file-links nil)
               (file buffer-file-name))
	   (org-babel-tangle)
	   (with-temp-buffer
	     (insert-file-contents "test-ob-tangle.el")
	     (goto-char (point-min))
	     (search-forward (concat "[file:" file) nil t)))
       (delete-file "test-ob-tangle.el")))))

(ert-deftest ob-tangle/comment-noweb-relative ()
  "Test :comments noweb tangling with relative file paths."
  (should
   (org-test-with-temp-text-in-file
       "* Inner
#+name: inner
#+begin_src emacs-lisp
2
#+end_src

* Main
#+header: :tangle \"test-ob-tangle.el\" :comments noweb :noweb yes
#+begin_src emacs-lisp
'(1
<<inner>>)
#+end_src"
    (unwind-protect
	(let ((org-babel-tangle-use-relative-file-links t)
              (file buffer-file-name))
          (org-babel-tangle)
          (with-temp-buffer
            (insert-file-contents "test-ob-tangle.el")
            (goto-char (point-min))
            (and
             (search-forward (concat ";; [[file:" (file-name-nondirectory file) "::inner") nil t)
             (search-forward ";; inner ends here\n" nil t))))
      (delete-file "test-ob-tangle.el")))))

(ert-deftest ob-tangle/comment-noweb-absolute ()
  "Test :comments noweb tangling with absolute file path."
  (should
   (org-test-with-temp-text-in-file
       "* Inner
#+name: inner
#+begin_src emacs-lisp
2
#+end_src

* Main
#+header: :tangle \"test-ob-tangle.el\" :comments noweb :noweb yes
#+begin_src emacs-lisp
1
<<inner>>
#+end_src"
     (unwind-protect
	 (let ((org-babel-tangle-use-relative-file-links nil)
               (file buffer-file-name))
	   (org-babel-tangle)
	   (with-temp-buffer
	     (insert-file-contents "test-ob-tangle.el")
	     (goto-char (point-min))
             (and
              (search-forward (concat ";; [[file:" file "::inner") nil t)
              (search-forward ";; inner ends here" nil t))))
       (delete-file "test-ob-tangle.el")))))

(ert-deftest ob-tangle/jump-to-org ()
  "Test `org-babel-tangle-jump-to-org' specifications."
  ;; Make sure temporary files will be visited inside Emacs.
  (let ((org-file-apps '((t . emacs))))
    ;; Standard test.
    (should
     (equal
      "* H\n#+begin_src emacs-lisp\n1\n#+end_src"
      (org-test-with-temp-text-in-file
          "* H\n#+begin_src emacs-lisp\n1\n#+end_src"
	(let ((file (buffer-file-name)))
          (org-test-with-temp-text
              (format ";; [[file:%s][H:1]]\n<point>1\n;; H:1 ends here\n"
                      (file-name-nondirectory file))
            (org-babel-tangle-jump-to-org)
            (buffer-string))))))
    ;; Multiple blocks in the same section.
    (should
     (equal
      "2"
      (org-test-with-temp-text-in-file
          "* H

first block

#+begin_src emacs-lisp
1
#+end_src

another block

#+begin_src emacs-lisp
2
#+end_src
"
	(let ((file (buffer-file-name)))
          (org-test-with-temp-text
              (format ";; [[file:%s][H:2]]\n<point>2\n;; H:2 ends here\n"
                      (file-name-nondirectory file))
            (org-babel-tangle-jump-to-org)
            (buffer-substring (line-beginning-position)
                              (line-end-position)))))))
    ;; Preserve position within the source code.
    (should
     (equal
      "1)"
      (org-test-with-temp-text-in-file
          "* H\n#+begin_src emacs-lisp\n(+ 1 1)\n#+end_src"
	(let ((file (buffer-file-name)))
          (org-test-with-temp-text
              (format ";; [[file:%s][H:1]]\n(+ 1 <point>1)\n;; H:1 ends here\n"
                      (file-name-nondirectory file))
            (org-babel-tangle-jump-to-org)
            (buffer-substring-no-properties (point) (line-end-position)))))))
    ;; Blocks before first heading.
    (should
     (equal
      "Buffer start\n#+begin_src emacs-lisp\n1\n#+end_src\n* H"
      (org-test-with-temp-text-in-file
          "Buffer start\n#+begin_src emacs-lisp\n1\n#+end_src\n* H"
	(let ((file (buffer-file-name)))
          (org-test-with-temp-text
              (format ";; [[file:%s][H:1]]\n<point>1\n;; H:1 ends here\n"
                      (file-name-nondirectory file))
            (org-babel-tangle-jump-to-org)
            (buffer-string))))))
    ;; Special case: buffer starts with a source block.
    (should
     (equal
      "#+begin_src emacs-lisp\n1\n#+end_src\n* H"
      (org-test-with-temp-text-in-file
          "#+begin_src emacs-lisp\n1\n#+end_src\n* H"
	(let ((file (buffer-file-name)))
          (org-test-with-temp-text
              (format ";; [[file:%s][H:1]]\n<point>1\n;; H:1 ends here\n"
                      (file-name-nondirectory file))
            (org-babel-tangle-jump-to-org)
            (buffer-string))))))))

(ert-deftest ob-tangle/nested-block ()
  "Test tangling of org file with nested block."
  (should
   (string=
    "#+begin_src org
,#+begin_src emacs-lisp
1
,#+end_src
#+end_src
"
    (org-test-with-temp-text-in-file
        "#+header: :tangle \"test-ob-tangle.org\"
#+begin_src org
,#+begin_src org
,,#+begin_src emacs-lisp
1
,,#+end_src
,#+end_src
#+end_src"
      (unwind-protect
          (progn (org-babel-tangle)
                 (with-temp-buffer (insert-file-contents "test-ob-tangle.org")
                                   (buffer-string)))
        (delete-file "test-ob-tangle.org"))))))

(ert-deftest ob-tangle/block-order ()
  "Test order of tangled blocks."
  ;; Order per language.
  (should
   (equal '("1" "2")
	  (let ((file (make-temp-file "org-tangle-")))
	    (unwind-protect
		(progn
		  (org-test-with-temp-text-in-file
		      (format "#+property: header-args :tangle %S
#+begin_src emacs-lisp
1
#+end_src

#+begin_src emacs-lisp
2
#+end_src"
			      file)
		    (org-babel-tangle))
		  (with-temp-buffer
		    (insert-file-contents file)
		    (org-split-string (buffer-string))))
	      (delete-file file)))))
  ;; Order per source block.
  (should
   (equal '("1" "2")
	  (let ((file (make-temp-file "org-tangle-")))
	    (unwind-protect
		(progn
		  (org-test-with-temp-text-in-file
		      (format "#+property: header-args :tangle %S
#+begin_src foo
1
#+end_src

#+begin_src bar
2
#+end_src"
			      file)
		    (org-babel-tangle))
		  (with-temp-buffer
		    (insert-file-contents file)
		    (org-split-string (buffer-string))))
	      (delete-file file)))))
  ;; Preserve order with mixed languages.
  (should
   (equal '("1" "2" "3" "4")
	  (let ((file (make-temp-file "org-tangle-")))
	    (unwind-protect
		(progn
		  (org-test-with-temp-text-in-file
		      (format "#+property: header-args :tangle %S
#+begin_src foo
1
#+end_src

#+begin_src bar
2
#+end_src

#+begin_src foo
3
#+end_src

#+begin_src bar
4
#+end_src"
			      file)
		    (org-babel-tangle))
		  (with-temp-buffer
		    (insert-file-contents file)
		    (org-split-string (buffer-string))))
	      (delete-file file))))))

(ert-deftest ob-tangle/commented-src-blocks ()
  "Test omission of commented src blocks."
  (should
   (equal '("A")
	  (let ((file (make-temp-file "org-tangle-")))
	    (unwind-protect
		(progn
		  (org-test-with-temp-text-in-file
		      (format "#+property: header-args :tangle %S
* A

  #+begin_src emacs-lisp
  A
  #+end_src

* COMMENT B

  #+begin_src emacs-lisp
  B
  #+end_src

* C

  # #+begin_src emacs-lisp
  # C
  # #+end_src

* D

  #+begin_comment
  #+begin_src emacs-lisp
  D
  #+end_src
  #+end_comment"
			      file)
		    (org-babel-tangle))
		  (with-temp-buffer
		    (insert-file-contents file)
		    (org-split-string (buffer-string))))
	      (delete-file file)))))
  (should
   (equal '("A")
	  (let ((file (make-temp-file "org-tangle-")))
	    (unwind-protect
		(progn
		  (org-test-with-temp-text-in-file
		      (format "#+property: header-args :tangle %S
* A

  #+begin_src elisp :noweb yes
  A
  <<B>>
  <<C>>
  <<D>>
  #+end_src

* COMMENT B

  #+begin_src elisp :noweb-ref B
  B
  #+end_src

* C

  # #+begin_src elisp :noweb-ref C
  # C
  # #+end_src

* D

  #+begin_comment
  #+begin_src elisp :noweb-ref D
  D
  #+end_src
  #+end_comment"
			      file)
		    (let (org-babel-noweb-error-all-langs
			  org-babel-noweb-error-langs)
		      (org-babel-tangle)))
		  (with-temp-buffer
		    (insert-file-contents file)
		    (org-split-string (buffer-string))))
	      (delete-file file))))))

(ert-deftest ob-tangle/archived-src-blocks ()
  "Test tangling archived src blocks."
  (should
   (equal '("A")
	  (let ((file (make-temp-file "org-tangle-")))
	    (unwind-protect
		(progn
		  (org-test-with-temp-text-in-file
		   (format "#+property: header-args :tangle %S
* A

  #+begin_src emacs-lisp
  A
  #+end_src

* B             :ARCHIVE:

  #+begin_src emacs-lisp
  B
  #+end_src"
			   file)
		   (org-babel-tangle))
		  (with-temp-buffer
		    (insert-file-contents file)
		    (org-split-string (buffer-string))))
	      (delete-file file)))))
  (should
    (equal '("A" "B")
	   (let ((file (make-temp-file "org-tangle-"))
                 (org-tangle-with-archived-trees t))
	     (unwind-protect
		 (progn
		   (org-test-with-temp-text-in-file
		    (format "#+property: header-args :tangle %S
* A

  #+begin_src emacs-lisp
  A
  #+end_src

* B             :ARCHIVE:

  #+begin_src emacs-lisp
  B
  #+end_src"
			    file)
		    (org-babel-tangle))
		   (with-temp-buffer
		     (insert-file-contents file)
		     (org-split-string (buffer-string))))
	       (delete-file file))))))

(ert-deftest ob-tangle/multiple-noweb-in-line ()
  "Test handling of multiple noweb references in a single line."
  (should
   (equal '("1" "2" "1")
	  (let ((file (make-temp-file "org-tangle-")))
	    (unwind-protect
		(progn
		  (org-test-with-temp-text-in-file
		      (format "
#+name: block1
#+begin_src elisp
1
#+end_src

#+name: block2
#+begin_src elisp
2
#+end_src

#+name: block3
#+begin_src elisp :noweb yes :tangle %s
<<block1>> <<block2>> <<block1>>
#+end_src"
			      file)
		    (let ((org-babel-noweb-error-all-langs nil)
			  (org-babel-noweb-error-langs nil))
		      (org-babel-tangle)))
		  (with-temp-buffer
		    (insert-file-contents file)
		    (org-split-string (buffer-string))))
	      (delete-file file))))))

(ert-deftest ob-tangle/strip-tangle ()
  "Test if strip-tangle works correctly when tangling noweb code blocks."
  (should
   (equal '("1")
          (let ((file (make-temp-file "org-tangle-")))
            (unwind-protect
                (progn
                  (org-test-with-temp-text-in-file
                   (format "
#+name: block1
#+begin_src elisp
2
#+end_src

#+begin_src elisp :noweb strip-tangle :tangle %s
1<<block1>>
#+end_src
" file)
                   (let ((org-babel-noweb-error-all-langs nil)
                         (org-babel-noweb-error-langs nil))
                     (org-babel-tangle)))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (org-split-string (buffer-string))))
              (delete-file file))))))

(ert-deftest ob-tangle/tangle-to-self ()
  "Do not allow tangling into self."
  (org-test-with-temp-text-in-file
      "
#+begin_src elisp :tangle <point>
2
#+end_src
"
    (insert buffer-file-name)
    (should-error (org-babel-tangle))))

(ert-deftest ob-tangle/detangle-false-positive ()
  "Test handling of false positive link during detangle."
  (let (buffer)
    (unwind-protect
	(org-test-in-example-file (expand-file-name "babel.el" org-test-example-dir)
	  (org-babel-detangle)
	  (org-test-at-id "73115FB0-6565-442B-BB95-50195A499EF4"
	    (setq buffer (current-buffer))
	    (org-babel-next-src-block)
	    (should (equal (string-trim (org-element-property
					 :value (org-element-at-point)))
			   ";; detangle changes"))))
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun ob-tangle/tangle-targets ()
  "Return tangle targets for testing."
  '("relative.el" "/tmp/absolute.el"))

(defvar ob-tangle/tangle-targets
  '("relative.el" "/tmp/absolute.el")
  "Tangle targets variable for testing.")

(ert-deftest ob-tangle/collect-blocks ()
  "Test block collection into groups for tangling."
  (org-test-with-temp-text-in-file "" ; filled below, it depends on temp file name
    (let* ((org-file (buffer-file-name))
           (test-dir (file-name-directory org-file))
           (el-file-abs (concat (file-name-sans-extension org-file) ".el"))
           (el-file-rel (file-name-nondirectory el-file-abs)))
      (insert
       (format-spec "* H1 with :tangle in properties
:PROPERTIES:
:header-args: :tangle relative.el
:END:

#+begin_src emacs-lisp
\"H1: inherited :tangle relative.el in properties\"
#+end_src

#+begin_src emacs-lisp :tangle yes
\"H1: :tangle yes\"
#+end_src

#+begin_src emacs-lisp :tangle no
\"H1: should be ignored\"
#+end_src

#+begin_src emacs-lisp :tangle %a
\"H1: absolute org-file.lang-ext :tangle %a\"
#+end_src

#+begin_src emacs-lisp :tangle relative.el
\"H1: :tangle relative.el\"
#+end_src

#+begin_src emacs-lisp :tangle ./relative.el
\"H1: :tangle ./relative.el\"
#+end_src

#+begin_src emacs-lisp :tangle /tmp/absolute.el
\"H1: :tangle /tmp/absolute.el\"
#+end_src

#+begin_src emacs-lisp :tangle ~/../../tmp/absolute.el
\"H1: :tangle ~/../../tmp/absolute.el\"
#+end_src

#+begin_src
\"H1: no language and inherited :tangle relative.el in properties\"
#+end_src

#+begin_src emacs-lisp :tangle '(\"relative.el\" \"/tmp/absolute.el\")
\"H1: :tangle relative.el and /tmp/absolute.el\"
#+end_src

#+begin_src emacs-lisp :tangle 'ob-tangle/tangle-targets
\"H1: :tangle relative.el and /tmp/absolute.el\"
#+end_src

#+begin_src emacs-lisp :tangle (ob-tangle/tangle-targets)
\"H1: :tangle relative.el and /tmp/absolute.el\"
#+end_src

* H2 without :tangle in properties

#+begin_src emacs-lisp
\"H2: without :tangle\"
#+end_src

#+begin_src emacs-lisp :tangle yes
\"H2: :tangle yes\"
#+end_src

#+begin_src emacs-lisp :tangle no
\"H2: should be ignored\"
#+end_src

#+begin_src emacs-lisp :tangle %r
\"H2: relative org-file.lang-ext :tangle %r\"
#+end_src

#+begin_src emacs-lisp :tangle relative.el
\"H2: :tangle relative.el\"
#+end_src

#+begin_src emacs-lisp :tangle ./relative.el
\"H2: :tangle ./relative.el\"
#+end_src

#+begin_src emacs-lisp :tangle /tmp/absolute.el
\"H2: :tangle /tmp/absolute.el\"
#+end_src

#+begin_src emacs-lisp :tangle ~/../../tmp/absolute.el
\"H2: :tangle ~/../../tmp/absolute.el\"
#+end_src

#+begin_src
\"H2: without language and thus without :tangle\"
#+end_src

* H3 with :tangle-directory

#+begin_src emacs-lisp :tangle-directory /tmp/a :tangle '(\"foo.el\" \"bar.el\") :mkdirp yes
\"H3: :tangle /tmp/foo.el and /tmp/bar.el\"
#+end_src

#+begin_src emacs-lisp :tangle-directory '(\"/tmp/a\" \"/tmp/b\") :tangle '(\"foo.el\" \"bar.el\") :mkdirp yes
\"H3: :tangle /tmp/a/foo.el, /tmp/a/bar.el, /tmp/b/foo.el and /tmp/b/bar.el\"
#+end_src

"
                    `((?a . ,el-file-abs)
                      (?r . ,el-file-rel))))
      ;; We check the collected blocks to tangle by counting equal
      ;; file names in the output of
      ;; `org-babel-tangle-collect-blocks'.
      (letrec ((sort-fn (lambda (lst) (seq-sort-by #'car #'string-lessp lst)))
               (normalize-expected-targets-alist
                (lambda (blocks-per-target-alist)
                  "Convert to absolute file names and sort expected targets."
                  (funcall sort-fn
                           (map-apply (lambda (file nblocks)
                                        (cons (expand-file-name file test-dir) nblocks))
                                      blocks-per-target-alist))))
               (count-blocks-in-target-files
                (lambda (collected-blocks)
                  "Get sorted alist of target file names with number of blocks in each."
                  (funcall sort-fn (map-apply (lambda (file blocks)
                                                ;; Blocks are grouped by file name.
                                                (cons file (length blocks)))
                                              ;; From `org-babel-tangle-collect-blocks'.
                                              collected-blocks)))))
        (should (equal (funcall normalize-expected-targets-alist
                                `(("/tmp/absolute.el" . 7)
                                  ("/tmp/a/foo.el" . 2)
                                  ("/tmp/a/bar.el" . 2)
                                  ("/tmp/b/foo.el" . 1)
                                  ("/tmp/b/bar.el" . 1)
                                  ("relative.el" . 8)
                                  ;; file name differs between tests
                                  (,el-file-abs . 4)
                                  ))
                       (funcall count-blocks-in-target-files
                                (org-babel-tangle-collect-blocks))))

        ;; Pass in TANGLE-FILES argument as is used in C-u C-u
        ;; `org-babel-tangle'
        (should (equal (funcall normalize-expected-targets-alist
                                '(("relative.el" . 8)
                                  ))
                       (funcall count-blocks-in-target-files
                                (org-babel-tangle-collect-blocks
                                 nil
                                 `(,(expand-file-name "relative.el" test-dir))))))

        (should (equal (funcall normalize-expected-targets-alist
                                '(("/tmp/absolute.el" . 7)
                                  ))
                       (funcall count-blocks-in-target-files
                                (org-babel-tangle-collect-blocks
                                 nil
                                 '("/tmp/absolute.el")))))

        (should (equal (funcall normalize-expected-targets-alist
                                '(("/tmp/a/foo.el" . 2)
                                  ("/tmp/a/bar.el" . 2)
                                  ))
                       (funcall count-blocks-in-target-files
                                (org-babel-tangle-collect-blocks
                                 nil
                                 '("/tmp/a/foo.el"
                                   "/tmp/a/bar.el")))))

        (should (equal (funcall normalize-expected-targets-alist
                                '(("/tmp/a/foo.el" . 2)
                                  ("/tmp/a/bar.el" . 2)
                                  ("/tmp/b/foo.el" . 1)
                                  ("/tmp/b/bar.el" . 1)
                                  ))
                       (funcall count-blocks-in-target-files
                                (org-babel-tangle-collect-blocks
                                 nil
                                 '("/tmp/a/foo.el"
                                   "/tmp/a/bar.el"
                                   "/tmp/b/foo.el"
                                   "/tmp/b/bar.el")))))

        ;; Simulate TARGET-FILE to test as `org-babel-tangle' and
        ;; `org-babel-load-file' would call
        ;; `org-babel-tangle-collect-blocks'.
        (let ((org-babel-default-header-args
               (org-babel-merge-params
                org-babel-default-header-args
                (list (cons :tangle el-file-abs)))))
          (should (equal
                   (funcall normalize-expected-targets-alist
                            `(("/tmp/absolute.el" . 7)
                              ("/tmp/a/foo.el" . 2)
                              ("/tmp/a/bar.el" . 2)
                              ("/tmp/b/foo.el" . 1)
                              ("/tmp/b/bar.el" . 1)
                              ("relative.el" . 8)
                              ;; Default :tangle header now also
                              ;; points to the file name derived from the name of
                              ;; the Org file, so 5 blocks should go there.
                              (,el-file-abs . 5)))
                   (funcall count-blocks-in-target-files
                            (org-babel-tangle-collect-blocks)))))))))

(ert-deftest ob-tangle/tangle-prefix-arg ()
  "Test `org-babel-tangle' with prefix arguments."
  (let* ((tangle-path (make-temp-file "org-tangle-"))
         (tangle-file (file-name-nondirectory tangle-path))
         (ignore-path (make-temp-file "org-tangle-"))
         (ignore-file (file-name-nondirectory ignore-path))
         (buffer-content
          (format "
#+begin_src c :tangle %s
1
#+end_src

#+begin_src c :tangle %s
2
#+end_src

#+begin_src c :tangle %s
3
#+end_src

#+begin_src c :tangle %s
4
#+end_src
"
                  tangle-file
                  ignore-file
                  (concat "./" tangle-file)
                  tangle-path))
         (tangle-with
          (lambda (arg block files)
            (delete-file tangle-path)
            (delete-file ignore-path)
            (org-test-with-temp-text-in-file buffer-content
              (when block (org-babel-next-src-block block))
              (org-babel-tangle arg))
            (mapconcat
             (lambda (file)
               (if (file-exists-p file)
                   (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-substring-no-properties
                      (point-min) (point-max)))
                 ""))
             (ensure-list files)
             ""))))
    (unwind-protect
        (progn
          ;; No prefix: tangle every block.
          (ert-info ("No prefix, point at `point-min'")
            (should (equal "1\n\n3\n\n4\n2\n"
                           (funcall tangle-with nil nil `(,tangle-path ,ignore-path)))))
          ;; C-u: tangle only the block at point.
          (ert-info ("C-u, point on block 2")
            (should (equal "2\n" (funcall tangle-with '(4) 2 ignore-path)))
            (should-not (file-exists-p tangle-path)))
          (ert-info ("C-u, point on block 3")
            (should (equal "3\n" (funcall tangle-with '(4) 3 tangle-path)))
            (should-not (file-exists-p ignore-path)))
          ;; C-u C-u: tangle every block whose target is the same file
          ;; as the block at point.
          (dolist (block '(1 3 4))
            (ert-info ((format "C-u C-u, point on block %d" block))
              (should (equal "1\n\n3\n\n4\n"
                             (funcall tangle-with '(16) block tangle-path)))
              (should-not (file-exists-p ignore-path))))
          (ert-info ("C-u C-u, point on block 2")
            (should (equal "2\n" (funcall tangle-with '(16) 2 ignore-path)))
            (should-not (file-exists-p tangle-path)))
          ;; Prefix arguments need point in a block.
          (ert-info ("C-u, point outside any block")
            (should-error (funcall tangle-with '(4) nil tangle-path)
                          :type 'user-error))
          (ert-info ("C-u C-u, point outside any block")
            (should-error (funcall tangle-with '(16) nil tangle-path)
                          :type 'user-error)))
      (delete-file tangle-path)
      (delete-file ignore-path))))

(ert-deftest ob-tangle/bibtex ()
  "Tangle BibTeX into a `.bib' file."
  (let ((bib "@Misc{example,
  author = {Richard Stallman and {contributors}},
  title = {{GNU} {Emacs}},
  publisher = {Free Software Foundation},
  url = {https://www.emacs.org/},
}"))
    (org-test-with-temp-text-in-file
        (format "#+begin_src bibtex :tangle yes
%s
#+end_src" bib)
      (org-babel-tangle)
      (let ((bib-file
             (if (fboundp 'file-name-with-extension)
                 (file-name-with-extension buffer-file-name "bib")
               ;; Emacs <28
               (concat (file-name-sans-extension buffer-file-name) "." "bib"))))
        (should (file-exists-p bib-file))
        (should (string= (string-trim (org-file-contents bib-file))
                         bib))))))

;; See https://list.orgmode.org/87msfxd81c.fsf@localhost/T/#t
(ert-deftest ob-tangle/tangle-from-capture-buffer ()
  "Test tangling of source blocks from within a capture buffer.
This is to ensure that we properly resolve the buffer name."
  (org-test-with-temp-text-in-file
   "* Header\n\nCapture after this point:\n<point>"
   (let ((tangle-filename (format "%s.el" (buffer-file-name))))
      (unwind-protect
          (progn
            (let ((org-capture-templates '(("t" "Test" entry (here) "* Test Header\n\n"))))
              (org-capture nil "t")
              (goto-char (point-max))
              (insert
               (format "
#+begin_src elisp :tangle \"%s\" :comments org
  (message \"FOO\")
#+end_src" tangle-filename))
              (search-backward "message")
              ;; Confirm that we tangled to the right file
              (should (equal (org-babel-tangle) (list tangle-filename)))))
        ;; Clean up the tangled file with the filename from org-test-with-temp-text-in-file
        (delete-file tangle-filename)))))

(ert-deftest ob-tangle/noweb-tangle-recursive-expansion ()
  "Test that :noweb tangle recursively expands nested noweb references."
  (let ((file (make-temp-file "org-tangle-")))
    (unwind-protect
        (progn
          (org-test-with-temp-text-in-file
           (format "
#+begin_src c :tangle %s :noweb tangle
// some code
<<noweb-ref1>>
<<noweb-ref2>>
#+end_src

#+begin_src c :noweb-ref noweb-ref1
// code from source block A
#+end_src

#+begin_src c :noweb-ref noweb-ref2 :noweb tangle
// code from source block B
<<noweb-ref3>>
#+end_src

#+begin_src c :noweb-ref noweb-ref3
// code from source block C
#+end_src
" file)
           (let ((org-babel-noweb-error-all-langs nil)
                 (org-babel-noweb-error-langs nil))
             (org-babel-tangle)))
          (let ((tangled-content (with-temp-buffer
                                   (insert-file-contents file)
                                   (buffer-string))))
            ;; The tangled output should contain the content from block C
            ;; (not the unexpanded <<noweb-ref3>> reference)
            (should (string-match-p "// code from source block C" tangled-content))
            ;; The tangled output should NOT contain the unexpanded reference
            (should-not (string-match-p "<<noweb-ref3>>" tangled-content))))
      (delete-file file))))

(ert-deftest ob-tangle/noweb-tangle-vs-export-contexts ()
  "Test that noweb expansion respects different contexts during tangle vs export."
  (let ((tangle-file (make-temp-file "org-tangle-")))
    (unwind-protect
        (progn
          (org-test-with-temp-text-in-file
           (format "
#+begin_src c :tangle %s :noweb yes
// tangled code
<<tangle-only>>
<<no-export>>
#+end_src

#+begin_src c :noweb-ref tangle-only :noweb tangle
// visible during tangle
#+end_src

#+begin_src c :noweb-ref no-export :noweb no-export
// visible during eval but not export
#+end_src
" tangle-file)
           ;; Test tangling
           (let ((org-babel-noweb-error-all-langs nil)
                 (org-babel-noweb-error-langs nil))
             (org-babel-tangle)))

          ;; Check tangled content
          (let ((tangled-content (with-temp-buffer
                                   (insert-file-contents tangle-file)
                                   (buffer-string))))
            ;; Should have tangle-only content
            (should (string-match-p "// visible during tangle" tangled-content))
            ;; Should have no-export content since :noweb no-export allows tangle context
            (should (string-match-p "// visible during eval but not export" tangled-content))))
      (delete-file tangle-file))))

(provide 'test-ob-tangle)

;;; test-ob-tangle.el ends here
