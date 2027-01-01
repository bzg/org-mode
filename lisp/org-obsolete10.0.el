;;; org-obsolete10.0.el --- Obsolete Org mode functions and variables -*- lexical-binding: t; -*-

;; Copyright (C) 2004-2024 Free Software Foundation, Inc.

;; Author: Carsten Dominik <carsten.dominik@gmail.com>
;; Keywords: outlines, hypermedia, calendar, wp
;; URL: https://orgmode.org
;;
;; This file is part of GNU Emacs.
;;
;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:

;; This file contains obsolete Org mode code that will be removed in
;; future releases.

;;; Code:

(require 'org-macs)

(declare-function outline-next-heading "outline" ())
(declare-function outline-previous-heading "outline" ())

;;;; Groups

;; It was used only for two non-obsolete variables.
(defgroup org-keywords nil
  "Keywords in Org mode."
  :tag "Org Keywords"
  :group 'org)

;;;; Obsolete aliases

(define-obsolete-function-alias 'org-file-has-changed-p
  'file-has-changed-p "10.0")
(define-obsolete-function-alias 'org-string-equal-ignore-case
  'string-equal-ignore-case "10.0")
(define-obsolete-function-alias 'org-file-name-concat
  'file-name-concat "10.0")
(define-obsolete-function-alias 'org-directory-empty-p
  'directory-empty-p "10.0")
(define-obsolete-function-alias 'org-string-clean-whitespace
  'string-clean-whitespace "10.0")
(define-obsolete-function-alias 'org-format-prompt
  'format-prompt "10.0")
(define-obsolete-function-alias 'org-xor
  'xor "10.0")
(define-obsolete-function-alias 'org-string-distance
  'string-distance "10.0")
(define-obsolete-function-alias 'org-buffer-hash
  'buffer-hash "10.0")
(define-obsolete-function-alias 'org-list-of-strings-p
  'list-of-strings-p "10.0")
(define-obsolete-function-alias 'org-assoc-delete-all
  'assoc-delete-all "10.0")
(define-obsolete-function-alias 'org--flatten-tree
  'flatten-tree "10.0")
(define-obsolete-function-alias 'org-completion-table-with-metadata
  'completion-table-with-metadata "10.0")
(define-obsolete-function-alias 'org-babel-local-file-name
  'file-local-name "10.0")

(define-obsolete-variable-alias 'org-checkbox-hierarchical-statistics
  'org-checkbox-children-only-statistics "Org 10.0")
(define-obsolete-variable-alias 'org-hierarchical-todo-statistics
  'org-todo-children-only-statistics "Org 10.0")

(define-obsolete-variable-alias
  'org-format-latex-options 'org-latex-preview-appearance-options
  "10.0"
  "Options for creating images from LaTeX fragments.
This is a property list with the following properties:
:foreground  the foreground color for images embedded in Emacs, e.g. \"Black\".
             `default' means use the foreground of the default face.
             `auto' means use the foreground from the text face.
:background  the background color, or \"Transparent\".
             `default' means use the background of the default face.
             `auto' means use the background from the text face.
:scale       a scaling factor for the size of the images, to get more pixels

Support for the following keys is obsolete, use
`org-html-latex-image-options' instead:

:html-foreground, :html-background, :html-scale
the same numbers for HTML export.

Support for the following key is obsolete, use
`org-highlight-latex-matchers' instead:
:matchers    a list indicating which matchers should be used to
             find LaTeX fragments.  Valid members of this list are:
             \"begin\" find environments
             \"$1\"    find single characters surrounded by $.$
             \"$\"     find math expressions surrounded by $...$
             \"$$\"    find math expressions surrounded by $$....$$
             \"\\(\"    find math expressions surrounded by \\(...\\)
             \"\\=\\[\"    find math expressions surrounded by \\=\\[...\\]")

(make-obsolete-variable
 'org-format-latex-signal-error "no longer used" "10.0")

(define-obsolete-variable-alias
  'org-format-latex-header 'org-latex-preview-preamble "10.0")
(define-obsolete-variable-alias
  'org-preview-latex-default-process 'org-latex-preview-process-default "10.0")

(define-obsolete-function-alias
  'org-clear-latex-preview 'org-latex-preview-clear-overlays "10.0")

(make-obsolete
 'org-place-formula-image "no longer used" "10.0")
;;;###autoload (autoload 'org-latex-preview--format-color "org-latex-preview")
(define-obsolete-function-alias
  'org-latex-color-format 'org-latex-preview--format-color "10.0")
;;;###autoload (autoload 'org-latex-preview--attr-color "org-latex-preview")
(define-obsolete-function-alias
  'org-latex-color 'org-latex-preview--attr-color "10.0")
;; MathML related functions from org-latex-preview.el
(define-obsolete-variable-alias
  'org-latex-to-mathml-jar-file 'org-mathml-converter-jar-file "10.0")
(define-obsolete-variable-alias
  'org-latex-to-mathml-convert-command 'org-mathml-convert-command "10.0")
(define-obsolete-function-alias
  'org-format-latex-mathml-available-p 'org-mathml-converter-available-p "10.0")
(define-obsolete-function-alias
  'org-create-math-formula 'org-mathml-convert-latex "10.0")
(define-obsolete-function-alias
  'org-latex-mathml-directory 'org-mathml-export-directory "10.0")

;;;; Obsolete variables

(defcustom org-format-latex-header "\\documentclass{article}
\\usepackage[usenames]{color}
\[DEFAULT-PACKAGES]
\[PACKAGES]
\\pagestyle{empty}             % do not remove
% The settings below are copied from fullpage.sty
\\setlength{\\textwidth}{\\paperwidth}
\\addtolength{\\textwidth}{-3cm}
\\setlength{\\oddsidemargin}{1.5cm}
\\addtolength{\\oddsidemargin}{-2.54cm}
\\setlength{\\evensidemargin}{\\oddsidemargin}
\\setlength{\\textheight}{\\paperheight}
\\addtolength{\\textheight}{-\\headheight}
\\addtolength{\\textheight}{-\\headsep}
\\addtolength{\\textheight}{-\\footskip}
\\addtolength{\\textheight}{-3cm}
\\setlength{\\topmargin}{1.5cm}
\\addtolength{\\topmargin}{-2.54cm}"
  "The document header used for processing LaTeX fragments.
It is imperative that this header make sure that no page number
appears on the page.  The package defined in the variables
`org-latex-default-packages-alist' and `org-latex-packages-alist'
will either replace the placeholder \"[PACKAGES]\" in this
header, or they will be appended."
  :group 'org-latex
  :type 'string)

(make-obsolete-variable
 'org-format-latex-header
 "To set the preamble for generating LaTeX preview images, use
`org-latex-preview-preamble' instead.

To generate images from LaTeX fragments programmatically use
`org-latex-preview-create-images' instead of `org-format-latex' or
`org-create-formula-image'."
 "10.0")

(defcustom org-preview-latex-process-alist
  '((dvipng
     :programs ("latex" "dvipng")
     :description "dvi > png"
     :message "you need to install the programs: latex and dvipng."
     :image-input-type "dvi"
     :image-output-type "png"
     :image-size-adjust (1.0 . 1.0)
     :latex-compiler ("latex -interaction nonstopmode -output-directory %o %f")
     :image-converter ("dvipng -D %D -T tight -o %O %f")
     :transparent-image-converter
     ("dvipng -D %D -T tight -bg Transparent -o %O %f"))
    (dvisvgm
     :programs ("latex" "dvisvgm")
     :description "dvi > svg"
     :message "you need to install the programs: latex and dvisvgm."
     :image-input-type "dvi"
     :image-output-type "svg"
     :image-size-adjust (1.7 . 1.5)
     :latex-compiler ("latex -interaction nonstopmode -output-directory %o %f")
     :image-converter ("dvisvgm %f --no-fonts --exact-bbox --scale=%S --output=%O"))
    (xelatex
     :programs ("xelatex" "dvisvgm")
     :description "xdv > svg"
     :message "you need to install the programs: xelatex and dvisvgm."
     :image-input-type "xdv"
     :image-output-type "svg"
     :image-size-adjust (1.7 . 1.5)
     :latex-compiler ("xelatex -no-pdf -interaction nonstopmode -output-directory %o %f")
     :image-converter ("dvisvgm %f --no-fonts --exact-bbox --scale=%S --output=%O"))
    (imagemagick
     :programs ("latex" "convert")
     :description "pdf > png"
     :message "you need to install the programs: latex and imagemagick."
     :image-input-type "pdf"
     :image-output-type "png"
     :image-size-adjust (1.0 . 1.0)
     :latex-compiler ("pdflatex -interaction nonstopmode -output-directory %o %f")
     :image-converter
     ("convert -density %D -trim -antialias %f -quality 100 %O")))
  "Definitions of external processes for LaTeX previewing.
Org mode can use some external commands to generate TeX snippet's images for
previewing or inserting into HTML files, e.g., \"dvipng\".  This variable tells
`org-create-formula-image' how to call them.

The value is an alist with the pattern (NAME . PROPERTIES).  NAME is a symbol.
PROPERTIES accepts the following attributes:

  :programs           list of strings, required programs.
  :description        string, describe the process.
  :message            string, message it when required programs cannot be found.
  :image-input-type   string, input file type of image converter (e.g., \"dvi\").
  :image-output-type  string, output file type of image converter (e.g., \"png\").
  :image-size-adjust  cons of numbers, the car element is used to adjust LaTeX
                      image size showed in buffer and the cdr element is for
                      HTML file.  This option is only useful for process
                      developers, users should use variable
                      `org-format-latex-options' instead.
  :post-clean         list of strings, files matched are to be cleaned up once
                      the image is generated.  When nil, the files with \".dvi\",
                      \".xdv\", \".pdf\", \".tex\", \".aux\", \".log\", \".svg\",
                      \".png\", \".jpg\", \".jpeg\" or \".out\" extension will
                      be cleaned up.
  :latex-header       list of strings, the LaTeX header of the snippet file.
                      When nil, the fallback value is used instead, which is
                      controlled by `org-format-latex-header',
                      `org-latex-default-packages-alist' and
                      `org-latex-packages-alist', which see.
  :latex-compiler list of LaTeX commands, as strings or a function.
                      Each of them is given to the shell.
                      Place-holders \"%t\", \"%b\" and \"%o\" are
                      replaced with values defined below.
                      When a function, that function should accept the
                      file name as its single argument.
  :image-converter list of image converter commands strings or a
                      function.  Each of them is given to the shell
                      and supports any of the following place-holders
                      defined below.
                      When a function, that function should accept the
                      file name as its single argument.

If set, :transparent-image-converter is used instead of :image-converter to
convert an image when the background color is nil or \"Transparent\".

Place-holders used by `:image-converter' and `:latex-compiler':

  %f    input file name
  %b    base name of input file
  %o    base directory of input file
  %O    absolute output file name

Place-holders only used by `:image-converter':

  %D    dpi, which is used to adjust image size by some processing commands.
  %S    the image size scale ratio, which is used to adjust image size by some
        processing commands."
  :group 'org-latex
  :package-version '(Org . "9.8")
  :type '(alist :tag "LaTeX to image backends"
		:value-type (plist)))

(make-obsolete-variable
 'org-preview-latex-process-alist 'org-latex-preview-process-alist
 "10.0")

;; FIXME: Unused; obsoleted; to be removed.
(defcustom org-preview-latex-image-directory "ltximg/"
  "Path to store latex preview images.
A relative path here creates many directories relative to the
processed Org files paths.  An absolute path puts all preview
images at the same place."
  :group 'org-latex
  :version "26.1"
  :package-version '(Org . "9.0")
  :type 'string)

(make-obsolete-variable
 'org-preview-latex-image-directory
 "Use `org-latex-preview-cache' instead."
 "10.0")

(defvar org-agenda-skip-regexp nil
  "Regular expression used in skipping subtrees for the agenda.
This is basically a temporary global variable that can be set and then
used by user-defined selections using `org-agenda-skip-function'.")
(make-obsolete-variable 'org-agenda-skip-regexp "Has no effect" "10.0")

(defconst org-plain-time-extension-regexp
  (concat
   "\\(\\<[012]?[0-9]"
   "\\(\\(:\\([0-5][0-9]\\([AaPp][Mm]\\)?\\)\\)\\|\\([AaPp][Mm]\\)\\)\\>\\)"
   "\\+\\([0-9]+\\)\\(:\\([0-5][0-9]\\)\\)?")
  "Regular expression to match a time range like 13:30+2:10 = 13:30-15:40.
Examples:  11:45 or 8am-13:15 or 2:45-2:45pm.  After a match, the following
groups carry important information:
0  the full match
7  hours of duration
9  minutes of duration")
(make-obsolete-variable 'org-plain-time-extension-regexp "no longer used" "10.0")

(defconst org-clock-drawer-start-re "^[ \t]*:CLOCK:[ \t]*$"
  "Regular expression matching the first line of a clock drawer.")
(make-obsolete-variable 'org-clock-drawer-start-re "no longer used" "10.0")

(defconst org-clock-drawer-end-re "^[ \t]*:END:[ \t]*$"
  "Regular expression matching the last line of a clock drawer.")
(make-obsolete-variable 'org-clock-drawer-end-re "no longer used" "10.0")

(defconst org-clock-drawer-re
  (concat "\\(" org-clock-drawer-start-re "\\)[^z-a]*?\\("
	  org-clock-drawer-end-re "\\)\n?")
  "Matches an entire clock drawer.")
(make-obsolete-variable 'org-clock-drawer-re "no longer used" "10.0")

(defvar-local org-link-abbrev-alist-local nil
  "Buffer-local version of `org-link-abbrev-alist', which see.
The value of this is taken from the LINK keywords.")
(make-obsolete-variable
 'org-link-abbrev-alist-local
 "Use (org-element-property :link-abbrevs (org-element-org-data)) instead."
 "10.0")

(defvar org-clock-mode-line-entry nil
  "Information for the mode line about the running clock.")
(make-obsolete 'org-clock-mode-line-entry "no longer used" "10.0")

;;;; Obsolete functions and macros

(defun org-between-regexps-p (start-re end-re &optional lim-up lim-down)
  "Non-nil when point is between matches of START-RE and END-RE.

Also return a non-nil value when point is on one of the matches.

Optional arguments LIM-UP and LIM-DOWN bound the search; they are
buffer positions.  Default values are the positions of headlines
surrounding the point.

The functions returns a cons cell whose car (resp. cdr) is the
position before START-RE (resp. after END-RE)."
  (declare (obsolete "no longer used" "10.0"))
  (save-match-data
    (let ((pos (point))
	  (limit-up (or lim-up (save-excursion (outline-previous-heading))))
	  (limit-down (or lim-down (save-excursion (outline-next-heading))))
	  beg end)
      (save-excursion
	;; Point is on a block when on START-RE or if START-RE can be
	;; found before it...
	(and (or (org-in-regexp start-re)
		 (re-search-backward start-re limit-up t))
	     (setq beg (match-beginning 0))
	     ;; ... and END-RE after it...
	     (goto-char (match-end 0))
	     (re-search-forward end-re limit-down t)
	     (> (setq end (match-end 0)) pos)
	     ;; ... without another START-RE in-between.
	     (goto-char (match-beginning 0))
	     (not (re-search-backward start-re (1+ beg) t))
	     ;; Return value.
	     (cons beg end))))))

;; FIXME: Unused; obsoleted; to be removed.
(defun org-format-latex-as-mathml (latex-frag latex-frag-type
                                              prefix &optional dir)
  (let* ((absprefix (expand-file-name prefix dir))
         (print-length nil) (print-level nil)
         (formula-id (concat
                      "formula-"
                      (sha1
                       (prin1-to-string
                        (list latex-frag
                              org-latex-to-mathml-convert-command)))))
         (formula-cache (format "%s-%s.mathml" absprefix formula-id))
         (formula-cache-dir (file-name-directory formula-cache)))
    (unless (file-directory-p formula-cache-dir)
      (make-directory formula-cache-dir t))
    (unless (file-exists-p formula-cache)
      (org-mathml-convert-latex latex-frag formula-cache))
    (if (file-exists-p formula-cache)
        ;; Successful conversion.  Return the link to MathML file.
        (org-add-props
            (format  "[[file:%s]]" (file-relative-name formula-cache dir))
            (list 'org-latex-src (replace-regexp-in-string "\"" "" latex-frag)
                  'org-latex-src-embed-type (if latex-frag-type
                                                'paragraph 'character)))
      ;; Failed conversion.  Return the LaTeX fragment verbatim
      latex-frag)))
(make-obsolete 'org-format-latex-as-mathml "to be removed" "10.0")

;; FIXME: Unused; obsoleted; to be removed.
(defun org-dvipng-color (attr)
  "Return a RGB color specification for dvipng."
  (with-suppressed-warnings ((obsolete org-dvipng-color-format))
    (org-dvipng-color-format (face-attribute 'default attr nil))))

;; FIXME: Unused; obsoleted; to be removed.
(defun org-normalize-color (value)
  "Return string to be used as color value for an RGB component."
  (format "%g" (/ value 65535.0)))
(make-obsolete 'org-normalize-color "to be removed" "9.7")

;; FIXME: Unused; obsoleted; to be removed.
(defun org-dvipng-color-format (color-name)
  "Convert COLOR-NAME to a RGB color value for dvipng."
  (with-suppressed-warnings ((obsolete org-normalize-color))
    (apply #'format "rgb %s %s %s"
           (mapcar #'org-normalize-color
                   (color-values color-name)))))
(make-obsolete
 'org-dvipng-color "to be removed" "10.0")
(make-obsolete
 'org-dvipng-color-format "to be removed" "10.0")

;; FIXME: Unused; obsoleted; to be removed.
(defvar org-latex-default-packages-alist)
(defvar org-latex-packages-alist)
(defvar org-html-latex-image-options)
(declare-function org-format-latex-as-html "ox-html")
(declare-function org-mathml-converter-available-p "ox-mathml")

(declare-function org-element-property "org-element-ast")
(declare-function org-element-type "org-element-ast")
(declare-function org-element-context "org-element")
(defun org-format-latex
    (prefix &optional beg end dir overlays msg forbuffer processing-type)
  "Replace LaTeX fragments with links to an image.

The function takes care of creating the replacement image.

Only consider fragments between BEG and END when those are
provided.

When optional argument OVERLAYS is non-nil, display the image on
top of the fragment instead of replacing it.

PROCESSING-TYPE is the conversion method to use, as a symbol.

Some of the options can be changed using the variable
`org-format-latex-options', which see."
  (when (and overlays (fboundp 'clear-image-cache)) (clear-image-cache))
  (unless (eq processing-type 'verbatim)
    (let* ((math-regexp "\\$\\|\\\\[([]\\|^[ \t]*\\\\begin{[A-Za-z0-9*]+}")
	   (cnt 0)
	   checkdir-flag)
      (goto-char (or beg (point-min)))
      ;; Optimize overlay creation: (info "(elisp) Managing Overlays").
      (when (and overlays (memq processing-type '(dvipng imagemagick)))
	(overlay-recenter (or end (point-max))))
      (while (re-search-forward math-regexp end t)
	(unless (and overlays
		     (eq (get-char-property (point) 'org-overlay-type)
			 'org-latex-overlay))
	  (let* ((context (org-element-context))
		 (type (org-element-type context)))
	    (when (memq type '(latex-environment latex-fragment))
	      (let ((block-type (eq type 'latex-environment))
		    (value (org-element-property :value context))
		    (beg (org-element-property :begin context))
		    (end (save-excursion
			   (goto-char (org-element-property :end context))
			   (skip-chars-backward " \r\t\n")
			   (point))))
		(cond
		 ((eq processing-type 'mathjax)
		  ;; Prepare for MathJax processing.
		  (if (not (string-match "\\`\\$\\$?" value))
		      (goto-char end)
		    (delete-region beg end)
		    (if (string= (match-string 0 value) "$$")
			(insert "\\[" (substring value 2 -2) "\\]")
		      (insert "\\(" (substring value 1 -1) "\\)"))))
		 ((eq processing-type 'html)
		  (goto-char beg)
		  (delete-region beg end)
		  (insert (org-format-latex-as-html value)))
		 ((assq processing-type org-preview-latex-process-alist)
		  ;; Process to an image.
		  (cl-incf cnt)
		  (goto-char beg)
		  (let* ((processing-info
			  (cdr (assq processing-type org-preview-latex-process-alist)))
			 (face (face-at-point))
			 ;; Get the colors from the face at point.
			 (fg
			  (let ((color (plist-get org-format-latex-options
						  :foreground)))
                            (if forbuffer
                                (cond
                                 ((eq color 'auto)
                                  (face-attribute face :foreground nil 'default))
                                 ((eq color 'default)
                                  (face-attribute 'default :foreground nil))
                                 (t color))
                              color)))
			 (bg
			  (let ((color (plist-get org-format-latex-options
						  :background)))
                            (if forbuffer
                                (cond
                                 ((eq color 'auto)
                                  (face-attribute face :background nil 'default))
                                 ((eq color 'default)
                                  (face-attribute 'default :background nil))
                                 (t color))
                              color)))
			 (hash (sha1 (prin1-to-string
				      (list org-format-latex-header
					    org-latex-default-packages-alist
					    org-latex-packages-alist
					    org-format-latex-options
					    forbuffer value fg bg))))
			 (imagetype (or (plist-get processing-info :image-output-type) "png"))
			 (absprefix (expand-file-name prefix dir))
			 (linkfile (format "%s_%s.%s" prefix hash imagetype))
			 (movefile (format "%s_%s.%s" absprefix hash imagetype))
			 (sep (and block-type "\n\n"))
			 (link (concat sep "[[file:" linkfile "]]" sep))
			 (html-options
                          (and (not forbuffer)
                               (require 'ox-html)
                               `(,@(and-let* ((foreground
                                               (plist-get org-html-latex-image-options
                                                          :foreground)))
                                     (list :html-foreground foreground))
                                 ,@(and-let* ((background
                                               (plist-get org-html-latex-image-options
                                                          :background)))
                                     (list :html-background background))
                                 ,@(and-let* ((scale (plist-get org-html-latex-image-options
                                                                :scale)))
                                     (list :html-scale scale)))))
                         (options
			  (org-combine-plists
			   html-options
                           org-format-latex-options
			   `(:foreground ,fg :background ,bg))))
		    (when msg (message msg cnt))
		    (unless checkdir-flag ; Ensure the directory exists.
		      (setq checkdir-flag t)
		      (let ((todir (file-name-directory absprefix)))
			(unless (file-directory-p todir)
			  (make-directory todir t))))
		    (unless (file-exists-p movefile)
                      (with-suppressed-warnings ((obsolete org-create-formula-image))
		        (org-create-formula-image
		         value movefile options forbuffer processing-type)))
                    (with-no-warnings
                      (org-place-formula-image link block-type beg end value overlays movefile imagetype))))
		 ((eq processing-type 'mathml)
		  (require 'ox-mathml)
                  ;; Process to MathML.
		  (unless (org-mathml-converter-available-p)
		    (user-error "LaTeX to MathML converter not configured"))
		  (cl-incf cnt)
		  (when msg (message msg cnt))
		  (goto-char beg)
		  (delete-region beg end)
		  (insert (with-no-warnings
                            (org-format-latex-as-mathml
			     value block-type prefix dir))))
		 (t
		  (error "Unknown conversion process %s for LaTeX fragments"
			 processing-type)))))))))))

;; FIXME: Unused; obsoleted; to be removed.
(defun org-place-formula-image (link block-type beg end value overlays movefile imagetype)
  "Place an overlay from BEG to END showing MOVEFILE.
The overlay will be above BEG if OVERLAYS is non-nil."
  (if overlays
      (progn
        (dolist (o (overlays-in beg end))
          (when (eq (overlay-get o 'org-overlay-type)
                    'org-latex-overlay)
            (delete-overlay o)))
        (let ((ov (make-overlay beg end))
              (imagetype (or (intern imagetype) 'png)))
          (overlay-put ov 'org-overlay-type 'org-latex-overlay)
          (overlay-put ov 'evaporate t)
          (overlay-put ov
                       'modification-hooks
                       (list (lambda (o _flag _beg _end &optional _l)
                               (delete-overlay o))))
          (overlay-put ov
                       'display
                       (list 'image :type imagetype :file movefile :ascent 'center)))
        (goto-char end))
    (delete-region beg end)
    (insert
     (org-add-props link
         (list 'org-latex-src
               (replace-regexp-in-string "\"" "" value)
               'org-latex-src-embed-type
               (if block-type 'paragraph 'character))))))



;;;###autoload (autoload 'org-latex-preview-compiler-command-map "org-latex-preview")

(defvar org-latex-preview-compiler-command-map)
(defvar org-latex-precompile)
(defvar org-latex-compiler)
(declare-function org-latex-preview--get-display-dpi "org-latex-preview")
(declare-function org-latex-preview--attr-color "org-latex-preview")
(declare-function org-latex-preview--format-color "org-latex-preview")
(declare-function org-mathml-convert-latex "ox-mathml")
(declare-function org-latex-make-preamble "ox-latex")
(declare-function org-export-get-environment "ox")
(declare-function org-export-get-backend "ox")
(declare-function org-export-with-buffer-copy "ox")

;; FIXME: Unused; obsoleted; to be removed.
(defun org-create-formula-image
    (string tofile options buffer &optional processing-type)
  "Create an image from LaTeX source using external processes.

The LaTeX STRING is saved to a temporary LaTeX file, then
converted to an image file by process PROCESSING-TYPE defined in
`org-preview-latex-process-alist'.  A nil value defaults to
`org-preview-latex-default-process'.

The generated image file is eventually moved to TOFILE.

The OPTIONS argument controls the size, foreground color and
background color of the generated image.

When BUFFER non-nil, this function is used for LaTeX previewing.
Otherwise, it is used to deal with LaTeX snippets showed in
a HTML file."
  (require 'org-latex-preview)
  (require 'ox-latex)
  (let* ((processing-type (or processing-type
			      org-preview-latex-default-process))
	 (processing-info
	  (cdr (assq processing-type org-preview-latex-process-alist)))
	 (programs (plist-get processing-info :programs))
	 (error-message (or (plist-get processing-info :message) ""))
	 (image-input-type (plist-get processing-info :image-input-type))
	 (image-output-type (plist-get processing-info :image-output-type))
	 (post-clean (or (plist-get processing-info :post-clean)
			 '(".dvi" ".xdv" ".pdf" ".tex" ".aux" ".log"
			   ".svg" ".png" ".jpg" ".jpeg" ".out")))
	 (latex-header
	  (let ((org-latex-precompile nil))
            (or (plist-get processing-info :latex-header)
	        (org-latex-make-preamble
	         (org-export-get-environment (org-export-get-backend 'latex))
	         org-format-latex-header
	         'snippet))))
	 (latex-compiler (plist-get processing-info :latex-compiler))
         (org-tex-compiler (cdr (assoc org-latex-compiler
                                       org-latex-preview-compiler-command-map)))
	 (tmpdir temporary-file-directory)
	 (texfilebase (make-temp-name
		       (expand-file-name "orgtex" tmpdir)))
	 (texfile (concat texfilebase ".tex"))
	 (image-size-adjust (or (plist-get processing-info :image-size-adjust)
				'(1.0 . 1.0)))
	 (scale (* (if buffer (car image-size-adjust) (cdr image-size-adjust))
		   (or (plist-get options (if buffer :scale :html-scale)) 1.0)))
	 (dpi (* scale (if (and buffer (display-graphic-p))
                           (org-latex-preview--get-display-dpi)
                         140.0)))
	 (fg (or (plist-get options (if buffer :foreground :html-foreground))
		 "Black"))
	 (bg (or (plist-get options (if buffer :background :html-background))
		 "Transparent"))
	 (image-converter
          (mapcar (lambda (s) (replace-regexp-in-string "%B.*?\\." "%B." s))
                  (ensure-list
                   (or (and (string= bg "Transparent")
                            (plist-get processing-info :transparent-image-converter))
                       (plist-get processing-info :image-converter)))))
         (log-buf (get-buffer-create "*Org Preview LaTeX Output*"))
	 (resize-mini-windows nil)) ;Fix Emacs flicker when creating image.
    (dolist (program programs)
      (org-check-external-command program error-message))
    (if (memq fg '(default auto))
	(setq fg (org-latex-preview--attr-color :foreground))
      (setq fg (org-latex-preview--format-color fg)))
    (setq bg (cond
	      ((memq bg '(default auto)) (org-latex-preview--attr-color :background))
	      ((string= bg "Transparent") nil)
	      (t (org-latex-preview--format-color bg))))
    ;; Remove TeX \par at end of snippet to avoid trailing space.
    (if (string-suffix-p string "\n")
        (aset string (1- (length string)) ?%)
      (setq string (concat string "%")))
    (with-temp-file texfile
      (insert latex-header)
      (insert "\n\\begin{document}\n"
	      "\\definecolor{fg}{rgb}{" fg "}%\n"
	      (if bg
		  (concat "\\definecolor{bg}{rgb}{" bg "}%\n"
			  "\n\\pagecolor{bg}%\n")
		"")
	      "\n{\\color{fg}\n"
	      string
	      "\n}\n"
	      "\n\\end{document}\n"))
    (let* ((err-msg (format "Please adjust `%s' part of \
`org-preview-latex-process-alist'."
			    processing-type))
           (spec `((?D . ,(shell-quote-argument (format "%s" dpi)))
	           (?S . ,(shell-quote-argument (format "%s" (/ dpi 140.0))))
                   (?B . ,(shell-quote-argument texfilebase))
                   (?l . ,org-tex-compiler)
                   (?L . ,(car (split-string org-tex-compiler)))))
	   (image-input-file
	    (org-compile-file
	     texfile latex-compiler image-input-type err-msg log-buf spec))
	   (image-output-file
	    (org-compile-file
	     image-input-file image-converter image-output-type err-msg log-buf spec)))
      (copy-file image-output-file tofile 'replace)
      (dolist (e post-clean)
	(when (file-exists-p (concat texfilebase e))
	  (delete-file (concat texfilebase e))))
      image-output-file)))

;; FIXME: Unused; obsoleted; to be removed.
(defun org-html-format-latex (latex-frag processing-type info)
  "Format a LaTeX fragment LATEX-FRAG into HTML.
PROCESSING-TYPE designates the tool used for conversion.  It can
be `mathjax', `verbatim', `html', nil, t or symbols in
`org-preview-latex-process-alist', e.g., `dvipng', `dvisvgm' or
`imagemagick'.  See `org-html-with-latex' for more information.
INFO is a plist containing export properties."
  (let ((cache-relpath "") (cache-dir ""))
    (unless (or (eq processing-type 'mathjax)
                (eq processing-type 'html))
      (let ((bfn (or (buffer-file-name)
		     (make-temp-name
		      (expand-file-name "latex" temporary-file-directory))))
	    (latex-header
	     (let ((header (plist-get info :latex-header)))
	       (and header
		    (concat (mapconcat
			     (lambda (line) (concat "#+LATEX_HEADER: " line))
			     (org-split-string header "\n")
			     "\n")
			    "\n")))))
	(setq cache-relpath
	      (concat (file-name-as-directory org-preview-latex-image-directory)
		      (file-name-sans-extension
		       (file-name-nondirectory bfn)))
	      cache-dir (file-name-directory
                         (or (plist-get info :output-file) bfn)))
	;; Re-create LaTeX environment from original buffer in
	;; temporary buffer so that dvipng/imagemagick can properly
	;; turn the fragment into an image.
	(setq latex-frag (concat latex-header latex-frag))))
    (org-export-with-buffer-copy
     :to-buffer (get-buffer-create " *Org HTML Export LaTeX*")
     :drop-visibility t :drop-narrowing t :drop-contents t
     (erase-buffer)
     (insert latex-frag)
     (with-suppressed-warnings ((obsolete org-format-latex))
       (org-format-latex cache-relpath nil nil cache-dir nil
		         "Creating LaTeX Image..." nil processing-type))
     (buffer-string))))

(make-obsolete 'org-format-latex "to be removed" "10.0")
(make-obsolete 'org-create-formula-image "to be removed" "10.0")
(make-obsolete 'org-html-format-latex "to be removed" "10.0")

(defvar reftex-docstruct-symbol)
(defvar org--rds)

(defun org-reftex-citation ()
  "Use `reftex-citation' to insert a citation into the buffer.
This looks for a line like

#+BIBLIOGRAPHY: foo plain option:-d

and derives from it that foo.bib is the bibliography file relevant
for this document.  It then installs the necessary environment for RefTeX
to work in this buffer and calls `reftex-citation'  to insert a citation
into the buffer.

Export of such citations to both LaTeX and HTML is handled by the contributed
package ox-bibtex by Taru Karttunen."
  (interactive nil org-mode)
  (let ((reftex-docstruct-symbol 'org--rds)
	org--rds bib)
    (org-with-wide-buffer
     (let ((case-fold-search t)
	   (re "^[ \t]*#\\+BIBLIOGRAPHY:[ \t]+\\([^ \t\n]+\\)"))
       (if (not (save-excursion
		(or (re-search-forward re nil t)
		    (re-search-backward re nil t))))
	   (user-error "No bibliography defined in file")
	 (setq bib (concat (match-string 1) ".bib")
	       org--rds (list (list 'bib bib))))))
    (call-interactively #'reftex-citation)))
(make-obsolete 'org-reftex-citation "predates native citation support" "10.0")

(defun org-remove-keyword-keys (list)
  "Remove a pair of parenthesis at the end of each string in LIST."
  (mapcar (lambda (x)
	    (if (string-match "(.*)$" x)
		(substring x 0 (match-beginning 0))
	      x))
	  list))
(make-obsolete 'org-remove-keyword-keys "no longer used" "10.0")

(declare-function org-property-inherit-p "org-property" (property))
(declare-function org--property-global-or-keyword-value "org-property" (property literal-nil))
(declare-function org-entry-get "org-property" (epom property &optional inherit literal-nil))
(declare-function org-at-property-p "org-element")
(declare-function org-re-property "org-element")
(defun org-refresh-properties (dprop tprop)
  "Refresh buffer text properties.
DPROP is the drawer property and TPROP is either the
corresponding text property to set, or an alist with each element
being a text property (as a symbol) and a function to apply to
the value of the drawer property."
  (let* ((case-fold-search t)
	 (inhibit-read-only t)
	 (inherit? (org-property-inherit-p dprop))
	 (property-re (org-re-property (concat (regexp-quote dprop) "\\+?") t))
	 (global-or-keyword (and inherit?
				 (org--property-global-or-keyword-value dprop nil))))
    (with-silent-modifications
      (org-with-point-at 1
	;; Set global and keyword based values to the whole buffer.
	(when global-or-keyword
	  (put-text-property (point-min) (point-max) tprop global-or-keyword))
	;; Set values based on property-drawers throughout the document.
	(while (re-search-forward property-re nil t)
	  (when (org-at-property-p)
            (with-suppressed-warnings ((obsolete org-refresh-property))
	      (org-refresh-property tprop (org-entry-get (point) dprop) inherit?)))
	  (outline-next-heading))))))
(make-obsolete 'org-refresh-properties "no longer used" "10.0")

(declare-function org-end-of-subtree "org-move")
(declare-function org-before-first-heading-p "org-move")
(declare-function org-back-to-heading-or-point-min "org-move")
(defun org-refresh-property (tprop p &optional inherit)
  "Refresh the buffer text property TPROP from the drawer property P.

The refresh happens only for the current entry, or the whole
sub-tree if optional argument INHERIT is non-nil.

If point is before first headline, the function applies to the
part before the first headline.  In that particular case, when
optional argument INHERIT is non-nil, it refreshes properties for
the whole buffer."
  (save-excursion
    (org-back-to-heading-or-point-min t)
    (let ((start (point))
	  (end (save-excursion
		 (cond ((and inherit (org-before-first-heading-p))
			(point-max))
		       (inherit
			(org-end-of-subtree t t))
		       ((outline-next-heading))
		       ((point-max))))))
      (with-silent-modifications
	(if (symbolp tprop)
	    ;; TPROP is a text property symbol.
	    (put-text-property start end tprop p)
	  ;; TPROP is an alist with (property . function) elements.
	  (pcase-dolist (`(,prop . ,f) tprop)
	    (put-text-property start end prop (funcall f p))))))))
(make-obsolete 'org-refresh-property "no longer used" "10.0")

(defvar org-odd-levels-only)
(defun org-tr-level (n)
  "Make N odd if required."
  (if org-odd-levels-only (1+ (/ n 2)) n))
(make-obsolete 'org-tr-level "no longer used" "10.0")

(defvar org-ignore-region nil
  "Non-nil means temporarily disable the active region.")
(make-obsolete-variable 'org-ignore-region "bind `transient-mark-mode' to nil instead" "10.0")

(defun org-region-active-p ()
  "Non-nil when the region active.
Unlike to `use-region-p', this function also checks
`org-ignore-region'."
  (and (not org-ignore-region) (use-region-p)))
(make-obsolete 'org-region-active-p "use `use-region-p' + ``transient-mark-mode'' instead" "10.0")

(defun org-cursor-to-region-beginning ()
  (when (and (use-region-p)
             (> (point) (region-beginning)))
    (exchange-point-and-mark)))
(make-obsolete 'org-cursor-to-region-beginning "no longer used" "10.0")

(defun org-in-invisibility-spec-p (arg)
  "Is ARG a member of `buffer-invisibility-spec'?"
  (when (consp buffer-invisibility-spec)
    (member arg buffer-invisibility-spec)))
(make-obsolete 'org-in-invisibility-spec-p "no longer used" "10.0")

(defun org-export-get-parent-headline (blob)
  "Return BLOB parent headline or nil.
BLOB is the element or object being considered."
  (org-element-lineage blob 'headline))
(make-obsolete 'org-export-get-parent-headline "no longer used" "10.0")

(defun org-export-get-parent-table (object)
  "Return OBJECT parent table or nil.
OBJECT is either a `table-cell' or `table-element' type object."
  (org-element-lineage object 'table))
(make-obsolete 'org-export-get-parent-table "no longer used" "10.0")

(declare-function org-check-and-save-marker "org-track-markers"
                  (marker beg end))
(defun org-agenda-save-markers-for-cut-and-paste (beg end)
  "Save relative positions of markers in region.
This check for agenda markers in all agenda buffers currently active."
  (require 'org-track-markers)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (eq major-mode 'org-agenda-mode)
        (require 'org-agenda-common)
        (defvar org-agenda-markers)
	(mapc (lambda (m) (org-check-and-save-marker m beg end))
	      org-agenda-markers)))))
(make-obsolete 'org-agenda-save-markers-for-cut-and-paste "no longer user" "10.0")

(defun org-clock-save-markers-for-cut-and-paste (beg end)
  "Save relative positions of markers in region BEG..END.
Save `org-clock-marker', `org-clock-hd-marker',
`org-clock-default-task', `org-clock-interrupted-task', and the
markers in `org-clock-history'."
  (require 'org-track-markers)
  (require 'org-clock-core)
  (defvar org-clock-marker)
  (defvar org-clock-hd-marker)
  (defvar org-clock-default-task)
  (defvar org-clock-interrupted-task)
  (defvar org-clock-history)
  (org-check-and-save-marker org-clock-marker beg end)
  (org-check-and-save-marker org-clock-hd-marker beg end)
  (org-check-and-save-marker org-clock-default-task beg end)
  (org-check-and-save-marker org-clock-interrupted-task beg end)
  (dolist (m org-clock-history)
    (org-check-and-save-marker m beg end)))
(make-obsolete 'org-clock-save-markers-for-cut-and-paste "no longer used" "10.0")

(defun org-remove-empty-overlays-at (pos)
  "Remove outline overlays that do not contain non-white stuff."
  (dolist (o (overlays-at pos))
    (and (eq 'outline (overlay-get o 'invisible))
	 (not (string-match-p
             "\\S-" (buffer-substring (overlay-start o)
				     (overlay-end o))))
	 (delete-overlay o))))
(make-obsolete 'org-remove-empty-overlays-at "no longer used" "10.0")

;;;; Obsolete advices

;; Folding in outline-mode is not compatible with org-mode folding
;; anymore. Working around to avoid breakage of external packages
;; assuming the compatibility.
(define-advice outline-flag-region (:around (oldfun from to flag &rest extra) fix-for-org-fold)
  "Run `org-fold-region' when in `org-mode'."
  (if (derived-mode-p 'org-mode)
      (progn
        (require 'org-fold-core)
        (declare-function org-fold-core-region "org-fold-core" (from to flag &optional spec-or-alias))
        (org-fold-core-region (max from (point-min)) (min to (point-max)) flag 'headline))
    ;; Apply EXTRA to avoid breakages if advised function definition
    ;; changes.
    (apply oldfun from to flag extra)))

(define-advice outline-next-visible-heading (:around (oldfun arg &rest extra) fix-for-org-fold)
  "Run `org-next-visible-heading' when in `org-mode'."
  (if (derived-mode-p 'org-mode)
      (progn
        (require 'org-move)
        (declare-function org-next-visible-heading "org-move" (arg))
        (org-next-visible-heading arg))
    ;; Apply EXTRA to avoid breakages if advised function definition
    ;; changes.
    (apply oldfun arg extra)))

(define-advice outline-back-to-heading (:around (oldfun &optional invisible-ok &rest extra) fix-for-org-fold)
  "Run `org-back-to-heading' when in `org-mode'."
  (if (derived-mode-p 'org-mode)
      (progn
        (forward-line 0)
        (require 'org-element-context)
        (declare-function org-at-heading-p "org-element-context" (&optional invisible-not-ok))
        (or (org-at-heading-p (not invisible-ok))
            (let (found)
	      (save-excursion
	        (while (not found)
	          (or (re-search-backward (concat "^\\(?:" outline-regexp "\\)")
				          nil t)
                      (signal 'outline-before-first-heading nil))
	          (setq found (and (or invisible-ok (not (org-invisible-p)))
			           (point)))))
	      (goto-char found)
	      found)))
    ;; Apply EXTRA to avoid breakages if advised function definition
    ;; changes.
    (apply oldfun invisible-ok extra)))

(define-advice outline-on-heading-p (:around (oldfun &optional invisible-ok &rest extra) fix-for-org-fold)
  "Run `org-at-heading-p' when in `org-mode'."
  (if (derived-mode-p 'org-mode)
      (org-at-heading-p (not invisible-ok))
    ;; Apply EXTRA to avoid breakages if advised function definition
    ;; changes.
    (apply oldfun invisible-ok extra)))

(define-advice outline-hide-sublevels (:around (oldfun levels &rest extra) fix-for-org-fold)
  "Run `org-fold-hide-sublevels' when in `org-mode'."
  (if (derived-mode-p 'org-mode)
      (progn
        (require 'org-fold)
        (declare-function org-fold-hide-sublevels "org-fold" (levels))
        (org-fold-hide-sublevels levels))
    ;; Apply EXTRA to avoid breakages if advised function definition
    ;; changes.
    (apply oldfun levels extra)))

(define-advice outline-toggle-children (:around (oldfun &rest extra) fix-for-org-fold)
  "Run `org-fold-hide-sublevels' when in `org-mode'."
  (if (derived-mode-p 'org-mode)
      (save-excursion
        (require 'org-fold)
        (declare-function org-fold-show-entry "org-fold" (&optional hide-drawers))
        (declare-function org-fold-show-children "org-fold" (&optional level))
        (declare-function org-fold-hide-subtree "org-fold" ())
        (require 'org-move)
        (declare-function org-back-to-heading "org-move" (&optional invisible-ok))
        (org-back-to-heading)
        (if (not (org-invisible-p (line-end-position)))
            (org-fold-hide-subtree)
          (org-fold-show-children)
          (org-fold-show-entry 'hide-drawers)))
    ;; Apply EXTRA to avoid breakages if advised function definition
    ;; changes.
    (apply oldfun extra)))

(provide 'org-obsolete10.0)

;;; org-obsolete10.0.el ends here
