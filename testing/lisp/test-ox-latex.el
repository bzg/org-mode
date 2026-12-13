;;; test-ox-latex.el --- tests for ox-latex.el       -*- lexical-binding: t; -*-

;; Copyright (C) 2022  Ihor Radchenko

;; Author: Ihor Radchenko <yantar92@posteo.net>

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

;; Tests checking validity of Org LaTeX export output.

;;; Code:

(require 'org-test "../testing/org-test")
(require 'test-duplicates-detector "../testing/lisp/test-duplicates-detector")

(require 'ox-latex nil t)
(unless (featurep 'ox-latex)
  (signal 'missing-test-dependency '("org-export-latex")))



(ert-deftest test-ox-latex/protect-square-brackets ()
  "Test [foo] being interpreted as plain text even after LaTeX commands."
  (org-test-with-exported-text
      'latex
      "* This is test
lorem @@latex:\\pagebreak@@ [ipsum]

#+begin_figure
[lorem] figure
#+end_figure

| [foo] | 2 |
| [bar] | 3 |

- [bax]
- [aur]
"
    (goto-char (point-min))
    (should (search-forward "lorem \\pagebreak {[}ipsum]"))
    (should (search-forward "{[}lorem] figure"))
    (should (search-forward "{[}foo]"))
    (should (search-forward "\\item {[}bax]"))))

(ert-deftest test-ox-latex/verse ()
  "Test verse blocks."
  (org-test-with-exported-text
      'latex
      "#+begin_verse
lorem ipsum dolor
lorem ipsum dolor

lorem ipsum dolor
lorem ipsum dolor

lorem ipsum dolor
lorem ipsum dolor
#+end_verse
"
    (goto-char (point-min))
    (should
     (search-forward
      "\\begin{verse}
lorem ipsum dolor\\\\
lorem ipsum dolor

lorem ipsum dolor\\\\
lorem ipsum dolor

lorem ipsum dolor\\\\
lorem ipsum dolor\\\\
\\end{verse}")))
  ;; Footnotes inside verse blocks

  (org-test-with-exported-text
      'latex
      "#+begin_verse
lorem
ipsum[fn::Foo

bar]
dolor
#+end_verse

[fn:1] Lorem ipsum dolor sit amet, consectetuer adipiscing elit.
Donec hendrerit tempor.

Lorem ipsum dolor sit amet, consectetuer adipiscing elit. Donec
hendrerit tempor tellus.
"
    (goto-char (point-min))
    (should
     (search-forward
      "\\begin{verse}
lorem\\\\
ipsum\\footnote{Foo

bar}\\\\
dolor\\\\
\\end{verse}"))))

(ert-deftest test-ox-latex/longtable ()
  "Test table export with longtable environment."
  (org-test-with-exported-text
      'latex
      "#+attr_latex: :environment longtable
| First        | Second |
| Column       | Column |
|--------------+--------|
| a            |      1 |
| b            |      2 |
| \\pagebreak c |      3 |
| d            |      4 |
"
    (goto-char (point-min))
    (should
     (search-forward
      "\\begin{longtable}{lr}
First & Second\\\\
Column & Column\\\\
\\hline
\\endfirsthead"))
    (goto-char (point-min))
    (should
     (search-forward
      "First & Second\\\\
Column & Column \\\\

\\hline
\\endhead"))
    (goto-char (point-min))
    (should
     (search-forward
      "\\hline\\multicolumn{2}{r}{Continued on next page} \\\\
\\endfoot"))))

(ert-deftest test-ox-latex/table-el-table ()
  "Test table export with table.el table and :rmlines."
  (org-test-with-exported-text
      'latex
      "#+attr_latex: :rmlines yes
+--------------------------+-----------+
|   ... better than ...    | ... times |
+--------------+-----------+-----------+
| PostgreSQL   | MySQL     |     2     |
+--------------+-----------+-----------+
| PostgreSQL   | MongoDB   |     2     |
+--------------+-----------+-----------+
| MongoDB      | MySQL     |     2     |
+--------------+-----------+-----------+
"
    (goto-char (point-min))
    (should
     (search-forward
      "\\begin{tabular}{|l|l|l|}
\\multicolumn{2}{|l|}{... better than ...} & ... times \\\\
\\hline
PostgreSQL & MySQL & 2 \\\\
PostgreSQL & MongoDB & 2 \\\\
MongoDB & MySQL & 2 \\\\
\\end{tabular}"
      ))))
(ert-deftest test-ox-latex/table-no-caption ()
  "Test that only captions add a double backslash."
  (org-test-with-exported-text
      'latex
      "#+LATEX_HEADER: \\usepackage{tabu}

This is a test.

#+ATTR_LATEX: :environment longtabu  :align |l|l|
#+NAME: 1
#+CAPTION: This is table 1
| 100 | test |

#+ATTR_LATEX: :environment longtabu  :align |l|l|
#+NAME: 1
| 100 | test |
"
    (goto-char (point-min))
    (should (search-forward-regexp "^\\\\begin{longtabu}"))
    (should (search-forward-regexp "^\\\\caption{"))
    (should (search-forward-regexp "^\\\\\\\\"))
    (should (search-forward-regexp "^100 & test"))
    (org-test-ignore-duplicate
     (should (search-forward-regexp "^\\\\begin{longtabu}")))
    (save-excursion
      (should-not (search-forward-regexp "^\\\\caption{" nil t)))
    (save-excursion
      (should-not (search-forward-regexp "^\\\\\\\\" nil t)))
    (org-test-ignore-duplicate
     (should (search-forward-regexp "^100 & test")))))



(ert-deftest test-ox-latex/inline-image ()
  "Test inline images."
  (org-test-with-exported-text
      'latex
      "#+caption: Schematic
[[https://orgmode.org/worg/images/orgmode/org-mode-unicorn.svg][file:/wallpaper.png]]"
    (goto-char (point-min))
    (should
     (search-forward
      "\\href{https://orgmode.org/worg/images/orgmode/org-mode-unicorn.svg}{\\includegraphics[width=.9\\linewidth]{/wallpaper.png}}"))))

(ert-deftest test-ox-latex/num-t ()
  "Test toc treatment for fixed num:t."
  (org-test-with-exported-text
   'latex
   "#+TITLE: num: fix
#+OPTIONS: toc:t H:3 num:t

* Section

** Subsection 1
:PROPERTIES:
:UNNUMBERED: t
:END:
is suppressed
** Subsection 2
:PROPERTIES:
:UNNUMBERED: toc
:END:

** Subsection 3
:PROPERTIES:
:UNNUMBERED: toc
:ALT_TITLE: Alternative
:END:

* Section 2[fn::Test]
:PROPERTIES:
:ALT_TITLE: SECTION 2
:END:
"
   (goto-char (point-min))
   (should
    (search-forward "\\begin{document}

\\maketitle
\\tableofcontents

\\section{Section}
\\label{"))
   (should (search-forward "}

\\subsection*{Subsection 1}
\\label{"))
   (should (search-forward "}
is suppressed
\\subsection*{Subsection 2}
\\label{"))
  (should (search-forward "}
\\addcontentsline{toc}{subsection}{Subsection 2}
\\subsection*{Subsection 3}
\\label{"))
  (should (search-forward "}
\\addcontentsline{toc}{subsection}{Alternative}
\\section[SECTION 2]{Section 2\\footnote{Test}}
\\label{"))
  (should (search-forward "}
\\end{document}"))))

(ert-deftest test-ox-latex/new-toc-as-org ()
  "Test toc treatment with `org-latex-toc-include-unnumbered' set to t."
  (let ((org-latex-toc-include-unnumbered t))
    (org-test-with-exported-text 'latex
        "#+TITLE: num: fix
#+OPTIONS: toc:t H:3 num:nil

* Section

** Subsection 1

** Subsection 2
:PROPERTIES:
:UNNUMBERED: notoc
:END:
is suppressed

** Subsection 3
:PROPERTIES:
:ALT_TITLE: Alternative
:END:

* Section 2[fn::Test]
:PROPERTIES:
:ALT_TITLE: SECTION 2
:END:

* Section 3[fn::Test]
"
      (goto-char (point-min))
      (should (search-forward "\\begin{document}

\\maketitle
\\tableofcontents

\\section*{Section}
\\label{"))
      (should (search-forward "}
\\addcontentsline{toc}{section}{Section}

\\subsection*{Subsection 1}
\\label{"))
      (should (search-forward "}
\\addcontentsline{toc}{subsection}{Subsection 1}

\\subsection*{Subsection 2}
\\label{"))
      (should (search-forward "}
is suppressed
\\subsection*{Subsection 3}
\\label{"))
      (should (search-forward "}
\\addcontentsline{toc}{subsection}{Alternative}
\\section*{Section 2\\footnote{Test}}
\\label{"))
      (should (search-forward "}
\\addcontentsline{toc}{section}{SECTION 2}"))
      (should (search-forward "}
\\addcontentsline{toc}{section}{Section 3}")))))

(ert-deftest test-ox-latex/use-sans ()
  "Test `org-latex-use-sans' set to t."
  (let ((org-latex-use-sans t))
    (org-test-with-exported-text 'latex
        "#+TITLE: Test sans fonts
* Test

Fake test document
"
      (goto-char (point-min))
      (should (search-forward "\\renewcommand*\\familydefault{\\sfdefault}" nil t))
      (should (search-forward "\\begin{document}" nil t)))))

(ert-deftest test-ox-latex/use-sans-option ()
  "Test latex-use-sans in OPTIONS set to t."
  (org-test-with-exported-text 'latex
"#+TITLE: Test sans fonts
#+OPTIONS: latex-use-sans:t

* Test

Fake test document
"
      (goto-char (point-min))
      (should (search-forward "\\renewcommand*\\familydefault{\\sfdefault}" nil t))
      (should (search-forward "\\begin{document}" nil t))))

(ert-deftest test-ox-latex/use-sans-default ()
  "Test `org-latex-use-sans' default setting."
  (org-test-with-exported-text 'latex
                               "#+TITLE: Test no sans fonts
* Test

Fake test document
"
      (goto-char (point-min))
      (should-not (search-forward "\\renewcommand*\\familydefault{\\sfdefault}" nil t))
      (goto-char (point-min))
      (should (search-forward "\\begin{document}" nil t))))

(ert-deftest test-ox-latex/use-sans-override ()
  "Test `org-latex-use-sans' overriding variable."
  (let ((org-latex-use-sans t))
    (org-test-with-exported-text 'latex
                                 "#+TITLE: Test no sans fonts
#+OPTIONS: latex-use-sans:nil

* Test

Fake test document
"
      (goto-char (point-min))
      (should-not (search-forward "\\renewcommand*\\familydefault{\\sfdefault}" nil t))
      (goto-char (point-min))
      (should (search-forward "\\begin{document}" nil t)))))

(ert-deftest test-ox-latex/latex-class-pre ()
  "Test #+LATEX_CLASS_PRE."
  (org-test-with-exported-text 'latex
                               "#+LATEX_CLASS_PRE: \\PassOptionsToPackage{dvipsnames}{xcolor}
#+TITLE: Test prepending LaTeX before the preamble

* Test

Fake test document
"
      (goto-char (point-min))
      (should (search-forward "\\PassOptionsToPackage{dvipsnames}{xcolor}" nil t))
      ;; And after this
      (should (search-forward "\\documentclass" nil t))
      ;; And after this
      (should (search-forward "\\begin{document}" nil t))))

(ert-deftest test-ox-latex/latex-class-options1 ()
  "Test #+LATEX_CLASS_OPTIONS with square brackets."
  (org-test-with-exported-text 'latex
                               "#+LATEX_CLASS: article
#+LATEX_CLASS_OPTIONS: [a4paper,12pt]
#+TITLE: Confirm legagy class options

* Test

Fake test document
"
      (goto-char (point-min))
      (should (search-forward "\\documentclass[a4paper,12pt]{article}" nil t))))

(ert-deftest test-ox-latex/latex-class-options2 ()
  "Test #+LATEX_CLASS_OPTIONS without square brackets."
  (org-test-with-exported-text 'latex
                               "#+LATEX_CLASS: article
#+LATEX_CLASS_OPTIONS: a4paper,12pt
#+TITLE: Confirm class options without square brackets

* Test

Fake test document
"
      (goto-char (point-min))
      (should (search-forward "\\documentclass[a4paper,12pt]{article}" nil t))))

(ert-deftest test-ox-latex/latex-class-options3 ()
  "Don't overwrite class options in class template"
  (let ((org-latex-classes '(("my-letter" "\\documentclass[a4paper,12pt]{letter}"))))
      (org-test-with-exported-text
       'latex
       "#+LATEX_CLASS: my-letter

Fake test letter
"
      (goto-char (point-min))
      (should (search-forward "\\documentclass[a4paper,12pt]{letter}" nil t)))))


(ert-deftest test-ox-latex/latex-default-example-with-options ()
  "Test #+ATTR_LATEX: :options with custom environment."
  (let ((org-latex-default-example-environment "Verbatim"))
    (org-test-with-exported-text
     'latex
     "#+TITLE: Test adding options to EXAMPLE

* Test

#+ATTR_LATEX: :options [frame=double]
#+BEGIN_EXAMPLE
How do you do?
#+END_EXAMPLE
"
      (goto-char (point-min))
      (should (search-forward "\\begin{document}\n" nil t))
      (should (search-forward "\\begin{Verbatim}[frame=double]\n" nil t)))))
 (ert-deftest test-ox-latex/math-in-alt-title ()
  "Test math wrapping in ALT_TITLE properties."
  (org-test-with-exported-text
      'latex
      "* \\phi wraps
:PROPERTIES:
:ALT_TITLE: \\psi wraps too
:END:"
    (goto-char (point-min))
    (should (search-forward
             "\\section[\\(\\psi\\) wraps too]{\\(\\phi\\) wraps}"))))

(ert-deftest test-ox-latex/numeric-priority-headline ()
  "Test numeric priorities in headlines."
  (org-test-with-exported-text
   'latex
   "#+OPTIONS: pri:t
* [#3] Test
"
   (goto-char (point-min))
   (should (search-forward "\\framebox{\\#3}")))
  (org-test-with-exported-text
   'latex
   "#+OPTIONS: pri:t
* [#42] Test
"
   (goto-char (point-min))
   (should (search-forward "\\framebox{\\#42}")))
  ;; Test inline task (level >= org-inlinetask-min-level, default 15)
  (org-test-with-exported-text
   'latex
   "#+OPTIONS: pri:t inline:t
***************** [#42] Test
"
   (goto-char (point-min))
   (should (search-forward "\\framebox{\\#42}"))))

(ert-deftest test-ox-latex/alphabetical-priority-headline ()
  "Test numeric priorities in headlines."
  (org-test-with-exported-text
   'latex
   "#+OPTIONS: pri:t
* [#C] Test
"
   (goto-char (point-min))
   (should (search-forward "\\framebox{\\#C}")))
  ;; Test inline task (level >= org-inlinetask-min-level, default 15)
  (org-test-with-exported-text
   'latex
   "#+OPTIONS: pri:t inline:t
***************** [#C] Test
"
   (goto-char (point-min))
   (should (search-forward "\\framebox{\\#C}"))))

(ert-deftest test-ox-latex/change-descriptive-environment ()
  "Test numeric priorities in headlines."
  (let ((org-latex-descriptive-environment "itemize"))
    (org-test-with-exported-text
     'latex
   "* Acronyms
- SDN :: Software Defined Networks
"
   (goto-char (point-min))
   (should (search-forward "\\section{Acronyms}"))
   (should (search-forward "\\begin{itemize}
\\item[{SDN}] Software Defined Networks
\\end{itemize}
")))))

(ert-deftest test-ox-latex/subtree-export-with-language ()
  "Test export of subtrees with language detection."
  ;; We can't use `org-test-with-exported-text' because we need a subtree export
  (let ((export-buffer (generate-new-buffer "Org temporary export")))
    (org-test-with-temp-text
     "* subtree
:PROPERTIES:
:EXPORT_LATEX_HEADER: \\usepackage[utf8]{inputenc}
:EXPORT_LATEX_HEADER+: \\usepackage[french]{babel}
:END:

<point>"
     (org-export-to-buffer 'latex export-buffer nil t)
     (with-current-buffer export-buffer
       (goto-char (point-min))
       ;; This is somewhat redundant since the reported issue triggers an error on export
       (should (search-forward "\\usepackage[utf8]{inputenc} \\usepackage[french, english]{babel}")))
     (kill-buffer export-buffer))))

(ert-deftest test-ox-latex/pdf-metadata ()
  "Test that DocumentMetadata are inserted *before* LATEX_CLASS_PRE and
that %l is replaced with the document's declared export language."
  (org-test-with-exported-text
   'latex
   "#+TITLE: PDF Metadata
#+LANGUAGE: en-gb
#+OTHER_LANGUAGE: es
#+OPTIONS: toc:nil H:3 num:nil
#+LATEX_COMPILER: pdflatex
#+LATEX_DOC_METADATA: tagging = on, lang=%l
#+LATEX_CLASS_PRE: \\PassOptionsToPackage{dvipsnames}{xcolor}
#+LATEX_CLASS: report
* Testing

Just to see that DocumentMetadata comes before PassOptions and documentclass
"
   ;; (message "pdf-metadata: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\DocumentMetadata{tagging = on, lang=en-gb}" nil t))
   (should (search-forward "\\PassOptionsToPackage{dvipsnames}{xcolor}" nil t))
   (should (re-search-forward "^\\\\documentclass\\[.+?]{report}" nil t))))


(ert-deftest test-ox-latex/example-env-options ()
  "We can set and override the options in an EXAMPLE block."
  (let ((org-latex-default-example-environment "Verbatim")
        (org-latex-default-example-options "fontsize=\\small"))
    (org-test-with-exported-text
     'latex
     "#+TITLE: EXAMPLE options
#+LANGUAGE: en-gb
#+OPTIONS: toc:nil H:3 num:nil
#+LATEX_COMPILER: pdflatex
* Testing

This is an example block with default aspect:

#+BEGIN_EXAMPLE
print(\"Hello\")
#+END_EXAMPLE

And now with a smaller font
#+ATTR_LATEX: :options [fontsize=\\footnotesize]
#+BEGIN_EXAMPLE
print(\"Hello\")
#+END_EXAMPLE

#+ATTR_LATEX: :options fontsize=\\HUGE
#+BEGIN_EXAMPLE
print(\"Hello\")
#+END_EXAMPLE
"
   ;; (message "example: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\begin{document}" nil t))
   (should (search-forward "\\begin{Verbatim}[fontsize=\\small]" nil t))
   (should (search-forward "\\begin{Verbatim}[fontsize=\\footnotesize]" nil t))
   (should (search-forward "\\begin{Verbatim}[fontsize=\\HUGE]" nil t)))))

(ert-deftest test-ox-latex/polyglossia-legacy ()
  "Test polyglossia legacy language configurations."

  (org-test-with-exported-text
   'latex
   "#+latex_compiler: lualatex
#+latex_header: \\usepackage[es-mx,AUTO,french]{polyglossia}
#+language: en-gb

* Testing legacy polyglossia

Hi, this is a test for the legacy polyglossia configuration noone ever did.
The mix of Org and polyglossia-native languages is intentional.
AUTO is where I want it to be ;). In a real configuration, it would be the
last language. Here I test that it doesn't /infect/ other languages with a
potential variant.
"
   ;; (message "polyglossia-legacy: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\usepackage{polyglossia}" nil t))
   (should (search-forward "\\setmainlanguage{french}" nil t))
   (should (search-forward "\\setotherlanguage[variant=uk]{english}" nil t))
   (should (search-forward "\\setotherlanguage[variant=mexican]{spanish}" nil t))))

(ert-deftest test-ox-latex/lualatex-fontspec-recognised ()
  "Test that org-latex-fontspec-config is recognised for lualatex."
  (let ((org-latex-fontspec-config
         '(("main" :font "FreeSerif")
           ("sans" :font "FreeSans"))))
   (org-test-with-exported-text
   'latex
   "#+TITLE: LuaLaTeX fonts
#+LANGUAGE: en-gb
#+OPTIONS: toc:nil H:3 num:nil
#+LATEX_COMPILER: lualatex
#+LATEX_CLASS: report
* Testing

Just to see that I get the fonts Iwant...
"
   ;; (message "simple fontspec: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\usepackage{fontspec}" nil t))
   (save-excursion ;; since org-latex-fontspec-default-features is nil by default
     (should-not (search-forward "\\defaultfontfeatures{" nil t)))
   (should (search-forward "\\setmainfont{FreeSerif}" nil t))
   (should (search-forward "\\setsansfont{FreeSans}" nil t)))))

(ert-deftest test-ox-latex/lualatex-fontspec-fallback ()
  "Test that org-latex-fontspec-config is recognised for lualatex.
Emojis are added."
  (let ((org-latex-fontspec-config
         '(("main" :font "FreeSerif"
            :fallback (("emoji" . "Noto Color Emoji:mode=harf")))
           ("sans" :font "FreeSans"))))
   (org-test-with-exported-text
   'latex
   "#+TITLE: LuaLaTeX fonts with emojis
#+LANGUAGE: en-gb
#+OPTIONS: toc:nil H:3 num:nil
#+LATEX_COMPILER: lualatex
#+LATEX_CLASS: report
* Testing

Just to see that I get the fonts I want...

And my emojis too, 😀
"
   ;; (message "lualatex fallback: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\usepackage{fontspec}" nil t))
   (should (search-forward "\\directlua{" nil t))
   (should (search-forward "\\setmainfont{FreeSerif}[RawFeature={fallback=" nil t))
   (should (search-forward "\\setsansfont{FreeSans}" nil t)))))

(ert-deftest test-ox-latex/lualatex-fontspec-latex-header-not-lost ()
  "Test that org-latex-fontspec-config is recognised for lualatex.

It will be placed *before* LATEX_HEADER, so that any font configuration
there will prevail."
  (let ((org-latex-fontspec-config
         '(("main" :font "FreeSerif")
           ("sans" :font "FreeSans"))))
   (org-test-with-exported-text
   'latex
   "#+TITLE: LuaLaTeX fonts
#+LANGUAGE: en-gb
#+OPTIONS: toc:nil H:3 num:nil
#+LATEX_COMPILER: lualatex
#+LATEX_HEADER: \\setsansfont{TeX Gyre Heros}
#+LATEX_CLASS: report
* Testing

Just to see that I get the fonts Iwant...
"
   ;; (message "fontspec: latex-header\n%s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\usepackage{fontspec}" nil t))
   (should (search-forward "\\setmainfont{FreeSerif}" nil t))
   (should (search-forward "\\setsansfont{FreeSans}" nil t))
   (should (search-forward "\\setsansfont{TeX Gyre Heros}" nil t)))))

(ert-deftest test-ox-latex/back-in-time-cjk-xelatex ()
  "Test that we use xeCJK with xelatex through fontspec."
  (let ((org-latex-fontspec-config '(("main" :font "Noto Sans")
                                     ("CJKmain" :font "Noto Serif CJK SC")
                                     ("CJKsans" :font "Noto Sans CJK SC")
                                     ("CJKmono" :font "Noto Sans Mono CJK SC"))))
    (org-test-with-exported-text
        'latex
        "#+TITLE: Test stuff
#+OPTIONS: toc:nil H:3 num:nil
#+LANGUAGE: zh
#+LATEX_COMPILER: xelatex
#+LATEX_HEADER: \\urlstyle{same}

* 回到过去。

这是第一个补丁版本里有的！

我们说的是晚了一年多！
"
      ;; (message "CJK xelatex --> \n%s" (buffer-string))
      (goto-char (point-min))
      (should (search-forward "\\usepackage{fontspec}" nil t))
      (should (search-forward "\\usepackage{xeCJK}" nil t))
      (should (search-forward "\\setmainfont{Noto Sans}" nil t))
      (should (search-forward "\\setCJKmainfont{Noto Serif CJK SC}" nil t))
      (should (search-forward "\\setCJKsansfont{Noto Sans CJK SC}" nil t))
      (should (search-forward "\\setCJKmonofont{Noto Sans Mono CJK SC}" nil t)))))

(ert-deftest test-ox-latex/alt-attribute ()
  "Test that the :alt attribute is added correctly to an image.
Unescaped commas must be escaped."
  (org-test-with-exported-text
   'latex
   "#+ATTR_LATEX: :width .9\\textwidth
#+ATTR_LATEX: :alt This is the descriptive text for the image\\, with an escaped comma.
#+ATTR_LATEX: It has a second line, with an unescaped comma!
[[./image.png]]
"
   ;; (message "alt-attribute: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\includegraphics[" nil t))
   (should (search-forward "alt={This is the descriptive text for the image\\, with an escaped comma." nil t))
   (should (search-forward "It has a second line\\, with an unescaped comma!}" nil t))
   (should (search-forward "]{./image.png}" nil t))))

(ert-deftest test-ox-latex/fancy-listings ()
  "Test that we can define Verbatim as environment for the listings backend."
  (let ((org-latex-listings-env "Verbatim")
        (org-latex-src-block-backend 'listings)
        (org-latex-listings-src-omit-language t)
        (org-latex-packages-alist '(("" "fancyvrb"))))
   (org-test-with-exported-text
    'latex
    "#+LATEX_COMPILER: pdflatex

* A stupid little listings

#+BEGIN_SRC c
for (int i=0; i<10; i++)
    printf(\"i: %d\\n\",i);
#+END_SRC
"
    ;; (message "fancy-listings:\n%s" (buffer-string))
    (goto-char (point-min))
    (should (search-forward "\\usepackage{fancyvrb}\n"))
    (should (search-forward "\\begin{document}\n"))
    (should (search-forward "\\begin{Verbatim}[numbers=none]\n"))
    (should (search-forward "\\end{Verbatim}\n"))
    (should (search-forward "\\end{document}"))
    )))

(ert-deftest test-ox-latex/table-el-align ()
  "Check that the :align parameter is passed to table.el tables."
  (org-test-with-exported-text
   'latex
   "* The table.el table test

#+ATTR_LATEX: :align |p{2cm}|c|c|
+-----+-----+-----+
| Col1|   Joined  |
+-----+-----+-----+
| 1   |  3  |  b  |
+-----+-----+-----+
| 2   |  4  | a   |
+-----+-----+-----+
"
   ;; (message "table-el-align: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\begin{tabular}{|p{2cm}|c|c|}"))))

(ert-deftest test-ox-latex/sci-notation ()
  "Test the #+LATEX_TABLE_SCI_NOTATION keyword."
  (org-test-with-exported-text
   'latex
   "#+LATEX_TABLE_SCI_NOTATION: \\num{%se%s}
#+LATEX_HEADER: \\usepackage{siunitx}

My table is:

#+attr_latex: :align cccc
|            r |           F |             q |         n |
|         3.00 |        68.0 |          2.00 |  3.81e+12 |

Looks nice, doesn't it?
"
   ;; (message "sci-notation: %s" (buffer-string))
   (goto-char (point-min))
   (should (search-forward "\\begin{tabular}"))
   (should (search-forward "2.00 & \\num{3.81e+12}"))))

(ert-deftest test-ox-latex/protected-in-sections ()
  "This test is for the special sequences that need to be protected
when they appear in section headings: code, verbatim and underline"
  (org-test-with-exported-text
   'latex
   "* This is a ~section~ with =verbatim= and _underline_"

   ;; (message "protected-in-sections:\n%s" (buffer-string))
   (goto-char (point-min))
   (should
    (search-forward
     "\\section{This is a \\texttt{section} with \\texttt{verbatim} and \\underline{underline}}"))))

(ert-deftest test-ox-latex/lualatex-fontspec-default-features ()
  "Test that fontspec default features are generated
when fontspec is used in LaTeX document."
  (let ((org-latex-compiler "lualatex")
        (org-latex-fontspec-config '(("main" :font "FreeSerif")))
        (org-latex-fontspec-default-features "Scale=MatchLowercase"))
    (org-test-with-exported-text
     'latex
     "#+TITLE: fontspec
#+OPTIONS: toc:nil H:3 num:nil

* Heading

A random text without emojis.
"
     ;; (message "lualatex-fontspec-recognised:\n%s" (buffer-string))
     (goto-char (point-min))
     (should (search-forward "\\usepackage{fontspec}\n" nil t))
     (should (search-forward "\\setmainfont{FreeSerif}\n" nil t))
     (should (search-forward "\\defaultfontfeatures{Scale=MatchLowercase}\n" nil t))
     (should (search-forward "\\begin{document}" nil t)))))

(provide 'test-ox-latex)
;;; test-ox-latex.el ends here
