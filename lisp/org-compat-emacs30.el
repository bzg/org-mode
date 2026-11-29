;;; org-compat-emacs30.el --- Compatibility Code for Older Emacsen -*- lexical-binding: t; -*-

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

;; This file contains code needed for compatibility with older
;; versions of GNU Emacs and integration with other packages.
;;; Emacs < 30 compatibility

;;; Code:

;;;; yank-media
;; Emacs 29's pgtk port has a bug where it might fail to return the
;; right TARGET.  Install a workaround for Emacs <=29 since the fix
;; went to Emacs 30.  See bug#72254.
;; Org bug report link: https://list.orgmode.org/orgmode/87ed7kttoa.fsf@k-7.ch
;; This should be removed once we drop Emacs 29 support.
(when (and (fboundp 'pgtk-get-selection-internal)
           (<= emacs-major-version 29))
  ;; Only define the method if it hasn't been previously defined.
  (unless (cl-find-method 'gui-backend-get-selection nil
                          '((eql 'CLIPBOARD) (eql 'TARGETS)
                            ((&context . window-system) eql 'pgtk)))
    (cl-defmethod gui-backend-get-selection ((selection-symbol (eql 'CLIPBOARD))
                                             (target-type (eql 'TARGETS))
                                             &context (window-system pgtk))
      (let ((sel (pgtk-get-selection-internal selection-symbol target-type)))
        (if (vectorp sel)
            sel
          (vector sel))))))

(provide 'org-compat-emacs30)

;;; org-compat-emacs30.el ends here
