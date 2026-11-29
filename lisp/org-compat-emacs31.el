;;; org-compat-emacs31.el --- Compatibility Code for Older Emacsen -*- lexical-binding: t; -*-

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
;;; Emacs < 31 compatibility

;;; Code:

(declare-function decoded-time-add "time-date" (time delta))
;; Broken for negative months before emacs commit bc33b70b280
(if (version< "31" emacs-version)
    (defalias 'org-decoded-time-add #'decoded-time-add)
  (defun org-decoded-time-add (time delta)
    "See doctring for `decoded-time-add'."
    (if (decoded-time-month delta)
        (let ((time (copy-sequence time))
              (delta (copy-sequence delta)))
          (let ((new (+ (1- (decoded-time-month time)) (decoded-time-month delta))))
            (setf (decoded-time-month time) (1+ (mod new 12)))
            (cl-incf (decoded-time-year time) (floor new 12)))
          (setf (decoded-time-month delta) nil)
          (decoded-time-add time delta))
      (decoded-time-add time delta))))

(provide 'org-compat-emacs31)

;;; org-compat-emacs31.el ends here
