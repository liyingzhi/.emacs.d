;;; init-markmacro.el --- mark macro                 -*- lexical-binding: t; -*-

;; Copyright (C) 2025  lizqwer scott

;; Author: lizqwer scott <lizqwerscott@gmail.com>
;; Keywords: lisp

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

;; referenced by manateelazycat/lazycat-emacs

;;; Commentary:

;;

;;; Code:

(require 'markmacro)
(require 'transient)

(transient-define-prefix markmacro-tmenu ()
  "Mark macro menu."
  [["Mark"
    ("w" "Mark words"                        markmacro-mark-words)
    ("s" "Mark symbols"                      markmacro-mark-symbols)
    ("l" "Mark lines"                        markmacro-mark-lines)
    ("c" "Mark chars"                        markmacro-mark-chars)
    ("p" "Mark parameters"                   markmacro-mark-parameters)
    ("i" "Mark imenus"                       markmacro-mark-imenus)]
   ["Apply"
    ("a" "Apply all"                         markmacro-apply-all)
    ("e" "Apply all except first"            markmacro-apply-all-except-first)]]
  [["Secondary region"
    ("G" "Set secondary region"              markmacro-secondary-region-set)
    ("j" "Mark cursors in secondary region"  markmacro-secondary-region-mark-cursors)]
   ["Rectangle"
    ("R" "Set rectangle"                     markmacro-rect-set)
    ("C" "Mark rectangle columns"            markmacro-rect-mark-columns)
    ("S" "Mark rectangle symbols"            markmacro-rect-mark-symbols)
    ("D" "Delete rectangle"                  markmacro-rect-delete)
    ("r" "Replace rectangle"                 markmacro-rect-replace)
    ("I" "Insert rectangle"                  markmacro-rect-insert)]]
  [("q" "Quit" transient-quit-one)])

(provide 'init-markmacro)
;;; init-markmacro.el ends here
