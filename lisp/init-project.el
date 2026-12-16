;;; init-project.el --- config project package       -*- lexical-binding: t; -*-

;; Copyright (C) 2025  lizqwer scott

;; Author: lizqwer scott(require 'project) <lizqwerscott@gmail.com>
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

;;; Commentary:

;;

;;; Code:

(require 'project)
(require 'project-x)
(require 'projection)

;;; config
(add-hook 'project-find-functions #'my/project-try-local)
(add-hook 'project-find-functions #'rc/find-root-for-eglot-for-clj)

;;; project-prefix-map
;; (defalias 'project-prefix-map project-prefix-map)

;; (define-key mode-specific-map "p" 'project-prefix-map)
(define-key project-prefix-map (kbd "F") #'project-find-file-other-window)
(define-key project-prefix-map (kbd "b") #'consult-project-buffer)
(define-key project-prefix-map (kbd "B") #'consult-project-buffer-other-window)
(define-key project-prefix-map (kbd "v") #'unpackaged/magit-project-status)
(define-key project-prefix-map (kbd "q") #'keyboard-quit)

;;; project-switch-commands
(setq project-switch-commands
      '((project-find-file "Find file")
        (project-find-regexp "Find regexp")
        (project-find-dir "Find Dir")
        (project-dired "Dired")
        (unpackaged/magit-project-status "Git")
        (consult-project-buffer "Switch buffer")
        (project-find-file-other-window "Find file(OW)")
        (consult-project-buffer-other-window "Switch buffer(OW)")
        (keyboard-quit "Quit")))

;;; Menu
(require 'transient)
(transient-define-prefix project-manage-dispatch ()
  "Manage Project menu"
  [["Manage"
    ("r" "Forget under" project-forget-projects-under)
    ("R" "Forget with prompt" my/project--remove-from-project-list)
    ("z" "Forget zombie" project-forget-zombie-projects)
    ("a" "Remember under" project-remember-projects-under)]]
  [("q" "Quit" transient-quit-one)])

(transient-define-prefix project-dispatch ()
  "Project dispatch menu"
  [
   :class transient-row
   :description "Project"
   ("C-p" "Manage" project-manage-dispatch
    :transient t)
   ("p" "Switch" project-switch-project)
   ("P" "Switch Open" project-switch-project-open)
   ("C" "Emacs Config" (lambda () (interactive) (project-switch-project user-emacs-directory)))
   ("l" "List" project-list-projects)]
  [["Find"
    ("f" "File" project-find-file)
    ("F" "File OW" project-find-file-other-window)
    ("o" "Other file" projection-find-other-file)
    ("d" "Dir" project-dired-dir)
    ("D" "Dir Fuzzy" consult-project-fd-dir)
    ("g" "Regexp" project-find-regexp)]
   ["Buffer"
    ("b" "Switch" consult-project-buffer)
    ("B" "Switch OW" consult-project-buffer-other-window)
    ("k" "Kill" project-kill-buffers)]
   ["Build"
    ("c c" "Compile" projection-commands-build-project)
    ("c r" "Run" projection-commands-run-project)
    ("c t" "Test" projection-commands-test-project)
    ("m" "Mutli compile" projection-multi-compile)]
   ["Dir Locals and Tags"
    ("e e" "Locals Edit" project-edit-dir-local)
    ("e s" "Locals Trust" project-add-to-safe-local-variable)
    ("e a" "Locals Add" project-add-dir-local-variable)
    ("T u" "Tags Update" citre-update-this-tags-file)
    ("T d" "Tags Delete" my/citre-delete-tags-files)]
   ["(De)Notes"
    :if (lambda ()
          (bound-and-true-p denote-project-notes-denote-directory))
    ("n d" "Dwim" denote-project-notes-dwim)
    ("n s" "Show" denote-project-notes-show)
    ("n i" "Set id" denote-project-notes-set-identifier)]
   ["Other"
    ("v" "Magit status (C-u: delta)" unpackaged/magit-project-status)
    ("V" "Magit status with delta" (lambda ()
                                     (interactive)
                                     (unpackaged/magit-project-status t)))
    ("=" "format" projection-format-project)
    ("r" "Rsync" rsync-project-dispatch)
    ("t" "Term" project-term)
    ("s" "Eshell" project-eshell)]]
  [("q" "Quit" transient-quit-all)])

(provide 'init-project)
;;; init-project.el ends heres.
