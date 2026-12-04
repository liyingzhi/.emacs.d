;;; init-writer.el --- writer tool                   -*- lexical-binding: t; -*-

;; Copyright (C) 2025  lizqwer scott

;; Author: lizqwer scott <lizqwerscott@gmail.com>
;; Keywords: tools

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

(require 'ews)

;;; nov
(add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))

;;; pdf-tools and emureader
(if user/pdf-tools
    (progn
      (wait-packages! '(pdf-tools))
      (pdf-loader-install)
      (with-eval-after-load 'pdf-view
        (require 'pdf-tools)
        (require 'pdf-roll)
        (with-hook pdf-view-mode
          ;; (pdf-view-themed-minor-mode)
          (pdf-tools-enable-minor-modes))
        (keymap-sets pdf-view-mode-map
          '(("j" . pdf-view-next-line-or-next-page)
            ("k" . pdf-view-previous-line-or-previous-page)))))
  (wait-packages! '(emureader))
  (with-eval-after-load 'emureader
    (keymap-unset emureader-mode-map "g")
    (keymap-binds emureader-mode-map
      ("j" . emureader-next-page)
      ("k" . emureader-previous-page)
      ("g p" . emureader-goto-page)
      ("g i" . consult-imenu)
      ("g o" . emureader-outline-show)
      ("G" . emureader-refresh-doc-buffer))))

;;; bibtex
(setopt bibtex-user-optional-fields '(("keywords" "Keywords to describe the entry" "")
                                      ("file"     "Relative or absolute path to attachments" "" ))
        bibtex-align-at-equal-sign t)

(global-set-keys
 '(("C-c n b r" . ews-bibtex-register)))

;;; biblio
(global-set-keys
 '(("C-c n b b" . ews-bibtex-biblio-lookup)))

;;; citar
(setopt citar-bibliography ews-bibtex-files)

(with-eval-after-load 'citar
  (require 'citar-nerd-icons)
  (setq citar-indicators
        (list citar-indicator-files-icons
              citar-indicator-notes-icons
              citar-indicator-links-icons
              citar-indicator-cited)))

(global-set-keys
 '(("C-c n b o" . citar-open)))

;; Export citations with Org Mode (defer Org load)
(with-eval-after-load 'org
  (require 'oc-natbib)
  (require 'oc-csl)
  (setq org-cite-global-bibliography ews-bibtex-files
        org-cite-insert-processor 'citar
        org-cite-follow-processor 'citar
        org-cite-activate-processor 'citar))

(citar-embark-mode)

;;; denote
(setq denote-excluded-directories-regexp "\\(data\\|ltximg\\)") ; the data folder (with attachments) is excluded.

(defun denote-get-denote-directory ()
  "Get first denote directory."
  (if (listp denote-directory)
      denote-directory
    (list denote-directory)))

(setopt denote-sort-keywords t
        denote-link-description-function #'ews-denote-link-description-title-case
        denote-rename-buffer-mode t)

(with-eval-after-load 'denote
  ;; for fix `denote--file-has-backlinks-p', use old.
  (advice-add #'denote--file-has-backlinks-p
              :around
              (lambda (_ &rest args)
                (not (zerop (length (denote-get-backlinks (car args))))))))

(add-hook 'dired-mode-hook
          (lambda ()
            (when (catch 'found
                    (dolist (dir (denote-get-denote-directory))
                      (when (file-in-directory-p default-directory dir)
                        (throw 'found t))))
              (diredfl-mode -1)
              (denote-dired-mode))))

;; for Hugo export
(with-eval-after-load 'denote
  (advice-add 'denote-link-ol-export :around
              (lambda (orig-fun link description format)
                (if (and (eq format 'md)
                         (eq org-export-current-backend 'hugo))
                    (let* ((path (denote-get-path-by-id link))
                           (export-file-name
                            (or
                             ;; Use export_file_name if it exists
                             (when (file-exists-p path)
                               (with-temp-buffer
                                 (insert-file-contents path)
                                 (goto-char (point-min))
                                 (when (re-search-forward "^#\\+export_file_name: \\(.+\\)" nil t)
                                   (match-string 1))))
                             ;; Otherwise, use the original file's base name
                             (file-name-nondirectory path)))
                           (ext (file-name-extension export-file-name)))
                      (if (string= ext "org")
                          (format "[%s]({{< relref \"%s\" >}})"
                                  description
                                  export-file-name)
                        (format "![](/ox-hugo/%s)" export-file-name)))
                  (funcall orig-fun link description format)))))

(with-eval-after-load 'embark
  (keymap-sets embark-defun-map
    '(("g" . org-dblock-update))))

(defun my/dwim-denote-rename-file ()
  "Rename the current Denote note, DWIM-style.

When called from a Dired buffer, invoke `denote-dired-rename-files'
which renames all marked files (or the file at point if none are
marked).  Otherwise invoke `denote-rename-file' to rename the file
visited by the current buffer. "
  (interactive)
  (if (derived-mode-p 'dired-mode)
      (call-interactively #'denote-dired-rename-files)
    (call-interactively #'denote-rename-file)))

(defvar-keymap denote-commands-keymap
  :doc "Denote commands keymap"
  :prefix t
  "b" '("Find backlink" . denote-find-backlink)
  "D" '("Date" . denote-date)
  "d" '("Sort dired" .   denote-sort-dired)
  "l" '("Find link" . denote-find-link)
  "i" '("Link or create" . denote-link-or-create)
  "k" '("Rename keywords" . denote-rename-file-keywords)
  "n" '("Open or create" . denote-open-or-create)
  "r" '("Rename file" . my/dwim-denote-rename-file)
  "R" '("Rename using front-matter" . denote-rename-file-using-front-matter)
  "m" '("Menu list notes" . denote-menu-list-notes)
  "g" '("Consult grep" . consult-denote-grep)
  "f" '("Consult find" . consult-denote-find)
  "h" '("Org link to heading" . denote-org-link-to-heading)
  "s" '("switch workspace" . denote-solo-switch))

(global-set-keys
 '(("C-c n d" . ("Denote" . denote-commands-keymap))))

;;; consult notes for denote
;; (add-list-to-list 'consult-notes-file-dir-sources
;;                   (let ((dirs (if (listp denote-directory)
;;                                   denote-directory
;;                                 (list denote-directory))))
;;                     (mapcar (lambda (dir)
;;                               (list (format "Denote Notes(%s)" dir) ?d dir))
;;                             dirs)))

(require 'consult-notes-denote)
(defun consult-notes-denote--items (denote-dir)
  "Consult notes denote items.
DENOTE-DIR is denote dir."
  (let* ((max-width 0)
		 (max-title-width (- (window-width (minibuffer-window)) consult-notes-denote-display-keywords-width))
         (cands (mapcar (lambda (f)
                          (let* ((id (denote-retrieve-filename-identifier f))
                                 (title-1 (or (denote-retrieve-title-value f (denote-filetype-heuristics f))
								              (denote-retrieve-filename-title f)))
                                 (title (if consult-notes-denote-display-id
                                            (concat id " " title-1)
                                          title-1))
                                 (dir (file-relative-name (file-name-directory f) denote-dir))
                                 (keywords (denote-extract-keywords-from-path f)))
                            (let ((current-width (string-width title)))
                              (when (> current-width max-width)
                                (setq max-width (min (+ consult-notes-denote-title-margin current-width)
								                     max-title-width))))
                            (propertize title 'denote-path f 'denote-keywords keywords)))
                        (cl-remove-if-not (lambda (file)
                                            (file-in-directory-p file denote-dir))
                                          (funcall consult-notes-denote-files-function)))))
    (mapcar (lambda (c)
              (let* ((keywords (get-text-property 0 'denote-keywords c))
                     (path (get-text-property 0 'denote-path c))
                     (dirs (directory-file-name (file-relative-name (file-name-directory path) denote-dir))))
                (concat c
                        ;; align keywords
                        (propertize " " 'display `(space :align-to (+ left ,(+ 2 max-width))))
					    (propertize (funcall consult-notes-denote-display-keywords-function keywords) 'face 'consult-notes-name)
					    (when consult-notes-denote-dir
					      (propertize (funcall consult-notes-denote-display-dir-function dirs) 'face 'consult-notes-name))
                        )))
            cands)))

(add-list-to-list 'consult-notes-all-sources
                  (let ((dirs (if (listp denote-directory)
                                  denote-directory
                                (list denote-directory))))
                    (mapcar (lambda (dir)
                              (list :name (propertize (format "Denote Notes(%s)" dir)
                                                      'face 'consult-notes-sep)
                                    :narrow ?d
                                    :category consult-notes-category
                                    :annotate consult-notes-denote-annotate-function
                                    :items (lambda ()
                                             (consult-notes-denote--items dir))
                                    ;; Custom preview
                                    :state  #'consult-notes-denote--state
                                    ;; Create new note on match fail
                                    :new     #'consult-notes-denote--new-note
                                    ))
                            dirs)))

;;; consult-denote
(with-eval-after-load 'consult-denote
  (consult-denote-mode 1))

(consult-customize
 consult-denote-grep
 :initial (selected-region-or-symbol-at-point)
 :preview-key 'any)

(global-set-keys
 '(("C-c n f" . consult-denote-find)
   ("C-c n g" . consult-denote-grep)
   ("C-c n o" . denote-open-or-create)))

;;; citar-denote
(setopt citar-open-always-create-notes t
        citar-denote-open-attachment nil
        citar-denote-subdir "literature")
(citar-denote-mode)

(global-set-keys
 '(("C-c n b e" . my/citar-denote-open-reference-entry)))

(autoload #'denote-silo-directory-prompt "denote-silo" nil nil)
(global-set-keys
 '(("C-c n b c" . citar-create-note)
   ("C-c n b n" . citar-denote-open-note)
   ("C-c n b x" . citar-denote-nocite)
   ("C-c n b s" . citar-denote-create-silo-note)))

(with-eval-after-load 'org
  (keymap-sets org-mode-map
    '(("C-c n b k" . citar-denote-add-citekey)
      ("C-c n b K" . citar-denote-remove-citekey)
      ("C-c n b i" . citar-insert-citation)
      ("C-c n b d" . citar-denote-dwim))))

(which-key-add-key-based-replacements
  "C-c n"   "Note and Writing"
  "C-c n b" "Bibliographic"
  "C-c n d" "Denote"
  "C-c A" "timer")

(defun my/citar-denote-open-reference-entry ()
  "Open the bibliographic entry for the current reference.

If the current buffer is a Denote file with a single reference, opens that entry.
If there are multiple references, prompts to select one first.
Falls back to `citar-open-entry' if not in a Denote file or no any reference."
  (interactive)
  (if-let* ((buffer (buffer-file-name))
            (keys (citar-denote--retrieve-references buffer))
            (key (if (= (length keys) 1)
                     (car keys)
                   (citar-select-ref
                    :filter (citar-denote--has-citekeys keys)))))
      (citar-open-entry key)
    (message "Buffer is not a Denote file or has no refenece(s)")
    (call-interactively #'citar-open-entry)))

;;; denote-explore
(setq denote-explore-network-directory
      (expand-file-name "graphs/" (car (denote-get-denote-directory))))

(defconst denote-id-regexp "\\([0-9]\\{8\\}\\)\\(T[0-9]\\{6\\}\\)"
  "Regular expression to match `denote-date-identifier-format'.")

(defvar-keymap denote-explore-keymap
  :doc "Denote explore keymap"
  :prefix t
  ;; Statistics
  "c" #'denote-explore-count-notes
  "C" #'denote-explore-count-keywords
  "b" #'denote-explore-barchart-keywords
  "e" #'denote-explore-barchart-filetypes
  ;; Random walks
  "r" #'denote-explore-random-note
  "l" #'denote-explore-random-link
  "k" #'denote-explore-random-keyword
  "x" #'denote-explore-random-regex
  ;; Denote Janitor
  "d" #'denote-explore-identify-duplicate-notes
  "z" #'denote-explore-zero-keywords
  "s" #'denote-explore-single-keywords
  "o" #'denote-explore-sort-keywords
  "w" #'denote-explore-rename-keyword
  ;; Visualise denote
  "n" #'denote-explore-network
  "v" #'denote-explore-network-regenerate
  "D" #'denote-explore-barchart-degree
  ;; Visualise denote graph in emacs
  "g" #'denote-graph-current-network
  "G" #'denote-graph-fa2-network)

(global-set-keys
 '(("C-c n x" . ("Denote Explore" . denote-explore-keymap))))

;;; denote journal
(setq denote-journal-directory
      (expand-file-name "journal" (car (denote-get-denote-directory))))

(defun denote-week-report-template ()
  "Generate week template."
  (concat "#+STARTUP: showall"
          "\n\n"
          "* 本周工作总结"
          "\n\n"
          "---------------"
          "\n"
          "* 下周工作计划"
          "\n"))

(setopt denote-templates
        '((week-report . denote-week-report-template)))

;; (setopt denote-journal-signature
;;         (lambda ()
;;           (require 'denote-sequence)
;;           (denote-sequence-get-new 'parent)))

(autoload #'denote-journal-calendar-mode "denote-journal" nil t)

(add-hook 'calendar-mode-hook
          #'denote-journal-calendar-mode)

(with-eval-after-load 'org-capture
  (autoload #'denote-journal-path-to-new-or-existing-entry-filter-report "lib-denote-journal" nil t)
  (add-to-list 'org-capture-templates
               '("j" "Journal" entry
                 (file denote-journal-path-to-new-or-existing-entry-filter-report)
                 "* %U %?\n%i\n%a"
                 :kill-buffer t
                 :empty-lines 1)))

(autoload #'denote-week-report-new-or-existing-entry "lib-denote-journal" nil t)
(autoload #'denote-journal-goto-previous-entry "lib-denote-journal" nil t)
(autoload #'denote-journal-goto-next-entry "lib-denote-journal" nil t)

(defun denote-journal-link-or-create-entry-prompt-date ()
  "Link to the journal entry, always prompting for the date.
Same as calling `denote-journal-link-or-create-entry' with a prefix
argument of 4."
  (interactive)
  (let ((current-prefix-arg '(4)))
    (call-interactively #'denote-journal-link-or-create-entry)))

(defvar-keymap denote-journal-keymap
  :doc "Denote journal keymap"
  :prefix t
  "N" '("New journal" . denote-journal-new-entry)
  "n" '("New or open journal" . denote-journal-new-or-existing-entry)
  "." '("New or open journal" . denote-journal-new-or-existing-entry)
  "l" '("Link Journal (prompt date)" . denote-journal-link-or-create-entry-prompt-date)
  "w" '("Week report" . denote-week-report-new-or-existing-entry)
  "<" '("Previous journal" . denote-journal-goto-previous-entry)
  ">" '("Next journal" . denote-journal-goto-next-entry))

;; repeat for denote journal goto entry
(defvar-keymap denote-journal-goto-repeat-map
  :repeat t
  "<" #'denote-journal-goto-previous-entry
  ">" #'denote-journal-goto-next-entry
  "." #'denote-journal-new-or-existing-entry)

(global-set-keys
 '(("C-c n j" . ("Denote Journal" . denote-journal-keymap))))

;;; denote sequence

(setopt denote-sequence-scheme 'alphanumeric-delimited)

(defvar-keymap denote-sequence-keymap
  :doc "Denote sequence keymap [n]otes with [S]equence"
  :prefix t
  ;; - `denote-sequence-new-parent'
  ;; - `denote-sequence-new-sibling'
  ;; - `denote-sequence-new-child'
  "s" '("sequence" . denote-sequence)
  "f" '("sequence find" . denote-sequence-find)
  "l" '("sequence link" . denote-sequence-link)
  "d" '("sequence dired" . denote-sequence-dired)
  "r" '("sequence reparent" . denote-sequence-reparent)
  "c" '("sequence convert" . denote-sequence-convert)
  "C" '("sequence current child" . denote-sequence-new-child-of-current)
  "S" '("sequence current sibling" . denote-sequence-new-sibling-of-current)
  "h" '("sequence view hierarchy" . denote-sequence-view-hierarchy))

(global-set-keys
 '(("C-c n S" . ("Denote Sequence" . denote-sequence-keymap))))

(with-eval-after-load 'init-meow
  (add-to-list 'meow-mode-state-list '(denote-sequence-hierarchy-mode . motion)))

;;; denote silo
(defvar-keymap denote-silo-keymap
  :doc "Denote silo keymap [n]otes with [s]ilo"
  :prefix t
  "s" '("select then command" . denote-silo-select-silo-then-command)
  "c" '("cd" . denote-silo-cd)
  "d" '("dired" . denote-silo-dired)
  "n" '("open or create" . denote-silo-open-or-create)

  "f" '("find" .  consult-denote-find-in-silo)
  "g" '("grep" . consult-denote-grep-in-silo))

(global-set-keys
 '(("C-c n s" . ("Denote Silo" . denote-silo-keymap))))

;;; buffer-to-pdf
(advice-add #'buffer-to-pdf
            :around
            #'(lambda (orig-fun buffer orientation)
                (let (_ (header-line-format nil))
                  (funcall orig-fun buffer orientation))))

(provide 'init-writer)
;;; init-writer.el ends here
