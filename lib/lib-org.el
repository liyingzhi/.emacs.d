;;; lib-org.el --- lib org                           -*- lexical-binding: t; -*-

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

;; ref:http://yummymelon.com/devnull/import-markdown-to-org-with-the-clipboard-in-emacs.html
(defun org-import-yank-markdown-as-org ()
  "Yank Markdown text as Org.

This command will convert Markdown text in the top of the `kill-ring'
and convert it to Org using the pandoc utility."
  (interactive)
  (save-excursion
    (with-temp-buffer
      (yank)
      (shell-command-on-region
       (point-min) (point-max)
       "pandoc -f markdown -t org --wrap=preserve" t t)
      (kill-region (point-min) (point-max)))
    (yank)))

(defun org-export-docx (&optional template-select)
  "Use pandoc convert org to Docx.

if TEMPLATE-SELECT is not nil, select a template file."
  (interactive "P")
  (let ((docx-file (concat (file-name-sans-extension (buffer-file-name)) ".docx"))
        (template-file (file-truename
                        (if template-select
                            (read-file-name "Select Template file: "
                                            (expand-file-name "config/template/"
                                                              user-emacs-directory))
                          (expand-file-name "config/template/template.docx" user-emacs-directory)))))
    (shell-command
     (format "pandoc %s -o %s --reference-doc=%s"
             (buffer-file-name)
             docx-file
             template-file)
     (get-buffer-create "*Org export docx*")
     (get-buffer-create "*Org export docx error*"))
    (message "Convert finish: %s" docx-file)))

(defun org-toggle-display-emphasis-markers ()
  "Toggle show emphasis markers."
  (interactive)
  (setq org-hide-emphasis-markers
        (not org-hide-emphasis-markers))
  (revert-buffer-quick))

(defun latex-math-from-calc ()
  "Evaluate `calc' on the contents of line at point."
  (interactive)
  (cond ((region-active-p)
         (let* ((beg (region-beginning))
                (end (region-end))
                (string (buffer-substring-no-properties beg end)))
           (kill-region beg end)
           (insert (calc-eval `(,string calc-language latex
                                        calc-prefer-frac t
                                        calc-angle-mode rad)))))
        (t (let ((l (thing-at-point 'line)))
             (end-of-line 1) (kill-line 0)
             (insert (calc-eval `(,l
                                  calc-language latex
                                  calc-prefer-frac t
                                  calc-angle-mode rad)))))))

(defun org-insert-item-auto-checkbox ()
  "Insert a new item, preserving the check box of the current one.
When the current item is a checkbox item, the new item gets an
unchecked check box; otherwise no check box is inserted."
  (interactive)
  (org-insert-item
   (and (org-in-item-p)
        (save-excursion
          (org-beginning-of-line)
          (looking-at "[ \t]*\\(?:[-+]\\|[0-9]+[\\.)]?\\)\\s-+\\[[ xX]\\]")))))

(defun org-meta-return-auto (&optional arg)
  "Insert a new heading or wrap a region in a table.
Calls `org-insert-heading', `org-insert-item-auto-checkbox' or
`org-table-wrap-region', depending on context.  When called with
an ARG, unconditionally call `org-insert-heading'."
  (interactive "P")
  (or (run-hook-with-args-until-success 'org-metareturn-hook)
      (call-interactively (cond (arg #'org-insert-heading)
				                ((org-at-table-p) #'org-table-insert-row)
				                ((org-in-item-p) #'org-insert-item-auto-checkbox)
				                (t #'org-insert-heading)))))

(defun org-meta-shift-return-auto (&optional arg)
  "Insert a new table column or a new TODO heading/item.
Calls `org-table-insert-column', `org-insert-item-auto-checkbox'
or `org-insert-todo-heading', depending on context.  ARG is a
raw prefix argument: it is only meaningful in the heading case,
where \\[universal-argument] forces the first TODO state and
\\[universal-argument] \\[universal-argument] inserts at the end
of the parent subtree."
  (interactive "P")
  (call-interactively (cond ((org-at-table-p) #'org-table-insert-column)
				            ((org-in-item-p) #'org-insert-item-auto-checkbox)
				            (t (lambda () (interactive) (org-insert-todo-heading arg))))))

(require 'ox)

(defun org-get-export-file-paths ()
  "Get all possible export file paths for current Org buffer.
Returns an alist where keys are export formats and values are file paths."
  (interactive)
  (let ((paths '())
        (formats '(("html" . ".html")
                   ("latex" . ".tex")
                   ("pdf" . ".pdf")
                   ("markdown" . ".md")
                   ("odt" . ".odt")
                   ("org" . ".org")
                   ("ascii" . ".txt")
                   ("texinfo" . ".texi"))))
    (dolist (format formats)
      (let* ((backend (car format))
             (extension (cdr format))
             (output-file (org-export-output-file-name extension)))
        (when (file-exists-p output-file)
          (push (cons backend output-file) paths))))
    paths))

(defun org-list-export-file ()
  "Open export files Dired buffer."
  (interactive)
  (let* ((export-files (org-get-export-file-paths))
         (files (mapcar #'cdr export-files)))
    (cond
     ((null files)
      (message "No export files found for current buffer"))
     (t
      (dired (cons default-directory files))
      (when (bound-and-true-p dired-omit-mode)
        (dired-omit-mode -1))))))

(defun my/org-open-links-in-dired ()
  "Open all ‘file:’ links in Dired buffer."
  (interactive)
  (let* ((links
          (org-element-map (org-element-parse-buffer) 'link
            (lambda (link)
              (when (string= (org-element-property :type link) "file")
                (org-element-property :path link)))))
         (abs-paths
          (mapcar (lambda (path)
                    (expand-file-name path default-directory))
                  links)))
    (if abs-paths
        (dired abs-paths)
      (message "No file links found in this buffer."))))

;; From https://xenodium.com/emacs-dwim-do-what-i-mean
(require 'dom)
(defun ar/org-insert-link-dwim ()
  "Like `org-insert-link' but with personal dwim preferences."
  (interactive)
  (let* ((point-in-link (org-in-regexp org-link-any-re 1))
         (current-kill-content (current-kill 0))
         (clipboard-url (when (string-match-p "^http" current-kill-content)
                          current-kill-content))
         (region-content (when (region-active-p)
                           (buffer-substring-no-properties (region-beginning)
                                                           (region-end)))))
    (cond ((and region-content clipboard-url (not point-in-link))
           (delete-region (region-beginning) (region-end))
           (insert (org-make-link-string clipboard-url region-content)))
          ((and clipboard-url (not point-in-link))
           (insert (org-make-link-string
                    clipboard-url
                    (read-string "title: "
                                 (with-current-buffer (url-retrieve-synchronously clipboard-url)
                                   (dom-text (car
                                              (dom-by-tag (libxml-parse-html-region
                                                           (point-min)
                                                           (point-max))
                                                          'title))))))))
          (t
           (call-interactively 'org-insert-link)))))

(provide 'lib-org)
;;; lib-org.el ends here
