;;; init-markdown.el --- writting                    -*- lexical-binding: t; -*-

;; Copyright (C) 2026  fly_lilee

;; Author: fly_lilee <liyl2015@mail.ustc.edu.cn>
;; Keywords: docs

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
;;; Code:

;;; markdown
;; Ref: https://github.com/Thysrael/emacs.d

(declare-function markdown-ts-at-code-block-p "markdown-ts-mode"
                  (&optional pos))
(declare-function markdown-ts--resolve-link-ref "markdown-ts-mode" (label))
(declare-function markdown-ts--unbracket-destination "markdown-ts-mode" (url))
(declare-function markdown-ts--follow-fragment "markdown-ts-mode" (id))
(defvar url-mail-command)

(declare-function meow-normal-mode-p "meow-util" ())

;; Helpers defined later in this file, inside `with-eval-after-load'
;; bodies: tell the byte compiler about them so that forward references
;; do not produce "not known to be defined" warnings.

(declare-function my/markdown-link--escape-text "init-markdown" (s))
(declare-function my/markdown-link-escape "init-markdown" (link))
(declare-function my/markdown-link-make-string "init-markdown"
                  (link &optional description))
(declare-function my/markdown-ts-link-at-point "init-markdown"
                  (&optional pos))
(declare-function my/markdown-ts-bare-url-at "init-markdown" (&optional pos))
(declare-function my/markdown-ts-point-in-link-p "init-markdown"
                  (&optional pos))
(declare-function my/markdown-ts-link-url "init-markdown" (link))
(declare-function my/markdown-ts--follow-fragment "init-markdown" (fragment))
(declare-function my/markdown-ts-follow-url "init-markdown" (url))
(declare-function my/markdown-ts-open-link-at-point "init-markdown"
                  (&optional pos))
(declare-function my/markdown--fetch-page-title "init-markdown" (url))
(declare-function my/markdown-insert-link-dwim "init-markdown" ())
(declare-function my/markdown-file-link-relative-path "init-markdown"
                  (file base-directory))
(declare-function my/markdown-ts-editing-setup "init-markdown" ())
(declare-function my/markdown-ts-refontify-fence "init-markdown"
                  (beg end old-length))
(declare-function my/markdown-ts-expand-code-fence "init-markdown" ())
(declare-function my/markdown-ts-newline "init-markdown" ())
(declare-function my/markdown-ts-new-heading "init-markdown" ())
(declare-function my/markdown-ts-limit-image-height "init-markdown"
                  (source &rest args))
(declare-function my/markdown-ts-yank-image "init-markdown" (mimetype data))
(declare-function my/markdown-ts-yank-media-setup "init-markdown" ())
(declare-function my/toggle-markdown-ts-appear-tracking-semantic
                  "init-markdown" ())
(declare-function my/markdown-ts-insert-structure-key "init-markdown"
                  (menu &optional line-start-only))
(declare-function my/markdown--heading-title-at "init-markdown" (position))
(declare-function my/markdown--preferred-anchor "init-markdown"
                  (title anchors))
(declare-function my/markdown--heading-reference-candidates
                  "init-markdown" ())
(declare-function my/markdown-insert-heading-reference "init-markdown" ())
(declare-function markdown-ts-convert "markdown-ts-mode-x" (&optional arg))

;; The follow/open dispatcher falls back to `find-file-at-point'; `ffap'
;; is loaded together with the rest of the Markdown support below.
(declare-function ffap-guesser "ffap" ())
(declare-function find-file-at-point "ffap" (&optional filename))

(autoload 'markdown-ts-mode "markdown-ts-mode" nil t)

;; `dom' and `image-converter' are needed at run time as well, and both
;; are tiny, so load them eagerly instead of just declaring functions.
(require 'dom)
(require 'image-converter)

;; Most helpers below live in `with-eval-after-load' bodies, which the
;; byte compiler expands eagerly; load the owning packages at compile
;; time so that calls and variable references stay warning-free.
(eval-when-compile
  (require 'markdown-ts-mode)
  (require 'markdown-ts-mode-x)
  (require 'markdown-indent-mode)
  (require 'markdown-ts-appear)
  (require 'goto-addr)
  (require 'yank-media))

(setopt markdown-ts-appear-heading-bullets '(?◉ ?○ ?✸ ?✿)
        markdown-ts-appear-auto-start nil
        markdown-ts-appear-table-reveal 'table
        markdown-ts-appear-block-reveal 'explicit
        markdown-ts-appear-enable-math-preview t
        latex-to-svg-frontend-center-display-math t
        markdown-ts-appear-diagram-renderers '(("mermaid" . markdown-ts-appear-diagram-mmdc)))

(setopt markdown-ts-inline-images t
        markdown-ts-table-auto-align t
        markdown-ts-unchecked-checkbox '("󰄱" . "□")
        markdown-ts-checked-checkbox '("󰄲" . "■"))

;;; Shared state and syntax

(defvar my/markdown-file-link-history nil
  "History of files read by `my/markdown-insert-file-link'.")

(defvar my/markdown-file-link-description-history nil
  "History of link descriptions read by `my/markdown-insert-file-link'.")

(defvar my/markdown-image-directory-history nil
  "History of directories used for yanked Markdown images.")

(defvar my/markdown-image-basename-history nil
  "History of basenames used for yanked Markdown images.")

(defvar-local my/markdown-image-default-directory nil
  "Default image directory, relative to the current Markdown file.")

(defconst my/markdown-list-item-regexp
  "^\\([ \t]*\\(?:>[ \t]*\\)*\\)\\([-+*]\\|\\([0-9]+\\)\\([.)]\\)\\)[ \t]+\\(.*\\)$"
  "Regexp matching a plain Markdown list item.")

(defconst my/markdown-heading-regexp
  "^\\([ \t]*\\(?:>[ \t]*\\)*\\)\\(#+\\)[ \t]+\\(.*\\)$"
  "Regexp matching a Markdown ATX heading.")

(defconst my/markdown-image-max-height '(8 . ch)
  "Maximum displayed height of an inline Markdown image preview.")

(put 'my/markdown-image-default-directory 'safe-local-variable
     #'string-or-null-p)

(with-eval-after-load 'markdown-ts-mode
  (defun my/markdown-link--escape-text (s)
    "Escape S for use as Markdown link text.
A backslash is prepended before each of [, ], <, > and \\ so that
they are literal in the link text."
    (replace-regexp-in-string "[][\\<>]" "\\\\\\&" s))

  (defun my/markdown-link-escape (link)
    "Escape LINK for use as a Markdown link destination.
Wrap LINK in angle brackets when it contains characters that would
otherwise end the destination early (spaces, parentheses, `#', `%',
brackets, quotes, backslashes, angle brackets and control characters)
and percent-encode the angle brackets, backslashes and control
characters inside the brackets.  Plain destinations are returned
unchanged so that they stay readable."
    (require 'url-util)
    (if (string-match-p (rx (or " " "(" ")" "#" "%" "[" "]" "\""
                                "'" "\t" "\n" "\\" "<" ">" control))
                        link)
        (concat "<"
                (replace-regexp-in-string
                 (rx (or "<" ">" "\\" control))
                 (lambda (match) (url-hexify-string match))
                 link t t)
                ">")
      link))

  (defun my/markdown-link-make-string (link &optional description)
    "Build a Markdown link string from LINK and, optionally, DESCRIPTION.
LINK is escaped with `my/markdown-link-escape' and used as the URL.
If DESCRIPTION is a non-empty string, it is escaped with
`my/markdown-link--escape-text' and used as the link text; otherwise
the escaped LINK is used as the link text as well.  Raise an error
if LINK is empty and DESCRIPTION is not a non-empty string."
    (let ((description (and (org-string-nw-p description)
                            (org-trim description))))
      (cond
       ((not (org-string-nw-p link))
        (or description
            (error "Empty link")))
       (description
        (format "[%s](%s)"
                (my/markdown-link--escape-text description)
                (my/markdown-link-escape link)))
       (t
        ;; Org 的 [[link]] 在 Markdown 里最接近的是 [link](link)
        (format "[%s](%s)"
                (my/markdown-link--escape-text link)
                (my/markdown-link-escape link))))))

  (defconst my/markdown-ts-link-node-types
    '("inline_link" "full_reference_link" "collapsed_reference_link"
      "shortcut_link" "image" "uri_autolink" "email_autolink"
      "link_reference_definition")
    "Tree-sitter node types that count as a Markdown link.")

  (defun my/markdown-ts-link-at-point (&optional pos)
    "Return the Markdown link node at POS, or nil.
Consults the Tree-sitter parse trees of `markdown-ts-mode', so inline,
reference, shortcut and autolink syntax, images and link reference
definitions are all recognized.  `org-link-any-re' describes Org syntax
and does not match Markdown links, so it is not used here.  Point
inside a fenced code block never counts as being on a link."
    (let ((pos (or pos (point))))
      (when (derived-mode-p 'markdown-ts-mode)
        (unless (markdown-ts-at-code-block-p pos)
          (when-let* ((node (seq-some #'identity
                                      (list
                                       (ignore-errors
                                         (treesit-node-at pos 'markdown-inline))
                                       (treesit-node-at pos 'markdown)
                                       (and (> pos (point-min))
                                            (ignore-errors
                                              (treesit-node-at (1- pos)
                                                               'markdown)))))))
            (when-let* ((link (treesit-parent-until
                               node
                               (lambda (n)
                                 (member (treesit-node-type n)
                                         my/markdown-ts-link-node-types))
                               t))
                        ((<= (treesit-node-start link) pos))
                        ((< pos (treesit-node-end link))))
              link))))))

  (defun my/markdown-ts-bare-url-at (&optional pos)
    "Return the bare URL or email address at POS, or nil.
Uses the same patterns as `markdown-ts--fontify-bare-uri' (the
`goto-addr' expressions), so the result does not depend on `jit-lock'
having fontified the line yet.  A bare email address is returned
prefixed with \"mailto:\", as the mode's link buttons do."
    (let ((pos (or pos (point)))
          (uris '()))
      (when (and (featurep 'goto-addr)
                 (not (and (fboundp 'markdown-ts-at-code-block-p)
                           (markdown-ts-at-code-block-p pos))))
        (save-excursion
          (dolist (cons (list (cons goto-address-url-regexp nil)
                              (cons goto-address-mail-regexp "mailto:")))
            (goto-char (line-beginning-position))
            (while (re-search-forward (car cons) (line-end-position) t)
              (when (and (<= (match-beginning 0) pos)
                         (< pos (match-end 0)))
                (push (concat (cdr cons) (match-string 0)) uris))))))
      (car (seq-sort-by #'length #'> uris))))

  (defun my/markdown-ts-point-in-link-p (&optional pos)
    "Return non-nil when POS is on or inside a Markdown link.
Covers Tree-sitter link nodes (see `my/markdown-ts-link-at-point') and
bare URLs, mirroring what `markdown-ts-mode' renders as clickable."
    (let ((pos (or pos (point))))
      (or (my/markdown-ts-link-at-point pos)
          (my/markdown-ts-bare-url-at pos))))

  (defun my/markdown-ts-link-url (link)
    "Return the destination of Markdown link LINK, a Tree-sitter node.
Mirrors `markdown-ts--fontify-link-node': an explicit
`link_destination' child wins, otherwise the link label (or the link
text, for shortcut and wiki links) is resolved against the link
reference definitions in the buffer, falling back to the label itself."
    (if-let* ((dest (treesit-search-subtree link "\\`link_destination\\'")))
        (treesit-node-text dest t)
      (when-let* ((label-node (or (treesit-search-subtree link "\\`link_label\\'")
                                  (treesit-search-subtree link "\\`link_text\\'")))
                  (label (string-trim (treesit-node-text label-node t) "\\[" "\\]")))
        (or (and (fboundp 'markdown-ts--resolve-link-ref)
                 (markdown-ts--resolve-link-ref label))
            label))))

  (defun my/markdown-ts--follow-fragment (fragment)
    "Jump to the heading identified by FRAGMENT in the current buffer."
    (if (fboundp 'markdown-ts--follow-fragment)
        (markdown-ts--follow-fragment fragment)
      (user-error "Fragment links require `markdown-ts-mode'")))

  (defun my/markdown-ts-follow-url (url)
    "Open URL with whichever back end suits it.
Same dispatch as `markdown-ts--make-link-button': a \\`#' fragment jumps
to the matching heading, \"mailto:\" goes to `url-mail-command', any
other URI scheme goes to `browse-url' (and thus
`browse-url-browser-function'), and a local path is opened with
`find-file'.  Local destinations are percent-decoded before they are
looked up, so links inserted by an older version of this configuration
still open, and FILE#HEADING links open FILE and then jump to HEADING.
A relative path that does not exist signals an error instead of
creating a file."
    (require 'url-util)
    (let ((url (if (fboundp 'markdown-ts--unbracket-destination)
                   (markdown-ts--unbracket-destination url)
                 url)))
      (cond
       ((string-prefix-p "#" url)
        (my/markdown-ts--follow-fragment (substring url 1)))
       ((string-match-p "\\`mailto:" url)
        (require 'url-vars)
        (funcall url-mail-command (replace-regexp-in-string "\\`mailto:" "" url)))
       ((string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" url)
        (browse-url url))
       ((let ((path (url-unhex-string url)))
          (and (file-exists-p path) (find-file path))))
       ((and (string-search "#" url)
             (let* ((hash (string-search "#" url))
                    (file (url-unhex-string (substring url 0 hash)))
                    (fragment (substring url (1+ hash))))
               (when (file-exists-p file)
                 (find-file file)
                 (my/markdown-ts--follow-fragment fragment)))))
       (t (user-error "No such file: %s" url)))))

  (defun my/markdown-ts-open-link-at-point (&optional pos)
    "Open the Markdown link or address at POS with the matching back end.
Return non-nil when something was opened, nil when nothing was found.
The destination is resolved from the parse tree first, so it also works
inside the markup hidden by `markdown-ts-appear-mode', and for local
links whose destination the button action cannot decode.  Bare URLs and
email addresses come next, and the button `markdown-ts-mode' installed
during fontification is the last link resort.  Outside a code block,
`ffap-guesser' is the final attempt: when it finds a file name or URL
at point, prompt for the file to open with `find-file-at-point', so the
guess is only the default.  When called interactively and nothing is
found, report it with a message."
    (interactive (list (point)))
    (let* ((pos (or pos (point)))
           (opened (or (and-let* ((link (my/markdown-ts-link-at-point pos))
                                  (url (my/markdown-ts-link-url link)))
                         (my/markdown-ts-follow-url url) t)
                       (and-let* ((url (my/markdown-ts-bare-url-at pos)))
                         (my/markdown-ts-follow-url url) t)
                       (and-let* ((button (button-at pos)))
                         (button-activate button) t)
                       (and (not (and (fboundp 'markdown-ts-at-code-block-p)
                                      (markdown-ts-at-code-block-p)))
                            (ffap-guesser)
                            (find-file-at-point)))))
      (unless opened
        (when (called-interactively-p 'interactive)
          (message "No link, URL or file at point")))
      opened))

  (defun my/markdown--fetch-page-title (url)
    "Return the <title> of the page at URL, or nil when it is unavailable."
    (require 'dom)
    (require 'url)
    (ignore-errors
      (when-let* ((buffer (url-retrieve-synchronously url t t 3)))
        (unwind-protect
            (with-current-buffer buffer
              (let* ((dom (libxml-parse-html-region (point-min) (point-max)))
                     (title (car (dom-by-tag dom 'title))))
                (when title
                  (string-trim (dom-inner-text title)))))
          (kill-buffer buffer)))))

  (defun my/markdown-insert-link-dwim ()
    "Insert a Markdown link, inferring the URL and description where possible.

- If the region is active, point is not inside a link, and the top
  of the kill ring holds an HTTP(S) URL, replace the region with a
  link whose description is the region text and whose target is
  that URL.
- Otherwise, if the top of the kill ring holds an HTTP(S) URL and
  point is not inside a link, insert a link to that URL.  Its
  description is prompted for, defaulting to the <title> of the
  fetched page when the page can be retrieved.
- In all other cases, fall back to `my/markdown-insert-file-link',
  which reads a file and then a description and inserts a relative
  file link.  Note that it signals an error when point is already
  inside a link, rather than nesting links."
    (interactive)
    (let* ((point-in-link (when (derived-mode-p 'markdown-ts-mode)
                            (my/markdown-ts-point-in-link-p)))
           (clipboard-text  (ignore-errors (current-kill 0)))
           (clipboard-text  (if (listp clipboard-text)
                                (car clipboard-text)
                              clipboard-text))
           (clipboard-url (and (stringp clipboard-text)
                               (string-match-p "\\`https?://"
                                               (substring-no-properties clipboard-text))
                               (substring-no-properties clipboard-text)))
           (region-content (when (region-active-p)
                             (buffer-substring-no-properties (region-beginning)
                                                             (region-end)))))
      (cond
       ((and region-content clipboard-url (not point-in-link))
        (delete-region (region-beginning) (region-end))
        (insert (my/markdown-link-make-string clipboard-url region-content)))
       ((and clipboard-url (not point-in-link))
        (let ((title (my/markdown--fetch-page-title clipboard-url)))
          (unless title
            (message "Cannot fetch the page title; enter it manually"))
          (insert (my/markdown-link-make-string
                   clipboard-url
                   (read-string "title: " title)))))
       (t (call-interactively 'my/markdown-insert-file-link)))))

  (defun my/markdown-file-link-relative-path (file base-directory)
    "Return the link destination for FILE relative to BASE-DIRECTORY.
Files under BASE-DIRECTORY become relative paths; anything else keeps
its absolute path.  Characters that would break the link syntax are
escaped later by `my/markdown-link-make-string'."
    (if (file-in-directory-p file base-directory)
        (file-relative-name file base-directory)
      file))

  (defun my/markdown-insert-file-link (file description)
    "Insert a Markdown file link, reading FILE and then DESCRIPTION.
Like `org-insert-link', but the destination is always a file and is
written relative to the directory of the current file (absolute when
the file lives outside it).  FILE is read first, so that its basename
can be offered as the default DESCRIPTION; DESCRIPTION may still be
empty, in which case the basename of FILE is used as the link text.
An active region supplies the description instead of prompting.
Signal an error when point is already inside a link, so that links are
never nested."
    (interactive
     (progn
       (unless buffer-file-name
         (user-error "Save the Markdown buffer before inserting a file link"))
       (when (and (derived-mode-p 'markdown-ts-mode)
                  (my/markdown-ts-point-in-link-p))
         (user-error "Point is already inside a link"))
       (let* ((base-directory (file-name-directory buffer-file-name))
              (file (let ((file-name-history my/markdown-file-link-history))
                      (prog1 (read-file-name "file: " base-directory)
                        (setq my/markdown-file-link-history
                              file-name-history))))
              (region-description
               (when (region-active-p)
                 (buffer-substring-no-properties (region-beginning)
                                                 (region-end)))))
         (list file
               (or region-description
                   (read-string "description: " (file-name-base file)
                                'my/markdown-file-link-description-history))))))
    (when (and (derived-mode-p 'markdown-ts-mode)
               (my/markdown-ts-point-in-link-p))
      (user-error "Point is already inside a link"))
    (unless buffer-file-name
      (user-error "Save the Markdown buffer before inserting a file link"))
    (let* ((base-directory (file-name-directory buffer-file-name))
           (description (or (org-string-nw-p description)
                            (file-name-base file))))
      (when (region-active-p)
        (delete-region (region-beginning) (region-end))
        (deactivate-mark))
      (insert (my/markdown-link-make-string
               (my/markdown-file-link-relative-path file base-directory)
               description)))))

(with-eval-after-load 'markdown-ts-mode
  (require 'markdown-ts-mode-x)
  (require 'org)
  ;; `ffap-guesser' is not autoloaded; the follow/open dispatcher needs it.
  (require 'ffap)
  (defun my/markdown-ts-editing-setup ()
    "Enable personal Markdown editing helpers in the current buffer."
    (add-hook 'after-change-functions #'my/markdown-ts-refontify-fence nil t)
    (add-hook 'post-self-insert-hook #'my/markdown-ts-expand-code-fence nil t))

  (defun my/markdown-ts-refontify-fence (beg end _old-length)
    "Refontify from BEG after editing a Markdown code fence through END.
Only the flush is scheduled; the actual fontification happens on the
next redisplay, so typing a fence never blocks on refontifying the
rest of the buffer."
    (let ((line-beg (save-excursion
                      (goto-char beg)
                      (line-beginning-position)))
          (line-end (save-excursion
                      (goto-char end)
                      (line-end-position))))
      (when (save-excursion
              (goto-char line-beg)
              (re-search-forward
               "^[ \t]*\\(?:`\\{3,\\}\\|~\\{3,\\}\\)" line-end t))
        (font-lock-flush line-beg))))

  (defun my/markdown-ts-expand-code-fence ()
    "Prompt for a language and complete a newly typed code fence.
Reuses `markdown-ts--insert-code-block', so the language candidates
come from `markdown-ts-code-block-modes' and its companions."
    (when (and (eq last-command-event ?`)
               (eolp)
               (equal (buffer-substring-no-properties
                       (line-beginning-position) (point))
                      "```"))
      (delete-region (line-beginning-position) (point))
      (condition-case nil
          (markdown-ts--insert-code-block ?\`)
        (quit (insert "```")))))


  (defun my/markdown-ts-newline ()
    "Insert a newline, opening the link or file at point when relevant.
In Meow normal state, `my/markdown-ts-open-link-at-point' opens the
Markdown link, bare URL or button at point; when none is there, it asks
`ffap-guesser' for a file name or URL and, when it finds one, prompts
for the file to open with `find-file-at-point'.  Inside a code block,
or when nothing is found, defer to `markdown-ts-newline'.  Continuing
a heading or list item is the job of `my/markdown-ts-new-heading'."
    (interactive)
    (cond
     ((and (fboundp 'meow-normal-mode-p)
           (meow-normal-mode-p)
           (my/markdown-ts-open-link-at-point))
      nil)
     (t
      (markdown-ts-newline))))

  (defun my/markdown-ts-new-heading ()
    "Insert a newline, continuing a Markdown heading or list item.
Inside a code block, or when point starts neither a heading nor a
plain list item, fall back to `markdown-ts-newline'.  On a heading,
break the line and start a new heading of the same level with the
same prefix.  On a plain list item, break the line and start a new
item with the same indentation and bullet, incrementing the number of
an ordered item.  On a heading or item that has no content, delete
the whole line to end it."
    (interactive)
    (save-match-data
      (cond
       ((and (fboundp 'markdown-ts-at-code-block-p)
             (markdown-ts-at-code-block-p))
        (markdown-ts-newline))
       ((save-excursion
          (goto-char (line-beginning-position))
          (re-search-forward my/markdown-heading-regexp
                             (line-end-position) t))
        (let ((prefix  (match-string-no-properties 1))
              (level   (match-string-no-properties 2))
              (content (or (match-string-no-properties 3) "")))
          (if (string-empty-p (string-trim content))
              (delete-region (line-beginning-position) (line-end-position))
            (newline)
            (insert prefix level " "))))
       ((save-excursion
          (goto-char (line-beginning-position))
          (re-search-forward my/markdown-list-item-regexp
                             (line-end-position) t))
        (let ((prefix    (match-string-no-properties 1))
              (marker    (match-string-no-properties 2))
              (number    (match-string-no-properties 3))
              (delimiter (match-string-no-properties 4))
              (content   (match-string-no-properties 5)))
          (if (string-empty-p (string-trim content))
              (delete-region (line-beginning-position) (line-end-position))
            (newline)
            (insert prefix
                    (if number
                        (concat (number-to-string (1+ (string-to-number number)))
                                delimiter)
                      marker)
                    " "))))
       (t
        (markdown-ts-newline)))))

  (defun my/markdown-ts-limit-image-height (source &rest _)
    "Limit the inline previews attached to SOURCE to `my/markdown-image-max-height'.
The width cap that `markdown-ts-mode' computes is preserved, so tall
images do not overflow the window while wide ones still shrink to it."
    (dolist (view (overlay-get source 'markdown-ts-appear-image--views))
      (when-let* ((text (overlay-get view 'after-string))
                  ((stringp text))
                  (position (text-property-not-all 0 (length text) 'display nil text))
                  (image (get-text-property position 'display text))
                  ((imagep image))
                  ((not (equal (image-property image :max-height)
                               my/markdown-image-max-height))))
        (setq text (copy-sequence text)
              image (copy-sequence image))
        (setf (image-property image :max-height) my/markdown-image-max-height)
        (put-text-property position (1+ position) 'display image text)
        (overlay-put view 'after-string text))))

  (defun my/markdown-ts-yank-image (mimetype data)
    "Save image DATA of MIMETYPE and insert a Markdown image link.
TIFF images are converted to PNG for Markdown renderer compatibility."
    (require 'mailcap)
    (unless buffer-file-name
      (user-error "Save the Markdown buffer before yanking an image"))
    (let* ((base-directory (file-name-directory buffer-file-name))
           (default-directory-name
            (or my/markdown-image-default-directory
                (file-name-base buffer-file-name)))
           (directory-name
            (read-string "Image directory: " default-directory-name
                         'my/markdown-image-directory-history))
           (directory (expand-file-name directory-name base-directory))
           (extension
            (if (eq mimetype 'image/tiff)
                "png"
              (let ((extension (mailcap-mime-type-to-extension mimetype)))
                (unless extension
                  (user-error "Unsupported image type: %s" mimetype))
                (symbol-name extension))))
           (basename
            (read-string "Image basename: " nil
                         'my/markdown-image-basename-history))
           (filename (concat basename "." extension))
           (path (expand-file-name filename directory))
           (relative-path (file-relative-name path base-directory)))
      (when (or (string-empty-p basename)
                (member basename '("." ".."))
                (not (equal basename (file-name-nondirectory basename))))
        (user-error "Image basename must be a non-empty file basename"))
      (when (file-exists-p path)
        (user-error "Image already exists: %s" path))

      (when (eq mimetype 'image/tiff)
        (require 'image-converter)
        (let ((image-convert-to-format "png"))
          (setq data (image-convert data mimetype))))
      (make-directory directory t)
      (let ((coding-system-for-write 'emacs-internal))
        (with-temp-file path
          (insert data)))
      (insert "!["
              (string-replace "]" "\\]" (string-replace "\\" "\\\\" basename))
              "]" "("
              (my/markdown-link-escape relative-path)
              ")")))

  (defun my/markdown-ts-yank-media-setup ()
    "Register the Markdown clipboard image handler in the current buffer."
    (require 'mailcap)
    (yank-media-handler "image/.*" #'my/markdown-ts-yank-image))

  (defun my/toggle-markdown-ts-appear-tracking-semantic ()
    "Toggle source tracking for the semantic Markdown element at point.
When `markdown-ts-appear-mode' is inactive, say so and do nothing.
Otherwise stop tracking and restore hidden markup with
`markdown-ts-appear-stop' if the source is currently revealed, or
start it with `markdown-ts-appear-start' if not, echoing the result."
    (interactive)
    (if (markdown-ts-appear--active-p)
        (if (markdown-ts-appear--tracking-p)
            (progn
              (markdown-ts-appear-stop)
              (message "Markdown source tracking: off (markup hidden)"))
          (markdown-ts-appear-start)
          (message "Markdown source tracking: on (source revealed at point)"))
      (message "Markdown source tracking: unavailable (appear mode inactive)")))

  (with-eval-after-load 'markdown-ts-appear-image
    (unless (advice-member-p #'my/markdown-ts-limit-image-height
                             'markdown-ts-appear-image--sync-views)
      (advice-add 'markdown-ts-appear-image--sync-views
                  :after #'my/markdown-ts-limit-image-height)))

  (add-hook 'markdown-ts-mode-hook #'my/markdown-ts-editing-setup)
  (add-hook 'markdown-ts-mode-hook #'my/markdown-ts-yank-media-setup)
  (add-hook 'markdown-ts-mode-hook #'markdown-ts-appear-mode)

  (add-hook 'markdown-ts-mode-hook #'markdown-indent-mode)

  ;;; menu
  (pretty-transient-define-prefix my/markdown-ts-insert-<structure ()
    "Transient markdown block structure menu.

Insert a block structure.  If there is an active region, wrap it;
otherwise insert an empty block and place point inside.

  `  fenced code block (back-tick)
  ~  fenced code block (tilde)
  q  block quote
  d  divider/rule
  t  table
  <  insert <"
    [["Code"
      ("`" "Back-tick code" (markdown-ts--insert-code-block ?`))
      ("~" "Tilde code" (markdown-ts--insert-code-block ?~))]
     ["Block"
      ("q" "Quote" (markdown-ts--insert-block-quote))
      ("d" "Divider" (markdown-ts--insert-divider))
      ("t" "Table" (markdown-ts-table-insert-table))]
     ["Misc"
      ("<" "Insert <" (insert "<"))]]
    [("q" "Quit" transient-quit-one)])

  (pretty-transient-define-prefix my/markdown-ts-insert->structure ()
    "Transient markdown emphasis menu.

Emphasize text with markers.  With an active region the region is
wrapped; otherwise the word at point is wrapped, or a pair of empty
markers is inserted with point between them when there is no word.

  = verbatim ~ code  + strikethrough  _ italic (underscore)
  / italic (asterisk) a bold + italic  e emphasize  > insert >"
    [["Link"
      ("r" "Ref" (call-interactively #'my/markdown-insert-heading-reference))
      ("l" "Normal dwim" (call-interactively #'my/markdown-insert-link-dwim))]
     ["Emphasize"
      ("=" "Verbatim" (markdown-ts-emphasize ?c))
      ("~" "Code" (markdown-ts-emphasize ?c))
      ("+" "Strikethrough" (markdown-ts-emphasize ?s))
      ("_" "Italic (underscore)" (markdown-ts-emphasize ?I))
      ("/" "Italic (asterisk)" (markdown-ts-emphasize ?i))
      ("a" "Bold & Italic" (markdown-ts-emphasize ?a))
      ("e" "Emphasize" (call-interactively #'markdown-ts-emphasize))]
     ["Misc"
      ("t" "Toggle tracking" (my/toggle-markdown-ts-appear-tracking-semantic))
      (">" "Insert >" (insert ">"))]]
    [("q" "Quit" transient-quit-one)])

  (defun my/markdown-ts-insert-structure-key (menu &optional line-start-only)
    "Open structure MENU, or insert the typed character.
MENU opens with an active region or, unless LINE-START-ONLY is non-nil,
in the Meow normal state.  With LINE-START-ONLY, it opens only at the
beginning of a line or right after indentation, because the block
structures in MENU make sense only there.  Otherwise insert the typed
character, so that the major-mode binding never swallows plain typing."
    (interactive
     (list (intern (completing-read
                    "Structure: "
                    '(my/markdown-ts-insert-<structure
                      my/markdown-ts-insert->structure)
                    nil t))
           current-prefix-arg))
    (if (or (region-active-p)
            (and (meow-normal-mode-p)
                 (or (not line-start-only)
                     (save-excursion
                       (skip-chars-backward " \t" (line-beginning-position))
                       (bolp)))))
        (call-interactively menu)
      (self-insert-command 1)))

  (defun my/markdown--heading-title-at (position)
    "Return the title of the heading that starts at POSITION.
Strip the ATX marker and any closing hashes, leaving the visible text."
    (save-excursion
      (goto-char position)
      (let ((line (buffer-substring-no-properties
                   (line-beginning-position) (line-end-position))))
        (if (string-match "\\`#+[ \t]*\\(.*?\\)[ \t]*#*[ \t]*\\'" line)
            (match-string 1 line)
          line))))

  (defun my/markdown--preferred-anchor (title anchors)
    "Return the anchor to link to for heading TITLE among ANCHORS.
Prefer an explicit `{#id}' attribute, then the GitHub slug of TITLE,
and fall back to the first cached anchor."
    (let* ((split (markdown-ts--heading-text-and-id title))
           (explicit (cdr split))
           (github (markdown-ts--slug-github (car split))))
      (or (and explicit (member explicit anchors) explicit)
          (catch 'found
            (dolist (anchor anchors)
              (when (string-match-p
                     (concat "\\`" (regexp-quote github)
                             "\\(?:-[0-9]+\\)?\\'")
                     anchor)
                (throw 'found anchor))))
          (car anchors))))

  (defun my/markdown--heading-reference-candidates ()
    "Return completion candidates for references to headings in this buffer.
Each candidate is a cons of a display string and (ANCHOR . TITLE), in
document order.  A heading that has both a GitHub and a Pandoc slug
appears once, using the anchor returned by
`my/markdown--preferred-anchor'."
    (let ((by-position (make-hash-table :test #'eq))
          (items nil)
          (candidates nil))
      (maphash (lambda (anchor position)
                 (push anchor (gethash position by-position)))
               (markdown-ts--heading-ids))
      (maphash (lambda (position anchors)
                 (push (cons position anchors) items))
               by-position)
      (dolist (item (sort items (lambda (a b) (< (car a) (car b)))))
        (let* ((title (my/markdown--heading-title-at (car item)))
               (anchor (my/markdown--preferred-anchor title (cdr item))))
          (push (cons (format "%s  (#%s)" title anchor)
                      (cons anchor title))
                candidates)))
      (nreverse candidates)))

  (defun my/markdown-insert-heading-reference ()
    "Insert a Markdown link to an existing heading in this buffer.
Read a heading with completion and insert `[TITLE](#ANCHOR)'.  With an
active region, use the region text as the link text instead of the
heading title.  Candidates cover every heading the renderers can jump
to: GitHub slugs, Pandoc slugs, and explicit `{#id}' attributes."
    (interactive)
    (unless (derived-mode-p 'markdown-ts-mode)
      (user-error "Heading references need a Markdown buffer"))
    (let* ((candidates (my/markdown--heading-reference-candidates))
           (display (when candidates
                      (completing-read "Heading reference: " candidates nil t)))
           (entry (cdr (assoc display candidates))))
      (unless entry
        (user-error "This buffer has no headings"))
      (let ((anchor (car entry))
            (title (cdr entry)))
        (if (use-region-p)
            (let ((text (buffer-substring-no-properties
                         (region-beginning) (region-end))))
              (delete-region (region-beginning) (region-end))
              (insert (format "[%s](#%s)" text anchor)))
          (insert (format "[%s](#%s)" title anchor))))))

  ;;; keymaps
  (keymap-binds markdown-ts-mode-map
    ("C-c C-e" . markdown-ts-convert)
    ("C-c C-l" . my/markdown-insert-link-dwim)
    ("C-c C-o" . my/markdown-ts-open-link-at-point)
    (("C-s-y" "C-M-y") . yank-media)
    (("RET" "<return>" "<kp-enter>") . my/markdown-ts-newline)
    (("S-RET" "S-<return>") . my/markdown-ts-new-heading)
    ("M-K" . markdown-ts-move-subtree-up)
    ("M-J" . markdown-ts-move-subtree-down)
    ("M-H" . markdown-ts-promote)
    ("M-L" . markdown-ts-demote)
    ("<" . (lambda ()
             (interactive)
             (my/markdown-ts-insert-structure-key
              'my/markdown-ts-insert-<structure t)))
    (">" . (lambda ()
             (interactive)
             (my/markdown-ts-insert-structure-key
              'my/markdown-ts-insert->structure)))))

(provide 'init-markdown)
;;; init-markdown.el ends here
