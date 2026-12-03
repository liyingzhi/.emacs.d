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

(autoload 'markdown-ts-mode "markdown-ts-mode" nil t)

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

(with-eval-after-load 'markdown-ts-mode
  (defun markdown-link--escape-text (s)
    "Escape S for use as Markdown link text.
A backslash is prepended before each of [, ], <, > and \\ so that
they are literal in the link text."
    (replace-regexp-in-string "[][\\<>]" "\\\\\\&" s))

  (defun markdown-link-escape (link)
    "Escape LINK for use as a Markdown link destination.
If LINK contains spaces, parentheses, or angle brackets, wrap it in
angle brackets and percent-encode its embedded < and >.  Otherwise
return LINK unchanged."
    (if (string-match-p "[ ()<>]" link)
        (concat "<"
                (replace-regexp-in-string "<" "%3C"
                                          (replace-regexp-in-string ">" "%3E" link))
                ">")
      link))

  (defun markdown-link-make-string (link &optional description)
    "Build a Markdown link string from LINK and, optionally, DESCRIPTION.
LINK is escaped with `markdown-link-escape' and used as the URL.
If DESCRIPTION is a non-empty string, it is escaped with
`markdown-link--escape-text' and used as the link text; otherwise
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
                (markdown-link--escape-text description)
                (markdown-link-escape link)))
       (t
        ;; Org 的 [[link]] 在 Markdown 里最接近的是 [link](link)
        (format "[%s](%s)"
                (markdown-link--escape-text link)
                (markdown-link-escape link))))))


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

  (defun my/markdown-ts-follow-url (url)
    "Open URL with whichever back end suits it.
Same dispatch as `markdown-ts--make-link-button': a \`#' fragment jumps
to the matching heading, \"mailto:\" goes to `url-mail-command', any
other URI scheme goes to `browse-url' (and thus
`browse-url-browser-function'), and a local path is opened with
`find-file'.  A relative path that does not exist signals an error
instead of creating a file."
    (let ((url (if (fboundp 'markdown-ts--unbracket-destination)
                   (markdown-ts--unbracket-destination url)
                 url)))
      (cond
       ((string-prefix-p "#" url)
        (if (fboundp 'markdown-ts--follow-fragment)
            (markdown-ts--follow-fragment (substring url 1))
          (user-error "Fragment links require `markdown-ts-mode'")))
       ((string-match-p "\\`mailto:" url)
        (require 'url-vars)
        (funcall url-mail-command (replace-regexp-in-string "\\`mailto:" "" url)))
       ((string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" url)
        (browse-url url))
       ((file-exists-p url)
        (find-file url))
       (t (user-error "No such file: %s" url)))))

  (defun my/markdown-ts-open-link-at-point (&optional pos)
    "Open the Markdown link or address at POS with the matching back end.
Return non-nil when something was opened, nil when POS is not on a link.
Prefers the button `markdown-ts-mode' installed during fontification and
otherwise resolves the destination from the parse tree, so it also works
inside the markup hidden by `markdown-ts-appear-mode'."
    (interactive (list (point)))
    (let ((pos (or pos (point))))
      (or (and-let* ((button (button-at pos)))
            (button-activate button) t)
          (and-let* ((link (my/markdown-ts-link-at-point pos))
                     (url (my/markdown-ts-link-url link)))
            (my/markdown-ts-follow-url url) t)
          (and-let* ((url (my/markdown-ts-bare-url-at pos)))
            (my/markdown-ts-follow-url url) t))))

  (defun ar/markdown-insert-link-dwim ()
    "Insert a Markdown link, inferring the URL and description where possible.

- If the region is active, point is not inside a link, and the top
  of the kill ring holds an HTTP(S) URL, replace the region with a
  link whose description is the region text and whose target is
  that URL.
- Otherwise, if the top of the kill ring holds an HTTP(S) URL and
  point is not inside a link, insert a link to that URL.  Its
  description is prompted for, defaulting to the <title> of the
  fetched page.
- In all other cases, fall back to `my/markdown-insert-file-link',
  which reads a description and a file and inserts a relative file
  link.  Note that it signals an error when point is already inside a
  link, rather than nesting links."
    (interactive)
    (let* ((point-in-link (when (derived-mode-p 'markdown-ts-mode)
                            (my/markdown-ts-point-in-link-p)))
           (clipboard-url (when (and kill-ring (string-match-p "^http" (current-kill 0)))
                            (current-kill 0)))
           (region-content (when (region-active-p)
                             (buffer-substring-no-properties (region-beginning)
                                                             (region-end)))))
      (cond ((and region-content clipboard-url (not point-in-link))
             (delete-region (region-beginning) (region-end))
             (insert (markdown-link-make-string clipboard-url region-content)))
            ((and clipboard-url (not point-in-link))
             (insert (markdown-link-make-string
                      clipboard-url
                      (read-string "title: "
                                   (with-current-buffer (url-retrieve-synchronously clipboard-url)
                                     (dom-text (car
                                                (dom-by-tag (libxml-parse-html-region
                                                             (point-min)
                                                             (point-max))
                                                            'title))))))))
            (t (call-interactively 'my/markdown-insert-file-link)))))

  (defvar my/markdown-file-link-history nil
    "History of files read by `my/markdown-insert-file-link'.")

  (defvar my/markdown-file-link-description-history nil
    "History of link descriptions read by `my/markdown-insert-file-link'.")

  (defun my/markdown-file-link-relative-path (file base-directory)
    "Return the link destination for FILE relative to BASE-DIRECTORY.
Files under BASE-DIRECTORY become relative paths; anything else keeps
its absolute path.  Characters that would break the link syntax are
percent-encoded, as `my/markdown-ts-yank-image' does."
    (require 'url-util)
    (let ((path (if (file-in-directory-p file base-directory)
                    (file-relative-name file base-directory)
                  file)))
      (replace-regexp-in-string
       (rx (or control (any " %?#()<>\"\\[]")))
       #'url-hexify-string path t t)))

  (defun my/markdown-insert-file-link (description)
    "Insert a Markdown file link, reading DESCRIPTION and then a file.
Like `org-insert-link', but the destination is always a file and is
written relative to the directory of the current file (absolute when
the file lives outside it).  DESCRIPTION may be empty, in which case
the basename of the file is used as the link text; an active region
supplies it instead.  Signal an error when point is already inside a
link, so that links are never nested."
    (interactive
     (list (if (region-active-p)
               (buffer-substring-no-properties (region-beginning) (region-end))
             (read-string "description: " nil
                          'my/markdown-file-link-description-history))))
    (when (and (derived-mode-p 'markdown-ts-mode)
               (my/markdown-ts-point-in-link-p))
      (user-error "Point is already inside a link"))
    (unless buffer-file-name
      (user-error "Save the Markdown buffer before inserting a file link"))
    (let* ((base-directory (file-name-directory buffer-file-name))
           (file (let ((file-name-history my/markdown-file-link-history))
                   (prog1 (read-file-name "file: " base-directory)
                     (setq my/markdown-file-link-history file-name-history))))
           (description (or (org-string-nw-p description)
                            (file-name-base file))))
      (when (region-active-p)
        (delete-region (region-beginning) (region-end))
        (deactivate-mark))
      (insert (markdown-link-make-string
               (my/markdown-file-link-relative-path file base-directory)
               description)))))

(with-eval-after-load 'markdown-ts-mode
  (require 'markdown-ts-mode-x)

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

  (put 'my/markdown-image-default-directory 'safe-local-variable
       #'string-or-null-p)

  (defun my/markdown-ts-editing-setup ()
    "Enable personal Markdown editing helpers in the current buffer."
    (add-hook 'after-change-functions #'my/markdown-ts-refontify-fence nil t)
    (add-hook 'post-self-insert-hook #'my/markdown-ts-expand-code-fence nil t))

  (defun my/markdown-ts-refontify-fence (beg end _old-length)
    "Refontify from BEG after editing a Markdown code fence through END."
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
        (font-lock-flush line-beg (point-max))
        (font-lock-ensure line-beg (point-max)))))

  (defun my/markdown-ts-expand-code-fence ()
    "Prompt for a language and complete a newly typed code fence."
    (when (and (eq last-command-event ?`)
               (eolp)
               (equal (buffer-substring-no-properties
                       (line-beginning-position) (point))
                      "```"))
      (delete-region (line-beginning-position) (point))
      (condition-case nil
          (let ((language
                 (completing-read "Language: "
                                  (my/markdown-ts-code-languages)
                                  nil nil nil
                                  'markdown-ts-language-history)))
            (insert "```" language "\n\n```")
            (forward-line -1))
        (quit (insert "```")))))

  (defun my/markdown-ts-code-languages ()
    "Return known language names for Markdown fenced code blocks."
    (let (languages)
      (dolist (mapping (append (and (boundp 'markdown-ts-code-block-modes)
                                    markdown-ts-code-block-modes)
                               (and (boundp 'markdown-code-lang-modes)
                                    markdown-code-lang-modes)))
        (push (format "%s" (car mapping)) languages))
      (dolist (mapping auto-mode-alist)
        (when (and (symbolp (cdr mapping))
                   (string-suffix-p "-ts-mode" (symbol-name (cdr mapping))))
          (push (string-remove-suffix "-ts-mode" (symbol-name (cdr mapping)))
                languages)))
      (dolist (mapping major-mode-remap-alist)
        (dolist (mode (list (car mapping) (cdr mapping)))
          (when (symbolp mode)
            (push (string-remove-suffix
                   "-ts" (string-remove-suffix "-mode" (symbol-name mode)))
                  languages))))
      (sort (delete-dups languages) #'string<)))


  (defun my/markdown-ts-newline ()
    "Insert a newline, continuing a Markdown list item when relevant.
In Meow normal state, when point is on a Markdown link or address, open
it instead: `my/markdown-ts-open-link-at-point' dispatches to the back
end matching the destination (browser, file, heading fragment or mail),
falling back to `goto-address-at-point' for addresses only
`goto-address-mode' knows about.  Inside a code block, or when point is
not on a plain list item, defer to `markdown-ts-newline'.  Otherwise
break the line and start a new item with the same indentation and
bullet, incrementing the number of an ordered item.  On an item that
has no content, delete the whole line to end the list."
    (interactive)
    (cond
     ((and (meow-normal-mode-p) (my/markdown-ts-open-link-at-point))
      nil)
     ((and (meow-normal-mode-p) (meow-smart-enter-goto-address-status))
      (call-interactively #'goto-address-at-point))
     (t
      (font-lock-ensure (line-beginning-position) (line-end-position))
      (if (or (and (fboundp 'markdown-ts-at-code-block-p)
                   (markdown-ts-at-code-block-p))
              (not (save-excursion
                     (goto-char (line-beginning-position))
                     (re-search-forward my/markdown-list-item-regexp
                                        (line-end-position) t))))
          (markdown-ts-newline)
        (let ((prefix (match-string-no-properties 1))
              (marker (match-string-no-properties 2))
              (number (match-string-no-properties 3))
              (delimiter (match-string-no-properties 4))
              (content (match-string-no-properties 5)))
          (if (string-empty-p (string-trim content))
              (delete-region (line-beginning-position) (line-end-position))
            (newline)
            (insert prefix
                    (if number
                        (concat (number-to-string (1+ (string-to-number number)))
                                delimiter)
                      marker)
                    " ")))))))

  (defun my/markdown-ts-new-heading ()
    "Insert a newline, continuing a Markdown heading when relevant. ..."
    (interactive)
    (font-lock-ensure (line-beginning-position) (line-end-position))
    (save-match-data
      (let ((on-heading
             (save-excursion
               (goto-char (line-beginning-position))
               (re-search-forward my/markdown-heading-regexp
                                  (line-end-position) t))))
        (if (or (and (fboundp 'markdown-ts-at-code-block-p)
                     (markdown-ts-at-code-block-p))
                (not on-heading))
            (markdown-ts-newline)
          (let ((prefix  (match-string-no-properties 1))
                (level   (match-string-no-properties 2))
                (content (or (match-string-no-properties 3) "")))
            (if (string-empty-p (string-trim content))
                (delete-region (line-beginning-position) (line-end-position))
              (goto-char (line-end-position))
              (newline)
              (insert prefix level " ")))))))

  (defun my/markdown-ts-limit-image-height (source &rest _)
    "Limit previews for SOURCE to eight character heights without a width cap."
    (dolist (view (overlay-get source 'markdown-ts-appear-image--views))
      (let* ((text (overlay-get view 'after-string))
             (position (text-property-not-all 0 (length text) 'display nil text))
             (image (get-text-property position 'display text))
             (height '(8 . ch)))
        (unless (and (not (plist-member (cdr image) :max-width))
                     (equal (image-property image :max-height) height))
          (setq text (copy-sequence text)
                image (copy-sequence image))
          (setf (image-property image :max-width) nil
                (image-property image :max-height) height)
          (put-text-property position (1+ position) 'display image text)
          (overlay-put view 'after-string text)))))

  (defun my/markdown-ts-yank-image (mimetype data)
    "Save image DATA of MIMETYPE and insert a Markdown image link.
Convert TIFF images to PNG for Markdown renderer compatibility."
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
              (symbol-name (mailcap-mime-type-to-extension mimetype))))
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
              (replace-regexp-in-string
               (rx (or control (any " %?#()<>\"\\[]")))
               #'url-hexify-string relative-path t t)
              ")")))

  (defun my/markdown-ts-yank-media-setup ()
    "Register the Markdown clipboard image handler."
    (require 'mailcap)
    (require 'url-util)
    (require 'yank-media)
    (setq-local yank-media-preferred-types
                (append yank-media-preferred-types
                        (unless (memq 'image/tiff yank-media-preferred-types)
                          '(image/tiff))))
    (yank-media-handler "image/.*" #'my/markdown-ts-yank-image))

  (defun my/toggle-markdown-ts-appear-tracking-semantic ()
    "Toggle source tracking for the semantic Markdown element at point.
Only acts when `markdown-ts-appear-mode' is active.  Stops tracking
and restores hidden markup with `markdown-ts-appear-stop' when
`markdown-ts-appear--update' is in `post-command-hook'; otherwise
starts it with `markdown-ts-appear-start'."
    (interactive)
    (when markdown-ts-appear-mode (if (memq #'markdown-ts-appear--update post-command-hook)
                                      (markdown-ts-appear-stop)
                                    (markdown-ts-appear-start))))

  (advice-add 'markdown-ts-appear-image--sync-views
              :after #'my/markdown-ts-limit-image-height)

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

Emphasize text with markers.  If there is an active region, wrap it;
otherwise insert marker pairs and place point between.

  = verbatim  ~ code  + strikethrough
  _ underline  / italic  a bold + italic
  e emphasize  > insert >"
    [
     ["Emphasize"
      ("=" "Verbatim" (markdown-ts-emphasize ?c))
      ("~" "Code" (markdown-ts-emphasize ?c))
      ("+" "Delete" (markdown-ts-emphasize ?s))
      ("_" "Underline" (markdown-ts-emphasize ?I))
      ("/" "Italic" (markdown-ts-emphasize ?i))
      ("a" "Bold & Italic" (markdown-ts-emphasize ?a))
      ("e" "Emphasize" markdown-ts-emphasize)]
     ["Misc"
      ("t" "Toggle tracking" (my/toggle-markdown-ts-appear-tracking-semantic))
      (">" "Insert >" (insert ">"))]]
    [("q" "Quit" transient-quit-one)])

  ;;; keymaps
  (keymap-binds markdown-ts-mode-map
    ("C-c C-e" . markdown-ts-convert)
    ("C-c C-l" . ar/markdown-insert-link-dwim)
    ("M-L" . my/markdown-ts-newline)
    ("RET" . my/markdown-ts-newline)
    ("M-K" . markdown-ts-move-subtree-up)
    ("M-J" . markdown-ts-move-subtree-down)
    ("M-H" . markdown-ts-demote)
    ("M-L" . markdown-ts-promote)
    ("RET" . my/markdown-ts-newline)
    ("<return>" . my/markdown-ts-newline)
    ("<kp-enter>" . my/markdown-ts-newline)
    (("S-RET" "S-<return>") . (lambda ()
                                "Insert markdown template."
                                (interactive)
                                (if (markdown-ts--heading-at-point)
                                    (my/markdown-ts-new-heading)
                                  (my/markdown-ts-newline))))
    (("C-s-y" "C-M-y") . yank-media)
    ("<" . (lambda ()
             "Insert markdown template."
             (interactive)
             (if (or (region-active-p) (looking-back "^\s*" (line-beginning-position)))
                 (call-interactively #'my/markdown-ts-insert-<structure)
               (self-insert-command 1))))
    (">" . my/markdown-ts-insert->structure)))

(provide 'init-markdown)
;;; init-markdown.el ends here
