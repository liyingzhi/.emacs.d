;;; init-org.el --- init about org mode some config  -*- lexical-binding: t; -*-

;; Copyright (C) 2022

;; Author:  <lizqwerscott@gmail.com>

;;; Commentary:

;;; Code:
(require 'org)
;;; Base Org
(require 'lib-org)

(setopt org-default-notes-file "~/Documents/Org/index.org")

(setopt org-tags-column -80
        org-log-done 'time
        org-catch-invisible-edits 'smart
        org-startup-indented t
        org-startup-folded 'show2levels
        org-pretty-entities nil
        org-hide-emphasis-markers t
        org-link-keep-stored-after-insertion t)

(setopt org-enforce-todo-dependencies t
        org-treat-insert-todo-heading-as-state-change t
        org-log-into-drawer t)

(setopt org-todo-keywords
        '((sequence "TODO(t)" "DOING(i)" "HANGUP(h)" "|" "DONE(d)" "CANCEL(c)")
          (sequence "⚑(T)" "🏴(I)" "❓(H)" "|" "✔(D)" "✘(C)")
          (sequence "TODO(t)" "NEXT(n)" "|" "DONE(d!/!)")
          (sequence "PROJECT(p)" "|" "DONE(d!/!)" "CANCELLED(c/!)")
          (sequence "WAITING(w/!)" "DELEGATED(e!)" "HOLD(h)" "|" "CANCELLED(c/!)")
          (sequence "RUNNING(r)" "READY(y)" "|" "DONE(d)" "CANCEL(c)")))
;; (setopt org-todo-keywords
;;       '((sequence "TODO(t!)" "WAIT(w@/!)" "|" "DONE(d@/!)" "CANCEL(c@/!)")
;;         (sequence "REPORT(r!)" "BUG(b@/!)" "|" "FIXED(f@/!)")))

(setopt org-priority-lowest ?D)

;;; org process task status
;; Based on
;; https://sachachua.com/blog/2026/12/update-task-status-when-process-is-finished/
(defun my/org-wait-for-process (pid)
  "Set the current task to RUNNING, then to READY when PID finishes.
PID is a numeric process ID.  When called interactively, prompt for
a system process to monitor."
  (interactive
   (list (consult--read
          (mapcar (lambda (pid)
                    (cons (format "%s %s" pid
                                  (or (alist-get 'args (process-attributes pid))
                                      ""))
                          pid))
                  (list-system-processes))
          :prompt "Process: "
          :lookup #'consult--lookup-cdr)))
  (save-window-excursion
    (when (derived-mode-p 'org-agenda-mode)
      (org-agenda-switch-to))
    (unless (derived-mode-p 'org-mode)
      (user-error "Not in an Org entry"))
    (unless (buffer-file-name)
      (user-error "Org entry is not visiting a file"))
    (let* ((id (concat "id:" (org-id-get (point) t)))
           (title (org-entry-get (point) "ITEM")))
      (org-todo "RUNNING")
      (save-buffer)
      (make-process
       :name (format "org-wait-%s" pid)
       :command (list "waitpid" (number-to-string pid))
       :sentinel (lambda (process _event)
                   (when (memq (process-status process) '(exit signal))
                     (save-window-excursion
                       (org-link-open-from-string id)
                       (org-todo "READY")
                       (save-buffer))
                     (if sys/linuxp
                         (notifications-notify
                          :title (format "Ready: %s" title))
                       (message "Ready: %s" title))))))))

;;; org-file-apps

;; Configure default app for external file types (PDF, video, etc.)
(add-to-list 'org-file-apps-gnu
             (cons user/extern-open-regexp
                   (format "%s %%s" user/extern-open-command)))

;;; org link preview

;; `org-link-preview', `org-link-preview-region', `org-toggle-buffer-link-preview'
;; `org-link-preview-overlays' start from org-version >= org-9.8
(if (version< org-version "9.8-pre")
    (progn
      (defalias #'org-toggle-buffer-link-preview #'org-toggle-inline-images)
      (defvaralias 'org-link-preview-overlays 'org-inline-image-overlays))

  (defun org-toggle-buffer-link-preview ()
    "Toggle buffer link preview."
    (interactive)
    (if org-link-preview-overlays
        (org-link-preview-clear)
      (org-link-preview-region t)))

  ;; display link previews in the accessible portion of the buffer.
  ;; With numeric prefix ARG 11, do the same, but include links with descriptions.
  (with-hook org-mode
    (org-unmodified
     (when org-startup-with-inline-images (org-link-preview '(11))))))

;;; org latex preview
(setopt org-format-latex-options (plist-put org-format-latex-options :scale user/org-format-latex-options-scale))

(unless user/org-latex-preview-feature
  (setopt org-preview-latex-process-alist
          '((xelatex :programs
                     ("xelatex" "dvisvgm")
                     :description "xdv > svg"
                     :message "you need to install the programs: xelatex and dvisvgm."
                     :use-xcolor t
                     :image-input-type "xdv"
                     :image-output-type "svg"
                     :image-size-adjust (1.5 . 1.2)
                     :latex-compiler
                     ("xelatex -no-pdf -interaction nonstopmode -shell-escape -output-directory %o %f")
                     :image-converter
                     ("dvisvgm %f -e -n -b min -c %S -o %O")))
          org-preview-latex-default-process 'xelatex))

(setopt org-latex-src-block-backend 'minted
        ;; org-latex-src-block-backend 'minted ;; ‘org-latex-listings’ is obsolete since 9.6; use ‘org-latex-src-block-backend’ instead.
        org-latex-minted-options '(("breaklines")
                                   ("linenos")
                                   ("frame" "lines")
                                   ("bgcolor" "lightgray")
                                   ("numbersep=" "5pt")
                                   ("fontsize=" "\\small"))

        org-latex-packages-alist '(;; hook right arrow with text above and below
                                   ;; https://tex.stackexchange.com/questions/186896/xhookrightarrow-and-xmapsto
                                   ("" "svg"         t)
                                   ("" "svg-extract" t)

                                   ("" "mathtools"   t)
                                   ("" "amsmath"     t)
                                   ("" "amssymb"     t)

                                   ;; for mapsfrom
                                   ;; see: https://tex.stackexchange.com/questions/26508/left-version-of-mapsto
                                   ("" "stmaryrd"    t)
                                   ("" "mathrsfs"    t)
                                   ("" "tikz"        t)
                                   ("" "tikz-cd"     t)
                                   ;; see https://castel.dev/post/lecture-notes-2/
                                   ("" "import"      t)
                                   ("" "xifthen"     t)
                                   ("" "pdfpages"    t)
                                   ("" "transparent" t)
                                   ("cache=true,cachedir=mint-build/_minted-cache,outputdir=build" "minted"      t)
                                   ;; algorithm
                                   ;; https://tex.stackexchange.com/questions/229355/algorithm-algorithmic-algorithmicx-algorithm2e-algpseudocode-confused
                                   ("ruled,linesnumbered" "algorithm2e" t)
                                   ;; You should not load the algorithm2e, algcompatible, algorithmic packages if you have already loaded algpseudocode.
                                   ;; ("" "algpseudocode" t)
                                   ;; for chinese preview
                                   ("UTF8" "ctex"    t))
        ;; `arev' and `arevmath' is font packages
        org-format-latex-header
        (string-join
         '("\\documentclass{ctexart}"
           "\\usepackage[usenames]{color}"
           "\\setCJKmainfont{LXGW WenKai}"
           "\\setmainfont{PragmataPro}"
           "\[DEFAULT-PACKAGES]"
           "\[PACKAGES]"
           "\\usepackage{arev}"
           "\\usepackage{arevmath}"
           "\\pagestyle{empty}             % do not remove"
           "% The settings below are copied from fullpage.sty"
           "\\setlength{\\textwidth}{\\paperwidth}"
           "\\addtolength{\\textwidth}{-3cm}"
           "\\setlength{\\oddsidemargin}{1.5cm}"
           "\\addtolength{\\oddsidemargin}{-2.54cm}"
           "\\setlength{\\evensidemargin}{\\oddsidemargin}"
           "\\setlength{\\textheight}{\\paperheight}"
           "\\addtolength{\\textheight}{-\\headheight}"
           "\\addtolength{\\textheight}{-\\headsep}"
           "\\addtolength{\\textheight}{-\\footskip}"
           "\\addtolength{\\textheight}{-3cm}"
           "\\setlength{\\topmargin}{1.5cm}"
           "\\addtolength{\\topmargin}{-2.54cm}")))

(add-hook 'org-mode-hook #'org-cdlatex-mode)

(keymap-sets org-mode-map '(("$" . math-delimiters-insert)))

;; Add new template
(add-list-to-list 'org-structure-template-alist
                  '(("n" . "sidenote")
                    ("T" . "typeit")
                    ("!" . "alert")
                    ("L" . "lead")))
;; yank
(with-eval-after-load 'yank-media
  (add-to-list 'yank-media-preferred-types 'image/tiff))

;;; face and font

;; (defun my/face-with-inherited-foreground (face-name &optional others)
;;   "Return a face spec for FACE-NAME with bold and inherited foreground.
;; OTHERS is a plist of additional face attributes to merge.

;; This function creates a face specification that inherits from FACE-NAME
;; but adds bold weight and ensures the foreground color is inherited
;; from FACE-NAME's parent face."
;;   `(,face-name ((t (:inherit bold :foreground ,(face-foreground face-name nil t) ,@others)))))

;; (let* ((variable-tuple
;;         (cond ((x-list-fonts "LXGW WenKai")         '(:font "LXGW WenKai"))
;;               ((x-list-fonts "Source Sans Pro") '(:font "Source Sans Pro"))
;;               (nil (warn "Cannot find a Sans Serif Font.  Install Source Sans Pro.")))))
;;   (custom-theme-set-faces
;;    'user
;;    (my/face-with-inherited-foreground 'org-level-1 `(,@variable-tuple :height 1.25))
;;    (my/face-with-inherited-foreground 'org-level-2 `(,@variable-tuple :height 1.1))
;;    (my/face-with-inherited-foreground 'org-level-3 variable-tuple)
;;    (my/face-with-inherited-foreground 'org-level-4 variable-tuple)
;;    (my/face-with-inherited-foreground 'org-level-5 variable-tuple)
;;    (my/face-with-inherited-foreground 'org-level-6 variable-tuple)
;;    (my/face-with-inherited-foreground 'org-level-7 variable-tuple)
;;    (my/face-with-inherited-foreground 'org-level-8 variable-tuple)
;;    (my/face-with-inherited-foreground 'org-document-title `(,@variable-tuple :height 1.5 :underline nil))))

;; (custom-theme-set-faces
;;  'user
;;  `(variable-pitch ((t (:family "LXGW WenKai" :height ,(round (* 1.2 user/font-size)) :weight thin))))
;;  `(fixed-pitch ((t ( :family "MonoLisa Lucius" :height ,user/font-size))))
;;  `(modus-themes-fixed-pitch ((t ( :family "MonoLisa Lucius" :height ,user/font-size)))))

;; (custom-theme-set-faces
;;  'user
;;  '(org-document-info ((t (:foreground "dark orange"))))
;;  '(org-document-info-keyword ((t (:inherit (shadow fixed-pitch)))))
;;  '(org-indent ((t (:inherit (org-hide fixed-pitch)))))
;;  '(org-link ((t (:foreground "royal blue" :underline t))))
;;  '(org-tag ((t (:inherit (shadow fixed-pitch) :weight bold :height 0.8)))))

;; (add-hook 'org-mode-hook #'variable-pitch-mode)

;;; org export
;; Generic Org Export Settings
(with-eval-after-load 'org
  (setopt org-export-with-drawers nil
          org-export-with-todo-keywords nil
          org-export-with-toc nil
          org-export-with-smart-quotes t
          org-export-date-timestamp-format "%e %B %Y"))

(require 'ox-org)

;; LaTeX PDF Export settings

(with-eval-after-load 'ox-latex

  ;; (when user/org-latex-preview-feature
  ;;   ;; stop Precompile the preamble during export
  ;;   (setq org-latex-precompile nil))

  (add-list-to-list
   'org-latex-classes
   (let ((filename (expand-file-name "config/template/org-latex-class.el" user-emacs-directory)))
     (when (file-exists-p filename)
       (with-temp-buffer
         (insert-file-contents filename)
         (read (current-buffer)))))))

;; Multiple LaTeX passes for bibliographies
(setopt org-latex-pdf-process '("%latex -interaction nonstopmode -output-directory %o %f"
                                "%bib %b"
                                "%latex -shell-escape -interaction nonstopmode -output-directory %o %f"
                                "%latex -shell-escape -interaction nonstopmode -output-directory %o %f")
        org-latex-compiler "xelatex")

;; Clean temporary files after export
(setopt org-latex-logfiles-extensions
        (quote ("lof" "lot" "tex~" "aux" "idx" "log" "out"
                "toc" "nav" "snm" "vrb" "dvi" "fdb_latexmk"
                "blg" "brf" "fls" "entoc" "ps" "spl" "bbl"
                "tex" "bcf")))

(with-eval-after-load 'ox
  (require 'ox-hugo)
  (setopt org-hugo-base-dir
          (file-truename user/org-hugo-base-dir-path)
          org-hugo-front-matter-format "yaml"
          org-hugo-auto-set-lastmod t)
  (add-to-list 'org-hugo-special-block-type-properties
               '("sidenote" . (:trim-pre t :trim-post t))))

(with-eval-after-load 'ox
  (require 'ox-reveal)
  (setopt org-reveal-root "https://cdn.jsdelivr.net/npm/reveal.js"))

(with-eval-after-load 'ox
  (require 'ox-epub))

(with-eval-after-load 'ox
  (require 'ox-gemini))

;; export html
(setopt org-html-validation-link nil)

;; Ref: http://yummymelon.com/devnull/beautifying-org-html-export.html
(with-eval-after-load 'ox-html
  (setq org-html-head-extra (with-temp-buffer
                              (insert-file-contents
                               (expand-file-name "config/template/cc-org-html.css"
                                                 user-emacs-directory))
                              (format "<style>\n%s\n</style>" (buffer-string)))))

;;; Org babel
(org-babel-do-load-languages
 'org-babel-load-languages
 '((emacs-lisp . t)
   (C . t)
   (python . t)
   (latex . t)
   (shell . t)
   (dot . t)))

(setopt org-confirm-babel-evaluate
        (lambda (&optional _ _)
          (let* ((context (org-element-context))
                 (parameters (org-element-property :parameters context)))
            ;; check if exist :eval yes
            (if parameters
                (not (string-match-p ":eval +yes" parameters))
              t))))

;;; UI

;; Make invisible parts of Org elements appear visible
(add-hook 'org-mode-hook 'org-appear-mode)

(if user/org-latex-preview-feature
    (progn
      ;; for latex-preview enhanced branch
      ;;================start===================
      (require 'org-latex-preview)

      ;; Note: The org-latex-preview feature version has known issues:
      ;; - LaTeX export
      ;; - Hugo markdown export
      ;; When exporting, use the built-in Org version instead.

      ;; (with-temp-buffer
      ;;   (insert
      ;;    (with-current-buffer (car (find-function-noselect 'org-html-format-latex))
      ;;      (goto-char (cdr (find-function-noselect 'org-html-format-latex)))
      ;;      (let ((start (point)))
      ;;        (forward-sexp)
      ;;        (buffer-substring start (point)))))
      ;;   (eval-buffer))

      ;; (byte-compile-file "/home/ii/github/igc_emacs/.emacs.igc.d/straight/repos/org/lisp/org-compat.el")
      ;; (load "/home/ii/github/igc_emacs/.emacs.igc.d/straight/repos/org/lisp/org-compat.elc")

      (plist-put org-latex-preview-appearance-options
                 :page-width 0.8)
      (add-hook 'org-mode-hook 'org-latex-preview-mode)
      (setopt org-latex-preview-mode-display-live t)
      (setopt org-latex-preview-mode-update-delay 0.25)
      ;;================end===================
      )
  ;; for emacs built-in org show raw latex fragments when at preview point
  ;;================start===================
  (if (not user/org-latex-preview-with-RaTex)
      (add-hook 'org-mode-hook 'org-fragtog-mode)
    (require 'ratex)
    (add-hook 'latex-mode-hook #'ratex-mode)
    (add-hook 'LaTeX-mode-hook #'ratex-mode)
    (add-hook 'org-mode-hook #'ratex-mode)
    (add-hook 'markdown-ts-mode-hook #'ratex-mode))
  ;;================end===================
  )

;; 中文标记隐藏空格
(unless sys/macp
  (font-lock-add-keywords 'org-mode
                          '(("\\cc\\( \\)[/+*_=~][^a-zA-Z0-9/+*_=~\n]+?[/+*_=~]\\( \\)?\\cc?"
                             (1 (prog1 () (put-text-property (match-beginning 1) (match-end 1) 'invisible t))))
                            ("\\cc?\\( \\)?[/+*_=~][^a-zA-Z0-9/+*_=~\n]+?[/+*_=~]\\( \\)\\cc"
                             (2 (prog1 () (put-text-property (match-beginning 2) (match-end 2) 'invisible t)))))
                          'append))

(autoload #'org-tidy-toggle "org-tidy" nil t)
(add-hook 'org-mode-hook #'org-tidy-mode)

(with-eval-after-load 'org-superstar
  (add-list-to-list 'org-superstar-todo-bullet-alist
                    '(("TODO"   . ?☐)
                      ("DOING"  . ?▶)
                      ("HANGUP" . ?⏸)
                      ("CANCEL" . ?✖)
                      ("NEXT"   . ?➡))))

(setopt org-superstar-special-todo-items t)
(add-hook 'org-mode-hook (lambda () (org-superstar-mode 1)))

;; Make verbatim with highlight text background.
;; (add-to-list 'org-emphasis-alist
;;              '("=" (:background "#fef7ca")))
;; Make deletion(obsolote) text foreground with dark gray.
;; (add-to-list 'org-emphasis-alist
;;            '("+" (:foreground "dark gray"
;;                   :strike-through t)))
;; Make code style around with box.
;; (add-to-list 'org-emphasis-alist
;;              '("~" (:box (:line-width 1
;;                                       :color "grey75"
;;                                       :style released-button))))

(setopt org-fancy-priorities-list
        '((?A . "⚡")
          (?B . "B")
          (?C . "C")
          (?D . "☕")))

(add-hook 'org-mode-hook #'org-fancy-priorities-mode)

(add-hook 'org-mode-hook
          #'visual-line-mode)

(add-hook 'org-mode-hook
          #'org-modern-indent-mode 90)

;; count word
;; (with-hook org-mode
;;   (when (buffer-file-name)
;;     (org-count-words-mode)))

;; disable org-count-words-mode for capture narrow buffer
;; (advice-add #'org-count-words-update-buffer-count
;;             :before (lambda (_ &rest _)
;;                       (when-let* ((name (buffer-name))
;;                                   ((or (string-match-p "\\*Capture\\*" name)
;;                                        (string-match-p "^CAPTURE-.*" name))))
;;                         (org-count-words-mode -1))))

;; pangu-spacing
;; (add-hooks '(markdown-ts-mode org-mode)
;;            #'pangu-spacing-mode)

;; (setopt pangu-spacing-real-insert-separtor t)

;;; org rich yank

(require 'org-rich-yank)
(defun my-org-rich-yank-format-paste (language contents link)
  "Based on `org-rich-yank--format-paste-default'."
  (format "#+BEGIN_SRC %s\n%s\n#+END_SRC\n#+comment: %s"
          language
          (org-rich-yank--trim-nl contents)
          link))
(customize-set-variable 'org-rich-yank-format-paste #'my-org-rich-yank-format-paste)

(defun org-rich-yank-with-media (&optional noselect)
  "Yank content from the clipboard into an Org source block.
If the clipboard contains an image, insert it as an attachment via
`yank-media' instead; otherwise yank it as an Org source block via
`org-rich-yank'.
Optional argument NOSELECT non-nil (interactively, with a prefix
argument) means to skip auto-selecting the best MIME type when
yanking the image."
  (interactive "P")
  (cl-block 'finish
    (when (gui-backend-get-selection 'CLIPBOARD 'image/png)
      (condition-case _
          (progn
            (yank-media noselect)
            (cl-return-from 'finish t))
        (user-error)))
    (let* ((org-rich-yank-download-image nil))
      (org-rich-yank))))

(defun get-org-attach-file-path-at-point (&optional arg)
  "Get the absolute file path of the attachment link at point.
With ARG, prompt to select an attachment file interactively."
  (interactive "P")
  (let (full-path)
    (if arg
        ;; With prefix arg: prompt for attachment file
        (let ((attach-dir (org-attach-dir nil)))
          (if attach-dir
              (setq full-path
                    (expand-file-name
                     (completing-read "Attachment file: "
                                      (directory-files attach-dir nil "^[^.]")
                                      nil
                                      t)
                     attach-dir))
            (user-error "No attachment link at point or no attachment directory")))
      ;; Without prefix arg: get attachment link at point
      (let* ((context (org-element-context))
             (link (when (eq (org-element-type context) 'link) context))
             (protocol (when link (org-element-property :type link)))
             (path (when link (org-element-property :path link)))
             (attach-dir (when (string= protocol "attachment")
                           (org-attach-dir))))
        (unless (and attach-dir path)
          (user-error "No attachment link at point or no attachment directory"))
        (setq full-path (expand-file-name path attach-dir))))
    (kill-new full-path)
    (message "attachment file: %s" full-path)
    full-path))

(keymap-binds org-mode-map
  (("C-s-y" "C-M-y") . org-rich-yank-with-media)
  (("C-s-p" "C-M-p") . get-org-attach-file-path-at-point))


;;; org-sliced-images
(require 'org-sliced-images)
(setopt org-sliced-images-round-image-height t)
(setopt org-sliced-images-consume-dummies t)
;; (org-sliced-images-mode 1)

;; fix: close super-save-delete-trailing-whitespace when org-sliced-images-mode is activated
(with-eval-after-load 'init-super-save
  (defvar org-sliced-images/super-save-delete-trailing-whitespace super-save-delete-trailing-whitespace)
  (with-hook (org-mode org-sliced-images-mode)
    (when (and (bound-and-true-p super-save-mode) (equal major-mode 'org-mode))
      (if org-sliced-images-mode
          (setq-local super-save-delete-trailing-whitespace nil)
        (setq-local super-save-delete-trailing-whitespace org-sliced-images/super-save-delete-trailing-whitespace)))))

;;; menu
(defun hot-expand (str &optional mod)
  "Expand org template.

STR is a structure template string recognised by org like <s. MOD is a
string with additional parameters to add the begin line of the
structure element. HEADER string includes more parameters that are
prepended to the element after the #+HEADER: tag."
  (let (text)
    (when (region-active-p)
      (setq text (buffer-substring (region-beginning) (region-end)))
      (delete-region (region-beginning) (region-end)))
    (insert str)
    (if (fboundp 'org-try-structure-completion)
        (org-try-structure-completion) ; < org 9
      (progn
        ;; New template expansion since org 9
        (require 'org-tempo nil t)
        (org-tempo-complete-tag)))
    (when mod (insert mod) (forward-line))
    (when text (insert text))))

(with-eval-after-load 'oxr
  ;; oxr insert absolute figure
  (defun oxr-insert-absolute-figure ()
    "Insert a new figure, with name and caption."
    (interactive)
    ;; TODO this inserts absolute paths ATM, which is not ideal.
    (let ((image_file (read-file-name "Image file: ")))
      (insert (oxr--metadata-prompt (oxr--get-name-prefix 'figure) t))
      (org-insert-link 'file image_file))))

(autoload #'oxr-insert-absolute-figure "oxr" nil t)

(require 'lib-transient)
(pretty-transient-define-prefix transient-org-template ()
  "Transient org template menu."
  [["Basic"
    ("a" "ascii" (hot-expand "<a"))
    ("c" "center" (hot-expand "<c"))
    ("C" "comment" (hot-expand "<C"))
    ("e" "example" (hot-expand "<e"))
    ("E" "export" (hot-expand "<E"))
    ("l" "latex" (hot-expand "<l"))
    ("x" "quote" (hot-expand "<q"))
    ("v" "verse" (hot-expand "<v"))
    ("b" "bash" (hot-expand "<s" "bash"))]
   ["Head"
    ("i" "index" (hot-expand "<i"))
    ("A" "ASCII" (hot-expand "<A"))
    ("I" "INCLUDE" (hot-expand "<I"))
    ("S" "Startup" (insert "#+STARTUP: "))
    ("O" "Options" (insert "#+OPTIONS: "))
    ("H" "Hugo" (yas-expand-snippet (yas-lookup-snippet "hugo")))
    ("L" "LaTeX" (hot-expand "<L"))
    ("X" "Latex chinese" (yas-expand-snippet (yas-lookup-snippet "latex-chinese")))
    ("pl" "Latex Preview" (insert "#+STARTUP: latexpreview "))
    ("pc" "Latex Preview Clear" (org-latex-preview-clear-cache))
    ("pi" "Showall and Image Preview" (insert "#+STARTUP: showall inlineimages"))
    ("Mb" "Html Bigblow Theme"
     (insert "#+SETUPFILE: https://fniessen.github.io/org-html-themes/org/html-theme-bigblow.setup"))
    ("Mr" "Html Readtheorg Theme"
     (insert "#+SETUPFILE: https://fniessen.github.io/org-html-themes/org/html-theme-readtheorg.setup"))
    ("Mn" "Html Normal Css"
     (insert "#+HTML_HEAD: <link rel=\"stylesheet\" type=\"text/css\" href=\"http://gongzhitaao.org/orgcss/org.css\"/>"))]
   ["Source"
    ("ss" "src" (hot-expand "<s"))
    ("se" "emacs-lisp" (hot-expand "<s" "emacs-lisp"))
    ("sp" "python" (hot-expand "<s" "python"))
    ("sP" "python with output" (hot-expand "<s" "python :results output"))
    ("sc" "c++" (hot-expand "<s" "c++"))
    ("sr" "rust" (hot-expand "<s" "rust"))
    ("sS" "sh" (hot-expand "<s" "sh"))
    ("sg" "golang" (hot-expand "<s" "go :imports '\(\"fmt\"\)"))
    ("sx" "xml" (hot-expand "<s" "xml"))
    ("sy" "yaml" (hot-expand "<s" "yaml-ts"))
    ("sh" "html" (hot-expand "<h"))]
   ["Oxr"
    ("f" "Figure" oxr-insert-absolute-figure)
    ("t" "Table" oxr-insert-table)
    ("on" "Name" oxr-insert-name)
    ("oe" "Equation" oxr-insert-equation)
    ("os" "Section" oxr-insert-section)]
   ["Hugo"
    ("hn" "sidenote" (hot-expand "<n"))
    ("ht" "typeit" (org-insert-structure-template "typeit"))
    ("ha" "alert" (org-insert-structure-template "alert"))
    ("hl" "lead" (org-insert-structure-template "lead"))]
   ["Misc"
    ("m" "mermaid" (hot-expand "<s" "mermaid :file chart.png"))
    ("u" "plantuml" (hot-expand "<s" "plantuml :file chart.png"))
    ("Y" "ipython" (hot-expand "<s" "ipython :session :exports both :results raw drawer\n$0"))
    ("G" "gnuplot" (hot-expand "<s" "gnuplot :results output :file ./result.png"))
    ("<" "ins" self-insert-command)]]
  [("q" "Quit" transient-quit-one)])

(pretty-transient-define-prefix transient-org-toggles ()
  "Transient org menu."
  :transient-non-suffix 'transient--do-stay
  [["Display"
    :if (lambda ()
          (equal major-mode 'org-mode))
    ("l" "Display Link" org-toggle-link-display :toggle (not org-link-descriptive) :transient t)
    ("m" "Hide Emphasis Markers" org-toggle-display-emphasis-markers :toggle org-hide-emphasis-markers :transient t)
    ("e" "Display Pretty Entities" org-toggle-pretty-entities :toggle org-pretty-entities :transient t)
    ("t" "Tidy Property Drawers" org-tidy-toggle :toggle org-tidy-toggle-state)
    ("i" "Buffer Link Preview" org-toggle-buffer-link-preview :toggle org-link-preview-overlays :transient t)
    ("s" "Toggle sliced image" org-sliced-images-mode :toggle t :transient t)]
   ["Org Management"
    :if (lambda ()
          (equal major-mode 'org-mode))
    ("p" "Set Property" org-set-property)
    ("E" "Export" org-export-dispatch)
    ("L" "List export file" org-list-export-file)]]
  [["Only work for org-mode buffer"
    :if (lambda ()
          (not (equal major-mode 'org-mode)))
    ("q" "Quit" transient-quit-one)]
   [:if (lambda ()
          (equal major-mode 'org-mode))
        ("q" "Quit" transient-quit-one)]])

(transient-define-prefix transient-priority-setting ()
  "Setting priority."
  :transient-non-suffix 'transient--do-stay
  [
   :description (lambda ()
                  (let* ((priority (org-entry-get nil "PRIORITY" t))
                         (priority-char (string-to-char priority)))
                    (format "Priority list: [%s]"
                            (string-join
                             (mapcar (lambda (item)
                                       (pcase-let* ((`(,pro . ,value) item))
                                         (if (equal pro priority-char)
                                             (format "[%s]" value)
                                           value)))
                                     org-fancy-priorities-list)
                             ", "))))
   :class transient-row
   ("K" "↑" org-priority-up :transient t)
   ("J" "↓" org-priority-down :transient t)
   ("q" "Quit" transient-quit-one)])

(defun org-insert-or-surround (open close)
  "Insert or surround text with LaTeX-style delimiters.

If the region is active, wrap the selected text with the delimiters specified by
OPEN and CLOSE. Otherwise, insert the delimiters with space for text in between."
  (if (use-region-p)
      (let ((begin (region-beginning))
            (end (region-end)))
        (save-excursion
          (goto-char begin)
          (insert (format "\\%s " open))
          (goto-char (+ end 3))
          (insert (format " \\%s" close))))
    (insert (format "\\%s  \\%s" open close))
    (backward-char 3)))

(pretty-transient-define-prefix transient-org-line-template ()
  "Transient org line menu."
  [["Link"
    ("r" "Ref" oxr-insert-ref )
    ("l" "Normal dwim" ar/org-insert-link-dwim)
    ("c" "Cite" org-cite-insert)
    ("d" "Denote" denote-link)]
   ["Emphasize"
    ("=" "Verbatim" (org-emphasize ?=))
    ("~" "Code" (org-emphasize ?~))
    ("+" "Delete" (org-emphasize ?+))
    ("_" "Underline" (org-emphasize ?_))

    ("/" "Italic" (org-emphasize ?/))
    ("*" "Bold" (org-emphasize ?*))
    ("e" "Emphasize" org-emphasize)]
   ["Latex"
    ("i" "Inline math" (org-insert-or-surround "(" ")"))
    ("I" "Display math" (org-insert-or-surround "[" "]"))
    ("E" "cdlatex environment" org-cdlatex-environment-indent)
    ("L" "Convert to latex" latex-math-from-calc :if region-active-p)]
   ["Misc"
    ("v" "add-file-local-variable" add-file-local-variable)
    (">" "ins" self-insert-command)]]
  [("q" "Quit" transient-quit-one)])

;;; keymap
(keymap-sets org-mode-map
  `(("C-c TAB" . org-insert-item-auto-checkbox)
    ("M-K" . org-metaup)
    ("M-J" . org-metadown)
    ("M-H" . org-metaleft)
    ("M-L" . org-metaright)
    ;; (("M-RET" "s-<return>") . org-meta-return-auto)

    ("C-c C-'" . separedit/edit-org-any-block)

    ("C-c C-l" . ar/org-insert-link-dwim)

    ("M-g o" . consult-org-heading)

    ("<" . ,(lambda ()
              "Insert org template."
              (interactive)
              (if (or (region-active-p) (looking-back "^\s*" (line-beginning-position)))
                  (transient-org-template)
                (self-insert-command 1))))
    (">" . transient-org-line-template)
    ("M-S-<return>" . org-meta-shift-return-auto)
    ("M-S-RET" . org-meta-shift-return-auto)))

(keymap-unset org-mode-map "M-<left>")
(keymap-unset org-mode-map "M-<right>")
(keymap-unset org-mode-map "S-<return>")
(keymap-unset org-mode-map "C-c ;")
(keymap-unset org-mode-map "M-RET")

(global-set-keys
 '(("C-c L" . org-store-link)
   ("C-c C-o" . org-open-at-point)
   ("M-s n" . consult-notes)
   ("M-s N" . consult-notes-search-in-all-notes)))

;; for embark (maps live in embark-org, not embark itself)
(with-eval-after-load 'embark-org
  (keymap-binds embark-org-item-map
    ("c" . ("Cycle" . org-cycle-list-bullet)))

  (keymap-binds embark-org-heading-map
    ("n" . ("Note" . org-add-note))
    ("c" . ("Clone" . org-clone-subtree-with-time-shift))
    ("K" . ("Priority Up" . (lambda () (interactive)
                              (org-priority-up)
                              (transient-priority-setting))))
    ("J" . ("Priority Down" . (lambda () (interactive)
                                (org-priority-down)
                                (transient-priority-setting))))))

;;; org cycle
(add-hook 'org-cycle-tab-first-hook
          (defun +org-cycle-visible-heading ()
            "Cycle the visible parent heading at either edge of a folded subtree."
            (when-let* ((folded-region
                         (or (org-fold-get-region-at-point 'headline)
                             (and (> (point) (point-min))
                                  (org-fold-get-region-at-point
                                   'headline (1- (point)))))))
              (goto-char (car folded-region))
              (org-back-to-heading t)
              (org-cycle)
              t)))

;;; Org capf
(defun my/org-capf ()
  "Set up `completion-at-point' functions for Org mode.

This function configures a custom `completion-at-point' setup for Org mode
buffers, providing:
- File path completion (`cape-file')
- Shell command completion (`pcomplete-completions-at-point')
- Elisp block completion (`cape-elisp-block')
- Super completion combining dabbrev and dictionary completion"
  (setq-local completion-at-point-functions
              `(cape-file
                pcomplete-completions-at-point
                cape-elisp-block
                ,(cape-capf-super
                  #'cape-dabbrev
                  #'cape-dict))))

(add-hook 'org-mode-hook #'my/org-capf)

;;; Org consult
(setopt consult-notes-file-dir-sources
        '(("Org"             ?o "~/Documents/Org/")))
(setopt consult-notes-org-headings-files
        '("~/Documents/Org/idea.org"
          "~/Documents/Org/quote.org"))

(consult-notes-org-headings-mode)
;; (consult-notes-org-roam-mode)

(defun log-todo-next-creation-date (&rest ignore)
  "Log NEXT creation time in the property drawer under the key 'ACTIVATED'"
  (when (and (string= (org-get-todo-state) "NEXT")
             (not (org-entry-get nil "ACTIVATED")))
    (org-entry-put nil "ACTIVATED" (format-time-string "[%Y-%m-%d]"))))
;; Copy Done To-Dos to Today
(defun org-roam-copy-todo-to-today ()
  (interactive)
  (when (and (or (equal org-state "DONE") (equal org-state "CANCELLED")) (not (org-find-property "STYLE")))
    (let ((org-refile-keep t) ;; Set this to nil to delete the original!
          (org-after-refile-insert-hook #'save-buffer)
          today-file
          pos)
      (save-window-excursion
        (org-roam-dailies-capture-today t "t")
        (setq today-file (buffer-file-name))
        (setq pos (point)))

      ;; Only refile if the target file is different than the current file
      (unless (equal (file-truename today-file)
                     (file-truename (buffer-file-name)))
        (org-refile nil nil (list "Tasks" today-file nil pos))))))
;; C-x d 进入 dired 模式，m 来标记对应需要复制链接的图片，C-c n m 即可复制到需要的图片插入文本。
;; source: https://org-roam.discourse.group/t/is-there-a-solution-for-images-organization-in-org-roam/925
(defun dired-copy-images-links ()
  "Works only in dired-mode, put in kill-ring,
  ready to be yanked in some other org-mode file,
  the links of marked image files using file-name-base as #+CAPTION.
  If no file marked then do it on all images files of directory.
  No file is moved nor copied anywhere.
  This is intended to be used with org-redisplay-inline-images."
  (interactive)
  (if (derived-mode-p 'dired-mode)
      (let* ((marked-files (dired-get-marked-files))
             (number-marked-files (string-to-number
                                   (dired-number-of-marked-files))))
        (when (= number-marked-files 0)
          (dired-toggle-marks)
          (setq marked-files (dired-get-marked-files)))
        (message "Files marked for copy")
        (dired-number-of-marked-files)
        (kill-new "\n")
        (dolist (marked-file marked-files)
          (when (org-file-image-p marked-file)
            (kill-append
             (concat "#+CAPTION: "
                     (file-name-base marked-file)
                     "\n#+ATTR_ORG: :width 800"
                     "\n[[file:"
                     ;; 需要绝对路径则直接用 marked-file
                     (replace-regexp-in-string "^\\(~/\\|/Users/[^/]+/\\)Library/CloudStorage/Dropbox/org/[^/]*/" "" marked-file)
                     "]]\n\n")
             nil)))
        (when (= number-marked-files 0)
          (dired-toggle-marks)))
    (message "Error: Does not work outside dired-mode")))

;;; org-todo time
;; based: https://emacs-china.org/t/org-todo/30484
(defun my/set-next-org-todo-time (time-string)
  "Set the timestamp for the next `org-todo' invocation.
Normally, `org-todo' uses the current time. This function uses an
advice to temporarily shadow time-related functions like
`org-current-effective-time' so that the next `org-todo' call
operates relative to the provided timestamp."
  (interactive
   (list (org-read-date nil nil nil "Time for next org-todo: ")))
  (let* ((time (cond
                ((stringp time-string)
                 (org-time-string-to-time time-string))
                ((and (consp time-string)
                      (numberp (car time-string)))
                 time-string)
                (t
                 (current-time))))
         (advice
          (lambda (orig-fn &rest args)
            (cl-letf (((symbol-function 'org-current-effective-time)
                       (lambda (&optional _ignored) time))
                      ((symbol-function 'org-today)
                       (lambda ()
                         (time-to-days time)))
                      ((symbol-function 'org-timestamp-to-now)
                       (lambda (timestamp-string &optional seconds)
                         (let ((fdiff (if seconds #'float-time #'time-to-days)))
                           (- (funcall fdiff (org-time-string-to-time timestamp-string))
                              (funcall fdiff time))))))
              (unwind-protect
                  (apply orig-fn args)
                (advice-remove 'org-todo 'override-todo-timestamp-once))))))
    (advice-add 'org-todo :around advice
                '((name . override-todo-timestamp-once)))))

;;; org-du
;; Based-on: https://mbork.pl/2025-11-17_Showing_size_of_Org_mode_subtrees
(defun org-du ()
  "Compute (recursively) the size of the subtree at point.
Assume point is at the very beginning of the subtree.  Move point to the
next subtree at the same level.  Recursively create overlays with the
computed size."
  (interactive)
  (save-excursion
    (when org-remove-highlights-with-change
      (add-hook 'before-change-functions 'org-clock-remove-overlays
                nil 'local))
    (goto-char (point-min))
    (unless (org-at-heading-p)
      (outline-next-heading))
    (while (not (eobp))
      (org-du--calculate-subtree-size-and-move))))

(defun org-du--calculate-subtree-size-and-move ()
  "A helper function for `org-du'.
Perform the actual computations for this subtree and each of its
subtrees."
  (let ((level (org-current-level))
        (beg (point)))
    (outline-next-heading)
    (while (progn
             (when (> (org-current-level) level)
               (org-du--calculate-subtree-size-and-move))))
    (org-du--put-overlay beg (- (point) beg))))

;; Copied from `org-clock-put-overlay' and slightly changed
(defun org-du--put-overlay (pos size)
  "Put an overlay on the headline at point, displaying SIZE.
Create a new overlay and store it in `org-clock-overlays', so
that it will be easy to remove.  This function assumes point is
on a headline."
  (save-excursion
    (goto-char pos)
    (org-match-line org-complex-heading-regexp)
    ;; the following `or's are a workaround for a bug when the actual
    ;; headline is empty
    (goto-char (or (match-beginning 4) (match-beginning 2)))
    (let* ((headline (or (match-string 4) ""))
           (text (concat headline
                         (org-add-props
                             (make-string
                              (max (- (- 60 (current-column))
                                      (org-string-width headline)
                                      (length (org-get-at-bol 'line-prefix)))
                                   0)
                              ?\·)
                             '(face shadow))
                         (org-add-props
                             (format " %9s " (org-du--format-size size))
                             '(face org-clock-overlay))))
           (o (make-overlay (point) (line-end-position))))
      (org-overlay-display o text)
      (push o org-clock-overlays))))

(defun org-du--format-size (size)
  "Format SIZE in a human-friendly way."
  (cond ((> size 1048576)
         (format "%.1fM" (/ size 1048576.0)))
        ((> size 1024)
         (format "%.1fk" (/ size 1024.0)))
        (t size)))

;; (require 'init-org-roam)

(require 'init-org-capture)

(require 'init-org-agenda)
;; (require 'init-org-media-note)

(require 'init-org-presentation)
;;; Local Variables

;; Local Variables:
;; eval: (when user/hidden-outline (outline-hide-sublevels 2))
;; End:

(provide 'init-org)
;;; init-org.el ends here
