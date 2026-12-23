;;; init-minibuffer.el --- init minibuffer           -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;;; minibuffer

;; Do not allow the cursor in the minibuffer prompt
(setq minibuffer-prompt-properties
      '(read-only t cursor-intangible t face minibuffer-prompt))
(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

(setq enable-recursive-minibuffers t)

(setopt transient-show-during-minibuffer-read t)

(add-hook 'minibuffer-setup-hook #'delete-selection-local-mode)

;;; Vertico
(require 'vertico)

(setq vertico-count 15)

(defun my/vertico-insert ()
  (interactive)
  (let* ((mb (minibuffer-contents-no-properties))
         (lc (if (string= mb "") mb (substring mb -1))))
    (cond ((string-match-p "^[/~:]" lc) (self-insert-command 1 ?/))
          ((file-directory-p (vertico--candidate)) (vertico-insert))
          (t (self-insert-command 1 ?/)))))

;; Configure the display per command.
;; Use a buffer with indices for imenu
;; and a flat (Ido-like) menu for M-x.
(setopt vertico-multiform-commands
        '(;; (consult-imenu buffer indexed)
          ))

;; Configure the display per completion category.
;; Use the grid display for files and a buffer
;; for the consult-grep commands.
(setq vertico-multiform-categories
      '(;; (file grid)
        ;; (project-file grid)
        (consult-grep buffer)))

(defcustom vertico-show-arrow t
  "Vertico arrow."
  :group 'vertico
  :type 'boolean)

(defvar +vertico-current-arrow t)

(cl-defmethod vertico--format-candidate :around
  (cand prefix suffix index start &context ((and +vertico-current-arrow
                                                 (not (bound-and-true-p vertico-flat-mode)))
                                            (eql t)))
  (setq cand (cl-call-next-method cand prefix suffix index start))
  (let ((arrow (propertize (if (char-displayable-p ?») "» " "> ") 'face 'font-lock-keyword-face)))
    (if (and (not (bound-and-true-p vertico-grid-mode))
             vertico-show-arrow)
        (if (= vertico--index index)
            (concat arrow cand)
          (concat "  " cand))
      cand)))

;; Configure directory extension.
(keymap-sets vertico-map
  '(("RET" . vertico-directory-enter)
    ("DEL" . vertico-directory-delete-char)
    (("M-DEL" "s-<backspace>") . vertico-directory-delete-word)
    (("M-RET" "s-<return>") . vertico-exit-input)
    ("C-<backspace>" . delete-backward-char)
    ("C-j" . vertico-exit-input)
    ("/" . my/vertico-insert)))

(add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy)

(vertico-mode 1)

;; Enable vertico-multiform
(vertico-multiform-mode)

;;; marginalia
(marginalia-mode)
(add-hook 'marginalia-mode-hook
          #'nerd-icons-completion-marginalia-setup)
(nerd-icons-completion-mode)

;;; consult
(require 'consult)

;; (dolist (src consult-buffer-sources)
;;   (unless (or (eq src 'consult--source-buffer) (string-match "denote" (symbol-name src) ))
;;     (set src (plist-put (symbol-value src) :hidden t))))

;; use narrow
(setq consult-narrow-key "<")
;; not auto preview
(setq consult-preview-key "C-o")

(defun selected-region-or-symbol-at-point ()
  "Return the selected region, otherwise return the symbol at point."
  (if (region-active-p)
      (buffer-substring-no-properties (region-beginning) (region-end))
    (thing-at-point 'symbol t)))

(consult-customize
 consult-goto-line consult-xref consult-notes-search-in-all-notes :preview-key 'any
 consult-line consult-line-multi
 consult-ripgrep consult-git-grep consult-grep
 :initial (selected-region-or-symbol-at-point)
 :preview-key 'any)

(keymap-binds minibuffer-local-map
  ("C-g" . abort-recursive-edit))

(defun my/consult--read (fn &rest args)
  "Select initial texts in `consult--read'."
  (minibuffer-with-setup-hook
      (lambda ()
        "Select initial texts."
        (when (> (- (point-max) (minibuffer-prompt-end))
                 0)
          (set-mark (point-max))
          (goto-char (minibuffer-prompt-end))))
    (apply fn args)))
(advice-add #'consult--read :around #'my/consult--read)

(add-hook 'completion-list-mode-hook 'consult-preview-at-point-mode)

(defun buffer-list-filter ()
  "Get buffer list with filter."
  (let ((buffers (buffer-list))
        (res))
    (dolist (buffer buffers)
      (unless (string-match-p "*help" (buffer-name buffer))
        (push buffer res)))
    res))

(setq consult-buffer-list-function #'buffer-list-filter)

(defun consult-fd-dir ()
  (interactive)
  (let ((consult-fd-args (append consult-fd-args
                                 (list
                                  "--type directory"))))
    (consult-fd "~/")))

(defun consult-buffer-with-target (target &optional sources)
  "Enhanced `switch-to-buffer' command with support for virtual buffers.

TARGET is consult buffer target place.

The command supports recent files, bookmarks, views and project files as
virtual buffers.  Buffers are previewed.  Narrowing to buffers (b), files (f),
bookmarks (m) and project files (p) is supported via the corresponding
keys.  In order to determine the project-specific files and buffers, the
`consult-project-function' is used.  The virtual buffer SOURCES
default to `consult-buffer-sources'.  See `consult--multi' for the
configuration of the virtual buffer sources."
  (interactive)
  (let ((selected (consult--multi (or sources consult-buffer-sources)
                                  :require-match
                                  (confirm-nonexistent-file-or-buffer)
                                  :prompt (format "Switch to in other %s: "
                                                  (if target
                                                      (symbol-name target)
                                                    ""))
                                  :history 'consult--buffer-history
                                  :sort nil)))
    ;; For non-matching candidates, fall back to buffer creation.
    (unless (plist-get (cdr selected) :match)
      (consult--buffer-action (car selected)))))

(defun consult-buffer-other-window ()
  "Variant of `consult-buffer', switching to a buffer in another window."
  (interactive)
  (let ((consult--buffer-display #'switch-to-buffer-other-window))
    (consult-buffer-with-target 'window)))

(plist-put consult-source-recent-file :hidden t)

;; for orderless
(defun consult--orderless-regexp-compiler (input type &rest _config)
  (setq input (cdr (orderless-compile input)))
  (cons
   (mapcar (lambda (r) (consult--convert-regexp r type)) input)
   (lambda (str) (orderless--highlight input t str))))

(setq consult--regexp-compiler #'consult--orderless-regexp-compiler)

(defun define-minibuffer-key (key &rest defs)
  "Define KEY conditionally in the minibuffer.
DEFS is a plist associating completion categories to commands."
  (define-key minibuffer-local-map key
              (list 'menu-item nil defs :filter
                    (lambda (d)
                      (plist-get d (completion-metadata-get
                                    (completion-metadata (minibuffer-contents)
                                                         minibuffer-completion-table
                                                         minibuffer-completion-predicate)
                                    'category))))))

(defun consult-find-for-minibuffer ()
  "Search file with find, enter the result in the minibuffer."
  (interactive)
  (pcase-let* ((enable-recursive-minibuffers t)
               (default-directory (file-name-directory (minibuffer-contents)))
               (`(,prompt ,paths ,dir) (consult--directory-prompt "Fd" default-directory))
               (default-directory dir)
               (builder (consult--fd-make-builder paths))
               (file (consult--find prompt builder (file-name-nondirectory (minibuffer-contents)))))
    (delete-minibuffer-contents)
    (insert (expand-file-name file default-directory))
    (exit-minibuffer)))

(define-minibuffer-key "\C-s"
                       'file #'consult-find-for-minibuffer)

(global-unset-key (kbd "C-x C-r"))

(global-bind-keys
 (("C-c s-x" "C-c M-x") . consult-mode-command)
 ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
 ("C-x r b" . consult-bookmark)

 ("C-x r s" . consult-register-store)
 ("C-x r j" . consult-register-load)
 ("C-x r r" . consult-register)

 ([remap Info-search] . consult-info))


;;; consult dir
(require 'consult-dir)

;; (setq consult-dir-default-command #'consult-dir-dired)

(defun consult-dir--zoxide-dirs ()
  "Return list of zoxide dirs."
  (split-string (shell-command-to-string "zoxide query -l") "\n" t))

(defvar consult-dir--source-zoxide
  `(:name "zoxide"
          :narrow ?z
          :category file
          :face consult-file
          :history file-name-history
          :enabled ,(lambda () (executable-find "zoxide"))
          :items ,#'consult-dir--zoxide-dirs)
  "zoxide directory source for `consult-dir'.")

(add-to-list 'consult-dir-sources 'consult-dir--source-zoxide)

;; Moving ahead consult-dir--source-recentf
(let ((target 'consult-dir--source-recentf)
      (sources consult-dir-sources))
  (setq consult-dir-sources
        (cons target (remove target sources))))

;; A function that returns a list of directories
(defun consult-dir--quick-dir ()
  "Return list of fasd dirs."
  user/quickdir)

;; A consult source that calls this function
(defvar consult-dir--source-quick
  `(
    :name     "quick"
    :narrow   ?q
    :category file
    :face     consult-file
    :history  file-name-history
    ;; :enabled  t
    :items    ,#'consult-dir--quick-dir)
  "Fasd directory source for `consult-dir'.")

;; Adding to the list of consult-dir sources
(add-to-list 'consult-dir-sources 'consult-dir--source-quick)
(setq consult-dir-default-command #'dired)

(global-set-keys
 '(("C-x C-d" . consult-dir)))

;;; consult goto page
(global-bind-keys
 ("M-g p" . ("Goto page" . consult-goto-page)))

;; C-x n: narrow region
(global-unset-key (kbd "C-x C-n"))
(global-bind-keys
 (("C-x n c") . set-goal-column))

;;; consult goto page
(autoload #'consult-goto-page "consult-goto-page" nil t)
(global-bind-keys
 ("M-g p" . ("Goto page" . consult-goto-page)))

;;; consult popper buffer
(defvar consult--popper-buffer-history nil)

(defun consult--popper-buffer-preview ()
  "Popper Buffer preview function."
  (let ((orig-buf (window-buffer (consult--original-window)))
        side-win)
    (lambda (action cand)
      (pcase action
        ('return nil)
        ('exit
         (when (window-live-p side-win)
           (delete-window side-win)))
        ('preview
         (cl-letf* (((symbol-function #'display-buffer-in-tab) #'ignore)
                    ((symbol-function #'display-buffer-in-new-tab) #'ignore))
           (let ((buf (and cand (get-buffer cand))))
             (when (and (buffer-live-p buf)
                        (not (buffer-match-p consult-preview-excluded-buffers buf)))
               (when (and side-win (window-live-p side-win))
                 (delete-window side-win))
               (setq side-win (display-buffer buf))))))))))

(defun consult--popper-buffer-action (buffer)
  "Display Popper BUFFER via `display-buffer' function."
  (select-window (display-buffer buffer)))

(consult--define-state popper-buffer)

(defvar consult-source-popper-buffer
  `( :name     "Popper Buffer"
     :narrow   ?b
     :category buffer
     :face     consult-buffer
     :history  buffer-name-history
     :state    ,#'consult--popper-buffer-state
     :default  t
     :items
     ,(lambda ()
        (let* ((current-group (when popper-group-function
                                (funcall popper-group-function)))
               (group-popups (alist-get current-group popper-buried-popup-alist nil nil 'equal))
               (group-buffers (mapcar #'cdr group-popups)))
          (mapcar (lambda (buffer) (cons (buffer-name buffer) buffer))
                  (append group-buffers
                          (when (popper-popup-p (current-buffer))
                            (list (current-buffer))))))))
  "Popper Buffer source for `consult-source-popper-buffer'.")

(defun consult-popper-buffer ()
  "Switch to a Popper buffer using `consult-multi' interface."
  (interactive)
  (let ((consult-preview-key 'any))
    (consult--multi '(consult-source-popper-buffer)
                    :require-match t
                    :prompt "Switch to: "
                    :history 'consult--popper-buffer-history
                    :sort nil)))

(global-bind-keys
 ("C-h z" . consult-popper-buffer))

;;; bufferlo

;; modeline
(with-eval-after-load 'bufferlo
  (setq bufferlo-mode-line-prefix "🐃") ; "🐮"
  (setq bufferlo-mode-line-set-active-prefix "Ⓢ")
  (setq bufferlo-mode-line-frame-prefix "Ⓕ")
  (setq bufferlo-mode-line-tab-prefix "Ⓣ")
  (setq bufferlo-mode-line-left-prefix nil)
  (setq bufferlo-mode-line-right-suffix nil))

;; with consult
(defvar my:bufferlo-consult--source-local-buffers
  (list :name "Bufferlo Local Buffers"
        :narrow   ?l
        :category 'buffer
        :face     'consult-buffer
        :history  'buffer-name-history
        :state    #'consult--buffer-state
        :default  t
        :items    (lambda () (consult--buffer-query
                              :predicate #'bufferlo-local-buffer-p
                              :filter t
                              :exclude '("^\\*.*\\*$" "^magit.*:.*" "^ .*")
                              :include nil
                              :sort 'visibility
                              :as #'buffer-name)))
  "Local Bufferlo buffer candidate source for `consult-buffer'.")

(defvar my:bufferlo-consult--source-local-sepcial-buffers
  (list :name "Bufferlo Local Special Buffers"
        :narrow   ?s
        :category 'buffer
        :face     'consult-buffer
        :history  'buffer-name-history
        :state    #'consult--buffer-state
        :default  t
        :items    (lambda () (consult--buffer-query
                              :predicate #'bufferlo-local-buffer-p
                              :filter t
                              :include '("^\\*.*\\*$" "^magit.*")
                              :sort 'visibility
                              :as #'buffer-name)))
  "Sepical Local Bufferlo buffer candidate source for `consult-buffer'.")

(defvar my:bufferlo-consult--source-other-buffers
  (list :name "Bufferlo Other Buffers"
        :narrow   ?o
        :category 'buffer
        :hidden t
        :face     'consult-buffer
        :history  'buffer-name-history
        :state    #'consult--buffer-state
        :items    (lambda () (consult--buffer-query
                              :predicate #'bufferlo-non-local-buffer-p
                              :sort 'visibility
                              :as #'buffer-name)))
  "Non-local Bufferlo buffer candidate source for `consult-buffer'.")

(defvar my:bufferlo-consult--source-all-buffers
  (list :name "Bufferlo All Buffers"
        :narrow   ?a
        :hidden   t
        :category 'buffer
        :face     'consult-buffer
        :history  'buffer-name-history
        :state    #'consult--buffer-state
        :items    (lambda () (consult--buffer-query
                              :sort 'visibility
                              :as #'buffer-name)))
  "All Bufferlo buffer candidate source for `consult-buffer'.")

;; add in the reverse order of display preference
(add-to-list 'consult-buffer-sources 'my:bufferlo-consult--source-all-buffers)
(add-to-list 'consult-buffer-sources 'my:bufferlo-consult--source-other-buffers)
(add-to-list 'consult-buffer-sources 'my:bufferlo-consult--source-local-sepcial-buffers)
(add-to-list 'consult-buffer-sources 'my:bufferlo-consult--source-local-buffers)

(with-eval-after-load 'consult
  (delq 'consult-source-buffer consult-buffer-sources))

;; with tab bar
(setopt tab-bar-new-tab-choice "*scratch*"
        bufferlo-bookmark-tab-replace-policy 'new)

;; bufferlo keymap bindings
(defvar-keymap my/bufferlo-frame-map
  :doc "bufferlo frame keymap"
  :prefix t
  "l" #'bufferlo-bm-frame-load
  "k" #'bufferlo-bm-frame-close-curr
  "s" #'bufferlo-bm-frame-save)

(defvar-keymap my/bufferlo-tab-map
  :doc "bufferlo tab keymap"
  :prefix t
  "l" #'bufferlo-bm-tab-load
  "k" #'bufferlo-bm-tab-close-curr
  "s" #'bufferlo-bm-tab-save)

(defvar-keymap my/bufferlo-set-map
  :doc "bufferlo set keymap"
  :prefix t
  "l" #'bufferlo-set-load
  "k" #'bufferlo-set-close
  "s" #'bufferlo-set-load
  "a" #'bufferlo-set-add)

(defvar-keymap my/bufferlo-map
  :doc "bufferlo main keymap"
  :prefix t
  "f" #'my/bufferlo-frame-map
  "t" #'my/bufferlo-tab-map
  "s" #'my/bufferlo-set-map)

(defun my/switch-scratch (arg)
  "Switch to scratch buffer.
With \\[universal-argument], call `scratch'.
Otherwise, call `bufferlo-switch-to-scratch-buffer'."
  (interactive "P")
  (if arg
      (let ((current-prefix-arg nil))
        (scratch (scratch--buffer-querymode)))
    (call-interactively #'bufferlo-switch-to-scratch-buffer)))

(global-set-keys
 '(("C-c l L" . ("bufferlo" . my/bufferlo-map))
   ("C-c ;" . ("Switch scratch" . my/switch-scratch))))

(bufferlo-mode)
(bufferlo-anywhere-mode)

;;; embark

;; embark with which-key
(defun embark-which-key-indicator ()
  "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
  (lambda (&optional keymap targets prefix)
    (if (null keymap)
        (which-key--hide-popup-ignore-command)
      (which-key--show-keymap
       (if (eq (plist-get (car targets) :type) 'embark-become)
           "Become"
         (format "Act on %s '%s'%s"
                 (plist-get (car targets) :type)
                 (embark--truncate-target (plist-get (car targets) :target))
                 (if (cdr targets) "…" "")))
       (if prefix
           (pcase (lookup-key keymap prefix 'accept-default)
             ((and (pred keymapp) km) km)
             (_ (key-binding prefix 'accept-default)))
         keymap)
       nil nil t (lambda (binding)
                   (not (string-suffix-p "-argument" (cdr binding))))))))

(setq embark-indicators
      '(embark-which-key-indicator
        embark-highlight-indicator
        embark-isearch-highlight-indicator))

(defun embark-hide-which-key-indicator (fn &rest args)
  "Hide the which-key indicator immediately when using the completing-read prompter."
  (which-key--hide-popup-ignore-command)
  (let ((embark-indicators
         (remq #'embark-which-key-indicator embark-indicators)))
    (apply fn args)))

(advice-add #'embark-completing-read-prompter
            :around #'embark-hide-which-key-indicator)

(add-hook 'embark-collect-mode
          #'consult-preview-at-point-mode)

(defun my/embark-duckduckgo-search (term)
  "Embark search TERM in duckduckgo."
  (interactive "sSearch Term: ")
  (browse-url
   (format "http://duckduckgo.com/?q=%s" term)))

(defun my/embark-make-directory (dir &optional parents)
  "Make DIR and use `dired' open it.

Interactively, the default choice of directory to create is the
current buffer's default directory.  That is useful when you have
visited a file in a nonexistent directory.

Noninteractively, the second (optional) argument PARENTS, if non-nil, says
whether to create parent directories that don't exist. Interactively, this
happens by default."
  (interactive
   (list (read-file-name "Make directory: " default-directory default-directory
			             nil nil)
	     t))
  (make-directory dir parents)
  (dired dir))

(with-eval-after-load 'embark
  (setq embark-cycle-key "SPC")

  (keymap-binds embark-general-map
    ("G" . my/embark-duckduckgo-search)
    ("C-c SPC" . embark-select))

  (keymap-binds embark-collect-mode-map
    ("SPC" . embark-select)
    ("C-c SPC" . embark-select))

  (keymap-sets embark-library-map
    '(("b" . straight-visit-package-website)
      ("v" . straight-visit-package)))
  (keymap-sets embark-buffer-map
    '(("l" . eval-buffer)
      ("B" . switch-to-buffer-other-window)))
  (keymap-sets embark-file-map
    '(("S" . sudo-edit-find-file)
      ("F" . find-file-other-window)
      ("+" . my/embark-make-directory)))
  (keymap-sets embark-bookmark-map
    '(("B" . bookmark-jump-other-window))))

(global-set-keys
 '(("C-s-;" . embark-dwim)
   ("C-M-;" . embark-dwim)
   ("M-;" . embark-dwim)
   ("M-." . embark-act)
   ("C-h B" . embark-bindings)))

;;; Key-Binding
(keymap-sets minibuffer-local-map
  '(("M-s" . consult-history)
    ("M-r" . consult-history)

    (("s-n" "M-n") . next-history-element)
    (("s-p" "M-p") . previous-history-element)

    ("C-i" . (lambda ()
               "Insert the current symbol."
               (interactive)
               (insert (save-excursion
                         (set-buffer (window-buffer (minibuffer-selected-window)))
                         (or (thing-at-point 'symbol t) "")))))
    ("C-x C-d" . consult-dir)
    ("C-x C-j" . consult-dir-jump-file)
    ("C-c C-c" . embark-collect)
    ("C-c C-e" . embark-export)

    ("C-y" . yank)))

;;; Local Variables

;; Local Variables:
;; eval: (when user/hidden-outline (outline-hide-sublevels 2))
;; End:

(provide 'init-minibuffer)
;;; init-minibuffer.el ends here
