;;; init-dired.el --- dired                          -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'lib-dired)

;;; dired
(require 'dired)
;; Enable put delete files to trash
(setq delete-by-moving-to-trash t)
(setq dired-recursive-deletes 'always)
(setq dired-recursive-copies 'always)
(setq dired-auto-revert-buffer t)
(setq dired-hide-details-hide-symlink-targets nil)
(setq dired-dwim-target t)
(setq dired-listing-switches "-AFhlv --group-directories-first")
;; (setq dired-listing-switches
;;       "-l --almost-all --human-readable --time-style=long-iso --group-directories-first --no-group")
(unless user/dirvish
  (setq dired-movement-style 'bounded)
  ;; (setq dired-kill-when-opening-new-dired-buffer t)
  )

;; Dont prompt about killing buffer visiting delete file
(setq dired-clean-confirm-killing-deleted-buffers nil)
(setq dired-guess-shell-alist-user
      `((,user/extern-open-regexp ,user/extern-open-command)))

(setq ls-lisp-dirs-first t)
(when sys/macp
  (if (executable-find "gls")
      (progn
        ;; Use GNU ls as `gls' from `coreutils' if available.
        (setq insert-directory-program "gls")
        ;; Using `insert-directory-program'
        (setq ls-lisp-use-insert-directory-program t))
    (progn
      ;; Suppress the warning: `ls does not support --dired'.
      (setq dired-use-ls-dired nil)
      (setq dired-listing-switches "-alh"))))

;; Enable the disabled dired commands
(put 'dired-find-alternate-file 'disabled nil)

(advice-add 'find-file :around 'find-file-auto)

;;; dired-aux
(setopt dired-isearch-filenames 'dwim
        dired-create-destination-dirs 'ask
        dired-vc-rename-file t)


;;; dired-x
(setopt dired-bind-vm nil
        dired-bind-man nil
        dired-bind-info nil
        dired-omit-verbose nil
        dired-omit-files (rx string-start
                             (or ".DS_Store"
                                 ".cache"
                                 ".vscode"
                                 ".ccls-cache" ".clangd")
                             string-end)
        dired-omit-files (concat dired-omit-files "\\|^\\..*$"))

;;; dired-subtree
(setopt dired-subtree-use-backgrounds nil)

(keymap-binds dired-mode-map
  ("<tab>" . dired-subtree-toggle)
  ("TAB" . dired-subtree-toggle)
  ;; ("<backtab>" . dired-subtree-remove)
  ;; ("S-TAB" . dired-subtree-remove)
  )

;;; dired-sort
(dired-quick-sort-setup)

;;; trashed
(setopt trashed-action-confirmer 'y-or-n-p
        trashed-use-header-line t
        trashed-sort-key '("Date deleted" . t)
        trashed-date-format "%Y-%m-%d %H:%M:%S")

;;; dired preview
(setopt dired-preview-max-size (* 10 (expt 2 20))
        dired-preview-delay 0.1)

;;; Hook
(add-hook 'dired-mode-hook
          #'(lambda ()
              (dired-hide-details-mode)
              (dired-async-mode)
              (unless (bound-and-true-p dirvish-override-dired-mode)
                (nerd-icons-dired-mode))))

(add-hook 'dired-mode-hook
          (lambda ()
            (when (dired-check-auto-sort-dir)
              (dired-auto-sort-dir)))
          90)

(add-hook 'dired-initial-position-hook
          (lambda ()
            (when (dired-check-auto-sort-dir)
              (dired-jump-first-file)))
          90)

(diredfl-global-mode)

(require 'lib-transient)
(require 'casual-dired-sort-by)

;;; Menu
(pretty-transient-define-prefix dired-dispatch ()
  "Dired dispatch menu"
  [["Directory"
    ("h" "Hide Details" dired-hide-details-mode :toggle t :transient t)
    ("o" "Omit Mode" dired-omit-mode :toggle t :transient t)
    ("P" "Preview mode(Global)" dired-preview-global-mode :toggle t :transient t)]
   ["Highlight"
    ("f" "Diredfl" diredfl-mode :toggle t :transient t)
    ("d" "Denote dired" denote-dired-mode :toggle t :transient t)]
   ["Sort By"
    ("n" "Name" casual-dired--sort-by-name :transient t)
    ("k" "Kind" casual-dired--sort-by-kind :transient t)
    ("l" "Date Last Opened" casual-dired--sort-by-date-last-opened :transient t)
    ("a" "Date Added" casual-dired--sort-by-date-added :transient t)
    ("m" "Date Modified" casual-dired--sort-by-date-modified :transient t)
    ("M" "Date Metadata Changed" casual-dired--sort-by-date-metadata-changed :transient t)
    ("s" "Size" casual-dired--sort-by-size :transient t)]
   ["Setting"
    ("F" "dirvish-fd-switches-menu" dirvish-fd-switches-menu)
    ("C-o" "casual-dired-tmenu" casual-dired-tmenu)]]
  [("q" "Quit" transient-quit-all)])

(transient-define-prefix jump-dir-dispatch ()
  "Jump to directory menu."
  :transient-non-suffix 'transient--do-stay
  [["Base"
    ("t" "Trashed" trashed)
    ("d" "Dirs" consult-dir)
    ("n" "Denote-Dir"
     (lambda ()
       (interactive)
       ;; (dired (denote-directories))
       (denote-sort-dired ".*" denote-sort-dired-default-sort-component t nil)))
    ("v" "Dirvish"
     (lambda ()
       (interactive)
       (when user/dirvish
         (call-interactively #'dirvish-dwim))))
    ("z" "Zoxide Dirs" my/dired-jump-with-zoxide)]
   ["Search"
    ("s s" "Fuzzy search dir @Home"
     (lambda ()
       (interactive)
       (consult-fd-dir)))
    ("s n" "Fuzzy search file @Notes" consult-notes)
    ("s d" "Fuzzy search content @Denote" consult-denote-find)
    ("j" "Dired jump" dired-jump)
    ("J" "Dired jump other window" dired-jump-other-window)]]
  [("q" "Quit" transient-quit-one)])

;;; Flat Dired compatibility with Dirvish
;; Dirvish advises `dired-noselect' and assumes its argument is always a real
;; directory.  `prot-dired-search-flat-list[-since-days]' create "virtual"
;; Dired buffers from a (LABEL . FILES) cons, so Dirvish scans a bogus path in
;; `dirvish--dir-data-async' and its sentinel then fails with:
;;   Wrong type argument: hash-table-p, nil
;; These wrappers temporarily disable that advice while creating the listing.

(defmacro my/dired-without-dirvish (&rest body)
  "Run BODY with Dirvish's `dired-noselect' advice removed.
Re-add the advice afterwards, unless it was absent before BODY ran."
  (declare (indent 0) (debug t))
  `(let ((enabled (and (bound-and-true-p dirvish-override-dired-mode)
                       (advice-member-p 'dirvish-dired-noselect-a 'dired-noselect))))
     (unwind-protect
         (progn
           (when enabled (advice-remove 'dired-noselect #'dirvish-dired-noselect-a))
           ,@body)
       (when enabled
         (advice-add 'dired-noselect :around #'dirvish-dired-noselect-a)))))

(defun my/dired-search-flat-list ()
  "Show flat Dired listing like `prot-dired-search-flat-list'.
Safe to use when Dirvish overrides Dired."
  (interactive)
  (my/dired-without-dirvish
   (call-interactively #'prot-dired-search-flat-list)))

(defun my/dired-search-flat-list-since-days ()
  "Show flat Dired listing like `prot-dired-search-flat-list-since-days'.
Safe to use when Dirvish overrides Dired."
  (interactive)
  (my/dired-without-dirvish
   (call-interactively #'prot-dired-search-flat-list-since-days)))

;;; Keymap

(defvar-keymap my/dired-file-filter
  :doc "Dired file filter keymap"
  :prefix t
  "." '("Limit by regexp" . prot-dired-limit-regexp)
  "*" '("Flat list by regexp" . my/dired-search-flat-list)
  "t" '("Flat list by regexp since days" . my/dired-search-flat-list-since-days))

(keymap-binds dired-mode-map
  (")" . dired-git-info-mode)
  ("e" . dired-toggle-read-only)
  ("f" . (lambda ()
           (interactive)
           (consult-fd default-directory)))
  ("F" . consult-fd-dir)
  ("C-c +" . dired-create-empty-file)
  ("C-+" . dired-create-empty-file)
  ("h" . dired-up-directory)
  ("C-c C-r" . dired-rsync)
  ("C-c C-x" . dired-rsync-transient)
  ("C-c e" . dired-do-open-default)
  ("C-c E" . dired-do-open)
  (("C-j" "M-j" "s-j") . dired-other-window)
  ("C-o" . dired-dispatch)

  ("/" . ("dired file filter" . my/dired-file-filter))

  (("M-n" "s-n") . prot-dired-subdirectory-next)
  (("M-p" "s-p") . prot-dired-subdirectory-previous)
  ("C-c C-n" . prot-dired-subdirectory-next)
  ("C-c C-p" . prot-dired-subdirectory-previous)
  ("J" . dired-jump-first-file)

  ("<" . beginning-of-buffer)
  (">" . end-of-buffer)

  ("c" . dired-do-compress-to-1)

  ("C-w" . diredp-move-files-named-in-kill-ring)
  ("C-y" . diredp-yank-files)
  ("W" . diredp-copy-abs-filenames-as-kill))

;;; dirvish
(when user/dirvish
  (with-eval-after-load 'dirvish
    (setq dirvish-attributes
          '(nerd-icons file-time file-size collapse subtree-state vc-state))

    (custom-set-variables
     '(dirvish-quick-access-entries ; It's a custom option, `setq' won't work
       '(("h" "~/"                          "Home")
         ("d" "~/Downloads/"                "Downloads")
         ("D" "~/Documents/"                "Documents")
         ("p" "~/MyProject/"                "MyProject")
         ("g" "~/github/"                   "Github")
         ("m" "/mnt/"                       "Drives")
         ("t" "~/.local/share/Trash/files/" "TrashCan"))))

    (keymap-unset dired-jump-map "C-j")
    (keymap-sets dirvish-mode-map
      '(("a" . dirvish-quick-access)
        ("TAB" . dirvish-subtree-toggle)
        (("M-i" "s-i") . dirvish-layout-toggle)
        ("C-j" . (lambda ()
                   (interactive)
                   (let ((current-prefix-arg '(4)))
                     (call-interactively #'dirvish-fd))
                   (dirvish-narrow)))

        ("C-M-o" . dirvish-dispatch))))

  (dirvish-override-dired-mode))

;;; Local Variables

;; Local Variables:
;; eval: (when user/hidden-outline (outline-hide-sublevels 2))
;; End:

(provide 'init-dired)
;;; init-dired.el ends here
