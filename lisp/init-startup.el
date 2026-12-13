;;; init-startup.el --- startup                      -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;;; Personal information
(setq user-full-name "fly_lilee")
(setq user-mail-address "liyl2015@mail.ustc.edu.cn")

;;; Emacs Config
(setq-default lexical-binding t)

(setq no-littering-etc-directory
      (expand-file-name "config/" user-emacs-directory))
(require 'no-littering)
(eval-after-load 'treesit
  `(when (treesit-available-p)
     (setq treesit-extra-load-path nil)))

(add-to-list 'safe-local-eval-forms
             '(outline-hide-sublevels 2))
(add-to-list 'safe-local-eval-forms
             '(when user/hidden-outline (outline-hide-sublevels 2)))

;; Batch sessions of some builds default `trusted-content' to :all, where
;; `add-to-list' would signal.
(unless (eq trusted-content :all)
  (add-list-to-list 'trusted-content
                    (list
                     (abbreviate-file-name (expand-file-name "lisp/" user-emacs-directory))
                     (abbreviate-file-name (expand-file-name "lib/" user-emacs-directory))
                     (abbreviate-file-name (expand-file-name "theme/" user-emacs-directory)))))

(setq current-time-list t)

;;; Encoding
;; UTF-8 as the default coding system
(when (fboundp 'set-charset-priority)
  (set-charset-priority 'unicode))
(prefer-coding-system 'utf-8)
(setq locale-coding-system 'utf-8)
(setq system-time-locale "C")

(set-language-environment 'utf-8)
(set-default-coding-systems 'utf-8)
(set-buffer-file-coding-system 'utf-8)
(set-clipboard-coding-system 'utf-8)
(set-file-name-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-selection-coding-system 'utf-8)
(modify-coding-system-alist 'process "*" 'utf-8)
(setq default-process-coding-system '(utf-8 . utf-8))
(setq-default buffer-file-coding-system 'utf-8)

;;; History
(require 'recentf)
(setq recentf-max-saved-items 300
      recentf-exclude
      '("\\.?cache" ".cask" "url" "COMMIT_EDITMSG\\'" "bookmarks" "bookmark-default"
        "\\.\\(?:gz\\|gif\\|svg\\|png\\|jpe?g\\|bmp\\|xpm\\)$"
        "\\.?ido\\.last$" "\\.revive$" "/G?TAGS$" "/elfeed/"
        "^/tmp/" "^/var/folders/.+$" "^/ssh:" "/persp-confs/"
        (lambda (file) (file-in-directory-p file package-user-dir))))
(add-to-list 'recentf-exclude no-littering-var-directory)
(add-to-list 'recentf-exclude no-littering-etc-directory)
(push (expand-file-name recentf-save-file) recentf-exclude)
(add-to-list 'recentf-filename-handlers #'abbreviate-file-name)

(defun my/+history-delete-old-duplicates (var elt &rest _)
  (when-let* ((hist (symbol-value var))
              ((and (listp hist) (integerp history-length)))
              (old (nthcdr 100 hist)))
    (setcdr old (delete elt (cdr old)))))
(advice-add #'add-to-history :before #'my/+history-delete-old-duplicates)

;;; savehist
(setq enable-recursive-minibuffers t  ; Allow commands in minibuffers
      history-length 1000
      savehist-additional-variables '(mark-ring
                                      global-mark-ring
                                      search-ring
                                      regexp-search-ring
                                      extended-command-history)
      savehist-autosave-interval 300)
(savehist-mode 1)

;;; saveplace
(setq save-place-forget-unreadable-files nil)

;;; Simple
(setq column-number-mode t
      line-number-mode t
      kill-whole-line t               ; Kill line including '\n'
      line-move-visual nil
      track-eol t                     ; Keep cursor at end of lines. Require line-move-visual is nil.
      set-mark-command-repeat-pop t)

(setq-default show-trailing-whitespace nil)

;; Prettify the process list
(with-no-warnings
  (defun my-list-processes--prettify ()
    "Prettify process list."
    (when-let* ((entries tabulated-list-entries))
      (setq tabulated-list-entries nil)
      (dolist (p (process-list))
        (when-let* ((val (cadr (assoc p entries)))
                    (name (aref val 0))
                    (pid (aref val 1))
                    (status (aref val 2))
                    (status (list status
                                  'face
                                  (if (memq status '(stop exit closed failed))
                                      'error
                                    'success)))
                    (buf-label (aref val 3))
                    (tty (list (aref val 4) 'face 'font-lock-doc-face))
                    (thread (list (aref val 5) 'face 'font-lock-doc-face))
                    (cmd (list (aref val 6) 'face 'completions-annotations)))
          (push (list p (vector name pid status buf-label tty thread cmd))
                tabulated-list-entries)))))
  (advice-add #'list-processes--refresh :after #'my-list-processes--prettify))

;;; Indent
(setq tab-always-indent 'complete)

;;; Misc
(if (boundp 'use-short-answers)
    (setq use-short-answers t)
  (fset 'yes-or-no-p 'y-or-n-p))

(setq-default fill-column 80
              tab-width 4
              indent-tabs-mode nil)

(setq visible-bell nil
      inhibit-compacting-font-caches t  ; Don’t compact font caches during GC
      ;; make-backup-files nil             ; Forbide to make backup files
      auto-save-default nil             ; Disable auto save

      uniquify-buffer-name-style 'post-forward-angle-brackets ; Show path if names are same
      adaptive-fill-regexp "[ t]+|[ t]*([0-9]+.|*+)[ t]*"
      adaptive-fill-first-line-regexp "^* *$"
      sentence-end "\\([。！？]\\|……\\|[.?!][]\"')}]*\\($\\|[ \t]\\)\\)[ \t\n]*"
      sentence-end-double-space nil
      word-wrap-by-category t ;按照中文折行
      ring-bell-function 'ignore ; 禁止响铃
      )
;; Backup files
(setq backup-directory-alist `(("\\.env$" . nil)
                               ("." . ,(expand-file-name
                                        "var/backups/"
                                        user-emacs-directory))))
(setq delete-old-versions -1
      version-control t)

(setq url-automatic-caching t)

;;; for backup walker
(defalias 'string-to-int 'string-to-number)  ; removed in 26.1
(defalias 'display-buffer-other-window 'display-buffer)

(defun my-backup-walker-refresh ()
  (let* ((index (cdr (assq :index backup-walker-data-alist)))
         (suffixes (cdr (assq :backup-suffix-list backup-walker-data-alist)))
         (prefix (cdr (assq :backup-prefix backup-walker-data-alist)))
         (right-file (concat prefix (nth index suffixes)))
         (right-version (format "%i" (backup-walker-get-version right-file)))
         diff-buff left-file left-version)
    (if (eq index 0)
        (setq left-file (cdr (assq :original-file backup-walker-data-alist))
              left-version "orig")
      (setq left-file (concat prefix (nth (1- index) suffixes))
            left-version (format "%i" (backup-walker-get-version left-file))))
    ;; we change this to go the other way here
    (setq diff-buf (diff-no-select right-file left-file nil 'noasync))
    (setq buffer-read-only nil)
    (delete-region (point-min) (point-max))
    (insert-buffer diff-buf)
    (set-buffer-modified-p nil)
    (setq buffer-read-only t)
    (force-mode-line-update)
    (setq header-line-format
          (concat (format "{{ ~%s~ → ~%s~ }} "
                          (propertize left-version 'face 'font-lock-variable-name-face)
                          (propertize right-version 'face 'font-lock-variable-name-face))
                  (if (nth (1+ index) suffixes)
                      (concat (propertize "<p>" 'face 'italic)
                              " ~"
                              (propertize (int-to-string
                                           (backup-walker-get-version (nth (1+ index) suffixes)))
                                          'face 'font-lock-keyword-face)
                              "~ ")
                    "")
                  (if (eq index 0)
                      ""
                    (concat (propertize "<n>" 'face 'italic)
                            " ~"
                            (propertize (int-to-string (backup-walker-get-version (nth (1- index) suffixes)))
                                        'face 'font-lock-keyword-face)
                            "~ "))
                  (propertize "<return>" 'face 'italic)
                  " open ~"
                  (propertize (propertize (int-to-string (backup-walker-get-version right-file))
                                          'face 'font-lock-keyword-face))
                  "~"))
    (kill-buffer diff-buf)))

(defun my-backup-walker-minor-mode-advice (orig-fun &optional arg)
  ":around advice for `backup-walker-minor-mode'.
Prepend a \"<m> toggle meow \" indicator to `header-line-format'
when the minor mode is activated, showing a keybinding hint for
toggling Meow states (normal/motion) in backup-walker buffers.

ORIG-FUN is the original `backup-walker-minor-mode' function.
ARG is passed through to ORIG-FUN."
  (let ((result (funcall orig-fun arg)))
    (when backup-walker-minor-mode
      (setq header-line-format
            (concat (propertize "<m>" 'face 'italic)
                    " toggle meow "
                    header-line-format)))
    result))


(with-eval-after-load 'backup-walker
  (advice-add 'backup-walker-refresh :override #'my-backup-walker-refresh)
  (advice-add 'backup-walker-minor-mode :around #'my-backup-walker-minor-mode-advice)

  (defvar-keymap backup-walker-user-key-map
    :doc "User key map for the backup-walker minor mode."
    "m" '("Meow switch state" . (lambda ()
                                  (interactive)
                                  (cond
                                   ((eq meow--current-state 'normal)
                                    (meow--switch-state 'motion)
                                    (message "Switch Meow motion state"))
                                   ((eq meow--current-state 'motion)
                                    (meow--switch-state 'normal)
                                    (message "Switch Meow normal state"))
                                   (t
                                    (message "Invalid Meow state"))))))

  (defvar backup-walker--overriding-element
    `((buffer-read-only . ,backup-walker-user-key-map))
    "Element for `emulation-mode-map-alists' used to override keys in `backup-walker-minor-mode'.
 This is an alist with `buffer-read-only' as the key and `backup-walker-user-key-map' as the value.
 When `backup-walker-minor-mode' is enabled, this element is added to `emulation-mode-map-alists' to
 give its keymap priority.  When the mode is disabled, the element is removed.  This mechanism is
 used to bind a key for switching Meow states (normal/motion) only within this minor mode.")

  (with-hook backup-walker-minor-mode
    (if backup-walker-minor-mode
        (progn
          (meow--switch-state 'motion)
          ;; use emulation-mode-map-alists raise keymap priority binding key for meow state switch.
          (add-to-list 'emulation-mode-map-alists backup-walker--overriding-element))
      (setq emulation-mode-map-alists
            (delq backup-walker--overriding-element emulation-mode-map-alists)))))

(global-set-keys
 '(("C-c e b" . backup-walker-start)))

(customize-set-variable 'kill-do-not-save-duplicates t)

;;; saveClipboard
;;Reference: https://emacsredux.com/blog/2026/04/07/stealing-from-the-best-emacs-configs/
(setq save-interprogram-paste-before-kill t)

(setq x-select-enable-clipboard-manager nil)
(setq x-selection-timeout 100)

(setq ad-redefinition-action 'accept)

(setq create-lockfiles nil)

(setq confirm-kill-processes nil)

;; (setq truncate-partial-width-windows nil)

(setq mouse-yank-at-point t)

(repeat-mode)

;; 增加长行处理性能
;; (setq-default bidi-display-reordering nil)
;; (setq bidi-inhibit-bpa t)
;; (setq bidi-paragraph-direction 'left-to-right)

;; from doom emacs
;; from roife emacs
;; [so-long] Workaround for long one-line file
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)

;; PERF: Disabling BPA makes redisplay faster, but might produce incorrect
;;   reordering of bidirectional text with embedded parentheses (and other
;;   bracket characters whose 'paired-bracket' Unicode property is non-nil).

;; Disable [bidirectional text] scanning for a modest performance
;; Will improve long line display performance
(setq bidi-inhibit-bpa t
      long-line-threshold 1000
      large-hscroll-threshold 1000
      syntax-wholeline-max 1000)

(add-hook 'after-init-hook #'global-so-long-mode)

(with-eval-after-load 'so-long
  (dolist (mode '(conf-mode text-mode))
    (add-to-list 'so-long-target-modes mode))

  (dolist (mode '(eldoc-mode
                  auto-composition-mode))
    (add-to-list 'so-long-minor-modes mode))

  (dolist (override '((bidi-display-reordering . nil)
                      (font-lock-maximum-decoration . 1)
                      (save-place-alist . nil)))
    (add-to-list 'so-long-variable-overrides override)))

;;; performance
;; Disable garbage collection when entering commands.
(setq garbage-collection-messages nil)    ;gc时显示消息
(setq byte-compile-warnings nil)    ;关闭字节编译警告

(add-hook 'minibuffer-setup-hook
          #'(lambda ()
              (setq gc-cons-threshold most-positive-fixnum)))
(add-hook 'minibuffer-exit-hook
          #'(lambda ()
              (setq gc-cons-threshold 800000)))

;; Optimization
(when sys/win32p
  (setq w32-get-true-file-attributes nil   ; decrease file IO workload
        w32-use-native-image-API t         ; use native w32 API
        w32-pipe-read-delay 0              ; faster IPC
        w32-pipe-buffer-size 65536))       ; read more at a time (64K, was 4K)
(unless sys/macp
  (setq command-line-ns-option-alist nil))
(unless sys/linuxp
  (setq command-line-x-option-alist nil))

;; Don't ping things that look like domain names.
(setq ffap-machine-p-known 'reject)

;;; Imenu
(setq imenu-max-item-length 100)

;;; Bookmark
(setq bookmark-save-flag 1)

;;; Auto Revert
(setopt global-auto-revert-non-file-buffers t
        auto-revert-verbose nil)
(global-auto-revert-mode)

;;; Emoji
(setq emoji-alternate-names
      '(("😂" "haha")
        ("👍" "好" "hc" "hao" "niu" "lh" "牛")
        ("🧐" "?" "啊" "a")
        ("😭" "悲" "大哭" "bei" "bw" "ku" "bs")))

;;; exec path from shell
(setq exec-path-from-shell-variables '("PATH" "MANPATH" "GOROOT" "GOPATH" "EDITOR" "PYTHONPATH" "GTAGSOBJDIRPREFIX"))

;; 设成nil 则不从 .zshrc 读 只从 .zshenv读（可以加快速度，但是需要你将环境变量相关的都放到 .zshenv 中，而非 .zshrc 中）
(setq exec-path-from-shell-arguments '("-l" )) ;remove -i read form .zshenv
;; Defer shell probe until after UI is up; PATH is ready before idle work.
(add-hook 'emacs-startup-hook #'exec-path-from-shell-initialize)

(add-hook 'after-init-hook
          (lambda ()
            (save-place-mode t)
            (recentf-mode t)))

;;; childframe
(defface posframe-border
  `((t (:inherit region)))
  "Face used by the `posframe' border."
  :group 'posframe)

(defvar posframe-border-width 2
  "Default posframe border width.")

(with-eval-after-load 'posframe
  (with-no-warnings
    (defun my-posframe--prettify-frame (&rest _)
      (set-face-background 'fringe nil posframe--frame))
    (advice-add #'posframe--create-posframe :after #'my-posframe--prettify-frame)

    (defun posframe-poshandler-frame-center-near-bottom (info)
      (cons (/ (- (plist-get info :parent-frame-width)
                  (plist-get info :posframe-width))
               2)
            (/ (+ (plist-get info :parent-frame-height)
                  (* 2 (plist-get info :font-height)))
               2)))))

;;; server
(defcustom user/serverp t
  "Is start server."
  :group 'user
  :type 'boolean)

(when user/serverp
  (add-hook 'after-init-hook
            #'server-mode))

;;; native comp
(add-hook 'window-setup-hook
          (lambda ()
            (when-let* ((buffer (get-buffer "*Async-native-compile-log*")))
              (switch-to-buffer-other-window buffer)
              (add-hook 'native-comp-async-all-done-hook
                        (lambda ()
                          (when-let* ((window (get-buffer-window buffer)))
                            (quit-window nil window)))))))

;;; Local Variables

;; Local Variables:
;; eval: (when user/hidden-outline (outline-hide-sublevels 2))
;; End:

(provide 'init-startup)
;;; init-startup.el ends here.
