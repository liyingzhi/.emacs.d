;;; init-key.el --- key                              -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;;; Kitty Keyboard protocol in Emacs (kkp)
(unless (display-graphic-p)
  (wait-packages! '(kkp))
  (with-hook 'tty-setup-hook
    (global-kkp-mode +1)))

;;; repeat mode
(setopt repeat-exit-timeout 5) ;; exit after 5 seconds of inactivity

;;; key binds
;; 共享按键的三种接入方式：
;; - 低优先级：作为 mode keymap 的 parent，用 `:parent' 或
;;   `set-keymap-parent' 接入；mode 自身及 minor mode 的按键优先。
;;   派生模式的 keymap 需要与原有 parent 组合（`make-composed-keymap'），
;;   否则会顶掉派生模式继承来的按键。
;; - 同优先级：用 `make-composed-keymap' 组合自定义 map 与当前 mode keymap，
;;   再放回 mode keymap 原来的槽位，而不是作为 parent 或 emulation map。
;;   - 当前 buffer：`(use-local-map (make-composed-keymap custom
;;     (current-local-map)))'
;;   - 已知 mode map 变量：`(setq foo-mode-map
;;     (make-composed-keymap custom foo-mode-map))'（只影响之后进入的 buffer；
;;     已有 buffer 需重新 `use-local-map'）
;;   组合中前面的 map（含其 parent）优先；minor mode/Meow 仍优先于组合。
;; - 高优先级：用 `define-mode-keymap' 或 `mode-keymap-priority' 接入
;;   `emulation-mode-map-alists'，优先于 Meow 等按键。
(defvar-keymap my/common-keys-map
  :doc "Common keys shared by Help and other read-only modes.
Attach it with `set-keymap-parent' for low priority, compose it with
`make-composed-keymap' into the mode map slot for the same priority, or use
`mode-keymap-priority' when it should take precedence over Meow."
  "h" #'meow-left
  "j" #'meow-next
  "k" #'meow-prev
  "l" #'meow-right
  "x" #'meow-line
  "o" #'meow-tree-sitter-block
  "O" #'meow-to-block
  ";" #'meow-reverse
  "y" #'meow-save
  "w" #'meow-mark-word
  "W" #'meow-mark-symbol
  "L" #'meow-right-expand
  "H" #'meow-left-expand
  "J" #'meow-next-expand
  "K" #'meow-prev-expand
  "m" #'describe-mode
  "M" #'my/meow-state--toggle-between-normal-motion
  "M-<left>" #'previous-buffer-dedicated-window
  "M-<right>" #'next-buffer-dedicated-window)

(global-set-keys
 '(("M-<left>" . previous-buffer)
   ("M-<right>" . next-buffer)
   ;; ("M-<left>" . bury-buffer)
   ;; ("M-<right>" . unbury-buffer)
   ))

(global-set-keys
 '(("M-+" . shift-number-up)
   ("M-_" . shift-number-down)))

(global-set-keys
 '(("RET" . newline-and-indent)
   (("s-n" "M-n") . scroll-up-1/3)
   (("s-p" "M-p") . scroll-down-1/3)
   (("M-N" "s-N") . scroll-other-window-up-1/3)
   (("M-P" "s-P") . scroll-other-window-down-1/3)

   (("M-}") . forward-paragraph)
   (("M-{") . backward-paragraph)

   (("s-x" "M-x") . execute-extended-command)
   ("C-s-f" . forward-sexp)
   ("C-s-b" . backward-sexp)

   ("C-c y n" . +lizqwer/copy-file-name-to-clipboard)
   ("C-c y p" . +lizqwer/copy-file-path-to-clipboard)

   ("C-c y f" . +lizqwer/copy-current-function-name-to-clipboard)))

(global-set-keys
 '(("C-M-c" . kill-emacs)
   ("C-M-r" . restart-emacs)
   ("C-M-y" . my/copy-current-line)
   ("C-M-e" . my/select-end-of-buffer-to-point)))

;; repeat for scroll up
(defvar-keymap scroll-repeat-map
  :repeat (:hints ((scroll-up-1/3 . "next 1/3")
                   (scroll-down-1/3 . "prev 1/3")))
  "n" #'scroll-up-1/3
  "p" #'scroll-down-1/3)

(defvar-keymap scroll-other-window-repeat-map
  :repeat (:hints ((scroll-other-window-up-1/3 . "next 1/3 (other)")
                   (scroll-other-window-down-1/3 . "prev 1/3 (other)")))
  "n" #'scroll-other-window-up-1/3
  "p" #'scroll-other-window-down-1/3)

(with-eval-after-load 'compile
  (keymap-sets compilation-mode-map
    '(("s-n" . compilation-next-error)
      ("s-p" . compilation-previous-error))))

(keymap-sets Info-mode-map
  '(("j" . next-line)
    ("k" . previous-line)))

(defun consult-fd-in-home ()
  "Search for files in the user's home directory using `consult-fd'.
This command wraps `consult-fd', a file search utility that uses the fd program,
and automatically sets the starting directory to the user's home directory (
represented by \"~\")."
  (interactive)
  (consult-fd "~"))

(defun consult-line-current-screen ()
  "Search for matching lines in the text currently visible on screen.
This is a wrapper around the `consult-line' command that restricts the search
to the region between the top (window-start) and bottom (window-end) of the
current window."
  (interactive)
  (let ((start (window-start))
        (end (window-end (selected-window) t)))
    (save-restriction
      (narrow-to-region start end)
      (consult-line))))

(defun switch-*scratch*-buffer ()
  (interactive)
  (switch-to-buffer "*scratch*"))

;; Buffer menu is now bound directly under the "C-c b" prefix.
(global-set-keys
 '(("C-c b b" . ("Switch buffer" . consult-buffer))
   ("C-c b B" . ("Switch buffer other window" . consult-buffer-other-window))
   ("C-c b I" . ("ibuffer" . ibuffer-refersh))
   ("C-c b j" . ("Magit buffer" . consult-magit))
   ("C-c b k" . ("Kill buffer" . kill-buffer-and-window))
   ("C-c b r" . ("Revert buffer" . revert-buffer-quick))
   ("C-c b h" . ("bury buffer" . bury-buffer))
   ("C-c b l" . ("unbury buffer" . unbury-buffer))
   ("C-c b s" . ("Save buffer" . save-buffer))
   ("C-c b S" . ("Switch *scratch* buffer" . switch-*scratch*-buffer))
   ("C-c b c" . ("Clone indirect buffer OW" . clone-indirect-buffer-other-window))))

;; `telega' is only loaded when one of its commands is first used.
(autoload 'telega-switch-buffer "init-telega" nil t)
(autoload 'telega-switch-important-chat "init-telega" nil t)
(autoload 'telega-chat-with "init-telega" nil t)

(global-set-keys
 '(("C-c b T" . ("Switch telega buffers" . telega-switch-buffer))
   ("C-c b i" . ("Switch telega important chat" . telega-switch-important-chat))
   ("C-c b t" . ("Switch telega chat" . telega-chat-with))))

;; File menu is now bound directly, with the FileAction entries under the
;; "C-c f a" prefix.
(global-set-keys
 '(("C-c f f" . ("Find file" . find-file))
   ("C-c f o" . ("Find other file" . ff-find-other-file))
   ("C-c f F" . ("Find file other window" . find-file-other-window))
   ("C-c f s" . ("Fuzzy search" . consult-fd))
   ("C-c f r" . ("Recent file" . consult-recent-file))
   ("C-c f h" . ("Find in main dir" . (lambda ()
                                        (interactive)
                                        (ido-find-file-in-dir "~/"))))
   ("C-c f p" . ("Find in project" . (lambda ()
                                       (interactive)
                                       (require 'project)
                                       (ido-find-file-in-dir "~/MyProject"))))
   ("C-c f c" . ("Find custom file" . find-custom-file))))

;; `bufferfile' is only loaded when one of its commands is first used.
(autoload 'bufferfile-copy "init-bufferfile" nil t)
(autoload 'bufferfile-delete "init-bufferfile" nil t)
(autoload 'bufferfile-rename "init-bufferfile" nil t)

;; Name the `C-c' menus in which-key, so it shows their titles instead of
;; "+prefix" (the first seven used to be `one-key' menus).
(which-key-add-key-based-replacements
  "C-c a"   "Agenda"
  "C-c b"   "Buffer"
  "C-c d"   "Jump Dir"
  "C-c f"   "File"
  "C-c f a" "FileAction"
  "C-c i"   "Insert"
  "C-c j"   "Code"
  "C-c l"   "Tab Bar"
  "C-c o"   "Org"
  "C-c p"   "Project"
  "C-c s"   "Search"
  "C-c T"   "Toggles"
  "C-c u"   "Useful"
  "C-c w"   "Window"
  "C-c y"   "Yank"
  "C-c z"   "Language")

(global-set-keys
 '(("C-c f a c" . ("Copy File name" . +lizqwer/copy-file-name-to-clipboard))
   ("C-c f a C" . ("Copy this file to" . bufferfile-copy))
   ("C-c f a p" . ("Copy File Path" . +lizqwer/copy-file-path-to-clipboard))
   ("C-c f a d" . ("Delete this file" . bufferfile-delete))
   ("C-c f a r" . ("Rename this file" . bufferfile-rename))
   ("C-c f a b" . ("Browse this file" . browse-this-file))
   ("C-c f a e" . ("Dired open" . dired-do-open-default))
   ("C-c f a a" . ("add file to gptel content" . gptel-context-add))))


;; Useful menu is now bound directly under the "C-c u" prefix (its old leader
;; key), so `SPC u <key>' keeps working through the `C-c' leader map.
;; `init-peek' configures `peek-overlay-dwim' and is not loaded anywhere else.
(autoload 'peek-overlay-dwim "init-peek" nil t)

(global-set-keys
 '(("C-c u S" . ("Sudo edit find file" . sudo-edit-find-file))
   ("C-c u e" . ("Toggle sdcv" . lsp-bridge-toggle-sdcv-helper))
   ("C-c u D" . ("Docker" . docker))
   ("C-c u P" . ("peek code" . peek-overlay-dwim))
   ("C-c u d" . ("Devdocs" . devdocs-lookup))
   ("C-c u s" . ("screenshot" . screenshot))
   ("C-c u C" . ("Insert color" . my-insert-color-hex))
   ("C-c u g" . ("gptel" . gptel))
   ("C-c u G" . ("gptel menu" . gptel-menu))
   ("C-c u r" . ("gptel-write" . gptel-rewrite))
   ("C-c u h" . ("gptel aibo" . gptel-aibo))
   ("C-c u H" . ("gptel agent" . gptel-agent))
   ("C-c u a" . ("ai code / agent shell" . (lambda ()
                                             (interactive)
                                             (if user/ai-code-interface
                                                 (ai-code-menu)
                                               (agent-shell)))))
   ("C-c u A" . ("agent shell" . agent-shell))
   ("C-c u c" . ("gptel global chat" . agental-global-chat))
   ("C-c u p" . ("gptel project chat" . agental-project-chat))
   ("C-c u o" . ("Casual-main-tmenu" . casual-editkit-main-tmenu))
   ("C-c u t" . ("llm task with gt engine" . my/gt-ai-oneshot))
   ("C-c u I" . ("Up-down convert dispatch" . my/string-convert-dispatch))
   ("C-c u j" . ("Calculator" . calc))))

(defun lsp-diagnostic ()
  (interactive)
  (pcase user/lsp-client
    ('eglot
     (pcase user/diagnostic
       ('flymake
        (call-interactively #'consult-flymake))
       ('flycheck
        (call-interactively #'consult-flycheck))))
    ('lsp-bridge
     (autoload #'diagnostic-tmenu "init-lsp-bridge" nil t)
     (call-interactively #'diagnostic-tmenu))))

(defun lsp-rename ()
  (interactive)
  (pcase user/lsp-client
    ('eglot
     (call-interactively #'refactor-rename))
    ('lsp-bridge
     (autoload #'lsp-bridge-rename "init-lsp-bridge" nil t)
     (call-interactively #'lsp-bridge-rename))))
(defun lsp-restart ()
  (interactive)
  (pcase user/lsp-client
    ('eglot
     (call-interactively #'eglot-shutdown)
     (call-interactively #'eglot))
    ('lsp-bridge
     (autoload #'lsp-bridge-restart-process "init-lsp-bridge" nil t)
     (call-interactively #'lsp-bridge-restart-process))))

(defun lsp-code-action ()
  (interactive)
  (pcase user/lsp-client
    ('eglot
     (call-interactively #'eglot-code-actions))
    ('lsp-bridge
     (autoload #'lsp-bridge-code-action "init-lsp-bridge" nil t)
     (call-interactively #'lsp-bridge-code-action))))

(defun lsp-search-symbol ()
  (interactive)
  (pcase user/lsp-client
    ('eglot
     (call-interactively #'consult-eglot-symbols))
    ('lsp-bridge
     (autoload #'lsp-bridge-workspace-list-symbols "init-lsp-bridge" nil t)
     (call-interactively #'lsp-bridge-workspace-list-symbols))))

(defun code-peek ()
  (interactive)
  (pcase user/lsp-client
    ('eglot
     (if (bound-and-true-p citre-mode)
         (call-interactively #'citre-peek)
       (message "Eglot not support peek")))
    ('lsp-bridge
     (autoload #'lsp-bridge-peek "init-lsp-bridge" nil t)
     (call-interactively #'lsp-bridge-peek))))

(defun code-ace-peek ()
  (interactive)
  (if (equal user/lsp-client 'eglot)
      (if (bound-and-true-p citre-mode)
          (call-interactively #'citre-ace-peek)
        (message "Eglot not support peek"))
    (message "lsp-bridge not support peek")))


;; Code menu is now bound directly under the "C-c j" prefix (its old leader
;; key), so `SPC j <key>' keeps working through the `C-c' leader map.
;; `init-format' is not required anywhere else, so keep it lazy.
(autoload 'format-code-buffer "init-format" nil t)

(global-set-keys
 '(("C-c j f" . ("Format code" . format-code-buffer))
   ("C-c j d" . ("Diagnostic" . lsp-diagnostic))
   ("C-c j r" . ("Lsp rename" . lsp-rename))
   ("C-c j R" . ("Lsp restart" . lsp-restart))
   ("C-c j a" . ("Lsp code action" . lsp-code-action))
   ("C-c j s" . ("Lsp search symbol" . lsp-search-symbol))
   ("C-c j p" . ("Code peek" . code-peek))
   ("C-c j P" . ("Code ace peek" . code-ace-peek))
   ("C-c j w" . ("Flyspell buffer" . flyspell-buffer))))

;; Org menu is now bound directly under the "C-c o" prefix.
(global-set-keys
 '(("C-c o c" . ("Open org capture" . org-capture))
   ("C-c o l" . ("Org store link" . org-store-link))
   ("C-c o i" . ("Org insert link dwim" . ar/org-insert-link-dwim))
   ("C-c o s" . ("Org search" . consult-notes))
   ("C-c o p" . ("Org dslide-desk" . my/dslide-deck-start-dwim))
   ("C-c o P" . ("Org present" . arg-toggle-presentation))
   ("C-c o o" . ("Org olivetti" . ews-olivetti))
   ("C-c o t" . ("Org toggle" . transient-org-toggles))
   ("C-c o T" . ("Vterm" . multi-vterm-open))
   ("C-c o m" . ("Media note" . org-media-note-show-interface))
   ("C-c o w" . ("Wait for process" . my/org-wait-for-process))
   ("C-c o d" . ("Denote" . denote-open-or-create))))

;; Insert menu is now bound directly under the "C-c i" prefix (its old leader
;; key and its meow insert-state key), so `SPC i <key>' keeps working through
;; the `C-c' leader map.
(global-set-keys
 '(("C-c i i" . ("Insert import" . insert-import))
   ("C-c i j" . ("Insert json to type" . quicktype))
   ("C-c i t" . ("Insert hl-todo key" . hl-todo-insert))
   ("C-c i e" . ("Insert org emphasize" . org-emphasize))
   ("C-c i w" . ("Insert org url link" . org-web-tools-insert-link-for-url))))

;;; symbol-overlay and symbol-overlay-mc
(global-set-keys
 '(("M-a" . symbol-overlay-mc-mark-all)
   ("M-i" . symbol-overlay-put)))

;;; webjump
;; (lazy-load-global-keys
;;  '(("C-c /" . webjump))
;;  "init-webjump")

(global-set-key (kbd "C-c /")
                #'google-this)

;;; yank
(global-set-key (kbd "M-y") #'consult-yank-pop)

;;; rg
(lazy-load-global-keys
 '(("M-s R" . rg-menu)
   ("M-s r" . rg))
 "init-rg")

;;; search key menu
(global-set-keys
 '(("M-s j" . color-rg-search-input)
   ("M-s p" . color-rg-search-input-in-project)
   ("M-s P" . project-find-regexp)))

(lazy-load-global-keys
 '(("M-s B" . webjump))
 "init-webjump")

(lazy-load-global-keys
 '(("M-s G" . google-tmenu))
 "init-google-this")

(lazy-load-global-keys
 '(("M-s w" . consult-omni-multi))
 "init-consult-omni")

(lazy-load-global-keys
 '(("M-s t" . hl-todo-rg-project)
   ("M-s T" . hl-todo-rg))
 "lib-hl-todo")

(defvar-keymap my-pager-map
  :doc "Keymap with paging commands"
  "C-l" 'recenter-top-bottom
  "M-P" 'scroll-other-window-down-1/3
  "s-P" 'scroll-other-window-down-1/3
  "M-N" 'scroll-other-window-up-1/3
  "s-N" 'scroll-other-window-up-1/3

  "d" (lambda ()
        (interactive)
        (pixel-scroll-precision-interpolate
         (- (floor (window-text-height nil t) 2))
         nil 1))

  "u" (lambda ()
        (interactive)
        (pixel-scroll-precision-interpolate
         (floor (window-text-height nil t) 2)
         nil 1))
  "S-SPC" 'scroll-down-command)

(let ((scrolling (propertize  "SCRL" 'face '(:inherit highlight)))
      ml-buffer)
  (defalias 'my/easy-page
    (lambda ()
      (interactive)
      (when (eq (window-buffer (selected-window))
                (current-buffer))
        (setq ml-buffer (current-buffer))
        (add-to-list 'mode-line-format scrolling)
        (set-transient-map
         my-pager-map t
         (lambda () (with-current-buffer ml-buffer
                      (setq mode-line-format
                            (delete scrolling mode-line-format)))))))))

;; (global-set-keys '(("C-c SPC" . my/easy-page)))

;;; consult
(global-set-keys
 '(("M-s l" . consult-line)
   ("M-s L" . consult-line-multi)
   ("M-s i" . consult-imenu)
   ("M-s I" . consult-imenu-multi)
   ("M-s e" . consult-symbol)
   ("M-s o" . consult-outline)
   ("M-s b" . consult-bookmark)
   ("M-s u" . consult-isearch-history)
   ("M-s y" . consult-yasnippet)
   ("M-s m" . consult-global-mark)
   ("M-s n" . consult-notes)
   ("M-s d" . consult-denote-grep)
   ("M-s f" . ("Search file in home" . consult-fd-in-home))
   ("M-s D" . ("Search dir" . consult-fd-dir))
   ("C-h C-e" . consult-symbol)))

(provide 'init-key)
;;; init-key.el ends here
