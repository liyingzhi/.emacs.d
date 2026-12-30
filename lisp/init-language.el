;;; init-language.el --- init language package       -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;;; gt
(require 'init-gt)

;;; immersive-translate

(setopt immersive-translate-backend 'trans)

(when user/load-elfeed
  (add-hook 'elfeed-show-mode-hook #'immersive-translate-setup))

(add-hook 'nov-pre-html-render-hook #'immersive-translate-setup)


;;; dict
(setopt quick-sdcv-dictionary-prefix-symbol "►"
        quick-sdcv-ellipsis " ▼"
        quick-sdcv-dictionary-data-dir (expand-file-name "config/dict" user-emacs-directory))

(add-hook 'quick-sdcv-mode-hook #'goto-address-mode)

;;; menu
(require 'transient)

(transient-define-prefix language-dispatch ()
  "Language tools menu."
  [["Dict"
    ("d" "sdcv dict point" quick-sdcv-search-at-point)
    ("D" "sdcv dict input" quick-sdcv-search-input)
    ("f" "fanyi point" gt-translate-prompt)
    ("F" "fanyi input" gt-translate-prompt-with-simple-dict)]
   ["English"
    ("t" "show (en->zh) with taker" gt-translate)
    ("b" "translate (en->zh) buffer" gptel-translate-buffer)
    ("." "translate (en->zh) at point" gptel-translate-at-point)
    ("e" "insert (*->en) with prompt"
     (lambda ()
       (interactive)
       (activate-input-method default-input-method)
       (call-interactively #'gptel-translate-to-english-insert)))]
   ["Speech"
    ("w" "whisper run" whisper-run)
    ("W" "whisper file" whisper-file)
    ("v" "speak content around point" gt-speak)]
   ["Preset"
    ("g" "(en->zh) with taker & prompt" gt-translate-prompt)
    ("G" "(en->zh) with input" gt-translate-prompt-with-simple-dict)
    ("u" "text utility" gt-use-text-utility)
    ("k" "show (ko->zh) with taker" gt-use-korean-gt)
    ("s" "gt setup" gt-setup)]]
  [("q" "Quit" transient-quit-one)])

;;; spell — load wucuo on first prog/text buffer instead of at startup
(defun user/require-init-spell ()
  "Load spell configuration once, then start wucuo in this buffer."
  (require 'init-spell)
  (remove-hook 'prog-mode-hook #'user/require-init-spell)
  (remove-hook 'text-mode-hook #'user/require-init-spell)
  (when (derived-mode-p 'prog-mode 'text-mode)
    (wucuo-start)))

(add-hook 'prog-mode-hook #'user/require-init-spell)
(add-hook 'text-mode-hook #'user/require-init-spell)

;;; input — rime/pyim configs register via with-eval-after-load
(setq default-input-method "rime")

(require 'init-pyim)

(when (equal default-input-method "rime")
  (require 'init-rime))

(global-set-keys
 '(("<menu>" . whisper-run)))

(provide 'init-language)
;;; init-language.el ends here
