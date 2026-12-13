;;; init-transient.el --- init transient menu        -*- lexical-binding: t; -*-

;; Copyright (C) 2024  lizqwer scott

;; Author: lizqwer scott <lizqwerscott@gmail.com>
;; Keywords: lisp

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

(with-eval-after-load 'transient
  (keymap-sets transient-map
    '(("<escape>" . transient-quit-all)
      ("q" . transient-quit-one))))

(with-eval-after-load 'calc
  (keymap-set calc-mode-map "C-o" #'casual-calc-tmenu))

(with-eval-after-load 'calendar
  (keymap-set calendar-mode-map "C-o" #'casual-calendar-tmenu))

(with-eval-after-load 'dired
  (keymap-set dired-mode-map "C-o" #'casual-dired-tmenu))

(with-eval-after-load 'isearch
  (keymap-set isearch-mode-map "C-o" #'casual-isearch-tmenu))

(with-eval-after-load 'isearch-mb
  (keymap-set isearch-mb-minibuffer-map "C-o" #'casual-isearch-tmenu))

(with-eval-after-load 'ibuffer
  (keymap-sets ibuffer-mode-map
    '(("C-o" . casual-ibuffer-tmenu)
      ("F" . casual-ibuffer-filter-tmenu)
      ("s" . casual-ibuffer-sortby-tmenu))))

(with-eval-after-load 're-builder
  (keymap-sets reb-mode-map
    '(("C-o" . casual-re-builder-tmenu)))
  (keymap-sets reb-lisp-mode-map
    '(("C-o" . casual-re-builder-tmenu))))

(with-eval-after-load 'info
  (keymap-set Info-mode-map "C-o" #'casual-info-tmenu))

(with-eval-after-load 'bookmark
  (keymap-set bookmark-bmenu-mode-map "C-o" #'casual-bookmarks-tmenu))

(with-eval-after-load 'org-agenda
  (keymap-set org-agenda-mode-map "C-o" #'casual-agenda-tmenu))

(with-eval-after-load 'bibtex
  (keymap-set bibtex-mode-map "C-o" #'casual-bibtex-tmenu))

(with-eval-after-load 'symbol-overlay
  (keymap-set symbol-overlay-map "C-o" #'casual-symbol-overlay-tmenu))

(with-eval-after-load 'image-mode
  (require 'casual-image)
  (keymap-set image-mode-map "C-o" #'casual-image-tmenu))

(with-eval-after-load 'compile
  (keymap-set compilation-mode-map "C-o" #'casual-compile-tmenu))

(with-eval-after-load 'csv-mode
  (keymap-set csv-mode-map "C-o" #'casual-csv-tmenu))

(with-eval-after-load 'org
  (keymap-set org-mode-map "C-o" #'casual-org-tmenu))

;; bind casual-editkit-main-tmenu
(global-set-keys
 '(("C-c e c" . casual-editkit-main-tmenu)))

(require 'lib-transient)
(pretty-transient-define-prefix transient-toggles ()
  "Toggles menu."
  :transient-non-suffix 'transient--do-stay
  [["Basic"
    ("w" "Sub or super word" toggle-sub-word-or-super-word
     :toggle (bound-and-true-p subword-mode) :transient t)
    ("e" "Electric pair" electric-pair-mode :toggle t :transient t)
    ("s" "Auto save" super-save-mode :toggle t :transient t)
    ("a" "Aggressive indent" global-aggressive-indent-mode :toggle t :transient t)
    ("c" "Centered cursor" global-centered-cursor-mode :toggle t :transient t)
    ("i" "Immersive translate" immersive-translate-auto-mode :toggle t :transient t)
    ("t" "Telega" +lizqwer/toggle-telega :toggle (get-buffer "*Telega Root*") :transient t)]

   ["Highlight"
    ("h l" "Line highlight" global-hl-line-mode :toggle t :transient t)
    ("h p" "Paren highlight" show-paren-mode :toggle t :transient t)
    ("h s" "Symbol overlay" symbol-overlay-mode :toggle t :transient t)
    ("h r" "Colorful" colorful-mode :toggle t :transient t)
    ("h w" "Whitespace"
     (setq-default show-trailing-whitespace
                   (not show-trailing-whitespace))
     :toggle show-trailing-whitespace :transient t)
    ("h d" "Rainbow delimiters" rainbow-delimiters-mode :toggle t :transient t)
    ("h i" "Indent bars" indent-bars-mode :toggle t :transient t)]

   ["Ui"
    ("n" "Line number" display-line-numbers-mode :toggle t :transient t)
    ("d" "Dark theme" +lizqwer/toggle-dark-theme
     :toggle (cl-find user/night-theme custom-enabled-themes) :transient t)
    ("T" "Transparent" +lizqwer/toggle-transparent
     :toggle (not (eq (frame-parameter (selected-frame) 'alpha-background) 100))
     :transient t)
    ("b" "Imenu list" imenu-list-smart-toggle :toggle (bound-and-true-p imenu-list-minor-mode) :transient t)

    ("o" "Outline" outli-mode :toggle t :transient t)
    ("m" "Move Style" +lizqwer/toggle-move-style
     :toggle (bound-and-true-p user/move-style-motion) :transient t)]

   ["Program"
    ("v" "Diff-hl mode" global-diff-hl-mode :toggle t :transient t)
    ("M" "Margin gutter" diff-hl-margin-mode :toggle t :transient t)
    ("E" "Debug on error" toggle-debug-on-error
     :toggle (default-value 'debug-on-error) :transient t)
    ("Q" "Debug on quit" toggle-debug-on-quit
     :toggle (default-value 'debug-on-quit) :transient t)
    ("k" "Keycast log" keycast-header-line-mode :toggle t :transient t)
    ("R" "Redacted mode" redacted-mode :toggle t :transient t)]

   ["Customize"
    ("S" "Customize save variable" customize-save-variable)
    ("C" "Customize set variable" customize-set-variable)
    ("G" "Customize set group" customize-group)
    ("r f" "rand favorite theme" a-random-theme)
    ("r d" "rand dark theme" random-theme-dark)
    ("r l" "rand light theme" random-theme-light)]

   ["LLM"
    ("l f" "llm free" my/switch-gptel-llm  :toggle (and (boundp 'gptel-model) (equal gptel-model user/ai-model-free)) :transient t)
    ("l c" "llm coder" my/switch-gptel-llm-coder :toggle (and (boundp 'gptel-model) (equal gptel-model user/ai-model-coder)) :transient t)]]

  [("q" "Quit" transient-quit-one)])

(global-set-keys
 '(("C-c T" . transient-toggles)
   ("<f6>" . transient-toggles)))

;;; straight package menu
(defun +lizqwer/straight-action (action prompt &optional is-yes)
  "Run the straight ACTION command, asking with PROMPT first.
ACTION is the suffix after \"straight-\" (e.g. \"check-all\").
IS-YES non-nil skips the `yes-or-no-p' confirmation."
  (let ((command (intern (format "straight-%s" action))))
    (if (or is-yes (yes-or-no-p (format "Run %s? " prompt)))
        (progn
          (call-interactively command)
          (message "run %s command finished" prompt))
      (message "cancel"))))

(defun +lizqwer/straight-action-multi (action prompt &optional filter is-yes)
  "Execute straight ACTION on multiple packages selected via `completing-read-multiple'.
ACTION is the suffix after \"straight-\" (e.g. \"pull-package\").
PROMPT is displayed in the minibuffer.
FILTER is called on each recipe in `straight--recipe-cache' to filter
the candidates offered by `completing-read-multiple'.
IS-YES when non-nil skips the `yes-or-no-p' confirmation."
  (let* ((command (intern (format "straight-%s" action)))
         (packages (completing-read-multiple
                    (concat prompt ": ")
                    (let ((pkgs nil))
                      (maphash (lambda (pkg recipe)
                                 (when (or (null filter)
                                           (funcall filter recipe))
                                   (push pkg pkgs)))
                               straight--recipe-cache)
                      (nreverse pkgs))
                    nil t)))
    (when (and packages
               (or is-yes
                   (yes-or-no-p (format "Run %s on %d package(s) %s? "
                                        prompt (length packages)
                                        (string-join packages ", ")))))
      (dolist (pkg packages)
        (message "[%d/%d] %s %s..."
                 (1+ (cl-position pkg packages :test #'equal))
                 (length packages) prompt pkg)
        (funcall command pkg))
      (message "%s finished for: %s" prompt (string-join packages ", ")))))

(transient-define-prefix straight-dispatch ()
  "Straight package manager menu."
  :transient-non-suffix 'transient--do-stay
  [["Check & Rebuild"
    ("c" "check all" (lambda ()
                       (interactive)
                       (+lizqwer/straight-action "check-all" "straight-check-all" t))
     :transient t)
    ("C" "check package" (lambda ()
                           (interactive)
                           (+lizqwer/straight-action "check-package" "straight-check-package" t))
     :transient t)
    ("r" "rebuild all" (lambda ()
                         (interactive)
                         (+lizqwer/straight-action "rebuild-all" "straight-rebuild-all"))
     :transient t)
    ("R" "rebuild package" (lambda ()
                             (interactive)
                             (+lizqwer/straight-action "rebuild-package"
                                                       "straight-rebuild-package"))
     :transient t)]
   ["Fetch & Pull"
    ("f" "fetch all" (lambda ()
                       (interactive)
                       (+lizqwer/straight-action "fetch-all" "straight-fetch-all"))
     :transient t)
    ("F" "fetch packages" (lambda ()
                            (interactive)
                            (+lizqwer/straight-action-multi "fetch-package" "Fetch packages"
                                                            #'straight--installed-p t))
     :transient t)
    ("p" "pull all" (lambda ()
                      (interactive)
                      (+lizqwer/straight-action "pull-all" "straight-pull-all"))
     :transient t)
    ("P" "pull packages" (lambda ()
                           (interactive)
                           (+lizqwer/straight-action-multi "pull-package" "Pull packages"
                                                           #'straight--installed-p t))
     :transient t)]
   ["Push & Merge"
    ("u" "push all" (lambda ()
                      (interactive)
                      (+lizqwer/straight-action "push-all" "straight-push-all"))
     :transient t)
    ("U" "push package" (lambda ()
                          (interactive)
                          (+lizqwer/straight-action "push-package" "straight-push-package"))
     :transient t)
    ("m" "merge all" (lambda ()
                       (interactive)
                       (+lizqwer/straight-action "merge-all" "straight-merge-all"))
     :transient t)
    ("M" "merge package" (lambda ()
                           (interactive)
                           (+lizqwer/straight-action "merge-package" "straight-merge-package"))
     :transient t)]
   ["Normalize & Versions"
    ("n" "normalize all" (lambda ()
                           (interactive)
                           (+lizqwer/straight-action "normalize-all" "straight-normalize-all"))
     :transient t)
    ("N" "normalize package" (lambda ()
                               (interactive)
                               (+lizqwer/straight-action "normalize-package"
                                                         "straight-normalize-package"))
     :transient t)
    ("v" "freeze" (lambda ()
                    (interactive)
                    (+lizqwer/straight-action "freeze-versions" "straight-freeze-versions"))
     :transient t)
    ("V" "thaw" (lambda ()
                  (interactive)
                  (+lizqwer/straight-action "thaw-versions" "straight-thaw-versions"))
     :transient t)]
   ["Watch & Prune"
    ("w" "start watcher" (lambda ()
                           (interactive)
                           (+lizqwer/straight-action "watcher-start" "straight-watcher-start"))
     :transient t)
    ("W" "quit watcher" (lambda ()
                          (interactive)
                          (+lizqwer/straight-action "watcher-quit" "straight-watcher-quit"))
     :transient t)
    ("k" "prune build" (lambda ()
                         (interactive)
                         (+lizqwer/straight-action "prune-build" "straight-prune-build")))
    ("l" "list overview" straight-overview)]
   ["Recipe & Visit"
    ("g" "get recipe" (lambda ()
                        (interactive)
                        (+lizqwer/straight-action "get-recipe" "straight-get-recipe" t)))
    ("G" "pull recipes" (lambda ()
                          (interactive)
                          (+lizqwer/straight-action "pull-recipe-repositories"
                                                    "straight-pull-recipe-repositories")))
    ("o" "visit package" (lambda ()
                           (interactive)
                           (+lizqwer/straight-action "visit-package" "straight-visit-package" t)))
    ("O" "visit website" (lambda ()
                           (interactive)
                           (+lizqwer/straight-action "visit-package-website"
                                                     "straight-visit-package-website" t)))]
   ["Package"
    ("e" "use package" (lambda ()
                         (interactive)
                         (+lizqwer/straight-action "use-package" "straight-use-package"))
     :transient t)
    ("E" "remove unused repos" (lambda ()
                                 (interactive)
                                 (+lizqwer/straight-action "remove-unused-repos"
                                                           "straight-remove-unused-repos")))]]
  [("q" "Quit" transient-quit-one)])

(global-set-keys
 '(("C-c T" . transient-toggles)
   ("<f6>" . transient-toggles)))

(provide 'init-transient)
;;; init-transient.el ends here
