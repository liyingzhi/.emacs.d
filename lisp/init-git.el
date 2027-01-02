;;; init-git.el --- init package about git           -*- lexical-binding: t; -*-

;; Copyright (C) 2025  lizqwer scott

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

(autoload #'unpackaged/magit-status "lib-git" nil t)
(autoload #'unpackaged/magit-project-status "lib-git" nil t)
(autoload #'consult-switch-git-status-buffer "lib-git" nil t)

;;; vc
(setq vc-handled-backends '(Git)
      vc-follow-symlinks t)

;;; ediff
(setopt ediff-split-window-function 'split-window-horizontally
        ediff-window-setup-function 'ediff-setup-windows-plain)

(setopt ediff-keep-variants nil
        ediff-make-buffers-readonly-at-startup nil
        ediff-merge-revisions-with-ancestor t
        ediff-show-clashes-only t)

(add-hook 'ediff-startup-hook
          (lambda ()
            (dolist (buffer (list ediff-buffer-A ediff-buffer-B ediff-buffer-C))
              (when buffer
                (with-current-buffer buffer
                  (outline-show-all))))))

(with-eval-after-load 'ediff
  (casual-ediff-install)
  (add-hook 'ediff-keymap-setup-hook
            (lambda ()
              (keymap-set ediff-mode-map "C-o" #'casual-ediff-tmenu))))

;;; inline-diff
(with-eval-after-load 'inline-diff
  (keymap-sets (inline-diff-overlay-map inline-diff-repeat-map)
    '(("M-a" . nil)
      ("M-k" . nil)
      ("SPC" . inline-diff-apply)
      ("DEL" . inline-diff-reject))))

;;; difftastic
;; Add commands to a `magit-difftastic'
(eval-after-load 'magit-diff
  '(transient-append-suffix 'magit-diff '(-1 -1)
     [("D" "Difftastic diff (dwim)" difftastic-magit-diff)
      ("S" "Difftastic show" difftastic-magit-show)]))

(with-hook magit-blame-read-only-mode-hook
  (keymap-binds magit-blame-read-only-mode-map
    ("D" . difftastic-magit-show)
    ("S" . difftastic-magit-show)))

(unless (executable-find "difft")
  (message "Not find difft, Need install difftastic."))

;;; diff-mode
(with-eval-after-load 'diff-mode
  (setq diff-default-read-only t
        diff-font-lock-syntax 'hunk-also)
  (keymap-unset diff-mode-shared-map "k"))

;;; magit
(add-hook 'emacs-startup-hook
          (lambda ()
            (run-with-idle-timer 1 nil #'(lambda ()
                                           (require 'magit)))))

;; ANCHOR: magit-todos keyword text
;; (require 'magit-todos)
;; (with-eval-after-load 'magit
;;   (magit-todos-mode 1))

(with-eval-after-load 'magit
  (setq magit-diff-refine-hunk t
        ;; dont paint whitespace
        magit-diff-paint-whitespace nil
        ;; Don't autosave repo buffers. This is too magical
        magit-save-repository-buffers nil
        ;; Don't display parent/related refs in commit buffers; they are rarely helpful and only add to runtime costs.
        magit-revision-insert-related-refs nil
        magit-diff-use-indicator-faces t
        magit-diff-highlight-trailing nil
        ;; Avoid opening a potentially large diff buffer automatically on commit
        magit-commit-show-diff nil)

  (setq magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1)
  (setq magit-format-file-function #'magit-format-file-nerd-icons)

  (setq magit-status-initial-section '(((unstaged) (status)) 1))

  (keymap-unset magit-status-mode-map "M-n")
  (keymap-unset magit-status-mode-map "M-p")

  (add-hook 'magit-status-sections-hook
            #'magit-insert-worktrees t)

  (keymap-sets with-editor-mode-map
    '(("C-o" . git-commit-insert-trailer))))

(with-eval-after-load 'magit-log
  ;; Set `magit-log-margin' value in :init as many other variables will be
  ;; dynamically set based on its value when `magit-log' is loaded.
  ;; (setq magit-log-margin '(t age magit-log-margin-width t 18)) ;Default value
  ;; Show the commit ages with 1-char time units
  ;;   minute->m, hour->h, day->d, week->w, month->M, year->Y
  ;; Also reduce the author column width to 11 as the author name is being
  ;; abbreviated below.
  (setq magit-log-margin '(t age-abbreviated magit-log-margin-width :author 11))
  (require 'lib-git)
  (advice-add 'magit-log-format-margin :filter-args #'+magit-log--abbreviate-author))

(with-eval-after-load 'magit
  (require 'forge)
  (require 'magit-delta)

  (setq magit-delta-hide-plus-minus-markers nil)

  ;;;; Performance: opt-in heavy features (disabled by default)
  ;; Keep these off unless needed, then enable manually:
  ;; - `magit-wip-mode' is global; it spawns a git process on every save and
  ;;   before each stage/commit, costly on large repos.
  ;; (magit-wip-mode 1)
  ;; - `magit-delta-mode' is buffer-local; enable it with "=" in
  ;;   `magit-mode-map' (bound below) or via the Forge/Delta dispatch entry.
  ;; (add-hook 'magit-mode-hook #'(lambda ()
  ;;                                (magit-delta-mode 1)))

  ;;;; >>> my/magit-delta config workaround BEGIN (2026-12-17)
  ;; `magit-delta-mode' is written as a global minor mode: it adds its
  ;; wash function to the global `magit-diff-wash-diffs-hook' and mutates
  ;; global face/refine state.  Keep all of that buffer-local so killing a
  ;; status buffer cannot leak delta into later buffers.
  (defun my/magit-delta-mode--localize (orig &rest args)
    "Run ORIG with ARGS, keeping magit-delta's state buffer-local."
    (setq-local magit-diff-refine-hunk
                (if (local-variable-p 'magit-diff-refine-hunk)
                    magit-diff-refine-hunk
                  (default-value 'magit-diff-refine-hunk)))
    (setq-local face-remapping-alist
                (copy-tree
                 (if (local-variable-p 'face-remapping-alist)
                     face-remapping-alist
                   (default-value 'face-remapping-alist))))
    (setq-local magit-delta--magit-diff-refine-hunk--orig-value
                (if (local-variable-p 'magit-delta--magit-diff-refine-hunk--orig-value)
                    magit-delta--magit-diff-refine-hunk--orig-value
                  (default-value 'magit-delta--magit-diff-refine-hunk--orig-value)))
    (let ((result (apply orig args)))
      (let ((hook 'magit-diff-wash-diffs-hook)
            (fn #'magit-delta-call-delta-and-convert-ansi-escape-sequences))
        (remove-hook hook fn)
        (if (bound-and-true-p magit-delta-mode)
            (add-hook hook fn nil t)
          (remove-hook hook fn t)))
      result))
  (advice-add 'magit-delta-mode :around #'my/magit-delta-mode--localize)

  ;; Only run delta in a buffer where the mode is actually on, even if a
  ;; stale global hook entry exists.
  (defun my/magit-delta--respect-mode (orig &rest args)
    "Call ORIG with ARGS only when `magit-delta-mode' is on here."
    (when (bound-and-true-p magit-delta-mode)
      (apply orig args)))
  (advice-add 'magit-delta-call-delta-and-convert-ansi-escape-sequences
              :around #'my/magit-delta--respect-mode)

  ;; Lazy file diffs bypass `magit-diff-wash-diffs-hook', so delta cannot
  ;; see them.  Use the normal diff wash path while delta is enabled; keep
  ;; lazy file diffs for buffers that do not use delta.
  (defun my/magit-delta--disable-lazy-file-diffs (orig &rest args)
    "Use normal file diffs while `magit-delta-mode' is enabled."
    (and (not (bound-and-true-p magit-delta-mode))
         (apply orig args)))

  (when (fboundp 'magit-diff--use-lazy-file-diffs-p)
    (advice-add 'magit-diff--use-lazy-file-diffs-p :around
                #'my/magit-delta--disable-lazy-file-diffs))
  ;;;; <<< my/magit-delta config workaround END (2026-12-17)

  ;;;; magit-delta & dispatch bindings
  (defun my/magit-delta-mode-refresh (&rest _)
    "Refresh the current Magit buffer after `magit-delta-mode' is toggled interactively."
    (when (and (called-interactively-p 'any)
               (derived-mode-p 'magit-mode))
      (magit-refresh)))

  (advice-add 'magit-delta-mode :after #'my/magit-delta-mode-refresh)

  (transient-append-suffix 'magit-dispatch #'magit-remote
    '("N" "Forge" forge-dispatch))

  (transient-append-suffix 'magit-dispatch #'forge-dispatch
    '("=" "Delta" magit-delta-mode))
  (keymap-set magit-mode-map "=" #'magit-delta-mode))

(if user/sidebar-magitblame
    ;; Make `magit-blame' always with sidebar style.
    (setq magit-blame-styles
          '((margin
             (margin-format " %s%f" " %C %a" " %H")
             (margin-width . 42)
             (margin-face . magit-blame-margin)
             (margin-body-face magit-blame-dimmed))))
  (setq magit-blame-styles
        '((headings
           (heading-format . "  %C %-18a%f %-80s  %H\n")
           (show-message . t))
          (highlight
           (highlight-face . magit-blame-highlight)))))

(keymap-sets goto-map
  '(("j" . consult-magit)))

;;; smerge
;;; from https://github.com/alphapapa/unpackaged.el?tab=readme-ov-file#smerge-mode
(require 'transient)
(require 'smerge-mode)

(defun my/smerge-quit-all ()
  "Quit the smerge menu and leave `smerge-mode' once conflicts are resolved."
  (interactive)
  (transient-quit-all)
  (smerge-auto-leave))

(transient-define-prefix smerge-dispatch ()
  "Smerge conflict resolution menu."
  :transient-non-suffix 'transient--do-stay
  [["Move"
    ("n" "next" smerge-next :transient t)
    ("p" "previous" smerge-prev :transient t)]
   ["Keep"
    ("B" "Base" smerge-keep-base :transient t)
    ("U" "Upper" smerge-keep-upper :transient t)
    ("L" "Lower" smerge-keep-lower :transient t)
    ("A" "All" smerge-keep-all :transient t)
    ("RET" "Current" smerge-keep-current :transient t)]
   ["Diff"
    ("<" "base/upper" smerge-diff-base-upper :transient t)
    ("=" "upper/lower" smerge-diff-upper-lower :transient t)
    (">" "base/lower" smerge-diff-base-lower :transient t)
    ("R" "Refine conflict" smerge-refine :transient t)
    ("E" "Ediff resolve"
     (lambda ()
       (interactive)
       (smerge-ediff)
       (my/smerge-quit-all)))]
   ["Other"
    ("C" "Combine with next" smerge-combine-with-next :transient t)
    ("r" "Resolve automatically" smerge-resolve :transient t)
    ("K" "Kill current version" smerge-kill-current :transient t)]]
  [[("ZZ" "Save and bury buffer"
     (lambda ()
       (interactive)
       (save-buffer)
       (bury-buffer)
       (my/smerge-quit-all)))]
   [("q" "Quit" my/smerge-quit-all)]])

(add-hook 'magit-diff-visit-file-hook
          (lambda ()
            (when smerge-mode
              (smerge-dispatch))))

;;; vc-dir
(defun my/vc-dir-here ()
  "Run `vc-dir' on `default-directory'.
In Dired, this uses the current Dired directory."
  (interactive)
  (vc-dir default-directory))

;;; keymap and menu

(autoload 'casual-ediff-revision "casual-ediff-utils" nil t)

(transient-define-prefix git-dispatch ()
  "Git dispatch menu"
  :transient-non-suffix 'transient--do-stay
  [["Hunk"
    ("n" "Next hunk" diff-hl-next-hunk  :transient t)
    ("p" "Previous hunk" diff-hl-previous-hunk :transient t)
    ("r" "Revert hunk" diff-hl-revert-hunk :transient t)
    ("s" "Show hunk" diff-hl-show-hunk)]
   ["Magit"
    ("v" "magit status" unpackaged/magit-status)
    ("d" "magit dispatch" magit-dispatch)
    ("i" "Init repo" magit-init)
    ("B" "Blame" magit-blame)
    ("f" "Find git file" magit-find-file)
    ("j" "magit jump" consult-magit)
    ("l r" "magit list repos" magit-list-repositories)]
   ["Log"
    ("oh" "Region history" vc-region-history)
    ("ol" "File log" magit-log-buffer-file)
    ("od" "Dir vc state" my/vc-dir-here)
    ("of" "magit file dispatch" magit-file-dispatch)]

   ["Git"
    ("b" "Switch Modified buffer" consult-switch-git-status-buffer)
    ("gl" "Git Link" git-link-dispatch)
    ("gc" "Git Clone" ar/git-clone-clipboard-url)
    ("gr" "Git Recipe" straight-get-recipe-from-clipboard-url)
    ("gs" "Git Standup" magit-standup)
    ("e" "Ediff revision" casual-ediff-revision)
    ("R" "Blame reveal mode" blame-reveal-mode)]]
  [("q" "Quit" transient-quit-one)])

;;; Local Variables

;; Local Variables:
;; eval: (when user/hidden-outline (outline-hide-sublevels 2))
;; End:

(provide 'init-git)
;;; init-git.el ends here
