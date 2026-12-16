;;; init-twitter.el --- twitter client               -*- lexical-binding: t; -*-

;; Copyright (C) 2026  fly_lilee

;; Author: fly_lilee <liyl2015@mail.ustc.edu.cn>
;; Keywords: comm, multimedia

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

(wait-packages!
 '(chirp))

(setopt chirp-cache-directory (concat user-emacs-directory "var/chirp/")
        chirp-auto-translate-except '("zh" "en"))

(with-eval-after-load 'telega
  (add-to-list 'telega-browse-url-alist
               '(chirp-url-target . chirp-open-url)))

(with-eval-after-load 'chirp
  (keymap-unset chirp-render--profile-preview-map "SPC")
  (keymap-binds chirp-view-mode-map
    ("C-o" . chirp-dispatch)
    ("j" . meow-next-enhance)
    ("k" . meow-prev-enhance)
    ("h" . backward-char)
    ("l" . forward-char))

  (chirp-notifications-mode 1))

(defun tab-bar-switch-or-create-twitter ()
  "Create or switch telega tab bar."
  (interactive)
  (autoload 'tab-bar-switch-or-create "lib-tabbar" nil t)
  (tab-bar-switch-or-create "chirp")
  (unless (equal major-mode 'chirp-view-mode)
    (call-interactively #'chirp)))

(global-set-keys
 '(("C-c l x" . ("Twitter Tab" . tab-bar-switch-or-create-twitter))))

(provide 'init-twitter)
;;; init-twitter.el ends here
