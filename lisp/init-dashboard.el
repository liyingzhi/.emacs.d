;;; init-dashboard.el --- init emacs dashboard       -*- lexical-binding: t; -*-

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

(require 'nerd-icons)

(defvar *start-banner* (propertize ";;     *
;;      May the Code be with You!
;;     .                                 .
;;                               *
;;          /\\/|_      __/\\\\
;;         /    -\\    /-   ~\\  .              \\='
;;         \\    = Y =T_ =   /
;;          )==*(\\=`     \\=`) ~ \\
;;         /     \\     /     \\
;;         |     |     ) ~   (
;;        /       \\   /     ~ \\
;;        \\       /   \\~     ~/
;; _/\\_/\\_/\\__  _/_/\\_/\\__~__/_/\\_/\\_/\\_/\\_/\\_
;; |  |  |  | ) ) |  |  | ((  |  |  |  |  |  |
;; |  |  |  |( (  |  |  |  \\\\ |  |  |  |  |  |
;; |  |  |  | )_) |  |  |  |))|  |  |  |  |  |
;; |  |  |  |  |  |  |  |  (/ |  |  |  |  |  |
;; |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
\n" 'face '(:foreground "green")))

(defvar *start-image-banner*
  (find-image
   `(( :type png
       :file ,(expand-file-name "logo_black_medium.png" user-emacs-directory))))
  "Banner images.")

(defvar dashboard-recover-layout-p nil
  "Whether recovers the layout.")

;; 自定义 *scratch* 内容
;;;###autoload
(defun +evan/scratch-setup()
  (interactive)
  (save-excursion
    (with-current-buffer (get-buffer "*scratch*")
      ;; (erase-buffer)
      (insert *start-banner*)
      ;; (insert-image *start-image-banner* "Emacs")
      (insert "\n")
      (insert (format "启动时长: %s" (emacs-init-time)))
      (insert "\n")
      (insert-button "Quit Emacs"
                     'action (lambda (_button)
                               (save-buffers-kill-emacs)))
      (insert "\n")
      ;; (insert "Recent Files\n")
      ;; (dolist (f recentf-list)
      ;;   (insert-button f
      ;;                  'action (lambda (region)
      ;;                         (require 'f)
      ;;                         (let* ((f (buffer-substring-no-properties (overlay-start region) (overlay-end region)))
      ;;                                (fname (f-filename f)))
      ;;                           (find-file-noselect f)
      ;;                           (switch-to-buffer fname))))
      ;;   (insert "\n"))
      ))
  (goto-char (point-max)))

(add-hook 'dashboard-mode-hook
          (lambda ()
            (page-break-lines-mode)
            (setq-local default-directory "~/")))

(with-eval-after-load 'page-break-lines
  (set-fontset-font "fontset-default"
                    (cons page-break-lines-char page-break-lines-char)
                    (face-attribute 'default :family)))

(custom-set-faces
 '(dashboard-heading ((t (:inherit (font-lock-string-face bold)))))
 '(dashboard-items-face ((t (:weight normal))))
 '(dashboard-no-items-face ((t (:weight normal)))))

(setopt dashboard-banner-logo-title "EMACS - Enjoy Programming & Writing"
        dashboard-startup-banner (or user/logo 'official)
        dashboard-image-banner-max-width 300
        dashboard-image-banner-max-height 150
        dashboard-path-max-length 60
        dashboard-path-style 'truncate-middle
        dashboard-page-separator "\f\n"
        dashboard-center-content t
        dashboard-vertically-center-content t
        dashboard-projects-backend 'project-el

        dashboard-items '((recents . 5)
                          ;; (bookmarks . 5)
                          (projects . 5)
                          ;; (agenda . 5)
                          )
        dashboard-startupify-list '(dashboard-insert-banner
                                    dashboard-insert-newline
                                    dashboard-insert-banner-title
                                    dashboard-insert-newline
                                    my-dashboard-insert-weather-info
                                    dashboard-insert-newline
                                    my-dashboard-insert-time
                                    ;; dashboard-insert-newline
                                    ;; dashboard-insert-navigator
                                    dashboard-insert-newline
                                    dashboard-insert-init-info
                                    dashboard-insert-items
                                    ;; dashboard-insert-newline
                                    dashboard-insert-footer)

        dashboard-display-icons-p t
        dashboard-icon-type 'nerd-icons
        dashboard-set-heading-icons t
        dashboard-set-file-icons t
        dashboard-heading-icons '((recents   . "nf-oct-history")
                                  (bookmarks . "nf-oct-bookmark")
                                  (agenda    . "nf-oct-calendar")
                                  (projects  . "nf-oct-briefcase")
                                  (registers . "nf-oct-database"))
        dashboard-footer-icon
        (nerd-icons-octicon "nf-oct-heart" :height 1.2 :face 'nerd-icons-lred)
        dashboard-set-footer t)

(with-eval-after-load 'dashboard
  (defun my-dashboard-insert-copyright ()
    "Insert copyright in the footer."
    (dashboard-insert-center
     (propertize (format "\nPowered by Lizqwer Scott, %s\n" (format-time-string "%Y"))
                 'face 'font-lock-comment-face)))
  (advice-add #'dashboard-insert-footer :after #'my-dashboard-insert-copyright)

  ;; Drop remote entries (`/rpc:', `/ssh:', `/sshx:' — EAF/rpc, sshx mounts)
  ;; from the projects list so only local project roots are shown.
  (defun my-dashboard-projects-backend-load-projects--drop-remote (orig-fn &rest args)
    "Around advice for `dashboard-projects-backend-load-projects'.
Remove any string item starting with `/rpc:', `/ssh:' or `/sshx:' from the
returned project list, keeping local project roots."
    (let ((projects (apply orig-fn args))
          (keep nil))
      (dolist (p projects)
        (unless (and (stringp p)
                     (or (string-prefix-p "/rpc:" p)
                         (string-prefix-p "/ssh:" p)
                         (string-prefix-p "/sshx:" p)))
          (push p keep)))
      (nreverse keep)))

  (advice-add #'dashboard-projects-backend-load-projects
              :around
              #'my-dashboard-projects-backend-load-projects--drop-remote)

  ;; (defun my-dashboard-insert-time ()
  ;;   "Insert time info."
  ;;   (dashboard-insert-center
  ;;    (propertize (format "%s\n" (format-time-string "%A, %B %d %R")) 'face 'font-lock-comment-face)))

  (defvar my-dashboard--time-timer nil
    "Timer that refreshes the dashboard clock while the dashboard is visible.")

  (defvar my-dashboard--time-start-marker nil
    "Marker at the start of the dashboard time line.")

  (defvar my-dashboard--time-end-marker nil
    "Marker at the end of the dashboard time line.")

  (defun my-dashboard--time-string ()
    "Return the formatted dashboard date/time string with lunar date."
    (require 'cal-china-x)
    (let* ((cn-date (calendar-chinese-from-absolute
                     (calendar-absolute-from-gregorian (calendar-current-date))))
           (cn-month (cl-caddr  cn-date))
           (cn-day   (cl-cadddr cn-date))
           (lunar-cn-month-day (format "%s%s%s, "
                                       (aref cal-china-x-month-name (1-  (floor cn-month)))
                                       (if (integerp cn-month) "" "(闰月)")
                                       (aref cal-china-x-day-name (1- cn-day)))))
      (format "%s%s%s\n"
              (propertize (format-time-string "%A, %B %d, ")
                          'face 'font-lock-comment-face)
              (propertize lunar-cn-month-day
                          'face '(:inherit font-lock-comment-face
                                           :height 0.9
                                           :weight normal))
              (propertize (format-time-string "%R")
                          'face 'warning))))

  (defun my-dashboard--update-time ()
    "Update the dashboard time line in place if the dashboard is visible."
    (when (and (get-buffer-window dashboard-buffer-name 'visible)
               (markerp my-dashboard--time-start-marker)
               (markerp my-dashboard--time-end-marker)
               (let ((buf (marker-buffer my-dashboard--time-start-marker)))
                 (and (buffer-live-p buf)
                      (eq buf (marker-buffer my-dashboard--time-end-marker)))))
      (with-current-buffer (marker-buffer my-dashboard--time-start-marker)
        (let ((inhibit-read-only t)
              (buffer-undo-list t)
              (beg (marker-position my-dashboard--time-start-marker))
              (end (marker-position my-dashboard--time-end-marker)))
          (when (and beg end (< beg end))
            (save-excursion
              (goto-char beg)
              (delete-region beg end)
              (let ((new-beg (point)))
                (dashboard-insert-center (my-dashboard--time-string))
                (set-marker my-dashboard--time-start-marker new-beg)
                (set-marker my-dashboard--time-end-marker (point)))))))))

  (defun my-dashboard--ensure-time-timer ()
    "Ensure the repeating dashboard clock timer is running.
The timer fires at the start of each minute."
    (unless (timerp my-dashboard--time-timer)
      (let* ((sec (string-to-number (format-time-string "%S")))
             (delay (if (zerop sec) 60 (- 60 sec))))
        (setq my-dashboard--time-timer
              (run-with-timer delay 60 #'my-dashboard--update-time)))))

  (defun my-dashboard-insert-time ()
    "Insert the current time and Chinese lunar date into the dashboard.
The format includes the weekday, Gregorian date, Chinese lunar month and day,
and the current time. The lunar date is displayed with a smaller font and
normal weight to distinguish it from other elements.
The time line is refreshed every minute while the dashboard window is visible."
    (setq my-dashboard--time-start-marker (point-marker))
    (dashboard-insert-center (my-dashboard--time-string))
    (setq my-dashboard--time-end-marker (point-marker))
    (my-dashboard--ensure-time-timer))

  (defun my-dashboard-insert-weather-info ()
    "Insert weather info."
    (require 'weather)
    (dashboard-insert-center
     (weather-info))))

(defun my-dashboard-redraw ()
  "Redraw the dashboard buffer without stealing the selected window.

Uses `dashboard-refresh-buffer' (and its advice) inside the dashboard
window or buffer.  The around advice avoids `dashboard-open''s
`switch-to-buffer', which would otherwise replace the selected window."
  (when-let* ((buf (get-buffer dashboard-buffer-name)))
    (if-let* ((win (get-buffer-window buf 'visible)))
        (with-selected-window win
          (dashboard-refresh-buffer))
      (with-current-buffer buf
        (dashboard-refresh-buffer)))))

(defun my-dashboard-redraw-if-visible ()
  "Redraw the dashboard buffer when it is visible."
  (when (get-buffer-window dashboard-buffer-name 'visible)
    (my-dashboard-redraw)))

(defun my-dashboard-refresh ()
  "Refresh dashboard and ensure weather cache is fresh."
  (interactive)
  (require 'weather)
  (my-dashboard-redraw)
  (weather-ensure-fresh #'my-dashboard-redraw-if-visible))

(defun open-dashboard ()
  "Open the *dashboard* buffer and jump to the first widget."
  (interactive)
  ;; Check if need to recover layout
  (if (length> (window-list-1)
               ;; exclude `treemacs' window
               (if (and (fboundp 'treemacs-current-visibility)
                        (eq (treemacs-current-visibility) 'visible))
                   2
                 1))
      (setq dashboard-recover-layout-p t))

  ;; Display dashboard in maximized window
  (delete-other-windows)

  (let ((buf (get-buffer dashboard-buffer-name)))
    (unless buf
      (dashboard-open)))

  (my-dashboard-refresh)
  (when-let* ((buf (get-buffer dashboard-buffer-name)))
    (with-current-buffer buf
      (setq-local default-directory "~/"))))

(defun open-dashboard-from-other-buffer ()
  "Switch to dashboard buffer after opening it.

If a dashboard buffer (`dashboard-buffer-name') already exists, switch to it
and refresh its contents.  Otherwise, create a new dashboard.

This command first calls `dashboard-open' to ensure a dashboard buffer exists,
then calls `open-dashboard' to display it."
  (interactive)
  (dashboard-open)
  (open-dashboard))

(defun quit-dashboard ()
  "Quit dashboard window."
  (interactive)
  (quit-window t)

  ;; Recover layout
  (and dashboard-recover-layout-p
       (and (bound-and-true-p winner-mode) (winner-undo))
       (setq dashboard-recover-layout-p nil)))

;;; menu
(require 'transient)

(transient-define-prefix dashboard-dispatch ()
  "Dashboard navigation menu."
  [["Navigator"
    ("S" "straight manager" straight-dispatch)
    ("M" "mason manager" mason-manager)
    ("H" "mcphub manager" mcp-hub)
    ("C" "custom settings" find-custom-file)
    ("I" "init file" find-init-file)]
   ["Item"
    ("RET" "open" widget-button-press)
    ("TAB" "next" widget-forward :transient t)
    ("<backtab>" "previous" widget-backward :transient t)
    ("C-n" "next line" next-line :transient t)
    ("C-p" "previous line" previous-line :transient t)]
   ["Misc"
    ("U" "prepare user-lisp (C-u force)" prepare-user-lisp)
    ("<f2>" "open" open-dashboard)
    ("g" "refresh" my-dashboard-refresh)
    ("Q" "quit" quit-dashboard)]]
  [("q" "Quit" transient-quit-one)])

(global-set-keys
 '(("<f2>" . open-dashboard-from-other-buffer)))

(with-eval-after-load 'dashboard
  (keymap-binds dashboard-mode-map
    ("C" . find-custom-file)
    ("I" . find-init-file)
    ("S" . straight-dispatch)
    ("L" . straight-overview)
    ("M" . mason-manager)
    ("n" . dashboard-next-line)
    ("U" . prepare-user-lisp)
    ("H" . mcp-hub)
    ("<f2>" . open-dashboard)
    ("q" . quit-dashboard)
    ("h" . dashboard-dispatch)
    ("?" . dashboard-dispatch)
    ("g" . goto-map)
    ("F" . find-map)))

(with-eval-after-load 'init-meow
  (keymap-binds find-map
    ("c" . find-custom-file)
    ("i" . find-init-file)
    ("C" . find-custom-file)
    ("I" . find-init-file)
    ("S" . straight-dispatch)
    ("L" . straight-overview)
    ("M" . mason-manager)
    ("H" . mcp-hub)))

(defun dashboard-goto-recent-files ()
  "Go to recent files."
  (interactive)
  (let ((func (local-key-binding "r")))
    (and func (funcall func))))

(defun dashboard-goto-projects ()
  "Go to projects."
  (interactive)
  (let ((func (local-key-binding "p")))
    (and func (funcall func))))

(defun dashboard-goto-bookmarks ()
  "Go to bookmarks."
  (interactive)
  (let ((func (local-key-binding "m")))
    (and func (funcall func))))

(advice-add #'dashboard-refresh-buffer
            :around
            (lambda (orig-fn &rest args)
              ;; Alias of `dashboard-open': its `switch-to-buffer' steals the
              ;; selected window when refreshing.  Refresh in place if already
              ;; in dashboard; otherwise keep the original open behavior.
              (if (derived-mode-p 'dashboard-mode)
                  (dashboard-insert-startupify-lists t)
                (apply orig-fn args))))

(advice-add #'dashboard-refresh-buffer
            :after
            (lambda (&rest _)
              (when (derived-mode-p 'dashboard-mode)
                (dashboard-jump-to-recents)
                (message "Fresh dashboard finish."))))

(pcase user/dashboard
  ('dashboard
   (dashboard-setup-startup-hook)
   (add-hook 'window-setup-hook
             (lambda ()
               (run-with-idle-timer
                1 nil
                (lambda ()
                  (require 'weather)
                  (weather-ensure-fresh #'my-dashboard-redraw-if-visible))))))
  ('scratch
   (add-hook 'window-setup-hook
             #'+evan/scratch-setup))
  ('enlight
   (add-hook 'window-setup-hook
             (lambda ()
               (require 'init-enlight)
               (call-interactively #'enlight-open)))))

(defun lock-*scratch*-buffer()
  "Lock *scratch* buffer."
  (interactive)
  (with-current-buffer (get-buffer-create "*scratch*")
    (emacs-lock-mode 'kill)))

(add-hook 'after-init-hook #'lock-*scratch*-buffer)

(provide 'init-dashboard)
;;; init-dashboard.el ends here
