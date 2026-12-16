;;; lib-utils.el --- elisp utils                     -*- lexical-binding: t; -*-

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

(require 'cl-lib)
(require 'json)

(defvar user/extern-open-extensions
  '(;; Videos
    "mp4" "avi" "mkv" "flv" "ogv" "ogg" "mov"
    ;; Music
    "wav" "mp3" "flac"
    ;; Images
    ;; "jpg" "jpeg" "png" "gif" "xpm" "svg" "bmp"
    ;; Docs
    ;; "pdf" "md" "djvu" "ps" "eps"
    "doc" "docx" "xls" "xlsx" "ppt" "pptx")
  "File extensions that should be opened with external programs.")

(defvar user/extern-open-regexp
  (concat "\\." (regexp-opt user/extern-open-extensions) "\\'")
  "Regexp matching files that should be opened with external programs.")

(defvar user/extern-open-command
  (cond ((eq system-type 'gnu/linux) "xdg-open")
        ((eq system-type 'darwin) "open")
        ((eq system-type 'windows-nt) "start")
        (t ""))
  "External command to open files by their default application.")

(defun convert-mode-to-hook (mode)
  "CONVERT MODE to hook."
  (let ((name (symbol-name mode)))
    (if (or (string-suffix-p "-hook" name)
            (string-suffix-p "-functions" name))
        mode
      (intern (concat name "-hook")))))

(defmacro setup-hooks (&rest modes-fns)
  "Add fn in modes.
MODES-FNS is a list of (modes . fn) pairs."
  `(progn
     ,@(apply #'append
              (mapcar (lambda (modes-fn)
                        (pcase-let* ((`(,modes . ,fn) modes-fn))
                          (mapcar (lambda (mode)
                                    `(add-hook (quote ,(convert-mode-to-hook mode)) (function ,fn)))
                                  (if (listp modes)
                                      modes
                                    (list modes)))))
                      modes-fns))))

(defmacro with-hook (modes &rest body)
  "Add lambda in MODES.
BODY is lambda body."
  (declare (indent 1))
  `(progn
     ,@(apply #'append
              (mapcar (lambda (mode)
                        `((add-hook (quote ,(convert-mode-to-hook mode))
                                    (function (lambda ()
                                                ,@body)))))
                      (if (listp modes)
                          modes
                        (list modes))))))

(defmacro add-hooks (modes fn)
  "Add FN in MODES hook."
  `(dolist (mode ,modes)
     (add-hook (convert-mode-to-hook mode)
               ,fn)))

(defun keymap--bind (key-bindings &optional keymap)
  "Set key in KEYMAP.
KEY-BINDINGS is a list of (KEYS . COMMAND) pairs, where KEYS can be a single key
or a list of keys, and COMMAND is the command to bind to those keys."
  (apply #'append
         (mapcar (lambda (key-binding)
                   (pcase-let* ((`(,keys . ,command) key-binding))
                     (mapcar (lambda (key)
                               `(define-key
                                 (or (if (and ,keymap (symbolp ,keymap))
                                         (symbol-value ,keymap) ,keymap)
                                     global-map)
                                 ,(if (vectorp key) key (read-kbd-macro key))
                                 ,(if (and (listp command)
                                           (not (equal (car command)
                                                       'lambda)))
                                      `(cons ,(car command) (function ,(cdr command)))
                                    (if (and (symbolp command) (boundp command))
                                        command
                                      `(function ,command))
                                    )))
                             (if (listp keys)
                                 keys
                               (list keys)))))
                 key-bindings)))

(defmacro keymap-binds (keymaps &rest key-bindings)
  "Set keys in KEYMAPS.
KEY-MAPS is a list of keymap or a single keymap.
KEY-BINDINGS is a list of (KEYS . COMMAND) pairs, where KEYS can be a single key
or a list of keys, and COMMAND is the command to bind to those keys."
  (declare (indent 1))
  `(progn
     ,@(apply #'append
              (mapcar (lambda (keymap)
                        (keymap--bind key-bindings keymap))
                      (if (listp keymaps)
                          keymaps
                        (list keymaps))))))

(defmacro global-bind-keys (&rest key-bindings)
  "Set keys in global keymap.
KEY-BINDINGS is a list of (KEYS . COMMAND) pairs, where KEYS can be a single key
or a list of keys, and COMMAND is the command to bind to those keys."
  ;; (declare (indent 1))
  `(progn
     ,@(keymap--bind key-bindings)))

(defmacro keymap-sets (key-maps key-bindings)
  "Set keys in keymaps.
KEY-MAPS is a list of keymaps.
KEY-BINDINGS is a list of (KEYS . COMMAND) pairs, where KEYS can be a single key
or a list of keys.  COMMAND is the command to bind to those keys; when it is nil
the key is unset with `keymap-unset' instead."
  (declare (indent 1))
  `(dolist (key-map ,(if (listp key-maps)
                         `(list ,@key-maps)
                       `(list ,key-maps)))
     (dolist (key-b ,key-bindings)
       (when (and (consp key-b) (car key-b))
         (let ((keys (car key-b))
               (command (cdr key-b)))
           (dolist (key (if (listp keys) keys (list keys)))
             (if command
                 (keymap-set key-map key command)
               (keymap-unset key-map key))))))))

(defmacro global-set-keys (key-bindings)
  "Set keys in global keymap.
KEY-BINDINGS is a list of (KEYS . COMMAND) pairs, where KEYS can be a single key
or a list of keys.  COMMAND is the command to bind to those keys; when it is nil
the key is unset with `keymap-global-unset' instead."
  ;; (declare (indent 1))
  `(dolist (key-b ,key-bindings)
     (when (and (consp key-b) (car key-b))
       (let ((keys (car key-b))
             (command (cdr key-b)))
         (dolist (key (if (listp keys) keys (list keys)))
           (if command
               (keymap-global-set key command)
             (keymap-global-unset key)))))))

(defmacro mode-keymap-priority (mode keymap)
  "Activate KEYMAP in buffers of MODE ahead of Meow's keymaps.
MODE is a major or minor mode symbol.  KEYMAP is a symbol whose value is a
keymap, and must not be quoted.  Activation goes through
`emulation-mode-map-alists' guarded by a buffer-local variable that is set
in MODE's hook, so the keymap only applies in buffers of that mode and
stays active as long as the mode is on.  The entry is ordered before
Meow's, so its bindings take precedence over Meow's normal-state keymap."
  (let* ((name (symbol-name keymap))
         (flag (intern (concat name "--enabled")))
         (alist-var (intern (concat name "--alist")))
         (enabler (intern (concat name "--enable"))))
    `(progn
       (defvar-local ,flag nil
         ,(format "Non-nil in `%s' buffers, activating `%s'." mode keymap))
       (defvar ,alist-var nil
         ,(format "Element for `emulation-mode-map-alists' activating `%s'."
                  keymap))
       (setq ,alist-var (list (cons ',flag ,keymap)))
       (add-to-ordered-list 'emulation-mode-map-alists ',alist-var -1)
       (defun ,enabler ()
         (setq ,flag (if (boundp ',mode) ,mode t)))
       (add-hook ',(convert-mode-to-hook mode) #',enabler))))

(defmacro define-mode-keymap (mode keymap &rest defs)
  "Define KEYMAP from DEFS and activate it in buffers of MODE ahead of Meow.
MODE is a major or minor mode symbol.  KEYMAP is a symbol naming the new
keymap.  DEFS are passed to `defvar-keymap'."
  `(progn
     (defvar-keymap ,keymap ,@defs)
     (mode-keymap-priority ,mode ,keymap)))

(defun add-subdirs-to-load-path (search-dir)
  "Add subdirectories of SEARCH-DIR to `load-path'.
This function recursively searches through SEARCH-DIR and adds any subdirectory
containing .el, .so, or .dll files to the `load-path'.

It filters out unnecessary directories to improve Emacs startup speed:
- Non-directory files
- Parent directories (\".\" and \"..\")
- Common build/version control directories
  (dist, node_modules, __pycache__, etc.)

The directories are added to the end of `load-path' to ensure proper loading
order from parent to child directories."
  (interactive)
  (let* ((dir (file-name-as-directory search-dir)))
    (dolist (subdir
             ;; 过滤出不必要的目录, 提升Emacs启动速度
             (cl-remove-if
              #'(lambda (subdir)
                  (or
                   ;; 不是目录的文件都移除
                   (not (file-directory-p (concat dir subdir)))
                   ;; 父目录, 语言相关和版本控制目录都移除
                   (member subdir '("." ".."
                                    "dist" "node_modules" "__pycache__"
                                    "RCS" "CVS" "rcs" "cvs" ".git" ".github"))))
              (directory-files dir)))
      (let ((subdir-path (concat dir (file-name-as-directory subdir))))
        ;; 目录下有 .el .so .dll 文件的路径才添加到 `load-path' 中, 提升Emacs启动速度
        (when (cl-some #'(lambda (subdir-file)
                           (and (file-regular-p (concat subdir-path subdir-file))
                                ;; .so .dll 文件指非Elisp语言编写的Emacs动态库
                                (member (file-name-extension subdir-file) '("el" "so" "dll"))))
                       (directory-files subdir-path))

          ;; 注意：`add-to-list' 函数的第三个参数必须为 t , 表示加到列表末尾
          ;; 这样Emacs会从父目录到子目录的顺序搜索Elisp插件, 顺序反过来会导致Emacs无法正常启动
          (add-to-list 'load-path (file-truename subdir-path) t))

        ;; 继续递归搜索子目录
        (add-subdirs-to-load-path subdir-path)))))

;;; ui
(eval-when-compile
  (require 'init-custom))

;; 随机选择列表中的一个元素
(defun a-random (list)
  "Randomly select an element from LIST."
  (nth (random (length list)) list))

;; 随机加载一个白名单主题
(defun a-random-theme (&optional use-light)
  "Randomly load a theme from the whitelist.
When called interactively, press t to select a light theme.
The USE-LIGHT argument specifies whether to use light themes."
  (interactive
   (list (eq (read-char "Press `t' for light theme:") ?t)))
  (let ((theme-pool (remove (car custom-enabled-themes)
                            (if use-light
                                a-theme-whitelist-light
                              a-theme-whitelist-dark))))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme (a-random theme-pool) t)))

(defun +lizqwer/load-theme (new-theme)
  "Disable now theme, and load NEW-THEME."
  (unless (cl-find new-theme custom-enabled-themes)
    (dolist (theme custom-enabled-themes)
      (disable-theme theme))
    (ignore-errors
      (load-theme new-theme t nil))
    (unless user/show-modeline
      ;; Disable mode line.
      (set-face-attribute 'mode-line nil
                          :foreground "DarkRed"
                          :background "DarkRed"
                          :height 0.1
                          :box nil)
      (set-face-attribute 'mode-line-inactive nil
                          :foreground "Gay10"
                          :background "Gay10"
                          :height 0.1
                          :box nil
                          :inherit 'unspecified))))

(defun +lizqwer/toggle-transparent ()
  "Toggle transparent."
  (interactive)
  (if (eq (frame-parameter (selected-frame) 'alpha-background) 100)
      (let ((full-screen-state (frame-parameter nil 'fullscreen)))
        (when full-screen-state
          ;; for gnome desktop, use twice toggle-frame-fullscreen to refresh alpha-background effect
          ;; for gnome desktop, need to install Blur my Shell gnome Extension
          (call-interactively 'toggle-frame-fullscreen))
        (set-frame-parameter (selected-frame) 'alpha-background user/alpha-background)
        (when full-screen-state
          (run-with-idle-timer 0.1 nil #'toggle-frame-fullscreen)))
    (set-frame-parameter (selected-frame) 'alpha-background 100)))

(defun +lizqwer/toggle-dark-theme ()
  "Toggle night and day theme."
  (interactive)
  (if (cl-find user/day-theme custom-enabled-themes)
      (+lizqwer/load-theme user/night-theme)
    (+lizqwer/load-theme user/day-theme)))

(defun childframe-workable-p ()
  "Whether childframe is workable."
  (not (or noninteractive
           emacs-basic-display
           (not (display-graphic-p)))))

;;; auth

(defun lizqwer/api-key-from-auth-source (&optional host user)
  "Lookup api key in the auth source.
By default, the LLM host for the active backend is used as HOST,
and \"apikey\" as USER."
  (if-let* ((secret
             (plist-get
              (car (auth-source-search
                    :host (or host)
                    :user (or user "apikey")
                    :require '(:secret)))
              :secret)))
      (if (functionp secret)
          (encode-coding-string (funcall secret) 'utf-8)
        secret)
    (user-error "No `api-key' found in the auth source")))

;;; file

(defun find-custom-file ()
  "Open custom file."
  (interactive)
  (find-file custom-file))

(defun find-init-file ()
  "Open `emacs' init file."
  (interactive)
  (find-file (expand-file-name "init.el" user-emacs-directory)))

(defun browse-this-file ()
  "Open the current file as a URL using `browse-url'."
  (interactive)
  (let ((file-name (buffer-file-name)))
    (if (and (fboundp 'tramp-tramp-file-p)
             (tramp-tramp-file-p file-name))
        (error "Cannot open tramp file")
      (browse-url (concat "file://" file-name)))))
;;; tools

;; From https://emacs.stackexchange.com/questions/5582/are-there-color-pickers-for-emacs
(defun my-insert-color-hex (&optional arg)
  "Select a color and insert its 24-bit hexadecimal RGB format.

ARG is prefix argument.
With prefix argument \\[universal-argument] insert the 48-bit value."
  (interactive "*P")
  (let ((buf (current-buffer)))
    (list-colors-display
     nil nil `(lambda (name)
                (interactive)
                (quit-window)
                (with-current-buffer ,buf
                  (insert (apply #'color-rgb-to-hex
                                 (nconc (color-name-to-rgb name)
                                        (unless (consp ',arg)
                                          (list (or ,arg 2)))))))))))

(require 'comint)
(require 'shell)

;; from https://xenodium.com/emacs-clone-git-repo-from-clipboard
(defun ar/git-clone-clipboard-url (download-dir &optional depth)
  "Clone git URL in clipboard asynchronously and open in Dired when finished.
Then auto jump in README file.
When called interactively, prompts for DOWNLOAD-DIR with ~/github as default.
With DEPTH, clone with --depth=1."
  (interactive (list (read-directory-name "Download directory: " "~/github/" nil t)
                     current-prefix-arg))
  (cl-assert (or (string-match-p "^\\(http\\|https\\|ssh\\)://" (current-kill 0))
                 (string-match-p "^git@.*:" (current-kill 0)))
             nil "No URL in clipboard")
  (let* ((url (current-kill 0))
         (project-dir (concat (file-name-as-directory download-dir)
                              (file-name-base url)))
         (default-directory download-dir)
         (depth-arg (if depth "--depth=1" ""))
         (command (format "git clone %s %s" depth-arg url))
         (buffer (generate-new-buffer (format "*%s*" command)))
         (proc))
    (when (file-exists-p project-dir)
      (if (y-or-n-p (format "%s exists. delete?" (file-name-base url)))
          (delete-directory project-dir t)
        (user-error "Bailed")))
    (switch-to-buffer buffer)
    (setq proc (start-process-shell-command (nth 0 (split-string command)) buffer command))
    (with-current-buffer buffer
      (setq default-directory download-dir)
      (shell-command-save-pos-or-erase)
      (shell-mode)
      (view-mode +1))
    (set-process-sentinel proc (lambda (process _)
                                 (let ((output (with-current-buffer (process-buffer process)
                                                 (buffer-string))))
                                   (kill-buffer (process-buffer process))
                                   (if (= (process-exit-status process) 0)
                                       (progn
                                         (message "finished: %s" command)
                                         (dired project-dir)
                                         (goto-char (point-min))
                                         (when (re-search-forward "README" nil t)
                                           (beginning-of-line)))
                                     (user-error (format "%s\n%s" command output))))))
    (set-process-filter proc #'comint-output-filter)))

(defun filter-lines-containing-and-save (substring output-file)
  "Find lines in the current buffer containing any of the SUBSTRINGs.
and save those lines to OUTPUT-FILE.
SUBSTRING is separated by comma; line containing any of them will be preserved.
OUTPUT-FILE is exported file which selected via minibuffer."
  (interactive
   (list (read-string "Substring to match (comma-separated): ")
         (read-file-name "Save matching lines to file: ")))
  (let* ((substrings (split-string substring "," t " "))
         (regexps (mapcar #'regexp-quote substrings))
         (matched-lines '()))
    (save-excursion
      (goto-char (point-min))
      ;; 遍历每一行
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position)
                     (line-end-position))))
          (when (cl-some (lambda (regexp)
                           (string-match-p regexp line))
                         regexps)
            (push line matched-lines)))
        (forward-line 1)))
    (setq matched-lines (nreverse matched-lines))
    (when (and matched-lines
               (y-or-n-p (format "Found %d matching lines. Save to %s? "
                                 (length matched-lines) output-file)))
      (with-temp-file output-file
        (dolist (ml matched-lines)
          (insert ml)
          (insert "\n")))
      (message "Wrote %d matching lines to %s"
               (length matched-lines) output-file)
      (find-file-other-window output-file))))

(defun tianqi ()
  "获取天气."
  (interactive)
  (eww "zh-cn.wttr.in/"))

(defun insert-import ()
  (interactive)
  (split-window-below)
  (other-window 1)
  (goto-char (point-min)))

(defun my/unsupport-battery-or-charging ()
  "Return t if battery status is unsupported or device is charging."
  (require 'battery)
  (let* ((battery-infos (funcall battery-status-function))
         (power-supply-status (alist-get ?L battery-infos)))
    (or (string= power-supply-status "N/A")
        (string= power-supply-status "AC"))))

(defun sum-numbers-after-colon ()
  "Sum numbers that appear after full-width colon in selected region.
Search for full-width colons (：) followed by digits in the active region,
extract each number, compute their total, display the result as a message,
and save only the numeric total to the kill ring."
  (interactive)
  (if (use-region-p)
      (let ((sum 0)
            (region-text (buffer-substring (region-beginning) (region-end))))
        (with-temp-buffer
          (insert region-text)
          (goto-char (point-min))
          (while (re-search-forward "[：:]\\s-*\\([0-9]+\\)" nil t)
            (setq sum (+ sum (string-to-number (match-string 1))))))
        (let ((result (format "总数: %d" sum))
              (number-only (format "%d" sum)))
          (kill-new number-only)
          (message result)))
    (message "请先选中区域")))

(defun extract-song-titles-from-file (filepath)
  "Read JSON content from FILEPATH and extract title strings from the 'songs' list."
  (with-temp-buffer
    (insert-file-contents filepath)
    ;; Parse options: objects as alists, arrays as lists, keys as symbols
    (let ((json-object-type 'alist)
          (json-array-type  'list)
          (json-key-type    'symbol))
      (let* ((data  (json-read-from-string (buffer-string)))
             (songs (alist-get 'songs data)))
        (when (listp songs)
          (delq nil (mapcar (lambda (song)
                              (alist-get 'title song))
                            songs)))))))

(defun collect-lines-containing-substrings (substr-list)
  "Find all lines containing any substring in SUBSTR-LIST in current buffer, return them as a list of strings.
SUBSTR-LIST is a list of strings."
  (let ((case-fold-search nil)  ;; Set to t for case-insensitive search
        results)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (thing-at-point 'line t)))
          (when (cl-some (lambda (s)
                           (and (stringp s)
                                (string-match-p (regexp-quote s) line)))
                         substr-list)
            (push (string-trim line) results))
          (forward-line 1)))
      (nreverse results))))

;; Ref: https://sachachua.com/blog/2026/06/emacs-pdf-view-replace-current-page-with-file-using-pdftk/
(defun my/pdf-view-replace-current-page-with-file (file)
  "Replace the current page in PDF View with FILE.
Requires pdftk."
  (interactive "FFile to insert: ")
  (let ((temp-file (concat (make-temp-name "pdf-view") ".pdf")))
    (call-process
     "pdftk"
     nil nil nil
     (concat "A=" (expand-file-name (buffer-file-name)))
     (concat "B=" (expand-file-name file))
     "cat"
     (format "A%d-%d"
             1
             (1- (pdf-view-current-page)))
     "B"
     (format "A%d-end"
             (1+ (pdf-view-current-page)))
     "output"
     temp-file)
    (rename-file temp-file (buffer-file-name) t)))

;;; Local Variables

;; Local Variables:
;; eval: (when user/hidden-outline (outline-hide-sublevels 2))
;; End:

(provide 'lib-utils)
;;; lib-utils.el ends here
