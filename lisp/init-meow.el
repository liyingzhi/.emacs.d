;;; init-meow.el ---                                 -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'meow)
(require 'meow-key-enhanced)
;; (setq meow-expand-hint-remove-delay 5.0)
(setq meow-visit-sanitize-completion nil)
;; (setq meow-keypad-ctrl-meta-prefix nil)
(setq meow-esc-delay 0.001)
(setq meow-keypad-meta-prefix nil)
(setq meow-keypad-leader-dispatch "C-c")

;;; which-key labels for keypad popups

;; meow asks which-key to display a disposable keymap of single keys, without
;; the key sequence being typed, so `which-key-add-key-based-replacements'
;; (see `init-key') never matches there.  Rename the labelled prefixes in that
;; display copy; the real keymaps stay untouched.
(defvar meow--keypad-keys)

(declare-function meow--keypad-format-keys "meow-keypad" (&optional prompt))
(declare-function which-key--maybe-replace "which-key" (key-binding))
(declare-function which-key--create-buffer-and-show "which-key"
                  (&optional prefix-keys from-keymap filter prefix-title))

(defun my/which-key-keypad-prefix ()
  "Return the key sequence the keypad is spelling out, e.g. \"C-c f\".
At the first level, before any keypad key is typed, that is the leader
dispatch itself."
  (cond
   ((bound-and-true-p meow--keypad-keys)
    (ignore-errors (meow--keypad-format-keys)))
   ((and (boundp 'meow-keypad-leader-dispatch)
         (stringp meow-keypad-leader-dispatch))
    meow-keypad-leader-dispatch)))

(defun my/which-key-keypad-prefix-labels (keymap)
  "Replace prefix descriptions in meow's keypad display KEYMAP.
Look each prefix up in `which-key-replacement-alist' as if its full key
sequence had been used, so key-based descriptions work in the keypad popup."
  (let ((prefix (my/which-key-keypad-prefix)))
    (when (and prefix (not (string-empty-p prefix))
               (not (string-suffix-p "-" prefix)))
      (let (changes)
        (map-keymap
         (lambda (event def)
           (let* ((desc (cond ((keymapp def) "prefix")
                              ((and (symbolp def) (commandp def))
                               (symbol-name def))))
                  (label (and desc
                              (cdr-safe (which-key--maybe-replace
                                         (cons (concat prefix " "
                                                       (key-description
                                                        (vector event)))
                                               desc))))))
             (when (and (stringp label) (not (string= label desc)))
               (push (cons event (cons label def)) changes))))
         keymap)
        (dolist (change changes)
          (define-key keymap (vector (car change)) (cdr change)))))))

(defun my/which-key-keypad-prefix-labels-ad (orig &optional prefix-keys
                                                  from-keymap filter prefix-title)
  "Around advice for `which-key--create-buffer-and-show'.
When meow's keypad is active and showing a full keymap (no
PREFIX-KEYS given), first rewrite KEYMAP with prefix labels from
`which-key-replacement-alist' via
`my/which-key-keypad-prefix-labels', then call ORIG."
  (when (and from-keymap (null prefix-keys)
             (bound-and-true-p meow-keypad-mode))
    (my/which-key-keypad-prefix-labels from-keymap))
  (funcall orig prefix-keys from-keymap filter prefix-title))

(with-eval-after-load 'which-key
  (unless (advice-member-p #'my/which-key-keypad-prefix-labels-ad
                           'which-key--create-buffer-and-show)
    (advice-add 'which-key--create-buffer-and-show :around
                #'my/which-key-keypad-prefix-labels-ad)))

(setq meow-mode-state-list
      '((fundamental-mode . normal)
        (text-mode . normal)
        (prog-mode . normal)
        (conf-mode . normal)
        (elfeed-show-mode . normal)
        (cargo-process-mode . normal)
        (compilation-mode . normal)
        (message-mode . normal)
        (messages-buffer-mode . normal)
        (color-rg-mode . insert)
        (rg-mode . insert)
        (lsp-bridge-ref-mode . insert)
        (vterm-mode . insert)
        (ghostel-mode . insert)
        (Info-mode . motion)
        (help-mode . motion)
        (helpful-mode . motion)
        (devdocs-mode . normal)
        (fanyi-mode . motion)
        (eww-mode . normal)
        (difftastic-mode . motion)
        (biblio-selection-mode . motion)))

;; overwrite default j,k key function in motion state
;; (meow-motion-overwrite-define-key '("j" . dired-next-line))
;; (meow-motion-overwrite-define-key '("n" . "H-j"))
;; (meow-motion-overwrite-define-key '("k" . dired-previous-line))
;; (meow-motion-overwrite-define-key '("p" . "H-k"))

(setq meow-use-clipboard t)
(setq meow-cheatsheet-layout meow-cheatsheet-layout-qwerty)

(meow-thing-register 'url 'url 'url)
(meow-thing-register 'angle
                     '(pair ("<") (">"))
                     '(pair ("<") (">")))

(meow-thing-register 'comment #'mark-comment-inner-of-comment #'mark-comment-inner-of-comment)

(defvar wrap-keymap
  (let ((map (make-keymap)))
    (suppress-keymap map)
    (dolist (k '("(" "[" "{" "<"))
      (define-key map k #'insert-pair))
    map)
  "Keymap for wrap.")

(meow-normal-define-key (cons "\\" wrap-keymap))

(setq meow-char-thing-table '((?\( . round)
                              (?\) . round)
                              (?\g .  string)
                              (?\[ . square)
                              (?\] . square)
                              (?<  . angle)
                              (?>  . angle)
                              (?{  . curly)
                              (?}  . curly)
                              (?s  . symbol)
                              (?d  . defun)
                              (?w  . window)
                              (?l  . line)
                              (?b  . buffer)
                              (?p  . paragraph)
                              (?u . url)
                              (?c . comment)))

(defun lazy-meow-leader-define-key (&rest keybinds)
  "Define KEYBINDS on the Meow leader key, lazily via `autoload'.
Each element of KEYBINDS is a list ((KEY . FUNC) FILENAME) where KEY is
the key sequence to bind, FUNC the command to autoload and bind, and
FILENAME the feature or file to load on demand.  See
`lazy-meow-insert-define-key' for the same behaviour in insert state."
  (dolist (ele  keybinds)
    (let ((func (cdar ele))
          (key (caar ele))
          (filename (cadr ele)))
      (autoload func filename nil t)
      (meow-define-keys 'leader (cons key func)))))

(defun lazy-meow-insert-define-key (&rest keybinds)
  "Define KEYBINDS in Meow insert state, lazily via `autoload'.
Each element of KEYBINDS is a list ((KEY . FUNC) FILENAME) where KEY is
the key sequence to bind, FUNC the command to autoload and bind, and
FILENAME the feature or file to load on demand.  See
`lazy-meow-leader-define-key' for the same behaviour on the leader key."
  (dolist (ele  keybinds)
    (let ((func (cdar ele))
          (key (caar ele))
          (filename (cadr ele)))
      (autoload func filename nil t)
      (meow-define-keys 'insert (cons key func)))))

(defun my/meow-keypad-prefix-help-command (key-sequence)
  "Handle undefined `meow-keypad' KEY-SEQUENCE.
If KEY-SEQUENCE ends with the help character, browse the keymap bound to
its prefix with Embark; otherwise report that KEY-SEQUENCE is undefined."
  (if (not (string-suffix-p
            (single-key-description help-char)
            key-sequence))
      (message "%s is undefined hahha" key-sequence)
    (let* ((prefix (replace-regexp-in-string "\\`\\(.+\\) .+\\'" "\\1" key-sequence))
           (keymap (keymap-lookup
                    (make-composed-keymap
                     (current-active-maps t))
                    prefix)))
      (embark-bindings-in-keymap (define-keymap prefix keymap)))))

(setq meow-keypad-key-undefined-function #'my/meow-keypad-prefix-help-command
      meow-keypad-leader-transparent nil)

(pcase user/lsp-client
  ('eglot
   (keymap-sets goto-map
     '(("r" . xref-find-references)
       ("d" . xref-find-definitions)
       ("D" . xref-find-definitions-other-window)
       ("u" . eglot-find-implementation)))
   (defun go-back-and-recenter-top-bottom ()
     (interactive)
     (xref-go-back)
     (recenter-top-bottom)))
  ('lsp-bridge
   (keymap-sets goto-map
     '(("r" . lsp-bridge-find-references)
       ("d" . find-definition-with-lsp-bridge)
       ("D" . find-definition-with-lsp-bridge-other-window)
       ("u" . lsp-bridge-find-impl)
       ("U" . lsp-bridge-find-impl-other-window)))
   (defun go-back-and-recenter-top-bottom ()
     (interactive)
     (return-find-def)
     (recenter-top-bottom))))

(global-set-keys
 '(("C-o" . go-back-and-recenter-top-bottom)
   (("M-RET" "s-<return>" "S-<return>" "C-<return>") . my/new-next-item-function-byScene)))

(defun find-file-at-point-other-window ()
  "Find file at point in other window."
  (interactive)
  (let ((ffap-file-finder #'find-file-other-window))
    (find-file-at-point)))

;; meow while translate i into TAB
(keymap-unset goto-map "TAB")

;; `init-markmacro' is not required at startup, keep its menu lazy.
(autoload 'markmacro-tmenu "init-markmacro" nil t)

(keymap-sets goto-map
  '(("f" . find-file-at-point)
    ("F" . find-file-at-point-other-window)
    ("P" . goto-percent)
    ("l" . consult-goto-line)
    ("L" . avy-goto-line)
    ("o" . consult-outline)
    ("m" . consult-mark)
    ("k" . consult-global-mark)
    ("i" . consult-imenu)
    ("I" . consult-imenu-multi)
    ("b" . consult-bookmark)
    ("e" . my/copy-select-utils-dispatch)
    ("E" . thing-edit-tmenu)
    ("G" . markmacro-tmenu)
    ("T" . tool-kit-tmenu)
    ("c" . my/string-case-cycle-auto)
    ("C" . my/string-convert-dispatch)
    ("O" . casual-editkit-main-tmenu)))

;; Name the transients that replace the old one-key menus in this map.
(which-key-add-key-based-replacements
  "M-g E" "Thing Edit"
  "M-g G" "Mark Macro"
  "M-g T" "Tool Kit")

(defvar-keymap find-map
  :doc "Keymap for find commands."
  :prefix t
  "c" #'find-custom-file
  "i" #'find-init-file
  "l" #'find-library
  "v" #'find-variable
  "f" #'find-function)

(global-bind-keys
 ("<escape>" . keyboard-quit))

(defun meow-setup ()
  "Meow keymap setup."
  (meow-leader-define-key
   '("/" . meow-keypad-describe-key)
   '("?" . meow-cheatsheet))

  (meow-leader-define-key
   '("w" . window-dispatch)
   '("s" . "M-s")
   '("v" . git-dispatch)
   '("z" . language-dispatch)
   '("d" . jump-dir-dispatch))

  (lazy-meow-leader-define-key
   '(("p" . project-dispatch) "init-project"))

  (meow-leader-define-key
   '("2" . split-window-below)
   '("3" . split-window-horizontally)
   '("0" . delete-window))

  (meow-normal-define-key
   '("0" . meow-expand-0)
   '("9" . meow-expand-9)
   '("8" . meow-expand-8)
   '("7" . meow-expand-7)
   '("6" . meow-expand-6)
   '("5" . meow-expand-5)
   '("4" . meow-expand-4)
   '("3" . meow-expand-3)
   '("2" . meow-expand-2)
   '("1" . meow-expand-1)
   '("-" . negative-argument)
   '(";" . meow-reverse)
   '("," . meow-inner-of-thing)
   '("." . meow-bounds-of-thing)
   '("[" . meow-beginning-of-thing)
   '("]" . meow-end-of-thing)
   '("a" . meow-append)
   '("A" . meow-open-below)
   '("b" . meow-back-word)
   '("B" . meow-back-symbol)
   '("c" . meow-change)
   '("C" . comment-dwim-2)
   '("s" . meow-delete)
   '("e" . meow-next-word)
   '("E" . meow-next-symbol)
   '("f" . meow-find)
   ;; '("g" . meow-cancel-selection)
   '("G" . meow-grab)
   '("h" . meow-left)
   '("H" . meow-left-expand)
   '("i" . meow-insert)
   '("I" . meow-open-above)
   '("j" . meow-next-enhance)
   '("J" . meow-next-expand)
   '("k" . meow-prev-enhance)
   '("K" . meow-prev-expand)
   '("l" . meow-right)
   '("L" . meow-right-expand)
   '("m" . meow-join)
   '("n" . meow-normal-n-key-enhance)
   '("N" . meow-visit)
   '("o" . meow-tree-sitter-block)
   '("O" . meow-to-block)
   '("p" . meow-normal-p-key-enhance)
   '("P" . meow-yank-pop)
   '("q" . my/meow-quit)
   ;;   '("Q" . meow-goto-line)
   '("r" . meow-replace)
   '("R" . meow-swap-grab)
   '("d" . meow-kill)
   '("D" . meow-kill-append)
   '("t" . meow-till)
   '("u" . meow-undo)
   '("U" . meow-undo-in-selection)
   ;; '("v" . meow-visit)
   '("v" . meow-cancel-selection)
   '("w" . meow-mark-word)
   '("W" . meow-mark-symbol)
   '("x" . meow-line)
   ;; '("X" . meow-goto-line)
   '("y" . meow-save)
   ;; '("Y" . meow-sync-grab)
   '("Y" . meow-clipboard-save)
   '("z" . meow-pop-selection)
   '("<escape>" . ignore))

  (meow-normal-define-key
   '("g" . "M-g")
   (cons "F" find-map))

  (meow-normal-define-key
   '("Q" . kill-buffer-and-window)
   '("?" . help-helpful-lsp-sly)
   '("/" . meow-normal-/-key-enhance)))

(with-eval-after-load 'vterm
  (meow-vterm-enable))
(meow-setup)
(meow-global-mode 1)

(global-set-keys
 '(("C-y" . meow-clipboard-yank)))

(require 'meow-tree-sitter)

(dolist (bind '((?a . "class")
                (?f . "function")
                (?t . "test")
                (?y . "entry")
                (?, . "parameter")))
  (setq meow-char-thing-table (assoc-delete-all (car bind)
                                                meow-char-thing-table))
  (meow-tree-sitter-register-thing (car bind) (cdr bind)))

(require 'repeat-fu)
(setq repeat-fu-preset 'meow)

(with-hook meow-mode
  (when (and (not (minibufferp)) (not (derived-mode-p 'special-mode)))
    (repeat-fu-mode)
    (define-key meow-normal-state-keymap (kbd "C-'") 'repeat-fu-execute)
    (define-key meow-insert-state-keymap (kbd "C-'") 'repeat-fu-execute)))

;; (require 'meow-pyim-cjk)

;; (advice-add #'meow-mark-thing
;;             :override
;;             #'meow-mark-thing-cjk)

;; (advice-add #'meow-next-thing
;;             :override
;;             #'meow-next-thing-cjk)

(require 'meow-emt-cjk)

(require 'meow-smart-enter)

(provide 'init-meow)
;;; init-meow.el ends here
