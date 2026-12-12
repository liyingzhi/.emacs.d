;;; init-thing-edit.el --- init thing edit  -*- lexical-binding: t; -*-

;;; Code:

(require 'transient)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Thing-Edit ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(transient-define-prefix thing-edit-tmenu ()
  "Thing edit menu."
  [["Copy"
    ("w" "Copy word"              thing-copy-word)
    ("s" "Copy symbol"            thing-copy-symbol)
    ("m" "Copy email"             thing-copy-email)
    ("f" "Copy filename"          thing-copy-filename)
    ("u" "Copy URL"               thing-copy-url)
    ("x" "Copy sexp"              thing-copy-sexp)
    ("g" "Copy page"              thing-copy-page)
    ("t" "Copy sentence"          thing-copy-sentence)
    ("o" "Copy whitespace"        thing-copy-whitespace)
    ("i" "Copy list"              thing-copy-list)
    ("c" "Copy comment"           thing-copy-comment)
    ("h" "Copy function"          thing-copy-defun)
    ("p" "Copy parentheses"       thing-copy-parentheses)
    ("l" "Copy line"              thing-copy-line)
    ("a" "Copy to line begin"     thing-copy-to-line-beginning)
    ("e" "Copy to line end"       thing-copy-to-line-end)]
   ["Cut"
    ("W" "Cut word"               thing-cut-word)
    ("S" "Cut symbol"             thing-cut-symbol)
    ("M" "Cut email"              thing-cut-email)
    ("F" "Cut filename"           thing-cut-filename)
    ("U" "Cut URL"                thing-cut-url)
    ("X" "Cut sexp"               thing-cut-sexp)
    ("G" "Cut page"               thing-cut-page)
    ("T" "Cut sentence"           thing-cut-sentence)
    ("O" "Cut whitespace"         thing-cut-whitespace)
    ("I" "Cut list"               thing-cut-list)
    ("C" "Cut comment"            thing-cut-comment)
    ("H" "Cut function"           thing-cut-defun)
    ("P" "Cut parentheses"        thing-cut-parentheses)
    ("L" "Cut line"               thing-cut-line)
    ("A" "Cut to line begin"      thing-cut-to-line-beginning)
    ("E" "Cut to line end"        thing-cut-to-line-end)]]
  [("q" "Quit" transient-quit-one)])

(provide 'init-thing-edit)

;;; init-thing-edit.el ends here
