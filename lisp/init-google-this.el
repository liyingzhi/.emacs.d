(require 'transient)
(require 'google-this)

(cl-defun google-this-with-prefix (&optional (prefix ""))
  (interactive "P")
  (google-this-string
   nil
   (concat prefix
           (cond
            ((region-active-p) (buffer-substring-no-properties (region-beginning) (region-end)))
            ((thing-at-point 'symbol) (thing-at-point 'symbol))
            ((thing-at-point 'word) (thing-at-point 'word))
            (t (buffer-substring (line-beginning-position) (line-end-position)))))))

(defun google-this-with-emacs-prefix ()
  "Google the thing at point with the \"emacs \" prefix."
  (interactive)
  (google-this-with-prefix "emacs "))

(transient-define-prefix google-tmenu ()
  "Google menu."
  [["Google"
    ("g" "Search at point"         google-this)
    ("e" "Search with emacs prefix" google-this-with-emacs-prefix)]]
  [("q" "Quit" transient-quit-one)])
(provide 'init-google-this)
