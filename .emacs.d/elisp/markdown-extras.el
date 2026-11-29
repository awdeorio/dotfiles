;;; markdown-extras.el --- markdown mode helper commands -*- lexical-binding: t -*-

;;; Commentary:

;; Commands and helpers for markdown mode.  Loaded from the markdown-mode
;; block's :config in init.el, which binds the keys.  Loading this file
;; only defines functions and variables.

;;; Code:

(require 'markdown-mode)

(defun markdown-speed-down ()
  "Show the children of the current heading and move to the first one.
Like `outline-down-heading' in init.el, but skip lines in code blocks
that look like headings."
  (interactive)
  (markdown-back-to-heading-over-code-block)
  (let ((start (point))
        (level (progn (markdown-heading-at-point (point))
                      (markdown-outline-level))))
    (outline-show-children)
    (markdown-next-heading)
    (unless (and (/= (point) start)
                 (markdown-heading-at-point (point))
                 (> (markdown-outline-level) level))
      (goto-char start)
      (user-error "No child heading"))))

(provide 'markdown-extras)
;;; markdown-extras.el ends here
