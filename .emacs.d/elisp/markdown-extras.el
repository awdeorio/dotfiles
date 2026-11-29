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

(defun markdown-top-heading-level ()
  "Return the highest heading level in the buffer, or nil if none.
Skip lines in code blocks that look like headings."
  (save-excursion
    (goto-char (point-min))
    (let ((found (or (markdown-heading-at-point (point))
                     (markdown-next-heading)))
          top)
      (while (and found (not (eq top 1)))
        (when (markdown-heading-at-point (point))
          (setq top (min (markdown-outline-level) (or top 7))))
        (setq found (markdown-next-heading)))
      top)))

(defun markdown-shifttab-top-level ()
  "Like `markdown-shifttab', but CONTENTS shows the top heading level.
`markdown-shifttab' shows only level 1 headings in CONTENTS, which
leaves a buffer with no level 1 heading blank.  Cycle OVERVIEW,
CONTENTS, SHOW ALL on consecutive presses, sharing state with
`markdown-cycle'.  In a table, move back one cell."
  (interactive)
  (cond
   ((markdown-table-at-point-p)
    (call-interactively #'markdown-table-backward-cell))
   ((and (eq last-command this-command)
         (eq markdown-cycle-global-status 2))
    (outline-hide-sublevels (or (markdown-top-heading-level) 1))
    (message "CONTENTS")
    (setq markdown-cycle-global-status 3)
    (markdown-outline-fix-visibility))
   ((and (eq last-command this-command)
         (eq markdown-cycle-global-status 3))
    (outline-show-all)
    (message "SHOW ALL")
    (setq markdown-cycle-global-status 1))
   (t
    (outline-hide-body)
    (message "OVERVIEW")
    (setq markdown-cycle-global-status 2)
    (markdown-outline-fix-visibility))))

(provide 'markdown-extras)
;;; markdown-extras.el ends here
