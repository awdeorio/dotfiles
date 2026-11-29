;;; markdown-extras.el --- markdown mode helper commands -*- lexical-binding: t -*-

;;; Commentary:

;; Commands and helpers for markdown mode.  Loaded from the markdown-mode
;; block's :config in init.el, which binds the keys.  Loading this file
;; only defines functions and variables.

;;; Code:

(require 'markdown-mode)

;; Speed keys on headings, bound in init.el.  Active at column 0 of a
;; heading's first line, skipping code blocks and setext underlines.
(defun markdown-speed-position-p ()
  "Return non-nil at the start of a heading's first line."
  (and (bolp)
       (markdown-heading-at-point (point))
       (= (point) (match-beginning 0))))

(defun markdown-speed--level ()
  "Return the level of the heading at point."
  (markdown-heading-at-point (point))
  (markdown-outline-level))

(defun markdown-speed--subtree-end ()
  "Return the end of the current heading's subtree.
That is the start of the next heading at the same or higher level,
or the end of the buffer."
  (save-excursion
    (let ((level (markdown-speed--level)))
      (while (and (markdown-next-heading)
                  (markdown-heading-at-point (point))
                  (> (markdown-outline-level) level)))
      (point))))

(defun markdown-speed--require-atx ()
  "Signal an error unless point is on an ATX heading."
  (unless (save-excursion (forward-line 0)
                          (looking-at-p markdown-regex-header-atx))
    (user-error "Not an ATX heading")))

(defun markdown-speed-first-heading ()
  "Move to the first visible heading in the buffer."
  (interactive)
  (goto-char (point-min))
  (unless (markdown-speed-position-p)
    (markdown-next-visible-heading 1)))

(defun markdown-speed-last-heading ()
  "Move to the last visible heading in the buffer."
  (interactive)
  (goto-char (point-max))
  (markdown-previous-visible-heading 1))

(defun markdown-speed--blank-line-before (pos)
  "Insert a newline at POS, a line start, unless a blank line precedes it.
Do nothing at the start or end of the buffer."
  (goto-char pos)
  (unless (or (bobp) (eobp)
              (save-excursion (forward-line -1) (looking-at-p "[ \t]*$")))
    (insert "\n")))

(defun markdown-speed--fix-blank-lines ()
  "Ensure blank lines before this subtree and the heading after it.
A subtree moved from the end of the buffer may lack a trailing blank
line.  Leave point at the start of the heading."
  (let ((start (point)))
    (save-excursion (markdown-speed--blank-line-before
                     (markdown-speed--subtree-end)))
    (markdown-speed--blank-line-before start)))

(defun markdown-speed--move-subtree (move-fn repeat)
  "Call MOVE-FN on the current ATX subtree, until it stops if REPEAT."
  (markdown-speed--require-atx)
  (if (not repeat)
      (funcall move-fn)
    (let (prev)
      (while (not (eql prev (point)))
        (setq prev (point))
        (ignore-errors (funcall move-fn)))))
  (markdown-speed--fix-blank-lines))

(defun markdown-speed-move-subtree-up ()
  "Move the current ATX subtree above its previous sibling."
  (interactive)
  (markdown-speed--move-subtree #'markdown-move-subtree-up nil))

(defun markdown-speed-move-subtree-down ()
  "Move the current ATX subtree below its next sibling."
  (interactive)
  (markdown-speed--move-subtree #'markdown-move-subtree-down nil))

(defun markdown-speed-move-subtree-to-top ()
  "Move the current ATX subtree above its first sibling."
  (interactive)
  (markdown-speed--move-subtree #'markdown-move-subtree-up t))

(defun markdown-speed-move-subtree-to-bottom ()
  "Move the current ATX subtree below its last sibling."
  (interactive)
  (markdown-speed--move-subtree #'markdown-move-subtree-down t))

(defun markdown-speed--cycle-heading (arg)
  "Demote the heading at point one level if ARG is 1, promote if -1.
Change only this heading, not its subheadings.  Leave point at the
start of the heading."
  (let ((level (markdown-speed--level))
        (start (line-beginning-position)))
    (cond ((and (= arg 1) (= level 6))
           (user-error "Cannot demote past level 6"))
          ((and (= arg -1) (= level 1))
           (user-error "Cannot promote past level 1")))
    (forward-line 0)
    (cond ((looking-at markdown-regex-header-atx)
           (markdown-cycle-atx arg t))
          ((looking-at markdown-regex-header-setext)
           (markdown-cycle-setext arg t)))
    (goto-char start)
    (when (looking-at-p "[ \t]*$") (forward-line 1))))

(defun markdown-speed-demote-heading ()
  "Demote the current heading one level, not its subheadings."
  (interactive)
  (markdown-speed--cycle-heading 1))

(defun markdown-speed-promote-heading ()
  "Promote the current heading one level, not its subheadings."
  (interactive)
  (markdown-speed--cycle-heading -1))

(defun markdown-speed-demote-subtree ()
  "Demote the current ATX heading and its subheadings."
  (interactive)
  (markdown-speed--require-atx)
  (when (= (markdown-speed--level) 6)
    (user-error "Cannot demote past level 6"))
  (markdown-demote-subtree))

(defun markdown-speed-promote-subtree ()
  "Promote the current ATX heading and its subheadings."
  (interactive)
  (markdown-speed--require-atx)
  (when (= (markdown-speed--level) 1)
    (user-error "Cannot promote past level 1"))
  (markdown-promote-subtree))

(defun markdown-speed-insert-heading ()
  "Insert a heading at the same level after the current subtree."
  (interactive)
  (let ((level (markdown-speed--level)))
    (goto-char (markdown-speed--subtree-end))
    (unless (bolp) (insert "\n"))
    (insert "\n")
    (forward-line -1)
    (markdown-insert-header level nil)))

(defun markdown-speed-cut-subtree ()
  "Cut the current heading and its subtree, like `org-cut-subtree'.
Consecutive cuts append to one kill."
  (interactive)
  (kill-region (line-beginning-position) (markdown-speed--subtree-end)))

(defun markdown-speed-help ()
  "Show the heading speed keys.
Read them from `markdown-mode-map', where each is a `menu-item' whose
:filter returns the command at a speed key position, as here."
  (interactive)
  (let (keys)
    (map-keymap (lambda (event binding)
                  (let ((filter (and (characterp event)
                                     (eq (car-safe binding) 'menu-item)
                                     (plist-get (nthcdr 3 binding) :filter))))
                    (when filter
                      (push (cons (string event) (funcall filter nil)) keys))))
                markdown-mode-map)
    (with-output-to-temp-buffer "*Help*"
      (princ "Markdown heading speed keys\n===========================\n")
      (dolist (k (sort keys (lambda (a b) (string< (car a) (car b)))))
        (princ (format "%s   %s\n" (car k) (cdr k)))))))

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
