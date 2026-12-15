;;; org-extras.el --- org mode helper commands -*- lexical-binding: t -*-

;;; Commentary:

;; Commands and helpers for org mode.  Autoloaded by the org-extras
;; block in init.el, so it loads on first use, not when org loads.  The
;; org block binds the keys and adds the hooks.  Loading this file only
;; defines functions and variables.

;;; Code:

(require 'org)
(require 'org-element)
(require 'org-list)
;; hippie-exp is loaded by `hippie-expand', the only caller of the
;; try-functions below, so org files open without it
(defvar he-expand-list)
(defvar he-tried-table)
(defvar he-search-string)
(defvar he-string-end)
(defvar hippie-expand-try-functions-list)
(declare-function he-init-string "hippie-exp" (beg end))
(declare-function he-string-member "hippie-exp" (str lst &optional trans-case))
(declare-function he-reset-string "hippie-exp" ())
(declare-function he-substitute-string "hippie-exp" (str &optional trans-case))
(declare-function clean-url "init" (url))
(declare-function rich-text-copy-html "rich-text" (html))
(declare-function rich-text-yank-convert "rich-text" (to html))

;; Dynamic, so the let in `org-copy-rich-text' affects the export
(defvar org-html-htmlize-output-type)
(defvar org-export-filter-headline-functions)
(defvar org-export-filter-section-functions)

;; Record when an entry was created, the same way Orgzly does
(defun org-add-created-property ()
  "Set the CREATED property of the current entry to today's date.
If the entry already has a CREATED property, do nothing.  Leave the
property drawer unfolded."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (unless (org-entry-get nil "CREATED")
      (org-set-property "CREATED" (format-time-string "[%Y-%m-%d %a]"))
      ;; Org folds a new property drawer, so unfold it
      (goto-char (car (org-get-property-block)))
      (forward-line -1)
      (org-fold-hide-drawer-toggle 'off t))))

;; Insert a WAIT heading with a CREATED property.  Speed key W
(defun org-insert-wait-heading ()
  "Insert a WAIT sibling after the current subtree, with CREATED."
  (interactive)
  (org-insert-heading-respect-content)
  (insert "WAIT ")
  (org-add-created-property))

;; Archive all tasks in this file with a done keyword
(defun org-archive-done-tasks-file ()
  (interactive)
  (org-map-entries
   (lambda ()
     (when (org-entry-is-done-p)
       (org-archive-subtree)
       (setq org-map-continue-from (org-element-property :begin (org-element-at-point)))))
   nil 'file))

;; Move subtree to bottom/top of its parent.  C-M-S-<down>, C-M-S-<up>
(defun org-move-subtree-to-bottom ()
  "Move the current subtree below its last sibling."
  (interactive)
  (condition-case nil
      (while t (org-move-subtree-down))
    (user-error nil)))
(defun org-move-subtree-to-top ()
  "Move the current subtree above its first sibling."
  (interactive)
  (condition-case nil
      (while t (org-move-subtree-up))
    (user-error nil)))

;; Go to first/last visible heading in the buffer.  Speed keys P, N
(defun org-goto-first-heading ()
  "Move point to the first heading in the buffer."
  (interactive)
  (goto-char (point-min))
  (unless (org-at-heading-p)
    (org-next-visible-heading 1)))
(defun org-goto-last-heading ()
  "Move point to the last visible heading in the buffer."
  (interactive)
  (goto-char (point-max))
  (org-previous-visible-heading 1))

;; Speed keys on plain list items.  Headings and items form one
;; continuous outline: n/p walk both, u from a top-level item reaches
;; its heading, and d from a heading with no child heading reaches its
;; first item.  Item keys are active from column 0 through the bullet.
(defun org-speed--goto-speed-position ()
  "Move to the speed key position of the current heading or item."
  (if (org-at-heading-p) (forward-line 0) (back-to-indentation)))

(defun org-speed--outline-line-p ()
  "Return non-nil if this line is a visible heading or list item."
  (and (not (org-invisible-p (line-beginning-position)))
       (or (org-at-heading-p) (org-at-item-p))))

(defun org-speed-next-visible ()
  "Move to the next visible heading or list item."
  (interactive)
  (let ((start (point))
        (re (concat org-outline-regexp-bol "\\|" (org-item-re)))
        found)
    (goto-char (line-end-position))
    (while (and (not found) (re-search-forward re nil t))
      (forward-line 0)
      (if (org-speed--outline-line-p)
          (setq found t)
        (goto-char (line-end-position))))
    (if found
        (org-speed--goto-speed-position)
      (goto-char start)
      (user-error "No next heading or item"))))

(defun org-speed-previous-visible ()
  "Move to the previous visible heading or list item."
  (interactive)
  (let ((start (point))
        (re (concat org-outline-regexp-bol "\\|" (org-item-re)))
        found)
    (forward-line 0)
    (while (and (not found) (re-search-backward re nil t))
      (forward-line 0)
      (setq found (org-speed--outline-line-p)))
    (if found
        (org-speed--goto-speed-position)
      (goto-char start)
      (user-error "No previous heading or item"))))

(defun org-speed--first-item-in-entry ()
  "Return the start of the first list item in this entry's text, or nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (org-entry-end-position))
          (re (org-item-re))
          found)
      (goto-char (line-end-position))
      (while (and (not found) (re-search-forward re end t))
        (forward-line 0)
        (if (org-at-item-p)
            (setq found (point))
          (goto-char (line-end-position))))
      found)))

(defun org-speed-down ()
  "Move to the first child heading, else to the entry's first item.
On an item, move to its first child item."
  (interactive)
  (if (org-at-item-p)
      (let* ((struct (org-list-struct))
             (parents (org-list-parents-alist struct))
             (item (line-beginning-position))
             (child (car (org-list-get-children item struct parents))))
        (unless child (user-error "No child item"))
        (org-list-set-item-visibility item struct 'children)
        (goto-char child)
        (back-to-indentation))
    (org-back-to-heading t)
    (org-fold-show-children)
    (unless (org-goto-first-child)
      (let ((item (org-speed--first-item-in-entry)))
        (unless item (user-error "No child heading or item"))
        (org-fold-show-entry)
        (goto-char item)
        (back-to-indentation)))))

(defun org-speed-up-item ()
  "Move to the parent item, or to the heading from a top-level item."
  (interactive)
  (let* ((struct (org-list-struct))
         (parents (org-list-parents-alist struct))
         (parent (org-list-get-parent (line-beginning-position)
                                      struct parents)))
    (cond (parent (goto-char parent) (back-to-indentation))
          ((org-before-first-heading-p)
           (user-error "No parent item or heading"))
          (t (org-back-to-heading t)))))

(defun org-speed-forward-item ()
  "Move to the next sibling item."
  (interactive)
  (org-next-item)
  (back-to-indentation))

(defun org-speed-backward-item ()
  "Move to the previous sibling item."
  (interactive)
  (org-previous-item)
  (back-to-indentation))

(defun org-move-item-to-bottom ()
  "Move the current item below its last sibling."
  (interactive)
  (let ((org-list-use-circular-motion nil))
    (condition-case nil
        (while t (org-move-item-down))
      (user-error nil))))

(defun org-move-item-to-top ()
  "Move the current item above its first sibling."
  (interactive)
  (let ((org-list-use-circular-motion nil))
    (condition-case nil
        (while t (org-move-item-up))
      (user-error nil))))

(defun org-speed-insert-item ()
  "Insert a new item after the current item and its children.
Insert before the current item, then move the new item down past it,
so org keeps the list's bullets, numbering, and blank lines."
  (interactive)
  (let ((box (org-list-get-checkbox (line-beginning-position)
                                    (org-list-struct)))
        (org-list-use-circular-motion nil))
    (back-to-indentation)
    (org-insert-item box)
    (org-move-item-down)
    (goto-char (line-end-position))))

(defun org-speed-toggle-checkbox ()
  "Toggle the item's checkbox, adding one if there is none."
  (interactive)
  (if (org-list-get-checkbox (line-beginning-position) (org-list-struct))
      (org-toggle-checkbox)
    (org-toggle-checkbox '(4))))

(defun org-speed-cut-item ()
  "Cut the current item and its children, like `org-cut-subtree'.
Consecutive cuts append to one kill.  Renumber the list and update
checkbox statistics, then move to the next item's bullet."
  (interactive)
  (let* ((beg (line-beginning-position))
         (end (org-list-get-item-end beg (org-list-struct))))
    (kill-region beg end)
    ;; Repair the list at point, else the list that ended just above
    (save-excursion
      (when (or (org-at-item-p)
                (and (> (point) (point-min))
                     (progn (backward-char) (org-in-item-p))))
        (org-list-repair)
        (org-update-checkbox-count-maybe)))
    (when (org-at-item-p) (back-to-indentation))))

(defun org-speed--kill-as-items (kill indent bullet)
  "Return KILL, a list, with top-level items at INDENT using BULLET.
Return nil if KILL holds anything but list items, or an item shallower
than the first, like `org-kill-is-subtree-p' for headings."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (setq indent-tabs-mode nil)
    ;; Drop leading blank lines, and all but one trailing, since two
    ;; blank lines end a list
    (insert (replace-regexp-in-string
             "\\`\\(?:[ \t]*\n\\)+" ""
             (substring-no-properties kill)))
    (skip-chars-backward " \t\n")
    (let ((blank (string-match-p "\n[ \t]*\n"
                                 (buffer-substring (point) (point-max)))))
      (delete-region (point) (point-max))
      (insert (if blank "\n\n" "\n")))
    (goto-char (point-min))
    (when (org-at-item-p)
      (let* ((shift (- indent (current-indentation)))
             (struct (org-list-struct))
             (top (org-list-get-ind (point-min) struct)))
        (when (and (>= (org-list-get-bottom-point struct)
                       (save-excursion (goto-char (point-max))
                                       (skip-chars-backward " \t\n")
                                       (point)))
                   (not (seq-some (lambda (item) (< (nth 1 item) top))
                                  struct)))
          ;; A * bullet is a heading at column 0, so set bullets while
          ;; the items are at the deeper of the two indentations
          (when (> shift 0)
            (indent-rigidly (point-min) (point-max) shift)
            (goto-char (point-min))
            (setq struct (org-list-struct)
                  top indent))
          (let ((old-struct (copy-tree struct)))
            (dolist (item struct)
              (when (= (nth 1 item) top)
                (org-list-set-bullet (car item) struct bullet)))
            (org-list-write-struct struct (org-list-parents-alist struct)
                                   old-struct))
          (when (< shift 0)
            (indent-rigidly (point-min) (point-max) shift))
          (buffer-string))))))

(defun org-speed-paste-item ()
  "Paste the list in the latest kill above the current item.
Like `org-paste-subtree', but for items: match the current item's
indentation and bullet, and signal an error if the kill is not a list.
Renumber the list and update checkbox statistics."
  (interactive)
  (let* ((bol (line-beginning-position))
         (items (or (org-speed--kill-as-items
                     (current-kill 0)
                     (current-indentation)
                     (org-list-get-bullet bol (org-list-struct)))
                    (user-error
                     (substitute-command-keys
                      "The kill is not a list.  Use `\\[yank]' to yank anyway")))))
    (goto-char bol)
    (save-excursion (insert items))
    (save-excursion
      (org-list-repair)
      (org-update-checkbox-count-maybe))
    (back-to-indentation)))

(defun org-speed--item-links ()
  "Return the links in the current item's text, not its children's.
Each is (LABEL . POSITION).  Repeated links appear once."
  (let* ((struct (org-list-struct))
         (item (line-beginning-position))
         (children (org-list-get-children
                    item struct (org-list-parents-alist struct)))
         (end (or (car children) (org-list-get-item-end item struct)))
         links)
    (save-excursion
      (goto-char item)
      (while (re-search-forward org-link-any-re end t)
        (let* ((beg (match-beginning 0))
               (link (save-match-data
                       (save-excursion (goto-char beg)
                                       (org-element-context)))))
          ;; Skip text that only looks like a link, e.g., in =verbatim=
          (when (org-element-type-p link 'link)
            (let* ((url (org-element-property :raw-link link))
                   (desc-beg (org-element-contents-begin link))
                   (label (if desc-beg
                              (format "%s (%s)"
                                      (buffer-substring-no-properties
                                       desc-beg (org-element-contents-end link))
                                      url)
                            url)))
              (unless (assoc label links)
                (push (cons label beg) links)))))))
    (nreverse links)))

(defun org-speed-open-item-link ()
  "Open the link in the current item, like `org-open-at-point' on a heading.
With more than one link, prompt for which.  Ignore child items.  Leave
point on the item, unless the link leads elsewhere in this buffer."
  (interactive)
  (let* ((links (or (org-speed--item-links)
                    (user-error "No link in item")))
         (label (if (cdr links)
                    (completing-read "Open link: " links nil t nil nil
                                     (caar links))
                  (caar links)))
         (pos (cdr (assoc label links)))
         (start (point))
         (buffer (current-buffer)))
    (goto-char pos)
    (unwind-protect (org-open-at-point)
      (with-current-buffer buffer
        (when (= (point) pos) (goto-char start))))))

(defvar org-item-speed-commands
  '(("n" . org-speed-next-visible)
    ("p" . org-speed-previous-visible)
    ("f" . org-speed-forward-item)
    ("b" . org-speed-backward-item)
    ("u" . org-speed-up-item)
    ("d" . org-speed-down)
    ("c" . org-cycle)
    ("U" . org-metaup)
    ("D" . org-metadown)
    ("r" . org-metaright)
    ("l" . org-metaleft)
    ("R" . org-shiftmetaright)
    ("L" . org-shiftmetaleft)
    ("A" . org-move-item-to-top)
    ("Z" . org-move-item-to-bottom)
    ("N" . org-goto-last-heading)
    ("P" . org-goto-first-heading)
    ("i" . org-speed-insert-item)
    ("t" . org-speed-toggle-checkbox)
    ("k" . org-speed-cut-item)
    ("y" . org-speed-paste-item)
    ("o" . org-speed-open-item-link)
    ("?" . org-item-speed-command-help))
  "Speed commands on plain list items, like `org-speed-commands'.")

(defun org-item-speed-command-help ()
  "Show the item speed keys."
  (interactive)
  (with-output-to-temp-buffer "*Help*"
    (princ "Item speed commands\n===================\n")
    (dolist (c org-item-speed-commands)
      (princ (format "%s   %s\n" (car c) (cdr c))))))

(defun org-item-speed-command-activate (keys)
  "Return the item speed command for KEYS, or nil.
Active from column 0 through the bullet of a list item.  A heading
speed key with no item version gives an error instead of inserting.
Space and digits always insert."
  (when (and (save-excursion (skip-chars-backward " \t") (bolp))
             (save-excursion (forward-line 0) (looking-at-p (org-item-re)))
             (org-at-item-p))
    (or (cdr (assoc keys org-item-speed-commands))
        (and (not (string-match-p "\\`[ 0-9]\\'" keys))
             (cdr (assoc keys org-speed-commands))
             `(user-error "No item speed key: %s" ,keys)))))

;; Move between chunks: blank-line separated runs of text, like LaTeX
;; paragraphs.  Heading lines are stops too, so M-} / M-{ hand off to
;; speed keys at the edges of a section.  Blank lines inside blocks
;; don't split a chunk; drawers, planning lines and folded text are
;; skipped.  Only folding counts as invisible: a line starting with a
;; link has its brackets hidden by font-lock, but is still a chunk.
;; M-}, M-{
(defun org-chunk--in-block-p ()
  "Return non-nil if this line is inside a #+begin_/#+end_ block."
  (save-excursion
    (forward-line 0)
    (org-between-regexps-p "^[ \t]*#\\+begin_" "^[ \t]*#\\+end_")))

(defun org-chunk--metadata-p ()
  "Return non-nil if this line is in a drawer or is a planning line."
  (save-excursion
    (forward-line 0)
    (or (looking-at-p org-planning-line-re)
        (org-element-lineage (org-element-at-point)
                             '(drawer property-drawer node-property planning)
                             t))))

(defun org-chunk--content-line-p ()
  "Return non-nil if this line is part of a chunk."
  (save-excursion
    (forward-line 0)
    (and (not (org-invisible-p (point) t))
         (not (org-at-heading-p))
         (if (looking-at-p "[ \t]*$")
             (org-chunk--in-block-p)
           (not (org-chunk--metadata-p))))))

(defun org-chunk--line-stop ()
  "Return the stop position on this line, or nil."
  (save-excursion
    (forward-line 0)
    (cond ((org-invisible-p (point) t) nil)
          ((org-at-heading-p) (point))
          ((and (org-chunk--content-line-p)
                (or (bobp)
                    (save-excursion
                      (forward-line -1)
                      (not (org-chunk--content-line-p)))))
           (back-to-indentation)
           (point)))))

(defun org-chunk--next-stop ()
  "Return the first stop after point, or nil."
  (let ((origin (point)) found)
    (save-excursion
      (forward-line 0)
      (while (and (not found) (not (eobp)))
        (let ((stop (org-chunk--line-stop)))
          (if (and stop (> stop origin))
              (setq found stop)
            (forward-line 1)))))
    found))

(defun org-chunk--previous-stop ()
  "Return the last stop before point, or nil."
  (let ((origin (point)) found done)
    (save-excursion
      (forward-line 0)
      (while (and (not found) (not done))
        (let ((stop (org-chunk--line-stop)))
          (cond ((and stop (< stop origin)) (setq found stop))
                ((bobp) (setq done t))
                (t (forward-line -1))))))
    found))

(defun org-chunk-forward (&optional n)
  "Move to the next chunk or heading line.
A chunk is a run of non-blank lines.  With N, move N times; negative
N moves backward."
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (org-chunk-backward (- n))
    (dotimes (_ n)
      (goto-char (or (org-chunk--next-stop)
                     (user-error "No next chunk"))))))

(defun org-chunk-backward (&optional n)
  "Move to the start of this chunk, or the previous chunk or heading line.
With N, move N times; negative N moves forward."
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (org-chunk-forward (- n))
    (dotimes (_ n)
      (goto-char (or (org-chunk--previous-stop)
                     (user-error "No previous chunk"))))))

;; Copy region as rich text for pasting into Gmail and Google Docs.  C-c w
(defun org-copy-rich-text--unwrap (html _backend _info)
  "Strip the outline <div> that wraps a headline or section in HTML."
  (if (string-match (concat "\\`[ \t\n]*<div \\(?:id=\"outline-container-"
                            "\\|class=\"outline-text-\\)[^>]*>")
                    html)
      (replace-regexp-in-string "</div>[ \t\n]*\\'" ""
                                (substring html (match-end 0)))
    html))
(defun org-copy-rich-text (beg end)
  "Export the region from BEG to END to HTML and copy it as rich text.
See `rich-text-copy-html'."
  (interactive "r")
  (unless (use-region-p) (user-error "No active region"))
  (require 'ox-html)
  (require 'rich-text)
  ;; Plain code blocks; fontifying needs htmlize and doesn't paste anyway.
  ;; Drop the outline <div>s around sections, which make Google Docs
  ;; paste everything bold.
  (let ((org-html-htmlize-output-type nil)
        (org-export-filter-headline-functions '(org-copy-rich-text--unwrap))
        (org-export-filter-section-functions '(org-copy-rich-text--unwrap)))
    (rich-text-copy-html
     (org-export-string-as (buffer-substring-no-properties beg end)
                           'html t '(:with-toc nil :section-numbers nil))))
  (deactivate-mark))

(defun org-yank--demote-headings (org level)
  "Return ORG with headings shifted so the shallowest is LEVEL + 1.
Yanked headings then nest under the heading at point.
  * A\n** B, level 2  =>  *** A\n**** B"
  (let ((min nil))
    (with-temp-buffer
      (insert org)
      (goto-char (point-min))
      (while (re-search-forward "^\\(\\*+\\) " nil t)
        (setq min (min (or min most-positive-fixnum)
                       (length (match-string 1)))))
      (when min
        (let ((shift (- (1+ level) min)))
          (goto-char (point-min))
          (while (re-search-forward "^\\(\\*+\\) " nil t)
            (replace-match
             (make-string (+ shift (length (match-string 1))) ?*)
             t t nil 1))))
      (buffer-string))))

;; Yank rich text from the clipboard as Org, e.g., from Google Docs, with
;; `yank-media'.  C-c y
(defun org-yank-rich-text-setup ()
  "Register `org-yank-rich-text' with `yank-media' in this buffer.
Added to `org-mode-hook' in init.el."
  (yank-media-handler "text/html" #'org-yank-rich-text))

(defun org-yank-rich-text (_type html)
  "Insert HTML from the clipboard as Org markup.
Converts with pandoc; see `rich-text-yank-convert'.  Headings nest
under the heading at point.  Like `yank', set the mark at the start of
the inserted text."
  (require 'rich-text)
  (let ((org (org-yank--demote-headings (rich-text-yank-convert "org" html)
                                        (or (org-current-level) 0))))
    (push-mark)
    ;; A heading must start a line
    (when (and (not (bolp)) (string-match-p "^\\*+ " org))
      (insert "\n"))
    (insert org "\n")))

;; Paste a Gmail URL from the clipboard as an Org link.
;; Silence byte-compile warning; ol is loaded by org at runtime
(declare-function org-link-make-string "ol" (link &optional description))
(defun org-insert-gmail-link ()
  "Insert the Gmail URL on the clipboard/kill-ring as an Org link.
The URL is cleaned with `clean-url'.  The anchor text is the active
region, which the link replaces, or \"email\".  Like `yank', set the
mark at the start of the inserted link.  Signal an error if the
clipboard does not hold a Gmail message URL."
  (interactive)
  (let* ((raw (string-trim (current-kill 0 t)))
         (url (and (string-match-p "\\`https?://" raw) (clean-url raw)))
         (desc "email"))
    (unless (and url (string-match-p
                      "\\`https://mail\\.google\\.com/mail/u/[0-9]+/#all/"
                      url))
      (user-error "Clipboard does not contain a Gmail message URL"))
    (when (use-region-p)
      (let ((beg (region-beginning)) (end (region-end)))
        (setq desc (buffer-substring-no-properties beg end))
        (delete-region beg end)
        (goto-char beg)))
    (push-mark)
    (insert (org-link-make-string url desc))))

;; Link region to clipboard URL, else org-insert-link.  C-c C-l
;;
;; Alternative: pass (clean-url url) instead of url to strip tracking
;; junk.  Not used because `clean-url' drops the query string and
;; fragment on most sites, which breaks links that need them, e.g.,
;; https://news.ycombinator.com/item?id=123
(defun org-insert-link-dwim ()
  "Link the active region to the clipboard URL, else run `org-insert-link'.
With an active region and an http(s) URL on the clipboard/kill-ring,
replace the region with an Org link, using the region as the anchor
text.  Otherwise, or with a prefix argument, prompt as `org-insert-link'
does."
  (interactive)
  (let ((url (string-trim (or (ignore-errors (current-kill 0 t)) ""))))
    (if (and (use-region-p)
             (not current-prefix-arg)
             (string-match-p "\\`https?://[^[:space:]]+\\'" url))
        ;; Called from Lisp with a link, `org-insert-link' doesn't prompt
        (org-insert-link nil url)
      (call-interactively #'org-insert-link))))

;; Add file local mode variable enabling org mode
(defun org-insert-file-local-mode-variable ()
  "Insert a -*- mode: org; -*- line, so the file opens in org mode."
  (interactive)
  (insert "-*- mode: org; -*-\n"))

;; M-/ tag completion in the tag-entry minibuffer (C-c C-c)
;; ---------------------------------------------------------------
;; M-/ already runs `hippie-expand' everywhere (see the
;; dabbrev-expand alias in the hippie-expand section above); the
;; functions below just prepend a tag-aware try-function while the
;; "Tags: " minibuffer is active, so M-/ there completes existing
;; tags before falling back to word expansion from the org buffer.
;; Only tags already used in the current buffer are offered, in
;; alphabetical (case-insensitive) order.
;; https://orgmode.org/manual/Setting-Tags.html

(defun org-tag-dabbrev-candidates ()
  "Return tags already used in the current buffer, alphabetically
(case-insensitive)."
  (sort (delete-dups
         (delq nil (mapcar (lambda (x) (and (stringp (car-safe x)) (car x)))
                            org-last-tags-completion-table)))
        (lambda (a b) (string-lessp (downcase a) (downcase b)))))

;; Words in BUFFER starting with PREFIX (case-insensitive), for
;; word completion.  `try-expand-dabbrev' can't be used for this:
;; it has no concept of a minibuffer's "origin" buffer, so from
;; inside the Tags: minibuffer it only searches the minibuffer's
;; own (nearly empty) text, never the org buffer.
(defun org-buffer-word-candidates (prefix buffer)
  "Return words in BUFFER starting with PREFIX, alphabetically
(both case-insensitive)."
  (let (words)
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (let ((case-fold-search t)
              (regexp (concat "\\_<" (regexp-quote prefix) "\\(?:\\sw\\|\\s_\\)*")))
          (while (re-search-forward regexp nil t)
            (push (match-string-no-properties 0) words)))))
    (sort (delete-dups (nreverse words))
          (lambda (a b) (string-lessp (downcase a) (downcase b))))))

;; Shared hippie-expand cycling logic.  CANDIDATES-FN is called
;; with no args (when OLD is nil) to compute the full candidate
;; list for the current prefix; both try-functions below just
;; differ in where that list comes from.
(defun org-tag-entry-try-expand (old candidates-fn)
  (unless old
    (he-init-string (save-excursion
                       (skip-chars-backward "^:" (minibuffer-prompt-end))
                       (point))
                     (point))
    ;; When the field being completed is empty, `he-string-beg' and
    ;; `he-string-end' start at the same position.  Markers don't
    ;; advance past text inserted exactly at them by default, so
    ;; `he-substitute-string' would immediately delete-region right
    ;; back over whatever it just inserted.  Force the end marker to
    ;; advance so the inserted candidate survives.
    (set-marker-insertion-type he-string-end t)
    (setq he-expand-list (funcall candidates-fn)))
  (while (and he-expand-list (he-string-member (car he-expand-list) he-tried-table))
    (setq he-expand-list (cdr he-expand-list)))
  (if (null he-expand-list)
      (progn (when old (he-reset-string)) nil)
    (he-substitute-string (car he-expand-list))
    (setq he-expand-list (cdr he-expand-list))
    t))

(defun try-expand-org-tags (old)
  "Hippie-expand try function that completes against known org tags."
  ;; `org-tag-dabbrev-candidates' already returns tags in sorted
  ;; order; `all-completions' preserves list order, so don't
  ;; re-sort here.  Org tags are normally case-sensitive, but
  ;; ignore case here so, e.g., "h" also matches "Home".
  (org-tag-entry-try-expand
   old (lambda ()
         (let ((completion-ignore-case t))
           (all-completions he-search-string (org-tag-dabbrev-candidates))))))

(defun try-expand-org-buffer-words (old)
  "Hippie-expand try function that completes words from the
Tags: minibuffer's origin buffer (see `org-buffer-word-candidates')."
  (org-tag-entry-try-expand
   old (lambda ()
         (org-buffer-word-candidates he-search-string
                                      (window-buffer (minibuffer-selected-window))))))

;; Restrict M-/ to tags, then current-buffer words, only while
;; actually in the tag-entry minibuffer; every other minibuffer
;; prompt is unaffected.  The global `hippie-expand-try-functions-list'
;; also tries other buffers, file names, abbrevs, etc., none of
;; which make sense for a tags field.
(defun org-tags-minibuffer-hippie-expand-setup ()
  "Restrict `hippie-expand-try-functions-list' to tags, then
current-buffer words, while entering tags in the minibuffer opened
by `org-set-tags-command'."
  ;; Match on the history variable, not the prompt: Emacs 31's
  ;; `crm-prompt' decorates the "Tags: " prompt, e.g. "[:] Tags: ".
  (when (eq minibuffer-history-variable 'org-tags-history)
    (setq-local hippie-expand-try-functions-list
                '(try-expand-org-tags try-expand-org-buffer-words))))

;; Around advice on `org-set-tags-command', so the setup hook is added
;; only while setting tags and this file isn't loaded by other
;; minibuffers.
(defun org-set-tags-command-hippie-expand (orig &rest args)
  "Call ORIG with ARGS, with M-/ tag completion in its minibuffer."
  (minibuffer-with-setup-hook #'org-tags-minibuffer-hippie-expand-setup
    (apply orig args)))

(provide 'org-extras)

;;; org-extras.el ends here
