;;; rich-text.el --- copy HTML to the clipboard as rich text -*- lexical-binding: t -*-

;;; Commentary:

;; Shared by `org-copy-region-as-html' (org-extras.el) and
;; `markdown-copy-region-as-html' (init.el).  Cleans up HTML so it pastes
;; into Gmail and Google Docs without extra space, then copies it as
;; text/html.

;;; Code:

(require 'subr-x)

(defun rich-text-html-cleanup (html)
  "Return HTML adjusted to paste into Gmail and Google Docs.
Paragraphs become <div>s like Gmail's own, with a blank line between
them.  List margins are removed and strikethrough uses an inline style.
Each step below shows an example input and output."
  (let* (;; Unwrap text in loose list items, which pandoc puts in <p>.
         ;;   <li><p>one</p></li>  =>  <li>one</li>
         (html (replace-regexp-in-string "<li>\\s-*<p>" "<li>" html))
         (html (replace-regexp-in-string "</p>\\s-*</li>" "</li>" html))
         ;; Mark a blank line before a paragraph that follows a paragraph
         ;; or list.  Paragraph margins are dropped below, so this keeps
         ;; the gap that a blank line in the source means.
         ;;   </p><p>B  =>  </p><div><br></div><p>B
         ;;   </ul><p>B =>  </ul><div><br></div><p>B
         (html (replace-regexp-in-string
                "\\(</p>\\|</[ou]l>\\)\\s-*<p\\b"
                "\\1\n<div><br></div>\n<p" html))
         ;; Unwrap a paragraph that introduces a list.  The list starts
         ;; on a new line anyway, and the wrapper adds space before it.
         ;; The content may hold inline tags but no </p>.
         ;;   <p>Ideas for <b>FR1</b>:</p><ul>  =>  Ideas for <b>FR1</b>:<ul>
         (html (replace-regexp-in-string
                "<p>\\(\\(?:[^<]\\|<[^/p]\\|</[^p]\\)*\\)</p>\\s-*\\(<[ou]l\\b\\)"
                (lambda (m)
                  ;; `replace-regexp-in-string' reuses the match data
                  ;; after this returns, and `string-trim' clobbers it.
                  (save-match-data
                    (let ((text (match-string 1 m))
                          (list (match-string 2 m)))
                      (concat (string-trim text) list))))
                html t t))
         ;; Turn remaining paragraphs into <div>s, which have no margin.
         ;;   <p>A</p>  =>  <div>A</div>
         (html (replace-regexp-in-string "<p\\b" "<div" html))
         (html (replace-regexp-in-string "</p>" "</div>" html))
         ;; Google Docs ignores <del> but honors an inline style.
         ;;   <del>x</del>
         ;;   =>  <span style="text-decoration:line-through">x</span>
         (html (replace-regexp-in-string
                "<del>" "<span style=\"text-decoration:line-through\">" html))
         (html (replace-regexp-in-string "</del>" "</span>" html))
         ;; Remove default list margins, which add space above and below.
         ;;   <ul class="org-ul">
         ;;   =>  <ul style="margin-top:0;margin-bottom:0" class="org-ul">
         (html (replace-regexp-in-string
                "<\\([ou]l\\)\\b"
                "<\\1 style=\"margin-top:0;margin-bottom:0\"" html))
         ;; Strip whitespace around block tags, which can paste as empty
         ;; lines.  Whitespace between inline tags is left alone.
         ;;   <div>\n<b>A</b>\n</div>\n<ul>  =>  <div><b>A</b></div><ul>
         (html (replace-regexp-in-string
                "[ \t\n]*\\(</?\\(?:div\\|ul\\|ol\\|li\\)\\b[^>]*>\\)[ \t\n]*"
                "\\1" html)))
    ;; Without a charset, pasted non-ASCII text can come out garbled
    (concat "<meta charset=\"utf-8\">" html)))

(defun copy-html-as-rich-text (html)
  "Clean up HTML and copy it to the clipboard as type text/html.
Gmail and Google Docs then paste bold, bullets, links, etc. natively.
Uses osascript on macOS, otherwise wl-copy or xclip."
  (let* ((html (rich-text-html-cleanup html))
         (status
          (with-temp-buffer
            (cond
             ((eq system-type 'darwin)
              ;; Script on stdin avoids argument length limits
              (insert "set the clipboard to «data HTML"
                      (mapconcat (lambda (b) (format "%02X" b))
                                 (encode-coding-string html 'utf-8) "")
                      "»")
              (call-process-region (point-min) (point-max) "osascript"))
             ((and (getenv "WAYLAND_DISPLAY") (executable-find "wl-copy"))
              (insert html)
              (call-process-region (point-min) (point-max) "wl-copy"
                                   nil nil nil "--type" "text/html"))
             ((executable-find "xclip")
              (insert html)
              (call-process-region (point-min) (point-max) "xclip"
                                   nil nil nil "-selection" "clipboard"
                                   "-t" "text/html"))
             (t (user-error "Need osascript, wl-copy, or xclip"))))))
    (unless (eq status 0) (error "Clipboard copy failed: %s" status))
    (message "Copied region as HTML")))

(defun rich-text-clipboard-html ()
  "Return the clipboard's text/html contents as a string, or nil.
Uses osascript on macOS, otherwise wl-paste or xclip."
  (let ((coding-system-for-read 'utf-8))
    (cond
     ((eq system-type 'darwin)
      ;; osascript prints the HTML as hex: «data HTML3C6D...»
      (let ((out (shell-command-to-string
                  "osascript -e 'the clipboard as «class HTML»' 2>/dev/null")))
        (when (string-match "«data HTML\\([0-9A-Fa-f]*\\)»" out)
          (let* ((hex (match-string 1 out))
                 (bytes (make-string (/ (length hex) 2) 0 nil)))
            (dotimes (i (length bytes))
              (aset bytes i (string-to-number
                             (substring hex (* 2 i) (+ 2 (* 2 i))) 16)))
            (decode-coding-string bytes 'utf-8)))))
     ((and (getenv "WAYLAND_DISPLAY") (executable-find "wl-paste"))
      (with-temp-buffer
        (when (eq 0 (call-process "wl-paste" nil t nil "--type" "text/html"))
          (buffer-string))))
     ((executable-find "xclip")
      (with-temp-buffer
        (when (eq 0 (call-process "xclip" nil t nil "-selection" "clipboard"
                                  "-o" "-t" "text/html"))
          (buffer-string)))))))

(defun rich-text-html-import-cleanup (html)
  "Return clipboard HTML adjusted for a clean pandoc conversion.
Each step below shows an example input and output."
  (let* (;; Google Docs wraps everything in a non-bold <b>, which pandoc
         ;; would turn into a stray bold marker.
         ;;   <b style=... id="docs-internal-guid-1">A</b>  =>  A
         (html (if (string-match
                    "<b\\b[^>]*docs-internal-guid[^>]*>\\(\\(?:.\\|\n\\)*\\)</b>"
                    html)
                   ;; Greedy match, so this </b> is the last one
                   (replace-match "\\1" t nil html)
                 html))
         ;; Google Docs sets bold, italic, and strikethrough with inline
         ;; styles, which pandoc ignores.  Turn them into tags.
         ;;   <span style="font-weight:700">A</span>  =>  <b>A</b>
         (html (replace-regexp-in-string
                "<span\\b[^>]*style=\"\\([^\"]*\\)\"[^>]*>\\([^<]*\\)</span>"
                (lambda (m)
                  (save-match-data
                    (let* ((style (match-string 1 m))
                           (text (match-string 2 m)))
                      (when (string-match-p "font-weight:\\s-*\\(?:[6-9]00\\|bold\\)" style)
                        (setq text (concat "<b>" text "</b>")))
                      (when (string-match-p "font-style:\\s-*italic" style)
                        (setq text (concat "<i>" text "</i>")))
                      (when (string-match-p "text-decoration:[^;]*line-through" style)
                        (setq text (concat "<del>" text "</del>")))
                      text)))
                html t t))
         ;; Drop presentation attributes.  Org puts them in a heading's
         ;; property drawer, and markdown keeps their tags as raw HTML.
         ;;   <h2 id="x" style="...">A</h2>  =>  <h2>A</h2>
         (html (replace-regexp-in-string
                "<[a-zA-Z][^>]*>"
                (lambda (tag)
                  (replace-regexp-in-string
                   (concat "\\s-+\\(?:style\\|class\\|id\\|target\\)="
                           "\\(?:\"[^\"]*\"\\|'[^']*'\\|[^ \t\n>]*\\)")
                   "" tag t t))
                html t t))
         ;; Unwrap paragraphs in list items, which pandoc turns into loose
         ;; lists with blank lines between items.
         ;;   <li ...><p ...>one</p></li>  =>  <li>one</li>
         (html (replace-regexp-in-string "<li\\b[^>]*>\\s-*<p\\b[^>]*>" "<li>" html))
         (html (replace-regexp-in-string "</p>\\s-*\\(</li>\\|<[ou]l\\b\\)" "\\1" html))
         ;; Non-breaking spaces become plain spaces
         ;;   a&nbsp;b  =>  a b
         (html (replace-regexp-in-string "&nbsp;\\|\u00a0" " " html)))
    html))

(defun rich-text-clipboard-convert (to)
  "Return the clipboard's HTML converted by pandoc to format TO, or nil.
TO is a pandoc writer, with extensions, like \"org\" or
\"gfm-raw_html\".  Returns nil when the clipboard holds no HTML."
  (when-let* ((html (rich-text-clipboard-html)))
    (unless (executable-find "pandoc") (user-error "Need pandoc"))
    (with-temp-buffer
      (insert (rich-text-html-import-cleanup html))
      (let ((coding-system-for-read 'utf-8)
            (coding-system-for-write 'utf-8))
        (unless (eq 0 (call-process-region (point-min) (point-max) "pandoc"
                                           t t nil "-f" "html-auto_identifiers" "-t" to
                                           "--wrap=none"))
          (error "pandoc failed: %s" (buffer-string))))
      ;; Lines holding only a line break, from <br> between blocks: \\
      ;; in org, \ in markdown
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*\\\\\\{1,2\\}[ \t]*$" nil t)
        (replace-match ""))
      ;; Pandoc's org writer straightens a closing curly quote but not an
      ;; opening one.  Straighten all curly quotes; org exports straight
      ;; quotes as smart quotes.
      ;;   ‘A’ “B”  =>  'A' "B"
      (when (string-prefix-p "org" to)
        (goto-char (point-min))
        (while (re-search-forward "[‘’]" nil t) (replace-match "'"))
        (goto-char (point-min))
        (while (re-search-forward "[“”]" nil t) (replace-match "\"")))
      ;; Trailing whitespace, then extra blank lines
      (goto-char (point-min))
      (while (re-search-forward "[ \t]+$" nil t) (replace-match ""))
      (goto-char (point-min))
      (while (re-search-forward "\n\n\n+" nil t) (replace-match "\n\n"))
      (string-trim (buffer-string)))))

(provide 'rich-text)

;;; rich-text.el ends here
