;;; rich-text-test.el --- tests for elisp/rich-text.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run:
;;   $ emacs --batch -L ~/.emacs.d/elisp -l ~/.emacs.d/test/rich-text-test.el \
;;       -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'rich-text)

(defconst rich-text-test-gdocs-html
  (concat
   "<meta charset='utf-8'><meta charset=\"utf-8\">"
   "<b style=\"font-weight:normal;\" id=\"docs-internal-guid-1234\">"
   "<p dir=\"ltr\" style=\"margin-top:0pt;\">"
   "<span style=\"font-weight:400;font-style:italic;\">Title</span></p>"
   "<ol style=\"margin-top:0;\">"
   "<li dir=\"ltr\" style=\"list-style-type:decimal;\" aria-level=\"1\">"
   "<p dir=\"ltr\" style=\"margin-top:0pt;\" role=\"presentation\">"
   "<span style=\"font-weight:700;font-style:normal;\">Bold</span>"
   "<span style=\"font-weight:400;\"> and&nbsp; </span>"
   "<a href=\"https://example.com/\"><span style=\"font-weight:400;\">"
   "link</span></a></p>"
   "<ol style=\"margin-top:0;\">"
   "<li dir=\"ltr\" aria-level=\"2\"><p dir=\"ltr\" role=\"presentation\">"
   "<span style=\"text-decoration:line-through;\">struck</span></p></li>"
   "</ol></li>"
   "<li dir=\"ltr\" aria-level=\"1\"><p dir=\"ltr\" role=\"presentation\">"
   "<span style=\"font-weight:400;\">Two</span></p></li>"
   "</ol></b><br>")
  "Clipboard HTML shaped like a copy from Google Docs.")

(defconst rich-text-test-gmail-html
  (concat
   "<meta charset='utf-8'>"
   "<div style=\"color: rgb(32, 32, 32); font-family: &quot;Open Sans&quot;;\">"
   "<h2 style=\"font-size: 1.1rem;\">Quick Tip:</h2>"
   "<p style=\"margin-bottom: 10px;\">To start:</p>"
   "<ol style=\"margin-top: 0px;\">"
   "<li style=\"margin-left: 15px;\">Log in to <strong>Blue</strong>.</li>"
   "<li style=\"margin-left: 15px;\">Choose <strong>‘View Settings’</strong>.</li>"
   "</ol></div>"
   "<h3 style=\"color: rgb(32, 32, 32);\">Need Assistance?</h3>"
   "<p style=\"color: rgb(32, 32, 32);\">Email "
   "<a href=\"mailto:help@example.com\" target=\"_blank\" "
   "style=\"color: rgb(17, 85, 204);\">help@example.com</a>.</p>")
  "Clipboard HTML shaped like a copy from Gmail.")

(defmacro rich-text-test-with-clipboard (html &rest body)
  "Run BODY with `rich-text-yank-html' returning HTML."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'rich-text-yank-html) (lambda () ,html)))
     ,@body))

;;; rich-text-yank-html

(defmacro rich-text-test-with-selection (selection &rest body)
  "Run BODY with the clipboard's text/html holding SELECTION."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'gui-get-selection)
              (lambda (&rest _) ,selection)))
     ,@body))

(ert-deftest rich-text-test-yank-html ()
  (rich-text-test-with-selection "<b>A</b>"
    (should (equal (rich-text-yank-html) "<b>A</b>"))))

(ert-deftest rich-text-test-yank-html-empty ()
  ;; Emacs returns "" when the clipboard holds no HTML
  (rich-text-test-with-selection ""
    (should-not (rich-text-yank-html)))
  (rich-text-test-with-selection nil
    (should-not (rich-text-yank-html))))

;;; rich-text-yank-cleanup

(defconst rich-text-test-claude-html
  (concat
   "<meta charset='utf-8'><h3>Ada Lovelace — guest</h3>"
   "<p>Ada’s work spans human–computer interaction, including"
   " <em>Notes</em>. Ask: <strong>“What’s next?”</strong>"
   " (<a href=\"https://example.com/ada\" target=\"_blank\""
   " rel=\"noopener noreferrer\">profile</a>)</p>"
   "<p><strong>Theme:</strong> computing—an easy bridge.</p>")
  "Clipboard HTML shaped like a copy from a Claude.ai chat.")

(defconst rich-text-test-gdocs-heading-html
  (concat
   "<meta charset='utf-8'>"
   "<b style=\"font-weight:normal;\" id=\"docs-internal-guid-1234\">"
   "<h2 dir=\"ltr\" id=\"h.abc123\" style=\"margin-top:18pt;\">"
   "<span style=\"font-size:16pt;font-weight:700;\">Title</span></h2>"
   "<p dir=\"ltr\"><span style=\"font-weight:400;\">body</span></p></b>")
  "Clipboard HTML shaped like a Google Docs heading and paragraph.")

(defun rich-text-test-count (needle haystack)
  "Return the number of times NEEDLE occurs in HAYSTACK."
  (1- (length (split-string haystack (regexp-quote needle)))))

(ert-deftest rich-text-test-yank-cleanup-drops-gdocs-wrapper ()
  (let ((html (rich-text-yank-cleanup rich-text-test-gdocs-html)))
    (should-not (string-match-p "docs-internal-guid" html))
    ;; Only the <b> added for the bold span remains, opening and closing
    (should (= 1 (rich-text-test-count "<b>" html)))
    (should (= 1 (rich-text-test-count "</b>" html)))))

(ert-deftest rich-text-test-yank-cleanup-inline-styles ()
  (let ((html (rich-text-yank-cleanup rich-text-test-gdocs-html)))
    (should (string-match-p "<b>Bold</b>" html))
    (should (string-match-p "<i>Title</i>" html))
    (should (string-match-p "<del>struck</del>" html))
    ;; Normal-weight spans are unwrapped, not bolded
    (should (string-match-p "<a href=\"https://example.com/\">link</a>" html))))

(ert-deftest rich-text-test-yank-cleanup-unwraps-list-paragraphs ()
  (let ((html (rich-text-yank-cleanup rich-text-test-gdocs-html)))
    (should-not (string-match-p "<li[^>]*>\\s-*<p" html))
    (should-not (string-match-p "</p>\\s-*</li>" html))))

(ert-deftest rich-text-test-yank-cleanup-nbsp ()
  (should (equal (rich-text-yank-cleanup "a&nbsp;b c") "a b c")))

(ert-deftest rich-text-test-yank-cleanup-plain-html-unchanged ()
  (let ((html "<p>A <b>bold</b> <a href=\"x\">link</a></p>"))
    (should (equal (rich-text-yank-cleanup html) html))))

;;; rich-text-yank-convert

(ert-deftest rich-text-test-yank-convert-gdocs-to-org ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gdocs-html
    (should (equal (rich-text-yank-convert "org")
                   (concat "/Title/\n"
                           "\n"
                           "1. *Bold* and [[https://example.com/][link]]\n"
                           "   1. +struck+\n"
                           "2. Two")))))

(ert-deftest rich-text-test-yank-convert-gdocs-to-gfm ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gdocs-html
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   (concat "*Title*\n"
                           "\n"
                           "1.  **Bold** and [link](https://example.com/)\n"
                           "    1.  ~~struck~~\n"
                           "2.  Two")))))

(ert-deftest rich-text-test-yank-convert-gmail-to-org ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gmail-html
    (should (equal (rich-text-yank-convert "org")
                   (concat "** Quick Tip:\n"
                           "To start:\n"
                           "\n"
                           "1. Log in to *Blue*.\n"
                           "2. Choose *'View Settings'*.\n"
                           "\n"
                           "*** Need Assistance?\n"
                           "Email [[mailto:help@example.com]"
                           "[help@example.com]].")))))

(ert-deftest rich-text-test-yank-convert-gmail-to-gfm ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gmail-html
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   (concat "## Quick Tip:\n"
                           "\n"
                           "To start:\n"
                           "\n"
                           "1.  Log in to **Blue**.\n"
                           "2.  Choose **‘View Settings’**.\n"
                           "\n"
                           "### Need Assistance?\n"
                           "\n"
                           "Email <help@example.com>.")))))

(ert-deftest rich-text-test-yank-convert-org-straight-quotes ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<p>‘a’ “b” it’s</p>"
    (should (equal (rich-text-yank-convert "org") "'a' \"b\" it's"))
    ;; Markdown keeps curly quotes
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   "‘a’ “b” it’s"))))

(ert-deftest rich-text-test-yank-convert-no-html ()
  (rich-text-test-with-clipboard nil
    (should-not (rich-text-yank-convert "org"))))

(ert-deftest rich-text-test-yank-convert-drops-line-breaks ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<p>A</p><br><br><br><p>B</p>"
    (should (equal (rich-text-yank-convert "org") "A\n\nB"))
    (should (equal (rich-text-yank-convert "gfm-raw_html") "A\n\nB"))))

(ert-deftest rich-text-test-yank-convert-drops-heading-attributes ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard
      (concat "<h3 id=\"a\" class='c' style=\"a: b;\" lang=\"en\""
              " data-x=\"1\">A</h3><p>b</p>")
    (should (equal (rich-text-yank-convert "org") "*** A\nb"))
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   "### A\n\nb"))))

(ert-deftest rich-text-test-yank-convert-no-auto-identifiers ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<h3>Amy J. Ko</h3><p>b</p>"
    (should (equal (rich-text-yank-convert "org") "*** Amy J. Ko\nb"))))

(ert-deftest rich-text-test-yank-convert-unwraps-divs-and-spans ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard
      (concat "<div class=\"note\" lang=\"en\"><p>a"
              " <span lang=\"fr\" data-x=\"1\">b</span></p></div>")
    (should (equal (rich-text-yank-convert "org") "a b"))
    (should (equal (rich-text-yank-convert "gfm-raw_html") "a b"))))

(ert-deftest rich-text-test-yank-convert-drops-link-attributes ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard
      "<p><a href=\"https://x.org/\" target=_blank class=\"c\">L</a></p>"
    (should (equal (rich-text-yank-convert "org") "[[https://x.org/][L]]"))
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   "[L](https://x.org/)"))))

(ert-deftest rich-text-test-yank-convert-keeps-code-language ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard
      "<pre class=\"python\" id=\"x\"><code>x = 1</code></pre>"
    (should (equal (rich-text-yank-convert "org")
                   "#+begin_src python\nx = 1\n#+end_src"))
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   "``` python\nx = 1\n```"))))

(ert-deftest rich-text-test-yank-convert-attributes-in-text-unchanged ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<p>set style=\"x\" here</p>"
    (should (equal (rich-text-yank-convert "org")
                   "set style=\"x\" here"))))

(ert-deftest rich-text-test-yank-convert-gdocs-heading ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gdocs-heading-html
    (should (equal (rich-text-yank-convert "org") "** Title\nbody"))
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   "## Title\n\nbody"))))

(ert-deftest rich-text-test-yank-convert-claude-to-org ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-claude-html
    (should (equal (rich-text-yank-convert "org")
                   (concat "*** Ada Lovelace --- guest\n"
                           "Ada's work spans human--computer interaction,"
                           " including /Notes/. Ask: *\"What's next?\"*"
                           " ([[https://example.com/ada][profile]])\n"
                           "\n"
                           "*Theme:* computing---an easy bridge.")))))

(ert-deftest rich-text-test-yank-convert-claude-to-gfm ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-claude-html
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   (concat "### Ada Lovelace — guest\n"
                           "\n"
                           "Ada’s work spans human–computer interaction,"
                           " including *Notes*. Ask: **“What’s next?”**"
                           " ([profile](https://example.com/ada))\n"
                           "\n"
                           "**Theme:** computing—an easy bridge.")))))

(ert-deftest rich-text-test-yank-convert-drops-image-and-table-attributes ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard
      (concat "<p><img src=\"https://x.org/a.png\" alt=\"A\" width=\"10\""
              " class=\"c\"></p>"
              "<table class=\"t\"><tr><td style=\"s\">a</td><td>b</td></tr>"
              "</table>")
    (should (equal (rich-text-yank-convert "org")
                   "[[https://x.org/a.png]]\n\n| a | b |"))
    (should (equal (rich-text-yank-convert "gfm-raw_html")
                   (concat "![A](https://x.org/a.png)\n\n"
                           "|     |     |\n|-----|-----|\n| a   | b   |")))))

(ert-deftest rich-text-test-yank-convert-inline-code ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard
      "<p>run <code class=\"python\" id=\"y\">x</code></p>"
    (should (equal (rich-text-yank-convert "org") "run =x="))
    (should (equal (rich-text-yank-convert "gfm-raw_html") "run `x`"))))

(ert-deftest rich-text-test-lua-filter-exists ()
  (should (file-readable-p rich-text-lua-filter)))

(ert-deftest rich-text-test-yank-convert-utf8 ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<p>café · naïve</p>"
    (should (equal (rich-text-yank-convert "org") "café · naïve"))))

;;; rich-text-test.el ends here
