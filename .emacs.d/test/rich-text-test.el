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
  "Run BODY with `rich-text-clipboard-html' returning HTML."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'rich-text-clipboard-html) (lambda () ,html)))
     ,@body))

;;; rich-text-html-import-cleanup

(defun rich-text-test-count (needle haystack)
  "Return the number of times NEEDLE occurs in HAYSTACK."
  (1- (length (split-string haystack (regexp-quote needle)))))

(ert-deftest rich-text-test-cleanup-drops-gdocs-wrapper ()
  (let ((html (rich-text-html-import-cleanup rich-text-test-gdocs-html)))
    (should-not (string-match-p "docs-internal-guid" html))
    ;; Only the <b> added for the bold span remains, opening and closing
    (should (= 1 (rich-text-test-count "<b>" html)))
    (should (= 1 (rich-text-test-count "</b>" html)))))

(ert-deftest rich-text-test-cleanup-inline-styles ()
  (let ((html (rich-text-html-import-cleanup rich-text-test-gdocs-html)))
    (should (string-match-p "<b>Bold</b>" html))
    (should (string-match-p "<i>Title</i>" html))
    (should (string-match-p "<del>struck</del>" html))
    ;; Normal-weight spans are unwrapped, not bolded
    (should (string-match-p "<a href=\"https://example.com/\">link</a>" html))))

(ert-deftest rich-text-test-cleanup-unwraps-list-paragraphs ()
  (let ((html (rich-text-html-import-cleanup rich-text-test-gdocs-html)))
    (should-not (string-match-p "<li[^>]*>\\s-*<p" html))
    (should-not (string-match-p "</p>\\s-*</li>" html))))

(ert-deftest rich-text-test-cleanup-strips-attributes ()
  (should (equal (rich-text-html-import-cleanup
                  (concat "<h2 id=\"x\" class='c' style=\"a: b;\">H</h2>"
                          "<a href=\"u\" target=_blank>L</a>"))
                 "<h2>H</h2><a href=\"u\">L</a>")))

(ert-deftest rich-text-test-cleanup-attributes-in-text-unchanged ()
  (let ((html "<p>set style=\"x\" here</p>"))
    (should (equal (rich-text-html-import-cleanup html) html))))

(ert-deftest rich-text-test-cleanup-nbsp ()
  (should (equal (rich-text-html-import-cleanup "a&nbsp;b c") "a b c")))

(ert-deftest rich-text-test-cleanup-plain-html-unchanged ()
  (let ((html "<p>A <b>bold</b> <a href=\"x\">link</a></p>"))
    (should (equal (rich-text-html-import-cleanup html) html))))

;;; rich-text-clipboard-convert

(ert-deftest rich-text-test-convert-gdocs-to-org ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gdocs-html
    (should (equal (rich-text-clipboard-convert "org")
                   (concat "/Title/\n"
                           "\n"
                           "1. *Bold* and [[https://example.com/][link]]\n"
                           "   1. +struck+\n"
                           "2. Two")))))

(ert-deftest rich-text-test-convert-gdocs-to-gfm ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gdocs-html
    (should (equal (rich-text-clipboard-convert "gfm-raw_html")
                   (concat "*Title*\n"
                           "\n"
                           "1.  **Bold** and [link](https://example.com/)\n"
                           "    1.  ~~struck~~\n"
                           "2.  Two")))))

(ert-deftest rich-text-test-convert-gmail-to-org ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gmail-html
    (should (equal (rich-text-clipboard-convert "org")
                   (concat "** Quick Tip:\n"
                           "To start:\n"
                           "\n"
                           "1. Log in to *Blue*.\n"
                           "2. Choose *'View Settings'*.\n"
                           "\n"
                           "*** Need Assistance?\n"
                           "Email [[mailto:help@example.com]"
                           "[help@example.com]].")))))

(ert-deftest rich-text-test-convert-gmail-to-gfm ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard rich-text-test-gmail-html
    (should (equal (rich-text-clipboard-convert "gfm-raw_html")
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

(ert-deftest rich-text-test-convert-org-straight-quotes ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<p>‘a’ “b” it’s</p>"
    (should (equal (rich-text-clipboard-convert "org") "'a' \"b\" it's"))
    ;; Markdown keeps curly quotes
    (should (equal (rich-text-clipboard-convert "gfm-raw_html")
                   "‘a’ “b” it’s"))))

(ert-deftest rich-text-test-convert-no-html ()
  (rich-text-test-with-clipboard nil
    (should-not (rich-text-clipboard-convert "org"))))

(ert-deftest rich-text-test-convert-drops-line-breaks ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<p>A</p><br><br><br><p>B</p>"
    (should (equal (rich-text-clipboard-convert "org") "A\n\nB"))
    (should (equal (rich-text-clipboard-convert "gfm-raw_html") "A\n\nB"))))

(ert-deftest rich-text-test-convert-utf8 ()
  (skip-unless (executable-find "pandoc"))
  (rich-text-test-with-clipboard "<p>café · naïve</p>"
    (should (equal (rich-text-clipboard-convert "org") "café · naïve"))))

;;; rich-text-test.el ends here
