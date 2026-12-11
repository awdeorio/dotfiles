;;; markdown-extras-test.el --- tests for elisp/markdown-extras.el -*- lexical-binding: t -*-

;;; Commentary:

;; Needs markdown-mode from elpa, hence package-initialize.  Run:
;;   $ emacs --batch -L ~/.emacs.d/elisp -l ~/.emacs.d/test/markdown-extras-test.el \
;;       -f ert-run-tests-batch-and-exit

;;; Code:

(require 'package)
(package-initialize)
(require 'ert)
(require 'cl-lib)
(require 'markdown-extras)
(require 'rich-text)

;;; markdown-yank--demote-headings

(ert-deftest markdown-extras-test-demote-top-level ()
  (should (equal (markdown-yank--demote-headings "## A\nx\n### B" 0)
                 "# A\nx\n## B")))

(ert-deftest markdown-extras-test-demote-under-heading ()
  (should (equal (markdown-yank--demote-headings "## A\n### B\n## C" 2)
                 "### A\n#### B\n### C")))

(ert-deftest markdown-extras-test-demote-caps-at-6 ()
  (should (equal (markdown-yank--demote-headings "# A\n### B" 5)
                 "###### A\n###### B")))

(ert-deftest markdown-extras-test-demote-skips-fences ()
  (should (equal (markdown-yank--demote-headings
                  "# A\n```\n# comment\n```\n~~~\n## x\n~~~" 1)
                 "## A\n```\n# comment\n```\n~~~\n## x\n~~~")))

(ert-deftest markdown-extras-test-demote-no-headings ()
  (let ((md "1.  **Bold** #tag\n\\# not a heading"))
    (should (equal (markdown-yank--demote-headings md 3) md))))

;;; markdown-level-at-point

(ert-deftest markdown-extras-test-level-at-point ()
  (with-temp-buffer
    (gfm-mode)
    (insert "x\n# A\n## B\n```\n# c\n```\ntext")
    (should (= (markdown-level-at-point) 2))
    (goto-char (point-min))
    (should (= (markdown-level-at-point) 0))))

;;; markdown-yank-rich-text

(defmacro markdown-extras-test-yank (buffer converted &rest body)
  "Yank CONVERTED into a gfm buffer holding BUFFER, then run BODY.
Point starts at the | in BUFFER, which is removed."
  (declare (indent 2))
  `(with-temp-buffer
     (gfm-mode)
     (insert ,buffer)
     (goto-char (point-min))
     (search-forward "|")
     (delete-char -1)
     (cl-letf (((symbol-function 'rich-text-yank-convert)
                (lambda (_to _html) ,converted)))
       (markdown-yank-rich-text 'text/html "<p>html</p>"))
     ,@body))

(ert-deftest markdown-extras-test-yank-converts-html ()
  (with-temp-buffer
    (gfm-mode)
    (cl-letf (((symbol-function 'rich-text-yank-convert)
               (lambda (to html)
                 (should (equal to "gfm-raw_html"))
                 (should (equal html "<b>A</b>"))
                 "**A**")))
      (markdown-yank-rich-text 'text/html "<b>A</b>"))
    (should (equal (buffer-string) "**A**\n"))))

(ert-deftest markdown-extras-test-yank-nests-headings ()
  (markdown-extras-test-yank "# Top\n## Sub\n|" "## A\n\ntext\n\n### B"
    (should (equal (buffer-string)
                   "# Top\n## Sub\n### A\n\ntext\n\n#### B\n"))))

(ert-deftest markdown-extras-test-yank-in-h1-body ()
  (markdown-extras-test-yank "# Top\n\nbody\n\n|"
      "### A\n\ntext\n\n### B\n\n#### C"
    (should (equal (buffer-string)
                   (concat "# Top\n\nbody\n\n"
                           "## A\n\ntext\n\n## B\n\n### C\n")))))

(ert-deftest markdown-extras-test-yank-in-h2-body ()
  (markdown-extras-test-yank "# Top\n\n## Sub\n\nbody\n\n|"
      "### A\n\ntext\n\n### B\n\n#### C"
    (should (equal (buffer-string)
                   (concat "# Top\n\n## Sub\n\nbody\n\n"
                           "### A\n\ntext\n\n### B\n\n#### C\n")))))

(ert-deftest markdown-extras-test-yank-mid-section ()
  ;; Text after point ends up under the last yanked heading
  (markdown-extras-test-yank "# Top\n\nbody\n\n|more\n" "### A\n\ntext"
    (should (equal (buffer-string)
                   "# Top\n\nbody\n\n## A\n\ntext\nmore\n"))))

(ert-deftest markdown-extras-test-yank-before-first-heading ()
  (markdown-extras-test-yank "preamble\n\n|\n# Later\n" "### A\n\n#### B"
    (should (equal (buffer-string)
                   "preamble\n\n# A\n\n## B\n\n# Later\n"))))

(ert-deftest markdown-extras-test-yank-sets-mark ()
  (markdown-extras-test-yank "# Top\n\n|" "text"
    (should (= (mark) 8))
    (should (= (point) (point-max)))))

(ert-deftest markdown-extras-test-yank-heading-mid-line ()
  (markdown-extras-test-yank "# Top\nnote|" "# A"
    (should (equal (buffer-string) "# Top\nnote\n## A\n"))))

;;; markdown-extras-test.el ends here
