;;; org-extras-test.el --- tests for elisp/org-extras.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run:
;;   $ emacs --batch -L ~/.emacs.d/elisp -l ~/.emacs.d/test/org-extras-test.el \
;;       -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org-extras)
(require 'rich-text)

;;; org-paste--demote-headings

(ert-deftest org-extras-test-demote-top-level ()
  (should (equal (org-paste--demote-headings "** A\nx\n*** B" 0)
                 "* A\nx\n** B")))

(ert-deftest org-extras-test-demote-under-heading ()
  (should (equal (org-paste--demote-headings "** A\n*** B\n** C" 2)
                 "*** A\n**** B\n*** C")))

(ert-deftest org-extras-test-demote-deep-source ()
  (should (equal (org-paste--demote-headings "**** A" 1) "** A")))

(ert-deftest org-extras-test-demote-no-headings ()
  (let ((org "1. *Bold* item\n- *x*"))
    (should (equal (org-paste--demote-headings org 3) org))))

;;; org-paste-rich-text

(defmacro org-extras-test-paste (buffer converted &rest body)
  "Paste CONVERTED into an org buffer holding BUFFER, then run BODY.
Point starts at the | in BUFFER, which is removed."
  (declare (indent 2))
  `(with-temp-buffer
     (org-mode)
     (insert ,buffer)
     (goto-char (point-min))
     (search-forward "|")
     (delete-char -1)
     (cl-letf (((symbol-function 'rich-text-clipboard-convert)
                (lambda (_to) ,converted)))
       (org-paste-rich-text))
     ,@body))

(ert-deftest org-extras-test-paste-nests-headings ()
  (org-extras-test-paste "* Top\n** Sub\n|" "** A\ntext\n*** B"
    (should (equal (buffer-string) "* Top\n** Sub\n*** A\ntext\n**** B\n"))))

(ert-deftest org-extras-test-paste-in-h1-body ()
  (org-extras-test-paste "* Top\nbody\n|" "*** A\ntext\n\n*** B\n**** C"
    (should (equal (buffer-string)
                   "* Top\nbody\n** A\ntext\n\n** B\n*** C\n"))))

(ert-deftest org-extras-test-paste-in-h2-body ()
  (org-extras-test-paste "* Top\n** Sub\nbody\n|"
      "*** A\ntext\n\n*** B\n**** C"
    (should (equal (buffer-string)
                   "* Top\n** Sub\nbody\n*** A\ntext\n\n*** B\n**** C\n"))))

(ert-deftest org-extras-test-paste-mid-section ()
  ;; Text after point ends up under the last pasted heading
  (org-extras-test-paste "* Top\nbody\n|more\n" "*** A\ntext"
    (should (equal (buffer-string) "* Top\nbody\n** A\ntext\nmore\n"))))

(ert-deftest org-extras-test-paste-before-first-heading ()
  (org-extras-test-paste "preamble\n|\n* Later\n" "*** A\n**** B"
    (should (equal (buffer-string) "preamble\n* A\n** B\n\n* Later\n"))))

(ert-deftest org-extras-test-paste-heading-mid-line ()
  (org-extras-test-paste "* Top\nnote|" "* A"
    (should (equal (buffer-string) "* Top\nnote\n** A\n"))))

(ert-deftest org-extras-test-paste-sets-mark ()
  (org-extras-test-paste "* Top\n|" "text"
    (should (= (mark) 7))
    (should (= (point) (point-max)))))

(ert-deftest org-extras-test-paste-falls-back-to-yank ()
  (let ((kill-ring '("plain")))
    (org-extras-test-paste "|" nil
      (should (equal (buffer-string) "plain")))))

;;; org-extras-test.el ends here
