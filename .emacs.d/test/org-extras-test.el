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

;;; org-yank--demote-headings

(ert-deftest org-extras-test-demote-top-level ()
  (should (equal (org-yank--demote-headings "** A\nx\n*** B" 0)
                 "* A\nx\n** B")))

(ert-deftest org-extras-test-demote-under-heading ()
  (should (equal (org-yank--demote-headings "** A\n*** B\n** C" 2)
                 "*** A\n**** B\n*** C")))

(ert-deftest org-extras-test-demote-deep-source ()
  (should (equal (org-yank--demote-headings "**** A" 1) "** A")))

(ert-deftest org-extras-test-demote-no-headings ()
  (let ((org "1. *Bold* item\n- *x*"))
    (should (equal (org-yank--demote-headings org 3) org))))

;;; org-yank-rich-text

(defmacro org-extras-test-yank (buffer converted &rest body)
  "Yank CONVERTED into an org buffer holding BUFFER, then run BODY.
Point starts at the | in BUFFER, which is removed."
  (declare (indent 2))
  `(with-temp-buffer
     (org-mode)
     (insert ,buffer)
     (goto-char (point-min))
     (search-forward "|")
     (delete-char -1)
     (cl-letf (((symbol-function 'rich-text-yank-convert)
                (lambda (_to _html) ,converted)))
       (org-yank-rich-text 'text/html "<p>html</p>"))
     ,@body))

(ert-deftest org-extras-test-yank-converts-html ()
  (with-temp-buffer
    (org-mode)
    (cl-letf (((symbol-function 'rich-text-yank-convert)
               (lambda (to html)
                 (should (equal to "org"))
                 (should (equal html "<b>A</b>"))
                 "*A*")))
      (org-yank-rich-text 'text/html "<b>A</b>"))
    (should (equal (buffer-string) "*A*\n"))))

(ert-deftest org-extras-test-yank-nests-headings ()
  (org-extras-test-yank "* Top\n** Sub\n|" "** A\ntext\n*** B"
    (should (equal (buffer-string) "* Top\n** Sub\n*** A\ntext\n**** B\n"))))

(ert-deftest org-extras-test-yank-in-h1-body ()
  (org-extras-test-yank "* Top\nbody\n|" "*** A\ntext\n\n*** B\n**** C"
    (should (equal (buffer-string)
                   "* Top\nbody\n** A\ntext\n\n** B\n*** C\n"))))

(ert-deftest org-extras-test-yank-in-h2-body ()
  (org-extras-test-yank "* Top\n** Sub\nbody\n|"
      "*** A\ntext\n\n*** B\n**** C"
    (should (equal (buffer-string)
                   "* Top\n** Sub\nbody\n*** A\ntext\n\n*** B\n**** C\n"))))

(ert-deftest org-extras-test-yank-mid-section ()
  ;; Text after point ends up under the last yanked heading
  (org-extras-test-yank "* Top\nbody\n|more\n" "*** A\ntext"
    (should (equal (buffer-string) "* Top\nbody\n** A\ntext\nmore\n"))))

(ert-deftest org-extras-test-yank-before-first-heading ()
  (org-extras-test-yank "preamble\n|\n* Later\n" "*** A\n**** B"
    (should (equal (buffer-string) "preamble\n* A\n** B\n\n* Later\n"))))

(ert-deftest org-extras-test-yank-heading-mid-line ()
  (org-extras-test-yank "* Top\nnote|" "* A"
    (should (equal (buffer-string) "* Top\nnote\n** A\n"))))

(ert-deftest org-extras-test-yank-sets-mark ()
  (org-extras-test-yank "* Top\n|" "text"
    (should (= (mark) 7))
    (should (= (point) (point-max)))))

;;; org-insert-link-dwim

(defun org-extras-test-link-dwim (clipboard region &optional prefix)
  "Run `org-insert-link-dwim' on \"see docs here\" and return the result.
CLIPBOARD is the latest kill, or nil for an empty kill ring.  Select
\"docs\" if REGION is non-nil.  PREFIX is the prefix argument.  Return
the buffer text, or `prompt' if it fell back to `org-insert-link'."
  (with-temp-buffer
    (org-mode)
    (insert "see docs here")
    (goto-char 5)
    (when region
      (set-mark 5)
      (goto-char 9)
      (activate-mark))
    (let ((transient-mark-mode t)
          (interprogram-paste-function nil)
          (kill-ring (and clipboard (list clipboard)))
          (kill-ring-yank-pointer nil)
          (current-prefix-arg prefix))
      (setq kill-ring-yank-pointer kill-ring)
      (cl-letf* ((call (symbol-function 'call-interactively))
                 ((symbol-function 'call-interactively)
                  (lambda (fn &rest args)
                    (if (eq fn 'org-insert-link)
                        (throw 'prompt 'prompt)
                      (apply call fn args)))))
        (catch 'prompt
          (org-insert-link-dwim)
          (buffer-string))))))

(ert-deftest org-extras-test-link-dwim-region-and-url ()
  (should (equal (org-extras-test-link-dwim " https://a.com/x?id=1#sec\n" t)
                 "see [[https://a.com/x?id=1#sec][docs]] here")))

(ert-deftest org-extras-test-link-dwim-falls-back ()
  (should (eq (org-extras-test-link-dwim "https://a.com" nil) 'prompt))
  (should (eq (org-extras-test-link-dwim "not a url" t) 'prompt))
  (should (eq (org-extras-test-link-dwim "https://a.com and more" t) 'prompt))
  (should (eq (org-extras-test-link-dwim nil t) 'prompt))
  (should (eq (org-extras-test-link-dwim "https://a.com" t '(4)) 'prompt)))

;;; org-speed-open-item-link

(defun org-extras-test-open-item (text &optional choice)
  "Press the item speed key `o' at the | in TEXT; return the opened URL.
CHOICE is the label picked if prompted; prompting without it fails."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (let ((start (point))
          opened)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq opened url)))
                ((symbol-function 'completing-read)
                 (lambda (_prompt links &rest _)
                   (should choice)
                   (should (assoc choice links))
                   choice)))
        (call-interactively (org-item-speed-command-activate "o")))
      (should (= (point) start))
      opened)))

(ert-deftest org-extras-test-open-item-one-link ()
  (should (equal (org-extras-test-open-item
                  (concat "* H\n- [X] A ([[https://a.com/?u=x@y.z#all/1][email]])\n"
                          "|- [ ] B ([[https://b.com/?u=x@y.z#all/2][email]])\n"
                          "- [ ] C ([[https://c.com][email]])\n"))
                 "https://b.com/?u=x@y.z#all/2"))
  (should (equal (org-extras-test-open-item "- a\n|  - https://b.com\n")
                 "https://b.com")))

(ert-deftest org-extras-test-open-item-prompts ()
  (should (equal (org-extras-test-open-item
                  "|- [[https://a.com][a]] [[https://b.com][b]]\n"
                  "b (https://b.com)")
                 "https://b.com")))

(ert-deftest org-extras-test-open-item-no-link ()
  ;; Neither a child's link nor verbatim text counts
  (should-error (org-extras-test-open-item
                 "|- a =https://v.com=\n  - [[https://b.com][b]]\n")
                :type 'user-error))

;;; org-speed-paste-item

(defun org-extras-test-item-keys (text keys &optional kill)
  "Press item speed KEYS, a string, at the | in TEXT.
KILL is the latest kill.  Return the buffer text, with | at point."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (let ((interprogram-paste-function nil)
          (interprogram-cut-function nil)
          (kill-ring (and kill (list kill)))
          (kill-ring-yank-pointer nil)
          (before (buffer-string))
          (last-command nil))
      (setq kill-ring-yank-pointer kill-ring)
      (condition-case err
          (dolist (key (split-string keys "" t))
            (call-interactively (org-item-speed-command-activate key)))
        (user-error
         (should (equal (buffer-string) before))
         (signal (car err) (cdr err)))))
    (insert "|")
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest org-extras-test-paste-item-undoes-cut ()
  (dolist (text '("* H [1/2]\n|- [X] a\n  - a1\n- [ ] b\n"
                  "- a\n  |- a1\n  - a2\n- b\n"
                  "1. a\n|2. b\n   more\n3. c\n"
                  "|- a\n\n- b\n\n- c\n"))
    (should (equal (org-extras-test-item-keys text "ky") text))))

(ert-deftest org-extras-test-paste-item-matches-target ()
  ;; Indentation, with children
  (should (equal (org-extras-test-item-keys
                  "- a\n  |- a1\n" "y" "- x\n  - x1\n- z\n")
                 "- a\n  |- x\n    - x1\n  - z\n  - a1\n"))
  ;; Bullets, numbering, and children of a wider bullet
  (should (equal (org-extras-test-item-keys
                  "|1. a\n2. b\n" "y" "- x\n  - x1\n")
                 "|1. x\n   - x1\n2. a\n3. b\n"))
  ;; * is a bullet only when indented
  (should (equal (org-extras-test-item-keys "|- a\n" "y" "  * x\n")
                 "|- x\n- a\n"))
  (should (equal (org-extras-test-item-keys "  |* a\n" "y" "- x")
                 "  |* x\n  * a\n")))

(ert-deftest org-extras-test-paste-item-updates-checkbox-count ()
  (should (equal (org-extras-test-item-keys
                  "* H [0/1]\n|- [ ] a\n" "y" "- [X] x\n")
                 "* H [1/2]\n|- [X] x\n- [ ] a\n")))

(ert-deftest org-extras-test-paste-item-not-a-list ()
  (dolist (kill '("plain" "* H\n" "** H\n- x\n" "- x\n* H\n" "- x\ntext\n"
                  "text\n- x\n" "  - x\n- z\n" ""))
    (should-error (org-extras-test-item-keys "|- a\n" "y" kill)
                  :type 'user-error)))

;;; org-extras-test.el ends here
