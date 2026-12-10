# AGENTS.md

Guidance for coding agents working in `~/.emacs.d`.

## Layout

- `early-init.el`: pre-GUI startup tweaks; enables `package-quickstart`.
- `init.el`: the whole config, mostly deferred `use-package` blocks.
- `elisp/`: vendored packages.
- `test/`: ERT tests for `elisp/` helpers, one `<name>-test.el` per file.
- `init.elc`: compiled `init.el`, rebuilt on save in Emacs, ignored when older than `init.el`.
- Everything else (`custom.el`, `calc.el`, `elpa/`, caches) is written by Emacs.

## Git

The repo is the dotfiles repo at `~`.  Its `.gitignore` ignores everything, so add files with `git add -f`.  Commit messages look like `init.el += org-move-subtree-to-bottom/top`.

## Contracts

### Fast startup

Fast startup is critical.  Run the startup performance check under Test before and after each change, and report both results.

- Init time, best of three runs, must not grow.
- Never load `package.el` at startup: `package=` must be nil.
- Never use `:demand t` without asking.
- For org changes, org open time, best of three runs, must not grow.

### No keybinding clashes

A new or changed binding must not clash with any other.  Outside Emacs, keys are named by Command and Option.  Inside Emacs, Command is Meta and Option is Super.  Check:

- Emacs: global map, active modes, and `init.el`
- Hammerspoon: `~/.hammerspoon`
- AltTab preferences
- macOS keyboard shortcuts

### use-package blocks

A comment block sits directly above every `use-package` block:

```elisp
;; Foo - one-line description
;; https://example.com/foo
;;
;; Custom keys:
;;   C-c f  foo-run
;;   M-n    unbound (was foo-next)
;; Requires:
;;   $ brew install foo
(use-package foo
  :hook (python-mode . foo-mode)
  :bind (("C-c f" . foo-run)
         :map foo-mode-map
         ("M-n" . nil))
  :custom
  (foo-style 'compact))
```

- `Custom keys:` is required if the block binds, rebinds, or unbinds any key, anywhere (`:bind`, `define-key`, hooks).  List every one; the comment alone must reveal every custom key.
- `Requires:` is required if the package needs an external tool.
- Prefer `:hook`, `:bind`, `:mode`, `:commands`, and `:custom` over `add-hook`, `define-key`, and `setq`.
- Code that needs the package goes in `:config`.  `:init` runs at startup, so keep it cheap.
- `use-package-always-defer` is on, so a package loads only through a trigger such as `:hook`, `:bind`, `:mode`, or `:commands`.  A block with no trigger never loads.

### Off limits

- Do not install or upgrade packages without asking.

## Test

Load check.  Must load with no errors.  `--batch` skips `early-init.el`, hence `package-initialize`:

```console
$ emacs --batch --eval '(package-initialize)' --load ~/.emacs.d/init.el
```

Unit tests.  Must pass.  Runs every file in `test/`:

```console
$ for f in ~/.emacs.d/test/*-test.el; do emacs --batch -L ~/.emacs.d/elisp -l "$f" -f ert-run-tests-batch-and-exit || break; done
Ran N tests, N results as expected, 0 unexpected
```

Startup performance check.  Compiles `init.el`, printing any warnings, then measures init time and whether `package.el` loaded.  Briefly opens an Emacs window.  Run it three times and report the best:

```console
$ emacs --batch --eval '(package-initialize)' -f batch-byte-compile ~/.emacs.d/init.el &&
  emacs --eval '(progn (princ (format "%s package=%s\n" (emacs-init-time) (featurep (quote package))) (function external-debugging-output)) (kill-emacs))'
N seconds package=nil
```

Org open check.  For org changes, since the startup check never loads org.  Times opening a copy of an org file, force-quitting after 3 seconds.  Run it three times and report the best:

```console
$ command cp -f ~/Dropbox/org/home.org /tmp/org-open-check.org &&
  emacs --eval '(progn (run-at-time 3 nil (function kill-emacs)) (let ((t0 (current-time))) (find-file "/tmp/org-open-check.org") (princ (format "open=%.3fs\n" (float-time (time-since t0))) (function external-debugging-output))) (kill-emacs))'
open=N.NNNs
```
