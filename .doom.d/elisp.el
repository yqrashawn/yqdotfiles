;;; lang/elisp.el -*- lexical-binding: t; -*-

(after! elisp-mode
  (setopt enable-local-variables t)
  (require 'pprint-to-buffer))

(after! dash
  (setopt dash-enable-fontlock t))

(use-package! eval-sexp-fu :hook (emacs-lisp-mode . eval-sexp-fu-flash-mode))
(defvar +elisp-font-lock-max-size 200000
  "Skip the costly elisp font-lock extras in buffers bigger than this.")
(defun +elisp-maybe-enable-extra-font-lock-h ()
  (when (< (buffer-size) +elisp-font-lock-max-size)
    (lisp-extra-font-lock-mode 1)
    (highlight-function-calls-mode 1)))
(use-package! lisp-extra-font-lock :commands lisp-extra-font-lock-mode)
(use-package! highlight-function-calls :commands highlight-function-calls-mode)
(add-hook 'emacs-lisp-mode-hook #'+elisp-maybe-enable-extra-font-lock-h)
(use-package! easy-escape :hook (emacs-lisp-mode . easy-escape-minor-mode)) ; elisp regexp

(use-package! elisp-dev-mcp
  :defer t)

(use-package! package-lint
  :defer t
  :init
  (setopt package-lint-batch-fail-on-warnings nil))
