;;; .nixpkgs/.doom.d/gptel-tools.el -*- lexical-binding: t; -*-

(require 'smartparens nil t)

(load! "gptel-tools/utils.el")
;; (load! "gptel-tools/todo.el")
(load! "gptel-tools/buffer.el")
(load! "gptel-tools/read.el")
;; (load! "gptel-tools/edit-file.el")
;; (load! "gptel-tools/create-file.el")
(load! "gptel-tools/lint.el")
;; (load! "gptel-tools/ripgrep.el")
(load! "gptel-tools/elisp.el")
(load! "gptel-tools/clj.el")
(load! "gptel-tools/cljs.el")
(load! "gptel-tools/pext.el")
;; (load! "gptel-tools/shell.el")
(load! "gptel-tools/workspace.el")
(load! "gptel-tools/ask-user-question.el")

(comment
  (+gptel-reinit))

;; +gptel-reinit lives in mcp.el.

;;; End
