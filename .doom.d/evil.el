;;; evil.el -*- lexical-binding: t; -*-

;; C-h
;; (keyboard-translate ?\C-h ?\C-?)
;; (global-set-key [(control ?h)] 'delete-backward-char)

(after! evil
  ;; plain setq to bypass defcustom type check (key-sequence rejects nil)
  (setq evil-escape-key-sequence nil)
  (setopt evil-split-window-below t
          evil-vsplit-window-right t
          evil-move-cursor-back nil
          evil-kill-on-visual-paste nil
          evil-esc-delay 0
          evil-shift-width 2
          evil-ex-substitute-global t
          evil-want-fine-undo t
          evil-search-module 'isearch
          evil-want-C-i-jump t
          evil-want-C-d-scroll t
          evil-want-C-u-scroll t
          evil-want-C-w-delete t
          ;; evil-collection
          )

  ;; (setq evil-insert-state-cursor '(bar "green"))
  ;; (setq local-function-key-map (delq '(kp-tab . [9]) local-function-key-map))
  ;; (define-key input-decode-map [?\C-i] [C-i])
  (mapc #'evil-declare-change-repeat
        '(company-complete-common
          company-complete-selection
          company-complete-number
          hippie-expand))
  (evil-ex-define-cmd "ie[dit]" #'evil-multiedit-ex-match))

(after! evil-textobj-anyblock
        ;; setq, not setopt: upstream's `:value-type rexegp' is a typo (unknown widget
        ;; type), so setopt's type check signals `void-function'.
        (setq evil-textobj-anyblock-blocks
                '(("(" . ")")
                  ("{" . "}")
                  ("\\[" . "\\]")
                  ("<" . ">")
                  ("'" . "'")
                  ("\"" . "\"")
                  ("`" . "`")
                  ("“" . "”"))))

(after! evil-snipe
  (evil-define-minor-mode-key '(normal motion) 'evil-snipe-local-mode
    "s" nil
    "S" nil)
  (setopt evil-snipe-scope 'whole-buffer
          evil-snipe-repeat-scope 'buffer))

(after! expand-region
        (setopt expand-region-contract-fast-key "V"
                expand-region-reset-fast-key "r"))

(use-package! expreg
  :defer t)

(use-package! evil-iedit-state
  :commands (evil-iedit-state/iedit-mode-from-expand-region evil-iedit-state/iedit-mode)
  :config
  (after! evil-multiedit (setopt evil-multiedit-store-in-search-history t))
  (define-key evil-iedit-state-map "V" nil)
  (define-key evil-iedit-state-map "m" 'iedit-show/hide-unmatched-lines))

(use-package mwim
  :commands (mwim-beginning-of-code-or-line mwim-end-of-code-or-line))

;; TODO: to upstream
(use-package! evil-anzu
  :after-call
  evil-search-next
  evil-search-previous
  evil-search-word
  evil-search-word-forward
  evil-search-word-backward
  evil-search-forward
  evil-search-backward)

(after! evil-terminal-cursor-changer
  ;; Upstream sets shape and color itself on pre/post-command-hook.
        (setopt etcc-use-color t
                etcc-term-type-override 'xterm))

(after! evil-org
  (remove-hook 'org-tab-first-hook #'+org-cycle-only-current-subtree-h))

(use-package evil-owl
  :hook (doom-first-buffer . evil-owl-mode)
  :disabled
  :after evil
  :init
  (setq evil-owl-display-method 'posframe
        evil-owl-extra-posframe-args '(:width 50 :height 20)
        evil-owl-max-string-length 50))

(use-package! evil-matchit
  :hook (prog-mode . evil-matchit-mode)
  :after evil
  :config
  (add-hook! '(ibuffer-mode-hook dired-mode-hook magit-status-mode-hook magit-log-mode-hook cider-inspector-mode)
             #'turn-off-evil-matchit-mode))
