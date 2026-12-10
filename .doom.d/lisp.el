;;; lisp.el -*- lexical-binding: t; -*-

;;; lispy
(el-patch-feature lispy)
(after! lispy
  (setopt lispy-close-quotes-at-end-p nil
    lispy-eval-display-style 'overlay)

  (defadvice! +lispy-tab (orig-fn)
    "use `clojure-align' for lispy-tab in clojure modes"
    :around #'lispy-tab
    (if (memq major-mode '(clojure-mode clojurescript-mode clojurec-mode))
      (progn (and (functionp #'clojure-align) (call-interactively #'clojure-align))
        (when (region-active-p)
          (call-interactively orig-fn)))
      (call-interactively orig-fn)))

  (defvar +lispy--last-cursor-state :unset
    "Last (frame-global) cursor colour state applied by `+lispy-update-cursor-style'.")

  (defun +lispy-update-cursor-style ()
    "error color when cursor in lispy special mode"
    (if (not (and lispy-mode (evil-insert-state-p)))
      ;; evil resets the cursor on state change; forget what we applied
      (setq +lispy--last-cursor-state :unset)
      (let ((state (cons (current-buffer)
                     (if (or (lispy-right-p) (lispy-left-p) (region-active-p))
                       'error 'default))))
        ;; also reapply when the buffer changed (evil may have reset the colour)
        (unless (equal state +lispy--last-cursor-state)
          (setq +lispy--last-cursor-state state)
          (setq-local cursor-type '(bar . 3))
          (evil-set-cursor-color (face-foreground (cdr state)))))))

  (add-hook! 'lispy-mode-hook
    (defun +lispy-setup-cursor-style-h ()
      (if lispy-mode
        (add-hook 'post-command-hook #'+lispy-update-cursor-style nil t)
        (remove-hook 'post-command-hook #'+lispy-update-cursor-style t))))

  (after! hydra
    (defhydra lh-knight ()
      "knight"
      ("j" lispy-knight-down)
      ("k" lispy-knight-up)
      ("r" evil-open-folds :exit t)
      ("h" save-buffer :exit t)
      ("l" (lambda (arg)
             (interactive "p")
             (backward-char)
             (hs-hide-level arg)
             (forward-char)) :exit t)
      ("z" nil)))

  (el-patch-defun lispy-outline-level ()
    "Compute the outline level of the heading at point. Support ; for lispy outline"
    (save-excursion
      (save-match-data
        (end-of-line)
        (if (re-search-backward lispy-outline nil t)
          (max (el-patch-swap (cl-count ?* (match-string 0))
                 (- (cl-count ?\; (match-string 0)) 2)) 1)
          0))))
  (el-patch-defun lispy-backtick ()
    "Insert `. use markdown style backtick in clojure modes"
    (interactive)
    (if (region-active-p)
      (el-patch-swap (lispy--surround-region "`" "`")
        (if (memq major-mode '(clojure-mode clojurescript-mode))
          (lispy--surround-region "`" "`")
          (lispy--surround-region "`" "'")))
      (el-patch-swap (lispy--space-unless "\\s-\\|\\s(\\|[:?`']\\|\\\\")
        (if (memq major-mode '(clojure-mode clojurescript-mode))
          (lispy--space-unless "\\s-\\|\\s(\\|[:?`]\\|\\\\")
          (lispy--space-unless "\\s-\\|\\s(\\|[:?`']\\|\\\\")))
      (insert "`")))
  (el-patch-defun lispy--oneline (expr &optional ignore-comments)
    "Remove newlines from EXPR.
When IGNORE-COMMENTS is not nil, don't remove comments.
Instead keep them, with a newline after each comment."
    (lispy-mapcan-tree
      (lambda (x y)
        (cond ((el-patch-swap (equal x '(ly-raw newline))
                 (or (equal x '(ly-raw newline))
                   (equal x '(ly-raw clojure-symbol ","))))
                y)
          ((lispy--raw-comment-p x)
            (if (null ignore-comments)
              (progn
                (push x lispy--oneline-comments)
                y)
              (if (equal (car y) '(ly-raw newline))
                (cons x y)
                `(,x (ly-raw newline) ,@y))))
          ((and (lispy--raw-string-p x)
             (null ignore-comments))
            (cons `(ly-raw string ,(replace-regexp-in-string "\n" "\\\\n" (cl-caddr x)))
              y))
          (t
            (cons x y))))
      expr))

  ;; `lispy-alt-multiline' crashed on a Clojure map with vector keys, like
  ;; {[:plugins "x"] false}: `cadar' assumed the next element is a list.
  (el-patch-defmacro lispy--slurp-whitespace (from to)
    "Move any leading whitespace in FROM into TO."
    `(while (el-patch-swap (member (cadar ,from) lispy-whitespace-types)
              (and (consp (car ,from))
                (member (cadar ,from) lispy-whitespace-types)))
       (setq ,to (cons (car ,from) ,to))
       (setq ,from (cdr ,from))))
  ;; Unchanged copy: re-evaluate it so it expands the patched macro above.
  (el-patch-defun lispy-interleave (x lst &optional step slurp-whitespace)
    "Insert X in between each element of LST.
Don't insert X when it's already there.
When STEP is non-nil, insert in between each STEP elements instead.
When SLURP-WHITESPACE is non-nil, add any whitespace following split into previous line."
    (setq step (or step 1))
    (let ((res (nreverse (lispy-multipop lst step)))
          item)
      (if slurp-whitespace
          (lispy--slurp-whitespace lst res))
      (while lst
        (unless (equal (car res) x)
          (push x res))
        (unless (equal (car res)
                       (car (setq item (lispy-multipop lst step))))
          (when slurp-whitespace
            (setq item (nreverse item))
            (lispy--slurp-whitespace lst item)
            (setq item (nreverse item)))
          (setq res (nconc (nreverse item) res))))
      (nreverse res)))

  (add-hook! 'lispy-mode-hook
    (defun +lispy-alter-clojure-complete-at-point-functions ()
      (remove-hook! 'completion-at-point-functions :local 'lispy-clojure-complete-at-point))))

(after! semantic
  (setopt semanticdb-find-default-throttle '(local project omniscience recursive)))

;;; lispyville
(use-package! lispyville
  :defer t
  :init
  (setopt lispyville-motions-put-into-special t)
  (setq lispyville-key-theme '(c-w
                                operators
                                prettify
                                ;; text-objects
                                (atom-movement t) ;; bind to WORD
                                additional-movement
                                commentary
                                slurp/barf-lispy
                                ;; wrap                               ;; M-( M-{ M-[
                                ;; (additional-wrap normal visual insert)
                                (additional normal visual insert) ;; M-j M-k M-J M-k M-s M-S M-r M-t M-v
                                additional-insert
                                escape
                                mark-special
                                mark-toggle))
  :config
  (lispyville-set-key-theme)
  (lispy-define-key lispy-mode-map "v" #'lispyville-toggle-mark-type)
  (lispy-define-key lispy-mode-map "m" #'lispy-view)
  (lispy-define-key lispy-mode-map "p" #'lispy-paste)
  (lispy-define-key lispy-mode-map "P" #'lispy-eval-other-window))

;;; parinfer
(use-package! parinfer-rust-mode
  :defer t
  ;; :hook (emacs-lisp-mode clojure-mode clojurescript-mode)
  :init
  (setopt parinfer-rust-preferred-mode "paren"
    parinfer-rust-check-before-enable nil))

;;; symex
(use-package! symex
  :commands (symex-mode-interface symex-evaluate)
  :init
  (setopt symex-modal-backend 'evil)
  (global-set-key (kbd "s-;") #'symex-mode-interface)
  ;; defined here so ESC in a lispy buffer still loads symex on first use
  (defadvice! +evil-force-normal-state (orig)
    :around #'evil-force-normal-state
    (cond
      ((and (not (and (fboundp 'evil-symex-state-p) (evil-symex-state-p)))
         (bound-and-true-p lispy-mode))
        (symex-mode-interface))
      (t (funcall orig))))
  :config
  (setopt symex-lisp-modes +lispy-modes)
  (setopt symex--user-evil-keyspec
    '(("j" . symex-go-forward)
       ("k" . symex-go-backward)
       ("l" . symex-go-up)
       ("h" . symex-go-down)
       ("C-j" . symex-climb-branch)
       ("C-k" . symex-descend-branch)
       ("C-a" . symex-goto-first)
       ("C-e" . symex-goto-last)
       ("M-j" . symex-goto-highest)
       ("M-k" . symex-goto-lowest)
       (">" . symex-capture-forward)
       ("<" . symex-capture-backward)
       ("[" . symex-soar-backward)
       ("]" . symex-soar-forward)
       ("{" . symex-create-square)
       ("}" . symex-wrap-square)
       ("M-[" . symex-leap-backward)
       ("M-]" . symex-leap-forward)))
  (require 'hi-lock)
  ;; error color for symex cursor color
  (defadvice! +evil-update-cursor-color-h-symex ()
    :after #'+evil-update-cursor-color-h
    (put 'cursor 'evil-symex-color (face-background 'highlight)))
  (put 'cursor 'evil-symex-color (face-background 'highlight))
  (defun +evil-symex-cursor-fn ()
    (evil-set-cursor-color (get 'cursor 'evil-symex-color)))
  (setopt evil-symex-state-cursor '+evil-symex-cursor-fn)

  ;; toggle lispy-mode
  (defun +symex-mode-interface ()
    (lispy-mode -1)
    (lispyville-mode -1))
  (defun +symex-state-exit ()
    (lispy-mode 1))

  (add-hook! 'evil-symex-state-entry-hook '+symex-mode-interface)
  (add-hook! 'evil-symex-state-exit-hook '+symex-state-exit)

  (remove-hook! 'evil-symex-state-exit-hook #'symex-disable-editing-minor-mode)

  (symex-initialize)

  ;; disable default symex-mode-map
  (undefine-key! symex-mode-map "(" ")" "[" "]" "<backspace>" "<DEL>" "\"")
  (general-evil-define-key '(symex) '(symex-editing-mode-map) "s" 'yq-s-map)

  (defadvice! +symex-evaluate (orig-fn count)
    "evaluate at right paren"
    :around #'symex-evaluate
    (interactive "p")
    (if (eq (char-after) 41)
      (save-excursion
        (evil-jump-item)
        (call-interactively orig-fn count))
      (call-interactively orig-fn count))))

;;; eval-sexp-fu
(after! eval-sexp-fu
  (after! lispy
    (define-eval-sexp-fu-flash-command lispy--eval
      (eval-sexp-fu-flash (when (ignore-errors (elisp--preceding-sexp))
                            (with-esf-end-of-sexp
                              (save-excursion
                                (when (lispy-right-p)
                                  (backward-sexp))
                                (bounds-of-thing-at-point 'sexp)))))))
  (after! eros
    (define-eval-sexp-fu-flash-command eros-eval-defun
      (eval-sexp-fu-flash (when (ignore-errors (elisp--preceding-sexp))
                            (save-excursion
                              (end-of-defun)
                              (beginning-of-defun)
                              (bounds-of-thing-at-point 'sexp))))))
  (after! pprint-to-buffer
    (define-eval-sexp-fu-flash-command pprint-to-buffer-last-sexp
      (eval-sexp-fu-flash (when (ignore-errors (elisp--preceding-sexp))
                            (with-esf-end-of-sexp
                              (save-excursion
                                (backward-sexp)
                                (bounds-of-thing-at-point 'sexp))))))))

;;; tweak
(after! hideshow
  (defadvice! +hs-hide-level (orig-fn arg)
    "hs-hide-level when cursor at left paren in lispy-modes"
    :around #'hs-hide-level
    (interactive "p")
    (if (and (+lispy-modes-p) (eq (char-after) 40))
      (save-excursion
        (backward-char)
        (call-interactively orig-fn arg))
      (call-interactively orig-fn arg))))

(defun +gen-mcp-json-conf2 ()
  "Generate MCP JSON config from `mcp-hub-servers'.

Writes the config to ~/Downloads/mcp.json and replaces \"mcpServers\" in ~/.claude.json."
  (interactive)
  (require 'json)
  (let* ((output-file (expand-file-name "~/Downloads/mcp.json"))
          (claude-json-file (expand-file-name "~/.claude.json"))
          (servers-json
            (mapcar
              (lambda (entry)
                (let* ((name (car entry))
                        (cfg (cdr entry))
                        (command (plist-get cfg :command))
                        (args (plist-get cfg :args))
                        (url (plist-get cfg :url))
                        (type (plist-get cfg :type))
                        (env (plist-get cfg :env))
                        (env-alist
                          (cond
                            ((and (listp env) (keywordp (car env)))
                              (cl-loop for (k v) on env by #'cddr
                                when v
                                collect (cons (substring (symbol-name k) 1) v)))
                            ((and (listp env) (consp (car env)))
                              (mapcar (lambda (pair)
                                        (cons (if (keywordp (car pair))
                                                (substring (symbol-name (car pair)) 1)
                                                (format "%s" (car pair)))
                                          (cdr pair)))
                                env))
                            (t nil)))
                        (server-alist nil))
                  (when command
                    (push (cons "command" command) server-alist))
                  (when args
                    (push (cons "args"
                            (cond
                              ((vectorp args) args)
                              ((listp args) (vconcat args))
                              (t args)))
                      server-alist))
                  (when url (push (cons "url" url) server-alist)
                    (push (cons "type" "http") server-alist))
                  (when type (push (cons "type" type) server-alist))
                  (when env-alist (push (cons "env" env-alist) server-alist))
                  (cons name (nreverse server-alist))))
              mcp-hub-servers))
          (json-object-type 'alist)
          (json-array-type 'vector)
          (json-key-type 'string)
          (json-encoding-pretty-print t))
    (make-directory (file-name-directory output-file) t)
    (with-temp-file output-file
      (insert (json-encode `(("mcpServers" . ,servers-json)))))
    ;; Lossless, atomic rewrite of ~/.claude.json: see +mcp--update-claude-json
    ;; in mcp.el. servers-json has string keys, which json-serialize rejects in
    ;; an alist, hence the trip through json-encode.
    (when (+mcp--update-claude-json
            claude-json-file
            (and servers-json
              (json-parse-string (json-encode servers-json) :object-type 'plist)))
      (message "Wrote MCP config to %s and updated %s"
        output-file claude-json-file))))
