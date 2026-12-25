;;; better-defaults.el -*- lexical-binding: t; -*-

(dolist (v (list 'dired-mode
                 'occur-mode
                 'grep-mode))
  (cl-pushnew v global-hl-line-modes :test #'equal))
(cl-callf2 delq 'prog-mode global-hl-line-modes)
(setopt kmacro-ring-max 8
        gc-cons-percentage 0.2
        use-short-answers t
        max-lisp-eval-depth 10000
        save-interprogram-paste-before-kill nil
        save-silently t
        echo-keystrokes 1e-6
        split-window-keep-point t
        require-final-newline nil
        mode-require-final-newline nil
        confirm-kill-processes nil
        browse-url-generic-program "open"
        ;; browse-url-browser-function #'eww-browse-url
        ;; browse-url-secondary-browser-function #'browse-url-default-browser
        browse-url-secondary-browser-function #'eww-browse-url
        make-backup-files nil
        mac-command-modifier 'super
        mac-right-command-modifier 'super
        mac-option-modifier 'meta
        mac-right-option-modifier 'meta

        ;; scroll
        hscroll-margin 5
        hscroll-step 0
        ;; Emacs spends too much effort recentering the screen if you scroll the
        ;; cursor more than N lines past window edges (where N is the settings of
        ;; `scroll-conservatively'). This is especially slow in larger files
        ;; during large-scale scrolling commands. If kept over 100, the window is
        ;; never automatically recentered.
        scroll-conservatively 0
        scroll-margin 0
        scroll-preserve-screen-position nil
        ;; Reduce cursor lag by a tiny bit by not auto-adjusting `window-vscroll'
        ;; for tall lines.
        auto-window-vscroll nil
        ;; mouse
        mouse-wheel-scroll-amount '(2 ((shift) . hscroll))
        mouse-wheel-scroll-amount-horizontal 2
        confirm-kill-emacs nil
        url-proxy-services nil
        blink-matching-paren t
        ;; blink-matching-paren 'jump
        blink-matching--overlay (let ((ol (make-overlay (point) (point) nil t)))
                                  (overlay-put ol 'face 'custom-invalid)
                                  (delete-overlay ol)
                                  ol)
        ispell-dictionary "en_US"
        ispell-personal-dictionary (if (file-exists-p "~/Dropbox/sync/personal_dict")
                                       "~/Dropbox/sync/personal_dict")
        dired-quick-sort-suppress-setup-warning t
        insert-directory-program "/run/current-system/sw/bin/ls"
        comint-buffer-maximum-size 100000
        package-native-compile t)

(after! recentf
        (setopt recentf-keep '(recentf-keep-default-predicate tramp-tramp-file-p)
                recentf-max-saved-items 2000))

(cl-pushnew '("\\.gitconfig.*\\'" . gitconfig-mode) auto-mode-alist :test #'equal)
(cl-pushnew '("\\.gitignore.*\\'" . gitignore-mode) auto-mode-alist :test #'equal)
(cl-pushnew '("\\.git/info/exclude\\'" . gitignore-mode) auto-mode-alist :test #'equal)

(add-hook! 'delete-terminal-functions (recentf-save-list))

(use-package! git-link
  :commands (git-link git-link-commit git-link-homepage)
  :init
  (setopt git-link-use-commit t))

(use-package! rg
  :commands (rg rg-literal rg-dwim rg-project)
  :config
  (cl-pushnew '("js" . "*.js *.jsx *.ts *.tsx *.mjs *.cjs") rg-custom-type-aliases :test #'equal)
  (defadvice! +rg (&rest _)
    :after #'rg (switch-to-buffer-other-window "*rg*")))

(setopt rotate-text-words
        '(("with" "height")
          ("left" "right" "top" "bottom")
          ("next" "previous")
          ("enabled" "disabled")
          ("enable" "disable")
          ("max" "min")
          ("bind" "unbind")
          ("local" "global")
          ("increment" "decrement")
          ("yes" "no")
          ("true" "false")
          ("add" "delete" "create" "remove" "get")
          ("safe" "unsafe" "danger")))

(use-package! string-inflection
  :commands (string-inflection-all-cycle))

;; TODO: check autoinsert and doom templates
;; maybe use yasnippet with it

(use-package side-notes
  :defer t
  :init
  (setopt side-notes-file "notes.side.org"
          side-notes-display-alist '((side . right)
                                     (window-width . 1000))))

(use-package explain-pause-mode :defer t)

(after! with-editor (shell-command-with-editor-mode))

(use-package! help-fns+ :defer t :commands (describe-keymap))

(use-package! outline
  :hook (prog-mode . outline-minor-mode)
  :hook (text-mode . outline-minor-mode)
  :hook (conf-mode . outline-minor-mode)
  :init
  ;; (setq! outline-default-state 'outline-show-only-headings)
  ;; (setq! outline-default-state 3)
  (defun +outline-chomp (str)
    "Chomp leading and trailing whitespace from STR."
    (save-excursion
      (save-match-data
        (while (string-match
                "\\`\n+\\|^\\s-+\\|\\s-+$\\|\n+\\'"
                str)
          (setq str (replace-match "" t t str)))
        str)))
  :config
  (defun +outline-minor-mode-disable-evil-tab ()
    (define-key! evil-motion-state-map "TAB" nil))
  (defun +outline-minor-mode-setup-regexp ()
    (unless (or (eq major-mode 'org-mode) (derived-mode-p 'org-mode))
      (if (or (and (boundp 'lispy-mode) lispy-mode)
              (and (boundp 'lispyville-mode) lispyville-mode))
          (setq-local outline-regexp +emacs-lisp-outline-regexp)
        (progn
          (setq-local
           +outline-regexp-start (+outline-chomp (or comment-start "#"))
           +outline-regexp-body
           (concat "\\(\\(" +outline-regexp-start "\\)" "+\\|" "\s?\\(#\\|;\\|\*\\)+" "\\)"))
          (make-local-variable 'outline-regexp)
          (setq outline-regexp
                (concat
                 "[ \t]*" +outline-regexp-start +outline-regexp-body
                 (+outline-chomp comment-end)
                 " [^ \t\n]"))))))
  (add-hook! outline-minor-mode
             '+outline-minor-mode-setup-regexp
             '+outline-minor-mode-disable-evil-tab))

(defadvice! +doom/switch-to-scratch-buffer (orig-fn &optional arg project-p)
  :around #'doom/switch-to-scratch-buffer
  (apply orig-fn (not arg) project-p))


;;; +word-wrap
(setopt +word-wrap-fill-style 'soft
        ;; for line number
        ;; https://codeberg.org/joostkremers/visual-fill-column/issues/4#issuecomment-416571
        visual-fill-column-width 90
        fill-column 80)
(dolist (v (list 'minibuffer-mode
                 'notmuch-search-mode))
  (cl-pushnew v +word-wrap-disabled-modes :test #'equal))

;; only text-like buffers (org/markdown/gptel derive from text-mode); the
;; global mode also wrapped every large code buffer.
(add-hook 'text-mode-hook #'+word-wrap-mode 'append)

;; (defadvice! ++word-wrap--enable-global-mode (orig-fn)
;;   :around #'+word-wrap--enable-global-mode
;;   (unless (derived-mode-p 'prog-mode)
;;     (funcall orig-fn)))

(set-popup-rules!
  '(("^\\*[Hh]elp" :slot 2 :side right :vslot -8 :size 0.35 :select t :quit current)
    ("^\\*info\\*$" :slot 2 :vslot 2 :side right :size 0.45 :select t :quit nil)
    ;; ("^\\*eww\\*$" :slot 2 :vslot 2 :side right :size 0.45 :select t :quit nil)
    ("^\\*Messages\\*$" :vslot -2 :size 0.5 :autosave t :quit t :ttl nil)
    ("^\\*Completions" :ignore t)
    ("^\\*Local variables\\*$" :vslot -1 :slot 1 :size +popup-shrink-to-fit)
    ("^\\*\\(?:[Cc]ompil\\(?:ation\\|e-Log\\)\\|Messages\\)" :vslot -2 :size 0.3 :autosave t :quit t :ttl nil)
    ("^\\*\\(?:doom \\|Pp E\\)"    ; transient buffers (no interaction required)
     :vslot -3 :size +popup-shrink-to-fit :autosave t :select ignore :quit t :ttl 0)
    ("^\\*doom:"                        ; editing buffers (interaction required)
     :vslot -4 :size 0.35 :autosave t :select t :modeline t :quit nil :ttl t)
    ("^\\*doom:\\(?:v?term\\|e?shell\\)-popup" ; editing buffers (interaction required)
     :vslot -5 :size 0.35 :select t :modeline nil :quit nil :ttl nil)
    ("^\\*\\(?:Wo\\)?Man " :vslot -6 :size 0.45 :select t :quit t :ttl 0)
    ("^\\*Calc" :vslot -7 :side bottom :size 0.4 :select t :quit nil :ttl 0)
    ("^\\*Customize" :slot 2 :side right :size 0.5 :select t :quit nil)
    ("^ \\*undo-tree\\*" :slot 2 :side left :size 20 :select t :quit t)
    ("^\\*Apropos" :slot 2 :vslot -8 :size 0.35 :select t)
    ("^\\*declutter\*" :ignore t)
    ("^\\*Error\\*" :select nil :quit t :side bottom :size 0.3)
    ("^\\*wclock\\*" :select t :quit t :side bottom :size 0.3)))

(use-package! ix
  :commands (ix)
  :config
  (setopt ix-user "yq"
          ix-token (-> (auth-source-search :host "ix.io"
                                           :user "yq")
                       car
                       (plist-get :secret))))

;; (use-package! fancy-dabbre
;;   :hook (doom-first-input . global-fancy-dabbrev-mode)
;;   :init
;;   (setq! fancy-dabbrev-preview-delay 0
;;          fancy-dabbrev-preview-context 'everywhere
;;          fancy-dabbrev-expansion-on-preview-only t))

(symbol-name major-mode)

(use-package! thing-edit :defer t)

(defun +kill-buffer-interrupt-comint-h ()
  "Interrupt a comint subjob of the buffer being killed.
Runs from `kill-buffer-hook', i.e. after the \"kill process?\" query passed."
  (when (or (memq major-mode '(jest-mode comint-mode))
            (derived-mode-p 'comint-mode))
    (ignore-errors (comint-interrupt-subjob))))
(add-hook 'kill-buffer-hook #'+kill-buffer-interrupt-comint-h)

;; these fns are used for impl things that triggerd or passed under double C-g/ESC
(defun +doom/escape-just-called-cancel ()
  (setq +doom/escape-just-called nil))

(+doom/escape-just-called-cancel)

(defadvice! +doom/escape (orig-fn &optional interactive)
  :around #'doom/escape
  (unless +doom/escape-just-called
    (setq +doom/escape-just-called t)
    (run-at-time 0.4 nil #'+doom/escape-just-called-cancel))
  (funcall orig-fn interactive))

;; double C-g
(defun +doom/just-escaped-p (&rest _)
  (when +doom/escape-just-called
    (+doom/escape-just-called-cancel)
    t))


(defun sticky-window-keep-window-visible ()
  "Insure the buffer associated with the current window stays visible.
This is handy for ERC buffers where you would like to see the
conversation while you work in other windows within the frame.
This is intended to be used with `sticky-window-delete-window'.
A prefix arg reverses this operation."
  (interactive)
  (set-window-dedicated-p (selected-window) (not current-prefix-arg)))

(after! wgrep
  (advice-remove #'wgrep-abort-changes #'+popup-close-a)
  (advice-remove #'wgrep-finish-edit #'+popup-close-a))

;; (setq! xref-search-program 'rg)
(setopt xref-search-program 'ugrep)

(add-hook! 'after-save-hook 'executable-make-buffer-file-executable-if-script-p)
(setq frame-title-format '("%b"))

(use-package! proced-narrow :after proced)

(after! proced
  (add-to-list 'proced-format-alist
               '(rk pid tree pcpu pmem rss state (args comm)))
  (setq-default proced-format 'rk)
  (setq-default proced-tree-flag t)

  (defvar rk/proced-ps-cache (make-hash-table :test 'eql)
    "PID -> (pcpu . pmem) from ps snapshot. Darwin fills gap in process-attributes.")

  (defun rk/proced-refresh-ps-cache ()
    "Populate rk/proced-ps-cache from `ps -e -o pid,%cpu,%mem'."
    (clrhash rk/proced-ps-cache)
    (with-temp-buffer
      (when (zerop (call-process "ps" nil t nil "-e" "-o" "pid=,%cpu=,%mem="))
        (goto-char (point-min))
        (while (re-search-forward "^ *\\([0-9]+\\) +\\([0-9.]+\\) +\\([0-9.]+\\)" nil t)
          (puthash (string-to-number (match-string 1))
                   (cons (string-to-number (match-string 2))
                         (string-to-number (match-string 3)))
                   rk/proced-ps-cache)))))

  (define-advice proced-update (:before (&rest _) rk/refresh-ps-cache)
    (rk/proced-refresh-ps-cache))

  (define-advice process-attributes (:around (orig pid) rk/inject-pcpu-pmem)
    (let ((attrs (funcall orig pid))
          (cached (gethash pid rk/proced-ps-cache)))
      (if cached
          (append (list (cons 'pcpu (car cached))
                        (cons 'pmem (cdr cached)))
                  attrs)
        attrs)))

  (defvar rk/proced-hide-args-prefix-re nil
    "Args prefix regex to hide in proced.")
  (setq rk/proced-hide-args-prefix-re
        "\\`\\(/System/Library/\\|/Library/Apple/\\|/usr/libexec/\\)")

  (defun rk/proced-keep-p (attrs)
    "Keep process unless args starts with darwin system prefix,
or args is absent (restricted daemons with only comm)."
    (let ((args (cdr (assq 'args attrs))))
      (and (stringp args)
           (not (string-match-p rk/proced-hide-args-prefix-re args)))))

  (setq proced-filter-alist (assq-delete-all 'rk-user proced-filter-alist))
  (add-to-list 'proced-filter-alist
               '(rk-user (function . rk/proced-keep-p)))
  (setq-default proced-filter 'rk-user))

(defun rk/proced-show-cwd ()
  "Show cwd of process at point (in proced) in minibuffer."
  (interactive)
  (let ((pid (proced-pid-at-point)))
    (unless pid (user-error "No process at point"))
    (with-temp-buffer
      (let ((exit (call-process "lsof" nil t nil
                                "-a" "-p" (number-to-string pid)
                                "-d" "cwd" "-Fn")))
        (goto-char (point-min))
        (if (and (zerop exit)
                 (re-search-forward "^n\\(.+\\)$" nil t))
            (let ((cwd (abbreviate-file-name (match-string 1))))
              (kill-new cwd)
              (message "cwd: %s (copied)" cwd))
          (user-error "lsof: no cwd for PID %d (permission denied?)" pid))))))

(defadvice! +doom-init-all-the-icons-fonts-h (_)
  :around #'doom-init-all-the-icons-fonts-h
  (when (fboundp 'set-fontset-font)
    (dolist (font (list
                   "PragmataPro Mono Liga"
                   "Weather Icons"
                   "github-octicons"
                   "FontAwesome"
                   "all-the-icons"
                   "file-icons"
                   "Material Icons"))
      (set-fontset-font t 'unicode font nil 'append))))

(add-hook! 'doom-first-file-hook
  (if (boundp 'pixel-scroll-precision-mode)
      (pixel-scroll-precision-mode t)))

(use-package! keycast
  :commands keycast-mode
  :config
  (define-minor-mode keycast-mode
    "Show current command and its key binding in the mode line."
    :global t
    (if keycast-mode
        (progn
          (add-hook 'pre-command-hook 'keycast--update t)
          (add-to-list 'global-mode-string '("" mode-line-keycast " ")))
      (remove-hook 'pre-command-hook 'keycast--update)
      (setq global-mode-string (remove '("" mode-line-keycast " ") global-mode-string))))

  (setq keycast-substitute-alist '((evil-next-line nil nil)
                                   (evil-previous-line nil nil)
                                   (evil-forward-char nil nil)
                                   (evil-backward-char nil nil)
                                   (ivy-done nil nil)
                                   (self-insert-command nil nil)))

  (custom-set-faces!
    '(keycast-command :inherit doom-modeline-debug
      :height 0.9)
    '(keycast-key :inherit custom-modified
      :height 1.1
      :weight bold)))

(use-package! unmodified-buffer
  :hook (doom-first-file . unmodified-buffer-global-mode))

;; TODO remove this once it's remove from core-editor.el
;; https://github.com/hlissner/doom-emacs/issues/6127
(undefadvice! doom--fix-helpful--autoloaded-p (fn &rest args)
  :around #'helpful--autoloaded-p
  (letf! (defun help-fns--autoloaded-p (sym _)
           (funcall help-fns--autoloaded-p sym))
    (apply fn args)))

(after! dirvish
  (setopt dirvish-preview-dispatchers '()))

;; (after! dirvish
;;   (setq!
;;    ;; dirvish-keep-alive-on-quit nil
;;    ;; dirvish-header-line-format nil
;;    dirvish-attributes '(file-size git-msg))
;;   (dirvish-define-preview eza (file)
;;     "Use `eza' to generate directory preview."
;;     (when (file-directory-p file)       ; we only interest in directories here
;;       `(shell . ("eza" "--color=always" "-al" ,file)))) ; use the output of `eza' command as preview
;;   (pushnew! dirvish-preview-dispatchers 'eza)

;;   (defadvice! ++dired/quit-all ()
;;     :before #'+dired/quit-all
;;     (mapc #'kill-buffer (doom-buffers-in-mode 'dirvish-mode)))
;;   (require 'dirvish-vc))

(setopt image-use-external-converter t)

(use-package! vterm
  :defer t
  :init
  (setopt vterm-buffer-name-string "*vterm %s*"))

(use-package! textsize
  :defer t
  ;; :hook (doom-first-file . textsize-mode)
  :init
  (setopt textsize-default-points 18))

(after! dired
  (setopt dired-listing-switches "-l --all --human-readable --time-style=long-iso --no-group --sort=time -v --group-directories-first"))

(add-hook! dired-mode #'dired-async-mode)

(after! comint
  (defun +comint-send-invisible-with-sudo-pwd (&rest args)
    (let ((pwd (++password!))
          (proc (get-buffer-process (current-buffer))))
      (funcall comint-input-sender proc pwd)
      (advice-remove 'comint-send-invisible '+comint-send-invisible-with-sudo-pwd)))

  (defun comint-watch-for-password-prompt (string)
    "Prompt in the minibuffer for password and send without echoing.
Looks for a match to `comint-password-prompt-regexp' in order
to detect the need to (prompt and) send a password.  Ignores any
carriage returns (\\r) in STRING.

This function could be in the list `comint-output-filter-functions'."
    (when (let ((case-fold-search t))
            (string-match comint-password-prompt-regexp
                          (string-replace "\r" "" string)))
      (with-current-buffer (current-buffer)
        (let ((comint--prompt-recursion-depth
               (1+ comint--prompt-recursion-depth)))
          (if (> comint--prompt-recursion-depth 10)
              (message "Password prompt recursion too deep")
            (comint-send-invisible
             (string-trim string "[ \n\r\t\v\f\b\a]+" "\n+"))))))))

(after! ibuffer
  ;; Fix Doom bug: (vc-status 12 :left) missing max-width arg
  (setq ibuffer-formats
        (mapcar (lambda (fmt)
                  (if (listp fmt)
                      (mapcar (lambda (col)
                                (if (and (listp col) (eq (car col) 'vc-status))
                                    `(vc-status 12 -1 :left)
                                  col))
                              fmt)
                    fmt))
                ibuffer-formats)))

(after! hippie-exp
        (setopt hippie-expand-try-functions-list
                '(try-complete-file-name-partially
                  try-complete-file-name
                  try-expand-all-abbrevs
                  try-expand-dabbrev-visible
                  try-expand-dabbrev
                  try-expand-dabbrev-all-buffers
                  try-expand-dabbrev-from-kill
                  try-complete-lisp-symbol-partially
                  try-complete-lisp-symbol)))

(use-package! detached
  :hook (doom-first-input . detached-init)
  :init
  (defun +detached-state-transition-notifications-message (session)
    (when (executable-find "alerter")
      (let ((status (detached-session-status session))
            (host (detached-session-host-name session)))
        (call-process-shell-command
         (format! "alerter -message \"%s\" -timeout 30 -group dtach -sender org.gnu.Emacs -sound default -title \"%s\"&"
                  (detached-session-command session)
                  (pcase status
                    ('success (format "Detached finished [%s]" host))
                    ('failure (format "Detached failed [%s]" host))))


         nil nil))))

  (defadvice! +detached-rerun-session (session &optional _arg)
    :after #'detached-rerun-session
    (detached-kill-session session t))

  ;; setq, not setopt: upstream declares this defcustom `:type 'integer' but its
  ;; own default is a plist, so the type is wrong.
  (setq detached-command-format '(:width 50 :padding 4 :function detached-command-str))
  (setopt async-shell-command-display-buffer nil
          detached-show-session-context t
          detached-metadata-annotators-alist '((branch . detached--metadata-git-branch))
          detached-list-config
          `((:name "Command" :function detached-list--command-str :length 30)
            (:name "Status" :function detached-list--status-str :length 10)
            (:name "Host" :function detached--host-str :length 10 :face detached-host-face)
            (:name "Directory" :function detached--working-dir-str :length 30 :face detached-working-dir-face)
            (:name "Metadata" :function detached--metadata-str :length 30 :face detached-metadata-face)
            (:name "Duration" :function detached--duration-str :length 10 :face detached-duration-face)
            (:name "Created" :function detached--creation-str :length 20 :face detached-creation-face))
          detached-notification-function #'+detached-state-transition-notifications-message)
  (set-popup-rule! "^\\*detached-session-output\\*" :side 'right :size 0.4 :vslot 97 :quit t)
  (set-popup-rule! "^\\*detached-list\\*" :side 'right :size 0.6 :vslot 98 :quit t)
  (set-popup-rule! "^\\*Detached Shell Command\\*.*" :side 'right :size 0.35 :vslot 98 :quit t)
  ;; :config
  ;; (undefadvice! +detached-create-session (fn command)
  ;;   :around #'detached-create-session
  ;;   (let ((sessions (detached-get-sessions)))
  ;;     (if-let ((dup-session (seq-find
  ;;                            (lambda (session)
  ;;                              (and
  ;;                               (string= command (detached-session-command session))
  ;;                               (string= default-directory
  ;;                                        (expand-file-name (detached-session-working-directory session)))))
  ;;                            (detached-get-sessions))))
  ;;         (let ((buffer (get-buffer-create "*detached-list*")))
  ;;           (with-current-buffer buffer
  ;;             (detached-list-sessions)
  ;;             (bury-buffer)
  ;;             (when (detached-session-active-p dup-session)
  ;;               (detached-session-kill dup-session))
  ;;             (run-with-timer 2 nil #'detached-start-session dup-session)
  ;;             dup-session))
  ;;       (funcall fn command))))
  )

(use-package! gc-buffers :hook (doom-first-buffer . gc-buffers-mode))


;; https://github.com/doomemacs/doomemacs/issues/5182
(defun doom--get-default-font (&optional font)
  (cl-some #'doom--font-to-spec
           (delq
            nil (list font
                      (unless (equal font doom-font) doom-font)
                      (face-font 'default t)
                      (with-temp-buffer (face-font 'default))))))

(defun doom--font-to-spec (font)
  (cond ((fontp font)   (font-spec :name (font-xlfd-name doom-font)))
        ((stringp font) (font-spec :name font))
        ((vectorp font) (font-spec :name (x-compose-font-name font)))))

(defadvice! fixed-doom-normalize-font (font)
  :override #'doom-normalize-font
  (cl-check-type font (or (satisfies fontp) string vector))
  (let ((font (doom--font-to-spec font))
        (default-font (doom--get-default-font font)))
    (dolist (prop (list (cons :weight 'normal)
                        (cons :slant  'normal)
                        (cons :width  'normal)
                        (cons :size   (font-get default-font :size))))
      (cl-destructuring-bind (key . val) prop
        (when (or (font-get font key))
          (font-put font key (or (font-get default-font key) val)))))
    font))

(defadvice! fixed-doom-adjust-font-size (increment &optional fixed-size-p font-alist)
  :override #'doom-adjust-font-size
  (unless (display-multi-font-p)
    (user-error "Cannot resize fonts in terminal Emacs"))
  (condition-case-unless-debug e
      (let (changed)
        (dolist (sym '((doom-font . default)
                       (doom-serif-font . fixed-pitch-serif)
                       (doom-variable-pitch-font . variable-pitch))
                     (when changed
                       (doom-init-fonts-h 'reload)
                       t))
          (cl-destructuring-bind (var . face) sym
            (if (null increment)
                (when (get var 'initial-value)
                  (set var (get var 'initial-value))
                  (put var 'initial-value nil)
                  (setq changed t))
              (let* ((original-font (or (symbol-value var)
                                        (face-font face t)
                                        (with-temp-buffer (face-font face))))
                     (font (doom-normalize-font original-font))
                     (dfont (or (if-let* ((remap-font (alist-get var font-alist))
                                          (remap-xlfd (doom-normalize-font remap-font)))
                                    remap-xlfd
                                  (purecopy font))
                                (error "Could not decompose %s font" var))))
                (let* ((step      (if fixed-size-p 0 (* increment doom-font-increment)))
                       (orig-size (font-get font :size))
                       (new-size  (if fixed-size-p increment (+ orig-size step))))
                  (cond ((<= new-size 0)
                         (error "`%s' font is too small to be resized (%d)" var new-size))
                        ((= orig-size new-size)
                         (user-error "Could not resize `%s' for some reason" var))
                        ((setq changed t)
                         (unless (get var 'initial-value)
                           (put var 'initial-value original-font))
                         (font-put dfont :size new-size)
                         (set var dfont)))))))))
    (error
     (ignore-errors (doom-adjust-font-size nil))
     (signal (car e) (cdr e)))))

(unless (fboundp 'indent-buffer)
  (defalias 'indent-buffer #'pp-buffer))

;; (setq!
;;   langtool-http-server-host "api.languagetoolplus.com"
;;   langtool-http-server-port 443
;;   ;; langtool-language-tool-server-jar "/run/current-system/sw/bin/languagetool"
;;   langtool-java-bin (executable-find "java")
;;   ;; langtool-bin nil
;;   langtool-bin (executable-find "languagetool-commandline"))

(after! languagetool-server
  (defadvice! +languagetool-server-parse-request (orig-fn)
    :around #'languagetool-server-parse-request
    "Return a assoc-list with LanguageTool Server request arguments parsed.

Return the arguments as an assoc list of string which will be
used in the POST request made to the LanguageTool server."
    (let (arguments)

      ;; Appends the correction language information
      (push (list "language" languagetool-correction-language) arguments)

      ;; Appends the mother tongue information
      (when (stringp languagetool-mother-tongue)
        (push (list "motherTongue" languagetool-mother-tongue) arguments))

      ;; (unless (stringp +languagetool-token-v2)
      ;;   (setq +languagetool-token-v2
      ;;     (-> (auth-source-search :host "api.languagetoolplus.com"
      ;;           :user languagetool-username)
      ;;       car
      ;;       (plist-get :api_token))))

      ;; Add LanguageTool Preamium features
      (when (stringp +languagetool-token-v2)
        ;; (push (list "apiKey" languagetool-api-key) arguments)
        (push (list "tokenV2" +languagetool-token-v2) arguments))

      (when (stringp languagetool-username)
        (push (list "username" languagetool-username) arguments))

      ;; Appends LanguageTool suggestion level information
      (when (stringp languagetool-suggestion-level)
        (push (list "level" languagetool-suggestion-level) arguments))

      ;; Appends the disabled rules
      (let ((rules))
        ;; Global disabled rules
        (setq rules (string-join (append languagetool-disabled-rules languagetool-local-disabled-rules) ","))
        (unless (string= rules "")
          (push (list "disabledRules" rules) arguments)))

      ;; Add the buffer contents
      (push (list "text" (buffer-substring-no-properties (point-min) (point-max))) arguments))))

(use-package! languagetool
  :defer t
  ;; :hook ((org-mode markdown-mode rst-mode asciidoc-mode latex-mode LaTeX-mode) . languagetool-server-mode)
  :init
  (setopt
   languagetool-api-key "foo"
   languagetool-username user-mail-address
   languagetool-server-url "https://api.languagetoolplus.com"
   languagetool-server-port 443
   languagetool-mother-tongue "zh-CN"))

;; (require 'emacs-everywhere)
(after! emacs-everywhere
  ;; (setq! emacs-everywhere-paste-command
  ;;        (pcase emacs-everywhere--display-server
  ;;          ('quartz (list "osascript" "-e" "delay 0.3 \n tell application \"System Events\" to keystroke \"v\" using command down"))
  ;;          ('x11 (list "xdotool" "key" "--clearmodifiers" "Shift+Insert"))
  ;;          ((or 'wayland 'unknown)
  ;;           (list "notify-send"
  ;;                 "No paste command defined for emacs-everywhere"
  ;;                 "-a" "Emacs" "-i" "emacs"))))
  (defadvice! +emacs-everywhere-app-info-osx (orig-fn)
    :around #'emacs-everywhere-app-info-osx
    "Return information on the active window, on osx."
    (emacs-everywhere-ensure-oscascript-compiled)
    (let ((default-directory emacs-everywhere--dir))
      (let ((app-name (emacs-everywhere-call
                       "osascript" "app-name"))
            (window-title (emacs-everywhere-call
                           "osascript" "window-title"))
            (window-geometry (mapcar #'string-to-number
                                     (split-string
                                      (emacs-everywhere-call
                                       "osascript" "window-geometry") ", "))))
        (make-emacs-everywhere-app
         :id (if (string= "firefox" app-name)
                 "Firefox Developer Edition"
               app-name)
         :class app-name
         :title window-title
         :geometry window-geometry)))))


(setopt consult-tramp-method "sshx"
        ;; tramp-ssh-controlmaster-options
        ;; "-o ControlMaster=auto -o ControlPath=tramp.%%C -o ControlPersist=600"
        )

(after! tramp
  (dolist (host '("studio" "mbpi" "mini" "mbp"))
    (cl-pushnew (list
               (regexp-quote (format "/sshx:%s" host))
               "remote-shell" "/etc/profiles/per-user/yqrashawn/bin/zsh") tramp-connection-properties :test #'equal)))

(cl-pushnew "node_modules" vc-directory-exclusion-list :test #'equal)

(after! osx-trash
  (defadvice! +osx-trash-move-file-to-trash (orig-fn file-name)
    :around #'osx-trash-move-file-to-trash
    (let ((file-name (expand-file-name file-name)))
      (with-temp-buffer
        (let ((retcode (condition-case nil
                           (call-process "trash" nil t nil "-f" file-name)
                         (file-error
                          (call-process "osascript" nil t nil
                                        osx-trash-script-file file-name)))))
          (unless (equal retcode 0)
            (error "Failed to trash %S: %S" file-name (buffer-string))))))))

(after! recentf
  (cl-pushnew "^/nix" recentf-exclude :test #'equal))

(use-package shrface
  :defer t
  :config
  (shrface-basic)
  (shrface-trial)
  (shrface-default-keybindings) ; setup default keybindings
  (setq shrface-href-versatile t))

(use-package eww :defer t)

(after! eww
  (add-hook! 'eww-after-render-hook (ignore-errors (eww-readable)))
  (add-hook! 'eww-after-render-hook 'mixed-pitch-mode)
  (add-hook! 'eww-after-render-hook 'writeroom-mode))

;; https://stackoverflow.com/questions/60812866/emacs-gpg-pinentry-el-for-authentication
(use-package! pinentry
  :hook (doom-after-init . pinentry-start)
  :init
  (setopt epg-pinentry-mode 'loopback
          epg-gpg-home-directory (expand-file-name "~/.gnupg"))
  ;; (setq! epg-debug t)
  :config
  ;; Async: gpg-connect-agent has no read timeout, so a wedged agent would
  ;; hang the whole init if this ran synchronously. Nothing here needs its
  ;; result. The timer is the bound the `timeout' wrapper gives the shell call
  ;; sites — without it a wedged agent leaves the process around until logout.
  (let ((proc (start-process-shell-command
               "gpg-updatestartuptty" nil
               "gpg-connect-agent updatestartuptty /bye >/dev/null 2>&1")))
    (run-at-time 5 nil
                 (lambda ()
                   (when (process-live-p proc)
                     (kill-process proc)))))
  ;; (shell-command "gpgconf --reload gpg-agent >/dev/null" nil nil)
  )

(after! time
        (setopt zoneinfo-style-world-list
                '(("America/Los_Angeles" "LA")
                  ("America/New_York" "New York")
                  ("UTC" "UTC")
                  ("Europe/London" "London")
                  ("Europe/Paris" "Paris")
                  ("Asia/Calcutta" "Bangalore")
                  ("Asia/Ho_Chi_Minh" "Vietnam")
                  ("Asia/Shanghai" "Beijing")
                  ("Asia/Tokyo" "Tokyo"))))

;; (use-package! org-ai
;;   :commands (org-ai-mode org-ai-global-mode)
;;   :hook (org-mode . org-ai-mode)
;;   :init
;;   (setq! org-ai-default-chat-model "gpt-4-1106-preview"
;;          org-ai-default-inject-sys-prompt-for-all-messages nil
;;          org-ai-openai-api-token +open-ai-api-key
;;          org-ai-default-chat-system-prompt "You are a helpful assistant inside Emacs. Respond concisely."))

(defun rk/get-ffmpeg-device ()
  "Gets the list of devices available to ffmpeg.
The output of the ffmpeg command is pretty messy, e.g.
  [AVFoundation indev @ 0x7f867f004580] AVFoundation video devices:
  [AVFoundation indev @ 0x7f867f004580] [0] FaceTime HD Camera (Built-in)
  [AVFoundation indev @ 0x7f867f004580] AVFoundation audio devices:
  [AVFoundation indev @ 0x7f867f004580] [0] Cam Link 4K
  [AVFoundation indev @ 0x7f867f004580] [1] MacBook Pro Microphone
so we need to parse it to get the list of devices.
The return value contains two lists, one for video devices and one for audio devices.
Each list contains a list of cons cells, where the car is the device number and the cdr is the device name."
  (unless (string-equal system-type "darwin")
    (error "This function is currently only supported on macOS"))

  (let ((lines (string-split (shell-command-to-string "ffmpeg -list_devices true -f avfoundation -i dummy || true") "\n")))
    (cl-loop with at-video-devices = nil
             with at-audio-devices = nil
             with video-devices = nil
             with audio-devices = nil
             for line in lines
             when (string-match "AVFoundation video devices:" line)
             do (setq at-video-devices t
                      at-audio-devices nil)
             when (string-match "AVFoundation audio devices:" line)
             do (setq at-audio-devices t
                      at-video-devices nil)
             when (and at-video-devices
                       (string-match "\\[\\([0-9]+\\)\\] \\(.+\\)" line))
             do (push (cons (string-to-number (match-string 1 line)) (match-string 2 line)) video-devices)
             when (and at-audio-devices
                       (string-match "\\[\\([0-9]+\\)\\] \\(.+\\)" line))
             do (push (cons (string-to-number (match-string 1 line)) (match-string 2 line)) audio-devices)
             finally return (list (nreverse video-devices) (nreverse audio-devices)))))

(defun rk/find-device-matching (string type)
  "Get the devices from `rk/get-ffmpeg-device' and look for a device
matching `STRING'. `TYPE' can be :video or :audio."
  (let* ((devices (rk/get-ffmpeg-device))
         (device-list (if (eq type :video)
                          (car devices)
                        (cadr devices))))
    (cl-loop for device in device-list
             when (string-match-p string (cdr device))
             return (car device))))

(defcustom rk/default-audio-device nil
  "The default audio device to use for whisper.el and outher audio processes."
  :type 'string)

(defun rk/select-default-audio-device (&optional device-name)
  "Interactively select an audio device to use for whisper.el and other audio processes.
If `DEVICE-NAME' is provided, it will be used instead of prompting the user."
  (interactive)
  (let* ((audio-devices (cadr (rk/get-ffmpeg-device)))
         (indexes (mapcar #'car audio-devices))
         (names (mapcar #'cdr audio-devices))
         (name (or device-name (completing-read "Select audio device: " names nil t))))
    (setq rk/default-audio-device (rk/find-device-matching name :audio))
    (require 'whisper nil t)
    (when (boundp 'whisper--ffmpeg-input-device)
      (setq whisper--ffmpeg-input-device (format ":%s" rk/default-audio-device)))))

(use-package! whisper
  :commands (whisper-run whisper-file)
  :init
  (defun +whisper-default-lang-model ()
    (setopt whisper-model "medium.en"
            whisper-language "en"))
  (defun +whisper-zh-lang-model ()
    (setopt whisper-model "large-v3"
            whisper-language "zh"))
  :config
  (require 'cl-extra)
  (require 'subr-x)
  (add-hook! 'whisper-post-process-hook
    (lambda ()
      (thread-first (buffer-string)
                    (string-trim "\"" "\"")
                    (string-trim))))
  (setopt whisper-use-threads
          (thread-first "sysctl -n hw.ncpu"
                        (shell-command-to-string)
                        (string-trim)
                        (cl-parse-integer)
                        (- 2)))
  (defadvice! +whisper--ffmpeg-input-device (&optional arg)
    :before #'whisper-run
    (unless whisper--ffmpeg-input-device
      (call-interactively 'rk/select-default-audio-device)))
  (setopt whisper-install-directory (expand-file-name "~/.cache/"))
  (+whisper-zh-lang-model)
  (+whisper-default-lang-model))

(use-package! chatgpt-shell
  :commands (chatgpt-shell-prompt-compose chatgpt-shell-prompt)
  :init
  (setopt chatgpt-shell-openai-key +open-ai-api-key
          chatgpt-shell-model-temperature 0.6)
  :config
  (cl-pushnew '(("javascript". "jsx")) chatgpt-shell-language-mapping :test #'equal))

(use-package! memoize
  :defer t
  :after f
  ;; :config
  ;; (fset '+f-exists? (memoize (lambda (filename) (file-exists-p filename)) "30 minutes"))
  )

;; (use-package! kagi
;;   :commands (kagi-fastgpt-shell)
;;   :init
;;   (setq! kagi-api-token +kagi-api-token
;;          kagi-summarizer-engine "cecil"
;;          kagi-summarize-default-language "EN"
;;          kagi-summarize-cache t))

(use-package jinx
  :hook (doom-first-file . global-jinx-mode))

(defun +kitten (cmd &optional no-focus)
  (call-process-shell-command
   (format!
    "%s @ --to unix:/tmp/tkitty %s"
    (executable-find "kitten")
    cmd)
   nil 0)
  (unless no-focus
    (call-process-shell-command "open -a kitty.app" nil 0)))

(defun +kitty (cmd &optional no-focus)
  (shell-command-to-string
   (format!
    "%s %s"
    (executable-find "kitty")
    cmd)))

(setopt +buffer-terminator-buffer-file-name-kill-list
        '("^/private/tmp/emacsclient\."))

(setopt +buffer-terminator-buffer-name-kill-list
        '("^\*Dirvish-preview"
          "^\*Embark Export:"))

(defun +buffer-visible-in-persp-p (buffer &optional persp-name)
  "Check if BUFFER is visible in any window of the perspective PERSP."
  (save-window-excursion
    (when persp-name (+workspace-switch persp-name))
    (get-buffer-window buffer)))

(defun +buffer-terminator-pred ()
  (let* ((bname (buffer-name))
         (bfile (buffer-file-name)))
    (cond
     ((get-buffer-process (current-buffer)) :keep)
     ((memq major-mode
            '(copilot-chat-prompt-mode
              copilot-chat-mode
              gptel-mode)) :keep)
     ((memq major-mode '(dired-mode)) :kill)
     ((and
       bfile
       (seq-some
        (lambda (re) (string-match-p re bfile))
        +buffer-terminator-buffer-file-name-kill-list))
      :kill)
     ((seq-some
       (lambda (re) (string-match-p re bname))
       +buffer-terminator-buffer-name-kill-list)
      :kill)
     (t nil))))

(use-package! buffer-terminator
  :hook (doom-first-file . buffer-terminator-mode)
  :config
  (setopt
   buffer-terminator-rules-alist
   '((call-function . +buffer-terminator-pred)
     ;; Retain special buffers (DO NOT REMOVE).
     ;; DO NOT REMOVE (keep-buffer-property . special) unless you know of what
     ;; you are doing.
     (keep-buffer-property . special)

     ;; Keep process buffers.
     ;; (Process buffers are buffers where an active process is running.)
     (keep-buffer-property . process)

     ;; Keep visible buffers (DO NOT REMOVE)
     ;; (Buffers currently displayed in a window.)
     (keep-buffer-property . visible)

     ;; Kill inactive buffers.
     ;; (This can be customized with `buffer-terminator-inactivity-timeout'
     ;; and `buffer-terminator-interval'.)
     ;; (kill-buffer-property . inactive)
     (return . :keep))))

;; quote “
;; quote ”

;; (after! persp-mode
;;   (setq persp-auto-save-opt 1))

;; (use-package aidermacs
;;   :bind (("C-c a" . aidermacs-transient-menu))
;;   :init
;;   (setq! aidermacs-default-chat-mode 'ask)
;;   :config
;;   (add-hook! 'aidermacs-comint-mode-hook
;;     (lambda () (setq-local +word-wrap-extra-indent nil)))
;;   ;; tmp fix
;;   (defadvice! doom--comint-enable-undo-a (process _string)
;;     :after #'comint-output-filter
;;     (let ((start-marker comint-last-output-start))
;;       (when (and
;;              start-marker
;;              (< start-marker
;;                 (or (if process (process-mark process))
;;                     (point-max-marker)))
;;              (eq (char-before start-marker) ?\n)) ;; Account for some of the IELM’s wilderness.
;;         (buffer-enable-undo)
;;         (setq buffer-undo-list nil))))

;;   (defadvice! doom--comint-protect-output-in-visual-modes-a (process _string)
;;     :after #'comint-output-filter
;;     ;; Adapted from https://github.com/michalrus/dotfiles/blob/c4421e361400c4184ea90a021254766372a1f301/.emacs.d/init.d/040-terminal.el.symlink#L33-L49
;;     (let* ((start-marker comint-last-output-start)
;;            (end-marker (or (if process (process-mark process))
;;                            (point-max-marker))))
;;       (when (and start-marker (< start-marker end-marker)) ;; Account for some of the IELM’s wilderness.
;;         (let ((inhibit-read-only t))
;;           ;; Make all past output read-only (disallow buffer modifications)
;;           (add-text-properties comint-last-input-start (1- end-marker) '(read-only t))
;;           ;; Disallow interleaving.
;;           (remove-text-properties start-marker (1- end-marker) '(rear-nonsticky))
;;           ;; Make sure that at `max-point' you can always append. Important for
;;           ;; bad REPLs that keep writing after giving us prompt (e.g. sbt).
;;           (add-text-properties (1- end-marker) end-marker '(rear-nonsticky t))
;;           ;; Protect fence (newline of input, just before output).
;;           (when (eq (char-before start-marker) ?\n)
;;             (remove-text-properties (1- start-marker) start-marker '(rear-nonsticky))
;;             (add-text-properties (1- start-marker) start-marker '(read-only t))))))))

;; (use-package! efrit
;;   :defer t
;;   :init
;;   (setq! efrit-api-url "http://localhost:4141/v1/messages"
;;          efrit-model "claude-3.7-sonnet"))

(defun enable-global-smudge-remote-mode ()
  (require 'smudge)
  (global-smudge-remote-mode 1))

(use-package! smudge
  :defer t
  ;; :hook (doom-first-file . enable-global-smudge-remote-mode)
  :init
  ;; setq, not setopt: upstream's `:type 'bool' is not a valid widget type
  ;; (should be `boolean'), so setopt's type check signals `void-function'.
  (setq smudge-player-use-transient-map t)
  (defadvice! +smudge-api-oauth2-auth
    (_orig-fn auth-url token-url client-id client-secret &optional scope state redirect-uri)
    :around #'smudge-api-oauth2-auth
    (let ((inhibit-message t))
      (oauth2-request-access
       auth-url
       token-url
       client-id
       client-secret
       (smudge-api-oauth2-request-authorization
        auth-url client-id scope state redirect-uri)
       redirect-uri)))
  :config
  (require 'smudge))

(use-package! launchctl :defer t)

;; (alert "this is an alert" :severity 'high :style 'notifier)

(add-hook! 'kill-buffer-query-functions
  (defun +tmp-file-skip-kill-buffer-offer-save ()
    (when (and (buffer-modified-p)
               (+tmp-file-p (buffer-file-name (current-buffer))))
      (setq-local buffer-save-without-query t)
      (save-buffer))
    t))


(set-default-coding-systems 'utf-8)

(defadvice! +select-safe-coding-system-interactively (orig-fn &rest args)
  :around #'select-safe-coding-system-interactively
  'utf-8-unix)

(comment
  (progn
    (set-default-coding-systems 'utf-8)
    (prefer-coding-system 'utf-8)
    (setq-local coding-system-for-read 'utf-8)
    (setq-local coding-system-for-write 'utf-8)))

(after! treesit-fold
  (dolist (mode '(typescript-mode typescript-ts-mode tsx-ts-mode
                  jtsx-typescript-mode jtsx-jsx-mode jtsx-tsx-mode))
    (when-let* ((mode-ranges (alist-get mode treesit-fold-range-alist)))
      (setf (alist-get mode treesit-fold-range-alist)
            (append mode-ranges '((interface_declaration . treesit-fold-range-seq)
                                  (interface_body . treesit-fold-range-seq)))))))

(defadvice! ++fold/open-all (orig-fn &optional level)
  :after #'+fold/open-all
  (save-excursion
    (when (+fold--ensure-hideshow-mode)
      (hs-life-goes-on
       (if (integerp level)
           (hs-hide-level-recursive level (point-min) (point-max))
         (hs-show-all))))
    (if (integerp level)
        (outline-hide-sublevels (max 1 level))
      (when (fboundp 'outline-show-all)
        (outline-show-all)))))

;;;###autoload
(defun +treesit-fold-hide-level (level)
  "Hide all blocks ARG levels below this block.
The hook `treesit-fold-on-fold-hook' is run; see `run-hooks'."
  (interactive "p")
  (if (not (treesit-fold-ready-p))
      (user-error "Ignored, no tree-sitter parser in current buffer")
    (save-excursion
      (message "Hiding blocks ...")
      (let* ((current-node (treesit-fold--foldable-node-at-pos (point)))
             (minp (point-min))
             (maxp (point-max)))
        (when current-node
          (when-let* ((fold-range (treesit-fold--get-fold-range current-node)))
            (setq minp (car fold-range)))
          (setq maxp (treesit-node-end current-node)))
        (+treesit-fold-hide-level-recursive level minp maxp))
      (message "Hiding blocks ... done"))
    (run-hooks 'treesit-fold-on-fold-hook)))

(defun +treesit-fold-hide-level-recursive (arg minp maxp)
  "Recursively hide blocks ARG levels below point in region (MINP MAXP)."
  (let* ((treesit-fold-indicators-mode)
         (treesit-fold-on-fold-hook)
         (node (treesit-buffer-root-node))
         (mode-ranges (alist-get major-mode treesit-fold-range-alist))
         (patterns (seq-mapcat (lambda (fold-range) `((,(car fold-range)) @name))
                               mode-ranges)))
    (when patterns
      (let* ((query (treesit-query-compile (treesit-node-language node) patterns))
             (all-nodes (treesit-query-capture node query)))
        (setq all-nodes (cl-remove-if (lambda (captured-node)
                                        (let ((n (cdr captured-node)))
                                          (or (< (treesit-node-start n) minp)
                                              (> (treesit-node-end n) maxp)
                                              ;; Only filter if the entire node (not just fold range) is on same line
                                              (= (line-number-at-pos (treesit-node-start n))
                                                 (line-number-at-pos (treesit-node-end n))))))
                                      all-nodes))
        (dolist (captured-node all-nodes)
          (let* ((n (cdr captured-node))
                 (node-minp (treesit-node-start n))
                 (node-maxp (treesit-node-end n)))
            (when (and (>= node-minp minp) (<= node-maxp maxp))
              (if (> arg 1)
                  (+treesit-fold-hide-level-recursive (1- arg) node-minp node-maxp)
                (goto-char (treesit-node-start n))
                (treesit-fold-close n)))))))))

;; The `+fold--*-p' predicates live in the fold module's autoload file but carry
;; no autoload cookie, so they stay void until a cookied `+fold/*' command loads
;; that file. The `++fold/*' commands below call them directly, so declare them.
(when-let* ((file (doom-module-locate-path '(:editor . fold) "autoload/fold.el")))
  (dolist (fn '(+fold--treesit-fold-p
                +fold--vimish-fold-p
                +fold--outline-fold-p
                +fold--hideshow-fold-p))
    (autoload fn (file-name-sans-extension file))))

;;;###autoload
(defun ++fold/level (arg)
  "Hide all blocks ARG levels below this block.
Uses `+treesit-fold-hide-level' when available, falls back to `hs-hide-level'."
  (interactive "p")
  (cond ((+fold--treesit-fold-p)
         (+treesit-fold-hide-level arg))
        ((+fold--ensure-hideshow-mode)
         (hs-hide-level arg))
        (t
         (user-error "No folding method available"))))

;;;###autoload
(defun ++fold/toggle ()
  "Toggle the fold at point.

Targets `vimmish-fold', `hideshow', `ts-fold' and `outline' folds."
  (interactive)
  (save-excursion
    (cond ((+fold--vimish-fold-p) (vimish-fold-toggle))
          ((+fold--treesit-fold-p) (treesit-fold-toggle))
          ((+fold--outline-fold-p)
           (cl-letf (((symbol-function #'outline-hide-subtree)
                      (symbol-function #'outline-hide-entry)))
             (outline-toggle-children)))
          ((+fold--hideshow-fold-p) (+fold-from-eol (hs-toggle-hiding))))))

(use-package! pushover
  :defer t
  :commands (pushover-send))

(comment
  (pushover-send
   "test"
   "test message"
   :url "http://example.com"
   :url-title "example.com"
   :sound "magic"))

(use-package! expreg
  :commands (expreg-expand))

(use-package! inheritenv
  :defer t
  :init
  (add-hook! 'doom-first-input-hook
    (defun +setup-inheritenv ()
      (require 'inheritenv)
      ;; no advice on the hot low-level `call-process' (magit, lsp, ...):
      ;; it runs in the caller's buffer, which has envrc's buffer-local
      ;; `process-environment'.  `shell-command-to-string'/`process-lines'
      ;; run in a temp buffer and envrc does not advise them, so keep those.
      (inheritenv-add-advice #'shell-command-to-string)
      (inheritenv-add-advice #'process-lines)
      (inheritenv-add-advice #'shell-command)
      (inheritenv-add-advice #'make-comint)
      (inheritenv-add-advice #'make-comint-in-buffer)
      (inheritenv-add-advice #'compile)
      (inheritenv-add-advice #'async-shell-command)
      (inheritenv-add-advice #'detached-shell-command)
      (inheritenv-add-advice #'detached-compile))))

;; Doom's direnv module enables `envrc-global-mode' on `doom-first-file-hook'.
;; It is a globalized mode: enabling it loops over every live buffer with
;; `with-current-buffer' and no `buffer-live-p' check.  With `envrc-async'
;; nil, a buffer whose direnv result is uncached blocks that loop in
;; `sleep-for', which still runs timers and process sentinels; at startup MCP
;; servers are spinning up and one kills a buffer later in the list, so the
;; loop selects it and signals "Selecting deleted buffer".  The abort also
;; leaves every later buffer without `envrc-mode' and never runs
;; `envrc-global-mode-hook' (where Doom's own direnv setup lives).  Enable the
;; global mode with `envrc-async' bound to t so the loop never sleeps, then
;; block for this first-file buffer so its direnv environment is applied
;; before anything that runs after this hook (LSP servers on idle timers,
;; later commands).  Private config loads after all module configs,
;; so this remove-hook runs after the module added its hook.
(remove-hook 'doom-first-file-hook #'envrc-global-mode)

;; envrc is deferred: `envrc-async' is still an undeclared variable when this
;; hook first runs (envrc.el only loads inside `envrc-global-mode', below), so
;; without this declaration the `let' in `+envrc-global-mode-safe-h' would
;; bind lexically (this file is `lexical-binding: t'): envrc would never see
;; the let-bound t, and on Emacs 30 its own `defcustom' even errors while
;; loading ("Defining as dynamic an already lexical var").
(defvar envrc-async)
(add-hook! 'doom-first-file-hook
  (defun +envrc-global-mode-safe-h ()
    "Enable `envrc-global-mode' without blocking inside its buffer loop."
    (require 'envrc)
    (let ((envrc-async t))
      (envrc-global-mode +1))
    ;; older envrc (before the async rewrite) has no `envrc--maybe-wait' and
    ;; runs direnv synchronously, so there is nothing to wait for.  Warn if
    ;; envrc has the async option without it: direnv was not waited for.
    (when (bound-and-true-p envrc-mode)
      (cond ((fboundp 'envrc--maybe-wait) (envrc--maybe-wait))
            ((get 'envrc-async 'standard-value)
             (display-warning
              'envrc "`envrc--maybe-wait' is missing; direnv was not waited for"))))))

(comment
  (progn
    (setq !url-proxy-services
          '(("http" . "127.0.0.1:6152")
            ("https" . "127.0.0.1:6153")))
    (setenv "HTTP_PROXY" "http://127.0.0.1:6152")
    (setenv "HTTPS_PROXY" "http://127.0.0.1:6153"))

  (progn
    (setq !url-proxy-services
          '(("http" . "127.0.0.1:9090")
            ("https" . "127.0.0.1:9090")))
    (setenv "HTTP_PROXY" "http://127.0.0.1:9090")
    (setenv "HTTPS_PROXY" "http://127.0.0.1:9090")))

;; use docker on macmini
(after! docker
  (when (-> "hostname"
            shell-command-to-string
            s-trim
            (string= "studio.local"))
    (setenv "DOCKER_HOST" "tcp://mini.local:2375")))

(setopt vterm-copy-mode-remove-fake-newlines t)
