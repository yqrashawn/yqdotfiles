;;; navigation.el -*- lexical-binding: t; -*-

(use-package! iflipb
  :commands (iflipb-next-buffer iflipb-previous-buffer)
  :init
  ;; restrict buffer list by workspace
  (setopt iflipb-buffer-list-function #'doom-project-buffer-list)

  (defun +iflipb-always-ignore-buffers (name)
    "return `t' if should be excluded"
    ;; (log/spy '+iflipb-always-ignore-buffers)
    (let* ((_b (get-buffer name))
           (rst (cond
                 ((s-starts-with? " " name) t)
                 ((string-match "^\\*\\(Async-native-compile\\|helpful\\|Native-compile\\)" name) t)
                 ((string-match "^\\*\\(doom\\|Messages\\|envrc\\|zoxide\\)\\*$" name) t)
                 (t nil))))
      rst))
  (setopt iflipb-always-ignore-buffers '+iflipb-always-ignore-buffers)

  (defun +iflipb-ignore-buffers (name)
    "return `t' if should be excluded"
    ;; (log/spy '+iflipb-ignore-buffers)
    (let* ((b (get-buffer name))
           (rst (cond
                 ((eq b (current-buffer)) t)
                 ((string-match "^\\(magit-process:\\|Messages\\)" name) t)
                 ((memq (buffer-local-value 'major-mode b) '(dired-mode)) t)
                 (t nil))))
      rst))
  (setopt iflipb-ignore-buffers '+iflipb-ignore-buffers))

(after! vertico
        (setopt vertico-count 10
                vertico-cycle t))
(after! ivy
        (setopt ivy-magic-tilde nil
                ivy-height 10
                ivy-use-virtual-buffers t
                ivy-re-builders-alist '((forge-create-pullreq . ivy--regex-fuzzy)
                                        (counsel-git . ivy--regex-fuzzy)
                                        (t . ivy--regex-plus))))
;; (t . orderless-ivy-re-builder)


(after! counsel
  (setopt counsel-grep-base-command "rg -i -M 120 --no-heading --line-number --color never %s %s"))
;; counsel-find-file-occur-cmd "ls | grep -i -E '%s' | gxargs -d '\n' ls"


;; (use-package! counsel-tramp :commands (counsel-tramp))

(after! project
  (dolist (v (list "bun.lockb"
                   ".envrc"
                   "bb.edn"
                   "shadow-cljs.edn"
                   "deps.edn"
                   ".tabnine_root"
                   "yarn.lock"
                   ".yarnrc"
                   ".eslintcache"
                   ".node-version"
                   "Cargo.toml"
                   "pyproject.toml"
                   "requirements.txt"
                   "go.mod"))
    (cl-pushnew v project-vc-extra-root-markers :test #'equal)))

(after! projectile
        (setopt projectile-verbose nil
                projectile-auto-cleanup-known-projects t
                projectile-sort-order 'recentf)
  (dolist (v (list "node_modules"
                   ".shadow-cljs"
                   ".lsp"
                   ".storybook"))
    (cl-pushnew v projectile-globally-ignored-directories :test #'equal))
  (dolist (v (list "bun.lockb"
                   ".envrc"
                   "bb.edn"
                   "shadow-cljs.edn"
                   "deps.edn"
                   ".tabnine_root"
                   "yarn.lock"
                   ".yarnrc"
                   ".eslintcache"
                   ".node-version"
                   "Cargo.toml"
                   "pyproject.toml"
                   "requirements.txt"
                   "go.mod"))
    (cl-pushnew v projectile-project-root-files :test #'equal))
  (dolist (v (list ".min.js"
                   ".min.css"
                   ".map"))
    (cl-pushnew v projectile-globally-ignored-file-suffixes :test #'equal))
  (defadvice! +projectile-keep-project-p (orig-fn project)
    :around #'projectile-keep-project-p
    (cond
     ;; never touch remote projects (would open a TRAMP connection)
     ((file-remote-p project) t)
     (t (file-readable-p project))))

  (projectile-register-project-type
   'clojure-deps '("deps.edn")
   :project-file "deps.edn"
   :test-suffix "_test")
  (projectile-register-project-type
   'clojure-shadow-cljs '("shadow-cljs.edn")
   :project-file "shadow-cljs.edn"
   :test-suffix "_test"))

(after! dired
        (setopt dired-recursive-deletes 'always
                dired-kill-when-opening-new-dired-buffer nil)
  (cl-defun dwim-shell-command-on-marked-files (buffer-name script &key utils extensions shell-util shell-args shell-pipe post-process-template on-completion)
    "Execute SCRIPT, using BUFFER-NAME.
See `dwim-shell-command-execute-script' for all other params."
    (dwim-shell-command-execute-script buffer-name script
                                       :files (dwim-shell-command--marked-files)
                                       :utils utils
                                       :extensions extensions
                                       :shell-util shell-util
                                       :shell-args shell-args
                                       :shell-pipe shell-pipe
                                       :post-process-template post-process-template
                                       :on-completion on-completion))

  (defun dwim-shell-command--marked-files ()
    "Return buffer file (if available) or marked files for a `dired' buffer."
    (if (buffer-file-name)
        (list (buffer-file-name))
      (dired-get-marked-files))))
(after! dired-aux
        (setopt dired-create-destination-dirs 'always
                dired-isearch-filenames 'dwim))

(after! wdired
  (setopt wdired-allow-to-change-permissions t))

(use-package! dired-quick-sort
  :hook (dired-mode . dired-quick-sort-setup))

(after! avy
        (setopt avy-timeout-seconds 0.3
                avy-all-windows t
                avy-indent-line-overlay t
                avy-single-candidate-jump t
                avy-background t
                avy-keys '(?f ?j ?d ?k ?a ?s ?l ?g ?h ?e ?i ?r ?u ?w ?o ?v ?m)
                avy-highlight-first t))

(use-package! loccur :commands loccur-current)
(use-package! double-saber
  :defer t
  :init
  (add-hook! occur-mode
    (double-saber-mode 1)
    (setq-local double-saber-start-line 5))
  (defadvice! +ivy-wgrep-change-to-wgrep-mode ()
    "disable `double-saber-mode' when enter wgrep mode"
    :after #'ivy-wgrep-change-to-wgrep-mode
    (interactive)
    (double-saber-mode -1))

  (defadvice! +wgrep-finish-edit ()
    "enable `double-saber-mode' when leave wgrep mode"
    :after #'wgrep-finish-edit 
    (interactive)
    (with-current-buffer (current-buffer)
      (double-saber-mode 1)))

  (defadvice! +wgrep-abort-changes ()
    "enable `double-saber-mode' when leave wgrep mode"
    :after #'wgrep-abort-changes 
    (interactive)
    (with-current-buffer (current-buffer)
      (double-saber-mode 1))))

(use-package! bicycle
  :defer t
  :bind (:map outline-minor-mode-map
              ([tab] . bicycle-cycle)
              ([S-tab] . bicycle-cycle)
              ("C-i" . bicycle-cycle)
              ("<backtab>" . bicycle-cycle-global)))

(use-package! zoxide
  :defer t
  :init
  (defvar +zoxide--added-dirs (make-hash-table :test #'equal)
    "Directories already added to zoxide this session.")
  (defun +zoxide-add (&optional path &rest _)
    "Add PATH (default: current directory) to zoxide database, once per
directory per session.  Skips remote directories.  Output is discarded
instead of accumulating in *zoxide*."
    (interactive "Dpath: ")
    (let ((dir (expand-file-name (or path default-directory))))
      (unless (or (file-remote-p dir)
                  (gethash dir +zoxide--added-dirs))
        (puthash dir t +zoxide--added-dirs)
        (require (quote zoxide))
        (start-process "zoxide" nil zoxide-executable "add" dir))))
  (add-hook! 'find-file-hook #'+zoxide-add)
  (defvar consult-dir--source-zoxide
    `(:name "Zoxide dirs"
      :narrow ?z
      :category file
      :face consult-file
      :history file-name-history
      :enabled ,(lambda () (executable-find "zoxide"))
      :items ,#'zoxide-query)
    "Zoxide directory source for `consult-dir'.")
  (after! consult-dir
    (cl-pushnew 'consult-dir--source-zoxide consult-dir-sources :test #'equal)))

(use-package! reveal-in-osx-finder :defer t)

;; (use-package affe
;;   :defer t
;;   :config
;;   ;; Configure Orderless
;;   (setq! affe-regexp-function #'orderless-pattern-compiler
;;          affe-highlight-function #'orderless--highlight)

;;   ;; Manual preview key for `affe-grep'
;;   (consult-customize affe-grep :preview-key (kbd "M-.")))

(setopt ranger-return-to-ranger t
        ranger-show-hidden 'format
        ranger-persistent-sort t)

(setq-default
 isearch-lazy-count t
 search-ring-max 200
 regexp-search-ring-max 200
 isearch-regexp-lax-whitespace t
 search-whitespace-regexp ".*?")

(use-package! isearch-mb
  :hook (doom-first-input . isearch-mb-mode))



;;; orderless-flex for some commands
(defun ++flex! (fn &rest args)
  (let ((orderless-matching-styles '(orderless-flex)))
    (apply fn args)))
(advice-add 'magit-completing-read :around #'++flex!)
(advice-add 'magit-completing-read-multiple :around #'++flex!)
(advice-add 'magit-completing-read-multiple* :around #'++flex!)

;; (use-package! dogears
;;   :hook (doom-first-input . dogears-mode)
;;   :config
;;   (after! savehist
;;     (pushnew! savehist-additional-variables 'dogears-list)))

(after! embark
  (defadvice! +embark-swiper () :after #'embark-isearch (swiper-isearch-toggle))
  (defadvice! +embark-insert-relative-path (orig-fn &optional file)
    :around #'embark-insert-relative-path
    (let ((default-directory (or (doom-project-root) default-directory)))
      (funcall-interactively orig-fn file)))
  (defadvice! +embark-save-relative-path (orig-fn &optional file)
    :around #'embark-save-relative-path
    (let ((default-directory (or (doom-project-root) default-directory)))
      (funcall-interactively orig-fn file))))

(defun +doom-project-ignored-p (project-root)
  (if (file-in-directory-p project-root doom-local-dir)
      (not (string-match-p
            "\\(gitleaks\\.el\\|treesit-chunking\\|fd-dired\\)/$"
            project-root))
    (doom-project-ignored-p project-root)))

(use-package! projectile
  :commands (projectile-switch-project-by-name)
  :init
  (setopt +project-name-alises '(("status-mobile" . "stm")
                                ("status-go" . "stg")
                                ("status-desktop" . "std")
                                ("frontends" . "scf")
                                ("new-token-list" . "ntl")
                                ("perpdex-nextjs" . "0gpd"))
         projectile-ignored-projects '("~/")
         projectile-auto-discover t)
  (defun +projectile-project-name (project-root)
    (let* ((default-name (projectile-default-project-name project-root))
           (alias (alist-get default-name +project-name-alises nil nil 'string=)))
      (or alias default-name)))
  (setopt projectile-project-name-function '+projectile-project-name)
  :config
  (setopt projectile-ignored-project-function #'+doom-project-ignored-p))

(defadvice! ++workspace/close-window-or-workspace (orig-fn)
  "Don't delete workspace if only visible window is magit-status buffer"
  :around #'+workspace/close-window-or-workspace
  (if (and (memq major-mode '(magit-status-mode))
           (not (cdr (doom-visible-windows))))
      nil
    (funcall orig-fn)))

(setopt +workspaces-on-switch-project-behavior t)

(after! fd-dired
  (setopt fd-dired-ls-option '("| xargs -0 ls -ld --quoting-style=literal | uniq" . "-ld")))

(use-package! consult-gh
  ;; :after consult
  :defer t
  :config
  (setopt consult-gh-default-clone-directory "~/workspace/third"))

(use-package! consult-gh-embark
  ;; :after consult-gh
  :defer t
  :config
  (consult-gh-embark-mode 1))

(use-package! consult-gh-embark
  ;; :after consult-gh
  :defer t
  :config
  (consult-gh-embark-mode 1))

(use-package! browser-hist
  :defer t
  :init
  (setopt
   browser-hist-default-browser 'firefox
   browser-hist-db-paths
   '((chrome . "$HOME/Library/Application Support/Google/Chrome/Default/History")
     (firefox . "$HOME/Library/Application Support/Firefox/Profiles/*.dev-edition-default/places.sqlite"))))

(use-package! consult-omni
  :defer t
  :init
  (setopt consult-omni-sources-modules-to-load
          '(consult-omni-browser-history))
  (setopt consult-omni-multi-sources '("Browser History"))
  :config
  (require 'consult-omni-sources)
  (require 'consult-omni-embark)
  (consult-omni-sources-load-modules))


;;;###autoload
(defun +kitty-yank-project-window ()
  "List running commands in current project, let user select one and message its Kitty window id."
  (interactive)
  (let* ((windows (+kitty-get-project-windows))
         (choices
          (and windows
               (mapcar (lambda (w)
                         (let* ((title (a-get w "title"))
                                (id (a-get w "id")))
                           (cons (format "%s | id: %s" title id) id)))
                       windows))))
    (if (null choices)
        (message "No kitty windows found for project: %s" project-root)
      (let ((win-id (completing-read "Select Kitty window: " choices nil t)))
        (kill-new
         (+kitty-get-window-last-cmd-output (cdr (assoc win-id choices))))))))

;; make sure every workspace has a ++workspace-project-root param
(add-hook!
 'persp-created-functions
 (defun ++auto-set-persp-project-root (p _phash)
   (let ((pname (safe-persp-name p)))
     (cond
      ((string= pname +workspaces-main)
       (set-persp-parameter
        '++workspace-project-root
        (expand-file-name "~/.nixpkgs") p))))))

(defadvice! ++workspaces-switch-to-project-auto-set-persp-project-root-h ()
  :after #'+workspaces-switch-to-project-h
  (set-persp-parameter
   '++workspace-project-root
   (if (string-match-p
        "^\\*.*\\*$"
        (+workspace-current-name))
       ++fake-project-root
     (doom-project-root))))

(use-package! avy-flash
  :commands (avy-flash-jump))
