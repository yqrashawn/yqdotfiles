;;; .nixpkgs/.doom.d/mcp.el -*- lexical-binding: t; -*-

(defun +mcp-resolve-value (value)
  "Resolve VALUE the way mcp.el's `mcp--resolve-value' does.
A function is called, a bound symbol is dereferenced, anything else is itself.
Duplicated rather than reused because this runs before mcp.el is loaded."
  (cond
    ((functionp value) (funcall value))
    ((and (symbolp value) (boundp value)) (symbol-value value))
    (value)))

(defun +mcp-resolve-string (value what)
  "Resolve VALUE like `+mcp-resolve-value', but only nil or a string survives.
An unbound symbol passes `+mcp-resolve-value' through unchanged, and one that
reached `concat' as a :token crashed generation with wrong-type-argument --
at mcp.el load time, so one machine whose not-secret.el had not synced yet
lost the whole mcp.el load, the Emacs MCP server and gptel-tools included.
Degrade to nil with a warning instead, the foxhand precedent. WHAT names the
config slot for the message."
  (let ((v (+mcp-resolve-value value)))
    (cond
      ((or (null v) (stringp v)) v)
      (t
        (display-warning '+mcp
          (format "mcp-hub-servers: %s resolved to %S, not a string -- dropped"
            what v)
          :warning)
        nil))))

(defun +mcp-env-string (symbol)
  "SYMBOL's value as a string, degrading to \"\" with a warning.
The mcp package hands :env values to `setenv' verbatim -- only :token goes
through `mcp--resolve-value' -- so an env secret must already be a string
when `mcp-hub-servers' is set: an unquoted symbol would reach the subprocess
as its own name, and a bare comma would void-variable the whole setopt on a
machine whose not-secret.el has not synced yet, killing the mcp.el load. The
empty string degrades the way foxhand degrades a missing token: the entry
still loads, its calls just fail auth."
  (let ((v (when (boundp symbol) (symbol-value symbol))))
    (if (stringp v)
      v
      (prog1 ""
        (display-warning '+mcp
          (format "mcp-hub-servers: %s is unbound or not a string -- its server gets an empty env value"
            symbol)
          :warning)))))

(defun +mcp-server-headers (cfg)
  "HTTP headers for CFG as a plist ready for `json-serialize', or nil.

Built from :headers (an alist, as mcp.el wants it) and :token, which mcp.el
turns into an Authorization bearer header itself. Both are resolved, so a
:token may be a lambda that reads a file -- that keeps the secret out of this
repo and means rotation needs no edit here. A value that does not resolve to
a string (an unbound symbol on a machine where not-secret.el has not synced
yet) is dropped with a warning rather than aborting generation.

Without this, every header would be silently dropped from ~/.claude.json: the
generator below rebuilds each server entry from scratch and keeps only the keys
it knows about."
  (let* ((token (+mcp-resolve-string (plist-get cfg :token) ":token"))
          (pairs (append
                   (cl-loop for (k . v) in (+mcp-resolve-value (plist-get cfg :headers))
                     for rv = (+mcp-resolve-string v "a :headers value")
                     when (and rv (not (string-empty-p rv)))
                     append (list (intern (format "%s" k)) rv))
                   (when (and token (not (string-empty-p token)))
                     (list 'Authorization (concat "Bearer " token))))))
    pairs))

(require 'json)                         ; json-pretty-print-buffer, not autoloaded

(defun +mcp--write-json (file object &optional pretty)
  "Write OBJECT to FILE as JSON at mode 600, pretty-printed when PRETTY.

Two traps, both silent.

`json-serialize' returns a UNIBYTE string of UTF-8 bytes. Inserting that into
a multibyte buffer turns each byte into a raw eight-bit character, and
`json-pretty-print-buffer' then re-serializes those as literal backslash-octal
escapes -- so \"5.1 \u00b7 x\" comes back as \"5.1 \\302\\267 x\" and every
non-ASCII string in the file is quietly mangled. ~/.claude.json has several.
Decode before inserting.

`json-pretty-print-buffer' lives in json.el and is not autoloaded, hence the
`require' above: without it the pretty branch would signal AFTER
~/Downloads/mcp.json had already been written, leaving the two files out of
sync.

The write goes to a temp file in FILE's directory, created at 600 before any
content is written, that is then renamed over FILE: FILE ends up 600 whatever
its old mode, and a reader (Claude Code rereads ~/.claude.json constantly)
never sees a half-written file."
  (let ((tmp (with-file-modes #o600
               (make-temp-file (expand-file-name ".mcp-json-" (file-name-directory file))))))
    (unwind-protect
      (progn
        (with-file-modes #o600
          (with-temp-file tmp
            (insert (decode-coding-string
                      (json-serialize object :null-object :null :false-object :json-false)
                      'utf-8))
            (when pretty (json-pretty-print-buffer))))
        (rename-file tmp file t))
      (when (file-exists-p tmp) (delete-file tmp)))))

(defun +mcp--update-claude-json (file servers)
  "Replace the \"mcpServers\" value in FILE with SERVERS; keep the rest as is.
FILE is parsed with distinct :null/:json-false sentinels and written back
with the same ones, so `{}', `null' and `false' survive. If FILE cannot be
parsed (e.g. Claude Code is rewriting it right now), log and leave it alone."
  (let ((conf (if (file-exists-p file)
                (condition-case err
                  (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (json-parse-buffer
                      :object-type 'plist
                      :null-object :null
                      :false-object :json-false))
                  (error
                    (message "+mcp: not updating %s, failed to parse it: %S" file err)
                    'skip))
                nil)))
    (if (not (listp conf))
      (progn
        (unless (eq conf 'skip)
          (message "+mcp: not updating %s, top level is not a JSON object" file))
        nil)
      (setq conf (plist-put conf :mcpServers servers))
      (+mcp--write-json file conf t)
      t)))

(defun +gen-mcp-json-conf ()
  "Generate MCP JSON config from `mcp-hub-servers'.

Writes the config to ~/Downloads/mcp.json and replaces \"mcpServers\" in ~/.claude.json.

NOTE: this REPLACES the whole mcpServers object, so a server added with
`claude mcp add' is erased the next time this runs. Add it here instead."
  (interactive)
  (let* ((output-file (expand-file-name "~/Downloads/mcp.json"))
          (claude-json-file (expand-file-name "~/.claude.json"))
          (servers-plist
            (cl-loop for (name . cfg) in mcp-hub-servers
              append
              (list
                (intern name)      ; Convert string name to symbol for plist key
                (let* ((command (plist-get cfg :command))
                        (args (plist-get cfg :args))
                        (url (plist-get cfg :url))
                        (type (plist-get cfg :type))
                        (env (plist-get cfg :env))
                        (env-plist
                          (when env
                            (cond
                              ((and (listp env) (keywordp (car env)))
                                (cl-loop for (k v) on env by #'cddr
                                  when v
                                  append (list (intern (substring (symbol-name k) 1)) v)))
                              ((and (listp env) (consp (car env)))
                                (cl-loop for (k . v) in env
                                  append (list (intern (if (keywordp k)
                                                         (substring (symbol-name k) 1)
                                                         (format "%s" k)))
                                           v)))
                              (t nil))))
                        (server-plist nil))
                  (when command
                    (setq server-plist (plist-put server-plist :command command)))
                  (when args
                    (setq server-plist
                      (plist-put server-plist :args
                        (cond
                          ((vectorp args) args)
                          ((listp args) (vconcat args))
                          (t args)))))
                  (when url
                    (setq server-plist (plist-put server-plist :url url))
                    (setq server-plist (plist-put server-plist :type "http")))
                  (when type
                    (setq server-plist (plist-put server-plist :type type)))
                  (when env-plist
                    (setq server-plist (plist-put server-plist :env env-plist)))
                  (when-let* ((headers (+mcp-server-headers cfg)))
                    (setq server-plist (plist-put server-plist :headers headers)))
                  server-plist)))))
    (make-directory (file-name-directory output-file) t)
    ;; Both files carry credentials -- context7's :args has held an API key all
    ;; along, and :token now adds bearer tokens -- so neither may be left world
    ;; readable. See +mcp--write-json.
    (+mcp--write-json output-file (list :mcpServers servers-plist))
    (when (+mcp--update-claude-json claude-json-file servers-plist)
      (message "Wrote MCP config to %s and updated %s"
        output-file claude-json-file))))

(defvar +secret-mcp-servers nil
  "Private `mcp-hub-servers' entries, set by not-secret.el.
That file loads before this one (config.el before llm.el), so its `setopt'
wins over the nil default here. A machine it has not synced to just gets
none of these servers, rather than a void-variable taking mcp.el down.")

(progn
  (require 'f)
  (let ((f (expand-file-name "~/.cbm-runtime")))
    (unless (f-exists? f)
      (f-mkdir f)))
  (setopt
    mcp-hub-servers
    `(
       ;; ("palywright" .
       ;;   (:command "npx"
       ;;     :args
       ;;     ("@playwright/mcp@latest"
       ;;       "--storage-state=/Users/yqrashawn/.cache/playwrite-mcp/storage.json")))

       ;; ("context7" .
       ;;   (:command "bunx"
       ;;     :args
       ;;     ("@upstash/context7-mcp"
       ;;       "--api-key"
       ;;       ,+context-7-api-key)))
       
       ;; ("aside" .
       ;;   (:command ,(expand-file-name "~/.local/bin/aside")
       ;;     :args
       ;;     ("mcp")))

       ;; ("nextjs-devtools" .
       ;;  (:command "npx"
       ;;   :args
       ;;   ("-y" "next-devtools-mcp@latest")))
       
       ;; ("exa" .
       ;;  (:command "bun"
       ;;   :args ("run"
       ;;          ,(-> "~/Dropbox/sync/exa-mcp-server/.smithery/stdio/index.cjs"
       ;;               file-truename))))

       ;; exa, jina_search, twitterapis and tavily: URL-authenticated
       ;; workers whose endpoints and tokens are private, so the entries
       ;; live in not-secret.el as `+secret-mcp-servers', spread in here.
       ;; Tokens stay symbols in that list -- `+mcp-resolve-string' resolves
       ;; them at generation time, so a machine whose not-secret.el has not
       ;; synced yet just lacks the servers instead of losing mcp.el.
       ,@+secret-mcp-servers

       ;; ("perplexity" .
       ;;  (:command "npx"
       ;;   :args ("-y" "perplexity-mcp")
       ;;   :env
       ;;   (:PERPLEXITY_API_KEY ,+perplexity-api-key
       ;;    :PERPLEXITY_TIMEOUT_MS "600000")))

       ;; ("jina_search" .
       ;;  (:command "npx"
       ;;   :args
       ;;   ("-y"
       ;;    "mcp-remote"
       ;;    "http://localhost:18682/mcp")))

       ;; ("github" .
       ;;  (:command "npx"
       ;;   :args
       ;;   ("-y"
       ;;    "mcp-remote"
       ;;    "https://api.githubcopilot.com/mcp"
       ;;    "--header"
       ;;    ,(format! "Authorization:Bearer %s" +gh-mcp-server-token))))

       ;; ("github" .
       ;;  (:command "gh"
       ;;   ;; :env ("GITHUB_DYNAMIC_TOOLSETS" "1")
       ;;   :args
       ;;   ("mcp")))
       
       ;; ("shadcn" .
       ;;  (:command "bunx"
       ;;   :args
       ;;   ("shadcn@latest"
       ;;    "mcp")))

       ;; ("clojure-mcp" .
       ;;  (:command "clojure"
       ;;   :args
       ;;   ("-Sdeps"
       ;;    "{:deps {io.github.bhauman/clojure-mcp {:local/root \"/Users/yqrashawn/workspace/third/clojure-mcp\"}}}"
       ;;    "-X"
       ;;    "clojure-mcp.main/start"
       ;;    ":config-profile"
       ;;    ":cli-assist")))


       ;; ("clojure-mcp" .
       ;;  (:command "clojure"
       ;;   :args
       ;;   ("-Sdeps"
       ;;    "'{:deps {io.github.bhauman/clojure-mcp {:git/tag \"v0.3.1\" :git/sha \"81005ce\" } io.modelcontextprotocol.sdk/mcp {:mvn/version \"0.17.2\"}}'"
       ;;    "-X"
       ;;    "clojure-mcp.main/start")))

       ;; ("clojure-mcp" .
       ;;  (:command "clojure"
       ;;   :args
       ;;   ("-Tmcp"
       ;;    "start")))

       ;; ("lattice" .
       ;;   (:command "bunx"
       ;;     :args ("-p"
       ;;             "matryoshka-rlm@latest"
       ;;             "lattice-mcp"
       ;;             "--dangerously-skip-cwd-checking")))

       ;; ("lemmalog" .
       ;;   (:command "/Users/yqrashawn/Library/CloudStorage/Dropbox/sync/lemmalog/target/release/lemmalog-mcp"
       ;;     :env (:LEMMALOG_MCP_PATH "/Users/yqrashawn/.local/share/lemmalog/memory.snapshot")))

       ;; ("chiasmus" .
       ;;  (:command "bunx"
       ;;   :args ("-y" "chiasmus")
       ;;   :env (:CHIASMUS_API_URL "http://localhost:8003/api/v1/messages"
       ;;         :CHIASMUS_MODEL "sonnet"
       ;;         :ANTHROPIC_API_KEY "no-key")))

       ;; ("cclsp" .
       ;;  (:command "bunx"
       ;;   :args ("cclsp@latest")
       ;;   :env
       ;;   (:CCLSP_CONFIG_PATH
       ;;    ,(expand-file-name "~/.nixpkgs/modules/yqrashawn/home-manager/dotfiles/cclsp.json"))))

       ;; ("emacs" .
       ;;  (:command ,(concat
       ;;              (expand-file-name user-emacs-directory)
       ;;              "emacs-mcp-stdio.sh")))
       
       ;; "/Users/yqrashawn/.emacs.d/.local/cache/emacs-mcp-stdio.sh"
       
       ;; ("qmd" .
       ;;  (:command "bunx"
       ;;   :args ("@tobilu/qmd" "mcp")))
       
       ;; ("daisyui-blueprint" .
       ;;   (:command "npx"
       ;;     :args ("-y" "daisyui-blueprint@latest")
       ;;     :env
       ;;     (:LICENSE ,+daisyui-license
       ;;       :EMAIL ,+daisyui-email)))

       ;; ("flyonui" .
       ;;  (:command "npx"
       ;;   :args ("-y" "flyonui-mcp")))

       ;; ("0g-code" .
       ;;  (:command "node"
       ;;   :args
       ;;   (,(expand-file-name "~/workspace/office/webai-mcp-server/dist/index.js"))
       ;;   :env
       ;;   (:ZEROG_NETWORK "testnet",
       ;;    :ZEROG_PRIVATE_KEY ,+zerog-ai-pk)))
       
       ("emacs" .
         (:url "http://localhost:18684/mcp/v1/messages"))

       ("scrapling" .
         (:url "http://localhost:17982/mcp"))

       ("cchp" .
         (:url "http://localhost:8035/mcp"))

       ;; The real Firefox, driven through foxhand. Supervised by pm2 as
       ;; foxhand-mcp-studio; see ~/workspace/home/foxhand/docs/agent-browser.md.
       ;;
       ;; The daemon requires a bearer token, and this repo is public, so the
       ;; token is read at generation time rather than written here. It still
       ;; ends up in ~/.claude.json -- it has to, headers are literals there --
       ;; but as generated output rather than something pasted by hand, so
       ;; rotating it is re-running this generator, not `claude mcp add'.
       ("foxhand" .
         (:url "http://127.0.0.1:62942/mcp"
           :token ,(lambda ()
                     (let ((path (expand-file-name "~/.foxhand/mcp-token")))
                       (if (file-exists-p path)
                         (string-trim (f-read-text path))
                         ;; Returning nil here drops :headers entirely, and the
                         ;; entry is still emitted -- so every call 401s with
                         ;; nothing naming the cause. A warning rather than an
                         ;; error because this machine is not the only one: on
                         ;; a host without foxhand, aborting generation would take
                         ;; every other server down with it.
                         (prog1 nil
                           (display-warning '+mcp
                             (format "foxhand: no token at %s -- its entry will have no auth and every call will 401"
                               path)
                             :warning)))))))

       ;; The browser wallet, same machine. Listed here because
       ;; `+gen-mcp-json-conf' rebuilds ~/.claude.json's mcpServers object
       ;; whole, so a server added with `claude mcp add' and not added here
       ;; disappears the next time that runs. Note that this file is not the
       ;; only generator: `+gen-mcp-json-conf2' in lisp.el writes the same two
       ;; files from the same `mcp-hub-servers' and has its own, narrower key
       ;; whitelist with no :headers/:token branch.
       ("puppetwallet" .
         (:url "http://127.0.0.1:8777/mcp"))

       ("scout" .
         (:url "https://scout.rashawn.work/mcp"))
       ;; ("notion" .
       ;;   (:url "https://mcp.notion.com/mcp"))
       ;; OAuth only: /mcp rejects the REST API key (401), so no :token here.
       ("mobbin" .
         (:url "https://api.mobbin.com/mcp"))

       ("notion" .
         (:url "https://mcp.notion.com/mcp"))

       ;; ("codebase-memory-mcp" .
       ;;   (:command "/Users/yqrashawn/.local/bin/codebase-memory-mcp"
       ;;     :env (:CBM_RUNTIME_DIR ,(expand-file-name "~/.cbm-runtime"))))

       ;; ("slack" .
       ;;  (:url "http://localhost:13080/mcp"))
       

       ;; ("desktop-commander" . (:command "bunx"
       ;;                         :args ("@wonderwhy-er/desktop-commander")))
       ;; ("clojure-mcp-miniser" . (:command "clojure-mcp"
       ;;                           :args ("--port" "8002")))
       
       ;; ("fetch" .
       ;;   (:command "uvx" :args ("mcp-server-fetch")))
       
       ;; ("dash-api" .
       ;;  (:command "uvx"
       ;;   :args
       ;;   ("--from"
       ;;    "git+https://github.com/Kapeli/dash-mcp-server.git"
       ;;    "dash-mcp-server")))

       ;; ("ramcp-macmini" .
       ;;  (:url "http://mini.local:9897/api/mcp/sse"))

       ;; ("ramcp-local" .
       ;;  (:url "http://localhost:7999/api/mcp/sse"))

       ;; ("mcp-filesystem-server" .
       ;;  (:command "mcp-filesystem-server"
       ;;   :args ("/Users/yqrashawn/")))

       ;; ("markitdown" .
       ;;   (:command "uvx"
       ;;     :args ("markitdown-mcp")))

       ;; ("figma" .
       ;;   (:command "npx"
       ;;     :args ("-y"
       ;;             "figma-developer-mcp"
       ;;             ,(concat "--figma-api-key=" +figma-access-token)
       ;;             "--stdio")))
       
       ;; ("core-memory" .
       ;;  (:url "https://mcp.getcore.me/api/v1/mcp?source=Claude-Code"))

       ;; Token lives in not-secret.el, resolved to a string here because the
       ;; mcp package hands :env values to `setenv' verbatim (only :token gets
       ;; `mcp--resolve-value') -- a bare comma would void-variable the whole
       ;; setopt on a machine where not-secret.el has not synced yet.
       ;; ("figma-console" .
       ;;   (:command "bun"
       ;;     :args
       ;;     ("figma-console-mcp@latest")
       ;;     :env
       ;;     (:FIGMA_ACCESS_TOKEN ,(+mcp-env-string '+figma-access-token-3)
       ;;       :ENABLE_MCP_APPS "true")))
       ))
  (+gen-mcp-json-conf))

(use-package! mcp-server-lib
  :defer t
  :init
  (setopt mcp-server-lib-http-port 18684
    ;; Loopback only, and no CORS: see +mcp-server-lib-http-local-only-a.
    mcp-server-lib-http-host "127.0.0.1"
    mcp-server-lib-http-cors-enabled nil
    mcp-server-lib-async-timeout 3600
    mcp-server-lib-http-async-timeout 176400)
  ;; Most specific first: the /cwd/ URL and a recorded session cwd both name a
  ;; directory exactly; roots only declare which directories the client may
  ;; work in, with no spec'd ordering; the workspace root is ambient Emacs
  ;; state that has nothing to do with the caller.
  (setopt mcp-server-lib-default-directory-function
    (defun +mcp-server-lib-default-directory-function (session-id)
      (or
        mcp-server-lib--request-cwd
        (when (fboundp 'gptel-claude-code--mcp-default-directory)
          (gptel-claude-code--mcp-default-directory session-id))
        (when (fboundp 'mcp-server-lib-roots-directory)
          (mcp-server-lib-roots-directory))
        (when (fboundp '++workspace-current-project-root)
          (++workspace-current-project-root)))))

  ;; (mcp-server-lib-http-stop)
  (comment
    (mcp-server-lib-stop))
  ;; Started after init, not during it: this pulls in gptel (and through its
  ;; config magit etc.), the tool files and every hub server. External agents
  ;; still get port 18684 without any user action.
  (defun +mcp-server-lib-start-h ()
    (+gptel-reinit)
    (unless (and (boundp 'mcp-server-lib--running) mcp-server-lib--running)
      (mcp-server-lib-start)))
  (add-hook 'emacs-startup-hook
    (defun +mcp-server-lib-schedule-start-h ()
      (run-with-idle-timer 1 nil #'+mcp-server-lib-start-h))))

(defvar +mcp-hub-manual-servers '("notion" "mobbin" "scout")
  "`mcp-hub-servers' that `+gptel-reinit' does not start.
They are OAuth-only with no token configured, so an automatic start just
fails (401). Start one by hand with `mcp-hub' when needed.")

(defun +gptel-reinit ()
  "(Re)load gptel-tools.el, restart the MCP servers and reconnect gptel.
Defined here rather than in gptel-tools.el so that startup can call it
without loading that file twice."
  (interactive)
  (require 'mcp-server-lib)
  (require 'gptel)
  (require 'mcp)
  (require 'mcp-hub)
  (require 'gptel-integrations)
  (mcp-hub-close-all-server)
  (setq mcp-server-lib--tools (make-hash-table :test 'equal))
  (setq gptel--known-tools nil)
  (when (mcp--server-running-p "emacs")
    (mcp-stop-server "emacs"))
  (when mcp-server-lib--running
    (mcp-server-lib-http-stop)
    (mcp-server-lib-stop))
  (load! "gptel-tools.el")
  (mcp-server-lib-start)
  (condition-case err
    (mcp-server-lib-http-start)
    (file-error
      (display-warning 'mcp
        (format "MCP HTTP server not started on port %s: %s"
          mcp-server-lib-http-port (error-message-string err)))))
  ;; Both calls get the list: given nil, `gptel-mcp-connect' starts every
  ;; server itself, and its callback then waits on the OAuth ones.
  (let ((servers (cl-loop for (name . _) in mcp-hub-servers
                   unless (member name +mcp-hub-manual-servers) collect name)))
    (mcp-hub-start-all-server
      (lambda ()
        (gptel-mcp-connect
          servers (lambda ()
                    (+gptel-make-my-presets)
                    (gptel--apply-preset +gptel-default-preset))))
      servers)))

(after! mcp-server-lib-http
  (defun +mcp-server-lib-http--refuse (proc status message)
    "Answer PROC with HTTP STATUS and a JSON-RPC error MESSAGE, no CORS headers."
    (with-temp-buffer
      (insert (json-serialize
                (list :jsonrpc "2.0" :id :null
                  :error (list :code -32600 :message message))))
      (httpd-send-header proc "application/json" status)))

  (defadvice! +mcp-server-lib-http-local-only-a (fn proc request &rest args)
    "Serve only local, non-browser clients.
The exec_elisp_* tools run code without confirmation, and mcp-server-lib
has no auth and answers every origin with CORS `*'. Browsers send Origin on
every cross-origin request and on every POST (so also after DNS
rebinding), while local agents (Claude Code, cchp, curl) send none: refuse
any request with an Origin. Also refuse POSTs that are not
application/json, which a page cannot send without a preflight, and
OPTIONS, which only browsers use."
    :around #'mcp-server-lib-http--handle-jsonrpc-request
    (let ((method (caar request))
          (ctype (mcp-server-lib-http--header request "Content-Type")))
      (cond
        ((mcp-server-lib-http--header request "Origin")
          (+mcp-server-lib-http--refuse proc 403 "Requests with an Origin header are refused"))
        ((equal method "OPTIONS")
          (+mcp-server-lib-http--refuse proc 405 "Method not allowed"))
        ((and (equal method "POST")
           (not (and ctype
                  (string-match-p "\\`application/json[ \t]*\\(;\\|\\'\\)"
                    (downcase ctype)))))
          (+mcp-server-lib-http--refuse proc 415 "Content-Type must be application/json"))
        (t (apply fn proc request args))))))

(use-package! mcp
  :after mcp-server-lib
  :config
  (require 'gptel-integrations)
  (require 'mcp-hub)

  (defadvice! +mcp-make-text-tool (orig-fn name tool-name &optional asyncp)
    :around #'mcp-make-text-tool
    (plist-put (funcall orig-fn name tool-name asyncp) :include t)))
