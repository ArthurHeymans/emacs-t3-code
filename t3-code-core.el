;;; t3-code-core.el --- T3 bridge lifecycle, protocol, auth and paths  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Arthur Heymans
;; Keywords: tools, processes

;;; Commentary:

;; Shared environment connections, versioned NDJSON protocol, credential
;; resolution/recovery, and TRAMP path mapping used by t3-code.el.  Raw T3
;; and Effect RPC schemas deliberately do not cross this boundary.

;;; Code:

(require 'auth-source)
(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(eval-when-compile (require 'tramp))

(defgroup t3-code nil
  "An Emacs client for T3 Code."
  :group 'tools)

(defcustom t3-code-bridge-command '("t3" "client" "--stdio")
  "Command used to start the version-matched T3 bridge.
The command is an argv list.  Tests and `t3-code-demo' bind this to the fake
bridge included in the repository."
  :type '(repeat string))

(defcustom t3-code-max-line-bytes (* 1024 1024)
  "Maximum accepted bridge protocol line size in bytes."
  :type 'integer)

(defcustom t3-code-stderr-max-chars 4000
  "Maximum number of bridge stderr characters retained in an exit report."
  :type 'integer)

(defcustom t3-code-refresh-timeout 20
  "Seconds a refreshing subscription waits for its snapshot before asking again.
While refreshing, events are ignored, so a snapshot lost by the bridge would
otherwise freeze the view."
  :type 'number)

(defcustom t3-code-max-queued-records 1000
  "Maximum records queued while a bridge is not ready."
  :type 'integer)

(defcustom t3-code-token 'auth-source
  "Where the bridge's bearer credential comes from when it starts.
`auth-source' (the default) looks up a bearer token for the endpoint's host
and port in `auth-source' (by default ~/.authinfo.gpg, or the system
keyring), with user `t3-code-auth-source-user'.  Without one it asks for a
bearer token, issued with `t3 auth session issue --token-only', and offers
to save it there once the server has accepted it.
`ask' prompts each time a bridge is started; a string uses that bearer
value (Customize may write it to disk).  Nil inherits credentials from
Emacs's process environment."
  :type '(choice (const :tag "auth-source (e.g. ~/.authinfo.gpg)" auth-source)
                 (const :tag "Ask on connect" ask)
                 (string :tag "Bearer token (stored in Emacs configuration)")
                 (const :tag "Use process environment" nil)))

(defcustom t3-code-auth-source-user "t3-code"
  "User name of T3 credentials in `auth-source'.
An ~/.authinfo.gpg entry looks like:
  machine 127.0.0.1 port 3773 login t3-code password BEARER-TOKEN"
  :type 'string)

(defcustom t3-code-tramp-default-method nil
  "Default TRAMP transport for the files of a remote T3 server.
Any installed TRAMP method works, including \"rpc\" from tramp-rpc.
Thread worktrees are reached as /METHOD:HOST:PATH.  Opening T3 from a
TRAMP buffer on that host reuses its method, user and hops instead.
Nil means use `tramp-default-method'.  Use `t3-code-file-prefixes' to
choose a different transport or login for an individual endpoint."
  :type '(choice (const :tag "Use tramp-default-method" nil) string))

(defcustom t3-code-file-prefixes nil
  "Alist of (ENDPOINT . PREFIX) naming where a server's files live.
PREFIX is a TRAMP prefix such as \"/rpc:me@devbox:\", or \"\" for local
files.  It overrides the inferred host, login and transport, including
for forwarded ports whose HTTP endpoints look local.
CWD routing matches the mapped host, user, port and hops independently
of the final TRAMP method, so an SSH buffer can select an RPC mapping."
  :type '(alist :key-type string :value-type string))

(defconst t3-code-protocol-version 1)
(defconst t3-code--connection-phases
  '("connecting" "authenticating" "snapshot" "resuming" "ready"
    "repairing" "retrying"))
(defconst t3-code--loopback-hosts '("localhost" "127.0.0.1" "::1")
  "Names of this machine's loopback interface, interchangeable in auth-source.")

(cl-defstruct (t3-code-environment
               (:constructor t3-code-environment-create))
  id endpoint directory process (generation 0) (state 'disconnected)
  capabilities server-version bridge-version pinned-t3-version
  (pending (make-hash-table :test #'equal))
  (subscriptions (make-hash-table :test #'equal))
  (next-id 0) outbound-queue diagnostics exit-error fatal-error
  ;; TRAMP prefix of a remote buffer that reached this server's host, kept
  ;; so its method, user and hops are reused (see `t3-code-file-prefix').
  remote-prefix
  ;; A shared-catalog connection uses its parent's bridge, never its credentials.
  parent catalog-id label)

(cl-defstruct (t3-code-subscription
               (:constructor t3-code-subscription-create))
  id kind identity callback sequence generation synchronized)

(defvar t3-code--environments (make-hash-table :test #'equal))
(defvar t3-code--pending-credential-saves (make-hash-table :test #'equal)
  "Functions saving a new auth-source credential, by environment ID.
They run once the server has accepted the credential.")
(defvar t3-code-environment-state-hook nil
  "Hook run with one argument, an environment whose state changed.")

;;;; JSON helpers

(defun t3-code-false-p (value)
  "Whether decoded JSON VALUE is explicit false."
  (eq value :false))

(defun t3-code-json-bool (value)
  "Encode Lisp boolean VALUE for JSON serialization."
  (if value t :false))

(defun t3-code-json-array (values)
  "Encode Lisp sequence VALUES as a JSON array."
  (vconcat values))

(defun t3-code--json-parse (line)
  "Parse JSON LINE into a plist, or return nil for malformed input."
  (condition-case nil
      (json-parse-string line :object-type 'plist :array-type 'list
                         :null-object nil :false-object :false)
    (json-error nil)))

(defun t3-code--json-line (object)
  "Encode OBJECT as one newline-terminated JSON protocol record."
  (concat (json-serialize object :null-object nil :false-object :false) "\n"))

(defun t3-code--line-chunks-string (chunks)
  "Materialize reverse-ordered line CHUNKS."
  (if chunks (apply #'concat (nreverse (copy-sequence chunks))) ""))

(defun t3-code--accumulate-line-chunks (chunks chunk)
  "Add CHUNK to unfinished line CHUNKS.
Return (LINES . REMAINDER-CHUNKS), avoiding repeated concatenation of long
partial lines."
  (let ((lines nil) (start 0) newline)
    (while (setq newline (string-search "\n" chunk start))
      (let ((line (substring chunk start newline)))
        (when chunks
          (push line chunks)
          (setq line (t3-code--line-chunks-string chunks)
                chunks nil))
        (unless (string-empty-p line)
          (push line lines)))
      (setq start (1+ newline)))
    (when (< start (length chunk))
      (push (substring chunk start) chunks))
    (cons (nreverse lines) chunks)))

(defun t3-code--diagnose (environment format-string &rest args)
  "Append a bounded diagnostic to ENVIRONMENT using FORMAT-STRING and ARGS."
  (let* ((text (apply #'format format-string args))
         (diagnostics (cons text (t3-code-environment-diagnostics environment))))
    (setf (t3-code-environment-diagnostics environment)
          (seq-take diagnostics 100))))

(defun t3-code--set-state (environment state)
  "Set ENVIRONMENT to STATE, handle credential lifecycle, and notify observers."
  (setf (t3-code-environment-state environment) state)
  (t3-code--credential-state-changed environment)
  (run-hook-with-args 't3-code-environment-state-hook environment))

(defun t3-code-get-environment (id endpoint &optional directory)
  "Return the canonical environment for ID and ENDPOINT.
DIRECTORY controls where the bridge starts."
  (or (gethash id t3-code--environments)
      (let ((environment
             (t3-code-environment-create
              :id id :endpoint endpoint :directory (or directory default-directory))))
        (puthash id environment t3-code--environments)
        environment)))

;;;; Server files & TRAMP

(defvar tramp-default-method)

(defun t3-code-bridge-directory ()
  "Return a local directory to start the bridge in.
The bridge always runs on this machine, even when visiting remote files."
  (if (file-remote-p default-directory) (expand-file-name "~/") default-directory))

(defun t3-code-endpoint-host (environment)
  "Return the host named by ENVIRONMENT's endpoint, or nil."
  (when-let* ((endpoint (t3-code-environment-endpoint environment))
              (host (url-host (url-generic-parse-url endpoint))))
    (unless (string-empty-p host)
      (downcase (string-trim host "\\[" "\\]")))))

(defun t3-code--local-host-p (host)
  "Whether HOST names this machine."
  (or (null host)
      (member host '("localhost" "127.0.0.1" "::1" "0.0.0.0"))
      (string-prefix-p "127." host)
      (let ((system (downcase (system-name))))
        (or (equal host system)
            (equal host (car (split-string system "\\.")))))))

(defun t3-code-environment-display-name (environment)
  "Describe ENVIRONMENT's machine, explicitly distinguishing local and remote."
  (format "%s · %s"
          (if (or (t3-code-environment-parent environment)
                  (not (t3-code--local-host-p (t3-code-endpoint-host environment))))
              "Remote" "Local")
          (or (t3-code-environment-label environment)
              (t3-code-endpoint-host environment)
              (t3-code-environment-id environment))))

(defun t3-code--same-host-p (left right)
  "Whether hosts LEFT and RIGHT match, allowing a short name for an FQDN."
  (when (and left right)
    (let ((left (downcase left)) (right (downcase right)))
      (or (equal left right)
          (and (not (string-search "." left))
               (equal left (car (split-string right "\\."))))
          (and (not (string-search "." right))
               (equal right (car (split-string left "\\."))))))))

(defun t3-code--tramp-prefix-of (file)
  "Return the exact written TRAMP prefix of remote FILE, preserving hops."
  (when-let* ((localname (file-remote-p file 'localname)))
    (substring file 0 (- (length file) (length localname)))))

(defun t3-code-file-prefix (environment)
  "Return the TRAMP prefix of ENVIRONMENT's server files, or nil when local."
  (let ((override (assoc (t3-code-environment-endpoint environment) t3-code-file-prefixes))
        (host (t3-code-endpoint-host environment)))
    (cond (override (unless (string-empty-p (cdr override)) (cdr override)))
          ((t3-code--local-host-p host) nil)
          ((t3-code-environment-remote-prefix environment))
          (t (require 'tramp)
             (format "/%s:%s:" (or t3-code-tramp-default-method tramp-default-method)
                     host)))))

(defun t3-code-note-directory (environment directory)
  "Remember the TRAMP prefix of DIRECTORY when it reaches ENVIRONMENT's host."
  (when-let* (((file-remote-p directory))
              ((not (assoc (t3-code-environment-endpoint environment)
                           t3-code-file-prefixes)))
              ((t3-code--same-host-p (file-remote-p directory 'host)
                                     (t3-code-endpoint-host environment)))
              (prefix (t3-code--tramp-prefix-of directory)))
    (setf (t3-code-environment-remote-prefix environment) prefix)))

(defun t3-code-local-file (environment path)
  "Return server PATH of ENVIRONMENT as an Emacs file name, or nil."
  (when (and (stringp path) (file-name-absolute-p path) (not (file-remote-p path)))
    (concat (t3-code-file-prefix environment) path)))

(defun t3-code-directory-name (environment path)
  "Return server PATH of ENVIRONMENT as an Emacs directory name, or nil.
A local directory must exist; a remote one is not checked, which would
open a TRAMP connection.  Multi-hop TRAMP prefixes are preserved verbatim."
  (when-let* ((environment environment)
              (directory (t3-code-local-file environment path))
              ((or (file-remote-p directory) (file-directory-p directory))))
    ;; TRAMP's `file-name-as-directory' can normalize away explicit hop chains.
    (if (file-remote-p directory)
        (concat directory (unless (string-suffix-p "/" directory) "/"))
      (file-name-as-directory directory))))

(defun t3-code-expand-remote-relative (dir base-directory)
  "Expand relative or tilde DIR against BASE-DIRECTORY, preserving TRAMP hops."
  (if-let* ((prefix (t3-code--tramp-prefix-of base-directory))
            (localname (file-remote-p base-directory 'localname)))
      (let ((file-name-handler-alist nil))
        (file-name-as-directory
         (concat prefix (if (string-prefix-p "~/" dir)
                            dir
                          (expand-file-name dir localname)))))
    (file-name-as-directory (expand-file-name dir base-directory))))

(defun t3-code--same-remote-location-p (left right)
  "Whether remote names LEFT and RIGHT identify the same filesystem login.
The final transport method is independent of T3's environment selection.
Users, domains, ports and hop chains must still match."
  (require 'tramp)
  (let ((left (tramp-dissect-file-name left t))
        (right (tramp-dissect-file-name right t)))
    (and (t3-code--same-host-p (tramp-file-name-host left) (tramp-file-name-host right))
         (seq-every-p (lambda (field) (equal (funcall field left) (funcall field right)))
                      '(tramp-file-name-user tramp-file-name-domain
                        tramp-file-name-port tramp-file-name-hop)))))

(defun t3-code-server-path (environment file)
  "Return Emacs FILE as a path on ENVIRONMENT's server, or nil if elsewhere."
  (let ((prefix (t3-code-file-prefix environment))
        (file (let ((tramp-show-ad-hoc-proxies t)) (expand-file-name file))))
    (cond ((null prefix) (unless (file-remote-p file) file))
          ((and (file-remote-p file)
                (t3-code--same-remote-location-p file prefix))
           (file-local-name file)))))

;;;; Credentials and recovery

(defun t3-code-credential-rejected-p (fatal)
  "Whether bridge FATAL error means the server refused the credential.
Servers also refuse a bearer token while issuing a WebSocket ticket, which
the bridge reports as `websocket-ticket-failed'."
  (or (equal (plist-get fatal :code) "authentication-failed")
      (and (equal (plist-get fatal :code) "websocket-ticket-failed")
           (string-match-p "invalid_credential" (or (plist-get fatal :message) "")))))

(defun t3-code-auth-failed-p (environment)
  "Whether ENVIRONMENT last disconnected due to a rejected credential."
  (and environment
       (t3-code-credential-rejected-p (t3-code-environment-fatal-error environment))))

(defun t3-code--auth-source-spec (endpoint &optional lookup)
  "Return the `auth-source-search' host and port spec for ENDPOINT.
With LOOKUP, a loopback host also matches entries under its other names,
so an entry for 127.0.0.1 serves http://localhost:PORT."
  (let* ((url (url-generic-parse-url endpoint))
         (host (string-trim (or (url-host url) "") "\\[" "\\]")))
    (list :host (if (and lookup (member host t3-code--loopback-hosts))
                    (cons host (remove host t3-code--loopback-hosts))
                  host)
          :port (number-to-string (url-port url))
          :user t3-code-auth-source-user)))

(defun t3-code--netrc-read-token ()
  "Read one netrc token at point; return (VALUE START END) or nil."
  (skip-chars-forward " \t\r\n")
  (while (looking-at "#")
    (forward-line 1)
    (skip-chars-forward " \t\r\n"))
  (unless (eobp)
    (let ((start (point)))
      (if (eq (char-after) ?\")
          (progn
            (forward-char 1)
            (let ((chars nil))
              (while (and (not (eobp)) (not (eq (char-after) ?\")))
                (when (eq (char-after) ?\\)
                  (forward-char 1))
                (unless (eobp)
                  (push (char-after) chars)
                  (forward-char 1)))
              (when (eq (char-after) ?\") (forward-char 1))
              (list (apply #'string (nreverse chars)) start (point))))
        (skip-chars-forward "^ \t\r\n")
        (list (buffer-substring-no-properties start (point)) start (point))))))

(defun t3-code--netrc-quote (value)
  "Quote VALUE for netrc if it contains whitespace or quotes."
  (if (string-match-p "[ \t\r\n\"\\\\]" value)
      (concat "\"" (replace-regexp-in-string "[\\\\\"]" "\\\\\\&" value) "\"")
    value))

(defun t3-code--netrc-find-password-spans (hosts port user)
  "Return reverse list of (START . END) password spans matching HOSTS/PORT/USER."
  (let (entries current spans)
    (save-excursion
      (goto-char (point-min))
      (let (tok)
        (while (setq tok (t3-code--netrc-read-token))
          (let ((key (car tok)))
            (cond
             ((member key '("machine" "default"))
              (when current (push current entries))
              (let ((val (if (equal key "machine") (t3-code--netrc-read-token) nil)))
                (setq current (if val (list (cons "machine" val)) nil))))
             ((equal key "macdef")
              ;; Skip macro definition until blank line.
              (forward-line 1)
              (while (and (not (eobp)) (not (looking-at "^[ \t]*$")))
                (forward-line 1)))
             (t
              (when-let* ((val (t3-code--netrc-read-token)))
                (push (cons key val) current)))))))
      (when current (push current entries)))
    (dolist (entry entries)
      (let ((m (cadr (assoc "machine" entry)))
            (p (cadr (assoc "port" entry)))
            (u (cadr (assoc "login" entry)))
            (pw (cdr (assoc "password" entry))))
        (when (and pw (member m hosts) (equal p port) (equal u user))
          (push (cons (nth 1 pw) (nth 2 pw)) spans))))
    ;; Sort descending by start position so edits don't shift earlier spans.
    (sort spans (lambda (a b) (> (car a) (car b))))))

(defun t3-code--auth-source-replace-netrc (file host port user token)
  "Update matching netrc entry in FILE for HOST, PORT and USER with TOKEN.
Opens FILE via `find-file-noselect' so file-local variables (including
`epa-file-encrypt-to' for `.gpg' files) are preserved.
Return non-nil if an entry was updated."
  (when (and (stringp file) (file-readable-p file) (file-writable-p file))
    (let* ((hosts (if (member host t3-code--loopback-hosts)
                      t3-code--loopback-hosts
                    (list host)))
           (existing (find-buffer-visiting file))
           (buffer (or existing (find-file-noselect file t)))
           updated)
      (unwind-protect
          (with-current-buffer buffer
            (let ((spans (t3-code--netrc-find-password-spans hosts port user)))
              (when spans
                (let ((inhibit-read-only t)
                      (encoded (t3-code--netrc-quote token)))
                  (dolist (span spans)
                    (delete-region (car span) (cdr span))
                    (goto-char (car span))
                    (insert encoded)))
                (save-buffer)
                (setq updated t))))
        (when (and (not existing) (buffer-live-p buffer))
          (kill-buffer buffer)))
      updated)))

(defun t3-code--save-replaced-auth-source (endpoint token)
  "Persist bearer TOKEN for ENDPOINT in `auth-source', updating or creating it."
  (auth-source-forget-all-cached)
  (let* ((spec (t3-code--auth-source-spec endpoint))
         (host (plist-get spec :host))
         (port (plist-get spec :port))
         (user (plist-get spec :user))
         (updated (seq-some (lambda (source)
                              (let ((file (cond ((stringp source) source)
                                                ((and (listp source) (plist-get source :source))
                                                 (plist-get source :source)))))
                                (and file (t3-code--auth-source-replace-netrc
                                           file host port user token))))
                            auth-sources)))
    (cond
     (updated
      (message "Updated T3 bearer token in auth-source for %s:%s" host port))
     ((let* ((auth-source-creation-defaults (list (cons 'secret token)))
             (entry (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) token)))
                      (car (apply #'auth-source-search :max 1 :create t spec))))
             (save (plist-get entry :save-function)))
        (when save
          (funcall save)
          t)))
     (t
      (message "Connected to %s; update your auth-source entry for user %s to persist the new token"
               endpoint user)))))

(defun t3-code--queue-credential-save (environment save-fn)
  "Queue SAVE-FN to run if ENVIRONMENT's next connection generation succeeds."
  (puthash (t3-code-environment-id environment)
           (cons (1+ (t3-code-environment-generation environment)) save-fn)
           t3-code--pending-credential-saves))

(defun t3-code--auth-source-credential (environment &optional force-prompt)
  "Return a bearer credential for ENVIRONMENT from `auth-source'.
When FORCE-PROMPT is non-nil, ignore stored entries and prompt for a fresh
bearer token, updating or saving to `auth-source' once accepted."
  (let* ((endpoint (t3-code-environment-endpoint environment))
         (spec (t3-code--auth-source-spec endpoint)))
    (if force-prompt
        (let ((token (read-passwd
                      (format "New T3 bearer token for %s:%s (t3 auth session issue --token-only): "
                              (plist-get spec :host) (plist-get spec :port)))))
          (when (string-empty-p token)
            (user-error "T3 token cannot be empty"))
          (t3-code--queue-credential-save
           environment
           (lambda () (t3-code--save-replaced-auth-source endpoint token)))
          (cons 'bearer token))
      (let* ((found (car (apply #'auth-source-search :max 1 :require '(:secret)
                                (t3-code--auth-source-spec endpoint t))))
             (entry (or found
                        (let ((auth-source-creation-prompts
                               '((secret . "T3 bearer token for %h:%p (t3 auth session issue --token-only): "))))
                          (car (apply #'auth-source-search :max 1 :create t spec)))))
             (secret (plist-get entry :secret))
             (token (if (functionp secret) (funcall secret) secret)))
        (unless (and (stringp token) (not (string-empty-p token)))
          (user-error "T3 token cannot be empty"))
        (if found
            (remhash (t3-code-environment-id environment) t3-code--pending-credential-saves)
          (when-let* ((save (plist-get entry :save-function)))
            (t3-code--queue-credential-save environment save)))
        (cons 'bearer token)))))

(defun t3-code--credential-state-changed (environment)
  "Save a newly entered credential once ENVIRONMENT is ready.
Only acts on a pending save matching ENVIRONMENT's current generation, so
disconnecting an old bridge during restart never drops the new save.
Saves are deferred out of process filters via `run-at-time'."
  (let* ((id (t3-code-environment-id environment))
         (gen (t3-code-environment-generation environment))
         (entry (gethash id t3-code--pending-credential-saves)))
    (pcase (t3-code-environment-state environment)
      ('ready
       (when (and entry (= (car entry) gen))
         (remhash id t3-code--pending-credential-saves)
         (run-at-time 0 nil (cdr entry))))
      ('disconnected
       (when (and entry (= (car entry) gen))
         (remhash id t3-code--pending-credential-saves))
       (when (t3-code-auth-failed-p environment)
         (if (t3-code-environment-parent environment)
             (message "Remote %s rejected its shared credential; update it in T3 Connections on the primary server"
                      (t3-code-environment-display-name environment))
           (when (eq t3-code-token 'auth-source)
             (auth-source-forget-all-cached))
           (message "T3 rejected the credential for %s; use C-u g or M-x t3-code-reconnect-with-token to enter a new token"
                    (t3-code-environment-endpoint environment))))))))

(defun t3-code--configured-credential (&optional environment force-prompt)
  "Resolve the configured credential for ENVIRONMENT's new bridge process.
When FORCE-PROMPT is non-nil, prompt for a fresh bearer token even when a
cached or configured token exists."
  (cond
   ((eq force-prompt 'pairing)
    (let ((token (read-passwd "T3 pairing token: ")))
      (when (string-empty-p token) (user-error "T3 token cannot be empty"))
      (cons 'pairing token)))
   ((and force-prompt (eq t3-code-token 'auth-source) environment)
    (t3-code--auth-source-credential environment t))
   (force-prompt
    (let ((token (read-passwd "New T3 bearer token: ")))
      (when (string-empty-p token) (user-error "T3 token cannot be empty"))
      (cons 'bearer token)))
   (t
    (pcase t3-code-token
      ('nil nil)
      ('auth-source
       (if environment
           (t3-code--auth-source-credential environment)
         (user-error "auth-source credentials need an environment")))
      (_
       (let ((token (if (eq t3-code-token 'ask)
                        (read-passwd "T3 bearer token: ")
                      t3-code-token)))
         (unless (and (stringp token) (not (string-empty-p token)))
           (user-error "T3 token cannot be empty"))
         (cons 'bearer token)))))))

;;;; Protocol transport

(defun t3-code--next-id (environment prefix)
  "Return a stable next ID in ENVIRONMENT with PREFIX."
  (format "%s-%d" prefix (cl-incf (t3-code-environment-next-id environment))))

(defun t3-code--bounded-enqueue (queue value)
  "Append VALUE to QUEUE or signal when the bounded queue is full."
  (when (>= (length queue) t3-code-max-queued-records)
    (error "T3 bridge outbound queue is full"))
  (append queue (list value)))

(defun t3-code--send-now (environment object)
  "Send OBJECT immediately to ENVIRONMENT's live process."
  (let ((process (t3-code-environment-process environment)))
    (unless (process-live-p process)
      (error "T3 bridge is not running"))
    (process-send-string
     process (t3-code--json-line
              (if (t3-code-environment-parent environment)
                  (list :kind "environment.send"
                        :environmentId (t3-code-environment-id environment)
                        :message object)
                object)))))

(defun t3-code--send (environment object)
  "Send OBJECT when ENVIRONMENT is ready, preserving FIFO order."
  (if (eq (t3-code-environment-state environment) 'ready)
      (t3-code--send-now environment object)
    (setf (t3-code-environment-outbound-queue environment)
          (t3-code--bounded-enqueue
           (t3-code-environment-outbound-queue environment) object))))

(defun t3-code--flush-outbound (environment)
  "Send queued records for ENVIRONMENT."
  (let ((queue (t3-code-environment-outbound-queue environment)))
    (setf (t3-code-environment-outbound-queue environment) nil)
    (dolist (object queue)
      (t3-code--send-now environment object))))

(defun t3-code--stderr-excerpt (process)
  "Return a bounded stderr excerpt for PROCESS."
  (when-let* ((buffer (process-get process 't3-code-stderr-buffer))
              ((buffer-live-p buffer))
              (text (string-trim-right
                     (with-current-buffer buffer
                       (buffer-substring-no-properties (point-min) (point-max)))))
              ((not (string-empty-p text))))
    (if (<= (length text) t3-code-stderr-max-chars)
        text
      (let* ((head (/ t3-code-stderr-max-chars 2))
             (tail (- t3-code-stderr-max-chars head)))
        (concat (substring text 0 head)
                "\n… [stderr truncated] …\n"
                (substring text (- (length text) tail)))))))

(defun t3-code--stderr-filter (process output)
  "Retain bounded head and tail diagnostic OUTPUT for stderr PROCESS."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let ((inhibit-read-only t)
            (limit (* 2 t3-code-stderr-max-chars)))
        (goto-char (point-max))
        (insert output)
        (when (> (buffer-size) limit)
          (delete-region (+ (point-min) t3-code-stderr-max-chars)
                         (- (point-max) t3-code-stderr-max-chars)))))))

(defun t3-code--cleanup-stderr (process)
  "Dispose of PROCESS's private stderr buffer."
  (when-let* ((buffer (process-get process 't3-code-stderr-buffer)))
    (process-put process 't3-code-stderr-buffer nil)
    (when (buffer-live-p buffer)
      (when-let* ((stderr-process (get-buffer-process buffer)))
        (set-process-query-on-exit-flag stderr-process nil)
        (delete-process stderr-process))
      (kill-buffer buffer))))

(defun t3-code--fail-pending (environment error-object)
  "Complete all pending ENVIRONMENT requests with ERROR-OBJECT."
  (let ((pending (t3-code-environment-pending environment)) callbacks)
    (maphash (lambda (_id callback) (push callback callbacks)) pending)
    (clrhash pending)
    (dolist (callback callbacks)
      (condition-case error
          (funcall callback nil error-object)
        (error
         (t3-code--diagnose environment "Exit callback failed: %s"
                            (error-message-string error)))))))

(defun t3-code--process-sentinel (process event)
  "Handle PROCESS state change EVENT."
  (unless (process-live-p process)
    (let* ((environment (process-get process 't3-code-environment))
           (stderr (t3-code--stderr-excerpt process))
           (error-object (list :code "bridge-exit"
                               :message (format "Bridge exited: %s"
                                                (string-trim event))
                               :exitCode (process-exit-status process)
                               :stderr stderr)))
      (when (eq process (t3-code-environment-process environment))
        (setf (t3-code-environment-process environment) nil
              (t3-code-environment-outbound-queue environment) nil
              (t3-code-environment-exit-error environment) error-object)
        (t3-code--fail-pending environment error-object)
        (t3-code--set-state environment 'disconnected))
      (t3-code--cleanup-stderr process))))

(defun t3-code--process-filter (process output)
  "Decode NDJSON OUTPUT from bridge PROCESS."
  (let* ((environment (process-get process 't3-code-environment))
         (chunks (process-get process 't3-code-partial-output-chunks))
         (result (t3-code--accumulate-line-chunks chunks output)))
    (if (not (eq process (t3-code-environment-process environment)))
        (t3-code--diagnose environment "Ignored output from stale bridge process")
      (process-put process 't3-code-partial-output-chunks (cdr result))
      (process-put process 't3-code-partial-output-bytes
                   (if (string-search "\n" output)
                       (if (cdr result) (string-bytes (cadr result)) 0)
                     (+ (or (process-get process 't3-code-partial-output-bytes)
                            (cl-loop for chunk in chunks sum (string-bytes chunk)))
                        (string-bytes output))))
      (when (> (process-get process 't3-code-partial-output-bytes)
               t3-code-max-line-bytes)
        (t3-code--diagnose environment "Rejected oversized partial bridge line")
        (delete-process process))
      (dolist (line (car result))
        (cond
         ((> (string-bytes line) t3-code-max-line-bytes)
          (t3-code--diagnose environment "Rejected oversized bridge line (%d bytes)"
                             (string-bytes line))
          (delete-process process))
         (t
          (if-let* ((message (t3-code--json-parse line)))
              (condition-case error
                  (t3-code--dispatch environment message)
                (error
                 (t3-code--diagnose environment "Dispatch error: %s"
                                    (error-message-string error))
                 (when (equal (plist-get message :kind) "ready")
                   (delete-process process))))
            (t3-code--diagnose environment "Malformed bridge JSON: %.200s" line))))))))

(defun t3-code--dispatch (environment message)
  "Dispatch one normalized bridge MESSAGE for ENVIRONMENT."
  (pcase (plist-get message :kind)
    ("environment.message"
     (let ((child (gethash (plist-get message :environmentId) t3-code--environments)))
       (if (and child
                (eq (t3-code-environment-parent child) environment)
                (process-live-p (t3-code-environment-process child))
                (equal (plist-get message :generation)
                       (t3-code-environment-generation child)))
           (t3-code--dispatch child (plist-get message :message))
         (t3-code--diagnose environment "Ignored stale or unknown environment message"))))
    ("ready" (t3-code--handle-ready environment message))
    ("response" (t3-code--handle-response environment message))
    ((or "snapshot" "event" "synchronized")
     (t3-code--handle-subscription-message environment message))
    ("state"
     (let ((phase (plist-get message :phase)))
       (if (member phase t3-code--connection-phases)
           (progn
             (when (plist-get message :message)
               (t3-code--diagnose environment "Bridge state %s: %s%s"
                                  phase (plist-get message :message)
                                  (if-let* ((retry (plist-get message :retryAt)))
                                      (format " (retry at %s)" retry)
                                    "")))
             (t3-code--set-state environment (intern phase)))
         (t3-code--diagnose environment "Unknown bridge state phase: %S" phase))))
    ("fatal"
     (setf (t3-code-environment-fatal-error environment)
           (list :code (plist-get message :code)
                 :message (plist-get message :message)))
     (t3-code--diagnose environment "Bridge fatal%s: %s%s"
                        (if-let* ((code (plist-get message :code)))
                            (format " [%s]" code) "")
                        (or (plist-get message :message) "unknown error")
                        (if-let* ((stderr (plist-get message :stderrExcerpt)))
                            (format "\n%s" (substring stderr 0
                                                       (min (length stderr)
                                                            t3-code-stderr-max-chars)))
                          ""))
     (if (t3-code-environment-parent environment)
         (progn
           (setf (t3-code-environment-process environment) nil
                 (t3-code-environment-outbound-queue environment) nil)
           (t3-code--fail-pending environment (t3-code-environment-fatal-error environment))
           (t3-code--set-state environment 'disconnected))
       (when-let* ((process (t3-code-environment-process environment)))
         (delete-process process))))
    (_ (t3-code--diagnose environment "Unknown bridge message kind: %S"
                           (plist-get message :kind)))))

(defun t3-code--stream-capability-key (stream)
  "Return the advertised capability key for normalized STREAM."
  (pcase stream
    ("shell" :shell)
    ("thread" :threads)
    (_ (intern (concat ":" stream)))))

(defun t3-code--handle-ready (environment message)
  "Validate ready MESSAGE and activate ENVIRONMENT."
  (unless (= (or (plist-get message :protocolVersion) -1)
             t3-code-protocol-version)
    (error "Unsupported t3e protocol version: %S"
           (plist-get message :protocolVersion)))
  (unless (equal (plist-get message :environmentId)
                 (t3-code-environment-id environment))
    (error "Bridge environment mismatch"))
  (dolist (field '(:bridgeVersion :pinnedT3Version :serverVersion))
    (unless (stringp (plist-get message field))
      (error "Bridge ready message lacks required %s" field)))
  (unless (plist-member message :capabilities)
    (error "Bridge ready message lacks required capabilities"))
  (setf (t3-code-environment-bridge-version environment)
        (plist-get message :bridgeVersion)
        (t3-code-environment-pinned-t3-version environment)
        (plist-get message :pinnedT3Version)
        (t3-code-environment-server-version environment)
        (plist-get message :serverVersion)
        (t3-code-environment-capabilities environment)
        (plist-get message :capabilities))
  (let ((capabilities (t3-code-environment-capabilities environment)))
    (setf (t3-code-environment-outbound-queue environment)
          (seq-filter
           (lambda (record)
             (let* ((stream (and (equal (plist-get record :kind) "subscribe")
                                 (plist-get record :stream)))
                    (unsupported
                     (and stream
                          (not (eq (plist-get capabilities
                                              (t3-code--stream-capability-key stream))
                                   t)))))
               (when unsupported
                 (t3-code--diagnose environment
                                    "Server does not advertise %s capability" stream))
               (not unsupported)))
           (t3-code-environment-outbound-queue environment))))
  ;; Flush pre-ready records before running ready hooks so hook-initiated
  ;; sends cannot overtake queued subscriptions or requests.
  (setf (t3-code-environment-state environment) 'ready)
  (t3-code--flush-outbound environment)
  (t3-code--credential-state-changed environment)
  (run-hook-with-args 't3-code-environment-state-hook environment))

(defun t3-code--handle-response (environment message)
  "Correlate response MESSAGE in ENVIRONMENT."
  (let* ((id (plist-get message :id))
         (pending (t3-code-environment-pending environment))
         (callback (and id (gethash id pending))))
    (if callback
        (progn
          (remhash id pending)
          (funcall callback (plist-get message :result)
                   (plist-get message :error)))
      (t3-code--diagnose environment "Response for unknown request: %S" id))))

;;;; Single-owner subscriptions

(defun t3-code--subscription-record (subscription &optional without-resume)
  "Build a subscribe record for SUBSCRIPTION.
Omit resume state when WITHOUT-RESUME is non-nil."
  (append (list :kind "subscribe"
                :subscriptionId (t3-code-subscription-id subscription)
                :stream (t3-code-subscription-kind subscription)
                :identity (t3-code-subscription-identity subscription))
          (when (and (not without-resume)
                     (t3-code-subscription-sequence subscription))
            (list :resumeSequence (t3-code-subscription-sequence subscription)))))

(defun t3-code--resubscribe (environment subscription)
  "Ask ENVIRONMENT's bridge for a fresh snapshot of SUBSCRIPTION.
Events are ignored until it arrives; a watchdog asks again if it does not."
  (setf (t3-code-subscription-sequence subscription) nil
        (t3-code-subscription-synchronized subscription) 'refreshing)
  (t3-code--send-now environment
                     (list :kind "unsubscribe"
                           :subscriptionId (t3-code-subscription-id subscription)))
  (t3-code--send-now environment (t3-code--subscription-record subscription t))
  (t3-code--watch-refresh environment subscription
                          (t3-code-environment-process environment)))

(defun t3-code--watch-refresh (environment subscription process)
  "Resubscribe SUBSCRIPTION if it is still refreshing after a timeout.
PROCESS is the bridge the request went to; a restarted bridge resubscribes
on its own, and a released subscription needs nothing."
  (run-at-time
   t3-code-refresh-timeout nil
   (lambda ()
     (when (and (eq (t3-code-subscription-synchronized subscription) 'refreshing)
                (eq subscription (gethash (t3-code-subscription-id subscription)
                                          (t3-code-environment-subscriptions environment)))
                (eq process (t3-code-environment-process environment))
                (process-live-p process))
       (if (eq (t3-code-environment-state environment) 'ready)
           (progn
             (t3-code--diagnose environment "No snapshot for %s after %ss; resubscribing"
                                (t3-code-subscription-id subscription)
                                t3-code-refresh-timeout)
             (t3-code--resubscribe environment subscription))
         ;; The bridge is reconnecting; it resubscribes when ready.
         (t3-code--watch-refresh environment subscription process))))))

(defun t3-code--repair-subscription (environment subscription)
  "Request an authoritative replacement snapshot for SUBSCRIPTION."
  (t3-code--set-state environment 'repairing)
  (t3-code--resubscribe environment subscription))

(defun t3-code--handle-subscription-message (environment message)
  "Apply normalized subscription MESSAGE in ENVIRONMENT."
  (let* ((id (plist-get message :subscriptionId))
         (subscription (gethash id (t3-code-environment-subscriptions environment)))
         (generation (plist-get message :generation))
         (sequence (plist-get message :sequence))
         (kind (plist-get message :kind)))
    (cond
     ((null subscription)
      (t3-code--diagnose environment "Message for unknown subscription: %S" id))
     ((not (= (or generation -1) (t3-code-environment-generation environment)))
      (t3-code--diagnose environment "Ignored stale generation %S for %s" generation id))
     ((and (eq (t3-code-subscription-synchronized subscription) 'refreshing)
           (not (equal kind "snapshot")))
      nil)
     ((and (equal kind "event") sequence
           (t3-code-subscription-sequence subscription)
           (<= sequence (t3-code-subscription-sequence subscription)))
      nil)
     ((and (equal kind "event") sequence
           (t3-code-subscription-sequence subscription)
           (> sequence (1+ (t3-code-subscription-sequence subscription))))
      (t3-code--diagnose environment "Sequence gap for %s: expected %d, got %d"
                         id (1+ (t3-code-subscription-sequence subscription)) sequence)
      (t3-code--repair-subscription environment subscription))
     (t
      (when (equal kind "snapshot")
        (setf (t3-code-subscription-synchronized subscription) nil))
      (when sequence
        (setf (t3-code-subscription-sequence subscription)
              (if (equal kind "snapshot") sequence
                (max sequence (or (t3-code-subscription-sequence subscription) sequence)))))
      (setf (t3-code-subscription-generation subscription) generation)
      (when (equal kind "synchronized")
        (setf (t3-code-subscription-synchronized subscription) t)
        (when (eq (t3-code-environment-state environment) 'repairing)
          (t3-code--set-state environment 'ready)))
      (when-let* ((callback (t3-code-subscription-callback subscription)))
        (condition-case error
            (funcall callback message)
          (error
           (t3-code--diagnose environment "Subscription callback failed: %s"
                              (error-message-string error)))))))))

;;;; Lifecycle & RPC

(defun t3-code--connect-through (environment)
  "Attach ENVIRONMENT through its parent without exposing a bearer token."
  (let* ((parent (t3-code-environment-parent environment))
         (process (t3-code-environment-process parent)))
    (unless (and (process-live-p process)
                 (eq (t3-code-environment-state parent) 'ready))
      (user-error "The catalog connection is not ready"))
    (setf (t3-code-environment-process environment) process
          (t3-code-environment-generation environment)
          (1+ (t3-code-environment-generation environment))
          (t3-code-environment-fatal-error environment) nil
          (t3-code-environment-exit-error environment) nil)
    (t3-code--set-state environment 'connecting)
    (let ((generation (t3-code-environment-generation environment)))
      (t3-code-request
       parent "environment.attach"
       (list :environmentId (t3-code-environment-catalog-id environment)
             :clientEnvironmentId (t3-code-environment-id environment)
             :generation generation)
       (lambda (_result error)
         (when (and error (= generation (t3-code-environment-generation environment))
                    (eq process (t3-code-environment-process environment)))
           (t3-code--dispatch environment
                              (append (list :kind "fatal") error)))))))
  environment)

(defun t3-code-connect (environment &optional credential)
  "Start ENVIRONMENT's bridge and initiate the protocol handshake.
CREDENTIAL, when non-nil, is (TYPE . TOKEN), where TYPE is `pairing' or
`bearer'.  Only the bridge process inherits it; no token is retained."
  (unless (process-live-p (t3-code-environment-process environment))
    (if (t3-code-environment-parent environment)
        (t3-code--connect-through environment)
      (unless (and (listp t3-code-bridge-command) t3-code-bridge-command)
        (user-error "`t3-code-bridge-command' is not configured"))
      (let* ((default-directory (t3-code-environment-directory environment))
             (_ (when (file-remote-p default-directory)
                  (user-error "SSH/TRAMP environments are not implemented yet")))
             (command t3-code-bridge-command)
             (stderr-buffer (generate-new-buffer " *t3-code-stderr*"))
             process)
        (condition-case error
            (progn
              (setq process
                    (let ((process-environment
                           (if credential
                               (append (if (eq (car credential) 'bearer)
                                           (list (concat "T3_CLIENT_ACCESS_TOKEN="
                                                         (cdr credential))
                                                 "T3_CLIENT_PAIRING_TOKEN=")
                                         (list "T3_CLIENT_ACCESS_TOKEN="
                                               (concat "T3_CLIENT_PAIRING_TOKEN="
                                                       (cdr credential))))
                                       process-environment)
                             process-environment)))
                      (make-process :name (format "t3e:%s" (t3-code-environment-id environment))
                                    :command command :connection-type 'pipe :noquery t
                                    :file-handler t :stderr stderr-buffer
                                    :filter #'t3-code--process-filter
                                    :sentinel #'t3-code--process-sentinel)))
              (process-put process 't3-code-environment environment)
              (process-put process 't3-code-stderr-buffer stderr-buffer)
              (when-let* ((stderr-process (get-buffer-process stderr-buffer)))
                (set-process-query-on-exit-flag stderr-process nil)
                (set-process-filter stderr-process #'t3-code--stderr-filter))
              (setf (t3-code-environment-process environment) process
                    (t3-code-environment-generation environment)
                    (1+ (t3-code-environment-generation environment))
                    (t3-code-environment-exit-error environment) nil
                    (t3-code-environment-fatal-error environment) nil)
              (t3-code--set-state environment 'connecting)
              (t3-code--send-now
               environment
               (list :kind "hello" :protocolVersion t3-code-protocol-version
                     :client (list :name "t3-code.el" :version "0.2.0")
                     :environment
                     (list :id (t3-code-environment-id environment)
                           :endpoint (t3-code-environment-endpoint environment)
                           :generation (t3-code-environment-generation environment)))))
          (error
           (when (buffer-live-p stderr-buffer) (kill-buffer stderr-buffer))
           (signal (car error) (cdr error)))))))
  environment)

(defun t3-code-disconnect (environment)
  "Explicitly disconnect ENVIRONMENT and discard queued outbound work."
  (setf (t3-code-environment-outbound-queue environment) nil)
  (if-let* ((parent (t3-code-environment-parent environment)))
      (progn
        (when (process-live-p (t3-code-environment-process parent))
          (t3-code-request parent "environment.detach"
                           (list :clientEnvironmentId (t3-code-environment-id environment))
                           #'ignore))
        (setf (t3-code-environment-process environment) nil)
        (t3-code--fail-pending environment '(:code "disconnected" :message "Environment disconnected"))
        (t3-code--set-state environment 'disconnected))
    (when-let* ((process (t3-code-environment-process environment)))
      (delete-process process)))
  environment)

(defun t3-code-restart (environment &optional credential)
  "Restart ENVIRONMENT and resume its subscriptions by sequence.
Pass CREDENTIAL only to the new bridge process, as in `t3-code-connect'."
  (t3-code-disconnect environment)
  (t3-code-connect environment credential)
  (maphash (lambda (_id subscription)
             (t3-code--send environment
                            (t3-code--subscription-record subscription)))
           (t3-code-environment-subscriptions environment))
  environment)

(defun t3-code-mark-disconnected (environment error-object)
  "Mark child ENVIRONMENT disconnected with ERROR-OBJECT and fail pending RPCs."
  (setf (t3-code-environment-process environment) nil
        (t3-code-environment-outbound-queue environment) nil)
  (t3-code--fail-pending environment error-object)
  (t3-code--set-state environment 'disconnected))

(defun t3-code-reconnect (environment &optional prompt-token)
  "Restart ENVIRONMENT using configured credentials or prompting for a new one.
When PROMPT-TOKEN is non-nil (or ENVIRONMENT last failed authentication),
prompt for a fresh token instead of reusing a rejected stored credential.
On a child environment whose parent bridge is down, reconnect the parent."
  (let ((parent (t3-code-environment-parent environment)))
    (cond
     ((and parent
           (not (and (process-live-p (t3-code-environment-process parent))
                     (eq (t3-code-environment-state parent) 'ready))))
      (t3-code-reconnect parent prompt-token))
     ((and parent prompt-token)
      (user-error "Remote %s uses credentials shared by the primary server; update it in T3 Connections or reconnect the primary server"
                  (t3-code-environment-display-name environment)))
     (t
      (let ((credential
             (unless parent
               (t3-code--configured-credential
                environment (or prompt-token (t3-code-auth-failed-p environment))))))
        (t3-code-restart environment credential))))))

(defun t3-code-request (environment operation input callback)
  "Call semantic OPERATION with INPUT in ENVIRONMENT.
CALLBACK receives (RESULT ERROR).  Mutations are not retried by this layer."
  (let ((id (t3-code--next-id environment "request")))
    (puthash id callback (t3-code-environment-pending environment))
    (t3-code--send environment
                   (list :kind "request" :id id :operation operation :input input))
    id))

(defun t3-code-capability-p (environment capability)
  "Whether ENVIRONMENT's bridge advertises CAPABILITY (a keyword)."
  (and environment
       (eq (plist-get (t3-code-environment-capabilities environment) capability) t)))

(defun t3-code-send-command (environment command &optional callback)
  "Dispatch allowlisted thread COMMAND plist in ENVIRONMENT.
COMMAND gains a fresh :commandId.  CALLBACK receives (RESULT ERROR)."
  (unless (t3-code-capability-p environment :threadLifecycle)
    (user-error "Connected bridge does not support thread commands"))
  (t3-code-request environment "thread.command"
                   (list :command (append command
                                          (list :commandId (t3-code-new-id "emacs-"))))
                   (or callback
                       (lambda (_result error)
                         (when error
                           (message "T3 %s failed: %s" (plist-get command :type)
                                    (or (plist-get error :message) error)))))))

(defun t3-code-request-sync (environment operation input &optional timeout)
  "Call OPERATION with INPUT in ENVIRONMENT and wait up to TIMEOUT seconds.
Return the result, or signal a `user-error' on failure or timeout.  Only for
short reads such as completion candidates; mutations stay asynchronous.
Cancels the in-flight request if interrupted by `C-g' or `while-no-input'."
  (let* ((done nil) result failure
         (id (t3-code-request environment operation input
                              (lambda (value error)
                                (setq result value failure error done t))))
         (deadline (+ (float-time) (or timeout 3))))
    (unwind-protect
        (while (and (not done) (< (float-time) deadline))
          (accept-process-output nil 0.02))
      (unless done
        (t3-code-cancel-request environment id)))
    (unless done
      (user-error "T3 %s timed out" operation))
    (when failure
      (user-error "T3 %s failed: %s" operation (or (plist-get failure :message) failure)))
    result))

(defun t3-code-new-id (&optional prefix)
  "Return a fresh random identifier, optionally starting with PREFIX.
Used for client-supplied command, message and thread IDs."
  (let ((hex (secure-hash 'sha256 (format "%s:%s:%s" (emacs-pid) (float-time) (random)))))
    (concat (or prefix "")
            (format "%s-%s-4%s-%s-%s"
                    (substring hex 0 8) (substring hex 8 12) (substring hex 13 16)
                    (substring hex 16 20) (substring hex 20 32)))))

(defun t3-code-cancel-request (environment id)
  "Cancel pending request ID in ENVIRONMENT."
  (when (remhash id (t3-code-environment-pending environment))
    (t3-code--send environment (list :kind "cancel" :id id))))

(defun t3-code-subscribe (environment kind identity callback)
  "Subscribe to KIND stream for IDENTITY in ENVIRONMENT with CALLBACK.
CALLBACK receives snapshot, event, and synchronized protocol records.
Each (KIND IDENTITY) stream has a single owner callback."
  (when (and (eq (t3-code-environment-state environment) 'ready)
             (not (eq (plist-get (t3-code-environment-capabilities environment)
                                 (t3-code--stream-capability-key kind))
                      t)))
    (user-error "Connected server does not advertise %s capability" kind))
  (let* ((key (format "%s:%s" kind (json-serialize identity)))
         (subscriptions (t3-code-environment-subscriptions environment))
         (existing (gethash key subscriptions))
         (subscription (or existing
                           (t3-code-subscription-create
                            :id key :kind kind :identity identity))))
    (when (and existing
               (t3-code-subscription-callback existing)
               (not (eq (t3-code-subscription-callback existing) callback)))
      (error "T3 stream %s already has an active subscriber" key))
    (setf (t3-code-subscription-callback subscription) callback)
    (unless existing
      (puthash key subscription subscriptions)
      (t3-code--send environment (t3-code--subscription-record subscription)))
    subscription))

(defun t3-code-refresh-subscription (environment subscription)
  "Reload SUBSCRIPTION from an authoritative snapshot.
Keep ENVIRONMENT's bridge connection alive."
  (unless (eq (t3-code-environment-state environment) 'ready)
    (user-error "T3 environment is not ready"))
  (let ((id (t3-code-subscription-id subscription)))
    (unless (eq subscription (gethash id (t3-code-environment-subscriptions environment)))
      (user-error "T3 subscription is no longer active"))
    (t3-code--resubscribe environment subscription)))

(defun t3-code-unsubscribe (environment subscription)
  "Release SUBSCRIPTION from ENVIRONMENT."
  (when subscription
    (let* ((id (t3-code-subscription-id subscription))
           (subscriptions (t3-code-environment-subscriptions environment)))
      (when (eq subscription (gethash id subscriptions))
        (remhash id subscriptions)
        (setf (t3-code-subscription-callback subscription) nil)
        (t3-code--send environment
                       (list :kind "unsubscribe" :subscriptionId id))))))

(provide 't3-code-core)
;;; t3-code-core.el ends here
