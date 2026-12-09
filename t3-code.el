;;; t3-code.el --- Emacs client for T3 Code  -*- lexical-binding: t; -*-

;; Author: Arthur Heymans
;; URL: https://github.com/ArthurHeymans/emacs-t3-code
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (transient "0.4.0"))
;; Keywords: tools, processes

;;; Commentary:

;; Entry points for an Emacs client of T3 Code.  `t3-code' opens the current
;; project's conversation (a chat buffer above an input buffer); the ledger,
;; switcher, resume and search commands reach every other thread.

;;; Code:

(require 'project)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 't3-code-core)
(require 't3-code-store)
(require 't3-code-thread)
(require 't3-code-ledger)

(defcustom t3-code-default-endpoint "http://127.0.0.1:3773"
  "Default T3 server HTTP endpoint."
  :type 'string
  :group 't3-code)

(defcustom t3-code-new-thread-workspace 'ask
  "Where \\[t3-code-new-thread] starts a thread.
`ask' prompts, `root' uses the project checkout and `worktree' creates a
new worktree from the current branch."
  :type '(choice (const ask) (const root) (const worktree))
  :group 't3-code)

;;;; Environment selection

(defun t3-code--environment (&optional endpoint)
  "Return the connected environment for ENDPOINT, connecting if needed."
  (let* ((endpoint (or endpoint t3-code-default-endpoint))
         (environment (t3-code-get-environment endpoint endpoint
                                               (t3-code-bridge-directory))))
    (t3-code-note-directory environment default-directory)
    (unless (process-live-p (t3-code-environment-process environment))
      (t3-code-reconnect environment))
    (let ((selected (t3-code-store-environment-for-directory environment default-directory)))
      (when (and (t3-code-environment-parent selected)
                 (eq (t3-code-environment-state environment) 'ready)
                 (not (process-live-p (t3-code-environment-process selected))))
        (t3-code-reconnect selected))
      (t3-code-store-ensure-shell selected))))

(defun t3-code--current-environment ()
  "Return the environment of the current T3 buffer, or the default one."
  (or (t3-code-thread-current-environment)
      (and (derived-mode-p 't3-code-ledger-mode)
           (t3-code-ledger-environment-at-point))
      (t3-code--environment)))

;;;; Thread ranking & project resolution

(defun t3-code--rank (environment thread)
  "Sort key for THREAD in ENVIRONMENT: working, unseen, then most recent."
  (list (if (t3-code-store-working-p thread) 0 1)
        (if (t3-code-store-thread-unread-p environment thread) 0 1)
        (plist-get thread :updatedAt)))

(defun t3-code--rank< (environment a b)
  "Whether thread A ranks before thread B in ENVIRONMENT."
  (let ((ka (t3-code--rank environment a))
        (kb (t3-code--rank environment b)))
    (or (< (nth 0 ka) (nth 0 kb))
        (and (= (nth 0 ka) (nth 0 kb))
             (or (< (nth 1 ka) (nth 1 kb))
                 (and (= (nth 1 ka) (nth 1 kb))
                      (string> (or (nth 2 ka) "") (or (nth 2 kb) ""))))))))

(defun t3-code--project-thread (environment project directory)
  "Return the best active top-level thread of PROJECT for DIRECTORY."
  (let* ((threads (seq-filter (lambda (thread)
                                (and (not (eq (plist-get thread :settled) t))
                                     (not (equal (plist-get thread :relationshipToParent)
                                                 "subagent"))))
                              (plist-get project :threads)))
         (local (seq-filter (lambda (thread)
                              (and (not (equal (plist-get thread :path)
                                               (plist-get project :root)))
                                   (t3-code-store-path-within-p directory
                                                                (plist-get thread :path))))
                            threads)))
    (car (sort (copy-sequence (or local threads))
               (lambda (a b) (t3-code--rank< environment a b))))))

(defun t3-code--project-root (directory)
  "Return the innermost Emacs project or repository root for DIRECTORY.
Recognize Jujutsu repositories even without a `project.el' backend."
  (car (sort (delete-dups
              (mapcar (lambda (root) (file-name-as-directory (expand-file-name root)))
                      (delq nil (list (when-let* ((project (project-current nil directory)))
                                        (project-root project))
                                      (locate-dominating-file directory ".jj")
                                      (locate-dominating-file directory ".git")))))
             (lambda (a b) (> (length a) (length b))))))

(defun t3-code--current-project (environment)
  "Return the project of the current buffer in ENVIRONMENT, if known."
  (or (when-let* ((thread (t3-code-thread-current-thread))
                  (project-id (plist-get thread :projectId)))
        (t3-code-store-find-project environment project-id))
      (when-let* ((thread-id (t3-code-thread-current-id)))
        (car (t3-code-store-find-thread environment thread-id)))
      (when-let* ((directory (t3-code-server-path environment default-directory)))
        (t3-code-store-project-for-directory
         environment directory
         (when-let* ((root (t3-code--project-root default-directory)))
           (t3-code-server-path environment root))))))

(defun t3-code--start-project-thread (environment project directory)
  "Open a new-thread composer for PROJECT in ENVIRONMENT at DIRECTORY.
Use a fresh buffer so asynchronous callbacks cannot inherit another chat."
  (with-temp-buffer
    (setq default-directory (t3-code-local-file environment directory))
    (t3-code-new-thread nil project environment)))

(defun t3-code--offer-registration (environment root)
  "Offer to register server-side ROOT in ENVIRONMENT and start a thread."
  (cond
   ((not (and (t3-code-capability-p environment :projectRegistration)
              (t3-code-capability-p environment :threadLifecycle)))
    (t3-code-ledger-open-buffer environment)
    (message "Project %s is not registered; update the T3 bridge to register it from Emacs"
             root))
   ((not (y-or-n-p (format "Register %s as a T3 project? " root)))
    (t3-code-ledger-open-buffer environment))
   (t
    (t3-code-request
     environment "project.create"
     (list :commandId (t3-code-new-id) :projectId (t3-code-new-id)
           :title (file-name-nondirectory (directory-file-name root))
           :workspaceRoot (directory-file-name root))
     (lambda (result error)
       (if error
           (progn
             (t3-code-ledger-open-buffer environment)
             (message "T3 project registration failed: %s"
                      (or (plist-get error :message) error)))
         (t3-code--start-project-thread
          environment (plist-get result :project) root)))))))

;;;; Interactive entry points

;;;###autoload
(defun t3-code (&optional ledger)
  "Open the T3 conversation for the current project.
From a T3 buffer, restore missing chat/input windows and focus the input.
Elsewhere, open the most relevant active thread of the project containing
`default-directory', or offer to start one.  Offer to register an unknown
Emacs project/repository instead of opening an enclosing project's thread.
Outside projects, or with prefix argument LEDGER, open the ledger instead."
  (interactive "P")
  (let ((session (t3-code-thread-session-buffers)))
    (if (and session (buffer-live-p (car session)) (not ledger))
        (t3-code-thread-show (car session) t)
      (let* ((directory default-directory)
             (local-root (and (not ledger) (t3-code--project-root directory)))
             (environment (t3-code--environment)))
        (if ledger
            (t3-code-ledger-open-buffer environment)
          (t3-code-store-when-directory
           environment directory
           (lambda (environment ready)
             (let* ((directory (t3-code-server-path environment directory))
                    (root (and local-root (t3-code-server-path environment local-root)))
                    (project (and ready directory
                                  (t3-code-store-project-for-directory
                                   environment directory root)))
                    (thread (and project (t3-code--project-thread environment project directory))))
               (cond
                (thread (t3-code-thread-open environment thread))
                ((and project (y-or-n-p (format "No active thread in %s; start one? "
                                                (plist-get project :name))))
                 (t3-code--start-project-thread environment project directory))
                ((and ready root (not project))
                 (t3-code--offer-registration environment root))
                (t (t3-code-ledger-open-buffer environment)))))))))))

;;;###autoload
(defun t3-code-ledger (&optional environment)
  "Open the ledger of all threads in ENVIRONMENT."
  (interactive)
  (t3-code-ledger-open-buffer (or environment (t3-code--current-environment))))

;;;###autoload
(defun t3-code-toggle ()
  "Hide the current T3 chat and input windows, or show them again."
  (interactive)
  (if-let* ((session (t3-code-thread-session-buffers)))
      (with-current-buffer (car session) (t3-code-thread-quit))
    (t3-code)))

;;;; Thread completion & switching

(defun t3-code--thread-candidates (environment entries)
  "Return completion candidates for (PROJECT . THREAD) ENTRIES in ENVIRONMENT."
  (mapcar (lambda (entry)
            (let ((thread (cdr entry)))
              (cons (propertize (format "%s  %s" (or (plist-get thread :title) "")
                                        (propertize (substring (plist-get thread :id) 0
                                                               (min 6 (length (plist-get thread :id))))
                                                    'face 'shadow))
                                't3-code-group (plist-get (car entry) :name)
                                't3-code-thread thread
                                't3-code-environment environment)
                    thread)))
          entries))

(defun t3-code--read-thread (prompt candidates)
  "Read a thread with PROMPT from CANDIDATES, grouped by project."
  (unless candidates (user-error "No matching threads"))
  (let* ((annotate (lambda (candidate)
                     (when-let* ((thread (get-text-property 0 't3-code-thread candidate))
                                 (env (get-text-property 0 't3-code-environment candidate)))
                       (concat "  "
                               (t3-code-ledger-status-label (plist-get thread :status))
                               (if (t3-code-store-thread-unread-p env thread) " •" "")
                               (propertize (format "  %s/%s" (or (plist-get thread :provider) "")
                                                   (or (plist-get thread :model) ""))
                                           'face 'shadow)))))
         (group (lambda (candidate transform)
                  (if transform candidate
                    (or (get-text-property 0 't3-code-group candidate) "Threads"))))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      `(metadata (category . t3-code-thread)
                                 (display-sort-function . identity)
                                 (annotation-function . ,annotate)
                                 (group-function . ,group))
                    (complete-with-action action candidates string predicate)))))
    (cdr (assoc (completing-read prompt table nil t) candidates))))

;;;###autoload
(defun t3-code-switch-thread ()
  "Switch to any active thread, grouped by project and ranked by activity."
  (interactive)
  (let* ((environments (t3-code-store-fleet-members (t3-code--current-environment)))
         (candidates
          (mapcan
           (lambda (environment)
             (let* ((entries (seq-filter
                              (lambda (entry) (not (eq (plist-get (cdr entry) :settled) t)))
                              (t3-code-store-entries environment)))
                    (entries (sort entries
                                   (lambda (a b) (t3-code--rank< environment (cdr a) (cdr b)))))
                    (label (t3-code-environment-display-name environment)))
               (mapcar
                (lambda (candidate)
                  (let ((name (copy-sequence (car candidate))))
                    (put-text-property
                     0 (length name) 't3-code-group
                     (format "%s / %s" label (get-text-property 0 't3-code-group name)) name)
                    (cons (apply #'propertize
                                 (format "%s · %s [%s]" label name
                                         (t3-code-environment-id environment))
                                 (text-properties-at 0 name))
                          (cons environment (cdr candidate)))))
                (t3-code--thread-candidates environment entries))))
           environments))
         (selection (t3-code--read-thread "Switch to thread: " candidates)))
    (t3-code-thread-open (car selection) (cdr selection))))

;;;###autoload
(defun t3-code-resume ()
  "Resume a settled or archived thread of the current project.
Outside a known project, offer settled threads of every project."
  (interactive)
  (let* ((environment (t3-code--current-environment))
         (project (t3-code--current-project environment))
         (in-scope (lambda (project-id)
                     (or (null project) (equal project-id (plist-get project :id)))))
         (settled (seq-filter (lambda (entry)
                                (and (eq (plist-get (cdr entry) :settled) t)
                                     (funcall in-scope (plist-get (car entry) :id))))
                              (t3-code-store-entries environment)))
         (archived (when (t3-code-capability-p environment :threadLifecycle)
                     (seq-keep
                      (lambda (thread)
                        (when (funcall in-scope (plist-get thread :projectId))
                          (cons (list :id (plist-get thread :projectId)
                                      :name (concat (plist-get thread :projectName)
                                                    " · archived"))
                                (append thread (list :status "archived")))))
                      (plist-get (t3-code-request-sync environment "threads.archived" nil 10)
                                 :threads))))
         (entries (sort (append settled archived)
                        (lambda (a b) (string> (or (plist-get (cdr a) :updatedAt) "")
                                               (or (plist-get (cdr b) :updatedAt) "")))))
         (thread (t3-code--read-thread "Resume thread: "
                                       (t3-code--thread-candidates environment entries))))
    (if (not (equal (plist-get thread :status) "archived"))
        (t3-code-thread-open environment thread)
      (t3-code-send-command
       environment (list :type "thread.unarchive" :threadId (plist-get thread :id))
       (lambda (_result error)
         (if error
             (message "T3 unarchive failed: %s" (or (plist-get error :message) error))
           (t3-code-thread-open environment
                                (plist-put (copy-sequence thread) :status "idle"))))))))

;;;###autoload
(defun t3-code-search-threads (query)
  "Search thread titles and messages for QUERY and open a match."
  (interactive (list (read-string "Search T3 threads: ")))
  (let* ((environment (t3-code--current-environment))
         (_ (unless (t3-code-capability-p environment :threadLifecycle)
              (user-error "Connected bridge does not support thread search")))
         (_ (when (< (length (string-trim query)) 2)
              (user-error "Search for at least two characters")))
         (matches (plist-get (t3-code-request-sync environment "thread.search"
                                                   (list :query (string-trim query)) 10)
                             :matches))
         (candidates
          (mapcar (lambda (match)
                    (let* ((entry (t3-code-store-find-thread environment
                                                             (plist-get match :threadId)))
                           (thread (or (cdr entry) (list :id (plist-get match :threadId)))))
                      (cons (propertize (format "%s — %s"
                                                (or (plist-get thread :title)
                                                    (plist-get match :threadId))
                                                (plist-get match :snippet))
                                        't3-code-group
                                        (or (plist-get (car entry) :name) "Other")
                                        't3-code-thread thread
                                        't3-code-environment environment)
                            thread)))
                  matches)))
    (t3-code-thread-open environment (t3-code--read-thread "Open match: " candidates))))

;;;; New thread

(defun t3-code--read-workspace (project branch)
  "Read a workspace strategy for a thread in PROJECT based on BRANCH."
  (pcase (if (eq t3-code-new-thread-workspace 'ask)
             (car (read-multiple-choice
                   "Workspace" '((?r "root" "the project checkout")
                                 (?w "worktree" "a new worktree")
                                 (?e "existing" "an existing worktree"))))
           (if (eq t3-code-new-thread-workspace 'worktree) ?w ?r))
    (?w (let ((base (read-string (format "Base ref (default %s): " (or branch "HEAD"))
                                 nil nil (or branch "HEAD")))
              (name (string-trim (read-string "New branch (empty for automatic): "))))
          (append (list :type "worktree" :baseRef base)
                  (unless (string-empty-p name) (list :branch name)))))
    (?e (let* ((paths (delete-dups
                       (seq-keep (lambda (thread)
                                   (let ((path (plist-get thread :path)))
                                     (unless (equal path (plist-get project :root)) path)))
                                 (plist-get project :threads))))
               (path (completing-read "Worktree: " paths)))
          (list :type "existing_worktree" :worktreePath (expand-file-name path))))
    (_ (list :type "root"))))

(defun t3-code--read-project (environment)
  "Pick a project across ENVIRONMENT's local and shared remote fleet."
  (let ((candidates
         (mapcan
          (lambda (member)
            (mapcar (lambda (project)
                      (cons (format "%s · %s [%s]"
                                    (t3-code-environment-display-name member)
                                    (plist-get project :name)
                                    (t3-code-environment-id member))
                            (cons member project)))
                    (plist-get (t3-code-store-shell member) :projects)))
          (t3-code-store-fleet-members environment))))
    (unless candidates (user-error "No T3 projects are known yet"))
    (cdr (assoc (completing-read "Project / environment: " candidates nil t)
                candidates))))

;;;###autoload
(defun t3-code-new-thread (&optional choose project environment)
  "Start a new thread in the current project.
The input buffer opens first; \\[t3-code-compose-send] starts the thread
with its first message.  With prefix argument CHOOSE, pick the environment,
project and model instead of inheriting them from the current thread.
Noninteractively, PROJECT and ENVIRONMENT can supply a just-registered
project before its shell update arrives."
  (interactive "P")
  (let* ((environment (or environment (t3-code--current-environment)))
         (source-environment environment)
         (context (if-let* ((known (or project
                                       (and (not choose)
                                            (t3-code--current-project environment)))))
                      (cons environment known)
                    (t3-code--read-project environment)))
         (environment (car context))
         (project (cdr context))
         (_ (unless (t3-code-capability-p environment :threadLifecycle)
              (user-error "Connected bridge cannot start threads")))
         (source (and (eq environment source-environment)
                      (t3-code-thread-current-thread)))
         (siblings (sort (copy-sequence (plist-get project :threads))
                         (lambda (a b) (t3-code--rank< environment a b))))
         (template (or source (car siblings)))
         (workspace (t3-code--read-workspace project (plist-get template :branch)))
         (launch (list :projectId (plist-get project :id)
                       :projectName (plist-get project :name)
                       :directory (or (plist-get workspace :worktreePath)
                                      (plist-get project :root))
                       :runtimeMode (or (plist-get source :runtimeMode)
                                        t3-code-thread-default-runtime-mode)
                       :interactionMode (or (plist-get source :interactionMode)
                                            t3-code-thread-default-interaction-mode)
                       :workspaceStrategy workspace))
         (selection (and (not choose)
                         (or (plist-get source :modelSelection)
                             (when (plist-get template :provider)
                               (list :instanceId (plist-get template :provider)
                                     :model (plist-get template :model)))))))
    (if selection
        (t3-code-compose-open-launch environment (append launch (list :modelSelection selection)))
      (t3-code-store-with-model-catalog
       environment
       (lambda (catalog)
         (t3-code-compose-open-launch
          environment
          (append launch (list :modelSelection
                               (t3-code-thread-read-model-selection catalog nil)))))))))

;;;; Direct connection & token recovery

;;;###autoload
(defun t3-code-connect-prompt (&optional pairing)
  "Prompt for a server URL and bearer token, then open its ledger.
With prefix argument PAIRING, treat the token as a one-time pairing token
instead of a bearer access token.  The token is passed only to the newly
started bridge process; bearer tokens are saved to `auth-source' when
`t3-code-token' is `auth-source' and the server accepts them."
  (interactive "P")
  (let* ((endpoint (string-trim (read-string "T3 server URL: "
                                             t3-code-default-endpoint)))
         (url (url-generic-parse-url endpoint)))
    (unless (and (member (url-type url) '("http" "https"))
                 (url-host url)
                 (not (url-user url)) (not (url-password url)))
      (user-error "Enter an HTTP(S) URL without embedded credentials"))
    (let* ((environment (t3-code-get-environment endpoint endpoint
                                                 (t3-code-bridge-directory)))
           (credential (t3-code--configured-credential
                        environment (if pairing 'pairing t))))
      (t3-code-restart environment credential)
      (t3-code-store-ensure-shell environment)
      (t3-code-note-directory environment default-directory)
      (t3-code-ledger-open-buffer environment))))

;;;###autoload
(defun t3-code-reconnect-with-token (&optional pairing)
  "Prompt for a fresh token and reconnect the current T3 environment.
With prefix argument PAIRING, prompt for a one-time pairing token instead
of a bearer access token."
  (interactive "P")
  (let* ((env (or (t3-code-thread-current-environment)
                  (and (derived-mode-p 't3-code-ledger-mode)
                       (t3-code-ledger-environment-at-point))
                  (t3-code-get-environment t3-code-default-endpoint
                                           t3-code-default-endpoint
                                           (t3-code-bridge-directory))))
         (root (t3-code-store-fleet-root env)))
    (t3-code-reconnect root (if pairing 'pairing t))
    (t3-code-store-ensure-shell root)))

;;;###autoload
(defun t3-code-demo ()
  "Open the ledger against the repository's deterministic fake bridge."
  (interactive)
  (let* ((root (file-name-directory (or load-file-name
                                        (locate-library "t3-code")
                                        buffer-file-name)))
         (t3-code-token nil)
         (t3-code-bridge-command
          (list "node" (expand-file-name "bridge/fake-t3e.mjs" root))))
    (t3-code-ledger-open-buffer (t3-code--environment "fake://demo"))))

;;;###autoload
(defvar-keymap t3-code-prefix-map
  :doc "Prefix keymap for global T3 Code entry points.
Bind to a prefix key of your choice, e.g.:
  (keymap-global-set \"C-c t\" t3-code-prefix-map)"
  "t" #'t3-code
  "l" #'t3-code-ledger
  "b" #'t3-code-ledger
  "n" #'t3-code-new-thread
  "j" #'t3-code-switch-thread
  "r" #'t3-code-resume
  "/" #'t3-code-search-threads
  "c" #'t3-code-connect-prompt
  "R" #'t3-code-reconnect-with-token)

(provide 't3-code)
;;; t3-code.el ends here
