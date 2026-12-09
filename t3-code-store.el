;;; t3-code-store.el --- Shared shell, fleet, and cache store  -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure domain state for T3 environments: the normalized project/thread shell
;; projection, browser-shared remote environment discovery, model/command
;; caches, unread watermarks, and event-driven readiness waiters.
;;
;; This layer owns no Emacs buffers, windows, or UI widgets.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 't3-code-core)

(defcustom t3-code-notify 'message
  "How to announce threads that finish, fail or need attention.
`message' uses the echo area, `desktop' also sends a desktop notification,
and nil stays silent.  Threads visible in a window are never announced."
  :type '(choice (const :tag "Echo area" message)
                 (const :tag "Echo area and desktop" desktop)
                 (const :tag "Silent" nil))
  :group 't3-code)

(defvar t3-code-store-shell-hook nil
  "Hook run with (ENVIRONMENT OLD NEW) after ENVIRONMENT's shell changes.")

(defvar t3-code-store-fleet-hook nil
  "Hook run with (ROOT) after ROOT's discovered fleet changes.")

(defvar t3-code-store-thread-visible-function nil
  "Optional predicate (ENVIRONMENT THREAD-ID) returning non-nil when visible.
Installed by `t3-code-thread' so notifications and visit tracking stay
decoupled from UI buffers.")

(cl-defstruct (t3-code-store--record
               (:constructor t3-code-store--record-create))
  shell shell-subscription
  environments environments-subscription
  catalog-loaded label-requested
  (last-generation 0)
  (visited (make-hash-table :test #'equal))
  model-catalog model-catalog-loading
  (provider-commands (make-hash-table :test #'equal)))

(defvar t3-code-store--records (make-hash-table :test #'eq :weakness 'key)
  "Per-environment domain state, keyed weakly by `t3-code-environment'.")

(defun t3-code-store--get (environment)
  "Return the store record for ENVIRONMENT, creating it if needed."
  (or (gethash environment t3-code-store--records)
      (puthash environment (t3-code-store--record-create) t3-code-store--records)))

;;;; Shell state & queries

(defun t3-code-store-shell (environment)
  "Return the latest normalized shell projection for ENVIRONMENT."
  (when environment
    (t3-code-store--record-shell (t3-code-store--get environment))))

(defun t3-code-store-set-shell (environment payload)
  "Set ENVIRONMENT's shell projection to PAYLOAD without notifying hooks.
Intended for tests and direct snapshot seeding."
  (setf (t3-code-store--record-shell (t3-code-store--get environment)) payload))

(defun t3-code-store--receive-shell (environment message)
  "Store a shell MESSAGE for ENVIRONMENT and notify observers."
  (when (member (plist-get message :kind) '("snapshot" "event"))
    (let* ((payload (plist-get message :payload))
           (record (t3-code-store--get environment))
           (old (t3-code-store--record-shell record)))
      (when (plist-member payload :projects)
        (setf (t3-code-store--record-shell record) payload)
        (unless (equal old payload)
          (run-hook-with-args 't3-code-store-shell-hook environment old payload))))))

(defun t3-code-store-ensure-shell (environment)
  "Keep ENVIRONMENT's shell projection subscribed and cached."
  (let ((record (t3-code-store--get environment)))
    (unless (t3-code-store--record-shell-subscription record)
      (setf (t3-code-store--record-shell-subscription record)
            (t3-code-subscribe environment "shell" nil
                               (lambda (message)
                                 (t3-code-store--receive-shell environment message))))))
  environment)

(defun t3-code-store-entries (environment)
  "Return (PROJECT . THREAD) pairs from ENVIRONMENT's cached shell."
  (mapcan (lambda (project)
            (mapcar (lambda (thread) (cons project thread))
                    (plist-get project :threads)))
          (plist-get (t3-code-store-shell environment) :projects)))

(defun t3-code-store-find-thread (environment thread-id)
  "Return (PROJECT . THREAD) for THREAD-ID in ENVIRONMENT, if known."
  (let ((projects (plist-get (t3-code-store-shell environment) :projects))
        found)
    (while (and projects (not found))
      (let* ((project (car projects))
             (threads (plist-get project :threads)))
        (while (and threads (not found))
          (when (equal (plist-get (car threads) :id) thread-id)
            (setq found (cons project (car threads))))
          (setq threads (cdr threads))))
      (setq projects (cdr projects)))
    found))

(defun t3-code-store-find-project (environment project-id)
  "Return the normalized project PROJECT-ID in ENVIRONMENT."
  (seq-find (lambda (project) (equal (plist-get project :id) project-id))
            (plist-get (t3-code-store-shell environment) :projects)))

(defun t3-code-store-path-within-p (directory root)
  "Whether DIRECTORY is ROOT or below it."
  (and (stringp root) (not (string-empty-p root))
       (string-prefix-p (file-name-as-directory (expand-file-name root))
                        (file-name-as-directory (expand-file-name directory)))))

(defun t3-code-store-project-for-directory (environment directory &optional project-root)
  "Return the project of ENVIRONMENT containing DIRECTORY.
A thread worktree inside or outside the project root also identifies its
project.  The most specific match wins.  With PROJECT-ROOT, ignore matches
above that Emacs project/repository boundary.  Paths are server-side."
  (car (car (seq-sort-by
             (lambda (match) (- (length (cdr match))))
             #'<
             (mapcan (lambda (project)
                       (seq-keep (lambda (root)
                                   (when (and (t3-code-store-path-within-p directory root)
                                              (or (null project-root)
                                                  (t3-code-store-path-within-p
                                                   root project-root)))
                                     (cons project root)))
                                 (cons (plist-get project :root)
                                       (mapcar (lambda (thread) (plist-get thread :path))
                                               (plist-get project :threads)))))
                     (plist-get (t3-code-store-shell environment) :projects))))))

(defun t3-code-store-working-p (thread)
  "Whether THREAD is running or awaiting a response."
  (member (plist-get thread :status) '("running" "waiting-approval")))

(defun t3-code-store-thread-unread-p (environment thread)
  "Whether THREAD in ENVIRONMENT is unread, respecting recorded visits."
  (when (eq (plist-get thread :unread) t)
    (let* ((visited (t3-code-store--record-visited (t3-code-store--get environment)))
           (watermark (gethash (plist-get thread :id) visited))
           (updated (plist-get thread :updatedAt)))
      (not (and watermark
                (or (null updated)
                    (not (string> updated watermark))))))))

(defun t3-code-store-counts (environment)
  "Return (WORKING . UNSEEN) thread counts for ENVIRONMENT."
  (let ((working 0) (unseen 0))
    (dolist (project (plist-get (t3-code-store-shell environment) :projects))
      (dolist (thread (plist-get project :threads))
        (when (t3-code-store-working-p thread) (cl-incf working))
        (when (t3-code-store-thread-unread-p environment thread) (cl-incf unseen))))
    (cons working unseen)))

;;;; Unread watermarks & notifications

(declare-function notifications-notify "notifications" (&rest params))

(defun t3-code-store--visible-p (environment thread-id)
  "Whether THREAD-ID of ENVIRONMENT is currently visible in a window."
  (and t3-code-store-thread-visible-function
       (funcall t3-code-store-thread-visible-function environment thread-id)))

(defun t3-code-store--transition (old-thread new-thread)
  "Describe a noteworthy change from OLD-THREAD to NEW-THREAD, or nil."
  (let ((before (plist-get old-thread :status))
        (after (plist-get new-thread :status)))
    (unless (equal before after)
      (pcase after
        ("waiting-approval" "needs your attention")
        ("failed" "failed")
        ("idle" (when (equal before "running") "finished"))))))

(defun t3-code-store-notify (text)
  "Announce TEXT according to `t3-code-notify'."
  (when t3-code-notify
    (message "T3: %s" text)
    (when (and (eq t3-code-notify 'desktop)
               (require 'notifications nil t))
      (ignore-errors (notifications-notify :title "T3 Code" :body text)))))

(defun t3-code-store--announce-changes (environment old new)
  "Announce threads in NEW whose status changed noteworthily since OLD."
  (when old
    (let ((before (make-hash-table :test #'equal)))
      (dolist (project (plist-get old :projects))
        (dolist (thread (plist-get project :threads))
          (puthash (plist-get thread :id) thread before)))
      (dolist (project (plist-get new :projects))
        (dolist (thread (plist-get project :threads))
          (when-let* ((previous (gethash (plist-get thread :id) before))
                      (change (t3-code-store--transition previous thread))
                      ((not (t3-code-store--visible-p environment (plist-get thread :id)))))
            (t3-code-store-notify
             (format "“%s” %s" (or (plist-get thread :title) (plist-get thread :id))
                     change))))))))

(defun t3-code-store-mark-visited (environment thread-id &optional force)
  "Record that THREAD-ID in ENVIRONMENT has been seen.
Without FORCE only unread threads are marked.  The server compares the
visit with run completion times, so the visit is the later of the shell's
update time and now.  Does not mutate the cached shell plist in place;
rolls back the local watermark if the server rejects or drops the command."
  (when-let* ((entry (t3-code-store-find-thread environment thread-id))
              (thread (cdr entry))
              ((or force (t3-code-store-thread-unread-p environment thread)))
              ((t3-code-capability-p environment :threadLifecycle)))
    (let* ((visited (t3-code-store--record-visited (t3-code-store--get environment)))
           (previous (gethash thread-id visited))
           (updated (plist-get thread :updatedAt))
           (now (format-time-string "%Y-%m-%dT%H:%M:%S.%3NZ" nil t))
           (stamp (if (and updated (string> updated now)) updated now)))
      (unless (and previous
                   (or (null updated)
                       (not (string> updated previous))))
        (puthash thread-id stamp visited)
        (t3-code-send-command
         environment
         (list :type "thread.visit" :threadId thread-id :visitedAt stamp)
         (lambda (_result error)
           (when error
             (when (equal (gethash thread-id visited) stamp)
               (if previous
                   (puthash thread-id previous visited)
                 (remhash thread-id visited)))
             (message "T3 thread.visit failed: %s"
                      (or (plist-get error :message) error)))))))))

(defun t3-code-store--visit-visible (environment _old new)
  "Mark ENVIRONMENT threads visible in a window as seen after shell update NEW."
  (let ((visited (t3-code-store--record-visited (t3-code-store--get environment))))
    (dolist (project (plist-get new :projects))
      (dolist (thread (plist-get project :threads))
        (let ((id (plist-get thread :id)))
          (when (and (or (t3-code-store-thread-unread-p environment thread)
                         (not (gethash id visited)))
                     (t3-code-store--visible-p environment id))
            (t3-code-store-mark-visited environment id t)))))))

(add-hook 't3-code-store-shell-hook #'t3-code-store--announce-changes)
(add-hook 't3-code-store-shell-hook #'t3-code-store--visit-visible)

;;;; Fleet / catalog discovery

(defun t3-code-store-fleet-root (environment)
  "Return the catalog connection owning ENVIRONMENT."
  (or (t3-code-environment-parent environment) environment))

(defun t3-code-store-fleet-children (root)
  "Return discovered remote environments belonging to ROOT."
  (t3-code-store--record-environments (t3-code-store--get root)))

(defun t3-code-store-set-fleet-children (root children)
  "Set ROOT's discovered remote environments to CHILDREN."
  (setf (t3-code-store--record-environments (t3-code-store--get root)) children))

(defun t3-code-store-fleet-members (environment)
  "Return the primary and discovered connections owning ENVIRONMENT."
  (let ((root (t3-code-store-fleet-root environment)))
    (cons root (t3-code-store-fleet-children root))))

(defun t3-code-store-fleet-loaded-p (root)
  "Whether ROOT has received its first authoritative environment catalog."
  (t3-code-store--record-catalog-loaded (t3-code-store--get root)))

(defun t3-code-store-environment-for-directory (environment directory)
  "Select DIRECTORY's discovered server, retaining its TRAMP user and hops."
  (or (when (file-remote-p directory)
        (seq-find (lambda (remote)
                    (t3-code-note-directory remote directory)
                    (t3-code-server-path remote directory))
                  (t3-code-store-fleet-children environment)))
      environment))

(defun t3-code-store--receive-catalog (root message)
  "Reconcile ROOT's authoritative redacted environment MESSAGE."
  (when (and (member (plist-get message :kind) '("snapshot" "event"))
             (plist-member (plist-get message :payload) :environments))
    (let ((records (plist-get (plist-get message :payload) :environments))
          (root-store (t3-code-store--get root))
          members)
      (unless (and (listp records) (<= (length records) 100))
        (error "Invalid or oversized environment catalog"))
      (dolist (record records)
        (let* ((id (plist-get record :id))
               (endpoint (plist-get record :endpoint))
               (url (and (stringp endpoint) (url-generic-parse-url endpoint))))
          (when (and (stringp id) (not (string-empty-p id)) url
                     (member (url-type url) '("http" "https"))
                     (url-host url) (not (url-user url)) (not (url-password url))
                     (not (t3-code-false-p (plist-get record :enabled))))
            (let* ((client-id (concat (t3-code-environment-id root) "::" id))
                   (environment (t3-code-get-environment
                                 client-id endpoint (t3-code-environment-directory root)))
                   (child-store (t3-code-store--get environment)))
              (unless (equal endpoint (t3-code-environment-endpoint environment))
                (t3-code-disconnect environment)
                (setf (t3-code-environment-endpoint environment) endpoint
                      (t3-code-environment-remote-prefix environment) nil
                      (t3-code-store--record-shell child-store) nil))
              (setf (t3-code-environment-parent environment) root
                    (t3-code-environment-catalog-id environment) id
                    (t3-code-environment-label environment)
                    (or (plist-get record :label) endpoint))
              (unless (memq environment members) (push environment members))
              (when (and (eq (t3-code-environment-state root) 'ready)
                         (not (process-live-p (t3-code-environment-process environment))))
                (if (t3-code-store--record-shell-subscription child-store)
                    (t3-code-restart environment)
                  (t3-code-connect environment))
                (t3-code-store-ensure-shell environment))))))
      (dolist (old (t3-code-store--record-environments root-store))
        (unless (memq old members)
          (t3-code-disconnect old)
          (setf (t3-code-store--record-shell (t3-code-store--get old)) nil)))
      (setf (t3-code-store--record-environments root-store) (nreverse members)
            (t3-code-store--record-catalog-loaded root-store) t)
      (run-hook-with-args 't3-code-store-fleet-hook root))))

(defun t3-code-store--state-changed (environment)
  "Maintain caches and discovered connections when ENVIRONMENT changes state."
  (let ((record (t3-code-store--get environment))
        (generation (t3-code-environment-generation environment)))
    (pcase (t3-code-environment-state environment)
      ('connecting
       ;; Only invalidate caches when a new bridge generation starts, not on
       ;; transient bridge-internal `connecting' status messages.
       (when (> generation (t3-code-store--record-last-generation record))
         (setf (t3-code-store--record-last-generation record) generation
               (t3-code-store--record-model-catalog record) nil
               (t3-code-store--record-model-catalog-loading record) nil
               (t3-code-store--record-label-requested record) nil)
         (clrhash (t3-code-store--record-provider-commands record))))
      ('ready
       (unless (t3-code-environment-parent environment)
         (when (and (plist-get (t3-code-environment-capabilities environment) :serverEnvironmentId)
                    (not (t3-code-store--record-label-requested record)))
           (setf (t3-code-store--record-label-requested record) t)
           (t3-code-request
            environment "server.getConfig" nil
            (lambda (result error)
              (unless error
                (setf (t3-code-environment-label environment)
                      (plist-get (plist-get result :environment) :label))
                (run-hook-with-args 't3-code-store-fleet-hook environment)))))
         (when (and (t3-code-capability-p environment :environments)
                    (not (t3-code-store--record-environments-subscription record)))
           (setf (t3-code-store--record-environments-subscription record)
                 (t3-code-subscribe environment "environments" nil
                                    (lambda (message)
                                      (t3-code-store--receive-catalog environment message)))))))
      ('disconnected
       (unless (t3-code-environment-parent environment)
         (setf (t3-code-store--record-catalog-loaded record) nil)
         (dolist (child (t3-code-store--record-environments record))
           (t3-code-mark-disconnected
            child '(:code "catalog-disconnected"
                    :message "Catalog bridge disconnected"))))))))

(add-hook 't3-code-environment-state-hook #'t3-code-store--state-changed)

(defun t3-code-store-refresh-fleet (root)
  "Refresh shell and catalog subscriptions for all ready members of ROOT.
Return non-nil if at least one subscription was refreshed."
  (let ((refreshed nil))
    (dolist (environment (t3-code-store-fleet-members root))
      (when (eq (t3-code-environment-state environment) 'ready)
        (when-let* ((sub (t3-code-store--record-shell-subscription
                          (t3-code-store--get environment))))
          (t3-code-refresh-subscription environment sub)
          (setq refreshed t))))
    (when (eq (t3-code-environment-state root) 'ready)
      (when-let* ((sub (t3-code-store--record-environments-subscription
                        (t3-code-store--get root))))
        (t3-code-refresh-subscription root sub)
        (setq refreshed t)))
    refreshed))

;;;; Model catalog & provider command caches

(defun t3-code-store-model-catalog (environment)
  "Return ENVIRONMENT's cached model catalog, or nil."
  (when environment
    (t3-code-store--record-model-catalog (t3-code-store--get environment))))

(defun t3-code-store-set-model-catalog (environment catalog)
  "Store CATALOG as ENVIRONMENT's cached model catalog."
  (setf (t3-code-store--record-model-catalog (t3-code-store--get environment)) catalog))

(defun t3-code-store-prefetch-model-catalog (environment &optional callback)
  "Fetch ENVIRONMENT's model catalog in the background if not cached.
If CALLBACK is given, call it with no arguments after caching."
  (when (and environment
             (t3-code-capability-p environment :modelSelection)
             (eq (t3-code-environment-state environment) 'ready))
    (let ((record (t3-code-store--get environment)))
      (unless (or (t3-code-store--record-model-catalog record)
                  (t3-code-store--record-model-catalog-loading record))
        (setf (t3-code-store--record-model-catalog-loading record) t)
        (t3-code-request environment "model.catalog" nil
                         (lambda (result error)
                           (setf (t3-code-store--record-model-catalog-loading record) nil)
                           (unless error
                             (setf (t3-code-store--record-model-catalog record) result)
                             (when callback (funcall callback)))))))))

(defun t3-code-store-with-model-catalog (environment callback)
  "Call CALLBACK with ENVIRONMENT's model catalog, fetching it once."
  (unless (t3-code-capability-p environment :modelSelection)
    (user-error "Connected bridge does not support model selection"))
  (let ((record (t3-code-store--get environment)))
    (if-let* ((catalog (t3-code-store--record-model-catalog record)))
        (funcall callback catalog)
      (t3-code-request
       environment "model.catalog" nil
       (lambda (result error)
         (if error
             (message "T3 model catalog failed: %s" (or (plist-get error :message) error))
           (setf (t3-code-store--record-model-catalog record) result)
           ;; Leave the process filter before prompting in the minibuffer.
           (run-at-time 0 nil callback result)))))))

(defun t3-code-store-prefetch-provider-commands (environment instance)
  "Fetch slash commands and skills for INSTANCE in ENVIRONMENT asynchronously."
  (when (and environment instance
             (t3-code-capability-p environment :composerCompletion)
             (eq (t3-code-environment-state environment) 'ready))
    (let ((cache (t3-code-store--record-provider-commands (t3-code-store--get environment)))
          (loading-key (cons :loading instance)))
      (unless (or (gethash instance cache) (gethash loading-key cache))
        (puthash loading-key t cache)
        (t3-code-request environment "provider.commands" (list :instanceId instance)
                         (lambda (result error)
                           (remhash loading-key cache)
                           (unless error
                             (puthash instance (or result :empty) cache))))))))

(defun t3-code-store-provider-commands (environment instance)
  "Return cached slash commands and skills of INSTANCE in ENVIRONMENT.
Fetches synchronously if not yet prefetched, failing quietly on interrupt
or timeout so completion popups never error."
  (when (and instance (t3-code-capability-p environment :composerCompletion))
    (let* ((cache (t3-code-store--record-provider-commands (t3-code-store--get environment)))
           (cached (gethash instance cache)))
      (cond
       ((eq cached :empty) nil)
       (cached cached)
       (t
        (let ((fetched
               (ignore-errors
                 (let ((res (while-no-input
                              (t3-code-request-sync environment "provider.commands"
                                                    (list :instanceId instance) 2))))
                   (unless (eq res t) res)))))
          (when fetched
            (puthash instance fetched cache))
          fetched))))))

;;;; Event-driven readiness waiters (no polling)

(defun t3-code-store--await (check hooks timeout finish)
  "Call FINISH when CHECK returns non-nil or after TIMEOUT seconds.
Re-evaluates CHECK whenever any hook in HOOKS runs, then cleans up.
When triggered from a hook, FINISH is deferred via `run-at-time' 0 so
user prompts and errors never run inside bridge process filters."
  (if (funcall check)
      (funcall finish)
    (let (done timer listener)
      (let ((complete
             (lambda (defer)
               (unless done
                 (setq done t)
                 (when timer (cancel-timer timer))
                 (dolist (hook hooks) (remove-hook hook listener))
                 (if defer
                     (run-at-time 0 nil finish)
                   (funcall finish))))))
        (setq listener (lambda (&rest _)
                         (when (funcall check)
                           (funcall complete t))))
        (dolist (hook hooks) (add-hook hook listener))
        (setq timer (run-at-time timeout nil complete nil))))))

(defun t3-code-store-when-shell (environment callback &optional timeout)
  "Call CALLBACK with shell readiness once ENVIRONMENT loads or fails."
  (t3-code-store--await
   (lambda ()
     (or (t3-code-store-shell environment)
         (eq (t3-code-environment-state environment) 'disconnected)))
   '(t3-code-store-shell-hook t3-code-environment-state-hook)
   (or timeout 15)
   (lambda () (funcall callback (t3-code-store-shell environment)))))

(defun t3-code-store-when-directory (environment directory callback &optional timeout)
  "Call CALLBACK with DIRECTORY's environment and its shell readiness.
On cold TRAMP entry, wait for catalog discovery before choosing the server."
  (let* ((root (t3-code-store-fleet-root environment))
         (needs-catalog (and (file-remote-p directory)
                             (not (t3-code-server-path environment directory)))))
    (if (not needs-catalog)
        (t3-code-store-when-shell
         environment (lambda (ready) (funcall callback environment ready)) timeout)
      (t3-code-store--await
       (lambda ()
         (or (eq (t3-code-environment-state root) 'disconnected)
             (and (eq (t3-code-environment-state root) 'ready)
                  (or (not (t3-code-capability-p root :environments))
                      (t3-code-store-fleet-loaded-p root)))))
       '(t3-code-store-fleet-hook t3-code-environment-state-hook)
       (or timeout 15)
       (lambda ()
         (let ((selected (t3-code-store-environment-for-directory root directory)))
           (when (and (t3-code-environment-parent selected)
                      (eq (t3-code-environment-state root) 'ready)
                      (not (process-live-p (t3-code-environment-process selected))))
             (t3-code-reconnect selected))
           (t3-code-store-ensure-shell selected)
           (t3-code-store-when-shell
            selected (lambda (ready) (funcall callback selected ready)) timeout)))))))

(provide 't3-code-store)
;;; t3-code-store.el ends here
