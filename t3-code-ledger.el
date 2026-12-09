;;; t3-code-ledger.el --- Unified T3 thread ledger  -*- lexical-binding: t; -*-

;;; Commentary:

;; A single unified read-only ledger for one local T3 server or a fleet of
;; local + browser-shared remote environments.  Data is read directly from
;; `t3-code-store'; fold state is kept per environment in each ledger buffer.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'text-property-search)
(require 't3-code-core)
(require 't3-code-store)
(require 't3-code-thread)

(define-obsolete-variable-alias 't3-code-dashboard-collapse-settled
  't3-code-ledger-collapse-settled "0.2.0")
(define-obsolete-variable-alias 't3-code-dashboard-collapse-working
  't3-code-ledger-collapse-working "0.2.0")

(defcustom t3-code-ledger-collapse-settled t
  "Whether new ledgers initially hide settled threads."
  :type 'boolean
  :group 't3-code)

(defcustom t3-code-ledger-collapse-working t
  "Whether new ledgers initially hide running threads in a Working section.
Threads needing approval remain in the main section.
Failures do not override settled or snoozed state."
  :type 'boolean
  :group 't3-code)

(defface t3-code-ledger-running-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for actively working threads."
  :group 't3-code)

(defface t3-code-ledger-approval-face
  '((t :inherit warning :weight bold))
  "Face for threads awaiting approval."
  :group 't3-code)

(defface t3-code-ledger-failed-face
  '((t :inherit error :weight bold))
  "Face for failed threads."
  :group 't3-code)

(defface t3-code-ledger-settled-face
  '((t :inherit shadow))
  "Face for settled lifecycle labels."
  :group 't3-code)

(defface t3-code-ledger-project-face
  '((t :inherit font-lock-keyword-face))
  "Face for project names."
  :group 't3-code)

(defface t3-code-ledger-provider-face
  '((t :inherit shadow))
  "Face for provider names."
  :group 't3-code)

(defface t3-code-ledger-model-face
  '((t :inherit shadow))
  "Face for model names."
  :group 't3-code)

(defface t3-code-ledger-worktree-face
  '((t :inherit shadow))
  "Face for worktree names."
  :group 't3-code)

(defconst t3-code-ledger--column-names
  ["Project" "State" "Life" "Thread" "Provider" "Model" "Worktree" "Diff" "Agents"]
  "Canonical row fields, independent of the visible column layout.")

(defvar-local t3-code-ledger--root nil
  "Root `t3-code-environment' displayed in this ledger.")
(defvar-local t3-code-ledger--folds nil
  "Per-environment fold state hash table keyed by environment ID.")
(defvar-local t3-code-ledger--columns nil)
(defvar-local t3-code-ledger--layout-width nil)

;;;; Fold state

(defun t3-code-ledger--env-folds (env-id)
  "Return the mutable fold plist for ENV-ID in the current ledger buffer."
  (unless t3-code-ledger--folds
    (setq t3-code-ledger--folds (make-hash-table :test #'equal)))
  (or (gethash env-id t3-code-ledger--folds)
      (puthash env-id
               (list :working t3-code-ledger-collapse-working
                     :settled t3-code-ledger-collapse-settled
                     :snoozed t
                     :agents (make-hash-table :test #'equal))
               t3-code-ledger--folds)))

(defun t3-code-ledger--agents-open-p (env-id parent-id)
  "Whether PARENT-ID's delegated agents are expanded in ENV-ID."
  (eq (gethash parent-id (plist-get (t3-code-ledger--env-folds env-id) :agents)) t))

;;;; Formatting helpers

(defun t3-code-ledger-status-label (status)
  "Return a colored status-dot display for thread STATUS."
  (pcase status
    ("running" (propertize "● WORK" 'face 't3-code-ledger-running-face))
    ("waiting-approval" (propertize "● APPR" 'face 't3-code-ledger-approval-face))
    ("failed" (propertize "● FAIL" 'face 't3-code-ledger-failed-face))
    ("idle" (propertize "○ idle" 'face 'shadow))
    (_ (propertize (or status "?") 'face 'shadow))))

(defun t3-code-ledger--snoozed-p (thread)
  "Whether THREAD is snoozed until a time still to come."
  (when-let* ((until (plist-get thread :snoozedUntil))
              ((stringp until))
              (time (ignore-errors (date-to-time until))))
    (time-less-p nil time)))

(defun t3-code-ledger--omission-text (shell)
  "Describe what the bridge omitted in SHELL."
  (let* ((part (lambda (n singular plural)
                 (when (and (integerp n) (> n 0))
                   (format "%d %s" n (if (= n 1) singular plural)))))
         (parts (delq nil (list (funcall part (plist-get shell :omittedProjectCount)
                                         "project" "projects")
                                (funcall part (plist-get shell :omittedSettledCount)
                                         "settled thread" "settled threads")
                                (funcall part (plist-get shell :omittedOtherCount)
                                         "active thread" "active threads")))))
    (if parts (string-join parts " and ") "some threads")))

(defun t3-code-ledger--working-descendant-p (thread children &optional seen statuses)
  "Whether THREAD has a working child in CHILDREN, avoiding cycles via SEEN.
When STATUSES is non-nil, match those statuses instead."
  (let ((id (plist-get thread :id)))
    (unless (member id seen)
      (seq-some (lambda (child)
                  (or (if statuses
                          (member (plist-get child :status) statuses)
                        (t3-code-store-working-p child))
                      (t3-code-ledger--working-descendant-p
                       child children (cons id seen) statuses)))
                (gethash id children)))))

(defvar-keymap t3-code-ledger--agents-button-map
  :parent button-map
  "TAB" #'t3-code-ledger-toggle
  "<tab>" #'t3-code-ledger-toggle)

(defun t3-code-ledger--agents-button (env-id parent-id children)
  "Create an inline fold button for PARENT-ID's CHILDREN in ENV-ID."
  (list (format "%s Agents (%d)"
                (if (t3-code-ledger--agents-open-p env-id parent-id) "▾" "▸")
                (length (gethash parent-id children)))
        'face 'font-lock-comment-face
        'help-echo "TAB or click: collapse/expand delegated agents"
        'keymap t3-code-ledger--agents-button-map
        'action (lambda (_button) (t3-code-ledger-toggle))))

(defun t3-code-ledger--thread-entry (environment project thread depth agents)
  "Create a tabulated entry for THREAD in PROJECT of ENVIRONMENT."
  (let* ((env-id (t3-code-environment-id environment))
         (thread-id (plist-get thread :id))
         (prefix (if (> depth 0) (concat (make-string depth ?\s) "↳ ") "")))
    (list (cons env-id thread-id)
          (vector
           (if (> depth 0)
               ""
             (propertize (or (plist-get project :name) "")
                         'face 't3-code-ledger-project-face))
           (t3-code-ledger-status-label (plist-get thread :status))
           (concat
            (cond ((eq (plist-get thread :settled) t)
                   (propertize "settled" 'face 't3-code-ledger-settled-face))
                  ((t3-code-ledger--snoozed-p thread)
                   (propertize "snoozed" 'face 't3-code-ledger-settled-face
                               'help-echo (format "Snoozed until %s"
                                                  (plist-get thread :snoozedUntil))))
                  (t (propertize "active" 'face 'shadow)))
            (if (eq (plist-get thread :pinned) t)
                (propertize " ^" 'face 't3-code-ledger-project-face
                            'help-echo "Pinned")
              "")
            (if (t3-code-store-thread-unread-p environment thread)
                (propertize " •" 'face 't3-code-ledger-running-face
                            'help-echo "Finished since last visit")
              ""))
           (propertize (concat prefix (or (plist-get thread :title) thread-id ""))
                       'face (if (> depth 0) 'font-lock-doc-face 'default))
           (propertize (or (plist-get thread :provider) "")
                       'face 't3-code-ledger-provider-face)
           (propertize (or (plist-get thread :model) "")
                       'face 't3-code-ledger-model-face)
           (propertize (or (plist-get thread :worktree) "root")
                       'face 't3-code-ledger-worktree-face)
           (if (and (numberp (plist-get thread :additions))
                    (numberp (plist-get thread :deletions)))
               (concat
                (propertize (format "+%s" (plist-get thread :additions)) 'face 'success)
                "/"
                (propertize (format "-%s" (plist-get thread :deletions)) 'face 'error))
             (propertize "—" 'face 'shadow))
           (or agents "")))))

(defun t3-code-ledger--render-thread-tree (environment project thread children depth)
  "Render THREAD and its CHILDREN map under PROJECT of ENVIRONMENT at DEPTH."
  (let* ((env-id (t3-code-environment-id environment))
         (thread-id (plist-get thread :id))
         (direct (gethash thread-id children))
         (expanded (t3-code-ledger--agents-open-p env-id thread-id)))
    (append
     (list (t3-code-ledger--thread-entry
            environment project thread depth
            (when direct (t3-code-ledger--agents-button env-id thread-id children))))
     (when (and direct expanded)
       (mapcan (lambda (child)
                 (t3-code-ledger--render-thread-tree
                  environment project child children (1+ depth)))
               direct)))))

(defun t3-code-ledger--env-entries (environment)
  "Build all tabulated rows for ENVIRONMENT."
  (let* ((env-id (t3-code-environment-id environment))
         (state (t3-code-environment-state environment))
         (fatal (t3-code-environment-fatal-error environment))
         (shell (t3-code-store-shell environment))
         (projects (plist-get shell :projects))
         (folds (t3-code-ledger--env-folds env-id))
         (children (make-hash-table :test #'equal))
         active working snoozed settled)
    (dolist (project projects)
      (dolist (thread (plist-get project :threads))
        (when (and (equal (plist-get thread :relationshipToParent) "subagent")
                   (plist-get thread :parentThreadId))
          (push thread (gethash (plist-get thread :parentThreadId) children)))))
    (maphash (lambda (parent members) (puthash parent (nreverse members) children))
             children)
    (dolist (project projects)
      (dolist (thread (plist-get project :threads))
        (unless (equal (plist-get thread :relationshipToParent) "subagent")
          (let ((row (cons project thread)))
            (cond ((or (equal (plist-get thread :status) "waiting-approval")
                       (t3-code-ledger--working-descendant-p
                        thread children nil '("waiting-approval")))
                   (push row active))
                  ((or (t3-code-store-working-p thread)
                       (t3-code-ledger--working-descendant-p thread children))
                   (push row working))
                  ((eq (plist-get thread :settled) t) (push row settled))
                  ((t3-code-ledger--snoozed-p thread) (push row snoozed))
                  (t (push row active)))))))
    (setq active (seq-sort-by (lambda (row) (if (eq (plist-get (cdr row) :pinned) t) 0 1))
                              #'< (nreverse active))
          working (nreverse working)
          snoozed (nreverse snoozed)
          settled (nreverse settled))
    (append
     (list (list (cons env-id :environment)
                 (vector
                  (propertize (t3-code-environment-display-name environment) 'face 'bold)
                  (symbol-name state) ""
                  (propertize (or (t3-code-environment-endpoint environment) "") 'face 'shadow)
                  "" "" ""
                  (propertize (or (plist-get fatal :message) "") 'face 'error)
                  "")))
     (when (eq (plist-get shell :truncated) t)
       (list (list (cons env-id :truncated)
                   (vector
                    (propertize
                     (format "⚠ %s omitted by bridge limits"
                             (t3-code-ledger--omission-text shell))
                     'face 'warning
                     'help-echo "Some projects or threads are omitted")
                    "" "" "" "" "" "" "" ""))))
     (mapcan (lambda (row)
               (t3-code-ledger--render-thread-tree
                environment (car row) (cdr row) children 0))
             active)
     (mapcan (lambda (section)
               (pcase-let ((`(,kind ,label ,rows ,collapsed ,key) section))
                 (when rows
                   (cons (list (cons env-id kind)
                               (vector
                                (propertize
                                 (format "%s %s (%d)" (if collapsed "▸" "▾") label (length rows))
                                 'face 'font-lock-keyword-face
                                 'help-echo (format "RET or %s: collapse/expand %s threads"
                                                    key (downcase label)))
                                "" "" "" "" "" "" "" ""))
                         (unless collapsed
                           (mapcan (lambda (row)
                                     (t3-code-ledger--render-thread-tree
                                      environment (car row) (cdr row) children 0))
                                   rows))))))
             (list (list :working "Working" working (plist-get folds :working) "w")
                   (list :snoozed "Snoozed" snoozed (plist-get folds :snoozed) "z")
                   (list :settled "Settled" settled (plist-get folds :settled) "s"))))))

(defun t3-code-ledger--entries ()
  "Build all tabulated rows across the root environment and discovered remotes."
  (when t3-code-ledger--root
    (mapcan #'t3-code-ledger--env-entries
            (t3-code-store-fleet-members t3-code-ledger--root))))

;;;; Layout & rendering

(defun t3-code-ledger--width ()
  "Return the narrowest visible ledger's width, or 80 when hidden."
  (let ((windows (get-buffer-window-list (current-buffer) nil 'visible)))
    (if windows (apply #'min (mapcar #'window-body-width windows)) 80)))

(defun t3-code-ledger--configure-columns (&optional width)
  "Fit the ledger to WIDTH, returning non-nil when its layout changes."
  (let ((width (or width (t3-code-ledger--width))))
    (unless (equal width t3-code-ledger--layout-width)
      (setq t3-code-ledger--layout-width width
            t3-code-ledger--columns
            (append '(1 3) (when (>= width 60) '(0))
                    (when (>= width 80) '(2)) '(8)
                    (when (>= width 90) '(7))
                    (when (>= width 120) '(6))
                    (when (>= width 140) '(5))
                    (when (>= width 170) '(4))))
      (let* ((sizes (mapcar (lambda (index)
                              (pcase index
                                (1 8) (0 (min 24 (max 12 (/ width 6))))
                                (2 10) (8 12) (7 11) (6 14) (5 18) (4 10) (_ 0)))
                            t3-code-ledger--columns))
             (title-width (max 12 (- width (apply #'+ sizes)
                                     (length sizes) 3))))
        (setq tabulated-list-format
              (vconcat (cl-mapcar
                        (lambda (index size)
                          (list (aref t3-code-ledger--column-names index)
                                (if (= index 3) title-width size) nil))
                        t3-code-ledger--columns sizes))))
      (setq tabulated-list-padding 2
            tabulated-list-sort-key nil)
      (setq-local tabulated-list-use-header-line nil)
      (let ((header header-line-format))
        (tabulated-list-init-header)
        (setq header-line-format header))
      t)))

(defun t3-code-ledger--print-entry (id columns)
  "Print canonical COLUMNS for (ENV-ID . DOMAIN-ID) ID."
  (let ((domain-id (cdr-safe id)))
    (if (memq domain-id '(:environment :working :settled :snoozed :truncated))
        (let ((start (point)))
          (insert "  " (aref columns 0)
                  (if (eq domain-id :environment)
                      (format "  [%s]  %s  %s" (aref columns 1)
                              (aref columns 3) (aref columns 7))
                    "")
                  "\n")
          (add-text-properties start (point)
                               (list 'tabulated-list-id id 'tabulated-list-entry columns)))
      (tabulated-list-print-entry
       id (vconcat
           (cl-mapcar
            (lambda (index format)
              (let* ((cell (aref columns index))
                     (text (if (consp cell) (car cell) cell))
                     (label (truncate-string-to-width text (nth 1 format) nil nil "…")))
                (unless (or (string-empty-p label) (get-text-property 0 'help-echo label))
                  (put-text-property 0 (length label) 'help-echo text label))
                (if (consp cell) (cons label (cdr cell)) label)))
            t3-code-ledger--columns (append tabulated-list-format nil)))))))

(defun t3-code-ledger--goto-id (id)
  "Move point to the row whose ID equals ID."
  (goto-char (point-min))
  (when-let* ((match (text-property-search-forward 'tabulated-list-id id #'equal)))
    (goto-char (prop-match-beginning match))
    t))

(defun t3-code-ledger--refresh ()
  "Refresh the ledger while preserving row, column, and window starts."
  (when (derived-mode-p 't3-code-ledger-mode)
    (let ((row-id (tabulated-list-get-id))
          (column (current-column))
          (window-starts
           (mapcar (lambda (window) (cons window (window-start window)))
                   (get-buffer-window-list (current-buffer) nil t))))
      (t3-code-ledger--configure-columns)
      (setq tabulated-list-entries (t3-code-ledger--entries))
      (tabulated-list-print t)
      (when (and row-id (t3-code-ledger--goto-id row-id))
        (beginning-of-line)
        (move-to-column column))
      (dolist (entry window-starts)
        (when (window-live-p (car entry))
          (set-window-start (car entry) (cdr entry) t))))))

(defun t3-code-ledger--window-change (&optional _window)
  "Reflow visible ledgers on display or resize, retaining row IDs."
  (when (t3-code-ledger--configure-columns)
    (t3-code-ledger--refresh)))

(defun t3-code-ledger--header-line ()
  "Render the ledger connection state and key hints."
  (when t3-code-ledger--root
    (let* ((root t3-code-ledger--root)
           (state (t3-code-environment-state root))
           (state-face (pcase state
                         ('ready 'success)
                         ((or 'connecting 'resuming 'snapshot) 't3-code-ledger-running-face)
                         ((or 'repairing 'retrying 'authenticating) 'warning)
                         (_ 'error)))
           (fatal (and (eq state 'disconnected) (t3-code-environment-fatal-error root))))
      (concat " "
              (propertize "T3" 'face 'bold)
              " "
              (propertize (t3-code-environment-display-name root)
                          'face 't3-code-ledger-project-face)
              "  [" (propertize (symbol-name state) 'face state-face) "]"
              (substitute-command-keys
               "  · \\<t3-code-ledger-mode-map>\\[t3-code-ledger-open] open · \\[t3-code-ledger-toggle] fold · \\[t3-code-reconnect-with-token] token · \\[t3-code-ledger-describe-thread] details · \\[describe-mode] keys")
              (when (and (eq state 'ready)
                         (not (t3-code-capability-p root :environments)))
                (propertize " · Shared remotes unavailable (local admin connection required)"
                            'face 'warning))
              (when-let* ((reason (plist-get fatal :message)))
                (concat "  · "
                        (propertize
                         (truncate-string-to-width
                          (replace-regexp-in-string "[[:cntrl:]]+" " " reason)
                          160 nil nil "…")
                         'face 'error)))))))

;;;; Row inspection & actions

(defun t3-code-ledger-environment-at-point ()
  "Return the row's environment, or the root connection on blank space."
  (or (when-let* ((env-id (car-safe (tabulated-list-get-id))))
        (seq-find (lambda (env) (equal env-id (t3-code-environment-id env)))
                  (t3-code-store-fleet-members t3-code-ledger--root)))
      t3-code-ledger--root))

(defun t3-code-ledger--thread-at-point ()
  "Return (ENVIRONMENT . THREAD) for the row at point, or signal an error."
  (let* ((id (tabulated-list-get-id))
         (env (t3-code-ledger-environment-at-point))
         (domain-id (cdr-safe id)))
    (unless (stringp domain-id)
      (user-error "No T3 thread at point"))
    (if-let* ((entry (t3-code-store-find-thread env domain-id)))
        (cons env (cdr entry))
      (user-error "Thread is no longer present: %s" domain-id))))

(defun t3-code-ledger--toggle-section (env-id section)
  "Toggle SECTION (:working, :settled, or :snoozed) for ENV-ID."
  (let ((folds (t3-code-ledger--env-folds env-id)))
    (plist-put folds section (not (plist-get folds section)))
    (t3-code-ledger--refresh)
    (force-mode-line-update t)))

(defun t3-code-ledger--has-subagents-p (environment thread-id)
  "Whether THREAD-ID in ENVIRONMENT has delegated subagent children."
  (seq-some (lambda (project)
              (seq-some (lambda (thread)
                          (and (equal (plist-get thread :relationshipToParent) "subagent")
                               (equal (plist-get thread :parentThreadId) thread-id)))
                        (plist-get project :threads)))
            (plist-get (t3-code-store-shell environment) :projects)))

(defun t3-code-ledger--toggle-row (id)
  "Toggle the foldable section or agent group at ID; return non-nil if handled."
  (when-let* ((env-id (car-safe id))
              (domain-id (cdr-safe id)))
    (cond
     ((memq domain-id '(:working :settled :snoozed))
      (t3-code-ledger--toggle-section env-id domain-id)
      t)
     ((and (stringp domain-id)
           (t3-code-ledger--has-subagents-p (t3-code-ledger-environment-at-point) domain-id))
      (let ((agents (plist-get (t3-code-ledger--env-folds env-id) :agents)))
        (puthash domain-id (not (eq (gethash domain-id agents) t)) agents))
      (t3-code-ledger--refresh)
      t))))

(defun t3-code-ledger-open ()
  "Open the thread or toggle the section at point."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (domain-id (cdr-safe id)))
    (cond
     ((null id) (user-error "No T3 thread at point"))
     ((button-at (point)) (push-button))
     ((eq domain-id :environment)
      (user-error "Choose a thread below this environment"))
     ((eq domain-id :truncated)
      (user-error "Some projects or threads are omitted by bridge limits"))
     ((and (not (stringp domain-id)) (t3-code-ledger--toggle-row id)) nil)
     (t
      (pcase-let ((`(,env . ,thread) (t3-code-ledger--thread-at-point)))
        (t3-code-thread-open env thread))))))

(defun t3-code-ledger-toggle ()
  "Collapse or expand the section or agent group at point."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (unless (t3-code-ledger--toggle-row (tabulated-list-get-id))
    (user-error "No collapsible T3 menu at point")))

(defun t3-code-ledger-toggle-working ()
  "Toggle the Working section of the environment at point."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (t3-code-ledger--toggle-section
   (t3-code-environment-id (t3-code-ledger-environment-at-point)) :working))

(defun t3-code-ledger-toggle-settled ()
  "Toggle the Settled section of the environment at point."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (t3-code-ledger--toggle-section
   (t3-code-environment-id (t3-code-ledger-environment-at-point)) :settled))

(defun t3-code-ledger-toggle-snoozed ()
  "Toggle the Snoozed section of the environment at point."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (t3-code-ledger--toggle-section
   (t3-code-environment-id (t3-code-ledger-environment-at-point)) :snoozed))

(defun t3-code-ledger--dispatch (type message)
  "Dispatch command TYPE for the thread at point, reporting MESSAGE."
  (pcase-let ((`(,env . ,thread) (t3-code-ledger--thread-at-point)))
    (t3-code-send-command
     env (list :type type :threadId (plist-get thread :id))
     (lambda (_result error)
       (message (if error "T3 %s failed: %s" "%s")
                (if error type message)
                (or (plist-get error :message) error))))))

(defun t3-code-ledger-pin ()
  "Pin or unpin the thread at point."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (pcase-let ((`(,_env . ,thread) (t3-code-ledger--thread-at-point)))
    (if (eq (plist-get thread :pinned) t)
        (t3-code-ledger--dispatch "thread.unpin" "T3 thread unpinned")
      (t3-code-ledger--dispatch "thread.pin" "T3 thread pinned"))))

(defun t3-code-ledger-archive ()
  "Archive the thread at point."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (t3-code-ledger--dispatch "thread.archive" "T3 thread archived"))

(defun t3-code-ledger-describe-thread ()
  "Show all metadata for the row at point, including hidden columns."
  (declare (modes t3-code-ledger-mode))
  (interactive)
  (let ((columns (cadr (assoc (tabulated-list-get-id) tabulated-list-entries))))
    (unless columns (user-error "Choose a thread first"))
    (with-help-window "*T3 thread details*"
      (dotimes (index (length columns))
        (let ((value (aref columns index)))
          (princ (format "%-10s %s\n" (aref t3-code-ledger--column-names index)
                         (if (consp value) (car value) value))))))))

(declare-function t3-code-new-thread "t3-code" (&optional choose project environment))

(defun t3-code-ledger-new-thread (&optional arg)
  "Start a thread in the row's environment and project; ARG picks settings."
  (declare (modes t3-code-ledger-mode))
  (interactive "P")
  (let* ((env (t3-code-ledger-environment-at-point))
         (domain-id (cdr-safe (tabulated-list-get-id)))
         (entry (and (stringp domain-id) (t3-code-store-find-thread env domain-id)))
         (default-directory
          (or (when-let* ((thread (cdr entry))
                          (dir (t3-code-directory-name env (plist-get thread :path))))
                dir)
              default-directory)))
    (t3-code-new-thread arg (unless arg (car entry)) env)))

(defun t3-code-ledger--revert (&optional _ignore-auto _noconfirm)
  "Refresh all ready connections in this ledger.
With prefix argument (`\\[universal-argument] \\[revert-buffer]'), restart the
root bridge (prompting for a new token if authentication failed, or always
with double prefix).  Plain refresh never prompts for a token."
  (let ((root t3-code-ledger--root)
        (restart current-prefix-arg))
    (cond
     (restart
      (t3-code-reconnect root (equal restart '(16))))
     ((eq (t3-code-environment-state root) 'ready)
      (t3-code-store-refresh-fleet root))
     ((t3-code-auth-failed-p root)
      (user-error "T3 authentication failed; press R or C-u g to reconnect with a new token"))
     (t
      (user-error "T3 bridge is not ready; use C-u g to reconnect (or R for a new token)")))))

;;;; Live updates

(defun t3-code-ledger--buffer-name (root)
  "Return the canonical ledger buffer name for ROOT."
  (format "*t3 ledger: %s*" (t3-code-environment-id root)))

(defun t3-code-ledger--refresh-for (environment &rest _)
  "Refresh the live ledger buffer owning ENVIRONMENT, if any."
  (when-let* ((root (t3-code-store-fleet-root environment))
              (buffer (get-buffer (t3-code-ledger--buffer-name root))))
    (with-current-buffer buffer
      (when (derived-mode-p 't3-code-ledger-mode)
        (t3-code-ledger--refresh)
        (force-mode-line-update)))))

(add-hook 't3-code-environment-state-hook #'t3-code-ledger--refresh-for)
(add-hook 't3-code-store-shell-hook #'t3-code-ledger--refresh-for)
(add-hook 't3-code-store-fleet-hook #'t3-code-ledger--refresh-for)

;;;; Mode & entry

(defvar-keymap t3-code-ledger-mode-map
  :parent tabulated-list-mode-map
  "S" nil
  "{" nil
  "}" nil
  "RET" #'t3-code-ledger-open
  "TAB" #'t3-code-ledger-toggle
  "<tab>" #'t3-code-ledger-toggle
  "R" 't3-code-reconnect-with-token
  "w" #'t3-code-ledger-toggle-working
  "s" #'t3-code-ledger-toggle-settled
  "z" #'t3-code-ledger-toggle-snoozed
  "I" #'t3-code-ledger-describe-thread
  "+" #'t3-code-ledger-pin
  "v" #'t3-code-ledger-archive
  "N" #'t3-code-ledger-new-thread
  "/" 't3-code-search-threads
  "j" 't3-code-switch-thread
  "r" 't3-code-resume
  "C-c C-n" #'t3-code-ledger-new-thread
  "C-c C-j" 't3-code-switch-thread
  "C-c C-r" 't3-code-resume)

(define-derived-mode t3-code-ledger-mode tabulated-list-mode "T3-Ledger"
  "Major mode for the read-only T3 thread ledger.
\\{t3-code-ledger-mode-map}"
  :interactive nil
  (setq t3-code-ledger--folds (make-hash-table :test #'equal))
  (setq-local revert-buffer-function #'t3-code-ledger--revert)
  (t3-code-ledger--configure-columns)
  (setq header-line-format '(:eval (t3-code-ledger--header-line)))
  (setq-local tabulated-list-printer #'t3-code-ledger--print-entry)
  (add-hook 'window-size-change-functions #'t3-code-ledger--window-change nil t)
  (add-hook 'window-buffer-change-functions #'t3-code-ledger--window-change nil t))

(defun t3-code-ledger-open-buffer (environment)
  "Display the unified ledger for ENVIRONMENT's fleet."
  (let* ((root (t3-code-store-fleet-root environment))
         (buffer (get-buffer-create (t3-code-ledger--buffer-name root))))
    (with-current-buffer buffer
      (unless (derived-mode-p 't3-code-ledger-mode)
        (t3-code-ledger-mode))
      (setq t3-code-ledger--root root)
      (t3-code-ledger--refresh))
    (t3-code-thread-display-other-buffer buffer)
    buffer))

(provide 't3-code-ledger)
;;; t3-code-ledger.el ends here
