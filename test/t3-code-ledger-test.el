;;; t3-code-ledger-test.el --- Unified ledger tests -*- lexical-binding: t; -*-

(require 'ert)
(require 't3-code)
(require 'tramp)

(defmacro t3-code-test--with-ledger-catalog (&rest body)
  "Run BODY with a live simulated primary bridge and captured outbound records."
  (declare (indent 0) (debug t))
  `(let* ((t3-code--environments (make-hash-table :test #'equal))
          (root (t3-code-environment-create :id "local" :endpoint "http://localhost:3773"
                                            :directory temporary-file-directory
                                            :state 'ready :process 'bridge))
          sent)
     (puthash "local" root t3-code--environments)
     (cl-letf (((symbol-function 'process-live-p) (lambda (process) (eq process 'bridge)))
               ((symbol-function 'process-send-string)
                (lambda (_process text) (push (t3-code--json-parse text) sent))))
       ,@body)))

(ert-deftest t3-code-test-ledger-builds-rows-and-hides-settled-and-working ()
  (let ((root (t3-code-environment-create :id "local" :endpoint "http://localhost:3773"
                                          :state 'ready)))
    (t3-code-store-set-shell
     root
     '(:projects
       ((:id "p1" :name "owner/repo" :root "/work/repo"
         :threads ((:id "active-1" :title "Fix bug" :status "idle" :settled :false
                    :additions 10 :deletions 2)
                   (:id "work-1" :title "Running task" :status "running" :settled :false)
                   (:id "appr-1" :title "Needs ok" :status "waiting-approval" :settled :false)
                   (:id "settled-1" :title "Old task" :status "idle" :settled t)
                   (:id "snoozed-1" :title "Later" :status "idle" :settled :false
                    :snoozedUntil "2999-01-01T00:00:00.000Z"))))))
    (with-temp-buffer
      (t3-code-ledger-mode)
      (setq t3-code-ledger--root root)
      (t3-code-ledger--refresh)
      (should (assoc '("local" . "active-1") tabulated-list-entries))
      (should (assoc '("local" . "appr-1") tabulated-list-entries))
      (should-not (assoc '("local" . "work-1") tabulated-list-entries))
      (should-not (assoc '("local" . "settled-1") tabulated-list-entries))
      (should-not (assoc '("local" . "snoozed-1") tabulated-list-entries))
      (t3-code-ledger-toggle-working)
      (should (assoc '("local" . "work-1") tabulated-list-entries))
      (t3-code-ledger-toggle-settled)
      (should (assoc '("local" . "settled-1") tabulated-list-entries))
      (t3-code-ledger-toggle-snoozed)
      (should (assoc '("local" . "snoozed-1") tabulated-list-entries)))))

(ert-deftest t3-code-test-ledger-working-fold-is-per-environment ()
  (t3-code-test--with-ledger-catalog
    (let ((remote (t3-code-environment-create :id "remote" :parent root
                                              :endpoint "https://devbox:3773"))
          (shell '(:projects ((:id "project" :threads ((:id "busy" :status "running")))))))
      (t3-code-store-set-fleet-children root (list remote))
      (t3-code-store-set-shell root shell)
      (t3-code-store-set-shell remote shell)
      (with-temp-buffer
        (t3-code-ledger-mode)
        (setq t3-code-ledger--root root)
        (t3-code-ledger--refresh)
        (should-not (assoc '("remote" . "busy") tabulated-list-entries))
        (should (t3-code-ledger--goto-id '("remote" . :working)))
        (t3-code-ledger-open)
        (should (assoc '("remote" . "busy") tabulated-list-entries))
        (should-not (assoc '("local" . "busy") tabulated-list-entries))
        (should (t3-code-ledger--goto-id '("local" . :working)))
        (t3-code-ledger-toggle-working)
        (should (assoc '("local" . "busy") tabulated-list-entries))
        (should (assoc '("remote" . "busy") tabulated-list-entries))
        (should (t3-code-ledger--goto-id '("remote" . :working)))
        (t3-code-ledger-open)
        (should-not (assoc '("remote" . "busy") tabulated-list-entries))
        (should (assoc '("local" . "busy") tabulated-list-entries))))))

(ert-deftest t3-code-test-ledger-groups-agents-and-surfaces-approval-descendant ()
  (let ((root (t3-code-environment-create :id "local" :endpoint "http://localhost:3773"
                                          :state 'ready)))
    (t3-code-store-set-shell
     root
     '(:projects
       ((:id "p1" :name "App" :root "/work/app"
         :threads ((:id "parent" :title "Parent" :status "idle" :settled :false)
                   (:id "child" :title "Subagent" :status "waiting-approval"
                    :relationshipToParent "subagent" :parentThreadId "parent"))))))
    (with-temp-buffer
      (t3-code-ledger-mode)
      (setq t3-code-ledger--root root)
      (t3-code-ledger--refresh)
      ;; Parent stays in active section because child needs approval; child starts folded.
      (should (assoc '("local" . "parent") tabulated-list-entries))
      (should-not (assoc '("local" . "child") tabulated-list-entries))
      (should (t3-code-ledger--goto-id '("local" . "parent")))
      (t3-code-ledger-toggle)
      (should (assoc '("local" . "child") tabulated-list-entries)))))

(ert-deftest t3-code-test-ledger-same-thread-id-has-distinct-rows-and-actions ()
  (t3-code-test--with-ledger-catalog
    (let* ((remote (t3-code-environment-create :id "remote" :endpoint "https://devbox:3773"
                                               :parent root :label "Devbox" :state 'ready))
           (projects '((:id "project" :name "App" :root "/srv/app"
                        :threads ((:id "same-thread" :title "Fix" :path "/srv/app"
                                   :status "idle" :settled :false)))))
           opened dispatched)
      (puthash "remote" remote t3-code--environments)
      (t3-code-store-set-fleet-children root (list remote))
      (t3-code-store-set-shell root (list :projects projects))
      (t3-code-store-set-shell remote (list :projects projects))
      (with-temp-buffer
        (t3-code-ledger-mode)
        (setq t3-code-ledger--root root)
        (t3-code-ledger--refresh)
        (should (assoc '("local" . "same-thread") tabulated-list-entries))
        (should (assoc '("remote" . "same-thread") tabulated-list-entries))
        (should (t3-code-ledger--goto-id '("remote" . "same-thread")))
        (cl-letf (((symbol-function 't3-code-thread-open)
                   (lambda (environment thread) (setq opened (list environment thread))))
                  ((symbol-function 't3-code-send-command)
                   (lambda (environment command &rest _) (setq dispatched (list environment command)))))
          (t3-code-ledger-open)
          (should (eq (car opened) remote))
          (t3-code-ledger-pin)
          (should (eq (car dispatched) remote))
          (should (equal (plist-get (cadr dispatched) :threadId) "same-thread"))
          (should (equal (tabulated-list-get-id) '("remote" . "same-thread"))))))))

(ert-deftest t3-code-test-ledger-reconnect-and-token-recovery ()
  (let* ((root (t3-code-environment-create
                :id "local" :endpoint "http://localhost:3773"
                :state 'disconnected
                :fatal-error '(:code "authentication-failed" :message "Token rejected")))
         reconnected)
    (with-temp-buffer
      (t3-code-ledger-mode)
      (setq t3-code-ledger--root root)
      (t3-code-ledger--refresh)
      ;; Header explains the failure.
      (should (string-match-p "Token rejected" (t3-code-ledger--header-line)))
      ;; Plain g when disconnected never prompts for a token, and explains recovery.
      (cl-letf (((symbol-function 'read-passwd)
                 (lambda (&rest _) (ert-fail "Plain g must not prompt"))))
        (let ((err (should-error (t3-code-ledger-reconnect) :type 'user-error)))
          (should (string-match-p "new token" (error-message-string err)))))
      ;; C-u g calls t3-code-reconnect; R forces token prompt.
      (cl-letf (((symbol-function 't3-code-reconnect)
                 (lambda (env &optional prompt) (push (list env prompt) reconnected))))
        (t3-code-ledger-reconnect '(4))
        (t3-code-ledger-reconnect-with-token))
      (should (equal (nreverse reconnected)
                     (list (list root nil) (list root t)))))))

(ert-deftest t3-code-test-ledger-columns-adapt-and-describe-shows-all-metadata ()
  (let ((root (t3-code-environment-create :id "local" :endpoint "http://localhost:3773"
                                          :state 'ready)))
    (t3-code-store-set-shell
     root
     '(:projects ((:id "p1" :name "App" :root "/work/app"
                   :threads ((:id "t1" :title "Title" :status "idle"
                              :provider "pi" :model "opus" :worktree "feat"))))))
    (with-temp-buffer
      (t3-code-ledger-mode)
      (setq t3-code-ledger--root root)
      (t3-code-ledger--configure-columns 50)
      (should (= (length tabulated-list-format) 3))
      (t3-code-ledger--configure-columns 180)
      (should (= (length tabulated-list-format) 9))
      (t3-code-ledger--refresh)
      (should (t3-code-ledger--goto-id '("local" . "t1")))
      (save-window-excursion
        (t3-code-ledger-describe-thread)
        (with-current-buffer "*T3 thread details*"
          (should (string-match-p "Provider.*pi" (buffer-string)))
          (should (string-match-p "Model.*opus" (buffer-string))))))))

(ert-deftest t3-code-test-ledger-opening-a-chat-keeps-the-chat-intact ()
  (t3-code-test--with-ledger-catalog
    (save-window-excursion
      (let* ((t3-code--thread-buffers (make-hash-table :test #'equal))
             (t3-code-tramp-default-method "ssh")
             (t3-code-input-window-display 'hidden)
             (remote (t3-code-environment-create
                      :id "remote" :endpoint "https://devbox:3773" :parent root
                      :process 'bridge :state 'ready :capabilities '(:threads t :shell t)))
             (thread '(:id "open-thread" :title "Open remote" :path "/srv/app" :status "idle"))
             (ledger (generate-new-buffer " *ledger-open-test*")))
        (t3-code-store-set-fleet-children root (list remote))
        (t3-code-store-set-shell
         remote (list :projects (list (list :id "project" :name "App" :threads (list thread)))))
        (unwind-protect
            (progn
              (switch-to-buffer ledger)
              (t3-code-ledger-mode)
              (setq t3-code-ledger--root root)
              (t3-code-ledger--refresh)
              (should (t3-code-ledger--goto-id '("remote" . "open-thread")))
              (t3-code-ledger-open)
              (should (derived-mode-p 't3-code-thread-mode))
              (should (equal default-directory "/ssh:devbox:/srv/app/"))
              (should-not tabulated-list-entries)
              (with-current-buffer ledger
                (should (assoc '("remote" . "open-thread") tabulated-list-entries))))
          (when-let* ((buffer (t3-code-thread-buffer remote "open-thread")))
            (kill-buffer buffer))
          (when (buffer-live-p ledger) (kill-buffer ledger)))))))

(ert-deftest t3-code-test-ledger-switcher-disambiguates-identical-labels ()
  (t3-code-test--with-ledger-catalog
    (let ((first (t3-code-environment-create :id "first" :label "Devbox" :parent root))
          (second (t3-code-environment-create :id "second" :label "Devbox" :parent root))
          (projects '((:name "App" :threads ((:id "same" :title "Fix" :status "idle")))))
          opened)
      (t3-code-store-set-fleet-children root (list first second))
      (t3-code-store-set-shell first (list :projects projects))
      (t3-code-store-set-shell second (list :projects projects))
      (cl-letf (((symbol-function 't3-code--current-environment) (lambda () root))
                ((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (let ((names (funcall table "" nil t)))
                     (should (= (length (delete-dups (copy-sequence names))) 2))
                     (cadr names))))
                ((symbol-function 't3-code-thread-open)
                 (lambda (environment &rest _) (setq opened environment))))
        (t3-code-switch-thread)
        (should (eq opened second))))))

(ert-deftest t3-code-test-ledger-starts-first-thread-on-environment-heading ()
  (t3-code-test--with-ledger-catalog
    (let ((remote (t3-code-environment-create :id "remote" :endpoint "https://devbox:3773"
                                              :parent root :state 'ready))
          selected)
      (t3-code-store-set-fleet-children root (list remote))
      (t3-code-store-set-shell
       remote '(:projects ((:id "project" :name "Empty" :root "/srv/empty" :threads nil))))
      (with-temp-buffer
        (t3-code-ledger-mode)
        (setq t3-code-ledger--root root)
        (t3-code-ledger--refresh)
        (should (t3-code-ledger--goto-id '("remote" . :environment)))
        (cl-letf (((symbol-function 't3-code-new-thread)
                   (lambda (arg project env) (setq selected (list arg project env)))))
          (t3-code-ledger-new-thread t)
          (should (equal selected (list t nil remote))))))))

(ert-deftest t3-code-test-ledger-ssh-cwd-selects-rpc-chat-on-a-forwarded-host ()
  (t3-code-test--with-ledger-catalog
    (save-window-excursion
      (let* ((tramp-methods (cons (cons "rpc" (cdr (assoc "ssh" tramp-methods))) tramp-methods))
             (tramp-default-proxies-alist nil)
             (t3-code--thread-buffers (make-hash-table :test #'equal))
             (t3-code-input-window-display 'always)
             (t3-code-default-endpoint (t3-code-environment-endpoint root))
             (t3-code-file-prefixes '(("http://localhost:4000" . "/ssh:jump|rpc:me@devbox:"))))
        (puthash t3-code-default-endpoint root t3-code--environments)
        (t3-code-store--receive-catalog
         root '(:kind "snapshot"
                :payload (:environments ((:id "remote" :endpoint "http://localhost:4000")))))
        (let ((remote (car (t3-code-store-fleet-children root))))
          (setf (t3-code-environment-state remote) 'ready
                (t3-code-environment-capabilities remote) '(:threads t :shell t))
          (t3-code-store-set-shell
           remote
           '(:projects ((:id "project" :name "App" :root "/srv/app"
                         :threads ((:id "rpc-chat" :title "Fix" :path "/srv/app"
                                    :status "idle"))))))
          (unwind-protect
              (cl-letf (((symbol-function 't3-code--project-root)
                         (lambda (_) "/ssh:jump|ssh:me@devbox:/srv/app/")))
                (with-temp-buffer
                  (setq default-directory "/ssh:jump|ssh:me@devbox:/srv/app/src/")
                  (t3-code)
                  (should (derived-mode-p 't3-code-thread-mode))
                  (should (eq t3-code-thread--environment remote))
                  (should (equal t3-code-thread--thread-id "rpc-chat"))
                  (should (equal default-directory "/ssh:jump|rpc:me@devbox:/srv/app/"))
                  (should (equal (with-current-buffer t3-code-thread--composer default-directory)
                                 "/ssh:jump|rpc:me@devbox:/srv/app/"))))
            (when-let* ((buffer (t3-code-thread-buffer remote "rpc-chat")))
              (kill-buffer buffer))))))))

(provide 't3-code-ledger-test)
;;; t3-code-ledger-test.el ends here
