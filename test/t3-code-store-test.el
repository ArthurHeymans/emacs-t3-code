;;; t3-code-store-test.el --- Shared store and fleet discovery tests  -*- lexical-binding: t; -*-

(require 'ert)
(require 't3-code-store)
(require 't3-code-thread)
(require 'tramp)

(defun t3-code-test--shell (statuses)
  "Return a shell payload with one thread per (ID STATUS) in STATUSES."
  (list :projects
        (list (list :id "p" :name "owner/repo" :root "/work/repo"
                    :threads (mapcar (lambda (entry)
                                       (list :id (car entry) :title (car entry)
                                             :status (cadr entry)
                                             :path (or (nth 2 entry) "/work/repo")
                                             :unread (nth 3 entry)))
                                     statuses)))))

(defmacro t3-code-test--with-catalog (&rest body)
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

(defun t3-code-test--catalog-message (&rest records)
  "Return an authoritative snapshot containing RECORDS."
  (list :kind "snapshot" :payload (list :environments records)))

(ert-deftest t3-code-test-store-announces-noteworthy-transitions-only ()
  (let ((environment (t3-code-environment-create :id "shell"))
        (t3-code-notify 'message)
        (t3-code-store-shell-hook (list #'t3-code-store--announce-changes))
        (t3-code-store-thread-visible-function (lambda (&rest _) nil))
        messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args) (push (apply #'format format args) messages))))
      (t3-code-store--receive-shell
       environment (list :kind "snapshot"
                         :payload (t3-code-test--shell '(("a" "running")
                                                         ("b" "running")
                                                         ("c" "idle")))))
      (should-not messages)
      (t3-code-store--receive-shell
       environment (list :kind "event"
                         :payload (t3-code-test--shell '(("a" "idle")
                                                         ("b" "waiting-approval")
                                                         ("c" "idle"))))))
    (should (equal (sort messages #'string<)
                   '("T3: “a” finished" "T3: “b” needs your attention")))))

(ert-deftest t3-code-test-store-finds-project-counts-and-indicator ()
  (let ((environment (t3-code-environment-create :id "shell")))
    (t3-code-store-set-shell
     environment
     (t3-code-test--shell '(("a" "running" "/work/repo")
                            ("b" "idle" "/work/wt/feature" t)
                            ("c" "idle" "/work/repo" :false))))
    (should (equal (plist-get (t3-code-store-project-for-directory environment "/work/repo/src/")
                              :id)
                   "p"))
    (should (equal (plist-get (t3-code-store-project-for-directory environment "/work/wt/feature")
                              :id)
                   "p"))
    (should-not (t3-code-store-project-for-directory environment "/elsewhere"))
    (should (equal (t3-code-store-counts environment) '(1 . 1)))
    (let ((t3-code-thread--environment environment))
      (should (equal (substring-no-properties (t3-code-thread--indicator))
                     "1 active · 1 done")))
    (should (equal (plist-get (cdr (t3-code-store-find-thread environment "b")) :path)
                   "/work/wt/feature"))))

(ert-deftest t3-code-test-store-marks-unread-visited-without-mutating-shell ()
  (let* ((environment (t3-code-environment-create
                       :id "shell" :state 'ready :capabilities '(:threadLifecycle t)))
         (shell (t3-code-test--shell '(("b" "idle" "/work/repo" t))))
         requests)
    (t3-code-store-set-shell environment shell)
    (cl-letf (((symbol-function 't3-code-request)
               (lambda (_environment operation input _callback)
                 (push (list operation input) requests))))
      (t3-code-store-mark-visited environment "b")
      (t3-code-store-mark-visited environment "b"))
    (should (= (length requests) 1))
    (should (equal (plist-get (plist-get (cadr (car requests)) :command) :type)
                   "thread.visit"))
    ;; Unread count drops without mutating the cached shell plist in place.
    (should (equal (t3-code-store-counts environment) '(0 . 0)))
    (should (eq (plist-get (cdr (t3-code-store-find-thread environment "b")) :unread) t))))

(ert-deftest t3-code-test-store-opening-records-first-visit-from-server-time ()
  (let ((environment (t3-code-environment-create
                      :id "shell" :state 'ready :capabilities '(:threadLifecycle t)))
        requests)
    (t3-code-store-set-shell environment (t3-code-test--shell '(("b" "idle" "/work/repo" :false))))
    (plist-put (cdr (t3-code-store-find-thread environment "b"))
               :updatedAt "2999-01-01T00:00:00.000Z")
    (cl-letf (((symbol-function 't3-code-request)
               (lambda (_environment _operation input _callback)
                 (push (plist-get input :command) requests))))
      (t3-code-store-mark-visited environment "b")
      (should-not requests)
      (t3-code-store-mark-visited environment "b" t)
      (t3-code-store-mark-visited environment "b" t))
    (should (= (length requests) 1))
    (should (equal (plist-get (car requests) :visitedAt) "2999-01-01T00:00:00.000Z"))))

(ert-deftest t3-code-test-store-queries-do-not-materialize-all-entries ()
  (let* ((first (list :id "first" :status "running" :unread t))
         (last '(:id "last" :status "waiting-approval" :unread :false))
         (project (list :id "p2" :threads (list last)))
         (environment (t3-code-environment-create :id "queries")))
    (t3-code-store-set-shell
     environment
     (list :projects (list (list :id "empty")
                           (list :id "p1" :threads (list first)) project)))
    (cl-letf (((symbol-function 't3-code-store-entries)
               (lambda (&rest _) (ert-fail "Store query materialized all entries"))))
      (let ((found (t3-code-store-find-thread environment "last")))
        (should (eq (car found) project))
        (should (eq (cdr found) last)))
      (should-not (t3-code-store-find-thread environment "missing"))
      (should (equal (t3-code-store-counts environment) '(2 . 1))))))

(ert-deftest t3-code-test-store-queries-avoid-per-thread-consing ()
  (let ((environment (t3-code-environment-create :id "perf")))
    (t3-code-store-set-shell
     environment
     (list :projects
           (list (list :threads
                       (cl-loop for i below 2000 collect
                                (list :id (number-to-string i)
                                      :status "idle"))))))
    (let* ((before (car (memory-use-counts)))
           (entry (t3-code-store-find-thread environment "0"))
           (counts (t3-code-store-counts environment))
           (conses (- (car (memory-use-counts)) before)))
      (should (equal (plist-get (cdr entry) :id) "0"))
      (should (equal counts '(0 . 0)))
      (when (and (byte-code-function-p (symbol-function 't3-code-store-find-thread))
                 (byte-code-function-p (symbol-function 't3-code-store-counts)))
        (should (< conses 2000))))))

(ert-deftest t3-code-test-store-discovery-attaches-without-editor-credentials ()
  (t3-code-test--with-catalog
    (cl-letf (((symbol-function 't3-code--configured-credential)
               (lambda (&rest _) (ert-fail "Discovery requested a remote token"))))
      (t3-code-store--receive-catalog
       root (t3-code-test--catalog-message
             '(:id "remote" :label "Devbox" :endpoint "https://devbox:3773")))
      (let* ((remote (car (t3-code-store-fleet-children root)))
             (attach (car sent)))
        (should (equal (t3-code-environment-label remote) "Devbox"))
        (should (eq (t3-code-environment-parent remote) root))
        (should (equal (plist-get attach :operation) "environment.attach"))
        (should (equal (plist-get attach :input)
                       '(:environmentId "remote" :clientEnvironmentId "local::remote" :generation 1)))
        ;; Idempotent reconciliation does not reattach.
        (t3-code-store--receive-catalog
         root (t3-code-test--catalog-message
               '(:id "remote" :label "Renamed" :endpoint "https://devbox:3773")))
        (should (= (length sent) 1))
        (should (equal (t3-code-environment-label remote) "Renamed"))
        ;; Disabling a remote disconnects only that child.
        (t3-code-store--receive-catalog
         root (t3-code-test--catalog-message
               '(:id "remote" :label "Devbox" :endpoint "https://devbox:3773" :enabled :false)))
        (should-not (t3-code-store-fleet-children root))
        (should-not (t3-code-environment-process remote))
        (should (equal (plist-get (car sent) :operation) "environment.detach"))
        (should (eq (t3-code-environment-process root) 'bridge))
        ;; Restoring an identity reuses open views' environment/subscriptions.
        (t3-code-store--receive-catalog
         root (t3-code-test--catalog-message
               '(:id "remote" :label "Devbox" :endpoint "https://devbox:3773")))
        (should (eq (car (t3-code-store-fleet-children root)) remote))
        (should (= (t3-code-environment-generation remote) 2))))))

(ert-deftest t3-code-test-store-routes-protocol-and-isolates-child-failure ()
  (t3-code-test--with-catalog
    (t3-code-store--receive-catalog
     root (t3-code-test--catalog-message '(:id "remote" :endpoint "https://devbox:3773")))
    (let ((remote (car (t3-code-store-fleet-children root))))
      (t3-code--dispatch
       root '(:kind "environment.message" :environmentId "local::remote" :generation 1
              :message (:kind "ready" :protocolVersion 1 :environmentId "local::remote"
                        :bridgeVersion "test" :pinnedT3Version "test" :serverVersion "test"
                        :capabilities (:shell t :threads t))))
      (should (eq (t3-code-environment-state remote) 'ready))
      (should (equal (plist-get (car sent) :kind) "environment.send"))
      (should (equal (plist-get (car sent) :environmentId) "local::remote"))
      (should (equal (plist-get (plist-get (car sent) :message) :stream) "shell"))
      ;; Late error from a previous generation is ignored.
      (t3-code--dispatch
       root '(:kind "environment.message" :environmentId "local::remote" :generation 0
              :message (:kind "fatal" :code "old" :message "Previous connection")))
      (should (eq (t3-code-environment-state remote) 'ready))
      (t3-code--dispatch
       root '(:kind "environment.message" :environmentId "local::remote" :generation 1
              :message (:kind "fatal" :code "remote-exit" :message "Remote disconnected")))
      (should (eq (t3-code-environment-state remote) 'disconnected))
      (should (eq (t3-code-environment-state root) 'ready))
      (should (eq (t3-code-environment-process root) 'bridge)))))

(ert-deftest t3-code-test-store-reconnect-resumes-remote-subscriptions ()
  (t3-code-test--with-catalog
    (let ((snapshot (t3-code-test--catalog-message
                     '(:id "remote" :endpoint "https://devbox:3773"))))
      (t3-code-store--receive-catalog root snapshot)
      (let ((remote (car (t3-code-store-fleet-children root))))
        (setf (t3-code-environment-process root) nil)
        (t3-code--set-state root 'disconnected)
        (should-not (t3-code-environment-process remote))
        (setf (t3-code-environment-process root) 'bridge)
        (t3-code--set-state root 'ready)
        (t3-code-store--receive-catalog root snapshot)
        (should (= (t3-code-environment-generation remote) 2))
        (should (seq-some (lambda (record)
                            (equal (plist-get record :operation) "environment.attach")) sent))
        (should (= (hash-table-count (t3-code-environment-subscriptions remote)) 1))))))

(ert-deftest t3-code-test-store-failed-visit-rolls-back-unread-watermark ()
  (let ((environment (t3-code-environment-create
                      :id "visit-err" :state 'ready :capabilities '(:threadLifecycle t)))
        cb)
    (t3-code-store-set-shell environment (t3-code-test--shell '(("b" "idle" "/work/repo" t))))
    (cl-letf (((symbol-function 't3-code-request)
               (lambda (_env _op _input callback) (setq cb callback)))
              ((symbol-function 'message) #'ignore))
      (t3-code-store-mark-visited environment "b")
      (should (equal (t3-code-store-counts environment) '(0 . 0)))
      (funcall cb nil '(:message "bridge-exit"))
      (should (equal (t3-code-store-counts environment) '(0 . 1))))))

(ert-deftest t3-code-test-store-cold-tramp-entry-waits-via-hooks-not-polling ()
  (t3-code-test--with-catalog
    (let (selected timers deferred)
      (setf (t3-code-environment-capabilities root) '(:environments t))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (delay repeat fn &rest args)
                   ;; Must be one-shot timers only, never a repeating poll timer.
                   (should-not repeat)
                   (if (equal delay 0)
                       (push (cons fn args) deferred)
                     (push 'timeout timers))
                   'timer))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 't3-code-store-when-shell)
                 (lambda (environment callback &rest _) (funcall callback t))))
        (t3-code-store-when-directory root "/ssh:me@devbox:/srv/app/"
                                      (lambda (environment _ready) (setq selected environment)))
        (should-not selected)
        (should (= (length timers) 1))
        (t3-code-store--receive-catalog
         root (t3-code-test--catalog-message
               '(:id "remote" :endpoint "https://devbox:3773")))
        ;; Deferred out of the hook/process filter.
        (should-not selected)
        (dolist (call (nreverse deferred)) (apply (car call) (cdr call)))
        (should (eq selected (car (t3-code-store-fleet-children root))))
        (should (equal (t3-code-file-prefix selected) "/ssh:me@devbox:"))))))

(provide 't3-code-store-test)
;;; t3-code-store-test.el ends here
