;;; t3-code-core-test.el --- Tests for t3-code-core  -*- lexical-binding: t; -*-

(require 'ert)
(require 't3-code-core)
(require 'tramp)

(ert-deftest t3-code-test-accumulates-split-lines ()
  (let* ((first (t3-code--accumulate-line-chunks nil "{\"kind\":\"rea"))
         (second (t3-code--accumulate-line-chunks
                  (cdr first) "dy\"}\n{\"kind\":\"event\"}\npartial")))
    (should-not (car first))
    (should (equal (car second)
                   '("{\"kind\":\"ready\"}" "{\"kind\":\"event\"}")))
    (should (equal (t3-code--line-chunks-string (cdr second)) "partial"))))

(ert-deftest t3-code-test-json-round-trip ()
  (let* ((object '(:kind "request" :id "request-1"
                   :input (:enabled t :disabled :false :missing nil)))
         (parsed (t3-code--json-parse (string-trim-right
                                      (t3-code--json-line object)))))
    (should (equal (plist-get parsed :kind) "request"))
    (should (eq (plist-get (plist-get parsed :input) :enabled) t))
    (should (eq (plist-get (plist-get parsed :input) :disabled) :false))
    (should-not (plist-get (plist-get parsed :input) :missing))))

(ert-deftest t3-code-test-ready-validates-generation-independent-handshake ()
  (let ((environment (t3-code-environment-create :id "local")))
    (t3-code--handle-ready
     environment
     '(:kind "ready" :protocolVersion 1 :environmentId "local"
       :bridgeVersion "1" :pinnedT3Version "abc" :serverVersion "2"
       :capabilities (:shell t)))
    (should (eq (t3-code-environment-state environment) 'ready))
    (should (equal (t3-code-environment-pinned-t3-version environment) "abc"))))

(ert-deftest t3-code-test-ready-rejects-protocol-skew ()
  (let ((environment (t3-code-environment-create :id "local")))
    (should-error
     (t3-code--handle-ready
      environment '(:kind "ready" :protocolVersion 2 :environmentId "local")))))

(ert-deftest t3-code-test-request-correlation ()
  (let ((environment (t3-code-environment-create :id "local"))
        received)
    (puthash "request-1" (lambda (result error)
                           (setq received (list result error)))
             (t3-code-environment-pending environment))
    (t3-code--handle-response
     environment '(:kind "response" :id "request-1" :result (:ok t)))
    (should (equal received '((:ok t) nil)))
    (should (= (hash-table-count (t3-code-environment-pending environment)) 0))))

(ert-deftest t3-code-test-subscription-ignores-duplicates-and-stale-generations ()
  (let* ((environment (t3-code-environment-create :id "local" :generation 2))
         (seen nil)
         (subscription
          (t3-code-subscription-create
           :id "shell:null" :kind "shell" :sequence 10
           :callback (lambda (message) (push message seen)))))
    (puthash "shell:null" subscription
             (t3-code-environment-subscriptions environment))
    (t3-code--handle-subscription-message
     environment '(:kind "event" :subscriptionId "shell:null"
                    :generation 1 :sequence 11 :payload (:old t)))
    (t3-code--handle-subscription-message
     environment '(:kind "event" :subscriptionId "shell:null"
                    :generation 2 :sequence 10 :payload (:duplicate t)))
    (t3-code--handle-subscription-message
     environment '(:kind "event" :subscriptionId "shell:null"
                    :generation 2 :sequence 11 :payload (:new t)))
    (should (= (length seen) 1))
    (should (= (t3-code-subscription-sequence subscription) 11))))

(ert-deftest t3-code-test-synchronized-same-sequence-is-delivered ()
  (let* ((environment (t3-code-environment-create
                       :id "local" :generation 2 :state 'repairing))
         (seen nil)
         (subscription
          (t3-code-subscription-create
           :id "shell:null" :kind "shell" :sequence 10
           :callback (lambda (message) (push (plist-get message :kind) seen)))))
    (puthash "shell:null" subscription
             (t3-code-environment-subscriptions environment))
    (t3-code--handle-subscription-message
     environment '(:kind "synchronized" :subscriptionId "shell:null"
                    :generation 2 :sequence 10))
    (should (equal seen '("synchronized")))
    (should (t3-code-subscription-synchronized subscription))
    (should (eq (t3-code-environment-state environment) 'ready))))

(ert-deftest t3-code-test-sequence-gap-requests-authoritative-snapshot ()
  (let* ((environment (t3-code-environment-create
                       :id "local" :generation 2 :state 'ready))
         (sent nil)
         (subscription
          (t3-code-subscription-create
           :id "shell:null" :kind "shell" :sequence 10)))
    (puthash "shell:null" subscription
             (t3-code-environment-subscriptions environment))
    (cl-letf (((symbol-function 't3-code--send-now)
               (lambda (_environment record) (push record sent))))
      (t3-code--handle-subscription-message
       environment '(:kind "event" :subscriptionId "shell:null"
                      :generation 2 :sequence 12)))
    (should (eq (t3-code-environment-state environment) 'repairing))
    (should-not (t3-code-subscription-sequence subscription))
    (should (equal (mapcar (lambda (record) (plist-get record :kind))
                           (nreverse sent))
                   '("unsubscribe" "subscribe")))
    (should-not (plist-member (car sent) :resumeSequence))))

(ert-deftest t3-code-test-refresh-resnapshots-without-reconnecting ()
  (let* ((environment (t3-code-environment-create
                       :id "local" :generation 1 :state 'ready))
         sent received
         (subscription (t3-code-subscription-create
                        :id "shell:null" :kind "shell" :sequence 41
                        :callback (lambda (message) (push (plist-get message :sequence) received)))))
    (puthash "shell:null" subscription
             (t3-code-environment-subscriptions environment))
    (cl-letf (((symbol-function 't3-code--send-now)
               (lambda (_environment record) (push record sent))))
      (t3-code-refresh-subscription environment subscription)
      (should (equal (mapcar (lambda (record) (plist-get record :kind))
                             (nreverse sent)) '("unsubscribe" "subscribe")))
      (should-not (plist-member (car sent) :resumeSequence))
      ;; Ignore a late event from the old stream while waiting for its replacement.
      (t3-code--handle-subscription-message
       environment '(:kind "event" :subscriptionId "shell:null"
                     :generation 1 :sequence 42))
      (should-not received)
      (t3-code--handle-subscription-message
       environment '(:kind "snapshot" :subscriptionId "shell:null"
                     :generation 1 :sequence 1 :payload (:projects ())))
      (t3-code--handle-subscription-message
       environment '(:kind "event" :subscriptionId "shell:null"
                     :generation 1 :sequence 2 :payload (:projects ()))))
    (should (equal (nreverse received) '(1 2)))
    (should (= (t3-code-subscription-sequence subscription) 2))
    (should (eq (t3-code-environment-state environment) 'ready))))

(ert-deftest t3-code-test-single-owner-subscriptions ()
  (let* ((environment (t3-code-environment-create :id "local" :state 'connecting))
         (first (t3-code-subscribe environment "shell" nil #'ignore))
         (same (t3-code-subscribe environment "shell" nil #'ignore)))
    (should (eq first same))
    (should-error (t3-code-subscribe environment "shell" nil #'list))
    (should (= (hash-table-count (t3-code-environment-subscriptions environment)) 1))
    (t3-code-unsubscribe environment first)
    (should (= (hash-table-count (t3-code-environment-subscriptions environment)) 0))))

(ert-deftest t3-code-test-stale-process-output-cannot-replace-state ()
  (let* ((environment (t3-code-environment-create
                       :id "local" :state 'connecting :generation 2))
         (old (make-process :name "t3-old" :command '("cat") :noquery t))
         (current (make-process :name "t3-current" :command '("cat") :noquery t)))
    (unwind-protect
        (progn
          (process-put old 't3-code-environment environment)
          (process-put current 't3-code-environment environment)
          (setf (t3-code-environment-process environment) current)
          (t3-code--process-filter
           old
           "{\"kind\":\"ready\",\"protocolVersion\":1,\"environmentId\":\"local\",\"bridgeVersion\":\"OLD\"}\n")
          (should (eq (t3-code-environment-state environment) 'connecting))
          (should-not (t3-code-environment-bridge-version environment)))
      (delete-process old)
      (delete-process current))))

(ert-deftest t3-code-test-oversized-output-terminates-process ()
  (let* ((t3-code-max-line-bytes 10)
         (environment (t3-code-environment-create :id "local"))
         (process (make-process :name "t3-oversized" :command '("cat") :noquery t)))
    (process-put process 't3-code-environment environment)
    (setf (t3-code-environment-process environment) process)
    (t3-code--process-filter process "{\"kind\":\"far-too-long\"}\n")
    (should-not (process-live-p process))
    (should (string-match-p "oversized bridge line"
                            (car (t3-code-environment-diagnostics environment))))))

(ert-deftest t3-code-test-malformed-output-is-diagnosed ()
  (let* ((environment (t3-code-environment-create :id "local"))
         (process (make-process :name "t3-malformed" :command '("cat") :noquery t)))
    (unwind-protect
        (progn
          (process-put process 't3-code-environment environment)
          (setf (t3-code-environment-process environment) process)
          (t3-code--process-filter process "not-json\n")
          (should (string-match-p "Malformed bridge JSON"
                                  (car (t3-code-environment-diagnostics environment)))))
      (delete-process process))))

(ert-deftest t3-code-test-refresh-watchdog-resubscribes-until-snapshot ()
  (let* ((environment (t3-code-environment-create
                       :id "local" :generation 1 :state 'ready :process 'bridge))
         (subscription (t3-code-subscription-create
                        :id "shell:null" :kind "shell" :sequence 41))
         sent timers)
    (puthash "shell:null" subscription (t3-code-environment-subscriptions environment))
    (cl-letf (((symbol-function 't3-code--send-now)
               (lambda (_environment record) (push (plist-get record :kind) sent)))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat function) (push function timers)))
              ((symbol-function 'process-live-p) (lambda (process) (eq process 'bridge))))
      (t3-code-refresh-subscription environment subscription)
      (should (equal sent '("subscribe" "unsubscribe")))
      ;; The bridge lost the snapshot: the watchdog asks again.
      (funcall (pop timers))
      (should (equal (length sent) 4))
      ;; While the bridge reconnects it only keeps watching.
      (setf (t3-code-environment-state environment) 'retrying)
      (funcall (pop timers))
      (should (equal (length sent) 4))
      (setf (t3-code-environment-state environment) 'ready)
      (t3-code--handle-subscription-message
       environment '(:kind "snapshot" :subscriptionId "shell:null"
                     :generation 1 :sequence 1 :payload (:projects ())))
      (funcall (pop timers))
      (should (equal (length sent) 4))
      (should-not timers))))

(ert-deftest t3-code-test-reconnect-after-auth-failure-prompts-and-updates-netrc ()
  (let* ((netrc (make-temp-file
                 "t3-authinfo" nil nil
                 (concat "machine 127.0.0.1 login t3-code port 3773 password stale-token\n"
                         "machine 127.0.0.1.lab login t3-code port 3773 password keep-other-host\n"
                         "machine 127.0.0.1 login t3-code-old port 3773 password keep-other-user\n")))
         (auth-sources (list netrc))
         (t3-code--pending-credential-saves (make-hash-table :test #'equal))
         (t3-code-token 'auth-source)
         (environment (t3-code-environment-create
                       :id "auth-recover" :endpoint "http://127.0.0.1:3773"
                       :generation 1 :state 'disconnected
                       :fatal-error '(:code "authentication-failed" :message "bad token")))
         restarted deferred)
    (unwind-protect
        (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "fresh-bearer"))
                  ((symbol-function 't3-code-restart)
                   (lambda (env cred)
                     (setf (t3-code-environment-generation env)
                           (1+ (t3-code-environment-generation env)))
                     (setq restarted (list env cred))))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat fn &rest args) (push (cons fn args) deferred)))
                  ((symbol-function 'message) #'ignore))
          (t3-code-reconnect environment)
          (should (equal restarted (list environment '(bearer . "fresh-bearer"))))
          (t3-code--set-state environment 'ready)
          (dolist (call (nreverse deferred)) (apply (car call) (cdr call)))
          (let ((saved (with-temp-buffer (insert-file-contents netrc) (buffer-string))))
            (should (string-match-p "login t3-code port 3773 password fresh-bearer" saved))
            (should-not (string-match-p "stale-token" saved))
            (should (string-match-p "keep-other-host" saved))
            (should (string-match-p "keep-other-user" saved))))
      (auth-source-forget-all-cached)
      (delete-file netrc))))

(ert-deftest t3-code-test-reconnect-live-bridge-keeps-pending-save-across-sentinel ()
  (let* ((netrc (make-temp-file "t3-authinfo" nil nil
                                "machine 127.0.0.1\n  login t3-code\n  port 3773\n  password \"old pass\"\n"))
         (auth-sources (list netrc))
         (t3-code--pending-credential-saves (make-hash-table :test #'equal))
         (t3-code-token 'auth-source)
         (old-proc (make-pipe-process :name "t3-old-live" :noquery t))
         (environment (t3-code-environment-create
                       :id "live-recover" :endpoint "http://127.0.0.1:3773"
                       :process old-proc :generation 1 :state 'ready))
         deferred)
    (process-put old-proc 't3-code-environment environment)
    (set-process-sentinel old-proc #'t3-code--process-sentinel)
    (unwind-protect
        (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "new pass"))
                  ((symbol-function 't3-code-connect)
                   (lambda (env _cred)
                     (setf (t3-code-environment-generation env)
                           (1+ (t3-code-environment-generation env))
                           (t3-code-environment-state env) 'connecting)
                     env))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat fn &rest args) (push (cons fn args) deferred)))
                  ((symbol-function 'message) #'ignore))
          ;; Real `t3-code-restart' calls `delete-process' on the live bridge.
          (t3-code-reconnect environment t)
          (should (gethash "live-recover" t3-code--pending-credential-saves))
          (t3-code--set-state environment 'ready)
          (dolist (call (nreverse deferred)) (apply (car call) (cdr call)))
          (let ((saved (with-temp-buffer (insert-file-contents netrc) (buffer-string))))
            (should (string-match-p "password \"new pass\"" saved))
            (should-not (string-match-p "old pass" saved))))
      (when (process-live-p old-proc) (delete-process old-proc))
      (auth-source-forget-all-cached)
      (delete-file netrc))))

(ert-deftest t3-code-test-reconnect-child-handles-dead-and-ready-parent ()
  (let* ((parent (t3-code-environment-create
                  :id "root" :endpoint "http://127.0.0.1:3773" :state 'disconnected))
         (child (t3-code-environment-create
                 :id "root::remote" :endpoint "https://devbox:3773"
                 :parent parent :state 'disconnected))
         (t3-code-token nil)
         restarted)
    (cl-letf (((symbol-function 't3-code-restart)
               (lambda (env &optional _cred) (push env restarted))))
      (t3-code-reconnect child)
      (should (equal restarted (list parent))))
    ;; When parent is ready, prompting for a token on a child explains why it cannot.
    (setf (t3-code-environment-state parent) 'ready
          (t3-code-environment-process parent) 'bridge)
    (cl-letf (((symbol-function 'process-live-p) (lambda (p) (eq p 'bridge))))
      (should-error (t3-code-reconnect child t) :type 'user-error))))

(ert-deftest t3-code-test-core-maps-server-paths-to-emacs-files ()
  (let ((local (t3-code-environment-create :endpoint "http://127.0.0.1:3773"))
        (remote (t3-code-environment-create :endpoint "https://devbox.example.com:3773"))
        (forwarded (t3-code-environment-create :endpoint "http://localhost:4000"))
        (t3-code-file-prefixes '(("http://localhost:4000" . "/ssh:devbox:")))
        (t3-code-tramp-default-method "sshx"))
    (should-not (t3-code-file-prefix local))
    (should (equal (t3-code-local-file local "/src/app") "/src/app"))
    (should (equal (t3-code-server-path local "/src/app/") "/src/app/"))
    (should-not (t3-code-server-path local "/ssh:devbox:/src/app/"))
    ;; A remote host uses the default method until a TRAMP buffer reaches it.
    (should (equal (t3-code-local-file remote "/src/app") "/sshx:devbox.example.com:/src/app"))
    (t3-code-note-directory remote "/ssh:me@devbox:/src/app/")
    (should (equal (t3-code-local-file remote "/src/app") "/ssh:me@devbox:/src/app"))
    (should (equal (t3-code-server-path remote "/ssh:me@devbox:/src/app/x") "/src/app/x"))
    (should-not (t3-code-server-path remote "/src/app/x"))
    (should-not (t3-code-server-path remote "/ssh:elsewhere:/src/app/x"))
    ;; A forwarded port is configured explicitly.
    (should (equal (t3-code-local-file forwarded "/src/app") "/ssh:devbox:/src/app"))
    (t3-code-note-directory forwarded "/ssh:me@devbox:/src/")
    (should (equal (t3-code-local-file forwarded "/src/app") "/ssh:devbox:/src/app"))))

(ert-deftest t3-code-test-core-tramp-transport-is-independent-of-cwd-routing ()
  (let* ((tramp-methods (cons (cons "rpc" (cdr (assoc "ssh" tramp-methods))) tramp-methods))
         (tramp-default-proxies-alist nil)
         (endpoint "http://localhost:4000")
         (environment (t3-code-environment-create :endpoint endpoint))
         (t3-code-file-prefixes
          `((,endpoint . "/ssh:jump|rpc:me@devbox#2222:"))))
    (should (equal (t3-code-local-file environment "/srv/app")
                   "/ssh:jump|rpc:me@devbox#2222:/srv/app"))
    (should (equal (t3-code-server-path
                    environment "/ssh:jump|ssh:me@devbox#2222:/srv/app/")
                   "/srv/app/"))
    (dolist (elsewhere '("/ssh:other|ssh:me@devbox#2222:/srv/app/"
                         "/ssh:jump|ssh:other@devbox#2222:/srv/app/"
                         "/ssh:jump|ssh:me@elsewhere#2222:/srv/app/"
                         "/ssh:jump|ssh:me@devbox#2223:/srv/app/"))
      (should-not (t3-code-server-path environment elsewhere)))))

(ert-deftest t3-code-test-core-rpc-default-retains-an-invoking-tramp-login ()
  (let ((tramp-methods (cons (cons "rpc" (cdr (assoc "ssh" tramp-methods))) tramp-methods))
        (tramp-default-proxies-alist nil)
        (environment (t3-code-environment-create :endpoint "https://devbox:3773"))
        (t3-code-file-prefixes nil)
        (t3-code-tramp-default-method "rpc"))
    (should (equal (t3-code-local-file environment "/srv/app") "/rpc:devbox:/srv/app"))
    (t3-code-note-directory environment "/ssh:jump|rpc:me@devbox:/srv/app/")
    (should (equal (t3-code-local-file environment "/srv/app")
                   "/ssh:jump|rpc:me@devbox:/srv/app"))
    (should (equal (t3-code-server-path environment "/ssh:jump|rpc:me@devbox:/srv/app/")
                   "/srv/app/"))))

(ert-deftest t3-code-test-partial-output-count-resets-at-newlines ()
  (let* ((process (make-pipe-process :name "t3-partial-count" :noquery t))
         (environment (t3-code-environment-create :id "test" :process process))
         messages)
    (unwind-protect
        (progn
          (process-put process 't3-code-environment environment)
          (cl-letf (((symbol-function 't3-code--dispatch)
                     (lambda (_environment message) (push message messages))))
            (t3-code--process-filter process "{\"kind\":\"event\"")
            (should (= (process-get process 't3-code-partial-output-bytes) 15))
            (t3-code--process-filter process "}\n\né")
            (should (equal messages '((:kind "event"))))
            (should (= (process-get process 't3-code-partial-output-bytes) 2))
            (t3-code--process-filter process "x")
            (should (= (process-get process 't3-code-partial-output-bytes) 3))
            (t3-code--process-filter process "\n")
            (should (= (process-get process 't3-code-partial-output-bytes) 0))
            (should-not (process-get process 't3-code-partial-output-chunks))))
      (delete-process process))))

(ert-deftest t3-code-test-partial-output-limit-counts-bytes-and-existing-chunks ()
  (let* ((t3-code-max-line-bytes 6)
         (process (make-pipe-process :name "t3-partial-limit" :noquery t))
         (environment (t3-code-environment-create :id "test" :process process)))
    (unwind-protect
        (progn
          (process-put process 't3-code-environment environment)
          ;; A bridge already running when the package is reloaded has chunks
          ;; but no byte counter.  Seed its count once, without losing bytes.
          (process-put process 't3-code-partial-output-chunks '("é" "a"))
          (t3-code--process-filter process "z")
          (should (= (process-get process 't3-code-partial-output-bytes) 4))
          (t3-code--process-filter process "é")
          (should (process-live-p process))
          (should (= (process-get process 't3-code-partial-output-bytes) 6))
          (t3-code--process-filter process "é")
          (should-not (process-live-p process))
          (should (string-match-p "oversized partial"
                                  (car (t3-code-environment-diagnostics environment)))))
      (delete-process process))))

(ert-deftest t3-code-test-partial-output-allocates-linearly ()
  (let* ((process (make-pipe-process :name "t3-partial-allocation" :noquery t))
         (environment (t3-code-environment-create :id "test" :process process)))
    (unwind-protect
        (progn
          (process-put process 't3-code-environment environment)
          (let ((before (car (memory-use-counts))))
            (dotimes (_ 1000) (t3-code--process-filter process "x"))
            ;; Measure the production bytecode, not interpreter frame overhead.
            ;; The old per-read mapcar allocated over 500,000 conses.
            (when (byte-code-function-p (symbol-function 't3-code--process-filter))
              (should (< (- (car (memory-use-counts)) before) 50000))))
          (should (= (process-get process 't3-code-partial-output-bytes) 1000)))
      (delete-process process))))

(ert-deftest t3-code-test-partial-output-limit-after-newline-with-existing-chunks ()
  (dolist (chunks '(nil ("\"event\"" "{\"kind\":")))
    (let* ((t3-code-max-line-bytes 20)
           (process (make-pipe-process :name "t3-newline-limit" :noquery t))
           (environment (t3-code-environment-create :id "test" :process process)))
      (unwind-protect
          (progn
            (process-put process 't3-code-environment environment)
            ;; Also cover reloading with a partial valid record but no count.
            (process-put process 't3-code-partial-output-chunks chunks)
            (cl-letf (((symbol-function 't3-code--dispatch) #'ignore))
              (t3-code--process-filter
               process (concat (if chunks "}\n" "\n") (make-string 11 ?é))))
            (should (= (process-get process 't3-code-partial-output-bytes) 22))
            (should-not (process-live-p process))
            (should (string-match-p "oversized partial"
                                    (car (t3-code-environment-diagnostics environment)))))
        (delete-process process)))))

(provide 't3-code-core-test)
;;; t3-code-core-test.el ends here
