;;; t3-code-thread-test.el --- Thread viewer tests  -*- lexical-binding: t; -*-

(require 'ert)
(require 't3-code-thread)

(defun t3-code-test--visible-text ()
  "Extract only the displayed transcript text."
  (apply #'string (cl-loop for position from (point-min) below (point-max)
                          unless (invisible-p position) collect (char-after position))))

(ert-deftest t3-code-test-thread-renders-and-toggles-bounded-details ()
  (with-temp-buffer
    (t3-code-thread-mode)
    (setq t3-code-thread--thread-id "thread-1"
          t3-code-thread--summary '(:title "Example" :status "running")
          t3-code-thread--payload
          '(:thread (:id "thread-1" :title "Example" :status "running"
                     :provider "codex" :model "gpt-5.3" :worktree "root")
            :items ((:id "user" :type "user_message" :status "completed"
                     :label "You" :text "Please fix it." :detail nil :streaming :false)
                    (:id "thinking" :type "reasoning" :status "completed"
                     :label "Thinking" :title "Approach" :text "Inspect first."
                     :detail nil :streaming :false)
                    (:id "command" :type "command_execution" :status "completed"
                     :label "Command" :title "Tests" :text "make check"
                     :detail "line 1\nline 2\nline 3\nline 4\nline 5\n23 tests passed"
                     :streaming :false))
            :truncated :false))
    (t3-code-thread--refresh)
    (goto-char (+ (point-min) 10))
    (let ((position (point)))
      (t3-code-thread--refresh)
      (should (= (point) position)))
    (should (string-match-p "^You$" (t3-code-test--visible-text)))
    (should (string-match-p "Please fix it" (t3-code-test--visible-text)))
    ;; Reasoning folds to its heading by default, as in T3 Code.
    (should (string-match-p "▸ Thinking" (t3-code-test--visible-text)))
    (should-not (string-match-p "Inspect first" (t3-code-test--visible-text)))
    (should (t3-code-thread--goto-item "thinking"))
    (t3-code-thread-toggle-details)
    (should (string-match-p "Inspect first" (t3-code-test--visible-text)))
    ;; Tool output collapses to a preview with a count of the hidden rest.
    (should (string-match-p "\\$ make check" (t3-code-test--visible-text)))
    (should (string-match-p "line 4" (t3-code-test--visible-text)))
    (should (string-match-p "2 more lines" (t3-code-test--visible-text)))
    (should-not (string-match-p "23 tests passed" (t3-code-test--visible-text)))
    (should (t3-code-thread--goto-item "command"))
    (t3-code-thread-toggle-details)
    (should (string-match-p "23 tests passed" (t3-code-test--visible-text)))
    (should-not (string-match-p "more lines" (t3-code-test--visible-text)))
    (should (equal (t3-code-thread--item-at-point) "command"))
    (t3-code-thread-toggle-details)
    (should-not (string-match-p "23 tests passed" (t3-code-test--visible-text)))))

(ert-deftest t3-code-test-thread-actions-send-normalized-mutations ()
  (with-temp-buffer
    (t3-code-thread-mode)
    (setq t3-code-thread--environment
          (t3-code-environment-create
           :id "test" :state 'ready :capabilities '(:mutations t))
          t3-code-thread--thread-id "thread-1"
          t3-code-thread--payload
          '(:thread (:runtimeMode "full-access" :interactionMode "default")
            :items ((:id "approval" :type "approval_request" :status "waiting"
                     :actionId "request-1"))))
    (let (requests)
      (cl-letf (((symbol-function 't3-code-request)
                 (lambda (_environment operation input callback)
                   (push (list operation input) requests)
                   (funcall callback '(:sequence 1) nil))))
        (t3-code-thread-settle)
        (t3-code-thread-approve)
        (t3-code-thread-respond-approval "cancel"))
      (should (equal (mapcar #'car (reverse requests))
                     '("thread.settled.set" "thread.approval.respond"
                       "thread.approval.respond")))
      (should (eq (plist-get (cadr (nth 2 requests)) :settled) t))
      (should (equal (plist-get (cadr (car requests)) :decision) "cancel")))
    (let ((input (t3-code-thread--send-input "thread-1" "hello" "auto")))
      (should-not (plist-member input :runtimeMode))
      (should-not (plist-member input :interactionMode)))
    (should (eq (lookup-key t3-code-thread-mode-map (kbd "?"))
                #'t3-code-thread-actions))
    (should (eq (lookup-key t3-code-compose-mode-map (kbd "C-c C-k"))
                #'t3-code-compose-abort))
    (should (eq (lookup-key t3-code-compose-mode-map (kbd "C-c C-c"))
                #'t3-code-compose-send))
    (let ((suffix (transient-get-suffix 't3-code-thread-actions "q")))
      (should (eq (plist-get (cdr suffix) :command)
                  #'t3-code-thread-compose-queue)))))

(ert-deftest t3-code-test-settle-hides-chat-and-input-only-on-success ()
  (save-window-excursion
    (with-temp-buffer
      (let ((input (current-buffer)))
        (insert "Keep this draft")
        (with-temp-buffer
          (t3-code-thread-mode)
          (setq t3-code-thread--environment
                (t3-code-environment-create
                 :id "test" :state 'ready :capabilities '(:mutations t))
                t3-code-thread--thread-id "thread-1"
                t3-code-thread--composer input)
          (let ((chat (current-buffer))
                (t3-code-thread-auto-close-settled nil)
                callback)
            (switch-to-buffer chat)
            (set-window-buffer (split-window-below) input)
            (cl-letf (((symbol-function 't3-code-request)
                       (lambda (_environment _operation _input cb)
                         (setq callback cb))))
              (t3-code-thread-settle)
              (should (get-buffer-window chat))
              (funcall callback nil '(:message "Rejected"))
              (should (get-buffer-window chat))
              (should (get-buffer-window input))
              (t3-code-thread-settle)
              (funcall callback '(:sequence 1) nil))
            (should-not (get-buffer-window chat))
            (should-not (get-buffer-window input))
            (should (buffer-live-p chat))
            (should (equal (with-current-buffer input (buffer-string))
                           "Keep this draft"))))))))

(ert-deftest t3-code-test-thread-select-model-preserves-draft-and-sends-options ()
  (with-temp-buffer
    (t3-code-thread-mode)
    (setq t3-code-thread--environment
          (t3-code-environment-create
           :id "test" :state 'ready :capabilities '(:mutations t :modelSelection t))
          t3-code-thread--thread-id "thread-1"
          t3-code-thread--payload
          '(:thread (:id "thread-1" :title "Example"
                     :modelSelection (:instanceId "codex" :model "old"))))
    (let ((origin (current-buffer))
          (catalog '(:providers ((:instanceId "work" :name "Work" :available t
                                  :models ((:slug "new" :name "New"
                                            :options ((:id "effort" :label "Effort"
                                                       :type "select"
                                                       :choices ((:id "high" :isDefault t)
                                                                 (:id "low"))))))))))
          (answers '("Work · New [work · new]" "low")) request)
      (with-temp-buffer
        (t3-code-compose-mode)
        (setq t3-code-compose--origin-buffer origin)
        (insert "unsent draft")
        (cl-letf (((symbol-function 't3-code-request)
                   (lambda (_environment operation _input callback)
                     (should (equal operation "model.catalog"))
                     (funcall callback catalog nil)))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat callback &rest args) (apply callback args)))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _args) (pop answers)))
                  ((symbol-function 't3-code-thread--request)
                   (lambda (operation input &rest _args)
                     (setq request (list operation input)))))
          (t3-code-compose-select-model))
        (should (equal (buffer-string) "unsent draft")))
      (should (equal (car request) "thread.modelSelection.set"))
      (should (equal (plist-get (plist-get (cadr request) :modelSelection) :instanceId)
                     "work"))
      (should (equal (plist-get (plist-get (cadr request) :modelSelection) :options)
                     [(:id "effort" :value "low")])))))

(ert-deftest t3-code-test-thread-retains-last-good-snapshot-on-stream-error ()
  (with-temp-buffer
    (t3-code-thread-mode)
    (let ((t3-code-render-interval nil)
          (good '(:thread (:id "thread-1" :title "Example")
                  :items ((:id "answer" :type "assistant_message"
                           :label "Assistant" :text "Still here"))))
          (failure '(:thread nil :items nil :error "SocketCloseError: 1005")))
      (t3-code-thread--receive (list :kind "snapshot" :payload failure))
      (should (string-match-p "Could not load thread" (buffer-string)))
      (let ((tick (buffer-chars-modified-tick)))
        (t3-code-thread--receive (list :kind "snapshot" :payload failure))
        (should (= tick (buffer-chars-modified-tick))))
      (t3-code-thread--receive (list :kind "snapshot" :payload good))
      (should (string-match-p "Still here" (buffer-string)))
      (should (string-match-p "retrying" (buffer-string)))
      (t3-code-thread--receive (list :kind "snapshot" :payload failure))
      (should (equal (plist-get t3-code-thread--payload :items)
                     (plist-get good :items)))
      (let ((tick (buffer-chars-modified-tick)))
        (t3-code-thread--receive (list :kind "snapshot" :payload failure))
        (should (= tick (buffer-chars-modified-tick))))
      (t3-code-thread--receive '(:kind "synchronized"))
      (should-not (string-match-p "retrying" (buffer-string)))
      (should (string-match-p "Still here" (buffer-string))))))

(defun t3-code-test--section-payload ()
  "Return a fresh grouped thread fixture."
  (copy-tree
   '(:thread (:id "thread-1" :title "Folds")
     :items ((:id "user" :runId "run-1" :runStatus "completed" :runOrdinal 1
              :type "user_message" :label "You" :text "Fix the folds")
             (:id "tool" :runId "run-1" :type "command_execution" :label "Command"
              :text "make test" :detail "head 1\nhead 2\nhead 3\nhead 4\nhead 5\ntest output"
              :status "completed")
             (:id "answer" :runId "run-1" :type "assistant_message" :label "Assistant"
              :text "Folding now works." :status "completed")
             (:id "approval" :runId "run-1" :type "approval_request" :label "Approval"
              :text "Allow integration tests?" :actionId "request-1" :status "waiting")))))

(ert-deftest t3-code-test-thread-nested-folds-survive-streaming-and-outline ()
  (with-temp-buffer
    (t3-code-thread-mode)
    (setq t3-code-thread--payload (t3-code-test--section-payload))
    (t3-code-thread--refresh)
    (should (string-match-p "You · turn 1" (t3-code-test--visible-text)))
    (should (string-match-p "Fix the folds" (t3-code-test--visible-text)))
    (should (string-match-p "^Assistant$" (t3-code-test--visible-text)))
    (should (string-match-p "Folding now works" (t3-code-test--visible-text)))
    ;; A settled turn folds its work, keeping the answer and the request.
    (should (string-match-p "▸ Worked · 1 tool call" (t3-code-test--visible-text)))
    (should-not (string-match-p "make test" (t3-code-test--visible-text)))
    (goto-char (car (gethash "work:run-1" t3-code-thread--positions)))
    (t3-code-thread-toggle-details)
    (should (string-match-p "make test" (t3-code-test--visible-text)))
    (should-not (string-match-p "test output" (t3-code-test--visible-text)))
    (t3-code-thread--goto-item "tool")
    (t3-code-thread-toggle-details)
    (should (string-match-p "test output" (t3-code-test--visible-text)))
    (t3-code-thread-toggle-details)
    (setf (plist-get (nth 1 (plist-get t3-code-thread--payload :items)) :detail)
          "head 1\nhead 2\nhead 3\nhead 4\nhead 5\nlate output")
    (t3-code-thread--refresh)
    (should-not (string-match-p "late output" (t3-code-test--visible-text)))
    ;; Folding the assistant section from inside an unfoldable answer.
    (goto-char (car (gethash "item:answer:body" t3-code-thread--positions)))
    (t3-code-thread-toggle-details)
    (should-not (string-match-p "Folding now works" (t3-code-test--visible-text)))
    (should (string-match-p "You · turn 1" (t3-code-test--visible-text)))
    (t3-code-thread-toggle-details)
    (should (string-match-p "Folding now works" (t3-code-test--visible-text)))
    (cl-letf (((symbol-function 'message) #'ignore)) (t3-code-thread-cycle-view))
    (should-not (string-match-p "Folding now works" (t3-code-test--visible-text)))
    (should (string-match-p "You · turn 1 …" (t3-code-test--visible-text)))
    (should (string-match-p "! Approval" (t3-code-test--visible-text)))
    (goto-char (car (gethash "attention:approval" t3-code-thread--positions)))
    (t3-code-thread-inspect)
    (should (equal (t3-code-thread--item-at-point) "approval"))
    (should-not (invisible-p (point)))
    (should (string-match-p "Folding now works" (t3-code-test--visible-text)))))

(ert-deftest t3-code-test-thread-patches-one-body-and-preserves-reading-anchors ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (t3-code-thread-mode)
      (setq t3-code-thread--payload (t3-code-test--section-payload))
      (t3-code-thread--refresh)
      (let* ((answer (car (gethash "item:answer:body" t3-code-thread--positions)))
             (marker (copy-marker (+ answer 8)))
             (other (split-window-right)))
        (set-window-buffer other (current-buffer))
        (goto-char (+ answer 8))
        (set-window-start other answer t)
        (set-window-point other (+ answer 3))
        (setf (plist-get (nth 1 (plist-get t3-code-thread--payload :items)) :detail)
              (make-string 300 ?x))
        (t3-code-thread--refresh)
        (let ((updated (car (gethash "item:answer:body" t3-code-thread--positions))))
          (should (= (marker-position marker) (+ updated 8)))
          (should (= (point) (+ updated 8)))
          (should (= (window-point other) (+ updated 3)))
          (should (= (window-start other) updated)))
        (set-marker marker nil)))))

(ert-deftest t3-code-test-thread-follow-is-per-window-and-disarms-on-reading ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (t3-code-thread-mode)
      (setq t3-code-thread--payload (t3-code-test--section-payload))
      (t3-code-thread--refresh)
      (goto-char (point-min))
      (let ((following (split-window-right)))
        (set-window-buffer following (current-buffer))
        (set-window-point following (point-max))
        (set-window-parameter following 't3-code-follow t)
        (setf (plist-get (nth 3 (plist-get t3-code-thread--payload :items)) :text)
              "Longer approval prompt received while reading")
        (t3-code-thread--refresh)
        (should (= (window-point following) (point-max)))
        (should (= (point) (point-min)))
        (set-window-point following (point-min))
        (t3-code-thread--refresh)
        (should-not (window-parameter following 't3-code-follow))
        (should (= (window-point following) (point-min)))))))

(ert-deftest t3-code-test-thread-isearch-can-reveal-nested-hidden-output ()
  (with-temp-buffer
    (t3-code-thread-mode)
    (setq t3-code-thread--payload (t3-code-test--section-payload))
    (t3-code-thread--refresh)
    (let* ((position (car (gethash "item:tool:rest" t3-code-thread--positions)))
           (hidden (seq-filter (lambda (overlay) (overlay-get overlay 'invisible))
                               (overlays-at position))))
      (should (invisible-p position))
      (dolist (overlay hidden)
        (funcall (overlay-get overlay 'isearch-open-invisible-temporary) overlay nil))
      (should-not (invisible-p position))
      (dolist (overlay hidden)
        (funcall (overlay-get overlay 'isearch-open-invisible-temporary) overlay t))
      (should (invisible-p position)))))

(ert-deftest t3-code-test-composer-reuses-draft-and-preserves-inflight-edits ()
  (save-window-excursion
    (let ((origin (generate-new-buffer " *t3-test-origin*")) composer callback)
      (unwind-protect
          (progn
            (switch-to-buffer origin)
            (t3-code-thread-mode)
            (setq t3-code-thread--environment
                  (t3-code-environment-create :id "draft-test" :state 'ready :capabilities '(:mutations t))
                  t3-code-thread--thread-id "thread-1")
            (setq composer (t3-code-thread-compose))
            (insert "Original draft")
            (with-current-buffer origin
              (should (eq composer (t3-code-thread-compose))))
            (with-current-buffer composer
              (should (equal (buffer-string) "Original draft"))
              (cl-letf (((symbol-function 't3-code-request)
                         (lambda (_environment _operation _input cb) (setq callback cb)))
                        ((symbol-function 'message) #'ignore))
                (t3-code-compose-send)
                (should-error (t3-code-compose-send) :type 'user-error)
                (insert " plus new edits")
                (funcall callback '(:accepted t) nil)
                (should (equal (buffer-string) "Original draft plus new edits"))
                (should (equal (car t3-code-compose--history) "Original draft"))
                (should-not t3-code-compose--sending)
                (t3-code-compose-send)
                (funcall callback nil '(:message "disconnected"))
                (should (equal (buffer-string) "Original draft plus new edits"))
                (should-not t3-code-compose--sending)
                (t3-code-compose-send)
                (funcall callback '(:accepted t) nil)
                (should (buffer-live-p composer))
                (should (string-empty-p (buffer-string))))))
        (when (buffer-live-p composer) (kill-buffer composer))
        (kill-buffer origin)))))

(defmacro t3-code-test--with-chat (payload &rest body)
  "Run BODY in a ready chat buffer showing PAYLOAD, capturing requests.
Requests are collected in `requests' as (OPERATION INPUT), newest first."
  (declare (indent 1))
  `(with-temp-buffer
     (t3-code-thread-mode)
     (setq t3-code-thread--environment
           (t3-code-environment-create
            :id "test" :state 'ready
            :capabilities '(:mutations t :modelSelection t :threadLifecycle t))
           t3-code-thread--thread-id "thread-1"
           t3-code-thread--payload ,payload)
     (t3-code-thread--refresh)
     (let (requests)
       (cl-letf (((symbol-function 't3-code-request)
                  (lambda (_environment operation input callback)
                    (push (list operation input) requests)
                    (funcall callback '(:sequence 1) nil)))
                 ((symbol-function 'message) #'ignore))
         ,@body))))

(ert-deftest t3-code-test-thread-secret-entry-and-decline ()
  (t3-code-test--with-chat
      (copy-tree '(:thread (:id "thread-1")
                   :items ((:id "secret-1" :type "secret_request" :status "completed"
                            :secretStatus "pending" :actionId "secret-1"
                            :label "Token" :text "Deploy" :delivery "file"))))
    (setf (t3-code-environment-capabilities t3-code-thread--environment)
          '(:secretRequests t :mutations t))
    (should (string-match-p "RET to provide" (buffer-string)))
    (should (string-match-p "Shell access" (buffer-string)))
    (let (sent prompt)
      (cl-letf (((symbol-function 'read-passwd)
                 (lambda (text &rest _) (setq prompt text) (copy-sequence "fake-token")))
                ((symbol-function 't3-code-request)
                 (lambda (_env op input callback)
                   (setq sent (list op (json-serialize input)))
                   (funcall callback nil nil))))
        (t3-code-thread--goto-item "secret-1")
        (t3-code-thread-ret))
      (should (string-match-p "test / thread-1; shell access" prompt))
      (should (equal (car sent) "thread.secret.respond"))
      (should (string-match-p "fake-token" (cadr sent)))
      (should-not (string-match-p "fake-token" (buffer-string))))
    (t3-code-thread-decline-secret)
    (should (equal (plist-get (plist-get (cadar requests) :answer) :type) "decline"))
    (setq requests nil)
    (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (signal 'quit nil))))
      (condition-case nil (t3-code-thread-provide-secret) (quit nil)))
    (should-not requests)
    (let ((item (car (plist-get t3-code-thread--payload :items))))
      (setf (plist-get item :visibility) "inherited")
      (setf (plist-get t3-code-thread--payload :items) (list item))
      (should-not (t3-code-thread--pending-p item))
      (should-error (t3-code-thread-provide-secret) :type 'user-error))))

(ert-deftest t3-code-test-thread-secret-races-and-safe-errors ()
  (t3-code-test--with-chat
      (copy-tree '(:thread (:id "thread-1")
                   :items ((:id "secret-1" :type "secret_request" :status "completed"
                            :secretStatus "pending" :actionId "secret-1" :label "Token"))))
    (setf (t3-code-environment-capabilities t3-code-thread--environment) '(:secretRequests t))
    (let ((item (car (plist-get t3-code-thread--payload :items)))
          (secret (copy-sequence "dummy-sensitive-value")) callback)
      (cl-letf (((symbol-function 'read-passwd)
                 (lambda (&rest _)
                   (setf (plist-get item :secretStatus) "saved")
                   secret)))
        (should-error (t3-code-thread-provide-secret) :type 'user-error))
      (should-not requests)
      (should-not (equal secret "dummy-sensitive-value"))
      (setf (plist-get item :secretStatus) "pending")
      (cl-letf (((symbol-function 't3-code-request)
                 (lambda (_env _op _input cb) (setq callback cb))))
        (t3-code-thread-decline-secret)
        (should-error (t3-code-thread-decline-secret) :type 'user-error))
      (let (reported)
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (setq reported (apply #'format format-string args)))))
          (funcall callback nil '(:message "dummy-sensitive-value")))
        (should-not (string-match-p "dummy-sensitive-value" reported)))
      (should-not t3-code-thread--secret-in-flight)
      (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (copy-sequence "dummy-sensitive-value")))
                ((symbol-function 't3-code-request) (lambda (&rest _) (error "dummy-sensitive-value"))))
        (let ((error (should-error (t3-code-thread-provide-secret) :type 'user-error)))
          (should-not (string-match-p "dummy-sensitive-value" (error-message-string error)))))
      (should-not t3-code-thread--secret-in-flight))))

(ert-deftest t3-code-test-thread-answers-input-with-option-values ()
  (t3-code-test--with-chat
      (copy-tree
       '(:thread (:id "thread-1")
         :items ((:id "ask" :type "user_input_request" :status "waiting" :actionId "input-1"
                  :label "Input needed" :text "Scope: Which?"
                  :questions ((:id "q1" :header "Scope" :question "Which?"
                               :allowCustomAnswer :false
                               :options ((:label "UDP" :description "fast" :value "udp")
                                         (:label "DoH" :description "fallback" :value "doh ")))
                              (:id "q2" :header "Extras" :question "Also?" :multiSelect t
                               :options ((:label "Tests" :description "" :value "tests")
                                         (:label "Docs" :description "" :value "docs"))))))))
    (should (string-match-p "RET to answer" (buffer-string)))
    ;; Multi-select collects one choice per prompt; commas stay intact.
    (let ((replies (list "DoH" "Tests" "custom, with comma" "")))
     (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop replies))))
      (t3-code-thread--goto-item "ask")
      (t3-code-thread-ret)))
    (pcase-let ((`(,operation ,input) (car requests)))
      (should (equal operation "thread.command"))
      (let* ((command (plist-get input :command))
             (answers (plist-get command :answers)))
        (should (equal (plist-get command :type) "runtime-request.respond"))
        (should (equal (plist-get command :requestId) "input-1"))
        (should (equal (gethash "q1" answers) "doh "))
        (should (equal (gethash "q2" answers) ["tests" "custom, with comma"]))
        (should (string-match-p "\"q1\":\"doh \"" (json-serialize input)))))))

(ert-deftest t3-code-test-thread-loads-older-history-before-first-item ()
  (t3-code-test--with-chat
      (copy-tree '(:thread (:id "thread-1") :hasOlderHistory t
                   :items ((:id "new" :type "assistant_message" :text "Newest"))))
    (should (string-match-p "Older history available" (buffer-string)))
    (cl-letf (((symbol-function 't3-code-request)
               (lambda (_environment operation input callback)
                 (push (list operation input) requests)
                 (funcall callback
                          '(:items ((:id "old" :type "assistant_message" :text "Oldest"))
                            :hasMore :false)
                          nil))))
      (goto-char (car (gethash "history" t3-code-thread--positions)))
      (t3-code-thread-ret))
    (should (equal (car requests)
                   '("thread.history" (:threadId "thread-1" :beforeItemId "new"))))
    (should-not (string-match-p "Older history" (buffer-string)))
    (should (< (string-search "Oldest" (buffer-string))
               (string-search "Newest" (buffer-string))))))

(ert-deftest t3-code-test-thread-web-links-are-clickable ()
  (dolist (mode '(nil gfm-mode))
    (when (or (null mode) (require 'markdown-mode nil t))
      (let ((t3-code-markdown-mode mode))
        (with-temp-buffer
          (t3-code-thread-mode)
          (setq t3-code-thread--payload
                (copy-tree
                 '(:thread (:id "t")
                   :items ((:id "a" :type "assistant_message"
                            :text "[docs](<https://example.com/docs> \"Docs\")\n[https://label.example](https://target.example)\nSee (https://example.com/foo(bar)).")))))
          (t3-code-thread--refresh)
          (let (opened)
            (cl-letf (((symbol-function 'browse-url)
                       (lambda (url &rest _) (push url opened))))
              (dolist (entry '(("docs" . "https://example.com/docs")
                               ("https://label.example" . "https://target.example")
                               ("https://example.com/foo" . "https://example.com/foo(bar)")))
                (goto-char (point-min))
                (search-forward (car entry))
                (backward-char)
                (should (equal (get-text-property (point) 't3-code-url) (cdr entry)))
                (should (eq (get-text-property (point) 'mouse-face) 'highlight))
                (should (equal (get-text-property (point) 'help-echo) (cdr entry)))
                (should (get-text-property (point) 'follow-link))
                (should (eq (lookup-key (get-text-property (point) 'keymap) [mouse-1])
                            #'t3-code-markdown-browse-url))
                (t3-code-thread-ret)
                (should (equal (car opened) (cdr entry))))
              ;; Exercise the actual mouse command at its event's point.
              (save-window-excursion
                (switch-to-buffer (current-buffer))
                (goto-char (point-min))
                (search-forward "docs")
                (let ((event (list 'mouse-1
                                   (list (selected-window) (1- (point)) '(0 . 0) 0))))
                  (t3-code-markdown-browse-url event))
                (should (equal (car opened) "https://example.com/docs"))))
            ;; Streaming replacements must drop old targets and leave new ones usable.
            (setf (plist-get (car (plist-get t3-code-thread--payload :items)) :text)
                  "Now https://new.example/")
            (t3-code-thread--refresh)
            (goto-char (point-min))
            (search-forward "https://new.example/")
            (should (equal (get-text-property (1- (point)) 't3-code-url)
                           "https://new.example/"))
            (should-not (string-search "example.com/docs" (buffer-string)))))))))

(ert-deftest t3-code-test-compose-path-completion-matches-pi ()
  (let ((root (make-temp-file "t3-complete" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub" root))
          (with-temp-file (expand-file-name "file.txt" root) (insert "test"))
          (with-temp-buffer
            (t3-code-compose-mode)
            (setq default-directory (file-name-as-directory root))
            (should (equal completion-at-point-functions
                           '(t3-code-compose-completion-at-point)))
            (dolist (path (list "./" "../" "~/" (concat root "/")))
              (cl-letf (((symbol-function 'file-name-all-completions)
                         (lambda (base _directory)
                           (should (equal base ""))
                           '("./" "../" "sub/" "file.txt"))))
                (erase-buffer)
                (insert "Read " path)
                (let* ((result (t3-code-compose-completion-at-point))
                       (annotation (plist-get (nthcdr 3 result) :annotation-function)))
                  (should (equal (nth 2 result)
                                 (list (concat path "sub/") (concat path "file.txt"))))
                  (should (equal (funcall annotation (concat path "sub/")) " (dir)"))
                  (should (equal (funcall annotation (concat path "file.txt")) " (file)")))))
            ;; Actual TAB completion inside quotes preserves the surrounding draft.
            (erase-buffer)
            (insert "Read \"./fi\" please")
            (goto-char (point-min))
            (search-forward "./fi")
            (t3-code-compose-complete)
            (should (equal (buffer-string) "Read \"./file.txt\" please"))
            ;; A directory completion retains ./ and can be continued.
            (erase-buffer)
            (insert "./su")
            (t3-code-compose-complete)
            (should (equal (buffer-string) "./sub/"))
            (dolist (text '("prose" "src/file" "/tmp/" "Read ./missing/"
                            "Read /ssh:other:/tmp/"))
              (erase-buffer)
              (insert text)
              (should-not (t3-code-compose-completion-at-point)))))
      (delete-directory root t))))

(ert-deftest t3-code-test-compose-at-picks-a-project-file ()
  (with-temp-buffer
    (t3-code-compose-mode)
    (let (asked)
      (cl-letf
          (((symbol-function 't3-code-compose--context)
            (lambda () (list 'env "instance" "/srv/app/")))
           ((symbol-function 't3-code-compose--file-entries)
            (lambda (_environment _directory query)
              (setq asked query)
              (when (string-match-p "src" query) '("src/app.el" "src/db.el"))))
           ((symbol-function 'completing-read)
            (lambda (prompt collection &rest _)
              (should (equal prompt "File: "))
              (should (member "src/db.el" (all-completions "src" collection)))
              "src/db.el")))
        ;; The picker replaces the text typed after @ with the chosen path.
        (insert "look at @src")
        (t3-code-compose-complete-file-reference)
        (should (equal (buffer-string) "look at @src/db.el"))
        (should (equal asked "src")))
      ;; Plain paths never open the picker; they complete in the buffer.
      (erase-buffer)
      (insert "look ./src")
      (setq asked nil)
      (t3-code-compose-complete-file-reference)
      (should-not asked)
      (should (equal (buffer-string) "look ./src")))))

(ert-deftest t3-code-test-launch-input-creates-thread-with-first-message ()
  (save-window-excursion
    (let* ((environment (t3-code-environment-create
                         :id "launch" :state 'ready
                         :capabilities '(:mutations t :threadLifecycle t)))
           (launch (list :projectId "project-1" :projectName "owner/repo"
                         ;; As parsed from a payload: JSON arrays arrive as lists.
                         :modelSelection '(:instanceId "codex" :model "gpt"
                                           :options ((:id "reasoningEffort" :value "high")))
                         :runtimeMode "full-access" :interactionMode "default"
                         :workspaceStrategy '(:type "root")))
           (input (t3-code-compose-open-launch environment launch))
           request opened)
      (unwind-protect
          (with-current-buffer input
            (insert "Build the resolver")
            (should (string-match-p "New thread.*owner/repo.*project root"
                                    (t3-code-compose--header-line)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (prompt &rest _)
                         (if (string-prefix-p "Runtime" prompt)
                             "approval-required"
                           "plan"))))
              (call-interactively
               (plist-get (cdr (transient-get-suffix 't3-code-compose-launch-actions "p"))
                          :command))
              (call-interactively
               (plist-get (cdr (transient-get-suffix 't3-code-compose-launch-actions "P"))
                          :command)))
            (should (equal (buffer-string) "Build the resolver"))
            (should (string-match-p "approval-required.*plan"
                                    (t3-code-compose--header-line)))
            (cl-letf (((symbol-function 't3-code-request)
                       (lambda (_environment operation input callback)
                         (setq request (list operation input))
                         (should (string-match-p "\"options\":\\[{\"id\""
                                                 (json-serialize input)))
                         (funcall callback '(:threadId "thread-new") nil)))
                      ((symbol-function 't3-code-thread-open)
                       (lambda (_environment thread)
                         (setq opened thread)
                         (generate-new-buffer " *opened*"))))
              (t3-code-compose-send))
            (should (equal (car request) "thread.create"))
            (should (equal (plist-get (cadr request) :text) "Build the resolver"))
            (should (equal (plist-get (cadr request) :projectId) "project-1"))
            (should (equal (plist-get (cadr request) :runtimeMode) "approval-required"))
            (should (equal (plist-get (cadr request) :interactionMode) "plan"))
            (should (equal (plist-get (cadr request) :workspaceStrategy) '(:type "root")))
            (should-not (plist-member (cadr request) :projectName))
            (should (equal (plist-get opened :id) "thread-new"))
            (should-not (buffer-live-p input)))
        (when (buffer-live-p input) (kill-buffer input))))))

(ert-deftest t3-code-test-thread-ignores-remote-file-references ()
  (let ((root (make-temp-file "t3-root" t)))
    (unwind-protect
        ;; A stand-in remote handler: name syntax is fine, any access fails.
        (let ((file-name-handler-alist
               (list (cons "\\`/[^/|:]+:"
                           (lambda (operation &rest _)
                             (if (eq operation 'file-remote-p) t
                               (ert-fail (format "Touched a remote file: %s" operation))))))))
          (should-not (t3-code-thread--resolve-file "/ssh:host:/etc/passwd" root))
          ;; Nor against a remote server, whose prefix the agent cannot change.
          (should-not (t3-code-thread--resolve-file "/ssh:other:/etc/passwd" "/srv/"
                                                    "/ssh:host:")))
      (delete-directory root t))))

(ert-deftest t3-code-test-markdown-code-fences-cannot-enable-arbitrary-modes ()
  (should (t3-code-markdown--safe-mode-p 'emacs-lisp-mode))
  (should-not (t3-code-markdown--safe-mode-p 'global-hl-line-mode))
  (should-not (t3-code-markdown--safe-mode-p 'server-mode))
  (skip-unless (require 'markdown-mode nil t))
  (let ((t3-code-markdown-mode 'gfm-mode)
        (enabled nil)
        (hook-ran nil))
    (cl-letf (((symbol-function 't3-test-probe-mode) (lambda (&rest _) (setq enabled t)))
              (emacs-lisp-mode-hook (list (lambda () (setq hook-ran t)))))
      (t3-code-markdown-fontify "```t3-test-probe\nx\n```\n\n```emacs-lisp\n(car x)\n```\n"
                                'markdown))
    (should-not enabled)
    (should-not hook-ran)))

(provide 't3-code-thread-test)
;;; t3-code-thread-test.el ends here
