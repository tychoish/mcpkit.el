;;; test-mcpkit-tasks.el --- ERT tests for mcpkit-tasks.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Isolated unit tests for the wire-agnostic MCP task lifecycle store.

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'url)
(require 'test-helper nil t)
(require 'mcpkit)
(require 'mcpkit-tasks)
(require 'mcpkit-search)

(defmacro mcpkit-tasks-test--with-store (var &rest body)
  "Bind VAR to a fresh `mcpkit-task-store', execute BODY, and shut down."
  (declare (indent 1))
  `(let ((,var (mcpkit-tasks-make-store)))
     (unwind-protect
         (progn ,@body)
       (mcpkit-tasks-shutdown ,var))))

(ert-deftest mcpkit-tasks-test-id-generation-and-ttl-clamping ()
  "Task IDs are unique/unguessable and TTLs are clamped to bounds."
  (mcpkit-tasks-test--with-store store
    (let ((mcpkit-task-default-ttl 300)
          (mcpkit-task-max-ttl 600))
      (let* ((t1 (mcpkit-tasks-create store "sess-a" "tool1"))
             (t2 (mcpkit-tasks-create store "sess-a" "tool1" :ttl-ms 99999999))
             (t3 (mcpkit-tasks-create store "sess-a" "tool1" :ttl-ms 250)))
        (should (string-prefix-p "tsk_" (mcpkit-task-id t1)))
        (should (>= (length (mcpkit-task-id t1)) 36))
        (should-not (equal (mcpkit-task-id t1) (mcpkit-task-id t2)))
        (should (= (mcpkit-task-ttl-ms t1) 300000))
        (should (= (mcpkit-task-ttl-ms t2) 600000))
        (should (= (mcpkit-task-ttl-ms t3) 250))))))

(ert-deftest mcpkit-tasks-test-completion-and-error-transitions ()
  "Tasks transition atomically to completed or failed."
  (mcpkit-tasks-test--with-store store
    (let ((t-ok (mcpkit-tasks-create store "sess-1" "builder__run_tests"))
          (t-err (mcpkit-tasks-create store "sess-1" "builder__elisp_validate")))
      (should (eq (mcpkit-task-status t-ok) 'working))
      (should-not (mcpkit-task-terminal-p t-ok))
      (should (mcpkit-tasks-complete store (mcpkit-task-id t-ok)
                                     '(:content [(:type "text" :text "ok")]
                                       :isError :json-false)
                                     "Done"))
      (should (eq (mcpkit-task-status t-ok) 'completed))
      (should (mcpkit-task-terminal-p t-ok))
      (should (equal (plist-get (mcpkit-task-result t-ok) :isError) :json-false))
      ;; Cannot fail or re-complete after completion
      (should-not (mcpkit-tasks-fail store (mcpkit-task-id t-ok) -32603 "late"))
      (should (eq (mcpkit-task-status t-ok) 'completed))
      ;; Failure transition
      (should (mcpkit-tasks-fail store (mcpkit-task-id t-err) -32603 "boom"))
      (should (eq (mcpkit-task-status t-err) 'failed))
      (should (equal (plist-get (mcpkit-task-error t-err) :message) "boom"))
      (should-not (mcpkit-tasks-complete store (mcpkit-task-id t-err) '(:x 1))))))

(ert-deftest mcpkit-tasks-test-result-byte-limit ()
  "Oversized task results transition cleanly to failed."
  (mcpkit-tasks-test--with-store store
    (let ((mcpkit-task-max-result-bytes 64))
      (let ((task (mcpkit-tasks-create store "sess-1" "big")))
        (should-not (mcpkit-tasks-complete
                     store (mcpkit-task-id task)
                     (list :text (make-string 200 ?a))))
        (should (eq (mcpkit-task-status task) 'failed))
        (should (string-match-p "exceeds retention limit"
                                (plist-get (mcpkit-task-error task) :message)))))))

(ert-deftest mcpkit-tasks-test-cancel-vs-exit-races ()
  "Cancellation and completion race cleanly with single terminal transition."
  (mcpkit-tasks-test--with-store store
    ;; Cancel while working runs hook and blocks late completion.
    (let* ((hook-called 0)
           (t1 (mcpkit-tasks-create store "sess-1" "slow")))
      (with-mcpkit-task t1
        (should-not (mcpkit-task-cancelled-p))
        (mcpkit-on-cancel (lambda () (setq hook-called (1+ hook-called)))))
      (should (eq (mcpkit-task-status (mcpkit-tasks-cancel store "sess-1" (mcpkit-task-id t1)))
                  'cancelled))
      (should (= hook-called 1))
      ;; Late sentinel completion is ignored.
      (should-not (mcpkit-tasks-complete store (mcpkit-task-id t1) '(:late t)))
      (should (eq (mcpkit-task-status t1) 'cancelled))
      ;; Repeated cancel does not re-run hooks.
      (mcpkit-tasks-cancel store "sess-1" (mcpkit-task-id t1))
      (should (= hook-called 1)))
    ;; Already completed task cannot become cancelled.
    (let* ((hook-called 0)
           (t2 (mcpkit-tasks-create store "sess-1" "fast")))
      (with-mcpkit-task t2
        (mcpkit-on-cancel (lambda () (setq hook-called (1+ hook-called)))))
      (should (mcpkit-tasks-complete store (mcpkit-task-id t2) '(:ok t)))
      (let ((res (mcpkit-tasks-cancel store "sess-1" (mcpkit-task-id t2))))
        (should (eq (mcpkit-task-status res) 'completed))
        (should (= hook-called 0))))
    ;; Registering mcpkit-on-cancel outside task context is a no-op.
    (should-not (mcpkit-on-cancel (lambda () (error "Should not run"))))
    ;; Registering mcpkit-on-cancel after cancellation invokes immediately.
    (let ((t3 (mcpkit-tasks-create store "sess-1" "already-cancelled"))
          (ran nil))
      (mcpkit-tasks-cancel store "sess-1" (mcpkit-task-id t3))
      (with-mcpkit-task t3
        (should (mcpkit-task-cancelled-p))
        (mcpkit-on-cancel (lambda () (setq ran t))))
      (should ran))))

(ert-deftest mcpkit-tasks-test-session-isolation ()
  "Tasks cannot be accessed or cancelled across sessions."
  (mcpkit-tasks-test--with-store store
    (let ((task (mcpkit-tasks-create store "sess-owner" "secret-tool")))
      (should (eq (mcpkit-tasks-get store "sess-owner" (mcpkit-task-id task)) task))
      (should-not (mcpkit-tasks-get store "sess-other" (mcpkit-task-id task)))
      (should-not (mcpkit-tasks-get store "sess-owner" "tsk_missing"))
      (should-not (mcpkit-tasks-cancel store "sess-other" (mcpkit-task-id task)))
      (should (eq (mcpkit-task-status task) 'working))
      (let (await-outcome)
        (should (eq (mcpkit-tasks-await
                     store "sess-other" (mcpkit-task-id task)
                     (lambda (outcome _t) (setq await-outcome outcome)))
                    :immediate))
        (should (eq await-outcome :not-found))))))

(ert-deftest mcpkit-tasks-test-quotas-and-terminal-eviction ()
  "Per-session and global quotas evict oldest terminal tasks before rejecting."
  (mcpkit-tasks-test--with-store store
    (let ((mcpkit-task-max-per-session 2)
          (mcpkit-task-max-total 3))
      (let ((t1 (mcpkit-tasks-create store "s1" "op1"))
            (t2 (mcpkit-tasks-create store "s1" "op2")))
        ;; Both working -> 3rd in s1 fails with capacity error.
        (should-error (mcpkit-tasks-create store "s1" "op3")
                      :type 'mcpkit-task-capacity-error)
        ;; Complete t1 -> t3 evicts t1 and succeeds.
        (mcpkit-tasks-complete store (mcpkit-task-id t1) '(:done 1))
        (let ((t3 (mcpkit-tasks-create store "s1" "op3")))
          (should-not (mcpkit-tasks-get store "s1" (mcpkit-task-id t1)))
          (should (mcpkit-tasks-get store "s1" (mcpkit-task-id t2)))
          (should (mcpkit-tasks-get store "s1" (mcpkit-task-id t3)))
          ;; Now s1 has 2 working tasks (t2, t3); s2 can take 1 (global=3).
          (let ((t4 (mcpkit-tasks-create store "s2" "op4")))
            ;; All 3 global slots working -> s3 fails.
            (should-error (mcpkit-tasks-create store "s3" "op5")
                          :type 'mcpkit-task-capacity-error)
            ;; Complete t4 in s2 -> s3 evicts t4 globally.
            (mcpkit-tasks-complete store (mcpkit-task-id t4) '(:done 4))
            (let ((t5 (mcpkit-tasks-create store "s3" "op5")))
              (should-not (mcpkit-tasks-get store "s2" (mcpkit-task-id t4)))
              (should (mcpkit-tasks-get store "s3" (mcpkit-task-id t5))))))))))

(ert-deftest mcpkit-tasks-test-ttl-expiry-and-waiters ()
  "TTL timers expire tasks and await waiters resolve on completion or timeout."
  (mcpkit-tasks-test--with-store store
    ;; 1. Immediate waiter for already completed task
    (let ((done-task (mcpkit-tasks-create store "s1" "fast"))
          (got nil))
      (mcpkit-tasks-complete store (mcpkit-task-id done-task) '(:v 1))
      (should (eq (mcpkit-tasks-await
                   store "s1" (mcpkit-task-id done-task)
                   (lambda (outcome task) (setq got (list outcome task))))
                  :immediate))
      (should (equal got (list :terminal done-task))))
    ;; 2. Deferred waiter resolves on completion
    (let ((wait-task (mcpkit-tasks-create store "s1" "slow"))
          (got nil))
      (should (eq (mcpkit-tasks-await
                   store "s1" (mcpkit-task-id wait-task)
                   (lambda (outcome task) (setq got (list outcome task)))
                   5)
                  :waiting))
      (should-not got)
      (mcpkit-tasks-complete store (mcpkit-task-id wait-task) '(:v 2))
      (should (equal got (list :terminal wait-task))))
    ;; 3. Waiter times out cleanly without changing task state
    (let ((slow-task (mcpkit-tasks-create store "s1" "very-slow"))
          (got nil))
      (should (eq (mcpkit-tasks-await
                   store "s1" (mcpkit-task-id slow-task)
                   (lambda (outcome task) (setq got (list outcome task)))
                   0.03)
                  :waiting))
      (accept-process-output nil 0.1)
      (should (equal got (list :timeout slow-task)))
      (should (eq (mcpkit-task-status slow-task) 'working)))
    ;; 4. TTL expiry cancels working task, runs hook, and removes record
    (let ((exp-task (mcpkit-tasks-create store "s1" "ttl-test" :ttl-ms 40))
          (hook-ran nil)
          (wait-got nil))
      (with-mcpkit-task exp-task
        (mcpkit-on-cancel (lambda () (setq hook-ran t))))
      (mcpkit-tasks-await store "s1" (mcpkit-task-id exp-task)
                          (lambda (outcome _t) (setq wait-got outcome))
                          5)
      (accept-process-output nil 0.15)
      (should hook-ran)
      (should (eq wait-got :terminal))
      (should-not (mcpkit-tasks-get store "s1" (mcpkit-task-id exp-task))))))

(ert-deftest mcpkit-tasks-test-session-delete-and-shutdown ()
  "Deleting a session or shutting down cleans up working tasks and hooks."
  (let ((store (mcpkit-tasks-make-store))
        (h1 nil)
        (h2 nil)
        (w2 nil))
    (unwind-protect
        (let ((t1 (mcpkit-tasks-create store "s1" "a"))
              (t2 (mcpkit-tasks-create store "s2" "b")))
          (with-mcpkit-task t1 (mcpkit-on-cancel (lambda () (setq h1 t))))
          (with-mcpkit-task t2 (mcpkit-on-cancel (lambda () (setq h2 t))))
          (mcpkit-tasks-await store "s2" (mcpkit-task-id t2)
                              (lambda (outcome _t) (setq w2 outcome))
                              5)
          (mcpkit-tasks-delete-session store "s1")
          (should h1)
          (should-not h2)
          (should-not (mcpkit-tasks-get store "s1" (mcpkit-task-id t1)))
          (should (mcpkit-tasks-get store "s2" (mcpkit-task-id t2)))
          (mcpkit-tasks-shutdown store)
          (should h2)
          (should (eq w2 :shutdown))
          (should (= (map-length (mcpkit-task-store-tasks store)) 0))
          (should (= (map-length (mcpkit-task-store-by-session store)) 0)))
      (mcpkit-tasks-shutdown store))))

;;; Protocol Dispatch & HTTP Integration Tests

(defmacro mcpkit-tasks-test--with-server (&rest body)
  "Run BODY with isolated mcpkit registry, sessions, task store, and logs."
  (declare (indent 0))
  `(let ((mcpkit-registry nil)
         (mcpkit--active-services nil)
         (mcpkit--active-server nil)
         (mcpkit--active-port nil)
         (mcpkit--sessions (make-hash-table :test #'equal))
         (mcpkit-tasks--default-store (mcpkit-tasks-make-store))
         (mcpkit-enable-tasks nil)
         (mcpkit-task-allow-stateless-localhost nil))
     (unwind-protect
         (progn ,@body)
       (mcpkit-stop-all-services)
       (mcpkit-tasks-shutdown mcpkit-tasks--default-store))))

(defun mcpkit-tasks-test--dispatch (payload &optional active-services)
  "Dispatch JSON-RPC PAYLOAD on ACTIVE-SERVICES and await response."
  (let ((body (if (stringp payload) payload (mcpkit--serialize-response payload)))
        (resp nil)
        (done nil))
    (mcpkit--handle-request-payload
     body (or active-services mcpkit--active-services)
     (lambda (_status r &rest _) (setq resp r done t)))
    (let ((deadline (+ (float-time) 2.0)))
      (while (and (not done) (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    resp))

(defun mcpkit-tasks-test--http-post (port body-plist &optional session-id method)
  "Send HTTP METHOD (default POST) with BODY-PLIST to PORT and SESSION-ID.
Return plist (:status CODE :session SID :body PARSED-OR-STRING)."
  (let* ((url-request-method (or method "POST"))
         (url-request-extra-headers
          (delq nil
                (list '("Content-Type" . "application/json; charset=utf-8")
                      (when session-id (cons "Mcp-Session-Id" session-id)))))
         (url-request-data
          (when body-plist
            (encode-coding-string (mcpkit--serialize-response body-plist) 'utf-8)))
         (buf (url-retrieve-synchronously
               (format "http://127.0.0.1:%d/mcp" port) t t 5)))
    (unless buf
      (error "No HTTP response from localhost:%d" port))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (let ((code (if (looking-at "HTTP/[0-9.]+[[:space:]]+\\([0-9]+\\)")
                          (string-to-number (match-string 1))
                        0))
                (sid (when (re-search-forward "^Mcp-Session-Id:[[:space:]]*\\([^\r\n]+\\)" nil t)
                       (string-trim (match-string 1)))))
            (goto-char (point-min))
            (let ((raw (if (re-search-forward "\r?\n\r?\n" nil t)
                           (buffer-substring-no-properties (point) (point-max))
                         "")))
              (list :status code
                    :session sid
                    :body (condition-case nil
                              (mcpkit--parse-request raw)
                            (error raw))))))
      (kill-buffer buf))))

(ert-deftest mcpkit-tasks-test-feature-flag-and-legacy-versions ()
  "Disabled flag and legacy protocol versions preserve existing payloads."
  (mcpkit-tasks-test--with-server
    (let ((svc (mcpkit-define-service 'task-svc)))
      (mcpkit-register-tool 'opt-tool svc
        :description "Opt-in async tool"
        :async t
        :task-support 'optional
        (ignore args)
        (funcall done nil "opt-ok"))
      ;; 1. Disabled feature flag rejects 2026-07-28 and tasks/*
      (let* ((init-resp (mcpkit-tasks-test--dispatch
                         '(:jsonrpc "2.0" :id 1 :method "initialize"
                           :params (:protocolVersion "2026-07-28"
                                    :capabilities (:extensions (:io.modelcontextprotocol/tasks ()))))
                         svc))
             (init-res (plist-get init-resp :result)))
        (should (equal (plist-get init-res :protocolVersion) "2024-11-05"))
        (should-not (plist-get (plist-get init-res :capabilities) :extensions))
        (let ((get-resp (mcpkit-tasks-test--dispatch
                         '(:jsonrpc "2.0" :id 2 :method "tasks/get"
                           :params (:taskId "tsk_fake"))
                         svc)))
          (should (= (plist-get (plist-get get-resp :error) :code) -32601))))
      ;; 2. Enabled flag with legacy 2024-11-05 session omits extensions and runs sync
      (let ((mcpkit-enable-tasks t))
        (let* ((mcpkit--current-session nil)
               (init-resp (mcpkit-tasks-test--dispatch
                           '(:jsonrpc "2.0" :id 3 :method "initialize"
                             :params (:protocolVersion "2024-11-05"))
                           svc))
               (sess (car (map-values mcpkit--sessions))))
          (should (equal (plist-get (plist-get init-resp :result) :protocolVersion)
                         "2024-11-05"))
          (should-not (plist-get (plist-get (plist-get init-resp :result) :capabilities)
                                 :extensions))
          (let* ((mcpkit--current-session sess)
                 (call-resp (mcpkit-tasks-test--dispatch
                             '(:jsonrpc "2.0" :id 4 :method "tools/call"
                               :params (:name "opt-tool" :arguments ()))
                             svc))
                 (res (plist-get call-resp :result)))
            (should-not (plist-member res :resultType))
            (should (equal (plist-get (aref (plist-get res :content) 0) :text)
                           "opt-ok"))))))))

(ert-deftest mcpkit-tasks-test-negotiation-per-tool-and-per-request-caps ()
  "Task creation respects tool policy, per-request _meta caps, and predicate."
  (mcpkit-tasks-test--with-server
    (let ((mcpkit-enable-tasks t)
          (svc (mcpkit-define-service 'neg-svc)))
      (mcpkit-register-tool 'sync-only svc
        :description "Forbidden task support"
        (ignore args)
        "sync-val")
      (mcpkit-register-tool 'opt-async svc
        :description "Optional task support"
        :async t
        :task-support 'optional
        (ignore args)
        (run-at-time 0.05 nil (lambda () (funcall done nil "async-val"))))
      (mcpkit-register-tool 'cond-tool svc
        :description "Task only when isolated=t"
        :async t
        :task-support (lambda (a) (eq (plist-get a :isolated) t))
        (ignore args)
        (funcall done nil "cond-val"))
      (let* ((mcpkit--current-session nil)
             (init-resp (mcpkit-tasks-test--dispatch
                         '(:jsonrpc "2.0" :id 1 :method "initialize"
                           :params (:protocolVersion "2026-07-28"
                                    :capabilities (:extensions (:io.modelcontextprotocol/tasks ()))))
                         svc))
             (sess mcpkit--current-session))
        (should (equal (plist-get (plist-get init-resp :result) :protocolVersion)
                       "2026-07-28"))
        (should (plist-get (plist-get (plist-get init-resp :result) :capabilities)
                           :extensions))
        ;; 1. Forbidden tool runs normally with resultType=complete
        (let* ((r (mcpkit-tasks-test--dispatch
                   '(:jsonrpc "2.0" :id 2 :method "tools/call"
                     :params (:name "sync-only" :arguments ()))
                   svc))
               (res (plist-get r :result)))
          (should (equal (plist-get res :resultType) "complete"))
          (should (equal (plist-get (aref (plist-get res :content) 0) :text) "sync-val")))
        ;; 2. Caller omits io.modelcontextprotocol/tasks in per-request _meta -> runs normally
        (let* ((r (mcpkit-tasks-test--dispatch
                   '(:jsonrpc "2.0" :id 3 :method "tools/call"
                     :params (:name "opt-async" :arguments ()
                              :_meta (:io.modelcontextprotocol/protocolVersion "2026-07-28"
                                      :io.modelcontextprotocol/clientCapabilities (:roots ()))))
                   svc))
               (res (plist-get r :result)))
          (should (equal (plist-get res :resultType) "complete"))
          (should (equal (plist-get (aref (plist-get res :content) 0) :text) "async-val")))
        ;; 3. Predicate tool with isolated=false runs normally
        (let* ((r (mcpkit-tasks-test--dispatch
                   '(:jsonrpc "2.0" :id 4 :method "tools/call"
                     :params (:name "cond-tool" :arguments (:isolated :json-false)))
                   svc))
               (res (plist-get r :result)))
          (should (equal (plist-get res :resultType) "complete")))
        ;; 4. Predicate tool with isolated=true creates a task
        (let* ((r (mcpkit-tasks-test--dispatch
                   '(:jsonrpc "2.0" :id 5 :method "tools/call"
                     :params (:name "cond-tool" :arguments (:isolated t)))
                   svc))
               (res (plist-get r :result)))
          (should (equal (plist-get res :resultType) "task"))
          (should (stringp (plist-get res :taskId))))
        ;; 5. Optional tool via invoke_tool propagates CreateTaskResult
        (let* ((mcpkit--active-services (list (cons svc 'namespace)))
               (r (mcpkit-tasks-test--dispatch
                   `(:jsonrpc "2.0" :id 6 :method "tools/call"
                     :params (:name "invoke_tool"
                              :arguments (:name "neg-svc__opt-async"
                                          :arguments ,(make-hash-table :test #'equal))))
                   mcpkit--active-services))
               (res (plist-get r :result)))
          (should (equal (plist-get res :resultType) "task"))
          (should (stringp (plist-get res :taskId))))
        (ignore sess)))))

(ert-deftest mcpkit-tasks-test-http-end-to-end-session-isolation-and-cancel ()
  "End-to-end HTTP task create, concurrent call, wait, isolation, cancel, DELETE."
  (mcpkit-tasks-test--with-server
    (let ((mcpkit-enable-tasks t)
          (cancelled-count 0)
          (pending-timer nil))
      (mcpkit-define-service 'http-task-svc :port 0 :description "HTTP tasks test")
      (mcpkit-register-tool 'slow-work 'http-task-svc
        :description "Slow task"
        :async t
        :task-support 'optional
        (ignore args)
        (let ((tmr nil))
          (setq tmr (run-at-time 0.15 nil (lambda () (funcall done nil "work-done"))))
          (setq pending-timer tmr)
          (mcpkit-on-cancel
           (lambda ()
             (setq cancelled-count (1+ cancelled-count))
             (when (timerp tmr) (cancel-timer tmr))))))
      (mcpkit-register-tool 'ping 'http-task-svc
        :description "Quick ping"
        (ignore args)
        "pong")
      (mcpkit-start-service 'http-task-svc :port t)
      (let* ((port (mcpkit-active-port))
             ;; Session 1 & Session 2 initialize
             (init1 (mcpkit-tasks-test--http-post
                     port
                     '(:jsonrpc "2.0" :id 1 :method "initialize"
                       :params (:protocolVersion "2026-07-28"
                                :capabilities (:extensions (:io.modelcontextprotocol/tasks ()))))))
             (sid1 (plist-get init1 :session))
             (init2 (mcpkit-tasks-test--http-post
                     port
                     '(:jsonrpc "2.0" :id 2 :method "initialize"
                       :params (:protocolVersion "2026-07-28"
                                :capabilities (:extensions (:io.modelcontextprotocol/tasks ()))))))
             (sid2 (plist-get init2 :session)))
        (should (stringp sid1))
        (should (stringp sid2))
        (should-not (equal sid1 sid2))
        ;; 1. Start slow-work in session 1 -> returns CreateTaskResult immediately
        (let* ((call-res (mcpkit-tasks-test--http-post
                          port
                          '(:jsonrpc "2.0" :id 3 :method "tools/call"
                            :params (:name "http-task-svc__slow-work" :arguments ()))
                          sid1))
               (task-id (plist-get (plist-get (plist-get call-res :body) :result) :taskId)))
          (should (equal (plist-get (plist-get (plist-get call-res :body) :result) :resultType)
                         "task"))
          (should (stringp task-id))
          ;; 2. Concurrent normal call finishes immediately while task runs
          (let ((ping-res (mcpkit-tasks-test--http-post
                           port
                           '(:jsonrpc "2.0" :id 4 :method "tools/call"
                             :params (:name "http-task-svc__ping" :arguments ()))
                           sid1)))
            (should (equal (plist-get (aref (plist-get (plist-get (plist-get ping-res :body) :result)
                                                       :content)
                                            0)
                                      :text)
                           "pong")))
          ;; 3. Cross-session lookup & missing taskId return identical -32602 error
          (let ((cross (mcpkit-tasks-test--http-post
                        port
                        `(:jsonrpc "2.0" :id 5 :method "tasks/get"
                          :params (:taskId ,task-id))
                        sid2))
                (missing (mcpkit-tasks-test--http-post
                          port
                          '(:jsonrpc "2.0" :id 6 :method "tasks/get"
                            :params (:taskId "tsk_does_not_exist"))
                          sid1)))
            (should (= (plist-get (plist-get (plist-get cross :body) :error) :code) -32602))
            (should (equal (plist-get (plist-get cross :body) :error)
                           (plist-get (plist-get missing :body) :error))))
          ;; 4. Deferred HTTP :wait t waits via :keep-alive and returns inline result
          (let* ((wait-res (mcpkit-tasks-test--http-post
                            port
                            `(:jsonrpc "2.0" :id 7 :method "tasks/get"
                              :params (:taskId ,task-id :wait t))
                            sid1))
                   (ack (plist-get (plist-get wait-res :body) :result)))
            (should (equal (plist-get ack :resultType) "complete"))
            (should (equal (plist-get ack :status) "completed"))
            (should (equal (plist-get (aref (plist-get (plist-get ack :result) :content) 0) :text)
                           "work-done")))
          ;; 5. Start second task and cancel via tasks/cancel
          (let* ((call2 (mcpkit-tasks-test--http-post
                         port
                         '(:jsonrpc "2.0" :id 8 :method "tools/call"
                           :params (:name "http-task-svc__slow-work" :arguments ()))
                         sid1))
                 (tid2 (plist-get (plist-get (plist-get call2 :body) :result) :taskId))
                 (cancel-res (mcpkit-tasks-test--http-post
                              port
                              `(:jsonrpc "2.0" :id 9 :method "tasks/cancel"
                                :params (:taskId ,tid2))
                              sid1))
                 (cancel-ack (plist-get (plist-get cancel-res :body) :result)))
            (should (equal (plist-get cancel-ack :status) "cancelled"))
            (should (= cancelled-count 1)))
          ;; 6. Start third task and delete session via DELETE /mcp -> cancels task
          (let* ((call3 (mcpkit-tasks-test--http-post
                         port
                         '(:jsonrpc "2.0" :id 10 :method "tools/call"
                           :params (:name "http-task-svc__slow-work" :arguments ()))
                         sid1))
                 (tid3 (plist-get (plist-get (plist-get call3 :body) :result) :taskId))
                 (del-res (mcpkit-tasks-test--http-post port nil sid1 "DELETE")))
            (should (= (plist-get del-res :status) 200))
            (should (= cancelled-count 2))
            ;; Deleted session no longer resolves task
            (let ((after-del (mcpkit-tasks-test--http-post
                              port
                              `(:jsonrpc "2.0" :id 11 :method "tasks/get"
                                :params (:taskId ,tid3))
                              sid1)))
              (should (= (plist-get (plist-get (plist-get after-del :body) :error) :code)
                         -32602)))))
        (when (timerp pending-timer) (cancel-timer pending-timer))))))

(provide 'test-mcpkit-tasks)
;;; test-mcpkit-tasks.el ends here