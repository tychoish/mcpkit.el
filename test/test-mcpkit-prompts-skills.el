;;; test-mcpkit-prompts-skills.el --- Tests for MCP prompts and skills -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for MCP 2025-11-25 prompts/list, prompts/get, resources/list,
;; resources/templates/list, resources/read, and skill:// directory delivery.

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'mcpkit)

(defun test-mcpkit--dispatch-sync (body active-services)
  "Invoke `mcpkit--handle-request-payload' synchronously and return response plist."
  (let (captured)
    (mcpkit--handle-request-payload
     (json-serialize body)
     active-services
     (lambda (_status resp &rest _)
       (setq captured resp)))
    captured))

(ert-deftest test-mcpkit-initialize-negotiation ()
  (let ((mcpkit-registry nil))
    (let* ((svc (mcpkit-define-service 'test-init))
           (resp-25 (test-mcpkit--dispatch-sync
                     '(:jsonrpc "2.0" :id 1 :method "initialize"
                       :params (:protocolVersion "2025-11-25"))
                     (list (cons svc 'error))))
           (resp-24 (test-mcpkit--dispatch-sync
                     '(:jsonrpc "2.0" :id 2 :method "initialize"
                       :params (:protocolVersion "2024-11-05"))
                     (list (cons svc 'error)))))
      (should (equal (plist-get (plist-get resp-25 :result) :protocolVersion) "2025-11-25"))
      (should (plist-get (plist-get (plist-get resp-25 :result) :capabilities) :prompts))
      (should (plist-get (plist-get (plist-get resp-25 :result) :capabilities) :resources))
      (should (equal (plist-get (plist-get resp-24 :result) :protocolVersion) "2024-11-05")))))

(ert-deftest test-mcpkit-prompts-list-and-get ()
  (let ((mcpkit-registry nil))
    (let* ((svc (mcpkit-define-service 'test-prompts))
           (active (list (cons svc 'error))))
      (mcpkit-register-prompt
       "fix_ci" svc
       :title "Fix CI"
       :description "Repair failing CI checks"
       :arguments '((:name "branch" :description "Git branch" :required t)
                    (:name "note" :description "Extra note" :required nil))
       :handler (lambda (args)
                  (format "Fix CI on branch %s (%s)"
                          (plist-get args :branch)
                          (or (plist-get args :note) "none"))))
      (mcpkit-register-prompt
       "async_prompt" svc
       :description "Async test prompt"
       :async t
       :handler (lambda (_args done)
                  (funcall done (list :description "Rendered"
                                      :messages (list (list :role "user"
                                                            :content (list :type "text"
                                                                           :text "hello async")))))))
      ;; prompts/list
      (let* ((list-resp (test-mcpkit--dispatch-sync
                         '(:jsonrpc "2.0" :id 1 :method "prompts/list")
                         active))
             (prompts (plist-get (plist-get list-resp :result) :prompts)))
        (should (= (length prompts) 2)))
      ;; prompts/get sync valid
      (let* ((get-resp (test-mcpkit--dispatch-sync
                        '(:jsonrpc "2.0" :id 2 :method "prompts/get"
                          :params (:name "fix_ci" :arguments (:branch "main")))
                        active))
             (msgs (plist-get (plist-get get-resp :result) :messages)))
        (should (= (length msgs) 1))
        (should (equal (plist-get (plist-get (aref msgs 0) :content) :text)
                       "Fix CI on branch main (none)")))
      ;; prompts/get missing required arg -> -32602
      (let ((bad-resp (test-mcpkit--dispatch-sync
                       '(:jsonrpc "2.0" :id 3 :method "prompts/get"
                         :params (:name "fix_ci" :arguments (:note "only")))
                       active)))
        (should (= (plist-get (plist-get bad-resp :error) :code) mcpkit-error-invalid-params)))
      ;; prompts/get unknown prompt -> -32602
      (let ((unk-resp (test-mcpkit--dispatch-sync
                       '(:jsonrpc "2.0" :id 4 :method "prompts/get"
                         :params (:name "does_not_exist"))
                       active)))
        (should (= (plist-get (plist-get unk-resp :error) :code) mcpkit-error-invalid-params)))
      ;; prompts/get async
      (let* ((async-resp (test-mcpkit--dispatch-sync
                          '(:jsonrpc "2.0" :id 5 :method "prompts/get"
                            :params (:name "async_prompt"))
                          active))
             (msgs (plist-get (plist-get async-resp :result) :messages)))
        (should (equal (plist-get (plist-get (aref msgs 0) :content) :text)
                       "hello async"))))))

(ert-deftest test-mcpkit-skill-directory-resources ()
  (let* ((mcpkit-registry nil)
         (tmp (make-temp-file "mcpkit-skills-" t))
         (outside (make-temp-file "mcpkit-outside-"))
         (skill-dir (expand-file-name "demo-skill" tmp))
         (refs-dir (expand-file-name "references" skill-dir)))
    (unwind-protect
        (progn
          (make-directory refs-dir t)
          (with-temp-file outside (insert "SECRET"))
          (with-temp-file (expand-file-name "SKILL.md" skill-dir)
            (insert "---\nname: demo-skill\ndescription: |\n  A demo skill\n  for testing.\n---\n# Demo\nBody\n"))
          (with-temp-file (expand-file-name "guide.md" refs-dir)
            (insert "# Guide\nCompanion content\n"))
          (make-symbolic-link outside (expand-file-name "escape.txt" skill-dir))
          (let* ((svc (mcpkit-define-service 'test-skills))
                 (active (list (cons svc 'error)))
                 (names (mcpkit-register-skill-directory tmp svc)))
            (should (equal names '("demo-skill")))
            ;; resources/list includes SKILL.md
            (let* ((res-list (test-mcpkit--dispatch-sync
                              '(:jsonrpc "2.0" :id 1 :method "resources/list")
                              active))
                   (items (plist-get (plist-get res-list :result) :resources)))
              (should (= (length items) 1))
              (should (equal (plist-get (aref items 0) :uri) "skill://demo-skill/SKILL.md"))
              (should (equal (plist-get (aref items 0) :description) "A demo skill for testing.")))
            ;; resources/templates/list includes skill://{name}/{path}
            (let* ((tpl-list (test-mcpkit--dispatch-sync
                              '(:jsonrpc "2.0" :id 2 :method "resources/templates/list")
                              active))
                   (tpls (plist-get (plist-get tpl-list :result) :resourceTemplates)))
              (should (= (length tpls) 1))
              (should (equal (plist-get (aref tpls 0) :uriTemplate) "skill://{name}/{path}")))
            ;; resources/read exact SKILL.md
            (let* ((r1 (test-mcpkit--dispatch-sync
                        '(:jsonrpc "2.0" :id 3 :method "resources/read"
                          :params (:uri "skill://demo-skill/SKILL.md"))
                        active))
                   (c1 (aref (plist-get (plist-get r1 :result) :contents) 0)))
              (should (string-match-p "# Demo" (plist-get c1 :text))))
            ;; resources/read companion file via template
            (let* ((r2 (test-mcpkit--dispatch-sync
                        '(:jsonrpc "2.0" :id 4 :method "resources/read"
                          :params (:uri "skill://demo-skill/references/guide.md"))
                        active))
                   (c2 (aref (plist-get (plist-get r2 :result) :contents) 0)))
              (should (equal (plist-get c2 :mimeType) "text/markdown"))
              (should (string-match-p "Companion content" (plist-get c2 :text))))
            ;; path traversal rejected with -32602
            (let ((r3 (test-mcpkit--dispatch-sync
                       '(:jsonrpc "2.0" :id 5 :method "resources/read"
                         :params (:uri "skill://demo-skill/../etc/passwd"))
                       active)))
              (should (= (plist-get (plist-get r3 :error) :code) mcpkit-error-invalid-params)))
            ;; symlink escaping skill root rejected with -32002
            (let ((r4 (test-mcpkit--dispatch-sync
                       '(:jsonrpc "2.0" :id 6 :method "resources/read"
                         :params (:uri "skill://demo-skill/escape.txt"))
                       active)))
              (should (= (plist-get (plist-get r4 :error) :code)
                         mcpkit-error-resource-not-found)))
            ;; unknown skill rejected with -32002
            (let ((r5 (test-mcpkit--dispatch-sync
                       '(:jsonrpc "2.0" :id 7 :method "resources/read"
                         :params (:uri "skill://nope/SKILL.md"))
                       active)))
              (should (= (plist-get (plist-get r5 :error) :code)
                         mcpkit-error-resource-not-found)))))
      (ignore-errors (delete-directory tmp t))
      (ignore-errors (delete-file outside)))))

(provide 'test-mcpkit-prompts-skills)
;;; test-mcpkit-prompts-skills.el ends here
