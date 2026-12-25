;;; test-mcpkit-roles.el --- Role policy and gating tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'cl-lib)
(require 'mcpkit)
(require 'mcpkit-search)
(require 'mcpkit-proxy)
(require 'mcpkit-agent-shell)

(ert-deftest test-mcpkit-role-policy-filtering-and-auth ()
  (let ((mcpkit-role-policies (make-hash-table :test #'eq))
        (svc (make-mcpkit-service--raw :name 'demo)))
    (setf (map-elt (mcpkit-service-tools svc) "read_item")
          (make-mcpkit-tool :name "read_item" :service 'demo
                            :description "Read" :handler (lambda (_a d) (funcall d nil "ok"))))
    (setf (map-elt (mcpkit-service-tools svc) "edit_item")
          (make-mcpkit-tool :name "edit_item" :service 'demo
                            :description "Edit" :handler (lambda (_a d) (funcall d nil "bad"))))
    (mcpkit-register-role-policy 'reader
                                 :allowed-services '(demo)
                                 :denied-tools '("edit_item")
                                 :token "secret-123")
    ;; Role nil leaves everything allowed
    (should (mcpkit-tool-allowed-for-role-p "edit_item" 'demo nil))
    ;; Unknown role fails closed
    (should-not (mcpkit-tool-allowed-for-role-p "read_item" 'demo 'unknown))
    ;; Reader allows read_item + gateway, denies edit_item
    (should (mcpkit-tool-allowed-for-role-p "read_item" 'demo 'reader))
    (should (mcpkit-tool-allowed-for-role-p "search_tools" 'mcpkit 'reader))
    (should-not (mcpkit-tool-allowed-for-role-p "edit_item" 'demo 'reader))
    ;; Token check
    (should (mcpkit--role-auth-error 'reader nil))
    (should (mcpkit--role-auth-error 'reader "wrong"))
    (should-not (mcpkit--role-auth-error 'reader "secret-123"))
    ;; tools/list filters by role
    (let* ((mcpkit--request-role 'reader)
           (mcpkit-search-mode 'never)
           (resp (mcpkit--handle-tools-list 1 (list (cons svc 'namespace))))
           (names (seq-map (lambda (d) (plist-get d :name))
                           (append (plist-get (plist-get resp :result) :tools) nil))))
      (should (seq-some (lambda (n) (string-suffix-p "read_item" n)) names))
      (should-not (seq-some (lambda (n) (string-suffix-p "edit_item" n)) names)))
    ;; tools/call rejects denied tool with -32003
    (let ((mcpkit--request-role 'reader)
          (captured nil))
      (mcpkit--handle-tools-call
       2 '(:name "demo__edit_item" :arguments nil) (list (cons svc 'namespace))
       (lambda (status resp &rest _) (setq captured (cons status resp))))
      (should (eq (car captured) 'error))
      (should (= (plist-get (plist-get (cdr captured) :error) :code) -32003)))
    ;; search_tools respects role
    (let ((mcpkit--request-role 'reader))
      (let ((found (seq-map #'mcpkit-tool-name
                            (mcpkit-search-query "" :include-proxies nil
                                                 :active-services (list (cons svc 'namespace))))))
        (should (seq-some (lambda (n) (string-suffix-p "read_item" n)) found))
        (should-not (seq-some (lambda (n) (string-suffix-p "edit_item" n)) found))))))

(ert-deftest test-mcpkit-agent-shell-role-and-token-headers ()
  (let ((buf (generate-new-buffer " *mcpkit-role-test*")))
    (unwind-protect
        (with-current-buffer buf
          (setq-local mcpkit-agent-shell-role 'front-desk)
          (setq-local mcpkit-agent-shell-token "tok-xyz")
          (cl-letf (((symbol-function 'mcpkit-agent-shell--port) (lambda () 9999))
                    ((symbol-function 'mcpkit-agent-shell--proxy-port) (lambda (_p _i) nil)))
            (let ((spec (mcpkit-agent-shell--server-spec)))
              (should (string-match-p "role=front-desk" (cdr (assq 'url spec))))
              (should (equal (cdr (assq 'headers spec))
                             '(((name . "Authorization")
                                (value . "Bearer tok-xyz"))))))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest test-mcpkit-proxy-forwards-authorization-header ()
  (let ((seen-headers nil))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (_url &rest _)
                 (setq seen-headers url-request-extra-headers)
                 (let ((b (generate-new-buffer " *mock-http*")))
                   (with-current-buffer b
                     (insert "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}"))
                   b))))
      (mcpkit-proxy--forward-request
       9999 "{}" "role=reader" '(("Authorization" . "Bearer abc")))
      (should (equal (cdr (assoc "Authorization" seen-headers))
                     "Bearer abc")))))

(provide 'test-mcpkit-roles)
;;; test-mcpkit-roles.el ends here