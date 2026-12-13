;;; mcpkit-foundation-test.el --- Dependency isolation checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'seq)

(defconst mcpkit-foundation-test-root
  (file-name-directory (directory-file-name (file-name-directory (or load-file-name buffer-file-name)))))
(ert-deftest mcpkit-foundation-core-without-agent-shell ()
  (when (featurep 'agent-shell)
    (ert-skip "agent-shell is already loaded"))
  (let ((load-path (cons mcpkit-foundation-test-root
                         (seq-remove (lambda (path) (string-match-p "agent-shell" path)) load-path)))
        (original-require (symbol-function 'require)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest args)
                 (when (eq feature 'agent-shell) (error "agent-shell unavailable"))
                 (apply original-require feature args))))
      (should-not (locate-library "agent-shell"))
      (require 'mcpkit)
      (require 'mcpkit-services)
      (when (mcpkit-active-port)
        (ert-skip "MCPKit already has an active listener"))
      (let ((mcpkit-service-modules nil)
            (mcpkit-registry nil)
            (mcpkit-services-port 0))
        (unwind-protect
            (progn
              (mcpkit-define-service 'foundation-test :port 0)
              (mcpkit-init-services-sync)
              (should (integerp (mcpkit-active-port)))
              (should-not (featurep 'agent-shell)))
          (mcpkit-stop-all-services))))))

(ert-deftest mcpkit-foundation-disabled-service-is-not-started ()
  "Automatic startup respects predicates even for registered services."
  (require 'mcpkit-services)
  (when (mcpkit-active-port)
    (ert-skip "MCPKit already has an active listener"))
  (let ((mcpkit-service-modules nil)
        (mcpkit-provider-functions nil)
        (mcpkit-registry nil)
        (mcpkit-services-port 0)
        (mcpkit-register-proxy-route nil))
    (unwind-protect
        (progn
          (mcpkit-define-service 'core-test)
          (mcpkit-define-service 'disabled-test :enabled-predicate (lambda () nil))
          (mcpkit-init-services-sync)
          (should (mcpkit-get-service 'disabled-test))
          (should-not (mcpkit--service-active-p (mcpkit-get-service 'disabled-test))))
      (mcpkit-stop-all-services))))

(ert-deftest mcpkit-foundation-provider-starts-on-shared-listener ()
  "Providers join the core listener on fresh and repeated initialization."
  (require 'mcpkit-services)
  (when (mcpkit-active-port)
    (ert-skip "MCPKit already has an active listener"))
  (let ((mcpkit-service-modules nil)
        (mcpkit-registry nil)
        (mcpkit-services-port 0)
        (mcpkit-register-proxy-route nil)
        (mcpkit-provider-functions
         (list (lambda ()
                 (unless (mcpkit-get-service 'provider-test)
                   (mcpkit-define-service 'provider-test))
                 '(provider-test)))))
    (unwind-protect
        (progn
          (mcpkit-define-service 'core-test)
          (mcpkit-init-services-sync)
          (let ((port (mcpkit-active-port)))
            (should (integerp port))
            (should (mcpkit--service-active-p (mcpkit-get-service 'provider-test)))
            (mcpkit-init-services-sync)
            (should (= port (mcpkit-active-port)))
            (should (= (length mcpkit--active-services) 2))))
      (mcpkit-stop-all-services))))
