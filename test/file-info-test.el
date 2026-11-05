;;; file-info-test.el --- Tests for file-info -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'jsonrpc)
(require 'file-info)

(defvar lsp-mode nil)
(defvar lsp-proxy-mode nil)
(defvar lsp-proxy--connection nil)

(defmacro file-info-test--with-proxy (&rest body)
  "Run BODY in a file buffer with an active, stubbed proxy."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (setq buffer-file-name "/tmp/file-info-test.js")
     (let ((lsp-mode nil)
           (lsp-proxy-mode t)
           (lsp-proxy--connection 'test-connection))
       (cl-letf (((symbol-function 'lsp-proxy--connection-alivep)
                  (lambda () t))
                 ((symbol-function 'lsp-proxy--build-params)
                  (lambda (params)
                    (list :uri "file:///tmp/file-info-test.js" :params params))))
         ,@body))))

(ert-deftest file-info-lsp-proxy-server-names ()
  (dolist (servers '(((:name "vtsls") (:name "eslint"))
                     [(:name "vtsls") (:name "eslint")]))
    (file-info-test--with-proxy
      (let (request)
        (cl-letf (((symbol-function 'jsonrpc-request)
                   (lambda (&rest args)
                     (setq request args)
                     (list :languageServers servers)))
                  ;; lsp-proxy loads Eglot, but does not use its server object.
                  ((symbol-function 'eglot-current-server) (lambda () nil))
                  ((symbol-function 'eglot--server-info) #'ignore))
          (should (equal (file-info--get-active-lsp-servers) "vtsls, eslint"))
          (should (equal request
                         '(test-connection emacs/getWorkspaceInfo
                           (:uri "file:///tmp/file-info-test.js" :params nil)
                           :timeout 0.2))))))))

(ert-deftest file-info-lsp-proxy-empty-servers ()
  (dolist (workspace '(nil (:languageServers nil) (:languageServers [])))
    (file-info-test--with-proxy
      (let (requested)
        (cl-letf (((symbol-function 'jsonrpc-request)
                   (lambda (&rest _) (setq requested t) workspace)))
          (should-not (file-info--get-active-lsp-servers)))
        (should requested)))))

(ert-deftest file-info-lsp-proxy-request-failure ()
  (dolist (failure '((error "Request failed")
                     (jsonrpc-error "Timed out")))
    (file-info-test--with-proxy
      (let (requested)
        (cl-letf (((symbol-function 'jsonrpc-request)
                   (lambda (&rest _)
                     (setq requested t)
                     (signal (car failure) (cdr failure)))))
          (should-not (file-info--get-active-lsp-servers)))
        (should requested)))))

(ert-deftest file-info-lsp-proxy-does-not-request-when-unavailable ()
  (dolist (state '(disabled disconnected fileless))
    (file-info-test--with-proxy
      (when (eq state 'disabled) (setq lsp-proxy-mode nil))
      (when (eq state 'fileless) (setq buffer-file-name nil))
      (let (calls)
        (cl-letf (((symbol-function 'lsp-proxy--connection-alivep)
                   (lambda () (not (eq state 'disconnected))))
                  ((symbol-function 'jsonrpc-request)
                   (lambda (&rest _) (push 'request calls) nil))
                  ((symbol-function 'lsp-proxy--ensure-connection)
                   (lambda () (push 'startup calls)))
                  ((symbol-function 'eglot-current-server) (lambda () nil))
                  ((symbol-function 'eglot--server-info) #'ignore))
          (should-not (file-info--get-active-lsp-servers)))
        (should-not calls)))))

(ert-deftest file-info-lsp-mode-server-names ()
  (let ((lsp-mode t)
        (lsp-proxy-mode nil))
    (cl-letf (((symbol-function 'lsp-workspaces) (lambda () '(one two)))
              ((symbol-function 'lsp--workspace-print)
               (lambda (server) (symbol-name server))))
      (should (equal (file-info--get-active-lsp-servers) "one, two")))))

(ert-deftest file-info-eglot-server-name ()
  (let ((lsp-mode nil)
        (lsp-proxy-mode nil))
    (cl-letf (((symbol-function 'eglot-current-server) (lambda () 'test-server))
              ((symbol-function 'eglot--server-info)
               (lambda (server)
                 (should (eq server 'test-server))
                 '(:name "eglot-server"))))
      (should (equal (file-info--get-active-lsp-servers) "eglot-server")))))

(ert-deftest file-info-lsp-proxy-one-request-per-popup ()
  (dolist (scenario '(success empty timeout))
    (file-info-test--with-proxy
      (let ((file-info-handlers
             (list (seq-find (lambda (handler)
                               (equal (plist-get handler :name) "Enabled LSP"))
                             file-info-handlers)))
            (file-info--cache nil)
            (requests 0))
        (cl-letf (((symbol-function 'file-info--prepare-data) #'ignore)
                  ((symbol-function 'call-interactively) #'ignore)
                  ((symbol-function 'jsonrpc-request)
                   (lambda (&rest _)
                     (setq requests (1+ requests))
                     (pcase scenario
                       ('success '(:languageServers [(:name "vtsls")]))
                       ('timeout (signal 'jsonrpc-error '("Timed out")))))))
          (file-info-show)
          (should (= requests 1))
          (file-info-show)
          (should (= requests 2))
          (should-not file-info--cache))))))

(ert-deftest file-info-lsp-proxy-bindings-reuse-displayed-value ()
  (file-info-test--with-proxy
    (let ((file-info-handlers
           (list (seq-find (lambda (handler)
                             (equal (plist-get handler :name) "Enabled LSP"))
                           file-info-handlers)))
          (file-info--cache nil)
          (kill-ring nil)
          (requests 0))
      (cl-letf (((symbol-function 'file-info--prepare-data) #'ignore)
                ((symbol-function 'jsonrpc-request)
                 (lambda (&rest _)
                   (setq requests (1+ requests))
                   (list :languageServers
                         (list (list :name (if (= requests 1) "vtsls" "eslint")))))))
        (dolist (expected '("vtsls" "eslint"))
          (let* ((values (make-hash-table :test #'eq))
                 (text (file-info--get-pretty-information values))
                 (bindings (file-info--get-hydra-bindings values)))
            (should (string-match-p expected text))
            (call-interactively (cadr (assoc "L" bindings)))
            (should (equal (car kill-ring) expected))))
        (should (= requests 2))))))

;;; file-info-test.el ends here
