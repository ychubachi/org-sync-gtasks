;;; org-sync-gtasks-auth-test.el --- Tests for authorization -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'ert)
(require 'org-sync-gtasks-auth)

(defmacro org-sync-gtasks--auth-test (&rest body)
  "Run BODY without any existing credential."
  `(let* ((org-sync-gtasks-account "default")
          (org-sync-gtasks--credentials nil)
          (org-sync-gtasks--access-tokens nil)
          (org-sync-gtasks-authorization-timeout 5)
          (org-sync-gtasks-credential-file
           (expand-file-name "credential" (make-temp-file "gtasks-" t)))
          (kill-ring nil)
          (interprogram-cut-function nil))
     (unwind-protect
         (progn ,@body)
       (delete-directory (file-name-directory org-sync-gtasks-credential-file) t))))

(defun org-sync-gtasks--auth-test-get (uri path)
  "Send a GET request for PATH to the server at URI like a browser."
  (string-match ":\\([0-9]+\\)\\'" uri)
  (process-send-string
   (make-network-process :name "browser" :host "127.0.0.1" :noquery t
                         :service (string-to-number (match-string 1 uri)))
   (format "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n" path)))

(ert-deftest org-sync-gtasks--receive-code-test/code ()
  "The code is decoded, and unrelated requests are ignored."
  (org-sync-gtasks--auth-test
   (let* (uri
          (received (org-sync-gtasks--receive-code
                     "STATE"
                     (lambda (redirect-uri)
                       (setq uri redirect-uri)
                       (dolist (path '("/favicon.ico"
                                       "/?state=WRONG&code=BAD"
                                       "/?state=STATE&code=4%2FCODE&scope=x"))
                         (org-sync-gtasks--auth-test-get uri path))))))
     (should (equal received (cons "4/CODE" uri)))
     ;; The server is stopped.
     (should-error (org-sync-gtasks--auth-test-get uri "/")))))

(ert-deftest org-sync-gtasks--receive-code-test/denied ()
  "The user denied the access."
  (org-sync-gtasks--auth-test
   (should (string-match-p
            "access_denied"
            (cadr (should-error
                   (org-sync-gtasks--receive-code
                    "STATE"
                    (lambda (uri)
                      (org-sync-gtasks--auth-test-get
                       uri "/?error=access_denied&state=STATE")))))))))

(ert-deftest org-sync-gtasks--receive-code-test/timeout ()
  "Nobody answers."
  (org-sync-gtasks--auth-test
   (let ((org-sync-gtasks-authorization-timeout 0))
     (should-error (org-sync-gtasks--receive-code "STATE" #'ignore)))))

(ert-deftest org-sync-gtasks-authorize-test ()
  "Authorize in the browser, and exchange the code for tokens."
  (org-sync-gtasks--auth-test
   (let (query params saved)
     (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " ID "))
               ((symbol-function 'read-passwd) (lambda (&rest _) "SECRET"))
               ((symbol-function 'browse-url)
                (lambda (url &rest _)
                  (setq query (url-parse-query-string
                               (cadr (split-string url "?"))))
                  (org-sync-gtasks--auth-test-get
                   (cadr (assoc "redirect_uri" query))
                   (concat "/?code=CODE&state=" (cadr (assoc "state" query))))))
               ((symbol-function 'org-sync-gtasks--request-token)
                (lambda (_credential p)
                  (setq params p)
                  '((access_token . "ACCESS") (refresh_token . "REFRESH")
                    (expires_in . 3600))))
               ((symbol-function 'org-sync-gtasks--save-credential)
                (lambda (credential) (setq saved credential))))
       ;; The first access starts the authorization.
       (should (equal (org-sync-gtasks--access-token) "ACCESS")))
     (should (equal saved '(:client-id "ID" :client-secret "SECRET"
                                       :refresh-token "REFRESH")))
     (should (equal (cadr (assoc "code" params)) "CODE"))
     (should (equal (assoc "redirect_uri" params) (assoc "redirect_uri" query)))
     (should (equal (cadr (assoc "code_challenge" query))
                    (base64url-encode-string
                     (secure-hash 'sha256 (cadr (assoc "code_verifier" params))
                                  nil nil t)
                     t))))))

(ert-deftest org-sync-gtasks--access-token-test ()
  "Reuse the access token, refresh it, and authorize again if needed."
  (org-sync-gtasks--auth-test
   (setq org-sync-gtasks--credentials
         '(("default" :client-id "ID" :client-secret "SECRET"
            :refresh-token "REFRESH")))
   (let ((requests 0) response authorized)
     (cl-letf (((symbol-function 'org-sync-gtasks--request-token)
                (lambda (&rest _) (setq requests (1+ requests)) response))
               ((symbol-function 'org-sync-gtasks-authorize)
                (lambda (&rest _)
                  (setq authorized t
                        org-sync-gtasks--access-tokens
                        '(("default" "AGAIN" . 0))))))
       (setq response '((access_token . "NEW") (expires_in . 3600)))
       (should (equal (org-sync-gtasks--access-token) "NEW"))
       (should (equal (org-sync-gtasks--access-token) "NEW"))
       (should (equal requests 1))
       ;; Expired
       (setcdr (cdar org-sync-gtasks--access-tokens) 0)
       (setq response '((error . "invalid_client")))
       (should-error (org-sync-gtasks--access-token))
       (should-not authorized)
       (setq response '((error . "invalid_grant")))
       (should (equal (org-sync-gtasks--access-token) "AGAIN"))
       (should authorized)))))

(ert-deftest org-sync-gtasks-switch-account-test ()
  "Authorize a new account with the same client, and keep tokens separately."
  (org-sync-gtasks--auth-test
   (setq org-sync-gtasks--credentials
         '(("default" :client-id "ID" :client-secret "SECRET"
            :refresh-token "DEFAULT")))
   (let (fail saved)
     (cl-letf (((symbol-function 'org-sync-gtasks--authorize-in-browser)
                (lambda (credential)
                  (should (equal (plist-get credential :client-id) "ID"))
                  (when fail (error "Denied"))
                  '((access_token . "WORK-ACCESS") (refresh_token . "WORK")
                    (expires_in . 3600))))
               ((symbol-function 'org-sync-gtasks--request-token)
                (lambda (credential _params)
                  `((access_token . ,(plist-get credential :refresh-token))
                    (expires_in . 3600))))
               ((symbol-function 'org-sync-gtasks--save-credential)
                (lambda (credential)
                  (push (cons org-sync-gtasks-account credential) saved))))
       ;; The account is not changed if the authorization fails.
       (setq fail t)
       (should-error (org-sync-gtasks-switch-account "work"))
       (should (equal org-sync-gtasks-account "default"))
       (should-error (org-sync-gtasks-switch-account " "))
       (setq fail nil)
       (org-sync-gtasks-switch-account "work")
       (should (equal org-sync-gtasks-account "work"))
       (should (equal saved '(("work" :client-id "ID" :client-secret "SECRET"
                               :refresh-token "WORK"))))
       (should (equal (org-sync-gtasks--access-token) "WORK-ACCESS"))
       ;; A known account does not need the authorization.
       (setq fail t)
       (org-sync-gtasks-switch-account "default")
       (should (equal (org-sync-gtasks--access-token) "DEFAULT"))
       (org-sync-gtasks-switch-account "work")
       (should (equal (org-sync-gtasks--access-token) "WORK-ACCESS"))))))

(ert-deftest org-sync-gtasks--account-entry-test ()
  "The default account uses the entry of the older versions."
  (should (equal (org-sync-gtasks--account-entry "default") "google-tasks"))
  (dolist (account '("default" "work" "a:b" "仕事 100%"))
    (should (string-match-p "\\`[[:ascii:]]+\\'"
                            (org-sync-gtasks--account-entry account)))
    (should (equal (org-sync-gtasks--entry-account
                    (org-sync-gtasks--account-entry account))
                   account))))

(ert-deftest org-sync-gtasks-email-test ()
  "Save the email address, and show it with the account name."
  (org-sync-gtasks--auth-test
   (setq org-sync-gtasks--credentials
         '(("default" :client-id "ID" :client-secret "SECRET"
            :refresh-token "OLD")))
   (let* (saved
          scope
          (granted (concat "openid " org-sync-gtasks--scope))
          (id-token (concat "HEADER."
                            (base64url-encode-string
                             "{\"sub\":\"1\",\"email\":\"me@example.com\"}" t)
                            ".SIGNATURE")))
     (should (equal (org-sync-gtasks--describe-account "default")
                    "default (unknown email address)"))
     (cl-letf (((symbol-function 'org-sync-gtasks--receive-code)
                (lambda (_state open)
                  (funcall open "http://127.0.0.1:1")
                  '("CODE" . "http://127.0.0.1:1")))
               ((symbol-function 'browse-url)
                (lambda (url &rest _)
                  (setq scope (cadr (assoc "scope" (url-parse-query-string
                                                    (cadr (split-string url "?"))))))))
               ((symbol-function 'org-sync-gtasks--request-token)
                (lambda (&rest _)
                  `((access_token . "ACCESS") (refresh_token . "NEW")
                    (expires_in . 3600) (scope . ,granted)
                    (id_token . ,id-token))))
               ((symbol-function 'org-sync-gtasks--save-credential)
                (lambda (credential) (setq saved credential))))
       (org-sync-gtasks-authorize)
       (should (equal (split-string scope)
                      (list org-sync-gtasks--scope "openid" "email")))
       (should (equal saved '( :client-id "ID" :client-secret "SECRET"
                               :refresh-token "NEW" :email "me@example.com")))
       (should (equal (org-sync-gtasks--describe-account "default")
                      "default (me@example.com)"))
       ;; The user did not allow the access to Google Tasks.
       (setq granted "openid email" saved nil)
       (should-error (org-sync-gtasks-authorize))
       (should-not saved)))
   (dolist (response '(nil ((id_token . "BROKEN")) ((id_token . "A.B.C"))))
     (should-not (org-sync-gtasks--id-token-email response)))))

;;; org-sync-gtasks-auth-test.el ends here
