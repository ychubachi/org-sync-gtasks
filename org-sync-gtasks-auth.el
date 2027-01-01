;;; org-sync-gtasks-auth.el --- Google authorization -*- lexical-binding: t -*-

;;; Commentary:
;; OAuth 2.0 for desktop applications.  Emacs listens on a loopback address to
;; receive the authorization code, and the credentials are stored in a file
;; encrypted with GnuPG.
;; See URL https://developers.google.com/identity/protocols/oauth2/native-app

;;; Code:
(require 'plstore)
(require 'subr-x)
(require 'url)
(require 'url-util)

(defcustom org-sync-gtasks-credential-file
  (locate-user-emacs-file "org-sync-gtasks.plstore")
  "The file to store the client ID, the client secret and the refresh token.
Its contents are encrypted with GnuPG."
  :type 'file
  :group 'org-sync-gtasks)

(defcustom org-sync-gtasks-authorization-timeout 300
  "Seconds to wait for the authorization in the browser."
  :type 'integer
  :group 'org-sync-gtasks)

(defvar org-sync-gtasks--auth-url "https://accounts.google.com/o/oauth2/v2/auth")
(defvar org-sync-gtasks--token-url "https://oauth2.googleapis.com/token")
(defvar org-sync-gtasks--scope "https://www.googleapis.com/auth/tasks")
(defvar org-sync-gtasks--email-scope "openid email"
  "The scope to know the email address of the account.")

(defconst org-sync-gtasks--default-account "default"
  "The account of headlines which do not have the GTASKS-ACCOUNT property.")

(defcustom org-sync-gtasks-account org-sync-gtasks--default-account
  "The name of the current Google account.
This is any name you like, not an email address.  Use
`org-sync-gtasks-switch-account' to change it in the current Emacs session."
  :type 'string
  :group 'org-sync-gtasks)

(defvar org-sync-gtasks--credentials nil
  "Alist of account names and their decrypted credentials.
A credential is a plist of :client-id, :client-secret, :refresh-token and
:email.  Credentials saved by an older version do not have :email.")

(defvar org-sync-gtasks--access-tokens nil
  "Alist of account names and their access tokens.
An access token is a cons cell of the token and its expiration time.")

;;; Credential file
(defconst org-sync-gtasks--entry-name "google-tasks"
  "The entry name of the default account in the credential file.
Those of the other accounts are followed by a colon and the account name.")

(defun org-sync-gtasks--account-entry (account)
  "Return the entry name of ACCOUNT in the credential file.
It is always ASCII, because plstore.el cannot read a file again if the names
of its entries have other characters."
  (if (equal account org-sync-gtasks--default-account)
      org-sync-gtasks--entry-name
    (concat org-sync-gtasks--entry-name ":" (url-hexify-string account))))

(defun org-sync-gtasks--entry-account (entry)
  "Return the account name of ENTRY, a name in the credential file."
  (if (equal entry org-sync-gtasks--entry-name)
      org-sync-gtasks--default-account
    (decode-coding-string
     (url-unhex-string
      (string-remove-prefix (concat org-sync-gtasks--entry-name ":") entry))
     'utf-8)))

(defun org-sync-gtasks--read-credential-file ()
  "Keep the credentials of all accounts in the credential file.
Do nothing if they are already kept, because GnuPG may ask for the passphrase
every time the file is decrypted."
  (when (and (not org-sync-gtasks--credentials)
             (file-exists-p org-sync-gtasks-credential-file))
    (let ((store (plstore-open
                  (expand-file-name org-sync-gtasks-credential-file))))
      (unwind-protect
          (setq org-sync-gtasks--credentials
                (mapcar (lambda (entry)
                          (cons (org-sync-gtasks--entry-account (car entry))
                                (cdr entry)))
                        (plstore-find store nil)))
        (plstore-close store)))))

(defun org-sync-gtasks--load-credential ()
  "Return the credential of the current account, or nil if it is not stored.
Decrypt the credential file if needed."
  (org-sync-gtasks--read-credential-file)
  (cdr (assoc org-sync-gtasks-account org-sync-gtasks--credentials)))

(defun org-sync-gtasks--save-credential (credential)
  "Encrypt CREDENTIAL of the current account and write it to the credential file.
The credentials of the other accounts are kept."
  (let ((file (expand-file-name org-sync-gtasks-credential-file)))
    (make-directory (file-name-directory file) t)
    (let ((store (plstore-open file)))
      (unwind-protect
          (with-file-modes #o600
            (plstore-put store
                         (org-sync-gtasks--account-entry org-sync-gtasks-account)
                         nil credential)
            (plstore-save store))
        (plstore-close store)))))

;;; Token endpoint
(defun org-sync-gtasks--request-token (credential params)
  "Send PARAMS to the token endpoint as the client in CREDENTIAL.
PARAMS is a list of (NAME VALUE).  Return the JSON response as an alist."
  (let* ((client (concat (url-hexify-string (plist-get credential :client-id))
                         ":"
                         (url-hexify-string (plist-get credential :client-secret))))
         (url-request-method "POST")
         (url-request-data (encode-coding-string
                            (url-build-query-string params) 'us-ascii))
         ;; With this Authorization header, url.el does not ask for a user name
         ;; when the server rejects the client.
         (url-request-extra-headers
          `(("Content-Type" . "application/x-www-form-urlencoded")
            ("Authorization" . ,(concat "Basic " (base64-encode-string client t)))))
         (buffer (or (url-retrieve-synchronously org-sync-gtasks--token-url t t)
                     (error "GTasks: No response from the token endpoint"))))
    (unwind-protect
        (with-current-buffer buffer
          (goto-char (point-min))
          (unless (re-search-forward "\r?\n\r?\n" nil t)
            (error "GTasks: Invalid response from the token endpoint"))
          (condition-case nil
              (json-parse-buffer :object-type 'alist)
            (json-parse-error
             (error "GTasks: Invalid response from the token endpoint"))))
      (kill-buffer buffer))))

(defun org-sync-gtasks--check-token-response (response)
  "Signal an error if RESPONSE of the token endpoint is an error."
  (when-let ((err (alist-get 'error response)))
    (error "GTasks: Authorization failed: %s (%s)"
           err (alist-get 'error_description response "no description"))))

(defun org-sync-gtasks--set-access-token (response)
  "Keep the access token of the current account in RESPONSE until it expires.
Return the access token."
  (let ((token (alist-get 'access_token response)))
    (unless token
      (error "GTasks: The response has no access token"))
    (setf (alist-get org-sync-gtasks-account org-sync-gtasks--access-tokens
                     nil nil #'equal)
          (cons token
                (+ (float-time) (alist-get 'expires_in response 0) -60)))
    token))

;;; Email address
(defun org-sync-gtasks--id-token-email (response)
  "Return the email address in the ID token of RESPONSE, or nil.
The signature is not verified because the token endpoint sent it directly."
  (ignore-errors
    (alist-get 'email
               (json-parse-string
                (decode-coding-string
                 (base64-decode-string
                  (cadr (split-string (alist-get 'id_token response) "\\."))
                  t)
                 'utf-8)
                :object-type 'alist))))

(defun org-sync-gtasks--account-email (account)
  "Return the email address of ACCOUNT, or nil if it is not known.
This does not decrypt the credential file."
  (plist-get (cdr (assoc account org-sync-gtasks--credentials)) :email))

(defun org-sync-gtasks--describe-account (account)
  "Return the name of ACCOUNT with its email address."
  (format "%s (%s)" account
          (or (org-sync-gtasks--account-email account) "unknown email address")))

;;; Authorization in the browser
(defun org-sync-gtasks--random-string ()
  "Return a cryptographically secure random string."
  (secure-hash 'sha256 'iv-auto 32))

(defun org-sync-gtasks--parse-redirect (request state)
  "Parse the HTTP REQUEST redirected from the authorization page.
Return (code . CODE) or (error . MESSAGE).  Return nil if this is another
request, or if it does not have the expected STATE."
  (when (string-match "\\`GET /\\?\\([^ ]*\\) HTTP/" request)
    (let* ((query (url-parse-query-string (match-string 1 request)))
           (code (cadr (assoc "code" query)))
           (err (cadr (assoc "error" query))))
      (when (equal (cadr (assoc "state" query)) state)
        (cond (err (cons 'error err))
              (code (cons 'code code)))))))

(defun org-sync-gtasks--respond (process status text)
  "Send a small page with STATUS and TEXT to PROCESS and close it."
  (process-send-string
   process
   (concat "HTTP/1.1 " status "\r\n"
           "Content-Type: text/plain; charset=utf-8\r\n"
           (format "Content-Length: %d\r\n" (string-bytes text))
           "Connection: close\r\n\r\n"
           text))
  (delete-process process))

(defun org-sync-gtasks--receive-code (state open-browser)
  "Wait for the authorization code on a loopback address.
STATE is the string to identify the request.  OPEN-BROWSER is called with the
redirect URI after the server has started.  Return (CODE . REDIRECT-URI)."
  (let* ((result nil)
         (deadline (+ (float-time) org-sync-gtasks-authorization-timeout))
         (server
          (make-network-process
           :name "org-sync-gtasks-auth" :server t :noquery t
           :family 'ipv4 :host "127.0.0.1" :service t :coding 'binary
           :filter
           (lambda (process string)
             (let ((request (concat (process-get process :request) string)))
               (process-put process :request request)
               (cond
                ((string-search "\r\n\r\n" request)
                 (let ((redirect (org-sync-gtasks--parse-redirect request state)))
                   (when redirect
                     (setq result (or result redirect)))
                   (org-sync-gtasks--respond
                    process
                    (if redirect "200 OK" "404 Not Found")
                    (pcase (car redirect)
                      ('code "Authorization code received.  Return to Emacs.")
                      ('error "Authorization failed.  Return to Emacs.")
                      (_ "Not found.")))))
                ;; Too long for a redirect.
                ((> (length request) 65536)
                 (delete-process process)))))))
         (redirect-uri (format "http://127.0.0.1:%d"
                               (process-contact server :service))))
    (unwind-protect
        (progn
          (funcall open-browser redirect-uri)
          (while (and (not result) (< (float-time) deadline))
            (accept-process-output nil 0.5)))
      (delete-process server))
    (pcase result
      (`(code . ,code) (cons code redirect-uri))
      (`(error . ,err) (error "GTasks: Authorization failed: %s" err))
      (_ (error "GTasks: Timed out waiting for the authorization")))))

(defun org-sync-gtasks--authorize-in-browser (credential)
  "Let the user authorize the client in CREDENTIAL.
Return the response of the token endpoint."
  (let* ((state (org-sync-gtasks--random-string))
         (verifier (org-sync-gtasks--random-string))
         (challenge (base64url-encode-string
                     (secure-hash 'sha256 verifier nil nil t) t))
         (received
          (org-sync-gtasks--receive-code
           state
           (lambda (redirect-uri)
             (let ((url (concat
                         org-sync-gtasks--auth-url "?"
                         (url-build-query-string
                          `(("client_id" ,(plist-get credential :client-id))
                            ("redirect_uri" ,redirect-uri)
                            ("response_type" "code")
                            ("scope" ,(concat org-sync-gtasks--scope " "
                                              org-sync-gtasks--email-scope))
                            ("state" ,state)
                            ("code_challenge" ,challenge)
                            ("code_challenge_method" "S256")
                            ("access_type" "offline")
                            ;; Let the user choose one of the Google accounts.
                            ("prompt" "select_account consent"))))))
               (kill-new url)
               (with-demoted-errors "GTasks: Cannot open the browser: %S"
                 (browse-url url))
               (message "GTasks: Waiting for the authorization of the account \
\"%s\" in the browser (C-g to cancel).  If it does not open, paste the copied \
URL into a browser"
                        org-sync-gtasks-account)))))
         (response (org-sync-gtasks--request-token
                    credential
                    `(("grant_type" "authorization_code")
                      ("code" ,(car received))
                      ("redirect_uri" ,(cdr received))
                      ("code_verifier" ,verifier)))))
    (org-sync-gtasks--check-token-response response)
    (unless (alist-get 'refresh_token response)
      (error "GTasks: The response has no refresh token"))
    ;; The user can uncheck some of the scopes.
    (when-let ((scope (alist-get 'scope response)))
      (unless (member org-sync-gtasks--scope (split-string scope))
        (error "GTasks: The access to Google Tasks was not allowed")))
    response))

(defun org-sync-gtasks--read-credential ()
  "Ask the user for the client ID and the client secret."
  (let ((client-id (string-trim (read-string "Google OAuth client ID: ")))
        (client-secret (string-trim (read-passwd "Google OAuth client secret: "))))
    (when (or (string-empty-p client-id) (string-empty-p client-secret))
      (user-error "GTasks: The client ID and the client secret are required"))
    (list :client-id client-id :client-secret client-secret)))

;;;###autoload
(defun org-sync-gtasks-authorize (&optional reset)
  "Authorize this package to access Google Tasks of the current account.
The client ID and the client secret of another account are used if those of the
current account are not stored yet.  Ask for them if there are no accounts, or
if RESET is non-nil (interactively, with a prefix argument)."
  (interactive "P")
  (let* ((stored (unless reset
                   (or (org-sync-gtasks--load-credential)
                       (cdar org-sync-gtasks--credentials))))
         (credential (or stored (org-sync-gtasks--read-credential)))
         (response (org-sync-gtasks--authorize-in-browser credential))
         (email (org-sync-gtasks--id-token-email response))
         (new `( :client-id ,(plist-get credential :client-id)
                 :client-secret ,(plist-get credential :client-secret)
                 :refresh-token ,(alist-get 'refresh_token response)
                 ,@(when email (list :email email)))))
    (setf (alist-get org-sync-gtasks-account org-sync-gtasks--credentials
                     nil nil #'equal)
          new)
    (org-sync-gtasks--set-access-token response)
    (org-sync-gtasks--save-credential new)
    (force-mode-line-update t)
    ;; This also clears the message shown while waiting.
    (message "Google account: %s"
             (org-sync-gtasks--describe-account org-sync-gtasks-account))
    nil))

;;;###autoload
(defun org-sync-gtasks-switch-account (account &optional reset)
  "Use the Google account named ACCOUNT in the current Emacs session.
Authorize it in the browser if it is a new name.  RESET is passed to
`org-sync-gtasks-authorize' then (interactively, the prefix argument)."
  (interactive
   (progn
     (org-sync-gtasks--read-credential-file)
     (list (let ((completion-extra-properties
                  (list :annotation-function
                        (lambda (account)
                          (concat "  " (or (org-sync-gtasks--account-email account)
                                           "unknown email address"))))))
             (completing-read
              (format "Google account [current: %s]: "
                      (org-sync-gtasks--describe-account org-sync-gtasks-account))
              (mapcar #'car org-sync-gtasks--credentials) nil 'confirm))
           current-prefix-arg)))
  (setq account (string-trim account))
  (when (string-empty-p account)
    (user-error "GTasks: The account name is required"))
  ;; Do not switch if the authorization fails.
  (let ((org-sync-gtasks-account account))
    (unless (org-sync-gtasks--load-credential)
      (org-sync-gtasks-authorize reset)))
  (setq org-sync-gtasks-account account)
  (force-mode-line-update t)
  (message "Google account: %s" (org-sync-gtasks--describe-account account)))

(defun org-sync-gtasks--access-token ()
  "Return a valid access token of the current account.
Refresh it or ask for authorization if needed."
  (let ((token (cdr (assoc org-sync-gtasks-account
                           org-sync-gtasks--access-tokens))))
    (if (and token (< (float-time) (cdr token)))
        (car token)
      (let* ((credential (org-sync-gtasks--load-credential))
             (refresh-token (plist-get credential :refresh-token))
             (response (when refresh-token
                         (org-sync-gtasks--request-token
                          credential
                          `(("grant_type" "refresh_token")
                            ("refresh_token" ,refresh-token))))))
        (if (or (not response)
                ;; The refresh token is expired or revoked.
                (equal (alist-get 'error response) "invalid_grant"))
            (progn
              (org-sync-gtasks-authorize)
              (cadr (assoc org-sync-gtasks-account
                           org-sync-gtasks--access-tokens)))
          (org-sync-gtasks--check-token-response response)
          (org-sync-gtasks--set-access-token response))))))

(provide 'org-sync-gtasks-auth)
;;; org-sync-gtasks-auth.el ends here
