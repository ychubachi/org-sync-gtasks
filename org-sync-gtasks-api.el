;;; org-sync-gtasks-api.el --- Google Tasks API functions -*- lexical-binding: t -*-

;;; Commentary:
;; Thin wrappers of the Google Tasks API.  Requests are hash tables or plists that
;; `json-serialize' understands, and responses are hash tables.
;; See URL https://developers.google.com/tasks/reference/rest

;;; Code:
(require 'url)
(require 'ht)
(require 'org-sync-gtasks-auth)

(define-error 'org-sync-gtasks-not-found "GTasks: Not found")

(defconst org-sync-gtasks--api-url "https://tasks.googleapis.com/tasks/v1/"
  "The base URL of the Google Tasks API.")

;;; Requests
(defun org-sync-gtasks--url-retrieve (token url &optional request-method request-data)
  "Retrieve URL with the access token TOKEN and return the response buffer.
REQUEST-METHOD defaults to GET.  REQUEST-DATA is an encoded JSON string."
  ;; url.el rejects non-ASCII data if any other part of the request is a
  ;; multibyte string, so make sure that the URL and the token are unibyte.
  (let ((url (encode-coding-string url 'us-ascii))
        (url-request-method (or request-method "GET"))
        (url-request-data request-data)
        (url-request-extra-headers
         `(("Authorization" . ,(encode-coding-string
                                (concat "Bearer " token)
                                'us-ascii))
           ("Content-Type" . "application/json"))))
    (or (url-retrieve-synchronously url t)
        (error "GTasks: No response from %s" url))))

(defun org-sync-gtasks--parse-http-response (buffer)
  "Parse BUFFER as an HTTP response.  See RFC 2616.
Return a plist of :status, :reason, :header and :body."
  (with-current-buffer buffer
    (let (status reason header)
      (goto-char (point-min))
      ;; Status line
      (looking-at "^HTTP/[^ ]+ \\([0-9]+\\) ?\\(.*\\)$")
      (setq status (string-to-number (match-string 1))
            reason (match-string 2))
      (forward-line)
      ;; Headers
      (while (not (looking-at "^$"))
        (looking-at "^\\([^:]+\\): \\(.*\\)$")
        (push (cons (match-string 1) (match-string 2)) header)
        (forward-line))
      ;; Skip the empty line before the body
      (forward-line)
      (list :status status :reason reason :header header
            :body (buffer-substring (point) (point-max))))))

(defun org-sync-gtasks--error-message (body)
  "Return the reason of the error in BODY, a response of Google API."
  (or (ignore-errors
        (ht-get (ht-get (json-parse-string body) "error") "message"))
      "no details"))

(defun org-sync-gtasks--api (path method &optional data)
  "Send a request to PATH of the Google Tasks API and return the response.
METHOD is an HTTP method.  DATA is an object that `json-serialize' understands.
Return nil if the response has no content.  Signal `org-sync-gtasks-not-found'
if the status is 404, and `error' if the request failed for other reasons."
  (let* ((url (concat org-sync-gtasks--api-url path))
         (buffer (org-sync-gtasks--url-retrieve
                  (org-sync-gtasks--access-token) url method
                  (when data
                    (encode-coding-string (json-serialize data) 'utf-8))))
         (response (unwind-protect
                       (org-sync-gtasks--parse-http-response buffer)
                     (kill-buffer buffer)))
         (status (plist-get response :status))
         (body (decode-coding-string (plist-get response :body) 'utf-8)))
    (pcase status
      (200 (json-parse-string body))
      (204 nil)
      (404 (signal 'org-sync-gtasks-not-found
                   (list (org-sync-gtasks--error-message body) url)))
      (_ (error "GTasks: HTTP error: %s (%s)\n%s\nurl=%s\nrequest method=%s\nrequest data=%s"
                status (plist-get response :reason)
                (org-sync-gtasks--error-message body) url method data)))))

;;; Task lists
(defun org-sync-gtasks--api-tasklists-list ()
  "Return the task lists of the authenticated user."
  (org-sync-gtasks--api "users/@me/lists" "GET"))

(defun org-sync-gtasks--api-tasklists-insert (tasklist)
  "Create TASKLIST, for example \\='(:title \"My Tasklist\"), and return it."
  (org-sync-gtasks--api "users/@me/lists" "POST" tasklist))

;;; Tasks
(defun org-sync-gtasks--api-tasks-list (tasklist-id)
  "Return all tasks in the task list of TASKLIST-ID."
  (let* ((path (format "lists/%s/tasks?maxResults=100" tasklist-id))
         (result (org-sync-gtasks--api path "GET"))
         (items (ht-get result "items"))
         (page-token (ht-get result "nextPageToken")))
    ;; Collect the items in the rest of the pages.
    (while page-token
      (let ((page (org-sync-gtasks--api
                   (concat path "&pageToken=" (url-hexify-string page-token))
                   "GET")))
        (setq items (vconcat items (ht-get page "items"))
              page-token (ht-get page "nextPageToken"))))
    (ht-set! result "items" items)
    (ht-remove! result "nextPageToken")
    result))

(defun org-sync-gtasks--api-tasks-insert (tasklist-id task)
  "Create TASK in the task list of TASKLIST-ID and return it."
  (org-sync-gtasks--api (format "lists/%s/tasks" tasklist-id) "POST" task))

(defun org-sync-gtasks--api-tasks-get (tasklist-id task-id)
  "Return the task of TASK-ID in the task list of TASKLIST-ID."
  (org-sync-gtasks--api (format "lists/%s/tasks/%s" tasklist-id task-id) "GET"))

(defun org-sync-gtasks--api-tasks-patch (tasklist-id task-id task)
  "Update the task of TASK-ID in the task list of TASKLIST-ID with TASK.
Return the updated task.  Fields which are not in TASK are not changed."
  (org-sync-gtasks--api (format "lists/%s/tasks/%s" tasklist-id task-id)
                        "PATCH" task))

(defun org-sync-gtasks--api-tasks-delete (tasklist-id task-id)
  "Delete the task of TASK-ID from the task list of TASKLIST-ID."
  (org-sync-gtasks--api (format "lists/%s/tasks/%s" tasklist-id task-id)
                        "DELETE"))

(provide 'org-sync-gtasks-api)
;;; org-sync-gtasks-api.el ends here
