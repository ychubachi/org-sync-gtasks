;;; org-sync-gtasks.el --- Synchronize Org TODO lists and Google Tasks -*- lexical-binding: t -*-

;; Author: Yoshihide Chubachi
;; URL: https://github.com/ychubachi/org-sync-gtasks
;; Version: 0.13.0
;; Package-Requires: ((emacs "28.2") (org "9.5.2") (ht "2.4"))

;;; Commentary:
;; Synchronize Org TODO headlines with Google Tasks.  Run
;; `org-sync-gtasks-authorize' first, and then use these commands:
;;
;; - `org-sync-gtasks' (the menu of the commands below)
;; - `org-sync-gtasks-at-point'
;; - `org-sync-gtasks-agenda'
;; - `org-sync-gtasks-unlink-at-point'
;; - `org-sync-gtasks-delete-at-point'
;; - `org-sync-gtasks-switch-account'
;; - `org-sync-gtasks-mode-line-mode'

;;; Code:
(require 'org)
(require 'ht)
(require 'subr-x)
(require 'transient)
(require 'org-sync-gtasks-api)

(defcustom org-sync-gtasks-tasklists nil
  "Task lists from which `org-sync-gtasks-agenda' inserts new tasks.
If nil, use only the default task list.  If t, use all task lists.  Otherwise,
this is a list of the names of task lists.

Headlines which are already synchronized are updated regardless of this."
  :type '(choice (const :tag "Default task list" nil)
                 (const :tag "All task lists" t)
                 (repeat :tag "Names of task lists" string))
  :group 'org-sync-gtasks)

;;; Task lists
(defvar org-sync-gtasks--tasklists nil
  "Alist of account names and their task lists retrieved most recently.
Task lists are an alist of names and IDs.  The first one is the default.")

(defun org-sync-gtasks--fetch-tasklists ()
  "Retrieve the task lists of the current account as an alist of names and IDs."
  (setf (alist-get org-sync-gtasks-account org-sync-gtasks--tasklists
                   nil nil #'equal)
        (mapcar (lambda (x) (cons (ht-get x "title") (ht-get x "id")))
                (ht-get (org-sync-gtasks--api-tasklists-list) "items"))))

(defun org-sync-gtasks--default-tasklist-id ()
  "Return the ID of the default task list."
  (cdar (org-sync-gtasks--fetch-tasklists)))

(defun org-sync-gtasks--tasklist-id-of-name (name)
  "Return the ID of the task list of NAME.  Signal an error if it is not found."
  (or (cdr (assoc name (org-sync-gtasks--fetch-tasklists)))
      (user-error "GTasks: No task list named \"%s\" in the account \"%s\""
                  name org-sync-gtasks-account)))

(defun org-sync-gtasks--get-or-default-tasklist-id ()
  "Return the task list ID of the headline, or that of the default task list.
The GTASKS-TASKLIST property, a name, is used if the headline has no ID."
  (let ((name (org-entry-get nil "GTASKS-TASKLIST")))
    (cond ((org-entry-get nil "GTASKS-TASKLIST-ID"))
          (name (org-sync-gtasks--tasklist-id-of-name name))
          (t (org-sync-gtasks--default-tasklist-id)))))

(defun org-sync-gtasks--put-tasklist-name (tasklist-id)
  "Set the name of the task list of TASKLIST-ID to the headline.
Delete the property if it is the default task list.  Do nothing if the name is
not known, because it is not worth sending a request."
  (let* ((tasklists (cdr (assoc org-sync-gtasks-account
                                org-sync-gtasks--tasklists)))
         (name (car (rassoc tasklist-id tasklists)))
         (old (org-entry-get nil "GTASKS-TASKLIST")))
    (cond ((not name))
          ((equal tasklist-id (cdar tasklists))
           (when old (org-entry-delete nil "GTASKS-TASKLIST")))
          ((not (equal name old))
           (org-entry-put nil "GTASKS-TASKLIST" name)))))

(defun org-sync-gtasks--read-tasklist-id ()
  "Ask for the task list to add the headline at point, and return its ID."
  (unless (derived-mode-p 'org-mode)
    (user-error "Please use this command in org-mode"))
  (when (org-entry-get nil "GTASKS-ID")
    (user-error "This headline is already in a task list of Google Tasks"))
  (let* ((org-sync-gtasks-account (org-sync-gtasks--headline-account))
         (names (mapcar #'car (org-sync-gtasks--fetch-tasklists))))
    (cdr (assoc (completing-read (format "Task list [%s]: " org-sync-gtasks-account)
                                 names nil t nil nil (car names))
                (cdr (assoc org-sync-gtasks-account
                            org-sync-gtasks--tasklists))))))

(defun org-sync-gtasks--agenda-tasklists ()
  "Return a cons cell of the IDs of task lists for `org-sync-gtasks-agenda'.
Its cdr is the names in `org-sync-gtasks-tasklists' which are not found."
  (if (not org-sync-gtasks-tasklists)
      (list (list (org-sync-gtasks--default-tasklist-id)))
    (let ((tasklists (org-sync-gtasks--fetch-tasklists)))
      (if (eq org-sync-gtasks-tasklists t)
          (list (mapcar #'cdr tasklists))
        (cons (mapcar #'cdr
                      (seq-filter (lambda (x)
                                    (member (car x) org-sync-gtasks-tasklists))
                                  tasklists))
              (seq-remove (lambda (name) (assoc name tasklists))
                          org-sync-gtasks-tasklists))))))

;;; Headlines

(defun org-sync-gtasks--headline-account ()
  "Return the name of the Google account of the headline.
It is the current account if the headline is not synchronized yet."
  (or (org-entry-get nil "GTASKS-ACCOUNT")
      (if (org-entry-get nil "GTASKS-ID")
          org-sync-gtasks--default-account
        org-sync-gtasks-account)))

(defun org-sync-gtasks--get-notes ()
  "Return the notes of the headline, or nil if it has no notes."
  (let ((notes (org-entry-get nil "GTASKS-NOTES")))
    (unless (member notes '(nil ""))
      (replace-regexp-in-string "\\\\\\(?:\\\\\\|n\\)"
                                (lambda (x) (if (equal x "\\n") "\n" "\\"))
                                notes t t))))

(defun org-sync-gtasks--put-notes (notes)
  "Set NOTES to the headline.  Delete the property if NOTES is empty.
A property cannot have multiple lines, so newlines are written as \"\\n\"."
  (if (member notes '(nil ""))
      (org-entry-delete nil "GTASKS-NOTES")
    (org-entry-put nil "GTASKS-NOTES"
                   (thread-last notes
                                (string-replace "\r\n" "\n")
                                (string-replace "\\" "\\\\")
                                (string-replace "\n" "\\n")))))

(defun org-sync-gtasks--put-links (gtask)
  "Set links to the emails attached to GTASK to the headline.
Delete the property if there are none.  The links are read-only in the Google
Tasks API, so changes of the property are never sent."
  (let ((value
         (mapconcat
          (lambda (link)
            (org-link-make-string
             (ht-get link "link")
             (string-clean-whitespace (or (ht-get link "description") ""))))
          (seq-filter (lambda (link)
                        (and (equal (ht-get link "type") "email")
                             (ht-get link "link")))
                      (ht-get gtask "links"))
          " ")))
    ;; Do not modify the buffer if there are no changes.
    (unless (equal value (or (org-entry-get nil "GTASKS-LINK") ""))
      (if (equal value "")
          (org-entry-delete nil "GTASKS-LINK")
        (org-entry-put nil "GTASKS-LINK" value)))))

(defun org-sync-gtasks--put-deadline (date)
  "Set the deadline of the headline to DATE, a string like \"2022-04-01\".
The time, the repeater and the warning period of the deadline are kept.
Remove the deadline if DATE is nil."
  (save-excursion
    (org-back-to-heading t)
    (forward-line)
    (cond
     ((not date)
      (when (org-entry-get nil "DEADLINE")
        (org-add-planning-info nil nil 'deadline)))
     ((and (org-at-planning-p)
           (re-search-forward
            "\\<DEADLINE: *<\\([0-9]+-[0-9]+-[0-9]+\\(?: +[^]+0-9>\r\n -]+\\)?\\)"
            (line-end-position) t))
      (let ((new (save-match-data
                   (format-time-string "%Y-%m-%d %a" (org-time-string-to-time date)))))
        (replace-match new t t nil 1)))
     (t (org-entry-put nil "DEADLINE" date)))))

(defun org-sync-gtasks--update-todo-headline (tasklist-id gtask)
  "Update the headline with GTASK in the task list of TASKLIST-ID.
Do nothing if GTASK is nil."
  (when gtask
    (org-edit-headline (ht-get gtask "title"))
    (if (equal org-sync-gtasks-account org-sync-gtasks--default-account)
        (org-entry-delete nil "GTASKS-ACCOUNT")
      (org-entry-put nil "GTASKS-ACCOUNT" org-sync-gtasks-account))
    (org-entry-put nil "GTASKS-TASKLIST-ID" tasklist-id)
    (org-sync-gtasks--put-tasklist-name tasklist-id)
    (org-entry-put nil "GTASKS-ID" (ht-get gtask "id"))
    (org-entry-put nil "GTASKS-ETAG" (ht-get gtask "etag"))
    (when (ht-get gtask "parent")
      (org-entry-put nil "GTASKS-PARENT" (ht-get gtask "parent")))
    (org-sync-gtasks--put-notes (ht-get gtask "notes"))
    (org-sync-gtasks--put-links gtask)
    ;; Set the deadline first because `org-todo' may move it to the next one.
    (org-sync-gtasks--put-deadline
     (alist-get 'due (org-sync-gtasks--gtask-state gtask)))
    (let ((status (ht-get gtask "status")))
      (when status
        (org-entry-put nil "GTASKS-STATUS" status)
        (cond
         ((and (equal status "needsAction") (not (org-entry-is-todo-p)))
          (org-todo (car org-not-done-keywords)))
         ((and (equal status "completed") (not (org-entry-is-done-p)))
          (org-todo (car org-done-keywords))))))
    (if (ht-get gtask "completed")
        (org-entry-put nil "GTASKS-COMPLETED" (ht-get gtask "completed"))
      (org-entry-delete nil "GTASKS-COMPLETED"))
    (when (ht-get gtask "deleted")
      (org-entry-put nil "GTASKS-DELETED" "true"))
    (when (ht-get gtask "hidden")
      (org-entry-put nil "GTASKS-HIDDEN" "true"))
    ;; Remember the contents to detect changes of the headline.
    (org-entry-put nil "GTASKS-SYNCED"
                   (org-sync-gtasks--state-hash
                    (org-sync-gtasks--synced-state gtask)))
    (org-back-to-heading)
    (let ((tags (org-get-tags nil t)))
      (unless (member "GTasks" tags)
        (org-set-tags (append tags '("GTasks")))))))

(defun org-sync-gtasks--remove-properties ()
  "Remove the properties and the tag of Google Tasks from the headline."
  (mapc (lambda (x)
          (if (string-match "^GTASKS-" (car x))
              (org-entry-delete nil (car x))))
        (org-entry-properties nil))
  (org-back-to-heading)
  (org-set-tags (remove "GTasks" (org-get-tags nil t))))

(defun org-sync-gtasks--insert-todo-headline (tasklist-id gtask)
  "Insert a new TODO headline of GTASK in the task list of TASKLIST-ID."
  (org-insert-todo-heading-respect-content)
  (org-edit-headline (ht-get gtask "title"))
  (org-sync-gtasks--update-todo-headline tasklist-id gtask))

(defun org-sync-gtasks--make-tasklist-cache (tasklist-id)
  "Return a hash table of task IDs and tasks in the task list of TASKLIST-ID."
  (let ((table (ht-create)))
    (seq-doseq (task (ht-get (org-sync-gtasks--api-tasks-list tasklist-id) "items"))
      (ht-set! table (ht-get task "id") task))
    table))

(defun org-sync-gtasks--get-gtask-from-cache-or-api (tasklist-id task-id cache)
  "Return the task of TASK-ID in CACHE or the task list of TASKLIST-ID.
A task which is not found is treated as a deleted task."
  (if (and cache (ht-get cache task-id))
      (ht-get cache task-id)
    (condition-case nil
        (org-sync-gtasks--api-tasks-get tasklist-id task-id)
      (org-sync-gtasks-not-found (ht ("deleted" t))))))

(defun org-sync-gtasks--make-task-from-headline ()
  "Return a task, a hash table, made from the headline."
  (let ((task     (ht-create))
        (title    (org-entry-get nil "ITEM"))
        (deadline (org-entry-get nil "DEADLINE"))
        (id       (org-entry-get nil "GTASKS-ID"))
        (etag     (org-entry-get nil "GTASKS-ETAG"))
        (notes    (org-sync-gtasks--get-notes)))
    (ht-set! task "title" title)
    ;; A headline without a TODO keyword is not completed yet.
    (ht-set! task "status" (if (org-entry-is-done-p) "completed" "needsAction"))
    (cond
     (deadline
      (ht-set! task "due" (format-time-string
                           "%Y-%m-%dT%H:%M:00.000Z"
                           (org-time-string-to-time deadline))))
     ;; Null is needed to delete the deadline of the existing task.
     (id (ht-set! task "due" :null)))
    (if id     (ht-set! task "id" id))
    (if etag   (ht-set! task "etag" etag))
    ;; An empty string is needed to delete the notes of the existing task.
    (if (or notes id) (ht-set! task "notes" (or notes "")))
    task))

;;; Detecting changes
(defun org-sync-gtasks--headline-state ()
  "Return the synchronized contents of the headline as an alist."
  (let ((deadline (org-entry-get nil "DEADLINE")))
    `((title . ,(org-entry-get nil "ITEM"))
      (status . ,(if (org-entry-is-done-p) "completed" "needsAction"))
      ;; Google Tasks has only the date of the deadline.
      (due . ,(when deadline
                (format-time-string "%Y-%m-%d" (org-time-string-to-time deadline))))
      (notes . ,(org-sync-gtasks--get-notes)))))

(defun org-sync-gtasks--gtask-state (gtask)
  "Return the synchronized contents of GTASK as an alist."
  (let ((due (ht-get gtask "due"))
        (notes (ht-get gtask "notes")))
    `((title . ,(ht-get gtask "title"))
      (status . ,(ht-get gtask "status"))
      (due . ,(when due (substring due 0 10)))
      (notes . ,(unless (equal notes "") notes)))))

(defun org-sync-gtasks--synced-state (gtask)
  "Return the contents of the headline just after it is updated with GTASK.
When a repeated headline is completed, Org reopens it with the next deadline.
Use the status and the deadline of GTASK so that this is found as a change."
  (let ((state (org-sync-gtasks--headline-state))
        (remote (org-sync-gtasks--gtask-state gtask)))
    (when (alist-get 'status remote)
      (setf (alist-get 'status state) (alist-get 'status remote)))
    (setf (alist-get 'due state) (alist-get 'due remote))
    state))

(defun org-sync-gtasks--state-hash (state)
  "Return the hash of STATE, the synchronized contents."
  (secure-hash 'sha1 (encode-coding-string
                      (json-serialize
                       (vconcat (mapcar (lambda (x) (or (cdr x) :null)) state)))
                      'utf-8)))

(defun org-sync-gtasks--compare (gtask)
  "Decide how to synchronize the headline with GTASK.
Return one of the symbols `keep', `pull', `push', `conflict' and `deleted'.

The GTASKS-ETAG property tells whether the task was changed in Google Tasks, and
the GTASKS-SYNCED property tells whether the headline was changed in Org."
  (let* ((local (org-sync-gtasks--headline-state))
         (remote (org-sync-gtasks--gtask-state gtask))
         (synced (org-entry-get nil "GTASKS-SYNCED"))
         (remote-changed (not (equal (org-entry-get nil "GTASKS-ETAG")
                                     (ht-get gtask "etag"))))
         (local-changed (not (equal synced (org-sync-gtasks--state-hash local)))))
    (cond
     ((eq (ht-get gtask "deleted") t) 'deleted)
     ((equal local remote)
      ;; Only the properties or the TODO keyword may need to be updated.
      (if (or remote-changed local-changed (not (org-get-todo-state)))
          'pull
        'keep))
     ((not local-changed) (if remote-changed 'pull 'keep))
     (remote-changed 'conflict)
     ;; Headlines synchronized by an older version do not have GTASKS-SYNCED, and
     ;; their notes may be broken.  Do not overwrite the notes in Google Tasks.
     ((and (not synced)
           (not (equal (alist-get 'notes local) (alist-get 'notes remote))))
      'conflict)
     (t 'push))))

(defun org-sync-gtasks--ask-conflict (gtask)
  "Ask which of the headline and GTASK should be kept.
Return `push', `pull' or nil."
  (let* ((remote (org-sync-gtasks--gtask-state gtask))
         (differences
          (mapconcat
           (lambda (x)
             (let ((other (alist-get (car x) remote)))
               (if (equal (cdr x) other)
                   ""
                 (format "  %s\n    Org:    %s\n    Google: %s\n"
                         (car x) (or (cdr x) "(none)") (or other "(none)")))))
           (org-sync-gtasks--headline-state) "")))
    (pcase (read-char-choice
            (concat "Org and Google Tasks have different changes:\n"
                    differences
                    "Keep (o)rg, keep (g)oogle, or (q)uit? ")
            '(?o ?g ?q))
      (?o 'push)
      (?g 'pull))))

(defun org-sync-gtasks--ask-deleted ()
  "Ask what to do with the headline whose task was deleted in Google Tasks.
Return `unlink', `insert' or nil."
  (pcase (read-char-choice
          (format "\"%s\" is deleted or not found in Google Tasks.
\(u)nlink the headline, (a)dd it to Google Tasks again, or (q)uit? "
                  (org-entry-get nil "ITEM"))
          '(?u ?a ?q))
    (?u 'unlink)
    (?a 'insert)))

(defun org-sync-gtasks--ask (action gtask)
  "Ask how to resolve ACTION, `conflict' or `deleted', of GTASK."
  (if (eq action 'deleted)
      (org-sync-gtasks--ask-deleted)
    (org-sync-gtasks--ask-conflict gtask)))

(defvar org-sync-gtasks--resolve-function #'org-sync-gtasks--ask
  "Function to decide what to do when it cannot be decided automatically.
It is called with `conflict' or `deleted', and the task.  It returns `push',
`pull', `unlink', `insert', or nil to leave both sides unchanged.")

(defun org-sync-gtasks--in-agenda-file-p ()
  "Return non-nil if the current buffer visits one of the Org agenda files."
  (when-let ((file (buffer-file-name (buffer-base-buffer))))
    (seq-some (lambda (agenda-file) (file-equal-p file agenda-file))
              (org-agenda-files t))))

;;; Entry points
;;;###autoload
(defun org-sync-gtasks-at-point (&optional tasklist-id cache)
  "Synchronize the Org headline at point with Google Tasks.

If the headline is not synchronized yet, add a new task to Google Tasks,
and make the headline a TODO item if it is not.

Otherwise, compare the etags to detect changes in Google Tasks, and compare
the GTASKS-SYNCED property, the hash of the contents at the last
synchronization, to detect changes of the headline.

etags    | headline
----------------------
same     | not changed -> Nothing to do.
same     | changed     -> Patch remote.
not same | not changed -> Get it from remote.
not same | changed     -> Ask which to keep.

If the task was deleted in Google Tasks, ask what to do.

A new task is added to the current account, `org-sync-gtasks-account'.  A
synchronized headline always uses its own account.

A new task is added to the task list of TASKLIST-ID.  Interactively, a prefix
argument means to ask for it.  If it is nil, the GTASKS-TASKLIST property, the
name of a task list, is used.  Otherwise, it is the default task list.  A
synchronized headline always uses its own task list.

CACHE is a hash table of tasks already retrieved.  `org-sync-gtasks-agenda'
uses it."
  (interactive (when current-prefix-arg
                 (list (org-sync-gtasks--read-tasklist-id))))
  ;; Check major-mode
  (if (not (derived-mode-p 'org-mode))
      (user-error "Please use this command in org-mode"))
  ;; Check the headline has ITEM
  (if (not (org-entry-get nil "ITEM"))
      (user-error "Please use this command at a non-empty Org headline"))
  ;; Confirm before adding a new task from a file `org-sync-gtasks-agenda' does
  ;; not search.  There is no such problem if no agenda files are set.
  (if (and (not (org-entry-get nil "GTASKS-ID"))
           (org-agenda-files t)
           (not (org-sync-gtasks--in-agenda-file-p))
           (not (y-or-n-p "This file is not an Org agenda file, so \
org-sync-gtasks-agenda will insert this task again.  Continue? ")))
      (user-error "GTasks: Canceled"))
  ;; Update Org headline if needed.
  (let* ((org-sync-gtasks-account (org-sync-gtasks--headline-account))
         (tasklist-id (or (and (org-entry-get nil "GTASKS-ID")
                               (org-entry-get nil "GTASKS-TASKLIST-ID"))
                          tasklist-id
                          (org-sync-gtasks--get-or-default-tasklist-id)))
         (task (org-sync-gtasks--make-task-from-headline))
         (task-id (ht-get task "id")))
    (org-sync-gtasks--update-todo-headline
     tasklist-id
     (cond
      ;; Do not request every completed task one by one.  Tasks reopened in
      ;; Google Tasks are in the cache.
      ((and cache
            (not (and task-id (ht-get cache task-id)))
            (org-entry-is-done-p)
            (equal (org-entry-get nil "GTASKS-STATUS") "completed"))
       ;; (message "GTasks: Completed %s" (ht-get task "title"))
       nil)
      ;; Add a new task if the headline is not synchronized yet.
      ((not task-id)
       ;; (message "GTasks: Insert %s" (ht-get task "title"))
       (org-sync-gtasks--api-tasks-insert tasklist-id task))
      (t
       ;; If the task has its task-id, update the headline or GTasks if needed.
       (let* ((gtask (org-sync-gtasks--get-gtask-from-cache-or-api
                      tasklist-id task-id cache)))
         ;; Headlines synchronized by an older version do not have the links
         ;; even if nothing is changed.
         (unless (eq (ht-get gtask "deleted") t)
           (org-sync-gtasks--put-links gtask)
           (org-sync-gtasks--put-tasklist-name tasklist-id))
         (pcase (let ((action (org-sync-gtasks--compare gtask)))
                  (if (memq action '(conflict deleted))
                      (funcall org-sync-gtasks--resolve-function action gtask)
                    action))
           ;; Update the headline.
           ('pull
            ;; (message "GTasks: Get %s" (ht-get gtask "title"))
            gtask)
           ;; Patch the task in Google Tasks.
           ('push
            ;; (message "GTasks: Patch %s" (ht-get task "title"))
            (ht-set! task "etag" (ht-get gtask "etag"))
            (org-sync-gtasks--api-tasks-patch tasklist-id task-id task))
           ;; The task was deleted in Google Tasks.
           ('unlink
            ;; (message "GTasks: Unlink %s" (ht-get task "title"))
            (org-sync-gtasks--remove-properties)
            nil)
           ('insert
            ;; (message "GTasks: Insert %s" (ht-get task "title"))
            (let ((new (org-sync-gtasks--make-task-from-headline)))
              (dolist (key '("id" "etag"))
                (ht-remove! new key))
              (when (eq (ht-get new "due") :null)
                (ht-remove! new "due"))
              (setq new (org-sync-gtasks--api-tasks-insert tasklist-id new))
              ;; The task is in the same task list as before.
              (let ((name (org-entry-get nil "GTASKS-TASKLIST")))
                (org-sync-gtasks--remove-properties)
                (when name
                  (org-entry-put nil "GTASKS-TASKLIST" name)))
              new))
           ;; Otherwise, do nothing.
           (_
            ;; (message "GTasks: Keep %s" (ht-get task "title"))
            nil))))))))

;;;###autoload
(defun org-sync-gtasks-agenda ()
  "Synchronize the headlines in the Org agenda files with Google Tasks.

Synchronize every TODO headline of the current account which has the GTASKS-ID
property.  Then insert the other incomplete tasks in the task lists of
`org-sync-gtasks-tasklists' at point as new headlines.  Headlines of the other
accounts are not changed.

Headlines that need your decision and headlines with errors are left unchanged,
and they are shown at the end."
  (interactive)
  ;; Check major-mode
  (if (not (derived-mode-p 'org-mode))
      (user-error "Please use this command in org-mode"))
  ;; Headlines inserted into other files would not be found next time, and they
  ;; would be inserted again and again.
  (if (not (org-sync-gtasks--in-agenda-file-p))
      (user-error "Please use this command in one of your Org agenda files"))
  ;; Make a list of GTASKS-ID by looking up all org TODO headlines in agenda.
  (let* ((tasklists   (org-sync-gtasks--agenda-tasklists))
         (cache       (ht-create)) ; Tasks in all of the task lists.
         (owners      (ht-create)) ; The task list IDs of the tasks.
         (problems    (mapcar (lambda (name)
                                (format "No task list named \"%s\"" name))
                              (cdr tasklists)))
         (report (lambda (text)
                   (push (format "%s (%s): %s"
                                 (org-entry-get nil "ITEM") (buffer-name) text)
                         problems)))
         ;; Do not ask many times.  Leave the headlines and report them.
         (org-sync-gtasks--resolve-function
          (lambda (action _gtask)
            (funcall report (if (eq action 'deleted)
                                "deleted in Google Tasks"
                              "changed on both sides"))
            nil)))
    (dolist (tasklist-id (car tasklists))
      (ht-each (lambda (id task)
                 (ht-set! cache id task)
                 (ht-set! owners id tasklist-id))
               (org-sync-gtasks--make-tasklist-cache tasklist-id)))
    ;; Update todo headlines with valid GTASKS-ID.
    (org-map-entries
     (lambda ()
       (when-let ((gtasks-id (org-entry-get nil "GTASKS-ID")))
         ;; The cache is that of the current account.
         (when (equal (org-sync-gtasks--headline-account)
                      org-sync-gtasks-account)
           ;; An error of a headline does not stop the others.
           (condition-case err
               (let ((owner (ht-get owners gtasks-id)))
                 ;; The task may have been moved to another task list.
                 (unless (member owner
                                 (list nil (org-entry-get nil "GTASKS-TASKLIST-ID")))
                   (org-entry-put nil "GTASKS-TASKLIST-ID" owner))
                 (org-sync-gtasks-at-point owner cache))
             (error (funcall report (error-message-string err)))))
         (ht-remove! cache gtasks-id))) ; Remove this todo.
     "+TODO={.+}"
     'agenda)
    ;; Insert org headlines from rest of the cache.
    (dolist (gtasks-id (ht-keys cache))
      (when (not (equal (ht-get (ht-get cache gtasks-id) "status") "completed"))
        ;; (message "GTasks: New %s" (ht-get (ht-get cache gtasks-id) "title"))
        (org-sync-gtasks--insert-todo-headline
         (ht-get owners gtasks-id)
         (ht-get cache gtasks-id))))
    ;; (message "GTasks: Done")
    (when problems
      (message "GTasks: Done, except for these problems.  \
Use org-sync-gtasks-at-point on the headlines:\n%s"
               (string-join (nreverse problems) "\n")))))

(defun org-sync-gtasks--check-synchronized ()
  "Signal an error if point is not at a headline with a task in Google Tasks."
  (if (not (derived-mode-p 'org-mode))
      (user-error "Please use this command in org-mode"))
  (if (not (and (org-entry-get nil "GTASKS-TASKLIST-ID")
                (org-entry-get nil "GTASKS-ID")))
      (user-error "This headline is not synchronized with Google Tasks")))

;;;###autoload
(defun org-sync-gtasks-delete-at-point ()
  "Delete the task of the headline at point from Google Tasks.
Keep the headline, and remove the properties and the tag of Google Tasks,
including the notes.  Ask for confirmation first.

Use `org-sync-gtasks-unlink-at-point' to keep the task in Google Tasks."
  (interactive)
  (org-sync-gtasks--check-synchronized)
  (let ((org-sync-gtasks-account (org-sync-gtasks--headline-account)))
    (unless (y-or-n-p (format "Delete \"%s\"%s from Google Tasks [%s]? "
                              (org-entry-get nil "ITEM")
                              (if (org-sync-gtasks--get-notes) " and its notes" "")
                              org-sync-gtasks-account))
      (user-error "GTasks: Canceled"))
    (condition-case nil
        (org-sync-gtasks--api-tasks-delete
         (org-entry-get nil "GTASKS-TASKLIST-ID")
         (org-entry-get nil "GTASKS-ID"))
      ;; The task was already deleted.
      (org-sync-gtasks-not-found nil)))
  (org-sync-gtasks--remove-properties))

;;;###autoload
(define-obsolete-function-alias 'org-sync-gtasks-unsync-at-point
  #'org-sync-gtasks-delete-at-point "0.13.0")

;;;###autoload
(defun org-sync-gtasks-unlink-at-point ()
  "Stop synchronizing the headline at point, and keep its task in Google Tasks.
Remove the properties and the tag of Google Tasks from the headline.  Nothing
is sent to Google Tasks.

If the task is not completed, `org-sync-gtasks-agenda' inserts it again as a new
headline.  Use `org-sync-gtasks-delete-at-point' to delete the task."
  (interactive)
  (org-sync-gtasks--check-synchronized)
  (org-sync-gtasks--remove-properties)
  (message "Unlinked.  The task remains in Google Tasks, and \
org-sync-gtasks-agenda inserts it again unless it is completed"))

;;; Mode line
(defcustom org-sync-gtasks-mode-line-show-email nil
  "Non-nil means to show the email address in the mode line.
It is shown after the account name once the credential file is decrypted.
This is used by `org-sync-gtasks-mode-line-mode'."
  :type 'boolean
  :group 'org-sync-gtasks)

(defun org-sync-gtasks--account-label ()
  "Return the name of the current account, and its email address if it is known."
  (let ((email (org-sync-gtasks--account-email org-sync-gtasks-account)))
    (concat org-sync-gtasks-account (when email (concat ": " email)))))

(defun org-sync-gtasks--mode-line ()
  "Return the current account for the mode line, or nil if not in `org-mode'."
  (when (derived-mode-p 'org-mode)
    ;; "%" is special in the mode line.
    (propertize (format " GTasks[%s] "
                        (string-replace
                         "%" "%%"
                         (if org-sync-gtasks-mode-line-show-email
                             (org-sync-gtasks--account-label)
                           org-sync-gtasks-account)))
                'help-echo
                (lambda (&rest _)
                  (format "Google account: %s"
                          (org-sync-gtasks--describe-account
                           org-sync-gtasks-account))))))

;;;###autoload
(define-minor-mode org-sync-gtasks-mode-line-mode
  "Show the current Google account in the mode line of Org buffers."
  :global t
  :group 'org-sync-gtasks
  (let ((item '(:eval (org-sync-gtasks--mode-line))))
    (setq-default mode-line-misc-info
                  (remove item (default-value 'mode-line-misc-info)))
    (when org-sync-gtasks-mode-line-mode
      (setq-default mode-line-misc-info
                    (append (default-value 'mode-line-misc-info) (list item)))))
  (force-mode-line-update t))

;;; Menu
(defun org-sync-gtasks--menu-title ()
  "Return the title of the menu."
  (format "Google Tasks [%s]" (org-sync-gtasks--account-label)))

(defun org-sync-gtasks--at-point-in-tasklist ()
  "Ask for a task list, and add the headline at point to it."
  (interactive)
  (let ((current-prefix-arg '(4)))
    (call-interactively #'org-sync-gtasks-at-point)))

;;;###autoload (autoload 'org-sync-gtasks "org-sync-gtasks" nil t)
(transient-define-prefix org-sync-gtasks ()
  "Show the menu of the commands for Google Tasks."
  [:description org-sync-gtasks--menu-title
   ["Synchronize"
    ("s" "Headline at point" org-sync-gtasks-at-point)
    ("l" "Add to a task list..." org-sync-gtasks--at-point-in-tasklist)
    ("a" "Agenda files" org-sync-gtasks-agenda)]
   ["Stop synchronizing"
    ("u" "Unlink (keep the task)" org-sync-gtasks-unlink-at-point)
    ("d" "Delete the task" org-sync-gtasks-delete-at-point)]
   ["Account"
    ("w" "Switch account" org-sync-gtasks-switch-account)
    ("A" "Authorize again" org-sync-gtasks-authorize)]])

(provide 'org-sync-gtasks)
;;; org-sync-gtasks.el ends here
