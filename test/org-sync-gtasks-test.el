;;; org-sync-gtasks-test.el --- Tests for org-sync-gtasks

(require 'org-sync-gtasks)
;;; For tests.
(require 'el-mock)
(require 'cl-lib)

;; TODO: --test -> -test--
(defmacro org-sync-gtasks--test-with-org-buffer (&rest rest)
  "A macro to write test functions which changes org texts.

REST is a plist.
:input input org text
:output output org text
 :target target body to test.

Ref: https://github.com/bzg/org-mode/blob/6d73cd34a07796c33f9435bfc8c9a19e67656c7a/testing/org-test.el#L206"
  (let ((target (plist-get rest :target))
        (list   (plist-get rest :list)))
    ;; If we have only one example pair, make them to list.
    (if (eq list nil)
        (let ((input  (plist-get rest :input))
              (output (plist-get rest :output)))
          (setq list (list (list :input input :output output)))))
    ;; Iterate each example pair list.
    (let ((r (mapcar (lambda (x)
                       (let ((input  (plist-get x :input))
                             (output (plist-get x :output)))
                         `(let* ((org ,input)
	                         (result))
                            (with-current-buffer
                                (find-file-noselect (make-temp-file "org-"))
	                      (org-mode)
	                      (insert org)
	                      ;; target
                              (unwind-protect
                                  ,target
	                        ;; test
	                        (setq result-string
                                      (substring-no-properties (buffer-string)))
	                        (set-buffer-modified-p nil)
	                        (kill-buffer (current-buffer))))
                            (should (string-match ,output result-string)))))
                     list)))
      (push 'progn r))))

(ert-deftest org-sync-gtasks--test-with-org-buffer-test/org-mode ()
  "Test org-sync-gtasks--test-with-org-buffer macro for development purpose."
  (with-mock
    (stub org-id-new => "xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx")
    (org-sync-gtasks--test-with-org-buffer
     :input
     "* headline
"
     :output
     "\\* headline
:PROPERTIES:
:ID:       .*
:END:
"
     :target
     (org-id-get-create) ;; this needs file related buffers.
     )))

(ert-deftest org-sync-gtasks--test-with-org-buffer-test/error ()
  "Test on error."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* headline
"
   :target
   (should-error (error "test"))
   :output
   "\\* headline
"))

;; Tests
(ert-deftest org-sync-gtasks--default-tasklist-id-test ()
  (with-mock
    (stub org-sync-gtasks--api-tasklists-list =>
          (ht ("items" `[,(ht ("id" "SOME-GTASKLIST-ID"))])))
    (let ((result (org-sync-gtasks--default-tasklist-id)))
      (should (equal result "SOME-GTASKLIST-ID")))))

(ert-deftest org-sync-gtasks--make-tasklist-cache-test ()
  (with-mock
    (stub org-sync-gtasks--api-tasks-list =>
	  #s(hash-table test equal data
			("kind" "tasks#tasks" "etag" "\"LTE1Nzc5OTMyNDA\"" "items" [#s(hash-table size 9 test equal rehash-size 1.5 rehash-threshold 0.8125 data ("kind" "tasks#task" "id" "YWlqV0hsRV9lYVlQdkx5MQ" "etag" "\"LTIxMDQ5NTgyODI\"" "title" "Task2 with note" "updated" "2022-03-13T09:08:03.000Z" "selfLink" "https://www.googleapis.com/tasks/v1/lists/MDc1MzA1NTQ1OTYxODU5MTEwMTg6MDow/tasks/YWlqV0hsRV9lYVlQdkx5MQ" "position" "00000000000000000001" "notes" "This is note string.
Hello World!" "status" "needsAction")) #s(hash-table test equal data ("kind" "tasks#task" "id" "dlAzdXRlWDh2Z0dsck4xcQ" "etag" "\"MjA3MjIxMDY4Nw\"" "title" "Task 7 as sub-task" "updated" "2022-03-12T00:24:45.000Z" "selfLink" "https://www.googleapis.com/tasks/v1/lists/MDc1MzA1NTQ1OTYxODU5MTEwMTg6MDow/tasks/dlAzdXRlWDh2Z0dsck4xcQ" "parent" "aEQ1TjhNOGRiS3p6VmR4dw" "position" "00000000000000000000" "status" "needsAction")) #s(hash-table test equal data ("kind" "tasks#task" "id" "aEQ1TjhNOGRiS3p6VmR4dw" "etag" "\"MjA3MjE3NDc0OA\"" "title" "Task6 as parent" "updated" "2022-03-12T00:24:09.000Z" "selfLink" "https://www.googleapis.com/tasks/v1/lists/MDc1MzA1NTQ1OTYxODU5MTEwMTg6MDow/tasks/aEQ1TjhNOGRiS3p6VmR4dw" "position" "00000000000000000005" "status" "needsAction")) #s(hash-table test equal data ("kind" "tasks#task" "id" "Y1hxLXB0ZHJZb0x0Z3I0Mw" "etag" "\"MjA3MjE1ODc0MQ\"" "title" "Task5 with date time" "updated" "2022-03-12T00:23:53.000Z" "selfLink" "https://www.googleapis.com/tasks/v1/lists/MDc1MzA1NTQ1OTYxODU5MTEwMTg6MDow/tasks/Y1hxLXB0ZHJZb0x0Z3I0Mw" "position" "00000000000000000004" "status" "needsAction" "due" "2022-03-15T00:00:00.000Z")) #s(hash-table test equal data ("kind" "tasks#task" "id" "aUhGRlpRMXhqbmZrN1JsQQ" "etag" "\"MjA3MjE0NDc4NQ\"" "title" "Task4 with date (repeat)" "updated" "2022-03-12T00:23:38.000Z" "selfLink" "https://www.googleapis.com/tasks/v1/lists/MDc1MzA1NTQ1OTYxODU5MTEwMTg6MDow/tasks/aUhGRlpRMXhqbmZrN1JsQQ" "position" "00000000000000000003" "status" "needsAction" "due" "2022-03-15T00:00:00.000Z"))])))
    (let* ((table (org-sync-gtasks--make-tasklist-cache "TASKLIST-ID"))
           (result (ht-keys table)))
      (should (equal
	       (format "%s" result)
               "(aUhGRlpRMXhqbmZrN1JsQQ Y1hxLXB0ZHJZb0x0Z3I0Mw aEQ1TjhNOGRiS3p6VmR4dw dlAzdXRlWDh2Z0dsck4xcQ YWlqV0hsRV9lYVlQdkx5MQ)"
               )))))

;; (ert-deftest org-sync-gtasks-at-point-test ()
;;   (org-sync-gtasks--test-with-org-buffer
;;      :target
;;      (org-sync-gtasks-at-point)
;;      :list
;;      (
;; ;;       (:input
;; ;;        "* My New Task
;; ;; "
;; ;;        :output
;; ;;        "\\* My New Task
;; ;; :PROPERTIES:
;; ;; :GTASKS-TASKLIST-ID: .*
;; ;; :GTASKS-ID: .*
;; ;; :GTASKS-ETAG: .*
;; ;; :END:
;; ;; ")
;;       (:input
;;        "* Important Task
;; SCHEDULED: <2022-03-23 Wed> DEADLINE: <2022-03-30 Tue>
;; :PROPERTIES:
;; :GTASKS-TASKLIST-ID: MDc1MzA1NTQ1OTYxODU5MTEwMTg6MDow
;; :GTASKS-ID: bmFJZ2pFbGhQUXU0OU1xYQ
;; :GTASKS-ETAG: \"FORCEUPDATE\"
;; :GTASKS-NOTES: This new notes text.
;; :END:
;; "
;;        :output
;;        "\\* Important Task
;; SCHEDULED: <2022-03-23 Wed> DEADLINE: <2022-03-30 Tue>
;; :PROPERTIES:
;; :GTASKS-TASKLIST-ID: MDc1MzA1NTQ1OTYxODU5MTEwMTg6MDow
;; :GTASKS-ID: bmFJZ2pFbGhQUXU0OU1xYQ
;; :GTASKS-ETAG: .*
;; :GTASKS-NOTES: This new notes text.
;; :END:
;; "))))

(ert-deftest org-sync-gtasks--get-or-default-id-test ()
  (with-mock
    (stub org-sync-gtasks--default-tasklist-id => "NEW-GTASKS-TASKLIST-ID")
    (org-sync-gtasks--test-with-org-buffer
     :target
     (org-sync-gtasks--get-or-default-tasklist-id)
     :list
     ((:input
       "* headline
"
       :output
       "* headline
")
      (:input
       "* headline
:PROPERTIES:
:GTASKS-TASKLIST-ID: SOME-GTASKS-TASKLIST-ID
:END:
"
       :output
       "* headline
:PROPERTIES:
:GTASKS-TASKLIST-ID: SOME-GTASKS-TASKLIST-ID
:END:
")))))

(ert-deftest org-sync-gtasks--update-todo-headline-test ()
  (with-mock
    (org-sync-gtasks--test-with-org-buffer
     :target
     (let ((gtask (ht ("title" "TITLE")
                      ("id" "TEST-TASK-ID")
                      ("etag" "TEST-ETAG")
                      ("parent" "TEST-PARENT")
                      ("notes" "TEST-NOTES")
                      ("status" "needsAction")
                      ("due" "2022-04-01T13:24:25.000Z")
                      ("completed" "TEST-COMPLETED")
                      ("deleted" "false")
                      ("hidden" "false"))))
       (org-sync-gtasks--update-todo-headline "TEST-TASKLIST-ID" gtask))
     ;; TODO: Test status equals completed case
     :list
     ((:input
       "* dummy
"
       :output
       "\\* TODO TITLE\\ +?:GTasks:
DEADLINE: .*
:PROPERTIES:
:GTASKS-TASKLIST-ID: .*
:GTASKS-ID: .*
:GTASKS-ETAG: .*
:GTASKS-PARENT: .*
:GTASKS-NOTES: .*
:GTASKS-STATUS: .*
:GTASKS-COMPLETED: .*
:GTASKS-DELETED: .*
:GTASKS-HIDDEN: .*
:GTASKS-SYNCED: .*
:END:
")))))

(ert-deftest org-sync-gtasks--insert-todo-headline-test ()
  (org-sync-gtasks--test-with-org-buffer
   :target
   (let ((gtask (ht ("title" "TITLE")
                    ("id"    "TEST-TASK-ID")
                    ("etag"  "TEST-ETAG"))))
     (org-sync-gtasks--insert-todo-headline "TEST-TASKLIST-ID" gtask))
   :list
   ((:input
     ""
     :output
     "\\* TODO TITLE\\ +?:GTasks:
:PROPERTIES:
:GTASKS-TASKLIST-ID: TEST-TASKLIST-ID
:GTASKS-ID: TEST-TASK-ID
:GTASKS-ETAG: TEST-ETAG
:GTASKS-SYNCED: .*
:END:
")
    (:input
     "* dummy
"
     :output
     "\\* dummy
\\* TODO TITLE\\ +?:GTasks:
:PROPERTIES:
:GTASKS-TASKLIST-ID: TEST-TASKLIST-ID
:GTASKS-ID: TEST-TASK-ID
:GTASKS-ETAG: TEST-ETAG
:GTASKS-SYNCED: .*
:END:
"))))

;; TODO: We need another framework...
(ert-deftest org-sync-gtasks--make-task-from-headline-test ()
  (with-mock
    (org-sync-gtasks--test-with-org-buffer
     :target
     (org-sync-gtasks--make-task-from-headline) ;; TODO: Need to check its return value.
     :list
     ((:input
       "* TODO TITLE
DEADLINE: <2022-04-01 Fri>
:PROPERTIES:
:GTASKS-TASKLIST-ID: TEST-TASKLIST-ID
:GTASKS-ID: TEST-TASK-ID
:GTASKS-ETAG: TEST-ETAG
:GTASKS-STATUS: TEST-STATUS
:GTASKS-NOTES: TEST-NOTES
:END:
"
       :output
       "\\* TODO TITLE
DEADLINE: <2022-04-01 Fri>
:PROPERTIES:
:GTASKS-TASKLIST-ID: TEST-TASKLIST-ID
:GTASKS-ID: TEST-TASK-ID
:GTASKS-ETAG: TEST-ETAG
:GTASKS-STATUS: TEST-STATUS
:GTASKS-NOTES: TEST-NOTES
:END:
")))))

(ert-deftest org-sync-gtasks--get-gtask-from-cache-or-api ()
  ;; Case 1
  (with-mock
    (stub org-sync-gtasks--api-tasks-get =>
          (ht ("title" "title of task")))
    (should (equal
             (ht-get
              (org-sync-gtasks--get-gtask-from-cache-or-api
               "tasklist-id" "task-id" nil)
              "title" )
             "title of task")))
  ;; Case 2
  (let ((cache (ht ("task-id"
                    (ht ("title" "title of task"))))))
    (should (equal
             (ht-get
              (org-sync-gtasks--get-gtask-from-cache-or-api
               "tasklist-id" "task-id" cache)
              "title" )
             "title of task"))))


(ert-deftest org-sync-gtasks-at-point-test/check-org-mode ()
  "Not in org-mode"
  (should-error (org-sync-gtasks-at-point)))

(ert-deftest org-sync-gtasks-at-point-test/no-title ()
  "No title"
  (org-sync-gtasks--test-with-org-buffer
   :target
   (should-error (org-sync-gtasks-at-point))
   :list
   ((:input
     ""
     :output
     ""))))


(ert-deftest org-sync-gtasks-at-point-test/insert ()
  "Insert a new task to Google Tasks."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* Title
"
   :target
   (with-mock
     (stub org-sync-gtasks--get-or-default-tasklist-id =>
           "TASKLIST-ID")
     (stub org-sync-gtasks--api-tasks-insert =>
           (ht ("title" "Title")
               ("id" "TASK-ID")
               ("etag" "ETAG")
               ("status" "needsAction")))
     (org-sync-gtasks-at-point))
   :output
   "\\* TODO Title\\ +?:GTasks:
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:GTASKS-SYNCED: .*
:END:
"))

(ert-deftest org-sync-gtasks-at-point-test/keep ()
  "Only add the hash of the contents."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO Title
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (with-mock
     (stub org-sync-gtasks--get-or-default-tasklist-id =>
           "TASKLIST-ID")
     ;; (stub org-sync-gtasks--default-tasklist-id => "HOGEE")
     (stub org-sync-gtasks--get-gtask-from-cache-or-api =>
           (ht ("title"  "Title")
               ("id"     "TASK-ID")
               ("etag"   "ETAG")
               ("status" "needsAction")))
     (org-sync-gtasks-at-point))
   :output
   "\\* TODO Title\\ +?:GTasks:
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: .*
:GTASKS-ETAG: .*
:GTASKS-STATUS: needsAction
:GTASKS-SYNCED: .*
:END:
"))

(ert-deftest org-sync-gtasks-at-point-test/patch ()
  "Patch"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO New Title
DEADLINE: <2022-04-01>
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (with-mock
     (stub org-sync-gtasks--get-or-default-tasklist-id =>
           "TASKLIST-ID")
     ;; (stub org-sync-gtasks--default-tasklist-id => "HOGEE")
     (stub org-sync-gtasks--get-gtask-from-cache-or-api =>
           (ht ("title"  "Title")
               ("id"     "TASK-ID")
               ("etag"   "ETAG")
               ("status" "needsAction")))
     (stub org-sync-gtasks--api-tasks-patch =>
           (ht ("title"  "Title")
               ("id"     "TASK-ID")
               ("etag"   "ETAG")
               ("status" "needsAction")
               ("due"    "2022-04-01")))
     (org-sync-gtasks-at-point))
   :output
   "\\* TODO Title\\ +?:GTasks:
DEADLINE: <2022-04-01 Fri>
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: .*
:GTASKS-ETAG: .*
:GTASKS-STATUS: needsAction
:GTASKS-SYNCED: .*
:END:
"))

(ert-deftest org-sync-gtasks-at-point-test/get ()
  "Update"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO Title
DEADLINE: <2022-04-01>
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: NEW-ETAG
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (with-mock
     (stub org-sync-gtasks--get-or-default-tasklist-id =>
           "TASKLIST-ID")
     ;; (stub org-sync-gtasks--default-tasklist-id => "HOGEE")
     (stub org-sync-gtasks--get-gtask-from-cache-or-api =>
           (ht ("title"  "Title")
               ("id"     "TASK-ID")
               ("etag"   "ETAG")
               ("status" "needsAction")
               ("due"    "2022-04-16T00:00:00.000Z")))
     (let ((org-sync-gtasks--resolve-function (lambda (&rest _) 'pull)))
       (org-sync-gtasks-at-point)))
   :output
   "\\* TODO Title\\ +?:GTasks:
DEADLINE: <2022-04-16 Sat>
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: .*
:GTASKS-ETAG: .*
:GTASKS-STATUS: needsAction
:GTASKS-SYNCED: .*
:END:
"))

(ert-deftest org-sync-gtasks-at-point-test/done-and-completed ()
  "Do not request a completed task which is not in the cache."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* DONE Title
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: completed
:END:
"
   :target
   (with-mock
     (stub org-sync-gtasks--get-or-default-tasklist-id =>
           "TASKLIST-ID")
     (stub org-map-entries =>
           (message "This is a sutub"))
     (org-sync-gtasks-at-point "TASKLIST-ID" (ht)))
   :output
   "\\* DONE Title
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: completed
:END:
"))

(ert-deftest org-sync-gtasks-at-point-test/done-and-needsAction ()
  "If the headline is DONE but its status is needsAction, need to patch."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* DONE Title
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (with-mock
     (stub org-sync-gtasks--get-or-default-tasklist-id =>
           "TASKLIST-ID")
     (stub org-sync-gtasks--get-gtask-from-cache-or-api =>
           (ht ("title"  "Title")
               ("id"     "TASK-ID")
               ("etag"   "ETAG")
               ("status" "needsAction")))
     (stub org-sync-gtasks--api-tasks-patch =>
           (ht ("title" "Title")
               ("id" "TASK-ID")
               ("etag" "ETAG")
               ("status" "completed")))
     (org-sync-gtasks-at-point))
   :output
   "\\* DONE Title\\ +?:GTasks:
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: completed
:GTASKS-SYNCED: .*
:END:
"))

(ert-deftest org-sync-gtasks-agenda-test/stub-org-agenda-files ()
  "Test with making org-agenda-files stub.

Ref: https://github.com/bzg/org-mode/blob/6d73cd34a07796c33f9435bfc8c9a19e67656c7a/lisp/org.el#L12809"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO 1
* 2
** TODO 3
"
   :target
   (with-mock
     (stub org-agenda-files => (list (buffer-file-name)))
     (org-map-entries
      (lambda () (org-todo "DONE"))
      "+TODO={.+}"
      'agenda))
   :output
   "\\* DONE 1
\\* 2
\\*\\* DONE 3
"))

(ert-deftest org-sync-gtasks-agenda-test/check-org-mode ()
  "Not in org-mode"
  (should-error (org-sync-gtasks-agenda)))

(ert-deftest org-sync-gtasks-agenda-test/call-sync-at-point ()
  "No new tasks in Google Tasks"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO TASK
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (with-mock
     (stub org-agenda-files => (list (buffer-file-name)))
     (stub org-sync-gtasks--default-tasklist-id =>
           "TASKLIST-ID")
     (stub org-sync-gtasks--make-tasklist-cache =>
           (ht))
     (stub org-sync-gtasks-at-point => nil)
     (org-sync-gtasks-agenda))
   :output
   "\\* TODO TASK
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:END:
"))

(ert-deftest org-sync-gtasks-agenda-test/new-tasks ()
  "No new tasks in Google Tasks"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TASK
"
   :target
   (with-mock
     (stub org-agenda-files => (list (buffer-file-name)))
     (stub org-sync-gtasks--default-tasklist-id =>
           "TASKLIST-ID")
     (stub org-sync-gtasks--make-tasklist-cache =>
           (ht ("TASK-ID"
                (ht ("title"  "TITLE")
                    ("id"     "TASK-ID")
                    ("etag"   "ETAG")
                    ("status" "needsAction")))))
     (org-sync-gtasks-agenda))
   :output
   "\\ TASK
\\* TODO TITLE\\ +?:GTasks:
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:GTASKS-SYNCED: .*
:END:
"))

(ert-deftest org-sync-gtasks-delete-at-point/check-org-mode ()
  "Error if not in org-mode"
  (should-error (org-sync-gtasks-delete-at-point)))

(ert-deftest org-sync-gtasks-delete-at-point/not-at-gtasks-task ()
  "Test deletion."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO headline
"
   :target
   (should-error (org-sync-gtasks-delete-at-point))
   :output
   "\\* TODO headline
"))

(ert-deftest org-sync-gtasks-delete-at-point/delete ()
  "Test deletion."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO headline :GTasks:
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: TASK-ID
:GTASKS-ETAG: ETAG
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (with-mock
     (stub y-or-n-p => t)
     (stub org-sync-gtasks--api-tasks-delete => nil)
     (org-sync-gtasks-delete-at-point))
   :output
   "\\* TODO headline
"))

;; API tests.  Only the network and the authorization are replaced.
(defun org-sync-gtasks--test-api-call (response function)
  "Call FUNCTION with a fake HTTP RESPONSE.
Return a list of its result, request method, headers and data."
  (let (method headers data)
    (cl-letf (((symbol-function 'org-sync-gtasks--access-token)
               (lambda () "ACCESS"))
              ((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _)
                 (setq method url-request-method
                       headers url-request-extra-headers
                       data url-request-data)
                 (with-current-buffer (generate-new-buffer " *gtasks-test*")
                   (set-buffer-multibyte nil)
                   (insert (encode-coding-string response 'utf-8))
                   (current-buffer)))))
      (let ((result (funcall function)))
        (list result method headers data)))))

(ert-deftest org-sync-gtasks--api-test/insert ()
  "The request is authorized, and non-ASCII text is kept."
  (pcase-let ((`(,result ,method ,headers ,data)
               (org-sync-gtasks--test-api-call
                "HTTP/1.1 200 OK\nContent-Type: application/json\n\n{\"title\": \"仕事\"}"
                (lambda ()
                  (org-sync-gtasks--api-tasks-insert "LIST" (ht ("title" "仕事")))))))
    (should (equal (ht-get result "title") "仕事"))
    (should (equal method "POST"))
    (should (equal (cdr (assoc "Authorization" headers)) "Bearer ACCESS"))
    (should (equal (decode-coding-string data 'utf-8) "{\"title\":\"仕事\"}"))))

(ert-deftest org-sync-gtasks--api-test/delete ()
  "No content."
  (pcase-let ((`(,result ,method)
               (org-sync-gtasks--test-api-call
                "HTTP/1.1 204 No Content\nServer: test\n\n"
                (lambda () (org-sync-gtasks--api-tasks-delete "LIST" "TASK")))))
    (should (eq result nil))
    (should (equal method "DELETE"))))

(ert-deftest org-sync-gtasks--api-test/http-error ()
  "HTTP errors are signaled."
  (should-error
   (org-sync-gtasks--test-api-call
    "HTTP/1.1 404 Not Found\nServer: test\n\n{}"
    (lambda () (org-sync-gtasks--api-tasks-get "LIST" "TASK")))))

(ert-deftest org-sync-gtasks--api-test/http-error-message ()
  "The reason of the error is shown."
  (should (string-match-p
           "403 (Forbidden)\nAPI is disabled"
           (cadr (should-error
                  (org-sync-gtasks--test-api-call
                   "HTTP/1.1 403 Forbidden\nServer: test\n\n{\"error\": {\"message\": \"API is disabled\"}}"
                   (lambda () (org-sync-gtasks--api-tasklists-list))))))))

(ert-deftest org-sync-gtasks--make-task-from-headline-test/status ()
  "Only DONE headlines are completed."
  (dolist (pair '(("* TITLE\n" . "needsAction")
                  ("* TODO TITLE\n" . "needsAction")
                  ("* DONE TITLE\n" . "completed")))
    (with-temp-buffer
      (org-mode)
      (insert (car pair))
      (goto-char (point-min))
      (should (equal (ht-get (org-sync-gtasks--make-task-from-headline) "status")
                     (cdr pair))))))

(ert-deftest org-sync-gtasks-test/keep-tags ()
  "Other tags are kept, and inherited tags are not copied."
  (with-temp-buffer
    (org-mode)
    (insert "* Parent :inherited:\n** TODO Title :work:urgent:\n")
    (goto-char (point-min))
    (org-next-visible-heading 1)
    (let ((gtask (ht ("title" "Title") ("id" "TASK-ID") ("etag" "ETAG")
                     ("status" "needsAction"))))
      ;; The tag is not duplicated by the second update.
      (dotimes (_ 2)
        (org-sync-gtasks--update-todo-headline "TASKLIST-ID" gtask)
        (should (equal (org-get-tags nil t) '("work" "urgent" "GTasks")))))
    (with-mock
      (stub y-or-n-p => t)
     (stub org-sync-gtasks--api-tasks-delete => nil)
      (org-sync-gtasks-delete-at-point))
    (should (equal (org-get-tags nil t) '("work" "urgent")))
    (should-not (org-entry-get nil "GTASKS-ID"))))

(ert-deftest org-sync-gtasks--api-tasks-list-test/pages ()
  "All pages are retrieved."
  (let (urls)
    (cl-letf (((symbol-function 'org-sync-gtasks--access-token)
               (lambda () "ACCESS"))
              ((symbol-function 'org-sync-gtasks--url-retrieve)
               (lambda (_token url &rest _)
                 (push url urls)
                 (with-current-buffer (generate-new-buffer " *gtasks-test*")
                   (insert "HTTP/1.1 200 OK\nServer: test\n\n"
                           (pcase (length urls)
                             (1 "{\"items\": [{\"id\": \"A\"}], \"nextPageToken\": \"P/2\"}")
                             (2 "{\"nextPageToken\": \"P3\"}")
                             (_ "{\"items\": [{\"id\": \"B\"}]}")))
                   (current-buffer)))))
      (should (equal (sort (ht-keys (org-sync-gtasks--make-tasklist-cache "LIST"))
                           #'string<)
                     '("A" "B")))
      (should (equal (length urls) 3))
      (should (string-suffix-p "&pageToken=P%2F2" (nth 1 urls))))))

(ert-deftest org-sync-gtasks-agenda-test/not-agenda-file ()
  "Signal an error before accessing Google Tasks."
  (let (accessed)
    (cl-letf (((symbol-function 'org-sync-gtasks--default-tasklist-id)
               (lambda () (setq accessed t) (error "Accessed"))))
      (org-sync-gtasks--test-with-org-buffer
       :input
       "* TASK
"
       :target
       (with-mock
         (stub org-agenda-files => (list "/another/agenda.org"))
         (should-error (org-sync-gtasks-agenda) :type 'user-error))
       :output
       "\\`\\* TASK
\\'"))
    (should-not accessed)))

(ert-deftest org-sync-gtasks-at-point-test/confirm ()
  "Ask only when a new task is added from a file other than agenda files."
  (dolist (case '(;; (AGENDA-FILES GTASKS-ID ANSWER ASKED SYNCED)
                  (other nil nil t   nil)
                  (other nil t   t   t)
                  (other "ID" nil nil t)
                  (this  nil nil nil t)
                  (none  nil nil nil t)))
    (pcase-let ((`(,files ,id ,answer ,asked ,synced) case)
                (file (make-temp-file "org-"))
                (was-asked nil)
                (was-synced nil))
      (unwind-protect
          (with-current-buffer (find-file-noselect file)
            (org-mode)
            (insert "* TODO Title\n")
            (goto-char (point-min))
            (when id (org-entry-put nil "GTASKS-ID" id))
            (cl-letf* ((gtask (ht ("title" "Title") ("id" "ID") ("etag" "ETAG")
                                  ("status" "needsAction")))
                       ((symbol-function 'org-agenda-files)
                        (lambda (&rest _)
                          (pcase files
                            ('other '("/another/agenda.org"))
                            ('this (list file)))))
                       ((symbol-function 'y-or-n-p)
                        (lambda (_) (setq was-asked t) answer))
                       ((symbol-function 'org-sync-gtasks--default-tasklist-id)
                        (lambda () (setq was-synced t) "LIST"))
                       ((symbol-function 'org-sync-gtasks--api-tasks-insert)
                        (lambda (&rest _) gtask))
                       ((symbol-function 'org-sync-gtasks--api-tasks-get)
                        (lambda (&rest _) gtask)))
              (if synced
                  (org-sync-gtasks-at-point)
                (should-error (org-sync-gtasks-at-point) :type 'user-error)))
            (should (equal (list case was-asked was-synced)
                           (list case asked synced)))
            (should (equal (org-entry-get nil "GTASKS-ID") (and synced "ID")))
            (set-buffer-modified-p nil)
            (kill-buffer))
        (delete-file file)))))

;; Tests of changes on both sides
(defun org-sync-gtasks--test-gtask (&rest plist)
  "Return a task whose values are overridden by PLIST."
  (let ((gtask (ht ("title" "Title") ("id" "ID") ("etag" "ETAG")
                   ("status" "needsAction"))))
    (while plist
      (ht-set! gtask (pop plist) (pop plist)))
    gtask))

(defmacro org-sync-gtasks--test-synced (gtask &rest body)
  "Run BODY at a headline which has been synchronized with GTASK."
  (declare (indent 1))
  `(with-temp-buffer
     (let ((org-agenda-files nil))
       (org-mode)
       (insert "* TODO Title\n")
       (goto-char (point-min))
       (org-sync-gtasks--update-todo-headline "LIST" ,gtask)
       ,@body)))

(defun org-sync-gtasks--test-sync (gtask &optional answer)
  "Synchronize the headline with GTASK, and answer ANSWER to a conflict.
Return a list of whether it was a conflict and the task sent to Google Tasks."
  (let* (asked sent
         (org-sync-gtasks--resolve-function
          (lambda (&rest _) (setq asked t) answer)))
    (cl-letf (((symbol-function 'org-sync-gtasks--api-tasks-get)
               (lambda (&rest _) gtask))
              ((symbol-function 'org-sync-gtasks--api-tasks-patch)
               (lambda (_list _id task)
                 (setq sent (json-parse-string (json-serialize task)))
                 ;; Google Tasks returns the updated task.
                 (let ((new (ht-copy sent)))
                   (dolist (key '("due" "notes"))
                     (when (member (ht-get new key) '(:null ""))
                       (ht-remove! new key)))
                   (ht-set! new "etag" "PATCHED")
                   new))))
      (org-sync-gtasks-at-point)
      (list asked sent))))

(ert-deftest org-sync-gtasks-sync-test/keep ()
  "Nothing is changed."
  (let ((gtask (org-sync-gtasks--test-gtask
                "notes" "a\nb" "due" "2022-04-01T00:00:00.000Z")))
    (org-sync-gtasks--test-synced gtask
      (let ((before (buffer-string)))
        (should (equal (org-sync-gtasks--test-sync gtask) '(nil nil)))
        (should (equal (buffer-string) before))))))

(ert-deftest org-sync-gtasks-sync-test/one-side ()
  "Changes on one side are sent to the other side without asking."
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
    ;; Google Tasks
    (let ((gtask (org-sync-gtasks--test-gtask "etag" "E2" "title" "Remote")))
      (should (equal (org-sync-gtasks--test-sync gtask) '(nil nil)))
      (should (equal (org-entry-get nil "ITEM") "Remote"))
      ;; Org
      (org-edit-headline "Local")
      (pcase-let ((`(,asked ,sent) (org-sync-gtasks--test-sync gtask)))
        (should-not asked)
        (should (equal (ht-get sent "title") "Local"))
        (should (equal (org-entry-get nil "GTASKS-ETAG") "PATCHED"))))))

(ert-deftest org-sync-gtasks-sync-test/both-sides ()
  "Ask which to keep, and never lose changes silently."
  (dolist (answer '(nil pull push))
    (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
      (org-edit-headline "Local")
      (let ((before (buffer-string)))
        (pcase-let ((`(,asked ,sent)
                     (org-sync-gtasks--test-sync
                      (org-sync-gtasks--test-gtask "etag" "E2" "title" "Remote")
                      answer)))
          (should asked)
          (should (equal (and sent (ht-get sent "title"))
                         (if (eq answer 'push) "Local")))
          (should (equal (org-entry-get nil "ITEM")
                         (if (eq answer 'pull) "Remote" "Local")))
          (unless answer
            (should (equal (buffer-string) before))))))))

(ert-deftest org-sync-gtasks-sync-test/old-version ()
  "Headlines synchronized by an older version have no hash."
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask "notes" "line1")
    (org-entry-delete nil "GTASKS-SYNCED")
    ;; The notes were broken by a newline.  Do not send them.
    (should (equal (org-sync-gtasks--test-sync
                    (org-sync-gtasks--test-gtask "notes" "line1\nline2"))
                   '(t nil)))
    ;; The hash is added if the contents are same.
    (should (equal (org-sync-gtasks--test-sync
                    (org-sync-gtasks--test-gtask "notes" "line1"))
                   '(nil nil)))
    (should (org-entry-get nil "GTASKS-SYNCED"))))

(ert-deftest org-sync-gtasks-sync-test/notes ()
  "Notes with newlines and backslashes do not break the property drawer."
  (let ((notes "line1\n:END:\n* line3 C:\\new \\\\ 日本語"))
    (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask "notes" notes)
      (should (equal (org-sync-gtasks--get-notes) notes))
      (should (equal (org-entry-get nil "GTASKS-ID") "ID"))
      (should (equal (count-matches "^\\*" (point-min) (point-max)) 1))
      (should (equal (ht-get (org-sync-gtasks--make-task-from-headline) "notes")
                     notes))
      ;; Deleted in Google Tasks
      (org-sync-gtasks--test-sync (org-sync-gtasks--test-gtask "etag" "E2"))
      (should-not (org-entry-get nil "GTASKS-NOTES")))))

(ert-deftest org-sync-gtasks-sync-test/deadline ()
  "The time and the repeater are kept, and deleted deadlines are deleted."
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
    (org-back-to-heading)
    (forward-line)
    (insert "SCHEDULED: <2022-03-01 Tue 09:00> \
DEADLINE: <2022-04-01 Fri 10:00-11:30 +1w -3d>\n")
    (goto-char (point-min))
    ;; Org to Google Tasks
    (let ((sent (nth 1 (org-sync-gtasks--test-sync (org-sync-gtasks--test-gtask)))))
      (should (string-prefix-p "2022-04-01T" (ht-get sent "due"))))
    ;; Google Tasks to Org
    (let ((system-time-locale "C"))
      (org-sync-gtasks--test-sync
       (org-sync-gtasks--test-gtask "etag" "E2" "due" "2022-04-05T00:00:00.000Z")))
    (should (equal (org-entry-get nil "DEADLINE")
                   "<2022-04-05 Tue 10:00-11:30 +1w -3d>"))
    (should (equal (org-entry-get nil "SCHEDULED") "<2022-03-01 Tue 09:00>"))
    ;; Deleted in Google Tasks
    (org-sync-gtasks--test-sync (org-sync-gtasks--test-gtask "etag" "E3"))
    (should-not (org-entry-get nil "DEADLINE"))
    (should (equal (org-entry-get nil "SCHEDULED") "<2022-03-01 Tue 09:00>")))
  ;; Deleted in Org
  (let ((gtask (org-sync-gtasks--test-gtask "due" "2022-04-05T00:00:00.000Z")))
    (org-sync-gtasks--test-synced gtask
      (org-add-planning-info nil nil 'deadline)
      (goto-char (point-min))
      (should (eq (ht-get (nth 1 (org-sync-gtasks--test-sync gtask)) "due") :null))
      (should-not (org-entry-get nil "DEADLINE")))))

(ert-deftest org-sync-gtasks-sync-test/status ()
  "The task is completed and reopened in Google Tasks."
  (dolist (keywords '(((sequence "TODO" "|" "DONE")) ((sequence "NEXT" "|" "FIN"))))
    (let ((org-todo-keywords keywords))
      (with-temp-buffer
        (org-mode)
        (insert "* Title\n")
        (goto-char (point-min))
        (org-sync-gtasks--update-todo-headline "LIST" (org-sync-gtasks--test-gtask))
        (should (equal (org-get-todo-state) (nth 1 (car keywords))))
        (org-sync-gtasks--test-sync
         (org-sync-gtasks--test-gtask "etag" "E2" "status" "completed"))
        (should (equal (org-get-todo-state) (nth 3 (car keywords))))
        ;; Reopened
        (should (equal (org-sync-gtasks--test-sync
                        (org-sync-gtasks--test-gtask "etag" "E3"))
                       '(nil nil)))
        (should (equal (org-get-todo-state) (nth 1 (car keywords))))))))

(ert-deftest org-sync-gtasks-sync-test/repeater ()
  "The next deadline is sent after a repeated task is completed."
  (let ((org-log-repeat nil)
        (gtask (org-sync-gtasks--test-gtask
                "etag" "E2" "status" "completed" "due" "2022-04-01T00:00:00.000Z")))
    (org-sync-gtasks--test-synced
        (org-sync-gtasks--test-gtask "due" "2022-04-01T00:00:00.000Z")
      (re-search-forward "DEADLINE: <[^>]*")
      (insert " +1w")
      (goto-char (point-min))
      (should (equal (org-sync-gtasks--test-sync gtask) '(nil nil)))
      (should (org-entry-is-todo-p))
      (ht-set! gtask "etag" (org-entry-get nil "GTASKS-ETAG"))
      ;; GTASKS-STATUS is "completed", but the headline is open.
      (let ((sent (nth 1 (org-sync-gtasks--test-sync gtask))))
        (should (equal (ht-get sent "status") "needsAction"))
        (should (string-prefix-p "2022-04-08T" (ht-get sent "due")))))))

(ert-deftest org-sync-gtasks-agenda-test/conflicts ()
  "Conflicts are left and reported without asking."
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
    (org-edit-headline "Local")
    (let ((before (buffer-string))
          (inhibit-message t))
      (cl-letf (((symbol-function 'org-sync-gtasks--in-agenda-file-p) (lambda () t))
                ((symbol-function 'org-sync-gtasks--default-tasklist-id)
                 (lambda () "LIST"))
                ((symbol-function 'org-sync-gtasks--make-tasklist-cache)
                 (lambda (_)
                   (ht ("ID" (org-sync-gtasks--test-gtask
                              "etag" "E2" "title" "Remote")))))
                ((symbol-function 'org-map-entries)
                 (lambda (function &rest _) (funcall function)))
                ((symbol-function 'read-char-choice)
                 (lambda (&rest _) (error "Asked"))))
        (should (string-match-p "\nLocal (.*): changed on both sides" (org-sync-gtasks-agenda))))
      (should (equal (buffer-string) before)))))

(ert-deftest org-sync-gtasks--ask-conflict-test ()
  "The differences are shown."
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
    (dolist (case '((?o . push) (?g . pull) (?q . nil)))
      (let (prompt)
        (cl-letf (((symbol-function 'read-char-choice)
                   (lambda (p &rest _) (setq prompt p) (car case))))
          (should (eq (org-sync-gtasks--ask-conflict
                       (org-sync-gtasks--test-gtask "title" "Remote"))
                      (cdr case))))
        (should (string-match-p "Org: +Title\n +Google: Remote" prompt))
        (should-not (string-match-p "status" prompt))))))

(ert-deftest org-sync-gtasks--api-test/kill-buffer ()
  "Response buffers are killed, even on errors."
  (dolist (status '("200 OK" "404 Not Found"))
    (ignore-errors
      (org-sync-gtasks--test-api-call
       (format "HTTP/1.1 %s\nServer: test\n\n{}" status)
       #'org-sync-gtasks--api-tasklists-list)))
  (should-not (seq-filter (lambda (b) (string-prefix-p " *gtasks-test*" (buffer-name b)))
                          (buffer-list))))

(ert-deftest org-sync-gtasks-sync-test/deleted ()
  "The headline is never deleted when the task is deleted."
  (dolist (missing '(nil t))
    (dolist (answer '(nil unlink insert))
      (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
        (org-set-tags '("work" "GTasks"))
        (let ((before (buffer-string)) actions inserted)
          (cl-letf (((symbol-function 'org-sync-gtasks--api-tasks-get)
                     (lambda (&rest _)
                       (if missing
                           (signal 'org-sync-gtasks-not-found '("Not Found"))
                         (org-sync-gtasks--test-gtask "etag" "E2" "deleted" t))))
                    ((symbol-function 'org-sync-gtasks--api-tasks-insert)
                     (lambda (_list task)
                       (setq inserted (json-parse-string (json-serialize task)))
                       (org-sync-gtasks--test-gtask "id" "NEW")))
                    (org-sync-gtasks--resolve-function
                     (lambda (action _) (push action actions) answer)))
            (org-sync-gtasks-at-point))
          (should (equal actions '(deleted)))
          (should (equal (org-entry-get nil "ITEM") "Title"))
          (should (org-entry-is-todo-p))
          (pcase answer
            ('nil (should (equal (buffer-string) before)))
            ('unlink
             (should-not (string-match-p "GTASKS-" (buffer-string)))
             (should (equal (org-get-tags nil t) '("work"))))
            ('insert
             (should-not (ht-get inserted "id"))
             (should (equal (org-entry-get nil "GTASKS-ID") "NEW"))
             (should (equal (org-get-tags nil t) '("work" "GTasks"))))))))))

(ert-deftest org-sync-gtasks-delete-at-point/already-deleted ()
  "The headline can be unlinked after the task is deleted."
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
    (cl-letf (((symbol-function 'org-sync-gtasks--api-tasks-delete)
               (lambda (&rest _) (signal 'org-sync-gtasks-not-found '("Not Found"))))
              ((symbol-function 'y-or-n-p) (lambda (_) t)))
      (org-sync-gtasks-delete-at-point))
    (should-not (string-match-p "GTASKS-" (buffer-string)))))

(ert-deftest org-sync-gtasks--api-test/not-found ()
  "404 is distinguished from other errors."
  (should-error (org-sync-gtasks--test-api-call
                 "HTTP/1.1 404 Not Found\nServer: test\n\n{}"
                 (lambda () (org-sync-gtasks--api-tasks-get "LIST" "ID")))
                :type 'org-sync-gtasks-not-found))

(ert-deftest org-sync-gtasks-agenda-test/problems ()
  "Synchronize the other headlines when some of them have problems."
  (let ((inhibit-message t) (gets nil) result)
    (with-temp-buffer
      (org-mode)
      (dolist (id '("ERROR" "DELETED" "REOPENED" "OLD" "CHANGED"))
        (goto-char (point-max))
        (insert "* TODO " id "\n")
        (forward-line -1)
        (org-sync-gtasks--update-todo-headline
         "LIST" (org-sync-gtasks--test-gtask
                 "id" id "title" id "status"
                 (if (member id '("REOPENED" "OLD")) "completed" "needsAction"))))
      (cl-letf* (((symbol-function 'org-sync-gtasks--in-agenda-file-p) (lambda () t))
                 ((symbol-function 'org-sync-gtasks--default-tasklist-id)
                  (lambda () "LIST"))
                 ((symbol-function 'org-sync-gtasks--make-tasklist-cache)
                  (lambda (_)
                    (ht ("REOPENED" (org-sync-gtasks--test-gtask
                                     "id" "REOPENED" "title" "REOPENED" "etag" "E2"))
                        ("CHANGED" (org-sync-gtasks--test-gtask
                                    "id" "CHANGED" "title" "NEW TITLE" "etag" "E2")))))
                 ((symbol-function 'org-sync-gtasks--api-tasks-get)
                  (lambda (_list id)
                    (push id gets)
                    (if (equal id "ERROR")
                        (error "Server error")
                      (org-sync-gtasks--test-gtask "id" id "deleted" t))))
                 (map (symbol-function 'org-map-entries))
                 ((symbol-function 'org-map-entries)
                  (lambda (function match _scope) (funcall map function match))))
        (setq result (org-sync-gtasks-agenda)))
      (should (string-match-p "ERROR (.*): Server error\nDELETED (.*): deleted" result))
      (should-not (string-match-p "REOPENED\\|OLD\\|CHANGED" result))
      ;; Completed tasks are not requested.
      (should (equal (reverse gets) '("ERROR" "DELETED")))
      ;; Nothing is lost or duplicated.
      (should (equal (org-map-entries
                      (lambda () (concat (org-get-todo-state) " "
                                         (org-entry-get nil "ITEM"))))
                     '("TODO ERROR" "TODO DELETED" "TODO REOPENED" "DONE OLD"
                       "TODO NEW TITLE"))))))

;;; org-sync-gtasks-test.el ends here

;; Tests of multiple accounts
(ert-deftest org-sync-gtasks-account-test/at-point ()
  "A new task uses the current account, and then the headline keeps it."
  (with-temp-buffer
    (let ((org-agenda-files nil)
          (org-sync-gtasks-account "work")
          used)
      (org-mode)
      (insert "* TODO Title\n")
      (goto-char (point-min))
      (cl-letf* ((record (lambda (&rest _)
                           (push org-sync-gtasks-account used)
                           (org-sync-gtasks--test-gtask)))
                 ((symbol-function 'org-sync-gtasks--default-tasklist-id)
                  (lambda () "LIST"))
                 ((symbol-function 'org-sync-gtasks--api-tasks-insert) record)
                 ((symbol-function 'y-or-n-p) (lambda (_) t))
                 ((symbol-function 'org-sync-gtasks--api-tasks-get) record)
                 ((symbol-function 'org-sync-gtasks--api-tasks-delete) record))
        (org-sync-gtasks-at-point)
        (should (equal (org-entry-get nil "GTASKS-ACCOUNT") "work"))
        (setq org-sync-gtasks-account "default")
        (org-sync-gtasks-at-point)
        (org-sync-gtasks-delete-at-point)
        (should (equal used '("work" "work" "work")))
        (should-not (string-match-p "GTASKS-" (buffer-string)))
        ;; The default account does not need the property.
        (org-sync-gtasks-at-point)
        (should-not (org-entry-get nil "GTASKS-ACCOUNT"))
        (setq org-sync-gtasks-account "work")
        (org-sync-gtasks-at-point)
        (should (equal (seq-take used 2) '("default" "default")))
        (should-not (org-entry-get nil "GTASKS-ACCOUNT"))))))

(ert-deftest org-sync-gtasks-account-test/agenda ()
  "Synchronize only the headlines of the current account."
  (dolist (case '(("default" "A") ("work" "B")))
    (let* ((file (make-temp-file "gtasks-" nil ".org"
                                 "* TODO A
:PROPERTIES:
:GTASKS-ID: A
:END:
* TODO B
:PROPERTIES:
:GTASKS-ACCOUNT: work
:GTASKS-ID: B
:END:
"))
           (org-agenda-files (list file))
           (org-sync-gtasks-account (car case))
           synced)
      (unwind-protect
          (with-current-buffer (find-file-noselect file)
            (cl-letf (((symbol-function 'org-sync-gtasks--default-tasklist-id)
                       (lambda () "LIST"))
                      ((symbol-function 'org-sync-gtasks--make-tasklist-cache)
                       (lambda (_) (ht ("NEW" (org-sync-gtasks--test-gtask
                                              "title" "New" "id" "NEW")))))
                      ((symbol-function 'org-sync-gtasks-at-point)
                       (lambda (&rest _) (push (org-entry-get nil "ITEM") synced))))
              (goto-char (point-max))
              (org-sync-gtasks-agenda))
            (should (equal synced (cdr case)))
            (goto-char (point-min))
            (re-search-forward "^\\* TODO New")
            (should (equal (org-sync-gtasks--headline-account) (car case)))
            (set-buffer-modified-p nil)
            (kill-buffer))
        (delete-file file)))))

(ert-deftest org-sync-gtasks-mode-line-mode-test ()
  "Show the account only in Org buffers while the mode is enabled."
  (let ((original (default-value 'mode-line-misc-info))
        (org-sync-gtasks-account "50%"))
    (unwind-protect
        (with-temp-buffer
          (org-sync-gtasks-mode-line-mode 1)
          (org-sync-gtasks-mode-line-mode 1)
          (should (equal (length (default-value 'mode-line-misc-info))
                         (1+ (length original))))
          (should-not (org-sync-gtasks--mode-line))
          (org-mode)
          (let ((text (org-sync-gtasks--mode-line))
                (org-sync-gtasks--credentials '(("50%" :email "me@example.com"))))
            (should (equal text " GTasks[50%%] "))
            (should (equal (funcall (get-text-property 1 'help-echo text))
                           "Google account: 50% (me@example.com)"))
            (let ((org-sync-gtasks-mode-line-show-email t))
              (should (equal (org-sync-gtasks--mode-line)
                             " GTasks[50%%: me@example.com] "))
              ;; The email address is not known.
              (setq org-sync-gtasks--credentials nil)
              (should (equal (org-sync-gtasks--mode-line) " GTasks[50%%] ")))))
      (org-sync-gtasks-mode-line-mode -1))
    (should (equal (default-value 'mode-line-misc-info) original))))

(ert-deftest org-sync-gtasks--put-links-test ()
  "Keep links to the attached emails in the property."
  (let* ((email (lambda (url description)
                  (ht ("type" "email") ("link" url) ("description" description))))
         (url "https://mail.google.com/mail/#all/1")
         (one (vector (funcall email url "Re: [重要]\n 会議")
                      (ht ("type" "generic") ("link" "https://example.com/")))))
    ;; The headline was synchronized without the links.
    (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask)
      (should-not (org-entry-get nil "GTASKS-LINK"))
      (should (equal (org-sync-gtasks--test-sync
                      (org-sync-gtasks--test-gtask "links" one))
                     '(nil nil)))
      (let ((value (org-entry-get nil "GTASKS-LINK")))
        (should (string-match org-link-bracket-re value))
        (should (equal (match-string 0 value) value))
        (should (equal (match-string 1 value) url))
        (should (string-search "会議" (match-string 2 value))))
      ;; C-c C-o on the headline opens the link.
      (let (opened)
        (cl-letf (((symbol-function 'browse-url)
                   (lambda (x &rest _) (setq opened x))))
          (goto-char (point-min))
          (org-open-at-point))
        (should (equal opened url)))
      ;; Nothing is modified the next time.
      (set-buffer-modified-p nil)
      (org-sync-gtasks--test-sync (org-sync-gtasks--test-gtask "links" one))
      (should-not (buffer-modified-p))
      ;; A change in Org is sent without the links.
      (org-edit-headline "Changed")
      (let ((sent (cadr (org-sync-gtasks--test-sync
                         (org-sync-gtasks--test-gtask "links" one)))))
        (should (equal (ht-get sent "title") "Changed"))
        (should-not (ht-contains? sent "links"))))
    ;; Two emails, and then none.
    (org-sync-gtasks--test-synced
        (org-sync-gtasks--test-gtask
         "links" (vector (funcall email url "A") (funcall email url nil)))
      (should (equal (org-entry-get nil "GTASKS-LINK")
                     (format "[[%s][A]] [[%s]]" url url)))
      (org-sync-gtasks--test-sync (org-sync-gtasks--test-gtask))
      (should-not (org-entry-get nil "GTASKS-LINK")))))

(ert-deftest org-sync-gtasks-delete-at-point/cancel ()
  "Nothing is changed if the user does not confirm."
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask "notes" "Notes")
    (org-entry-put nil "GTASKS-ACCOUNT" "work")
    (let ((before (buffer-string)) prompt)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (x) (setq prompt x) nil))
                ((symbol-function 'org-sync-gtasks--api)
                 (lambda (&rest _) (ert-fail "Sent a request"))))
        ;; The old name also asks.
        (should-error (with-suppressed-warnings
                          ((obsolete org-sync-gtasks-unsync-at-point))
                        (org-sync-gtasks-unsync-at-point))
                      :type 'user-error))
      (should (equal prompt
                     "Delete \"Title\" and its notes from Google Tasks [work]? "))
      (should (equal (buffer-string) before)))))

(ert-deftest org-sync-gtasks-unlink-at-point-test ()
  "Remove the properties without any requests."
  (should-error (with-temp-buffer (org-sync-gtasks-unlink-at-point))
                :type 'user-error)
  (org-sync-gtasks--test-synced (org-sync-gtasks--test-gtask "notes" "Notes")
    (cl-letf (((symbol-function 'org-sync-gtasks--api)
               (lambda (&rest _) (ert-fail "Sent a request"))))
      (org-sync-gtasks-unlink-at-point)
      (should (equal (buffer-string) "* TODO Title\n"))
      ;; The headline is not synchronized any more.
      (should-error (org-sync-gtasks-unlink-at-point) :type 'user-error))))

(ert-deftest org-sync-gtasks--menu-title-test ()
  "Show the email address only if it is known."
  (should (commandp 'org-sync-gtasks))
  (let ((org-sync-gtasks-account "work")
        (org-sync-gtasks--credentials '(("work" :email "me@example.com"))))
    (should (equal (org-sync-gtasks--menu-title)
                   "Google Tasks [work: me@example.com]"))
    (setq org-sync-gtasks--credentials nil)
    (should (equal (org-sync-gtasks--menu-title) "Google Tasks [work]"))))

;; Tests of multiple task lists
(defmacro org-sync-gtasks--test-with-tasklists (tasks &rest body)
  "Run BODY with the task lists \"Main\", \"Lab\" and \"Office\".
Their IDs are M, L and O.  TASKS is an alist of these IDs and lists of tasks.
Tasks inserted in BODY are pushed to the variable `inserted'."
  (declare (indent 1))
  `(let ((tasks ,tasks)
         (org-sync-gtasks-account "default")
         (org-sync-gtasks--tasklists nil)
         (org-sync-gtasks-tasklists nil)
         (inserted nil))
     (ignore inserted)
     (cl-letf (((symbol-function 'org-sync-gtasks--api-tasklists-list)
                (lambda ()
                  (ht ("items" (vconcat
                                (mapcar (lambda (x)
                                          (ht ("title" (car x)) ("id" (cdr x))))
                                        '(("Main" . "M") ("Lab" . "L")
                                          ("Office" . "O"))))))))
               ((symbol-function 'org-sync-gtasks--api-tasks-list)
                (lambda (id) (ht ("items" (vconcat (alist-get id tasks nil nil #'equal))))))
               ((symbol-function 'org-sync-gtasks--api-tasks-get)
                (lambda (list id)
                  (or (seq-find (lambda (x) (equal (ht-get x "id") id))
                                (alist-get list tasks nil nil #'equal))
                      (signal 'org-sync-gtasks-not-found '("Not Found")))))
               ((symbol-function 'org-sync-gtasks--api-tasks-insert)
                (lambda (list task)
                  (push (cons list (ht-get task "title")) inserted)
                  (org-sync-gtasks--test-gtask "title" (ht-get task "title")
                                               "id" "NEW"))))
       ,@body)))

(ert-deftest org-sync-gtasks-tasklist-test/at-point ()
  "Add a headline to the default, chosen or written task list."
  ;; (PROPERTY PREFIX-ARGUMENT TASKLIST-ID NAME)
  (dolist (case '((nil nil "M" nil)
                  (nil (4) "L" "Lab")
                  ("Office" nil "O" "Office")
                  ("Office" (4) "L" "Lab")
                  ("Main" nil "M" nil)))
    (pcase-let ((`(,property ,current-prefix-arg ,id ,name) case))
      (org-sync-gtasks--test-with-tasklists nil
        (with-temp-buffer
          (let ((org-agenda-files nil))
            (org-mode)
            (insert "* TODO Title\n")
            (when property (org-entry-put nil "GTASKS-TASKLIST" property))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt names &rest _)
                         (should (equal names '("Main" "Lab" "Office")))
                         "Lab")))
              (call-interactively #'org-sync-gtasks-at-point)
              (should (equal inserted (list (cons id "Title"))))
              (should (equal (org-entry-get nil "GTASKS-TASKLIST-ID") id))
              (should (equal (org-entry-get nil "GTASKS-TASKLIST") name))
              ;; The task list cannot be chosen again.
              (let ((current-prefix-arg '(4)))
                (should-error (call-interactively #'org-sync-gtasks-at-point)
                              :type 'user-error)))))))))

(ert-deftest org-sync-gtasks-tasklist-test/unknown-name ()
  "Do not add a task if the task list is not found."
  (org-sync-gtasks--test-with-tasklists nil
    (with-temp-buffer
      (let ((org-agenda-files nil))
        (org-mode)
        (insert "* TODO Title\n")
        (org-entry-put nil "GTASKS-TASKLIST" "Typo")
        (should-error (org-sync-gtasks-at-point) :type 'user-error)
        (should-not inserted)))))

(ert-deftest org-sync-gtasks-tasklist-test/add-again ()
  "Keep the task list when a deleted task is added again."
  (org-sync-gtasks--test-with-tasklists nil
    (with-temp-buffer
      (let ((org-agenda-files nil)
            (org-sync-gtasks--resolve-function (lambda (&rest _) 'insert)))
        (org-mode)
        (insert "* TODO Title\n")
        (dolist (x '(("ID" . "GONE") ("TASKLIST" . "Lab") ("TASKLIST-ID" . "L")))
          (org-entry-put nil (concat "GTASKS-" (car x)) (cdr x)))
        (org-sync-gtasks-at-point)
        (should (equal inserted '(("L" . "Title"))))
        (should (equal (org-entry-get nil "GTASKS-ID") "NEW"))
        (should (equal (org-entry-get nil "GTASKS-TASKLIST") "Lab"))))))

(ert-deftest org-sync-gtasks-tasklist-test/agenda ()
  "Insert new tasks of the selected task lists, and update the headlines."
  ;; (TASKLISTS INSERTED-HEADLINES PROBLEM)
  (dolist (case '((nil ("m") nil)
                  (t ("l" "m" "o") nil)
                  (("Lab" "Typo") ("l") "Typo")))
    (let* ((file (make-temp-file "gtasks-" nil ".org" "* Parent
** TODO old
:PROPERTIES:
:GTASKS-TASKLIST-ID: L
:GTASKS-ID: old
:GTASKS-ETAG: OLD
:END:
** TODO moved
:PROPERTIES:
:GTASKS-TASKLIST: Lab
:GTASKS-TASKLIST-ID: L
:GTASKS-ID: moved
:END:
* New
"))
           (org-agenda-files (list file))
           (new (lambda (id) (org-sync-gtasks--test-gtask "title" id "id" id)))
           (shown ""))
      (unwind-protect
          (with-current-buffer (find-file-noselect file)
            (org-sync-gtasks--test-with-tasklists
                (list (list "M" (funcall new "m") (funcall new "moved"))
                      (list "L" (funcall new "l") (funcall new "old"))
                      (list "O" (funcall new "o")))
              (setq org-sync-gtasks-tasklists (car case))
              (goto-char (point-max))
              (cl-letf (((symbol-function 'message)
                         (lambda (x &rest args)
                           (when (stringp x)
                             (setq shown (concat shown (apply #'format x args)))))))
                (org-sync-gtasks-agenda))
              (should-not inserted)
              (let ((result (org-map-entries
                             (lambda ()
                               (list (org-entry-get nil "ITEM")
                                     (org-entry-get nil "GTASKS-TASKLIST-ID")
                                     (org-entry-get nil "GTASKS-TASKLIST")))
                             "+TODO={.+}")))
                ;; The headline is updated even if its list is not selected.
                (should (member '("old" "L" "Lab") result))
                (when (member (car case) '(nil t))
                  (should (member '("moved" "M" nil) result)))
                (should (equal (sort (delq nil
                                           (mapcar (lambda (x)
                                                     (and (equal (length (car x)) 1)
                                                          (car x)))
                                                   result))
                                     #'string<)
                               (nth 1 case)))
                (when (member "o" (nth 1 case))
                  (should (member '("o" "O" "Office") result))))
              (if (nth 2 case)
                  (should (string-search (nth 2 case) shown))
                (should-not (string-search "problems" shown))))
            (set-buffer-modified-p nil)
            (kill-buffer))
        (delete-file file)))))
