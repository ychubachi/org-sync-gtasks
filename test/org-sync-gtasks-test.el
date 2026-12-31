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


(ert-deftest org-sync-gtasks--headline-modified-p-test/same-title ()
  "The headline is same"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO TITLE
:PROPERTIES:
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "needsAction")))
               nil))
   :output
   ""))

(ert-deftest org-sync-gtasks--headline-modified-p-test/modified-title ()
  "The headline is modified"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO NEW TITLE
:PROPERTIES:
:GTASKS-STATUS: needsAction
:END:
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "needsAction")))
               t))
   :output
   ""))

(ert-deftest org-sync-gtasks--headline-modified-p-test/same-todo-status ()
  "Is the headline modified?"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO TITLE
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "needsAction")))
               nil)) ; modified
   :output
   ""))

(ert-deftest org-sync-gtasks--headline-modified-p-test/not-same-todo-status ()
  "Is the headline modified?"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO TITLE
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "completed")))
               t))
   :output
   ""))

(ert-deftest org-sync-gtasks--headline-modified-p-test/same-done-status ()
  "Is the headline modified?"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* DONE TITLE
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "completed")))
               nil))
   :output
   ""))

(ert-deftest org-sync-gtasks--headline-modified-p-test/not-same-done-status ()
  "Is the headline modified?"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* DONE TITLE
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "needsAction")))
               t))
   :output
   ""))

(ert-deftest org-sync-gtasks--headline-modified-p-test/same-deadline ()
  "Is the headline modified?"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO TITLE
DEADLINE: <2022-04-01>
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "needsAction")
                    ("due" "2022-04-01T13:24:25.000Z")))
               nil))
   :output
   ""))

(ert-deftest org-sync-gtasks--headline-modified-p-test/not-same-deadline ()
  "Is the headline modified?"
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO TITLE
DEADLINE: <2022-04-02>
"
   :target
   (should (eq (org-sync-gtasks--headline-modified-p
                (ht ("title" "TITLE") ("status" "needsAction")
                    ("due" "2022-04-01T13:24:25.000Z")))
               t))
   :output
   ""))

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
:END:
"))

(ert-deftest org-sync-gtasks-at-point-test/keep ()
  "Do nothing"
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
   "\\* TODO Title
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: .*
:GTASKS-ETAG: .*
:GTASKS-STATUS: needsAction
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
     (org-sync-gtasks-at-point))
   :output
   "\\* TODO Title\\ +?:GTasks:
DEADLINE: <2022-04-16 Sat>
:PROPERTIES:
:GTASKS-TASKLIST-ID: TASKLIST-ID
:GTASKS-ID: .*
:GTASKS-ETAG: .*
:GTASKS-STATUS: needsAction
:END:
"))

(ert-deftest org-sync-gtasks-at-point-test/done-and-completed ()
  "Do nothing."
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
     (org-sync-gtasks-at-point))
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
:END:
"))

(ert-deftest org-sync-gtasks-unsync-at-point/check-org-mode ()
  "Error if not in org-mode"
  (should-error (org-sync-gtasks-unsync-at-point)))

(ert-deftest org-sync-gtasks-unsync-at-point/not-at-gtasks-task ()
  "Test unsync."
  (org-sync-gtasks--test-with-org-buffer
   :input
   "* TODO headline
"
   :target
   (should-error (org-sync-gtasks-unsync-at-point))
   :output
   "\\* TODO headline
"))

(ert-deftest org-sync-gtasks-unsync-at-point/unsync ()
  "Test unsync."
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
     (stub org-sync-gtasks--api-tasks-delete => nil)
     (org-sync-gtasks-unsync-at-point))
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
      (stub org-sync-gtasks--api-tasks-delete => nil)
      (org-sync-gtasks-unsync-at-point))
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

;;; org-sync-gtasks-test.el ends here
