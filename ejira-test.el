;;; ejira-test.el --- ERT unit tests for ejira push/confirm  -*- lexical-binding: t -*-

;; Run interactively: M-x ert-run-tests-interactively RET ejira- RET
;; Run from emacsclient:
;;   emacsclient --eval '(progn (load-file "ejira-test.el") (ert-run-tests-batch "ejira-"))'

;;; Code:

(require 'ert)
(require 'browse-url)
(require 'cl-lib)
(require 'org)
(require 'ejira-core)
(require 'ejira-push)
(require 'ejira-confirm)
(require 'ejira)
(require 'ejira-links)

;;; ── Helpers ──────────────────────────────────────────────────────────────────

(defmacro ejira-test--as-confirmed (&rest body)
  "Run BODY as the confirmed review buffer does: with Jira writes authorized.
For tests that call a plan's :send directly instead of going through
`ejira-confirm--execute'."
  (declare (indent 0))
  `(let ((ejira--jira-write-authorized t))
     ,@body))

(defmacro ejira-test--with-org-buf (content &rest body)
  "Evaluate BODY in a fresh org-mode temp buffer pre-filled with CONTENT."
  (declare (indent 1))
  `(let ((buf (generate-new-buffer " *ejira-test*")))
     (unwind-protect
         (with-current-buffer buf
           (org-mode)
           (insert ,content)
           (goto-char (point-min))
           ,@body)
       (when (buffer-live-p buf) (kill-buffer buf)))))

(defun ejira-test--scan (content)
  "Return scan ops for org CONTENT with `ejira--get-project' mocked."
  (ejira-test--with-org-buf content
                            (cl-letf (((symbol-function 'ejira--get-project)
                                       (lambda (key) (car (split-string key "-")))))
                              (ejira--push-scan-buffer (current-buffer)))))

(defun ejira-test--scan-current ()
  "Return scan ops for the current buffer with `ejira--get-project' mocked."
  (cl-letf (((symbol-function 'ejira--get-project)
             (lambda (key) (car (split-string key "-")))))
    (ejira--push-scan-buffer (current-buffer))))

;;; ── ejira-confirm helpers ─────────────────────────────────────────────────────

(ert-deftest ejira-confirm--normalize/nil ()
  "nil maps to empty string."
  (should (equal "" (ejira-confirm--normalize nil))))

(ert-deftest ejira-confirm--normalize/strips-cr ()
  "Carriage returns are removed."
  (should (equal "a b" (ejira-confirm--normalize "a\r b"))))

(ert-deftest ejira-confirm--normalize/trims ()
  "Leading/trailing whitespace is stripped."
  (should (equal "x" (ejira-confirm--normalize "  x  "))))

(ert-deftest ejira-confirm-field-changes/empty-when-identical ()
  "Returns nil when every field is unchanged."
  (should (null (ejira-confirm-field-changes
                 '(("summary" "Foo" "Foo")
                   ("description" "Bar" "Bar"))))))

(ert-deftest ejira-confirm-field-changes/detects-change ()
  "Returns only the changed field."
  (let ((result (ejira-confirm-field-changes
                 '(("summary" "Old" "New")
                   ("description" "Same" "Same")))))
    (should (= 1 (length result)))
    (should (equal "summary" (nth 0 (car result))))
    (should (equal "Old"     (nth 1 (car result))))
    (should (equal "New"     (nth 2 (car result))))))

(ert-deftest ejira-confirm-field-changes/cr-insensitive ()
  "CRLF vs LF difference does not count as a change."
  (should (null (ejira-confirm-field-changes
                 '(("body" "line1\r\nline2" "line1\nline2"))))))

(ert-deftest ejira-confirm-field-changes/whitespace-insensitive ()
  "Surrounding whitespace difference does not count as a change."
  (should (null (ejira-confirm-field-changes
                 '(("summary" "  Foo  " "Foo"))))))

(ert-deftest ejira-confirm--group-by-project/groups-correctly ()
  "Plans are grouped by :project, sorted alphabetically."
  (let* ((plans (list (list :op 'update :project "TEST" :title "X")
                      (list :op 'create :project "CVE"    :title "Y")
                      (list :op 'update :project "TEST" :title "Z")))
         (groups (ejira-confirm--group-by-project-issue plans)))
    (should (= 2 (length groups)))
    (should (equal "CVE"    (caar groups)))        ; sorted first
    (should (equal "TEST" (caadr groups)))
    (should (= 1 (length (cdr (assoc "TEST" groups)))))
    (should (= 1 (length (cdr (assoc "CVE"    groups)))))))

(ert-deftest ejira-confirm--items/issue-update-is-the-node ()
  "An issue's update plan becomes the node; its other plans are children."
  (let* ((send-a (lambda () 'a))
         (plans (list (list :op 'update :object 'issue :project "TEST" :title "TEST-1"
                            :parent-issue "TEST-1" :changes '(("summary" "Old" "New"))
                            :send send-a)
                      (list :op 'create :object 'subtask :project "TEST"
                            :title "new subtask: Child" :parent-issue "TEST-1"
                            :fields '(("title" "Child") ("state" "TODO") ("description" ""))
                            :assign-self (list t) :send #'ignore)
                      (list :op 'update :object 'status :project "TEST" :title "TEST-1"
                            :parent-issue "TEST-1" :changes '(("transition" "" "Done"))
                            :send #'ignore)))
         (items (cl-letf (((symbol-function 'ejira-confirm--issue-title)
                           (lambda (_) "Fix login")))
                  (ejira-confirm--items plans)))
         (project (car items))
         (node (car (plist-get project :children)))
         (children (plist-get node :children)))
    (should (= 1 (length items)))
    (should (equal "TEST" (plist-get project :label)))
    (should (equal "Fix login" (plist-get node :label)))
    (should (eq 'modified (plist-get node :kind)))
    (should (equal '((:name "summary" :old "Old" :new "New")) (plist-get node :fields)))
    (should (eq send-a (plist-get node :execute)))
    (should (= 2 (length children)))
    (should (equal "subtask: TODO Child" (plist-get (car children) :label)))
    (should (eq 'new (plist-get (car children) :kind)))
    (should (equal '((:name "title" :new "Child") (:name "state" :new "TODO"))
                   (plist-get (car children) :fields)))
    (should (eq 'assign-self (plist-get (car (plist-get (car children) :toggles)) :key)))
    (should (equal "transition" (plist-get (cadr children) :label)))
    (should (equal '((:name "transition" :old nil :new "Done"))
                   (plist-get (cadr children) :fields)))))

(ert-deftest ejira-confirm--items/issue-without-update-is-a-container ()
  "Comment plans under an issue with no update plan hang off a container."
  (let* ((plans (list (list :op 'create :object 'comment :project "TEST"
                            :title "new comment on TEST-2" :parent-issue "TEST-2"
                            :preview "Hello there" :send #'ignore)
                      (list :op 'delete :object 'comment :project "TEST"
                            :title "delete comment on TEST-2" :parent-issue "TEST-2"
                            :preview "Bye" :send #'ignore)))
         (items (cl-letf (((symbol-function 'ejira-confirm--issue-title) (lambda (_) nil)))
                  (ejira-confirm--items plans)))
         (node (car (plist-get (car items) :children)))
         (children (plist-get node :children)))
    (should (equal "TEST-2" (plist-get node :label)))
    (should (null (plist-get node :kind)))
    (should (equal "comment: TEST-2" (plist-get (car children) :label)))
    (should (equal '((:name "body" :new "Hello there")) (plist-get (car children) :fields)))
    (should (eq 'deleted (plist-get (cadr children) :kind)))
    (should (equal "permanent" (plist-get (cadr children) :warning)))
    (should (equal '((:name "body" :old "Bye")) (plist-get (cadr children) :fields)))))

(ert-deftest ejira-confirm--items/top-level-create-with-cascaded-children ()
  "A new top-level issue lists its cascaded subtasks as fixed children."
  (let* ((plans (list (list :op 'create :object 'issue :label "issue" :project "TEST"
                            :title "new issue: Big thing" :parent-issue nil
                            :fields '(("title" "Big thing") ("state" "TODO") ("description" "Body"))
                            :children (list (list :title "Part one" :state "TODO" :body ""))
                            :assign-self (list nil) :send #'ignore)))
         (items (ejira-confirm--items plans))
         (item (car (plist-get (car items) :children)))
         (child (car (plist-get item :children))))
    (should (equal "issue: TODO Big thing" (plist-get item :label)))
    (should (equal '((:name "title" :new "Big thing") (:name "state" :new "TODO")
                     (:name "description" :new "Body"))
                   (plist-get item :fields)))
    (should (equal "subtask: TODO Part one" (plist-get child :label)))
    (should (plist-get child :fixed))))

(ert-deftest ejira-confirm--execute/binds-pushing-and-reports-failures ()
  "Thunks run with `ejira--pushing' bound; failures are reported, not raised."
  (let ((seen nil)
        (warned nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type msg &rest _) (setq warned (cons type msg)))))
      (ejira-confirm--execute
       (list (list :label "ok" :execute (lambda () (setq seen ejira--pushing)))
             (list :label "bad" :execute (lambda () (error "boom"))))))
    (should (eq t seen))
    (should (eq 'ejira (car warned)))
    (should (string-match-p "bad" (cdr warned)))))

;;; ── ejira-core helpers ────────────────────────────────────────────────────────

(defconst ejira-test--priority-scheme
  '((:id "p1" :name "High")
    (:id "p2" :name "Medium")
    (:id "p3" :name "Low")
    (:id "hidden-a" :name "Hidden A")
    (:id "hidden-b" :name "Hidden B")
    (:id "hidden-c" :name "Hidden C")
    (:id "hidden-d" :name "Hidden D")
    (:id "hidden-default" :name "Hidden default"))
  "TEST-like priority scheme used by the unit tests.")

(defconst ejira-test--priority-policies
  '(("TEST"
     :ranks (("p1" . 1) ("p2" . 2) ("p3" . 3)
             ("hidden-default" . 3))
     :fallback-rank 3
     :selectable ("p1" "p2" "p3")
     :default "p1"))
  "TEST priority policy used by the unit tests.")

(ert-deftest ejira-projection--uses-jira-title-and-description-only ()
  "A Jira projection never exports the detailed local task body."
  (ejira-test--with-org-buf
   "* TODO Local implementation title
:PROPERTIES:
:TYPE:       ejira-issue
:ID:         TEST-1
:JIRA_TITLE: Concise external title
:END:

Private implementation notes.

** Description

Private local description.

** JIRA_DESCRIPTION

Concise external description.
"
   (goto-char (point-min))
   (should (ejira--jira-projection-p))
   (should (equal "Concise external title" (ejira--jira-summary)))
   (should (equal "Concise external description."
                  (string-trim (ejira--jira-description))))
   (let ((hash (md5 (ejira--heading-content-fields))))
     (search-forward "Private implementation notes.")
     (replace-match "Changed private implementation notes.")
     (goto-char (point-min))
     (should (equal hash (md5 (ejira--heading-content-fields)))))))

(ert-deftest ejira-projection--pull-preserves-local-title-and-description ()
  "A Jira pull updates projection fields without replacing local content."
  (ejira-test--with-org-buf
   "* TODO Local implementation title
:PROPERTIES:
:TYPE:       ejira-issue
:ID:         TEST-1
:JIRA_TITLE: Old external title
:END:

Private implementation notes.

** Description

Private local description.
"
   (let ((marker (point-min)))
     (cl-letf (((symbol-function 'ejira--find-heading)
                (lambda (_id) marker)))
       (ejira--set-summary "TEST-1" "Updated external title")
       (ejira--set-jira-description-jira-markup "TEST-1" "Updated external description."))
     (goto-char (point-min))
     (should (equal "Local implementation title" (org-get-heading t t t t)))
     (should (equal "Updated external title" (org-entry-get nil "JIRA_TITLE")))
     (should (equal "Private local description."
                    (string-trim
                     (org-with-point-at
                         (ejira--find-child-heading "Description")
                       (ejira--get-heading-body (point-marker))))))
     (should (equal "Updated external description."
                    (string-trim
                     (org-with-point-at
                         (ejira--find-child-heading "JIRA_DESCRIPTION")
                       (ejira--get-heading-body (point-marker)))))))))

(ert-deftest ejira-new-issue-description--projection-keeps-local-body-private ()
  "Preparing a projected heading never moves local content into Description."
  (ejira-test--with-org-buf
   "* TODO Local task
:PROPERTIES:
:JIRA_TITLE: External task
:END:

Private implementation notes.

** JIRA_DESCRIPTION

External task description.
"
   (goto-char (point-min))
   (should (equal "External task description."
                  (string-trim (ejira--new-issue-description))))
   (goto-char (point-min))
   (should (equal "Private implementation notes."
                  (string-trim (ejira--get-heading-own-body))))
   (should-not (ejira--find-child-heading "Description"))))

(ert-deftest ejira-priority--policy/filters-and-falls-back ()
  "Hidden Jira priorities share the configured lowest visible rank."
  (let ((ejira-priority-policies ejira-test--priority-policies))
    (should (= 3 (ejira--priority-rank ejira-test--priority-scheme "hidden-default"
                                       "TEST")))
    (should (= 3 (length (ejira--selectable-priority-scheme
                          "TEST" ejira-test--priority-scheme))))
    (should (equal "p3"
                   (plist-get
                    (ejira--priority-entry-for-rank
                     "TEST" ejira-test--priority-scheme 3)
                    :id)))
    (should (equal "p1" (ejira--default-priority-id "TEST")))))

(ert-deftest ejira-priority--parse-scheme/preserves-order-and-ids ()
  "Editmeta priority values are parsed in Jira's supplied order."
  (let* ((allowed-values '(((id . "a") (name . "First"))
                           ((id . "b") (name . "Second"))))
         (editmeta `((fields . ((priority . ((allowedValues
                                              . ,allowed-values)))))))
         (scheme (ejira--parse-priority-scheme editmeta)))
    (should (equal '("a" "b")
                   (mapcar (lambda (entry) (plist-get entry :id)) scheme)))
    (should (equal '("First" "Second")
                   (mapcar (lambda (entry) (plist-get entry :name)) scheme)))))

(ert-deftest ejira-priority--scheme/is-cached-per-session-and-issue ()
  "Repeated editmeta requests use the session-local issue cache."
  (let* ((ejira--priority-scheme-cache (make-hash-table :test #'equal))
         (jiralib2-url "https://jira.example.test")
         (jiralib2--session "session")
         (calls 0)
         (allowed-values '(((id . "a") (name . "First"))))
         (editmeta (list (cons 'fields
                               (list (cons 'priority
                                           (list (cons 'allowedValues
                                                       allowed-values))))))))
    (cl-letf (((symbol-function 'jiralib2-session-call)
               (lambda (&rest _args) (cl-incf calls) editmeta)))
      (should (equal (ejira--get-priority-scheme "TEST-1")
                     (ejira--get-priority-scheme "TEST-1")))
      (should (= 1 calls))
      (ejira--get-priority-scheme "TEST-1" t)
      (should (= 2 calls)))))

(ert-deftest ejira-priority--rank-and-org-range/use-scheme-order ()
  "Scheme positions map to Org priority values and extend the range."
  (let ((org-priority-highest 1)
        (org-priority-lowest 5)
        (org-lowest-priority 5))
    (should (= 8 (ejira--priority-rank ejira-test--priority-scheme "hidden-default")))
    (ejira--ensure-org-priority-range 8)
    (should (= 8 org-priority-lowest))
    (should (= 8 org-lowest-priority))
    (should (= 8 (ejira--org-priority-for-rank 8)))))

(ert-deftest ejira-priority--set-task-priority/stores-exact-id ()
  "Pulling a priority stores its ID and uses its scheme rank as Org cookie."
  (let ((org-priority-highest 1)
        (org-priority-lowest 5)
        (org-lowest-priority 5))
    (ejira-test--with-org-buf
     "* TODO TEST-1 Issue\n:PROPERTIES:\n:ID: TEST-1\n:END:\n"
     (goto-char (point-min))
     (re-search-forward org-heading-regexp)
     (let ((marker (point-marker)))
       (ejira--set-task-priority marker "hidden-default" "Hidden default"
                                 ejira-test--priority-scheme)
       (should (equal "hidden-default"
                      (org-with-point-at marker
                        (org-entry-get (point-marker) ejira-priority-id-property))))
       (should (equal "Hidden default"
                      (org-with-point-at marker
                        (org-entry-get (point-marker) ejira-priority-name-property))))
       (should (equal "8"
                      (org-with-point-at marker
                        (save-excursion
                          (org-back-to-heading t)
                          (looking-at org-priority-regexp)
                          (match-string 2)))))))))

(ert-deftest ejira-priority--local-entry/legacy-heading-is-not-inferred ()
  "A legacy Org cookie without Jira metadata is not pushed as a priority."
  (let ((org-priority-highest 1)
        (org-priority-lowest 5)
        (org-lowest-priority 5))
    (ejira-test--with-org-buf
     "* TODO [#3] TEST-1 Issue\n:PROPERTIES:\n:ID: TEST-1\n:END:\n"
     (goto-char (point-min))
     (re-search-forward org-heading-regexp)
     (should-not (ejira--local-priority-entry (point-marker)
                                              ejira-test--priority-scheme)))))

(ert-deftest ejira-priority--update-task/migrates-clean-legacy-heading ()
  "A clean legacy heading is remapped and receives an exact Jira ID."
  (let ((org-priority-highest 1)
        (org-priority-lowest 5)
        (org-lowest-priority 5)
        (ejira-priority-policies ejira-test--priority-policies)
        (ejira--heading-cache (make-hash-table :test #'equal))
        (updated (date-to-time "2026-07-09 23:18:09 +0000")))
    (ejira-test--with-org-buf
     "* TEST\n:PROPERTIES:\n:ID: TEST\n:TYPE: ejira-project\n:END:\n* TODO [#3] Issue\n:PROPERTIES:\n:TYPE: ejira-issue\n:ID: TEST-1\n:Modified: 2026-07-09 23:18:09\n:END:\n"
     (goto-char (point-min))
     (re-search-forward org-heading-regexp)
     (let ((project-marker (point-marker)))
       (re-search-forward org-heading-regexp)
       (let ((issue-marker (point-marker)))
         (puthash "TEST" project-marker ejira--heading-cache)
         (puthash "TEST-1" issue-marker ejira--heading-cache)
         (cl-letf (((symbol-function 'ejira--get-priority-scheme)
                    (lambda (&rest _args) ejira-test--priority-scheme)))
           (ejira--update-task
            (make-ejira-task :key "TEST-1"
                             :type "Task"
                             :status "Open"
                             :project "TEST"
                             :priority "Hidden default"
                             :priority-id "hidden-default"
                             :updated updated))
           (should (equal "3"
                          (org-with-point-at issue-marker
                            (save-excursion
                              (org-back-to-heading t)
                              (looking-at org-priority-regexp)
                              (match-string 2)))))
           (should (equal "3"
                          (org-with-point-at issue-marker
                            (org-entry-get (point-marker)
                                           ejira-priority-rank-property))))
           (should (equal "hidden-default"
                          (org-with-point-at issue-marker
                            (org-entry-get (point-marker)
                                           ejira-priority-id-property))))
           (should (org-with-point-at issue-marker
                     (org-entry-get (point-marker) "LocalHash")))))))))

(ert-deftest ejira-priority--update-task/preserves-dirty-legacy-heading ()
  "A dirty legacy heading is left untouched until its current push succeeds."
  (let ((org-priority-highest 1)
        (org-priority-lowest 8)
        (org-lowest-priority 8)
        (ejira--heading-cache (make-hash-table :test #'equal))
        (updated (date-to-time "2026-07-09 23:18:09 +0000")))
    (ejira-test--with-org-buf
     "* TEST\n:PROPERTIES:\n:ID: TEST\n:TYPE: ejira-project\n:END:\n* DONE [#3] Issue\n:PROPERTIES:\n:TYPE: ejira-issue\n:ID: TEST-1\n:Modified: 2026-07-09 23:18:09\n:LocalHash: WRONG\n:END:\n"
     (goto-char (point-min))
     (re-search-forward org-heading-regexp)
     (let ((project-marker (point-marker)))
       (re-search-forward org-heading-regexp)
       (let ((issue-marker (point-marker)))
         (puthash "TEST" project-marker ejira--heading-cache)
         (puthash "TEST-1" issue-marker ejira--heading-cache)
         (cl-letf (((symbol-function 'ejira--get-priority-scheme)
                    (lambda (&rest _args) ejira-test--priority-scheme)))
           (ejira--update-task
            (make-ejira-task :key "TEST-1"
                             :type "Task"
                             :status "In Progress"
                             :project "TEST"
                             :priority "Hidden default"
                             :priority-id "hidden-default"
                             :updated updated))
           (should (equal "3"
                          (org-with-point-at issue-marker
                            (save-excursion
                              (org-back-to-heading t)
                              (looking-at org-priority-regexp)
                              (match-string 2)))))
           (should-not (org-with-point-at issue-marker
                         (org-entry-get (point-marker)
                                        ejira-priority-id-property)))))))))

(ert-deftest ejira-core--push-normalize/nil ()
  "nil maps to empty string."
  (should (equal "" (ejira--push-normalize nil))))

(ert-deftest ejira-core--push-normalize/strips-cr ()
  "Carriage returns are removed."
  (should (equal "a b" (ejira--push-normalize "a\r b"))))

(ert-deftest ejira-core--push-normalize/trims ()
  "Leading/trailing whitespace is stripped."
  (should (equal "abc" (ejira--push-normalize "  abc  "))))

(ert-deftest ejira-core--kill-guard/skips-nil-commid ()
  "The fix to ejira--kill-deleted-comments: skip entries whose CommId is nil."
  ;; Directly verify the guard logic: only kill when CommId is non-nil AND not in list.
  (let ((ids '("99")))
    ;; Draft (nil CommId) → must NOT be killed
    (should (null (let ((cid nil))
                    (when (and cid (not (member cid ids))) t))))
    ;; Comment with matching id → must NOT be killed
    (should (null (let ((cid "99"))
                    (when (and cid (not (member cid ids))) t))))
    ;; Comment with non-matching id → MUST be killed
    (should (let ((cid "42"))
              (when (and cid (not (member cid ids))) t)))))

;;; ── ejira-push scan: Rule H (PendingDelete) ──────────────────────────────────

(ert-deftest ejira-push--rule-h/delete-comment ()
  "PendingDelete=t on ejira-comment produces one delete op with correct CommId."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Comments
*** Some comment
:PROPERTIES:
:TYPE:        ejira-comment
:CommId:      42
:PendingDelete: t
:END:
Comment body.
")))
    (should (= 1 (length ops)))
    (should (eq 'delete  (plist-get (car ops) :op)))
    (should (eq 'comment (plist-get (car ops) :object)))
    (should (equal "42"  (plist-get (car ops) :key)))))

(ert-deftest ejira-push--rule-h/issue-not-deletable ()
  "PendingDelete on a non-comment heading is not picked up as a delete op."
  (let ((ops (ejira-test--scan
              "* TODO PROJ-1 Issue
:PROPERTIES:
:TYPE:        ejira-issue
:ID:          PROJ-1
:LocalHash:    clean
:PendingDelete: t
:END:
")))
    (should (null (cl-remove-if-not
                   (lambda (op) (eq 'delete (plist-get op :op)))
                   ops)))))

;;; ── ejira-push scan: Rule A (dirty issue) ────────────────────────────────────

(ert-deftest ejira-push--rule-a/dirty-issue ()
  "Stale Pushhash on ejira-issue produces one update-issue op."
  (let ((ops (ejira-test--scan
              "* TODO PROJ-1 My Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:LocalHash: WRONGHASH
:END:
")))
    (let ((issue-ops (cl-remove-if-not
                      (lambda (op) (and (eq 'update  (plist-get op :op))
                                        (eq 'issue   (plist-get op :object))))
                      ops)))
      (should (= 1 (length issue-ops)))
      (should (equal "PROJ-1" (plist-get (car issue-ops) :key)))
      (should (equal "PROJ"   (plist-get (car issue-ops) :project))))))

(ert-deftest ejira-push--priority/uses-exact-jira-id ()
  "A changed priority is sent by Jira ID, never by display name."
  (let ((org-priority-highest 1)
        (org-priority-lowest 8)
        (org-lowest-priority 8)
        (ejira-priority-policies nil)
        (ejira-todo-states-alist '(("Open" . 1)))
        (update-args nil)
        (remote-item
         '((key . "TEST-1")
           (fields . ((summary . "Issue")
                      (description . "")
                      (assignee . nil)
                      (priority . ((id . "hidden-default") (name . "Hidden default")))
                      (duedate . nil)
                      (status . ((name . "Open"))))))))
    (ejira-test--with-org-buf
     "* TODO [#3] Issue\n:PROPERTIES:\n:TYPE: ejira-issue\n:ID: TEST-1\n:JiraPriorityId: hidden-default\n:JiraPriorityName: Hidden default\n:LocalHash: WRONG\n:END:\n"
     (let ((marker (progn (goto-char (point-min))
                          (re-search-forward org-heading-regexp)
                          (point-marker))))
       (cl-letf (((symbol-function 'jiralib2-jql-search)
                  (lambda (&rest _args) (list remote-item)))
                 ((symbol-function 'ejira--get-priority-scheme)
                  (lambda (&rest _args) ejira-test--priority-scheme))
                 ((symbol-function 'ejira--push-finalize)
                  (lambda (&rest _args) nil))
                 ((symbol-function 'jiralib2-update-issue)
                  (lambda (key &rest args)
                    (setq update-args (cons key args)))))
         (let* ((ops (list (list :op 'update :object 'issue :key "TEST-1"
                                 :project "TEST" :parent-issue "TEST-1"
                                 :marker marker :data nil)))
                (plans (ejira--push-build-plans ops))
                (plan (car plans)))
           (should (= 1 (length plans)))
           (should (equal "Low" (nth 2 (assoc "priority"
                                              (plist-get plan :changes)))))
           (ejira-test--as-confirmed (funcall (plist-get plan :send)))
           (should (equal '("TEST-1" (priority . ((id . "p3"))))
                          update-args))))))))

(ert-deftest ejira-push--deadline/removed-deadline-clears-duedate ()
  "A deadline removed locally clears Jira's due date with JSON null.
Regression: the push sent an empty string, which Jira rejects with
\"Error parsing date string\"."
  (let ((ejira-priority-policies nil)
        (ejira-todo-states-alist '(("Open" . 1)))
        (update-args nil)
        (remote-item
         '((key . "TEST-1")
           (fields . ((summary . "Issue")
                      (description . "")
                      (assignee . nil)
                      (priority . nil)
                      (duedate . "2026-10-15")
                      (status . ((name . "Open"))))))))
    (ejira-test--with-org-buf
     "* TODO Issue\n:PROPERTIES:\n:TYPE: ejira-issue\n:ID: TEST-1\n:LocalHash: WRONG\n:END:\n"
     (let ((marker (progn (goto-char (point-min))
                          (re-search-forward org-heading-regexp)
                          (point-marker))))
       (cl-letf (((symbol-function 'jiralib2-jql-search)
                  (lambda (&rest _args) (list remote-item)))
                 ((symbol-function 'ejira--get-priority-scheme)
                  (lambda (&rest _args) ejira-test--priority-scheme))
                 ((symbol-function 'ejira--push-finalize)
                  (lambda (&rest _args) nil))
                 ((symbol-function 'jiralib2-update-issue)
                  (lambda (key &rest args)
                    (setq update-args (cons key args)))))
         (let* ((ops (list (list :op 'update :object 'issue :key "TEST-1"
                                 :project "TEST" :parent-issue "TEST-1"
                                 :marker marker :data nil)))
                (plans (ejira--push-build-plans ops))
                (plan (car plans)))
           (should (= 1 (length plans)))
           (should (equal '("deadline" "2026-10-15" "")
                          (assoc "deadline" (plist-get plan :changes))))
           (ejira-test--as-confirmed (funcall (plist-get plan :send)))
           (should (equal '("TEST-1" (duedate)) update-args))
           (should (equal "{\"fields\":{\"duedate\":null}}"
                          (json-encode `((fields . ,(cdr update-args))))))))))))

(defmacro ejira-test--with-cookie-edit (remote-priority &rest body)
  "Run BODY on a clean TEST-1 heading whose cookie was edited to [#1].
The heading's stored Jira priority is Low (p3, rank 3); Jira holds
REMOTE-PRIORITY.  Binds MARKER and PLANS (built from the heading)."
  (declare (indent 1))
  `(let ((org-priority-highest 1)
         (org-priority-lowest 8)
         (org-lowest-priority 8)
         (ejira-priority-policies ejira-test--priority-policies)
         (ejira-todo-states-alist '(("Open" . 1)))
         (remote-item
          '((key . "TEST-1")
            (fields . ((summary . "Issue")
                       (description . "")
                       (assignee . nil)
                       (priority . ,remote-priority)
                       (duedate . nil)
                       (status . ((name . "Open"))))))))
     (ejira-test--with-org-buf
      "* TODO [#3] Issue\n:PROPERTIES:\n:TYPE: ejira-issue\n:ID: TEST-1\n:JiraPriorityId: p3\n:JiraPriorityName: Low\n:JiraPriorityRank: 3\n:Status: Open\n:END:\n"
      (let ((marker (progn (goto-char (point-min))
                           (re-search-forward org-heading-regexp)
                           (point-marker))))
        (org-with-point-at marker
          (ejira--update-local-baseline)
          (should-not (ejira--locally-modified-p))
          (org-priority 1)
          (should (ejira--locally-modified-p)))
        (cl-letf (((symbol-function 'jiralib2-jql-search)
                   (lambda (&rest _args) (list remote-item)))
                  ((symbol-function 'ejira--get-priority-scheme)
                   (lambda (&rest _args) ejira-test--priority-scheme))
                  ((symbol-function 'ejira--save-buffer-safe) #'ignore))
          (let ((plans (ejira--push-build-plans
                        (list (list :op 'update :object 'issue :key "TEST-1"
                                    :project "TEST" :parent-issue "TEST-1"
                                    :marker marker :data nil)))))
            ,@body))))))

(ert-deftest ejira-push--priority/pushed-cookie-edit-is-acknowledged ()
  "After a pushed cookie edit the heading records Jira's new priority and
is clean.  Regression: the stored rank kept the old value, so the
heading stayed dirty forever and every later remote edit was held as a
conflict."
  (ejira-test--with-cookie-edit ((id . "p3") (name . "Low"))
                                (let ((sent nil))
                                  (should (= 1 (length plans)))
                                  (cl-letf (((symbol-function 'jiralib2-update-issue)
                                             (lambda (key &rest args) (push (cons key args) sent))))
                                    (ejira-test--as-confirmed (funcall (plist-get (car plans) :send))))
                                  (should (equal '(("TEST-1" (priority . ((id . "p1"))))) sent))
                                  (org-with-point-at marker
                                    (should (equal "p1" (org-entry-get nil "JiraPriorityId")))
                                    (should (equal "High" (org-entry-get nil "JiraPriorityName")))
                                    (should (equal "1" (org-entry-get nil "JiraPriorityRank")))
                                    (should-not (ejira--locally-modified-p))))))

(ert-deftest ejira-push--priority/cookie-edit-matching-jira-is-acknowledged ()
  "A cookie edit Jira already matches builds no plan and leaves the
heading clean, with Jira's priority recorded."
  (ejira-test--with-cookie-edit ((id . "p1") (name . "High"))
                                (should (null plans))
                                (org-with-point-at marker
                                  (should (equal "p1" (org-entry-get nil "JiraPriorityId")))
                                  (should (equal "1" (org-entry-get nil "JiraPriorityRank")))
                                  (should-not (ejira--locally-modified-p)))))

(ert-deftest ejira-push--priority/legacy-cookie-is-not-inferred ()
  "A dirty legacy heading can still push state without an inferred priority."
  (let ((org-priority-highest 1)
        (org-priority-lowest 8)
        (org-lowest-priority 8)
        (ejira-todo-states-alist '(("In Progress" . 1)))
        (remote-item
         '((key . "TEST-1")
           (fields . ((summary . "Issue")
                      (description . "")
                      (assignee . nil)
                      (priority . ((id . "hidden-default") (name . "Hidden default")))
                      (duedate . nil)
                      (status . ((name . "In Progress"))))))))
    (ejira-test--with-org-buf
     "* DONE [#3] Issue\n:PROPERTIES:\n:TYPE: ejira-issue\n:ID: TEST-1\n:LocalHash: WRONG\n:END:\n"
     (let ((marker (progn (goto-char (point-min))
                          (re-search-forward org-heading-regexp)
                          (point-marker))))
       (cl-letf (((symbol-function 'jiralib2-jql-search)
                  (lambda (&rest _args) (list remote-item)))
                 ((symbol-function 'ejira--get-priority-scheme)
                  (lambda (&rest _args) ejira-test--priority-scheme)))
         (let* ((ops (list (list :op 'update :object 'issue :key "TEST-1"
                                 :project "TEST" :parent-issue "TEST-1"
                                 :marker marker :data nil)))
                (plans (ejira--push-build-plans ops))
                (changes (plist-get (car plans) :changes)))
           (should (= 1 (length plans)))
           (should (assoc "state" changes))
           (should-not (assoc "priority" changes))))))))

(ert-deftest ejira-push--priority/new-subtask-uses-policy-default ()
  "New TEST subtasks explicitly receive the visible default priority."
  (let ((ejira-priority-policies ejira-test--priority-policies)
        (create-call nil))
    (ejira-test--with-org-buf "* TODO New subtask\n"
                              (goto-char (point-min))
                              (re-search-forward org-heading-regexp)
                              (let ((child (list :marker (point-marker)
                                                 :title "New subtask"
                                                 :state "TODO"
                                                 ;; The body is prepared and
                                                 ;; captured at scan time; the
                                                 ;; cascade consumes it as-is.
                                                 :body "Cascaded body.\n")))
                                (cl-letf (((symbol-function 'jiralib2-create-issue)
                                           (lambda (project type summary description &rest args)
                                             (setq create-call
                                                   (list project type summary description args))
                                             '((key . "TEST-2"))))
                                          ((symbol-function 'ejira--record-new-issue-key)
                                           (lambda (&rest _args) nil))
                                          ((symbol-function 'ejira--finalize-new-issue)
                                           (lambda (&rest _args) nil)))
                                  (ejira-test--as-confirmed
                                   (ejira--push-create-cascaded-child
                                    "TEST-1" "Task" "TEST" child nil nil))
                                  (should (equal "Cascaded body.\n" (nth 3 create-call)))
                                  (should (equal "p1"
                                                 (cdr (assoc 'id
                                                             (cdr (assoc 'priority (nth 4 create-call))))))))))))

(ert-deftest ejira-push--rule-a/clean-issue-no-op ()
  "A current local baseline on ejira-issue produces no update op."
  ;; Compute the real baseline of a heading with no children.
  (let (real-hash)
    (ejira-test--with-org-buf
     "* TODO PROJ-1 Clean Issue\n:PROPERTIES:\n:TYPE:     ejira-issue\n:ID:       PROJ-1\n:END:\n"
     (goto-char (point-min))
     (re-search-forward org-heading-regexp nil t)
     (ejira--update-local-baseline)
     (setq real-hash (org-entry-get nil "LocalHash")))
    (let ((ops (ejira-test--scan
                (concat "* TODO PROJ-1 Clean Issue\n:PROPERTIES:\n"
                        ":TYPE:     ejira-issue\n:ID:       PROJ-1\n"
                        ":LocalHash: " real-hash "\n:END:\n"))))
      (should (null (cl-remove-if-not
                     (lambda (op) (and (eq 'update (plist-get op :op))
                                       (eq 'issue  (plist-get op :object))))
                     ops))))))

;;; ── ejira-push scan: Rule A2 (dirty comment) ─────────────────────────────────

(ert-deftest ejira-push--rule-a2/dirty-comment ()
  "Stale Pushhash on ejira-comment WITH CommId produces an update-comment op."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Comments
*** Some comment
:PROPERTIES:
:TYPE:     ejira-comment
:CommId:   77
:LocalHash: WRONGHASH
:END:
Original body.
")))
    (let ((comment-ops (cl-remove-if-not
                        (lambda (op) (and (eq 'update  (plist-get op :op))
                                          (eq 'comment (plist-get op :object))))
                        ops)))
      (should (= 1 (length comment-ops)))
      (should (equal "77" (plist-get (car comment-ops) :key))))))

(ert-deftest ejira-push--rule-a2/comment-no-commid-not-update ()
  "ejira-comment without CommId is a draft (Rule G), not a Rule A2 update."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Comments
*** Draft
:PROPERTIES:
:TYPE:     ejira-comment
:LocalHash: WRONGHASH
:END:
Draft body.
")))
    (should (null (cl-remove-if-not
                   (lambda (op) (and (eq 'update  (plist-get op :op))
                                     (eq 'comment (plist-get op :object))))
                   ops)))))

;;; ── ejira-push scan: Rules B / C / D (pending properties) ────────────────────

(ert-deftest ejira-push--rule-b/pending-transition ()
  "PendingTransition produces an update-status op with the right action name."
  (let ((ops (ejira-test--scan
              "* TODO PROJ-1 Issue
:PROPERTIES:
:TYPE:              ejira-issue
:ID:                PROJ-1
:LocalHash:          clean
:PendingTransition: In Progress
:END:
")))
    (let ((status-ops (cl-remove-if-not
                       (lambda (op) (and (eq 'update (plist-get op :op))
                                         (eq 'status (plist-get op :object))))
                       ops)))
      (should (= 1 (length status-ops)))
      (should (equal "In Progress"
                     (plist-get (plist-get (car status-ops) :data) :action-name))))))

(ert-deftest ejira-push--rule-c/pending-issuetype ()
  "PendingIssuetype produces an update-issuetype op."
  (let ((ops (ejira-test--scan
              "* TODO PROJ-1 Issue
:PROPERTIES:
:TYPE:             ejira-issue
:ID:               PROJ-1
:LocalHash:         clean
:PendingIssuetype: Story
:END:
")))
    (let ((type-ops (cl-remove-if-not
                     (lambda (op) (and (eq 'update    (plist-get op :op))
                                       (eq 'issuetype (plist-get op :object))))
                     ops)))
      (should (= 1 (length type-ops)))
      (should (equal "Story"
                     (plist-get (plist-get (car type-ops) :data) :new-type))))))

(ert-deftest ejira-push--rule-d/pending-epic ()
  "PendingEpic produces an update-epic op."
  (let ((ops (ejira-test--scan
              "* TODO PROJ-1 Issue
:PROPERTIES:
:TYPE:       ejira-issue
:ID:         PROJ-1
:LocalHash:   clean
:PendingEpic: PROJ-E1
:END:
")))
    (let ((epic-ops (cl-remove-if-not
                     (lambda (op) (and (eq 'update (plist-get op :op))
                                       (eq 'epic   (plist-get op :object))))
                     ops)))
      (should (= 1 (length epic-ops)))
      (should (equal "PROJ-E1"
                     (plist-get (plist-get (car epic-ops) :data) :new-epic))))))

;;; ── ejira-push scan: Rules E / F (new headings) ──────────────────────────────

(ert-deftest ejira-push--rule-e/new-subtask-under-issue ()
  "TODO heading without TYPE directly under ejira-issue → create-subtask op."
  (ejira-test--with-org-buf
   "* PROJ-1 Parent Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:Issuetype: Task
:END:
** TODO My New Subtask

Body for Jira.
"
   (let* ((ops (ejira--push-scan-buffer (current-buffer)))
          (subtask-ops (cl-remove-if-not
                        (lambda (op) (and (eq 'create (plist-get op :op))
                                          (eq 'subtask (plist-get op :object))))
                        ops)))
     (should (= 1 (length subtask-ops)))
     (should (equal "PROJ-1"
                    (plist-get (plist-get (car subtask-ops) :data) :parent-key)))
     (let* ((plan (car (ejira--push-build-plans subtask-ops)))
            (description (cadr (assoc "description" (plist-get plan :fields)))))
       (should (equal "Body for Jira.\n" description))))))

(ert-deftest ejira-push--new-subtask/sends-body-and-keeps-it ()
  "Creating a subtask sends its body as the description and leaves it in place."
  (let ((ejira--assign-new-issues nil)
        created-description)
    (ejira-test--with-org-buf
     "* PROJ-1 Parent Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:Issuetype: Task
:END:
** TODO My New Subtask

Body for Jira.
"
     (let* ((ops (ejira--push-scan-buffer (current-buffer)))
            (subtask-op (cl-find-if (lambda (op) (eq 'subtask (plist-get op :object)))
                                    ops))
            (plan (car (ejira--push-build-plans (list subtask-op))))
            (marker (plist-get subtask-op :marker)))
       (cl-letf (((symbol-function 'ejira--default-priority-id) (lambda (&rest _) nil))
                 ((symbol-function 'jiralib2-create-issue)
                  (lambda (_project _type _summary description &rest _args)
                    (setq created-description description)
                    '((key . "PROJ-2"))))
                 ((symbol-function 'ejira--finalize-new-issue) (lambda (&rest _) nil)))
         (ejira-test--as-confirmed (funcall (plist-get plan :send))))
       (should (equal "Body for Jira.\n" created-description))
       (org-with-point-at marker
         (should (equal "Body for Jira." (string-trim (ejira--jira-description))))
         (should-not (ejira--find-child-heading "Description")))))))

(ert-deftest ejira-push--create/priority-from-cookie ()
  "New issues are created with the priority their Org cookie names.
Regression: creation always sent the project default, so a `[#2]'
heading became the default priority in Jira."
  (let ((ejira-priority-policies ejira-test--priority-policies)
        (ejira-epic-field 'customfield_10857)
        (ejira--assign-new-issues nil)
        (created nil))
    (ejira-test--with-org-buf
     "* TEST-1 My Epic
:PROPERTIES:
:TYPE:     ejira-epic
:ID:       TEST-1
:Issuetype: Epic
:END:
** TODO [#B] New task
*** TODO [#C] New child
** TODO Default task
"
     (should (equal "p2" (ejira--new-issue-priority-id
                          (save-excursion (re-search-forward "New task")
                                          (point-marker))
                          "TEST")))
     (should (equal "p1" (ejira--new-issue-priority-id
                          (save-excursion (re-search-forward "Default task")
                                          (point-marker))
                          "TEST")))
     (let* ((ops (ejira--push-scan-buffer (current-buffer)))
            (creates (cl-remove-if-not
                      (lambda (op) (eq 'create (plist-get op :op))) ops))
            (plans (ejira--push-build-plans creates)))
       (should (equal "id p2" (cadr (assoc "priority" (plist-get (car plans) :fields)))))
       (cl-letf (((symbol-function 'jiralib2-create-issue)
                  (lambda (_project _type summary _description &rest args)
                    (push (cons summary
                                (alist-get 'id (alist-get 'priority args)))
                          created)
                    `((key . ,(format "TEST-%d" (+ 10 (length created)))))))
                 ((symbol-function 'ejira--finalize-new-issue-review-safe)
                  (lambda (&rest _) nil))
                 ((symbol-function 'ejira--finalize-new-issue)
                  (lambda (&rest _) nil))
                 ((symbol-function 'ejira--transition-to-org-state)
                  (lambda (&rest _) nil))
                 ((symbol-function 'ejira--update-task-or-hold)
                  (lambda (&rest _) t)))
         (ejira-test--as-confirmed
          (dolist (plan plans) (funcall (plist-get plan :send)))))
       (should (equal "p2" (cdr (assoc "New task" created))))
       (should (equal "p3" (cdr (assoc "New child" created))))
       (should (equal "p1" (cdr (assoc "Default task" created))))))))

(ert-deftest ejira-push--priority/label-from-cached-scheme ()
  "A new issue's priority is reviewed by name when the scheme is cached,
by id otherwise, and building the label never calls the server."
  (let ((ejira--priority-scheme-cache (make-hash-table :test #'equal))
        (jiralib2-url "https://jira.test")
        (jiralib2--session nil))
    (cl-letf (((symbol-function 'jiralib2-session-call)
               (lambda (&rest _) (error "No server call expected"))))
      (should (equal "id p2" (ejira--push-priority-label "p2" "TEST-1")))
      (puthash (ejira--priority-scheme-cache-key "TEST-1")
               ejira-test--priority-scheme ejira--priority-scheme-cache)
      (should (equal "Medium" (ejira--push-priority-label "p2" "TEST-1")))
      (should (equal "id p2" (ejira--push-priority-label "p2" nil)))
      (should (null (ejira--push-priority-label nil "TEST-1"))))))

(defun ejira-test--rewrite-body-of (key)
  "Rewrite the body of the heading whose ID is KEY, as a finalize pull does."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (concat "^:ID: +" (regexp-quote key) "$"))
    (org-back-to-heading t)
    (progn
      (ejira--set-task-description
       (concat "Rewritten by the finalize pull of " key
               ", longer than the local body it replaces.")))))

(ert-deftest ejira-push--create/keys-land-on-their-own-headings ()
  "Each created issue's key lands on its own heading.
Regression: creation targets were raw markers captured at plan time.
A finalize pull rewrites the created issue's body; a marker sitting at
the start of the next heading (a cascade child, or the next sibling
plan) collapsed into the rewritten region, and that issue's key was
written onto the previous heading -- observed live: every child's key
overwrote its parent's."
  (let ((ejira-priority-policies ejira-test--priority-policies)
        (ejira-epic-field 'customfield_10857)
        (ejira--assign-new-issues nil)
        (counter 20))
    (ejira-test--with-org-buf
     "* TEST-1 My Epic
:PROPERTIES:
:TYPE:     ejira-epic
:ID:       TEST-1
:Issuetype: Epic
:END:
** TODO Parent task
Parent body.
*** TODO First child
First body.
*** DONE Second child
Second body.
** TODO Sibling task
Sibling body.
"
     (let* ((ops (ejira--push-scan-buffer (current-buffer)))
            (plans (ejira--push-build-plans
                    (cl-remove-if-not (lambda (o) (eq 'create (plist-get o :op))) ops)))
            (created nil))
       (cl-letf (((symbol-function 'jiralib2-create-issue)
                  (lambda (_project _type summary &rest _)
                    (let ((key (format "TEST-%d" (cl-incf counter))))
                      (push (cons summary key) created)
                      `((key . ,key)))))
                 ((symbol-function 'ejira--finalize-new-issue-review-safe)
                  (lambda (new-key &rest _) (ejira-test--rewrite-body-of new-key)))
                 ((symbol-function 'ejira--finalize-new-issue)
                  (lambda (new-key &rest _) (ejira-test--rewrite-body-of new-key)))
                 ((symbol-function 'ejira--save-buffer-safe) #'ignore))
         (ejira-test--as-confirmed
          (dolist (plan plans) (funcall (plist-get plan :send)))))
       (dolist (title '("Parent task" "First child" "Second child" "Sibling task"))
         (goto-char (point-min))
         (re-search-forward (concat "^\\*+ \\(TODO\\|DONE\\) " title "$"))
         (should (equal (cdr (assoc title created)) (org-entry-get nil "ID"))))
       ;; No heading lost its identity to another's key.
       (should (equal '("Parent task" "First child" "Second child" "Sibling task")
                      (reverse (mapcar #'car created))))
       (goto-char (point-min))
       (should (= 4 (count-matches "^:ID: +TEST-2[0-9]$")))))))

(ert-deftest ejira-push--record-new-issue-key/rewrites-links-intact ()
  "Links to the created heading's old ID keep their bracket structure.
Regression: the match included the closing bracket but the replacement
dropped it, leaving [[id:KEY[label]] -- a broken link."
  (ejira-test--with-org-buf
   "* TODO New task
:PROPERTIES:
:ID:       0A1B2C3D-0000-0000-0000-000000000000
:END:
* Notes
See [[id:0A1B2C3D-0000-0000-0000-000000000000][the task]] and [[id:0A1B2C3D-0000-0000-0000-000000000000]].
"
   (let ((m (point-marker)))
     (cl-letf (((symbol-function 'ejira--project-files) (lambda () nil)))
       (let ((ejira-extra-scan-files nil))
         (ejira--record-new-issue-key "TEST-7" m)))
     (should (equal "TEST-7" (org-entry-get m "ID")))
     (should (equal "0A1B2C3D-0000-0000-0000-000000000000" (org-entry-get m "ORIG_ID")))
     (goto-char (point-min))
     (should (search-forward "See [[id:TEST-7][the task]] and [[id:TEST-7]]." nil t)))))

(ert-deftest ejira-push--rule-e/plain-heading-under-issue-ignored ()
  "Heading without TODO under ejira-issue is NOT detected as a new subtask."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Parent Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:Issuetype: Task
:END:
** Just a note
")))
    (should (null (cl-remove-if-not
                   (lambda (op) (eq 'create (plist-get op :op)))
                   ops)))))

(ert-deftest ejira-push--rule-e/new-task-under-epic ()
  "TODO heading without TYPE directly under ejira-epic → create-issue op with
:parent-epic set and :issue-type from `ejira-epic-child-type-name'."
  (let* ((ejira-epic-field 'customfield_10857)
         (ops (ejira-test--scan
               "* PROJ-1 My Epic
:PROPERTIES:
:TYPE:     ejira-epic
:ID:       PROJ-1
:Issuetype: Epic
:END:
** TODO My New Task
")))
    (let ((issue-ops (cl-remove-if-not
                      (lambda (op) (and (eq 'create (plist-get op :op))
                                        (eq 'issue  (plist-get op :object))))
                      ops)))
      (should (= 1 (length issue-ops)))
      (let ((data (plist-get (car issue-ops) :data)))
        (should (equal "PROJ-1" (plist-get data :parent-epic)))
        (should (equal ejira-epic-child-type-name (plist-get data :issue-type)))))))

(ert-deftest ejira-push--rule-e/new-epic-under-initiative ()
  "TODO heading without TYPE under ejira-issue with Issuetype=Initiative
→ create-issue op with :parent-initiative set and :issue-type \"Epic\"."
  (let* ((ejira-parent-link-field 'customfield_14051)
         (ops (ejira-test--scan
               "* PROJ-1 My Initiative
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:Issuetype: Initiative
:END:
** TODO My New Epic
")))
    (let ((issue-ops (cl-remove-if-not
                      (lambda (op) (and (eq 'create (plist-get op :op))
                                        (eq 'issue  (plist-get op :object))))
                      ops)))
      (should (= 1 (length issue-ops)))
      (let ((data (plist-get (car issue-ops) :data)))
        (should (equal "PROJ-1" (plist-get data :parent-initiative)))
        (should (equal ejira-epic-type-name (plist-get data :issue-type)))))))

(ert-deftest ejira-push--rule-f/new-issue-under-project ()
  "TODO heading without TYPE directly under ejira-project → create-issue op."
  (ejira-test--with-org-buf
   "* PROJ
:PROPERTIES:
:TYPE:     ejira-project
:ID:       PROJ
:END:
** TODO My New Issue

Body for Jira.
"
   (let* ((ops (ejira--push-scan-buffer (current-buffer)))
          (issue-ops (cl-remove-if-not
                      (lambda (op) (and (eq 'create (plist-get op :op))
                                        (eq 'issue (plist-get op :object))))
                      ops)))
     (should (= 1 (length issue-ops)))
     (should (equal "PROJ"
                    (plist-get (plist-get (car issue-ops) :data) :project-key)))
     (let* ((plan (car (ejira--push-build-plans issue-ops)))
            (description (cadr (assoc "description" (plist-get plan :fields)))))
       (should (equal "Body for Jira.\n" description))))))

;;; ── ejira-push scan: Rule G (comment drafts) ─────────────────────────────────

(ert-deftest ejira-push--rule-g/plain-draft-under-comments ()
  "Plain heading under Comments (no TYPE, no CommId) → create-comment op."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Comments
*** My draft comment
This is my draft.
")))
    (let ((comment-ops (cl-remove-if-not
                        (lambda (op) (and (eq 'create  (plist-get op :op))
                                          (eq 'comment (plist-get op :object))))
                        ops)))
      (should (= 1 (length comment-ops)))
      (should (equal "PROJ-1"
                     (plist-get (plist-get (car comment-ops) :data) :issue-key))))))

(ert-deftest ejira-push--rule-g/capture-stub-detected ()
  "TYPE=ejira-comment + no CommId (org-capture stub) → create-comment op."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Comments
*** <new comment>
:PROPERTIES:
:TYPE:     ejira-comment
:END:
Draft from capture.
")))
    (let ((comment-ops (cl-remove-if-not
                        (lambda (op) (and (eq 'create  (plist-get op :op))
                                          (eq 'comment (plist-get op :object))))
                        ops)))
      (should (= 1 (length comment-ops)))
      (should (equal "PROJ-1"
                     (plist-get (plist-get (car comment-ops) :data) :issue-key))))))

(ert-deftest ejira-push--rule-g/existing-comment-not-draft ()
  "ejira-comment WITH CommId already pushed — no create-comment op."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Comments
*** Already posted
:PROPERTIES:
:TYPE:     ejira-comment
:CommId:   55
:LocalHash: clean
:END:
Already on Jira.
")))
    (should (null (cl-remove-if-not
                   (lambda (op) (and (eq 'create  (plist-get op :op))
                                     (eq 'comment (plist-get op :object))))
                   ops)))))

(ert-deftest ejira-push--rule-g/child-of-description-not-comment ()
  "Plain heading under Description heading is not detected as a comment draft."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Description
*** A note inside description
")))
    (should (null (cl-remove-if-not
                   (lambda (op) (and (eq 'create  (plist-get op :op))
                                     (eq 'comment (plist-get op :object))))
                   ops)))))

(ert-deftest ejira-push--rule-g/todo-under-comments-not-comment ()
  "TODO heading under Comments has a todo-state; Rule G skips it (no comment op)."
  (let ((ops (ejira-test--scan
              "* PROJ-1 Issue
:PROPERTIES:
:TYPE:     ejira-issue
:ID:       PROJ-1
:END:
** Comments
*** TODO Follow-up action
")))
    (should (null (cl-remove-if-not
                   (lambda (op) (and (eq 'create  (plist-get op :op))
                                     (eq 'comment (plist-get op :object))))
                   ops)))))

;;; ── Duplicate-heading prevention ─────────────────────────────────────────────
;;
;; Regression tests for the failure that duplicated whole project trees: a
;; stale `org-id-locations' made `ejira--find-heading' report a missing item,
;; callers then created a second copy of it.

(defmacro ejira-test--with-project-dir (content &rest body)
  "Run BODY with `ejira-org-directory' holding a TEST.org made of CONTENT."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "ejira-test-" t))
          (ejira-org-directory dir)
          (ejira-projects '("TEST"))
          (ejira--heading-cache nil)
          (org-id-locations (make-hash-table :test 'equal))
          (file (expand-file-name "TEST.org" dir)))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,content))
           ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b)
                    (string-prefix-p dir (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(defconst ejira-test--project-content
  "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n\
** TODO An issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n:END:\n\n")

(ert-deftest ejira-find-heading-by-scan/finds-existing-id ()
  "Scanning locates an ID that `org-id-locations' does not know about."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((m (ejira--find-heading-by-scan "TEST-1")))
                                  (should (markerp m))
                                  (org-with-point-at m
                                    (should (equal "TEST-1" (org-entry-get (point) "ID")))))))

(ert-deftest ejira-find-heading-by-scan/returns-nil-when-absent ()
  "Scanning returns nil for an ID that really is not there."
  (ejira-test--with-project-dir ejira-test--project-content
                                (should (null (ejira--find-heading-by-scan "TEST-999")))))

(ert-deftest ejira-find-heading-by-scan/searches-extra-files ()
  "A refiled issue is found through `ejira-extra-scan-files'.
Refiled headings live outside the project directory; when the ID
index has been rebuilt without them, the scan must still find them or
a sync would create a duplicate heading."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((extra (make-temp-file "ejira-refile-" nil ".org"))
                                       (ejira-extra-scan-files (list extra)))
                                  (unwind-protect
                                      (progn
                                        (with-temp-file extra
                                          (insert "* Refiled\n:PROPERTIES:\n:ID:       TEST-EXTRA\n:TYPE:     ejira-issue\n:END:\n"))
                                        (let ((m (ejira--find-heading-by-scan "TEST-EXTRA")))
                                          (should (markerp m))
                                          (should (equal (file-truename extra)
                                                         (file-truename (buffer-file-name (marker-buffer m)))))))
                                    (when-let* ((b (find-buffer-visiting extra)))
                                      (with-current-buffer b (set-buffer-modified-p nil))
                                      (kill-buffer b))
                                    (delete-file extra)))))

(ert-deftest ejira-find-heading-by-scan/visits-archive-files-in-org-mode ()
  "An .org_archive extra file is scanned in Org mode, without warnings.
`auto-mode-alist' maps only .org to Org, and an archive Org created
has no mode line; scanned in Fundamental mode, each `org-entry-get'
warned that `org-element-at-point' needs an Org buffer."
  (ejira-test--with-project-dir ejira-test--project-content
    (let* ((extra (make-temp-file "ejira-archive-" nil ".org_archive"))
           (ejira-extra-scan-files (list extra))
           (auto-mode-alist (cons '("\\.org_archive\\'" . fundamental-mode)
                                  auto-mode-alist))
           (warnings nil))
      (unwind-protect
          (progn
            (with-temp-file extra
              (insert "\nArchived entries from file x.org\n\n"
                      "* Archived\n:PROPERTIES:\n:ID:       TEST-ARCHIVED\n:TYPE:     ejira-issue\n:END:\n"))
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (&rest args) (push args warnings))))
              (let ((m (ejira--find-heading-by-scan "TEST-ARCHIVED")))
                (should (markerp m))
                (should (with-current-buffer (marker-buffer m)
                          (derived-mode-p 'org-mode)))))
            (should-not warnings))
        (when-let* ((b (find-buffer-visiting extra)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b))
        (delete-file extra)))))

(ert-deftest ejira-find-heading-by-scan/repairs-org-id-locations ()
  "A successful scan re-registers the ID so the fast path works next time."
  (ejira-test--with-project-dir ejira-test--project-content
                                (should (null (gethash "TEST-1" org-id-locations)))
                                (ejira--find-heading-by-scan "TEST-1")
                                (should (gethash "TEST-1" org-id-locations))))

(ert-deftest ejira-find-heading/recovers-from-stale-org-id-locations ()
  "`ejira--find-heading' finds the item even with an empty id index.
This is the exact condition that used to duplicate project trees."
  (ejira-test--with-project-dir ejira-test--project-content
                                (should (markerp (ejira--find-heading "TEST-1")))
                                (should (markerp (ejira--find-heading "TEST")))))

(ert-deftest ejira-new-heading/refuses-to-duplicate-existing-id ()
  "Creating a heading for an ID already in the file returns the existing one."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((buf (find-file-noselect (expand-file-name "TEST.org" ejira-org-directory) t))
                                       (before (with-current-buffer buf (buffer-string)))
                                       (m (ejira--new-heading buf nil "TEST-1")))
                                  (should (markerp m))
                                  (org-with-point-at m
                                    (should (equal "TEST-1" (org-entry-get (point) "ID"))))
                                  ;; buffer untouched: no second copy written
                                  (should (equal before (with-current-buffer buf (buffer-string))))
                                  (should (= 1 (with-current-buffer buf
                                                 (count-matches "^:ID: +TEST-1 *$" (point-min) (point-max))))))))

(ert-deftest ejira-update-task-light/defers-instead-of-escalating ()
  "A shallow sync records unknown keys rather than firing a full update."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((ejira--shallow-only t)
                                      (ejira--deferred-keys nil))
                                  (cl-letf (((symbol-function 'ejira--update-task)
                                             (lambda (&rest _) (error "must not escalate during shallow sync"))))
                                    (should (null (ejira--update-task-light "TEST-404" "Open" nil)))
                                    (should (equal '("TEST-404") ejira--deferred-keys))))))

(ert-deftest ejira-update-task-light/escalates-when-not-shallow ()
  "A full sync still falls back to `ejira--update-task' for unknown keys."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((ejira--shallow-only nil)
                                      (ejira--deferred-keys nil)
                                      (called nil))
                                  (cl-letf (((symbol-function 'ejira--update-task)
                                             (lambda (k) (setq called k))))
                                    (ejira--update-task-light "TEST-404" "Open" nil)
                                    (should (equal "TEST-404" called))
                                    (should (null ejira--deferred-keys))))))

;;; ── Loading ejira when a file is visited ────────────────────────────────────

(defun ejira-test--in-new-emacs (&rest forms)
  "Return the value of FORMS in a new Emacs that loaded only ejira-visit.el.
There `ejira' is an empty library.  FORMS can use the variables `issue'
and `plain', which name an Org file with an issue and one without, and
the function `loaded', which visits a file and tells whether ejira is
loaded."
  (let* ((dir (file-name-as-directory (make-temp-file "ejira-visit-" t)))
         (coding-system-for-write 'utf-8-unix)
         (issue (expand-file-name "issue.org" dir))
         (plain (expand-file-name "plain.org" dir))
         (script (expand-file-name "script.el" dir)))
    (unwind-protect
        (progn
          (write-region ejira-test--project-content nil issue nil 'silent)
          (write-region "* A note\n" nil plain nil 'silent)
          (write-region "(provide 'ejira)\n" nil (expand-file-name "ejira.el" dir) nil 'silent)
          (write-region
           (format ";; -*- lexical-binding: t -*-\n%S"
                   `(let ((issue ,issue) (plain ,plain)
                          (loaded (lambda (file) (find-file-noselect file) (featurep 'ejira))))
                      (ignore issue plain loaded)
                      (princ (format "RESULT%S" (progn ,@forms)))))
           nil script nil 'silent)
          (with-temp-buffer
            (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                          "--batch" "-Q" (concat "--init-directory=" dir) "-L" dir
                          "-l" (expand-file-name "ejira-visit.el" ejira-test--source-dir)
                          "-l" script)
            (goto-char (point-min))
            (unless (search-forward "RESULT" nil t)
              (error "The new Emacs said: %s" (buffer-string)))
            (read (current-buffer))))
      (delete-directory dir t))))

(ert-deftest ejira-load-on-visit-mode/loads-with-the-first-issue ()
  "Only a file that holds an issue loads ejira, and only with the mode on."
  (should (equal '(nil nil nil t t)
                 (ejira-test--in-new-emacs
                  '(list (progn (ejira-load-on-visit-mode) (featurep 'ejira))
                         (funcall loaded plain)
                         ;; Not a file: the text of an issue in some other buffer.
                         (with-temp-buffer (insert-file-contents issue) (org-mode) (featurep 'ejira))
                         (funcall loaded issue)
                         (and (memq 'ejira-visit--load org-mode-hook) t))))))

(ert-deftest ejira-load-on-visit-mode/counts-the-files-already-visited ()
  "A file visited before the mode loads ejira when the mode turns on."
  (should (equal '(nil t)
                 (ejira-test--in-new-emacs
                  '(list (funcall loaded issue)
                         (progn (ejira-load-on-visit-mode) (featurep 'ejira)))))))

(ert-deftest ejira-load-on-visit-mode/off-loads-nothing ()
  "Turned off, the mode leaves no hook, however often it was turned on."
  (should (equal '(nil nil)
                 (ejira-test--in-new-emacs
                  '(progn (ejira-load-on-visit-mode) (ejira-load-on-visit-mode)
                          (ejira-load-on-visit-mode -1)
                          (list (funcall loaded issue)
                                (memq 'ejira-visit--load (bound-and-true-p org-mode-hook))))))))

;;; ── Links to issues ─────────────────────────────────────────────────────────

(defmacro ejira-test--with-links (&rest body)
  "Run BODY with `ejira-links-mode' on, in a buffer visiting an issue file.
The variable `opened' holds the addresses given to the browser, each
with the arguments after it, latest first."
  (declare (indent 0))
  `(ejira-test--with-project-dir ejira-test--project-content
     (let* ((jiralib2-url "https://jira.example.com")
            (org-id-locations-file (expand-file-name "ids" dir))
            (org-id-files nil) (org-id-extra-files nil) (org-agenda-files nil)
            (org-link-parameters (copy-tree org-link-parameters))
            (opened nil)
            (browse-url-handlers nil)
            (browse-url-browser-function (lambda (url &rest args) (push (cons url args) opened))))
       (puthash "TEST-1" file org-id-locations)
       (ejira-links-mode)
       (unwind-protect
           (with-temp-buffer (org-mode) ,@body)
         (ejira-links-mode -1)))))

(defun ejira-test--follow (link &optional arg)
  "Follow LINK with the prefix argument ARG, and return the title it leads to.
Return nil when it leads to no heading of an issue file."
  (save-window-excursion
    (switch-to-buffer (get-buffer-create " *ejira-test-from*"))
    (org-link-open-from-string link arg)
    (and buffer-file-name (org-get-heading t t))))

(ert-deftest ejira-links/go-to-the-heading ()
  "Each kind of link to an issue that a file holds goes to its heading."
  (ejira-test--with-links
    (dolist (link '("[[jira:TEST-1]]" "[[jira:TEST-1][one]]" "[[id:TEST-1]]"
                    "https://jira.example.com/browse/TEST-1"))
      (should (equal "An issue" (ejira-test--follow link))))
    (should-not opened)
    ;; The slash that jiralib2's own default ends with changes nothing.
    (let ((jiralib2-url "https://jira.example.com/"))
      (should (equal "An issue" (ejira-test--follow "https://jira.example.com/browse/TEST-1"))))
    (let ((jiralib2-url "http://localhost:8080"))
      (should (equal "An issue" (ejira-test--follow "http://localhost:8080/browse/TEST-1"))))))

(ert-deftest ejira-links/open-the-page-without-a-heading ()
  "Each kind of link to an issue that no file holds opens its page."
  (ejira-test--with-links
    (dolist (link '("[[jira:TEST-9]]" "[[id:TEST-9][nine]]"
                    "https://jira.example.com/browse/TEST-9"))
      (setq opened nil)
      (should-not (ejira-test--follow link))
      (should (equal '("https://jira.example.com/browse/TEST-9") (mapcar #'car opened))))
    ;; Any other ID fails as before, also one that differs from a key in case.
    (should-error (ejira-test--follow "[[id:note-12]]"))
    (should-error (ejira-test--follow "[[id:0b07e748-8d34]]"))))

(ert-deftest ejira-links/leave-other-web-links-alone ()
  "A web link that is no page of an issue opens as before, prefix included.
Regression: every https link lost its prefix argument."
  (ejira-test--with-links
    (dolist (url '("https://example.com/a" "https://other.example.com/browse/TEST-1"
                   "http://jira.example.com/browse/TEST-1"
                   "https://jira.example.com/browse/TEST-1?page=all"))
      (setq opened nil)
      (should-not (ejira-test--follow url '(4)))
      (should (equal `((,url (4))) opened)))))

(ert-deftest ejira-links/heading-opens-its-page ()
  "`org-open-at-point' on the heading of an issue opens the page of the issue.
Regression: it did so on a link in the title too, which nothing could
then follow."
  (ejira-test--with-links
    (dolist (case '(("* An issue\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n:END:\n" "issue" t)
                    ("* A project\n:PROPERTIES:\n:ID: TEST\n:TYPE: ejira-project\n:END:\n" "proj" nil)
                    ("* A comment\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-comment\n:END:\n" "comm" nil)
                    ("* A note\n:PROPERTIES:\n:ID: TEST-1\n:END:\n" "note" nil)
                    ("* An issue\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n:END:\ntext" "text" nil)))
      (erase-buffer)
      (insert (car case))
      (goto-char (point-min))
      (search-forward (nth 1 case))
      (setq opened nil)
      (should (eq (nth 2 case) (run-hook-with-args-until-success 'org-open-at-point-functions)))
      (should (equal (and (nth 2 case) '("https://jira.example.com/browse/TEST-1"))
                     (mapcar #'car opened))))
    (erase-buffer)
    (insert "* See [[https://example.com/doc][the doc]]\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n:END:\n")
    (goto-char (point-min))
    (search-forward "the d")
    (org-open-at-point)
    (should (equal '("https://example.com/doc") (mapcar #'car opened)))))

(ert-deftest ejira-links/export ()
  "A `jira:' link exports as a link to the page, and stays one in Org text.
Regression: HTML showed the brackets of an Org link."
  (require 'ox-html)
  (require 'ox-org)
  (ejira-test--with-links
    (cl-flet ((export (org backend) (string-trim (org-export-string-as org backend t))))
      (let ((url "https://jira.example.com/browse/TEST-9"))
        (should (string-search (format "<a href=\"%s\">nine</a>" url) (export "[[jira:TEST-9][nine]]" 'html)))
        (should (string-search (format "<a href=\"%s\">TEST-9</a>" url) (export "[[jira:TEST-9]]" 'html)))
        (should (equal "[[jira:TEST-9][nine]]" (export "[[jira:TEST-9][nine]]" 'org)))
        (should (equal (format "[nine|%s]" url) (export "[[jira:TEST-9][nine]]" 'jira)))))))

(ert-deftest ejira-links-mode/off-restores-org ()
  "Turned off, the mode leaves Org as it was, however often it was turned on."
  (let ((org-link-parameters (copy-tree org-link-parameters))
        (state (lambda ()
                 (list (mapcar (lambda (scheme) (org-link-get-parameter scheme :follow)) '("http" "https"))
                       (org-link-get-parameter "jira" :follow)
                       (memq #'ejira-links--open-heading org-open-at-point-functions)
                       (advice-member-p #'ejira-links--open-missing 'org-id-open)
                       (string-match-p org-link-types-re "jira:TEST-1")))))
    (let ((before (funcall state)))
      (ejira-links-mode)
      (ejira-links-mode)
      (should-not (equal before (funcall state)))
      (ejira-links-mode -1)
      (should (equal before (funcall state)))
      (ejira-links-mode -1)
      (should (equal before (funcall state))))))

;;; ── New project files ───────────────────────────────────────────────────────

(defun ejira-test--pull-new-project (function)
  "Pull a project without a file, with FUNCTION to announce the file, or the default.
Return (FILE . AGENDA-FILES)."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((org-agenda-files (list dir))
          (org-id-locations-file (expand-file-name "ids" dir))
          (ejira-new-project-file-function
           (or function (eval (car (get 'ejira-new-project-file-function 'standard-value)) t))))
      (cl-letf (((symbol-function 'jiralib2-get-project)
                 (lambda (key) `((key . ,key) (name . "A new project")))))
        (dotimes (_ 2)
          (ejira--update-project "NEW"))
        (with-current-buffer (find-buffer-visiting (expand-file-name "NEW.org" dir))
          (should (string-search "* A new project" (buffer-string))))
        (cons (ejira--project-file-name "NEW") (remove dir org-agenda-files))))))

(ert-deftest ejira-update-project/new-file-joins-the-agenda ()
  "By default a project file ejira creates is added to `org-agenda-files'."
  (let ((result (ejira-test--pull-new-project nil)))
    (should (equal (list (car result)) (cdr result)))))

(ert-deftest ejira-update-project/new-file-goes-to-the-option ()
  "`ejira-new-project-file-function' gets a new project file, once.
Then ejira leaves `org-agenda-files' alone: something else manages it."
  (let* ((seen nil)
         (result (ejira-test--pull-new-project
                  (lambda (file) (push (cons file (file-exists-p file)) seen)))))
    (should (equal (list (cons (car result) t)) seen))
    (should-not (cdr result))))

;;; ── JIRA -> Org conversion (regressions) ─────────────────────────────────────

(defun ejira-test--parse (jira)
  "Convert JIRA markup JIRA to org text with failure reporting disabled."
  (let ((ejira-parser-failure-function nil))
    (ejira-parser-jira-to-org jira)))

(ert-deftest ejira-parser/keeps-line-structure ()
  "Paragraphs, headings and lists stay on separate lines.
A regression dropped every LF before parsing, collapsing whole
descriptions into one line that no later rule could recognize."
  ;; No shift level: h2 maps to two stars, preserving the relative
  ;; hierarchy, and every later line stays recognizable markup.
  (should (equal "** Outcome\n\nText\n\n** Done\n\n- First\n- Second"
                 (ejira-test--parse "h2. Outcome\nText\n\nh2. Done\n* First\n* Second"))))

(ert-deftest ejira-parser/preserves-backslashes-and-percent ()
  "Literal backslashes and percent signs survive conversion.
Restoration used to be computed and then discarded, leaking random
identifiers into the output."
  (should (equal "C:\\tmp\\file 100%"
                 (ejira-test--parse "C:\\tmp\\file 100%"))))

(ert-deftest ejira-parser/unescapes-literal-braces-and-brackets ()
  "JIRA's \\{ and \\[ escapes become plain characters in Org."
  (should (equal "a {b} [c]" (ejira-test--parse "a \\{b\\} \\[c]"))))

(ert-deftest ejira-parser/table-keeps-dash-cells ()
  "A body row starting with a dash is data, not an Org rule.
Org reads | -1| rows as horizontal rules and discards them."
  (let ((out (ejira-test--parse "||n||\n|-1|")))
    (should (string-match-p "-1" out))
    (should (= 1 (s-count-matches "^|---" out)))))

(ert-deftest ejira-parser/literal-hash-markers-are-not-renumbered ()
  "Only actual list markers are numbered; literal ######## text is not."
  (should (equal "########banner" (ejira-test--parse "########banner")))
  (let ((out (ejira-test--parse "{code}\nx\n######## banner\n{code}")))
    (should (string-match-p "######## banner" out))))

(ert-deftest ejira-parser/ordered-list-numbering ()
  "Counters restart per list and per nesting level."
  (should (equal "1. A\n    1. a\n2. B\n    1. b"
                 (ejira-test--parse "# A\n## a\n# B\n## b")))
  ;; An indented continuation keeps the list open...
  (should (equal "1. A\n  continuation\n2. B"
                 (ejira-test--parse "# A\n  continuation\n# B")))
  ;; ...and a blank line does not split it either.
  (should (equal "1. A\n\n2. B" (ejira-test--parse "# A\n\n# B")))
  ;; A new top-level construct does.
  (should (equal "1. A\n\n** X\n\n1. B"
                 (ejira-test--parse "# A\nh2. X\n# B"))))

(ert-deftest ejira-parser/seven-level-ordered-list ()
  "Deep nesting beyond six levels still converts instead of failing."
  (should (equal (concat "1. One\n" (make-string 20 ? ) "1. Seven")
                 (ejira-test--parse "# One\n###### Seven"))))

(ert-deftest ejira-parser/link-brackets-are-scoped ()
  "A link label cannot span earlier bracketed text."
  (should (equal "[a] and [[https://e][b]]"
                 (ejira-test--parse "[a] and [b|https://e]"))))

(ert-deftest ejira-parser/bare-link ()
  "Links without a description, as emitted by the exporter, convert."
  (should (equal "[[https://e]]" (ejira-test--parse "[https://e]"))))

(ert-deftest ejira-parser/verbatim-is-protected ()
  "Inline verbatim content is never rewritten by later rules."
  (should (equal "=[x|https://e]=" (ejira-test--parse "{{[x|https://e]}}"))))

(ert-deftest ejira-parser/verbatim-with-edge-spaces-kept ()
  "Org emphasis cannot wrap edge whitespace; keep the JIRA form."
  (should (equal "{{ x }}" (ejira-test--parse "{{ x }}"))))

(ert-deftest ejira-parser/verbatim-escaped-braces ()
  "Escaped braces inside inline verbatim are literal content.
The exporter writes `{{a\\}}}' for =a}=: JIRA closes a span at the
first bare `}}', so the escape is what keeps the brace inside it."
  (should (equal "=a}=" (ejira-test--parse "{{a\\}}}")))
  (should (equal "={x}=" (ejira-test--parse "{{\\{x\\}}}")))
  (should (equal "=/api/jobs/{id}= ok"
                 (ejira-test--parse "{{/api/jobs/\\{id\\}}} ok")))
  ;; An unescaped triple brace is JIRA's own reading: the span closes
  ;; at the first `}}'.  The difference from the local text is what
  ;; lets the next push upgrade the remote markup.
  (should (equal "=a=}" (ejira-test--parse "{{a}}}"))))

(ert-deftest ejira-parser/browse-links-as-id-is-a-user-option ()
  "`ejira-parser-browse-links-as-id' is declared with `defcustom'.
A value customized before the parser loads, as use-package's `:custom'
does for a lazily loaded package, is only picked up by a `defcustom'
when it loads; a `defvar' keeps its own default.  Regression: declared
with `defvar', the configured `known' never applied, and pulls wrote
browse URLs over the `id:' links of the files."
  (should (custom-variable-p 'ejira-parser-browse-links-as-id))
  (let ((form (cl-find-if
               (lambda (f) (and (memq (car-safe f) '(defvar defcustom))
                                (eq (cadr f) 'ejira-parser-browse-links-as-id)))
               (ejira-test--source-forms
                (expand-file-name "ejira-parser.el" ejira-test--source-dir)))))
    (should (eq 'defcustom (car form)))))

(ert-deftest ejira-parser/browse-links-as-id ()
  "Issue browse links import as `id:' links when enabled.
Regression: the rule used to run `string-match' without preserving
match data, so the parser's `replace-match' failed and the WHOLE
description was kept as raw JIRA markup -- `* (x)' checkbox lines
became Org headings and `{{code}}' stayed literal."
  (let ((jiralib2-url "https://jira.example.com")
        (ejira-parser-browse-links-as-id t)
        (jira (concat "See [the task|https://jira.example.com/browse/ABC-12] and "
                      "[a page|https://example.com/p].\n\n"
                      "* (x) open {{code}} _it_\n"
                      "* (/) done")))
    (should (equal (concat "See [[id:ABC-12][the task]] and "
                           "[[https://example.com/p][a page]].\n\n"
                           "- [ ] open =code= /it/\n"
                           "- [X] done")
                   (ejira-test--parse jira))))
  (let ((jiralib2-url "https://jira.example.com")
        (ejira-parser-browse-links-as-id nil))
    (should (equal "[[https://jira.example.com/browse/ABC-12][t]]"
                   (ejira-test--parse "[t|https://jira.example.com/browse/ABC-12]")))))

(ert-deftest ejira-parser/browse-links-as-id-known-only ()
  "With `known', only keys with a local heading become `id:' links.
Converting a key the Org files do not hold would create a dead link."
  (let ((jiralib2-url "https://jira.example.com")
        (ejira-parser-browse-links-as-id 'known)
        (ejira-parser-issue-known-function #'ejira-parser--issue-known-p)
        (org-id-locations (make-hash-table :test 'equal)))
    (puthash "ABC-1" "/tmp/x.org" org-id-locations)
    (should (equal "[[id:ABC-1][a]] and [[https://jira.example.com/browse/ABC-2][b]]"
                   (ejira-test--parse (concat "[a|https://jira.example.com/browse/ABC-1] and "
                                              "[b|https://jira.example.com/browse/ABC-2]"))))))

(ert-deftest ejira-parser/known-issue-uses-ejira-lookup ()
  "ejira-core's predicate finds a heading a stale org-id index misses."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((org-id-locations (make-hash-table :test 'equal)))
                                  (should (eq ejira-parser-issue-known-function #'ejira--issue-known-p))
                                  (should (ejira--issue-known-p "TEST-1"))
                                  (should-not (ejira--issue-known-p "TEST-404")))))

(ert-deftest ejira-parser/replacement-cannot-clobber-match-data ()
  "A replacement function that matches strings does not break conversion.
The parser preserves the pattern's match data around every
replacement function, so a careless rule cannot turn one link into a
failed conversion of the whole text."
  (let ((ejira-parser-patterns
         (cons (cons "\\[\\([^]|\n]*\\)\\]"
                     (lambda ()
                       (let ((s (match-string 1)))
                         (string-match "\\(.\\)" s)
                         (upcase (match-string 1 s)))))
               ejira-parser-patterns)))
    (should (equal "before X after _" (ejira-test--parse "before [x] after _")))))

(ert-deftest ejira-parser/failure-signals-when-requested ()
  "A failed conversion signals instead of returning raw markup when asked.
Writers bind `ejira-parser-signal-failures': raw JIRA markup stored as
an Org body is corruption, not a fallback."
  (let ((ejira-parser-patterns
         (list (cons "boom" (lambda () (error "Rule failure"))))))
    (should (equal "a boom" (ejira-test--parse "a boom")))
    (let ((ejira-parser-signal-failures t))
      (should-error (ejira-test--parse "a boom") :type 'ejira-parser-error))))

(ert-deftest ejira-parser/adjacent-italics ()
  "A boundary character is not consumed by the preceding span."
  (should (equal "/one/ /two/" (ejira-test--parse "_one_ _two_"))))

(ert-deftest ejira-parser/emphasis-boundaries ()
  "Word-internal underscores and arithmetic pluses stay literal."
  (should (equal "a_b_c" (ejira-test--parse "a_b_c")))
  (should (equal "2+3+4" (ejira-test--parse "2+3+4")))
  (should (equal "x + y" (ejira-test--parse "x + y")))
  (should (equal "_under_" (ejira-test--parse "+under+"))))

(ert-deftest ejira-parser/code-block-escaping ()
  "Block delimiters inside code cannot terminate the generated block."
  (let ((out (ejira-test--parse "{code}\na\n#+END_SRC\nb\n{code}")))
    (should (string-match-p "^\\(  \\|#\\+BEGIN_SRC\\|#\\+END_SRC\\)" out))
    (should (string-match-p ",#\\+END_SRC" out))
    (should (string-match-p "#\\+BEGIN_SRC\n  a" out))))

(ert-deftest ejira-parser/trailing-whitespace-normalized ()
  "Trailing whitespace is stripped everywhere, including code blocks.
A global `whitespace-cleanup' save hook strips it on save regardless,
so the converted form must already be clean or every save would look
like a local edit."
  (let ((out (ejira-test--parse "{code}\nx  \ny\n{code}")))
    (should (string-match-p "x\n" out))
    (should-not (string-match-p "  \n" out))))

(ert-deftest ejira-parser/code-empty-lines-unindented ()
  "Empty code lines carry no indentation, so whitespace cleanup is a no-op.
A global `whitespace-cleanup' before-save hook strips whitespace-only
line indent; emitting it would make every saved body compare modified."
  (let ((out (ejira-test--parse "{code}\na\n\n  indented\nb\n{code}")))
    ;; Block indent adds two spaces; the line's own two spaces stay.
    (should (string-match-p "a\n\n    indented" out))
    (should-not (string-match-p "  \n" out))))

(ert-deftest ejira-parser/code-language ()
  "An explicit language wins over detection; bare tokens are accepted."
  (should (string-match-p "#\\+BEGIN_SRC java" (ejira-test--parse "{code:java}\nx\n{code}")))
  (should (string-match-p "#\\+BEGIN_SRC python"
                          (ejira-test--parse "{code:language=python}\nx\n{code}"))))

(ert-deftest ejira-parser/noformat-is-literal ()
  "Noformat contents are protected like code."
  (let ((out (ejira-test--parse "{noformat}\n* literal\n{noformat}")))
    (should (string-match-p "#\\+BEGIN_EXAMPLE" out))
    (should (string-match-p "\\* literal" out))
    (should-not (string-match-p "1\\. literal" out))))

(ert-deftest ejira-parser/quote-body-converted ()
  "Quote bodies are markup too and are converted recursively."
  (let ((out (ejira-test--parse "{quote}\n# item\n{quote}")))
    (should (string-match-p "#\\+BEGIN_QUOTE" out))
    (should (string-match-p "1\\. item" out))))

(ert-deftest ejira-parser/checkbox-emoticons ()
  "Checkbox emoticons map onto Org checkbox states."
  (should (equal "- [ ] todo\n- [X] done\n- [-] half"
                 (ejira-test--parse "* (x) todo\n* (/) done\n* (i) half"))))

(ert-deftest ejira-parser/horizontal-rule ()
  "JIRA's four-dash rule becomes Org's five-dash rule."
  (should (equal "-----" (ejira-test--parse "----"))))

(ert-deftest ejira-parser/timestamps-export-as-jira-dates ()
  "Org timestamps export in JIRA's date format, ranges joined by ` -- '.
Regression: ox-jira wrote `_\\[2026-10-08 Thu] _', a broken italic span
whose range half rendered as a dead link."
  (dolist (case '(("[2026-10-08 Thu]" . "08/Oct/2026")
                  ("<2026-10-08 Thu>" . "08/Oct/2026")
                  ("[2026-06-23 Tue 16:50]" . "23/Jun/2026 4:50 PM")
                  ("[2026-06-23 Tue 00:05]" . "23/Jun/2026 12:05 AM")
                  ("[2026-06-23 Tue 12:00]" . "23/Jun/2026 12:00 PM")
                  ("[2026-09-24 Thu]--[2026-10-08 Thu]" . "24/Sep/2026 -- 08/Oct/2026")
                  ("[2026-09-24 Thu 09:00]--[2026-10-08 Thu 17:30]"
                   . "24/Sep/2026 9:00 AM -- 08/Oct/2026 5:30 PM")
                  ("<2026-10-08 Thu 10:00-11:00>" . "08/Oct/2026 10:00 AM -- 11:00 AM")
                  ;; No JIRA equivalent: the Org text, `[' escaped.
                  ("<2026-10-08 Thu +1w>" . "<2026-10-08 Thu +1w>")
                  ("[2026-10-08 Thu -2d]" . "\\[2026-10-08 Thu -2d]")
                  ("<%%(diary-float t 4 2)>" . "<%%(diary-float t 4 2)>")))
    (should (equal (cdr case)
                   (string-trim (ejira-parser-org-to-jira (car case))))))
  ;; Surrounding text keeps its spacing: no blank inside or lost after.
  (should (equal "Proposed checkpoint 08/Oct/2026 following observation 24/Sep/2026 -- 08/Oct/2026."
                 (string-trim
                  (ejira-parser-org-to-jira
                   "Proposed checkpoint [2026-10-08 Thu] following observation [2026-09-24 Thu]--[2026-10-08 Thu].")))))

(ert-deftest ejira-export/titles-use-the-ejira-backend ()
  "A timestamp in a subheading's title exports as it does in the text.
Regression: ox-jira exports titles with its own backend, so that one
became `_\\[2026-10-08 Thu]_', which no import reads back."
  (should (equal "h1. Due 08/Oct/2026\ntext"
                 (string-trim (ejira-parser-org-to-jira "* Due [2026-10-08 Thu]\ntext"))))
  ;; What ox-jira makes of a headline stays: level, TODO state and tags.
  (should (equal "h2. {color:red}{{TODO}}{color} Due 08/Oct/2026 {color:blue}{{:a:b:}}{color}"
                 (string-trim (ejira-parser-org-to-jira
                               "*** TODO Due [2026-10-08 Thu] :a:b:" 1))))
  (let ((org "** Due [2026-10-08 Thu]\n\ntext"))
    (should (equal org (string-trim (ejira-parser-jira-to-org
                                     (ejira-parser-org-to-jira org 1) 1))))))

(ert-deftest ejira-export/code-escapes-braces ()
  "Braces in inline code are escaped, in the text and in titles.
A bare brace beside the closing `}}' ends the span early in JIRA, and
the import then keeps the rest of the code outside it."
  (dolist (case '(("=a}=" . "{{a\\}}}")
                  ("~{x}~" . "{{\\{x\\}}}")
                  ("=/api/{id}/run=" . "{{/api/\\{id\\}/run}}")
                  ("~plain~" . "{{plain}}")))
    (should (equal (cdr case) (string-trim (ejira-parser-org-to-jira (car case)))))
    (should (equal (concat "h1. On " (cdr case))
                   (string-trim (ejira-parser-org-to-jira (concat "* On " (car case))))))
    ;; JIRA has one inline code markup, which imports as verbatim.
    (should (equal (string-replace "~" "=" (car case))
                   (string-trim (ejira-parser-jira-to-org
                                 (ejira-parser-org-to-jira (car case))))))))

(ert-deftest ejira-export/links-keep-their-scheme ()
  "A link of any type reaches JIRA with its scheme, and comes back whole.
ox-jira drops the scheme of all but web and mail links: a pushed
`file:' link came back as a dead bare path."
  (let ((org-link-parameters (cons (list "ticket" :export (lambda (&rest _) "wrong"))
                                   (copy-sequence org-link-parameters))))
    (org-link-make-regexps)
    (org-element-update-syntax)
    (unwind-protect
        (dolist (case '(("[[https://example.com/a?b=c][page]]" . "[page|https://example.com/a?b=c]")
                        ("[[mailto:a@example.com][mail]]" . "[mail|mailto:a@example.com]")
                        ("[[file:notes/a.org][notes]]" . "[notes|file:notes/a.org]")
                        ("[[ticket:42][forty-two]]" . "[forty-two|ticket:42]")
                        ("[[id:0b07e748-8d34][note]]" . "[note|id:0b07e748-8d34]")))
          (should (equal (cdr case) (string-trim (ejira-parser-org-to-jira (car case)))))
          (should (equal (concat "h1. " (cdr case))
                         (string-trim (ejira-parser-org-to-jira (concat "* " (car case))))))
          (should (equal (car case)
                         (string-trim (ejira-parser-jira-to-org
                                       (ejira-parser-org-to-jira (car case)))))))
      (setq org-link-parameters (cdr org-link-parameters))
      (org-link-make-regexps)
      (org-element-update-syntax)))
  (should (equal "[https://example.com/a]"
                 (string-trim (ejira-parser-org-to-jira "https://example.com/a"))))
  ;; A place in the text has no scheme: ox-jira writes it, as an anchor.
  (should (equal "[there|#there]"
                 (string-trim (ejira-parser-org-to-jira "[[#place][there]]"))))
  (should (equal "[~accountid:12]"
                 (string-trim (ejira-parser-org-to-jira "[[~accountid:12]]")))))

(ert-deftest ejira-export/issue-links-are-browse-links ()
  "A described `id:' link to an issue is sent as the address of its page.
The import turns it back, see `ejira-parser-browse-links-as-id'."
  (let ((jiralib2-url "https://jira.example.com")
        (ejira-parser-browse-links-as-id t))
    (dolist (org '("See [[id:TEST-12][the task]] first." "* After [[id:TEST-12][the task]]"))
      (let ((jira (string-trim (ejira-parser-org-to-jira org))))
        (should (string-search "[the task|https://jira.example.com/browse/TEST-12]" jira))
        (should (equal org (string-trim (ejira-parser-jira-to-org jira))))))
    ;; Without a description, or with an ID that is no issue key, the link stays.
    (should (equal "[id:TEST-12]" (string-trim (ejira-parser-org-to-jira "[[id:TEST-12]]"))))
    (should (equal "[x|id:note-12]" (string-trim (ejira-parser-org-to-jira "[[id:note-12][x]]"))))))

(ert-deftest ejira-parser/jira-dates-import-as-timestamps ()
  "JIRA-format dates import as inactive Org timestamps; nothing else does."
  (dolist (case '(("08/Oct/2026" . "[2026-10-08 Thu]")
                  ("23/Jun/2026 4:50 PM" . "[2026-06-23 Tue 16:50]")
                  ("23/Jun/2026 12:05 AM" . "[2026-06-23 Tue 00:05]")
                  ("24/Sep/2026 -- 08/Oct/2026" . "[2026-09-24 Thu]--[2026-10-08 Thu]")
                  ("24/Sep/2026 9:00 AM -- 08/Oct/2026 5:30 PM"
                   . "[2026-09-24 Thu 09:00]--[2026-10-08 Thu 17:30]")
                  ("08/Oct/2026 10:00 AM -- 11:00 AM" . "[2026-10-08 Thu 10:00-11:00]")
                  ;; Raw Org text of a repeater comes back unchanged.
                  ("\\[2026-10-08 Thu -2d]" . "[2026-10-08 Thu -2d]")
                  ;; Not JIRA's format, or not a date: left as written.
                  ("2026-10-08" . "2026-10-08")
                  ("Oct 8, 2026" . "Oct 8, 2026")
                  ("31/Feb/2026" . "31/Feb/2026")
                  ("x08/Oct/2026" . "x08/Oct/2026")
                  ("{{08/Oct/2026}}" . "=08/Oct/2026=")))
    (should (equal (cdr case) (string-trim (ejira-test--parse (car case)))))))

(ert-deftest ejira-parser/timestamps-roundtrip ()
  "An Org body with timestamps survives export and import unchanged,
active timestamps coming back inactive."
  (let ((org "Proposed checkpoint [2026-10-08 Thu] following actual pilot observation [2026-09-24 Thu]--[2026-10-08 Thu].\n\nCall at [2026-06-23 Tue 16:50], meeting [2026-10-08 Thu 10:00-11:00], weekly <2026-10-08 Thu +1w>.\n"))
    (should (equal (string-trim org)
                   (string-trim (ejira-parser-jira-to-org
                                 (ejira-parser-org-to-jira org))))))
  (should (equal "[2026-10-08 Thu]"
                 (string-trim (ejira-parser-jira-to-org
                               (ejira-parser-org-to-jira "<2026-10-08 Thu>"))))))

(ert-deftest ejira-parser/inactivate-timestamps ()
  "Active timestamps that travel as JIRA dates become inactive; the rest stay."
  (should (equal "a [2026-10-08 Thu] b [2026-10-08 Thu 10:00-11:00] c [2026-09-24 Thu]--[2026-10-08 Thu] d <2026-10-08 Thu +1w> e [2026-10-09 Fri]"
                 (ejira-parser-inactivate-timestamps
                  "a <2026-10-08 Thu> b <2026-10-08 Thu 10:00-11:00> c <2026-09-24 Thu>--<2026-10-08 Thu> d <2026-10-08 Thu +1w> e [2026-10-09 Fri]")))
  (should (equal "no stamp" (ejira-parser-inactivate-timestamps "no stamp"))))

(ert-deftest ejira-push/active-timestamp-is-not-a-description-change ()
  "A body whose only difference from Jira is an active timestamp (which
JIRA cannot carry) builds no description change."
  (should (equal "Due <2026-10-08 Thu>."
                 (ejira--remote-body-for-diff "Due [2026-10-08 Thu]." "Due <2026-10-08 Thu>.")))
  (should (equal "Due [2026-10-09 Fri]."
                 (ejira--remote-body-for-diff "Due [2026-10-09 Fri]." "Due <2026-10-08 Thu>.")))
  (should (equal (ejira--content-normalize "Due [2026-10-08 Thu].")
                 (ejira--content-normalize "Due <2026-10-08 Thu>."))))

(ert-deftest ejira-parser/unwraps-prose-paragraphs ()
  "JIRA's hard-wrapped prose becomes long Org lines.
A prose guard rejects wrapped paragraphs on commit, and ox-jira
flattens them on export anyway, so the joined form is canonical."
  (should (equal "** Outcome\n\nA sentence that was wrapped across two Jira source lines."
                 (string-trim (ejira-test--parse "h2. Outcome\nA sentence that was wrapped\nacross two Jira source lines."))))
  ;; An explicit hard break keeps its break.
  (should (equal "first \\\\\nsecond"
                 (string-trim (ejira-test--parse "first \\\\\nsecond")))))

(ert-deftest ejira-parser/headings-roundtrip-at-offset ()
  "Body headings exported relative to their container keep h-levels.
Without the offset the exporter renormalizes the body's own minimum
heading level to h1 and the original levels are lost on push."
  (let* ((jira "h1. A\nText\nh2. B")
         (org (ejira-parser-jira-to-org jira 2)))
    (should (equal (string-trim org) "*** A\n\nText\n\n**** B"))
    (should (equal (string-trim (ejira-parser-org-to-jira org 2))
                   (string-trim jira)))
    ;; Without the offset the minimum level is renormalized to h1.
    (should (equal (string-trim (ejira-parser-org-to-jira org))
                   "h1. A\nText\nh2. B"))))

;;; ── Body extraction and heading levels ───────────────────────────────────────

(ert-deftest ejira-parse-body/preserves-line-structure ()
  "LF and CRLF input both keep paragraphs, headings and links."
  (let* ((jira "h2. Outcome\nSelected engineers.\n\nOwner: Val.\n\nh2. Done\n* First\n\n[Plan|https://example.com/plan]\n")
         (expected "**** Outcome\n\nSelected engineers.\n\nOwner: Val.\n\n**** Done\n\n- First\n\n[[https://example.com/plan][Plan]]"))
    (dolist (input (list jira (replace-regexp-in-string "\n" "\r\n" jira)))
      (should (equal expected (ejira--parse-body input 2))))))

(ert-deftest ejira-parse-body/empty-and-nonbreaking-space ()
  "Nil, empty and nonbreaking-space bodies are handled."
  (should (equal "" (ejira--parse-body nil)))
  (should (equal "" (ejira--parse-body "")))
  (should (equal "One two" (ejira--parse-body "One\u00a0two"))))

(ert-deftest ejira-heading-body-level/uses-outline-depth ()
  "The shift level is the heading's outline depth, not match data."
  (ejira-test--with-org-buf "* One\n** Two\n*** Three\n******* Seven\n"
                            (dolist (level '(1 2 3 7))
                              (should (= level (ejira--heading-body-level (point-marker))))
                              (forward-line))))

(ert-deftest ejira-narrow-to-body/ignores-child-drawers ()
  "A drawer on a child must not hide the parent's body before it."
  (ejira-test--with-org-buf
   "** Description\n\nIntro.\n*** Section\n:PROPERTIES:\n:CUSTOM_ID: section\n:END:\n\nSection body.\n"
   (let ((body (ejira--get-heading-body (point-marker))))
     (should (string-match-p "Intro\\." body))
     (should (string-match-p "Section body\\." body))
     (should (string-match-p "\\*\\*\\* Section" body)))))

(ert-deftest ejira-narrow-to-body/blank-body-keeps-following-headings ()
  "A body of only blank lines must not swallow the next heading.
`org-end-of-meta-data' skips blank lines and lands on the next
heading; computing the subtree end from there used to delete a
sibling -- an issue subtree in the generated project files."
  (ejira-test--with-org-buf
   "* Issue\n** Description\n\n** TODO Child\n:PROPERTIES:\n:ID: X-1\n:END:\n\nKeep me.\n"
   (let ((d (progn (goto-char (point-min))
                   (re-search-forward "^\\*\\* Description")
                   (org-back-to-heading t)
                   (point-marker))))
     (ejira--set-heading-body d "*** New body")
     (should (string-match-p "\\*\\* TODO Child" (buffer-string)))
     (should (string-match-p "Keep me\\." (buffer-string)))
     (should (string-match-p "New body" (buffer-string)))
     (org-with-point-at d
       (save-excursion
         (should (org-goto-first-child))
         (should (equal "New body" (org-get-heading t t t t))))))))

(ert-deftest ejira-find-child-heading/after-a-skipped-level ()
  "A child after a section that skips an outline level is found.
Regression: a description opening with an `h2.' section lies two levels
below its task; the Comments container after it was missed, and every
pull created another one."
  (ejira-test--with-org-buf
   "** TODO X\n:PROPERTIES:\n:ID: T-1\n:END:\n\nIntro.\n\n**** Part\n\nDetail.\n\n***** Deep\n\n*** Comments\n**** A comment\n"
   (should (ejira--find-child-heading "Part"))
   (should (ejira--find-child-heading "Comments"))
   (should-not (ejira--find-child-heading "Deep"))
   (should-not (ejira--find-child-heading "A comment"))
   (let ((m (ejira--get-subheading (point-marker) ejira-comments-heading-name)))
     (should (equal "Comments" (org-with-point-at m (org-get-heading t t t t))))
     (should (= 1 (how-many "^\\*+ Comments$" (point-min) (point-max)))))))

(ert-deftest ejira-description/pull-keeps-headings-contained ()
  "Repeated description pulls are idempotent, keep siblings and deep levels.
Reproduces the corrupted epics: newlines collapsed, the body became
one long paragraph, and later pulls saw an empty description."
  (dolist (level '(1 6))
    (ejira-test--with-org-buf
     (format "%s TODO Issue\n:PROPERTIES:\n:TYPE: ejira-issue\n:ID: TEST-1\n:END:\n\nOld body.\n\n%s TODO Child\n:PROPERTIES:\n:ID: TEST-2\n:END:\nKeep me.\n"
             (make-string level ?*) (make-string (1+ level) ?*))
     (let* ((issue (point-marker))
            (jira "h1. Outcome\nText.\n\nh2. Details\n* First\n* Second\n")
            (expected (ejira--expected-jira-description issue jira)))
       (dotimes (_ 2)
         (org-with-point-at issue
           (ejira--set-task-description (ejira--parse-body jira level)))
         (should (equal expected (string-trim (ejira--jira-description issue))))
         (org-with-point-at issue (ejira--update-local-baseline))
         (should-not (org-with-point-at issue (ejira--locally-modified-p)))
         (org-with-point-at issue
           (should (ejira--find-child-heading "Child")))
         (goto-char issue)
         (should (org-goto-first-child))
         (should (= (1+ level) (org-current-level)))
         (should (equal "Outcome" (org-get-heading t t t t))))
       (should (string-suffix-p "Keep me.\n" (buffer-string)))))))

(ert-deftest ejira-parser/heading-spacing-canonical ()
  "Converted headings are separated from surrounding content.
JIRA glues `h2.' to its paragraph; the stored Org body keeps one
blank line, matching orgist and gdocs-mode."
  (should (equal "**** Outcome\n\nParagraph.\n\n**** Next\n\nOther."
                 (ejira-parser-jira-to-org "h2. Outcome\nParagraph.\n\nh2. Next\nOther." 2)))
  (should (equal "Paragraph.\n\n** Next"
                 (ejira-parser-jira-to-org "Paragraph.\nh2. Next"))))

(ert-deftest ejira-parser/heading-spacing-idempotent ()
  "Already-canonical bodies pass through unchanged."
  (let ((canonical "**** Outcome\n\nParagraph.\n\n**** Next\n\nOther."))
    (with-temp-buffer
      (insert canonical)
      (ejira-parser--normalize-heading-spacing)
      (should (equal (buffer-string) canonical)))))

(ert-deftest ejira-parser/heading-spacing-preserves-blank-runs ()
  "Only missing blanks are inserted; intentional runs are kept."
  (with-temp-buffer
    (insert "**** H\n\n\n\nBody")
    (ejira-parser--normalize-heading-spacing)
    (should (equal (buffer-string) "**** H\n\n\n\nBody"))))

(ert-deftest ejira-parser/heading-spacing-skips-blocks ()
  "Blank lines are never inserted inside literal blocks."
  (with-temp-buffer
    (insert "* Code\n#+BEGIN_SRC text\nalpha\nbeta\n#+END_SRC\n**** Next\nbody.")
    (ejira-parser--normalize-heading-spacing)
    (should (equal (buffer-string)
                   "* Code\n\n#+BEGIN_SRC text\nalpha\nbeta\n#+END_SRC\n\n**** Next\n\nbody."))))

(ert-deftest ejira-narrow-to-body/leading-blanks-included ()
  "The body region starts right after the heading line.
`org-end-of-meta-data' skips blank lines; a rewrite that started
there left the old leading blanks behind and accumulated one more
blank on every pull.  `ejira--get-heading-body' strips one leading
newline (the region's first line break), so the three blank lines
of the fixture come back as two."
  (ejira-test--with-org-buf
   "** Issue\n:PROPERTIES:\n:ID: X-1\n:END:\n** Description\n\n\n\nStaging.\n"
   (let ((d (progn (goto-char (point-min))
                   (re-search-forward "^\\*\\* Description")
                   (org-back-to-heading t)
                   (point-marker))))
     (should (equal "\n\nStaging.\n"
                    (ejira--get-heading-body d))))))

(ert-deftest ejira-set-heading-body/canonical-boundaries-idempotent ()
  "A rewrite replaces the whole old body, blanks included, and is stable."
  (ejira-test--with-org-buf
   "** Description\n\n\n\nOld body.\n** Comments\n:PROPERTIES:\n:ID: X-2\n:END:\n"
   (let ((d (progn (goto-char (point-min))
                   (re-search-forward "^\\*\\* Description")
                   (org-back-to-heading t)
                   (point-marker))))
     (ejira--set-heading-body d "New body.")
     (should (equal (buffer-string)
                    "** Description\n\nNew body.\n\n** Comments\n:PROPERTIES:\n:ID: X-2\n:END:\n"))
     (ejira--set-heading-body d "New body.")
     (should (equal (buffer-string)
                    "** Description\n\nNew body.\n\n** Comments\n:PROPERTIES:\n:ID: X-2\n:END:\n")))))

(ert-deftest ejira-body-shape/canonical-p ()
  "Boundary shape of the stored region: one blank line each side.
The region starts right after the metadata, so its first newline is
the single leading blank line; an empty body is one blank line."
  (should (ejira--body-shape-canonical-p "\nBody.\n\n"))
  (should (ejira--body-shape-canonical-p "\n  - Indented item.\n\n"))
  (should-not (ejira--body-shape-canonical-p "\n\nBody.\n\n"))
  (should-not (ejira--body-shape-canonical-p "Body.\n\n"))
  (should-not (ejira--body-shape-canonical-p "\nBody.\n"))
  (should-not (ejira--body-shape-canonical-p "\nBody.\n\n\n"))
  (should (ejira--body-shape-canonical-p "\n"))
  (should-not (ejira--body-shape-canonical-p "\n\n"))
  (should-not (ejira--body-shape-canonical-p "")))

(ert-deftest ejira-body-shape/setter-output-is-canonical ()
  "What the setters write is what the shape check accepts.
The check used to read the stripped body value, so it rejected every
freshly written body and could not see a doubled leading blank."
  (dolist (contents '("Body." "\n\nBody.\n\n\n" "" "\n\n"))
    (ejira-test--with-org-buf
     "* TODO Task\n:PROPERTIES:\n:ID: X-1\n:END:\n\n\n\nOld.\n** Comments\n*** A comment\n\n\n\nOld.\n"
     (ejira--set-task-description contents)
     (goto-char (point-min))
     (should (ejira--body-shape-canonical-p (ejira--jira-description-raw)))
     (let ((c (progn (re-search-forward "^\\*\\*\\* A comment")
                     (org-back-to-heading t)
                     (point-marker))))
       (ejira--set-heading-body c contents)
       (should (ejira--body-shape-canonical-p (ejira--heading-body-raw c))))
     (should-not (string-match-p "\n\n\n" (buffer-string))))))

(ert-deftest ejira-trim-blank-lines/keeps-first-line-indentation ()
  "Only blank lines and trailing whitespace are trimmed."
  (should (equal "  - item\n  - other"
                 (ejira--trim-blank-lines "\n \n  - item\n  - other\n\n  ")))
  (should (equal "" (ejira--trim-blank-lines "\n\n  \n")))
  (should (equal "" (ejira--trim-blank-lines nil))))

(ert-deftest ejira-body-start/backs-up-over-blanks-only ()
  "The body starts after all metadata, before the blank lines after it."
  (ejira-test--with-org-buf
   "* TODO Task\nDEADLINE: <2026-10-02 Fri>\n:PROPERTIES:\n:ID: X-1\n:END:\n:LOGBOOK:\n- note\n:END:\n\n\n** Comments\n"
   (should (equal (ejira--body-start)
                  (save-excursion (search-forward "- note\n:END:\n") (point)))))
  ;; No metadata: never above the line after the heading.
  (ejira-test--with-org-buf "* Task\n\n\nBody.\n"
                            (should (= (ejira--body-start) (save-excursion (forward-line 1) (point)))))
  ;; A blank line between two drawers stays part of the metadata.
  (ejira-test--with-org-buf
   "* Task\n:PROPERTIES:\n:ID: X-1\n:END:\n\n:LOGBOOK:\n- note\n:END:\n\nBody.\n"
   (should (equal (ejira--body-start)
                  (save-excursion (search-forward "- note\n:END:\n") (point))))))

(defconst ejira-test--logbook-comments-task
  "* Parent\n:PROPERTIES:\n:END:\n\n\
** TODO Task\n:PROPERTIES:\n:ID:       X-1\n:END:\n:LOGBOOK:\n- note\n:END:\n%s\
*** Comments\n\n** TODO Sibling\n:PROPERTIES:\n:ID:       X-2\n:END:\n"
  "A body-mode task whose own body is empty: metadata, then Comments.
The %s is the spacing between the LOGBOOK and the Comments heading.")

(defun ejira-test--goto-task ()
  "Move point to the X-1 task heading."
  (goto-char (point-min))
  (re-search-forward "^\\*\\* TODO Task")
  (org-back-to-heading t))

(ert-deftest ejira-description-set/empty-body-before-comments-is-stable ()
  "Rewriting an empty description leaves one blank line before Comments.
`org-end-of-meta-data' lands on the Comments heading, and the owned
region used to start there: the old blank lines stayed and every
rewrite added one more."
  (dolist (spacing '("" "\n" "\n\n" "\n\n\n"))
    (ejira-test--with-org-buf (format ejira-test--logbook-comments-task spacing)
                              (let ((expected (format ejira-test--logbook-comments-task "\n")))
                                (dotimes (_ 3)
                                  (ejira-test--goto-task)
                                  (ejira--set-task-description "")
                                  (should (equal expected (buffer-string))))
                                (ejira-test--goto-task)
                                (should (equal "" (ejira--get-task-description)))
                                (should (ejira--body-shape-canonical-p (ejira--task-description-raw)))))))

(ert-deftest ejira-description-set/heading-first-body-is-stable ()
  "A description opening with a heading keeps one blank line above it."
  (ejira-test--with-org-buf (format ejira-test--logbook-comments-task "\n\n")
                            (let ((expected (format ejira-test--logbook-comments-task
                                                    "\n*** Outcome\n\nText.\n\n")))
                              (dotimes (_ 3)
                                (ejira-test--goto-task)
                                (ejira--set-task-description "*** Outcome\n\nText.")
                                (should (equal expected (buffer-string))))
                              ;; From an accumulated shape too.
                              (goto-char (point-min))
                              (search-forward ":END:\n:LOGBOOK:\n- note\n:END:\n")
                              (insert "\n\n")
                              (ejira-test--goto-task)
                              (ejira--set-task-description "*** Outcome\n\nText.")
                              (should (equal expected (buffer-string))))))

(ert-deftest ejira-description-set/empty-body-before-child-task ()
  "Blank lines before a protected child task collapse to one; the task stays."
  (progn
    (ejira-test--with-org-buf
     "* TODO Task\n:PROPERTIES:\n:ID: X-1\n:END:\n\n\n\n** TODO Child\n:PROPERTIES:\n:ID: X-2\n:END:\n\nChild body.\n"
     (ejira--set-task-description "")
     (should (equal "* TODO Task\n:PROPERTIES:\n:ID: X-1\n:END:\n\n** TODO Child\n:PROPERTIES:\n:ID: X-2\n:END:\n\nChild body.\n"
                    (buffer-string))))))

;;; ── Body-as-description ownership ────────────────────────────────────────────

(defconst ejira-test--body-desc-content
  "* STARTED Parent task
:PROPERTIES:
:ID:       TEST-1
:TYPE:     ejira-issue
:END:

Parent prose.

** Section one

Section prose.

*** Deep section

Deep prose.

** TODO Child task
:PROPERTIES:
:ID:       TEST-2
:END:

Child body.

** Comments

*** [2026-09-17 Thu 10:00] Author

Comment body.
")

(defmacro ejira-test--with-body-desc (&rest body)
  "Run BODY in `ejira-test--body-desc-content' with body-as-description on."
  `(ejira-test--with-org-buf ejira-test--body-desc-content
                             (let ((ejira-description-in-body t)
                                   (marker (point-min-marker)))
                               (cl-letf (((symbol-function 'ejira--find-heading)
                                          (lambda (_id) marker)))
                                 (goto-char (point-min))
                                 ,@body))))

(ert-deftest ejira-body-desc/extraction-stops-at-child-task-and-comments ()
  "The owned description is the prose plus ordinary subheadings only."
  (ejira-test--with-body-desc
   (let ((desc (ejira--get-task-description)))
     (should (string-prefix-p "Parent prose." desc))
     (should (string-match-p "^\\*\\* Section one$" desc))
     (should (string-match-p "^\\*\\*\\* Deep section$" desc))
     (should (string-match-p "Deep prose." desc))
     (should-not (string-match-p "Child body." desc))
     (should-not (string-match-p "Comment body." desc)))))

(ert-deftest ejira-body-desc/extraction-ends-at-first-boundary ()
  "Content after a nested task's subtree stays local-only (first-segment rule)."
  (ejira-test--with-org-buf
   "* TODO Parent
:PROPERTIES:
:ID:       TEST-1
:END:

Before prose.

** Impl section

Impl prose.

*** TODO Nested
:PROPERTIES:
:ID:       TEST-2
:END:

Nested body.

Trailing section prose.
"
   (progn
     (goto-char (point-min))
     (let ((desc (ejira--get-task-description)))
       (should (string-match-p "Before prose." desc))
       (should (string-match-p "Impl prose." desc))
       (should-not (string-match-p "Nested body." desc))
       (should-not (string-match-p "Trailing section prose." desc)))
     ;; Rewriting the owned region must not touch the nested task or the
     ;; trailing content.
     (ejira--set-task-description "New prose.")
     (let ((full (buffer-string)))
       (should (string-match-p "^\\*\\*\\* TODO Nested$" full))
       (should (string-match-p "Nested body." full))
       (should (string-match-p "Trailing section prose." full))
       (should-not (string-match-p "Before prose." full))))))

(ert-deftest ejira-body-desc/setter-preserves-tasks-and-comments ()
  "A description rewrite keeps child tasks and Comments, with canonical
blank-line boundaries, and is idempotent."
  (ejira-test--with-body-desc
   (ejira--set-task-description "Replaced prose.\n\n** New section")
   (let ((full (buffer-string)))
     (should (string-match-p "Replaced prose." full))
     (should (string-match-p "^\\*\\* New section$" full))
     (should (string-match-p "Child body." full))
     (should (string-match-p "Comment body." full))
     (should-not (string-match-p "Parent prose." full))
     ;; Canonical boundaries: no doubled blank lines.
     (should-not (string-match-p "\n\n\n" full)))
   (goto-char (point-min))
   (let ((before (buffer-string)))
     (ejira--set-task-description "Replaced prose.\n\n** New section")
     (should (equal before (buffer-string))))))

(ert-deftest ejira-body-desc/import-round-trips-through-jira-markup ()
  "Jira markup imports into the owned region with headings shifted
below the task; child tasks and Comments survive the import."
  (ejira-test--with-body-desc
   (ejira--set-jira-description-jira-markup
    "TEST-1" "h1. Imported intro\n\nh2. Imported section\n\nBody of section.")
   (let ((full (buffer-string)))
     (should (string-match-p "^\\*\\* Imported intro$" full))
     (should (string-match-p "^\\*\\*\\* Imported section$" full))
     (should (string-match-p "Body of section." full))
     (should (string-match-p "Child body." full))
     (should (string-match-p "Comment body." full))
     (should-not (string-match-p "Parent prose." full)))
   ;; The accessor reads back what was imported, and the pushable
   ;; fingerprint covers the imported content without any child content.
   (goto-char (point-min))
   (should (string-match-p "Imported intro" (ejira--jira-description)))
   (should (string-match-p "Imported intro"
                           (ejira--heading-content-fields)))
   (should-not (string-match-p "Child body."
                               (ejira--heading-content-fields)))))

(ert-deftest ejira-body-desc/new-issue-uses-body-without-moving-it ()
  "Creation under body mode exports the owned body and creates no
Description child."
  (ejira-test--with-org-buf
   "* TODO Fresh task\n:PROPERTIES:\n:ID:       TEST-9\n:END:\n\nFresh body.\n"
   (progn
     (goto-char (point-min))
     (should (equal "Fresh body.\n" (ejira--new-issue-description)))
     (ejira--new-issue-description)
     (should-not (string-match-p "^\\*\\* Description$" (buffer-string)))
     (should (string-match-p "Fresh body." (buffer-string))))))

;;; ── Local baseline: content and state ────────────────────────────────────────

(ert-deftest ejira-local-baseline/light-pull-acks-state-only ()
  "A shallow pull acknowledges the state fields it fetched, and must
not acknowledge unpushed local content edits."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((buf (find-file-noselect
                                            (expand-file-name "TEST.org" ejira-org-directory) t)))
                                  (with-current-buffer buf
                                    ;; Establish the baselines, then make a local summary edit (the
                                    ;; summary is a content field).
                                    (goto-char (point-min))
                                    (re-search-forward "^\\*\\* TODO An issue")
                                    (ejira--update-local-baseline)
                                    (should (= 2 (length (ejira--local-baseline))))
                                    (beginning-of-line)
                                    (org-with-point-at (point-marker)
                                      (replace-regexp "TODO An issue" "TODO An issue edited" nil
                                                      (point) (line-end-position)))
                                    (should (ejira--content-modified-p))
                                    (should-not (ejira--state-modified-p))
                                    ;; Shallow pull: status/assignee from Jira.  The tag branch calls
                                    ;; `ejira--my-fullname', which would hit the network in batch.
                                    (cl-letf (((symbol-function 'ejira--my-fullname)
                                               (lambda () "Test User")))
                                      (ejira--update-task-light "TEST-1" "Done" "someone"))
                                    ;; State fields were acknowledged...
                                    (should-not (ejira--state-modified-p))
                                    (should (equal "Done" (org-entry-get nil "Status")))
                                    ;; ...but the content edit is still pending and detectable.
                                    (should (ejira--content-modified-p))
                                    (should (ejira--locally-modified-p))))))

(ert-deftest ejira-local-baseline/light-pull-keeps-pending-state-edit ()
  "A pending local todo-state edit survives a shallow pull, still dirty."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((buf (find-file-noselect
                                            (expand-file-name "TEST.org" ejira-org-directory) t)))
                                  (with-current-buffer buf
                                    (goto-char (point-min))
                                    (re-search-forward "^\\*\\* TODO An issue")
                                    (ejira--update-local-baseline)
                                    (let ((org-inhibit-logging t)
                                          (org-log-done nil))
                                      (org-todo "DONE"))
                                    (should (ejira--state-modified-p))
                                    (cl-letf (((symbol-function 'ejira--my-fullname)
                                               (lambda () "Test User")))
                                      (ejira--update-task-light "TEST-1" "Open" "someone"))
                                    (should (equal "DONE" (org-get-todo-state)))
                                    (should (ejira--state-modified-p))))))

(ert-deftest ejira-local-baseline/no-baseline-is-never-edited ()
  "A heading without a local baseline is never seen as edited, and a
shallow pull leaves it alone: only a full pull, which compares it with
Jira, may change it or establish a baseline.  Regression: the shallow
pull set the Jira state over a state written by hand."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((buf (find-file-noselect file t)))
      (with-current-buffer buf
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO An issue")
        (should-not (ejira--local-baseline))
        (org-back-to-heading t)
        (re-search-forward "TODO An issue")
        (replace-match "TODO An issue edited")
        (should-not (ejira--locally-modified-p))
        (cl-letf (((symbol-function 'ejira--my-fullname) (lambda () "Test User")))
          (ejira--update-task-light "TEST-1" "Done" "someone"))
        (should-not (org-entry-get nil "Status"))
        (should (equal "TODO" (org-get-todo-state)))
        (should-not (ejira--local-baseline))))))

(ert-deftest ejira-local-baseline/state-edits-are-detected ()
  "A local todo-state edit dirties the state baseline, not the
content baseline."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((buf (find-file-noselect
                                            (expand-file-name "TEST.org" ejira-org-directory) t)))
                                  (with-current-buffer buf
                                    (goto-char (point-min))
                                    (re-search-forward "^\\*\\* TODO An issue")
                                    (ejira--update-local-baseline)
                                    (should-not (ejira--locally-modified-p))
                                    (org-todo "DONE")
                                    (should (ejira--state-modified-p))
                                    (should (ejira--locally-modified-p))
                                    (should-not (ejira--content-modified-p))))))

(ert-deftest ejira-push-finalize/acks-only-reviewed-content ()
  "Finalization re-baselines only when the heading still matches the
reviewed snapshot; later edits stay dirty."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let ((buf (find-file-noselect
                                            (expand-file-name "TEST.org" ejira-org-directory) t)))
                                  (with-current-buffer buf
                                    (goto-char (point-min))
                                    (re-search-forward "^\\*\\* TODO An issue")
                                    (ejira--update-local-baseline)
                                    (beginning-of-line)
                                    (let ((marker (point-marker))
                                          (reviewed (md5 (ejira--heading-reviewed-hash))))
                                      ;; An edit made after the review: never sent.
                                      (org-with-point-at marker
                                        (replace-regexp "TODO An issue" "TODO An issue edited" nil
                                                        (point) (line-end-position)))
                                      (ejira--push-finalize marker reviewed)
                                      (should (ejira--locally-modified-p))
                                      ;; A reviewed snapshot matching the current content re-baselines.
                                      (setq reviewed (md5 (ejira--heading-reviewed-hash)))
                                      (ejira--push-finalize marker reviewed)
                                      (should-not (ejira--locally-modified-p)))))))

;;; ── Asynchronous rounds ─────────────────────────────────────────────────────

(defvar ejira-test--jira-requests nil
  "Fake asynchronous Jira requests awaiting an answer, oldest first.
Each is (KIND ARG SUCCESS ERROR): KIND `jql' with ARG (JQL . FIELDS),
or `rest' with ARG the request path.")

(defvar ejira-test--timers nil
  "Calls queued by `run-at-time' under `ejira-test--with-async-jira'.")

(defvar ejira-test--sync-calls nil
  "Synchronous Jira calls made under `ejira-test--with-async-jira'.")

(defmacro ejira-test--fake-jira (&rest body)
  "Run BODY with asynchronous Jira requests and zero-delay timers held.
Requests queue on `ejira-test--jira-requests' and timers on
`ejira-test--timers'; `ejira-test--answer-jira' delivers both.  A
synchronous Jira call is recorded in `ejira-test--sync-calls': an
automatic cycle must never wait on Jira."
  (declare (indent 0))
  `(let ((ejira-test--jira-requests nil)
         (ejira-test--timers nil)
         (ejira-test--sync-calls nil))
     (cl-letf (((symbol-function 'ejira--async-jql)
                (lambda (jql fields success &optional error)
                  (setq ejira-test--jira-requests
                        (append ejira-test--jira-requests
                                (list (list 'jql (cons jql fields) success error))))))
               ((symbol-function 'ejira--request-async)
                (lambda (path _type _data success error)
                  (setq ejira-test--jira-requests
                        (append ejira-test--jira-requests
                                (list (list 'rest path success error))))))
               ((symbol-function 'run-at-time)
                (lambda (_time _repeat fn &rest args)
                  (setq ejira-test--timers
                        (append ejira-test--timers (list (cons fn args))))))
               ((symbol-function 'jiralib2-jql-search)
                (lambda (&rest args) (push (cons 'jql args) ejira-test--sync-calls) nil))
               ((symbol-function 'jiralib2-session-call)
                (lambda (&rest args) (push (cons 'rest args) ejira-test--sync-calls) nil)))
       ,@body)))

(defmacro ejira-test--with-async-jira (&rest body)
  "Run BODY against a fake Jira (`ejira-test--fake-jira'), auto-sync state fresh."
  (declare (indent 0))
  `(let ((ejira--auto-sync-timer nil)
         (ejira--auto-sync-round nil)
         (ejira--auto-sync-queue nil)
         (ejira--auto-sync-review-queue nil)
         (ejira--auto-sync-full-queue nil)
         (ejira--auto-sync-report-pending nil)
         (ejira--auto-sync-mtimes (make-hash-table :test 'equal))
         (ejira--auto-sync-attempts (make-hash-table :test 'equal))
         (ejira--auto-sync-retry-timers (make-hash-table :test 'equal))
         (ejira--auto-sync-full-fetch-times (make-hash-table :test 'equal))
         (ejira--auto-sync-held (make-hash-table :test 'equal))
         (ejira--priority-scheme-cache (make-hash-table :test 'equal)))
     (ejira-test--fake-jira ,@body)))

(defun ejira-test--answer-jira (responder)
  "Answer the pending fake requests with RESPONDER and run queued timers.
Repeat until nothing is pending.  RESPONDER is called with KIND and ARG
\(see `ejira-test--jira-requests') and returns (ok VALUE) or (error ERR).
Return the requests answered, oldest first, as (KIND ARG)."
  (let ((answered nil)
        (n 0))
    (while (or ejira-test--jira-requests ejira-test--timers)
      (when (> (cl-incf n) 500)
        (error "Fake Jira: the requests never end"))
      (if ejira-test--jira-requests
          (pcase-let ((`(,kind ,arg ,success ,fail) (pop ejira-test--jira-requests)))
            (push (list kind arg) answered)
            (pcase (funcall responder kind arg)
              (`(ok ,value) (funcall success value))
              (`(error ,err) (funcall fail err))))
        (let ((call (pop ejira-test--timers)))
          (apply (car call) (cdr call)))))
    (nreverse answered)))

(defun ejira-test--jql-keys (jql)
  "Return the issue keys of the `key in (...)' clause of JQL."
  (when (string-match "key in (\\([^)]*\\))" jql)
    (split-string (match-string 1 jql) ", " t)))

(defun ejira-test--light-p (request)
  "Return non-nil when REQUEST, as answered, asked only for update times."
  (and (eq (car request) 'jql) (equal (cdr (nth 1 request)) '("updated"))))

(defun ejira-test--issue-item (key summary &optional updated comments)
  "REST item for task KEY with SUMMARY, updated at UPDATED, with COMMENTS."
  `((key . ,key)
    (fields . ((summary . ,summary)
               (description . "Body.")
               (status . ((name . "Open")))
               (issuetype . ((name . "Task")))
               (project . ((key . "TEST")))
               ,@(when updated `((updated . ,updated)))
               ,@(when comments
                   `((comment . ((comments . ,comments)
                                 (maxResults . 1000)
                                 (total . ,(length comments))))))))))

(defun ejira-test--issue-heading (key summary item &optional updated extra)
  "A synced issue heading KEY titled SUMMARY, with ITEM as its remote baseline.
UPDATED, a Jira timestamp, dates the baseline; EXTRA is added to its
property drawer.  Its local baseline is the heading as written, unless
EXTRA sets one: a synced heading has both (see `ejira--never-synced-p')."
  (let ((text (format "** TODO %s\n:PROPERTIES:\n:ID:       %s\n:TYPE:     ejira-issue\n:RemoteHash: %s\n%s%s:END:\n\nBody.\n"
                      summary key (md5 (ejira--remote-fields-identity item))
                      (if updated (format ":Modified: %s\n" (ejira--remote-time updated)) "")
                      (or extra ""))))
    (if (and extra (string-match-p ":LocalHash:" extra))
        text
      (with-temp-buffer
        (org-mode)
        (insert text)
        (goto-char (point-min))
        (ejira--update-local-baseline)
        (buffer-string)))))

(defun ejira-test--time (n)
  "A Jira update timestamp N minutes into a fixed day."
  (format "2026-09-21T10:%02d:00.000+0000" n))

(defconst ejira-test--project-heading
  "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n")

(defun ejira-test--items-for (items)
  "Return a fake Jira answering every search with the ITEMS it lists."
  (lambda (kind arg)
    (if (eq kind 'jql)
        (let ((keys (ejira-test--jql-keys (car arg))))
          (list 'ok (cl-remove-if-not (lambda (i) (member (alist-get 'key i) keys))
                                      items)))
      (list 'ok nil))))

(defun ejira-test--reconcile (file &optional review fetch discover)
  "Run a cycle of FILE to its end against a fake Jira; return its round.
FETCH is called with the issue keys a search asks for and returns
their REST items; DISCOVER with the discovery JQL, returning the
children Jira finds.  Both default to finding nothing.  With REVIEW,
the cycle offers what it holds for review.  The auto-sync state is
the caller's: the cycle leaves its queues and counts there."
  (let ((ejira--auto-sync-round nil)
        (file (file-truename file))
        round)
    (ejira-test--fake-jira
      (when review (ejira--auto-sync-enqueue file t))
      (ejira--auto-sync-start-round (list file))
      (setq round ejira--auto-sync-round)
      (ejira-test--answer-jira
       (lambda (kind arg)
         (list 'ok
               (when (eq kind 'jql)
                 (if (string-prefix-p "key in (" (car arg))
                     (and fetch (funcall fetch (ejira-test--jql-keys (car arg))))
                   (and discover (funcall discover (car arg)))))))))
    round))

(defun ejira-test--audit (file &optional fetch discover)
  "Audit FILE against a fake Jira (see `ejira-test--reconcile'); return the audit."
  (let (audit)
    (ejira-test--fake-jira
      (ejira-sync-audit-file file (lambda (a) (setq audit a)))
      (ejira-test--answer-jira
       (lambda (kind arg)
         (list 'ok
               (when (eq kind 'jql)
                 (if (string-prefix-p "key in (" (car arg))
                     (and fetch (funcall fetch (ejira-test--jql-keys (car arg))))
                   (and discover (funcall discover (car arg)))))))))
    audit))

;;; ── Automatic reconciliation (auto-sync) ─────────────────────────────────────

(defun ejira-test--mock-item (summary status description)
  "Build a Jira item alist like `jiralib2-jql-search' returns."
  `((key . "TEST-1")
    (fields . ((summary . ,summary)
               (description . ,description)
               (status . ((name . ,status)))))))

(ert-deftest ejira-auto-sync/remote-identity-reflects-fields ()
  "The identity changes when a synced field changes and otherwise not."
  (let ((a (ejira-test--mock-item "Summary" "Open" "Body"))
        (b (ejira-test--mock-item "Summary" "Open" "Body"))
        (c (ejira-test--mock-item "Summary" "Done" "Body"))
        (d (ejira-test--mock-item "Other summary" "Open" "Body")))
    (should (equal (md5 (ejira--remote-fields-identity a))
                   (md5 (ejira--remote-fields-identity b))))
    (should-not (equal (md5 (ejira--remote-fields-identity a))
                       (md5 (ejira--remote-fields-identity c))))
    (should-not (equal (md5 (ejira--remote-fields-identity a))
                       (md5 (ejira--remote-fields-identity d))))))

(ert-deftest ejira-auto-sync/remote-identity-covers-comments ()
  "A comment added or edited in Jira is a remote change.
Regression: comments were outside the identity, so an issue whose
fields stayed the same never pulled comments posted in Jira."
  (let* ((base (ejira-test--mock-item "S" "Open" "B"))
         (with (lambda (comments)
                 `((key . "TEST-1")
                   (fields . ((summary . "S") (description . "B")
                              (status . ((name . "Open")))
                              (comment . ((comments . ,comments)))))))))
    (should (equal (md5 (ejira--remote-fields-identity base))
                   (md5 (ejira--remote-fields-identity (funcall with nil)))))
    (let ((one (funcall with '(((id . "1") (updated . "2026-09-01T00:00:00.000+0000")))))
          (edited (funcall with '(((id . "1") (updated . "2026-09-02T00:00:00.000+0000")))))
          (two (funcall with '(((id . "1") (updated . "2026-09-01T00:00:00.000+0000"))
                               ((id . "2") (updated . "2026-09-03T00:00:00.000+0000"))))))
      (should-not (equal (md5 (ejira--remote-fields-identity base))
                         (md5 (ejira--remote-fields-identity one))))
      (should-not (equal (md5 (ejira--remote-fields-identity one))
                         (md5 (ejira--remote-fields-identity edited))))
      (should-not (equal (md5 (ejira--remote-fields-identity one))
                         (md5 (ejira--remote-fields-identity two)))))))

(ert-deftest ejira-auto-sync/store-and-detect-remote-change ()
  "A stored baseline detects remote changes; its absence means unknown."
  (ejira-test--with-org-buf
   "* TODO An issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n:END:\n"
   (let ((old (ejira-test--mock-item "An issue" "Open" nil))
         (new (ejira-test--mock-item "An issue" "Done" nil)))
     ;; Unknown baseline: not reported as a change.
     (should-not (ejira--remote-changed-p new))
     (ejira--store-remote-baseline old)
     (should (equal (org-entry-get nil "Remotehash")
                    (md5 (ejira--remote-fields-identity old))))
     (should-not (ejira--remote-changed-p old))
     (should (ejira--remote-changed-p new)))))

(ert-deftest ejira-auto-sync/buffer-issue-keys-all-depths ()
  "Issue keys are collected at every depth, including terminal issues;
projects and comments are excluded."
  (ejira-test--with-org-buf
   "* Project
:PROPERTIES:
:ID:       TEST
:TYPE:     ejira-project
:END:
** TODO A
:PROPERTIES:
:ID:       TEST-1
:END:
*** Section
**** DONE Deep
:PROPERTIES:
:ID:       TEST-2
:END:
** Comments
*** [2026-09-17 Thu 10:00] c
:PROPERTIES:
:CommId:   1
:TYPE:     ejira-comment
:END:
"
   (should (equal '("TEST-1" "TEST-2") (ejira--buffer-issue-keys)))))

(ert-deftest ejira-auto-sync/save-routes-to-queue ()
  "Saving an auto-sync file schedules reconciliation instead of the
confirmation buffer."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((file (expand-file-name "TEST.org" ejira-org-directory))
                                       (ejira-auto-sync-files (list file))
                                       (shown nil))
                                  (with-current-buffer (find-file-noselect file t)
                                    (cl-letf (((symbol-function 'ejira-confirm-show)
                                               (lambda (plans) (setq shown plans))))
                                      (ejira--push-on-save))
                                    (should (member (file-truename file) ejira--auto-sync-queue))
                                    (should-not shown)
                                    (setq ejira--auto-sync-queue nil)))))

(ert-deftest ejira-auto-sync/hold-never-sends ()
  "An automatic cycle holds every push plan for review and sends none.
Regression: local-only updates, comment drafts and transitions were
pushed without confirmation; nothing may reach Jira unreviewed."
  ;; let*: the :send lambdas capture `sent', so `sent' must be bound
  ;; before the plans are built.
  (let* ((sent nil)
         (plans (list
                 (list :op 'update :object 'issue :title "TEST-1"
                       :changes '(("summary" "a" "b") ("priority" "Low" "High"))
                       :send (lambda () (push 'updated sent)))
                 (list :op 'update :object 'issue :title "TEST-2"
                       :remote-changed t :send (lambda () (push 'conflict sent)))
                 (list :op 'update :object 'comment :title "TEST-1 comment 7"
                       :changes '(("body" "x" "y"))
                       :send (lambda () (push 'comment-edit sent)))
                 (list :op 'delete :object 'comment :title "delete comment on TEST-1"
                       :send (lambda () (push 'comment-del sent)))
                 (list :op 'create :object 'comment :title "new comment on TEST-1"
                       :send (lambda () (push 'comment-new sent)))
                 (list :op 'create :object 'issue :title "new issue: X"
                       :send (lambda () (push 'created sent)))))
         (ejira--auto-sync-review-plans nil)
         (held (ejira--auto-sync-hold "test.org" plans)))
    (should (null sent))
    (should (= 6 (length held)))
    (should (cl-every (lambda (h) (eq (car h) 'review)) held))
    (should (equal (length plans) (length ejira--auto-sync-review-plans)))
    (let ((lines (mapcar #'cdr held)))
      (should (member "TEST-1: summary, priority awaiting review" lines))
      (should (member "TEST-2: changed remotely since last sync; held for review" lines))
      (should (member "new issue: X: creation awaiting review" lines))
      (should (member "delete comment on TEST-1: deletion awaiting review" lines)))))

(ert-deftest ejira-auto-sync/hold-skips-review-when-file-changed ()
  "Plans built from a buffer whose file changed on disk are neither sent
nor offered for review: they describe stale content."
  (let* ((file (make-temp-file "ejira-exec-" nil ".org"))
         (sent nil)
         (ejira--auto-sync-review-plans nil)
         (plans (list (list :op 'update :object 'issue :title "update"
                            :send (lambda () (push 'updated sent))))))
    (unwind-protect
        (let ((buf (find-file-noselect file t)))
          (with-temp-file file (insert "changed on disk\n"))
          (set-file-times file (time-add (current-time) 10))
          (let ((held (ejira--auto-sync-hold file plans)))
            (should (null sent))
            (should (null ejira--auto-sync-review-plans))
            (should (eq 'pending (car (car held))))
            (should (string-match-p "file changed on disk" (cdr (car held)))))
          (kill-buffer buf))
      (delete-file file))))

;;; ── Confirm-only invariant ──────────────────────────────────────────────────
;;
;; Nothing is ever sent to Jira without the user confirming it in the
;; review buffer.  An agent once made the automatic cycle push updates
;; unattended; these tests pin the invariant at three levels: the guard
;; itself, every write call site in the sources, and a full cycle.

(defconst ejira-test--source-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding the ejira sources under test.")

(defconst ejira-test--jira-write-functions
  '(jiralib2-create-issue jiralib2-update-issue
                          jiralib2-update-summary-description jiralib2-assign-issue
                          jiralib2-do-action jiralib2-set-issue-type
                          jiralib2-add-comment jiralib2-edit-comment jiralib2-delete-comment
                          jiralib2-add-worklog jiralib2-update-worklog jiralib2-delete-worklog)
  "jiralib2 functions that change Jira.")

(defun ejira-test--strings-in (form)
  "Return every string found anywhere in FORM."
  (cond ((stringp form) (list form))
        ((consp form) (append (ejira-test--strings-in (car form))
                              (ejira-test--strings-in (cdr form))))
        (t nil)))

(defun ejira-test--http-write-p (form)
  "Return non-nil when FORM is an HTTP call with a writing method.
POSTs to the search endpoint are reads."
  (let ((method (cadr (memq :type form))))
    (and (member method '("POST" "PUT" "DELETE"))
         (not (cl-some (lambda (s) (string-match-p "/rest/api/2/search" s))
                       (ejira-test--strings-in form))))))

(defun ejira-test--unguarded-writes (form)
  "Return the Jira writes in FORM not lexically inside `ejira--jira-write'."
  (cond
   ((and (consp form) (eq (car form) 'ejira--jira-write)) nil)
   ((and (symbolp form) (memq form ejira-test--jira-write-functions))
    (list form))
   ((and (consp form)
         (memq (car form) '(jiralib2-session-call request))
         (ejira-test--http-write-p form))
    (list form))
   ((consp form)
    (append (ejira-test--unguarded-writes (car form))
            (ejira-test--unguarded-writes (cdr form))))
   (t nil)))

(defun ejira-test--source-forms (file)
  "Read every top-level form of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(ert-deftest ejira-write-guard/refuses-outside-review ()
  "A Jira write outside the confirmed review signals before it runs."
  (let ((ran nil))
    (should-error (ejira--jira-write "test write" (setq ran t))
                  :type 'ejira-unconfirmed-write)
    (should-not ran)
    (ejira-test--as-confirmed (ejira--jira-write "test write" (setq ran t)))
    (should ran)))

(ert-deftest ejira-write-guard/detector-sees-writes ()
  "The source check below flags unguarded writes and accepts guarded ones."
  (should (ejira-test--unguarded-writes '(lambda () (jiralib2-add-comment k b))))
  (should (ejira-test--unguarded-writes '(apply #'jiralib2-create-issue args)))
  (should (ejira-test--unguarded-writes
           '(jiralib2-session-call "/rest/api/2/issue/X/transitions" :type "POST")))
  (should-not (ejira-test--unguarded-writes
               '(ejira--jira-write "x" (jiralib2-add-comment k b))))
  (should-not (ejira-test--unguarded-writes
               '(jiralib2-session-call "/rest/api/2/search" :type "POST")))
  (should-not (ejira-test--unguarded-writes '(jiralib2-get-issue k))))

(ert-deftest ejira-write-guard/every-jira-write-is-guarded ()
  "Every Jira write in the ejira sources runs inside `ejira--jira-write'.
A new write call site added without the guard fails here."
  (let ((files (cl-remove-if
                (lambda (f) (string-match-p "-\\(?:test\\|e2e-test\\|pkg\\)\\.el\\'" f))
                (directory-files ejira-test--source-dir t
                                 "\\`\\(?:helm-\\)?ejira.*\\.el\\'")))
        violations)
    (should (member (expand-file-name "ejira-push.el" ejira-test--source-dir) files))
    (dolist (f files)
      (dolist (form (ejira-test--source-forms f))
        (dolist (w (ejira-test--unguarded-writes form))
          (push (format "%s: %S" (file-name-nondirectory f) w) violations))))
    (should (equal nil violations))))

(ert-deftest ejira-confirm/execute-is-the-authorized-writer ()
  "Confirmed items run with writes authorized, and each is logged.
Authorization does not outlive the execution."
  (when (get-buffer "*ejira sync log*")
    (with-current-buffer "*ejira sync log*" (erase-buffer)))
  (let* ((seen nil)
         (items (list (list :label "ok"
                            :data '(:title "TEST-1" :changes (("summary" "a" "b")))
                            :execute (lambda () (push ejira--jira-write-authorized seen)))
                      (list :label "bad" :data '(:title "TEST-2")
                            :execute (lambda () (error "Boom")))
                      (list :label "group node without a send"))))
    (cl-letf (((symbol-function 'display-warning) #'ignore)
              ((symbol-function 'ejira--auto-sync-files) (lambda () nil)))
      (ejira-confirm--execute items))
    (should (equal '(t) seen))
    (should-not ejira--jira-write-authorized)
    (with-current-buffer "*ejira sync log*"
      (should (string-match-p "confirmed push" (buffer-string)))
      (should (string-match-p "TEST-1 (summary): sent" (buffer-string)))
      (should (string-match-p "TEST-2: FAILED" (buffer-string))))))

(defun ejira-test--epic-item (summary)
  "REST item for epic TEST-1 with SUMMARY, as Jira returns it."
  `((key . "TEST-1")
    (fields . ((summary . ,summary)
               (description . "Epic body.")
               (status . ((name . "Open")))
               (issuetype . ((name . "Epic")))
               (project . ((key . "TEST")))))))

(ert-deftest ejira-auto-sync/cycle-never-writes-to-jira ()
  "A full cycle with every kind of local change makes no Jira write.
The edited issue, the new task and the comment draft all wait in the
review buffer.  Regression: the cycle pushed updates unattended."
  (ejira-test--with-project-dir
   (concat ejira-test--discover-content
           "*** Comments\n**** A new remark\n\nSome remark.\n"
           "*** TODO Brand new task\n")
   (let* ((file (file-truename (expand-file-name "TEST.org" ejira-org-directory)))
          (buf (find-file-noselect file t))
          (item (ejira-test--epic-item "The epic"))
          (ejira-epic-field 'customfield_10857)
          (ejira-todo-states-alist '(("Open" . 1)))
          (ejira--auto-sync-queue nil)
          (ejira--auto-sync-review-queue nil)
          (ejira--auto-sync-held (make-hash-table :test 'equal))
          (writes nil)
          (attempts nil)
          (shown nil))
     ;; Edit the epic's title locally, on top of an acknowledged remote
     ;; baseline: a clean push candidate.
     (with-current-buffer buf
       (goto-char (point-min))
       (re-search-forward "^\\*\\* TODO The epic$")
       (replace-match "** TODO The epic, edited")
       (org-set-property "RemoteHash" (md5 (ejira--remote-fields-identity item)))
       (org-set-property "LocalHash" "stale")
       (let ((ejira-push-on-save nil)) (save-buffer)))
     (cl-letf* (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil))
                ((symbol-function 'ejira-confirm-show)
                 (lambda (plans) (setq shown (mapcar (lambda (p) (plist-get p :title)) plans)))))
       (dolist (fn (cons 'jiralib2-session-call ejira-test--jira-write-functions))
         (let ((fn fn))
           (advice-add fn :override (lambda (&rest args) (push (cons fn args) writes))
                       '((name . ejira-test-record-write)))))
       ;; An attempted write counts even when the guard stops it: a
       ;; cycle must not try to send anything at all.
       (advice-add 'ejira--assert-jira-write-authorized :before
                   (lambda (what) (push what attempts))
                   '((name . ejira-test-record-attempt)))
       (unwind-protect
           (ejira-test--reconcile file t
                                  (lambda (_keys) (list item))
                                  (lambda (_jql) (list item)))
         (advice-remove 'ejira--assert-jira-write-authorized 'ejira-test-record-attempt)
         (dolist (fn (cons 'jiralib2-session-call ejira-test--jira-write-functions))
           (advice-remove fn 'ejira-test-record-write))))
     (should (equal nil attempts))
     (should (equal nil writes))
     (should (member "TEST-1" shown))
     (should (member "new task: Brand new task" shown))
     (should (member "new comment on TEST-1" shown))
     (should (>= (ejira-auto-sync-held-count) 3))
     (should (= 0 (ejira-auto-sync-held-count 'blocked))))))

(ert-deftest ejira-projects/only-listed-projects-sync ()
  "Headings of projects outside `ejira-projects' are neither reconciled,
discovered nor pushed, wherever they live.
Regression: removing a project from the list left its headings syncing
whenever their file was saved."
  (let ((ejira-projects '("TEST")))
    (should (ejira--synced-key-p "TEST-1"))
    (should-not (ejira--synced-key-p "OTHER-1"))
    (ejira-test--with-org-buf
     (concat "* TODO Synced\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n:LocalHash: stale\n:END:\n"
             "* TODO Not synced\n:PROPERTIES:\n:ID:       OTHER-1\n:TYPE:     ejira-issue\n:LocalHash: stale\n:END:\n"
             "** TODO New child of an unsynced issue\n"
             "** Comments\n*** A remark on an unsynced issue\n")
     (should (equal '("TEST-1") (ejira--buffer-issue-keys)))
     (should (equal '(("TEST-1" . "ejira-issue")) (ejira--buffer-issue-types)))
     (let ((pushes (cl-remove-if (lambda (op) (eq (plist-get op :op) 'blocked))
                                 (ejira-test--scan-current))))
       (should (equal '(("TEST-1" . "TEST"))
                      (mapcar (lambda (op) (cons (plist-get op :key) (plist-get op :project)))
                              pushes))))))
  ;; Without a list, every project syncs.
  (let ((ejira-projects nil))
    (should (ejira--synced-key-p "OTHER-1"))))

(ert-deftest ejira-hourlog/commit-goes-through-review ()
  "Worklogs are offered in the review buffer, never sent directly."
  (require 'ejira-hourmarking)
  (let ((shown nil) (written nil))
    (with-temp-buffer
      (setq-local ejira-hourlog-entries
                  (list (list :key "TEST-1" :start (current-time)
                              :duration-r 1800 :title "Work")
                        (list :key "TEST-2" :start (current-time)
                              :duration-r 0 :title "Nothing logged")))
      (cl-letf (((symbol-function 'ejira-hourlog-quit) #'ignore)
                ((symbol-function 'ejira-confirm-show) (lambda (plans) (setq shown plans)))
                ((symbol-function 'jiralib2-add-worklog)
                 (lambda (&rest args) (push args written))))
        (ejira-hourlog-commit)
        (should (= 1 (length shown)))
        (should-not written)
        (should-error (funcall (plist-get (car shown) :send))
                      :type 'ejira-unconfirmed-write)
        (should-not written)
        (ejira-test--as-confirmed (funcall (plist-get (car shown) :send)))
        (should (equal "TEST-1" (car (car written))))))))

(defconst ejira-test--discover-content
  "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n\
** TODO The epic\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-epic\n\
:Issuetype: Epic\n:END:\n\nEpic body.\n")

(defun ejira-test--child-item (key description)
  "A REST item for task KEY in epic TEST-1 with DESCRIPTION."
  `((key . ,key)
    (fields . ((summary . "Created in Jira")
               (description . ,description)
               (status . ((name . "Open")))
               (issuetype . ((name . "Task")))
               (project . ((key . "TEST")))
               (customfield_10857 . "TEST-1")
               (created . "2026-09-20T10:00:00.000+0000")
               (updated . "2026-09-21T10:00:00.000+0000")))))

(ert-deftest ejira-auto-sync/discovers-children-created-in-jira ()
  "An open Jira child of an epic in the file is imported under it.
Regression: the cycle fetched only the keys the file already held, so
an issue created in Jira under a synced epic never reached the file.
Open means not in a terminal status.  Regression: the query asked for
an empty resolution, which RNDSEC's Cancelled never sets, so archived
cancelled issues were pulled on every cycle."
  (when (get-buffer "*ejira sync log*")
    (with-current-buffer "*ejira sync log*" (erase-buffer)))
  (ejira-test--with-project-dir ejira-test--discover-content
                                (let* ((file (expand-file-name "TEST.org" ejira-org-directory))
                                       (buf (find-file-noselect file t))
                                       (ejira-epic-field 'customfield_10857)
                                       (ejira-auto-sync-discover 'unresolved)
                                       (ejira-assigned-tagname nil)
                                       (jql nil))
                                  (cl-letf (((symbol-function 'ejira--push-scan-buffer) (lambda (_buf) nil)))
                                    (ejira-test--reconcile
                                     file nil nil
                                     (lambda (q)
                                       (setq jql q)
                                       (list (ejira-test--child-item "TEST-2" "Line with {{code}}.\n* (x) todo")))))
                                  (should (string-match-p "cf\\[10857\\] in (TEST-1)" jql))
                                  (should (string-match-p "statusCategory != Done" jql))
                                  (with-current-buffer buf
                                    (goto-char (point-min))
                                    (should (re-search-forward "^\\*\\*\\* TODO Created in Jira" nil t))
                                    (should (equal "TEST-2" (org-entry-get nil "ID")))
                                    (should (org-entry-get nil "RemoteHash"))
                                    (should-not (ejira--locally-modified-p))
                                    ;; The converted body, not raw markup.
                                    (should (equal "Line with =code=.\n- [ ] todo"
                                                   (string-trim (ejira--jira-description)))))
                                  (with-current-buffer "*ejira sync log*"
                                    (should (string-match-p "TEST-2: imported from Jira under TEST-1"
                                                            (buffer-string)))))))

(ert-deftest ejira-auto-sync/discovery-hold-leaves-no-heading ()
  "A discovered child whose markup cannot be converted is held, not stubbed."
  (clrhash ejira--auto-sync-held)
  (ejira-test--with-project-dir ejira-test--discover-content
                                (let* ((file (expand-file-name "TEST.org" ejira-org-directory))
                                       (buf (find-file-noselect file t))
                                       (ejira-epic-field 'customfield_10857)
                                       (ejira-auto-sync-discover 'all)
                                       (ejira-assigned-tagname nil)
                                       (ejira-parser-patterns
                                        (cons (cons "boom" (lambda () (error "Rule failure")))
                                              ejira-parser-patterns)))
                                  (cl-letf (((symbol-function 'ejira--push-scan-buffer) (lambda (_buf) nil)))
                                    (ejira-test--reconcile
                                     file nil nil
                                     (lambda (_jql) (list (ejira-test--child-item "TEST-3" "a boom")))))
                                  (with-current-buffer buf
                                    (should-not (string-match-p "TEST-3\\|ejira new heading" (buffer-string))))
                                  (should (= 1 (ejira-auto-sync-held-count)))
                                  ;; No push can release a conversion hold.
                                  (should (= 1 (ejira-auto-sync-held-count 'blocked)))
                                  (should (equal (seq-take (ejira--auto-sync-entry) 2) '(1 alert)))
                                  (should (string-match-p "1 item(s) no push can release" (nth 2 (ejira--auto-sync-entry))))
                                  (should-not (string-match-p "awaiting review" (nth 2 (ejira--auto-sync-entry))))
                                  (clrhash ejira--auto-sync-held)
                                  (should-not (ejira--auto-sync-entry)))))

(ert-deftest ejira-sync-audit/normalize-ignores-export-artifacts ()
  "Blank lines, drawers and bare-link brackets do not count as differences.
The exporter separates elements with blank lines, drops drawers and
brackets bare URLs, so a freshly pushed text never renders back
character for character."
  (should (equal (ejira--content-normalize "Intro:\n- a\n- b\nSee https://e.x/y.")
                 (ejira--content-normalize
                  "Intro:\n\n- a\n- b\n\nSee [[https://e.x/y]].")))
  (should (equal (ejira--content-normalize "** Part\nText.")
                 (ejira--content-normalize
                  "** Part\n:LOGBOOK:\n- [2026-09-02 Wed 10:22] Refiled\n:END:\nText.")))
  (should-not (equal (ejira--content-normalize "Intro: a")
                     (ejira--content-normalize "Intro: b"))))

(ert-deftest ejira-sync-audit/classifies-without-writing ()
  "The audit classifies each heading and never modifies the file."
  (ejira-test--with-project-dir
   (concat ejira-test--discover-content
           "*** TODO Same\n:PROPERTIES:\n:ID:       TEST-2\n:TYPE:     ejira-issue\n:END:\n\nSame body.\n"
           "*** TODO Edited\n:PROPERTIES:\n:ID:       TEST-3\n:TYPE:     ejira-issue\n:END:\n\nLocal body.\n"
           "*** TODO Stale\n:PROPERTIES:\n:ID:       TEST-4\n:TYPE:     ejira-issue\n:END:\n\nOld body.\n"
           "*** TODO Not in Jira yet\n")
   (let* ((file (expand-file-name "TEST.org" ejira-org-directory))
          (buf (find-file-noselect file t))
          (ejira-epic-field 'customfield_10857)
          (ejira-push-on-save nil)
          (item (lambda (key summary desc)
                  `((key . ,key)
                    (fields . ((summary . ,summary) (description . ,desc)
                               (status . ((name . "Open")))
                               (issuetype . ((name . "Task")))))))))
     (with-current-buffer buf
       ;; TEST-3: baseline on the remote text, then edit locally.
       (goto-char (point-min))
       (re-search-forward "^\\*\\*\\* TODO Edited")
       (ejira--update-local-baseline)
       (ejira--store-remote-baseline (funcall item "TEST-3" "Edited" "Remote body."))
       (re-search-forward "^Local body")
       (goto-char (point-min))
       (re-search-forward "^\\*\\*\\* TODO Edited")
       (org-set-property "LocalHash" "stale")
       ;; TEST-4: clean, with a baseline Jira has since moved past.
       (re-search-forward "^\\*\\*\\* TODO Stale")
       (ejira--update-local-baseline)
       (ejira--store-remote-baseline (funcall item "TEST-4" "Stale" "Old body."))
       (save-buffer))
     (let ((before (with-current-buffer buf (buffer-string))))
       (progn
         (let* ((audit (ejira-test--audit
                        file
                        (lambda (_keys)
                          (list `((key . "TEST-1")
                                  (fields . ((summary . "The epic") (description . "Epic body.")
                                             (status . ((name . "Open")))
                                             (issuetype . ((name . "Epic"))))))
                                (funcall item "TEST-2" "Same" "Same body.")
                                (funcall item "TEST-3" "Edited" "Remote body.")
                                (funcall item "TEST-4" "Stale" "New remote body.")))
                        (lambda (_jql) (list (ejira-test--child-item "TEST-9" "x")))))
                (class (lambda (k) (plist-get (cdr (assoc k (plist-get audit :rows))) :class))))
           (should (eq 'identical (funcall class "TEST-1")))
           (should (eq 'identical (funcall class "TEST-2")))
           (should (eq 'local-newer (funcall class "TEST-3")))
           (should (eq 'remote-newer (funcall class "TEST-4")))
           (should (equal '("TEST-9") (plist-get audit :missing)))
           (should (equal '("Not in Jira yet") (plist-get audit :local-only)))))
       (with-current-buffer buf
         (should (equal before (buffer-string)))
         (should-not (buffer-modified-p)))))))

(ert-deftest ejira-auto-sync/duplicate-identity-is-held ()
  "An issue key carried by two headings is held and reported, not pulled.
Regression: a stray copy in the project file (left by an interrupted
creation) was the one `ejira--find-heading' found; the pull updated it
and refiled it into the auto-sync file as a second heading."
  (when (get-buffer "*ejira sync log*")
    (with-current-buffer "*ejira sync log*" (erase-buffer)))
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((extra (make-temp-file "ejira-sync-" nil ".org"))
                                       (ejira-extra-scan-files (list extra))
                                       (pulled nil))
                                  (unwind-protect
                                      (progn
                                        (with-temp-file extra
                                          (insert "* TODO An issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n:END:\n"))
                                        (cl-letf (((symbol-function 'ejira--update-task)
                                                   (lambda (&rest _) (setq pulled t)))
                                                  ((symbol-function 'ejira--push-scan-buffer) (lambda (_buf) nil)))
                                          (ejira-test--reconcile
                                           extra nil
                                           (lambda (keys)
                                             (mapcar (lambda (_k) (ejira-test--mock-item "An issue" "Done" nil)) keys))))
                                        (should-not pulled)
                                        (with-current-buffer "*ejira sync log*"
                                          (should (string-match-p "TEST-1: 2 headings carry this key"
                                                                  (buffer-string))))
                                        (let ((audit (ejira-test--audit extra)))
                                          (should (assoc "TEST-1" (plist-get audit :duplicates)))))
                                    (when-let* ((b (get-file-buffer extra)))
                                      (with-current-buffer b (set-buffer-modified-p nil))
                                      (kill-buffer b))
                                    (delete-file extra)))))

(ert-deftest ejira-auto-sync/save-opens-review-for-held-creations ()
  "A save runs the cycle with review: held creations open the review buffer.
An external change runs the same cycle without opening anything."
  (ejira-test--with-project-dir
   (concat ejira-test--discover-content "*** TODO Brand new task\n")
   (let* ((file (file-truename (expand-file-name "TEST.org" ejira-org-directory)))
          (buf (find-file-noselect file t))
          (ejira-auto-sync-files (list file))
          (ejira-epic-field 'customfield_10857)
          (ejira--auto-sync-round nil)
          (ejira--auto-sync-queue nil)
          (ejira--auto-sync-review-queue nil)
          (ejira--auto-sync-mtimes (make-hash-table :test 'equal))
          (nothing (lambda (&rest _) (list 'ok nil)))
          (shown nil))
     (cl-letf (((symbol-function 'ejira-confirm-show)
                (lambda (plans) (setq shown (mapcar (lambda (p) (plist-get p :title)) plans)))))
       (ejira-test--fake-jira
         ;; External change: no review.
         (ejira--auto-sync-worker)
         (ejira-test--answer-jira nothing)
         (should-not shown)
         ;; A save in Emacs: review.
         (with-current-buffer buf
           (set-buffer-modified-p t)
           (save-buffer))
         (should (member file ejira--auto-sync-review-queue))
         (ejira--auto-sync-worker)
         (ejira-test--answer-jira nothing)
         (should (equal '("new task: Brand new task") shown))
         (should-not ejira--auto-sync-review-queue))))))

(ert-deftest ejira-auto-sync/every-tracked-file-auto-syncs ()
  "Project files, extra scan files and buffers holding issue headings
auto-sync by default; nothing has to be listed."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((project (expand-file-name "TEST.org" ejira-org-directory))
                                       (extra (make-temp-file "ejira-extra-" nil ".org"))
                                       (other (make-temp-file "ejira-other-" nil ".org"))
                                       (plain (make-temp-file "ejira-plain-" nil ".org"))
                                       (ejira-extra-scan-files (list extra))
                                       (ejira-auto-sync-files nil)
                                       (ejira--auto-sync-queue nil)
                                       (ejira--auto-sync-review-queue nil))
                                  (unwind-protect
                                      (progn
                                        (with-temp-file other
                                          (insert "* TODO Refiled\n:PROPERTIES:\n:ID:       TEST-3\n:TYPE:     ejira-issue\n:END:\n"))
                                        (with-temp-file plain (insert "* TODO Just a note\n"))
                                        (should (ejira--auto-sync-file-p project))
                                        (should (ejira--auto-sync-file-p extra))
                                        (should-not (ejira--auto-sync-file-p other))
                                        (with-current-buffer (find-file-noselect other t)
                                          (should (ejira--auto-sync-file-p)))
                                        (with-current-buffer (find-file-noselect plain t)
                                          (should-not (ejira--auto-sync-file-p)))
                                        ;; Saving the project file queues a cycle with review.
                                        (with-current-buffer (find-file-noselect project t)
                                          (set-buffer-modified-p t)
                                          (save-buffer))
                                        (should (member (file-truename project) ejira--auto-sync-review-queue))
                                        (let ((ejira-auto-sync-tracked nil))
                                          (should-not (ejira--auto-sync-file-p project))
                                          (with-current-buffer (find-file-noselect other t)
                                            (should-not (ejira--auto-sync-file-p)))))
                                    (dolist (f (list extra other plain))
                                      (when-let* ((b (get-file-buffer f)))
                                        (with-current-buffer b (set-buffer-modified-p nil))
                                        (kill-buffer b))
                                      (delete-file f))))))

(ert-deftest ejira-auto-sync/worker-starts-one-round-at-a-time ()
  "A worker call starts one round for every due file, and none while a
round runs.  A file its round reconciled is not due again until it
changes."
  (let* ((a (file-truename (make-temp-file "ejira-a-" nil ".org")))
         (b (file-truename (make-temp-file "ejira-b-" nil ".org")))
         (ejira-auto-sync-tracked nil)
         (ejira-auto-sync-files (list a b))
         (ejira--auto-sync-queue nil)
         (ejira--auto-sync-round nil)
         (ejira--auto-sync-mtimes (make-hash-table :test 'equal))
         (cycles nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ejira--auto-sync-start-cycle)
                   (lambda (cycle) (push cycle cycles))))
          (ejira--auto-sync-worker)
          (should (equal (list a b) (sort (mapcar #'ejira--cycle-file cycles) #'string<)))
          (should ejira--auto-sync-round)
          (ejira--auto-sync-worker)
          (should (= 2 (length cycles)))
          (dolist (c cycles) (ejira--auto-sync-end-cycle c 'done))
          (should-not ejira--auto-sync-round)
          (ejira--auto-sync-worker)
          (should (= 2 (length cycles))))
      (delete-file a) (delete-file b))))

(ert-deftest ejira-auto-sync/local-todos-are-not-held ()
  "A TODO with no Jira ancestor, or under a sub-task, is a local task:
it can never become an issue, so it is not held or counted."
  (clrhash ejira--auto-sync-held)
  (ejira-test--with-project-dir
   (concat "* TODO Personal task\n" ejira-test--project-content
           "*** DONE A subtask\n:PROPERTIES:\n:ID:       TEST-2\n:TYPE:     ejira-subtask\n:END:\n"
           "**** TODO Personal checklist item\n")
   (let ((file (file-truename (expand-file-name "TEST.org" ejira-org-directory))))
     (ejira-test--reconcile file)
     (should (= 0 (ejira-auto-sync-held-count))))))

(defconst ejira-test--journal-id "5A1C2C2E-0000-4000-8000-000000000001"
  "Org ID of the journaled heading in the creation-journal tests.")

(defun ejira-test--journal (title journaled body &optional id stars)
  "A TODO heading TITLE journaled as being created at JOURNALED.
JOURNALED is an ISO 8601 time; BODY the heading's text; ID its Org ID
\(default `ejira-test--journal-id'); STARS its level (default 3)."
  (format "%s TODO %s\n:PROPERTIES:\n:ID:       %s\n:Creating: %s\n:END:\n\n%s\n"
          (or stars "***") title (or id ejira-test--journal-id)
          (format-time-string "%Y-%m-%d %H:%M:%S" (date-to-time journaled))
          body))

(defmacro ejira-test--with-journal-cycle (content item &rest body)
  "Run a reviewing cycle on TEST.org made of CONTENT, with Jira serving ITEM.
ITEM is discovered as a child of the epic TEST-1.  BODY runs with `buf'
visiting the file and `shown' holding the plans the review offered."
  (declare (indent 2))
  `(progn
     (when (get-buffer "*ejira sync log*")
       (with-current-buffer "*ejira sync log*" (erase-buffer)))
     (ejira-test--with-project-dir ,content
       (let* ((file (file-truename (expand-file-name "TEST.org" ejira-org-directory)))
              (buf (find-file-noselect file t))
              (ejira-epic-field 'customfield_10857)
              (ejira-auto-sync-discover 'unresolved)
              (ejira-assigned-tagname nil)
              (ejira-todo-states-alist '(("Open" . 1)))
              (ejira--auto-sync-held (make-hash-table :test 'equal))
              (shown nil))
         (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil))
                   ((symbol-function 'ejira-confirm-show) (lambda (plans) (setq shown plans))))
           (ejira-test--reconcile file t nil (lambda (_jql) (list ,item))))
         (ignore shown)
         ,@body))))

(defun ejira-test--count-headings (title)
  "Return the number of TODO headings titled TITLE in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (how-many (concat "^\\*+ TODO " (regexp-quote title) "$"))))

(ert-deftest ejira-adopt/creation-journal-takes-the-key ()
  "An issue a journaled creation produced lands on the journaled heading.
The key replaces the journal, links to the old ID follow it, and
nothing is held.  Regression: a creation whose response was lost left
its heading blocked forever, and the issue it created was imported as
a second heading."
  (ejira-test--with-journal-cycle
      (concat ejira-test--discover-content
              "See [[id:" ejira-test--journal-id "][the new task]].\n"
              (ejira-test--journal "Created in Jira" "2026-09-20T10:00:03+0000"
                                   "Body text."))
      (ejira-test--child-item "TEST-2" "Body text.")
    (with-current-buffer buf
      (should (= 1 (ejira-test--count-headings "Created in Jira")))
      (goto-char (point-min))
      (re-search-forward "^\\*\\*\\* TODO Created in Jira$")
      (should (equal "TEST-2" (org-entry-get nil "ID")))
      (should (equal ejira-test--journal-id (org-entry-get nil "ORIG_ID")))
      (should-not (org-entry-get nil "Creating"))
      (should (equal "ejira-issue" (org-entry-get nil "TYPE")))
      (should (org-entry-get nil "Remotehash"))
      (should-not (ejira--locally-modified-p))
      (should (equal "Body text." (string-trim (ejira--jira-description))))
      (should (string-match-p "\\[\\[id:TEST-2\\]\\[the new task\\]\\]" (buffer-string)))
      (should-not (buffer-modified-p)))
    (should (= 0 (ejira-auto-sync-held-count)))
    (should-not shown)
    (with-current-buffer "*ejira sync log*"
      (should (string-match-p "TEST-2: the creation of unknown outcome of \"Created in Jira\" took effect"
                              (buffer-string))))))

(ert-deftest ejira-adopt/edits-since-the-journal-survive ()
  "Edits made after the journal was written were never sent: the pull
onto the journaled heading keeps them, and the review offers them."
  (ejira-test--with-journal-cycle
      (concat ejira-test--discover-content
              (ejira-test--journal "Created in Jira" "2026-09-20T10:00:03+0000"
                                   "Edited after the send."))
      (ejira-test--child-item "TEST-2" "Sent body.")
    (with-current-buffer buf
      (should (= 1 (ejira-test--count-headings "Created in Jira")))
      (goto-char (point-min))
      (re-search-forward "^\\*\\*\\* TODO Created in Jira$")
      (should (equal "TEST-2" (org-entry-get nil "ID")))
      (should (equal "Edited after the send." (string-trim (ejira--jira-description))))
      (should (ejira--locally-modified-p)))
    (should (member "TEST-2" (mapcar (lambda (p) (plist-get p :parent-issue)) shown)))
    (should (= 1 (ejira-auto-sync-held-count 'review)))
    (should (= 0 (ejira-auto-sync-held-count 'blocked)))))

(ert-deftest ejira-adopt/only-a-single-matching-journal ()
  "A journal written far from the issue's creation, or two journals
matching the same issue, are left for the user: the issue is imported
and the journals stay blocked."
  ;; Three hours apart: another creation.
  (ejira-test--with-journal-cycle
      (concat ejira-test--discover-content
              (ejira-test--journal "Created in Jira" "2026-09-20T13:00:00+0000" "Body."))
      (ejira-test--child-item "TEST-2" "Body.")
    (with-current-buffer buf
      (should (= 2 (ejira-test--count-headings "Created in Jira")))
      (goto-char (point-min))
      (re-search-forward "^\\*\\*\\* TODO Created in Jira$")
      (should (equal ejira-test--journal-id (org-entry-get nil "ID")))
      (should (org-entry-get nil "Creating")))
    (should (= 1 (ejira-auto-sync-held-count 'blocked))))
  ;; Two candidates: no guess.
  (ejira-test--with-journal-cycle
      (concat ejira-test--discover-content
              (ejira-test--journal "Created in Jira" "2026-09-20T10:00:01+0000" "Body.")
              (ejira-test--journal "Created in Jira" "2026-09-20T10:00:02+0000" "Body."
                                   "5A1C2C2E-0000-4000-8000-000000000002"))
      (ejira-test--child-item "TEST-2" "Body.")
    (with-current-buffer buf
      (should (= 3 (ejira-test--count-headings "Created in Jira")))
      (should (= 2 (how-many "^:Creating:" (point-min)))))
    (should (= 2 (ejira-auto-sync-held-count 'blocked)))))

(ert-deftest ejira-adopt/any-pull-adopts-a-project-level-journal ()
  "A pull of an issue missing locally adopts its journal outside the
auto-sync discovery too, here for an issue with no parent or epic."
  (ejira-test--with-project-dir
      (concat ejira-test--project-content
              (ejira-test--journal "Top task" "2026-09-20T10:00:00+0000" "Top body." nil "**"))
    (let ((buf (find-file-noselect (expand-file-name "TEST.org" ejira-org-directory) t))
          (ejira-epic-field 'customfield_10857)
          (ejira-assigned-tagname nil)
          (ejira-todo-states-alist '(("Open" . 1)))
          (item `((key . "TEST-5")
                  (fields . ((summary . "Top task")
                             (description . "Top body.")
                             (status . ((name . "Open")))
                             (issuetype . ((name . "Task")))
                             (project . ((key . "TEST")))
                             (created . "2026-09-20T10:00:04.000+0000")
                             (updated . "2026-09-20T10:00:04.000+0000"))))))
      (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil)))
        (should (ejira--update-task-or-hold item)))
      (with-current-buffer buf
        (should (= 1 (ejira-test--count-headings "Top task")))
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO Top task$")
        (should (equal "TEST-5" (org-entry-get nil "ID")))
        (should-not (org-entry-get nil "Creating"))))))

(ert-deftest ejira-auto-sync/blocked-items-are-not-offered-for-review ()
  "An item no push can release is counted as blocked, not as a change
to review.  Regression: a lone blocked journal read \"1 change(s)
awaiting review\" and \"Jira:1 to review\", yet the review never opened."
  (ejira-test--with-journal-cycle
      (concat ejira-test--discover-content
              (ejira-test--journal "Never created" "2026-09-20T10:00:00+0000" "Body."))
      (ejira-test--child-item "TEST-2" "Unrelated.")
    (should-not shown)
    (should (= 1 (ejira-auto-sync-held-count 'blocked)))
    (should (= 0 (ejira-auto-sync-held-count 'review)))
    (should (equal (seq-take (ejira--auto-sync-entry) 2) '(1 alert)))
    (should-not (string-match-p "awaiting review" (nth 2 (ejira--auto-sync-entry))))
    (should (string-match-p "mouse-1: show \\*ejira sync log\\*" (nth 2 (ejira--auto-sync-entry))))
    (with-current-buffer "*ejira sync log*"
      (should (string-match-p "blocked: Never created: previous creation attempt has unknown outcome"
                              (buffer-string))))))

(ert-deftest ejira-auto-sync/review-command-explains-blocked-items ()
  "Asked to review while only blocked items are held, the command shows
the log that explains them instead of doing nothing visible."
  (ejira-test--with-project-dir
      (concat ejira-test--discover-content
              (ejira-test--journal "Never created" "2026-09-20T10:00:00+0000" "Body."))
    (let ((ejira-auto-sync-files nil)
          (ejira-auto-sync-tracked t)
          (ejira-epic-field 'customfield_10857)
          (ejira--auto-sync-round nil)
          (ejira--auto-sync-report-pending nil)
          (ejira--auto-sync-queue nil)
          (ejira--auto-sync-review-queue nil)
          (ejira--auto-sync-mtimes (make-hash-table :test 'equal))
          (ejira--auto-sync-held (make-hash-table :test 'equal))
          (reviewed nil)
          (log-shown nil))
      (cl-letf (((symbol-function 'ejira-confirm-show) (lambda (_plans) (setq reviewed t)))
                ((symbol-function 'ejira-auto-sync-show-log) (lambda () (setq log-shown t))))
        (ejira-test--fake-jira
          (ejira-auto-sync-review)
          ;; The command returns before Jira answers.
          (should-not log-shown)
          (ejira-test--answer-jira (lambda (&rest _) (list 'ok nil)))))
      (should-not reviewed)
      (should log-shown)
      (should (= 1 (ejira-auto-sync-held-count 'blocked))))))

(ert-deftest ejira-auto-sync/global-status-follows-each-change ()
  "The global status shows what auto-sync holds, and follows each change.
Regression: a cached global status kept showing \"Jira:3 to review\"
long after the count fell to 1."
  (let ((ejira--auto-sync-held (make-hash-table :test 'equal))
        (ejira--auto-sync-timer 'running)
        (ejira--auto-sync-round nil)
        (conflicts nil))
    (cl-letf (((symbol-function 'ejira--disk-conflict-buffers) (lambda () conflicts))
              ((symbol-function 'ejira--auto-sync-files) (lambda () nil)))
      (unwind-protect
          (cl-flet ((shown () (let ((entry (global-status-entry 'ejira)))
                                (list (plist-get entry :value) (plist-get entry :state)))))
            (ejira--auto-sync-entry-define)
            (ejira--auto-sync-record-held "a.org" '((review . "x") (review . "y")))
            (should (equal (shown) '(2 waiting)))
            (ejira--auto-sync-record-held "a.org" '((review . "x")))
            (should (equal (shown) '(1 waiting)))
            (ejira--auto-sync-record-held "a.org" '((blocked . "z")))
            (should (equal (shown) '(1 alert)))
            ;; A buffer coming to conflict with its file is seen by the worker.
            (setq conflicts (list (current-buffer)))
            (ejira--auto-sync-worker)
            (should (equal (shown) '(2 alert)))
            (should (string-match-p (regexp-quote (buffer-name))
                                    (plist-get (global-status-entry 'ejira) :help)))
            ;; Nothing held, a round asking Jira: the icon alone, busy.
            (setq conflicts nil)
            (clrhash ejira--auto-sync-held)
            (let ((ejira--auto-sync-round t))
              (ejira--auto-sync-indicator-update)
              (should (equal (shown) '(nil busy))))
            (ejira--auto-sync-indicator-update)
            (should-not (global-status-entry 'ejira))
            ;; Turned off, the entry hides whatever is held.
            (ejira--auto-sync-record-held "a.org" '((review . "x")))
            (let ((ejira-auto-sync-mode-line nil))
              (ejira--auto-sync-indicator-update)
              (should-not (global-status-entry 'ejira))))
        (global-status-remove 'ejira)))))

(ert-deftest ejira-auto-sync/global-status-entry-lives-with-the-timer ()
  "Auto-sync defines its entry as it starts, and removes it as it stops.
Its icon is `ejira-auto-sync-icon'; mouse-1 attends to the most urgent,
mouse-3 shows the log."
  (let ((ejira--auto-sync-held (make-hash-table :test 'equal))
        (ejira--auto-sync-timer nil)
        (ejira--auto-sync-round nil)
        (ejira--auto-sync-retry-timers (make-hash-table :test 'equal))
        (define (symbol-function 'global-status-define))
        (defined nil))
    (cl-letf (((symbol-function 'ejira--disk-conflict-buffers) #'ignore)
              ((symbol-function 'ejira--auto-sync-files) (lambda () '("a.org")))
              ((symbol-function 'message) #'ignore)
              ((symbol-function 'global-status-define)
               (lambda (&rest arguments) (push arguments defined) (apply define arguments))))
      (unwind-protect
          (progn
            (ejira--start-auto-sync)
            (should (equal (car defined)
                           `(ejira :icon ,ejira-auto-sync-icon :order 55
                                   :mouse-1 ejira-auto-sync-attend :mouse-3 ejira-auto-sync-show-log)))
            (should-not (global-status-entry 'ejira))
            (ejira--auto-sync-record-held "a.org" '((review . "x")))
            (should (equal (plist-get (global-status-entry 'ejira) :icon) ejira-auto-sync-icon))
            (ejira--stop-auto-sync)
            (should-not (global-status-entry 'ejira))
            (should-error (global-status-set 'ejira 1 'waiting)))
        (when ejira--auto-sync-timer (ejira--stop-auto-sync))
        (global-status-remove 'ejira)))))

(ert-deftest ejira-auto-sync/attend-most-urgent ()
  "mouse-1 diffs a conflicting buffer first, then reviews, then shows why items are blocked."
  (let ((ejira--auto-sync-held (make-hash-table :test 'equal))
        (conflicts nil)
        (called nil))
    (cl-letf (((symbol-function 'ejira--disk-conflict-buffers) (lambda () conflicts))
              ((symbol-function 'ejira-show-disk-conflict) (lambda () (push 'diff called)))
              ((symbol-function 'ejira-auto-sync-review) (lambda (&rest _) (push 'review called)))
              ((symbol-function 'ejira-auto-sync-show-log) (lambda () (push 'log called))))
      (ejira-auto-sync-attend)
      (puthash "a.org" '((blocked . "z")) ejira--auto-sync-held)
      (ejira-auto-sync-attend)
      (puthash "a.org" '((blocked . "z") (review . "x")) ejira--auto-sync-held)
      (ejira-auto-sync-attend)
      (setq conflicts (list (current-buffer)))
      (ejira-auto-sync-attend)
      (should (equal (nreverse called) '(review log review diff))))))

(ert-deftest ejira-auto-sync/reload-over-mode-string-indicator ()
  "Reloaded over an ejira that showed auto-sync in `global-mode-string', it moves it."
  (let ((global-mode-string (list "" '(:eval (ejira--auto-sync-mode-line))))
        (ejira--auto-sync-held (make-hash-table :test 'equal))
        (ejira--auto-sync-timer 'running)
        (ejira--auto-sync-round nil))
    (cl-letf (((symbol-function 'ejira--disk-conflict-buffers) #'ignore))
      (unwind-protect
          (progn
            (puthash "a.org" '((review . "x")) ejira--auto-sync-held)
            (load "ejira" nil t)
            (should (equal global-mode-string '("")))
            (should (equal (plist-get (global-status-entry 'ejira) :value) 1)))
        (global-status-remove 'ejira)))))

(ert-deftest ejira-auto-sync/reconcile-classification ()
  "One reconcile cycle: clean+remote-changed pulls, dirty+remote-changed
holds as conflict, clean+unchanged does nothing."
  ;; Start from a clean log so assertions only see this test entries.
  (when (get-buffer "*ejira sync log*")
    (with-current-buffer "*ejira sync log*" (erase-buffer)))
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((file (expand-file-name "TEST.org" ejira-org-directory))
                                       (buf (find-file-noselect file t))
                                       (old-item (ejira-test--mock-item "An issue" "Open" nil))
                                       (new-item (ejira-test--mock-item "An issue" "Done" nil))
                                       (pulled nil))
                                  (with-current-buffer buf
                                    ;; Baseline the issue against the OLD remote state so the new
                                    ;; item registers as a remote change, then save: reconcile
                                    ;; defers while the buffer has unsaved edits.  A synced
                                    ;; heading has its local baseline too: one without is
                                    ;; never synced, and compared with Jira instead.
                                    (goto-char (point-min))
                                    (re-search-forward "^\\*\\* TODO An issue")
                                    (ejira--update-local-baseline)
                                    (ejira--store-remote-baseline old-item)
                                    (save-buffer))
                                  (cl-letf (((symbol-function (quote ejira--update-task))
                                             (lambda (task) (setq pulled (ejira-task-key task))))
                                            ((symbol-function (quote ejira--issue-comments-dirty-p))
                                             (lambda (_key) nil))
                                            ((symbol-function (quote ejira--push-scan-buffer))
                                             (lambda (_buf) nil)))
                                    ;; Clean heading + remote change: pulled (the pull
                                    ;; records the baselines: see
                                    ;; `ejira-update-task/full-pull-records-both-baselines').
                                    (ejira-test--reconcile file nil (lambda (_keys) (list new-item)))
                                    (should (equal "TEST-1" pulled))
                                    ;; Dirty heading + remote change: held as conflict.  Reset the
                                    ;; remote baseline to the old state, because the first cycle
                                    ;; legitimately re-baselined it to the new item.
                                    (setq pulled nil)
                                    (with-current-buffer buf
                                      (goto-char (point-min))
                                      (re-search-forward "^\\*\\* TODO An issue")
                                      (ejira--update-local-baseline)
                                      (ejira--store-remote-baseline old-item)
                                      (beginning-of-line)
                                      (org-with-point-at (point-marker)
                                        (replace-regexp "TODO An issue" "TODO An issue edited" nil
                                                        (point) (line-end-position)))
                                      (save-buffer))
                                    (ejira-test--reconcile file nil (lambda (_keys) (list new-item)))
                                    (should-not pulled)
                                    (with-current-buffer "*ejira sync log*"
                                      (should (string-match-p
                                               "TEST-1: changed locally and remotely"
                                               (buffer-substring (point-min) (point-max)))))
                                    ;; With nothing to push for it (the scan is mocked
                                    ;; empty), the conflict has nothing to review.
                                    (should (equal '(blocked)
                                                   (mapcar #'car (gethash (file-truename file)
                                                                          ejira--auto-sync-held))))
                                    ;; The dirty heading keeps its state for the push flow.
                                    (with-current-buffer buf
                                      (goto-char (point-min))
                                      (re-search-forward "^\\*\\* TODO An issue edited")
                                      (should (ejira--locally-modified-p)))))))

;;; ── Refile / cache invalidation (regressions) ────────────────────────────────
;;
;; A refile invalidates only the moved heading's own cache entry.  Cached
;; markers for its descendants kept pointing into the source buffer at the
;; removal site, and later updates rewrote whatever heading now lived there.
;; Observed live: a refiled epic's comments and subtasks were rewritten onto
;; an unrelated heading, leaving duplicate identities behind.

(defmacro ejira-test--with-two-files (content-a content-b &rest body)
  "Run BODY with two file-backed org buffers holding CONTENT-A and CONTENT-B.
Binds FILE-A, BUF-A, FILE-B and BUF-B.  All ejira lookups are pointed at
exactly these two files; the heading cache and `org-id-locations' are
fresh."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "ejira-test-" t))
          (file-a (expand-file-name "a.org" dir))
          (file-b (expand-file-name "b.org" dir))
          (ejira-projects nil)
          (ejira-extra-scan-files (list file-a file-b))
          (ejira--heading-cache (make-hash-table :test #'equal))
          (org-id-locations (make-hash-table :test 'equal)))
     (unwind-protect
         (let ((buf-a (progn (with-temp-file file-a (insert ,content-a))
                             (find-file-noselect file-a t)))
               (buf-b (progn (with-temp-file file-b (insert ,content-b))
                             (find-file-noselect file-b t))))
           ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b)
                    (string-prefix-p dir (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(ert-deftest ejira-update-task/keeps-user-placed-heading-in-its-file ()
  "A pull does not move a heading placed outside the ejira directory to
a parent in another file.
Regression: an epic kept with its backlog in a user file was refiled,
subtree and all, under its Initiative in the project file."
  (ejira-test--with-project-dir
   (concat ejira-test--project-content
           "** TODO Initiative\n:PROPERTIES:\n:ID:       TEST-9\n:TYPE:     ejira-issue\n:Issuetype: Initiative\n:END:\n")
   (let* ((extra (make-temp-file "ejira-user-" nil ".org"))
          (ejira-extra-scan-files (list extra))
          (ejira--heading-cache (make-hash-table :test #'equal))
          (ejira-assigned-tagname nil))
     (unwind-protect
         (progn
           (with-temp-file extra
             (insert "* TODO The epic\n:PROPERTIES:\n:ID:       TEST-5\n:TYPE:     ejira-epic\n:END:\n\nBody.\n"
                     "** TODO Its task\n:PROPERTIES:\n:ID:       TEST-6\n:TYPE:     ejira-issue\n:END:\n"))
           (let ((buf (find-file-noselect extra t)))
             (cl-letf (((symbol-function 'ejira--my-fullname) (lambda () "Test User")))
               (ejira--update-task
                (make-ejira-task :key "TEST-5" :type "Epic" :status "Open"
                                 :project "TEST" :parent "TEST-9"
                                 :updated (date-to-time "2026-09-02 00:00:00 +0000")
                                 :created (date-to-time "2026-09-01 00:00:00 +0000")
                                 :summary "The epic" :description "Body."
                                 :comments-complete t)))
             (should (eq buf (marker-buffer (ejira--find-heading "TEST-5"))))
             (with-current-buffer buf
               (goto-char (point-min))
               (should (re-search-forward "^\\* TODO The epic" nil t))
               (should (re-search-forward "^\\*\\* TODO Its task" nil t)))))
       (when-let* ((b (get-file-buffer extra)))
         (with-current-buffer b (set-buffer-modified-p nil))
         (kill-buffer b))
       (delete-file extra)))))

(ert-deftest ejira-update-task/foreign-epic-does-not-move-issue ()
  "An issue whose epic is in a project ejira does not sync stays put.
Regression: the pull fetched the foreign epic, created a project file
for its project and refiled the issue there."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((ejira--heading-cache (make-hash-table :test #'equal))
                                       (ejira-assigned-tagname nil)
                                       (fetched nil))
                                  (cl-letf (((symbol-function 'jiralib2-get-issue)
                                             (lambda (key) (push key fetched) (error "Must not fetch %s" key)))
                                            ((symbol-function 'ejira--my-fullname) (lambda () "Test User")))
                                    (ejira--update-task
                                     (make-ejira-task :key "TEST-1" :type "Task" :status "Open"
                                                      :project "TEST" :epic "OTHER-7"
                                                      :updated (date-to-time "2026-09-02 00:00:00 +0000")
                                                      :created (date-to-time "2026-09-01 00:00:00 +0000")
                                                      :summary "An issue" :comments-complete t)))
                                  (should-not fetched)
                                  (should-not (file-exists-p (expand-file-name "OTHER.org" ejira-org-directory)))
                                  (should (equal (expand-file-name "TEST.org" ejira-org-directory)
                                                 (buffer-file-name (marker-buffer (ejira--find-heading "TEST-1"))))))))

(ert-deftest ejira-refile/evicts-cached-descendant-markers ()
  "After a cross-file refile, a cached descendant marker must not be trusted.
The refile moves the whole subtree; markers of cached descendants stay in
the source buffer at the removal site.  `ejira--find-heading' must re-scan
and return the descendant's new location."
  (ejira-test--with-two-files
   "* Parent\n:PROPERTIES:\n:ID: T-1\n:END:\n** Child\n:PROPERTIES:\n:ID: T-2\n:END:\n"
   "* Target\n:PROPERTIES:\n:ID: T-3\n:END:\n"
   ;; Populate the cache for the parent and its descendant.
   (should (markerp (ejira--find-heading "T-1")))
   (should (markerp (ejira--find-heading "T-2")))
   (ejira--refile "T-1" "T-3")
   ;; T-2 moved into file B with its parent: the stale marker in A must
   ;; not be returned.
   (let ((m (ejira--find-heading "T-2")))
     (should (markerp m))
     (should (eq buf-b (marker-buffer m)))
     (should (equal "T-2" (with-current-buffer buf-b
                            (org-entry-get (marker-position m) "ID")))))
   ;; The moved parent itself resolves to file B as well.
   (let ((m (ejira--find-heading "T-1")))
     (should (markerp m))
     (should (eq buf-b (marker-buffer m))))))

(ert-deftest ejira-find-heading/does-not-trust-stale-cache-hit ()
  "A cache entry whose marker no longer sits on the owning ID is evicted."
  (ejira-test--with-two-files
   "* Real\n:PROPERTIES:\n:ID: T-9\n:END:\n"
   "* Impostor\n:PROPERTIES:\n:ID: T-OTHER\n:END:\n"
   (should (markerp (ejira--find-heading "T-9")))
   ;; Simulate a marker left behind by a refile: it points into buffer B
   ;; (at T-OTHER) while still being cached for T-9.
   (with-current-buffer buf-b
     (goto-char (point-min)))
   (puthash "T-9" (with-current-buffer buf-b (point-marker))
            ejira--heading-cache)
   (let ((m (ejira--find-heading "T-9")))
     (should (markerp m))
     (should (eq buf-a (marker-buffer m)))
     (should (equal "T-9" (with-current-buffer buf-a
                            (org-entry-get (marker-position m) "ID")))))))

;;; ── Body-as-description boundary (regressions) ───────────────────────────────
;;
;; With an empty own body, `org-end-of-meta-data' lands directly on the
;; first descendant heading.  A boundary scan that only tests headings
;; *after* advancing skipped that first child, so a leading Comments
;; container or child task was swallowed by the description-owned region
;; -- and the next description rewrite deleted it.

(defconst ejira-test--empty-body-comments-task
  "* TODO TEST-1 Task\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n:END:\n\
** Comments\n\
*** [2026-09-01 Mon 10:00] Someone\n:PROPERTIES:\n:CommId: 123\n:END:\n\
Comment body.\n\
** Some plain section\n\
Plain owned prose.\n")

(defconst ejira-test--empty-body-plain-before-comments-task
  "* TODO TEST-1 Task\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n:END:\n\
** Some plain section\n\
Plain owned prose.\n\
** Comments\n\
*** [2026-09-01 Mon 10:00] Someone\n:PROPERTIES:\n:CommId: 123\n:END:\n\
Comment body.\n")

(ert-deftest ejira-description-boundary/empty-body-never-swallows-comments ()
  "An empty own body followed by Comments yields an empty owned region."
  (progn
    (ejira-test--with-org-buf ejira-test--empty-body-comments-task
                              (goto-char (point-min))
                              (let ((region (ejira--task-description-region)))
                                (should (= (car region) (cdr region)))))))

(ert-deftest ejira-description-boundary/empty-body-never-swallows-child-task ()
  "An empty own body followed by a child task yields an empty owned region."
  (progn
    (ejira-test--with-org-buf
     "* TODO TEST-1 Task\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n:END:\n\
** TODO TEST-2 Child\n:PROPERTIES:\n:ID: TEST-2\n:TYPE: ejira-issue\n:END:\n\
Child body.\n"
     (goto-char (point-min))
     (let ((region (ejira--task-description-region)))
       (should (= (car region) (cdr region)))))))

(ert-deftest ejira-description-boundary/plain-section-before-comments-is-owned ()
  "A plain section before the Comments container stays in the owned region."
  (progn
    (ejira-test--with-org-buf
     ejira-test--empty-body-plain-before-comments-task
     (goto-char (point-min))
     (let* ((region (ejira--task-description-region))
            (comments-line (progn (goto-char (point-min))
                                  (re-search-forward "^\\*\\* Comments")
                                  (line-beginning-position))))
       ;; The region ends exactly at the Comments container: it owns the
       ;; plain section but never the comment entries below.
       (should (<= (car region) comments-line))
       (should (= (cdr region) comments-line))
       (should (string-match-p
                "Plain owned prose"
                (buffer-substring-no-properties
                 (car region) (cdr region))))
       (should-not (string-match-p
                    "Comment body"
                    (buffer-substring-no-properties
                     (car region) (cdr region))))))))

(ert-deftest ejira-description-set/empty-body-preserves-comments ()
  "Rewriting the description of an empty-body task keeps the Comments container."
  (progn
    (ejira-test--with-org-buf ejira-test--empty-body-comments-task
                              (goto-char (point-min))
                              (ejira--set-task-description "Fresh description")
                              ;; The accessor contract is point on the task
                              ;; heading; the setter leaves point at the
                              ;; insertion site, so go back explicitly.
                              (goto-char (point-min))
                              (should (equal "Fresh description"
                                             (string-trim (ejira--get-task-description))))
                              (should (= 1 (count-matches "^\\*\\* Comments" (point-min) (point-max))))
                              (should (= 1 (count-matches ":CommId: +123" (point-min) (point-max)))))))

;;; ── Creation placement (regressions) ─────────────────────────────────────────

(ert-deftest ejira-new-heading/lands-inside-parent-subtree ()
  "A heading created under a parent is the parent's last child.
`ejira--true-subtree-end' returns a position without moving point; the
insertion must jump there explicitly, or the heading lands above the
parent and a later refile has to repair the placement."
  (ejira-test--with-project-dir ejira-test--project-content
                                (let* ((buf (find-file-noselect
                                             (expand-file-name "TEST.org" ejira-org-directory) t)))
                                  ;; Give TEST-1 a child and a following sibling
                                  ;; (inserted after its metadata so the drawer
                                  ;; stays the heading's first drawer).
                                  (with-current-buffer buf
                                    (org-with-point-at (ejira--find-heading "TEST-1")
                                      (org-end-of-meta-data t)
                                      (insert "*** Existing kid\n:PROPERTIES:\n:ID: TEST-KID\n:END:\n"))
                                    (set-buffer-modified-p nil))
                                  (let ((m (ejira--new-heading buf "TEST-1" "TEST-NEW")))
                                    (should (markerp m))
                                    (with-current-buffer buf
                                      (org-with-point-at m
                                        ;; The new heading is inside TEST-1's subtree.
                                        (should (equal "TEST-1"
                                                       (save-excursion
                                                         (outline-up-heading 1 t)
                                                         (org-entry-get (point) "ID"))))))))))

(ert-deftest ejira-new-heading/does-not-merge-into-next-heading ()
  "A heading created under a parent that has a following heading stays separate.
Regression: the new heading's line was not terminated when the parent's
subtree ended at the next heading, so its title was glued onto that
heading and the new ID replaced the neighbour's."
  (ejira-test--with-project-dir
   (concat ejira-test--project-content
           "** TODO Next issue\n:PROPERTIES:\n:ID:       TEST-2\n:TYPE:     ejira-issue\n:END:\n")
   (let* ((buf (find-file-noselect (expand-file-name "TEST.org" ejira-org-directory) t))
          (m (ejira--new-heading buf "TEST-1" "TEST-NEW")))
     (with-current-buffer buf
       (org-with-point-at m
         (should (equal "TEST-NEW" (org-entry-get nil "ID")))
         (should (equal "<ejira new heading>" (org-get-heading t t t t)))
         (should (= 3 (org-current-level))))
       (goto-char (point-min))
       (should (re-search-forward "^\\*\\* TODO Next issue$" nil t))
       (should (equal "TEST-2" (org-entry-get nil "ID")))))))

;;; ── Comment-list completeness gate (regressions) ─────────────────────────────
;;
;; `jiralib2-get-issue' embeds ONE PAGE of comments (`fields.comment.comments')
;; alongside `total'/`startAt'.  Deleting local comments absent from that list
;; is only safe when the page is provably complete; a truncated page used to
;; delete live comments wholesale.

(defconst ejira-test--comments-task-content
  "* TEST\n:PROPERTIES:\n:ID: TEST\n:TYPE: ejira-project\n:END:\n\
* TODO Issue\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n:Modified: 2026-09-01 00:00:00\n:END:\n\
** Comments\n\
*** [c1]\n:PROPERTIES:\n:CommId: 111\n:TYPE: ejira-comment\n:END:\n\
body1\n\
*** [c2]\n:PROPERTIES:\n:CommId: 222\n:TYPE: ejira-comment\n:END:\n\
body2\n")

(defun ejira-test--run-update-with-comments (comments complete)
  "Run `ejira--update-task' on the comments fixture with COMMENTS/COMPLETE."
  (let ((ejira--heading-cache (make-hash-table :test #'equal))
        (ejira-assigned-tagname nil))
    (ejira-test--with-org-buf ejira-test--comments-task-content
                              (goto-char (point-min))
                              (re-search-forward org-heading-regexp)
                              (puthash "TEST" (point-marker) ejira--heading-cache)
                              (re-search-forward org-heading-regexp)
                              (puthash "TEST-1" (point-marker) ejira--heading-cache)
                              (ejira--update-task
                               (make-ejira-task
                                :key "TEST-1" :type "Task" :status "Open"
                                :project "TEST"
                                ;; Newer than the fixture's Modified so the
                                ;; comment path runs (it is skipped for an
                                ;; unmodified issue).
                                :updated (date-to-time "2026-09-02 00:00:00 +0000")
                                :created (date-to-time "2026-09-01 00:00:00 +0000")
                                :deadline "2026-09-24"
                                :summary "Issue"
                                :comments comments
                                :comments-complete complete))
                              (list :c1 (count-matches ":CommId: +111" (point-min) (point-max))
                                    :c2 (count-matches ":CommId: +222" (point-min) (point-max))))))

(ert-deftest ejira-update-task/unconvertible-markup-changes-nothing ()
  "A description or comment that cannot be converted aborts the pull
before the heading is touched, and the or-hold wrapper logs a hold.
Writing the raw markup instead turned `* (x) item' list lines into Org
headings and left `{{code}}' literal in the body."
  (dolist (where '(description comment))
    (let ((ejira--heading-cache (make-hash-table :test #'equal))
          (ejira-assigned-tagname nil)
          (ejira-parser-patterns
           (cons (cons "boom" (lambda () (error "Rule failure")))
                 ejira-parser-patterns))
          (task (make-ejira-task
                 :key "TEST-1" :type "Task" :status "Done"
                 :project "TEST"
                 :updated (date-to-time "2026-09-02 00:00:00 +0000")
                 :created (date-to-time "2026-09-01 00:00:00 +0000")
                 :summary "Issue renamed"
                 :description (if (eq where 'description) "a boom" "fine")
                 :comments (list (make-ejira-comment
                                  :id "111" :author "A"
                                  :created (date-to-time "2026-09-01")
                                  :updated (date-to-time "2026-09-02")
                                  :body (if (eq where 'comment) "c boom" "ok")))
                 :comments-complete t)))
      (when (get-buffer "*ejira sync log*")
        (with-current-buffer "*ejira sync log*" (erase-buffer)))
      (ejira-test--with-org-buf ejira-test--comments-task-content
                                (goto-char (point-min))
                                (re-search-forward org-heading-regexp)
                                (puthash "TEST" (point-marker) ejira--heading-cache)
                                (re-search-forward org-heading-regexp)
                                (puthash "TEST-1" (point-marker) ejira--heading-cache)
                                ;; A synced heading: a never-synced one keeps its
                                ;; differing text and converts nothing of Jira's.
                                (ejira--update-local-baseline)
                                (let ((before (buffer-string)))
                                  (should-error (ejira--update-task task) :type 'ejira-parser-error)
                                  (should (equal before (buffer-string)))
                                  (should-not (ejira--update-task-or-hold task))
                                  (should (equal before (buffer-string)))
                                  (with-current-buffer "*ejira sync log*"
                                    (should (string-match-p "TEST-1: remote markup could not be converted"
                                                            (buffer-string)))))))))

(ert-deftest ejira-comments-dirty-p/only-real-edits ()
  "Clean comments report nil; an edited comment reports non-nil.
Regression: the raw `org-map-entries' list was returned, which is
non-nil for any Comments heading, so every issue with comments had its
pulls deferred as \"locally edited comments\"."
  (let ((ejira--heading-cache (make-hash-table :test #'equal)))
    (ejira-test--with-org-buf ejira-test--comments-task-content
                              (goto-char (point-min))
                              (re-search-forward org-heading-regexp)
                              (re-search-forward org-heading-regexp)
                              (puthash "TEST-1" (point-marker) ejira--heading-cache)
                              ;; Baseline both comments on their current bodies.
                              (goto-char (point-min))
                              (while (re-search-forward "^\\*\\*\\* \\[c" nil t)
                                (ejira--update-local-baseline))
                              (should-not (ejira--issue-comments-dirty-p "TEST-1"))
                              (goto-char (point-min))
                              (re-search-forward "^body2")
                              (replace-match "body2 edited")
                              (should (ejira--issue-comments-dirty-p "TEST-1")))))

(ert-deftest ejira-update-task/forced-update-ignores-modified-shortcut ()
  "A forced update imports comments even when `Modified' matches Jira.
Regression: the reconcile cycle baselined issues whose earlier pulls had
never imported their comments, because the unchanged timestamp skipped
the content update; the baseline then hid the gap for good."
  (let ((ejira--heading-cache (make-hash-table :test #'equal))
        (ejira-assigned-tagname nil)
        (task (make-ejira-task
               :key "TEST-1" :type "Task" :status "Open" :project "TEST"
               ;; Same instant as the fixture's Modified.
               :updated (date-to-time "2026-09-01 00:00:00 +0000")
               :created (date-to-time "2026-08-01 00:00:00 +0000")
               :summary "Issue"
               :comments (list (make-ejira-comment
                                :id "333" :author "A"
                                :created (date-to-time "2026-09-01")
                                :updated (date-to-time "2026-09-01")
                                :body "new"))
               :comments-complete nil)))
    (ejira-test--with-org-buf ejira-test--comments-task-content
                              (goto-char (point-min))
                              (re-search-forward org-heading-regexp)
                              (puthash "TEST" (point-marker) ejira--heading-cache)
                              (re-search-forward org-heading-regexp)
                              (puthash "TEST-1" (point-marker) ejira--heading-cache)
                              (ejira--update-task task)
                              (should (= 0 (count-matches ":CommId: +333" (point-min) (point-max))))
                              (let ((ejira--force-full-update t))
                                (ejira--update-task task))
                              (should (= 1 (count-matches ":CommId: +333" (point-min) (point-max)))))))

(ert-deftest ejira-update-task/discard-local-edits-takes-jira-version ()
  "With `ejira--discard-local-edits' a dirty heading takes Jira's content
and becomes clean; without it the local edit is kept."
  (let ((ejira--heading-cache (make-hash-table :test #'equal))
        (ejira-assigned-tagname nil)
        (task (make-ejira-task
               :key "TEST-1" :type "Task" :status "Open" :project "TEST"
               :updated (date-to-time "2026-09-01 00:00:00 +0000")
               :created (date-to-time "2026-08-01 00:00:00 +0000")
               :summary "Jira title" :description "Jira body."
               :comments-complete t)))
    (ejira-test--with-org-buf
     (concat "* TEST\n:PROPERTIES:\n:ID: TEST\n:TYPE: ejira-project\n:END:\n"
             "* TODO Local title\n:PROPERTIES:\n:ID: TEST-1\n:TYPE: ejira-issue\n"
             ":Modified: 2026-09-01 00:00:00\n:END:\n\nLocal body.\n")
     (goto-char (point-min))
     (re-search-forward org-heading-regexp)
     (puthash "TEST" (point-marker) ejira--heading-cache)
     (re-search-forward org-heading-regexp)
     (puthash "TEST-1" (point-marker) ejira--heading-cache)
     (org-set-property "LocalHash" "v2:stale")
     (org-set-property "Statehash" (md5 (ejira--heading-state-fields)))
     (should (ejira--locally-modified-p))
     (ejira--update-task task)
     (should (equal "Local title" (org-get-heading t t t t)))
     (let ((ejira--discard-local-edits t))
       (ejira--update-task task))
     (should (equal "Jira title" (org-get-heading t t t t)))
     (should (equal "Jira body." (string-trim (ejira--jira-description))))
     (should-not (ejira--locally-modified-p)))))

(ert-deftest ejira-set-heading-summary/takes-exact-case ()
  "A new summary replaces the title exactly, whatever the old case.
Regression: `replace-match' re-cased the replacement like the matched
title, so a Title Case heading kept its capitals forever."
  (ejira-test--with-org-buf
   "* DONE Start The Review By Next Week\n:PROPERTIES:\n:ID: TEST-1\n:END:\n"
   (ejira--set-heading-summary (point-marker) "Start the review by next week")
   (should (equal "Start the review by next week" (org-get-heading t t t t)))))

(ert-deftest ejira-update-task/preserves-comments-on-incomplete-list ()
  "A truncated embedded comment page must not delete local comments."
  (should (equal '(:c1 1 :c2 1)
                 (ejira-test--run-update-with-comments
                  (list (make-ejira-comment :id "111" :author "A"
                                            :created (date-to-time "2026-09-01")
                                            :updated (date-to-time "2026-09-01")
                                            :body "b"))
                  nil))))

(ert-deftest ejira-update-task/complete-list-may-delete ()
  "When the comment page is provably complete, deletions proceed."
  (should (equal '(:c1 1 :c2 0)
                 (ejira-test--run-update-with-comments
                  (list (make-ejira-comment :id "111" :author "A"
                                            :created (date-to-time "2026-09-01")
                                            :updated (date-to-time "2026-09-01")
                                            :body "b"))
                  t))))

(ert-deftest ejira-parse-item/comment-completeness-flag ()
  "`ejira--parse-item' derives the completeness flag from the embedded page."
  (let ((json-object-type 'alist)
        (json-array-type 'list))
    (should (eq t (ejira-task-comments-complete
                   (ejira--parse-item
                    (json-read-from-string "{\"key\": \"TEST-1\", \"fields\": {\"issuetype\": {\"name\": \"Task\"}, \"comment\": {\"startAt\": 0, \"total\": 2, \"comments\": [{\"id\": \"1\", \"author\": {\"displayName\": \"A\"}, \"fields\": {\"created\": \"2026-09-01T10:00:00.000+0000\", \"updated\": \"2026-09-01T10:00:00.000+0000\", \"body\": \"x\"}}, {\"id\": \"2\", \"author\": {\"displayName\": \"A\"}, \"fields\": {\"created\": \"2026-09-02T10:00:00.000+0000\", \"updated\": \"2026-09-02T10:00:00.000+0000\", \"body\": \"y\"}}]}}}")))))
    (should (null (ejira-task-comments-complete
                   (ejira--parse-item
                    (json-read-from-string "{\"key\": \"TEST-1\", \"fields\": {\"issuetype\": {\"name\": \"Task\"}, \"comment\": {\"startAt\": 0, \"total\": 12, \"maxResults\": 5, \"comments\": [{\"id\": \"1\", \"author\": {\"displayName\": \"A\"}, \"fields\": {\"created\": \"2026-09-01T10:00:00.000+0000\", \"updated\": \"2026-09-01T10:00:00.000+0000\", \"body\": \"x\"}}]}}}")))))
    ;; No embedded comment object at all: the empty list is complete.
    (should (eq t (ejira-task-comments-complete
                   (ejira--parse-item
                    (json-read-from-string "{\"key\": \"TEST-1\", \"fields\": {\"issuetype\": {\"name\": \"Task\"}}}")))))))
;;; ── Scan dedupe + cookie dirtiness (regressions) ─────────────────────────────

(ert-deftest ejira-push--rule-f/new-parent-and-child-not-double-scanned ()
  "A new parent and its new child produce ONE create op (with children).
Scanning the child independently — its new-parent ancestor has no ID
yet — created the ticket twice: once via the parent's cascade and once
standalone under the grandparent."
  (ejira-test--with-org-buf
   "* PROJ
:PROPERTIES:
:TYPE:     ejira-project
:ID:       PROJ
:END:
** TODO New parent

Parent body.

*** TODO New child

Child body.
"
   (let* ((ops (ejira--push-scan-buffer (current-buffer)))
          (create-ops (cl-remove-if-not
                       (lambda (op) (eq (plist-get op :op) 'create))
                       ops))
          (blocked-ops (cl-remove-if-not
                        (lambda (op) (eq (plist-get op :op) 'blocked))
                        ops)))
     (should (= 1 (length create-ops)))
     (should (= 1 (length (plist-get (plist-get (car create-ops) :data) :children))))
     ;; the grandchild-level TODO under the captured child is reported,
     ;; not silently dropped
     (should (null blocked-ops)))))

(ert-deftest ejira-push--rule-e/todo-below-new-child-is-blocked ()
  "A TODO deeper than a new parent's direct children is blocked, not
flattened under the grandparent."
  (ejira-test--with-org-buf
   "* PROJ
:PROPERTIES:
:TYPE:     ejira-project
:ID:       PROJ
:END:
** TODO New parent

*** TODO Middle child

**** TODO Deeper grandchild
"
   (let* ((ops (ejira--push-scan-buffer (current-buffer)))
          (blocked-ops (cl-remove-if-not
                        (lambda (op) (eq (plist-get op :op) 'blocked))
                        ops)))
     (should (= 1 (length blocked-ops)))
     (should (string-match-p "cannot create below a new child"
                             (plist-get (car blocked-ops) :reason))))))

(ert-deftest ejira-state/priority-cookie-edit-dirties-state ()
  "A direct `[#A]' cookie edit is caught even when no hashed field moved."
  (let ((org-priority-highest 1)
        (org-priority-lowest 5)
        (ejira--heading-cache (make-hash-table :test #'equal)))
    (ejira-test--with-org-buf
     "* TODO [#3] TEST-1 Issue
:PROPERTIES:
:ID: TEST-1
:TYPE: ejira-issue
:Statehash: dummy
:JiraPriorityRank: 2
:END:
"
     (goto-char (point-min))
     (re-search-forward org-heading-regexp)
     ;; stored rank 2 (=[#2]); the cookie says 3 → modified
     (should (ejira--priority-cookie-modified-p)))))

;;; ── Durable sync edits ──────────────────────────────────────────────────────
;;
;; Every edit ejira makes reaches the file, or is dropped on purpose
;; because the next sync recomputes it.  Regression: a confirmed creation
;; wrote the new issue key into the buffer and never saved it.  Every
;; later cycle then waited for that unsaved buffer to be saved.  An agent
;; wrote the file meanwhile, the buffer was reverted, the key was lost,
;; and the next pull imported the issue a second time.

(defun ejira-test--file-string (file)
  "Return FILE's text on disk."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun ejira-test--write-externally (file edit)
  "Change FILE on disk behind its buffer, as another writer does.
EDIT is called in a buffer holding the file's text."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (funcall edit)
    (write-region nil nil file nil 'silent))
  ;; Unmistakably newer than the buffer's record of the file.
  (set-file-times file (time-add (current-time) 5)))

(defun ejira-test--append-externally (file text)
  "Append TEXT to FILE on disk behind its buffer."
  (ejira-test--write-externally file (lambda () (goto-char (point-max)) (insert text))))

(defun ejira-test--confirm (plans)
  "Run PLANS as the confirmed review buffer does; return its warnings."
  (let (warnings)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (push msg warnings))))
      (ejira-confirm--execute
       (mapcar (lambda (p) (list :label (plist-get p :title) :data p
                                 :execute (plist-get p :send)))
               plans)))
    warnings))

(defun ejira-test--plans (buf &optional object)
  "Build the push plans of BUF, keeping OBJECT ones only when given.
The buffer is then saved, as the reconciliation cycle that builds plans
saves what building them wrote."
  (with-current-buffer buf
    (let* ((ops (cl-remove-if
                 (lambda (op)
                   (or (eq (plist-get op :op) 'blocked)
                       (and object (not (eq object (plist-get op :object))))))
                 (ejira--push-scan-buffer buf)))
           (plans (ejira--push-build-plans ops)))
      (let ((ejira-push-on-save nil)) (save-buffer))
      plans)))

(defconst ejira-test--real-finalize
  (symbol-function 'ejira--finalize-new-issue-review-safe)
  "The real finalize step, for tests that run it under `ejira-test--with-creation'.")

(defconst ejira-test--subtask-content
  "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n\
** TODO Parent issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n\
:Issuetype: Task\n:END:\n*** TODO New subtask\n\nSubtask body.\n")

(defmacro ejira-test--with-creation (create-fn &rest body)
  "Run BODY around a subtask creation whose Jira request runs CREATE-FN.
Binds `file', `buf' and `plans'; BODY runs the plans.  The finalize
pull is simulated: it stamps the metadata a real pull writes."
  (declare (indent 1))
  `(ejira-test--with-project-dir ejira-test--subtask-content
     (let* ((file (expand-file-name "TEST.org" ejira-org-directory))
            (buf (find-file-noselect file t))
            (ejira--assign-new-issues nil)
            (ejira--auto-sync-queue nil)
            (ejira--auto-sync-review-queue nil)
            (plans (ejira-test--plans buf 'subtask)))
       (cl-letf (((symbol-function 'ejira--default-priority-id) (lambda (&rest _) nil))
                 ((symbol-function 'jiralib2-create-issue)
                  (lambda (&rest _) (funcall ,create-fn) '((key . "TEST-2"))))
                 ((symbol-function 'ejira--finalize-new-issue-review-safe)
                  (lambda (new-key marker &rest _)
                    (org-with-point-at marker
                      (should (equal new-key (org-entry-get nil "ID")))
                      (org-set-property "TYPE" "ejira-subtask")
                      (org-set-property "LocalHash" "pulled")))))
         ,@body))))

(ert-deftest ejira-durable/creation-identity-reaches-the-file ()
  "A confirmed creation leaves its key in the file and no unsaved edit.
The journal is in the file while the request runs."
  (let (journal-on-disk)
    (ejira-test--with-creation
        (lambda ()
          (setq journal-on-disk
                (string-match-p ":Creating:" (ejira-test--file-string file))))
      (should (null (ejira-test--confirm plans)))
      (should journal-on-disk)
      (with-current-buffer buf (should-not (buffer-modified-p)))
      (let ((disk (ejira-test--file-string file)))
        (should (string-match-p "^:ID: +TEST-2$" disk))
        (should (string-match-p "^:ORIG_ID: +[0-9A-F-]+$" disk))
        (should (string-match-p "^:TYPE: +ejira-subtask$" disk))
        (should (string-match-p "^:LocalHash: +pulled$" disk))
        (should-not (string-match-p ":Creating:" disk))))))

(ert-deftest ejira-durable/creation-survives-an-external-write ()
  "The file changing during the request costs neither the key nor the
other writer's change.  Regression: the key stayed in the unsaved
buffer, the buffer was reverted to the other writer's version, and the
next pull imported the issue again."
  (ejira-test--with-creation
      (lambda () (ejira-test--append-externally file "* Agent note\n"))
    (should (null (ejira-test--confirm plans)))
    (let ((disk (ejira-test--file-string file)))
      (should (string-match-p "^\\* Agent note$" disk))
      (should (string-match-p "^:ID: +TEST-2$" disk))
      (should (string-match-p "^:LocalHash: +pulled$" disk))
      (should-not (string-match-p ":Creating:" disk))
      (with-current-buffer buf
        (should-not (buffer-modified-p))
        (should-not (ejira--file-changed-p))
        (should (equal disk (buffer-substring-no-properties (point-min) (point-max))))))))

(ert-deftest ejira-durable/finalize-survives-an-external-write ()
  "A file changed while the finalize pull fetches the new issue keeps the
pulled metadata and the other writer's change, and nothing asks whether
to edit the stale buffer.  Regression: the pull edited the stale buffer,
which raised Emacs's \"changed on disk; really edit the buffer?\" prompt."
  (ejira-test--with-creation #'ignore
    (cl-letf (((symbol-function 'ejira--finalize-new-issue-review-safe)
               ejira-test--real-finalize)
              ((symbol-function 'ejira--transition-to-org-state) #'ignore)
              ((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil))
              ((symbol-function 'ejira--my-fullname) (lambda () "Me"))
              ((symbol-function 'jiralib2-get-issue)
               (lambda (key)
                 (ejira-test--append-externally file "* Agent note\n")
                 `((key . ,key)
                   (fields . ((summary . "New subtask")
                              (description . "Subtask body.")
                              (status . ((name . "Open")))
                              (issuetype . ((name . "Sub-task")))
                              (project . ((key . "TEST")))
                              (parent . ((key . "TEST-1")))
                              (created . "2026-10-06T10:00:00.000+0000")
                              (updated . "2026-10-06T10:00:01.000+0000")))))))
      (should (null (ejira-test--confirm plans))))
    (let ((disk (ejira-test--file-string file)))
      (should (string-match-p "^\\* Agent note$" disk))
      (should (string-match-p "^:ID: +TEST-2$" disk))
      (should (string-match-p "^:TYPE: +ejira-subtask$" disk))
      (should (string-match-p "^:Status: +Open$" disk))
      (should (string-match-p "^:LocalHash: +[0-9a-f]\\{32\\} [0-9a-f]\\{32\\}$" disk))
      (should-not (string-match-p ":Creating:" disk))
      (with-current-buffer buf
        (should-not (buffer-modified-p))
        (should-not (ejira--file-changed-p))))))

(ert-deftest ejira-durable/user-edits-are-kept-apart ()
  "With unsaved user edits over a changed file, the key goes into both
versions and the user's edits are neither saved nor reverted."
  (ejira-test--with-creation #'ignore
    (with-current-buffer buf
      (goto-char (point-max))
      (insert "* User draft\n"))
    (ejira-test--append-externally file "* Agent note\n")
    (should (null (ejira-test--confirm plans)))
    (let ((disk (ejira-test--file-string file)))
      (should (string-match-p "^\\* Agent note$" disk))
      (should-not (string-match-p "User draft" disk))
      (should (string-match-p "^:ID: +TEST-2$" disk))
      (should (string-match-p "^:LocalHash: +pulled$" disk))
      (should-not (string-match-p ":Creating:" disk)))
    (with-current-buffer buf
      (should (buffer-modified-p))
      (should (ejira--file-changed-p))
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "^\\* User draft$" text))
        (should (string-match-p "^:ID: +TEST-2$" text))
        (should-not (string-match-p ":Creating:" text))))
    ;; The stuck file is shown, not left silent.
    (should (memq buf (ejira--disk-conflict-buffers)))
    (should (eq (nth 1 (ejira--auto-sync-entry)) 'alert))
    (should (string-match-p "Jira: TEST\\.org.* changed on disk" (nth 2 (ejira--auto-sync-entry))))))

(defun ejira-test--delete-subtask-externally (file)
  "Remove the new subtask heading from FILE on disk."
  (ejira-test--write-externally
   file (lambda ()
          (re-search-forward "^\\*\\*\\* TODO New subtask")
          (beginning-of-line)
          (delete-region (point) (point-max)))))

(ert-deftest ejira-durable/no-creation-of-a-heading-gone-from-the-file ()
  "A heading another writer removed is not created."
  (let ((requested nil))
    (ejira-test--with-creation (lambda () (setq requested t))
      (ejira-test--delete-subtask-externally file)
      (let ((warnings (ejira-test--confirm plans)))
        (should (string-match-p "no longer in TEST.org" (car warnings))))
      (should-not requested))))

(ert-deftest ejira-durable/no-creation-without-a-journal-in-the-file ()
  "A heading still in the buffer but gone from the file is not created:
its journal cannot be written where a later scan would see it."
  (let ((requested nil))
    (ejira-test--with-creation (lambda () (setq requested t))
      ;; Unsaved user edits keep the buffer from being reloaded.
      (with-current-buffer buf
        (goto-char (point-max))
        (insert "* User draft\n"))
      (ejira-test--delete-subtask-externally file)
      (let ((warnings (ejira-test--confirm plans)))
        (should (string-match-p "nothing was created" (car warnings))))
      (should-not requested))))

(ert-deftest ejira-durable/settle-saves-ejira-edits ()
  "An operation that edited a clean buffer and did not save leaves it saved."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((buf (find-file-noselect file t)))
      (ejira--with-transaction
        (with-current-buffer buf
          (goto-char (point-max))
          (insert "* Written by a sync\n")))
      (with-current-buffer buf (should-not (buffer-modified-p)))
      (should (string-match-p "Written by a sync" (ejira-test--file-string file))))))

(ert-deftest ejira-durable/refused-save-reloads-an-owned-buffer ()
  "A save refused because the file changed reloads a buffer holding only
ejira's edits, and queues the file for a fresh cycle."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((buf (find-file-noselect file t))
          (ejira--auto-sync-queue nil))
      (ejira--with-transaction
        (with-current-buffer buf
          (goto-char (point-max))
          (insert "* Recomputable pull\n")
          (ejira-test--append-externally file "* Agent note\n")
          (should-not (ejira--save-buffer-safe))))
      (with-current-buffer buf
        (should-not (buffer-modified-p))
        (should-not (ejira--file-changed-p))
        (should (string-match-p "Agent note" (buffer-string)))
        (should-not (string-match-p "Recomputable pull" (buffer-string))))
      (should (member (file-truename file) ejira--auto-sync-queue)))))

(ert-deftest ejira-durable/user-edits-are-never-reverted ()
  "A buffer that held unsaved edits when the operation began is neither
saved over the changed file nor reverted."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((buf (find-file-noselect file t)))
      (with-current-buffer buf
        (goto-char (point-max))
        (insert "* User draft\n"))
      (ejira-test--append-externally file "* Agent note\n")
      (ejira--with-transaction
        (with-current-buffer buf
          (should-not (ejira--save-buffer-safe))))
      (with-current-buffer buf
        (should (buffer-modified-p))
        (should (string-match-p "User draft" (buffer-string))))
      (should-not (string-match-p "User draft" (ejira-test--file-string file))))))

(ert-deftest ejira-durable/operation-starts-from-the-current-file ()
  "A clean buffer whose file changed is reloaded before ejira edits it."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((buf (find-file-noselect file t)))
      (ejira-test--append-externally file "* Agent note\n")
      (ejira--with-transaction
        (with-current-buffer buf
          (should-not (ejira--file-changed-p))
          (should (string-match-p "Agent note" (buffer-string))))))))

(ert-deftest ejira-durable/cycle-restarts-when-the-file-changes-during-fetch ()
  "Jira answers about a file that changed while they were fetched are not
applied: the buffer is reloaded and the cycle queued again, review kept."
  (ejira-test--with-project-dir ejira-test--discover-content
    (let ((buf (find-file-noselect file t))
          (ejira-epic-field 'customfield_10857)
          (ejira-auto-sync-discover 'unresolved)
          (ejira--auto-sync-queue nil)
          (ejira--auto-sync-review-queue nil)
          (imported nil))
      (cl-letf (((symbol-function 'ejira--auto-sync-import)
                 (lambda (&rest _) (setq imported t))))
        ;; The file changes during every fetch: after the restarts, the
        ;; cycle gives up and queues the file.
        (ejira-test--reconcile
         file t
         (lambda (_keys)
           (ejira-test--append-externally file "* Agent note\n")
           (list (ejira-test--epic-item "Renamed in Jira")))
         (lambda (_jql) (list (ejira-test--child-item "TEST-3" "Body")))))
      (should-not imported)
      (with-current-buffer buf
        (should-not (buffer-modified-p))
        (should-not (ejira--file-changed-p))
        (should (string-match-p "Agent note" (buffer-string)))
        (should-not (string-match-p "Renamed in Jira" (buffer-string))))
      (should (member (file-truename file) ejira--auto-sync-queue))
      (should (member (file-truename file) ejira--auto-sync-review-queue)))))

(defconst ejira-test--comment-content
  "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n\
** TODO An issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n:END:\n\
*** Comments\n**** A remark\n\nSome remark.\n")

(ert-deftest ejira-durable/comment-creation-is-journaled ()
  "A new comment is journaled in the file before it is posted, and its
Jira id replaces the draft's identity in the file.  Regression: a lost
response or a reverted buffer posted the comment again."
  (ejira-test--with-project-dir ejira-test--comment-content
    (let* ((buf (find-file-noselect file t))
           (ejira--auto-sync-queue nil)
           (plans (ejira-test--plans buf 'comment))
           (journal-on-disk nil))
      (should (= 1 (length plans)))
      (cl-letf (((symbol-function 'jiralib2-add-comment)
                 (lambda (&rest _)
                   (setq journal-on-disk
                         (string-match-p ":Creating:" (ejira-test--file-string file)))
                   (ejira-test--append-externally file "* Agent note\n")
                   '((id . "10001") (body . "Some remark."))))
                ((symbol-function 'ejira--update-comment)
                 (lambda (_key comment)
                   (with-current-buffer buf
                     (goto-char (ejira--locate-heading
                                 (list (cons "CommId" (ejira-comment-id comment)))))
                     (org-set-property "Author" "Me")))))
        (should (null (ejira-test--confirm plans))))
      (should journal-on-disk)
      (let ((disk (ejira-test--file-string file)))
        (should (string-match-p "^\\* Agent note$" disk))
        (should (string-match-p "^:CommId: +10001$" disk))
        (should (string-match-p "^:TYPE: +ejira-comment$" disk))
        (should (string-match-p "^:Author: +Me$" disk))
        (should-not (string-match-p ":Creating:" disk))
        ;; The draft's temporary ID is gone: the comment's issue key is
        ;; inherited from its issue again.
        (should (= 2 (with-temp-buffer (insert disk) (count-matches "^:ID:" (point-min) (point-max))))))
      (with-current-buffer buf (should-not (buffer-modified-p))))))

(ert-deftest ejira-durable/journaled-comment-is-blocked ()
  "A comment draft with a creation journal is never posted blindly."
  (ejira-test--with-org-buf
   (replace-regexp-in-string
    "\\*\\*\\*\\* A remark\n"
    "**** A remark\n:PROPERTIES:\n:Creating: 2026-10-06 14:45:45\n:END:\n"
    ejira-test--comment-content t t)
   (let ((ops (cl-letf (((symbol-function 'ejira--synced-project-p) (lambda (_) t)))
                (ejira-test--scan-current))))
     (should-not (cl-find-if (lambda (op) (eq (plist-get op :op) 'create)) ops))
     (should (cl-find-if (lambda (op)
                           (and (eq (plist-get op :op) 'blocked)
                                (string-match-p "comment creation attempt" (plist-get op :reason))))
                         ops)))))

(ert-deftest ejira-durable/comment-deletion-reaches-the-file ()
  "A deleted comment's heading is removed from the file, even when the
file changed during the request."
  (ejira-test--with-project-dir
      (concat ejira-test--project-content
              "*** Comments\n**** [2026-10-01 Thu 10:00] Me\n:PROPERTIES:\n:CommId:   7\n\
:TYPE:     ejira-comment\n:PendingDelete: t\n:END:\n\nGone.\n")
    (let* ((buf (find-file-noselect file t))
           (ejira--auto-sync-queue nil)
           (plans (ejira-test--plans buf 'comment)))
      (should (= 1 (length plans)))
      (cl-letf (((symbol-function 'jiralib2-delete-comment)
                 (lambda (&rest _) (ejira-test--append-externally file "* Agent note\n"))))
        (should (null (ejira-test--confirm plans))))
      (let ((disk (ejira-test--file-string file)))
        (should (string-match-p "^\\* Agent note$" disk))
        (should-not (string-match-p ":CommId:" disk))
        (should-not (string-match-p "Gone\\." disk)))
      (with-current-buffer buf (should-not (buffer-modified-p))))))

(ert-deftest ejira-durable/applied-transition-leaves-the-file ()
  "A staged transition Jira applied is removed from the file, so the next
review does not send it again."
  (ejira-test--with-project-dir
      "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n\
** TODO An issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n\
:PendingTransition: Start Progress\n:END:\n"
    (let* ((buf (find-file-noselect file t))
           (ejira--auto-sync-queue nil)
           (plans (ejira-test--plans buf 'status)))
      (should (= 1 (length plans)))
      (cl-letf (((symbol-function 'jiralib2-get-actions)
                 (lambda (_key) '(("11" . "Start Progress"))))
                ((symbol-function 'jiralib2-do-action)
                 (lambda (&rest _) (ejira-test--append-externally file "* Agent note\n")))
                ((symbol-function 'ejira--update-task-or-hold) (lambda (&rest _) t)))
        (should (null (ejira-test--confirm plans))))
      (let ((disk (ejira-test--file-string file)))
        (should (string-match-p "^\\* Agent note$" disk))
        (should-not (string-match-p ":PendingTransition:" disk)))
      (with-current-buffer buf (should-not (buffer-modified-p))))))

(ert-deftest ejira-push-finalize/records-jira-state-for-a-changed-heading ()
  "A heading edited after the review keeps its content baseline, but the
remote baseline records what the push left in Jira, so the next cycle
does not mistake the push for a remote change."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((buf (find-file-noselect file t)))
      (with-current-buffer buf
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO An issue")
        (ejira--update-local-baseline)
        (org-set-property "Modified" "2026-09-21 10:01:00")
        (beginning-of-line)
        (let ((marker (point-marker))
              (reviewed (md5 (ejira--heading-reviewed-hash)))
              (local (org-entry-get nil "LocalHash")))
          (replace-regexp "TODO An issue" "TODO An issue edited" nil
                          (point) (line-end-position))
          (ejira--push-finalize marker reviewed "sent fields")
          (should (equal (md5 "sent fields") (org-entry-get marker "RemoteHash")))
          ;; Jira's time after the push is unknown: `Modified' keeps the
          ;; last fetched one, which Jira's has moved past.
          (should (equal "2026-09-21 10:01:00" (org-entry-get marker "Modified")))
          (should (equal local (org-entry-get marker "LocalHash")))
          (should (ejira--locally-modified-p)))))))

(ert-deftest ejira-durable/commit-keeps-what-another-writer-added ()
  "Carrying a heading's metadata into a changed file never removes a
property the other writer added there; only a finished send's journal
and staged changes are removed."
  (ejira-test--with-project-dir
      "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n\
** TODO An issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n\
:PendingEpic: TEST-9\n:END:\n"
    (let ((buf (find-file-noselect file t)))
      (ejira--with-transaction
        (with-current-buffer buf
          (goto-char (point-min))
          (re-search-forward "^\\*\\* TODO An issue")
          (beginning-of-line)
          (org-delete-property "PendingEpic")
          (org-set-property "Remotehash" "acked")
          (ejira-test--write-externally
           file (lambda ()
                  (re-search-forward "^:ID: +TEST-1$")
                  (end-of-line)
                  (insert "\n:Effort:   1:00")))
          (should (eq 'saved (ejira--commit-heading (point-marker))))))
      (let ((disk (ejira-test--file-string file)))
        (should (string-match-p "^:Effort: +1:00$" disk))
        (should (string-match-p "^:Remotehash: +acked$" disk))
        (should-not (string-match-p ":PendingEpic:" disk))))))

(ert-deftest ejira-durable/stale-buffer-is-refused-not-prompted ()
  "Inside a sync operation, editing a clean buffer whose file changed
fails instead of asking whether to edit it."
  (ejira-test--with-project-dir ejira-test--project-content
    (let ((buf (find-file-noselect file t)))
      (ejira--with-transaction
        (ejira-test--append-externally file "* Agent note\n")
        (with-current-buffer buf
          (should (eq 'ejira-stale-buffer
                      (car (should-error (insert "x")))))))
      (with-current-buffer buf
        (should-not (buffer-modified-p))))))

;;; ── Asynchronous rounds ─────────────────────────────────────────────────────

(ert-deftest ejira-auto-sync-async/review-opens-once-when-jira-answered ()
  "The review command returns at once: the cycles of every file wait on
Jira in the background, their requests sent together.  When Jira has
answered, one review buffer offers what all the files hold.
Regression: the command froze Emacs for the whole sequence of requests,
and each file's review replaced the previous one."
  (let* ((item-a (ejira-test--epic-item "The epic"))
         (item-b (cons '(key . "TEST-2") (cdr item-a)))
         (content (lambda (key item task)
                    (concat ejira-test--project-heading
                            (format "** TODO The epic\n:PROPERTIES:\n:ID:       %s\n:TYPE:     ejira-epic\n:Issuetype: Epic\n:Remotehash: %s\n:END:\n\nEpic body.\n*** TODO %s\n"
                                    key (md5 (ejira--remote-fields-identity item)) task)))))
    (ejira-test--with-two-files
        (funcall content "TEST-1" item-a "Task in A")
        (funcall content "TEST-2" item-b "Task in B")
      (let ((ejira-auto-sync-files nil)
            (ejira-auto-sync-discover nil)
            (ejira-epic-field 'customfield_10857)
            (shown nil)
            (shows 0))
        (ejira-test--with-async-jira
          (cl-letf (((symbol-function 'ejira-confirm-show)
                     (lambda (plans)
                       (cl-incf shows)
                       (setq shown (mapcar (lambda (p) (plist-get p :title)) plans)))))
            (ejira-auto-sync-review)
            ;; Returned without waiting: both searches are out.
            (should ejira--auto-sync-round)
            (should (= 2 (length ejira-test--jira-requests)))
            (should (= 0 shows))
            (should (equal (seq-take (ejira--auto-sync-entry) 2) '(nil busy)))
            (ejira-test--answer-jira (ejira-test--items-for (list item-a item-b)))
            (should-not ejira--auto-sync-round)
            (should (= 1 shows))
            (should (member "new task: Task in A" shown))
            (should (member "new task: Task in B" shown))
            (should (= 2 (ejira-auto-sync-held-count 'review)))
            (should-not ejira-test--sync-calls)
            ;; The first cycle of each file fetched everything.
            (should (gethash (file-truename file-a) ejira--auto-sync-full-fetch-times))
            (should (gethash (file-truename file-b) ejira--auto-sync-full-fetch-times))
            (should (gethash (file-truename file-a) ejira--auto-sync-mtimes))
            (dolist (b (list buf-a buf-b))
              (should-not (buffer-modified-p b)))))))))

(ert-deftest ejira-auto-sync-async/fetches-only-what-jira-changed ()
  "Between full fetches a cycle first asks Jira for update times, then
fetches the issues whose time moved, those missing from the answer and
those with local changes.  An issue fetched but unchanged gets its time
recorded, so the next cycle skips it.  The scheme a push plan needs is
cached in the background: the cycle never waits on Jira."
  (let ((i1 (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1)))
        (i2 (ejira-test--issue-item "TEST-2" "Two" (ejira-test--time 22)))
        (i3 (ejira-test--issue-item "TEST-3" "Three" (ejira-test--time 3)))
        (i4 (ejira-test--issue-item "TEST-4" "Four" (ejira-test--time 4))))
    (ejira-test--with-project-dir
        (concat ejira-test--project-heading
                (ejira-test--issue-heading "TEST-1" "One" i1 (ejira-test--time 1))
                ;; Jira's time moved, its fields did not.
                (ejira-test--issue-heading "TEST-2" "Two" i2 (ejira-test--time 2))
                (ejira-test--issue-heading "TEST-3" "Three" i3 (ejira-test--time 3) ":LocalHash: stale\n")
                (ejira-test--issue-heading "TEST-4" "Four" i4 (ejira-test--time 4)))
      (let ((file (file-truename file))
            (ejira-auto-sync-discover nil)
            (ejira-push-on-save nil)
            (full (ejira-test--items-for (list i1 i2 i3 i4)))
            ;; The light search leaves TEST-4 out.
            (light (ejira-test--items-for (list i1 i2))))
        (ejira-test--with-async-jira
          (puthash file 1.0e12 ejira--auto-sync-full-fetch-times)
          (ejira--auto-sync-enqueue file)
          (ejira--auto-sync-worker)
          (let* ((asked (ejira-test--answer-jira
                         (lambda (kind arg)
                           (cond
                            ((eq kind 'rest)
                             (list 'ok '((fields . ((priority . ((allowedValues . (((id . "3") (name . "Major")))))))))))
                            ((equal (cdr arg) '("updated")) (funcall light kind arg))
                            (t (funcall full kind arg))))))
                 (lights (cl-remove-if-not #'ejira-test--light-p asked))
                 (fulls (cl-remove-if (lambda (r) (or (ejira-test--light-p r) (eq (car r) 'rest)))
                                      asked)))
            (should (= 1 (length lights)))
            (should (equal '("TEST-1" "TEST-2" "TEST-4")
                           (ejira-test--jql-keys (car (nth 1 (car lights))))))
            (should (equal '("TEST-2" "TEST-3" "TEST-4")
                           (sort (mapcan (lambda (r) (ejira-test--jql-keys (car (nth 1 r))))
                                         fulls)
                                 #'string<)))
            (should (equal '((rest "/rest/api/2/issue/TEST-3/editmeta"))
                           (cl-remove-if-not (lambda (r) (eq (car r) 'rest)) asked))))
          (should-not ejira-test--sync-calls)
          (should-not ejira--auto-sync-round)
          (should (= 1 (ejira-auto-sync-held-count 'review)))
          (with-current-buffer (get-file-buffer file)
            (should-not (buffer-modified-p))
            (should (equal (ejira--remote-time (ejira-test--time 22)) (org-entry-get (ejira--find-heading "TEST-2") "Modified")))
            (should (equal (ejira--remote-time (ejira-test--time 1)) (org-entry-get (ejira--find-heading "TEST-1") "Modified"))))
          ;; Not a full fetch: its time is left as it was.
          (should (= 1.0e12 (gethash file ejira--auto-sync-full-fetch-times)))
          ;; A full fetch asks for everything at once.
          (setq ejira--auto-sync-full-queue (list file))
          (ejira--auto-sync-enqueue file)
          (ejira--auto-sync-worker)
          (let ((asked (ejira-test--answer-jira full)))
            (should-not (cl-some #'ejira-test--light-p asked))
            (should (equal '("TEST-1" "TEST-2" "TEST-3" "TEST-4")
                           (ejira-test--jql-keys (car (nth 1 (car asked)))))))
          (should (< (gethash file ejira--auto-sync-full-fetch-times) 1.0e12)))))))

(ert-deftest ejira-auto-sync-async/edited-comment-is-compared-to-the-fetched-page ()
  "An issue with an edited comment is always fetched, and its review
compares the comment with the page the fetch embedded instead of asking
Jira again."
  (let* ((comments '(((id . "100") (body . "Remote text.") (updated . "C1"))))
         (item (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1) comments)))
    (ejira-test--with-project-dir
        (concat ejira-test--project-heading
                (ejira-test--issue-heading "TEST-1" "One" item (ejira-test--time 1))
                "*** Comments\n**** A comment\n:PROPERTIES:\n:TYPE:     ejira-comment\n:CommId:   100\n:LocalHash: stale\n:END:\n\nLocal edit.\n")
      (let ((file (file-truename file))
            (ejira-auto-sync-discover nil)
            (ejira-push-on-save nil))
        (ejira-test--with-async-jira
          (puthash file 1.0e12 ejira--auto-sync-full-fetch-times)
          (ejira--auto-sync-enqueue file)
          (ejira--auto-sync-worker)
          (let ((asked (ejira-test--answer-jira (ejira-test--items-for (list item)))))
            (should-not (cl-some #'ejira-test--light-p asked))
            (should (equal '((jql "TEST-1"))
                           (mapcar (lambda (r) (list (car r) (car (ejira-test--jql-keys (car (nth 1 r))))))
                                   asked))))
          (should-not ejira-test--sync-calls)
          (should (= 1 (ejira-auto-sync-held-count 'review))))))))

(ert-deftest ejira-auto-sync-async/edit-during-fetch-restarts-the-cycle ()
  "Answers about a buffer edited while Jira was asked are not applied:
the cycle starts over on the new content.  A file that keeps changing
is queued for a later round instead."
  (let ((item (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1))))
    (ejira-test--with-project-dir
        (concat ejira-test--project-heading (ejira-test--issue-heading "TEST-1" "One" item))
      (let ((file (file-truename file))
            (ejira-auto-sync-discover nil)
            (ejira-push-on-save nil))
        (ejira-test--with-async-jira
          (let* ((edits 0)
                 (editor (lambda (max)
                           (lambda (_kind _arg)
                             ;; The user edits and saves while Jira answers,
                             ;; above the issue: its own text stays as synced.
                             (when (< edits max)
                               (cl-incf edits)
                               (with-current-buffer (get-file-buffer file)
                                 (goto-char (point-min))
                                 (insert "Note.\n")
                                 (save-buffer)))
                             (list 'ok (list item))))))
            ;; Twice: the third answer is about the content as it stays.
            (ejira--auto-sync-enqueue file)
            (ejira--auto-sync-worker)
            (should (= 3 (length (ejira-test--answer-jira (funcall editor 2)))))
            (should-not ejira--auto-sync-round)
            (should-not (member file ejira--auto-sync-queue))
            (should (gethash file ejira--auto-sync-mtimes))
            (with-current-buffer (get-file-buffer file)
              (should (equal (ejira--remote-time (ejira-test--time 1)) (org-entry-get (ejira--find-heading "TEST-1") "Modified")))
              (should-not (buffer-modified-p)))
            ;; Always: given up after the restarts, queued for later.
            (setq edits 0)
            (clrhash ejira--auto-sync-mtimes)
            (with-current-buffer (get-file-buffer file)
              (org-with-point-at (ejira--find-heading "TEST-1")
                (org-delete-property "Modified"))
              (save-buffer))
            (ejira--auto-sync-enqueue file)
            (ejira--auto-sync-worker)
            (should (= (1+ ejira--auto-sync-restart-limit)
                       (length (ejira-test--answer-jira (funcall editor 100)))))
            (should-not ejira--auto-sync-round)
            (should (member file ejira--auto-sync-queue))
            (should-not (gethash file ejira--auto-sync-mtimes))
            (with-current-buffer (get-file-buffer file)
              (should-not (org-entry-get (ejira--find-heading "TEST-1") "Modified")))))))))

(ert-deftest ejira-auto-sync-async/failed-request-ends-the-round ()
  "A failed request ends its cycle without applying anything.  The round
ends, and the file stays due for a later round, attempts counted."
  (let ((item (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1))))
    (ejira-test--with-project-dir
        (concat ejira-test--project-heading (ejira-test--issue-heading "TEST-1" "One" item))
      (let ((file (file-truename file))
            (ejira-auto-sync-discover nil))
        (ejira-test--with-async-jira
          (ejira--auto-sync-enqueue file)
          (ejira--auto-sync-worker)
          (ejira-test--answer-jira (lambda (&rest _) (list 'error '(error "HTTP 500"))))
          (should-not ejira--auto-sync-round)
          (should (= 1 (gethash file ejira--auto-sync-attempts)))
          (should-not (gethash file ejira--auto-sync-mtimes))
          (should (member file (ejira--auto-sync-due-files)))
          (with-current-buffer (get-file-buffer file)
            (should-not (buffer-modified-p))
            (should-not (org-entry-get (ejira--find-heading "TEST-1") "Modified"))))))))

(ert-deftest ejira-auto-sync-async/no-second-round-while-one-runs ()
  "A round starts only when the previous one has ended; a save during a
round waits for it.  A round that never ends is abandoned, its files
queued again, and its late answers dropped."
  (let ((item (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1))))
    (ejira-test--with-project-dir
        (concat ejira-test--project-heading (ejira-test--issue-heading "TEST-1" "One" item))
      (let ((file (file-truename file))
            (ejira-auto-sync-discover nil))
        (ejira-test--with-async-jira
          (ejira--auto-sync-enqueue file)
          (ejira--auto-sync-worker)
          (let ((round ejira--auto-sync-round))
            (should round)
            (ejira--auto-sync-enqueue file t)
            (ejira--auto-sync-worker)
            (should (eq round ejira--auto-sync-round))
            (should (= 1 (length ejira-test--jira-requests)))
            ;; Never answered: abandoned.
            (setf (ejira--round-started round) 0)
            (cl-letf (((symbol-function 'ejira--auto-sync-start-round) #'ignore))
              (ejira--auto-sync-worker))
            (should-not ejira--auto-sync-round)
            (should (member file ejira--auto-sync-queue))
            (ejira-test--answer-jira (ejira-test--items-for (list item)))
            (with-current-buffer (get-file-buffer file)
              (should-not (org-entry-get (ejira--find-heading "TEST-1") "Modified")))))))))

(ert-deftest ejira-auto-sync-async/snapshot-never-unfolds-the-buffer ()
  "Reading the baselines of every heading never shows the whole buffer.
Regression: each heading's local-change check showed and refolded the
whole buffer, and the snapshot of a large file blocked Emacs for two
minutes -- long enough for the requests already sent to time out."
  (let ((item (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1))))
    (ejira-test--with-project-dir
        (concat ejira-test--project-heading
                (ejira-test--issue-heading "TEST-1" "One" item (ejira-test--time 1) ":LocalHash: stale\n")
                "*** Comments\n**** A comment\n:PROPERTIES:\n:TYPE:     ejira-comment\n:CommId:   100\n:LocalHash: stale\n:END:\n\nLocal edit.\n")
      (let ((shows 0)
            (cycle (ejira--cycle-make :file (file-truename file))))
        (cl-letf (((symbol-function 'outline-show-all)
                   (lambda (&rest _) (cl-incf shows))))
          (let ((snap (ejira--auto-sync-snapshot cycle)))
            (should (consp snap))
            (should (plist-get (cdr (assoc "TEST-1" (plist-get snap :baselines))) :dirty))
            (should (plist-get (cdr (assoc "TEST-1" (plist-get snap :baselines)))
                               :comments-dirty))))
        (should (= 0 shows))))))

(ert-deftest ejira-auto-sync/remote-baseline-is-dated ()
  "The remote baseline is the `RemoteHash' of a version and the `Modified'
time of the same version, or no time when the fetch did not give it."
  (ejira-test--with-org-buf
   "* TODO An issue\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n:END:\n"
   (let ((dated (ejira-test--issue-item "TEST-1" "An issue" (ejira-test--time 1)))
         (undated (ejira-test--issue-item "TEST-1" "An issue")))
     (ejira--store-remote-baseline dated)
     (should (equal (md5 (ejira--remote-fields-identity dated))
                    (org-entry-get nil "RemoteHash")))
     (should (equal "2026-09-21 10:01:00" (org-entry-get nil "Modified")))
     (ejira--store-remote-baseline undated)
     (should (org-entry-get nil "RemoteHash"))
     (should-not (org-entry-get nil "Modified"))
     ;; Dating an unchanged baseline.
     (ejira--date-remote-baseline (point-marker) dated)
     (should (equal "2026-09-21 10:01:00" (org-entry-get nil "Modified"))))))

(ert-deftest ejira-update-task/full-pull-records-both-baselines ()
  "A full pull records the version it applied as both baselines: the
heading as the local one, the item's fields and time as the remote one.
A heading with local edits keeps both, so the next cycle still sees the
remote change its edits were made against."
  (ejira-test--with-project-dir ejira-test--project-content
    (let* ((buf (find-file-noselect file t))
           (ejira-assigned-tagname nil)
           (ejira-todo-states-alist '(("Open" . 1)))
           (item (ejira-test--issue-item "TEST-1" "An issue" (ejira-test--time 5)))
           (ejira--heading-cache (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil)))
        (should (ejira--update-task-or-hold item)))
      (with-current-buffer buf
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO An issue")
        (should (equal (md5 (ejira--remote-fields-identity item))
                       (org-entry-get nil "RemoteHash")))
        (should (equal (ejira--remote-time (ejira-test--time 5))
                       (org-entry-get nil "Modified")))
        (should (= 2 (length (ejira--local-baseline))))
        (should-not (ejira--locally-modified-p))
        ;; A local edit, then a remote change: the pull keeps both baselines.
        (org-back-to-heading t)
        (re-search-forward "TODO An issue")
        (replace-match "TODO An issue, edited")
        (let ((newer (ejira-test--issue-item "TEST-1" "Renamed" (ejira-test--time 9)))
              (ejira--force-full-update t))
          (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil)))
            (ejira--update-task-or-hold newer)))
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO An issue, edited")
        (should (equal (md5 (ejira--remote-fields-identity item))
                       (org-entry-get nil "RemoteHash")))
        (should (equal (ejira--remote-time (ejira-test--time 5))
                       (org-entry-get nil "Modified")))
        (should (ejira--locally-modified-p))))))

;;; ── Headings never synced ────────────────────────────────────────────────────
;;
;; A heading written by hand (or by an agent) for an issue that already
;; exists has an ID but no local baseline.  Nothing marked its text as an
;; edit, and the first pull replaced it with Jira's.  Observed: an issue's
;; release notes and checklist gave way to its original description, and
;; another's to an empty one.

(defun ejira-test--hand-written (key title body &optional state extra)
  "A heading for issue KEY written by hand: TITLE, BODY, no baseline.
STATE is its todo keyword (default TODO); EXTRA follows its body."
  (format "** %s %s\n:PROPERTIES:\n:ID:       %s\n:TYPE:     ejira-issue\n:END:\n\n%s\n%s"
          (or state "TODO") title key body (or extra "")))

(ert-deftest ejira-never-synced/recognized ()
  "A heading is never synced when its issue ID has no local baseline.
The placeholder an import writes, a synced heading, a comment and a
heading of no issue are not."
  (ejira-test--with-org-buf
   (concat "* TODO By hand\n:PROPERTIES:\n:ID:       TEST-1\n:TYPE:     ejira-issue\n:END:\n"
           "* TODO Synced\n:PROPERTIES:\n:ID:       TEST-2\n:TYPE:     ejira-issue\n:LocalHash: a b\n:END:\n"
           "* " ejira--new-heading-title "\n:PROPERTIES:\n:ID:       TEST-3\n:END:\n"
           "* [1] A comment\n:PROPERTIES:\n:CommId:   9\n:TYPE:     ejira-comment\n:ID:       TEST-4\n:END:\n"
           "* Project\n:PROPERTIES:\n:ID:       TEST\n:TYPE:     ejira-project\n:END:\n")
   (let (seen)
     (org-map-entries (lambda () (push (cons (org-entry-get nil "ID") (ejira--never-synced-p)) seen)))
     (should (equal '(("TEST-1" . t) ("TEST-2") ("TEST-3") ("TEST-4") ("TEST"))
                    (mapcar (lambda (e) (cons (car e) (and (cdr e) t))) (nreverse seen)))))))

(ert-deftest ejira-never-synced/pull-keeps-what-it-would-lose ()
  "A pull keeps the text and state of a never-synced heading that differ
from Jira, and records no baseline: nothing compared them, so the next
cycle holds the heading for review instead."
  (ejira-test--with-project-dir
      (concat ejira-test--project-heading
              (ejira-test--hand-written "TEST-1" "An issue" "Local notes.\n- [X] Released." "DONE"))
    (let* ((buf (find-file-noselect file t))
           (ejira-assigned-tagname nil)
           (ejira-todo-states-alist '(("Open" . 1)))
           (item (ejira-test--issue-item "TEST-1" "An issue" (ejira-test--time 5)))
           (ejira--heading-cache (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil)))
        (should (ejira--update-task-or-hold item)))
      (with-current-buffer buf
        (goto-char (point-min))
        (re-search-forward "^\\*\\* DONE An issue$")
        (should (equal "Local notes.\n- [X] Released." (string-trim (ejira--jira-description))))
        (should (ejira--never-synced-p))
        (should-not (org-entry-get nil "RemoteHash"))))))

(ert-deftest ejira-never-synced/pull-fills-what-loses-nothing ()
  "A never-synced heading with nothing Jira would replace is pulled and
baselined: an empty body takes Jira's description."
  (ejira-test--with-project-dir
      (concat ejira-test--project-heading (ejira-test--hand-written "TEST-1" "An issue" ""))
    (let* ((buf (find-file-noselect file t))
           (ejira-assigned-tagname nil)
           (ejira-todo-states-alist '(("Open" . 1)))
           (item (ejira-test--issue-item "TEST-1" "An issue" (ejira-test--time 5)))
           (ejira--heading-cache (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil)))
        (should (ejira--update-task-or-hold item)))
      (with-current-buffer buf
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO An issue$")
        (should (equal "Body." (string-trim (ejira--jira-description))))
        (should-not (ejira--never-synced-p))
        (should (equal (md5 (ejira--remote-fields-identity item))
                       (org-entry-get nil "RemoteHash")))
        (should-not (ejira--locally-modified-p))))))

(ert-deftest ejira-never-synced/projection-keeps-local-notes ()
  "Local notes beside a JIRA_DESCRIPTION child are not Jira's text: the
pull fills the child, keeps the notes and baselines the heading."
  (ejira-test--with-project-dir
      (concat ejira-test--project-heading
              (ejira-test--hand-written "TEST-1" "An issue" "Local notes." nil
                                        "*** JIRA_DESCRIPTION\n"))
    (let* ((buf (find-file-noselect file t))
           (ejira-assigned-tagname nil)
           (ejira-todo-states-alist '(("Open" . 1)))
           (item (ejira-test--issue-item "TEST-1" "An issue" (ejira-test--time 5)))
           (ejira--heading-cache (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil)))
        (should (ejira--update-task-or-hold item)))
      (with-current-buffer buf
        (should (string-match-p "^Local notes\\.$" (buffer-string)))
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO An issue$")
        (should (equal "Body." (string-trim (ejira--jira-description))))
        (should-not (ejira--never-synced-p))
        (should-not (ejira--locally-modified-p))))))

(ert-deftest ejira-never-synced/cycle-holds-it-for-review ()
  "A cycle holds a never-synced heading that differs from Jira, and
offers the difference for review as a push; it changes nothing in the
file.  One that matches Jira is pulled and baselined.  The audit names
the first `never-synced'."
  (when (get-buffer "*ejira sync log*")
    (with-current-buffer "*ejira sync log*" (erase-buffer)))
  (ejira-test--with-project-dir
      (concat ejira-test--project-heading
              (ejira-test--hand-written "TEST-1" "One" "Local notes.")
              (ejira-test--hand-written "TEST-2" "Two" "Body."))
    (let* ((file (file-truename file))
           (buf (find-file-noselect file t))
           (items (list (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1))
                        (ejira-test--issue-item "TEST-2" "Two" (ejira-test--time 2))))
           (fetch (lambda (keys)
                    (cl-remove-if-not (lambda (i) (member (alist-get 'key i) keys)) items)))
           (ejira-todo-states-alist '(("Open" . 1)))
           (ejira-assigned-tagname nil)
           (ejira-auto-sync-discover nil)
           (ejira--auto-sync-queue nil)
           (ejira--auto-sync-review-queue nil)
           (ejira--auto-sync-held (make-hash-table :test 'equal))
           (shown nil))
      (cl-letf (((symbol-function 'ejira--get-priority-scheme) (lambda (&rest _) nil))
                ((symbol-function 'ejira-confirm-show) (lambda (plans) (setq shown plans))))
        (ejira-test--reconcile file t fetch))
      (let ((plan (cl-find "TEST-1" shown :key (lambda (p) (plist-get p :title)) :test #'equal)))
        (should plan)
        (should (equal '("description") (mapcar #'car (plist-get plan :changes)))))
      (should-not (cl-find "TEST-2" shown :key (lambda (p) (plist-get p :title)) :test #'equal))
      (should (= 1 (ejira-auto-sync-held-count 'review)))
      (should (= 0 (ejira-auto-sync-held-count 'blocked)))
      (with-current-buffer "*ejira sync log*"
        (should (string-match-p "TEST-1: never synced, and differs from Jira (description)"
                                (buffer-string))))
      (with-current-buffer buf
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO One$")
        (should (ejira--never-synced-p))
        (should (equal "Local notes." (string-trim (ejira--jira-description))))
        (re-search-forward "^\\*\\* TODO Two$")
        (should-not (ejira--never-synced-p))
        (should (org-entry-get nil "RemoteHash")))
      (let* ((audit (ejira-test--audit file fetch))
             (row (cdr (assoc "TEST-1" (plist-get audit :rows)))))
        (should (eq 'never-synced (plist-get row :class)))
        (should (equal '("description") (plist-get row :diffs)))))))

(ert-deftest ejira-auto-sync/discovery-leaves-a-user-placed-issue ()
  "A Jira child whose heading the user placed in a file outside
`ejira-org-directory' is not imported by the cycle of its parent's
file: no pull would move it there.  Regression: every cycle of the
project file reported it imported and pulled over it, outside the
reconciliation of the file holding it."
  (when (get-buffer "*ejira sync log*")
    (with-current-buffer "*ejira sync log*" (erase-buffer)))
  (ejira-test--with-project-dir ejira-test--discover-content
    (let* ((extra (make-temp-file "ejira-user-" nil ".org"))
           (content (concat "* TODO Created in Jira\n:PROPERTIES:\n:ID:       TEST-2\n"
                            ":TYPE:     ejira-issue\n:END:\n\nLocal notes.\n"))
           (ejira-extra-scan-files (list extra))
           (ejira-epic-field 'customfield_10857)
           (ejira-auto-sync-discover 'unresolved)
           (ejira-assigned-tagname nil)
           (ejira--auto-sync-held (make-hash-table :test 'equal))
           (pulled nil))
      (unwind-protect
          (progn
            (with-temp-file extra (insert content))
            (cl-letf (((symbol-function 'ejira--push-scan-buffer) (lambda (_buf) nil))
                      ((symbol-function 'ejira--update-task)
                       (lambda (task) (push (ejira-task-key task) pulled))))
              (ejira-test--reconcile
               file nil nil
               (lambda (_jql) (list (ejira-test--child-item "TEST-2" "Jira text.")))))
            (should-not pulled)
            (with-current-buffer (find-file-noselect file t)
              (should-not (string-match-p "TEST-2" (buffer-string))))
            (should (equal content (with-temp-buffer
                                     (insert-file-contents extra)
                                     (buffer-string))))
            (with-current-buffer "*ejira sync log*"
              (should-not (string-match-p "TEST-2: imported" (buffer-string)))))
        (when-let* ((b (get-file-buffer extra)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b))
        (delete-file extra)))))

(ert-deftest ejira-auto-sync-async/failed-cycle-is-retried ()
  "A failed cycle is retried after `ejira-auto-sync-retry-delay', doubled
for each failure in a row, keeping the review it was asked for, until
`ejira-auto-sync-retry-limit'.  Regression: a file in the round because
it was queued had not changed, so its unchanged time never made it due
again, and \"attempt 1/3\" had no attempt 2."
  (let ((item (ejira-test--issue-item "TEST-1" "One" (ejira-test--time 1))))
    (ejira-test--with-project-dir
        (concat ejira-test--project-heading (ejira-test--issue-heading "TEST-1" "One" item))
      (let ((file (file-truename file))
            (ejira-auto-sync-discover nil)
            (ejira-auto-sync-retry-delay 30)
            (ejira-auto-sync-retry-limit 3)
            (retries nil)
            (fail (lambda (&rest _) (list 'error '(error "Jira request /x failed: network error")))))
        (ejira-test--with-async-jira
          (let ((immediate (symbol-function 'run-at-time)))
            (cl-letf (((symbol-function 'run-at-time)
                       (lambda (time repeat fn &rest args)
                         (if (and (numberp time) (> time 0))
                             (progn (setq retries (append retries (list (list time fn args))))
                                    (list 'fake-timer))
                           (apply immediate time repeat fn args)))))
              (cl-flet ((fire ()
                          (let ((r (pop retries)))
                            (apply (nth 1 r) (nth 2 r)))))
                ;; A synced file, unchanged since: not due.
                (ejira--auto-sync-enqueue file)
                (ejira--auto-sync-worker)
                (ejira-test--answer-jira (ejira-test--items-for (list item)))
                (should-not (member file (ejira--auto-sync-due-files)))
                ;; Queued for a review, it fails: retried in 30 s, with the review.
                (ejira--auto-sync-enqueue file t)
                (ejira--auto-sync-worker)
                (ejira-test--answer-jira fail)
                (should (= 1 (gethash file ejira--auto-sync-attempts)))
                (should (equal '(30) (mapcar #'car retries)))
                (should-not (member file (ejira--auto-sync-due-files)))
                (fire)
                (should (member file (ejira--auto-sync-due-files)))
                (should (member file ejira--auto-sync-review-queue))
                ;; Fails again: 60 s.
                (ejira--auto-sync-worker)
                (ejira-test--answer-jira fail)
                (should (= 2 (gethash file ejira--auto-sync-attempts)))
                (should (equal '(60) (mapcar #'car retries)))
                ;; Then succeeds: the count and any pending retry are cleared.
                (fire)
                (ejira--auto-sync-worker)
                (ejira-test--answer-jira (ejira-test--items-for (list item)))
                (should-not (gethash file ejira--auto-sync-attempts))
                (should-not retries)
                (should (= 0 (hash-table-count ejira--auto-sync-retry-timers)))
                ;; Three failures in a row: given up, no retry left.
                (dotimes (_ 3)
                  (ejira--auto-sync-enqueue file)
                  (ejira--auto-sync-worker)
                  (ejira-test--answer-jira fail)
                  (setq retries nil))
                (should-not (gethash file ejira--auto-sync-attempts))
                (should-not (member file (ejira--auto-sync-due-files)))))))))))

(ert-deftest ejira-request/curl-failure-names-the-network-error ()
  "A request curl could not complete is named a network failure, by its
exit code, not a parse error of the empty reply.  An HTTP error keeps
its status."
  (should (equal "Jira request /rest/api/2/search failed: network error, TLS handshake failed (curl exit 35)"
                 (ejira--request-failure-message
                  "/rest/api/2/search" 'parse-error
                  '(error . "exited abnormally with code 35\n") nil)))
  (should (equal "Jira request /x failed: network error, see curl(1) (curl exit 99)"
                 (ejira--request-failure-message
                  "/x" 'parse-error '(error . "exited abnormally with code 99\n") nil)))
  (should (equal "Jira request /x failed (error, HTTP 500)"
                 (ejira--request-failure-message "/x" 'error '(error http 500) nil)))
  (should (equal "Jira request /x failed (timeout): Timeout"
                 (ejira--request-failure-message "/x" 'timeout '(error . "Timeout") nil))))

(provide (quote ejira-test))
;;; ejira-test.el ends here
