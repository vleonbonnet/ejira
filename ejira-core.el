;;; ejira-core.el --- Interal functions of ejira  -*- lexical-binding: t -*-

;; Copyright (C) 2017 - 2019 Henrik Nyman

;; Author: Henrik Nyman
;; URL: https://github.com/nyyManni/ejira
;; Keywords: calendar, data, org, jira
;; Package-Requires: ((emacs "26.1"))
;; Package-Version: 1.0

;; This file is NOT part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs. If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Low-level functions of Ejira package

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'f)
(require 'dash)
(require 'org-id)
(require 'org-capture)

(require 's)
(require 'jiralib2)

(require 'ejira-parser)

;; Defined in ejira-push.el, which requires this file.
(declare-function ejira--adopt-creation-journal "ejira-push" (task))



(defgroup ejira nil
  "JIRA synchronization for Emacs."
  :group 'applications
  :prefix "ejira-")

(defvar ejira-sprint-field nil
  "Name of the sprint field as a quoted Lisp symbol.")
(defvar ejira-epic-field nil
  "Name of the issue epic field as a quoted Lisp symbol.")
(defvar ejira-epic-summary-field nil
  "Name of the epic summary field as a quoted Lisp symbol.")
(defvar ejira-epic-type-name "Epic"
  "Name of the issue type equivalent to an epic.")
(defvar ejira-story-type-name "Story"
  "Name of the issue type equivalent to a user story.")
(defvar ejira-subtask-type-name "Sub-task"
  "Name of the issue type equivalent to a subtask.")

(defcustom ejira-epic-child-type-name "Task"
  "Jira issue type to create when a TODO heading is added directly under an Epic.
Defaults to \"Task\"; set to \"Story\" if your team prefers stories under
epics."
  :group 'ejira
  :type 'string)

(defcustom ejira-parent-link-field nil
  "Jira field ID implementing the Initiative → Epic relationship.
On Jira Data Center with Portfolio this is the \"Parent Link\" field
(e.g. customfield_10008).  When set, new Epics created under an
Initiative send the relationship inline at creation and pulls refile
them under the initiative; when nil, the relationship is preview-only
and creation emits a warning."
  :group 'ejira
  :type '(choice (const nil) symbol))

(defcustom ejira-epic-parent-issuetypes '("Initiative")
  "Jira issue types under which new TODO headings create Epics rather than
subtasks.
Defaults to (\"Initiative\").  Add other top-level planning types (e.g. \"Goal\")
if your project hierarchy uses them as Epic parents."
  :group 'ejira
  :type '(repeat string))

(defvar ejira-comments-heading-name "Comments"
  "Subheading ejira uses for the comments list.")

(defconst ejira-jira-title-property "JIRA_TITLE"
  "Property overriding an Org heading's title when synchronizing with Jira.

When this property or `ejira-jira-description-heading-name' is present, ejira
treats the heading as a Jira projection: its local title and body remain
local-only.")

(defconst ejira-jira-description-heading-name "JIRA_DESCRIPTION"
  "Direct child heading containing the Jira-facing description projection.

Unlike an Org property, this heading supports a full Org body and therefore
round-trips arbitrary Jira markup without flattening it into one line.")

(defconst ejira--new-heading-title "<ejira new heading>"
  "Title of the placeholder `ejira--new-heading' writes for an import.
The first pull replaces it with the issue's summary.")

(defconst ejira-local-hash-property "LocalHash"
  "Property holding the local baseline of a heading: itself at its last sync.
For an issue, two hashes separated by a space: its content fields
\(summary, description, priority identity, deadline; see
`ejira--heading-content-fields') and its state fields (todo state,
assignee, status; see `ejira--heading-state-fields').  The two parts
are acknowledged apart: a shallow pull fetches only the state, so it
moves only the state part, and never acknowledges a content edit it did
not compare; a pull keeps a pending local state edit while it applies a
remote description, and the other way round.  For a comment, one hash
of its body.  A heading without it has no baseline and is never seen as
edited locally.")

(defcustom ejira-projects nil
  "Projects to synchronize."
  :group 'ejira
  :type '(repeat string))

(defcustom ejira-priorities-alist nil
  "Deprecated compatibility variable; Jira priorities are loaded per issue.
The priority scheme returned by Jira's issue edit metadata is authoritative.
The variable is retained so older configurations can be loaded, but it is no
longer consulted when priorities are pulled or pushed."
  :group 'ejira
  :tag "JIRA priority map"
  :type '(alist :key-type (string :tag "JIRA Priority")
                :value-type (character :tag "org-priority")))

(defcustom ejira-priority-policies nil
  "Per-project overrides for Jira priority display and selection.
Each entry is (PROJECT :ranks RANKS :fallback-rank RANK :selectable IDS
:default ID).  RANKS maps exact Jira priority IDs to one-based Org ranks.
IDs in :selectable are offered by `ejira-set-priority'; omitted Jira IDs use
:fallback-rank when present."
  :group 'ejira
  :type 'sexp)

(defcustom ejira-todo-states-alist '(("To Do"       . 1)
                                     ("In Progress" . 2)
                                     ("Done"        . 3))
  "Association list to convert from JIRA todo states to `org-mode' todo states.
The org-state is defined as a number, which is a 1-based index of an element
in
`org-todo-keywords'.
The default value is applicable for:
 (setq org-todo-keywords \='((sequence \"TODO\" \"IN PROGRESS\" \"|\"
 \"DONE\")))"
  :group 'ejira
  :tag "JIRA state map"
  :type '(alist :key-type (string :tag "JIRA State")
                :value-type (number :tag "org-todo")))

(defcustom ejira-todo-state-fn
  (lambda (status _resolution)
    (alist-get status ejira-todo-states-alist 1 nil #'equal))
  "Function to map a Jira STATUS and RESOLUTION to an org-mode todo index.
The index is 1-based into `org-todo-keywords-1'. Override to implement
resolution-aware mappings (e.g. Closed+Fixed→DONE vs Closed+Won't
Fix→CANCELED)."
  :group 'ejira
  :type 'function)

(defcustom ejira-org-directory "~/org"
  "Directory to use for storing the org-files generated by ejira."
  :group 'ejira
  :type 'string)

(defcustom ejira-extra-scan-files nil
  "Additional Org files `ejira--find-heading-by-scan' should search.

Refiled issues live outside `ejira-org-directory'.  Their lookup
normally goes through `org-id-locations'; when that index is stale or
has been rebuilt without them, the scan fallback must know where to
look, or `ejira--update-task' would create a duplicate heading."
  :group 'ejira
  :type '(repeat file))

(defun ejira-add-agenda-file (file)
  "Add FILE to `org-agenda-files'."
  (add-to-list 'org-agenda-files file))

(defcustom ejira-new-project-file-function #'ejira-add-agenda-file
  "Function called with the name of each project file ejira creates.
ejira searches the agenda files for its headings, and the agenda shows
their issues, so a new file must be one of them.  Set another function
when something else manages `org-agenda-files', or `ignore' when that
variable names `ejira-org-directory' itself."
  :group 'ejira
  :type 'function)

(defvar ejira-assigned-tagname "ejira_assigned"
  "Tagname used for issues that are assigned to me.
Set to nil to disable assigned-tag management entirely.")

(defvar ejira-sprint-tagname-prefix "ejira_sprint@"
  "Tagname used prefix for the sprint tag.")

(cl-defstruct ejira-task
  (key nil :read-only t)
  type
  (reporter nil :read-only t)
  assignee
  deadline
  status
  resolution
  created
  updated
  epic
  project
  priority
  priority-id
  sprint
  estimate
  remaining-estimate
  summary
  parent
  description
  comments
  comments-complete
  remote-identity)

(defconst ejira-priority-id-property "JiraPriorityId"
  "Org property storing the exact Jira priority ID for a heading.")

(defconst ejira-priority-name-property "JiraPriorityName"
  "Org property storing the last-seen Jira priority name for a heading.")

(defconst ejira-priority-rank-property "JiraPriorityRank"
  "Org property storing the policy-derived display rank for a heading.")

(defvar ejira--priority-scheme-cache (make-hash-table :test #'equal)
  "Cached ordered Jira priority schemes keyed by session, URL, and issue key.")

(cl-defstruct ejira-comment
  id
  author
  created
  updated
  body)

(cl-defstruct ejira-sprint
  (id nil :read-only t)
  name
  state
  start-date
  end-date
  complete-date)

(cl-defstruct ejira-project
  (key nil :read-only t)
  name
  description)

(defun ejira--parse-sprint (s)
  "Parse a sprint object S. Return it as jira-sprint structure."
  (if (stringp s)

      ;; Some JIRA instances do not give the parsed form of a Sprint description
      ;;  We need to manually parse the ugly format.
      (let ((args
             (mapcar
              (lambda (p)
                (apply 'cons (split-string p "=")))

              ;; Throw away items not containing =-character. They probably are
              ;; there due to an extra , in some of the fields. This results in
              ;; field values being truncated on first comma. I blame JIRA for
              ;; not escaping the commas properly.
              (cl-remove-if-not
               (-partial #'s-contains-p "=")
               (split-string
                (replace-regexp-in-string "^.*@[0-9a-f]*\\[\\(.*\\)\\]$" "\\1" s) ",")))))

        (make-ejira-sprint
         :id (cdr (assoc "id" args))
         :name (cdr (assoc "name" args))
         :state (cdr (assoc "state" args))
         :start-date (condition-case  nil
                         (ejira--date-to-time (cdr (assoc "startDate" args)))
                       (error nil))
         :end-date (condition-case nil
                       (ejira--date-to-time (cdr (assoc "endDate" args)))
                     (error nil))
         :complete-date (condition-case nil
                            (ejira--date-to-time (cdr (assoc "completeDate" args)))
                          (error nil))))
    (make-ejira-sprint
     :id (cdr (assoc 'id s))
     :name (cdr (assoc 'name s))
     :state (cdr (assoc 'state s))
     :start-date (condition-case  nil
                     (ejira--date-to-time (cdr (assoc 'startDate s)))
                   (error nil))
     :end-date (condition-case nil
                   (ejira--date-to-time (cdr (assoc 'endDate s)))
                 (error nil))
     :complete-date (condition-case nil
                        (ejira--date-to-time (cdr (assoc 'completeDate s)))
                      (error nil)))))

(defun ejira--parse-project (project)
  "Parse a project structure from REST object PROJECT."
  (make-ejira-project
   :key (ejira--alist-get project 'key)
   :name (ejira--alist-get project 'name)
   :description (ejira--alist-get project 'description)))

(defun ejira--parse-comment (comment)
  "Parse a comment structure from REST object COMMENT."
  (make-ejira-comment
   :id (ejira--alist-get comment 'id)
   :author (ejira--alist-get comment 'author 'displayName)
   :created (ejira--date-to-time (ejira--alist-get comment 'fields 'created))
   :updated (ejira--date-to-time (ejira--alist-get comment 'fields 'updated))
   :body (ejira--alist-get comment 'body)))

(defun ejira--parse-item (item)
  "Parse an issue or epic structure from REST object ITEM."
  (let ((type (ejira--alist-get item 'fields 'issuetype 'name)))
    (make-ejira-task
     :key (ejira--alist-get item 'key)
     :type type
     :status (ejira--alist-get item 'fields 'status 'name)
     :resolution (ejira--alist-get item 'fields 'resolution 'name)
     :created (ejira--date-to-time (ejira--alist-get item 'fields 'created))
     :updated (ejira--date-to-time (ejira--alist-get item 'fields 'updated))
     :reporter (ejira--alist-get item 'fields 'reporter 'displayName)
     :assignee (ejira--alist-get item 'fields 'assignee 'displayName)
     :deadline (ejira--alist-get item 'fields 'duedate)
     :epic (unless (equal type ejira-epic-type-name)
             (ejira--alist-get item 'fields ejira-epic-field))
     :project (ejira--alist-get item 'fields 'project 'key)
     :estimate (ejira--alist-get item 'fields 'timetracking
                                 'originalEstimateSeconds)
     :remaining-estimate (ejira--alist-get item 'fields 'timetracking
                                           'remainingEstimateSeconds)
     :sprint (ejira-get-sprint-name (ejira--alist-get item 'fields
                                                      ejira-sprint-field))
     :parent (or (when (equal type ejira-subtask-type-name)
                   (ejira--alist-get item 'fields 'parent 'key))
                 ;; An Epic's parent Initiative arrives through the
                 ;; Portfolio "Parent Link" field when configured.
                 (when (and (equal type ejira-epic-type-name)
                            ejira-parent-link-field)
                   (let ((v (ejira--alist-get item 'fields
                                              ejira-parent-link-field)))
                     (cond
                      ((and (stringp v)
                            (string-match-p "\\`[A-Z][A-Z0-9]+-[0-9]+\\'" v))
                       v)
                      ((consp v) (ejira--alist-get v 'key))))))
     :priority (ejira--alist-get item 'fields 'priority 'name)
     :priority-id (when-let* ((id (ejira--alist-get item 'fields 'priority 'id)))
                    (format "%s" id))
     :summary (ejira--parse-body (ejira--alist-get item 'fields 'summary))
     :description (ejira--alist-get item 'fields 'description)
     :comments (mapcar #'ejira--parse-comment
                       (ejira--alist-get item 'fields 'comment 'comments))
     ;; The embedded comment object is one page of the full list.  Deletions
     ;; of local comments absent from it are only safe when the page is
     ;; provably the whole list: first page (startAt 0) and no truncation.
     :comments-complete (let ((co (ejira--alist-get item 'fields 'comment)))
                          (or (null co)
                              (and (equal 0 (ejira--alist-get co 'startAt))
                                   (equal (ejira--alist-get co 'total)
                                          (length (ejira--alist-get
                                                   co 'comments))))))
     ;; What a pull applying this version records as its remote baseline.
     :remote-identity (ejira--remote-fields-identity item))))

(defun ejira--priority-id-string (id)
  "Return ID as a string, or nil when ID is absent."
  (when id (format "%s" id)))

(defun ejira--parse-priority-scheme (editmeta)
  "Return ordered priority records from Jira EDITMETA.
Each record is a plist containing :id and :name.  The order is the order
returned by Jira's `allowedValues', which is the issue's applicable scheme."
  (let ((allowed-values (ejira--alist-get editmeta 'fields 'priority
                                          'allowedValues)))
    (when (vectorp allowed-values)
      (setq allowed-values (append allowed-values nil)))
    (cl-loop for value in allowed-values
             for id = (ejira--priority-id-string
                       (ejira--alist-get value 'id))
             for name = (ejira--alist-get value 'name)
             when (and id name)
             collect (list :id id :name name))))

(defun ejira--priority-scheme-cache-key (issue-key)
  "Return the cache key for ISSUE-KEY in the active Jira session."
  (list jiralib2-url jiralib2--session issue-key))

(defun ejira--clear-priority-scheme-cache (&rest _args)
  "Clear cached Jira priority schemes."
  (when (hash-table-p ejira--priority-scheme-cache)
    (clrhash ejira--priority-scheme-cache)))

(advice-add 'jiralib2-session-logout :after #'ejira--clear-priority-scheme-cache)

(defun ejira--get-priority-scheme (issue-key &optional refresh)
  "Return the ordered priority scheme applicable to ISSUE-KEY.
The result is read from Jira's issue edit metadata and cached for the active
session.  A nil result means the priority field is not editable or Jira did
not provide allowed values."
  (unless (hash-table-p ejira--priority-scheme-cache)
    (setq ejira--priority-scheme-cache (make-hash-table :test #'equal)))
  (let ((cache-key (ejira--priority-scheme-cache-key issue-key)))
    (or (and (not refresh) (gethash cache-key ejira--priority-scheme-cache))
        (condition-case err
            (let ((scheme (ejira--parse-priority-scheme
                           (jiralib2-session-call
                            (format "/rest/api/2/issue/%s/editmeta" issue-key)))))
              (when scheme
                (puthash cache-key scheme ejira--priority-scheme-cache))
              scheme)
          (error
           (display-warning
            'ejira
            (format "Could not retrieve priority scheme for %s: %s"
                    issue-key (error-message-string err))
            :warning)
           nil)))))

(defun ejira--priority-entry-by-id (scheme priority-id)
  "Return the entry in SCHEME whose Jira ID is PRIORITY-ID."
  (when priority-id
    (cl-find (ejira--priority-id-string priority-id) scheme
             :key (lambda (entry) (plist-get entry :id))
             :test #'equal)))

(defun ejira--priority-entry-by-rank (scheme rank)
  "Return the RANK-th entry in ordered SCHEME, or nil."
  (when (and (integerp rank) (> rank 0))
    (nth (1- rank) scheme)))

(defun ejira--priority-policy (project)
  "Return the configured priority policy for PROJECT, or nil."
  (cdr (assoc project ejira-priority-policies)))

(defun ejira--priority-policy-rank (project priority-id)
  "Return PROJECT's configured rank for PRIORITY-ID, or nil."
  (when-let* ((policy (ejira--priority-policy project)))
    (or (cdr (assoc (ejira--priority-id-string priority-id)
                    (plist-get policy :ranks)))
        (plist-get policy :fallback-rank))))

(defun ejira--selectable-priority-scheme (project scheme)
  "Return the priorities from SCHEME selectable in PROJECT."
  (let* ((policy (ejira--priority-policy project))
         (selectable (plist-get policy :selectable)))
    (if (and policy selectable)
        (cl-remove-if-not
         (lambda (entry) (member (plist-get entry :id) selectable))
         scheme)
      scheme)))

(defun ejira--priority-rank (scheme priority-id &optional project)
  "Return the one-based rank of PRIORITY-ID in SCHEME.
Use PROJECT's configured policy when one exists."
  (or (ejira--priority-policy-rank project priority-id)
      (when-let* ((position
                  (cl-position (ejira--priority-id-string priority-id) scheme
                               :key (lambda (entry) (plist-get entry :id))
                               :test #'equal)))
        (1+ position))))

(defun ejira--priority-entry-for-rank (project scheme rank)
  "Return the selectable SCHEME entry corresponding to PROJECT RANK."
  (cl-find rank (ejira--selectable-priority-scheme project scheme)
           :key (lambda (entry)
                  (ejira--priority-rank scheme (plist-get entry :id) project))))

(defun ejira--default-priority-id (project &optional reference-key)
  "Return the default priority ID for new issues in PROJECT.
REFERENCE-KEY supplies an existing issue whose edit metadata can provide the
scheme when PROJECT has no explicit policy."
  (let* ((policy (ejira--priority-policy project))
         (configured (plist-get policy :default))
         (selectable (plist-get policy :selectable)))
    (or configured
        (car selectable)
        (when reference-key
          (car (mapcar (lambda (entry) (plist-get entry :id))
                       (ejira--get-priority-scheme reference-key)))))))

(defun ejira--new-issue-priority-id (marker project &optional reference-key)
  "Return the priority ID to create the heading at MARKER with in PROJECT.
The heading's Org priority cookie selects the selectable Jira priority
of the same rank (PROJECT's policy, else the scheme of REFERENCE-KEY).
Without a cookie, or when no selectable priority has that rank, the
policy's configured default applies.  Returns nil when neither exists;
creation then asks `ejira--default-priority-id', which may need the
server, at send time rather than while the plan is built."
  (let* ((cookie (org-with-point-at marker
                   (save-excursion
                     (org-back-to-heading t)
                     (when (looking-at org-priority-regexp)
                       (match-string-no-properties 2)))))
         (rank (ejira--org-priority-rank cookie))
         (selectable (plist-get (ejira--priority-policy project) :selectable))
         (from-rank
          (when rank
            (if selectable
                (cl-find-if (lambda (id)
                              (equal (ejira--priority-policy-rank project id) rank))
                            selectable)
              (when reference-key
                (plist-get (ejira--priority-entry-for-rank
                            project (ejira--get-priority-scheme reference-key) rank)
                           :id))))))
    (or from-rank
        (plist-get (ejira--priority-policy project) :default))))

(defun ejira--org-priority-numeric-p ()
  "Return non-nil when Org's configured priority range is numeric."
  (< org-priority-lowest 65))

(defun ejira--org-priority-for-rank (rank)
  "Return the Org priority value corresponding to Jira scheme RANK."
  (if (ejira--org-priority-numeric-p)
      rank
    (+ org-priority-highest (1- rank))))

(defun ejira--org-priority-rank (priority)
  "Return the Jira-style rank represented by Org PRIORITY.
PRIORITY may be the string captured from an Org priority cookie."
  (when priority
    (let ((value (org-priority-to-value (format "%s" priority))))
      (if (ejira--org-priority-numeric-p)
          value
        (1+ (- (upcase value) (upcase org-priority-highest)))))))

(defun ejira--ensure-org-priority-range (rank)
  "Extend Org's configured priority range to include Jira scheme RANK."
  (let ((lowest (ejira--org-priority-for-rank rank)))
    (when (> lowest org-priority-lowest)
      (setq org-priority-lowest lowest))
    ;; Older Org versions and orgist use the unprefixed aliases.
    (when (and (boundp 'org-lowest-priority)
               (> lowest org-lowest-priority))
      (setq org-lowest-priority lowest))))

(defun ejira--set-task-priority (marker priority-id priority-name scheme
                                        &optional project)
  "Set MARKER's Org priority and Jira metadata from SCHEME.
PRIORITY-ID and PRIORITY-NAME are authoritative Jira values.  If the ID is
not present in SCHEME, preserve the existing Org cookie but still record the
Jira identity so a later refresh can retry the mapping safely."
  (org-with-point-at marker
    (if priority-id
        (progn
          (let ((rank (ejira--priority-rank scheme priority-id project)))
            (if rank
                (progn
                  (ejira--ensure-org-priority-range rank)
                  (org-priority (ejira--org-priority-for-rank rank))
                  (org-set-property ejira-priority-rank-property
                                    (number-to-string rank)))
              (org-delete-property ejira-priority-rank-property)))
          (org-set-property ejira-priority-id-property
                            (ejira--priority-id-string priority-id))
          (if priority-name
              (org-set-property ejira-priority-name-property priority-name)
            (org-delete-property ejira-priority-name-property)))
      (when (save-excursion
              (org-back-to-heading t)
              (looking-at org-priority-regexp))
        (org-priority 'remove))
      (org-delete-property ejira-priority-id-property)
      (org-delete-property ejira-priority-name-property)
      (org-delete-property ejira-priority-rank-property))))

(defun ejira--record-priority-identity (priority)
  "Record PRIORITY as the Jira priority of the heading at point.
PRIORITY is a plist with :id, :name and :rank, the priority Jira holds
once a push has succeeded.  The Org cookie is left as it is: it is the
local edit that produced PRIORITY.  Without this, a pushed cookie edit
keeps disagreeing with the stored rank and the heading stays dirty
forever (see `ejira--priority-cookie-modified-p')."
  (when-let* ((id (plist-get priority :id)))
    (org-set-property ejira-priority-id-property (ejira--priority-id-string id))
    (if-let* ((name (plist-get priority :name)))
        (org-set-property ejira-priority-name-property name)
      (org-delete-property ejira-priority-name-property))
    (if-let* ((rank (plist-get priority :rank)))
        (org-set-property ejira-priority-rank-property (number-to-string rank))
      (org-delete-property ejira-priority-rank-property))))

(defun ejira--local-priority-entry (marker scheme &optional project)
  "Return the Jira priority entry represented by MARKER, or nil.
Headings without `JiraPriorityId' are legacy data and deliberately do not
produce an outbound priority.  Once metadata exists, a direct Org cookie edit
is resolved by the current scheme rank; the stored ID is used when the rank
has not changed so duplicate or renamed Jira names remain safe."
  (when scheme
    (org-with-point-at marker
      (let* ((stored-id (org-entry-get (point-marker)
                                       ejira-priority-id-property))
             (stored-entry (ejira--priority-entry-by-id scheme stored-id))
             (priority (save-excursion
                         (org-back-to-heading t)
                         (when (looking-at org-priority-regexp)
                           (match-string 2))))
             (rank (ejira--org-priority-rank priority))
             (stored-rank (ejira--priority-rank
                           scheme (plist-get stored-entry :id) project)))
        (when (and stored-entry rank)
          (if (= rank stored-rank)
              stored-entry
            (ejira--priority-entry-for-rank project scheme rank)))))))

(defun ejira--project-file-name (key)
  "Get file path for the project KEY."
  (if (s-ends-with? "/" ejira-org-directory)
      (concat ejira-org-directory key ".org")
    (concat ejira-org-directory "/" key ".org")))


(defun ejira--update-project (key)
  "Pull the project KEY from the server and update it's org state."
  (save-window-excursion
    (save-current-buffer
      (let* ((existing-heading (ejira--find-heading key))
             (project (ejira--parse-project (jiralib2-get-project key)))
             (project-file-name (ejira--project-file-name key))
             (exists-p (f-exists-p project-file-name)))

        ;; We need to write empty file so that `org-id' will start tracking it.
        (unless exists-p
          (write-region "" nil project-file-name)
          (funcall ejira-new-project-file-function project-file-name))
        (let ((project-buffer (or (find-buffer-visiting project-file-name)
                                  (find-file-noselect project-file-name))))

          (unless existing-heading
            (ejira--new-heading project-buffer nil key))

          (ejira--set-summary key (ejira-project-name project))
          (ejira--set-property key "TYPE" "ejira-project"))))))

(defmacro ejira--with-bind-struct (type instance &rest body)
  "Bind slots of INSTANCE to locals while evaluating BODY.
The slots are parsed from struct TYPE."
  (let ((sym (gensym)))
    `(let* ,(cons
             `(,sym ,instance)
             (mapcar
              (lambda (s) `(,s (cl-struct-slot-value ',type ',s ,sym)))
              (mapcar #'car (cdr (cl-struct-slot-info type)))))
       ,@body)))
(function-put #'ejira--with-bind-struct 'lisp-indent-function 'defun)

(defvar ejira--force-full-update nil
  "When non-nil, `ejira--update-task' applies the remote content even if
the heading's `Modified' timestamp already matches Jira's.
Bound by the reconcile cycle when it (re)establishes a remote baseline:
the baseline asserts the heading reflects Jira, so a stale shortcut --
comments never imported, a pushed text never re-rendered -- must not
be acknowledged as synced.")

(defvar ejira--discard-local-edits nil
  "When non-nil, `ejira--update-task' replaces pending local edits with Jira's.
Bound by `ejira-pull-item-under-point': taking Jira's version is how a
held issue whose local copy is stale gets resolved without pushing it.")

(defvar ejira--shallow-only nil
  "When non-nil, `ejira--update-task-light' must not escalate to a full update.
Bound by `ejira--apply-sync' for shallow (auto-pull) syncs.")

(defvar ejira--deferred-keys nil
  "Issue keys skipped by a shallow sync because no local heading was found.")

(defvar ejira--syncing nil
  "Non-nil during `ejira-update-project' to suppress per-op outline expand.")

;;; Write authorization
;;
;; Invariant: nothing is ever sent to Jira without the user confirming it
;; in the review buffer.  Every Jira write in ejira goes through
;; `ejira--jira-write', which refuses to run unless the confirmed review
;; items are executing (`ejira-confirm--execute' binds the flag).  Pulls,
;; searches and metadata reads are not writes and are never gated.

(defvar ejira--jira-write-authorized nil
  "Non-nil only while confirmed review items are executing.
Bound by `ejira-confirm--execute' around the execution of the items
the user confirmed.  Never set it globally.")

(define-error 'ejira-unconfirmed-write
              "ejira: refusing to write to Jira without a confirmed review")

(defun ejira--assert-jira-write-authorized (what)
  "Signal `ejira-unconfirmed-write' for WHAT unless a review confirmed it."
  (unless ejira--jira-write-authorized
    (signal 'ejira-unconfirmed-write (list what))))

(defmacro ejira--jira-write (what &rest body)
  "Run BODY, a Jira write described by WHAT, only from a confirmed review.
Outside the execution of confirmed review items this signals
`ejira-unconfirmed-write' before BODY runs, so nothing reaches Jira."
  (declare (indent 1) (debug (form body)))
  `(progn
     (ejira--assert-jira-write-authorized ,what)
     ,@body))

(defvar ejira--heading-cache nil
  "Hash table ID->marker, valid for the duration of one `ejira-update-project'.
Avoids repeated linear file scans for the same heading.  Markers auto-update
on buffer edits, so they stay valid through property changes.  Entries for
refiled headings are evicted after the refile.")

(defvar ejira--pre-scanning nil
  "Bound to t when the buffer is pre-expanded for a push scan+build pass.
Like `ejira--syncing', causes `ejira--with-expand-all' to skip the per-call
`outline-show-all' since the caller already widened and showed everything.")

(defmacro ejira--with-expand-all (&rest body)
  "Evalate BODY while all outline contents are visible.
During sync (`ejira--syncing' t) or a push scan (`ejira--pre-scanning' t)
the buffer is pre-expanded once and this macro becomes a bare progn to
avoid repeated save/restore overhead."
  `(if (or ejira--syncing ejira--pre-scanning)
       (progn ,@body)
     (org-save-outline-visibility t
       (outline-show-all)
       ,@body)))
(function-put #'ejira--with-expand-all 'lisp-indent-function 'defun)

(defmacro ejira--with-point-on (id &rest body)
  "Execute BODY with point on the item ID header."
  `(org-with-point-at (or (ejira--find-heading ,id)
                          (error "Item %s not found" ,id))
     ,@body))
(function-put #'ejira--with-point-on 'lisp-indent-function 'defun)

(defun ejira--update-task-light (issue-key status assignee &optional resolution)
  "Update only the STATUS and ASSIGNEE of issue ISSUE-KEY.

If the issue heading does not exist, fall back to a full update -- unless
`ejira--shallow-only' is set, in which case ISSUE-KEY is recorded in
`ejira--deferred-keys' and skipped.  That fallback costs a synchronous
`jiralib2-get-issue' plus a full subtree rewrite per key, which is not
something a background auto-pull should ever do."
  (if (not (ejira--find-heading issue-key))
      (if ejira--shallow-only
          (progn (cl-pushnew issue-key ejira--deferred-keys :test #'equal) nil)
        (ejira--update-task issue-key))

    ;; A shallow pull may only acknowledge what it fetched.  A heading
    ;; with a pending local state edit is left entirely alone: applying
    ;; the remote state and re-baselining would silently acknowledge work
    ;; that was never pushed.  The full reconcile or the push flow
    ;; resolves it.  So is a heading never synced (`ejira--never-synced-p'):
    ;; nothing tells whether its state is older than Jira's, and the full
    ;; reconcile compares it.
    (let ((pending (ejira--with-point-on issue-key
                     (cond ((ejira--state-modified-p) 'edited)
                           ((ejira--never-synced-p) 'never-synced)))))
      (if pending
          (message (if (eq pending 'edited)
                       "ejira: %s has unpushed local edits; shallow pull skipped"
                     "ejira: %s was never synced; shallow pull skipped")
                   issue-key)
        (ejira--with-point-on issue-key
          (unless (equal (org-entry-get (point-marker) "Status") status)
            (org-set-property "Status" status))
          (let ((target-assignee (or assignee "")))
            (unless (equal (org-entry-get (point-marker) "Assignee") target-assignee)
              (org-set-property "Assignee" target-assignee)))
          (when ejira-assigned-tagname
            (let ((has-tag (member ejira-assigned-tagname (org-get-tags))))
              (if (equal assignee (ejira--my-fullname))
                  (unless has-tag (org-toggle-tag ejira-assigned-tagname 'on))
                (when has-tag (org-toggle-tag ejira-assigned-tagname 'off))))))
        (ejira--set-todo-state issue-key
                               (funcall ejira-todo-state-fn status resolution))
        ;; Refresh the baseline so sync-induced state/assignee changes are
        ;; not mistaken for local edits.  Only the state part, the fields
        ;; this pull fetched: moving the content part would silently
        ;; acknowledge unpushed summary/description edits.
        (ejira--with-point-on issue-key
          (ejira--update-state-baseline))))))

(defun ejira--auto-sync-log (header lines)
  "Append LINES under HEADER to the `*ejira sync log*' buffer.
HEADER is the file a cycle reconciled, or what produced the lines
\(\"confirmed push\").  The log buffer is never displayed automatically."
  (when lines
    (with-current-buffer (get-buffer-create "*ejira sync log*")
      (goto-char (point-max))
      (insert (format-time-string "[%Y-%m-%d %H:%M:%S] ") header "\n")
      (dolist (l lines)
        (insert "  " l "\n")))))

(defun ejira--update-task-or-hold (issue &optional on-hold)
  "Pull ISSUE with `ejira--update-task'; hold it when its markup fails.
ISSUE is an issue key, a parsed `ejira-task', or a REST item alist.
When the remote summary, description or a comment cannot be converted
to Org, nothing is written (see `ejira--update-task') and nil is
returned.  The hold is reported by calling ON-HOLD with the key and a
reason line, or, without ON-HOLD, recorded in the `*ejira sync log*'
buffer.  Returns non-nil when the pull was applied."
  (let ((key (cond ((stringp issue) issue)
                   ((ejira-task-p issue) (ejira-task-key issue))
                   (t (ejira--alist-get issue 'key)))))
    (condition-case err
        (progn
          (ejira--update-task
           (if (or (stringp issue) (ejira-task-p issue))
               issue
             (let ((ejira-parser-signal-failures t))
               (ejira--parse-item issue))))
          t)
      (ejira-parser-error
       (let ((line (format "%s: remote markup could not be converted (%s); pull held"
                           key (cadr err))))
         (if on-hold
             (funcall on-hold key line)
           (ejira--auto-sync-log
            (or (ignore-errors
                  (buffer-file-name (marker-buffer (ejira--find-heading key))))
                "ejira")
            (list line))
           (message "ejira: %s held: remote markup could not be converted" key)))
       nil))))

(defun ejira--validate-remote-markup (description comments)
  "Signal `ejira-parser-error' unless DESCRIPTION and COMMENTS convert to Org.
DESCRIPTION is JIRA markup; COMMENTS are `ejira-comment' structs.  Run
before a pull mutates anything, so a conversion failure holds the
whole issue instead of leaving it half-updated or storing raw markup."
  (let ((ejira-parser-signal-failures t))
    (ejira--parse-body description)
    (dolist (c comments)
      (ejira--parse-body (ejira-comment-body c)))))

(defun ejira--update-task (issue-key)
  "Pull the task ISSUE-KEY from the server and update it's org state.
Signals `ejira-parser-error', before changing anything but the priority
metadata, when the remote summary, description or a comment cannot be
converted to Org; callers hold the issue and report it."
  (let ((ejira-parser-signal-failures t))
    (ejira--update-task-1 issue-key)))

(defun ejira--update-task-1 (issue-key)
  "Implementation of `ejira--update-task' for ISSUE-KEY."
  (ejira--with-bind-struct ejira-task (if (ejira-task-p issue-key) issue-key
                                        (ejira--parse-item
                                         (jiralib2-get-issue issue-key)))

    ;; The fetch above may have waited on Jira while a file changed.
    (unless (ejira-task-p issue-key)
      (ejira--refresh-buffers))

    (let ((org-type (cond ((equal type ejira-epic-type-name) 'ejira-epic)
                          ((equal type ejira-story-type-name) 'ejira-story)
                          ((equal type ejira-subtask-type-name) 'ejira-subtask)
                          (t 'ejira-issue))))

      ;; Ensure that the project file is there to begin with.
      (unless (ejira--find-heading project) (ejira--update-project project))

      ;; Subtasks parent needs to be updated first so we can refile.  Only
      ;; within the synced projects: a parent or epic in another project
      ;; would make ejira create a project file for it and move this issue
      ;; there, out of the file that holds it (observed: an issue under an
      ;; epic of another project left the RNDSEC project file for a new
      ;; SPM file).
      (when (and parent (ejira--synced-key-p parent)
                 (not (ejira--find-heading parent)))
        (ejira--update-task parent))

      ;; Epic needs to be updated first, so that we can refile
      (when (and epic (ejira--synced-key-p epic)
                 (not (ejira--find-heading epic)))
        (ejira--update-task epic))

      ;; Find or create the issue heading.  An issue missing locally may
      ;; be the outcome of a creation whose response was lost: its
      ;; journaled heading takes the key instead of a duplicate heading.
      (let ((adopted
             (unless (ejira--find-heading key)
               (when (fboundp 'helm-ejira-invalidate-cache) (helm-ejira-invalidate-cache))
               (or (and (fboundp 'ejira--adopt-creation-journal)
                        (ejira--adopt-creation-journal
                         (make-ejira-task :key key :summary summary :created created
                                          :parent parent :epic epic :project project)))
                   (progn
                     (ejira--new-heading (marker-buffer (ejira--find-heading project))
                                         (or parent project)
                                         key)
                     nil)))))
        ;; Bind the marker so the skip check
        ;; and any other callers reuse the same cache hit rather than calling
        ;; ejira--find-heading again.
        (let* ((key-m (ejira--find-heading key))
               (modified-p
                (or ejira--force-full-update
                    ejira--discard-local-edits
                    (not (equal (org-entry-get key-m "Modified")
                                (format-time-string "%Y-%m-%d %H:%M:%S"
                                                    updated "UTC")))))
               ;; A heading written by hand for an existing issue has no
               ;; baseline, so nothing marks its text as edited, and the
               ;; pull used to replace it with Jira's (observed: an
               ;; issue's release notes and checklist, written in the
               ;; file, gave way to its original description, and
               ;; another's to an empty one).  What differs is kept, as
               ;; unpushed local edits are; a review sends it, or the
               ;; text moves to a projection.  Only a pull that applies
               ;; Jira's fields can lose any.  An adopted creation's
               ;; content is restored below instead.
               (never-synced-held
                (when (and modified-p (not adopted) (not ejira--discard-local-edits))
                  (org-with-point-at key-m
                    (when (ejira--never-synced-p)
                      (ejira--never-synced-held
                       (ejira--remote-differences
                        :summary summary :description description
                        :status status :resolution resolution
                        :deadline deadline :priority-id priority-id))))))
               ;; Only the content fields gate summary/description imports:
               ;; a pending local state edit must not block a description
               ;; pull.
               (local-dirty-p
                (and (not ejira--discard-local-edits)
                     (or (org-with-point-at key-m (ejira--content-modified-p))
                         (cl-some (lambda (d) (memq (car d) '(summary description deadline)))
                                  never-synced-held))))
               (state-dirty-p
                ;; Pending local state edits (todo keyword, assignee,
                ;; status): the pull keeps the local values and leaves them
                ;; dirty for the push flow instead of reversing them.
                (and (not ejira--discard-local-edits)
                     (or (org-with-point-at key-m (ejira--state-modified-p))
                         (and (assq 'state never-synced-held) t))))
               (stored-priority-id
                (org-entry-get key-m ejira-priority-id-property))
               (stored-priority-name
                (org-entry-get key-m ejira-priority-name-property))
               (stored-priority-rank
                (org-entry-get key-m ejira-priority-rank-property))
               (priority-scheme
                (when priority-id (ejira--get-priority-scheme key)))
               (remote-priority-rank
                (when priority-id
                  (ejira--priority-rank priority-scheme priority-id project)))
               (priority-needs-sync
                (or modified-p
                    (not (equal stored-priority-id priority-id))
                    (not (equal stored-priority-name priority))
                    (not (equal stored-priority-rank
                                (and remote-priority-rank
                                     (number-to-string remote-priority-rank))))))
               (priority-migration-skipped-p
                (and local-dirty-p
                     (not stored-priority-id)
                     priority-needs-sync))
               (priority-applied-p nil))

          ;; Priority metadata is handled separately so an unchanged heading can
          ;; still be migrated from the old global name map.
          (when (and priority-needs-sync (not priority-migration-skipped-p))
            (ejira--set-task-priority key-m priority-id priority priority-scheme project)
            (setq priority-applied-p t))

          ;; Skip expensive field/comment updates when Jira reports no changes.
          ;; Modified stores the last-seen Jira updated timestamp; equality means
          ;; nothing else on the server changed since the last sync.
          (when modified-p
            ;; Convert first, change second: a description or comment that
            ;; cannot be converted aborts the pull before the heading is
            ;; touched, so it is never half-applied.
            (ejira--validate-remote-markup (unless local-dirty-p description)
                                           comments)
            (unless state-dirty-p
              (ejira--set-todo-state key (funcall ejira-todo-state-fn status resolution)))

            (ejira--set-property key "TYPE" (symbol-name org-type))

            ;; JIRA's copy of the summary and description must not overwrite
            ;; unpushed local edits: the push-confirmation flow owns outbound
            ;; changes, and clobbering here would silently drop them.
            (when local-dirty-p
              (message "ejira: %s has unpushed local edits; keeping local summary and description"
                       key))
            (when never-synced-held
              (message "ejira: %s was never synced and differs from Jira (%s); keeping the local version"
                       key (mapconcat #'cdr never-synced-held ", ")))
            (unless local-dirty-p
              (ejira--set-summary key summary))

            ;; Set the sprint tag
            (if state-dirty-p
                (message "ejira: %s has unpushed local state edits; keeping local state"
                         key)
              (ejira--with-point-on key
                (dolist (tag (org-get-tags))
                  (when (s-starts-with-p ejira-sprint-tagname-prefix tag)
                    (org-toggle-tag tag 'off)))

                (when sprint (org-toggle-tag sprint 'on))

                ;; Update deadline (4 is the prefix argument to remove deadline)
                ;; The deadline is a content field: a pending local edit must
                ;; not be clobbered with the remote value.
                (unless local-dirty-p
                  (if deadline (org-deadline nil deadline) (org-deadline '(4))))

                (org-set-property "Status" status)
                (when reporter
                  (org-set-property "Reporter" reporter))
                (org-set-property "Assignee" (or assignee ""))
                (when ejira-assigned-tagname
                  (if (equal assignee (ejira--my-fullname))
                      (org-toggle-tag ejira-assigned-tagname 'on)
                    (org-toggle-tag ejira-assigned-tagname 'off)))

                (org-set-property "Issuetype" type)
                (org-set-property "Created" (format-time-string "%Y-%m-%d %H:%M:%S"
                                                                created "UTC"))
                (when-let* ((minutes (and estimate (/ estimate 60))))
                  (org-set-property "Effort" (format "%02d:%02d" (/ minutes 60) (% minutes 60))))
                (when-let* ((minutes (and remaining-estimate (/ remaining-estimate 60))))
                  (org-set-property "Left" (format "%02d:%02d" (/ minutes 60) (% minutes 60))))))

            (ejira--get-subheading (ejira--find-heading key) ejira-comments-heading-name)
            (unless local-dirty-p
              (ejira--set-jira-description-jira-markup key description))

            ;; Update existing, and insert missing comments
            (mapc (-partial #'ejira--update-comment key) comments)

            ;; Delete removed comments -- but only when the embedded comment
            ;; list is provably complete: a truncated page (Jira serves one
            ;; page inside the issue response) must never delete local
            ;; comments that merely fell outside it.
            (if comments-complete
                (ejira--kill-deleted-comments key (mapcar 'ejira-comment-id comments))
              (message "ejira: %s comment list incomplete; skipping comment deletion" key))

            ;; Ensure comments are ordered by creation
            (ejira--sort-comments key)

            ;; Refile to enforce the Jira hierarchy.  Inside ejira-org-directory
            ;; always enforce, so subtasks and stories stay nested correctly.
            ;; A heading the user placed outside it (a refiled epic living with
            ;; its backlog) is only re-nested within its own file: moving it
            ;; to a parent in another file would take the whole subtree out of
            ;; the user's file (observed: an epic's subtree moved into the
            ;; project file under its Initiative).  Use file-truename on both
            ;; sides to handle symlinks.
            (let* ((target (cond ((and parent (ejira--find-heading parent)) parent)
                                 ((and epic (ejira--find-heading epic)) epic)
                                 (t project)))
                   (heading-buf (marker-buffer (ejira--find-heading key)))
                   (heading-file (buffer-file-name heading-buf))
                   (target-m (ejira--find-heading target))
                   (in-ejira-dir (ejira--file-in-org-directory-p heading-file))
                   (same-buffer (and target-m (eq (marker-buffer target-m) heading-buf))))
              (when (if in-ejira-dir
                        t
                      (and (or parent epic) same-buffer))
                (ejira--refile key target)))
            (message "Updated %s: %s" key summary)
            ;; Record the baselines of the version just applied, so later
            ;; local and remote edits are detectable.  Kept inside the
            ;; guard: an unchanged item keeps its still-valid baselines and
            ;; pays nothing -- recomputing them for every item turned a
            ;; no-op sync into O(items) body scans.  A dirty heading keeps
            ;; both: re-recording the local one would erase the very signal
            ;; that the edit still needs pushing, and advancing the remote
            ;; one would hide the remote change it was made against, which
            ;; the next pull must still apply.
            (unless (or local-dirty-p state-dirty-p)
              (ejira--with-point-on key
                (ejira--update-local-baseline)
                ;; Every task parsed from a REST item carries it.
                (when remote-identity
                  (ejira--store-remote-baseline-of remote-identity updated)))))

          ;; For an unchanged, clean heading whose priority metadata was
          ;; migrated, that metadata is the only content change and must
          ;; establish a new clean baseline.
          (when (and priority-applied-p (not modified-p)
                     (not local-dirty-p) (not state-dirty-p))
            (ejira--with-point-on key (ejira--update-local-baseline))))
        ;; The pull replaced an adopted heading's content with what the
        ;; creation sent; local edits made since were never sent.
        (when adopted
          (ejira--restore-adopted-content key adopted))))))

(defun ejira--update-comment (key comment)
  "Update comment list of item KEY with data from COMMENT."
  (org-with-point-at (ejira--get-comment-heading key (ejira-comment-id comment))
    (ejira--with-expand-all
      (org-set-property "Author" (ejira-comment-author comment))
      (let ((created (ejira-comment-created comment))
            (updated (ejira-comment-updated comment)))

        (org-set-property "Created" (format-time-string "%Y-%m-%d %H:%M:%S"
                                                        created "UTC"))
        (when (not (equal created updated))
          (org-set-property "Modified" (format-time-string "%Y-%m-%d %H:%M:%S"
                                                           updated "UTC"))))
      (ejira--set-heading-summary
       (point-marker)
       (format "[%s] %s"
               (format-time-string "%Y-%m-%d %a %H:%M"
                                   (ejira-comment-created comment) "UTC")
               (ejira-comment-author comment)))
      (ejira--set-heading-body-jira-markup
       (point-marker)
       (ejira-comment-body comment))
      (ejira--update-local-baseline))))

(defun ejira--get-comment-heading (key id)
  "Get marker to comment ID of item KEY. Create heading if it does not exits."
  (org-with-point-at (ejira--get-subheading (ejira--find-heading key)
                                            ejira-comments-heading-name)
    (or (ejira--find-child-heading-property "CommId" id)
        (org-with-wide-buffer
         (ejira--with-expand-all
           (org-insert-heading-respect-content t)
           (insert "<new comment>")
           (org-demote-subtree)
           (beginning-of-line)
           (org-set-property "CommId" id)
           (org-set-property "TYPE" "ejira-comment")
           (point-marker))))))

(defun ejira--comment-heading-markers (comments)
  "Return markers on the comment headings (with a CommId) under COMMENTS.
COMMENTS is a marker on an issue's Comments heading.  Walks the outline
instead of using `org-map-entries', whose org-element cache scan can
wedge into an uninterruptible loop after many edits to a large buffer
(observed during a long reconcile cycle)."
  (org-with-point-at comments
    (let ((end (save-excursion (ejira--true-subtree-end)))
          markers)
      (save-excursion
        (while (and (outline-next-heading) (< (point) end))
          (when (org-entry-get (point) "CommId")
            (push (point-marker) markers))))
      (nreverse markers))))

(defun ejira--sort-comments (key)
  "Sort comments of item KEY by creation time.
Skipped unless the comments are out of order: `org-sort-entries' on an
already-sorted subtree is pointless and, with a live org-element cache,
can wedge into an uninterruptible loop."
  (org-with-point-at (ejira--get-subheading (ejira--find-heading key)
                                            ejira-comments-heading-name)
    (let ((times (mapcar (lambda (m)
                           (or (org-entry-get m "Created") ""))
                         (ejira--comment-heading-markers (point-marker)))))
      (unless (equal times (sort (copy-sequence times) #'string<))
        (condition-case nil
            (org-sort-entries nil ?r nil #'time-less-p "Created" nil)
          (user-error nil))))))  ;; User error thrown if no subheadings

(defun ejira--kill-deleted-comments (key ids)
  "Kill all comments of item KEY whoes ids are not found from IDS."
  (ejira--with-point-on key
    (mapc
     (lambda (m) (org-with-point-at m
                   (ejira--with-expand-all
                     (delete-region (point) (ejira--true-subtree-end)))))
     (cl-remove-if
      (lambda (m) (member (org-entry-get m "CommId") ids))
      (ejira--comment-heading-markers
       (ejira--get-subheading (ejira--find-heading key)
                              ejira-comments-heading-name))))))

(defun ejira--get-comment-capture-target (key)
  "Get an `org-capture'-target for adding a comment to task KEY."
  (ejira--with-point-on key
    (let ((l `(,(ejira--strip-properties (org-get-heading t t t t)))))
      (condition-case nil
          (while t
            (outline-up-heading 1 t)
            (setq l (cons (ejira--strip-properties (org-get-heading t t t t)) l)))
        (error nil))
      `(file+olp ,(buffer-file-name) ,@l ,ejira-comments-heading-name))))

(defun ejira--capture-comment (key)
  "Capture a comment into task KEY."
  (let ((org-capture-templates
         `(("x" "Comment" entry
            ,(ejira--get-comment-capture-target key)
            "* <new comment>\n:PROPERTIES:\n:TYPE:     ejira-comment\n:END:\n%?"))))
    (org-capture nil "x")))

(defun ejira--post-capture-comment ()
  "Stage captured comment for push via ejira-confirm on next save."
  (unless org-note-abort
    (when-let* ((m (save-excursion
                    (when (search-backward "<new comment>" nil t)
                      (beginning-of-line)
                      (point-marker)))))
      (when (equal (org-entry-get m "TYPE") "ejira-comment")
        ;; Initialise the baseline so the heading is clean.  The scan
        ;; detects it as a new-comment draft (TYPE=ejira-comment, no CommId).
        (org-with-point-at m (ejira--update-local-baseline))))))

(defun ejira--heading-body-level (heading)
  "Return the heading-shift level used when parsing JIRA body under HEADING."
  (org-with-point-at heading
    (org-current-level)))

(defun ejira--expected-org-body (heading content)
  "Return the org body that JIRA markup CONTENT would produce under HEADING.
This mirrors exactly what `ejira--set-heading-body-jira-markup' stores, so it
can be compared against the current body to detect whether a push is needed."
  (ejira--parse-body content (ejira--heading-body-level heading)))

(defun ejira--set-heading-body-jira-markup (heading content)
  "Update body of heading HEADING to parsed JIRA markup from CONTENT.
The content will be adjusted based on the heading level.  Signals
`ejira-parser-error' rather than storing unconverted markup."
  (let ((ejira-parser-signal-failures t))
    (ejira--set-heading-body heading (ejira--expected-org-body heading content))))

(defun ejira--set-jira-description-jira-markup (id content)
  "Set issue ID's Jira-facing description from Jira markup CONTENT.

For a projected heading, update its `JIRA_DESCRIPTION' child and leave
its local body untouched.  Otherwise rewrite the task's owned body
region (see `ejira--description-boundary').  Signals
`ejira-parser-error' rather than storing unconverted markup."
  (let ((ejira-parser-signal-failures t))
    (ejira--set-jira-description-jira-markup-1 id content)))

(defun ejira--set-jira-description-jira-markup-1 (id content)
  "Implementation of `ejira--set-jira-description-jira-markup' for ID, CONTENT."
  (ejira--with-point-on id
    (cond
     ((ejira--jira-projection-p)
      (let ((description
             (or (ejira--find-child-heading ejira-jira-description-heading-name)
                 (when (and content (not (string-empty-p content)))
                   (ejira--get-subheading (point-marker)
                                          ejira-jira-description-heading-name)))))
        (when description
          (ejira--set-heading-body-jira-markup description content))))
     (t
      (ejira--set-task-description
       (ejira--parse-body
        content
        (save-excursion (org-back-to-heading t) (org-current-level))))))))

(defun ejira--set-jira-description-org (id content)
  "Set issue ID's Jira-facing description to the Org text CONTENT.
The Org counterpart of `ejira--set-jira-description-jira-markup', for
local text that must come back exactly as it was written."
  (ejira--with-point-on id
    (cond
     ((ejira--jira-projection-p)
      (when-let* ((description
                   (or (ejira--find-child-heading ejira-jira-description-heading-name)
                       (unless (string-empty-p content)
                         (ejira--get-subheading (point-marker)
                                                ejira-jira-description-heading-name)))))
        (ejira--set-heading-body description content)))
     (t
      (ejira--set-task-description content)))))

(defun ejira--restore-adopted-content (key content)
  "Put back the local CONTENT of KEY's heading that a pull replaced.
CONTENT is (SUMMARY . DESCRIPTION), as `ejira--adopt-creation-journal'
captured it before the pull.  A field the pull left equal is not
touched.  A restored field differs from the baseline the pull wrote,
so the heading is dirty and the next review offers the local version."
  (ejira--with-point-on key
    (unless (equal (ejira--push-normalize (car content))
                   (ejira--push-normalize (ejira--jira-summary)))
      (ejira--set-summary key (car content)))
    (unless (equal (ejira--push-normalize (cdr content))
                   (ejira--push-normalize (ejira--jira-description)))
      (ejira--set-jira-description-org key (cdr content)))))

(defun ejira--find-task-subheading (id heading)
  "Return marker to the subheading HEADING of task ID."
  (ejira--with-point-on id
    (ejira--find-child-heading heading)))

(defun ejira--parse-body (body &optional level)
  "Parse a JIRA BODY to insert it inside org header.
If LEVEL is given, shift all heading by it."
  (cl-flet ((r (a b c) (replace-regexp-in-string a b c)))
    (concat
     (s-trim
      (ejira-parser-jira-to-org
       (r "\r" ""  ; Windows line-endings: drop CR, keep the LF
          (r "\u00a0" " " ; Non-breaking space, JIRA likes these, Emacs doesn't
             (decode-coding-string (or body "") 'utf-8)))
       level))
     "")))

(defun ejira--get-project (key)
  "Get project id of item KEY."
  (ejira--with-point-on key
    (nth 1 (ejira-get-id-under-point "ejira-project"))))

(defun ejira--true-subtree-end ()
  "Return the buffer position where the current heading's subtree ends.
Computed by walking: the next heading at the same or a shallower level.
Do not rely on `org-end-of-subtree' with a second argument: recent org
versions changed that argument's meaning from \"to-the-end\" to
\"to-the-next-heading\", which silently changes every region built on
it."
  (save-excursion
    (let ((level (org-current-level)))
      (catch 'done
        (while (outline-next-heading)
          (when (<= (org-current-level) level)
            (throw 'done (line-beginning-position))))
        (point-max)))))

(defun ejira--body-start ()
  "Return where the body of the heading at point starts.

That is the first line after the heading's own planning line and
drawers, found with `org-end-of-meta-data'.  Searching the subtree for
the drawer regexps instead would walk into a child heading that
happens to have a drawer or a deadline line and silently discard the
body before it.

`org-end-of-meta-data' also skips the blank lines that follow the
metadata, landing on the first content line -- or on the next heading
when the body is empty.  The body starts before those blank lines
instead: they belong to the body, so a rewrite replaces them rather
than leaving them behind to accumulate one more on every write.
Backing up only crosses blank lines, which metadata never contains,
and never goes above the line after the heading.

Every function that reads or rewrites a heading's body region must
start it here.  Separate copies of this computation drifted apart
once already: one skipped the backoff when the body was empty or
opened with a heading, and every description write then added a
blank line before the Comments heading."
  (save-excursion
    (org-back-to-heading t)
    (let ((limit (line-beginning-position 2)))
      (org-end-of-meta-data t)
      (while (and (> (point) limit)
                  (save-excursion
                    (forward-line -1)
                    (looking-at-p "[ \t]*$")))
        (forward-line -1))
      (point))))

(defun ejira--trim-blank-lines (s)
  "Return S without its leading blank lines and trailing whitespace.
Unlike `string-trim', the indentation of the first content line is
kept: a body opening with an indented list item or a fixed-width
line must not lose it."
  (let ((s (or s "")))
    (when (string-match "\\`\\(?:[ \t\r]*\n\\)+" s)
      (setq s (substring s (match-end 0))))
    (if (string-match "[ \t\r\n]+\\'" s)
        (substring s 0 (match-beginning 0))
      s)))

(defun ejira--body-shape-canonical-p (raw)
  "Return non-nil when RAW body region has canonical blank-line boundaries.

RAW is the region text as stored, starting right after the heading's
metadata (see `ejira--body-start'), not a value returned by
`ejira--get-heading-body', which strips the leading newline and so
cannot tell one leading blank line from none.

Canonical is what `ejira--set-heading-body' and
`ejira--set-task-description' write: exactly one blank line between
the metadata and the first content line, and exactly one between the
last content line and the next heading -- or, for an empty body, a
single blank line."
  (or (equal raw "\n")
      ;; The first content line may be indented (a list item): only
      ;; a blank second line is a doubled leading blank.
      (and (string-match-p "\\`\n[ \t]*[^ \t\r\n]" raw)
           (string-match-p "[^ \t\r\n]\n\n\\'" raw))))

(defmacro ejira--with-narrow-to-body (heading &rest body)
  "Execute BODY while the buffer is narrowed to the content under HEADING.

The region starts at `ejira--body-start'.  The subtree end is
computed with point still on HEADING.  With `org-end-of-meta-data'
called first, a body consisting only of blank lines would leave point
on the *next* heading, and the subtree end would then be that
heading's end -- deleting a sibling."
  `(org-with-point-at ,heading
     (ejira--with-expand-all
       (goto-char ,heading)
       (org-back-to-heading t)
       (let ((end (save-excursion
                    (ejira--true-subtree-end))))
         (narrow-to-region (min (ejira--body-start) end) end))
       ,@body)))
(function-put #'ejira--with-narrow-to-body 'lisp-indent-function 'defun)

(defun ejira--heading-body-raw (heading)
  "Return the body region of HEADING exactly as stored.
The region starts at `ejira--body-start', so its leading blank lines
are included; `ejira--body-shape-canonical-p' needs them."
  (ejira--with-narrow-to-body heading
    (buffer-substring-no-properties (point-min) (point-max))))

(defun ejira--get-heading-body (heading)
  "Get body of HEADING."
  (ejira--with-narrow-to-body heading
    (let* ((buf (buffer-string))
           (s (if (and (> (length buf) 0)
                       (s-starts-with-p "\n" buf))
                  (substring buf 1)
                buf)))

      (set-text-properties 0 (length s) nil s)
      s)))

(defun ejira--strip-leading-blank-lines (s)
  "Return S without its leading blank lines."
  (if (string-match "\\`\\(?:[ \t\r]*\n\\)+" s)
      (substring s (match-end 0))
    s))

(defun ejira--heading-own-body-region ()
  "Return bounds of the current heading's body before its first child.
The region starts at `ejira--body-start', blank lines included, so
removing it leaves none of the old spacing behind."
  (org-with-wide-buffer
   (save-excursion
     (org-back-to-heading t)
     (let ((begin (ejira--body-start))
           (end (save-excursion
                  (if (org-goto-first-child)
                      (line-beginning-position)
                    (ejira--true-subtree-end)))))
       (cons (min begin end) end)))))

(defun ejira--get-heading-own-body (&optional heading)
  "Return direct body text of HEADING, excluding child headings.
The text starts at its first content line: the leading blank lines of
the region are spacing, not content."
  (if heading
      (org-with-point-at heading (ejira--get-heading-own-body))
    (let ((region (ejira--heading-own-body-region)))
      (ejira--strip-leading-blank-lines
       (buffer-substring-no-properties (car region) (cdr region))))))

(defconst ejira-pushable-types
  '("ejira-issue" "ejira-story" "ejira-subtask" "ejira-epic" "ejira-comment")
  "Heading TYPE values whose content can be pushed back to Jira.")

(defun ejira--task-heading-p ()
  "Return non-nil when the heading at point is a synchronized task.
A task carries a TODO keyword or an ejira issue TYPE; comment headings
and the reserved Comments container are never tasks."
  (or (org-get-todo-state)
      (let ((type (org-entry-get nil "TYPE")))
        (and type
             (member type ejira-pushable-types)
             (not (equal type "ejira-comment"))))))

(defun ejira--description-boundary ()
  "Return the position where the description-owned region of the task at point
ends.
Point must be on the task heading.  The region ends before the first
descendant heading that is itself a task or the reserved Comments
container, or at the end of the task's subtree.  Content after such a
boundary, for example prose following a nested task's subtree inside a
section, is not part of the owned region and stays local-only."
  (save-excursion
    (org-back-to-heading t)
    (let ((level (org-current-level)))
      (catch 'boundary
        (save-excursion
          (org-end-of-meta-data t)
          (let ((scan (lambda ()
                        (cond
                         ((<= (org-current-level) level)
                          (throw 'boundary (line-beginning-position)))
                         ((or (ejira--task-heading-p)
                              (equal (org-get-heading t t t t)
                                     ejira-comments-heading-name))
                          (throw 'boundary (line-beginning-position)))))))
            ;; `org-end-of-meta-data' lands directly on the first heading
            ;; when the task has no own body.  Test that heading before
            ;; advancing, or the first child (a task or the reserved
            ;; Comments container) would be skipped and swallowed by the
            ;; owned region -- and the next description rewrite deleted it.
            (when (org-at-heading-p)
              (funcall scan))
            (while (outline-next-heading)
              (funcall scan))
            ;; No boundary found: the owned region extends to the end of
            ;; the task's subtree (never past it, or sibling sections
            ;; would be swallowed).
            (org-back-to-heading t)
            (ejira--true-subtree-end)))))))

(defun ejira--task-description-region ()
  "Return (BEGIN . END) of the description-owned region of the task at point.
BEGIN is `ejira--body-start': the blank lines after the metadata are
part of the region, so a rewrite replaces rather than accumulates
them -- also when the body is empty or opens with a heading, where
`org-end-of-meta-data' lands directly on that heading.  END is
`ejira--description-boundary', which never lies above that heading
when it is a protected first child (a task or the Comments
container): the region then holds only the blank lines before it and
a rewrite cannot swallow it."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (ejira--description-boundary))
          (begin (ejira--body-start)))
      (cons (min begin end) end))))

(defun ejira--task-description-raw ()
  "Return the description-owned region of the task at point as stored.
Leading blank lines included; see `ejira--body-shape-canonical-p'."
  (let ((region (ejira--task-description-region)))
    (buffer-substring-no-properties (car region) (cdr region))))

(defun ejira--get-task-description ()
  "Return the description-owned region text of the task at point."
  (let ((s (ejira--task-description-raw)))
    ;; Mirror `ejira--get-heading-body': the leading newline is the
    ;; canonical blank separator and is stripped from the value.
    (when (and (> (length s) 0) (s-starts-with-p "\n" s))
      (setq s (substring s 1)))
    s))

(defun ejira--set-task-description (content)
  "Replace the description-owned region of the task at point with CONTENT.
Only the owned region is rewritten: descendant task subtrees and the
reserved Comments container are preserved in place.  CONTENT is
trimmed of surrounding blank lines (see `ejira--trim-blank-lines') and
stored with canonical blank-line boundaries."
  (let* ((region (ejira--task-description-region))
         (begin (car region))
         (end (cdr region))
         (content (ejira--trim-blank-lines content)))
    (atomic-change-group
      (goto-char begin)
      (delete-region begin end)
      (if (> (length content) 0)
          ;; One blank line before and after the content, so the next
          ;; heading (child task or Comments) never glues to the body.
          (insert (concat "\n" content "\n\n"))
        (insert "\n")))))

(defun ejira--strip-properties (s)
  "Remove text properties from string S."
  (set-text-properties 0 (length s) nil s)
  s)

(defun ejira--push-normalize (s)
  "Normalize S for push fingerprinting: strip CR and trim surrounding space.
Must match the comparison normalization in `ejira-confirm--normalize' so the
hash flips only when a real (pushable) difference exists, not when refile or
org editing nudges trailing whitespace."
  (string-trim (replace-regexp-in-string "\r" "" (or s ""))))

(defun ejira--comment-heading-p ()
  "Return non-nil when the heading at point is a Jira comment."
  (equal (org-entry-get nil "TYPE") "ejira-comment"))

(defun ejira--comment-content ()
  "Return the push-relevant content of the comment heading at point.
Its body, normalized so the fingerprint ignores cosmetic whitespace."
  (ejira--push-normalize (ejira--get-heading-body (point-marker))))

(defun ejira--heading-content-fields ()
  "Return the content fields of the ejira task at point.
Summary, description, priority identity and deadline: the fields a full
pull reconciles and a push sends.  A shallow pull never fetches them."
  (concat (ejira--push-normalize (ejira--jira-summary))
          "\0"
          (ejira--push-normalize (ejira--jira-description))
          "\0"
          (ejira--push-normalize
           (or (org-entry-get nil ejira-priority-id-property) ""))
          "\0"
          (ejira--push-normalize
           (or (when-let* ((d (org-get-deadline-time (point-marker))))
                 (format-time-string "%Y-%m-%d" d))
               ""))))

(defun ejira--heading-state-fields ()
  "Return the state fields of the ejira task at point.
Todo state, assignee and status: the fields a shallow pull fetches.
The priority cookie is deliberately NOT hashed here: a direct cookie
edit is caught live by `ejira--priority-cookie-modified-p' instead."
  (concat (substring-no-properties (or (org-get-todo-state) ""))
          "\0"
          (ejira--push-normalize (or (org-entry-get nil "Assignee") ""))
          "\0"
          (ejira--push-normalize (or (org-entry-get nil "Status") ""))))

(defun ejira--local-baseline ()
  "Return the local baseline of the heading at point, or nil without one.
A list of hashes: (CONTENT STATE) for an issue, (BODY) for a comment;
see `ejira-local-hash-property'."
  (when-let* ((value (org-entry-get nil ejira-local-hash-property)))
    (split-string value " " t)))

(defun ejira--content-modified-p ()
  "Return non-nil when the content at point differs from its baseline.
For an issue its content fields, for a comment its body.  A heading
without a baseline is unmodified."
  (when-let* ((baseline (car (ejira--local-baseline))))
    (not (equal baseline
                (md5 (if (ejira--comment-heading-p)
                         (ejira--comment-content)
                       (ejira--heading-content-fields)))))))

(defun ejira--priority-cookie-modified-p ()
  "Return non-nil when the org priority cookie disagrees with the stored rank.
A direct `[#A]' cookie edit changes the derived rank without touching
any hashed state field; comparing the live rank against the stored
`JiraPriorityRank' property catches it.  A priority sync writes both,
so they agree whenever ejira last touched them."
  (and (org-entry-get nil ejira-priority-rank-property)
       (save-excursion
         (org-back-to-heading t)
         (looking-at org-priority-regexp))
       (let* ((rank (ejira--org-priority-rank (match-string 2)))
              (stored (org-entry-get nil ejira-priority-rank-property)))
         (and rank
              (not (equal (and stored (number-to-string rank))
                          stored))))))

(defun ejira--state-modified-p ()
  "Return non-nil when the state at point differs from its baseline.
A heading without a state baseline (a comment, or no baseline at all)
is unmodified."
  (when-let* ((baseline (nth 1 (ejira--local-baseline))))
    (or (not (equal baseline (md5 (ejira--heading-state-fields))))
        (ejira--priority-cookie-modified-p))))

(defun ejira--locally-modified-p ()
  "Return non-nil if the ejira heading at point differs from its local baseline.
Headings without a baseline are treated as unmodified; the baseline is
established on the next sync or push, never during a plain save."
  (or (ejira--content-modified-p) (ejira--state-modified-p)))

;;; Headings never synced

(defun ejira--never-synced-p ()
  "Return non-nil when the issue heading at point was never synced.
Its ID names a Jira issue but it has no local baseline (see
`ejira-local-hash-property'): it was written by hand, by an agent or
outside Emacs, for an issue that already exists.  Its text is local
work of unknown age, which no sync has compared with Jira, so it is
never seen as edited (`ejira--locally-modified-p') and a pull must not
replace it unseen; see `ejira--remote-differences'.  The placeholder
`ejira--new-heading' writes for an import holds nothing yet, and is
not such a heading."
  (let ((id (org-entry-get nil "ID")))
    (and id
         (string-match-p "\\`[A-Z][A-Z0-9]+-[0-9]+\\'" id)
         (not (ejira--comment-heading-p))
         (not (org-entry-get nil ejira-local-hash-property))
         (not (equal (org-get-heading t t t t) ejira--new-heading-title)))))

(defun ejira--content-normalize (s)
  "Normalize Org text S to compare a heading's text with Jira's.
Drops what the Jira export cannot carry or renders equivalently, so
only content differences remain: drawers (a LOGBOOK under a description
subheading is never exported), blank lines (the exporter separates
every element with one), the brackets of a bare link \\=(a plain URL
exports as [url] and imports as [[url]]), and whether a timestamp is
active (JIRA dates import as inactive timestamps)."
  (let ((s (ejira--push-normalize (ejira-parser-inactivate-timestamps (or s "")))))
    (setq s (replace-regexp-in-string
             "^[ \t]*:[A-Za-z_]+:[ \t]*\n\\(?:.*\n\\)*?[ \t]*:END:[ \t]*$" "" s))
    (setq s (replace-regexp-in-string "\\[\\[\\(https?://[^]\n]+\\)\\]\\]" "\\1" s))
    (setq s (replace-regexp-in-string "\n\\(?:[ \t]*\n\\)+" "\n" s))
    (string-trim s)))

(defun ejira--convert-or-unconvertible (markup level)
  "Convert JIRA MARKUP at outline LEVEL to Org, or return `:unconvertible'."
  (condition-case nil
      (let ((ejira-parser-signal-failures t))
        (ejira--parse-body markup level))
    (ejira-parser-error :unconvertible)))

(defun ejira--state-matches-status-p (local-state status resolution)
  "Return non-nil when Org LOCAL-STATE corresponds to Jira STATUS/RESOLUTION.
Several Org keywords can map to one Jira status (and one status to
several keywords), so compare through `ejira-todo-states-alist' both
ways rather than by index alone."
  (let* ((remote-index (funcall ejira-todo-state-fn status resolution))
         (local-index (1+ (or (cl-position local-state org-todo-keywords-1
                                           :test #'equal)
                              -2))))
    (or (= remote-index local-index)
        (and (not (equal status "Closed"))
             (member status
                     (mapcar #'car
                             (cl-remove-if-not
                              (lambda (e) (= (cdr e) local-index))
                              ejira-todo-states-alist)))))))

(cl-defun ejira--remote-differences (&key summary description status resolution
                                          deadline priority-id)
  "Return how the issue heading at point differs from Jira's version of it.
Jira's version is SUMMARY, already converted to Org (or `:unconvertible'),
DESCRIPTION in Jira markup, STATUS and RESOLUTION names, DEADLINE as
YYYY-MM-DD and PRIORITY-ID; a nil DEADLINE is no due date, and a nil
PRIORITY-ID or STATUS is not compared.  The heading's Jira-facing
summary and description are compared (its projection, for a projected
heading), normalized by `ejira--content-normalize', and so are its
deadline, todo state and priority.

Return an alist of (FIELD . DESCRIPTION), FIELD being `summary',
`description', `deadline', `state' or `priority', in that order, and
DESCRIPTION a short human-readable line.  Markup that cannot be
converted counts as a difference: nothing tells it equal."
  (let* ((m (point-marker))
         (rdesc (condition-case nil
                    (let ((ejira-parser-signal-failures t))
                      (ejira--expected-jira-description m description))
                  (ejira-parser-error :unconvertible)))
         (local-state (substring-no-properties (or (org-get-todo-state) "")))
         (local-deadline (when-let* ((d (org-get-deadline-time m)))
                           (format-time-string "%Y-%m-%d" d)))
         (local-priority (org-entry-get nil ejira-priority-id-property)))
    (delq nil
          (list
           (cond ((eq summary :unconvertible) '(summary . "summary unconvertible"))
                 ((not (equal (ejira--push-normalize summary)
                              (ejira--push-normalize (ejira--jira-summary))))
                  '(summary . "summary")))
           (cond ((eq rdesc :unconvertible) '(description . "description unconvertible"))
                 ((not (equal (ejira--content-normalize rdesc)
                              (ejira--content-normalize (ejira--jira-description))))
                  '(description . "description")))
           (unless (equal (or deadline "") (or local-deadline ""))
             (cons 'deadline (format "deadline %s vs %s"
                                     (or local-deadline "none") (or deadline "none"))))
           (when (and status
                      (not (ejira--state-matches-status-p local-state status resolution)))
             (cons 'state (format "state %s vs %s" local-state status)))
           (when (and local-priority priority-id
                      (not (equal local-priority priority-id)))
             (cons 'priority (format "priority %s vs %s" local-priority priority-id)))))))

(defun ejira--item-remote-differences (item)
  "Return `ejira--remote-differences' of the heading at point against REST ITEM."
  (ejira--remote-differences
   :summary (ejira--convert-or-unconvertible (ejira--alist-get item 'fields 'summary) nil)
   :description (ejira--alist-get item 'fields 'description)
   :status (ejira--alist-get item 'fields 'status 'name)
   :resolution (ejira--alist-get item 'fields 'resolution 'name)
   :deadline (ejira--alist-get item 'fields 'duedate)
   :priority-id (ejira--priority-id-string
                 (ejira--alist-get item 'fields 'priority 'id))))

(defun ejira--never-synced-held (differences)
  "Return the DIFFERENCES a pull of the never-synced heading at point would lose.
DIFFERENCES are those of `ejira--remote-differences'.  A pull loses
the heading's own text where it has some: a summary, a description or
a deadline that Jira's empty value would replace is nothing lost, and
is pulled.  It loses the heading's state whenever that differs.  The
priority is Jira's to set, and a pull applies it."
  (cl-remove-if-not
   (lambda (d)
     (pcase (car d)
       ('summary (not (string-empty-p (ejira--push-normalize (ejira--jira-summary)))))
       ('description (not (string-empty-p
                           (ejira--content-normalize (ejira--jira-description)))))
       ('deadline (org-get-deadline-time (point-marker)))
       ('state t)))
   differences))

(defun ejira--never-synced-differences (item)
  "Return what a pull of ITEM would lose of the never-synced heading at point.
ITEM is Jira's version of the heading, a REST item.  Nil unless the
heading is never synced (`ejira--never-synced-p'); otherwise see
`ejira--never-synced-held'.  A pull may replace such a heading only
when this is nil."
  (when (ejira--never-synced-p)
    (ejira--never-synced-held (ejira--item-remote-differences item))))

(defun ejira--update-local-baseline ()
  "Record the heading at point as it is now as its local baseline.
For a clean full pull, a completed push, or a new comment draft: the
heading then matches Jira, or is meant to."
  (org-set-property ejira-local-hash-property
                    (if (ejira--comment-heading-p)
                        (md5 (ejira--comment-content))
                      (concat (md5 (ejira--heading-content-fields))
                              " "
                              (md5 (ejira--heading-state-fields))))))

(defun ejira--update-state-baseline ()
  "Acknowledge the current state fields of the issue at point.
Only the state part of its local baseline moves.  An issue without a
baseline gets none: only a full pull, which compares the content, may
establish one."
  (when-let* ((baseline (ejira--local-baseline))
              ((not (ejira--comment-heading-p))))
    (org-set-property ejira-local-hash-property
                      (concat (car baseline)
                              " "
                              (md5 (ejira--heading-state-fields))))))

(defun ejira--heading-reviewed-hash ()
  "Return a value identifying the current pushable state of the heading at point.
Compared in `ejira--push-finalize' against the state reviewed at plan
build time, so buffer edits made while the confirmation was open keep
the heading dirty instead of being acknowledged without being sent."
  (if (ejira--comment-heading-p)
      (ejira--comment-content)
    (concat (ejira--heading-content-fields)
            "\0"
            (ejira--heading-state-fields))))

(defconst ejira-remote-hash-property "RemoteHash"
  "Property holding the remote baseline of an issue: Jira at its last sync.
A hash of the synced fields of that version (see
`ejira--remote-fields-identity').  It tells a change of a synced field
in Jira apart from a change of anything else there, and from ejira's
own pushes: the three-way reconciliation compares a fetched issue with
it to tell \"remote changed since the last sync\" from \"only the local
copy changed\".  It is dated by `Modified', Jira's update time of the
same version (see `ejira--store-remote-baseline-of').  A missing hash
means unknown, not unchanged.")

(defconst ejira-remote-identity-unknown "?status-unknown?"
  "Placeholder for the status component of a sent-fields identity when
the push performed a state transition whose resulting status name is
not known until the next fetch; the discrepancy self-heals on the next
pull.")

(defun ejira--remote-fields-identity (item)
  "Return the canonical identity of remote issue ITEM's synced fields.
ITEM is an issue alist as returned by `jiralib2-jql-search' or
`jiralib2-get-issue'.  Push finalization computes the same identity
from the values it sent, so drift (for example from server-side
normalization) only registers as a remote change and self-heals on the
next pull."
  (concat (ejira--push-normalize (ejira--alist-get item 'fields 'summary))
          "\0"
          (ejira--push-normalize
           (or (ejira--alist-get item 'fields 'description) ""))
          "\0"
          (ejira--push-normalize
           (or (ejira--priority-id-string
                (ejira--alist-get item 'fields 'priority 'id))
               ""))
          "\0"
          (ejira--push-normalize
           (or (ejira--alist-get item 'fields 'duedate) ""))
          "\0"
          (ejira--push-normalize
           (or (ejira--alist-get item 'fields 'status 'name) ""))
          "\0"
          (ejira--push-normalize
           (or (ejira--alist-get item 'fields 'assignee 'displayName) ""))
          "\0"
          (ejira--remote-comments-identity item)))

(defun ejira--remote-comments-identity (item)
  "Return the identity of remote issue ITEM's embedded comment page.
Each comment contributes its id and last-update time, so an added,
edited or deleted Jira comment registers as a remote change; without
it, comments posted in Jira never reached a file whose issue fields
stayed the same.  The fetch must request the `comment' field."
  (mapconcat (lambda (c)
               (format "%s@%s" (ejira--alist-get c 'id)
                       (or (ejira--alist-get c 'updated) "")))
             (ejira--alist-get item 'fields 'comment 'comments)
             ","))

(defun ejira--remote-time (time)
  "Return TIME, a Lisp time or a Jira timestamp, as `Modified' stores it.
To the second, in UTC."
  (format-time-string "%Y-%m-%d %H:%M:%S"
                      (if (stringp time) (ejira--date-to-time time) time)
                      "UTC"))

(defun ejira--store-remote-baseline-of (identity updated)
  "Record the remote baseline of the issue at point.
IDENTITY is the `ejira--remote-fields-identity' of the version, and
UPDATED Jira's update time of the same version, a Lisp time or a Jira
timestamp.  The hash goes to `RemoteHash' and the time to `Modified':
the two always describe one version, so that while Jira reports the
same update time the issue still hashes to `RemoteHash', and the
automatic sync need not fetch it.  Without UPDATED, `Modified' is
removed: an undated baseline is checked by the next fetch."
  (org-set-property ejira-remote-hash-property (md5 identity))
  (if updated
      (org-set-property "Modified" (ejira--remote-time updated))
    (org-delete-property "Modified")))

(defun ejira--store-remote-baseline (item)
  "Record REST ITEM as the remote baseline of the issue at point.
See `ejira--store-remote-baseline-of'."
  (ejira--store-remote-baseline-of (ejira--remote-fields-identity item)
                                   (ejira--alist-get item 'fields 'updated)))

(defun ejira--date-remote-baseline (marker item)
  "Date the remote baseline of the issue at MARKER with REST ITEM's time.
Only for an issue whose `RemoteHash' ITEM still matches.  Push
finalization hashes the values it sent, while Jira's update time after
the push is unknown until a fetch: this records it, and the next cycles
need not fetch the issue while Jira reports the same time."
  (when-let* ((updated (ejira--alist-get item 'fields 'updated)))
    (let ((time (ejira--remote-time updated)))
      (unless (equal time (org-entry-get marker "Modified"))
        (org-with-point-at marker
          (org-set-property "Modified" time))))))

(defun ejira--remote-changed-p (item)
  "Return non-nil when remote issue ITEM differs from its known baseline.
A missing `RemoteHash' means the baseline is unknown; that returns nil
here, and callers distinguish it from a known change explicitly."
  (let ((stored (org-entry-get nil ejira-remote-hash-property)))
    (and stored
         (not (equal stored
                     (md5 (ejira--remote-fields-identity item)))))))

(defun ejira--issue-comments-dirty-p (key)
  "Return non-nil when issue KEY has locally modified comments.
Such comments must not be overwritten by a comment rewrite during a
full pull."
  (ejira--with-point-on key
    (when-let* ((comments (ejira--find-child-heading
                          ejira-comments-heading-name)))
      (cl-some (lambda (m) (org-with-point-at m (ejira--locally-modified-p)))
               (ejira--comment-heading-markers comments)))))

(defun ejira--normalize-end-spacing ()
  "Ensure exactly one blank line after every :END: drawer closer in the current
buffer."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "^[ \t]*:END:[ \t]*\n" nil t)
      ;; Count blank lines immediately following :END:, then only modify
      ;; if spacing is wrong.  Skip the delete+insert entirely when there's
      ;; already exactly one blank line — this avoids triggering
      ;; after-change-functions (org-indent, jit-lock, goggles) for every
      ;; :END: in the buffer on a no-op sync.
      (let ((blanks 0))
        (save-excursion
          (while (and (not (eobp)) (looking-at "[ \t]*\n"))
            (cl-incf blanks)
            (forward-line 1)))
        (cond
         ((= blanks 0)
          (unless (eobp) (insert "\n")))
         ((> blanks 1)
          (while (and (not (eobp)) (looking-at "[ \t]*\n"))
            (delete-region (point) (line-beginning-position 2)))
          (unless (eobp) (insert "\n"))))))))

(defun ejira--set-heading-body (heading contents)
  "Set the contents of item HEADING to CONTENTS."
  (let ((contents (ejira--trim-blank-lines contents)))
    (ejira--with-narrow-to-body heading
      (when (> (point-max) (point-min))
        (delete-region (point-min) (point-max)))
      (if (> (length contents) 0)
          ;; One blank line before and after body text: the narrow
          ;; starts right after the metadata, so one leading newline
          ;; is the blank line, and the trailing two keep the next
          ;; heading (the Comments child, say) from gluing to the
          ;; last paragraph.  CONTENTS is trimmed of surrounding
          ;; blank lines first, or the ones it carries would double
          ;; these (a moved local body did).
          (insert (concat "\n" contents "\n\n"))
        ;; No body: one blank line between drawer and next heading.
        (insert "\n")))))

(defun ejira--set-todo-state (key state)
  "Set todo state of item KEY into STATE."
  (ejira--with-point-on key
    ;; state is a 1-based index into org-todo-keywords-1; resolve to string
    ;; before comparing so the guard works for both numeric and string inputs.
    (let ((target (if (numberp state) (nth (1- state) org-todo-keywords-1) state)))
      (unless (equal (org-get-todo-state) target)
        ;; Inhibit logbook and todo blockers: sync is not an interactive user
        ;; action, state history lives in Jira not in the org LOGBOOK drawer,
        ;; and dependency blockers (org-block-todo-from-children-or-siblings-or-parent,
        ;; org-edna) must not prevent reflecting Jira's authoritative status.
        (let ((org-inhibit-logging t)
              (org-blocker-hook nil))
          (org-todo state))))))

(defun ejira--jira-projection-p (&optional heading)
  "Return non-nil when HEADING has an explicit Jira content projection.

HEADING defaults to the heading at point.  A projection is enabled by either a
`JIRA_TITLE' property or a direct `JIRA_DESCRIPTION' child heading."
  (if heading
      (org-with-point-at heading (ejira--jira-projection-p))
    (or (org-entry-get nil ejira-jira-title-property)
        (ejira--find-child-heading ejira-jira-description-heading-name))))

(defun ejira--jira-summary (&optional heading)
  "Return the Jira-facing summary for HEADING or the heading at point."
  (if heading
      (org-with-point-at heading (ejira--jira-summary))
    (let ((title (org-entry-get nil ejira-jira-title-property)))
      (if (and title (not (string-empty-p title)))
          title
        (ejira--strip-properties (org-get-heading t t t t))))))

(defun ejira--jira-description (&optional heading)
  "Return the Jira-facing description for HEADING or the heading at point.

The description is the task's owned body region.  Projected headings
deliberately default to an empty Jira description rather than exporting
their local body."
  (if heading
      (org-with-point-at heading (ejira--jira-description))
    (cond
     ((ejira--jira-projection-p)
      (when-let* ((description
                  (ejira--find-child-heading
                   ejira-jira-description-heading-name)))
        (ejira--get-heading-body description)))
     (t
      (ejira--get-task-description)))))

(defun ejira--jira-description-raw (&optional heading)
  "Return HEADING's Jira-facing description region exactly as stored.
Like `ejira--jira-description', but with the leading blank lines kept,
for `ejira--body-shape-canonical-p'.  Nil when there is no
description region (a projection without its `JIRA_DESCRIPTION' child)."
  (if heading
      (org-with-point-at heading (ejira--jira-description-raw))
    (cond
     ((ejira--jira-projection-p)
      (when-let* ((description
                   (ejira--find-child-heading
                    ejira-jira-description-heading-name)))
        (ejira--heading-body-raw description)))
     (t
      (ejira--task-description-raw)))))

(defun ejira--new-issue-description (&optional heading)
  "Return the Jira description for a local heading not yet created in Jira.
Its owned body region, sent as it is: the first pull imports the remote
markup into the same region.  Projected headings export only
`JIRA_DESCRIPTION'."
  (or (ejira--jira-description heading) ""))

(defun ejira--remote-body-for-diff (remote local)
  "Return REMOTE, or LOCAL when they differ only in what JIRA cannot carry.
REMOTE is a JIRA body converted to Org, LOCAL the Org body.  JIRA
cannot tell active timestamps from inactive ones, so a LOCAL active
timestamp that comes back inactive is not a change to push."
  (let ((norm (lambda (s) (string-trim (replace-regexp-in-string "\r" "" (or s ""))))))
    (if (equal (funcall norm (ejira-parser-inactivate-timestamps (or local "")))
               (funcall norm remote))
        local
      remote)))

(defun ejira--expected-jira-description (heading content)
  "Return local Org text expected from Jira markup CONTENT at HEADING.

For a projection without an existing `JIRA_DESCRIPTION' child, non-empty
remote text remains visibly different so the normal confirmation flow can
either import it on pull or clear it on an intentional push.  Otherwise
the expected text is parsed relative to the task heading itself."
  (org-with-point-at heading
    (cond
     ((ejira--jira-projection-p)
      (let ((description
             (ejira--find-child-heading ejira-jira-description-heading-name)))
        (if description
            (ejira--expected-org-body description content)
          (or content ""))))
     (t
      (ejira--parse-body content (org-current-level))))))

(defun ejira--is-parent-p (child parent)
  "Return t if CHILD is a subheading of PARENT."
  (ejira--with-point-on child
    (condition-case nil
        (progn
          (outline-up-heading 1 t)
          (equal parent (org-entry-get (point-marker) "ID")))
      (error nil))))


(defun ejira--new-heading (buffer parent id)
  "Create a header with ID under PARENT into BUFFER and return a marker to it.
If TITLE is given, use it as header title. If PARENT is nil assume the
beginning
of the document.

Never creates a second heading for an ID that is already present -- it
returns the existing one instead.  Callers reach here after a failed
`ejira--find-heading', which a stale `org-id-locations' can make lie."
  (or (ejira--find-heading-by-scan id)
      (save-window-excursion
        (with-current-buffer buffer
          (org-with-wide-buffer
           (ejira--with-expand-all
             (goto-char (point-min))

             (if parent
                 ;; Insert at the end of the parent's subtree, one level
                 ;; deeper.  `ejira--true-subtree-end' returns the
                 ;; position without moving point: jump there explicitly.
                 ;; With point past the parent's own subtree,
                 ;; `org-insert-heading' would insert relative to whatever
                 ;; heading now starts there, so build the heading by hand
                 ;; at the parent's child level.  (Trusting the helper to
                 ;; move point left the new heading above the parent, and
                 ;; a later refile had to repair the placement -- or not.)
                 (progn
                   (goto-char (ejira--find-heading parent))
                   (let ((new-level (1+ (org-current-level))))
                     (goto-char (save-excursion (ejira--true-subtree-end)))
                     (unless (bolp) (insert "\n"))
                     ;; The subtree end is the start of the next heading's
                     ;; line when one follows: end the new heading's line,
                     ;; or its title is glued onto that heading and the ID
                     ;; below lands on it (observed live: an imported issue
                     ;; took over its neighbour's heading).
                     (insert (make-string new-level ?*) " \n")
                     (backward-char)))
               ;; No parent: insert after the first line (startup keyword).
               (forward-line)
               (org-insert-heading-respect-content t))
             (insert ejira--new-heading-title)
             (org-set-property "ID" id)
             (org-beginning-of-line)
             (ejira--save-buffer-safe)
             (unless (hash-table-p org-id-locations)
               (setq org-id-locations (make-hash-table :test 'equal)))
             (puthash id (abbreviate-file-name (buffer-file-name buffer)) org-id-locations)
             (point-marker)))))))

(defcustom ejira-auto-sync-tracked t
  "When non-nil, every Org file ejira tracks reconciles automatically.
Tracked files are the project files in `ejira-org-directory', the files
in `ejira-extra-scan-files', those in `ejira-auto-sync-files', and on
save any Org buffer holding an ejira issue heading.  Saving one runs
the reconciliation cycle (pull, then hold every local change) and opens
the review buffer for it; an external change runs the cycle and counts
what is held.  Nothing is ever sent to Jira without confirmation.
When nil, only `ejira-auto-sync-files' reconcile; other files keep the
save-time push review."
  :group 'ejira
  :type 'boolean)

(defvar ejira-auto-sync-files)

(defun ejira--auto-sync-files ()
  "Return the true names of the existing files that reconcile automatically."
  (delete-dups
   (mapcar #'file-truename
           (seq-filter #'file-exists-p
                       (mapcar #'expand-file-name
                               (append (when ejira-auto-sync-tracked
                                         (append (ejira--project-files)
                                                 ejira-extra-scan-files))
                                       ejira-auto-sync-files))))))

(defun ejira--buffer-has-issue-heading-p ()
  "Return non-nil when the current buffer holds an ejira issue heading."
  (org-with-wide-buffer
   (goto-char (point-min))
   (re-search-forward
    "^[ \t]*:TYPE:[ \t]+ejira-\\(?:issue\\|epic\\|subtask\\|story\\)[ \t]*$" nil t)))

(defun ejira--project-files ()
  "Return the existing org files backing `ejira-projects'."
  (delq nil
        (mapcar (lambda (p)
                  (let ((f (expand-file-name (ejira--project-file-name p))))
                    (and (file-exists-p f) f)))
                ejira-projects)))

(defun ejira--org-file-buffer (file)
  "Return a buffer visiting FILE, in Org mode.
`find-file-noselect' takes the mode from `auto-mode-alist', which maps
only .org files to Org, so a tracked file with another name, such as an
.org_archive in `ejira-extra-scan-files', stayed in Fundamental mode,
where every Org call warns or fails."
  (let ((buffer (find-file-noselect file t)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'org-mode)
        (org-mode)))
    buffer))

(defun ejira--issue-heading-locations ()
  "Map each issue key to the files whose headings carry it as their ID.
Scans the project files and `ejira-extra-scan-files' once.  A key with
more than one location is a duplicate identity: `ejira--find-heading'
returns whichever copy it meets first, so a pull can update -- and
refile -- the wrong one (observed: a stray copy in the project file,
left by an interrupted creation, was pulled and refiled into the
auto-sync file as a second heading)."
  (let ((locations (make-hash-table :test 'equal))
        (re "^[ \t]*:ID:[ \t]+\\([A-Z][A-Z0-9]+-[0-9]+\\)[ \t]*$"))
    (dolist (file (seq-filter #'file-exists-p
                              (delete-dups
                               (mapcar #'file-truename
                                       (append (ejira--project-files)
                                               ejira-extra-scan-files)))))
      (with-current-buffer (ejira--org-file-buffer file)
        (org-with-wide-buffer
         (goto-char (point-min))
         (while (re-search-forward re nil t)
           (push file (gethash (match-string-no-properties 1) locations))))))
    locations))

(defun ejira--find-heading-by-scan (id)
  "Locate ID by scanning the ejira project files directly.

Fallback for a stale `org-id-locations'.  When the index does not know
ID, `org-id-find-id-in-file' returns nil, callers conclude the item does
not exist, and `ejira--new-heading' writes a second copy of it -- which
is how whole project trees came to be duplicated.  Scanning the project
files is authoritative and repairs the index on the way.

Return a marker on the heading owning ID, or nil when ID really is
absent.  Project files and `ejira-extra-scan-files' are scanned;
items refiled elsewhere are still found by the `org-id' lookup that
runs first."
  (let ((re (concat "^[ \t]*:ID:[ \t]+" (regexp-quote id) "[ \t]*$"))
        found)
    (cl-dolist (file (seq-filter #'file-exists-p
                                 (append (ejira--project-files)
                                         ejira-extra-scan-files)))
      (with-current-buffer (ejira--org-file-buffer file)
        (org-with-wide-buffer
         (goto-char (point-min))
         (while (and (not found) (re-search-forward re nil t))
           ;; Keep point after the match: `org-back-to-heading' moves back,
           ;; and re-searching from there would rematch the same line.
           (let ((next (point)))
             (save-excursion
               (when (and (ignore-errors (org-back-to-heading t) t)
                          (equal id (org-entry-get (point) "ID")))
                 (setq found (point-marker))
                 (org-id-add-location id (buffer-file-name))))
             (goto-char next)))))
      (when found (cl-return)))
    found))

(defun ejira--find-heading (id)
  "Find the item ID from agenda files, or return nil."
  (when id
    (or (and ejira--heading-cache
             (let ((m (gethash id ejira--heading-cache)))
               ;; A cache hit is only valid while the marker still sits
               ;; on the heading owning ID.  Markers survive refiles and
               ;; deletions they were not told about, and trusting a
               ;; stale one rewrote an unrelated heading (observed live:
               ;; a refiled epic's comments landed on another task).
               ;; Evict a stale hit and fall through to a fresh lookup.
               (if (and (markerp m) (marker-buffer m)
                        (buffer-live-p (marker-buffer m))
                        (equal id (with-current-buffer (marker-buffer m)
                                    (org-entry-get (marker-position m) "ID"))))
                   m
                 (remhash id ejira--heading-cache)
                 nil)))
        (let ((m (or (org-id-find-id-in-file id (org-id-find-id-file id) t)
                     (ejira--find-heading-by-scan id))))
          (when (and m ejira--heading-cache)
            (puthash id m ejira--heading-cache))
          m))))


(defun ejira--file-in-org-directory-p (file)
  "Return non-nil when FILE lies inside `ejira-org-directory'.
There ejira enforces the Jira hierarchy, and a pull refiles a heading
under its parent from any file; elsewhere a heading is the user's to
place, and is only re-nested within its own file.  Symlinks are
resolved on both sides.  A nil FILE (a buffer visiting no file: tests,
capture targets) is outside."
  (and file
       (string-prefix-p (file-truename (expand-file-name ejira-org-directory))
                        (file-truename file))))

(defun ejira--synced-project-p (project)
  "Return non-nil when PROJECT is one of `ejira-projects'.
With no `ejira-projects' configured every project counts as synced."
  (or (null ejira-projects)
      (and project (member project ejira-projects) t)))

(defun ejira--synced-key-p (key)
  "Return non-nil when issue KEY belongs to one of `ejira-projects'.
With no `ejira-projects' configured every project counts as synced.
Issues of other projects are neither pulled, pushed nor discovered,
wherever their headings live."
  (ejira--synced-project-p (car (split-string key "-"))))

(defun ejira--issue-known-p (key)
  "Return non-nil when issue KEY has a local heading.
Unlike an `org-id-locations' lookup this also finds headings that a
stale index misses, through `ejira--find-heading'."
  (and (ignore-errors (ejira--find-heading key)) t))

(setq ejira-parser-issue-known-function #'ejira--issue-known-p)

(defun ejira--refile (source-id target-id)
  "Refile item SOURCE-ID to be a child of TARGET-ID."
  (unless (ejira--is-parent-p source-id target-id)
    (let ((target-m (or (ejira--find-heading target-id)
                        (error "Target %s not found" target-id)))
          (stale-ids nil))
      (ejira--with-point-on source-id
        ;; Collect every cached marker inside the moved subtree: the
        ;; refile invalidates only the source heading itself, while the
        ;; descendants' markers stay behind in the source buffer at the
        ;; removal site -- where a later update rewrote whatever heading
        ;; ended up there (observed live: a refiled epic's comments were
        ;; written onto an unrelated task, duplicating identities).
        (when ejira--heading-cache
          (let ((start (point))
                (end (save-excursion (ejira--true-subtree-end))))
            (maphash (lambda (id m)
                       (when (and (markerp m)
                                  (eq (marker-buffer m) (current-buffer))
                                  (>= (marker-position m) start)
                                  (< (marker-position m) end))
                         (push id stale-ids)))
                     ejira--heading-cache))))
      (ejira--with-point-on source-id
        (let ((org-log-refile nil))
          (org-refile nil nil
                      `(nil ,(buffer-file-name (marker-buffer target-m)) nil
                            ,(marker-position target-m)))))
      ;; The subtree moved; evict it and its cached descendants so the
      ;; next lookups re-scan instead of trusting stale markers.
      (when ejira--heading-cache
        (remhash source-id ejira--heading-cache)
        (dolist (id stale-ids)
          (remhash id ejira--heading-cache))))))

;;; Durable sync edits
;;
;; Invariant: every edit ejira makes to a file either reaches the file
;; or is discarded on purpose because the next sync recomputes it from
;; Jira.  ejira never leaves a buffer holding its own unsaved edits.  A
;; buffer left like that blocks every later cycle (they wait for a
;; buffer with unsaved edits to be saved).  Its edits are also lost the
;; moment the file changes under it and the buffer is reverted, and when
;; the lost edit was a created issue's key the next pull duplicates the
;; issue.
;;
;; A plain save is refused in one case only: the file changed on disk
;; since the buffer last read it (another editor, git, an agent).
;; Ownership decides what happens next.  A buffer that held no unsaved
;; edits when the sync operation began holds only ejira's, so it is
;; reloaded from the file.  An edit that cannot be recomputed is then
;; applied again and saved.  A buffer holding the user's edits is never
;; reverted; such an edit is written into the file as well as into the
;; buffer, so it survives whichever version the user keeps.  Edits that
;; cannot be recomputed find their heading by identity (a property
;; value), never by position, so they apply to any version of the file.

(cl-defstruct (ejira--txn (:constructor ejira--txn-make) (:copier nil))
  "One sync operation: a pull, a reconciliation cycle or a confirmed push."
  (user-dirty nil :documentation "Buffers that held unsaved edits when it began.")
  (refused nil :documentation "Buffers whose save was refused: the file changed on disk.")
  (dropped nil :documentation "Files whose unsaved ejira edits a reload discarded."))

(defvar ejira--txn nil
  "The running sync operation, an `ejira--txn', or nil outside one.")

(defconst ejira--sync-properties
  '("ID" "ORIG_ID" "TYPE" "CommId" "Author" "Status" "Reporter" "Assignee"
    "Issuetype" "Created" "Modified" "Effort" "Left" "LocalHash" "RemoteHash"
    "JiraPriorityId" "JiraPriorityName" "JiraPriorityRank")
  "Properties ejira writes as sync metadata.
`ejira--commit-heading' carries the values the heading holds to the file.")

(defconst ejira--transient-properties
  '("Creating" "PendingTransition" "PendingIssuetype" "PendingEpic"
    "PendingDelete")
  "Properties a finished send removes: the creation journal, staged changes.
`ejira--commit-heading' removes them from the file when the heading no
longer has them.  No other property is ever removed that way: an absent
value can be one another writer has just added.")

(defun ejira--tracked-buffers ()
  "Return the live buffers visiting a file ejira reconciles."
  (delq nil (mapcar #'find-buffer-visiting (ejira--auto-sync-files))))

(defun ejira--file-changed-p (&optional buffer)
  "Return non-nil when BUFFER's file changed on disk since BUFFER read it."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-file-name buffer)
         (not (verify-visited-file-modtime buffer)))))

(defun ejira--user-edits-p (&optional buffer)
  "Return non-nil when BUFFER may hold unsaved edits that are not ejira's.
Inside a sync operation, those are the edits BUFFER already held when the
operation began.  Outside one, any unsaved edit counts."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-modified-p buffer)
         (or (null ejira--txn)
             (memq buffer (ejira--txn-user-dirty ejira--txn))))))

(defun ejira--forget-buffer-markers (buffer)
  "Drop the cached heading markers into BUFFER, whose text was replaced."
  (when (hash-table-p ejira--heading-cache)
    (let (stale)
      (maphash (lambda (id m)
                 (when (and (markerp m) (eq (marker-buffer m) buffer))
                   (push id stale)))
               ejira--heading-cache)
      (dolist (id stale) (remhash id ejira--heading-cache)))))

(defun ejira--save-current-buffer ()
  "Save the current buffer as ejira: no review is started for the save."
  (let ((ejira--syncing t))
    (save-buffer)))

(defun ejira--reload-buffer (buffer)
  "Replace BUFFER's text with its file's.  BUFFER holds no user edits.
Unsaved ejira edits are discarded; inside a sync operation their file
is recorded so the operation queues it for a fresh cycle."
  (with-current-buffer buffer
    (when (and buffer-file-name (file-exists-p buffer-file-name))
      (when (and (buffer-modified-p) ejira--txn)
        (push buffer-file-name (ejira--txn-dropped ejira--txn)))
      (let ((inhibit-message t))
        (revert-buffer t t t))
      (ejira--forget-buffer-markers buffer))))

(defun ejira--refresh-buffers (&optional buffers)
  "Reload each clean buffer of BUFFERS whose file changed on disk.
BUFFERS defaults to the tracked buffers.  Called after waiting on Jira
and before editing.  The first modification of a clean buffer whose
file changed makes Emacs ask whether to edit it anyway (the supersession
prompt), and a sync must never ask.  Editing the current version also
keeps the other writer's change."
  (dolist (b (or buffers (ejira--tracked-buffers)))
    (when (and (buffer-live-p b)
               (not (buffer-modified-p b))
               (ejira--file-changed-p b))
      (ejira--reload-buffer b))))

(define-error 'ejira-stale-buffer
              "ejira: file changed on disk; not editing its stale buffer")

(defun ejira--refuse-supersession (file)
  "Stand-in for the supersession prompt while a sync operation runs.
The operation edits only buffers it has refreshed (see
`ejira--refresh-buffers').  An edit reaching a stale buffer anyway fails
here instead of asking the user whether to edit it."
  (signal 'ejira-stale-buffer (list file)))

(defun ejira--txn-begin ()
  "Start a sync operation and return its `ejira--txn'.
Buffers already holding unsaved edits are recorded as the user's.  Every
other buffer of a tracked file is reloaded when its file changed on
disk, so the operation edits the current version of the file."
  (let ((ejira--txn
         (ejira--txn-make
          :user-dirty (cl-remove-if-not
                       (lambda (b) (and (buffer-file-name b) (buffer-modified-p b)))
                       (buffer-list)))))
    (ejira--refresh-buffers)
    ejira--txn))

(defun ejira--txn-settle (txn)
  "End the sync operation TXN: no buffer may keep unsaved ejira edits.
Each tracked or refused buffer that holds only ejira's edits is saved,
or reloaded when its file changed on disk; the reload discards edits
the next cycle recomputes, and that file is queued for one.  A buffer
holding the user's edits over a changed file is left alone and reported."
  (let ((ejira--txn txn))
    (dolist (buf (delete-dups (append (ejira--txn-refused txn)
                                      (ejira--tracked-buffers))))
      (when (and (buffer-live-p buf)
                 (buffer-file-name buf)
                 (buffer-modified-p buf))
        (with-current-buffer buf
          (with-demoted-errors "ejira: %S"
            (cond
             ((memq buf (ejira--txn-user-dirty txn))
              (when (and (memq buf (ejira--txn-refused txn))
                         (ejira--file-changed-p buf))
                (message "ejira: %s has unsaved edits and changed on disk; save or revert it to resume syncing"
                         (abbreviate-file-name buffer-file-name))))
             ((ejira--file-changed-p buf) (ejira--reload-buffer buf))
             (t (ejira--save-current-buffer)))))))
    (when (fboundp 'ejira--auto-sync-enqueue)
      (let ((auto (ejira--auto-sync-files)))
        (dolist (file (delete-dups (ejira--txn-dropped txn)))
          (when (member (file-truename file) auto)
            (ejira--auto-sync-enqueue file)))))))

(defmacro ejira--with-transaction (&rest body)
  "Run BODY as one sync operation; see `ejira--txn-begin' and
`ejira--txn-settle'.
Nested uses join the running operation.  While it runs, an edit of a
stale buffer fails instead of asking (`ejira--refuse-supersession')."
  (declare (indent 0) (debug t))
  (let ((txn (make-symbol "txn")))
    `(if ejira--txn
         (progn ,@body)
       (cl-letf (((symbol-function 'userlock--ask-user-about-supersession-threat)
                  #'ejira--refuse-supersession))
         (let* ((,txn (ejira--txn-begin))
                (ejira--txn ,txn))
           (unwind-protect
               (progn ,@body)
             (ejira--txn-settle ,txn)))))))

(defun ejira--save-buffer-safe ()
  "Save the current buffer unless its file changed on disk since it was read.
Return non-nil when the buffer was saved.

A refused save never overwrites the external change, and never asks.
Inside a sync operation the buffer is handed to `ejira--txn-settle',
which reloads it when it holds only ejira's edits.  Outside one, the
buffer is left as it is.  Every save in the sync path goes through here
instead of overriding `verify-visited-file-modtime' globally.  Buffers
without a file (test buffers, scratch) are left alone."
  (cond
   ((not (buffer-modified-p)) nil)
   ((not (buffer-file-name)) nil)
   ((not (ejira--file-changed-p)) (save-buffer) t)
   (ejira--txn
    (cl-pushnew (current-buffer) (ejira--txn-refused ejira--txn))
    nil)
   (t (message "ejira: %s changed on disk; leaving local edits unsaved"
               (buffer-file-name))
      nil)))

(defun ejira--locate-heading (locators)
  "Return the start of the first heading LOCATORS identify, or nil.
LOCATORS is a list of (PROPERTY . VALUE) tried in order.  A heading
matches when its own property drawer sets PROPERTY to VALUE.  Entries
whose VALUE is nil are skipped."
  (org-with-wide-buffer
   (cl-some
    (lambda (loc)
      (let ((re (format "^[ \t]*:%s:[ \t]+%s[ \t]*$"
                        (regexp-quote (car loc)) (regexp-quote (cdr loc))))
            found)
        (goto-char (point-min))
        (while (and (not found) (re-search-forward re nil t))
          (let ((next (point)))
            (save-excursion
              (when (and (ignore-errors (org-back-to-heading t) t)
                         (equal (cdr loc) (org-entry-get (point) (car loc))))
                (setq found (point))))
            (goto-char next)))
        found))
    (cl-remove-if-not #'cdr locators))))

(defun ejira--apply-heading-patch (locators patch)
  "Apply PATCH to the heading LOCATORS identify in the current buffer.
PATCH is an alist of (PROPERTY . VALUE): a string VALUE sets PROPERTY
and nil removes it.  The symbol `cut' deletes the heading's subtree
instead.  Return non-nil when the heading was found."
  (when-let* ((pos (ejira--locate-heading locators)))
    (org-with-wide-buffer
     (goto-char pos)
     (if (eq patch 'cut)
         (delete-region pos (save-excursion (org-end-of-subtree t t) (point)))
       (pcase-dolist (`(,prop . ,value) patch)
         (unless (equal value (org-entry-get (point) prop))
           (if value
               (org-entry-put (point) prop value)
             (org-entry-delete (point) prop))))))
    t))

(defun ejira--heading-locators ()
  "Return locators (see `ejira--locate-heading') for the heading at point.
Its comment id, its ID, and the ID it had before an issue key replaced it."
  (delq nil
        (list (when-let* ((c (org-entry-get (point) "CommId"))) (cons "CommId" c))
              (when-let* ((i (org-entry-get (point) "ID"))) (cons "ID" i))
              (when-let* ((o (org-entry-get (point) "ORIG_ID"))) (cons "ID" o)))))

(defun ejira--edit-file (file edit coding)
  "Apply EDIT to FILE on disk, bypassing any buffer visiting it.
CODING is the coding system the file is read and written with.  Return
non-nil when EDIT found its target in the file."
  (with-temp-buffer
    (let ((coding-system-for-read coding))
      (insert-file-contents file))
    (set-buffer-modified-p nil)
    (delay-mode-hooks (org-mode))
    (when (funcall edit)
      (when (buffer-modified-p)
        (let ((coding-system-for-write coding))
          (write-region nil nil file nil 'silent)))
      t)))

(defun ejira--commit-edit (buffer edit)
  "Apply the edit EDIT to BUFFER and make it durable in BUFFER's file.
EDIT is a function called with a buffer holding a version of the file
current.  It finds what it changes by identity, applies the change
there, and returns non-nil when it found its target.  Applying it to a
version that already has the change changes nothing.

Return `saved' when BUFFER was saved with the change (reloaded first
when it held only ejira's edits over a file changed on disk; saved with
any unsaved user edits when the file did not change, as every save of a
confirmed push does).  Return
`written' when BUFFER holds user edits over a changed file: the change
went into the file and into BUFFER separately, and the user's unsaved
edits are left for the user.  Return `applied' for a buffer without a
file.  Return nil when EDIT found no target in the file."
  (with-current-buffer buffer
    (cond
     ((not (buffer-file-name))
      (and (funcall edit) 'applied))
     ((and (ejira--file-changed-p) (ejira--user-edits-p))
      (let ((in-file (ejira--edit-file (buffer-file-name) edit
                                       buffer-file-coding-system)))
        (funcall edit)
        (when in-file
          (message "ejira: %s has unsaved edits and changed on disk; ejira's change went into both"
                   (abbreviate-file-name (buffer-file-name))))
        (and in-file 'written)))
     (t
      (when (ejira--file-changed-p)
        (ejira--reload-buffer buffer))
      (when (funcall edit)
        (when (buffer-modified-p)
          (ejira--save-current-buffer))
        'saved)))))

(defun ejira--commit-heading (marker)
  "Make the sync metadata of the heading at MARKER durable in its file.
The metadata are the `ejira--sync-properties' the heading holds now, and
the `ejira--transient-properties' it no longer holds; see
`ejira--commit-edit' for the return value.  Content ejira wrote besides
them (a pulled body, a heading title) reaches the file with a plain save.
It is not carried over when the file changed on disk: the file's
version of the content is kept, and a difference from the baselines
shows up as a local change for the next review."
  (let ((locators (org-with-point-at marker (ejira--heading-locators)))
        (patch (org-with-point-at marker
                 (append
                  (delq nil
                        (mapcar (lambda (p)
                                  (when-let* ((v (org-entry-get (point) p)))
                                    (cons p v)))
                                ejira--sync-properties))
                  (mapcar (lambda (p) (cons p (org-entry-get (point) p)))
                          ejira--transient-properties)))))
    (ejira--commit-edit (marker-buffer marker)
                        (lambda () (ejira--apply-heading-patch locators patch)))))

(defun ejira--set-property (id property value)
  "Set PROPERTY of item ID into VALUE."
  (ejira--with-point-on id
    (org-set-property property value)))

(defun ejira--get-property (id property)
  "Get value of PROPERTY of item ID."
  (ejira--with-point-on id
    (org-entry-get (point-marker) property)))

(defun ejira--find-child-heading-predicate (predicate)
  "Get marker to the first direct child heading for which PREDICATE is non-nil.
PREDICATE is called with point on each child.  A direct child is a
heading of the subtree not nested under an earlier heading of it.  A
description converted from Jira can skip outline levels (an `h2.'
section lies two levels below its task), and the headings after such a
section are children all the same: walking siblings from the first
child stopped at it, missed the Comments container behind it, and a
pull created a second one."
  (org-with-wide-buffer
   (org-back-to-heading t)
   (let ((end (save-excursion (org-end-of-subtree t t) (point)))
         (min-level most-positive-fixnum)
         found)
     (while (and (not found) (outline-next-heading) (< (point) end))
       (let ((level (org-current-level)))
         (when (<= level min-level)
           (setq min-level level)
           (when (save-excursion (funcall predicate))
             (setq found (point-marker))))))
     found)))

(defun ejira--find-child-heading-property (name value)
  "Get marker to child heading with property NAME with value VALUE."
  (ejira--find-child-heading-predicate
   (lambda () (equal (org-entry-get (point-marker) name) value))))

(defun ejira--find-child-heading (name)
  "Get marker to child heading with title NAME or nil."
  (ejira--find-child-heading-predicate
   (lambda () (equal (org-get-heading t t t t) name))))

(defun ejira--get-subheading (heading name)
  "Get marker to subheading NAME of HEADING, creating it if it does not exist."
  (org-with-point-at heading
    (or (ejira--find-child-heading name)
        (org-with-wide-buffer
         (ejira--with-expand-all
           (org-insert-heading-respect-content t)
           (insert name)
           (org-demote-subtree)
           (beginning-of-line)
           (point-marker))))))

(defun ejira--set-heading-summary (heading summary)
  "Set the heading text of HEADING to SUMMARY."
  (org-with-point-at heading
    (org-narrow-to-subtree)
    (goto-char (point-min))
    (org-with-wide-buffer
     (org-narrow-to-subtree)
     ;; Exact case both ways: a case-folded match made `replace-match'
     ;; re-case the new title like the old one, so a Title Case heading
     ;; never took Jira's sentence-case summary.
     (when (let ((case-fold-search nil))
             (search-forward (org-get-heading t t t t)))
       (replace-match
        (s-replace "\\" "" (replace-regexp-in-string "\\\\\\(.\\)" "\\1"
                                                     summary))
        t t)))))

(defun ejira--set-summary (id summary)
  "Set item ID's Jira-facing summary to SUMMARY.

Projected headings retain their local title and receive the remote value in
`JIRA_TITLE'; other headings take it as their title."
  (ejira--with-point-on id
    (if (ejira--jira-projection-p)
        (org-set-property ejira-jira-title-property summary)
      (ejira--set-heading-summary (point-marker) summary))))

(defun ejira--alist-get (l &rest keys)
  "Find a value from fields L recursively with KEYS."
  (let ((value (let* (key exists)
                 (while (and keys (listp l))
                   (setq key (car keys))
                   (setq exists nil)
                   (mapc (lambda (item)
                           (when (equal key (car item))
                             (setq exists t)))
                         (if (and (listp l)
                                  (listp (car l)))
                             l
                           nil))
                   (setq keys (cdr keys))
                   (if exists
                       (setq l (cdr (assoc key l)))
                     (setq l (or (cdr (assoc key l)) l))))
                 (when exists
                   l))))
    (if (stringp value)
        (decode-coding-string value 'utf-8)
      value)))

;;;###autoload
(defun ejira-get-id-under-point (&optional type exclude-comment)
  "Get ID and TYPE of the ticket under point.
With TYPE search up until an item of the given type is found.
With EXCLUDE-COMMENT do not include comments in the search."
  (interactive)
  (save-excursion
    (catch 'id-tag
      (while t
        (save-restriction
          (ejira--with-expand-all
            (org-narrow-to-subtree)
            (goto-char (point-min))

            (let ((found-id (or (org-entry-get (point-marker) "ID")
                                (unless exclude-comment
                                  (org-entry-get (point-marker) "CommId"))))
                  (found-type (org-entry-get (point-marker) "TYPE")))

              (when (and found-id (if type
                                      (equal found-type type)
                                    (s-starts-with-p "ejira-" found-type)))
                (when (equal found-type "ejira-comment")
                  (setq found-id (cons (org-entry-get (point-marker) "ID" t)
                                       found-id)))
                (throw 'id-tag (list found-type found-id (point-marker)))))))
        (org-up-element)))))

(defun ejira-issue-id-under-point ()
  "Get ID of the issue or project under point (ingores comments)."
  (nth 1 (ejira-get-id-under-point nil t)))

(defun ejira--delete-comment (_key id)
  "Stage comment ID of item KEY for deletion via ejira-confirm on next save."
  (when-let* ((m (ejira--find-child-heading-property "CommId" id)))
    (org-with-point-at m
      (org-set-property "PendingDelete" "t")))
  (message "ejira: comment deletion staged — save buffer to confirm."))

(defun ejira--progress-item (key)
  "Stage a Jira status transition for KEY via ejira-confirm on next save."
  (let* ((actions (jiralib2-get-actions key))
         (selected (rassoc (completing-read "Action: " (mapcar 'cdr actions))
                           actions)))
    (when selected
      (ejira--with-point-on key
        (org-set-property "PendingTransition" (cdr selected)))
      (message "ejira: transition '%s' staged — save buffer to confirm."
               (cdr selected)))))

(defun ejira--assign-issue (key &optional to-me)
  "Assign issue KEY locally. With TO-ME set to t assign it to me.
The actual Jira write happens via ejira-push on next save."
  (let* ((jira-users (ejira--get-assignable-users key))
         (fullname (if to-me
                       (cdr (assoc jiralib2-user-login-name jira-users))
                     (completing-read "Assignee: " (mapcar 'cdr jira-users))))
         (username (car (rassoc fullname jira-users))))
    (ejira--with-point-on key
      (org-set-property "Assignee" (if username fullname "")))

    ;; If assigned to me, add tag.
    (when ejira-assigned-tagname
      (if (equal fullname (ejira--my-fullname))
          (org-toggle-tag ejira-assigned-tagname 'on)
        (org-toggle-tag ejira-assigned-tagname 'off)))))

(defun ejira--get-fields-to-sync (&optional shallow)
  "Get a list of the fields that Ejira wants to sync.
With SHALLOW update only todo state."
  (if shallow
      `("key" "status" "assignee" "resolution")
    (append
     `("key" "priority" "assignee" "issuetype" "project" "summary" "description"
       "reporter" "duedate" "created" "updated" "status" "resolution" "parent" "timetracking"
       "comment" ,(symbol-name ejira-epic-field) ,(symbol-name ejira-sprint-field))
     ;; The Initiative → Epic parent link is only fetched when configured;
     ;; requesting a nil field name would corrupt the JQL field list.
     (when ejira-parent-link-field
       (list (symbol-name ejira-parent-link-field))))))

(defvar ejira--my-fullname nil)
(defun ejira--my-fullname ()
  "Fetch full name of the currently logged in user."
  (or ejira--my-fullname
      (setq ejira--my-fullname
            (cdr (assoc 'displayName (jiralib2-get-user-info))))))

(defvar ejira--user-cache nil)
(defun ejira--get-users ()
  "Fetch user list from server and cache it for the session."
  (or ejira--user-cache
      (setq ejira--user-cache
            (append
             '(("Unassigned" . ""))
             (remove nil
                     (mapcar (lambda (user)
                               (let ((name (decode-coding-string
                                            (cdr (assoc 'displayName user)) 'utf-8))
                                     (key (cdr (assoc 'key user))))
                                 (unless (s-starts-with? "#" key)
                                   (cons key name))))
                             (jiralib2-get-users (car ejira-projects))))))))

;; A new link-type needs to be added, otherwise the ~-character at the beginning
;; of the link fools org to think this is a file path.
(org-link-set-parameters "jirauser" :follow nil :export nil)
(defun ejira-mention-user ()
  "Insert a username link."
  (interactive)
  (let* ((jira-users (ejira--get-users))
         (fullname (completing-read "User: " (mapcar 'cdr jira-users)))
         (username (car (rassoc fullname jira-users))))
    (insert (format "[[jirauser:~%s]]" username))))

(defun ejira--get-assignable-users (issue-key)
  "Fetch users that issue ISSUE-KEY can be assigned to."
  (append
   '((nil . "Unassigned"))
   (remove nil
           (mapcar (lambda (user)
                     (let ((name (decode-coding-string
                                  (cdr (assoc 'displayName user)) 'utf-8))
                           (key (cdr (assoc 'name user))))
                       (unless (s-starts-with? "#" key)
                         (cons key name))))
                   (jiralib2-get-assignable-users issue-key)))))

(defun ejira--set-epic (item epic)
  "Stage epic change for ITEM to EPIC via ejira-confirm on next save."
  (ejira--with-point-on item
    (org-set-property "PendingEpic" (or epic "")))
  (message "ejira: epic change staged — save buffer to confirm."))

(defun ejira--select-id-or-nil (prompt candidates)
  "Select a candidate from CANDIDATES or nil. Display PROMPT."
  (let ((choice (completing-read
                 prompt
                 (mapcar (-partial #'nth 0)
                         (cons '("*nil*", "" ()) candidates)))))
    (unless (equal choice "*nil*")
      choice)))

(defun ejira--select-project ()
  "Select a project interactively."
  (completing-read
   "Select project: "
   (mapcar (-partial #'nth 0)
           (ejira--get-headings-in-agenda-files :type "ejira-project"))))

(defun ejira--select-story ()
  "Select a story interactively."
  (completing-read
   "Select story: "
   (mapcar (-partial #'nth 0)
           (ejira--get-headings-in-agenda-files :type "ejira-story"))))

(defun ejira--get-headings-in-file (filename plist)
  "Get ejira headings from FILENAME with parameters PLIST.
Parameters:
  :type     match for the TYPE-property (defaults to task, project and epic)
  :resolved match for the resolved status of the item. either `todo' or `done'
  :tags     match for the tags (defaults to any)
Without type, match for all ejira types (task, epic, story, subtask)"
  (let* ((type-arg (or (plist-get plist :type) '("ejira-issue" "ejira-epic"
                                                 "ejira-story" "ejira-subtask")))
         (types (if (listp type-arg) type-arg `(,type-arg)))
         (resolved (plist-get plist :todo))
         (tags (plist-get plist :tags)))
    (with-current-buffer (pcase filename
                           ((pred bufferp) filename)
                           ((pred stringp) (ejira--org-file-buffer filename)))
      (org-with-wide-buffer
       (ejira--with-expand-all
         (goto-char (point-min))
         (cl-loop while (search-forward-regexp "^\\*\\{1,4\\} " nil t)
                  if (and (when-let* ((type (org-entry-get (point) "TYPE")))
                            (member type types))
                          (if tags
                              (let ((tags_ (org-get-tags)))
                                (equal tags (-intersection tags tags_)))
                            t)
                          (if resolved
                              (equal resolved (if (org-entry-is-done-p) "done" "todo"))
                            t))
                  collect `(,(org-entry-get (point) "ID")
                            ,(ejira--strip-properties (org-get-heading t t t t))
                            ,(org-get-tags)
                            ,(org-entry-get (point) "TYPE"))))))))

(defun ejira--get-headings-in-agenda-files (&rest plist)
  "Get ejira headings from org agenda files, with parameters PLIST."
  (-mapcat (-rpartial #'ejira--get-headings-in-file plist) (org-agenda-files)))

(defun ejira--get-headings-in-current-file (&rest plist)
  "Get ejira headings from the current file, with parameters PLIST."
  (ejira--get-headings-in-file plist (buffer-file-name)))

(defun ejira--date-to-time (date)
  "Return DATE in internal format, if it is not nil."
  (when date
    (date-to-time date)))

(defun ejira--select-issuetype ()
  "Select a type name from types available in the server."
  (nth 0 (split-string
          (completing-read
           "Issue type: "
           (mapcar (lambda (m)
                     (format "%-15s\t%s"
                             (alist-get 'name m)
                             (alist-get 'description m)))
                   (jiralib2-get-issuetypes))) "\t" t "\s*")))

(defun ejira--get-clocked-issue ()
  "Get key of the currently clocked issue."
  (unless (marker-buffer org-clock-marker)
    (user-error "Not clocked in to an issue"))
  (org-with-point-at org-clock-marker
    (ejira-issue-id-under-point)))

(defun ejira-get-sprint-name (data)
  "Parse sprint name from DATA. Return NIL if not found."
  (let ((name (last (mapcar #'ejira-sprint-name
                            (mapcar #'ejira--parse-sprint data)))))
    (when (car name)
      ;; Spaces are not valid in a tagname.
      (ejira--to-tagname (car name)))))

(defun ejira--to-tagname (str)
  "Convert STR into a valid org tag."
  (concat ejira-sprint-tagname-prefix
          (replace-regexp-in-string "[^a-zA-Z0-9_]+" "_" str)))


(provide 'ejira-core)
;;; ejira-core.el ends here
