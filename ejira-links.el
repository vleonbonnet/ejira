;;; ejira-links.el --- Org links to JIRA issues  -*- lexical-binding: t -*-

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

;; `ejira-links-mode' takes an Org link to an issue to the heading that
;; holds the issue, and to its page in the browser when none does.  It
;; needs Org alone: jiralib2, which holds the address of the server,
;; loads with the first link that needs that address.

;;; Code:

(require 'org)
(require 'org-id)
(require 'subr-x)

(defvar jiralib2-url)
(declare-function org-export-with-backend "ox" (backend data &optional contents info))

(defun ejira-links--url (key)
  "Return the address of the page of issue KEY."
  (require 'jiralib2)
  (concat (string-trim-right jiralib2-url "/+") "/browse/" key))

(defun ejira-links--issue-key-p (id)
  "Return non-nil when ID is the key of an issue.
An ID such as `note-12' is not."
  (let ((case-fold-search nil))
    (string-match-p "\\`[A-Z][A-Z0-9]+-[0-9]+\\'" id)))

(defun ejira-links--follow (key &optional _arg)
  "Go to the heading of issue KEY, or open its page when no file holds it."
  (if (org-id-find key)
      (org-id-goto key)
    (browse-url (ejira-links--url key))))

(defun ejira-links--export (key desc backend info)
  "Export a `jira:' link to KEY, described by DESC, for BACKEND, as INFO says.
Org text keeps the link.  Elsewhere it becomes a link to the page."
  (pcase backend
    ('org (format "[[jira:%s][%s]]" key (or desc key)))
    ;; ox-jira takes this for the target of the link that it writes.
    ('jira (ejira-links--url key))
    (_ (let* ((url (ejira-links--url key))
              (colon (string-search ":" url)))
         (org-export-with-backend
          backend
          (org-element-create 'link (list :type (substring url 0 colon)
                                          :path (substring url (1+ colon))
                                          :raw-link url
                                          :format 'bracket))
          (or desc key) info)))))

(defun ejira-links--follow-page (scheme path)
  "Go to the heading of the issue whose page is at SCHEME:PATH.
Return nil when that is no page of an issue, or no file holds it."
  (when-let* ((start (string-search "/browse/" path))
              (key (substring path (+ start (length "/browse/"))))
              ((ejira-links--issue-key-p key))
              ((equal (concat scheme ":" path) (ejira-links--url key)))
              ((org-id-find key)))
    (org-id-goto key)
    t))

(defun ejira-links--follow-http (path &optional _arg)
  "Go to the heading of the issue whose page is at http:PATH, if any."
  (ejira-links--follow-page "http" path))

(defun ejira-links--follow-https (path &optional _arg)
  "Go to the heading of the issue whose page is at https:PATH, if any."
  (ejira-links--follow-page "https" path))

(defun ejira-links--open-missing (id &optional _arg)
  "Open the page of issue ID when no file holds the issue."
  (when (and (ejira-links--issue-key-p id)
             (not (org-id-find id)))
    (browse-url (ejira-links--url id))
    t))

(defun ejira-links--open-heading ()
  "Open the page of the issue whose heading is at point.
Return nil elsewhere, such as on a link or a date in the title."
  (when (and (org-at-heading-p)
             (eq 'headline (org-element-type (org-element-context))))
    (let ((type (org-entry-get nil "TYPE"))
          (id (org-entry-get nil "ID")))
      (when (and type id
                 (string-prefix-p "ejira-" type)
                 (not (string-prefix-p "ejira-comment" type))
                 (ejira-links--issue-key-p id))
        (browse-url (ejira-links--url id))
        t))))

(defun ejira-links--set-web-links (enable)
  "Have web links try the heading of an issue first, if ENABLE is non-nil.
Otherwise give them back what followed them before."
  (pcase-dolist (`(,scheme . ,function) '(("http" . ejira-links--follow-http)
                                          ("https" . ejira-links--follow-https)))
    (let ((follow (org-link-get-parameter scheme :follow)))
      (if enable
          (add-function :before-until (var follow) function)
        (remove-function (var follow) function))
      (org-link-set-parameters scheme :follow follow))))

;;;###autoload
(define-minor-mode ejira-links-mode
  "Follow Org links to JIRA issues inside Emacs when a file holds the issue.

- A `jira:KEY' link, and a web link to the page of an issue, go to the
  heading of the issue.  They open its page when no file holds it.
- An `id:KEY' link to an issue that no file holds opens its page.
- \\<org-mode-map>\\[org-open-at-point] on the heading of an issue opens its page.
- An exported `jira:KEY' link points to the page of the issue."
  :global t
  :group 'ejira
  (ejira-links--set-web-links ejira-links-mode)
  (cond (ejira-links-mode
         (org-link-set-parameters "jira"
                                  :follow #'ejira-links--follow
                                  :export #'ejira-links--export)
         (advice-add 'org-id-open :before-until #'ejira-links--open-missing)
         (add-hook 'org-open-at-point-functions #'ejira-links--open-heading))
        (t
         (setq org-link-parameters (assoc-delete-all "jira" org-link-parameters))
         (org-link-make-regexps)
         (org-element-update-syntax)
         (advice-remove 'org-id-open #'ejira-links--open-missing)
         (remove-hook 'org-open-at-point-functions #'ejira-links--open-heading))))

(provide 'ejira-links)
;;; ejira-links.el ends here
