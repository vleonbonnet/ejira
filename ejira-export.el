;;; ejira-export.el --- Org text that JIRA returns as it was sent  -*- lexical-binding: t -*-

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

;; Transcoders of the `ejira-jira' export backend, which ejira-parser.el
;; derives from that of ox-jira.  Each replaces one of ox-jira whose
;; output JIRA renders wrong, or that the import cannot turn back into
;; the Org text it came from.  ox-jira's own exports do not change.

;;; Code:

(require 'ox-jira)

(defvar jiralib2-url)

(defun ejira-export-code (code _contents _info)
  "Transcode CODE, a code or a verbatim object, to a JIRA `{{...}}' span.
JIRA closes the span at the first bare `}}', so a brace beside the
closer would end it early, and a bare `{' aborts it.  JIRA renders `\\{'
and `\\}' as the plain braces, and the import reads them back.  A value
that ends in `}' still cannot sit inside the closer: JIRA renders it in
the default face, the best its markup can express inline."
  (format "{{%s}}" (replace-regexp-in-string
                    "[{}]" "\\\\\\&" (org-element-property :value code))))

(defun ejira-export-link (link desc info)
  "Transcode LINK, described by DESC, to JIRA markup, as INFO says.
`ox-jira-link' keeps the scheme of web and mail links alone.  A `file:'
link or one of a type a package adds reached JIRA as a bare path, and
came back dead.  Here every type keeps its scheme, and the import
restores the link as it was.

A described `id:' link to an issue becomes the address of its page, so
that readers of JIRA can follow it.  See
`ejira-parser-browse-links-as-id' for the way back."
  (let ((type (org-element-property :type link))
        (path (org-element-property :path link))
        (desc (org-string-nw-p desc)))
    ;; These have no scheme: they point into the text itself.
    (if (member type '("coderef" "custom-id" "fuzzy" "radio"))
        (ox-jira-link link desc info)
      (let ((target (if (and desc
                             (equal type "id")
                             (bound-and-true-p jiralib2-url)
                             ;; An ID such as `note-12' is no issue.
                             (let ((case-fold-search nil))
                               (string-match-p "\\`[A-Z][A-Z0-9]+-[0-9]+\\'" path)))
                        (concat jiralib2-url "/browse/" path)
                      (concat type ":" path))))
        (if desc
            (format "[%s|%s]" desc target)
          (format "[%s]" target))))))

(defun ejira-export-headline (headline contents info)
  "Transcode HEADLINE with its CONTENTS to JIRA markup, as INFO says.
`ox-jira-headline' exports the title with the backend of ox-jira, which
knows none of the transcoders of `ejira-jira'.  Give it the title
already exported."
  (let ((exported (org-element-copy headline)))
    (org-element-put-property
     exported :title
     (org-export-raw-string
      (org-export-data (org-element-property :title headline) info)))
    (ox-jira-headline exported contents info)))

(provide 'ejira-export)
;;; ejira-export.el ends here
