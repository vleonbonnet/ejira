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

(defun ejira-export-code (code _contents _info)
  "Transcode CODE, a code or a verbatim object, to a JIRA `{{...}}' span.
JIRA closes the span at the first bare `}}', so a brace beside the
closer would end it early, and a bare `{' aborts it.  JIRA renders `\\{'
and `\\}' as the plain braces, and the import reads them back.  A value
that ends in `}' still cannot sit inside the closer: JIRA renders it in
the default face, the best its markup can express inline."
  (format "{{%s}}" (replace-regexp-in-string
                    "[{}]" "\\\\\\&" (org-element-property :value code))))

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
