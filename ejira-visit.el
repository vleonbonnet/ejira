;;; ejira-visit.el --- Load ejira when a file with issues is visited  -*- lexical-binding: t -*-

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

;; ejira syncs a file when it is saved, with a hook that loading ejira
;; installs.  When only its commands load it, the files saved before the
;; first command sync nothing.  `ejira-load-on-visit-mode' loads ejira
;; with the first file that holds an issue, and not at startup.
;;
;; This file requires nothing beyond Emacs, so that turning the mode on
;; loads nothing else.

;;; Code:

(defun ejira--buffer-has-issue-heading-p ()
  "Return non-nil when the current buffer holds an ejira issue heading."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (re-search-forward
       "^[ \t]*:TYPE:[ \t]+ejira-\\(?:issue\\|epic\\|subtask\\|story\\)[ \t]*$" nil t))))

(defun ejira-visit--load ()
  "Load ejira when this buffer visits a file with an issue heading."
  (when (and buffer-file-name
             (not (featurep 'ejira))
             (ejira--buffer-has-issue-heading-p))
    (require 'ejira)))

;;;###autoload
(define-minor-mode ejira-load-on-visit-mode
  "Load ejira as soon as an Org file that holds an issue is visited.
Its save hook then runs before such a file can be edited and saved.
The files already visited count too.  Turning the mode off does not
unload ejira."
  :global t
  :group 'ejira
  (if (not ejira-load-on-visit-mode)
      (remove-hook 'org-mode-hook #'ejira-visit--load)
    (add-hook 'org-mode-hook #'ejira-visit--load)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'org-mode)
          (ejira-visit--load))))))

(provide 'ejira-visit)
;;; ejira-visit.el ends here
