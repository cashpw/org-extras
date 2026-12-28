;;; org-extras.el --- Utility functions for Org mode -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: outlines, convenience
;; URL: https://github.com/cashpw/org-extras
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Utility functions for Org mode buffers, files, headings, in-buffer options,
;; repeating schedules, priorities, links, and agenda entries.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)

(declare-function org-agenda-error "org-agenda" ())
(declare-function org-agenda-redo "org-agenda" (&optional all))

(defgroup org-extras nil
  "Utility functions for Org mode."
  :group 'org
  :prefix "org-extras-")

(defcustom org-extras-reschedule-todo-state "RESCHEDULE"
  "DONE keyword used when advancing overdue repeating tasks.
When nil or absent from `org-done-keywords', fall back to the
default DONE state for the entry's TODO sequence."
  :type '(choice (const :tag "Default DONE state" nil)
                 string)
  :group 'org-extras)

(defun org-extras-property-set-on-all-top-level-headings (property value)
  "Set PROPERTY to VALUE on all top-level headings in the current buffer."
  (interactive "sProperty name: \nsProperty value: ")
  (org-with-wide-buffer
   (org-map-entries
    (lambda ()
      (org-entry-put (point) property value))
    "LEVEL=1" nil)))

(defun org-extras-files-in-directory (dir-path &optional include-archive)
  "Return regular Org files in DIR-PATH.
When INCLUDE-ARCHIVE is non-nil, include \".org_archive\" files."
  (let ((regexp (if include-archive
                    "\\`[^.].*\\.org\\(?:_archive\\)?\\'"
                  "\\`[^.].*\\.org\\'")))
    (cl-remove-if-not #'file-regular-p
                      (directory-files dir-path t regexp))))

(defun org-extras-files-archive-files (file-paths)
  "Return existing archive files corresponding to FILE-PATHS."
  (delq nil
        (mapcar (lambda (path)
                  (let ((archive-path (concat path "_archive")))
                    (when (file-exists-p archive-path)
                      archive-path)))
                file-paths)))

(defun org-extras-get-inbuffer-option (option)
  "Return value of #+OPTION in the current Org buffer, or nil.
Unlike other options, \"filetags\" (case-insensitive) returns a
list of unique tag strings (or nil when unset or empty).  All
other options return a string (joining multiple non-empty values
with spaces, or \"\" when present with an empty value), or nil if
absent or outside `org-mode'."
  (when (derived-mode-p 'org-mode)
    (when-let* ((values (cdr (car (org-collect-keywords (list (upcase option)))))))
      (if (string-equal-ignore-case option "filetags")
          (delete-dups
           (mapcan (lambda (val) (split-string val "[ \t:]+" t)) values))
        (mapconcat #'identity
                   (cl-remove-if #'string-empty-p values)
                   " ")))))

(defun org-extras-inbuffer-option-exists-p (option)
  "Return position after the colon of #+OPTION in current buffer, or nil.
Only buffer-level Org keyword lines match; lines inside source
blocks or affiliated element keywords are ignored."
  (when (derived-mode-p 'org-mode)
    (org-with-wide-buffer
     (let ((case-fold-search t)
           (regexp (format "^[ \t]*#\\+%s:" (regexp-quote option)))
           found)
       (goto-char (point-min))
       (while (and (not found) (re-search-forward regexp nil t))
         (let ((colon-end (match-end 0)))
           (save-excursion
             (beginning-of-line)
             (when (eq (org-element-type (org-element-at-point)) 'keyword)
               (setq found colon-end)))))
       found))))

(defun org-extras-set-inbuffer-option (option value)
  "Set #+OPTION to VALUE in the current Org buffer.
When OPTION is already present, replace its value and remove any
subsequent duplicate keyword lines for OPTION.  When absent,
insert it in the buffer preamble after any leading comments,
file-level property drawer, and contiguous keywords."
  (when (derived-mode-p 'org-mode)
    (org-with-wide-buffer
     (if-let* ((option-point (org-extras-inbuffer-option-exists-p option)))
         (let ((case-fold-search t)
               (regexp (format "^[ \t]*#\\+%s:" (regexp-quote option))))
           (goto-char option-point)
           (delete-region option-point (line-end-position))
           (unless (string-empty-p value)
             (insert " " value))
           (while (re-search-forward regexp nil t)
             (when (save-excursion
                     (beginning-of-line)
                     (eq (org-element-type (org-element-at-point)) 'keyword))
               (delete-region (line-beginning-position)
                              (min (point-max) (1+ (line-end-position)))))))
       (goto-char (point-min))
       (while (and (not (eobp))
                   (looking-at-p "^[ \t]*\\(?:$\\|#\\(?:[^+]\\|$\\)\\)"))
         (forward-line 1))
       (unless (eobp)
         (let ((elem (org-element-at-point)))
           (when (eq (org-element-type elem) 'property-drawer)
             (let ((post-blank (or (org-element-property :post-blank elem) 0)))
               (goto-char (org-element-property :end elem))
               (unless (and (not (eobp))
                            (eq (org-element-type (org-element-at-point)) 'keyword))
                 (when (> post-blank 0)
                   (forward-line (- post-blank))))))))
       (while (and (not (eobp))
                   (not (looking-at-p "^[ \t]*$"))
                   (eq (org-element-type (org-element-at-point)) 'keyword))
         (forward-line 1))
       (unless (bolp)
         (insert "\n"))
       (insert (if (string-empty-p value)
                   (format "#+%s:\n" option)
                 (format "#+%s: %s\n" option value)))))))

(defun org-extras-get-property (pom property)
  "Return value of PROPERTY at POM without inheritance, or nil.
Literal \"nil\" property values return nil."
  (org-entry-get pom property))

(defun org-extras-get-all-tags-in-file ()
  "Return a list of all unique tags used in the current Org buffer."
  (let (tags)
    (org-with-wide-buffer
     (org-map-entries
      (lambda ()
        (dolist (tag (org-get-tags (point) t))
          (push (substring-no-properties tag) tags)))
      nil nil))
    (delete-dups (nreverse tags))))

(defun org-extras-set-created (&optional time)
  "Set the \"Created\" property to TIME, or the current time if nil."
  (org-set-property "Created" (format-time-string "[%F %a %H:%M]" time)))

(defun org-extras-heading-text-for-today (&optional time-in-heading time)
  "Return inactive Org timestamp string for today, or TIME if non-nil.
When TIME-IN-HEADING is non-nil, include the hour and minute."
  (format-time-string (if time-in-heading "[%F %a %H:%M]" "[%F %a]") time))

(defun org-extras-insert-heading-for-today (&optional top time-in-heading)
  "Insert a heading for today's date and set its \"Created\" property.
When TOP is non-nil (or with a prefix argument), insert a
top-level heading.  When TIME-IN-HEADING is non-nil, include the
current hour and minute in the heading."
  (interactive "P")
  (if top
      (org-insert-heading '(4) t t)
    (org-insert-heading-respect-content))
  (insert (org-extras-heading-text-for-today time-in-heading))
  (org-extras-set-created))

(defun org-extras-heading-marker-for-today ()
  "Return marker for today's heading in the current buffer, or nil.
See `org-extras-insert-heading-for-today'."
  (org-find-exact-headline-in-buffer (org-extras-heading-text-for-today)))

(defun org-extras--scheduled-repeat (&optional pom)
  "Return (COUNT . UNIT) for the SCHEDULED repeater at POM, or nil.
COUNT is a positive integer and UNIT is one of \"h\", \"d\",
\"w\", \"m\", or \"y\"."
  (when-let* ((scheduled (org-entry-get pom "SCHEDULED"))
              (repeat (org-get-repeat scheduled)))
    (let ((case-fold-search nil))
      (when (string-match
             "\\`[.+]?\\+\\([0-9]+\\)\\([hdwmy]\\)\\(?:/[0-9]+[hdwmy]\\)?\\'"
             repeat)
        (let ((count (string-to-number (match-string 1 repeat)))
              (unit (match-string 2 repeat)))
          (when (> count 0)
            (cons count unit)))))))

(defun org-extras-scheduled-to-repeat-daily-p (&optional pom)
  "Return non-nil if the heading at POM is scheduled to repeat daily."
  (equal (org-extras--scheduled-repeat pom) '(1 . "d")))

(defun org-extras-scheduled-to-repeat-weekly-p (&optional pom)
  "Return non-nil if the heading at POM is scheduled to repeat weekly."
  (equal (org-extras--scheduled-repeat pom) '(1 . "w")))

(defun org-extras-scheduled-to-repeat-p (&optional pom)
  "Return non-nil if the heading at POM has a repeating SCHEDULED timestamp."
  (not (null (org-extras--scheduled-repeat pom))))

(defun org-extras--scheduled-time-compare (point-or-marker)
  "Compare the SCHEDULED timestamp at POINT-OR-MARKER against now.
Return `past', `future', `today', or nil if unscheduled.
Date-only timestamps compare calendar days against `org-today';
timestamps with an explicit time compare against `current-time'."
  (when-let* ((raw (org-entry-get point-or-marker "SCHEDULED"))
              (scheduled (org-get-scheduled-time point-or-marker)))
    (if (null (nth 2 (org-parse-time-string raw t)))
        (let ((scheduled-day (time-to-days scheduled))
              (today (org-today)))
          (cond
           ((< scheduled-day today) 'past)
           ((> scheduled-day today) 'future)
           (t 'today)))
      (let ((now (current-time)))
        (cond
         ((time-less-p scheduled now) 'past)
         ((time-less-p now scheduled) 'future)
         (t 'today))))))

(defun org-extras-scheduled-in-past-p (&optional point-or-marker)
  "Return non-nil if the heading at POINT-OR-MARKER is scheduled in the past.
Date-only timestamps scheduled for today are not in the past."
  (eq (org-extras--scheduled-time-compare point-or-marker) 'past))

(defun org-extras-scheduled-in-future-p (&optional point-or-marker)
  "Return non-nil if the heading at POINT-OR-MARKER is scheduled in the future.
Date-only timestamps scheduled for today are not in the future."
  (eq (org-extras--scheduled-time-compare point-or-marker) 'future))

(defun org-extras-reschedule-overdue-todo (&optional point-or-marker)
  "Reschedule an overdue repeating TODO at POINT-OR-MARKER.
Repeatedly mark the entry done without logging until its
SCHEDULED timestamp is no longer in the past.  Entries that are
already done, lack a repeating SCHEDULED timestamp, or are not
overdue are left unchanged."
  (interactive)
  (org-with-point-at point-or-marker
    (when (and (derived-mode-p 'org-mode)
               (not (org-before-first-heading-p)))
      (org-back-to-heading t)
      (when (and (not (org-entry-is-done-p))
                 (org-extras-scheduled-to-repeat-p (point))
                 (org-extras-scheduled-in-past-p (point)))
        (unless org-done-keywords
          (user-error "Cannot reschedule: `org-done-keywords' is nil"))
        (let ((done-state
               (or (and org-extras-reschedule-todo-state
                        (car (member org-extras-reschedule-todo-state
                                     org-done-keywords)))
                   'done))
              (org-log-done nil)
              (org-log-repeat nil)
              (org-inhibit-logging t)
              (orig-y-or-n-p (symbol-function 'y-or-n-p))
              (iterations 0)
              (max-iterations 1000))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (prompt)
                       (if (string-match-p "repeater intervals were not enough"
                                           prompt)
                           t
                         (funcall orig-y-or-n-p prompt)))))
            (while (org-extras-scheduled-in-past-p (point))
              (when (>= iterations max-iterations)
                (error "Exceeded %d reschedule iterations" max-iterations))
              (let ((before (org-get-scheduled-time (point))))
                (org-todo done-state)
                (let ((after (org-get-scheduled-time (point))))
                  (unless (and before after (time-less-p before after))
                    (error "Rescheduling did not advance SCHEDULED timestamp"))))
              (setq iterations (1+ iterations)))))))))

(defun org-extras-reschedule-overdue-todo-agenda ()
  "Reschedule the overdue repeating TODO at the current agenda line."
  (interactive)
  (let ((marker (or (org-get-at-bol 'org-marker)
                    (org-get-at-bol 'org-hd-marker)
                    (org-agenda-error))))
    (org-extras-reschedule-overdue-todo marker)
    (when (called-interactively-p 'any)
      (org-agenda-redo))))

(defun org-extras-link-description-at-point ()
  "Return the description of the Org link at point, or nil.
Return nil if point is not on a link, the link has no
description, or the current buffer is not in `org-mode'."
  (when (derived-mode-p 'org-mode)
    (when-let* ((link (org-element-lineage (org-element-context) '(link) t))
                (begin (org-element-property :begin link))
                (end (- (org-element-property :end link)
                        (or (org-element-property :post-blank link) 0)))
                (contents-begin (org-element-property :contents-begin link))
                (contents-end (org-element-property :contents-end link)))
      (when (and (>= (point) begin) (< (point) end))
        (buffer-substring-no-properties contents-begin contents-end)))))

(defun org-extras-get-priority (&optional point-or-marker)
  "Return explicit priority cookie at POINT-OR-MARKER as a string, or nil.
Unlike `org-entry-get', return nil when the heading has no
explicit priority cookie instead of `org-priority-default'."
  (org-with-point-at point-or-marker
    (when (and (derived-mode-p 'org-mode)
               (not (org-before-first-heading-p)))
      (org-back-to-heading t)
      (let ((case-fold-search nil))
        (when (looking-at org-complex-heading-regexp)
          (when-let* ((cookie (match-string-no-properties 3)))
            (substring cookie 2 -1)))))))

(defun org-extras-get-content-under-heading (&optional pos)
  "Return immediate content of the heading at POS (or point), or nil.
Return nil when outside `org-mode', before the first heading, or
when the heading has no body before the next heading or end of
buffer."
  (org-with-point-at pos
    (when (and (derived-mode-p 'org-mode)
               (not (org-before-first-heading-p)))
      (org-back-to-heading t)
      (forward-line 1)
      (unless (or (eobp) (org-at-heading-p))
        (let ((start (point))
              (end (or (outline-next-heading) (point-max))))
          (buffer-substring-no-properties start end))))))

(provide 'org-extras)
;;; org-extras.el ends here
