;;; org-extras-test.el --- Tests for org-extras -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ERT test suite covering all 22 public functions and regressions in
;; `org-extras'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'org-agenda)
(require 'org-extras)

;;; Test helpers

(defmacro org-extras-test--with-org-buffer (content &rest body)
  "Create a temporary `org-mode' buffer with CONTENT and run BODY."
  (declare (indent 1))
  `(with-temp-buffer
     (org-mode)
     (insert ,content)
     (goto-char (point-min))
     ,@body))

(defun org-extras-test--date-string (day-offset &optional repeater)
  "Return an active Org date timestamp offset by DAY-OFFSET from today.
When REPEATER is non-nil, include it inside the timestamp."
  (let* ((greg (calendar-gregorian-from-absolute (+ (org-today) day-offset)))
         (time (encode-time 0 0 12 (nth 1 greg) (nth 0 greg) (nth 2 greg))))
    (format-time-string
     (if repeater
         (format "<%%Y-%%m-%%d %%a %s>" repeater)
       "<%Y-%m-%d %a>")
     time)))

(defun org-extras-test--warnings-size ()
  "Return character count of the `*Warnings*' buffer, or 0 if absent."
  (if-let* ((buf (get-buffer "*Warnings*")))
      (with-current-buffer buf (buffer-size))
    0))

;;; Top-level property setting

(ert-deftest org-extras-test-property-set-on-all-top-level-headings ()
  "Set property on top-level headings in temp, narrowed, and odd-level buffers."
  ;; Non-file temp buffer (regression: `org-map-entries' 'file returned nil).
  (org-extras-test--with-org-buffer
      "* One\n** Child\n* Two\n*** Grandchild\n"
    (org-extras-property-set-on-all-top-level-headings "CUSTOM_PROP" "work")
    (goto-char (point-min))
    (should (equal (org-entry-get (point) "CUSTOM_PROP") "work"))
    (re-search-forward "^\\*\\* Child")
    (should-not (org-entry-get (point) "CUSTOM_PROP"))
    (re-search-forward "^\\* Two")
    (should (equal (org-entry-get (point) "CUSTOM_PROP") "work"))
    (re-search-forward "^\\*\\*\\* Grandchild")
    (should-not (org-entry-get (point) "CUSTOM_PROP")))
  ;; Narrowed file-backed buffer: widens, sets all top-level headings, restores narrowing.
  (let ((file (make-temp-file "org-extras-top-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* First\n* Second\nBody\n"))
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (re-search-forward "^\\* Second")
                  (let ((narrow-start (line-beginning-position)))
                    (narrow-to-region narrow-start (point-max))
                    (org-extras-property-set-on-all-top-level-headings "OWNER" "me")
                    (should (buffer-narrowed-p))
                    (should (string-prefix-p "* Second\n" (buffer-string)))
                    (widen)
                    (goto-char (point-min))
                    (should (equal (org-entry-get (point) "OWNER") "me"))
                    (re-search-forward "^\\* Second")
                    (should (equal (org-entry-get (point) "OWNER") "me"))))
              (when (buffer-live-p buf)
                (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))))
      (delete-file file)))
  ;; `org-odd-levels-only' t matches only single-star headings.
  (with-temp-buffer
    (let ((org-odd-levels-only t))
      (org-mode)
      (insert "* One\n** Two\n*** Three\n")
      (org-extras-property-set-on-all-top-level-headings "KEY" "val")
      (goto-char (point-min))
      (should (equal (org-entry-get (point) "KEY") "val"))
      (re-search-forward "^\\*\\* Two")
      (should-not (org-entry-get (point) "KEY"))
      (re-search-forward "^\\*\\*\\* Three")
      (should-not (org-entry-get (point) "KEY"))))
  ;; Headingless buffer does not error.
  (org-extras-test--with-org-buffer "Just preamble text.\n"
    (should-not (org-extras-property-set-on-all-top-level-headings "KEY" "val"))))

;;; Files and archive files

(ert-deftest org-extras-test-files-in-directory ()
  "List regular Org files excluding dotfiles, lockfiles, dirs, and broken links."
  (let ((dir (make-temp-file "org-extras-dir-" t)))
    (unwind-protect
        (let ((a (expand-file-name "a.org" dir))
              (b (expand-file-name "b.org" dir))
              (archive (expand-file-name "a.org_archive" dir))
              (txt (expand-file-name "notes.txt" dir))
              (bak (expand-file-name "a.org.bak" dir))
              (dot (expand-file-name ".hidden.org" dir))
              (lock (expand-file-name ".#a.org" dir))
              (subdir (expand-file-name "sub.org" dir))
              (good-link (expand-file-name "link.org" dir))
              (bad-link (expand-file-name "broken.org" dir)))
          (dolist (f (list a b archive txt bak dot))
            (with-temp-file f (insert "* Heading\n")))
          (make-directory subdir)
          (make-symbolic-link "user@host.1234" lock)
          (make-symbolic-link a good-link)
          (make-symbolic-link (expand-file-name "missing.org" dir) bad-link)
          (should (equal (sort (org-extras-files-in-directory dir) #'string<)
                         (sort (list a b good-link) #'string<)))
          (should (equal (sort (org-extras-files-in-directory dir t) #'string<)
                         (sort (list a archive b good-link) #'string<))))
      (delete-directory dir t))))

(ert-deftest org-extras-test-files-archive-files ()
  "Return existing archive files preserving input order."
  (let ((dir (make-temp-file "org-extras-arch-" t)))
    (unwind-protect
        (let ((a (expand-file-name "a.org" dir))
              (b (expand-file-name "b.org" dir))
              (c (expand-file-name "c.org" dir))
              (a-arch (expand-file-name "a.org_archive" dir))
              (c-arch (expand-file-name "c.org_archive" dir)))
          (dolist (f (list a b c a-arch c-arch))
            (with-temp-file f (insert "")))
          (should (equal (org-extras-files-archive-files (list c b a))
                         (list c-arch a-arch)))
          (should-not (org-extras-files-archive-files nil))
          (should-not (org-extras-files-archive-files (list b))))
      (delete-directory dir t))))

;;; In-buffer options

(ert-deftest org-extras-test-get-inbuffer-option ()
  "Read filetags as unique list and other options as strings without export."
  ;; Single, multi-line, space-separated, and empty filetags.
  (org-extras-test--with-org-buffer
      "#+filetags: :foo:bar:\n#+filetags: :bar:baz:\n#+title: Hello\n#+custom_key: custom val\n"
    (should (equal (org-extras-get-inbuffer-option "filetags")
                   '("foo" "bar" "baz")))
    (should (equal (org-extras-get-inbuffer-option "FILETAGS")
                   '("foo" "bar" "baz")))
    (should (equal (org-extras-get-inbuffer-option "title") "Hello"))
    (should (equal (org-extras-get-inbuffer-option "custom_key") "custom val"))
    (should-not (org-extras-get-inbuffer-option "missing")))
  ;; Space-separated filetags.
  (org-extras-test--with-org-buffer "#+filetags: alpha beta alpha\n"
    (should (equal (org-extras-get-inbuffer-option "filetags")
                   '("alpha" "beta"))))
  ;; Empty filetags vs present-empty non-filetags.
  (org-extras-test--with-org-buffer "#+filetags:\n#+empty_opt:\n"
    (should-not (org-extras-get-inbuffer-option "filetags"))
    (should (equal (org-extras-get-inbuffer-option "empty_opt") "")))
  ;; Multi-line non-filetags skips empty lines when joining.
  (org-extras-test--with-org-buffer "#+title: Foo\n#+title:\n#+title: Bar\n"
    (should (equal (org-extras-get-inbuffer-option "title") "Foo Bar")))
  (org-extras-test--with-org-buffer "#+title: Foo\n#+title:\n"
    (should (equal (org-extras-get-inbuffer-option "title") "Foo")))
  ;; Src-block keywords are ignored.
  (org-extras-test--with-org-buffer
      "#+begin_src org\n#+filetags: :fake:\n#+title: Fake\n#+end_src\n"
    (should-not (org-extras-get-inbuffer-option "filetags"))
    (should-not (org-extras-get-inbuffer-option "title")))
  ;; Non-Org buffer returns nil without warnings.
  (let ((before (org-extras-test--warnings-size)))
    (with-temp-buffer
      (fundamental-mode)
      (insert "#+title: Ignored\n")
      (should-not (org-extras-get-inbuffer-option "title"))
      (should-not (org-extras-inbuffer-option-exists-p "title"))
      (org-extras-set-inbuffer-option "title" "Changed")
      (should (equal (buffer-string) "#+title: Ignored\n")))
    (should (= (org-extras-test--warnings-size) before))))

(ert-deftest org-extras-test-inbuffer-option-exists-p ()
  "Return colon-end for real keywords, ignoring src blocks and affiliated lines."
  (org-extras-test--with-org-buffer
      "#+begin_src org\n#+title: Fake\n#+end_src\n#+title:   Real\n#+empty:\n#+fooxbar: nope\n#+NAME: tbl\n| a | b |\n"
    ;; Skips src block and returns colon-end of real #+title:.
    (let ((pos (org-extras-inbuffer-option-exists-p "title")))
      (should (integerp pos))
      (should (equal (buffer-substring-no-properties (- pos 8) pos) "#+title:")))
    ;; Matches empty keyword with no trailing space.
    (should (integerp (org-extras-inbuffer-option-exists-p "empty")))
    ;; Escapes regex metacharacters.
    (should-not (org-extras-inbuffer-option-exists-p "foo.bar"))
    ;; Ignores affiliated element keyword.
    (should-not (org-extras-inbuffer-option-exists-p "name"))))

(ert-deftest org-extras-test-set-inbuffer-option-update ()
  "Update existing option without kill-ring pollution, removing duplicates."
  (let ((kill-ring '("keep-me")))
    (org-extras-test--with-org-buffer
        "#+filetags:   :a:\n#+title: Doc\n#+FILETAGS: :b:\n#+begin_src org\n#+filetags: :in-src:\n#+end_src\n* Body\n#+filetags: :c:"
      (re-search-forward "^\\* Body")
      (let ((saved-pt (point)))
        (org-extras-set-inbuffer-option "filetags" ":x:y:")
        (should (equal kill-ring '("keep-me")))
        (should (equal (org-extras-get-inbuffer-option "filetags") '("x" "y")))
        (should (equal (buffer-string)
                       "#+filetags: :x:y:\n#+title: Doc\n#+begin_src org\n#+filetags: :in-src:\n#+end_src\n* Body\n"))
        ;; Point stays on the * Body line (adjusted cleanly for earlier deletion).
        (should (string-prefix-p "* Body"
                                 (buffer-substring-no-properties
                                  (line-beginning-position) (line-end-position))))
        (should (<= (point) saved-pt)))
      ;; Setting empty value leaves no trailing space.
      (org-extras-set-inbuffer-option "filetags" "")
      (goto-char (point-min))
      (should (equal (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position))
                     "#+filetags:"))
      (should-not (org-extras-get-inbuffer-option "filetags"))
      ;; Setting non-empty value on empty #+filetags: inserts single space.
      (org-extras-set-inbuffer-option "filetags" ":z:")
      (goto-char (point-min))
      (should (equal (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position))
                     "#+filetags: :z:")))))

(ert-deftest org-extras-test-set-inbuffer-option-insert-and-narrow ()
  "Insert absent option cleanly across drawers, comments, EOF, and narrowing."
  ;; Empty buffer (non-empty and empty values).
  (org-extras-test--with-org-buffer ""
    (org-extras-set-inbuffer-option "title" "Hello")
    (should (equal (buffer-string) "#+title: Hello\n")))
  (org-extras-test--with-org-buffer ""
    (org-extras-set-inbuffer-option "title" "")
    (should (equal (buffer-string) "#+title:\n")))
  ;; File-level :PROPERTIES: drawer at line 1 (with blank line before heading).
  (org-extras-test--with-org-buffer
      ":PROPERTIES:\n:ID: file-1\n:END:\n\n* Heading\n"
    (org-extras-set-inbuffer-option "filetags" ":work:")
    (should (equal (buffer-string)
                   ":PROPERTIES:\n:ID: file-1\n:END:\n#+filetags: :work:\n\n* Heading\n"))
    (should (equal (org-entry-get (point-min) "ID") "file-1")))
  ;; Existing preamble keyword separated from heading by a blank line.
  (org-extras-test--with-org-buffer "#+title: Existing\n\n* Heading\n"
    (org-extras-set-inbuffer-option "filetags" ":work:")
    (should (equal (buffer-string)
                   "#+title: Existing\n#+filetags: :work:\n\n* Heading\n")))
  ;; File-level :PROPERTIES: drawer followed by blank line and preamble keyword.
  (org-extras-test--with-org-buffer
      ":PROPERTIES:\n:ID: file-1b\n:END:\n\n#+title: Existing\n\n* Heading\n"
    (org-extras-set-inbuffer-option "filetags" ":work:")
    (should (equal (buffer-string)
                   ":PROPERTIES:\n:ID: file-1b\n:END:\n\n#+title: Existing\n#+filetags: :work:\n\n* Heading\n"))
    (should (equal (org-entry-get (point-min) "ID") "file-1b")))
  ;; File-level :PROPERTIES: drawer after # comments (valid Org file drawer).
  (org-extras-test--with-org-buffer
      "# -*- mode: org -*-\n# comment\n:PROPERTIES:\n:ID: file-2\n:END:\n* Heading\n"
    (org-extras-set-inbuffer-option "title" "Notes")
    (should (equal (buffer-string)
                   "# -*- mode: org -*-\n# comment\n:PROPERTIES:\n:ID: file-2\n:END:\n#+title: Notes\n* Heading\n"))
    (should (equal (org-entry-get (point-min) "ID") "file-2")))
  ;; Leading blank lines before :PROPERTIES: drawer also insert after :END:.
  (org-extras-test--with-org-buffer
      "\n\n:PROPERTIES:\n:ID: file-2b\n:END:\n* Heading\n"
    (org-extras-set-inbuffer-option "title" "Notes")
    (should (equal (buffer-string)
                   "\n\n:PROPERTIES:\n:ID: file-2b\n:END:\n#+title: Notes\n* Heading\n")))
  ;; EOF without trailing newline after :END: and after #+title:.
  (org-extras-test--with-org-buffer ":PROPERTIES:\n:ID: file-3\n:END:"
    (org-extras-set-inbuffer-option "filetags" ":a:")
    (should (equal (buffer-string)
                   ":PROPERTIES:\n:ID: file-3\n:END:\n#+filetags: :a:\n"))
    (should (equal (org-entry-get (point-min) "ID") "file-3")))
  (org-extras-test--with-org-buffer "#+title: Doc"
    (org-extras-set-inbuffer-option "filetags" ":a:")
    (should (equal (buffer-string) "#+title: Doc\n#+filetags: :a:\n")))
  ;; Affiliated #+NAME: stays attached to its table.
  (org-extras-test--with-org-buffer "#+title: Doc\n#+NAME: tbl\n| a | b |\n"
    (org-extras-set-inbuffer-option "filetags" ":a:")
    (should (equal (buffer-string)
                   "#+title: Doc\n#+filetags: :a:\n#+NAME: tbl\n| a | b |\n")))
  ;; Heading :PROPERTIES: drawer (no file drawer): insert before heading.
  (org-extras-test--with-org-buffer "* Heading\n:PROPERTIES:\n:ID: h1\n:END:\n"
    (org-extras-set-inbuffer-option "title" "Top")
    (should (equal (buffer-string)
                   "#+title: Top\n* Heading\n:PROPERTIES:\n:ID: h1\n:END:\n")))
  ;; Narrowed buffer: get, exists-p, and set agree without duplicating in subtree.
  (org-extras-test--with-org-buffer
      "#+filetags: :old:\n* First\nBody\n* Second\nSub\n"
    (re-search-forward "^\\* Second")
    (narrow-to-region (line-beginning-position) (point-max))
    (should (equal (org-extras-get-inbuffer-option "filetags") '("old")))
    (should (integerp (org-extras-inbuffer-option-exists-p "filetags")))
    (org-extras-set-inbuffer-option "filetags" ":new:")
    (should (equal (buffer-string) "* Second\nSub\n"))
    (widen)
    (should (equal (buffer-string)
                   "#+filetags: :new:\n* First\nBody\n* Second\nSub\n"))))

;;; Properties and tags

(ert-deftest org-extras-test-get-property ()
  "Read local properties without inheritance and treat literal \"nil\" as nil."
  (let ((org-use-property-inheritance t)
        marker)
    (org-extras-test--with-org-buffer
        "* Parent\n:PROPERTIES:\n:PARENT_KEY: pval\n:NILPROP: nil\n:EMPTYPROP:\n:END:\n** Child\n:PROPERTIES:\n:CHILD_KEY: cval\n:END:\n"
      (goto-char (point-min))
      (should (equal (org-extras-get-property (point) "PARENT_KEY") "pval"))
      (should-not (org-extras-get-property (point) "NILPROP"))
      (should (equal (org-extras-get-property (point) "EMPTYPROP") ""))
      (should-not (org-extras-get-property (point) "MISSING"))
      (re-search-forward "^\\*\\* Child")
      (should (equal (org-extras-get-property nil "CHILD_KEY") "cval"))
      ;; Does not inherit even when `org-use-property-inheritance' is t.
      (should-not (org-extras-get-property (point) "PARENT_KEY"))
      (setq marker (point-marker))
      ;; Works with cross-buffer marker.
      (with-temp-buffer
        (should (equal (org-extras-get-property marker "CHILD_KEY") "cval"))))))

(ert-deftest org-extras-test-get-all-tags-in-file ()
  "Collect unique local tags as plain strings in temp, narrowed, and odd buffers."
  (org-extras-test--with-org-buffer
      "#+filetags: :filetag:\n* One :beta:alpha:\n** Child :gamma:alpha:\n* Two\n"
    (let ((tags (org-extras-get-all-tags-in-file)))
      (should (equal tags '("beta" "alpha" "gamma")))
      (dolist (tag tags)
        (should-not (text-properties-at 0 tag)))))
  ;; Narrowed file-backed buffer widens and preserves narrowing.
  (let ((file (make-temp-file "org-extras-tags-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* First :one:\n* Second :two:\n"))
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (re-search-forward "^\\* Second")
                  (let ((start (line-beginning-position)))
                    (narrow-to-region start (point-max))
                    (should (equal (org-extras-get-all-tags-in-file) '("one" "two")))
                    (should (= (point-min) start))))
              (when (buffer-live-p buf)
                (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))))
      (delete-file file)))
  ;; `org-odd-levels-only' t and empty-tags buffer.
  (with-temp-buffer
    (let ((org-odd-levels-only t))
      (org-mode)
      (insert "* One :a:\n*** Three :b:a:\n")
      (should (equal (org-extras-get-all-tags-in-file) '("a" "b")))))
  (org-extras-test--with-org-buffer "* Plain\n** Also plain\n"
    (should-not (org-extras-get-all-tags-in-file))))

;;; Created timestamp and daily headings

(ert-deftest org-extras-test-set-created ()
  "Set the Created property from explicit TIME or current time."
  (let ((fixed (encode-time 0 45 9 15 6 2026)))
    (org-extras-test--with-org-buffer "* Entry\n"
      (org-extras-set-created fixed)
      (should (equal (org-entry-get (point) "Created")
                     (format-time-string "[%F %a %H:%M]" fixed)))))
  (org-extras-test--with-org-buffer "* Entry\n"
    (org-extras-set-created)
    (should (string-match-p
             "\\`\\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+ [0-9]\\{2\\}:[0-9]\\{2\\}\\]\\'"
             (org-entry-get (point) "Created")))))

(ert-deftest org-extras-test-heading-for-today ()
  "Format, insert, and locate today's heading across buffer contexts."
  (let ((fixed (encode-time 0 30 14 15 6 2026)))
    (should (equal (org-extras-heading-text-for-today nil fixed)
                   (format-time-string "[%F %a]" fixed)))
    (should (equal (org-extras-heading-text-for-today t fixed)
                   (format-time-string "[%F %a %H:%M]" fixed))))
  ;; Empty buffer (top nil and t).
  (dolist (top '(nil t))
    (org-extras-test--with-org-buffer ""
      (org-extras-insert-heading-for-today top)
      (goto-char (point-min))
      (should (string-prefix-p (concat "* " (org-extras-heading-text-for-today))
                               (buffer-string)))
      (should (org-entry-get (point) "Created"))))
  ;; Preamble before existing heading.
  (org-extras-test--with-org-buffer "#+title: Log\n\n* Older\n"
    (org-extras-insert-heading-for-today t)
    (should (markerp (org-extras-heading-marker-for-today))))
  ;; Mid-body insertion does not split lines; top=t creates level-1, top=nil creates level-2.
  (org-extras-test--with-org-buffer "* Parent\n** Child\nSome body text\n"
    (search-forward "Some ")
    (org-extras-insert-heading-for-today nil)
    (should (string-match-p "Some body text\n\\*\\* \\[" (buffer-string)))
    (should-not (string-match-p "Some \n" (buffer-string))))
  (org-extras-test--with-org-buffer "* Parent\n** Child\nSome body text\n"
    (search-forward "Some ")
    (org-extras-insert-heading-for-today t t)
    (should (string-match-p
             "Some body text\n\\* \\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+ [0-9]\\{2\\}:[0-9]\\{2\\}\\]"
             (buffer-string))))
  ;; Interactive C-u prefix arg sets TOP to non-nil.
  (org-extras-test--with-org-buffer "* Parent\n** Child\nBody\n"
    (search-forward "Body")
    (let ((current-prefix-arg '(4)))
      (call-interactively #'org-extras-insert-heading-for-today))
    (should (string-match-p "Body\n\\* \\[" (buffer-string))))
  ;; `org-extras-heading-marker-for-today' finds tagged headings and works when narrowed.
  (org-extras-test--with-org-buffer
      (format "* %s :journal:\nBody\n* Other\n" (org-extras-heading-text-for-today))
    (re-search-forward "^\\* Other")
    (narrow-to-region (line-beginning-position) (point-max))
    (let ((m (org-extras-heading-marker-for-today)))
      (should (markerp m))
      (should (= (marker-position m) 1))))
  (org-extras-test--with-org-buffer "* [1999-01-01 Fri]\n"
    (should-not (org-extras-heading-marker-for-today))))

;;; Repeating SCHEDULED predicates

(ert-deftest org-extras-test-scheduled-to-repeat-predicates ()
  "Classify valid repeaters and reject zero, uppercase, and DEADLINE-only ones."
  (let ((cases
         '(("<2026-12-20 Sun +1d>"               t   t   nil)
           ("<2026-12-20 Sun ++1d>"              t   t   nil)
           ("<2026-12-20 Sun .+1d>"              t   t   nil)
           ("<2026-12-20 Sun .+1d/3d>"           t   t   nil)
           ("<2026-12-20 Sun +01d>"              t   t   nil)
           ("<2026-12-20 Sun 09:00-10:00 +1d>"   t   t   nil)
           ("<2026-12-20 Sun +1d -2d>"           t   t   nil)
           ("<2026-12-20 Sun +1w>"               t   nil t)
           ("<2026-12-20 Sun ++1w/2w>"           t   nil t)
           ("<2026-12-20 Sun .+1w>"              t   nil t)
           ("<2026-12-20 Sun +2d>"               t   nil nil)
           ("<2026-12-20 Sun +1m>"               t   nil nil)
           ("<2026-12-20 Sun +1h>"               t   nil nil)
           ("<2026-12-20 Sun +0d>"               nil nil nil)
           ("<2026-12-20 Sun ++00d>"             nil nil nil)
           ("<2026-12-20 Sun .+0w>"              nil nil nil)
           ("<2026-12-20 Sun +1D>"               nil nil nil)
           ("<2026-12-20 Sun +1W>"               nil nil nil)
           ("<2026-12-20 Sun>"                   nil nil nil))))
    (dolist (case cases)
      (pcase-let ((`(,ts ,rep ,daily ,weekly) case))
        (org-extras-test--with-org-buffer
            (format "* TODO Task\nSCHEDULED: %s\n" ts)
          (should (eq (not (null (org-extras-scheduled-to-repeat-p))) rep))
          (should (eq (not (null (org-extras-scheduled-to-repeat-daily-p))) daily))
          (should (eq (not (null (org-extras-scheduled-to-repeat-weekly-p))) weekly))))))
  ;; Unscheduled and DEADLINE-only repeating headings return nil; cross-buffer marker works.
  (org-extras-test--with-org-buffer
      "* TODO Unscheduled\n* TODO Deadline only\nDEADLINE: <2026-12-20 Sun +1d>\n* TODO Scheduled daily\nSCHEDULED: <2026-12-20 Sun +1d>\n"
    (should-not (org-extras-scheduled-to-repeat-p (point)))
    (re-search-forward "^\\* TODO Deadline only")
    (should-not (org-extras-scheduled-to-repeat-p (point)))
    (re-search-forward "^\\* TODO Scheduled daily")
    (let ((m (point-marker)))
      (with-temp-buffer
        (should (org-extras-scheduled-to-repeat-p m))
        (should (org-extras-scheduled-to-repeat-daily-p m))
        (should-not (org-extras-scheduled-to-repeat-weekly-p m))))))

;;; Scheduled past / future predicates

(ert-deftest org-extras-test-scheduled-in-past-and-future-p ()
  "Handle unscheduled headings, date-only today, and timed timestamps."
  (let* ((now (encode-time 0 30 14 15 6 2026))
         (today-abs (time-to-days now)))
    (cl-letf (((symbol-function 'current-time) (lambda () now))
              ((symbol-function 'org-today) (lambda () today-abs)))
      (org-extras-test--with-org-buffer
          (concat "* TODO Unscheduled\n"
                  "* TODO Yesterday\nSCHEDULED: <2026-06-14 Sun>\n"
                  "* TODO Today date-only\nSCHEDULED: <2026-06-15 Mon>\n"
                  "* TODO Tomorrow\nSCHEDULED: <2026-06-16 Tue>\n"
                  "* TODO Today morning\nSCHEDULED: <2026-06-15 Mon 09:00>\n"
                  "* TODO Today evening\nSCHEDULED: <2026-06-15 Mon 18:00>\n")
        ;; Unscheduled is neither past nor future (regression: future-p returned t).
        (should-not (org-extras-scheduled-in-past-p))
        (should-not (org-extras-scheduled-in-future-p))
        (re-search-forward "^\\* TODO Yesterday")
        (should (org-extras-scheduled-in-past-p))
        (should-not (org-extras-scheduled-in-future-p))
        ;; Date-only today is neither past nor future.
        (re-search-forward "^\\* TODO Today date-only")
        (should-not (org-extras-scheduled-in-past-p))
        (should-not (org-extras-scheduled-in-future-p))
        (re-search-forward "^\\* TODO Tomorrow")
        (should-not (org-extras-scheduled-in-past-p))
        (should (org-extras-scheduled-in-future-p))
        ;; Timed timestamps compare against exact current-time.
        (re-search-forward "^\\* TODO Today morning")
        (should (org-extras-scheduled-in-past-p))
        (should-not (org-extras-scheduled-in-future-p))
        (re-search-forward "^\\* TODO Today evening")
        (let ((m (point-marker)))
          (with-temp-buffer
            (should-not (org-extras-scheduled-in-past-p m))
            (should (org-extras-scheduled-in-future-p m))))))))

;;; Rescheduling overdue repeating tasks

(ert-deftest org-extras-test-reschedule-overdue-todo ()
  "Reschedule overdue repeaters without log spam, hangs, or unintended mutations."
  ;; Plain +1d overdue by 3 days stops on today (date-only today is not overdue),
  ;; with zero :LOGBOOK: spam even under `org-log-repeat' t and 'note.
  (dolist (repeat-log '(t note))
    (with-temp-buffer
      (let ((org-todo-keywords '((sequence "TODO(t)" "|" "DONE(d)" "RESCHEDULE(r)")))
            (org-log-done 'time)
            (org-log-repeat repeat-log))
        (org-mode)
        (insert (format "* TODO Daily\nSCHEDULED: %s\n"
                        (org-extras-test--date-string -3 "+1d")))
        (goto-char (point-min))
        (org-extras-reschedule-overdue-todo)
        (should (equal (org-get-todo-state) "TODO"))
        (should (equal (org-entry-get (point) "SCHEDULED")
                       (org-extras-test--date-string 0 "+1d")))
        (should-not (string-match-p "State " (buffer-string)))
        (should-not org-log-setup))))
  ;; ++1d overdue by 30 days (> 10 intervals) succeeds without y-or-n-p hang.
  (let ((forwarded nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt) (setq forwarded prompt) nil)))
      (with-temp-buffer
        (let ((org-todo-keywords '((sequence "TODO(t)" "|" "DONE(d)" "RESCHEDULE(r)"))))
          (org-mode)
          (insert (format "* TODO Long overdue\nSCHEDULED: %s\n"
                          (org-extras-test--date-string -30 "++1d")))
          (goto-char (point-min))
          (org-extras-reschedule-overdue-todo)
          (should-not forwarded)
          (should-not (org-extras-scheduled-in-past-p))
          (should (equal (org-get-todo-state) "TODO"))))))
  ;; .+1d overdue by 5 days advances from body-line cross-buffer marker.
  (org-extras-test--with-org-buffer
      (format "* TODO Habit\nSCHEDULED: %s\nBody line\n"
              (org-extras-test--date-string -5 ".+1d"))
    (search-forward "Body")
    (let ((m (point-marker)))
      (with-temp-buffer
        (org-extras-reschedule-overdue-todo m))
      (should-not (org-extras-scheduled-in-past-p (point-min)))
      (should (equal (org-get-todo-state) "TODO"))))
  ;; Date-only today (+1d and ++1d) is NOT pushed to tomorrow.
  (dolist (rep '("+1d" "++1d"))
    (let ((initial (format "* TODO Today\nSCHEDULED: %s\n"
                           (org-extras-test--date-string 0 rep))))
      (org-extras-test--with-org-buffer initial
        (org-extras-reschedule-overdue-todo)
        (should (equal (buffer-string) initial)))))
  ;; Timed overdue (+1h, 2h ago) advances past now; timed future (+1h, +2h) is unchanged.
  (let* ((past-ts (format-time-string "<%Y-%m-%d %a %H:%M +1h>"
                                      (time-subtract (current-time) (seconds-to-time 7200))))
         (future-ts (format-time-string "<%Y-%m-%d %a %H:%M +1h>"
                                        (time-add (current-time) (seconds-to-time 7200)))))
    (org-extras-test--with-org-buffer
        (format "* TODO Past timed\nSCHEDULED: %s\n" past-ts)
      (org-extras-reschedule-overdue-todo)
      (should-not (org-extras-scheduled-in-past-p)))
    (let ((initial (format "* TODO Future timed\nSCHEDULED: %s\n" future-ts)))
      (org-extras-test--with-org-buffer initial
        (org-extras-reschedule-overdue-todo)
        (should (equal (buffer-string) initial))))))

(ert-deftest org-extras-test-reschedule-guards-and-fallbacks ()
  "Leave DONE, DEADLINE-only, and invalid repeaters untouched; enforce guards."
  ;; Already-DONE, DEADLINE-only (with and without SCHEDULED), +0d, and +1D stay untouched.
  (let ((past (org-extras-test--date-string -3))
        (past-rep (org-extras-test--date-string -3 "+1d")))
    (dolist (content
             (list (format "* DONE Finished\nSCHEDULED: %s\n" past-rep)
                   (format "* TODO Deadline only\nDEADLINE: %s\n" past-rep)
                   (format "* TODO Mixed\nSCHEDULED: %s DEADLINE: %s\n" past past-rep)
                   (format "* TODO Zero\nSCHEDULED: %s\n" (org-extras-test--date-string -3 "+0d"))
                   (format "* TODO Upper\nSCHEDULED: %s\n" (org-extras-test--date-string -3 "+1D"))))
      (org-extras-test--with-org-buffer content
        (org-extras-reschedule-overdue-todo)
        (should (equal (buffer-string) content)))))
  ;; Second TODO sequence ([ ]) and non-TODO repeating headings reschedule cleanly.
  (with-temp-buffer
    (let ((org-todo-keywords '((sequence "TODO(t)" "|" "DONE(d)" "RESCHEDULE(r)")
                               (sequence "[ ](T)" "|" "[X](D)"))))
      (org-mode)
      (insert (format "* [ ] Box\nSCHEDULED: %s\n* Plain\nSCHEDULED: %s\n"
                      (org-extras-test--date-string -2 "+1d")
                      (org-extras-test--date-string -2 "+1d")))
      (goto-char (point-min))
      (org-extras-reschedule-overdue-todo)
      (should (equal (org-get-todo-state) "[ ]"))
      (should-not (org-extras-scheduled-in-past-p))
      (re-search-forward "^\\* Plain")
      (org-extras-reschedule-overdue-todo)
      (should-not (org-get-todo-state))
      (should-not (org-extras-scheduled-in-past-p))))
  ;; Fallback when RESCHEDULE absent from `org-done-keywords', or custom var is nil.
  (dolist (custom-state '("RESCHEDULE" nil))
    (let ((org-extras-reschedule-todo-state custom-state))
      (org-extras-test--with-org-buffer
          (format "* TODO Stock\nSCHEDULED: %s\n" (org-extras-test--date-string -2 "+1d"))
        (org-extras-reschedule-overdue-todo)
        (should-not (org-extras-scheduled-in-past-p)))))
  ;; Error cleanly when `org-done-keywords' is nil.
  (org-extras-test--with-org-buffer
      (format "* TODO No done\nSCHEDULED: %s\n" (org-extras-test--date-string -2 "+1d"))
    (let ((org-done-keywords nil))
      (should-error (org-extras-reschedule-overdue-todo) :type 'user-error)))
  ;; Progress guard catches non-advancing `org-todo'.
  (org-extras-test--with-org-buffer
      (format "* TODO Stuck\nSCHEDULED: %s\n" (org-extras-test--date-string -2 "+1d"))
    (cl-letf (((symbol-function 'org-todo) (lambda (&rest _) nil)))
      (should-error (org-extras-reschedule-overdue-todo))))
  ;; Unrelated y-or-n-p prompts are forwarded rather than swallowed.
  (let ((forwarded nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt) (setq forwarded prompt) t))
              ((symbol-function 'org-todo)
               (lambda (&rest _)
                 (y-or-n-p "Unrelated question? ")
                 (let ((inhibit-message t))
                   (org-schedule nil (org-extras-test--date-string 1))))))
      (org-extras-test--with-org-buffer
          (format "* TODO Forward\nSCHEDULED: %s\n" (org-extras-test--date-string -2 "+1d"))
        (org-extras-reschedule-overdue-todo)
        (should (equal forwarded "Unrelated question? ")))))
  ;; Iteration cap catches unbounded stepping.
  (org-extras-test--with-org-buffer
      "* TODO Ancient\nSCHEDULED: <1970-01-01 Thu 00:00 +1h>\n"
    (let ((step 0)
          (inhibit-message t))
      (cl-letf (((symbol-function 'org-todo)
                 (lambda (&rest _)
                   (setq step (1+ step))
                   (org-schedule nil (format-time-string
                                      "%Y-%m-%d %H:%M"
                                      (time-add (encode-time 0 0 0 1 1 1970)
                                                (seconds-to-time (* 3600 step))))))))
        (should-error (org-extras-reschedule-overdue-todo))))))

(ert-deftest org-extras-test-reschedule-overdue-todo-agenda ()
  "Delegate agenda markers, refresh only interactively, and error without marker."
  (should (commandp #'org-extras-reschedule-overdue-todo-agenda))
  (let ((redo-count 0)
        (target-buf (generate-new-buffer " *org-extras-agenda-target*")))
    (unwind-protect
        (let (m1 m2)
          (with-current-buffer target-buf
            (org-mode)
            (insert (format "* TODO One\nSCHEDULED: %s\n* TODO Two\nSCHEDULED: %s\n"
                            (org-extras-test--date-string -2 "+1d")
                            (org-extras-test--date-string -2 "+1d")))
            (goto-char (point-min))
            (setq m1 (point-marker))
            (re-search-forward "^\\* TODO Two")
            (setq m2 (point-marker)))
          (cl-letf (((symbol-function 'org-agenda-redo)
                     (lambda (&optional _) (setq redo-count (1+ redo-count))))
                    ((symbol-function 'org-agenda-error)
                     (lambda () (user-error "Agenda marker missing"))))
            (with-temp-buffer
              ;; Line 1: 'org-marker (non-interactive call -> no redo).
              (insert (propertize "  Line 1\n" 'org-marker m1))
              ;; Line 2: 'org-hd-marker fallback (interactive call -> redo once).
              (insert (propertize "  Line 2\n" 'org-hd-marker m2))
              ;; Line 3: no marker -> `org-agenda-error'.
              (insert "  Line 3\n")
              (goto-char (point-min))
              (org-extras-reschedule-overdue-todo-agenda)
              (should (= redo-count 0))
              (should-not (org-extras-scheduled-in-past-p m1))
              (forward-line 1)
              (call-interactively #'org-extras-reschedule-overdue-todo-agenda)
              (should (= redo-count 1))
              (should-not (org-extras-scheduled-in-past-p m2))
              (forward-line 1)
              (should-error (org-extras-reschedule-overdue-todo-agenda)
                            :type 'user-error))))
      (when (buffer-live-p target-buf)
        (kill-buffer target-buf)))))

;;; Links

(ert-deftest org-extras-test-link-description-at-point ()
  "Return description strictly inside links with descriptions, else nil."
  (org-extras-test--with-org-buffer
      "See [[https://a.com][foo *bold* bar]] and [[https://b.com]] https://c.com <https://d.com>\n[[https://e.com][eol]]\n"
    ;; Plain text before link.
    (goto-char (point-min))
    (should-not (org-extras-link-description-at-point))
    ;; Opening `[', inside nested markup `*bold*', and closing `]'.
    (search-forward "[[https://a.com]")
    (goto-char (match-beginning 0))
    (should (equal (org-extras-link-description-at-point) "foo *bold* bar"))
    (search-forward "bold")
    (backward-char 2)
    (should (equal (org-extras-link-description-at-point) "foo *bold* bar"))
    (search-forward "]]")
    (backward-char 1)
    (should (equal (org-extras-link-description-at-point) "foo *bold* bar"))
    ;; Space immediately after `]]' is outside link.
    (forward-char 1)
    (should-not (org-extras-link-description-at-point))
    ;; Bare link, plain URL, and angle link return nil without crashing.
    (search-forward "b.com")
    (should-not (org-extras-link-description-at-point))
    (search-forward "c.com")
    (should-not (org-extras-link-description-at-point))
    (search-forward "d.com")
    (should-not (org-extras-link-description-at-point))
    ;; EOL `\n' immediately after `]]' is outside link.
    (search-forward "[eol]]")
    (should (eq (char-after) ?\n))
    (should-not (org-extras-link-description-at-point)))
  ;; Empty Org buffer and non-Org buffer return nil with zero warnings.
  (org-extras-test--with-org-buffer ""
    (should-not (org-extras-link-description-at-point)))
  (let ((before (org-extras-test--warnings-size)))
    (with-temp-buffer
      (fundamental-mode)
      (insert "[[https://a.com][desc]]")
      (goto-char 5)
      (should-not (org-extras-link-description-at-point)))
    (should (= (org-extras-test--warnings-size) before))))

;;; Priorities

(ert-deftest org-extras-test-get-priority ()
  "Return bare explicit priority cookies and nil when unset."
  ;; Doom-style 0-4 numeric priorities.
  (with-temp-buffer
    (let ((org-priority-highest ?0)
          (org-priority-lowest ?4)
          (org-priority-default ?2)
          (org-todo-keywords '((sequence "TODO(t)" "|" "DONE(d)")
                               (sequence "[ ](T)" "|" "[X](D)"))))
      (org-mode)
      (insert (concat "Preamble text\n"
                      "* TODO [#0] Zero\nBody line\n"
                      "* TODO [#1] One\n"
                      "* TODO Unset\n"
                      "* TODO Body [#1] cookie\n"
                      "* [ ] [#3] Checkbox\n"
                      "* [#4] No todo\n"))
      ;; Preamble returns nil.
      (goto-char (point-min))
      (should-not (org-extras-get-priority))
      ;; Explicit [#0] returns bare "0" (both on heading and on body line).
      (re-search-forward "^\\* TODO \\[#0\\]")
      (should (equal (org-extras-get-priority) "0"))
      (forward-line 1)
      (should (equal (org-extras-get-priority) "0"))
      ;; Folded heading still resolves priority.
      (org-back-to-heading t)
      (org-fold-hide-subtree)
      (should (equal (org-extras-get-priority) "0"))
      ;; [#1] returns bare "1", never "[#1]".
      (re-search-forward "^\\* TODO \\[#1\\]")
      (should (equal (org-extras-get-priority) "1"))
      ;; Unset returns nil, never default "2".
      (re-search-forward "^\\* TODO Unset")
      (should-not (org-extras-get-priority))
      ;; [#1] in headline body returns nil.
      (re-search-forward "^\\* TODO Body")
      (should-not (org-extras-get-priority))
      ;; Checkbox keyword and no-TODO heading.
      (re-search-forward "^\\* \\[ \\]")
      (should (equal (org-extras-get-priority) "3"))
      (re-search-forward "^\\* \\[#4\\]")
      (should (equal (org-extras-get-priority) "4"))))
  ;; Stock alphabetic priorities and multi-digit priorities.
  (org-extras-test--with-org-buffer "* TODO [#A] Alpha\n* TODO Plain\n"
    (should (equal (org-extras-get-priority) "A"))
    (re-search-forward "^\\* TODO Plain")
    (should-not (org-extras-get-priority)))
  (with-temp-buffer
    (let ((org-priority-highest 1)
          (org-priority-lowest 64)
          (org-priority-default 10))
      (org-mode)
      (insert "* TODO [#12] Twelve\n* TODO Unset\n")
      (goto-char (point-min))
      (should (equal (org-extras-get-priority) "12"))
      (re-search-forward "^\\* TODO Unset")
      (should-not (org-extras-get-priority))))
  ;; Non-Org buffer with nil returns nil; cross-buffer marker into narrowed buffer works.
  (with-temp-buffer
    (fundamental-mode)
    (insert "* TODO [#A] Not org\n")
    (goto-char (point-min))
    (should-not (org-extras-get-priority)))
  (let (marker)
    (org-extras-test--with-org-buffer "* TODO [#A] First\n* TODO [#B] Second\n"
      (setq marker (point-marker))
      (re-search-forward "^\\* TODO \\[#B\\]")
      (let ((start (line-beginning-position)))
        (narrow-to-region start (point-max))
        (with-temp-buffer
          (should (equal (org-extras-get-priority marker) "A")))
        (should (= (point-min) start))))))

;;; Content under heading

(ert-deftest org-extras-test-get-content-under-heading ()
  "Extract immediate heading content without swallowing consecutive headings."
  (should-not (commandp #'org-extras-get-content-under-heading))
  ;; Consecutive empty heading returns nil instead of swallowing * B.
  (org-extras-test--with-org-buffer
      "Preamble\n* A\n* B\nBody of B\n** Child\nChild body\n* Drawer\n:PROPERTIES:\n:ID: 1\n:END:\n* EOF-body\nFinal line"
    ;; Preamble returns nil.
    (should-not (org-extras-get-content-under-heading))
    ;; Empty * A followed immediately by * B returns nil.
    (re-search-forward "^\\* A")
    (should-not (org-extras-get-content-under-heading))
    ;; * B stops before ** Child.
    (re-search-forward "^\\* B")
    (should (equal (org-extras-get-content-under-heading) "Body of B\n"))
    ;; Point on body line and cross-buffer marker both resolve * B.
    (forward-line 1)
    (let ((m (point-marker)))
      (should (equal (org-extras-get-content-under-heading) "Body of B\n"))
      (with-temp-buffer
        (should (equal (org-extras-get-content-under-heading m) "Body of B\n"))))
    ;; Drawer-only heading returns its drawer text.
    (re-search-forward "^\\* Drawer")
    (should (equal (org-extras-get-content-under-heading)
                   ":PROPERTIES:\n:ID: 1\n:END:\n"))
    ;; Body at EOF without trailing newline.
    (re-search-forward "^\\* EOF-body")
    (should (equal (org-extras-get-content-under-heading) "Final line")))
  ;; Folded heading with body and folded child, and folded empty heading.
  (org-extras-test--with-org-buffer "* A\nIntro\n** Child\nSub\n* Empty\n** Child2\n"
    (org-fold-hide-subtree)
    (should (equal (org-extras-get-content-under-heading) "Intro\n"))
    (re-search-forward "^\\* Empty")
    (org-fold-hide-subtree)
    (should-not (org-extras-get-content-under-heading)))
  ;; Heading at EOF with and without trailing newline, plus non-Org buffer.
  (org-extras-test--with-org-buffer "* Alone"
    (should-not (org-extras-get-content-under-heading)))
  (org-extras-test--with-org-buffer "* Alone\n"
    (should-not (org-extras-get-content-under-heading)))
  (with-temp-buffer
    (fundamental-mode)
    (insert "* Not org\nBody\n")
    (goto-char (point-min))
    (should-not (org-extras-get-content-under-heading))))

(provide 'org-extras-test)
;;; org-extras-test.el ends here
