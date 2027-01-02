;;; org-relay-org-test.el --- ERT tests for org-relay Org adapter and locators -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: outlines, calendar, comm
;; URL: https://github.com/cashpw/org-relay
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

;; Literate ERT test suite for `org-relay-org' (heading reader,
;; non-interactive patcher, syntax sanitizers, target insertion,
;; remote-delete policies, buffer lifecycle, `org-relay-locator-files')
;; and `org-relay-org-mem' (offline `cl-letf' mocks).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-agenda)
(require 'org-clock)
(require 'org-id)
(require 'org-relay-backend)
(require 'org-relay-model)
(require 'org-relay-org)
(require 'org-relay-org-mem)
(require 'org-relay-test-helpers)

(defvar org-relay-cursor-file)
(defvar org-mem--truename<>metadata)
(defvar org-mem-post-full-scan-functions)
(defvar org-mem-post-targeted-scan-functions)

;;; Local helpers

(defun org-relay-org-test--source (&optional name target)
  "Build a test `org-relay-source' with NAME and TARGET."
  (org-relay-source-create
   :name (or name 'vikunja)
   :backend (org-relay-test-fake-backend-create)
   :target target))

(defun org-relay-org-test--hit-key (hit)
  "Normalize locator HIT to `(FILE . ID)' for order-independent comparison."
  (cons (plist-get hit :file) (plist-get hit :id)))

(defun org-relay-org-test--call-with-org-mem (nodes fn &optional await-fn)
  "Run zero-arg FN with mocked `org-mem' functions backed by plist NODES.
Each node is a plist with `:file', `:id', `:level', `:pos', and `:props'.
Optional AWAIT-FN overrides `org-mem-await' (defaults to returning t).
Installs a tripwire on broken `org-mem-file-by-id'."
  (cl-letf (((symbol-function 'org-mem-await)
             (or await-fn (lambda (_msg _secs) t)))
            ((symbol-function 'org-mem-all-id-nodes)
             (lambda () nodes))
            ((symbol-function 'org-mem-entry-by-id)
             (lambda (id)
               (cl-find-if (lambda (n) (equal (plist-get n :id) id)) nodes)))
            ((symbol-function 'org-mem-entry-file)
             (lambda (n) (plist-get n :file)))
            ((symbol-function 'org-mem-entry-id)
             (lambda (n) (plist-get n :id)))
            ((symbol-function 'org-mem-entry-level)
             (lambda (n) (plist-get n :level)))
            ((symbol-function 'org-mem-entry-pos)
             (lambda (n) (plist-get n :pos)))
            ((symbol-function 'org-mem-entry-property)
             (lambda (prop n)
               (cdr (assoc-string prop (plist-get n :props) t))))
            ((symbol-function 'org-mem-file-by-id)
             (lambda (&rest _)
               (error "Forbidden call to broken `org-mem-file-by-id'"))))
    (funcall fn)))

;;; Section 1: Heading reader

(ert-deftest org-relay-org-read-level1-and-nested-local-only ()
  "Reader extracts non-inherited tags/props, raw priorities, and clean body."
  (let ((doc (concat
              "#+filetags: :filetag:\n"
              "#+PROPERTY: FILE_PROP from-file\n"
              "#+CATEGORY: FileCat\n"
              (org-relay-test-org-heading
               :level 1 :todo "TODO" :priority 0 :title "Top task"
               :tags '("toponly")
               :scheduled "<2026-12-20 Sun ++2w -3d>"
               :deadline "<2026-12-25 Fri +1m>"
               :props '(("ID" . "id-top") ("CUSTOM_A" . "alpha"))
               :logbook "CLOCK: [2026-12-18 Fri 09:00]--[2026-12-18 Fri 09:30] =>  0:30"
               :drawers '(("NOTES" . "Private drawer note"))
               :body "Top line 1\nTop line 2")
              "* Work :parenttag:\n"
              ":PROPERTIES:\n:PARENT_PROP: inherited\n:CATEGORY: WorkCat\n:END:\n"
              "** Backend\n"
              (org-relay-test-org-heading
               :level 3 :todo "INPROGRESS" :priority 4 :title "Ship *API*"
               :tags '("backend" "urgent")
               :scheduled "<2026-12-21 Mon>--<2026-12-29 Tue>"
               :props '(("ID" . "id-api") ("OWNER" . "cash"))
               :logbook "- State \"INPROGRESS\" from \"TODO\" [2026-12-19 Sat 10:00]"
               :drawers '(("EXTRA" . "Ignored drawer"))
               :body "API body line."
               :subheadings '("**** Child heading\nChild body text."))
              (org-relay-test-org-heading
               :level 1 :title "Plain no priority"
               :props '(("ID" . "id-plain") ("CATEGORY" . "ExplicitCat")))
              (org-relay-test-org-heading
               :level 1 :todo "TODO" :priority ?B :title "Letter priority"))))
    (org-relay-test-with-org-buffer doc
      ;; 1. Level-1 numeric priority 0 heading (must not default or inherit).
      (goto-char (point-min))
      (re-search-forward "^\\* TODO \\[#0\\]")
      (let ((e1 (org-relay-org--read-entry-at-point)))
        (should (equal e1
                       (org-relay-entry-create
                        :file nil
                        :outline-path nil
                        :title "Top task"
                        :todo "TODO"
                        :priority 0
                        :tags '("toponly")
                        :scheduled "<2026-12-20 Sun ++2w -3d>"
                        :deadline "<2026-12-25 Fri +1m>"
                        :properties '(("ID" . "id-top") ("CUSTOM_A" . "alpha"))
                        :body "Top line 1\nTop line 2")))
        ;; Verify stripped text properties on strings.
        (should-not (text-properties-at 0 (org-relay-entry-title e1)))
        (should-not (text-properties-at 0 (org-relay-entry-body e1))))
      ;; 2. Level-3 heading with ancestor tags/properties/category and child heading.
      (re-search-forward "^\\*\\*\\* INPROGRESS")
      (let ((e2 (org-relay-org--read-entry-at-point)))
        (should (equal e2
                       (org-relay-entry-create
                        :file nil
                        :outline-path '("Work" "Backend")
                        :title "Ship *API*"
                        :todo "INPROGRESS"
                        :priority 4
                        :tags '("backend" "urgent")
                        :scheduled "<2026-12-21 Mon>--<2026-12-29 Tue>"
                        :deadline nil
                        :properties '(("ID" . "id-api") ("OWNER" . "cash"))
                        :body "API body line."))))
      ;; 3. Absent priority stays nil (never defaulted to org-priority-default=2),
      ;;    while explicit :CATEGORY: in drawer IS returned.
      (re-search-forward "^\\* Plain no priority")
      (let ((e3 (org-relay-org--read-entry-at-point)))
        (should (equal e3
                       (org-relay-entry-create
                        :file nil
                        :outline-path nil
                        :title "Plain no priority"
                        :todo nil
                        :priority nil
                        :tags nil
                        :scheduled nil
                        :deadline nil
                        :properties '(("ID" . "id-plain")
                                      ("CATEGORY" . "ExplicitCat"))
                        :body nil))))
      ;; 4. Letter priority ?B returns 66.
      (re-search-forward "^\\* TODO \\[#B\\]")
      (let ((e4 (org-relay-org--read-entry-at-point)))
        (should (equal (org-relay-entry-priority e4) ?B))
        (should (equal (org-relay-entry-title e4) "Letter priority"))))))

;;; Section 2: Trap #1 — verbatim planning line patching

(ert-deftest org-relay-org-patch-preserves-repeaters-ranges-warnings-and-closed ()
  "Patching planning tokens preserves repeaters, warnings, ranges, and CLOSED."
  (let ((heading (org-relay-test-org-heading
                  :todo "TODO" :priority 2 :title "Pay rent"
                  :scheduled "<2026-12-20 Sun ++2w -3d>"
                  :deadline "<2026-12-25 Fri +1m>"
                  :closed "[2026-12-19 Sat 09:15]"
                  :props '(("ID" . "id-rent")))))
    (org-relay-test-with-org-buffer heading
      ;; Update SCHEDULED with repeater + warning verbatim.
      (org-relay-org--apply-patch-at-point
       '(:scheduled "<2026-12-29 Tue ++2w -3d>"))
      (should (org-relay-test-heading-p :point
                :scheduled "<2026-12-29 Tue ++2w -3d>"
                :deadline "<2026-12-25 Fri +1m>"
                :closed "[2026-12-19 Sat 09:15]"))
      ;; Update SCHEDULED to multi-day range.
      (org-relay-org--apply-patch-at-point
       '(:scheduled "<2026-12-21 Mon>--<2026-12-29 Tue>"))
      (should (org-relay-test-heading-p :point
                :scheduled "<2026-12-21 Mon>--<2026-12-29 Tue>"
                :deadline "<2026-12-25 Fri +1m>"
                :closed "[2026-12-19 Sat 09:15]"))
      ;; Update SCHEDULED to same-day timed range and DEADLINE with repeater.
      (org-relay-org--apply-patch-at-point
       '(:scheduled "<2026-12-28 Mon 09:15-11:45>"
         :deadline "<2027-01-05 Tue +1m -2d>"))
      (should (org-relay-test-heading-p :point
                :scheduled "<2026-12-28 Mon 09:15-11:45>"
                :deadline "<2027-01-05 Tue +1m -2d>"
                :closed "[2026-12-19 Sat 09:15]"))
      ;; Clearing SCHEDULED removes only SCHEDULED, preserving DEADLINE + CLOSED.
      (org-relay-org--apply-patch-at-point '(:scheduled nil))
      (should (org-relay-test-heading-p :point
                :scheduled nil
                :deadline "<2027-01-05 Tue +1m -2d>"
                :closed "[2026-12-19 Sat 09:15]"))
      ;; Clearing DEADLINE removes only DEADLINE, preserving CLOSED.
      (org-relay-org--apply-patch-at-point '(:deadline nil))
      (should (org-relay-test-heading-p :point
                :scheduled nil
                :deadline nil
                :closed "[2026-12-19 Sat 09:15]"))
      ;; Re-adding DEADLINE onto existing CLOSED planning line preserves CLOSED.
      (org-relay-org--apply-patch-at-point
       '(:deadline "<2027-02-01 Mon +2w>"))
      (should (org-relay-test-heading-p :point
                :scheduled nil
                :deadline "<2027-02-01 Mon +2w>"
                :closed "[2026-12-19 Sat 09:15]")))))

(ert-deftest org-relay-org-patch-adds-planning-line-when-absent ()
  "Adding SCHEDULED or DEADLINE inserts a fresh planning line when absent."
  (let ((heading (org-relay-test-org-heading
                  :todo "TODO" :title "Fresh task"
                  :props '(("ID" . "id-fresh"))
                  :body "Details.")))
    (org-relay-test-with-org-buffer heading
      (org-relay-org--apply-patch-at-point
       '(:scheduled "<2026-12-28 Mon ++1w>"
         :deadline "<2026-12-31 Thu -2d>"))
      (should (org-relay-test-heading-p :point
                :scheduled "<2026-12-28 Mon ++1w>"
                :deadline "<2026-12-31 Thu -2d>"
                :prop '("ID" . "id-fresh")
                :body "Details.")))))

;;; Section 3: Non-interactive patching, tripwires, drawers, and sync props

(ert-deftest org-relay-org-patch-is-non-interactive-and-preserves-drawers ()
  "Patcher avoids interactive Org commands/hooks and preserves drawers."
  (let* ((tripwire (lambda (&rest _) (error "Forbidden Org command or hook fired")))
         (heading (org-relay-test-org-heading
                   :todo "TODO" :priority 2 :title "Pay rent"
                   :tags '("unscheduled" "finance")
                   :scheduled "<2026-12-20 Sun ++2w -3d>"
                   :deadline "<2026-12-25 Fri +1m>"
                   :props '(("ID" . "id-rent")
                            ("CUSTOM_NOTE" . "keep-me")
                            ("DROP_ME" . "old-val"))
                   :logbook "CLOCK: [2026-12-18 Fri 09:00]--[2026-12-18 Fri 09:30] =>  0:30"
                   :drawers '(("NOTES" . "Keep this custom drawer verbatim."))
                   :body "Existing notes."
                   :subheadings '("** Receipt check"))))
    (org-relay-test-with-org-buffer heading
      (let ((org-blocker-hook (list tripwire))
            (org-todo-state-tags-triggers '(("DONE" ("badtag" . t))))
            (org-after-todo-state-change-hook (list tripwire))
            (org-trigger-hook (list tripwire))
            (org-clock-out-when-done t))
        (cl-letf (((symbol-function 'org-todo) tripwire)
                  ((symbol-function 'org-schedule) tripwire)
                  ((symbol-function 'org-deadline) tripwire)
                  ((symbol-function 'org-priority) tripwire))
          ;; Transition TODO -> DONE adds CLOSED:, updates priority/properties/body.
          (org-relay-org--apply-patch-at-point
           '(:todo "DONE"
             :priority 4
             :scheduled "<2026-12-29 Tue ++2w -3d>"
             :properties (("NEW_PROP" . "added")
                          ("DROP_ME" . nil)
                          ("ID" . "ignored-override")
                          ("RELAY_REF" . "ignored/99"))
             :body "Updated body."))
          (should (org-relay-test-heading-p :point
                    :todo "DONE"
                    :priority 4
                    :scheduled "<2026-12-29 Tue ++2w -3d>"
                    :deadline "<2026-12-25 Fri +1m>"
                    :closed :present
                    :prop '("ID" . "id-rent")
                    :prop '("CUSTOM_NOTE" . "keep-me")
                    :prop '("NEW_PROP" . "added")
                    :prop '("DROP_ME" . nil)
                    :prop '("RELAY_REF" . nil)
                    :logbook '(:substr "CLOCK: [2026-12-18 Fri 09:00]")
                    :body "Updated body."
                    :subheadings '("Receipt check")))
          ;; Custom :NOTES: drawer survived byte-for-byte.
          (should (string-search ":NOTES:\nKeep this custom drawer verbatim.\n:END:\n"
                                 (buffer-string)))
          ;; Transition DONE -> TODO clears CLOSED:, removes numeric priority.
          (org-relay-org--apply-patch-at-point '(:todo "TODO" :priority nil))
          (should (org-relay-test-heading-p :point
                    :todo "TODO"
                    :priority nil
                    :closed nil))
          ;; Transition TODO -> nil removes TODO keyword cleanly; add letter priority.
          (org-relay-org--apply-patch-at-point '(:todo nil :priority ?A))
          (should (org-relay-test-heading-p :point
                    :todo nil
                    :priority ?A
                    :closed nil))
          ;; Respect org-log-done = nil when transitioning into DONE.
          (let ((org-log-done nil))
            (org-relay-org--apply-patch-at-point '(:todo "DONE" :priority ?C))
            (should (org-relay-test-heading-p :point
                      :todo "DONE"
                      :priority ?C
                      :closed nil))))))))

(ert-deftest org-relay-org-write-and-strip-sync-props ()
  "Sync prop writers manage :ID:, :RELAY_REF:, :RELAY_BASE:, and --in-sync."
  (let ((in-sync-observed nil))
    (org-relay-test-with-vault vault
        `(("sync.org"
           :open t
           :content
           ,(org-relay-test-org-heading :todo "TODO" :title "Unlinked task")))
      (let ((buf (find-buffer-visiting (org-relay-test-vault-file vault "sync.org"))))
        (with-current-buffer buf
          (goto-char (point-min))
          (cl-letf* ((orig-put (symbol-function 'org-entry-put))
                     ((symbol-function 'org-entry-put)
                      (lambda (&rest args)
                        (push org-relay--in-sync in-sync-observed)
                        (apply orig-put args))))
            (let ((id (org-relay-org--write-sync-props
                       "vikunja/42" "title=deadbeef")))
              (should (and (stringp id) (not (string-empty-p id))))
              (should (cl-every #'identity in-sync-observed))
              (should-not org-relay--in-sync)
              (should (org-relay-test-heading-p :point
                        :prop (cons "ID" id)
                        :relay-ref "vikunja/42"
                        :relay-base "title=deadbeef"))
              (org-relay-org--strip-sync-props)
              (should (org-relay-test-heading-p :point
                        :prop (cons "ID" id)
                        :relay-ref nil
                        :relay-base nil)))))))))

;;; Section 4: Trap #3 — tag sanitizer, title/property/body syntax safety

(ert-deftest org-relay-org-patch-sanitizes-tags-title-props-and-escapes-body ()
  "Sanitizes tags/titles, rejects multiline props, and escapes body stars."
  (let ((heading (org-relay-test-org-heading
                  :todo "TODO" :priority 2 :title "Original title"
                  :tags '("unscheduled" "old")
                  :props '(("ID" . "id-trap3") ("KEEP" . "yes"))
                  :body "Old body."
                  :subheadings '("** Child stays"))))
    (org-relay-test-with-org-buffer heading
      ;; Multi-line property value must signal org-relay-item-error BEFORE mutating!
      (let ((before (buffer-string)))
        (should-error
         (org-relay-org--apply-patch-at-point
          '(:title "Should not be written"
            :properties (("GOOD" . "ok") ("BAD_PROP" . "line1\nline2"))))
         :type 'org-relay-item-error)
        (should (equal (buffer-string) before))
        (should-error
         (org-relay-org--apply-patch-at-point
          '(:properties (("BAD_CR" . "line1\rline2"))))
         :type 'org-relay-item-error)
        (should (equal (buffer-string) before)))
      ;; Dirty tags + title with CR/LF + headline-like lines in body.
      (org-relay-org--apply-patch-at-point
       '(:title "Pay\r\nrent\nnow"
         :tags ("high-priority" "foo bar" "a:b" "valid_@1%" "" "foo-bar" "unscheduled")
         :body "* bullet\n** nested\n*\n*bold* text\n  * indented"))
      (should (org-relay-test-heading-p :point
                :title "Pay rent now"
                :tags '("high_priority" "foo_bar" "a_b" "valid_@1%" "unscheduled")
                :prop '("KEEP" . "yes")
                :body ",* bullet\n,** nested\n,*\n*bold* text\n  * indented"
                :subheadings '("Child stays")))
      ;; Confirm body contains no unescaped heading stars at column 0.
      (should (org-relay-test-heading-p :point
                :body '(:not (:regexp "^\\*+\\(?:[ \t]\\|$\\)"))))
      ;; Clearing body to nil removes body cleanly while preserving drawer + child.
      (org-relay-org--apply-patch-at-point '(:body nil :tags nil))
      (should (org-relay-test-heading-p :point
                :tags nil
                :body nil
                :prop '("KEEP" . "yes")
                :subheadings '("Child stays"))))))

;;; Section 5: Target heading insertion and nested Foo > Bar

(ert-deftest org-relay-org-insert-heading-targets-and-errors ()
  "Insert heading handles file, nested outline-path, :id, and error guards."
  (org-relay-test-with-vault vault
      `(("projects.org"
         ,(concat
           "* Projects\n"
           ":PROPERTIES:\n:ID: id-projects-root\n:END:\n"
           "* Existing\n")))
    (let* ((new-file (org-relay-test-vault-file vault "created.org"))
           (proj-file (org-relay-test-vault-file vault "projects.org"))
           (locator (org-relay-locator-files)))
      ;; 1. String file path creates missing file and appends level-1 heading.
      (let ((m1 (org-relay-org--insert-heading
                 new-file
                 '(:todo "TODO" :priority 1 :title "First import" :body "Hello")
                 locator)))
        (should (markerp m1))
        (should (org-relay-test-heading-p (list (marker-buffer m1) :title "First import")
                  :level 1 :outline-path nil :todo "TODO" :priority 1
                  :title "First import" :body "Hello")))
      ;; 2. :file + :outline-path + :create-missing t creates Work > Backend once,
      ;;    and a second import reuses existing ancestors without duplicating.
      (let ((m2 (org-relay-org--insert-heading
                 (list :file proj-file :outline-path '("Work" "Backend")
                       :create-missing t)
                 '(:todo "TODO" :title "API task 1")
                 locator))
            (m3 (org-relay-org--insert-heading
                 (list :file proj-file :outline-path '("Work" "Backend")
                       :create-missing t)
                 '(:todo "TODO" :title "API task 2")
                 locator)))
        (should (org-relay-test-heading-p (list (marker-buffer m2) :title "API task 1")
                  :level 3 :outline-path '("Work" "Backend")))
        (should (org-relay-test-heading-p (list (marker-buffer m3) :title "API task 2")
                  :level 3 :outline-path '("Work" "Backend")))
        (with-current-buffer (marker-buffer m2)
          (should (= 1 (how-many "^\\* Work$" (point-min) (point-max))))
          (should (= 1 (how-many "^\\*\\* Backend$" (point-min) (point-max))))))
      ;; 3. :create-missing nil on absent path signals org-relay-item-error without mutating.
      (let ((before (with-current-buffer (find-buffer-visiting proj-file)
                      (buffer-string))))
        (should-error
         (org-relay-org--insert-heading
          (list :file proj-file :outline-path '("Work" "Missing")
                :create-missing nil)
          '(:title "Should fail")
          locator)
         :type 'org-relay-item-error)
        (should (equal (with-current-buffer (find-buffer-visiting proj-file)
                         (buffer-string))
                       before)))
      ;; 4. :id target with nested :outline-path inserts under resolved :ID: heading.
      (let ((m4 (org-relay-org--insert-heading
                 (list :id "id-projects-root" :outline-path '("Sub")
                       :create-missing t)
                 '(:todo "TODO" :title "Under ID")
                 locator)))
        (should (org-relay-test-heading-p (list (marker-buffer m4) :title "Under ID")
                  :level 3 :outline-path '("Projects" "Sub"))))
      ;; 5. Missing :id and nil target both signal org-relay-item-error.
      (should-error
       (org-relay-org--insert-heading
        (list :id "id-does-not-exist" :outline-path nil :create-missing t)
        '(:title "Nope")
        locator)
       :type 'org-relay-item-error)
      (should-error
       (org-relay-org--insert-heading nil '(:title "Nope") locator)
       :type 'org-relay-item-error))))

;;; Section 6: Remote-delete policies, preflight, finish-buffers, point marker

(ert-deftest org-relay-org-remote-delete-policies ()
  "Remote delete handles :unlink, :archive, :delete, patch, and policy fn."
  (org-relay-test-with-vault vault
      `(("tasks.org"
         :open t
         :content
         ,(concat
           (org-relay-test-org-heading
            :id "id-u" :todo "TODO" :title "Unlink me"
            :relay-ref "vikunja/1" :relay-base "title=11111111")
           (org-relay-test-org-heading
            :id "id-a" :todo "DONE" :title "Archive me"
            :relay-ref "vikunja/2" :relay-base "title=22222222")
           (org-relay-test-org-heading
            :id "id-aa" :todo "DONE" :title "Already archived"
            :tags '("ARCHIVE")
            :relay-ref "vikunja/3" :relay-base "title=33333333")
           (org-relay-test-org-heading
            :id "id-d" :todo "TODO" :title "Delete me"
            :relay-ref "vikunja/4" :relay-base "title=44444444"
            :subheadings '("** Child to delete"))
           (org-relay-test-org-heading
            :id "id-p" :todo "TODO" :title "Patch me"
            :relay-ref "vikunja/5" :relay-base "title=55555555"))))
    (let* ((file (org-relay-test-vault-file vault "tasks.org"))
           (archive-file (concat file "_archive"))
           (buf (find-buffer-visiting file))
           (ctx (list :source (org-relay-org-test--source) :containers nil)))
      (with-current-buffer buf
        ;; 1. :unlink strips refs and keeps heading intact.
        (org-relay-org--goto-id-in-buffer "id-u")
        (org-relay-org--apply-remote-delete
         :unlink (org-relay-org--read-entry-at-point) ctx)
        (should (org-relay-test-heading-p (list buf :id "id-u")
                  :exists t :title "Unlink me" :relay-ref nil :relay-base nil))
        ;; 2. :archive strips refs BEFORE archiving to _archive file, without auto-saving.
        (org-relay-org--goto-id-in-buffer "id-a")
        (org-relay-org--apply-remote-delete
         :archive (org-relay-org--read-entry-at-point) ctx)
        (should (org-relay-test-heading-p (list buf :id "id-a") :exists nil))
        (let ((arch-buf (find-buffer-visiting archive-file)))
          (should (buffer-live-p arch-buf))
          (should (buffer-modified-p arch-buf))
          (should-not (file-exists-p archive-file)))
        (should (org-relay-test-heading-p (list archive-file :id "id-a")
                  :exists t :title "Archive me" :relay-ref nil :relay-base nil))
        ;; 3. :archive on already-archived entry degrades to :unlink (no re-archive!).
        (org-relay-org--goto-id-in-buffer "id-aa")
        (cl-letf (((symbol-function 'org-archive-subtree)
                   (lambda (&rest _) (error "Must not archive already-archived entry"))))
          (org-relay-org--apply-remote-delete
           :archive (org-relay-org--read-entry-at-point) ctx))
        (should (org-relay-test-heading-p (list buf :id "id-aa")
                  :exists t :relay-ref nil :relay-base nil))
        ;; 4. :delete removes entire subtree including children.
        (org-relay-org--goto-id-in-buffer "id-d")
        (org-relay-org--apply-remote-delete
         :delete (org-relay-org--read-entry-at-point) ctx)
        (should (org-relay-test-heading-p (list buf :id "id-d") :exists nil))
        (should-not (string-search "Child to delete" (buffer-string)))
        ;; 5. Function returning org-patch strips refs then applies patch.
        (org-relay-org--goto-id-in-buffer "id-p")
        (org-relay-org--apply-remote-delete
         (lambda (_entry _ctx) '(:todo "CANCELLED" :tags ("orphaned")))
         (org-relay-org--read-entry-at-point)
         ctx)
        (should (org-relay-test-heading-p (list buf :id "id-p")
                  :todo "CANCELLED" :tags '("orphaned")
                  :relay-ref nil :relay-base nil))
        ;; 6. Function returning nil degrades to :unlink.
        (org-relay-org--goto-id-in-buffer "id-p")
        (org-relay-org--write-sync-props "vikunja/5" "title=55555555")
        (org-relay-org--apply-remote-delete
         (lambda (_entry _ctx) nil)
         (org-relay-org--read-entry-at-point)
         ctx)
        (should (org-relay-test-heading-p (list buf :id "id-p")
                  :exists t :todo "CANCELLED" :relay-ref nil :relay-base nil))))))

(ert-deftest org-relay-org-preflight-finish-buffers-and-point-marker ()
  "Preflight, finish-buffers save policies, and agenda point marker resolution."
  (org-relay-test-with-vault vault
      `(("ro.org" :open t :read-only t :content "* TODO Read only\n")
        ("stale.org" :open t :content "* TODO Stale\n")
        ("open.org" :open t :content "* TODO Pre-opened\n")
        ("closed.org" "* TODO On disk\n"))
    (let* ((ro-buf (find-buffer-visiting (org-relay-test-vault-file vault "ro.org")))
           (stale-file (org-relay-test-vault-file vault "stale.org"))
           (stale-buf (find-buffer-visiting stale-file))
           (open-file (org-relay-test-vault-file vault "open.org"))
           (open-buf (find-buffer-visiting open-file))
           (closed-file (org-relay-test-vault-file vault "closed.org")))
      ;; 1. Preflight fails on read-only buffer.
      (should-error (org-relay-org--preflight-buffer ro-buf)
                    :type 'org-relay-item-error)
      ;; 2. Preflight fails when file on disk changed externally.
      (with-temp-file stale-file (insert "* TODO Modified externally\n"))
      (set-file-times stale-file (time-add (current-time) 10))
      (should-error (org-relay-org--preflight-buffer stale-buf)
                    :type 'org-relay-item-error)
      ;; 3. Preflight passes on clean writable buffer.
      (should (org-relay-org--preflight-buffer open-buf))
      ;; 4. finish-buffers :opened-only saves+kills sync-opened, leaves pre-opened unsaved.
      (let* ((pre-existing (buffer-list))
             (closed-buf (find-file-noselect closed-file)))
        (with-current-buffer open-buf
          (goto-char (point-min))
          (org-relay-org--apply-patch-at-point '(:title "Edited pre-opened")))
        (with-current-buffer closed-buf
          (goto-char (point-min))
          (org-relay-org--apply-patch-at-point '(:title "Edited sync-opened")))
        (let ((fin (org-relay-org--finish-buffers
                    (list open-buf closed-buf) (list closed-buf)
                    pre-existing :opened-only)))
          (should (equal (plist-get fin :unsaved-buffers) (list open-buf)))
          (should (equal (plist-get fin :saved-files) (list closed-file)))
          (should (null (plist-get fin :save-errors)))
          (should (buffer-modified-p open-buf))
          (should-not (buffer-live-p closed-buf))
          (should (org-relay-test-heading-p (list closed-file :title "Edited sync-opened")
                    :exists t))))
      ;; 5. finish-buffers :all saves pre-opened buffer too.
      (let ((fin (org-relay-org--finish-buffers
                  (list open-buf) nil (list open-buf) :all)))
        (should (null (plist-get fin :unsaved-buffers)))
        (should (equal (plist-get fin :saved-files) (list open-file)))
        (should (null (plist-get fin :save-errors)))
        (should-not (buffer-modified-p open-buf)))
      ;; 6. finish-buffers :never leaves modified buffers unsaved.
      (with-current-buffer open-buf
        (goto-char (point-min))
        (org-relay-org--apply-patch-at-point '(:title "Unsaved under never")))
      (let ((fin (org-relay-org--finish-buffers
                  (list open-buf) nil (list open-buf) :never)))
        (should (equal (plist-get fin :unsaved-buffers) (list open-buf)))
        (should (null (plist-get fin :saved-files)))
        (should (null (plist-get fin :save-errors)))
        (should (buffer-modified-p open-buf)))
      ;; 7. resolve-point-marker works in org-mode, org-agenda-mode, and rejects invalid points.
      (let ((hd-marker
             (with-current-buffer open-buf
               (goto-char (point-min))
               (org-relay-org--resolve-point-marker))))
        (should (markerp hd-marker))
        (should (eq (marker-buffer hd-marker) open-buf))
        (with-temp-buffer
          (org-agenda-mode)
          (let ((inhibit-read-only t))
            (insert (propertize "  open: TODO Unsaved\n" 'org-hd-marker hd-marker)))
          (goto-char (point-min))
          (let ((resolved (org-relay-org--resolve-point-marker)))
            (should (eq (marker-buffer resolved) open-buf))
            (should (= (marker-position resolved) (marker-position hd-marker)))))
        (with-temp-buffer
          (fundamental-mode)
          (should-error (org-relay-org--resolve-point-marker) :type 'user-error))
        (org-relay-test-with-org-buffer "Preamble before heading\n* First\n"
          (goto-char (point-min))
          (should-error (org-relay-org--resolve-point-marker) :type 'user-error))))))

;;; Section 7: org-relay-locator-files

(ert-deftest org-relay-org-locator-files-open-dedup-archives-conflicts-and-by-id ()
  "File locator dedups symlinks, prefers open buffers, and avoids org-id-find."
  (org-relay-test-with-vault vault
      `(("inbox.org"
         :open t
         :content
         ,(concat
           ":PROPERTIES:\n:ID: id-file-level0\n:RELAY_REF: vikunja/level0\n:END:\n"
           (org-relay-test-org-heading
            :id "id-deleted-in-buf" :todo "TODO" :title "On disk only"
            :relay-ref "vikunja/stale"))
         :modified
         ,(concat
           ":PROPERTIES:\n:ID: id-file-level0\n:RELAY_REF: vikunja/level0\n:END:\n"
           (org-relay-test-org-heading
            :id "id-live-edit" :todo "TODO" :title "Added in unsaved buffer"
            :relay-ref "vikunja/10"
            :body "Literal text :RELAY_REF: vikunja/fake-in-body")))
        ("inbox-link.org" :symlink "inbox.org")
        ("disk.org"
         ,(concat
           (org-relay-test-org-heading
            :id "id-disk-1" :todo "TODO" :title "Disk task"
            :relay-ref "vikunja/20")
           (org-relay-test-org-heading
            :id "id-other-src" :todo "TODO" :title "Foreign task"
            :relay-ref "gcal/99")))
        ("disk.org_archive"
         ,(org-relay-test-org-heading
           :id "id-archived-1" :todo "DONE" :title "Archived disk task"
           :relay-ref "vikunja/30"
           :props '(("ARCHIVE_TIME" . "2026-12-20 Sun 12:00"))))
        ("inbox.sync-conflict-20261228-120000-ABC.org"
         ,(org-relay-test-org-heading
           :id "id-conflict" :todo "TODO" :title "Syncthing conflict"
           :relay-ref "vikunja/40"))
        ("target-only.org"
         ,(org-relay-test-org-heading
           :id "id-target-only" :todo "TODO" :title "Static target task"
           :relay-ref "vikunja/50")))
    (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
           (inbox-link (expand-file-name "inbox-link.org" vault))
           (disk (org-relay-test-vault-file vault "disk.org"))
           (disk-arch (org-relay-test-vault-file vault "disk.org_archive"))
           (target-only (org-relay-test-vault-file vault "target-only.org"))
           ;; Include symlink in agenda-files and omit target-only.org from agenda-files
           ;; so we prove both symlink dedup AND static :target union.
           (org-agenda-files (list inbox inbox-link disk))
           (source (org-relay-org-test--source 'vikunja target-only))
           (locator (org-relay-locator-files))
           (non-file-buf (generate-new-buffer "*org-relay-non-file-test*")))
      (unwind-protect
          (progn
            ;; Non-file org-mode buffer must be excluded.
            (with-current-buffer non-file-buf
              (org-mode)
              (insert (org-relay-test-org-heading
                       :id "id-nonfile" :todo "TODO" :title "Scratch"
                       :relay-ref "vikunja/999")))
            ;; Assert zero leaked buffers across disk scan.
            (let* ((buf-count-before (length (buffer-list)))
                   (hits (funcall (plist-get locator :managed) source))
                   (buf-count-after (length (buffer-list))))
              (should (= buf-count-before buf-count-after))
              (should (org-relay-test--set-equal-p
                       (mapcar #'org-relay-org-test--hit-key hits)
                       (list (cons inbox "id-live-edit")
                             (cons disk "id-disk-1")
                             (cons disk-arch "id-archived-1")
                             (cons target-only "id-target-only")))))
            ;; :by-id resolves open-buffer ID first, then direct org-id-locations hash,
            ;; NEVER calling org-id-find or org-id-update-id-locations!
            (cl-letf (((symbol-function 'org-id-find)
                       (lambda (&rest _) (error "Forbidden call to `org-id-find'")))
                      ((symbol-function 'org-id-update-id-locations)
                       (lambda (&rest _)
                         (error "Forbidden call to `org-id-update-id-locations'"))))
              (should (equal (funcall (plist-get locator :by-id) "id-live-edit")
                             inbox))
              (should (equal (funcall (plist-get locator :by-id) "id-disk-1")
                             disk))
              (should (null (funcall (plist-get locator :by-id) "id-file-level0")))
              (should (null (funcall (plist-get locator :by-id) "id-nonexistent")))))
        (when (buffer-live-p non-file-buf)
          (kill-buffer non-file-buf))))))

;;; Section 8: org-relay-locator-org-mem (offline mocked)

(ert-deftest org-relay-org-mem-cold-start-await-and-timeout-error ()
  "org-mem locator awaits active scan before reading and errors on timeout."
  (let* ((source (org-relay-org-test--source 'vikunja))
         (locator (org-relay-locator-org-mem))
         (events nil))
    (org-relay-test-with-vault vault nil
      (let* ((disk (org-relay-test-vault-file vault "disk.org"))
             (nodes (list (list :file disk :id "id-1" :level 1 :pos 1
                                :props '(("RELAY_REF" . "vikunja/1"))))))
        ;; 1. Verify org-mem-await runs BEFORE org-mem-all-id-nodes.
        (org-relay-org-test--call-with-org-mem
         nodes
         (lambda ()
           (let ((orig-nodes (symbol-function 'org-mem-all-id-nodes)))
             (cl-letf (((symbol-function 'org-mem-all-id-nodes)
                        (lambda ()
                          (push 'all-id-nodes events)
                          (funcall orig-nodes))))
               (let ((hits (funcall (plist-get locator :managed) source)))
                 (should (equal (nreverse events) '(await all-id-nodes)))
                 (should (equal (mapcar #'org-relay-org-test--hit-key hits)
                                (list (cons disk "id-1"))))))))
         (lambda (_msg _secs)
           (push 'await events)
           t))
        ;; 2. Timeout (org-mem-await returns nil) signals org-relay-source-error.
        (org-relay-org-test--call-with-org-mem
         nodes
         (lambda ()
           (should-error (funcall (plist-get locator :managed) source)
                         :type 'org-relay-source-error))
         (lambda (_msg _secs) nil))))))

(ert-deftest org-relay-org-mem-filters-level0-foreign-and-includes-archives ()
  "org-mem locator filters prefix, skips level-0/conflicts, keeps archives."
  (org-relay-test-with-vault vault nil
    (let* ((source (org-relay-org-test--source 'vikunja))
           (locator (org-relay-locator-org-mem))
           (disk (org-relay-test-vault-file vault "tasks.org"))
           (arch (org-relay-test-vault-file vault "tasks.org_archive"))
           (conf (org-relay-test-vault-file vault "tasks.sync-conflict-2026-A.org"))
           (nodes (list
                   (list :file disk :id "id-l0" :level 0 :pos 1
                         :props '(("RELAY_REF" . "vikunja/0")))
                   (list :file disk :id "id-good" :level 2 :pos 42
                         :props '(("RELAY_REF" . "vikunja/11")))
                   (list :file disk :id "id-foreign" :level 1 :pos 80
                         :props '(("RELAY_REF" . "gcal/22")))
                   (list :file arch :id "id-arch" :level 1 :pos 10
                         :props '(("RELAY_REF" . "vikunja/33")))
                   (list :file conf :id "id-conf" :level 1 :pos 10
                         :props '(("RELAY_REF" . "vikunja/44"))))))
      (org-relay-org-test--call-with-org-mem
       nodes
       (lambda ()
         (let ((hits (funcall (plist-get locator :managed) source)))
           (should (org-relay-test--set-equal-p
                    (mapcar #'org-relay-org-test--hit-key hits)
                    (list (cons disk "id-good")
                          (cons arch "id-arch"))))))))))

(ert-deftest org-relay-org-mem-open-buffer-overrides-debounce-across-symlinks ()
  "Open Org buffers (modified or not) override stale org-mem across symlinks."
  (org-relay-test-with-vault vault
      `(("inbox.org"
         ;; Unmodified open buffer simulating post-save within 0.5s debounce:
         ;; heading 1 was deleted, heading 3 was added.
         :open t
         :content
         ,(concat
           (org-relay-test-org-heading
            :id "id-keep-2" :todo "TODO" :title "Kept heading 2"
            :relay-ref "vikunja/2")
           (org-relay-test-org-heading
            :id "id-new-3" :todo "TODO" :title "New heading 3"
            :relay-ref "vikunja/3")))
        ("inbox-symlink.org" :symlink "inbox.org")
        ("work.org"
         ;; Modified open buffer with a refiled heading added in memory.
         :open t
         :content ""
         :modified
         ,(org-relay-test-org-heading
           :id "id-refiled" :todo "TODO" :title "Refiled in memory"
           :relay-ref "vikunja/4"))
        ("closed.org"
         ,(org-relay-test-org-heading
           :id "id-closed" :todo "TODO" :title "Unopened disk file"
           :relay-ref "vikunja/5")))
    (let* ((source (org-relay-org-test--source 'vikunja))
           (locator (org-relay-locator-org-mem))
           (inbox (org-relay-test-vault-file vault "inbox.org"))
           (inbox-sym (expand-file-name "inbox-symlink.org" vault))
           (work (org-relay-test-vault-file vault "work.org"))
           (closed (org-relay-test-vault-file vault "closed.org"))
           ;; Stale org-mem cache still lists deleted id-deleted-1 via symlink path
           ;; and misses id-new-3 and id-refiled.
           (stale-nodes
            (list (list :file inbox-sym :id "id-deleted-1" :level 1 :pos 1
                        :props '(("RELAY_REF" . "vikunja/1")))
                  (list :file inbox-sym :id "id-keep-2" :level 1 :pos 50
                        :props '(("RELAY_REF" . "vikunja/2")))
                  (list :file work :id "id-stale-work" :level 1 :pos 1
                        :props '(("RELAY_REF" . "vikunja/99")))
                  (list :file closed :id "id-closed" :level 1 :pos 1
                        :props '(("RELAY_REF" . "vikunja/5"))))))
      ;; Sanity check: inbox.org is open AND unmodified.
      (should-not (buffer-modified-p (find-buffer-visiting inbox)))
      (should (buffer-modified-p (find-buffer-visiting work)))
      (org-relay-org-test--call-with-org-mem
       stale-nodes
       (lambda ()
         (let ((hits (funcall (plist-get locator :managed) source)))
           (should (org-relay-test--set-equal-p
                    (mapcar #'org-relay-org-test--hit-key hits)
                    (list (cons inbox "id-keep-2")
                          (cons inbox "id-new-3")
                          (cons work "id-refiled")
                          (cons closed "id-closed"))))))))))

(ert-deftest org-relay-org-mem-by-id-uses-entry-by-id-and-avoids-broken-api ()
  "org-mem :by-id uses entry-by-id + entry-file and never calls file-by-id."
  (org-relay-test-with-vault vault
      `(("open.org"
         :open t
         :content
         ,(org-relay-test-org-heading
           :id "id-in-open" :todo "TODO" :title "Live open heading")))
    (let* ((locator (org-relay-locator-org-mem))
           (open-file (org-relay-test-vault-file vault "open.org"))
           (mem-file (org-relay-test-vault-file vault "disk-mem.org"))
           (nodes (list (list :file mem-file :id "id-in-mem" :level 1 :pos 1
                              :props nil))))
      (cl-letf (((symbol-function 'org-id-update-id-locations)
                 (lambda (&rest _)
                   (error "Forbidden call to `org-id-update-id-locations'"))))
        (org-relay-org-test--call-with-org-mem
         nodes
         (lambda ()
           (should (equal (funcall (plist-get locator :by-id) "id-in-open")
                          open-file))
           (should (equal (funcall (plist-get locator :by-id) "id-in-mem")
                          mem-file))
           (should (null (funcall (plist-get locator :by-id) "id-missing")))))))))

(ert-deftest org-relay-org-insert-heading-empty-plain-title-preserves-headline ()
  "Patching a plain heading with empty title emits `* ' and preserves prior heading."
  (org-relay-test-with-vault vault '(("cal.org" ""))
    (let* ((file (org-relay-test-vault-file vault "cal.org"))
           (m1 (org-relay-org--insert-heading
                file '(:title "" :scheduled "<2026-12-28 Mon 09:00-10:00>"
                       :properties (("EVENT_KEY" . "ev-1")))))
           (m2 (org-relay-org--insert-heading
                file '(:title "Real Event" :scheduled "<2026-12-28 Mon 11:00-12:00>"
                       :properties (("EVENT_KEY" . "ev-2")))))
           (m3 (org-relay-org--insert-heading
                file '(:title "" :scheduled "<2026-12-28 Mon 14:00-15:00>"
                       :properties (("EVENT_KEY" . "ev-3"))))))
      (unwind-protect
          (with-current-buffer (marker-buffer m1)
            (goto-char m1)
            (let ((e1 (org-relay-org--read-entry-at-point)))
              (should (equal (org-relay-entry-title e1) ""))
              (should (equal (org-relay-entry-scheduled e1)
                             "<2026-12-28 Mon 09:00-10:00>"))
              (should (equal (org-relay-entry-prop e1 "EVENT_KEY") "ev-1")))
            (goto-char m2)
            (let ((e2 (org-relay-org--read-entry-at-point)))
              (should (equal (org-relay-entry-title e2) "Real Event"))
              (should (equal (org-relay-entry-scheduled e2)
                             "<2026-12-28 Mon 11:00-12:00>"))
              (should (equal (org-relay-entry-prop e2 "EVENT_KEY") "ev-2")))
            (goto-char m3)
            (let ((e3 (org-relay-org--read-entry-at-point)))
              (should (equal (org-relay-entry-title e3) ""))
              (should (equal (org-relay-entry-scheduled e3)
                             "<2026-12-28 Mon 14:00-15:00>"))
              (should (equal (org-relay-entry-prop e3 "EVENT_KEY") "ev-3"))))
        (dolist (m (list m1 m2 m3))
          (when (markerp m) (set-marker m nil)))))))

(ert-deftest org-relay-org-insert-heading-planning-above-sibling-heading ()
  "Inserting a deadlined heading directly above another heading keeps planning local."
  (org-relay-test-with-vault vault
      '(("nested.org"
         "* Parent\n** Sub\n** TODO Sibling Below\n:PROPERTIES:\n:ID: sib-1\n:END:\n"))
    (let* ((file (org-relay-test-vault-file vault "nested.org"))
           (marker (org-relay-org--insert-heading
                    (list :file file :outline-path '("Parent" "Sub") :create-missing nil)
                    '(:todo "TODO" :title "Inserted Child"
                      :deadline "<2027-01-02 Sat 20:00>"
                      :scheduled "<2027-01-01 Fri>"))))
      (unwind-protect
          (with-current-buffer (marker-buffer marker)
            (goto-char marker)
            (let ((inserted (org-relay-org--read-entry-at-point)))
              (should (equal (org-relay-entry-title inserted) "Inserted Child"))
              (should (equal (org-relay-entry-deadline inserted)
                             "<2027-01-02 Sat 20:00>"))
              (should (equal (org-relay-entry-scheduled inserted)
                             "<2027-01-01 Fri>")))
            (should (org-relay-org--goto-id-in-buffer "sib-1"))
            (let ((sibling (org-relay-org--read-entry-at-point)))
              (should (equal (org-relay-entry-title sibling) "Sibling Below"))
              (should (null (org-relay-entry-deadline sibling)))
              (should (null (org-relay-entry-scheduled sibling)))))
        (set-marker marker nil)))))

(ert-deftest org-relay-org-insert-heading-preflights-and-cleans-up-unopened ()
  "Failed insert preflights read-only files and closes unopened target buffers."
  (org-relay-test-with-vault vault
      '(("readonly.org" "* Existing\n")
        ("missing-path.org" "* Other\n")
        ("open-ro.org" :open t :content "* Open\n"))
    (let* ((ro-file (org-relay-test-vault-file vault "readonly.org"))
           (mp-file (org-relay-test-vault-file vault "missing-path.org"))
           (open-ro-file (org-relay-test-vault-file vault "open-ro.org"))
           (open-ro-buf (find-buffer-visiting open-ro-file))
           (patch '(:todo "TODO" :title "Imported")))
      (set-file-modes ro-file #o444)
      (with-current-buffer open-ro-buf
        (setq buffer-read-only t))
      (unwind-protect
          (progn
            ;; 1. Unopened read-only disk file -> org-relay-item-error + no leaked buffer.
            (let ((err (should-error
                        (org-relay-org--insert-heading ro-file patch)
                        :type 'org-relay-item-error)))
              (should (eq (plist-get (cddr err) :reason) :read-only))
              (should-not (find-buffer-visiting ro-file)))
            ;; 2. Unopened file with missing outline-path -> item-error + no leaked buffer.
            (let ((err (should-error
                        (org-relay-org--insert-heading
                         (list :file mp-file
                               :outline-path '("Missing")
                               :create-missing nil)
                         patch)
                        :type 'org-relay-item-error)))
              (should (eq (plist-get (cddr err) :reason) :outline-path-not-found))
              (should-not (find-buffer-visiting mp-file)))
            ;; 3. Pre-existing open read-only buffer -> item-error, buffer preserved.
            (let ((err (should-error
                        (org-relay-org--insert-heading open-ro-file patch)
                        :type 'org-relay-item-error)))
              (should (eq (plist-get (cddr err) :reason) :read-only))
              (should (buffer-live-p open-ro-buf))
              (should (eq (find-buffer-visiting open-ro-file) open-ro-buf))))
        (set-file-modes ro-file #o644)
        (when (buffer-live-p open-ro-buf)
          (with-current-buffer open-ro-buf
            (setq buffer-read-only nil)))))))

(ert-deftest org-relay-org-test-helpers-scenario-and-heading-strictness ()
  "Scenario macro supports :backend override and heading-p rejects unknown keys."
  (let ((custom-be (org-relay-test-fake-backend-create :read-only-p t)))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-s1" :todo "TODO" :title "Scenario task"
                     :base-item (org-relay-item-create :remote-id "7"
                                                       :title "Scenario task"
                                                       :status :open)
                     :source-name 'vikunja)))
         :backend custom-be
         :initial-cursor "cur-0")
      (let ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (should (eq backend custom-be))
        (should (eq (org-relay-source-backend source) custom-be))
        (should (file-exists-p org-relay-cursor-file))
        (should (org-relay-test-heading-p (list inbox :id "id-s1")
                  :exists t :todo "TODO" :title "Scenario task"
                  :relay-ref "vikunja/7"
                  :relay-base '(:regexp "title=[0-9a-f]\\{8\\}")))
        (should (org-relay-test-heading-p (list inbox :id "id-missing")
                  :exists nil))
        (should-error
         (org-relay-test-heading-p (list inbox :id "id-s1") :bogus-key t))))))

(ert-deftest org-relay-org-finish-buffers-tracking-and-save-error-isolation ()
  "Separate opened vs mutated buffers and isolate per-buffer save errors."
  (org-relay-test-with-vault vault
      '(("untouched.org" :open t :content "* Disk\n" :modified "* User draft\n")
        ("clean.org" "* Clean on disk\n")
        ("fail.org" "* Fail save\n")
        ("ok.org" "* Succeed save\n")
        ("after-err.org" "* After-save hook error\n"))
    (let* ((untouched-file (org-relay-test-vault-file vault "untouched.org"))
           (untouched-buf (find-buffer-visiting untouched-file))
           (clean-file (org-relay-test-vault-file vault "clean.org"))
           (fail-file (org-relay-test-vault-file vault "fail.org"))
           (ok-file (org-relay-test-vault-file vault "ok.org"))
           (after-file (org-relay-test-vault-file vault "after-err.org"))
           (pre-existing (copy-sequence (buffer-list)))
           (clean-buf (find-file-noselect clean-file))
           (fail-buf (find-file-noselect fail-file))
           (ok-buf (find-file-noselect ok-file))
           (after-buf (find-file-noselect after-file))
           (in-sync-seen nil))
      (dolist (pair (list (cons fail-buf "Fail mutated")
                          (cons ok-buf "Succeed mutated")
                          (cons after-buf "After-save mutated")))
        (with-current-buffer (car pair)
          (org-mode)
          (goto-char (point-min))
          (org-relay-org--apply-patch-at-point (list :title (cdr pair)))))
      (with-current-buffer fail-buf
        (add-hook 'write-file-functions
                  (lambda ()
                    (push org-relay--in-sync in-sync-seen)
                    (signal 'file-error '("Simulated disk full")))
                  nil t))
      (with-current-buffer after-buf
        (add-hook 'after-save-hook
                  (lambda ()
                    (push org-relay--in-sync in-sync-seen)
                    (error "Simulated after-save failure"))
                  nil t))
      ;; 1. Untouched dirty buffer in opened-buffers is never saved under :all;
      ;;    clean sync-opened buffer is killed cleanly without reporting.
      (let ((fin1 (org-relay-org--finish-buffers
                   nil (list untouched-buf clean-buf) pre-existing :all)))
        (should (null (plist-get fin1 :unsaved-buffers)))
        (should (null (plist-get fin1 :saved-files)))
        (should (null (plist-get fin1 :save-errors)))
        (should (buffer-modified-p untouched-buf))
        (should-not (buffer-live-p clean-buf)))
      ;; 2. Save errors under :opened-only keep fail-buf alive in :unsaved-buffers,
      ;;    still save ok-buf and after-buf, and record canonical paths + errors.
      (let* ((fin2 (org-relay-org--finish-buffers
                    (list fail-buf ok-buf after-buf)
                    (list fail-buf ok-buf after-buf)
                    pre-existing
                    :opened-only))
             (errs (plist-get fin2 :save-errors)))
        (should (equal (plist-get fin2 :unsaved-buffers) (list fail-buf)))
        (should (equal (plist-get fin2 :saved-files) (list ok-file after-file)))
        (should (= (length errs) 2))
        (should (eq (plist-get (nth 0 errs) :scope) :source))
        (should (null (plist-get (nth 0 errs) :op)))
        (should (equal (plist-get (nth 0 errs) :detail)
                       (list :reason :save-error
                             :file fail-file
                             :buffer (buffer-name fail-buf))))
        (should (string-search "Simulated disk full"
                               (plist-get (nth 0 errs) :message)))
        (should (eq (plist-get (plist-get (nth 1 errs) :detail) :reason)
                    :save-error))
        (should (equal (plist-get (plist-get (nth 1 errs) :detail) :file)
                       after-file))
        (should (buffer-live-p fail-buf))
        (should (buffer-modified-p fail-buf))
        (should-not (buffer-live-p ok-buf))
        (should-not (buffer-live-p after-buf))
        (should (org-relay-test-heading-p (list ok-file :title "Succeed mutated")
                  :exists t))
        (should (org-relay-test-heading-p (list after-file :title "After-save mutated")
                  :exists t))
        (should (and in-sync-seen (cl-every #'identity in-sync-seen)))
        (should-not org-relay--in-sync)))))

(ert-deftest org-relay-org-insert-heading-rolls-back-partial-failure ()
  "Invalid priority or mid-insert failure leaves no leaked dirty buffer."
  (org-relay-test-with-vault vault
      '(("existing.org" :open t :content "* Keep\n"))
    (let* ((new-file (org-relay-test-vault-file vault "brand-new.org"))
           (open-file (org-relay-test-vault-file vault "existing.org"))
           (open-buf (find-buffer-visiting open-file)))
      ;; 1. Invalid priority fails validation before opening/modifying file.
      (let ((err (should-error
                  (org-relay-org--insert-heading
                   (list :file new-file :outline-path '("Work") :create-missing t)
                   '(:title "Bad prio" :priority 999))
                  :type 'org-relay-item-error)))
        (should (eq (plist-get (cddr err) :reason) :invalid-priority))
        (should-not (find-buffer-visiting new-file)))
      ;; 2. Mid-insert error after ancestor creation rolls back and kills new buf.
      (cl-letf (((symbol-function 'org-relay-org--apply-patch-at-point)
                 (lambda (_patch)
                   (signal 'org-relay-item-error '("Boom during patch")))))
        (should-error
         (org-relay-org--insert-heading
          (list :file new-file :outline-path '("Ancestor") :create-missing t)
          '(:title "Child"))
         :type 'org-relay-item-error)
        (should-not (find-buffer-visiting new-file))
        ;; Pre-existing open buffer rolls back ancestor without becoming dirty.
        (should-error
         (org-relay-org--insert-heading
          (list :file open-file :outline-path '("Ancestor") :create-missing t)
          '(:title "Child"))
         :type 'org-relay-item-error)
        (should-not (buffer-modified-p open-buf))
        (should (equal (with-current-buffer open-buf (buffer-string))
                       "* Keep\n"))))))

(ert-deftest org-relay-org-finish-buffers-unmodified-modtime-and-visible-window ()
  "Verify `:unmodified', pre-save modtime guard, visible-window guard, and atomic patch."
  (org-relay-test-with-vault vault
      '(("clean-open.org" :open t :content "* TODO Clean open\n")
        ("dirty-open.org" :open t :content "* TODO Dirty open\n"
                          :modified "* TODO Dirty open\n* User draft\n")
        ("closed-sync.org" "* TODO Closed sync\n")
        ("stale-save.org" :open t :content "* TODO Stale save\n")
        ("shown-sync.org" "* TODO Shown sync\n"))
    (let* ((clean-file (org-relay-test-vault-file vault "clean-open.org"))
           (clean-buf (find-buffer-visiting clean-file))
           (dirty-file (org-relay-test-vault-file vault "dirty-open.org"))
           (dirty-buf (find-buffer-visiting dirty-file))
           (closed-file (org-relay-test-vault-file vault "closed-sync.org"))
           (stale-file (org-relay-test-vault-file vault "stale-save.org"))
           (stale-buf (find-buffer-visiting stale-file))
           (shown-file (org-relay-test-vault-file vault "shown-sync.org"))
           (pre-existing (copy-sequence (buffer-list)))
           (pre-clean (cl-remove-if #'buffer-modified-p pre-existing))
           (closed-buf (find-file-noselect closed-file))
           (shown-buf (find-file-noselect shown-file)))
      (dolist (b (list clean-buf dirty-buf closed-buf stale-buf shown-buf))
        (with-current-buffer b
          (goto-char (point-min))
          (org-relay-org--apply-patch-at-point '(:title "Patched"))))
      ;; Externally touch stale-save.org AFTER patching, BEFORE finish-buffers.
      (with-temp-file stale-file (insert "* TODO Changed on disk\n"))
      (set-file-times stale-file (time-add (current-time) 15))
      (cl-letf (((symbol-function 'ask-user-about-supersession-threat)
                 (lambda (&rest _)
                   (error "Must not prompt on supersession during finish-buffers")))
                ((symbol-function 'get-buffer-window)
                 (lambda (buf &optional _all)
                   (when (eq buf shown-buf) (selected-window)))))
        (let* ((fin (org-relay-org--finish-buffers
                     (list clean-buf dirty-buf closed-buf stale-buf shown-buf)
                     (list closed-buf shown-buf)
                     pre-existing
                     :unmodified
                     pre-clean))
               (errs (plist-get fin :save-errors)))
          ;; clean-buf saved & stays open; dirty-buf stays unsaved; closed-buf saved & killed;
          ;; shown-buf saved & NOT killed because visible in a window; stale-buf errors without prompting.
          (should (equal (plist-get fin :saved-files)
                         (list clean-file closed-file shown-file)))
          (should (equal (plist-get fin :unsaved-buffers)
                         (list dirty-buf stale-buf)))
          (should (= (length errs) 1))
          (should (eq (plist-get (plist-get (car errs) :detail) :reason)
                      :save-error))
          (should (string-search "changed on disk"
                                 (downcase (plist-get (car errs) :message))))
          (should (buffer-live-p clean-buf))
          (should-not (buffer-modified-p clean-buf))
          (should (buffer-live-p dirty-buf))
          (should (buffer-modified-p dirty-buf))
          (should-not (buffer-live-p closed-buf))
          (should (buffer-live-p shown-buf))
          (should-not (buffer-modified-p shown-buf))
          (should (buffer-live-p stale-buf))
          (should (buffer-modified-p stale-buf))))
      ;; Non-mutated sync-opened buffer visible in window is also NOT killed.
      (let* ((unmut-file (org-relay-test-vault-file vault "closed-sync.org"))
             (pre2 (copy-sequence (buffer-list)))
             (unmut-buf (find-file-noselect unmut-file)))
        (cl-letf (((symbol-function 'get-buffer-window)
                   (lambda (buf &optional _all)
                     (when (eq buf unmut-buf) (selected-window)))))
          (org-relay-org--finish-buffers nil (list unmut-buf) pre2 :opened-only)
          (should (buffer-live-p unmut-buf))))
      ;; apply-patch-at-point rolls back atomically on mid-patch error.
      (org-relay-test-with-org-buffer "* TODO Original title\n"
        (cl-letf (((symbol-function 'org-set-tags)
                   (lambda (&rest _) (error "Tag boom"))))
          (should-error
           (org-relay-org--apply-patch-at-point
            '(:title "Half patched" :tags ("a")))
           :type 'error)
          (should (equal (buffer-string) "* TODO Original title\n")))))))

(ert-deftest org-relay-org-mem-non-blocking-empty-cache-and-on-ready ()
  "Verify non-blocking busy check, empty-cache guard, and `:on-ready' hooks."
  (let* ((source (org-relay-org-test--source 'vikunja))
         (locator (org-relay-locator-org-mem))
         (ready-p (plist-get locator :ready-p))
         (busy-p (plist-get locator :busy-p))
         (on-ready (plist-get locator :on-ready)))
    (should (functionp ready-p))
    (should (functionp busy-p))
    (should (functionp on-ready))
    (org-relay-test-with-vault vault nil
      (let* ((disk (org-relay-test-vault-file vault "disk.org"))
             (nodes (list (list :file disk :id "id-1" :level 1 :pos 1
                                :props '(("RELAY_REF" . "vikunja/1")))))
             (meta (make-hash-table :test #'equal))
             (busy-id nil)
             (org-mem--truename<>metadata meta)
             (org-mem-post-full-scan-functions nil)
             (org-mem-post-targeted-scan-functions nil))
        (org-relay-org-test--call-with-org-mem
         nodes
         (lambda ()
           (cl-letf (((symbol-function 'el-job-ng-busy-p)
                      (lambda (id) (when (eq id busy-id) '(proc)))))
             ;; 1. Empty cache fails fast in BOTH blocking and non-blocking modes.
             (should-not (funcall ready-p))
             (let ((err (should-error (funcall (plist-get locator :managed) source)
                                      :type 'org-relay-source-error)))
               (should (eq (plist-get (cddr err) :reason) :org-mem-unready)))
             ;; 2. Populate cache, then test busy-p for BOTH 'org-mem-updater and 'org-mem.
             (puthash disk t meta)
             (dolist (jid '(org-mem-updater org-mem))
               (setq busy-id jid)
               (should (funcall busy-p))
               (should-not (funcall ready-p))
               (let ((org-relay-org-mem--non-blocking t))
                 (let ((err (should-error (funcall (plist-get locator :managed) source)
                                          :type 'org-relay-source-error)))
                   (should (eq (plist-get (cddr err) :reason) :org-mem-unready)))))
             ;; 3. Idle + populated cache succeeds in non-blocking mode without await.
             (setq busy-id nil)
             (should-not (funcall busy-p))
             (should (funcall ready-p))
             (let ((org-relay-org-mem--non-blocking t))
               (should (= (length (funcall (plist-get locator :managed) source)) 1)))
             ;; 4. :on-ready subscribes to both scan hooks, ignores unready scans,
             ;;    fires once when ready, and cleans up both hooks.
             (setq busy-id 'org-mem)
             (let* ((fired 0)
                    (unsub (funcall on-ready (lambda () (cl-incf fired)))))
               (should (= (length org-mem-post-full-scan-functions) 1))
               (should (= (length org-mem-post-targeted-scan-functions) 1))
               (run-hook-with-args 'org-mem-post-targeted-scan-functions nil)
               (should (= fired 0))
               (setq busy-id nil)
               (run-hook-with-args 'org-mem-post-targeted-scan-functions nil)
               (should (= fired 1))
               (should (null org-mem-post-full-scan-functions))
               (should (null org-mem-post-targeted-scan-functions))
               (funcall unsub))
             ;; 5. Unsubscribing before ready removes listeners and blocks callback.
             (setq busy-id 'org-mem-updater)
             (let* ((fired 0)
                    (unsub (funcall on-ready (lambda () (cl-incf fired)))))
               (funcall unsub)
               (should (null org-mem-post-full-scan-functions))
               (should (null org-mem-post-targeted-scan-functions))
               (setq busy-id nil)
               (run-hook-with-args 'org-mem-post-full-scan-functions nil)
               (should (= fired 0)))))
         (lambda (_msg _secs)
           (if org-relay-org-mem--non-blocking
               (error "Must not call `org-mem-await' in non-blocking mode")
             t)))))))

(provide 'org-relay-org-test)

;;; org-relay-org-test.el ends here
