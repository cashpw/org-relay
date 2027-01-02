;;; org-relay-model-test.el --- Pure ERT tests for org-relay model and planner -*- lexical-binding: t; -*-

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

;; Pure unit tests for `org-relay-backend' and `org-relay-model' running
;; without loading `org'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org-relay-backend)
(require 'org-relay-model)
(require 'org-relay-test-helpers)

(defvar org-todo-keywords)
(defvar org-relay-conflict-policy)

;;; Helpers local to this test file

(cl-defstruct (org-relay-model-test--bare-backend
               (:constructor org-relay-model-test--bare-backend-create)
               (:copier nil))
  "Minimal struct with zero `org-relay-backend' specializations.")

(defun org-relay-model-test--ctx (&rest source-args)
  "Build a `ctx' plist from SOURCE-ARGS with a default fake backend."
  (let* ((containers (plist-get source-args :containers))
         (cleaned (org-relay--plist-without source-args :containers))
         (name (or (plist-get cleaned :name) 'vikunja))
         (backend (or (plist-get cleaned :backend)
                      (org-relay-test-fake-backend-create)))
         (src (apply #'org-relay-source-create
                     :name name :backend backend cleaned)))
    (list :source src :containers containers)))

;;; Section 1: Load isolation, entry/item helpers

(ert-deftest org-relay-model-loads-without-org ()
  "Layer 0, Layer 1, and pure test helpers must not load `org'."
  (should-not (featurep 'org)))

(ert-deftest org-relay-model-entry-prop-and-archived-p ()
  "Entry helpers handle case-insensitive lookup, nil entries, and all archive signals."
  (let ((normal (org-relay-test-entry
                 :file "/tmp/inbox.org"
                 :tags '("work" "urgent")
                 :properties '(("RELAY_REF" . "vikunja/42") ("EMAIL" . "a@b.test"))))
        (by-file (org-relay-test-entry :file "/tmp/inbox.org_archive"))
        (by-tag (org-relay-test-entry :file "/tmp/inbox.org" :tags '("work" "ARCHIVE")))
        (by-prop (org-relay-test-entry
                  :file "/tmp/inbox.org"
                  :archive-time "2026-12-27 Sun 14:22")))
    (should (equal (org-relay-entry-prop normal "relay_ref") "vikunja/42"))
    (should (equal (org-relay-entry-prop normal "EMAIL") "a@b.test"))
    (should (null (org-relay-entry-prop normal "MISSING")))
    (should (null (org-relay-entry-prop nil "RELAY_REF")))
    (should-not (org-relay-entry-archived-p normal))
    (should-not (org-relay-entry-archived-p nil))
    (should (org-relay-entry-archived-p by-file))
    (should (org-relay-entry-archived-p by-tag))
    (should (org-relay-entry-archived-p by-prop))))

(ert-deftest org-relay-model-item-field-and-set-field ()
  "Item accessors read/write slots and `extras' immutably and reject reserved slots."
  (let* ((orig (org-relay-item-create
                :remote-id "99"
                :revision "rev-1"
                :title "Draft RFC"
                :extras '((email . "old@example.com") (email . "dup@example.com")
                          (phone . "555-0100"))))
         (renamed (org-relay-item-set-field orig 'title "Ship RFC"))
         (updated-email (org-relay-item-set-field orig 'email "new@example.com"))
         (cleared-email (org-relay-item-set-field updated-email 'email nil)))
    ;; Original remains unmutated.
    (should (org-relay-test-item-p orig :title "Draft RFC" :remote-id "99"))
    (should (org-relay-test-item-p renamed :title "Ship RFC" :remote-id "99"))
    ;; Extras update deduplicates keys and preserves siblings.
    (should (equal (org-relay-item-field updated-email 'email) "new@example.com"))
    (should (equal (org-relay-item-field updated-email 'phone) "555-0100"))
    (should (org-relay-test-item-p updated-email
              :extras '(:set ((email . "new@example.com") (phone . "555-0100")))))
    ;; Setting an extra to nil removes the key completely.
    (should (null (org-relay-item-field cleared-email 'email)))
    (should (org-relay-test-item-p cleared-email :extras '((phone . "555-0100"))))
    ;; Reserved metadata slots signal error on read and write.
    (dolist (slot '(remote-id revision read-only-fields extras))
      (should-error (org-relay-item-field orig slot) :type 'error)
      (should-error (org-relay-item-set-field orig slot "x") :type 'error))))

;;; Section 2: Pure Org timestamp parsing & formatting

(ert-deftest org-relay-model-parse-and-format-org-timestamps ()
  "Parse and format active, inactive, timed non-UTC, range, and cookie timestamps."
  ;; Single-day active and inactive dates return :end nil.
  (should (equal (org-relay-parse-org-timestamp "<2026-12-28 Mon>")
                 (list :start (org-relay-test-date "2026-12-28") :end nil)))
  (should (equal (org-relay-parse-org-timestamp "[2026-12-28 Mon]")
                 (list :start (org-relay-test-date "2026-12-28") :end nil)))
  ;; Explicit non-UTC zones +0530 and -0700 must be independent of host TZ.
  (let* ((ist (org-relay-parse-org-timestamp "<2026-12-28 Mon 10:30 ++1w>" "+0530"))
         (mst (org-relay-parse-org-timestamp "<2026-12-28 Mon 10:30 -2d>" "-0700"))
         (ist-expected (org-relay-test-time 2026 12 28 5 0))
         (mst-expected (org-relay-test-time 2026 12 28 17 30)))
    (should (equal ist (list :start ist-expected :end nil)))
    (should (equal mst (list :start mst-expected :end nil)))
    (should (= (- (cdr (plist-get mst :start)) (cdr (plist-get ist :start)))
               45000))
    (should (equal (org-relay-format-org-timestamp ist-expected nil nil "+0530")
                   "<2026-12-28 Mon 10:30>"))
    (should (equal (org-relay-format-org-timestamp ist-expected nil nil "-0700")
                   "<2026-12-27 Sun 22:00>")))
  ;; Same-day time range round-trips cleanly in non-UTC zone.
  (let* ((tr (org-relay-parse-org-timestamp "<2026-12-28 Mon 09:15-11:45>" "+0530"))
         (s (plist-get tr :start))
         (e (plist-get tr :end)))
    (should (equal s (org-relay-test-time 2026 12 28 3 45)))
    (should (equal e (org-relay-test-time 2026 12 28 6 15)))
    (should (equal (org-relay-format-org-timestamp s e nil "+0530")
                   "<2026-12-28 Mon 09:15-11:45>")))
  ;; Multi-day date range (inclusive end > start) vs same-day collapse.
  (should (equal (org-relay-parse-org-timestamp
                  "<2026-12-21 Mon>--<2026-12-29 Tue>")
                 (list :start (org-relay-test-date "2026-12-21")
                       :end (org-relay-test-date "2026-12-29"))))
  (should (equal (org-relay-format-org-timestamp
                  (org-relay-test-date "2026-12-21")
                  (org-relay-test-date "2026-12-29"))
                 "<2026-12-21 Mon>--<2026-12-29 Tue>"))
  (should (equal (org-relay-parse-org-timestamp
                  "<2026-12-28 Mon>--<2026-12-28 Mon>")
                 (list :start (org-relay-test-date "2026-12-28") :end nil)))
  ;; Repeater and warning cookie preservation + DST boundary date safety + nil.
  (should (equal (org-relay-format-org-timestamp
                  (org-relay-test-date "2026-12-29")
                  nil "<2026-12-20 Sun ++2w -4d>")
                 "<2026-12-29 Tue ++2w -4d>"))
  (should (equal (org-relay-format-org-timestamp
                  (org-relay-test-date "2026-03-08")
                  nil "<2026-03-01 Sun .+3d>")
                 "<2026-03-08 Sun .+3d>"))
  (should (equal (org-relay-format-org-timestamp
                  (org-relay-test-date "2026-12-29")
                  nil "<2026-12-20 ++2w>")
                 "<2026-12-29 Tue ++2w>"))
  (should (null (org-relay-format-org-timestamp nil nil "<2026-12-20 Sun ++1w>")))
  (should (null (org-relay-parse-org-timestamp nil)))
  (should (null (org-relay-parse-org-timestamp "<2026-12-28 Mon]"))))

;;; Section 3: Container hierarchy & patch-set-props

(ert-deftest org-relay-model-container-path-and-by-path ()
  "Walk 3-level container paths, guard against cycles, and reject ambiguity."
  (let* ((containers
          '((:id "10" :name "Work" :parent-id nil)
            (:id "23" :name "Backend" :parent-id "10")
            (:id "47" :name "API" :parent-id "23")
            (:id "11" :name "Personal" :parent-id nil)
            (:id "29" :name "Backend" :parent-id "11")
            (:id "c1" :name "CycleA" :parent-id "c2")
            (:id "c2" :name "CycleB" :parent-id "c1")
            (:id "d1" :name "DupRoot" :parent-id nil)
            (:id "d2" :name "DupRoot" :parent-id nil)))
         (ctx (list :containers containers)))
    (should (equal (org-relay-container-path "47" ctx) '("Work" "Backend" "API")))
    (should (equal (org-relay-container-path "29" ctx) '("Personal" "Backend")))
    (should (null (org-relay-container-path "999" ctx)))
    ;; Cycle terminates without infinite recursion.
    (should (equal (org-relay-container-path "c1" ctx) '("CycleB" "CycleA")))
    ;; Inverse lookup resolves unique path and returns nil on missing/ambiguous.
    (should (equal (org-relay-container-by-path '("Work" "Backend") ctx) "23"))
    (should (equal (org-relay-container-by-path '("Personal" "Backend") ctx) "29"))
    (should (null (org-relay-container-by-path '("Work" "Missing") ctx)))
    (should (null (org-relay-container-by-path '("DupRoot") ctx)))))

(ert-deftest org-relay-model-patch-set-props ()
  "Merge properties with import/update nil rules, deduping, and reserved ignores."
  (let ((entry (org-relay-test-entry
                :properties '(("CATEGORY" . "Work") ("OLD_KEY" . "stale")))))
    ;; Import (entry = nil): uppercases, omits nil, ignores reserved sync props.
    (let ((imp (org-relay-patch-set-props
                nil nil '(("category" . "Work>API")
                          ("empty" . nil)
                          ("id" . "forbidden")
                          ("RELAY_REF" . "x/1")
                          ("RELAY_BASE" . "a=12345678")))))
      (should (org-relay-test-patch-p imp
                :keys '(:set (:properties))
                :properties '(("CATEGORY" . "Work>API")))))
    ;; Update: omits unchanged keys (both matching string and absent nil), emits nil removal.
    (let ((upd (org-relay-patch-set-props
                '(:properties (("CATEGORY" . "Initial") ("EXTRA" . "keep")))
                entry
                '(("category" . "Work")
                  ("old_key" . nil)
                  ("absent_key" . nil)
                  ("url" . "https://example.test")))))
      (should (org-relay-test-patch-p upd
                :keys '(:set (:properties))
                :properties '(:set (("EXTRA" . "keep")
                                    ("OLD_KEY" . nil)
                                    ("URL" . "https://example.test"))))))
    ;; All omitted on nil patch returns nil (never (:properties nil)).
    (should (null (org-relay-patch-set-props
                   nil entry '(("CATEGORY" . "Work") ("ABSENT" . nil)
                               ("ID" . "ignored")))))
    ;; All omitted on non-nil patch preserves other slots without :properties key.
    (let* ((orig (list :title "Keep me"))
           (res (org-relay-patch-set-props orig entry '(("CATEGORY" . "Work")))))
      (should (org-relay-test-patch-p res
                :keys '(:set (:title))
                :title "Keep me"
                :properties :omitted))
      (should (equal orig '(:title "Keep me"))))))

;;; Section 4: Trap #2 & default mappers

(ert-deftest org-relay-model-trap2-todo-keywords-outside-org-buffer ()
  "Default entry->item parses global `org-todo-keywords' outside `org-mode' buffers."
  (with-temp-buffer
    (fundamental-mode)
    (should-not (bound-and-true-p org-done-keywords))
    (should-not (featurep 'org))
    (let* ((org-todo-keywords
            '((sequence "TODO(t)" "INPROGRESS(i)" "|" "DONE(d)" "CANCELLED(c)")))
           (ctx-fallback (org-relay-model-test--ctx))
           (ctx-explicit (org-relay-model-test--ctx
                          :map '(:todo-read (("CANCELLED" . :cancelled)
                                             ("TODO" . :in-progress)
                                             (nil . :open)))))
           (to-item (lambda (todo ctx)
                      (org-relay-default-entry->item
                       (org-relay-test-entry :title "T" :todo todo) ctx))))
      (should (org-relay-test-item-p (funcall to-item "INPROGRESS" ctx-fallback) :status :open))
      (should (org-relay-test-item-p (funcall to-item "CANCELLED" ctx-fallback) :status :done))
      (should (org-relay-test-item-p (funcall to-item nil ctx-fallback) :status nil))
      ;; Explicit :todo-read takes precedence over global fallback, including nil key.
      (should (org-relay-test-item-p (funcall to-item "CANCELLED" ctx-explicit) :status :cancelled))
      (should (org-relay-test-item-p (funcall to-item "TODO" ctx-explicit) :status :in-progress))
      (should (org-relay-test-item-p (funcall to-item nil ctx-explicit) :status :open)))))

(ert-deftest org-relay-model-default-mappers ()
  "Default mappers handle priorities, tags, ranges, explicit nil todo, and properties."
  (let* ((map '(:priority ((5 . 0) (4 . 1) (2 . 3))
                :todo-write ((:open . "TODO") (:done . nil))
                :ignored-tags ("ARCHIVE" "unscheduled")
                :properties ((container-id . "PROJECT_ID")
                             (email . "EMAIL")
                             (phone . "PHONE"))))
         (ctx-no-end (org-relay-model-test--ctx
                      :owned-fields '(title status priority tags start due body email phone)
                      :map map))
         (ctx-with-end (org-relay-model-test--ctx
                        :owned-fields '(title status priority tags start end due body
                                              container-id email phone)
                        :map map))
         (entry (org-relay-test-entry
                 :title "Call vendor"
                 :todo "TODO"
                 :priority 1
                 :tags '("ops" "unscheduled" "ARCHIVE")
                 :scheduled "<2026-12-21 Mon ++1w>--<2026-12-23 Wed>"
                 :deadline "<2026-12-29 Tue>"
                 :properties '(("PROJECT_ID" . "23")
                               ("EMAIL" . "v@vendor.test")
                               ("PHONE" . "   \t "))
                 :body "Ask about invoice.")))
    ;; Without `end' owned, scheduled range populates start only.
    (should (org-relay-test-item-p
             (org-relay-default-entry->item entry ctx-no-end)
             :priority 4
             :tags '("ops")
             :start (org-relay-test-date "2026-12-21")
             :end nil
             :due (org-relay-test-date "2026-12-29")
             :extras '((email . "v@vendor.test"))))
    ;; With `end' owned, scheduled range populates start + end, and unmapped priority -> nil.
    (should (org-relay-test-item-p
             (org-relay-default-entry->item
              (org-relay-test-entry :title "Unmapped" :priority 4
                                    :scheduled "<2026-12-21 Mon>--<2026-12-23 Wed>")
              ctx-with-end)
             :priority nil
             :start (org-relay-test-date "2026-12-21")
             :end (org-relay-test-date "2026-12-23")))
    ;; `item->patch': returns nil on nil fields.
    (let ((remote (org-relay-item-create
                   :title "Call vendor"
                   :status :done
                   :priority 2
                   :tags '("finance" "high-priority")
                   :start (org-relay-test-date "2026-12-22")
                   :end (org-relay-test-date "2026-12-24")
                   :due (org-relay-test-date "2026-12-30")
                   :container-id "47"
                   :extras '((phone . "555-0199")))))
      (should (null (org-relay-default-item->patch remote entry nil ctx-with-end)))
      ;; Update patch: explicit :todo nil, mapped priority 2->3, preserved ignored tags,
      ;; :scheduled emitted when only `end' is in fields (keeping ++1w!), email cleared.
      (let ((upd (org-relay-default-item->patch
                  remote entry '(status priority tags end email phone container-id)
                  ctx-with-end)))
        (should (org-relay-test-patch-p upd
                  :keys '(:set (:todo :priority :tags :scheduled :properties))
                  :todo nil
                  :priority 3
                  :tags '(:set ("finance" "high_priority" "unscheduled" "ARCHIVE"))
                  :scheduled "<2026-12-22 Tue ++1w>--<2026-12-24 Thu>"
                  :deadline :omitted
                  :body :omitted
                  :properties '(:set (("PROJECT_ID" . "47")
                                      ("EMAIL" . nil)
                                      ("PHONE" . "555-0199"))))))
      ;; Unmapped backend priority 1 -> explicit :priority nil; import skips nil email.
      (let ((imp (org-relay-default-item->patch
                  (org-relay-item-set-field remote 'priority 1)
                  nil '(priority email phone) ctx-with-end)))
        (should (org-relay-test-patch-p imp
                  :keys '(:set (:priority :properties))
                  :priority nil
                  :todo :omitted
                  :properties '(("PHONE" . "555-0199"))))))))

;;; Section 5: Canonical hashing, narrowing, & dual-hash loop prevention

(ert-deftest org-relay-model-canonical-hashing-and-narrowing ()
  "Hashes normalize text props, print limits, status chains, times, tags, bodies, and alists."
  ;; Text properties stripped.
  (should (equal (org-relay--hash-field 'title (propertize "Ship" 'face 'bold))
                 (org-relay--hash-field 'title "Ship")))
  ;; Caller print-length/print-level must not truncate deep nested values.
  (let* ((deep '((a . ((b . ((c . ("one" "two" "three" "four"))))))
                 (z . 99)))
         (deep2 '((a . ((b . ((c . ("one" "two" "three" "FIVE"))))))
                  (z . 99)))
         (h-full (org-relay--hash-field 'meta deep))
         (h-limited (let ((print-length 2) (print-level 2))
                      (org-relay--hash-field 'meta deep)))
         (h-diff (let ((print-length 2) (print-level 2))
                   (org-relay--hash-field 'meta deep2))))
    (should (equal h-full h-limited))
    (should-not (equal h-limited h-diff)))
  ;; Status narrowing chains, :any pass-through, and nil non-TODO.
  (should (eq (org-relay--narrow-status :in-progress '(:open :done)) :open))
  (should (eq (org-relay--narrow-status :declined '(:open :done)) :done))
  (should (eq (org-relay--narrow-status :declined '(:open :cancelled :done)) :cancelled))
  (should (null (org-relay--narrow-status :blocked '(:open :done))))
  (should (eq (org-relay--narrow-status :triage :any) :triage))
  (should (null (org-relay--narrow-status :open nil)))
  (should (equal (org-relay--hash-field 'status :in-progress '(:open :done))
                 (org-relay--hash-field 'status :open '(:open :done))))
  ;; (:time . N) truncates seconds to minute floor.
  (should (equal (org-relay--hash-field 'due (org-relay-test-time 2026 12 28 10 15 12))
                 (org-relay--hash-field 'due (org-relay-test-time 2026 12 28 10 15 49))))
  (should-not (equal (org-relay--hash-field 'due (org-relay-test-time 2026 12 28 10 15 49))
                     (org-relay--hash-field 'due (org-relay-test-time 2026 12 28 10 16 0))))
  ;; Tag deduplication and sorting.
  (should (equal (org-relay--hash-field 'tags '("zeta" "alpha" "zeta"))
                 (org-relay--hash-field 'tags '("alpha" "zeta"))))
  ;; Body CRLF, trailing blank lines, whitespace-only -> nil.
  (should (equal (org-relay--hash-field 'body "Line 1\r\nLine 2\r\n\r\n  \n")
                 (org-relay--hash-field 'body "Line 1\nLine 2")))
  (should (equal (org-relay--hash-field 'body "   \r\n\t \n")
                 (org-relay--hash-field 'body nil)))
  ;; Alist key order invariance.
  (should (equal (org-relay--hash-field 'meta '((b . 2) (a . 1)))
                 (org-relay--hash-field 'meta '((a . 1) (b . 2))))))

(ert-deftest org-relay-model-dual-hash-detects-either-side-without-loop ()
  "Dual hash `LOCAL8/REMOTE8' stays clean when untouched and catches edits on either side."
  (let* ((ctx (org-relay-model-test--ctx :owned-fields '(title body)))
         (local-base (org-relay-item-create
                      :remote-id "7" :title "Notes" :body "ORG:*bold*"))
         (remote-base (org-relay-item-create
                       :remote-id "7" :title "Notes" :body "**bold**"))
         (clean-entry (org-relay-test-synced-entry local-base
                        :remote-base-item remote-base :ctx ctx :id "id-7"))
         (edited-local (org-relay-test-synced-entry local-base
                         :remote-base-item remote-base :ctx ctx
                         :id "id-7" :body "ORG:*updated*"))
         (edited-remote (org-relay-item-create
                         :remote-id "7" :title "Notes" :body "**changed**")))
    ;; Verify stored baseline genuinely uses dual-hash syntax for `body'.
    (should (string-match-p "body=[0-9a-f]\\{8\\}/[0-9a-f]\\{8\\}"
                            (org-relay-entry-prop clean-entry "RELAY_BASE")))
    ;; Neither side edited -> clean :noop.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list clean-entry) (list remote-base) nil ctx :full))
             :kind :noop :remote-id "7"))
    ;; Local edit only -> pushes body.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list edited-local) (list remote-base) nil ctx :full))
             :kind :update :push '(body) :pull nil))
    ;; Remote edit only -> pulls body.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list clean-entry) (list edited-remote) nil ctx :full))
             :kind :update :push nil :pull '(body)))))

;;; Section 6: Stage 2 integrity, ref parsing, & filtering

(ert-deftest org-relay-model-stage2-integrity-and-filtering ()
  "Split ref on first `/', catch duplicates/malformed state, and honor filters."
  ;; Composite remote-id splits on first slash only.
  (let* ((gcal-ctx (org-relay-model-test--ctx
                    :name 'gcal :owned-fields '(title)))
         (gcal-item (org-relay-item-create
                     :remote-id "cal@group/evt/99" :title "Standup"))
         (gcal-entry (org-relay-test-synced-entry gcal-item :ctx gcal-ctx :id "id-g1")))
    (should (equal (org-relay-entry-prop gcal-entry "RELAY_REF")
                   "gcal/cal@group/evt/99"))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list gcal-entry) (list gcal-item) nil gcal-ctx :full))
             :kind :noop :remote-id "cal@group/evt/99")))
  ;; Malformed baseline rejects uppercase hex and duplicate keys.
  (should (eq (org-relay--parse-baseline "title=ABCDEF01") :malformed))
  (should (eq (org-relay--parse-baseline "title=12345678 title=abcdef01")
              :malformed))
  (let* ((ctx (org-relay-model-test--ctx
               :name 'vikunja
               :owned-fields '(title status)
               :entry-filter (lambda (e _ctx)
                               (not (equal (org-relay-entry-prop e "SKIP") "yes")))))
         (dup-ref-1 (org-relay-test-entry :id "id-r1" :title "Clone 1"
                                          :relay-ref "vikunja/10"))
         (dup-ref-2 (org-relay-test-entry :id "id-r2" :title "Clone 2"
                                          :relay-ref "vikunja/10"))
         (dup-id-1 (org-relay-test-entry :id "id-same" :title "SameID 1"
                                         :relay-ref "vikunja/11"))
         (dup-id-2 (org-relay-test-entry :id "id-same" :title "SameID 2"
                                         :relay-ref "vikunja/12"))
         (no-id (org-relay-test-entry :title "Missing ID" :relay-ref "vikunja/13"))
         (bad-ref (org-relay-test-entry :id "id-bref" :title "Bad ref"
                                        :relay-ref "vikunja/"))
         (bad-base (org-relay-test-entry :id "id-bbase" :title "Bad base"
                                         :relay-ref "vikunja/14"
                                         :relay-base "title=nothex"))
         (foreign (org-relay-test-entry :id "id-for" :title "Foreign"
                                        :relay-ref "other/42"))
         (filtered (org-relay-test-entry :id "id-filt" :title "Filtered"
                                         :relay-ref "vikunja/15"
                                         :properties '(("SKIP" . "yes"))))
         (unlinked (org-relay-test-entry :id "id-exp" :title "Local new"))
         (remotes (list (org-relay-item-create :remote-id "10" :title "Clone" :status :open)
                        (org-relay-item-create :remote-id "20" :title "Open imp" :status :open)
                        (org-relay-item-create :remote-id "21" :title "Prog imp" :status :in-progress)
                        (org-relay-item-create :remote-id "22" :title "Plain imp" :status nil)
                        (org-relay-item-create :remote-id "23" :title "Done skip" :status :done)
                        (org-relay-item-create :remote-id "24" :title "Canc skip" :status :cancelled)
                        (org-relay-item-create :remote-id "25" :title "Decl skip" :status :declined)))
         (ops (org-relay-plan-sync
               (list dup-ref-1 dup-ref-2 dup-id-1 dup-id-2
                     no-id bad-ref bad-base foreign filtered unlinked)
               remotes '("15" "999") ctx :full))
         (errors (cl-remove-if-not (lambda (o) (eq (org-relay-op-kind o) :error)) ops))
         (imports (cl-remove-if-not (lambda (o) (eq (org-relay-op-kind o) :import)) ops)))
    ;; 7 errors: 2 dup-ref + 2 dup-id + 1 missing-id + 1 malformed-ref + 1 malformed-base.
    (should (= (length errors) 7))
    ;; Foreign entry produces zero ops; unlinked deleted ID "999" produces zero ops.
    (should-not (cl-some (lambda (o)
                           (equal (org-relay-entry-prop (org-relay-op-entry o) "ID")
                                  "id-for"))
                         ops))
    ;; Filtered entry emits :noop even though "15" is in deleted-ids.
    (should (org-relay-test-op-p (org-relay-test-op-by ops "15")
              :kind :noop :entry-id "id-filt"))
    ;; Unlinked entry plans :export.
    (should (cl-some (lambda (o)
                       (org-relay-test-op-p o :kind :export :entry-id "id-exp"))
                     ops))
    ;; Errored remote-id "10" must NOT be imported; default import filter imports 20,21,22 only.
    (should (equal (mapcar (lambda (o)
                             (org-relay-item-remote-id (org-relay-op-remote-item o)))
                           imports)
                   '("20" "21" "22")))))

;;; Section 7: 3-way truth table, merges, missing baseline, & conflict policies

(ert-deftest org-relay-model-truth-table-and-missing-baseline ()
  "Verify all 5 3-way truth-table rows and missing `:RELAY_BASE:' behavior."
  (let* ((ctx (org-relay-model-test--ctx :owned-fields '(title priority)))
         (base (org-relay-item-create :remote-id "1" :title "Base" :priority 2))
         (same-edit (org-relay-item-create :remote-id "1" :title "Agreed" :priority 2))
         (rem-edit (org-relay-item-create :remote-id "1" :title "Remote" :priority 2))
         (plan (lambda (remote &rest entry-args)
                 (org-relay-test-only-op
                  (org-relay-plan-sync
                   (list (apply #'org-relay-test-synced-entry base :ctx ctx entry-args))
                   (list remote) nil ctx :full)))))
    ;; Row 1: same/same/same -> :noop.
    (should (org-relay-test-op-p (funcall plan base) :kind :noop :push nil :pull nil))
    ;; Row 2: changed/changed/same -> baseline-only :update.
    (should (org-relay-test-op-p (funcall plan same-edit :title "Agreed")
              :kind :update :push nil :pull nil :org-patch nil))
    ;; Row 3: same/changed/diff -> pull-only :update.
    (should (org-relay-test-op-p (funcall plan rem-edit)
              :kind :update :push nil :pull '(title)))
    ;; Row 4: changed/same/diff -> push-only :update.
    (should (org-relay-test-op-p (funcall plan base :title "Local")
              :kind :update :push '(title) :pull nil))
    ;; Row 5: changed/changed/diff -> :conflict.
    (should (org-relay-test-op-p (funcall plan rem-edit :title "Local")
              :kind :conflict :conflicts '((title "Local" "Remote"))))
    ;; Missing :RELAY_BASE: with matching fields -> baseline-only :update.
    (should (org-relay-test-op-p (funcall plan base :relay-base nil)
              :kind :update :push nil :pull nil))
    ;; Missing :RELAY_BASE: with differing fields -> :conflict.
    (should (org-relay-test-op-p (funcall plan rem-edit :relay-base nil)
              :kind :conflict :conflict-fields '(title)))))

(ert-deftest org-relay-model-merges-non-overlapping-edits-with-dual-hash-body ()
  "Push local priority and pull remote due while lossy dual-hash body stays clean."
  (let* ((ctx (org-relay-model-test--ctx
               :map '(:priority ((4 . 1) (2 . 3))
                      :body-to-org (lambda (s) (concat "ORG:" s))
                      :body-to-remote (lambda (s) (string-remove-prefix "ORG:" s)))))
         (local-base (org-relay-item-create
                      :remote-id "42" :title "Buy dog food" :status :open
                      :priority 2 :due (org-relay-test-date "2026-12-21")
                      :body "ORG:Raw *markdown*"))
         (remote-base (org-relay-item-create
                       :remote-id "42" :title "Buy dog food" :status :open
                       :priority 2 :due (org-relay-test-date "2026-12-21")
                       :body "Raw *markdown*"))
         (entry (org-relay-test-synced-entry local-base
                  :remote-base-item remote-base :ctx ctx
                  :id "id-42" :priority 1 :deadline "<2026-12-21 Mon>"))
         (remote (org-relay-item-create
                  :remote-id "42" :revision "W/\"v9\"" :title "Buy dog food"
                  :status :open :priority 2 :due (org-relay-test-date "2026-12-29")
                  :body "Raw *markdown*"))
         (op (org-relay-test-only-op
              (org-relay-plan-sync (list entry) (list remote) nil ctx :full)))
         (patch (org-relay-default-item->patch
                 remote entry (org-relay-op-pull-fields op) ctx)))
    (should (org-relay-test-op-p op
              :kind :update
              :remote-id "42"
              :push '(:set (priority))
              :pull '(:set (due))
              :conflicts nil
              :warnings nil))
    (should (org-relay-test-patch-p patch
              :keys '(:set (:deadline))
              :deadline "<2026-12-29 Tue>"
              :priority :omitted
              :body :omitted))))

(ert-deftest org-relay-model-conflict-policies ()
  "Honor `:error', `:prefer-local', `:prefer-remote', dynamic default, and per-field fn."
  (let* ((base (org-relay-item-create
                :remote-id "5" :title "Orig" :priority 2
                :due (org-relay-test-date "2026-12-20")))
         (remote (org-relay-item-create
                  :remote-id "5" :title "Remote T" :priority 4
                  :due (org-relay-test-date "2026-12-29")))
         (mk (lambda (policy)
               (let* ((ctx (org-relay-model-test--ctx
                            :owned-fields '(title priority due)
                            :conflict-policy policy))
                      (entry (org-relay-test-synced-entry base :ctx ctx
                               :title "Local T" :priority 1
                               :deadline "<2026-12-25 Fri>")))
                 (org-relay-test-only-op
                  (org-relay-plan-sync (list entry) (list remote) nil ctx :full))))))
    (should (org-relay-test-op-p (funcall mk :error)
              :kind :conflict :conflict-fields '(:set (title priority due))))
    (should (org-relay-test-op-p (funcall mk :prefer-local)
              :kind :update :push '(:set (title priority due)) :pull nil))
    (should (org-relay-test-op-p (funcall mk :prefer-remote)
              :kind :update :push nil :pull '(:set (title priority due))))
    ;; Dynamic `org-relay-conflict-policy' applies when source omits `:conflict-policy'.
    (let ((org-relay-conflict-policy :prefer-remote))
      (should (org-relay-test-op-p (funcall mk nil)
                :kind :update :push nil :pull '(:set (title priority due)))))
    ;; Per-field function resolves title->:local, due->:remote, priority->:error on one item.
    (let ((op (funcall mk (lambda (field _l _r _ctx)
                            (pcase field
                              ('title :local)
                              ('due :remote)
                              ('priority :error))))))
      (should (org-relay-test-op-p op
                :kind :conflict
                :push '(title)
                :pull '(due)
                :conflict-fields '(priority))))))

;;; Section 8: Archive freezing, read-only precedence, & derived patches

(ert-deftest org-relay-model-archive-freezing-and-dirty-archive ()
  "Clean terminal archived entries freeze and preempt deletion; dirty ones still push."
  (let* ((ctx (org-relay-model-test--ctx
               :owned-fields '(title status)
               :map '(:todo-read (("TODO" . :open) ("DONE" . :done)
                                  ("CANCELLED" . :cancelled))
                      :todo-write ((:open . "TODO") (:done . "DONE")
                                   (:cancelled . "CANCELLED")))))
         (term-base (org-relay-item-create
                     :remote-id "30" :title "Old" :status :cancelled))
         ;; Archived with clean narrowed terminal status (CANCELLED -> :done) freezes even
         ;; when missing in :full pull AND listed in deleted-ids.
         (frozen (org-relay-test-synced-entry term-base :ctx ctx
                   :file "/tmp/tasks.org_archive" :todo "CANCELLED"))
         ;; Archived BEFORE syncing DONE completion -> locally dirty -> pushes status!
         (open-base (org-relay-item-create
                     :remote-id "31" :title "Just finished" :status :open))
         (dirty-arch (org-relay-test-synced-entry open-base :ctx ctx
                       :file "/tmp/tasks.org_archive" :todo "DONE"))
         ;; Non-TODO archived entry (no `status' owned) freezes when clean.
         (nontodo-ctx (org-relay-model-test--ctx
                       :backend (org-relay-test-fake-backend-create
                                 :owned-fields '(title email)
                                 :supported-statuses nil)
                       :map '(:properties ((email . "EMAIL")))))
         (contact (org-relay-item-create
                   :remote-id "c1" :title "Ada" :extras '((email . "ada@ex.test"))))
         (frozen-contact (org-relay-test-synced-entry contact :ctx nontodo-ctx
                           :tags '("ARCHIVE"))))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list frozen) nil '("30") ctx :full))
             :kind :noop :remote-id "30"))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list dirty-arch) (list open-base) nil ctx :full))
             :kind :update :push '(status) :pull nil))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list frozen-contact) nil '("c1") nontodo-ctx :full))
             :kind :noop :remote-id "c1"))))

(ert-deftest org-relay-model-read-only-fields-override-conflict-policy ()
  "Read-only fields never push even under `:prefer-local', warning or conflicting instead."
  (let* ((ctx (org-relay-model-test--ctx
               :owned-fields '(title priority due)
               :conflict-policy :prefer-local))
         (base (org-relay-item-create
                :remote-id "8" :title "Event" :priority 2
                :due (org-relay-test-date "2026-12-20")))
         ;; Local edits title (RO), priority (writable), and due (RO).
         ;; Remote edits due (RO) -> both-sides conflict on due; title warns; priority pushes.
         (entry (org-relay-test-synced-entry base :ctx ctx
                  :title "Local Title" :priority 4 :deadline "<2026-12-22 Tue>"))
         (remote-partial-ro (org-relay-item-create
                             :remote-id "8" :read-only-fields '(title due)
                             :title "Event" :priority 2
                             :due (org-relay-test-date "2026-12-28")))
         ;; Local-only edit on RO title + writable priority -> pushes priority only, warns on title.
         (remote-no-due-edit (org-relay-item-create
                              :remote-id "8" :read-only-fields '(title due)
                              :title "Event" :priority 2
                              :due (org-relay-test-date "2026-12-20")))
         (entry-title-prio (org-relay-test-synced-entry base :ctx ctx
                             :title "Local Title" :priority 4))
         ;; Backend read-only-p = t implies :all read-only even with :prefer-local.
         (ro-ctx (org-relay-model-test--ctx
                  :backend (org-relay-test-fake-backend-create :read-only-p t)
                  :owned-fields '(title)
                  :conflict-policy :prefer-local))
         (ro-base (org-relay-item-create :remote-id "9" :title "Feed item"))
         (ro-entry (org-relay-test-synced-entry ro-base :ctx ro-ctx :title "Edited")))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list entry) (list remote-partial-ro) nil ctx :full))
             :kind :conflict
             :push '(priority)
             :conflict-fields '(due)
             :warnings '(:satisfies (lambda (ws) (= (length ws) 1)))))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list entry-title-prio)
                                   (list remote-no-due-edit) nil ctx :full))
             :kind :update
             :push '(priority)
             :pull nil
             :warnings '(:satisfies (lambda (ws)
                                      (and (= (length ws) 1)
                                           (string-search "title" (car ws)))))))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list ro-entry) (list ro-base) nil ro-ctx :full))
             :kind :noop
             :push nil
             :warnings '(:satisfies (lambda (ws) (= (length ws) 1)))))))

(ert-deftest org-relay-model-derived-property-upgrades-noop-to-update ()
  "Clean non-archived items upgrade `:noop' to `:update' when `:item->patch' emits derived props."
  (let* ((containers '((:id "10" :name "Work" :parent-id nil)
                       (:id "23" :name "Backend" :parent-id "10")))
         (item->patch
          (lambda (item entry fields ctx)
            (let* ((patch (org-relay-default-item->patch item entry fields ctx))
                   (path (org-relay-container-path
                          (org-relay-item-container-id item) ctx))
                   (props (when path `(("CATEGORY" . ,(string-join path ">"))))))
              (org-relay-patch-set-props patch entry props))))
         (ctx (org-relay-model-test--ctx
               :owned-fields '(title status)
               :containers containers
               :item->patch item->patch))
         (remote (org-relay-item-create
                  :remote-id "60" :container-id "23" :title "Clean task" :status :open))
         (missing-cat (org-relay-test-synced-entry remote :ctx ctx :id "id-60"))
         (matching-cat (org-relay-test-synced-entry remote :ctx ctx :id "id-60"
                         :properties '(("CATEGORY" . "Work>Backend")))))
    ;; Missing CATEGORY -> upgraded to :update with org-patch.
    (let ((op (org-relay-test-only-op
               (org-relay-plan-sync (list missing-cat) (list remote) nil ctx :full))))
      (should (org-relay-test-op-p op :kind :update :push nil :pull nil))
      (should (org-relay-test-patch-p (org-relay-op-org-patch op)
                :keys '(:set (:properties))
                :properties '(("CATEGORY" . "Work>Backend")))))
    ;; Once CATEGORY matches -> clean :noop.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list matching-cat) (list remote) nil ctx :full))
             :kind :noop :org-patch nil))))

;;; Section 9: Pull kinds (:full / :partial / :delta) & entry-needs-get-p

(ert-deftest org-relay-model-pull-kinds-and-entry-needs-get-p ()
  "Differentiate `:full', `:partial', and `:delta' deletion and selective `get' rules."
  (let* ((ctx (org-relay-model-test--ctx :owned-fields '(title status)))
         (open-base (org-relay-item-create :remote-id "20" :title "Open" :status :open))
         (done-base (org-relay-item-create :remote-id "40" :title "Done" :status :done))
         (e-open (org-relay-test-synced-entry open-base :ctx ctx :id "id-20"))
         (e-frozen (org-relay-test-synced-entry done-base :ctx ctx :id "id-30"
                     :relay-ref "vikunja/30" :file "/tmp/x.org_archive"))
         (e-settled (org-relay-test-synced-entry done-base :ctx ctx :id "id-40"))
         (e-dirty-done (org-relay-test-synced-entry done-base :ctx ctx :id "id-50"
                         :relay-ref "vikunja/50" :title "Edited after done"))
         (ro-ctx (org-relay-model-test--ctx
                  :backend (org-relay-test-fake-backend-create :read-only-p t)
                  :owned-fields '(title status))))
    ;; :full treats absent linked entry as :remote-deleted.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list e-open) nil nil ctx :full))
             :kind :remote-deleted :remote-id "20"))
    ;; :partial keeps absent linked entry as :noop unless in deleted-ids.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list e-open) nil nil ctx :partial))
             :kind :noop :remote-id "20"))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list e-open) nil '("20") ctx :partial))
             :kind :remote-deleted :remote-id "20"))
    ;; :delta keeps absent entry as :noop, deletes explicit deleted-ids.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list e-open) nil nil ctx :delta))
             :kind :noop :remote-id "20"))
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list e-open) nil '("20") ctx :delta))
             :kind :remote-deleted :remote-id "20"))
    ;; Selective `get' predicate (`org-relay--entry-needs-get-p').
    (should-not (org-relay--entry-needs-get-p e-open :full ctx))
    ;; :partial fetches active open and dirty done, skips frozen archive and settled done.
    (should (org-relay--entry-needs-get-p e-open :partial ctx))
    (should-not (org-relay--entry-needs-get-p e-frozen :partial ctx))
    (should-not (org-relay--entry-needs-get-p e-settled :partial ctx))
    (should (org-relay--entry-needs-get-p e-dirty-done :partial ctx))
    ;; :delta fetches locally dirty only, and never fetches on read-only backend.
    (should-not (org-relay--entry-needs-get-p e-open :delta ctx))
    (should-not (org-relay--entry-needs-get-p e-frozen :delta ctx))
    (should (org-relay--entry-needs-get-p e-dirty-done :delta ctx))
    (should-not (org-relay--entry-needs-get-p e-dirty-done :delta ro-ctx))))

;;; Section 10: Stage 4 lossy body guard & overlay-item

(ert-deftest org-relay-model-stage4-lossy-body-tripwire ()
  "Body converters run zero times on `:noop', omitted body, or nil body, and once on pull/push."
  (let* ((to-org-calls 0)
         (to-remote-calls 0)
         (ctx (org-relay-model-test--ctx
               :owned-fields '(title status body)
               :map (list :body-to-org (lambda (s)
                                         (cl-incf to-org-calls)
                                         (concat "ORG:" s))
                          :body-to-remote (lambda (s)
                                            (cl-incf to-remote-calls)
                                            (concat "MD:" s)))))
         (base (org-relay-item-create
                :remote-id "77" :title "Doc" :status :in-progress :body "Hello"))
         (entry (org-relay-test-synced-entry base :ctx ctx :id "id-77")))
    ;; 1. Clean :noop plan invokes zero body converters.
    (should (org-relay-test-op-p
             (org-relay-test-only-op
              (org-relay-plan-sync (list entry) (list base) nil ctx :full))
             :kind :noop))
    (should (= to-org-calls 0))
    (should (= to-remote-calls 0))
    ;; 2. Patching only `title' invokes zero body converters.
    (org-relay-default-item->patch base entry '(title) ctx)
    (should (= to-org-calls 0))
    ;; 3. Patching nil `body' invokes zero body converters.
    (org-relay-default-item->patch
     (org-relay-item-set-field base 'body nil) entry '(body) ctx)
    (should (= to-org-calls 0))
    ;; 4. Patching non-nil `body' invokes :body-to-org exactly once.
    (should (org-relay-test-patch-p
             (org-relay-default-item->patch base entry '(body) ctx)
             :body "ORG:Hello"))
    (should (= to-org-calls 1))
    ;; 5. Overlaying `status' without `body' narrows status and invokes zero :body-to-remote.
    (let ((merged-no-body (org-relay--overlay-item
                           base (org-relay-item-create :remote-id "77" :title "Keep"
                                                       :status :done :body "RemoteMD")
                           '(status) ctx)))
      (should (org-relay-test-item-p merged-no-body
                :title "Keep" :status :open :body "RemoteMD"))
      (should (= to-remote-calls 0)))
    ;; 6. Overlaying nil `body' invokes zero :body-to-remote.
    (org-relay--overlay-item (org-relay-item-set-field base 'body nil)
                             base '(body) ctx)
    (should (= to-remote-calls 0))
    ;; 7. Overlaying non-nil `body' invokes :body-to-remote exactly once.
    (let ((pushed (org-relay--overlay-item base base '(body) ctx)))
      (should (org-relay-test-item-p pushed :body "MD:Hello"))
      (should (= to-remote-calls 1)))))

;;; Section 11: Backend defaults, error hierarchy, source validation, & harness sanity

(ert-deftest org-relay-model-source-create-validation ()
  "Reject reserved item slots, illegal owned-field names, and missing required args."
  (let ((be (org-relay-test-fake-backend-create)))
    (should-error (org-relay-source-create :backend be) :type 'error)
    (should-error (org-relay-source-create :name 'vikunja) :type 'error)
    (should-error (org-relay-source-create :name 'bad/name :backend be) :type 'error)
    (dolist (reserved '(remote-id revision read-only-fields extras))
      (should-error
       (org-relay-source-create :name 'vikunja :backend be
                                :owned-fields (list 'title reserved))
       :type 'error))
    (dolist (bad (list (intern "bad field") (intern "a=b") (intern "a/b")
                       "title" :keyword))
      (should-error
       (org-relay-source-create :name 'vikunja :backend be
                                :owned-fields (list 'title bad))
       :type 'error))))

(ert-deftest org-relay-model-backend-defaults-and-error-hierarchy ()
  "Bare backend signals `:unsupported' source errors and exposes documented defaults."
  (let ((bare (org-relay-model-test--bare-backend-create))
        (item (org-relay-item-create :remote-id "1" :title "T")))
    (should-not (org-relay-backend-read-only-p bare))
    (should (null (org-relay-backend-list-containers bare)))
    (should (equal (org-relay-backend-owned-fields bare)
                   '(title status priority tags start due body)))
    (should (equal (org-relay-backend-supported-statuses bare) '(:open :done)))
    (dolist (thunk (list (lambda () (org-relay-backend-get bare "1"))
                         (lambda () (org-relay-backend-create bare item))
                         (lambda () (org-relay-backend-update bare item item '(title)))
                         (lambda () (org-relay-backend-delete bare "1"))))
      (let ((err (should-error (funcall thunk) :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :unsupported))
        (should (stringp (error-message-string err)))))
    ;; Both error conditions inherit from `org-relay-error' and format cleanly.
    (let ((src-caught (condition-case err
                          (signal 'org-relay-source-error '("Auth expired" :status 401))
                        (org-relay-error err)))
          (item-caught (condition-case err
                           (signal 'org-relay-item-error '("Bad field" :field title))
                         (org-relay-error err))))
      (should (string-search "Auth expired" (error-message-string src-caught)))
      (should (string-search "Bad field" (error-message-string item-caught))))))

(ert-deftest org-relay-model-test-harness-strictness-and-fake-backend ()
  "Verify harness rejects unknown keywords and fake backend logs I/O calls cleanly."
  ;; Unknown spec keyword fails loudly instead of passing vacuously.
  (should-error
   (org-relay-test-op-p (org-relay-op-create :kind :noop) :pus '(title))
   :type 'error)
  (should-error
   (org-relay-test-patch-p '(:title "A") :unknown-key "A")
   :type 'error)
  ;; Fake backend I/O calls, report matcher, and calls-for helper.
  (let* ((be (org-relay-test-fake-backend-create
              :containers '((:id "1" :name "Inbox" :parent-id nil))))
         (created (org-relay-backend-create
                   be (org-relay-item-create :title "New" :status :open)))
         (rid (org-relay-item-remote-id created)))
    (should (equal (org-relay-backend-owned-fields be)
                   '(title status priority tags start due body)))
    (org-relay-backend-list-containers be)
    (should (org-relay-test-item-p (org-relay-backend-get be rid)
              :remote-id rid :title "New" :revision "rev-1"))
    (should (eq (org-relay-backend-delete be rid) :ok))
    (should (eq (org-relay-backend-get be rid) :not-found))
    (should (org-relay-test-calls-p be
              :count 5
              :sequence '(create list-containers get delete get)
              :none '(pull update)
              :has (list :method 'get :remote-id rid)
              :nth (cons 3 (list :method 'delete :remote-id rid))))
    (should (= (length (org-relay-test-calls-for be 'get)) 2))
    (should (org-relay-test-report-p
             (list :source-name 'vikunja
                   :ops (list (org-relay-op-create :kind :noop))
                   :applied nil :conflicts nil :errors nil
                   :warnings nil :unsaved-buffers nil)
             :source-name 'vikunja :clean t :op-counts '(:noop 1)
             :applied-count 0 :unsaved-buffers nil))))

(ert-deftest org-relay-model-backend-lifecycle-and-async-defaults ()
  "Verify default `begin-run', `end-run', and `*-async' backend fallbacks."
  (let* ((bare (org-relay-model-test--bare-backend-create))
         (be (org-relay-test-fake-backend-create
              :containers '((:id "1" :name "Inbox" :parent-id nil))
              :items (list (org-relay-item-create :remote-id "r1" :title "One"))))
         (got-containers nil)
         (got-pull nil)
         (got-item nil)
         (got-err nil))
    (should (null (org-relay-backend-begin-run bare)))
    (should (null (org-relay-backend-end-run bare)))
    ;; Default async methods delegate synchronously to sync generics.
    (should (null (org-relay-backend-list-containers-async
                   be (lambda (c) (setq got-containers c)) #'ignore)))
    (should (equal got-containers '((:id "1" :name "Inbox" :parent-id nil))))
    (should (null (org-relay-backend-pull-async
                   be "c0" (lambda (p) (setq got-pull p)) #'ignore)))
    (should (= (length (plist-get got-pull :items)) 1))
    (should (null (org-relay-backend-get-async
                   be "r1" (lambda (it) (setq got-item it)) #'ignore)))
    (should (org-relay-test-item-p got-item :remote-id "r1" :title "One"))
    ;; Default async methods route signaled errors into on-error.
    (should (null (org-relay-backend-get-async
                   bare "r1" #'ignore (lambda (err) (setq got-err err)))))
    (should (eq (car got-err) 'org-relay-source-error))
    (should (eq (plist-get (cddr got-err) :reason) :unsupported))))

(ert-deftest org-relay-model-source-sync-interval-validation ()
  "Validate `:sync-interval' slot on `org-relay-source-create'."
  (let* ((be (org-relay-test-fake-backend-create))
         (s-nil (org-relay-source-create :name 's1 :backend be))
         (s-int (org-relay-source-create :name 's2 :backend be :sync-interval 900))
         (s-flt (org-relay-source-create :name 's3 :backend be :sync-interval 0.5)))
    (should (null (org-relay-source-sync-interval s-nil)))
    (should (= (org-relay-source-sync-interval s-int) 900))
    (should (= (org-relay-source-sync-interval s-flt) 0.5))
    (dolist (bad '(0 -10 "900" fast))
      (should-error (org-relay-source-create
                     :name 'bad :backend be :sync-interval bad)
                    :type 'error))))

(provide 'org-relay-model-test)

;;; org-relay-model-test.el ends here
