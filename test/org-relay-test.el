;;; org-relay-test.el --- End-to-end sync engine and command tests -*- lexical-binding: t; -*-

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

;; End-to-end ERT tests for `org-relay.el': Stage 1-5 orchestrator,
;; disposable `.eld' cursors, `:partial'/`:delta' selective `get',
;; bounded 412 retries, mid-flight 404s, preflight and `unwind-protect'
;; crash saves, `:remote-delete-policy', read-only and non-TODO sources,
;; `org-trigger-hook' + `org-auto-repeat-maybe', all 8 interactive
;; commands, `org-agenda-mode' `org-hd-marker' support, `dry-run', and
;; load-time purity.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-agenda)
(require 'org-relay)
(require 'org-relay-test-helpers)

;;; Section 1: Minimal inline read-only backend (10 LOC)

(cl-defstruct (org-relay-test-ro-backend
               (:constructor org-relay-test-ro-backend-create)
               (:copier nil))
  "Minimal 1-method read-only backend for testing default write errors."
  items)

(cl-defmethod org-relay-backend-pull ((backend org-relay-test-ro-backend) _cursor)
  (list :kind :full
        :items (mapcar #'org-relay-item-copy
                       (org-relay-test-ro-backend-items backend))
        :deleted-ids nil
        :next-cursor nil))

(cl-defmethod org-relay-backend-read-only-p ((_backend org-relay-test-ro-backend))
  t)

(defun org-relay-test--cursor (&optional source-name)
  "Read the saved cursor for SOURCE-NAME (default `vikunja')."
  (alist-get (or source-name 'vikunja) (org-relay--read-cursors)))

(defun org-relay-test--remote (backend remote-id)
  "Fetch stored `org-relay-item' REMOTE-ID directly from fake BACKEND."
  (gethash remote-id (org-relay-test-fake-backend-items backend)))

;;; Section 2: Full pipeline, dual-hash loop prevention, and target warnings

(ert-deftest org-relay-sync-imports-nested-item-with-dual-hash-no-loop ()
  "Import nested item with derived props and lossy body/tags without looping."
  (let* ((to-org-calls 0)
         (to-remote-calls 0)
         (containers '((:id "10" :name "Work" :parent-id nil)
                       (:id "23" :name "Backend" :parent-id "10")))
         (remote-item (org-relay-item-create
                       :remote-id "42" :revision "rev-1" :container-id "23"
                       :title "Ship v2 API" :status :open :priority 4
                       :tags '("foo bar" "release")
                       :due (org-relay-test-date "2026-12-29")
                       :body "MD **bold** text")))
    (org-relay-test-with-scenario
        (:files '(("inbox.org" ""))
         :remote-items (list remote-item)
         :containers containers
         :map (list :priority '((4 . 1) (2 . 3))
                    :body-to-org (lambda (s)
                                   (cl-incf to-org-calls)
                                   (concat "ORG:" s))
                    :body-to-remote (lambda (s)
                                      (cl-incf to-remote-calls)
                                      (string-remove-prefix "ORG:" s)))
         :source-opts
         (list :item->patch
               (lambda (item entry fields ctx)
                 (let* ((patch (org-relay-default-item->patch
                                item entry fields ctx))
                        (path (org-relay-container-path
                               (org-relay-item-container-id item) ctx))
                        (props (delq nil
                                     (list (when path
                                             (cons "CATEGORY"
                                                   (string-join path ">")))
                                           (when (null entry)
                                             '("CASHPW_ON_DONE" . "archive"))))))
                   (org-relay-patch-set-props patch entry props)))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (setf (org-relay-source-target source)
              (lambda (item ctx)
                (list :file inbox
                      :outline-path (org-relay-container-path
                                     (org-relay-item-container-id item) ctx)
                      :create-missing t)))
        (let ((r1 (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r1
                    :source-name 'vikunja
                    :clean t
                    :op-counts '(:import 1)
                    :applied-count 1))
          (should (= to-org-calls 1))
          (should (= to-remote-calls 0))
          (should (org-relay-test-heading-p (list inbox :title "Ship v2 API")
                    :level 3
                    :outline-path '("Work" "Backend")
                    :todo "TODO"
                    :priority 1
                    :tags '("foo_bar" "release")
                    :deadline "<2026-12-29 Tue>"
                    :body "ORG:MD **bold** text"
                    :relay-ref "vikunja/42"
                    :prop '("ID" . :present)
                    :prop '("CATEGORY" . "Work>Backend")
                    :prop '("CASHPW_ON_DONE" . "archive")
                    :relay-base '(:regexp "tags=[0-9a-f]\\{8\\}/[0-9a-f]\\{8\\}")
                    :relay-base '(:regexp "body=[0-9a-f]\\{8\\}/[0-9a-f]\\{8\\}")))
          ;; Second sync must be a clean :noop with zero body conversions.
          (let ((r2 (org-relay-sync-source 'vikunja)))
            (should (org-relay-test-report-p r2
                      :clean t
                      :op-counts '(:noop 1)
                      :applied-count 0))
            (should (= to-org-calls 1))
            (should (= to-remote-calls 0))
            (should (org-relay-test-calls-p backend
                      :none '(create update delete))))
          ;; Subsequent remote tag change pulls cleanly.
          (org-relay-test-fake-put
           backend
           (org-relay-item-set-field remote-item 'tags '("foo baz" "release")))
          (let ((r3 (org-relay-sync-source 'vikunja)))
            (should (org-relay-test-report-p r3
                      :clean t
                      :op-counts '(:update 1)
                      :applied-count 1))
            (should (org-relay-test-heading-p (list inbox :title "Ship v2 API")
                      :tags '("foo_baz" "release")))
            (should (= to-org-calls 1))))))))

(ert-deftest org-relay-sync-warns-when-import-target-not-scanned ()
  "Warn before importing when resolved `:target' file was not scanned."
  (let ((remote-item (org-relay-item-create
                      :remote-id "77" :title "Stray task" :status :open)))
    (org-relay-test-with-scenario
        (:files '(("inbox.org" ""))
         :remote-items (list remote-item))
      (let ((outside (org-relay-test-vault-file vault "outside.org")))
        (setf (org-relay-source-target source)
              (lambda (_item _ctx) outside))
        (let* ((dry (car (org-relay-dry-run 'vikunja)))
               (real (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p dry
                    :op-counts '(:import 1)
                    :applied-count 0
                    :warnings '(:satisfies
                                (lambda (ws)
                                  (and (= (length ws) 1)
                                       (string-search "outside.org" (car ws)))))))
          (should (org-relay-test-report-p real
                    :op-counts '(:import 1)
                    :applied-count 1
                    :warnings '(:satisfies
                                (lambda (ws)
                                  (and (= (length ws) 1)
                                       (string-search "outside.org" (car ws)))))))
          (should (org-relay-test-heading-p (list outside :title "Stray task")
                    :relay-ref "vikunja/77")))))))

;;; Section 3: Non-overlapping merge, recurring shift, and lossy body push

(ert-deftest org-relay-sync-merges-non-overlapping-edits ()
  "Push local priority and pull remote due in one update, then noop."
  (let* ((base (org-relay-item-create
                :remote-id "42" :revision "rev-1" :title "Buy dog food"
                :status :open :priority 2
                :due (org-relay-test-date "2026-12-21")))
         (remote (org-relay-item-create
                  :remote-id "42" :revision "rev-2" :title "Buy dog food"
                  :status :open :priority 2
                  :due (org-relay-test-date "2026-12-30"))))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :priority 1
                     :title "Buy dog food" :deadline "<2026-12-21 Mon>"
                     :base-item base :source-name 'vikunja)))
         :remote-items (list remote)
         :map '(:priority ((4 . 1) (2 . 3))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (r1 (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r1
                  :clean t
                  :op-counts '(:update 1)
                  :applied-count 1))
        (should (org-relay-test-calls-p backend
                  :has '(:method update :remote-id "42"
                         :changed-fields (priority))))
        (should (org-relay-test-item-p (org-relay-test--remote backend "42")
                  :priority 4
                  :due (org-relay-test-date "2026-12-30")))
        (should (org-relay-test-heading-p (list inbox :id "id-42")
                  :priority 1
                  :deadline "<2026-12-30 Wed>"))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t
                  :op-counts '(:noop 1)
                  :applied-count 0))))))

(ert-deftest org-relay-sync-reconciles-recurring-shift-and-lossy-body-push ()
  "Reconcile server recurring shift and avoid re-pulling lossy pushed body."
  (let* ((to-org-calls 0)
         (to-remote-calls 0)
         (base-local (org-relay-item-create
                      :remote-id "51" :revision "rev-1" :title "Weekly review"
                      :status :open :due (org-relay-test-date "2026-12-21")
                      :body "ORG:old"))
         (base-remote (org-relay-item-create
                       :remote-id "51" :revision "rev-1" :title "Weekly review"
                       :status :open :due (org-relay-test-date "2026-12-21")
                       :body "MD:old")))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-51" :todo "DONE" :title "Weekly review"
                     :deadline "<2026-12-21 Mon>"
                     :closed "[2026-12-21 Mon 10:00]"
                     :body "ORG:updated notes"
                     :base-item base-local :remote-base-item base-remote
                     :source-name 'vikunja)))
         :remote-items (list base-remote)
         :map (list :body-to-org (lambda (s)
                                   (cl-incf to-org-calls)
                                   (concat "ORG:" s))
                    :body-to-remote (lambda (s)
                                      (cl-incf to-remote-calls)
                                      (replace-regexp-in-string
                                       "\\`ORG:" "MD:" s)))
         :backend-opts
         (list :on-update
               (lambda (be item _remote _fields)
                 ;; Server reopens recurring task, shifts due, and wraps HTML.
                 (let ((saved (org-relay-item-copy item)))
                   (setf (org-relay-item-status saved) :open
                         (org-relay-item-due saved)
                         (org-relay-test-date "2026-12-28")
                         (org-relay-item-body saved)
                         (concat "<p>" (org-relay-item-body item) "</p>")
                         (org-relay-item-revision saved) "rev-2")
                   (org-relay-test-fake-put be saved)
                   saved))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (r1 (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r1
                  :clean t
                  :op-counts '(:update 1)
                  :applied-count 1))
        (should (= to-remote-calls 1))
        (should (= to-org-calls 0))
        ;; Status & due reconciled from server; local Org body preserved!
        (should (org-relay-test-heading-p (list inbox :id "id-51")
                  :todo "TODO"
                  :deadline "<2026-12-28 Mon>"
                  :closed nil
                  :body "ORG:updated notes"
                  :relay-base '(:regexp "body=[0-9a-f]\\{8\\}/[0-9a-f]\\{8\\}")))
        ;; Second sync must be :noop with zero body conversions.
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t
                  :op-counts '(:noop 1)
                  :applied-count 0))
        (should (= to-remote-calls 1))
        (should (= to-org-calls 0))))))

;;; Section 4: `:partial' and `:delta' selective `get'

(ert-deftest org-relay-sync-partial-pull-fetches-only-missing-active-and-dirty ()
  "Under `:partial', call `get' only for missing active or dirty headings."
  (let* ((it10 (org-relay-item-create :remote-id "10" :title "Open kept" :status :open))
         (it20 (org-relay-item-create :remote-id "20" :title "Active missing" :status :open))
         (it30 (org-relay-item-create :remote-id "30" :title "Frozen archived" :status :done))
         (it40 (org-relay-item-create :remote-id "40" :title "Settled done" :status :done))
         (it50 (org-relay-item-create :remote-id "50" :title "Done base" :status :done)))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(concat
                     (org-relay-test-org-heading
                      :id "id-10" :todo "TODO" :title "Open kept"
                      :base-item it10 :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-20" :todo "TODO" :title "Active missing"
                      :base-item it20 :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-40" :todo "DONE" :title "Settled done"
                      :base-item it40 :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-50" :todo "DONE" :title "Done edited locally"
                      :base-item it50 :source-name 'vikunja)))
                  ("inbox.org_archive"
                   ,(org-relay-test-org-heading
                     :id "id-30" :todo "DONE" :title "Frozen archived"
                     :base-item it30 :source-name 'vikunja)))
         :remote-items (list it10 it50)
         :pull-kind :partial
         :backend-opts
         (list :on-pull
               (lambda (_be _cursor)
                 ;; Partial pull returns only open item 10.
                 (list :kind :partial :items (list it10)
                       :deleted-ids nil :next-cursor nil))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (report (org-relay-sync-source 'vikunja))
             (get-ids (mapcar (lambda (c) (plist-get c :remote-id))
                              (org-relay-test-calls-for backend 'get))))
        (should (org-relay-test-report-p report
                  :clean t
                  :op-counts '(:noop 3 :remote-deleted 1 :update 1)
                  :applied-count 2))
        (should (equal (sort (copy-sequence get-ids) #'string<)
                       '("20" "50")))
        ;; 20 returned :not-found -> unlinked; 50 pushed title edit.
        (should (org-relay-test-heading-p (list inbox :id "id-20")
                  :relay-ref nil :relay-base nil))
        (should (org-relay-test-item-p (org-relay-test--remote backend "50")
                  :title "Done edited locally"))))))

(ert-deftest org-relay-sync-delta-pull-fetches-only-dirty-and-skips-read-only ()
  "Under `:delta', `get' runs only for dirty non-frozen entries, skipped when RO."
  (let* ((it20 (org-relay-item-create :remote-id "20" :title "Original 20" :status :open))
         (it21 (org-relay-item-create :remote-id "21" :title "Clean 21" :status :open))
         (it30 (org-relay-item-create :remote-id "30" :title "Frozen 30" :status :done))
         (files `(("inbox.org"
                   ,(concat
                     (org-relay-test-org-heading
                      :id "id-20" :todo "TODO" :title "Edited 20"
                      :base-item it20 :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-21" :todo "TODO" :title "Clean 21"
                      :base-item it21 :source-name 'vikunja)))
                  ("inbox.org_archive"
                   ,(org-relay-test-org-heading
                     :id "id-30" :todo "DONE" :title "Frozen 30"
                     :base-item it30 :source-name 'vikunja)))))
    ;; Writable backend: fetches only dirty 20.
    (org-relay-test-with-scenario
        (:files files
         :remote-items (list it20 it21 it30)
         :pull-kind :delta
         :backend-opts
         (list :on-pull
               (lambda (_be _cursor)
                 (list :kind :delta :items nil :deleted-ids nil
                       :next-cursor "d-2"))))
      (let* ((report (org-relay-sync-source 'vikunja))
             (get-ids (mapcar (lambda (c) (plist-get c :remote-id))
                              (org-relay-test-calls-for backend 'get))))
        (should (org-relay-test-report-p report
                  :clean t
                  :op-counts '(:update 1 :noop 2)
                  :applied-count 1))
        (should (equal get-ids '("20")))))
    ;; Read-only backend: zero `get' calls under `:delta'.
    (org-relay-test-with-scenario
        (:files files
         :remote-items (list it20 it21 it30)
         :pull-kind :delta
         :backend-opts
         (list :read-only-p t
               :on-pull
               (lambda (_be _cursor)
                 (list :kind :delta :items nil :deleted-ids nil
                       :next-cursor "d-ro"))))
      (let ((report (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p report
                  :clean t
                  :op-counts '(:noop 3)
                  :applied-count 0))
        (should (org-relay-test-calls-p backend :none '(get update)))))))

;;; Section 5: Cursors and `:cursor-expired'

(ert-deftest org-relay-sync-cursor-lifecycle-and-preservation ()
  "Commit `.eld' cursor only on clean runs with non-nil `:next-cursor'."
  (let* ((it1 (org-relay-item-create :remote-id "1" :title "One" :status :open)))
    ;; 1. :next-cursor nil must never create cursor file.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-1" :todo "TODO" :title "One"
                     :base-item it1 :source-name 'vikunja)))
         :remote-items (list it1)
         :next-cursor nil)
      (should (org-relay-test-report-p (org-relay-sync-source 'vikunja) :clean t))
      (should-not (file-exists-p org-relay-cursor-file)))
    ;; 2. Clean run writes cursor; dry-run, conflict, item-err, source-err keep old.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-1" :todo "TODO" :title "One"
                     :base-item it1 :source-name 'vikunja)))
         :remote-items (list it1)
         :initial-cursor "cur-1"
         :next-cursor "cur-2")
      ;; dry-run keeps cur-1.
      (org-relay-dry-run 'vikunja)
      (should (equal (org-relay-test--cursor) "cur-1"))
      ;; clean run advances cur-1 -> cur-2.
      (let ((r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r :clean t))
        (should (org-relay-test-calls-p backend
                  :has '(:method pull :cursor "cur-1")))
        (should (equal (org-relay-test--cursor) "cur-2")))
      ;; full=t bypasses cur-2 (sends nil) and writes cur-full.
      (setf (org-relay-test-fake-backend-next-cursor backend) "cur-full")
      (let ((r-full (org-relay-sync-source 'vikunja nil t)))
        (should (org-relay-test-report-p r-full :clean t))
        (should (org-relay-test-calls-p backend
                  :has '(:method pull :cursor nil)))
        (should (equal (org-relay-test--cursor) "cur-full")))
      ;; source-error preserves cur-full.
      (setf (org-relay-test-fake-backend-next-cursor backend) "cur-bad"
            (org-relay-test-fake-backend-on-pull backend)
            (lambda (_be _c)
              (signal 'org-relay-source-error '("401 unauthorized" :status 401))))
      (let ((r-err (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r-err :error-scopes '(:source)))
        (should (equal (org-relay-test--cursor) "cur-full")))))
  ;; 3. Conflict and per-item error both block cursor commit.
  (let* ((base (org-relay-item-create :remote-id "9" :title "Base" :status :open))
         (remote-conf (org-relay-item-create :remote-id "9" :title "Remote" :status :open)))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-9" :todo "TODO" :title "Local"
                     :base-item base :source-name 'vikunja)))
         :remote-items (list remote-conf)
         :initial-cursor "cur-safe"
         :next-cursor "cur-blocked")
      (let ((r-conf (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r-conf
                  :clean nil
                  :op-counts '(:conflict 1)
                  :applied-count 0))
        (should (equal (org-relay-test--cursor) "cur-safe"))))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-9" :todo "TODO" :title "Local"
                     :base-item base :source-name 'vikunja)))
         :remote-items (list base)
         :initial-cursor "cur-safe"
         :next-cursor "cur-blocked"
         :backend-opts
         (list :on-update
               (lambda (&rest _)
                 (signal 'org-relay-item-error '("422 invalid" :status 422)))))
      (let ((r-item (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r-item :error-scopes '(:item)))
        (should (equal (org-relay-test--cursor) "cur-safe"))))))

(ert-deftest org-relay-sync-cursor-expired-retries-once-then-errors ()
  "Retry `:cursor-expired' once with nil; second expiry records source error."
  (let ((pulls 0))
    (org-relay-test-with-scenario
        (:files '(("inbox.org" ""))
         :initial-cursor "cur-old"
         :backend-opts
         (list :on-pull
               (lambda (_be cursor)
                 (cl-incf pulls)
                 (if (= pulls 1)
                     :cursor-expired
                   (should (null cursor))
                   (list :kind :full :items nil :deleted-ids nil
                         :next-cursor "cur-fresh")))))
      (let ((r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r :clean t))
        (should (org-relay-test-calls-p backend
                  :sequence '(list-containers pull pull)
                  :nth '(1 :method pull :cursor "cur-old")
                  :nth '(2 :method pull :cursor nil)))
        (should (equal (org-relay-test--cursor) "cur-fresh")))))
  ;; Second :cursor-expired fails source and preserves prior cursor.
  (org-relay-test-with-scenario
      (:files '(("inbox.org" ""))
       :initial-cursor "cur-keep"
       :backend-opts (list :on-pull (lambda (_be _c) :cursor-expired)))
    (let ((r (org-relay-sync-source 'vikunja)))
      (should (org-relay-test-report-p r
                :clean nil
                :error-scopes '(:source)))
      (should (org-relay-test-calls-p backend
                :sequence '(list-containers pull pull)))
      (should (equal (org-relay-test--cursor) "cur-keep")))))

;;; Section 6: Bounded 412 retry and mid-flight 404

(ert-deftest org-relay-sync-retries-412-and-reconciles-recurring-server-shift ()
  "A 412 retries once via `get', reconciles recurring shift, and commits."
  (let* ((attempts 0)
         (base (org-relay-item-create
                :remote-id "42" :revision "rev-1" :title "Water plants"
                :status :open :due (org-relay-test-date "2026-12-21"))))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "DONE" :title "Water plants"
                     :deadline "<2026-12-21 Mon>"
                     :base-item base :source-name 'vikunja)))
         :remote-items (list base)
         :pull-kind :partial
         :next-cursor "cur-2"
         :save-buffers :opened-only
         :backend-opts
         (list :on-update
               (lambda (be _item _remote _fields)
                 (cl-incf attempts)
                 (if (= attempts 1)
                     (progn
                       (org-relay-test-fake-put
                        be
                        (org-relay-item-create
                         :remote-id "42" :revision "rev-2"
                         :title "Water indoor plants" :status :open
                         :due (org-relay-test-date "2026-12-21")))
                       :conflict)
                   (let ((shifted (org-relay-item-create
                                   :remote-id "42" :revision "rev-3"
                                   :title "Water indoor plants" :status :open
                                   :due (org-relay-test-date "2026-12-28"))))
                     (org-relay-test-fake-put be shifted)
                     shifted)))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (report (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p report
                  :source-name 'vikunja
                  :clean t
                  :op-counts '(:update 1)
                  :applied-count 1
                  :unsaved-buffers nil))
        (should (org-relay-test-calls-p backend
                  :sequence '(list-containers pull update get update)
                  :nth '(3 :method get :remote-id "42")))
        (should (org-relay-test-heading-p (list inbox :id "id-42")
                  :todo "TODO"
                  :title "Water indoor plants"
                  :deadline "<2026-12-28 Mon>"
                  :closed nil
                  :relay-ref "vikunja/42"))
        (should (equal (org-relay-test--cursor) "cur-2"))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t
                  :op-counts '(:noop 1)
                  :applied-count 0))))))

(ert-deftest org-relay-sync-412-overlapping-and-persistent-stop-bounded ()
  "412 with overlapping fresh edit or persistent 412 records conflict and stops."
  (let* ((base (org-relay-item-create
                :remote-id "42" :revision "rev-1" :title "Old title"
                :status :open)))
    ;; (a) 412 followed by overlapping remote title edit -> conflict, no 2nd update.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Local title"
                     :base-item base :source-name 'vikunja)))
         :remote-items (list base)
         :initial-cursor "cur-1"
         :next-cursor "cur-2"
         :backend-opts
         (list :on-update
               (lambda (be _item _remote _fields)
                 (org-relay-test-fake-put
                  be
                  (org-relay-item-create
                   :remote-id "42" :revision "rev-2" :title "Remote title"
                   :status :open))
                 :conflict)))
      (let ((r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r :clean nil :applied-count 0))
        (should (= (length (plist-get r :conflicts)) 1))
        (should (org-relay-test-calls-p backend
                  :sequence '(list-containers pull update get)))
        (should (equal (org-relay-test--cursor) "cur-1"))))
    ;; (b) Persistent 412 -> stops after 1 retry (2 updates total).
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Local title"
                     :base-item base :source-name 'vikunja)))
         :remote-items (list base)
         :initial-cursor "cur-1"
         :next-cursor "cur-2"
         :backend-opts (list :on-update (lambda (&rest _) :conflict)))
      (let ((r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r :clean nil :applied-count 0))
        (should (= (length (plist-get r :conflicts)) 1))
        (should (org-relay-test-calls-p backend
                  :sequence '(list-containers pull update get update)))
        (should (equal (org-relay-test--cursor) "cur-1"))))))

(ert-deftest org-relay-sync-mid-flight-404-conflict-and-clean-delete ()
  "Mid-flight 404 preserves local push edits as conflict, unlinks when clean."
  (let* ((base (org-relay-item-create
                :remote-id "42" :revision "rev-1" :title "Task 42"
                :status :open)))
    ;; (a) Mid-flight :not-found on update with push-fields -> :conflict.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Edited locally"
                     :base-item base :source-name 'vikunja)))
         :remote-items (list base)
         :initial-cursor "cur-1"
         :next-cursor "cur-2"
         :backend-opts (list :on-update (lambda (&rest _) :not-found)))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r :clean nil :applied-count 0))
        (should (= (length (plist-get r :conflicts)) 1))
        (should (org-relay-test-heading-p (list inbox :id "id-42")
                  :title "Edited locally"
                  :relay-ref "vikunja/42"))
        (should (equal (org-relay-test--cursor) "cur-1"))))
    ;; (b) 412 retry get -> :not-found when local heading is clean -> :unlink.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   :content ,(org-relay-test-org-heading
                              :id "id-42" :todo "TODO" :title "Edited locally"
                              :base-item base :source-name 'vikunja)
                   :open t))
         :remote-items (list base))
      (let ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (setf (org-relay-test-fake-backend-on-update backend)
              (lambda (be _item _remote _fields)
                ;; Revert local edit so heading is clean before retry get.
                (let ((buf (find-buffer-visiting inbox)))
                  (with-current-buffer buf
                    (goto-char (point-min))
                    (org-relay-org--apply-patch-at-point
                     '(:title "Task 42"))))
                (remhash "42" (org-relay-test-fake-backend-items be))
                :conflict))
        (let ((r (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r :clean t :applied-count 1))
          (should (org-relay-test-heading-p (list inbox :id "id-42")
                    :title "Task 42"
                    :relay-ref nil
                    :relay-base nil)))))))

;;; Section 7: Preflight, save-buffers, unwind-protect, and export markers

(ert-deftest org-relay-sync-preflight-blocks-readonly-and-stale-modtime ()
  "Preflight stops before remote writes on read-only or externally edited files."
  (let* ((base (org-relay-item-create
                :remote-id "1" :title "Before" :status :open)))
    ;; (a) Read-only buffer fails preflight before update.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   :content ,(org-relay-test-org-heading
                              :id "id-1" :todo "TODO" :title "After"
                              :base-item base :source-name 'vikunja)
                   :open t :read-only t))
         :remote-items (list base))
      (let ((r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r
                  :clean nil
                  :applied-count 0
                  :error-scopes '(:item)))
        (should (org-relay-test-calls-p backend :none '(create update delete)))))
    ;; (b) Stale disk modtime fails preflight before update.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   :content ,(org-relay-test-org-heading
                              :id "id-1" :todo "TODO" :title "After"
                              :base-item base :source-name 'vikunja)
                   :open t))
         :remote-items (list base))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (future (time-add (current-time) 120)))
        (with-temp-file inbox
          (insert "* External change\n"))
        (set-file-times inbox future)
        (let ((r (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r
                    :clean nil
                    :applied-count 0
                    :error-scopes '(:item)))
          (should (org-relay-test-calls-p backend
                    :none '(create update delete))))))))

(ert-deftest org-relay-sync-save-buffers-policies ()
  "Verify `:opened-only', `:all', and `:never' buffer save/kill behavior."
  (let* ((base1 (org-relay-item-create :remote-id "1" :title "Old 1" :status :open))
         (base2 (org-relay-item-create :remote-id "2" :title "Old 2" :status :open))
         (rem1 (org-relay-item-create :remote-id "1" :title "New 1" :status :open))
         (rem2 (org-relay-item-create :remote-id "2" :title "New 2" :status :open))
         (mk-files
          (lambda ()
            `(("disk.org"
               ,(org-relay-test-org-heading
                 :id "id-1" :todo "TODO" :title "Old 1"
                 :base-item base1 :source-name 'vikunja))
              ("open.org"
               :content ,(org-relay-test-org-heading
                          :id "id-2" :todo "TODO" :title "Old 2"
                          :base-item base2 :source-name 'vikunja)
               :open t)))))
    ;; :opened-only saves+kills disk.org, leaves open.org dirty in memory.
    (org-relay-test-with-scenario
        (:files (funcall mk-files)
         :remote-items (list rem1 rem2)
         :save-buffers :opened-only)
      (let* ((disk (org-relay-test-vault-file vault "disk.org"))
             (open (org-relay-test-vault-file vault "open.org"))
             (open-buf (find-buffer-visiting open))
             (r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r
                  :clean t
                  :applied-count 2
                  :unsaved-buffers (list open-buf)
                  :saved-files (list disk)))
        (should-not (find-buffer-visiting disk))
        (should (org-relay-test-heading-p (list disk :id "id-1") :title "New 1"))
        (should (buffer-modified-p open-buf))))
    ;; :all saves both and kills sync-opened disk.org.
    (org-relay-test-with-scenario
        (:files (funcall mk-files)
         :remote-items (list rem1 rem2)
         :save-buffers :all)
      (let* ((disk (org-relay-test-vault-file vault "disk.org"))
             (open (org-relay-test-vault-file vault "open.org"))
             (open-buf (find-buffer-visiting open))
             (r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r
                  :clean t
                  :applied-count 2
                  :unsaved-buffers nil
                  :saved-files (list :set (list disk open))))
        (should-not (find-buffer-visiting disk))
        (should-not (buffer-modified-p open-buf))))
    ;; :never leaves both modified in :unsaved-buffers.
    (org-relay-test-with-scenario
        (:files (funcall mk-files)
         :remote-items (list rem1 rem2)
         :save-buffers :never)
      (let* ((disk (org-relay-test-vault-file vault "disk.org"))
             (open (org-relay-test-vault-file vault "open.org"))
             (r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r
                  :clean t
                  :applied-count 2
                  :saved-files nil
                  :unsaved-buffers
                  (list :set (list (find-buffer-visiting disk)
                                   (find-buffer-visiting open)))))))))

(ert-deftest org-relay-sync-unwind-protect-saves-on-source-error-and-quit ()
  "Mid-batch `source-error' and `quit' flush crash-safe saves and keep cursor."
  (let* ((base1 (org-relay-item-create :remote-id "1" :title "One" :status :open))
         (base2 (org-relay-item-create :remote-id "2" :title "Two" :status :open))
         (mk-files
          (lambda (&optional open-first)
            `(("file1.org"
               ,@(when open-first '(:open t))
               :content ,(org-relay-test-org-heading
                          :id "id-1" :todo "TODO" :title "One edited"
                          :base-item base1 :source-name 'vikunja))
              ("file2.org"
               ,(org-relay-test-org-heading
                 :id "id-2" :todo "TODO" :title "Two edited"
                 :base-item base2 :source-name 'vikunja)))))
         (mk-on-update
          (lambda (norm-title err-sym err-data)
            (let ((calls 0))
              (lambda (be item remote _fields)
                (cl-incf calls)
                (if (= calls 1)
                    (let ((saved (org-relay-item-copy item)))
                      (setf (org-relay-item-remote-id saved)
                            (org-relay-item-remote-id remote)
                            (org-relay-item-title saved) norm-title)
                      (org-relay-test-fake-put be saved)
                      saved)
                  (signal err-sym err-data)))))))
    ;; (a) Mid-batch org-relay-source-error on item 2 saves item 1 under :opened-only.
    (org-relay-test-with-scenario
        (:files (funcall mk-files)
         :remote-items (list base1 base2)
         :initial-cursor "cur-prev"
         :next-cursor "cur-next"
         :save-buffers :opened-only
         :backend-opts
         (list :on-update (funcall mk-on-update "One server-norm"
                                   'org-relay-source-error
                                   '("429 rate limit" :status 429))))
      (let* ((f1 (org-relay-test-vault-file vault "file1.org"))
             (r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r
                  :clean nil
                  :applied-count 1
                  :error-scopes '(:source)))
        (should-not (find-buffer-visiting f1))
        (should (org-relay-test-heading-p (list f1 :id "id-1")
                  :title "One server-norm"))
        (should (equal (org-relay-test--cursor) "cur-prev"))))
    ;; (b) Simulated C-g (quit) on item 2 still saves item 1 and keeps prior cursor.
    (org-relay-test-with-scenario
        (:files (funcall mk-files)
         :remote-items (list base1 base2)
         :initial-cursor "cur-prev"
         :next-cursor "cur-next"
         :save-buffers :opened-only
         :backend-opts
         (list :on-update (funcall mk-on-update "One saved before quit"
                                   'quit nil)))
      (let ((f1 (org-relay-test-vault-file vault "file1.org"))
            (quitted nil))
        (condition-case nil
            (org-relay-sync-source 'vikunja)
          (quit (setq quitted t)))
        (should quitted)
        (should-not (find-buffer-visiting f1))
        (should (org-relay-test-heading-p (list f1 :id "id-1")
                  :title "One saved before quit"))
        (should (equal (org-relay-test--cursor) "cur-prev"))))
    ;; (c) Under :all, quit also saves pre-existing modified buffer.
    (org-relay-test-with-scenario
        (:files (funcall mk-files t)
         :remote-items (list base1 base2)
         :save-buffers :all
         :backend-opts
         (list :on-update (funcall mk-on-update "Saved under :all" 'quit nil)))
      (let* ((f1 (org-relay-test-vault-file vault "file1.org"))
             (buf1 (find-buffer-visiting f1))
             (quitted nil))
        (condition-case nil
            (org-relay-sync-source 'vikunja)
          (quit (setq quitted t)))
        (should quitted)
        (should-not (buffer-modified-p buf1))
        (should (org-relay-test-heading-p (list f1 :id "id-1")
                  :title "Saved under :all"))))))

(ert-deftest org-relay-sync-unlinked-export-markers-survive-prior-insertions ()
  "Unlinked `:export' `:pos' hits stay anchored as markers across edits."
  (org-relay-test-with-scenario
      (:files '(("tasks.org" "* TODO First unlinked\n* TODO Second unlinked\n")))
    (let* ((tasks (org-relay-test-vault-file vault "tasks.org"))
           (org-relay-locator
            (list :managed
                  (lambda (_source)
                    (let ((hits nil))
                      (with-temp-buffer
                        (insert-file-contents tasks)
                        (goto-char (point-min))
                        (while (re-search-forward "^\\* " nil t)
                          (push (list :file tasks :id nil
                                      :pos (match-beginning 0))
                                hits)))
                      (nreverse hits)))
                  :by-id #'org-relay-org--by-id-default))
           (r (org-relay-sync-source 'vikunja)))
      (should (org-relay-test-report-p r
                :clean t
                :op-counts '(:export 2)
                :applied-count 2))
      (should (org-relay-test-heading-p (list tasks :title "First unlinked")
                :relay-ref "vikunja/1"
                :prop '("ID" . :present)
                :relay-base :present))
      (should (org-relay-test-heading-p (list tasks :title "Second unlinked")
                :relay-ref "vikunja/2"
                :prop '("ID" . :present)
                :relay-base :present)))))

;;; Section 8: `:remote-delete-policy'

(ert-deftest org-relay-sync-remote-delete-policies ()
  "Verify `:unlink', `:archive', already-archived, `:delete', patch, and nil fn."
  (let* ((base (org-relay-item-create :remote-id "42" :title "Gone" :status :open))
         (run-case
          (lambda (policy heading-extra check-fn)
            (org-relay-test-with-scenario
                (:files `(("inbox.org"
                           ,(apply #'org-relay-test-org-heading
                                   :id "id-42" :todo "TODO" :title "Gone"
                                   :base-item base :source-name 'vikunja
                                   heading-extra)))
                 :remote-delete-policy policy)
              (let ((inbox (org-relay-test-vault-file vault "inbox.org"))
                    (arch (org-relay-test-vault-file vault "inbox.org_archive"))
                    (report (org-relay-sync-source 'vikunja)))
                (should (org-relay-test-report-p report
                          :clean t :op-counts '(:remote-deleted 1)
                          :applied-count 1 :unsaved-buffers nil))
                (funcall check-fn inbox arch))))))
    ;; :unlink
    (funcall run-case :unlink nil
             (lambda (inbox _arch)
               (should (org-relay-test-heading-p (list inbox :id "id-42")
                         :exists t :title "Gone" :relay-ref nil :relay-base nil))))
    ;; :archive moves to sibling archive file and saves+kills sync-opened archive.
    (funcall run-case :archive nil
             (lambda (inbox arch)
               (should (org-relay-test-heading-p (list inbox :id "id-42") :exists nil))
               (should-not (find-buffer-visiting arch))
               (should (org-relay-test-heading-p (list arch :id "id-42")
                         :exists t :title "Gone" :relay-ref nil :relay-base nil))))
    ;; :archive degrades to :unlink if already archived (non-frozen open status).
    (funcall run-case :archive '(:tags ("ARCHIVE"))
             (lambda (inbox arch)
               (should (org-relay-test-heading-p (list inbox :id "id-42")
                         :exists t :relay-ref nil :relay-base nil))
               (should-not (file-exists-p arch))))
    ;; :delete removes subtree.
    (funcall run-case :delete '(:subheadings ("** Child"))
             (lambda (inbox _arch)
               (should (org-relay-test-heading-p (list inbox :id "id-42") :exists nil))))
    ;; Custom fn returning org-patch strips refs then applies patch.
    (funcall run-case
             (lambda (_entry _ctx) '(:todo "CANCELLED" :tags ("orphaned")))
             nil
             (lambda (inbox _arch)
               (should (org-relay-test-heading-p (list inbox :id "id-42")
                         :todo "CANCELLED" :tags '("orphaned")
                         :relay-ref nil :relay-base nil))))
    ;; Custom fn returning nil acts as :unlink.
    (funcall run-case (lambda (_entry _ctx) nil) nil
             (lambda (inbox _arch)
               (should (org-relay-test-heading-p (list inbox :id "id-42")
                         :todo "TODO" :relay-ref nil :relay-base nil))))))

;;; Section 9: Read-only feed and non-TODO property-driven contacts source

(ert-deftest org-relay-sync-read-only-backend-end-to-end ()
  "1-method read-only backend imports, warns on local edits, and refuses writes."
  (let* ((ro-be (org-relay-test-ro-backend-create
                 :items (list (org-relay-item-create
                               :remote-id "feed-1" :title "Release notes"
                               :status :open :body "v2.8.0 shipped")))))
    (org-relay-test-with-scenario
        (:files '(("feed.org" "* TODO Local draft\n"))
         :source-name 'feed
         :backend ro-be)
      (let* ((feed-file (org-relay-test-vault-file vault "feed.org")))
        (setf (org-relay-source-target source) feed-file)
        (let ((r1 (org-relay-sync-source 'feed)))
          (should (org-relay-test-report-p r1
                    :clean t :op-counts '(:import 1) :applied-count 1))
          (should (org-relay-test-heading-p (list feed-file :title "Release notes")
                    :relay-ref "feed/feed-1"))
          ;; Edit imported heading locally -> warning, never pushes.
          (let ((buf (find-file-noselect feed-file)))
            (with-current-buffer buf
              (goto-char (point-min))
              (re-search-forward "Release notes")
              (beginning-of-line)
              (org-relay-org--apply-patch-at-point '(:title "Edited locally")))
            (let ((r2 (org-relay-sync-source 'feed)))
              (should (org-relay-test-report-p r2
                        :op-counts '(:noop 1)
                        :applied-count 0
                        :warnings '(:satisfies (lambda (ws) (= (length ws) 1))))))
            ;; push-new-at-point fails fast with :unsupported BEFORE adding :ID:.
            (with-current-buffer buf
              (goto-char (point-min))
              (let ((err (should-error
                          (org-relay-push-new-at-point 'feed)
                          :type 'org-relay-source-error)))
                (should (eq (plist-get (cddr err) :reason) :unsupported)))
              (should (org-relay-test-heading-p :point
                        :title "Local draft"
                        :prop '("ID" . nil)
                        :relay-ref nil))
              ;; delete-at-point fails fast with :unsupported before touching ref.
              (re-search-forward "Edited locally")
              (beginning-of-line)
              (let ((err (should-error
                          (org-relay-delete-at-point)
                          :type 'org-relay-source-error)))
                (should (eq (plist-get (cddr err) :reason) :unsupported)))
              (should (org-relay-test-heading-p :point
                        :relay-ref "feed/feed-1")))))))))

(ert-deftest org-relay-sync-non-todo-contacts-source ()
  "Non-TODO property-driven source imports plain headings and handles errors."
  (let* ((alice (org-relay-item-create
                 :remote-id "c1" :title "Alice Smith"
                 :body "Met at EmacsConf"
                 :extras '((email . "alice@example.com")
                           (phone . "555-0101"))))
         (bob-bad (org-relay-item-create
                   :remote-id "c2" :title "Bob Bad"
                   :extras '((email . "line1\nline2"))))
         (carol (org-relay-item-create
                 :remote-id "c3" :title "Carol Ok"
                 :extras '((email . "carol@example.com")))))
    (org-relay-test-with-scenario
        (:files '(("contacts.org" ""))
         :source-name 'contacts
         :remote-items (list alice bob-bad carol)
         :owned-fields '(title email phone body)
         :backend-opts '(:owned-fields (title email phone body)
                         :supported-statuses nil)
         :map '(:properties ((email . "EMAIL") (phone . "PHONE"))))
      (let* ((file (org-relay-test-vault-file vault "contacts.org")))
        (setf (org-relay-source-target source) file)
        (let ((r1 (org-relay-sync-source 'contacts)))
          ;; Multi-line email errors per-item while Alice & Carol still import!
          (should (org-relay-test-report-p r1
                    :op-counts '(:import 3)
                    :applied-count 2
                    :error-scopes '(:item)))
          (should (org-relay-test-heading-p (list file :title "Alice Smith")
                    :todo nil
                    :prop '("EMAIL" . "alice@example.com")
                    :prop '("PHONE" . "555-0101")
                    :body "Met at EmacsConf"
                    :relay-ref "contacts/c1"))
          (should (org-relay-test-heading-p (list file :title "Carol Ok")
                    :todo nil
                    :prop '("EMAIL" . "carol@example.com")))
          ;; Remove bad item; edit Alice's EMAIL locally and clear phone remotely.
          (remhash "c2" (org-relay-test-fake-backend-items backend))
          (org-relay-test-fake-put
           backend
           (org-relay-item-set-field alice 'phone nil))
          (let ((buf (find-file-noselect file)))
            (with-current-buffer buf
              (goto-char (point-min))
              (re-search-forward "Alice Smith")
              (beginning-of-line)
              (org-entry-put (point) "EMAIL" "alice@new.example"))
            (let ((r2 (org-relay-sync-source 'contacts)))
              (should (org-relay-test-report-p r2
                        :clean t
                        :op-counts '(:update 1 :noop 1)
                        :applied-count 1))
              (should (org-relay-test-item-p (org-relay-test--remote backend "c1")
                        :extras '((email . "alice@new.example"))))
              (should (org-relay-test-heading-p (list file :title "Alice Smith")
                        :prop '("EMAIL" . "alice@new.example")
                        :prop '("PHONE" . nil))))))))))

;;; Section 10: Trap #4 (`org-trigger-hook` + `org-auto-repeat-maybe`)

(ert-deftest org-relay-trigger-hook-syncs-once-and-guards-repeat-and-errors ()
  "Hook syncs once, skips `org-auto-repeat-maybe', guards, and warns offline."
  (let* ((plain (org-relay-item-create
                 :remote-id "1" :title "Single task" :status :open))
         (rep (org-relay-item-create
               :remote-id "2" :title "Repeat task" :status :open
               :start (org-relay-test-date "2026-12-28"))))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   :content
                   ,(concat
                     "Preamble text before first heading.\n"
                     (org-relay-test-org-heading
                      :id "id-1" :todo "TODO" :title "Single task"
                      :base-item plain :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-2" :todo "TODO" :title "Repeat task"
                      :scheduled "<2026-12-28 Mon ++1w>"
                      :base-item rep :source-name 'vikunja)
                     "* TODO Unlinked task\n")
                   :open t))
         :remote-items (list plain rep))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (buf (find-buffer-visiting inbox))
             (org-trigger-hook (list #'org-relay-sync-item-at-point-maybe)))
        ;; (a) Non-repeating linked heading syncs once with zero list-containers.
        (with-current-buffer buf
          (goto-char (point-min))
          (re-search-forward "Single task")
          (beginning-of-line)
          (org-todo "DONE"))
        (should (org-relay-test-calls-p backend
                  :sequence '(get update)
                  :none '(list-containers)
                  :has '(:method update :remote-id "1" :changed-fields (status))))
        (should (org-relay-test-item-p (org-relay-test--remote backend "1")
                  :status :done))
        ;; (b) Repeating heading suppresses inner org-auto-repeat-maybe call.
        (setf (org-relay-test-fake-backend-calls backend) nil)
        (with-current-buffer buf
          (goto-char (point-min))
          (re-search-forward "Repeat task")
          (beginning-of-line)
          (org-todo "DONE"))
        (should (org-relay-test-calls-p backend
                  :sequence '(get update)
                  :none '(list-containers)
                  :has '(:method update :remote-id "2" :changed-fields (start))))
        (should (org-relay-test-item-p (org-relay-test--remote backend "2")
                  :status :open
                  :start (org-relay-test-date "2027-01-04")))
        ;; (c) All guards return nil with zero backend calls.
        (setf (org-relay-test-fake-backend-calls backend) nil)
        (with-current-buffer buf
          (goto-char (point-min))
          (should-not (org-relay-sync-item-at-point-maybe
                       '(:type todo-state-change)))
          (re-search-forward "Unlinked task")
          (beginning-of-line)
          (should-not (org-relay-sync-item-at-point-maybe
                       (list :type 'todo-state-change :position (point))))
          (re-search-backward "Single task")
          (beginning-of-line)
          (should-not (org-relay-sync-item-at-point-maybe
                       (list :type 'priority-change :position (point))))
          (let ((org-relay--in-sync t))
            (should-not (org-relay-sync-item-at-point-maybe
                         (list :type 'todo-state-change :position (point))))))
        (with-temp-buffer
          (fundamental-mode)
          (should-not (org-relay-sync-item-at-point-maybe
                       '(:type todo-state-change))))
        (should (org-relay-test-calls-p backend :count 0))
        ;; (d) Offline org-relay-source-error warns without aborting org-todo.
        (let ((warnings-seen nil))
          (setf (org-relay-test-fake-backend-on-get backend)
                (lambda (&rest _)
                  (signal 'org-relay-source-error '("Offline: host unreachable"))))
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (type msg &rest _)
                       (push (cons type msg) warnings-seen))))
            (with-current-buffer buf
              (goto-char (point-min))
              (re-search-forward "Single task")
              (beginning-of-line)
              (org-todo "TODO")
              (should (org-relay-test-heading-p :point :todo "TODO"))))
          (should (= (length warnings-seen) 1))
          (should (eq (caar warnings-seen) 'org-relay))
          (should (string-search "Offline" (cdar warnings-seen))))))))

;;; Section 11: Interactive commands, agenda, `dry-run', `sync-all', purity

(ert-deftest org-relay-sync-item-at-point-and-conflict-override ()
  "Single-item sync skips `list-containers' and supports C-u conflict override."
  (let* ((base (org-relay-item-create :remote-id "42" :title "Base" :status :open))
         (remote (org-relay-item-create :remote-id "42" :title "Remote" :status :open)))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   :content ,(concat
                              (org-relay-test-org-heading
                               :id "id-42" :todo "TODO" :title "Local"
                               :base-item base :source-name 'vikunja)
                              "* TODO Unlinked\n")
                   :open t))
         :remote-items (list remote)
         :conflict-policy :error)
      (let ((buf (find-buffer-visiting
                  (org-relay-test-vault-file vault "inbox.org"))))
        (with-current-buffer buf
          ;; Unlinked heading signals user-error.
          (goto-char (point-min))
          (re-search-forward "Unlinked")
          (beginning-of-line)
          (should-error (org-relay-sync-item-at-point) :type 'user-error)
          ;; Default :error records conflict and skips list-containers.
          (goto-char (point-min))
          (let ((r1 (org-relay-sync-item-at-point)))
            (should (org-relay-test-report-p r1
                      :clean nil :op-counts '(:conflict 1) :applied-count 0))
            (should (org-relay-test-calls-p backend
                      :sequence '(get) :none '(list-containers))))
          ;; C-u interactive override (:prefer-local) pushes local title.
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) ":prefer-local")))
            (let* ((current-prefix-arg '(4))
                   (r2 (call-interactively #'org-relay-sync-item-at-point)))
              (should (org-relay-test-report-p r2
                        :clean t :op-counts '(:update 1) :applied-count 1))
              (should (org-relay-test-item-p (org-relay-test--remote backend "42")
                        :title "Local")))))))))

(ert-deftest org-relay-push-new-at-point-precedence-and-reconciliation ()
  "Verify 5-tier container precedence, C-u prompt, and server reconciliation."
  (let* ((containers '((:id "10" :name "Work" :parent-id nil)
                       (:id "23" :name "Backend" :parent-id "10")
                       (:id "30" :name "Inbox" :parent-id nil))))
    (org-relay-test-with-scenario
        (:files '(("inbox.org"
                   :content
                   "* TODO T1 explicit\n* TODO T2 local-item\n* TODO T3 default-name\n* TODO T4 prompt\n* TODO T5 force-prompt\n"
                   :open t))
         :containers containers
         :default-container "Inbox"
         :source-opts
         (list :entry->item
               (lambda (entry ctx)
                 (let ((it (org-relay-default-entry->item entry ctx)))
                   (when (string= (org-relay-entry-title entry) "T2 local-item")
                     (setf (org-relay-item-container-id it) "10"))
                   it))
               :item->patch
               (lambda (item entry fields ctx)
                 (let* ((patch (org-relay-default-item->patch
                                item entry fields ctx))
                        (path (org-relay-container-path
                               (org-relay-item-container-id item) ctx)))
                   (org-relay-patch-set-props
                    patch entry
                    (when path (list (cons "CATEGORY"
                                           (string-join path ">"))))))))
         :backend-opts
         (list :on-create
               (lambda (be item)
                 (let* ((id (number-to-string
                             (org-relay-test-fake-backend-next-id be)))
                        (saved (org-relay-item-copy item)))
                   (cl-incf (org-relay-test-fake-backend-next-id be))
                   (setf (org-relay-item-remote-id saved) id
                         (org-relay-item-revision saved) "rev-1"
                         (org-relay-item-tags saved) '("server tag"))
                   (org-relay-test-fake-put be saved)
                   saved))))
      (let ((buf (find-buffer-visiting
                  (org-relay-test-vault-file vault "inbox.org"))))
        (with-current-buffer buf
          ;; Tier 1: explicit container-id beats local-item and default-container.
          (goto-char (point-min))
          (let ((r1 (org-relay-push-new-at-point 'vikunja "23")))
            (should (org-relay-test-report-p r1 :clean t :applied-count 1))
            (should (org-relay-test-calls-p backend
                      :sequence '(list-containers create)))
            (should (org-relay-test-item-p (org-relay-test--remote backend "1")
                      :container-id "23"))
            ;; Server-populated tag reconciled + derived CATEGORY + dual hash!
            (should (org-relay-test-heading-p :point
                      :tags '("server_tag")
                      :prop '("CATEGORY" . "Work>Backend")
                      :relay-ref "vikunja/1"
                      :relay-base '(:regexp "tags=[0-9a-f]\\{8\\}/[0-9a-f]\\{8\\}")))
            ;; Already-linked heading signals user-error.
            (should-error (org-relay-push-new-at-point 'vikunja)
                          :type 'user-error))
          ;; Tier 2: local-item.container-id ("10") beats :default-container.
          (re-search-forward "T2 local-item")
          (beginning-of-line)
          (org-relay-push-new-at-point 'vikunja)
          (should (org-relay-test-item-p (org-relay-test--remote backend "2")
                    :container-id "10"))
          ;; Tier 3: :default-container name "Inbox" resolves to ID "30".
          (re-search-forward "T3 default-name")
          (beginning-of-line)
          (org-relay-push-new-at-point 'vikunja)
          (should (org-relay-test-item-p (org-relay-test--remote backend "3")
                    :container-id "30"))
          ;; Tier 4: prompt with full "Work > Backend" labels when no default.
          (setf (org-relay-source-default-container source) nil)
          (let ((offered nil))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (setq offered choices)
                         "Work > Backend")))
              (re-search-forward "T4 prompt")
              (beginning-of-line)
              (org-relay-push-new-at-point 'vikunja)
              (should (member "Work > Backend" offered))
              (should (org-relay-test-item-p (org-relay-test--remote backend "4")
                        :container-id "23"))))
          ;; C-u forces prompt even when :default-container is set!
          (setf (org-relay-source-default-container source) "Inbox")
          (let ((prompted nil))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt _choices &rest _)
                         (setq prompted t)
                         "Work > Backend")))
              (re-search-forward "T5 force-prompt")
              (beginning-of-line)
              (let ((current-prefix-arg '(4)))
                (org-relay-push-new-at-point 'vikunja))
              (should prompted)
              (should (org-relay-test-item-p (org-relay-test--remote backend "5")
                        :container-id "23")))))))
    ;; Tier 5: nil when backend returns no containers (no prompt!).
    (org-relay-test-with-scenario
        (:files '(("inbox.org" :content "* TODO Flat task\n" :open t))
         :containers nil)
      (let ((buf (find-buffer-visiting
                  (org-relay-test-vault-file vault "inbox.org"))))
        (with-current-buffer buf
          (goto-char (point-min))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) (error "Should not prompt"))))
            (org-relay-push-new-at-point 'vikunja))
          (should (org-relay-test-item-p (org-relay-test--remote backend "1")
                    :container-id nil)))))))

(ert-deftest org-relay-delete-and-unlink-at-point ()
  "Verify `delete-at-point' confirmation/preflight and local `unlink-at-point'."
  (let* ((it1 (org-relay-item-create :remote-id "1" :title "Del me" :status :open))
         (it2 (org-relay-item-create :remote-id "2" :title "Unlink me" :status :open)))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   :content
                   ,(concat
                     (org-relay-test-org-heading
                      :id "id-1" :todo "TODO" :title "Del me"
                      :base-item it1 :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-2" :todo "TODO" :title "Unlink me"
                      :base-item it2 :source-name 'vikunja))
                   :open t))
         :remote-items (list it1 it2))
      (let ((buf (find-buffer-visiting
                  (org-relay-test-vault-file vault "inbox.org"))))
        (with-current-buffer buf
          (goto-char (point-min))
          ;; Declining y-or-n-p aborts with zero remote calls.
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
            (should-not (org-relay-delete-at-point)))
          (should (org-relay-test-calls-p backend :count 0))
          (should (org-relay-test-heading-p :point :relay-ref "vikunja/1"))
          ;; Read-only buffer fails preflight BEFORE calling backend delete.
          (let ((buffer-read-only t))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
              (should-error (org-relay-delete-at-point)
                            :type 'org-relay-item-error)))
          (should (org-relay-test-calls-p backend :count 0))
          ;; Confirming delete removes remote and strips refs, keeping heading.
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
            (should (eq (org-relay-delete-at-point) :ok)))
          (should (org-relay-test-calls-p backend
                    :sequence '(delete)
                    :has '(:method delete :remote-id "1")))
          (should (org-relay-test-heading-p :point
                    :exists t :title "Del me" :relay-ref nil :relay-base nil))
          ;; unlink-at-point makes zero backend calls and returns nil.
          (setf (org-relay-test-fake-backend-calls backend) nil)
          (re-search-forward "Unlink me")
          (beginning-of-line)
          (should-not (org-relay-unlink-at-point))
          (should (org-relay-test-calls-p backend :count 0))
          (should (org-relay-test-heading-p :point
                    :exists t :title "Unlink me"
                    :relay-ref nil :relay-base nil)))))))

(ert-deftest org-relay-agenda-hd-marker-commands ()
  "All 4 `*-at-point' commands resolve `org-hd-marker' in `org-agenda-mode'."
  (org-relay-test-with-scenario
      (:files '(("inbox.org" :content "* TODO Agenda task\n" :open t)))
    (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
           (org-buf (find-buffer-visiting inbox))
           (hd-marker (with-current-buffer org-buf
                        (goto-char (point-min))
                        (point-marker)))
           (agenda-buf (generate-new-buffer " *org-relay-test-agenda*")))
      (unwind-protect
          (with-current-buffer agenda-buf
            (org-agenda-mode)
            (let ((inhibit-read-only t))
              (insert (propertize "  inbox: TODO Agenda task\n"
                                  'org-hd-marker hd-marker)))
            (goto-char (point-min))
            ;; 1. push-new-at-point
            (should (org-relay-test-report-p
                     (org-relay-push-new-at-point 'vikunja)
                     :clean t :applied-count 1))
            (should (org-relay-test-heading-p (list org-buf :title "Agenda task")
                      :relay-ref "vikunja/1"))
            ;; 2. sync-item-at-point
            (org-relay-test-fake-put
             backend
             (org-relay-item-create
              :remote-id "1" :title "Agenda updated" :status :open))
            (should (org-relay-test-report-p
                     (org-relay-sync-item-at-point)
                     :clean t :applied-count 1))
            (should (org-relay-test-heading-p (list org-buf :title "Agenda updated")
                      :relay-ref "vikunja/1"))
            ;; 3. unlink-at-point, re-push, then 4. delete-at-point
            (should-not (org-relay-unlink-at-point))
            (should (org-relay-test-heading-p (list org-buf :title "Agenda updated")
                      :relay-ref nil))
            (org-relay-push-new-at-point 'vikunja)
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
              (should (eq (org-relay-delete-at-point) :ok)))
            (should (org-relay-test-heading-p (list org-buf :title "Agenda updated")
                      :relay-ref nil)))
        (set-marker hd-marker nil)
        (when (buffer-live-p agenda-buf)
          (kill-buffer agenda-buf))))))

(ert-deftest org-relay-dry-run-and-sync-all-multi-source ()
  "Verify `dry-run' preview buffer (with derived props) and multi-source sync."
  (let* ((it1 (org-relay-item-create
               :remote-id "10" :container-id "1" :title "Clean derived"
               :status :open))
         (it2 (org-relay-item-create
               :remote-id "20" :title "Second source item" :status :open)))
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-10" :todo "TODO" :title "Clean derived"
                     :base-item it1 :source-name 'vikunja)))
         :remote-items (list it1)
         :containers '((:id "1" :name "Work" :parent-id nil))
         :initial-cursor "cur-dry"
         :next-cursor "cur-should-not-write"
         :source-opts
         (list :item->patch
               (lambda (item entry fields ctx)
                 (let ((patch (org-relay-default-item->patch
                               item entry fields ctx)))
                   (org-relay-patch-set-props
                    patch entry '(("CATEGORY" . "Work")))))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (reports (org-relay-dry-run 'vikunja))
             (buf (get-buffer org-relay-report-buffer-name)))
        (should (= (length reports) 1))
        (should (org-relay-test-report-p (car reports)
                  :clean t :op-counts '(:update 1) :applied-count 0))
        (should (org-relay-test-calls-p backend :none '(create update delete)))
        (should (org-relay-test-heading-p (list inbox :id "id-10")
                  :prop '("CATEGORY" . nil)))
        (should (equal (org-relay-test--cursor) "cur-dry"))
        (should (buffer-live-p buf))
        (with-current-buffer buf
          (should (derived-mode-p 'org-relay-report-mode))
          (should buffer-read-only)
          (should (string-search "CATEGORY" (buffer-string)))))
      ;; Multi-source sync-all continues to source 2 if source 1 errors.
      (let* ((be2 (org-relay-test-fake-backend-create :items (list it2)))
             (src2 (org-relay-source-create
                    :name 'other
                    :backend be2
                    :target (org-relay-test-vault-file vault "inbox.org")))
             (org-relay-sources (list source src2)))
        (setf (org-relay-test-fake-backend-on-pull backend)
              (lambda (&rest _)
                (signal 'org-relay-source-error '("Source 1 down"))))
        (let ((reports (org-relay-sync-all)))
          (should (= (length reports) 2))
          (should (org-relay-test-report-p (nth 0 reports)
                    :source-name 'vikunja :error-scopes '(:source)))
          (should (org-relay-test-report-p (nth 1 reports)
                    :source-name 'other :clean t
                    :op-counts '(:import 1) :applied-count 1)))))))

(ert-deftest org-relay-trigger-hook-skips-read-only-non-status-and-unknown-sources ()
  "Trigger hook skips read-only, non-status-owned, and unregistered sources silently."
  (let* ((ro-item (org-relay-item-create :remote-id "r1" :title "Holiday" :status :open))
         (cal-item (org-relay-item-create :remote-id "c1" :title "Standup" :status :open))
         (ro-be (org-relay-test-fake-backend-create :read-only-p t :items (list ro-item)))
         (cal-be (org-relay-test-fake-backend-create :items (list cal-item)
                                                    :owned-fields '(title start end body))))
    (org-relay-test-with-scenario
        (:files `(("cal.org"
                   :open t
                   :content
                   ,(concat
                     (org-relay-test-org-heading
                      :id "id-ro" :todo "TODO" :title "Holiday"
                      :source-name 'ics :base-item ro-item
                      :owned-fields '(title start end body))
                     (org-relay-test-org-heading
                      :id "id-cal" :todo "TODO" :title "Standup"
                      :source-name 'gcal :base-item cal-item
                      :owned-fields '(title start end body))
                     (org-relay-test-org-heading
                      :id "id-unk" :todo "TODO" :title "Disabled"
                      :relay-ref "disabled/99"))))
         :backend cal-be)
      (let* ((cal-file (org-relay-test-vault-file vault "cal.org"))
             (ro-src (org-relay-source-create :name 'ics :backend ro-be :target cal-file))
             (cal-src (org-relay-source-create :name 'gcal :backend cal-be :target cal-file))
             (org-relay-sources (list ro-src cal-src))
             (warnings nil))
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_type msg &rest _) (push msg warnings))))
          (with-current-buffer (find-buffer-visiting cal-file)
            ;; 1. Read-only source: skipped with and without change-plist.
            (org-relay-org--goto-id-in-buffer "id-ro")
            (should-not (org-relay-sync-item-at-point-maybe
                         (list :type 'todo-state-change :position (point-marker))))
            (should-not (org-relay-sync-item-at-point-maybe))
            (should (org-relay-test-calls-p ro-be :none '(get update)))
            ;; 2. Writable source not owning `status': skipped on todo-state-change.
            (org-relay-org--goto-id-in-buffer "id-cal")
            (should-not (org-relay-sync-item-at-point-maybe
                         (list :type 'todo-state-change :position (point-marker))))
            (should (org-relay-test-calls-p cal-be :none '(get update)))
            ;; Manual single-item sync still works on non-status-owned sources.
            (let ((rep (org-relay-sync-item-at-point)))
              (should (org-relay-test-report-p rep :source-name 'gcal :clean t)))
            (should (org-relay-test-calls-p cal-be
                      :count 1
                      :nth '(0 :method get :remote-id "c1")))
            ;; 3. Unregistered source: skipped silently with zero warnings.
            (org-relay-org--goto-id-in-buffer "id-unk")
            (should-not (org-relay-sync-item-at-point-maybe
                         (list :type 'todo-state-change :position (point-marker))))
            (should (null warnings))))))))

(ert-deftest org-relay-load-time-purity ()
  "Requiring `org-relay' and `org-relay-auto' adds zero hooks, timers, or advice."
  (let* ((root (file-name-directory
                (directory-file-name
                 (file-name-directory
                  (or load-file-name
                      (locate-library "org-relay-test")
                      default-directory)))))
         (emacs (expand-file-name invocation-name invocation-directory))
         (probe
          (prin1-to-string
           '(progn
              (require 'org)
              (require 'org-agenda)
              (let ((before (list (copy-sequence org-trigger-hook)
                                  (copy-sequence org-after-todo-state-change-hook)
                                  (copy-sequence after-save-hook)
                                  (copy-sequence org-agenda-mode-hook)
                                  (copy-sequence timer-list)
                                  (copy-sequence timer-idle-list))))
                (require 'org-relay)
                (require 'org-relay-auto)
                (let ((after (list org-trigger-hook
                                   org-after-todo-state-change-hook
                                   after-save-hook
                                   org-agenda-mode-hook
                                   timer-list
                                   timer-idle-list)))
                  (unless (and (equal before after)
                               (null org-relay-after-sync-functions))
                    (error "Load-time side effect detected: %S -> %S (after-sync=%S)"
                           before after org-relay-after-sync-functions))
                  (princ "PURE")))))))
    (with-temp-buffer
      (let ((rc (call-process emacs nil t nil
                              "--batch" "-Q" "-L" root "--eval" probe)))
        (should (= rc 0))
        (should (string= (buffer-string) "PURE"))))))

;;; Section 12: Post-sync hooks, re-entrancy, post-write ops, and save lifecycle

(defun org-relay-test--report-keys (report)
  "Return the sorted list of plist keys present in REPORT."
  (sort (cl-loop for k in report by #'cddr collect k)
        (lambda (a b) (string< (symbol-name a) (symbol-name b)))))

(ert-deftest org-relay-after-sync-hook-dispatch-skips-and-error-isolation ()
  "Verify hook timing, return identity, skips, :depth, error isolation, and quit."
  (let* ((it1 (org-relay-item-create :remote-id "1" :title "From s1" :status :open))
         (it2 (org-relay-item-create :remote-id "2" :title "From s2" :status :open)))
    (org-relay-test-with-scenario
        (:files '(("s1.org" "") ("s2.org" ""))
         :source-name 's1
         :remote-items (list it1)
         :next-cursor "cur-s1")
      (let* ((f1 (org-relay-test-vault-file vault "s1.org"))
             (f2 (org-relay-test-vault-file vault "s2.org"))
             (be2 (org-relay-test-fake-backend-create
                   :items (list it2) :next-cursor "cur-s2"))
             (src2 (org-relay-source-create :name 's2 :backend be2 :target f2))
             (org-relay-sources (list source src2))
             (events nil)
             (seen-reports nil)
             (warnings-seen nil))
        (setf (org-relay-source-target source) f1)
        ;; 1. sync-all (interactive): runs once after save, cursor commit, and render,
        ;;    preserving exact return identity and :depth order.
        (let ((org-relay-after-sync-functions nil))
          (add-hook 'org-relay-after-sync-functions
                    (lambda (rs)
                      (push (list :depth 50
                                  :cursor-s1 (org-relay-test--cursor 's1)
                                  :cursor-s2 (org-relay-test--cursor 's2)
                                  :f1-closed (null (find-buffer-visiting f1))
                                  :report-buf
                                  (and (get-buffer org-relay-report-buffer-name)
                                       (with-current-buffer
                                           org-relay-report-buffer-name
                                         (string-search "Source: s2"
                                                        (buffer-string)))))
                            events)
                      (setq seen-reports rs))
                    50)
          (add-hook 'org-relay-after-sync-functions
                    (lambda (_rs) (push :depth-neg events))
                    -20)
          (cl-letf (((symbol-function 'display-buffer) #'ignore))
            (let ((ret (call-interactively #'org-relay-sync-all)))
              (should (eq ret seen-reports))
              (should (= (length ret) 2))
              (should (eq (car (last events)) :depth-neg))
              (let ((late (car events)))
                (should (equal (plist-get late :cursor-s1) "cur-s1"))
                (should (equal (plist-get late :cursor-s2) "cur-s2"))
                (should (plist-get late :f1-closed))
                (should (plist-get late :report-buf))))))
        ;; 2. sync-source passes exact 1-element (list report) and preserves identity.
        (let ((org-relay-after-sync-functions nil)
              (calls nil))
          (add-hook 'org-relay-after-sync-functions (lambda (rs) (push rs calls)))
          (let ((rep (org-relay-sync-source 's1)))
            (should (= (length calls) 1))
            (should (= (length (car calls)) 1))
            (should (eq (caar calls) rep))))
        ;; 3. Skips on empty org-relay-sources, dry-run, and all 5 *-at-point commands.
        (let ((org-relay-after-sync-functions nil)
              (fired 0))
          (add-hook 'org-relay-after-sync-functions (lambda (_rs) (cl-incf fired)))
          (let ((org-relay-sources nil))
            (should (null (org-relay-sync-all))))
          (org-relay-dry-run)
          (org-relay-sync-all t)
          (org-relay-sync-source 's1 t)
          (let ((buf (find-file-noselect f1)))
            (with-current-buffer buf
              (goto-char (point-min))
              (org-relay-sync-item-at-point)
              (org-relay-sync-item-at-point-maybe
               (list :type 'todo-state-change :position (point-marker)))
              (org-relay-unlink-at-point)
              (org-relay-push-new-at-point 's1)
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                (org-relay-delete-at-point))))
          (should (= fired 0)))
        ;; 4. Stage 1 source error still fires hook with :applied nil.
        (let ((org-relay-after-sync-functions nil)
              (observed nil))
          (setf (org-relay-test-fake-backend-on-pull backend)
                (lambda (&rest _)
                  (signal 'org-relay-source-error '("Auth expired"))))
          (add-hook 'org-relay-after-sync-functions (lambda (rs) (setq observed rs)))
          (let ((rep (org-relay-sync-source 's1)))
            (should (= (length observed) 1))
            (should (eq (car observed) rep))
            (should (null (plist-get rep :applied)))
            (should (org-relay-test-report-p rep :error-scopes '(:source)))))
        ;; 5. Error isolation (debug-on-error nil) and non-nil return do not short-circuit.
        (let ((org-relay-after-sync-functions nil)
              (debug-on-error nil)
              (order nil))
          (setf (org-relay-test-fake-backend-on-pull backend) nil)
          (add-hook 'org-relay-after-sync-functions
                    (lambda (_rs) (push :third order) nil) 30)
          (add-hook 'org-relay-after-sync-functions
                    (lambda (_rs) (push :second-err order) (error "Hook boom")) 20)
          (add-hook 'org-relay-after-sync-functions
                    (lambda (_rs) (push :first-truthy order) 'non-nil-result) 10)
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (type msg &rest _)
                       (push (cons type msg) warnings-seen))))
            (org-relay-sync-source 's1))
          (should (equal (nreverse order) '(:first-truthy :second-err :third)))
          (should (= (length warnings-seen) 1))
          (should (eq (caar warnings-seen) 'org-relay))
          (should (string-search "Hook boom" (cdar warnings-seen))))
        ;; 6. C-g (quit) in a hook propagates cleanly.
        (let ((org-relay-after-sync-functions nil)
              (debug-on-error nil)
              (quitted nil))
          (add-hook 'org-relay-after-sync-functions
                    (lambda (_rs) (signal 'quit nil)))
          (condition-case nil
              (org-relay-sync-source 's1)
            (quit (setq quitted t)))
          (should quitted))))))

(ert-deftest org-relay-reentrant-sync-guard ()
  "Reject live re-entrant sync from hooks, direct --run-source, and after-save."
  (let* ((it1 (org-relay-item-create :remote-id "1" :title "Task 1" :status :open)))
    (org-relay-test-with-scenario
        (:files '(("inbox.org" ""))
         :remote-items (list it1)
         :initial-cursor "cur-1"
         :next-cursor "cur-2")
      ;; 1. Hook calling sync-source / sync-all / --run-source gets :reentrant-sync,
      ;;    emits one warning without recursing, and still runs later hooks.
      (let ((org-relay-after-sync-functions nil)
            (debug-on-error nil)
            (hook-runs 0)
            (later-ran nil)
            (reasons nil)
            (warnings-seen nil)
            (trigger-fired nil))
        (add-hook 'org-relay-after-sync-functions
                  (lambda (_rs)
                    (cl-incf hook-runs)
                    ;; Direct inspection of :reentrant-sync on all 3 entrypoints.
                    (dolist (thunk (list (lambda () (org-relay-sync-all))
                                         (lambda () (org-relay-sync-source 'vikunja))
                                         (lambda () (org-relay--run-source source))))
                      (let ((err (should-error (funcall thunk)
                                               :type 'org-relay-source-error)))
                        (push (plist-get (cddr err) :reason) reasons)))
                    ;; org-relay--in-sync also suppresses trigger-hook re-entry.
                    (setq trigger-fired (org-relay-sync-item-at-point-maybe))
                    ;; Uncaught re-entrant sync must be caught and warned cleanly.
                    (org-relay-sync-source 'vikunja))
                  10)
        (add-hook 'org-relay-after-sync-functions
                  (lambda (_rs) (setq later-ran t))
                  20)
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (type msg &rest _)
                     (push (cons type msg) warnings-seen))))
          (org-relay-sync-source 'vikunja))
        (should (= hook-runs 1))
        (should later-ran)
        (should-not trigger-fired)
        (should (equal reasons '(:reentrant-sync :reentrant-sync :reentrant-sync)))
        (should (= (length warnings-seen) 1))
        (should (string-search "live sync" (cdar warnings-seen)))
        (should (= (length (org-relay-test-calls-for backend 'pull)) 1))))
    ;; 2. Re-entrant sync from after-save-hook during finish-buffers is rejected
    ;;    with :reentrant-sync, captured as :save-error, and blocks cursor commit.
    (org-relay-test-with-scenario
        (:files '(("inbox.org" ""))
         :remote-items (list it1)
         :initial-cursor "cur-1"
         :next-cursor "cur-2")
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (after-save-hook
              (list (lambda ()
                      (when (equal (org-relay--canonical-path (buffer-file-name))
                                   inbox)
                        (org-relay-sync-source 'vikunja)))))
             (rep (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p rep
                  :saved-files (list inbox)
                  :error-scopes '(:source)))
        (should (eq (plist-get (plist-get (car (plist-get rep :errors)) :detail)
                               :reason)
                    :save-error))
        (should (string-search "reentrant-sync"
                               (plist-get (car (plist-get rep :errors)) :message)))
        (should (= (length (org-relay-test-calls-for backend 'pull)) 1))
        (should (equal (org-relay-test--cursor) "cur-1"))))))

(ert-deftest org-relay-applied-ops-post-write-state-and-pure-planned-ops ()
  "Verify 8-key report shape and post-write `:applied' vs pure `:ops' state."
  (let* ((expected-keys '(:applied :conflicts :errors :ops :saved-files
                          :source-name :unsaved-buffers :warnings))
         (imp-item (org-relay-item-create
                    :remote-id "imp-1" :revision "r1"
                    :title "Imported meeting" :status :open))
         (upd-base (org-relay-item-create
                    :remote-id "upd-1" :revision "r1"
                    :title "Before title" :status :open
                    :extras '((eligible . nil))))
         (upd-remote-pull (org-relay-item-create
                           :remote-id "upd-2" :revision "r2"
                           :title "Pulled title" :status :open))
         (upd-pull-base (org-relay-item-create
                         :remote-id "upd-2" :revision "r1"
                         :title "Old pulled" :status :open))
         (del-base (org-relay-item-create
                    :remote-id "del-1" :revision "r1"
                    :title "Deleted remote" :status :open)))
    ;; 1. Batch :import, :update (push + pull), and :remote-deleted.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(concat
                     (org-relay-test-org-heading
                      :id "id-upd-1" :todo "TODO" :title "Local edited"
                      :props '(("ELIGIBLE" . "old-val"))
                      :base-item upd-base :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-upd-2" :todo "TODO" :title "Old pulled"
                      :base-item upd-pull-base :source-name 'vikunja)
                     (org-relay-test-org-heading
                      :id "id-del-1" :todo "TODO" :title "Deleted remote"
                      :base-item del-base :source-name 'vikunja))))
         :remote-items (list imp-item upd-base upd-remote-pull)
         :remote-delete-policy :delete
         :source-opts
         (list :item->patch
               (lambda (item entry fields ctx)
                 (let ((patch (org-relay-default-item->patch
                               item entry fields ctx)))
                   (if (equal (org-relay-item-remote-id item) "upd-1")
                       (org-relay-patch-set-props
                        patch entry '(("ELIGIBLE" . "new-val")))
                     patch))))
         :backend-opts
         (list :on-update
               (lambda (be item remote _fields)
                 (let ((saved (org-relay-item-copy item)))
                   (setf (org-relay-item-remote-id saved)
                         (org-relay-item-remote-id remote)
                         (org-relay-item-revision saved) "rev-server-99"
                         (org-relay-item-title saved) "Server canonical")
                   (org-relay-test-fake-put be saved)
                   saved))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (rep (org-relay-sync-source 'vikunja))
             (ops (plist-get rep :ops))
             (applied (plist-get rep :applied)))
        (should (equal (org-relay-test--report-keys rep) expected-keys))
        (should (org-relay-test-report-p rep
                  :clean t
                  :op-counts '(:import 1 :update 2 :remote-deleted 1)
                  :applied-count 4
                  :saved-files (list inbox)))
        ;; :import -> pure :ops (entry nil), post-write :applied (minted ID/REF/BASE/file).
        (let* ((plan-imp (org-relay-test-op-by ops "imp-1"))
               (app-imp (org-relay-test-op-by applied "imp-1"))
               (app-entry (org-relay-op-entry app-imp)))
          (should (null (org-relay-op-entry plan-imp)))
          (should (org-relay-entry-p app-entry))
          (should (equal (org-relay-entry-file app-entry) inbox))
          (should (stringp (org-relay-entry-prop app-entry "ID")))
          (should (equal (org-relay-entry-prop app-entry "RELAY_REF")
                         "vikunja/imp-1"))
          (should (stringp (org-relay-entry-prop app-entry "RELAY_BASE")))
          (should (org-relay-test-heading-p
                    (list inbox :id (org-relay-entry-prop app-entry "ID"))
                    :relay-base (org-relay-entry-prop app-entry "RELAY_BASE"))))
        ;; Pushed :update -> keeps pre-write entry (old ELIGIBLE/title) + saved-item!
        (let* ((plan-u1 (org-relay-test-op-by ops "upd-1"))
               (app-u1 (org-relay-test-op-by applied "upd-1")))
          (should (equal (org-relay-item-revision (org-relay-op-remote-item plan-u1))
                         "r1"))
          (should (equal (org-relay-entry-title (org-relay-op-entry app-u1))
                         "Local edited"))
          (should (equal (org-relay-entry-prop (org-relay-op-entry app-u1) "ELIGIBLE")
                         "old-val"))
          (should (equal (org-relay-item-revision (org-relay-op-remote-item app-u1))
                         "rev-server-99"))
          (should (equal (org-relay-item-title (org-relay-op-remote-item app-u1))
                         "Server canonical"))
          (should (org-relay-test-heading-p (list inbox :id "id-upd-1")
                    :title "Server canonical"
                    :prop '("ELIGIBLE" . "new-val"))))
        ;; Pulled :update -> keeps pre-write entry and pulled remote-item.
        (let ((app-u2 (org-relay-test-op-by applied "upd-2")))
          (should (equal (org-relay-entry-title (org-relay-op-entry app-u2))
                         "Old pulled"))
          (should (equal (org-relay-item-title (org-relay-op-remote-item app-u2))
                         "Pulled title")))
        ;; :remote-deleted -> retains pre-delete entry (:ID:, :RELAY_REF:, :file).
        (let ((app-del (org-relay-test-op-by applied "del-1")))
          (should (equal (org-relay-entry-prop (org-relay-op-entry app-del) "ID")
                         "id-del-1"))
          (should (equal (org-relay-entry-prop (org-relay-op-entry app-del) "RELAY_REF")
                         "vikunja/del-1"))
          (should (equal (org-relay-entry-file (org-relay-op-entry app-del))
                         inbox)))))
    ;; 2. Batch :export and push-new-at-point + sync-item-at-point 8-key shape.
    (org-relay-test-with-scenario
        (:files '(("export.org" "* TODO Batch export\n")
                  ("push.org" :open t :content "* TODO Push at point\n")))
      (let* ((exp-file (org-relay-test-vault-file vault "export.org"))
             (push-file (org-relay-test-vault-file vault "push.org"))
             (org-relay-locator
              (list :managed
                    (lambda (_src)
                      (list (list :file exp-file :id nil :pos 1)))
                    :by-id #'org-relay-org--by-id-default))
             (rep-exp (org-relay-sync-source 'vikunja))
             (plan-exp (car (plist-get rep-exp :ops)))
             (app-exp (car (plist-get rep-exp :applied))))
        (should (org-relay-test-report-p rep-exp
                  :clean t :op-counts '(:export 1) :applied-count 1
                  :saved-files (list exp-file)))
        ;; Planned :ops stays pure (no :RELAY_REF:, remote-item nil).
        (should (null (org-relay-op-remote-item plan-exp)))
        (should (null (org-relay-entry-prop (org-relay-op-entry plan-exp) "RELAY_REF")))
        ;; Applied :export carries post-write entry and saved-item!
        (should (org-relay-test-item-p (org-relay-op-remote-item app-exp)
                  :remote-id "1" :revision "rev-1"))
        (let ((e (org-relay-op-entry app-exp)))
          (should (equal (org-relay-entry-file e) exp-file))
          (should (stringp (org-relay-entry-prop e "ID")))
          (should (equal (org-relay-entry-prop e "RELAY_REF") "vikunja/1"))
          (should (stringp (org-relay-entry-prop e "RELAY_BASE"))))
        ;; push-new-at-point: pure :ops + post-write :applied + 8 keys.
        (with-current-buffer (find-buffer-visiting push-file)
          (goto-char (point-min))
          (let* ((rep-push (org-relay-push-new-at-point 'vikunja))
                 (p-op (car (plist-get rep-push :ops)))
                 (a-op (car (plist-get rep-push :applied))))
            (should (equal (org-relay-test--report-keys rep-push) expected-keys))
            (should (null (org-relay-op-remote-item p-op)))
            (should (null (org-relay-entry-prop (org-relay-op-entry p-op) "RELAY_REF")))
            (should (org-relay-test-item-p (org-relay-op-remote-item a-op)
                      :remote-id "2" :revision "rev-2"))
            (should (equal (org-relay-entry-file (org-relay-op-entry a-op))
                           push-file))
            (should (stringp (org-relay-entry-prop (org-relay-op-entry a-op) "ID")))
            (should (equal (org-relay-entry-prop (org-relay-op-entry a-op) "RELAY_REF")
                           "vikunja/2"))
            (should (stringp (org-relay-entry-prop (org-relay-op-entry a-op)
                                                   "RELAY_BASE")))
            ;; sync-item-at-point also returns the exact 8-key report shape.
            (let ((rep-one (org-relay-sync-item-at-point)))
              (should (equal (org-relay-test--report-keys rep-one)
                             expected-keys)))))))))

(ert-deftest org-relay-saved-files-archive-and-save-error-lifecycle ()
  "Verify :saved-files, untouched dirty buffers, archive policies, and save errors."
  (let* ((base1 (org-relay-item-create :remote-id "1" :title "Item 1" :status :open))
         (base2 (org-relay-item-create :remote-id "2" :title "Item 2" :status :open))
         (rem1 (org-relay-item-create :remote-id "1" :title "New 1" :status :open))
         (rem2 (org-relay-item-create :remote-id "2" :title "New 2" :status :open))
         (h1 (org-relay-test-org-heading
              :id "id-1" :todo "TODO" :title "Item 1"
              :base-item base1 :source-name 'vikunja)))
    ;; 1. Unrelated pre-existing dirty buffer is NOT saved under :all and NOT reported
    ;;    on :noop (batch or at-point) or failed update.
    (org-relay-test-with-scenario
        (:files `(("dirty.org"
                   :open t
                   :content ,h1
                   :modified ,(concat h1 "* Unrelated user draft\n")))
         :remote-items (list base1)
         :save-buffers :all)
      (let* ((dirty-file (org-relay-test-vault-file vault "dirty.org"))
             (dirty-buf (find-buffer-visiting dirty-file)))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t :op-counts '(:noop 1) :applied-count 0
                  :unsaved-buffers nil :saved-files nil))
        (should (buffer-modified-p dirty-buf))
        (with-current-buffer dirty-buf
          (goto-char (point-min))
          (should (org-relay-test-report-p (org-relay-sync-item-at-point)
                    :clean t :op-counts '(:noop 1) :applied-count 0
                    :unsaved-buffers nil :saved-files nil))
          (should (buffer-modified-p dirty-buf)))
        ;; Backend item error on an edited heading also leaves dirty buffer unsaved.
        (with-current-buffer dirty-buf
          (goto-char (point-min))
          (org-relay-org--apply-patch-at-point '(:title "Edited local")))
        (setf (org-relay-test-fake-backend-on-update backend)
              (lambda (&rest _)
                (signal 'org-relay-item-error '("422 validation failed"))))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :applied-count 0
                  :error-scopes '(:item)
                  :unsaved-buffers nil
                  :saved-files nil))
        (should (buffer-modified-p dirty-buf))
        ;; Dry-run also reports :saved-files nil.
        (should (org-relay-test-report-p (car (org-relay-dry-run 'vikunja))
                  :saved-files nil))))
    ;; 2. Archive policy obeys :never, :opened-only, and :all for new and open archives.
    ;;    (a) :never leaves both source and newly opened archive unsaved in memory.
    (org-relay-test-with-scenario
        (:files `(("inbox.org" ,h1))
         :remote-delete-policy :archive
         :save-buffers :never)
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (arch (org-relay-test-vault-file vault "inbox.org_archive"))
             (rep (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p rep
                  :clean t :applied-count 1 :saved-files nil
                  :unsaved-buffers
                  (list :set (list (find-buffer-visiting inbox)
                                   (find-buffer-visiting arch)))))
        (should-not (file-exists-p arch))))
    ;;    (b) :opened-only with newly opened archive reports both files in :saved-files.
    (org-relay-test-with-scenario
        (:files `(("inbox.org" ,h1))
         :remote-delete-policy :archive
         :save-buffers :opened-only)
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (arch (org-relay-test-vault-file vault "inbox.org_archive"))
             (rep (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p rep
                  :clean t :applied-count 1 :unsaved-buffers nil
                  :saved-files (list :set (list inbox arch))))
        (should-not (find-buffer-visiting arch))))
    ;;    (c) Pre-existing open archive buffer obeys :opened-only (unsaved) and :all (saved).
    (org-relay-test-with-scenario
        (:files `(("inbox.org" ,h1)
                  ("inbox.org_archive" :open t :content ""))
         :remote-delete-policy :archive
         :save-buffers :opened-only)
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (arch (org-relay-test-vault-file vault "inbox.org_archive"))
             (arch-buf (find-buffer-visiting arch))
             (rep (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p rep
                  :clean t :applied-count 1
                  :unsaved-buffers (list arch-buf)
                  :saved-files (list inbox)))
        (should (buffer-modified-p arch-buf))))
    (org-relay-test-with-scenario
        (:files `(("inbox.org" ,h1)
                  ("inbox.org_archive" :open t :content ""))
         :remote-delete-policy :archive
         :save-buffers :all)
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (arch (org-relay-test-vault-file vault "inbox.org_archive"))
             (arch-buf (find-buffer-visiting arch))
             (rep (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p rep
                  :clean t :applied-count 1
                  :unsaved-buffers nil
                  :saved-files (list :set (list inbox arch))))
        (should (buffer-live-p arch-buf))
        (should-not (buffer-modified-p arch-buf))))
    ;; 3. Save error isolates failed buffer, saves sibling, blocks cursor, and
    ;;    warns in org-relay-delete-at-point.
    (org-relay-test-with-scenario
        (:files `(("f1.org" ,h1)
                  ("f2.org"
                   ,(org-relay-test-org-heading
                     :id "id-2" :todo "TODO" :title "Item 2"
                     :base-item base2 :source-name 'vikunja)))
         :remote-items (list rem1 rem2)
         :initial-cursor "cur-safe"
         :next-cursor "cur-blocked"
         :save-buffers :opened-only)
      (let* ((f1 (org-relay-test-vault-file vault "f1.org"))
             (f2 (org-relay-test-vault-file vault "f2.org")))
        (cl-letf* ((orig-save (symbol-function 'save-buffer))
                   ((symbol-function 'save-buffer)
                    (lambda (&rest args)
                      (when (equal (org-relay--canonical-path (buffer-file-name))
                                   f1)
                        (signal 'file-error '("Read-only filesystem")))
                      (apply orig-save args))))
          (let* ((rep (org-relay-sync-source 'vikunja))
                 (f1-buf (find-buffer-visiting f1)))
            (should (buffer-live-p f1-buf))
            (should (buffer-modified-p f1-buf))
            (should-not (find-buffer-visiting f2))
            (should (org-relay-test-report-p rep
                      :applied-count 2
                      :unsaved-buffers (list f1-buf)
                      :saved-files (list f2)
                      :error-scopes '(:source)))
            (should (eq (plist-get (plist-get (car (plist-get rep :errors)) :detail)
                                   :reason)
                        :save-error))
            (should (org-relay-test-heading-p (list f2 :id "id-2") :title "New 2"))
            (should (equal (org-relay-test--cursor) "cur-safe"))
            ;; org-relay-delete-at-point still returns :ok and emits display-warning.
            (let ((org-relay-save-buffers :all)
                  (warnings-seen nil))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                        ((symbol-function 'display-warning)
                         (lambda (type msg &rest _)
                           (push (cons type msg) warnings-seen))))
                (with-current-buffer f1-buf
                  (goto-char (point-min))
                  (should (eq (org-relay-delete-at-point) :ok))))
              (should (= (length warnings-seen) 1))
              (should (eq (caar warnings-seen) 'org-relay))
              (should (string-search "Read-only filesystem"
                                     (cdar warnings-seen))))))))))

(ert-deftest org-relay-412-retry-noop-warning-collection ()
  "Collect 412-retry `next-op' warnings across `:noop' and `:applied' outcomes."
  (let* ((base (org-relay-item-create
                :remote-id "42" :revision "rev-1" :title "Old title"
                :status :open :due (org-relay-test-date "2026-12-21")))
         (h42 (org-relay-test-org-heading
               :id "id-42" :todo "TODO" :title "Edited title"
               :deadline "<2026-12-21 Mon>"
               :base-item base :source-name 'vikunja))
         (conflict-with
          (lambda (rev due)
            (lambda (be _item _remote _fields)
              (org-relay-test-fake-put
               be
               (org-relay-item-create
                :remote-id "42" :revision rev :read-only-fields '(title)
                :title "Old title" :status :open
                :due (org-relay-test-date due)))
              :conflict)))
         (ro-warn '(:satisfies
                    (lambda (ws)
                      (and (= (length ws) 1)
                           (string-search "read-only" (car ws)))))))
    ;; 1. Batch sync-source: 412 -> fresh item has title read-only -> :noop with warning.
    (org-relay-test-with-scenario
        (:files `(("inbox.org" ,h42))
         :remote-items (list base)
         :backend-opts
         (list :on-update (funcall conflict-with "rev-2" "2026-12-21")))
      (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                :applied-count 0 :errors nil :warnings ro-warn)))
    ;; 2. sync-item-at-point: collects 412-retry warnings on BOTH :noop and :applied.
    (org-relay-test-with-scenario
        (:files `(("inbox.org" :open t :content ,h42))
         :remote-items (list base))
      (let ((buf (find-buffer-visiting
                  (org-relay-test-vault-file vault "inbox.org"))))
        ;; (a) 412 -> :noop with warning.
        (setf (org-relay-test-fake-backend-on-update backend)
              (funcall conflict-with "rev-2" "2026-12-21"))
        (with-current-buffer buf
          (goto-char (point-min))
          (should (org-relay-test-report-p (org-relay-sync-item-at-point)
                    :applied-count 0 :errors nil :warnings ro-warn)))
        ;; (b) 412 -> pull-only :applied with read-only warning on local title edit.
        (org-relay-test-fake-put backend base)
        (setf (org-relay-test-fake-backend-on-update backend)
              (funcall conflict-with "rev-3" "2026-12-30"))
        (with-current-buffer buf
          (goto-char (point-min))
          (should (org-relay-test-report-p (org-relay-sync-item-at-point)
                    :applied-count 1 :errors nil :warnings ro-warn)))))))

;;; Section 13: Stage 1-4 re-entrancy, push budget, trigger queue, and async runner

(ert-deftest org-relay-stage1-4-reentrancy-and-single-item-cancel-active-async ()
  "Stage 1-4 binds `org-relay--in-sync', brackets `begin-run'/`end-run', and `*-at-point' cancels async."
  (let* ((base (org-relay-item-create :remote-id "1" :title "Task 1" :status :open))
         (h1 (org-relay-test-org-heading
              :id "id-1" :todo "TODO" :title "Task 1"
              :base-item base :source-name 'vikunja)))
    (org-relay-test-with-scenario
        (:files `(("inbox.org" :open t :content ,h1)
                  ("new.org" :open t :content "* TODO Unlinked\n"))
         :remote-items (list base))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (inbox-buf (find-buffer-visiting inbox))
             (new-buf (find-buffer-visiting (org-relay-test-vault-file vault "new.org")))
             (lifecycle nil)
             (stage1-reasons nil))
        (setf (org-relay-test-fake-backend-on-begin-run backend)
              (lambda (_be) (push 'begin lifecycle))
              (org-relay-test-fake-backend-on-end-run backend)
              (lambda (_be) (push 'end lifecycle))
              (org-relay-test-fake-backend-on-pull backend)
              (lambda (_be _cur)
                (should org-relay--in-sync)
                (with-current-buffer inbox-buf
                  (goto-char (point-min))
                  (dolist (thunk (list (lambda () (org-relay-sync-all))
                                       (lambda () (org-relay-sync-source 'vikunja))
                                       (lambda () (org-relay-sync-all-async))
                                       (lambda () (org-relay-sync-source-async 'vikunja))
                                       (lambda () (org-relay-sync-item-at-point))
                                       (lambda () (org-relay-delete-at-point))
                                       (lambda () (org-relay-unlink-at-point))))
                    (let ((err (should-error (funcall thunk)
                                             :type 'org-relay-source-error)))
                      (push (plist-get (cddr err) :reason) stage1-reasons))))
                (with-current-buffer new-buf
                  (goto-char (point-min))
                  (let ((err (should-error (org-relay-push-new-at-point 'vikunja)
                                           :type 'org-relay-source-error)))
                    (push (plist-get (cddr err) :reason) stage1-reasons)))
                (list :kind :full :items (list base) :deleted-ids nil :next-cursor nil)))
        (org-relay-sync-source 'vikunja)
        (should (equal (nreverse lifecycle) '(begin end)))
        (should (= (length stage1-reasons) 8))
        (should (cl-every (lambda (r) (eq r :reentrant-sync)) stage1-reasons))
        ;; Single-item commands cancel active async run for the source (firing :on-cancel).
        (setf (org-relay-test-fake-backend-on-pull backend) nil
              (org-relay-test-fake-backend-on-pull-async backend)
              (lambda (_be _cur _ok _err) (lambda () nil)))
        (dolist (action
                 (list
                  (lambda ()
                    (with-current-buffer inbox-buf
                      (goto-char (point-min))
                      (org-relay-sync-item-at-point)))
                  (lambda ()
                    (with-current-buffer new-buf
                      (goto-char (point-min))
                      (org-relay-push-new-at-point 'vikunja)))
                  (lambda ()
                    (with-current-buffer inbox-buf
                      (goto-char (point-min))
                      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                        (org-relay-delete-at-point))))
                  (lambda ()
                    (with-current-buffer new-buf
                      (goto-char (point-min))
                      (org-relay-unlink-at-point)))))
          (let ((on-cancel-fired nil))
            (org-relay--run-source-async
             source :on-cancel (lambda () (setq on-cancel-fired t)))
            (should (org-relay--source-async-active-p 'vikunja))
            (funcall action)
            (should on-cancel-fired)
            (should-not (org-relay--source-async-active-p 'vikunja))))))))

(ert-deftest org-relay-stage5-push-budget-and-8-key-report ()
  "Stage 5 push budget defers excess pushes, continues local imports, gates cursor, keeps 8 keys."
  (let* ((expected-keys '(:applied :conflicts :errors :ops :saved-files
                          :source-name :unsaved-buffers :warnings))
         (b1 (org-relay-item-create :remote-id "1" :title "Old 1" :status :open))
         (b2 (org-relay-item-create :remote-id "2" :title "Old 2" :status :open))
         (imp (org-relay-item-create :remote-id "3" :title "Remote new" :status :open))
         (h1 (org-relay-test-org-heading
              :id "id-1" :todo "TODO" :title "Edited 1"
              :base-item b1 :source-name 'vikunja))
         (h2 (org-relay-test-org-heading
              :id "id-2" :todo "TODO" :title "Edited 2"
              :base-item b2 :source-name 'vikunja))
         (clock 100.0))
    (org-relay-test-with-scenario
        (:files `(("inbox.org" ,(concat h1 h2)))
         :remote-items (list b1 b2 imp)
         :initial-cursor "cur-0"
         :next-cursor "cur-1"
         :backend-opts
         (list :on-update
               (lambda (be item remote _fields)
                 (setq clock (+ clock 12.0))
                 (let ((saved (org-relay-item-copy item)))
                   (setf (org-relay-item-remote-id saved)
                         (org-relay-item-remote-id remote)
                         (org-relay-item-revision saved) "rev-pushed")
                   (org-relay-test-fake-put be saved)
                   saved))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (org-relay--now-fn (lambda () clock))
             (org-relay-push-budget-seconds 10)
             (rep1 (org-relay-sync-source 'vikunja)))
        ;; Exact 8-key report plist preserved.
        (should (equal (org-relay-test--report-keys rep1) expected-keys))
        ;; 1st push ran (took 12s >= 10s budget), 2nd push deferred, pure-local import STILL ran!
        (should (= (length (org-relay-test-calls-for backend 'update)) 1))
        (should (= (length (plist-get rep1 :applied)) 2))
        (should (cl-some (lambda (w) (string-search "deferred 1 push" w))
                         (plist-get rep1 :warnings)))
        ;; Cursor NOT advanced because a push was deferred.
        (should (equal (org-relay-test--cursor) "cur-0"))
        ;; Imported item is saved on disk.
        (should (org-relay-test-heading-p (list inbox :title "Remote new")
                  :exists t))
        ;; Next sync with no budget finishes the deferred 2nd push and commits cursor.
        (let* ((org-relay-push-budget-seconds nil)
               (rep2 (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p rep2 :clean t :applied-count 1))
          (should (= (length (org-relay-test-calls-for backend 'update)) 2))
          (should (equal (org-relay-test--cursor) "cur-1")))))))

(ert-deftest org-relay-trigger-mutation-queue-kill-done-412-and-anti-resurrection ()
  "Queued `KILL'/`DONE' trigger mutations drain pre-Stage-3 with narrowing, 412 retry, and anti-resurrection."
  (let* ((it1 (org-relay-item-create :remote-id "1" :revision "r1"
                                     :title "Kill me" :status :open))
         (it2 (org-relay-item-create :remote-id "2" :revision "r1"
                                     :title "Archive me" :status :open))
         (h1 (org-relay-test-org-heading
              :id "id-1" :todo "TODO" :title "Kill me"
              :base-item it1 :source-name 'vikunja))
         (h2 (org-relay-test-org-heading
              :id "id-2" :todo "TODO" :title "Archive me"
              :base-item it2 :source-name 'vikunja)))
    ;; 1. Async runner: KILL cut subtree -> narrows :cancelled -> :done, 412 retries, no resurrection!
    ;;    DONE still present in inbox -> dropped from queue and pushed by Stage 3!
    (org-relay-test-with-scenario
        (:files `(("inbox.org" :open t
                   :content ,(concat "#+TODO: TODO(t) | DONE(d) KILL(k)\n" h1 h2)))
         :remote-items (list it1 it2)
         :map '(:todo-read (("TODO" . :open) ("DONE" . :done) ("KILL" . :cancelled))
                :todo-write ((:open . "TODO") (:done . "DONE") (:cancelled . "KILL"))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (buf (find-buffer-visiting inbox))
             (pending-pull-ok nil)
             (conflict-once t)
             (pushed-statuses nil)
             (done-report nil))
        (setf (org-relay-test-fake-backend-on-pull-async backend)
              (lambda (_be _cur on-ok _on-err)
                (setq pending-pull-ok on-ok)
                (lambda () nil))
              (org-relay-test-fake-backend-on-update backend)
              (lambda (be item remote _fields)
                (let ((rid (org-relay-item-remote-id remote)))
                  (if (and (equal rid "1") conflict-once)
                      (progn
                        (setq conflict-once nil)
                        (org-relay-test-fake-put
                         be (org-relay-item-create
                             :remote-id "1" :revision "r2"
                             :title "Kill me" :status :open))
                        :conflict)
                    (push (cons rid (org-relay-item-status item)) pushed-statuses)
                    (let ((saved (org-relay-item-copy item)))
                      (setf (org-relay-item-remote-id saved) rid
                            (org-relay-item-revision saved) "r3")
                      (org-relay-test-fake-put be saved)
                      saved)))))
        (org-relay--run-source-async
         source :on-done (lambda (r) (setq done-report r)))
        (should (org-relay--source-async-active-p 'vikunja))
        ;; User changes h1 -> KILL (coalescing twice!) then cuts subtree, and marks h2 -> DONE.
        (with-current-buffer buf
          (org-relay-org--goto-id-in-buffer "id-1")
          (org-relay-org--apply-patch-at-point '(:todo "DONE"))
          (should (eq (org-relay-sync-item-at-point-maybe
                       (list :type 'todo-state-change :position (point-marker)
                             :from "TODO" :to "DONE"))
                      :queued))
          (org-relay-org--apply-patch-at-point '(:todo "KILL"))
          (should (eq (org-relay-sync-item-at-point-maybe
                       (list :type 'todo-state-change :position (point-marker)
                             :from "DONE" :to "KILL"))
                      :queued))
          ;; Coalesced to 1 entry for rid "1".
          (should (= (org-relay--pending-trigger-count 'vikunja) 1))
          ;; Cut the KILL subtree (simulating Doom org-cut-subtree advice).
          (let ((beg (point))
                (end (save-excursion (org-end-of-subtree t t) (point))))
            (delete-region beg end))
          ;; Mark h2 DONE and keep heading in buffer.
          (org-relay-org--goto-id-in-buffer "id-2")
          (org-relay-org--apply-patch-at-point '(:todo "DONE"))
          (should (eq (org-relay-sync-item-at-point-maybe
                       (list :type 'todo-state-change :position (point-marker)
                             :from "TODO" :to "DONE"))
                      :queued))
          (should (= (org-relay--pending-trigger-count 'vikunja) 2)))
        ;; Complete async pull (still returning it1 as :open from before KILL!).
        (funcall pending-pull-ok
                 (list :kind :full :items (list it1 it2)
                       :deleted-ids nil :next-cursor nil))
        (should done-report)
        (should (= (org-relay--pending-trigger-count 'vikunja) 0))
        ;; Both rid "1" (narrowed :cancelled -> :done after 412 retry!) and rid "2" pushed :done.
        (should (equal (cdr (assoc "1" pushed-statuses)) :done))
        (should (equal (cdr (assoc "2" pushed-statuses)) :done))
        ;; Cut heading "1" was NOT resurrected into inbox.org!
        (should (org-relay-test-heading-p (list buf :title "Kill me") :exists nil))))
    ;; 2. Transient push failure retains queued KILL mutation, filters rid from all-remote
    ;;    (preventing resurrection), and sync runner drains it cleanly once backend recovers!
    (org-relay-test-with-scenario
        (:files `(("inbox.org" :open t
                   :content ,(concat "#+TODO: TODO(t) | DONE(d) KILL(k)\n" h1)))
         :remote-items (list it1)
         :map '(:todo-read (("TODO" . :open) ("DONE" . :done) ("KILL" . :cancelled))
                :todo-write ((:open . "TODO") (:done . "DONE") (:cancelled . "KILL"))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (buf (find-buffer-visiting inbox))
             (pending-pull-ok nil)
             (fail-update t)
             (done-report nil))
        (setf (org-relay-test-fake-backend-on-pull-async backend)
              (lambda (_be _cur on-ok _on-err)
                (setq pending-pull-ok on-ok)
                (lambda () nil))
              (org-relay-test-fake-backend-on-update backend)
              (lambda (be item remote _fields)
                (when fail-update
                  (signal 'org-relay-source-error
                          '("Offline" :reason :transport)))
                (let ((saved (org-relay-item-copy item)))
                  (setf (org-relay-item-remote-id saved)
                        (org-relay-item-remote-id remote)
                        (org-relay-item-revision saved) "r-fixed")
                  (org-relay-test-fake-put be saved)
                  saved)))
        (org-relay--run-source-async
         source :on-done (lambda (r) (setq done-report r)))
        (with-current-buffer buf
          (org-relay-org--goto-id-in-buffer "id-1")
          (org-relay-org--apply-patch-at-point '(:todo "KILL"))
          (should (eq (org-relay-sync-item-at-point-maybe
                       (list :type 'todo-state-change :position (point-marker)))
                      :queued))
          (let ((beg (point))
                (end (save-excursion (org-end-of-subtree t t) (point))))
            (delete-region beg end)))
        (funcall pending-pull-ok
                 (list :kind :full :items (list it1)
                       :deleted-ids nil :next-cursor nil))
        ;; Retained in queue with attempts=1, warning emitted, and NOT resurrected!
        (should (= (org-relay--pending-trigger-count 'vikunja) 1))
        (should (cl-some (lambda (w) (string-search "Deferred queued trigger" w))
                         (plist-get done-report :warnings)))
        (should (org-relay-test-heading-p (list buf :title "Kill me") :exists nil))
        ;; Backend recovers; SYNC org-relay-sync-source drains queue pre-Stage-3!
        (setq fail-update nil)
        (let ((sync-rep (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p sync-rep :clean t :applied-count 0))
          (should (= (org-relay--pending-trigger-count 'vikunja) 0))
          (should (eq (org-relay-item-status (org-relay-backend-get backend "1"))
                      :done))
          (should (org-relay-test-heading-p (list buf :title "Kill me") :exists nil)))))
    ;; 3. Step A error prunes present headings while retaining cut headings.
    (org-relay-test-with-scenario
        (:files `(("inbox.org" :open t :content ,(concat h1 h2)))
         :remote-items (list it1 it2))
      (let* ((buf (find-buffer-visiting (org-relay-test-vault-file vault "inbox.org")))
             (pending-pull-err nil)
             (err-rep nil))
        (setf (org-relay-test-fake-backend-on-pull-async backend)
              (lambda (_be _cur _on-ok on-err)
                (setq pending-pull-err on-err)
                (lambda () nil)))
        (org-relay--run-source-async
         source :on-done (lambda (r) (setq err-rep r)))
        (with-current-buffer buf
          (org-relay-org--goto-id-in-buffer "id-1")
          (org-relay-org--apply-patch-at-point '(:todo "DONE"))
          (org-relay-sync-item-at-point-maybe
           (list :type 'todo-state-change :position (point-marker)))
          (let ((beg (point))
                (end (save-excursion (org-end-of-subtree t t) (point))))
            (delete-region beg end))
          (org-relay-org--goto-id-in-buffer "id-2")
          (org-relay-org--apply-patch-at-point '(:todo "DONE"))
          (org-relay-sync-item-at-point-maybe
           (list :type 'todo-state-change :position (point-marker))))
        (should (= (org-relay--pending-trigger-count 'vikunja) 2))
        (funcall pending-pull-err '(org-relay-source-error "Timeout" :reason :transport))
        (should (org-relay-test-report-p err-rep :error-scopes '(:source)))
        ;; Cut heading "1" retained; present heading "2" pruned!
        (should (= (org-relay--pending-trigger-count 'vikunja) 1))
        (should (equal (plist-get (car (alist-get 'vikunja
                                                  org-relay--pending-trigger-mutations))
                                  :remote-id)
                       "1"))))))

(ert-deftest org-relay-async-runner-bindings-order-step-b-and-interactive ()
  "Verify dynamic binding capture, `on-done' outside `in-sync', Step B wait/timeout, and async commands."
  (let* ((it1 (org-relay-item-create :remote-id "1" :title "Imported" :status :open)))
    (org-relay-test-with-scenario
        (:files '(("inbox.org" :open t :content ""))
         :remote-items (list it1)
         :next-cursor "cur-async")
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org"))
             (inbox-buf (find-buffer-visiting inbox))
             (pending-pull-ok nil)
             (hook-events nil)
             (on-done-in-sync 'unset)
             (done-report nil))
        (setf (org-relay-test-fake-backend-on-pull-async backend)
              (lambda (_be _cur on-ok _on-err)
                (setq pending-pull-ok on-ok)
                (lambda () nil)))
        (add-hook 'org-relay-after-sync-functions
                  (lambda (rs)
                    (push (list :save-policy org-relay-save-buffers
                                :in-sync org-relay--in-sync
                                :count (length rs))
                          hook-events)))
        ;; Bind dynamic settings ONLY during launch; unwind BEFORE callback fires!
        (let ((org-relay-save-buffers :unmodified))
          (org-relay--run-source-async
           source
           :on-done (lambda (r)
                      (setq on-done-in-sync org-relay--in-sync
                            done-report r))))
        ;; Outer org-relay-save-buffers is back to :opened-only now.
        (should (eq org-relay-save-buffers :opened-only))
        (funcall pending-pull-ok
                 (list :kind :full :items (list it1)
                       :deleted-ids nil :next-cursor "cur-async"))
        ;; Captured :unmodified saved pre-clean open inbox-buf and was visible to after-sync hook!
        (should (org-relay-test-report-p done-report
                  :clean t :applied-count 1 :saved-files (list inbox)))
        (should-not (buffer-modified-p inbox-buf))
        (should (equal (org-relay-test--cursor) "cur-async"))
        (should (= (length hook-events) 1))
        (should (eq (plist-get (car hook-events) :save-policy) :unmodified))
        (should (eq (plist-get (car hook-events) :in-sync) t))
        ;; on-done ran AFTER exiting org-relay--in-sync!
        (should (null on-done-in-sync))))
    ;; Step B: unready locator with :busy-p nil fails fast; :busy-p t waits on :on-ready & times out.
    (org-relay-test-with-scenario
        (:files '(("inbox.org" ""))
         :pull-kind :partial)
      (let* ((base-loc (org-relay-locator-files))
             (is-busy nil)
             (timeout-cb nil)
             (unsub-called nil)
             (org-relay-locator
              (list :managed (plist-get base-loc :managed)
                    :by-id (plist-get base-loc :by-id)
                    :ready-p (lambda () nil)
                    :busy-p (lambda () is-busy)
                    :on-ready (lambda (_cb)
                                (lambda () (setq unsub-called t)))))
             (org-relay--run-at-time-fn
              (lambda (_delay _rep fn &rest args)
                (setq timeout-cb (lambda () (apply fn args)))
                'fake-timer))
             (org-relay--cancel-timer-fn #'ignore)
             (rep-fast nil)
             (rep-timeout nil))
        ;; :busy-p nil -> fails fast without waiting.
        (org-relay--run-source-async source :on-done (lambda (r) (setq rep-fast r)))
        (should (eq (plist-get (plist-get (car (plist-get rep-fast :errors)) :detail)
                               :reason)
                    :org-mem-unready))
        (should-not timeout-cb)
        ;; :busy-p t -> subscribes with bounded timeout timer, fails cleanly on timeout.
        (setq is-busy t)
        (org-relay--run-source-async source :on-done (lambda (r) (setq rep-timeout r)))
        (should (functionp timeout-cb))
        (funcall timeout-cb)
        (should unsub-called)
        (should (eq (plist-get (plist-get (car (plist-get rep-timeout :errors)) :detail)
                               :reason)
                    :org-mem-unready))))
    ;; Interactive org-relay-sync-all-async: empty check, no double after-sync hook, no display-buffer!
    (org-relay-test-with-scenario
        (:files '(("s1.org" "") ("s2.org" ""))
         :source-name 's1
         :remote-items (list it1))
      (let* ((f1 (org-relay-test-vault-file vault "s1.org"))
             (f2 (org-relay-test-vault-file vault "s2.org"))
             (be2 (org-relay-test-fake-backend-create
                   :on-pull (lambda (&rest _)
                              (signal 'org-relay-source-error '("Auth fail")))))
             (src2 (org-relay-source-create :name 's2 :backend be2 :target f2))
             (org-relay-sources nil))
        (setf (org-relay-source-target source) f1)
        (should-error (org-relay-sync-all-async) :type 'user-error)
        (let ((org-relay-sources (list source src2))
              (hook-count 0)
              (messages nil))
          (add-hook 'org-relay-after-sync-functions
                    (lambda (_rs) (cl-incf hook-count)))
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (&rest _)
                       (error "Async interactive sync must not pop report window")))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (call-interactively #'org-relay-sync-all-async))
          ;; Fired exactly once per source (2 sources, zero double-fire).
          (should (= hook-count 2))
          ;; Report buffer populated and summary message mentions *org-relay-report* on error.
          (should (get-buffer org-relay-report-buffer-name))
          (should (cl-some (lambda (m) (string-search org-relay-report-buffer-name m))
                           messages)))))))

(provide 'org-relay-test)

;;; org-relay-test.el ends here
