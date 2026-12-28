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
        (should (org-relay-test-item-p
                 (gethash "42" (org-relay-test-fake-backend-items backend))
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
        (should (org-relay-test-item-p
                 (gethash "50" (org-relay-test-fake-backend-items backend))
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
      (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-1"))
      ;; clean run advances cur-1 -> cur-2.
      (let ((r (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r :clean t))
        (should (org-relay-test-calls-p backend
                  :has '(:method pull :cursor "cur-1")))
        (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-2")))
      ;; full=t bypasses cur-2 (sends nil) and writes cur-full.
      (setf (org-relay-test-fake-backend-next-cursor backend) "cur-full")
      (let ((r-full (org-relay-sync-source 'vikunja nil t)))
        (should (org-relay-test-report-p r-full :clean t))
        (should (org-relay-test-calls-p backend
                  :has '(:method pull :cursor nil)))
        (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-full")))
      ;; source-error preserves cur-full.
      (setf (org-relay-test-fake-backend-next-cursor backend) "cur-bad"
            (org-relay-test-fake-backend-on-pull backend)
            (lambda (_be _c)
              (signal 'org-relay-source-error '("401 unauthorized" :status 401))))
      (let ((r-err (org-relay-sync-source 'vikunja)))
        (should (org-relay-test-report-p r-err :error-scopes '(:source)))
        (should (equal (alist-get 'vikunja (org-relay--read-cursors))
                       "cur-full")))))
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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors))
                       "cur-safe"))))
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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors))
                       "cur-safe"))))))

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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors))
                       "cur-fresh")))))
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
      (should (equal (alist-get 'vikunja (org-relay--read-cursors))
                     "cur-keep")))))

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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-2"))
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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-1"))))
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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-1"))))))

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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-1"))))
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
                  :unsaved-buffers (list open-buf)))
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
                  :unsaved-buffers nil))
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
                  :unsaved-buffers
                  (list :set (list (find-buffer-visiting disk)
                                   (find-buffer-visiting open)))))))))

(ert-deftest org-relay-sync-unwind-protect-saves-on-source-error-and-quit ()
  "Mid-batch `source-error' and `quit' flush crash-safe saves and keep cursor."
  (let* ((base1 (org-relay-item-create :remote-id "1" :title "One" :status :open))
         (base2 (org-relay-item-create :remote-id "2" :title "Two" :status :open))
         (mk-files
          (lambda ()
            `(("file1.org"
               ,(org-relay-test-org-heading
                 :id "id-1" :todo "TODO" :title "One edited"
                 :base-item base1 :source-name 'vikunja))
              ("file2.org"
               ,(org-relay-test-org-heading
                 :id "id-2" :todo "TODO" :title "Two edited"
                 :base-item base2 :source-name 'vikunja))))))
    ;; (a) Mid-batch org-relay-source-error on item 2 saves item 1 under :opened-only.
    (let ((calls 0))
      (org-relay-test-with-scenario
          (:files (funcall mk-files)
           :remote-items (list base1 base2)
           :initial-cursor "cur-prev"
           :next-cursor "cur-next"
           :save-buffers :opened-only
           :backend-opts
           (list :on-update
                 (lambda (be item remote _fields)
                   (cl-incf calls)
                   (if (= calls 1)
                       (let ((saved (org-relay-item-copy item)))
                         (setf (org-relay-item-remote-id saved)
                               (org-relay-item-remote-id remote)
                               (org-relay-item-title saved) "One server-norm")
                         (org-relay-test-fake-put be saved)
                         saved)
                     (signal 'org-relay-source-error '("429 rate limit" :status 429))))))
        (let* ((f1 (org-relay-test-vault-file vault "file1.org"))
               (r (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r
                    :clean nil
                    :applied-count 1
                    :error-scopes '(:source)))
          (should-not (find-buffer-visiting f1))
          (should (org-relay-test-heading-p (list f1 :id "id-1")
                    :title "One server-norm"))
          (should (equal (alist-get 'vikunja (org-relay--read-cursors))
                         "cur-prev")))))
    ;; (b) Simulated C-g (quit) on item 2 still saves item 1 and keeps prior cursor.
    (let ((calls 0))
      (org-relay-test-with-scenario
          (:files (funcall mk-files)
           :remote-items (list base1 base2)
           :initial-cursor "cur-prev"
           :next-cursor "cur-next"
           :save-buffers :opened-only
           :backend-opts
           (list :on-update
                 (lambda (be item remote _fields)
                   (cl-incf calls)
                   (if (= calls 1)
                       (let ((saved (org-relay-item-copy item)))
                         (setf (org-relay-item-remote-id saved)
                               (org-relay-item-remote-id remote)
                               (org-relay-item-title saved) "One saved before quit")
                         (org-relay-test-fake-put be saved)
                         saved)
                     (signal 'quit nil)))))
        (let ((f1 (org-relay-test-vault-file vault "file1.org"))
              (quitted nil))
          (condition-case nil
              (org-relay-sync-source 'vikunja)
            (quit (setq quitted t)))
          (should quitted)
          (should-not (find-buffer-visiting f1))
          (should (org-relay-test-heading-p (list f1 :id "id-1")
                    :title "One saved before quit"))
          (should (equal (alist-get 'vikunja (org-relay--read-cursors))
                         "cur-prev")))))
    ;; (c) Under :all, quit also saves pre-existing modified buffer.
    (let ((calls 0))
      (org-relay-test-with-scenario
          (:files `(("file1.org"
                     :content ,(org-relay-test-org-heading
                                :id "id-1" :todo "TODO" :title "One edited"
                                :base-item base1 :source-name 'vikunja)
                     :open t)
                    ("file2.org"
                     ,(org-relay-test-org-heading
                       :id "id-2" :todo "TODO" :title "Two edited"
                       :base-item base2 :source-name 'vikunja)))
           :remote-items (list base1 base2)
           :save-buffers :all
           :backend-opts
           (list :on-update
                 (lambda (be item remote _fields)
                   (cl-incf calls)
                   (if (= calls 1)
                       (let ((saved (org-relay-item-copy item)))
                         (setf (org-relay-item-remote-id saved)
                               (org-relay-item-remote-id remote)
                               (org-relay-item-title saved) "Saved under :all")
                         (org-relay-test-fake-put be saved)
                         saved)
                     (signal 'quit nil)))))
        (let* ((f1 (org-relay-test-vault-file vault "file1.org"))
               (buf1 (find-buffer-visiting f1))
               (quitted nil))
          (condition-case nil
              (org-relay-sync-source 'vikunja)
            (quit (setq quitted t)))
          (should quitted)
          (should-not (buffer-modified-p buf1))
          (should (org-relay-test-heading-p (list f1 :id "id-1")
                    :title "Saved under :all")))))))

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
  (let* ((base (org-relay-item-create :remote-id "42" :title "Gone" :status :open)))
    ;; :unlink
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Gone"
                     :base-item base :source-name 'vikunja)))
         :remote-delete-policy :unlink)
      (let ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t :op-counts '(:remote-deleted 1) :applied-count 1))
        (should (org-relay-test-heading-p (list inbox :id "id-42")
                  :exists t :title "Gone" :relay-ref nil :relay-base nil))))
    ;; :archive moves to sibling archive file and saves+kills sync-opened archive.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Gone"
                     :base-item base :source-name 'vikunja)))
         :remote-delete-policy :archive)
      (let ((inbox (org-relay-test-vault-file vault "inbox.org"))
            (arch (org-relay-test-vault-file vault "inbox.org_archive")))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t :op-counts '(:remote-deleted 1) :applied-count 1
                  :unsaved-buffers nil))
        (should (org-relay-test-heading-p (list inbox :id "id-42") :exists nil))
        (should-not (find-buffer-visiting arch))
        (should (org-relay-test-heading-p (list arch :id "id-42")
                  :exists t :title "Gone" :relay-ref nil :relay-base nil))))
    ;; :archive degrades to :unlink if already archived (non-frozen open status).
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Gone"
                     :tags '("ARCHIVE")
                     :base-item base :source-name 'vikunja)))
         :remote-delete-policy :archive)
      (let ((inbox (org-relay-test-vault-file vault "inbox.org"))
            (arch (org-relay-test-vault-file vault "inbox.org_archive")))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t :op-counts '(:remote-deleted 1) :applied-count 1))
        (should (org-relay-test-heading-p (list inbox :id "id-42")
                  :exists t :relay-ref nil :relay-base nil))
        (should-not (file-exists-p arch))))
    ;; :delete removes subtree.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Gone"
                     :subheadings '("** Child")
                     :base-item base :source-name 'vikunja)))
         :remote-delete-policy :delete)
      (let ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t :op-counts '(:remote-deleted 1) :applied-count 1))
        (should (org-relay-test-heading-p (list inbox :id "id-42") :exists nil))))
    ;; Custom fn returning org-patch strips refs then applies patch.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Gone"
                     :base-item base :source-name 'vikunja)))
         :remote-delete-policy
         (lambda (_entry _ctx)
           '(:todo "CANCELLED" :tags ("orphaned"))))
      (let ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t :op-counts '(:remote-deleted 1) :applied-count 1))
        (should (org-relay-test-heading-p (list inbox :id "id-42")
                  :todo "CANCELLED" :tags '("orphaned")
                  :relay-ref nil :relay-base nil))))
    ;; Custom fn returning nil acts as :unlink.
    (org-relay-test-with-scenario
        (:files `(("inbox.org"
                   ,(org-relay-test-org-heading
                     :id "id-42" :todo "TODO" :title "Gone"
                     :base-item base :source-name 'vikunja)))
         :remote-delete-policy (lambda (_entry _ctx) nil))
      (let ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (should (org-relay-test-report-p (org-relay-sync-source 'vikunja)
                  :clean t :op-counts '(:remote-deleted 1) :applied-count 1))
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
              (should (org-relay-test-item-p
                       (gethash "c1" (org-relay-test-fake-backend-items backend))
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
        (should (org-relay-test-item-p
                 (gethash "1" (org-relay-test-fake-backend-items backend))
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
        (should (org-relay-test-item-p
                 (gethash "2" (org-relay-test-fake-backend-items backend))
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
              (should (org-relay-test-item-p
                       (gethash "42" (org-relay-test-fake-backend-items backend))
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
            (should (org-relay-test-item-p
                     (gethash "1" (org-relay-test-fake-backend-items backend))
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
          (should (org-relay-test-item-p
                   (gethash "2" (org-relay-test-fake-backend-items backend))
                   :container-id "10"))
          ;; Tier 3: :default-container name "Inbox" resolves to ID "30".
          (re-search-forward "T3 default-name")
          (beginning-of-line)
          (org-relay-push-new-at-point 'vikunja)
          (should (org-relay-test-item-p
                   (gethash "3" (org-relay-test-fake-backend-items backend))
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
              (should (org-relay-test-item-p
                       (gethash "4" (org-relay-test-fake-backend-items backend))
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
              (should (org-relay-test-item-p
                       (gethash "5" (org-relay-test-fake-backend-items backend))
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
          (should (org-relay-test-item-p
                   (gethash "1" (org-relay-test-fake-backend-items backend))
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
        (should (equal (alist-get 'vikunja (org-relay--read-cursors)) "cur-dry"))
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

(ert-deftest org-relay-load-time-purity ()
  "Requiring `org-relay' adds zero hooks, timers, or advice."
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
              (let ((before (list (copy-sequence org-trigger-hook)
                                  (copy-sequence org-after-todo-state-change-hook)
                                  (copy-sequence after-save-hook)
                                  (copy-sequence timer-list)
                                  (copy-sequence timer-idle-list))))
                (require 'org-relay)
                (let ((after (list org-trigger-hook
                                   org-after-todo-state-change-hook
                                   after-save-hook
                                   timer-list
                                   timer-idle-list)))
                  (unless (equal before after)
                    (error "Load-time side effect detected: %S -> %S"
                           before after))
                  (princ "PURE")))))))
    (with-temp-buffer
      (let ((rc (call-process emacs nil t nil
                              "--batch" "-Q" "-L" root "--eval" probe)))
        (should (= rc 0))
        (should (string= (buffer-string) "PURE"))))))

(provide 'org-relay-test)

;;; org-relay-test.el ends here
