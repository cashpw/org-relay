;;; org-relay.el --- Generic two-way sync middleware for Org-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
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

;; Generic two-way sync middleware connecting Org-mode headings with
;; external task managers, calendars, issue trackers, and other
;; property-driven data sources via a small `cl-defgeneric' plugin API.
;;
;; Sync runs in five stages:
;;   1. Read local Org headings via a pluggable locator and pull remote
;;      records from the backend.
;;   2. Normalize headings into canonical items and check integrity.
;;   3. Plan operations via pure 3-way per-field hash diffing.
;;   4. Build Org patches and outbound remote payloads lazily.
;;   5. Preflight buffers, execute remote writes before local patches,
;;      reconcile server-mutated fields with dual-hash baselines, and
;;      commit disposable sync cursors atomically.
;;
;; Loading `org-relay' installs zero hooks, timers, advice, or watchers.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-relay-backend)
(require 'org-relay-model)
(require 'org-relay-org)

(defvar org-element-use-cache)
(defvar org-relay-org-mem--non-blocking)

;;; Section 1: Customization and configuration helpers

(defgroup org-relay nil
  "Two-way sync between Org-mode headings and external services."
  :group 'org
  :prefix "org-relay-")

(defcustom org-relay-sources nil
  "List of configured `org-relay-source' structs to synchronize."
  :type '(repeat sexp)
  :group 'org-relay)

(defcustom org-relay-locator (org-relay-locator-files)
  "Locator plist `(:managed FN :by-id FN)' used to find Org headings."
  :type 'sexp
  :group 'org-relay)

(defcustom org-relay-conflict-policy :error
  "Default policy for fields modified differently on both sides.
May be `:error', `:prefer-local', `:prefer-remote', or a function
`(FIELD LOCAL REMOTE CTX)' returning `:local', `:remote', or `:error'."
  :type '(choice (const :tag "Record conflict error" :error)
                 (const :tag "Prefer local value" :prefer-local)
                 (const :tag "Prefer remote value" :prefer-remote)
                 (function :tag "Custom resolver function"))
  :group 'org-relay)

(defcustom org-relay-remote-delete-policy :unlink
  "Default action when a linked remote record is deleted.
May be `:unlink', `:archive', `:delete', or a function `(ENTRY CTX)'
returning a keyword, an `org-patch' plist, or nil (`:unlink')."
  :type '(choice (const :tag "Strip sync properties" :unlink)
                 (const :tag "Unlink then archive subtree" :archive)
                 (const :tag "Delete subtree" :delete)
                 (function :tag "Custom handler function"))
  :group 'org-relay)

(defcustom org-relay-save-buffers :opened-only
  "Buffer save policy for Org files modified during sync.
`:opened-only' saves and kills buffers opened solely for sync while
leaving pre-existing open buffers modified in memory.  `:unmodified'
also saves pre-existing buffers that were unmodified before sync,
while keeping them open.  `:all' saves all modified buffers.  `:never'
leaves modified buffers unsaved."
  :type '(choice (const :tag "Save and kill sync-opened buffers only" :opened-only)
                 (const :tag "Save sync-opened and pre-clean open buffers" :unmodified)
                 (const :tag "Save all modified buffers" :all)
                 (const :tag "Never save automatically" :never))
  :group 'org-relay)

(defcustom org-relay-push-budget-seconds nil
  "Optional wall-clock time budget in seconds for Stage 5 push operations.
When nil, no time limit is enforced.  When a positive number, once at
least one push operation (`:export' or `:update' with `:push-fields')
has executed and cumulative push time reaches this budget, remaining
push operations are deferred to the next sync while pure local
operations continue."
  :type '(choice (const :tag "Unlimited" nil)
                 (number :tag "Seconds"))
  :group 'org-relay)

(defcustom org-relay-cursor-file
  (locate-user-emacs-file "org-relay-cursors.eld")
  "Path to disposable `.eld' cache storing per-source sync cursors.
Created only when a backend returns a non-nil `:next-cursor'."
  :type 'file
  :group 'org-relay)

(defcustom org-relay-after-sync-functions nil
  "Abnormal hook run once after a live batch sync finishes.
Each function is called with one argument, REPORTS, a non-empty list
of report plists (one per source for `org-relay-sync-all', or a
one-element list for `org-relay-sync-source').  Runs after buffers
are finalized according to `org-relay-save-buffers' and sync cursors
are written.

Not run on dry-run syncs, when `org-relay-sources' is empty, or by
single-item commands (`org-relay-sync-item-at-point',
`org-relay-sync-item-at-point-maybe', `org-relay-push-new-at-point',
`org-relay-delete-at-point', `org-relay-unlink-at-point').

Each function runs inside `condition-case-unless-debug'; errors emit
a warning via `display-warning' without aborting later hooks.  Use
`add-hook' with an explicit depth to order data post-processing before
UI refresh, notifications, or version-control commits."
  :type 'hook
  :group 'org-relay)

(defconst org-relay-report-buffer-name "*org-relay-report*"
  "Name of the buffer displaying sync reports and dry-run previews.")

(defvar org-relay--now-fn #'float-time
  "Zero-argument clock returning epoch seconds as a number.")

(defvar org-relay--run-at-time-fn #'run-at-time
  "Timer scheduling function matching `run-at-time' signature.")

(defvar org-relay--cancel-timer-fn #'cancel-timer
  "Timer cancellation function matching `cancel-timer' signature.")

(defvar org-relay--locator-ready-timeout-seconds 30
  "Maximum seconds an async sync waits on locator `:on-ready' before failing.")

(defvar org-relay--active-async-syncs nil
  "Alist mapping active async source names to `(:cancel FN :on-cancel FN)'.")

(defvar org-relay--pending-trigger-mutations nil
  "Alist mapping source names to queued `org-trigger-hook' mutation plists.")

(defvar org-relay--trigger-mutation-max-attempts 5
  "Maximum failed drain attempts before dropping a queued trigger mutation.")

(defvar org-relay--trigger-mutation-ttl-seconds 86400
  "Maximum age in seconds before dropping a queued trigger mutation.")

(defun org-relay--source-async-active-p (source-name)
  "Return non-nil when SOURCE-NAME has an in-flight async sync."
  (not (null (assq source-name org-relay--active-async-syncs))))

(defun org-relay--cancel-active-async (source-name)
  "Cancel any in-flight async sync for SOURCE-NAME and run its `:on-cancel'.
Return non-nil when an active run was canceled."
  (when-let* ((cell (assq source-name org-relay--active-async-syncs)))
    (setq org-relay--active-async-syncs
          (delq cell org-relay--active-async-syncs))
    (let* ((entry (cdr cell))
           (cancel-fn (plist-get entry :cancel))
           (on-cancel (plist-get entry :on-cancel)))
      (unwind-protect
          (when (functionp cancel-fn)
            (funcall cancel-fn))
        (when (functionp on-cancel)
          (funcall on-cancel)))
      t)))

(defun org-relay--pending-trigger-count (&optional source-name)
  "Return count of queued trigger mutations, optionally for SOURCE-NAME."
  (if source-name
      (length (alist-get source-name org-relay--pending-trigger-mutations))
    (cl-loop for cell in org-relay--pending-trigger-mutations
             sum (length (cdr cell)))))

(defun org-relay--set-pending-trigger-queue (source-name queue)
  "Store QUEUE for SOURCE-NAME in `org-relay--pending-trigger-mutations'."
  (setq org-relay--pending-trigger-mutations
        (cl-remove source-name org-relay--pending-trigger-mutations
                   :key #'car :test #'eq))
  (when queue
    (push (cons source-name queue) org-relay--pending-trigger-mutations)))

(defun org-relay--enqueue-trigger-mutation (source-name mutation)
  "Coalesce MUTATION into the pending trigger queue for SOURCE-NAME."
  (let* ((rid (plist-get mutation :remote-id))
         (existing (alist-get source-name org-relay--pending-trigger-mutations))
         (pruned (cl-remove rid existing
                            :key (lambda (m) (plist-get m :remote-id))
                            :test #'equal)))
    (org-relay--set-pending-trigger-queue
     source-name (append pruned (list mutation)))
    mutation))

(defun org-relay--buffer-contains-heading-p (buf org-id ref)
  "Return non-nil when BUF has a heading with ORG-ID or `:RELAY_REF:' REF."
  (with-current-buffer buf
    (save-excursion
      (org-with-wide-buffer
        (or (and (stringp org-id)
                 (not (string-blank-p org-id))
                 (org-relay-org--goto-id-in-buffer org-id))
            (when (and (stringp ref) (not (string-blank-p ref)))
              (goto-char (point-min))
              (let ((case-fold-search t)
                    (re (concat "^[ \t]*:RELAY_REF:[ \t]+"
                                (regexp-quote ref) "[ \t]*$"))
                    (found nil))
                (while (and (not found) (re-search-forward re nil t))
                  (let ((match-pos (match-beginning 0)))
                    (unless (org-before-first-heading-p)
                      (save-excursion
                        (org-back-to-heading t)
                        (let ((range (org-get-property-block (point) nil)))
                          (when (and range
                                     (>= match-pos (car range))
                                     (<= match-pos (cdr range)))
                            (setq found t)))))))
                found)))))))

(defun org-relay--file-contains-heading-p (file org-id ref)
  "Return non-nil when FILE (open buffer or disk) has ORG-ID or REF."
  (when (and (stringp file) (not (string-empty-p file)))
    (if-let* ((buf (find-buffer-visiting file)))
        (when (with-current-buffer buf (derived-mode-p 'org-mode))
          (org-relay--buffer-contains-heading-p buf org-id ref))
      (when (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (let ((org-inhibit-startup t)
                (org-element-use-cache nil))
            (delay-mode-hooks (org-mode)))
          (org-relay--buffer-contains-heading-p (current-buffer) org-id ref))))))

(defun org-relay--trigger-mutation-heading-exists-p (mut locator)
  "Return non-nil when queued trigger mutation MUT's heading still exists.
LOCATOR is used only when ready and never blocks."
  (let* ((source-name (plist-get mut :source-name))
         (rid (plist-get mut :remote-id))
         (org-id (plist-get mut :org-id))
         (file (plist-get mut :file))
         (ref (org-relay--format-ref source-name rid)))
    (or
     ;; 1. Check open Org buffers by :ID: first.
     (and (stringp org-id)
          (not (string-blank-p org-id))
          (org-relay-org--by-id-in-open-buffers org-id))
     ;; 2. Check original file (live buffer or disk).
     (org-relay--file-contains-heading-p file org-id ref)
     ;; 3. Check locator :by-id if ready without blocking.
     (when (and (stringp org-id)
                (not (string-blank-p org-id))
                (listp locator))
       (let ((ready-p (plist-get locator :ready-p))
             (by-id (plist-get locator :by-id)))
         (when (and (functionp by-id)
                    (or (null ready-p)
                        (condition-case nil (funcall ready-p) (error nil))))
           (condition-case nil
               (let ((org-relay-org-mem--non-blocking t))
                 (when-let* ((found-file (funcall by-id org-id)))
                   (org-relay--file-contains-heading-p found-file org-id ref)))
             (error nil))))))))

(defun org-relay--prune-present-trigger-mutations (source-name locator)
  "Drop queued trigger mutations for SOURCE-NAME whose headings exist in Org.
Retains mutations whose headings were removed (such as cut subtrees).
LOCATOR is queried non-blockingly when ready."
  (when-let* ((queue (alist-get source-name org-relay--pending-trigger-mutations)))
    (org-relay--set-pending-trigger-queue
     source-name
     (cl-remove-if
      (lambda (mut)
        (org-relay--trigger-mutation-heading-exists-p mut locator))
      queue))))

(defun org-relay--push-queued-mutation-op (backend snap-entry op ctx rid retries)
  "Push queued trigger mutation OP for RID on BACKEND with RETRIES on 412.
SNAP-ENTRY is the pre-removal heading snapshot; CTX is the sync context.
Return `(:ok SAVED-ITEM)', `(:noop ITEM)', `(:not-found)', or `(:conflict)'."
  (let* ((local-item (org-relay-op-local-item op))
         (remote-item (org-relay-op-remote-item op))
         (push-fields (org-relay-op-push-fields op))
         (sent-item (org-relay--overlay-item
                     local-item remote-item push-fields ctx))
         (res (org-relay-backend-update
               backend sent-item remote-item push-fields)))
    (cond
     ((org-relay-item-p res)
      (list :ok res))
     ((eq res :not-found)
      (list :not-found))
     ((eq res :conflict)
      (if (<= retries 0)
          (list :conflict)
        (let ((fresh (org-relay-backend-get backend rid)))
          (if (eq fresh :not-found)
              (list :not-found)
            (let* ((replan (org-relay-plan-sync
                            (list snap-entry) (list fresh) nil ctx :full))
                   (next-op (car replan)))
              (pcase (and next-op (org-relay-op-kind next-op))
                (:update
                 (if (org-relay-op-push-fields next-op)
                     (org-relay--push-queued-mutation-op
                      backend snap-entry next-op ctx rid (1- retries))
                   (list :noop fresh)))
                (:noop (list :noop fresh))
                (_ (list :conflict))))))))
     (t
      (signal 'org-relay-item-error
              (list (format "Unexpected backend update result: %S" res)
                    :reason :invalid-update-result
                    :remote-id rid))))))

(defun org-relay--drain-pending-trigger-mutations
    (source ctx entries all-remote all-deleted pull-kind)
  "Drain queued `org-trigger-hook' mutations for SOURCE before Stage 3.
CTX, ENTRIES, ALL-REMOTE, ALL-DELETED, and PULL-KIND come from Stage 1.
Headings still present in ENTRIES are dropped from the queue so Stage 3
handles them normally.  Removed headings (such as cut `KILL' subtrees)
are pushed via `org-relay--overlay-item' and `org-relay-backend-update'
with 1x 412 retry; on transient failure they remain queued and their
remote ID is filtered from ALL-REMOTE for this tick to prevent
resurrection.  Return `(NEW-REMOTE NEW-DELETED WARNINGS)'."
  (let* ((source-name (org-relay-source-name source))
         (queue (alist-get source-name org-relay--pending-trigger-mutations)))
    (if (null queue)
        (list all-remote all-deleted nil)
      (let ((backend (org-relay-source-backend source))
            (present-ids (make-hash-table :test #'equal))
            (present-refs (make-hash-table :test #'equal))
            (remote-list (copy-sequence all-remote))
            (deleted-list (copy-sequence all-deleted))
            (remaining nil)
            (warnings nil)
            (now (funcall org-relay--now-fn)))
        (dolist (entry entries)
          (when-let* ((id (org-relay-entry-prop entry "ID")))
            (unless (string-blank-p id)
              (puthash id t present-ids)))
          (when-let* ((parsed (org-relay--parse-ref
                               (org-relay-entry-prop entry "RELAY_REF"))))
            (when (eq (car parsed) source-name)
              (puthash (cdr parsed) t present-refs))))
        (cl-labels
            ((remove-remote (rid)
               (setq remote-list
                     (cl-remove rid remote-list
                                :key #'org-relay-item-remote-id
                                :test #'equal)))
             (replace-remote (rid new-item)
               (remove-remote rid)
               (setq remote-list (append remote-list (list new-item))))
             (record-transient-failure (mut rid err)
               (let ((attempts (1+ (or (plist-get mut :attempts) 0))))
                 ;; Always filter from this tick's remote list so Stage 3
                 ;; cannot resurrect a removed heading while push is failing.
                 (remove-remote rid)
                 (if (>= attempts org-relay--trigger-mutation-max-attempts)
                     (push (format
                            "Dropped queued trigger mutation for %s/%s after %d attempt(s): %s"
                            source-name rid attempts (error-message-string err))
                           warnings)
                   (let ((updated (copy-sequence mut)))
                     (setq updated (plist-put updated :attempts attempts))
                     (push updated remaining))
                   (push (format
                          "Deferred queued trigger mutation for %s/%s (attempt %d/%d): %s"
                          source-name rid attempts
                          org-relay--trigger-mutation-max-attempts
                          (error-message-string err))
                         warnings)))))
          (dolist (mut queue)
            (let* ((rid (plist-get mut :remote-id))
                   (org-id (plist-get mut :org-id))
                   (snap-entry (plist-get mut :entry))
                   (queued-at (or (plist-get mut :queued-at) now)))
              (cond
               ;; Case 1: heading still exists in Org (including archives).
               ((or (and (stringp org-id)
                         (not (string-blank-p org-id))
                         (gethash org-id present-ids))
                    (gethash rid present-refs))
                nil)
               ;; Expired TTL before attempting push.
               ((>= (- now queued-at) org-relay--trigger-mutation-ttl-seconds)
                (push (format
                       "Dropped expired queued trigger mutation for %s/%s"
                       source-name rid)
                      warnings))
               ;; Already deleted remotely.
               ((member rid deleted-list)
                nil)
               ;; Case 2: heading gone from Org; push snapshotted state.
               (t
                (let ((remote-item
                       (cl-find-if (lambda (it)
                                     (equal (org-relay-item-remote-id it) rid))
                                   remote-list)))
                  (when (and (null remote-item)
                             (memq pull-kind '(:delta :partial)))
                    (condition-case err
                        (let ((got (org-relay-backend-get backend rid)))
                          (cond
                           ((eq got :not-found)
                            (unless (member rid deleted-list)
                              (setq deleted-list (append deleted-list (list rid)))))
                           ((org-relay-item-p got)
                            (setq remote-item got))))
                      ((org-relay-source-error org-relay-item-error)
                       (record-transient-failure mut rid err))))
                  (when remote-item
                    (let* ((plan (org-relay-plan-sync
                                  (list snap-entry) (list remote-item)
                                  nil ctx :full))
                           (op (car plan)))
                      (pcase (and op (org-relay-op-kind op))
                        (:noop nil)
                        (:conflict
                         (push (format
                                "Dropped queued trigger mutation for %s/%s due to conflict"
                                source-name rid)
                               warnings))
                        (:error
                         (push (format
                                "Dropped queued trigger mutation for %s/%s: %s"
                                source-name rid
                                (org-relay--format-integrity-error
                                 (org-relay-op-error op)))
                               warnings))
                        (:update
                         (when (org-relay-op-push-fields op)
                           (condition-case err
                               (pcase (org-relay--push-queued-mutation-op
                                       backend snap-entry op ctx rid 1)
                                 (`(,(or :ok :noop) ,item)
                                  (replace-remote rid item))
                                 (`(:not-found)
                                  (remove-remote rid)
                                  (unless (member rid deleted-list)
                                    (setq deleted-list
                                          (append deleted-list (list rid)))))
                                 (`(:conflict)
                                  (push (format
                                         "Dropped queued trigger mutation for %s/%s after 412 conflict"
                                         source-name rid)
                                        warnings)))
                             ((org-relay-source-error org-relay-item-error)
                              (record-transient-failure mut rid err)))))))))))))
        (org-relay--set-pending-trigger-queue source-name (nreverse remaining))
        (list remote-list deleted-list (nreverse warnings)))))))

(defmacro org-relay--at-heading (buf pos &rest body)
  "Execute BODY in widened buffer BUF at POS inside `save-excursion'."
  (declare (indent 2))
  `(with-current-buffer ,buf
     (save-excursion
       (org-with-wide-buffer
         (goto-char ,pos)
         ,@body))))

(defun org-relay--ensure-writable (source)
  "Signal `org-relay-source-error' if SOURCE's backend is read-only."
  (when (org-relay-backend-read-only-p (org-relay-source-backend source))
    (let ((source-name (org-relay-source-name source)))
      (signal 'org-relay-source-error
              (list (format "Source `%s' backend is read-only" source-name)
                    :reason :unsupported
                    :source source-name)))))

(defun org-relay--resolve-linked-ref (ref-str)
  "Validate REF-STR and return `(SOURCE . REMOTE-ID)', or signal `user-error'."
  (unless (and (stringp ref-str) (not (string-blank-p ref-str)))
    (user-error "Heading at point is not linked (`:RELAY_REF:' missing)"))
  (let ((parsed (org-relay--parse-ref ref-str)))
    (unless parsed
      (user-error "Malformed `:RELAY_REF:' on heading: %s" ref-str))
    (cons (org-relay--find-source (car parsed)) (cdr parsed))))

(defun org-relay--effective-remote-delete-policy (source)
  "Return the effective remote-delete policy for SOURCE."
  (or (org-relay-source-remote-delete-policy source)
      org-relay-remote-delete-policy
      :unlink))

(defun org-relay--find-source (source-name)
  "Find `org-relay-source' named SOURCE-NAME in `org-relay-sources'.
Signals `user-error' when no matching source is configured."
  (let* ((sym (if (stringp source-name) (intern source-name) source-name))
         (found (cl-find-if (lambda (s) (eq (org-relay-source-name s) sym))
                            org-relay-sources)))
    (unless found
      (user-error "Unknown org-relay source: %s" source-name))
    found))

(defun org-relay--read-source-name (prompt)
  "Prompt interactively with PROMPT for a configured source symbol."
  (unless org-relay-sources
    (user-error "No sources configured in `org-relay-sources'"))
  (if (= (length org-relay-sources) 1)
      (org-relay-source-name (car org-relay-sources))
    (intern
     (completing-read
      prompt
      (mapcar (lambda (s) (symbol-name (org-relay-source-name s)))
              org-relay-sources)
      nil t))))

(defun org-relay--guard-reentrant-sync ()
  "Signal `org-relay-source-error' if a live sync is already active."
  (when org-relay--in-sync
    (signal 'org-relay-source-error
            (list "Cannot start a live sync while another sync or hook is running"
                  :reason :reentrant-sync))))

(defun org-relay--run-after-sync-hooks (reports)
  "Run `org-relay-after-sync-functions' with REPORTS under error isolation.
Does nothing when REPORTS is nil.  Binds `org-relay--in-sync' to t so
hooks cannot re-enter live syncs or trigger `org-trigger-hook' writes."
  (when reports
    (let ((org-relay--in-sync t))
      (run-hook-wrapped
       'org-relay-after-sync-functions
       (lambda (fn rs)
         (condition-case-unless-debug err
             (progn
               (funcall fn rs)
               nil)
           (error
            (display-warning
             'org-relay
             (format "Error in `org-relay-after-sync-functions' (%S): %s"
                     fn (error-message-string err))
             :warning)
            nil)))
       reports))))

(defun org-relay--error-record (scope err &optional op)
  "Convert signaled condition ERR into a report error plist for SCOPE and OP."
  (let* ((data (cdr err))
         (msg (if (and (consp data) (stringp (car data)))
                  (car data)
                (error-message-string err)))
         (detail (when (and (consp data) (stringp (car data)))
                   (cdr data))))
    (list :scope scope
          :message msg
          :op op
          :detail detail)))

(defun org-relay--integrity-error-record (op)
  "Build a report error plist for Stage 2 integrity-error OP."
  (let ((detail (org-relay-op-error op)))
    (list :scope :item
          :message (org-relay--format-integrity-error detail)
          :op op
          :detail detail)))

(defun org-relay--format-integrity-error (detail)
  "Format Stage 2 integrity error DETAIL plist into a human message."
  (let ((reason (plist-get detail :reason))
        (title (or (plist-get detail :title) "<untitled>"))
        (ref (plist-get detail :ref)))
    (pcase reason
      (:duplicate-ref
       (format "Duplicate :RELAY_REF: `%s' on heading \"%s\"" ref title))
      (:duplicate-id
       (format "Duplicate :ID: `%s' on heading \"%s\""
               (plist-get detail :id) title))
      (:missing-id
       (format "Missing :ID: on linked heading \"%s\" (%s)" title ref))
      (:malformed-ref
       (format "Malformed :RELAY_REF: `%s' on heading \"%s\"" ref title))
      (:malformed-base
       (format "Malformed :RELAY_BASE: on heading \"%s\" (%s)" title ref))
      (_
       (format "Integrity error (%S) on heading \"%s\"" reason title)))))

;;; Section 2: Disposable `.eld' cursor cache

(defun org-relay--read-cursors ()
  "Read the cursor alist from `org-relay-cursor-file', or return nil."
  (when (and (stringp org-relay-cursor-file)
             (file-exists-p org-relay-cursor-file))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents org-relay-cursor-file)
          (goto-char (point-min))
          (if (eobp)
              nil
            (let ((data (read (current-buffer))))
              (if (and (proper-list-p data)
                       (cl-every #'consp data))
                  data
                (display-warning
                 'org-relay
                 (format "Ignoring malformed cursor file %s"
                         org-relay-cursor-file)
                 :warning)
                nil))))
      (error
       (display-warning
        'org-relay
        (format "Ignoring unreadable cursor file %s: %s"
                org-relay-cursor-file (error-message-string err))
        :warning)
       nil))))

(defun org-relay--write-cursor (source-name cursor)
  "Atomically save CURSOR for SOURCE-NAME in `org-relay-cursor-file'.
Does nothing and never creates `org-relay-cursor-file' when CURSOR is nil."
  (when (and cursor (stringp org-relay-cursor-file))
    (let* ((file (expand-file-name org-relay-cursor-file))
           (dir (file-name-directory file))
           (existing (org-relay--read-cursors))
           (updated (cons (cons source-name cursor)
                          (cl-remove source-name existing
                                     :key #'car :test #'eq)))
           (tmp nil)
           (renamed nil))
      (when (and dir (not (file-directory-p dir)))
        (make-directory dir t))
      (unwind-protect
          (progn
            (setq tmp (make-temp-file
                       (expand-file-name ".org-relay-cursors-" dir)))
            (let ((print-length nil)
                  (print-level nil)
                  (print-circle nil))
              (with-temp-file tmp
                (prin1 updated (current-buffer))
                (insert "\n")))
            (rename-file tmp file t)
            (setq renamed t))
        (when (and tmp (not renamed) (file-exists-p tmp))
          (ignore-errors (delete-file tmp)))))))

;;; Section 3: Stage 1 reading, pull, and target checks

(defun org-relay--goto-hit-in-buffer (hit)
  "Move point to heading described by locator HIT in the current buffer.
Return non-nil when a heading is located, or nil otherwise."
  (let ((pos (plist-get hit :pos))
        (id (plist-get hit :id))
        (found nil))
    (when (and (integerp pos)
               (>= pos (point-min))
               (<= pos (point-max)))
      (goto-char pos)
      (unless (org-before-first-heading-p)
        (org-back-to-heading t)
        (if (or (null id)
                (equal (org-entry-get (point) "ID" nil) id))
            (setq found (point)))))
    (when (and (not found) (stringp id) (not (string-blank-p id)))
      (setq found (org-relay-org--goto-id-in-buffer id)))
    found))

(defun org-relay--read-managed-entries (source locator)
  "Read all headings returned by LOCATOR's `:managed' for SOURCE.
Return `(ENTRIES ENTRY-HITS MANAGED-FILES)' where ENTRY-HITS maps
each `org-relay-entry' (`eq') to its locator hit plist and
MANAGED-FILES is a hash table of canonical file paths."
  (let* ((managed-fn (and (listp locator) (plist-get locator :managed)))
         (hits (progn
                 (unless (functionp managed-fn)
                   (signal 'org-relay-source-error
                           (list "Invalid `org-relay-locator': missing `:managed' function"
                                 :reason :invalid-locator)))
                 (funcall managed-fn source)))
         (count (length hits))
         (results (make-vector count nil))
         (entry-hits (make-hash-table :test #'eq))
         (managed-files (make-hash-table :test #'equal))
         (disk-groups (make-hash-table :test #'equal))
         (disk-order nil)
         (idx 0))
    (cl-flet ((read-hit (hit-idx tn norm-hit)
                (when (org-relay--goto-hit-in-buffer norm-hit)
                  (let ((entry (org-relay-org--read-entry-at-point)))
                    (setf (org-relay-entry-file entry) tn)
                    (aset results hit-idx entry)
                    (puthash entry norm-hit entry-hits)))))
      (dolist (hit hits)
        (when-let* ((raw-file (plist-get hit :file))
                    (tn (org-relay--canonical-path raw-file)))
          (puthash tn t managed-files)
          (let ((norm-hit (list :file tn
                                :id (plist-get hit :id)
                                :pos (plist-get hit :pos))))
            (if-let* ((buf (find-buffer-visiting tn)))
                (with-current-buffer buf
                  (save-excursion
                    (org-with-wide-buffer
                      (read-hit idx tn norm-hit))))
              (unless (gethash tn disk-groups)
                (push tn disk-order))
              (push (cons idx norm-hit) (gethash tn disk-groups)))))
        (setq idx (1+ idx)))
      (when disk-order
        (let ((read-buf (generate-new-buffer " *org-relay-read*")))
          (unwind-protect
              (with-current-buffer read-buf
                (let ((org-inhibit-startup t)
                      (org-element-use-cache nil))
                  (delay-mode-hooks (org-mode))
                  (dolist (tn (nreverse disk-order))
                    (when (file-exists-p tn)
                      (erase-buffer)
                      (insert-file-contents tn)
                      (dolist (pair (nreverse (gethash tn disk-groups)))
                        (read-hit (car pair) tn (cdr pair)))))))
            (when (buffer-live-p read-buf)
              (kill-buffer read-buf))))))
    (let ((entries nil))
      (dotimes (i count)
        (when-let* ((e (aref results i)))
          (push e entries)))
      (list (nreverse entries) entry-hits managed-files))))

(defun org-relay--compute-scanned-files (source locator managed-files)
  "Return hash table of canonical file paths scanned for SOURCE under LOCATOR.
Uses MANAGED-FILES from Stage 1 plus open Org buffers, and for built-in
locators includes static `:target' and `(org-agenda-files t nil)'."
  (let ((scanned (make-hash-table :test #'equal))
        (by-id (and (listp locator) (plist-get locator :by-id))))
    (maphash (lambda (k _v) (puthash k t scanned)) managed-files)
    (dolist (buf (buffer-list))
      (when-let* ((raw-file (buffer-file-name buf)))
        (when (and (not (org-relay-org--sync-conflict-file-p raw-file))
                   (with-current-buffer buf (derived-mode-p 'org-mode)))
          (when-let* ((tn (org-relay--canonical-path raw-file)))
            (puthash tn t scanned)))))
    (when (memq by-id '(org-relay-org--by-id-default
                        org-relay-org-mem--by-id))
      (when-let* ((sf (org-relay-org--static-target-file source))
                  (tn (org-relay--canonical-path sf)))
        (puthash tn t scanned))
      (dolist (af (org-agenda-files t nil))
        (when (and (stringp af) (not (file-directory-p af)))
          (when-let* ((tn (org-relay--canonical-path af)))
            (puthash tn t scanned)))))
    scanned))

(defun org-relay--validate-pull-result (source-name res)
  "Validate pull result RES for SOURCE-NAME and return it."
  (unless (and (listp res) (zerop (% (length res) 2)))
    (signal 'org-relay-source-error
            (list (format "Source `%s' pull returned invalid result: %S"
                          source-name res)
                  :reason :invalid-pull-result
                  :source source-name)))
  res)

(defun org-relay--pull-with-retry (backend source-name cursor)
  "Pull from BACKEND for SOURCE-NAME using CURSOR, retrying once if expired.
Signals `org-relay-source-error' if a second `:cursor-expired' occurs."
  (let ((res (org-relay-backend-pull backend cursor)))
    (when (eq res :cursor-expired)
      (setq res (org-relay-backend-pull backend nil))
      (when (eq res :cursor-expired)
        (signal 'org-relay-source-error
                (list (format "Source `%s' returned :cursor-expired after retry"
                              source-name)
                      :reason :cursor-expired
                      :source source-name))))
    (org-relay--validate-pull-result source-name res)))

(defun org-relay--pull-with-retry-async
    (backend source-name cursor on-success on-error)
  "Asynchronously pull from BACKEND for SOURCE-NAME using CURSOR.
Retries once with a nil cursor on `:cursor-expired'.  Invokes
ON-SUCCESS with the validated pull plist or ON-ERROR with error data.
Return a zero-argument cancel thunk."
  (let ((cancelled nil)
        (current-cancel nil))
    (cl-labels
        ((run-pull (cur retried)
           (let ((step-done nil))
             (let ((c (org-relay-backend-pull-async
                       backend cur
                       (lambda (res)
                         (unless (or cancelled step-done)
                           (setq step-done t
                                 current-cancel nil)
                           (cond
                            ((eq res :cursor-expired)
                             (if retried
                                 (progn
                                   (setq cancelled t)
                                   (funcall
                                    on-error
                                    (list 'org-relay-source-error
                                          (format
                                           "Source `%s' returned :cursor-expired after retry"
                                           source-name)
                                          :reason :cursor-expired
                                          :source source-name)))
                               (run-pull nil t)))
                            (t
                             (let ((invalid nil))
                               (condition-case err
                                   (org-relay--validate-pull-result source-name res)
                                 (org-relay-source-error (setq invalid err)))
                               (if invalid
                                   (progn
                                     (setq cancelled t)
                                     (funcall on-error invalid))
                                 (funcall on-success res)))))))
                       (lambda (err)
                         (unless (or cancelled step-done)
                           (setq step-done t
                                 current-cancel nil
                                 cancelled t)
                           (funcall on-error err))))))
               (when (and (not cancelled) (not step-done))
                 (setq current-cancel c))))))
      (run-pull cursor nil)
      (lambda ()
        (unless cancelled
          (setq cancelled t)
          (let ((c current-cancel))
            (setq current-cancel nil)
            (when (functionp c)
              (funcall c))))))))

(defun org-relay--missing-active-ids
    (entries remote-items deleted-ids pull-kind ctx)
  "Return deduplicated remote IDs in ENTRIES needing `get' under PULL-KIND.
REMOTE-ITEMS, DELETED-IDS, and CTX come from Stage 1.  Returns nil
when PULL-KIND is `:full'."
  (unless (eq pull-kind :full)
    (let* ((source (plist-get ctx :source))
           (source-name (org-relay-source-name source))
           (remote-set (make-hash-table :test #'equal))
           (deleted-set (make-hash-table :test #'equal))
           (ref-counts (make-hash-table :test #'equal))
           (id-counts (make-hash-table :test #'equal))
           (seen (make-hash-table :test #'equal))
           (missing nil))
      (dolist (ritem remote-items)
        (when-let* ((rid (org-relay-item-remote-id ritem)))
          (puthash rid t remote-set)))
      (dolist (did deleted-ids)
        (puthash did t deleted-set))
      (dolist (entry entries)
        (when-let* ((parsed (org-relay--parse-ref
                             (org-relay-entry-prop entry "RELAY_REF"))))
          (when (eq (car parsed) source-name)
            (puthash (cdr parsed) (1+ (gethash (cdr parsed) ref-counts 0))
                     ref-counts)))
        (when-let* ((id (org-relay-entry-prop entry "ID")))
          (unless (string-blank-p id)
            (puthash id (1+ (gethash id id-counts 0)) id-counts))))
      (dolist (entry entries)
        (when-let* ((parsed (org-relay--parse-ref
                             (org-relay-entry-prop entry "RELAY_REF")))
                    (id (org-relay-entry-prop entry "ID")))
          (when (eq (car parsed) source-name)
            (let ((rid (cdr parsed)))
              (when (and (= (gethash rid ref-counts 0) 1)
                         (not (string-blank-p id))
                         (= (gethash id id-counts 0) 1)
                         (not (gethash rid remote-set))
                         (not (gethash rid deleted-set))
                         (not (gethash rid seen))
                         (org-relay--entry-needs-get-p entry pull-kind ctx))
                (puthash rid t seen)
                (push rid missing))))))
      (nreverse missing))))

(defun org-relay--fetch-missing-active
    (entries remote-items deleted-ids pull-kind ctx)
  "Resolve missing active ENTRIES via `get' under `:partial' or `:delta'.
REMOTE-ITEMS, DELETED-IDS, PULL-KIND, and CTX are from Stage 1.
Return `(REMOTE-ITEMS DELETED-IDS ITEM-ERRORS)'."
  (let ((missing-ids (org-relay--missing-active-ids
                      entries remote-items deleted-ids pull-kind ctx)))
    (if (null missing-ids)
        (list remote-items deleted-ids nil)
      (let ((backend (org-relay-source-backend (plist-get ctx :source)))
            (extra-remote nil)
            (extra-deleted nil)
            (item-errors nil))
        (dolist (rid missing-ids)
          (condition-case err
              (let ((got (org-relay-backend-get backend rid)))
                (cond
                 ((eq got :not-found)
                  (push rid extra-deleted))
                 ((org-relay-item-p got)
                  (push got extra-remote))))
            (org-relay-item-error
             (push (org-relay--error-record :item err nil) item-errors))))
        (list (append remote-items (nreverse extra-remote))
              (append deleted-ids (nreverse extra-deleted))
              (nreverse item-errors))))))

(defun org-relay--fetch-missing-active-async
    (backend missing-ids remote-items deleted-ids on-done on-error)
  "Asynchronously fetch MISSING-IDS from BACKEND via `get-async'.
Merges results onto REMOTE-ITEMS and DELETED-IDS, calling ON-DONE with
`(ALL-REMOTE ALL-DELETED ITEM-ERRORS)' or ON-ERROR on source errors.
Return a zero-argument cancel thunk."
  (let ((remaining (copy-sequence missing-ids))
        (extra-remote nil)
        (extra-deleted nil)
        (item-errors nil)
        (cancelled nil)
        (current-cancel nil)
        (in-step nil)
        (pending-next nil))
    (cl-labels
        ((finish ()
           (unless cancelled
             (setq current-cancel nil)
             (funcall on-done
                      (append remote-items (nreverse extra-remote))
                      (append deleted-ids (nreverse extra-deleted))
                      (nreverse item-errors))))
         (step ()
           (if in-step
               (setq pending-next t)
             (setq in-step t
                   pending-next t)
             (unwind-protect
                 (while (and pending-next (not cancelled))
                   (setq pending-next nil)
                   (if (null remaining)
                       (finish)
                     (let ((rid (pop remaining))
                           (step-done nil))
                       (let ((c (org-relay-backend-get-async
                                 backend rid
                                 (lambda (got)
                                   (unless (or cancelled step-done)
                                     (setq step-done t
                                           current-cancel nil)
                                     (cond
                                      ((eq got :not-found)
                                       (push rid extra-deleted))
                                      ((org-relay-item-p got)
                                       (push got extra-remote)))
                                     (step)))
                                 (lambda (err)
                                   (unless (or cancelled step-done)
                                     (setq step-done t
                                           current-cancel nil)
                                     (if (and (consp err)
                                              (memq 'org-relay-item-error
                                                    (get (car err)
                                                         'error-conditions)))
                                         (progn
                                           (push (org-relay--error-record
                                                  :item err nil)
                                                 item-errors)
                                           (step))
                                       (setq cancelled t)
                                       (funcall on-error err)))))))
                         (when (and (not cancelled) (not step-done))
                           (setq current-cancel c))))))
               (setq in-step nil)))))
      (step)
      (lambda ()
        (unless cancelled
          (setq cancelled t)
          (let ((c current-cancel))
            (setq current-cancel nil)
            (when (functionp c)
              (funcall c))))))))

(defun org-relay--resolve-target (source item ctx)
  "Resolve `:target' specification of SOURCE for ITEM under CTX."
  (let ((target (org-relay-source-target source)))
    (if (functionp target)
        (funcall target item ctx)
      target)))

(defun org-relay--target-file-path (target locator)
  "Return canonical file path for resolved TARGET using LOCATOR, or nil."
  (cond
   ((stringp target)
    (org-relay--canonical-path target))
   ((and (listp target) (plist-member target :file))
    (when-let* ((f (plist-get target :file)))
      (org-relay--canonical-path f)))
   ((and (listp target) (plist-member target :id))
    (when-let* ((id (plist-get target :id))
                (by-id (or (and (listp locator) (plist-get locator :by-id))
                           #'org-relay-org--by-id-default))
                (f (and (stringp id) (not (string-empty-p id))
                        (funcall by-id id))))
      (org-relay--canonical-path f)))
   (t nil)))

(defun org-relay--check-import-targets (ops source ctx locator scanned-files)
  "Check `:import' targets in OPS against SCANNED-FILES for SOURCE and CTX.
LOCATOR resolves `:id' targets.  Return a list of warning strings."
  (let ((warned (make-hash-table :test #'equal))
        (warnings nil))
    (dolist (op ops)
      (when (eq (org-relay-op-kind op) :import)
        (let* ((target (condition-case nil
                           (org-relay--resolve-target
                            source (org-relay-op-remote-item op) ctx)
                         (error nil)))
               (file (org-relay--target-file-path target locator)))
          (when (and file
                     (not (gethash file scanned-files))
                     (not (gethash file warned)))
            (puthash file t warned)
            (push (format
                   "Import target file %s was not scanned by locator `:managed'"
                   file)
                  warnings)))))
    (nreverse warnings)))

;;; Section 4: Stage 5 execution, post-write reconciliation, and 412 retry

(defun org-relay--resolve-container-id (spec containers keep-unknown)
  "Resolve container SPEC against CONTAINERS by ID or unambiguous name.
When KEEP-UNKNOWN is non-nil (or CONTAINERS is nil), return SPEC
verbatim if it does not match any container in CONTAINERS."
  (when (and (stringp spec) (not (string-empty-p spec)))
    (if (null containers)
        spec
      (or (when (cl-some (lambda (c) (equal (plist-get c :id) spec))
                         containers)
            spec)
          (let ((by-name (cl-remove-if-not
                          (lambda (c) (equal (plist-get c :name) spec))
                          containers)))
            (when (= (length by-name) 1)
              (plist-get (car by-name) :id)))
          (when keep-unknown spec)))))

(defun org-relay--prompt-container (containers ctx)
  "Prompt interactively to select a container from CONTAINERS under CTX.
Displays full `org-relay-container-path' hierarchy labels."
  (let ((label-counts (make-hash-table :test #'equal))
        (entries nil)
        (choices nil))
    (dolist (c containers)
      (let* ((id (plist-get c :id))
             (path (org-relay-container-path id ctx))
             (base-label (if path
                             (string-join path " > ")
                           (or (plist-get c :name) id))))
        (puthash base-label (1+ (gethash base-label label-counts 0))
                 label-counts)
        (push (cons base-label id) entries)))
    (dolist (pair (nreverse entries))
      (let* ((lbl (car pair))
             (id (cdr pair))
             (final (if (> (gethash lbl label-counts 0) 1)
                        (format "%s (%s)" lbl id)
                      lbl)))
        (push (cons final id) choices)))
    (setq choices (nreverse choices))
    (let ((picked (completing-read "Container: "
                                   (mapcar #'car choices)
                                   nil t)))
      (cdr (assoc picked choices)))))

(defun org-relay--select-container-for-export
    (source entry local-item ctx &optional explicit-id allow-prompt force-prompt)
  "Choose container ID for exporting ENTRY / LOCAL-ITEM under SOURCE and CTX.
Follows precedence: EXPLICIT-ID > LOCAL-ITEM `container-id' >
`:default-container' > prompt (only when ALLOW-PROMPT and `:containers'
are non-nil) > nil.  FORCE-PROMPT jumps straight to the prompt when
EXPLICIT-ID is nil and `:containers' is non-nil."
  (let ((containers (plist-get ctx :containers)))
    (cond
     (explicit-id
      (org-relay--resolve-container-id explicit-id containers t))
     ((and force-prompt allow-prompt containers)
      (org-relay--prompt-container containers ctx))
     ((org-relay-item-container-id local-item)
      (org-relay-item-container-id local-item))
     (t
      (let* ((dc (org-relay-source-default-container source))
             (dc-raw (if (functionp dc) (funcall dc entry ctx) dc))
             (dc-id (org-relay--resolve-container-id dc-raw containers nil)))
        (or dc-id
            (when (and allow-prompt containers)
              (org-relay--prompt-container containers ctx))))))))

(defun org-relay--reconcile-post-write
    (source ctx entry sent-item saved-item pull-fields
            &optional extra-org-patch write-ref prior-baseline)
  "Reconcile SAVED-ITEM back to heading at point and update `:RELAY_BASE:'.
SOURCE and CTX supply mappers and owned fields.  ENTRY is the heading
snapshot prior to patching (nil on `:import').  When SENT-ITEM is
non-nil, appends server-mutated non-lossy owned fields to PULL-FIELDS.
Applies EXTRA-ORG-PATCH when precomputed, writes `:RELAY_REF:' when
WRITE-REF is non-nil, re-reads and re-runs `:entry->item' on the
patched heading, and writes dual-hash `:RELAY_BASE:' preserving any
unpulled read-only fields from PRIOR-BASELINE.  Return the post-write
`org-relay-entry'."
  (let* ((backend (org-relay-source-backend source))
         (owned (org-relay--effective-owned-fields source))
         (supported (org-relay-backend-supported-statuses backend))
         (map (org-relay-source-map source))
         (has-body-conv (or (plist-get map :body-to-remote)
                            (plist-get map :body-to-org)))
         (entry->item (or (org-relay-source-entry->item source)
                          #'org-relay-default-entry->item))
         (item->patch (or (org-relay-source-item->patch source)
                          #'org-relay-default-item->patch))
         (final-pull (copy-sequence pull-fields)))
    (when sent-item
      (dolist (field owned)
        (unless (or (memq field final-pull)
                    (and (eq field 'body) has-body-conv))
          (let ((sh (org-relay--hash-field
                     field (org-relay-item-field saved-item field) supported))
                (th (org-relay--hash-field
                     field (org-relay-item-field sent-item field) supported)))
            (unless (equal sh th)
              (setq final-pull (append final-pull (list field))))))))
    (let ((patch
           (cond
            ((and extra-org-patch (null sent-item) (null final-pull))
             extra-org-patch)
            ((or final-pull (and entry (not (org-relay-entry-archived-p entry))))
             (funcall item->patch saved-item entry final-pull ctx))
            (t nil))))
      (when patch
        (org-relay-org--apply-patch-at-point patch)))
    (when write-ref
      (org-relay-org--write-sync-props write-ref nil))
    (let* ((patched-entry (org-relay-org--read-entry-at-point))
           (final-local (funcall entry->item patched-entry ctx))
           (ro-spec (if (org-relay-backend-read-only-p backend)
                        :all
                      (org-relay-item-read-only-fields saved-item)))
           (preserved
            (when prior-baseline
              (cl-remove-if-not
               (lambda (f)
                 (and (org-relay--field-read-only-p f ro-spec)
                      (not (memq f final-pull))
                      (assq f prior-baseline)))
               owned)))
           (new-base (org-relay--compute-baseline
                      final-local saved-item owned supported
                      prior-baseline preserved))
           (new-base-str (org-relay--format-baseline new-base))
           (old-base-str (org-relay-entry-prop patched-entry "RELAY_BASE")))
      (when (or write-ref (not (equal new-base-str old-base-str)))
        (org-relay-org--write-sync-props write-ref new-base-str)
        (let ((props (cl-remove "RELAY_BASE"
                                (org-relay-entry-properties patched-entry)
                                :key #'car
                                :test #'string-equal-ignore-case)))
          (setf (org-relay-entry-properties patched-entry)
                (append props (list (cons "RELAY_BASE" new-base-str))))))
      patched-entry)))

(defun org-relay--record-opened (buf tracker)
  "Record live buffer BUF as opened in TRACKER `(OPENED . MUTATED)'."
  (when (and buf (buffer-live-p buf) (not (memq buf (car tracker))))
    (push buf (car tracker)))
  buf)

(defun org-relay--record-mutated (buf tracker)
  "Record live buffer BUF as mutated in TRACKER `(OPENED . MUTATED)'."
  (when (and buf (buffer-live-p buf) (not (memq buf (cdr tracker))))
    (push buf (cdr tracker)))
  buf)

(defmacro org-relay--track-buffer-mutation (buf tracker &rest body)
  "Execute BODY and record BUF in TRACKER if its modified tick changed.
Tracks `buffer-chars-modified-tick' across BODY even on non-local exits."
  (declare (indent 2))
  (let ((buf-sym (make-symbol "buf"))
        (tracker-sym (make-symbol "tracker"))
        (tick-sym (make-symbol "tick")))
    `(let* ((,buf-sym ,buf)
            (,tracker-sym ,tracker)
            (,tick-sym (and (buffer-live-p ,buf-sym)
                            (buffer-chars-modified-tick ,buf-sym))))
       (unwind-protect
           (progn ,@body)
         (when (and (buffer-live-p ,buf-sym)
                    (not (eql (buffer-chars-modified-tick ,buf-sym) ,tick-sym)))
           (org-relay--record-mutated ,buf-sym ,tracker-sym))))))

(defun org-relay--snapshot-buffers ()
  "Return `(PRE-EXISTING . PRE-CLEAN)' lists of current buffers."
  (let* ((pre-existing (copy-sequence (buffer-list)))
         (pre-clean (cl-remove-if #'buffer-modified-p pre-existing)))
    (cons pre-existing pre-clean)))

(defun org-relay--finish-tracked-buffers (tracker pre-existing &optional pre-clean)
  "Finalize buffers in TRACKER against PRE-EXISTING under `inhibit-quit'.
Optional PRE-CLEAN lists pre-existing buffers unmodified before sync."
  (let ((inhibit-quit t))
    (org-relay-org--finish-buffers
     (cdr tracker) (car tracker) pre-existing org-relay-save-buffers pre-clean)))

(defun org-relay--open-entry-buffer (file tracker)
  "Open or reuse Org buffer visiting FILE and record it in TRACKER.
Checks `find-buffer-visiting' first so externally modified open files
reach `org-relay-org--preflight-buffer' without prompting to reread."
  (let ((buf (or (find-buffer-visiting file)
                 (org-relay-org--open-target-file file))))
    (org-relay--record-opened buf tracker)))

(defun org-relay--locate-entry-for-edit
    (entry entry-hits export-markers tracker)
  "Locate ENTRY for Stage 5 editing and return `(BUFFER . POS)'.
Uses EXPORT-MARKERS first, then ENTRY's `:file' with `:ID:' or hit
`:pos' from ENTRY-HITS.  Records opened buffers in TRACKER."
  (if-let* ((m (and export-markers (gethash entry export-markers))))
      (let ((buf (marker-buffer m)))
        (unless (and buf (buffer-live-p buf))
          (signal 'org-relay-item-error
                  (list "Anchored export marker buffer is no longer live"
                        :reason :heading-not-found)))
        (org-relay--record-opened buf tracker)
        (cons buf (marker-position m)))
    (let* ((hit (and entry-hits (gethash entry entry-hits)))
           (file (or (org-relay-entry-file entry) (plist-get hit :file))))
      (unless (and (stringp file) (not (string-empty-p file)))
        (signal 'org-relay-item-error
                (list "Cannot locate heading: missing file path"
                      :reason :heading-not-found)))
      (let ((buf (org-relay--open-entry-buffer file tracker))
            (id (org-relay-entry-prop entry "ID"))
            (pos (plist-get hit :pos)))
        (with-current-buffer buf
          (save-excursion
            (org-with-wide-buffer
              (let ((found
                     (or (when (and id (not (string-blank-p id)))
                           (org-relay-org--goto-id-in-buffer id))
                         (when (and (integerp pos)
                                    (>= pos (point-min))
                                    (<= pos (point-max)))
                           (goto-char pos)
                           (unless (org-before-first-heading-p)
                             (org-back-to-heading t)
                             (point))))))
                (unless found
                  (signal 'org-relay-item-error
                          (list (format "Heading not found in %s (id=%s)"
                                        file (or id "nil"))
                                :reason :heading-not-found
                                :file file
                                :id id)))
                (cons buf found)))))))))

(defun org-relay--make-mid-flight-conflict (op reason)
  "Create a `:conflict' `org-relay-op' from OP for Stage 5 failure REASON."
  (let* ((local-item (org-relay-op-local-item op))
         (push-fields (org-relay-op-push-fields op)))
    (org-relay-op-create
     :kind :conflict
     :entry (org-relay-op-entry op)
     :local-item local-item
     :remote-item (org-relay-op-remote-item op)
     :push-fields push-fields
     :pull-fields (org-relay-op-pull-fields op)
     :conflicts (mapcar (lambda (f)
                          (list f
                                (and local-item
                                     (org-relay-item-field local-item f))
                                reason))
                        (or push-fields '(revision)))
     :warnings (org-relay-op-warnings op))))

(defun org-relay--apply-remote-delete-tracking (buf pos entry source ctx tracker)
  "Apply `:remote-delete-policy' at BUF POS for ENTRY under SOURCE and CTX.
Snapshots `(BUFFER . TICK)' across `buffer-list' so newly opened and
pre-existing modified buffers (including `*_archive' files) are
recorded in TRACKER."
  (let ((before-ticks
         (mapcar (lambda (b) (cons b (buffer-chars-modified-tick b)))
                 (buffer-list))))
    (unwind-protect
        (org-relay--at-heading buf pos
          (org-relay-org--apply-remote-delete
           (org-relay--effective-remote-delete-policy source)
           entry ctx))
      (dolist (b (buffer-list))
        (when (or (eq b buf) (buffer-file-name b))
          (let ((prior (assq b before-ticks)))
            (cond
             ((null prior)
              (org-relay--record-opened b tracker)
              (when (buffer-modified-p b)
                (org-relay--record-mutated b tracker)))
             ((not (eql (buffer-chars-modified-tick b) (cdr prior)))
              (org-relay--record-mutated b tracker)))))))))

(defun org-relay--execute-update-at (op buf pos ctx tracker retry-remaining)
  "Execute `:update' OP at BUF POS under CTX with RETRY-REMAINING 412 retries.
TRACKER records opened and mutated buffers.  Return `(:applied OP)',
`(:conflict CONFLICT-OP)', or `(:noop OP)'."
  (let* ((source (plist-get ctx :source))
         (backend (org-relay-source-backend source))
         (entry (org-relay-op-entry op))
         (local-item (org-relay-op-local-item op))
         (remote-item (org-relay-op-remote-item op))
         (remote-id (org-relay-item-remote-id remote-item))
         (push-fields (org-relay-op-push-fields op))
         (pull-fields (org-relay-op-pull-fields op))
         (prior-base (org-relay--parse-baseline
                      (org-relay-entry-prop entry "RELAY_BASE"))))
    (org-relay-org--preflight-buffer buf)
    (if (null push-fields)
        (progn
          (org-relay--track-buffer-mutation buf tracker
            (org-relay--at-heading buf pos
              (org-relay--reconcile-post-write
               source ctx entry nil remote-item pull-fields
               (org-relay-op-org-patch op) nil
               (unless (eq prior-base :malformed) prior-base))))
          (list :applied op))
      (let* ((sent-item (org-relay--overlay-item
                         local-item remote-item push-fields ctx))
             (res (org-relay-backend-update
                   backend sent-item remote-item push-fields)))
        (cond
         ((org-relay-item-p res)
          (org-relay--track-buffer-mutation buf tracker
            (org-relay--at-heading buf pos
              (org-relay--reconcile-post-write
               source ctx entry sent-item res pull-fields
               nil nil
               (unless (eq prior-base :malformed) prior-base))))
          (let ((applied-op (org-relay-op-copy op)))
            (setf (org-relay-op-remote-item applied-op) res)
            (list :applied applied-op)))
         ((eq res :not-found)
          (list :conflict (org-relay--make-mid-flight-conflict op :not-found)))
         ((eq res :conflict)
          (if (<= retry-remaining 0)
              (list :conflict
                    (org-relay--make-mid-flight-conflict op :etag-conflict))
            (let ((fresh (org-relay-backend-get backend remote-id)))
              (if (eq fresh :not-found)
                  (let* ((cur-entry
                          (org-relay--at-heading buf pos
                            (org-relay-org--read-entry-at-point)))
                         (owned (org-relay--effective-owned-fields source))
                         (supported (org-relay-backend-supported-statuses backend))
                         (entry->item (or (org-relay-source-entry->item source)
                                          #'org-relay-default-entry->item))
                         (cur-local (funcall entry->item cur-entry ctx))
                         (cur-base (org-relay--parse-baseline
                                    (org-relay-entry-prop cur-entry "RELAY_BASE"))))
                    (if (and cur-base
                             (not (eq cur-base :malformed))
                             (not (org-relay--local-dirty-p
                                   cur-local cur-base owned supported)))
                        (progn
                          (org-relay--apply-remote-delete-tracking
                           buf pos cur-entry source ctx tracker)
                          (list :applied
                                (org-relay-op-create
                                 :kind :remote-deleted
                                 :entry cur-entry
                                 :local-item cur-local)))
                      (list :conflict
                            (org-relay--make-mid-flight-conflict
                             op :not-found))))
                (let* ((replan (org-relay-plan-sync
                                (list entry) (list fresh) nil ctx :full))
                       (next-op (car replan)))
                  (pcase (and next-op (org-relay-op-kind next-op))
                    (:update
                     (org-relay--execute-update-at
                      next-op buf pos ctx tracker (1- retry-remaining)))
                    (:conflict
                     (list :conflict next-op))
                    (:noop
                     (list :noop next-op))
                    (_
                     (list :conflict
                           (org-relay--make-mid-flight-conflict
                            op :etag-conflict)))))))))
         (t
          (signal 'org-relay-item-error
                  (list (format "Unexpected backend update result: %S" res)
                        :reason :invalid-update-result
                        :remote-id remote-id))))))))

(defun org-relay--execute-export-at
    (op buf pos ctx tracker
        &optional explicit-container allow-prompt force-prompt)
  "Export unlinked `:export' OP at BUF POS under CTX.
TRACKER records mutated buffers.  EXPLICIT-CONTAINER, ALLOW-PROMPT,
and FORCE-PROMPT control container selection.  Return a copy of OP
populated with post-write `entry' and `remote-item'."
  (let* ((source (plist-get ctx :source))
         (source-name (org-relay-source-name source))
         (backend (org-relay-source-backend source))
         (owned (org-relay--effective-owned-fields source))
         (entry (org-relay-op-entry op))
         (local-item (org-relay-op-local-item op)))
    (org-relay--ensure-writable source)
    (org-relay-org--preflight-buffer buf)
    (let* ((cid (org-relay--select-container-for-export
                 source entry local-item ctx
                 explicit-container allow-prompt force-prompt))
           (prepared (let ((copy (org-relay-item-copy local-item)))
                       (when cid
                         (setf (org-relay-item-container-id copy) cid))
                       copy))
           (sent-item (org-relay--overlay-item prepared nil owned ctx))
           (saved-item (org-relay-backend-create backend sent-item)))
      (unless (and (org-relay-item-p saved-item)
                   (stringp (org-relay-item-remote-id saved-item))
                   (not (string-empty-p (org-relay-item-remote-id saved-item))))
        (signal 'org-relay-item-error
                (list "Backend `create' returned item without valid `remote-id'"
                      :reason :invalid-create-result)))
      (let* ((ref (org-relay--format-ref
                   source-name (org-relay-item-remote-id saved-item)))
             (patched-entry
              (org-relay--track-buffer-mutation buf tracker
                (org-relay--at-heading buf pos
                  (org-relay--reconcile-post-write
                   source ctx entry sent-item saved-item nil nil ref nil))))
             (applied-op (org-relay-op-copy op)))
        (setf (org-relay-op-entry applied-op) patched-entry
              (org-relay-op-remote-item applied-op) saved-item)
        applied-op))))

(defun org-relay--execute-import (op ctx locator tracker)
  "Execute `:import' OP under CTX using LOCATOR, tracking buffers in TRACKER."
  (let* ((source (plist-get ctx :source))
         (source-name (org-relay-source-name source))
         (owned (org-relay--effective-owned-fields source))
         (item->patch (or (org-relay-source-item->patch source)
                          #'org-relay-default-item->patch))
         (remote-item (org-relay-op-remote-item op))
         (target (org-relay--resolve-target source remote-item ctx))
         (target-file (org-relay--target-file-path target locator)))
    ;; Preflight if target file is already open in a live buffer.
    (when-let* ((open-buf (and target-file (find-buffer-visiting target-file))))
      (org-relay-org--preflight-buffer open-buf))
    (let* ((patch (funcall item->patch remote-item nil owned ctx))
           (marker (org-relay-org--insert-heading target patch locator))
           (buf (marker-buffer marker)))
      (unwind-protect
          (progn
            (org-relay--record-opened buf tracker)
            (org-relay--record-mutated buf tracker)
            (let* ((ref (org-relay--format-ref
                         source-name (org-relay-item-remote-id remote-item)))
                   (patched-entry
                    (org-relay--at-heading buf marker
                      (org-relay--reconcile-post-write
                       source ctx nil nil remote-item nil nil ref nil)))
                   (applied-op (org-relay-op-copy op)))
              (setf (org-relay-op-entry applied-op) patched-entry)
              (list :applied applied-op)))
        (when (markerp marker)
          (set-marker marker nil))))))

(defun org-relay--execute-op
    (op ctx locator entry-hits export-markers tracker)
  "Execute a single planned `org-relay-op' OP under CTX.
LOCATOR, ENTRY-HITS, EXPORT-MARKERS, and TRACKER provide heading
location and buffer lifecycle tracking.  Return nil for non-actionable
ops, or a status plist `(:applied OP)' / `(:conflict OP)' / `(:noop OP)'."
  (pcase (org-relay-op-kind op)
    (:update
     (let* ((loc (org-relay--locate-entry-for-edit
                  (org-relay-op-entry op) entry-hits export-markers tracker)))
       (org-relay--execute-update-at
        op (car loc) (cdr loc) ctx tracker 1)))
    (:export
     (let ((loc (org-relay--locate-entry-for-edit
                 (org-relay-op-entry op) entry-hits export-markers tracker)))
       (list :applied
             (org-relay--execute-export-at
              op (car loc) (cdr loc) ctx tracker))))
    (:import
     (org-relay--execute-import op ctx locator tracker))
    (:remote-deleted
     (let* ((entry (org-relay-op-entry op))
            (loc (org-relay--locate-entry-for-edit
                  entry entry-hits export-markers tracker))
            (buf (car loc))
            (pos (cdr loc)))
       (org-relay-org--preflight-buffer buf)
       (org-relay--apply-remote-delete-tracking
        buf pos entry (plist-get ctx :source) ctx tracker)
       (list :applied op)))
    (_ nil)))

;;; Section 5: Batch orchestrator and report buffer UI

(defun org-relay--anchor-export-markers (ops entry-hits tracker)
  "Anchor unlinked `:export' locator `:pos' hits in OPS as live markers.
ENTRY-HITS maps entries to locator hits; TRACKER records buffers
opened for anchoring.  Return a hash table mapping entry (`eq') to marker."
  (let ((markers (make-hash-table :test #'eq)))
    (dolist (op ops)
      (when (eq (org-relay-op-kind op) :export)
        (let* ((entry (org-relay-op-entry op))
               (id (org-relay-entry-prop entry "ID"))
               (hit (gethash entry entry-hits))
               (file (or (org-relay-entry-file entry) (plist-get hit :file)))
               (pos (plist-get hit :pos)))
          (when (and (or (null id) (string-blank-p id))
                     (stringp file)
                     (integerp pos))
            (let ((buf (org-relay--open-entry-buffer file tracker)))
              (with-current-buffer buf
                (save-excursion
                  (org-with-wide-buffer
                    (when (and (>= pos (point-min)) (<= pos (point-max)))
                      (goto-char pos)
                      (unless (org-before-first-heading-p)
                        (org-back-to-heading t)
                        (puthash entry (point-marker) markers)))))))))))
    markers))

(defun org-relay--source-error-report (source-name err &optional prior-errors)
  "Build an 8-key report plist for SOURCE-NAME after source error ERR.
Optional PRIOR-ERRORS are prepended ahead of the record for ERR."
  (list :source-name source-name
        :ops nil
        :applied nil
        :conflicts nil
        :errors (append prior-errors
                        (list (org-relay--error-record :source err nil)))
        :warnings nil
        :unsaved-buffers nil
        :saved-files nil))

(defun org-relay--plan-and-apply-source
    (source ctx locator entries entry-hits managed-files
            all-remote all-deleted pull-kind next-cursor
            initial-errors initial-warnings dry-run)
  "Run Stages 2-5 for SOURCE and return an 8-key report plist.
CTX, LOCATOR, ENTRIES, ENTRY-HITS, MANAGED-FILES, ALL-REMOTE,
ALL-DELETED, PULL-KIND, NEXT-CURSOR, INITIAL-ERRORS, and
INITIAL-WARNINGS come from Stage 1 and trigger-mutation draining.
When DRY-RUN is non-nil, stops after planning without writing."
  (let* ((source-name (org-relay-source-name source))
         (scanned-files (org-relay--compute-scanned-files
                         source locator managed-files))
         (ops (org-relay-plan-sync
               entries all-remote all-deleted ctx pull-kind))
         (applied nil)
         (conflicts nil)
         (errors (nreverse (copy-sequence initial-errors)))
         (warnings (copy-sequence initial-warnings))
         (fin nil)
         (current-op nil)
         (deferred-pushes 0)
         (completed-normally nil)
         (budget (and (numberp org-relay-push-budget-seconds)
                      (> org-relay-push-budget-seconds 0)
                      org-relay-push-budget-seconds)))
    (dolist (op ops)
      (when (org-relay-op-warnings op)
        (setq warnings (append warnings (org-relay-op-warnings op))))
      (pcase (org-relay-op-kind op)
        (:conflict (push op conflicts))
        (:error (push (org-relay--integrity-error-record op) errors))))
    (setq warnings
          (append warnings
                  (org-relay--check-import-targets
                   ops source ctx locator scanned-files)))
    (if dry-run
        (setq completed-normally t)
      (condition-case err
          (pcase-let* ((`(,pre-existing . ,pre-clean)
                        (org-relay--snapshot-buffers))
                       (org-relay--in-sync t)
                       (tracker (cons nil nil))
                       (export-markers nil)
                       (push-elapsed 0.0)
                       (pushes-attempted 0))
            (unwind-protect
                (progn
                  (setq export-markers
                        (org-relay--anchor-export-markers
                         ops entry-hits tracker))
                  (dolist (op ops)
                    (let ((kind (org-relay-op-kind op)))
                      (when (memq kind '(:update :export :import :remote-deleted))
                        (let ((is-push (or (eq kind :export)
                                           (and (eq kind :update)
                                                (org-relay-op-push-fields op)))))
                          (if (and is-push
                                   budget
                                   (> pushes-attempted 0)
                                   (>= push-elapsed budget))
                              (cl-incf deferred-pushes)
                            (setq current-op op)
                            (let ((t0 (when is-push (funcall org-relay--now-fn))))
                              (unwind-protect
                                  (condition-case item-err
                                      (pcase (org-relay--execute-op
                                              op ctx locator entry-hits
                                              export-markers tracker)
                                        (`(,(and res-kind (or :applied :conflict :noop))
                                           ,res-op)
                                         (pcase res-kind
                                           (:applied (push res-op applied))
                                           (:conflict (push res-op conflicts)))
                                         (dolist (w (org-relay-op-warnings res-op))
                                           (unless (member w warnings)
                                             (setq warnings
                                                   (append warnings (list w)))))))
                                    (org-relay-item-error
                                     (push (org-relay--error-record :item item-err op)
                                           errors)))
                                (when is-push
                                  (cl-incf pushes-attempted)
                                  (cl-incf push-elapsed
                                           (max 0.0 (- (funcall org-relay--now-fn)
                                                       t0)))))))))))
                  (setq current-op nil
                        completed-normally t))
              (when (hash-table-p export-markers)
                (maphash (lambda (_k m)
                           (when (markerp m) (set-marker m nil)))
                         export-markers))
              (setq fin (org-relay--finish-tracked-buffers
                         tracker pre-existing pre-clean))))
        (org-relay-source-error
         (push (org-relay--error-record :source err current-op) errors))))
    (when (> deferred-pushes 0)
      (setq warnings
            (append
             warnings
             (list
              (format
               "Push time budget (%.1fs) reached; deferred %d push operation(s) to next sync"
               budget deferred-pushes)))))
    (setq applied (nreverse applied)
          conflicts (nreverse conflicts)
          errors (append (nreverse errors) (plist-get fin :save-errors)))
    (when (and (not dry-run)
               completed-normally
               (zerop deferred-pushes)
               (null errors)
               (null conflicts)
               next-cursor)
      (org-relay--write-cursor source-name next-cursor))
    (list :source-name source-name
          :ops ops
          :applied applied
          :conflicts conflicts
          :errors errors
          :warnings warnings
          :unsaved-buffers (plist-get fin :unsaved-buffers)
          :saved-files (plist-get fin :saved-files))))

(defun org-relay--run-source-1 (source &optional dry-run full)
  "Execute the 5-stage sync pipeline for SOURCE without re-entrancy guarding.
Binds `org-relay--in-sync' across Stages 1-5 when DRY-RUN is nil,
brackets the run with `org-relay-backend-begin-run' and
`org-relay-backend-end-run', and drains pending trigger mutations
before Stage 3.  When FULL is non-nil, bypasses any saved cursor."
  (let* ((source-name (org-relay-source-name source))
         (backend (org-relay-source-backend source))
         (locator org-relay-locator)
         (org-relay--in-sync (not dry-run))
         (run-begun nil))
    (unwind-protect
        (condition-case err
            (progn
              (org-relay-backend-begin-run backend)
              (setq run-begun t)
              (pcase-let*
                  ((containers (org-relay-backend-list-containers backend))
                   (ctx (list :source source :containers containers))
                   (cursor (unless full
                             (alist-get source-name (org-relay--read-cursors))))
                   (pull-res (org-relay--pull-with-retry
                              backend source-name cursor))
                   (pull-kind (or (plist-get pull-res :kind) :full))
                   (remote-items (plist-get pull-res :items))
                   (deleted-ids (plist-get pull-res :deleted-ids))
                   (next-cursor (plist-get pull-res :next-cursor))
                   (`(,entries ,entry-hits ,managed-files)
                    (org-relay--read-managed-entries source locator))
                   (`(,all-remote ,all-deleted ,fetch-errors)
                    (org-relay--fetch-missing-active
                     entries remote-items deleted-ids pull-kind ctx))
                   (`(,eff-remote ,eff-deleted ,drain-warnings)
                    (if dry-run
                        (list all-remote all-deleted nil)
                      (org-relay--drain-pending-trigger-mutations
                       source ctx entries all-remote all-deleted pull-kind))))
                (org-relay--plan-and-apply-source
                 source ctx locator entries entry-hits managed-files
                 eff-remote eff-deleted pull-kind next-cursor
                 fetch-errors drain-warnings dry-run)))
          (org-relay-source-error
           (org-relay--source-error-report source-name err)))
      (when run-begun
        (org-relay-backend-end-run backend)))))

(defun org-relay--run-source (source &optional dry-run full)
  "Run the 5-stage sync pipeline for SOURCE and return a report plist.
When DRY-RUN is non-nil, stops after planning without mutating remote
records, Org buffers, or cursors.  When FULL is non-nil, bypasses any
saved sync cursor."
  (unless dry-run
    (org-relay--guard-reentrant-sync)
    (org-relay--cancel-active-async (org-relay-source-name source)))
  (org-relay--run-source-1 source dry-run full))

(cl-defun org-relay--run-source-async
    (source &key full dry-run
            (save-buffers nil save-buffers-p)
            (push-budget-seconds nil push-budget-p)
            on-done on-cancel apply-gate)
  "Asynchronously run the 5-stage sync pipeline for SOURCE.
Captures `org-relay-save-buffers' (overridden by SAVE-BUFFERS),
`org-relay-push-budget-seconds' (overridden by PUSH-BUDGET-SECONDS),
`org-relay-locator', and `org-relay-cursor-file' at start.  When FULL
is non-nil, ignores saved cursors.  When DRY-RUN is non-nil, plans
without mutating files, remotes, or cursors.

Optional APPLY-GATE is called before Stage 2-5 with `(INFO PROCEED
ABORT)' and may return a zero-argument cancel thunk; INFO is a plist
`(:source SOURCE :all-remote ITEMS :ctx CTX :locator LOCATOR)'.
ON-DONE is called last with the 8-key report plist (or nil if aborted
by APPLY-GATE) after `org-relay--in-sync' is exited and
`org-relay-after-sync-functions' has run.  ON-CANCEL is invoked when
external code cancels the run via `org-relay--cancel-active-async'.
Return a zero-argument cancel thunk."
  (let* ((source-name (org-relay-source-name source))
         (backend (org-relay-source-backend source))
         (eff-save-policy (if save-buffers-p save-buffers org-relay-save-buffers))
         (eff-push-budget (if push-budget-p
                              push-budget-seconds
                            org-relay-push-budget-seconds))
         (eff-locator org-relay-locator)
         (eff-cursor-file org-relay-cursor-file)
         (finished nil)
         (current-cancel nil)
         (run-begun nil)
         (active-entry nil)
         (cancel-run nil))
    (cl-labels
        ((cleanup-run ()
           (when active-entry
             (let ((cell (assq source-name org-relay--active-async-syncs)))
               (when (and cell (eq (cdr cell) active-entry))
                 (setq org-relay--active-async-syncs
                       (delq cell org-relay--active-async-syncs)))))
           (when run-begun
             (setq run-begun nil)
             (org-relay-backend-end-run backend)))
         (finish-with-report (report)
           (unless finished
             (setq finished t
                   current-cancel nil)
             (cleanup-run)
             (unless dry-run
               (let ((org-relay-save-buffers eff-save-policy))
                 (org-relay--run-after-sync-hooks (list report))))
             (when (functionp on-done)
               (funcall on-done report))))
         (abort-cleanly ()
           (unless finished
             (setq finished t
                   current-cancel nil)
             (unwind-protect
                 (cleanup-run)
               (unless dry-run
                 (org-relay--prune-present-trigger-mutations
                  source-name eff-locator)))
             (when (functionp on-done)
               (funcall on-done nil))))
         (fail-source (err)
           (unless finished
             (unless dry-run
               (org-relay--prune-present-trigger-mutations
                source-name eff-locator))
             (finish-with-report
              (org-relay--source-error-report source-name err))))
         (wait-locator-ready (on-ready)
           (let ((org-relay-org-mem--non-blocking t)
                 (ready-p (and (listp eff-locator)
                               (plist-get eff-locator :ready-p)))
                 (busy-p (and (listp eff-locator)
                              (plist-get eff-locator :busy-p)))
                 (on-ready-fn (and (listp eff-locator)
                                   (plist-get eff-locator :on-ready))))
             (cond
              ((or (null ready-p) (funcall ready-p))
               (funcall on-ready))
              ((and (functionp busy-p) (not (funcall busy-p)))
               (fail-source
                (list 'org-relay-source-error
                      "Locator is not ready and no scan is active"
                      :reason :org-mem-unready)))
              ((not (functionp on-ready-fn))
               (fail-source
                (list 'org-relay-source-error
                      "Locator is not ready"
                      :reason :org-mem-unready)))
              (t
               (let ((wait-done nil)
                     (unsub nil)
                     (timer nil))
                 (cl-labels
                     ((cleanup-wait ()
                        (when timer
                          (let ((tm timer))
                            (setq timer nil)
                            (funcall org-relay--cancel-timer-fn tm)))
                        (when (functionp unsub)
                          (let ((fn unsub))
                            (setq unsub nil)
                            (funcall fn)))))
                   (setq timer
                         (funcall
                          org-relay--run-at-time-fn
                          org-relay--locator-ready-timeout-seconds nil
                          (lambda ()
                            (unless (or finished wait-done)
                              (setq wait-done t
                                    current-cancel nil)
                              (cleanup-wait)
                              (fail-source
                               (list 'org-relay-source-error
                                     "Timed out waiting for locator to become ready"
                                     :reason :org-mem-unready))))))
                   (setq unsub
                         (funcall
                          on-ready-fn
                          (lambda ()
                            (unless (or finished wait-done)
                              (setq wait-done t
                                    current-cancel nil)
                              (cleanup-wait)
                              (funcall on-ready)))))
                   (when (and (not finished) (not wait-done))
                     (setq current-cancel
                           (lambda ()
                             (setq wait-done t)
                             (cleanup-wait))))))))))
         (start-step-c (ctx pull-kind next-cursor all-remote all-deleted fetch-errs)
           (unless finished
             (cl-flet
                 ((do-apply ()
                    (unless finished
                      (if (and (not dry-run) org-relay--in-sync)
                          (fail-source
                           (list 'org-relay-source-error
                                 "Cannot apply async sync while another sync is running"
                                 :reason :reentrant-sync))
                        (let ((report nil))
                          (let ((org-relay--in-sync (not dry-run))
                                (org-relay-org-mem--non-blocking t)
                                (org-relay-save-buffers eff-save-policy)
                                (org-relay-push-budget-seconds eff-push-budget)
                                (org-relay-locator eff-locator)
                                (org-relay-cursor-file eff-cursor-file))
                            (setq report
                                  (condition-case err
                                      (pcase-let*
                                          ((`(,entries ,entry-hits ,managed-files)
                                            (org-relay--read-managed-entries
                                             source eff-locator))
                                           (`(,eff-remote ,eff-deleted
                                                          ,drain-warnings)
                                            (if dry-run
                                                (list all-remote all-deleted nil)
                                              (org-relay--drain-pending-trigger-mutations
                                               source ctx entries all-remote
                                               all-deleted pull-kind))))
                                        (org-relay--plan-and-apply-source
                                         source ctx eff-locator entries entry-hits
                                         managed-files eff-remote eff-deleted
                                         pull-kind next-cursor fetch-errs
                                         drain-warnings dry-run))
                                    (org-relay-source-error
                                     (org-relay--source-error-report
                                      source-name err fetch-errs)))))
                          (finish-with-report report))))))
               (if (functionp apply-gate)
                   (let ((gate-done nil)
                         (info (list :source source
                                     :all-remote all-remote
                                     :ctx ctx
                                     :locator eff-locator)))
                     (let ((c (funcall
                               apply-gate
                               info
                               (lambda ()
                                 (unless (or finished gate-done)
                                   (setq gate-done t
                                         current-cancel nil)
                                   (do-apply)))
                               (lambda ()
                                 (unless (or finished gate-done)
                                   (setq gate-done t
                                         current-cancel nil)
                                   (abort-cleanly))))))
                       (when (and (not finished) (not gate-done))
                         (setq current-cancel c))))
                 (wait-locator-ready #'do-apply)))))
         (start-step-b (ctx pull-res)
           (unless finished
             (let ((pull-kind (or (plist-get pull-res :kind) :full))
                   (remote-items (plist-get pull-res :items))
                   (deleted-ids (plist-get pull-res :deleted-ids))
                   (next-cursor (plist-get pull-res :next-cursor)))
               (if (or (eq pull-kind :full)
                       (and (eq pull-kind :delta)
                            (org-relay-backend-read-only-p backend)))
                   (start-step-c ctx pull-kind next-cursor
                                 remote-items deleted-ids nil)
                 (wait-locator-ready
                  (lambda ()
                    (unless finished
                      (condition-case err
                          (let* ((org-relay-org-mem--non-blocking t)
                                 (read-res (org-relay--read-managed-entries
                                            source eff-locator))
                                 (entries (car read-res))
                                 (missing-ids (org-relay--missing-active-ids
                                               entries remote-items deleted-ids
                                               pull-kind ctx)))
                            (if (null missing-ids)
                                (start-step-c ctx pull-kind next-cursor
                                              remote-items deleted-ids nil)
                              (let ((step-done nil))
                                (let ((c (org-relay--fetch-missing-active-async
                                          backend missing-ids remote-items
                                          deleted-ids
                                          (lambda (all-r all-d fetch-errs)
                                            (unless (or finished step-done)
                                              (setq step-done t
                                                    current-cancel nil)
                                              (start-step-c ctx pull-kind
                                                            next-cursor all-r
                                                            all-d fetch-errs)))
                                          (lambda (ferr)
                                            (unless (or finished step-done)
                                              (setq step-done t
                                                    current-cancel nil)
                                              (fail-source ferr))))))
                                  (when (and (not finished) (not step-done))
                                    (setq current-cancel c))))))
                        (error (fail-source err))))))))))
         (start-step-a ()
           (condition-case err
               (progn
                 (org-relay-backend-begin-run backend)
                 (setq run-begun t)
                 (let ((lc-done nil))
                   (let ((c (org-relay-backend-list-containers-async
                             backend
                             (lambda (containers)
                               (unless (or finished lc-done)
                                 (setq lc-done t
                                       current-cancel nil)
                                 (let* ((ctx (list :source source
                                                   :containers containers))
                                        (cursor
                                         (unless full
                                           (let ((org-relay-cursor-file
                                                  eff-cursor-file))
                                             (alist-get
                                              source-name
                                              (org-relay--read-cursors)))))
                                        (pull-done nil))
                                   (let ((pc (org-relay--pull-with-retry-async
                                              backend source-name cursor
                                              (lambda (pull-res)
                                                (unless (or finished pull-done)
                                                  (setq pull-done t
                                                        current-cancel nil)
                                                  (start-step-b ctx pull-res)))
                                              (lambda (perr)
                                                (unless (or finished pull-done)
                                                  (setq pull-done t
                                                        current-cancel nil)
                                                  (fail-source perr))))))
                                     (when (and (not finished) (not pull-done))
                                       (setq current-cancel pc))))))
                             (lambda (lerr)
                               (unless (or finished lc-done)
                                 (setq lc-done t
                                       current-cancel nil)
                                 (fail-source lerr))))))
                     (when (and (not finished) (not lc-done))
                       (setq current-cancel c)))))
             (error (fail-source err)))))
      (setq cancel-run
            (lambda ()
              (unless finished
                (setq finished t)
                (let ((c current-cancel))
                  (setq current-cancel nil)
                  (unwind-protect
                      (when (functionp c) (funcall c))
                    (cleanup-run)
                    (unless dry-run
                      (org-relay--prune-present-trigger-mutations
                       source-name eff-locator)))))))
      (unless dry-run
        (setq active-entry (list :cancel cancel-run :on-cancel on-cancel)
              org-relay--active-async-syncs
              (cons (cons source-name active-entry)
                    (cl-remove source-name org-relay--active-async-syncs
                               :key #'car :test #'eq))))
      (start-step-a)
      cancel-run)))

(defun org-relay--message-async-summary (reports)
  "Emit a concise echo-area summary for completed async REPORTS."
  (let ((applied 0)
        (conflicts 0)
        (errors 0)
        (warnings 0))
    (dolist (r reports)
      (cl-incf applied (length (plist-get r :applied)))
      (cl-incf conflicts (length (plist-get r :conflicts)))
      (cl-incf errors (length (plist-get r :errors)))
      (cl-incf warnings (length (plist-get r :warnings))))
    (cond
     ((or (> errors 0) (> conflicts 0))
      (message
       "org-relay: synced %d source(s) (%d applied, %d conflict(s), %d error(s); see %s)"
       (length reports) applied conflicts errors org-relay-report-buffer-name))
     ((> warnings 0)
      (message "org-relay: synced %d source(s) (%d applied, %d warning(s))"
               (length reports) applied warnings))
     (t
      (message "org-relay: synced %d source(s) (%d applied)"
               (length reports) applied)))))

(define-derived-mode org-relay-report-mode special-mode "Org-Relay-Report"
  "Major mode for viewing `org-relay' sync reports and dry-run previews."
  (setq-local truncate-lines t))

(defun org-relay--op-label (op)
  "Return a short human label describing OP."
  (let* ((entry (org-relay-op-entry op))
         (ritem (org-relay-op-remote-item op))
         (litem (org-relay-op-local-item op))
         (title (or (and entry (org-relay-entry-title entry))
                    (and ritem (org-relay-item-title ritem))
                    (and litem (org-relay-item-title litem))
                    "<untitled>"))
         (rid (or (and ritem (org-relay-item-remote-id ritem))
                  (and litem (org-relay-item-remote-id litem))
                  (when-let* ((e entry)
                              (parsed (org-relay--parse-ref
                                       (org-relay-entry-prop e "RELAY_REF"))))
                    (cdr parsed)))))
    (if rid
        (format "%s [%s]" title rid)
      title)))

(defun org-relay--render-report (reports &optional dry-run display)
  "Render REPORTS into `org-relay-report-buffer-name' and return the buffer.
Marks headers as dry-run when DRY-RUN is non-nil and calls
`display-buffer' when DISPLAY is non-nil."
  (let ((buf (get-buffer-create org-relay-report-buffer-name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (if dry-run
                    "Org-Relay Dry-Run Preview\n"
                  "Org-Relay Sync Report\n"))
        (insert (make-string 40 ?=) "\n\n")
        (if (null reports)
            (insert "No sources configured in `org-relay-sources'.\n")
          (dolist (report reports)
            (let* ((sname (plist-get report :source-name))
                   (ops (plist-get report :ops))
                   (applied (plist-get report :applied))
                   (conflicts (plist-get report :conflicts))
                   (errors (plist-get report :errors))
                   (warnings (plist-get report :warnings))
                   (unsaved (plist-get report :unsaved-buffers))
                   (actionable (cl-remove-if
                                (lambda (op)
                                  (eq (org-relay-op-kind op) :noop))
                                ops)))
              (insert (format "Source: %s%s\n"
                              sname (if dry-run " (dry-run)" "")))
              (insert (format "  Planned: %d total (%d actionable), Applied: %d, Conflicts: %d, Errors: %d, Warnings: %d\n"
                              (length ops) (length actionable) (length applied)
                              (length conflicts) (length errors) (length warnings)))
              (when actionable
                (insert "  Operations:\n")
                (dolist (op actionable)
                  (insert (format "    - %-15s %s"
                                  (org-relay-op-kind op)
                                  (org-relay--op-label op)))
                  (when (org-relay-op-push-fields op)
                    (insert (format " push=%S" (org-relay-op-push-fields op))))
                  (when (org-relay-op-pull-fields op)
                    (insert (format " pull=%S" (org-relay-op-pull-fields op))))
                  (when (org-relay-op-org-patch op)
                    (insert (format " patch=%S" (org-relay-op-org-patch op))))
                  (insert "\n")))
              (when conflicts
                (insert "  Conflicts:\n")
                (dolist (cop conflicts)
                  (insert (format "    - %s: %S\n"
                                  (org-relay--op-label cop)
                                  (org-relay-op-conflicts cop)))))
              (when errors
                (insert "  Errors:\n")
                (dolist (err errors)
                  (insert (format "    - [%s] %s\n"
                                  (plist-get err :scope)
                                  (plist-get err :message)))))
              (when warnings
                (insert "  Warnings:\n")
                (dolist (w warnings)
                  (insert (format "    - %s\n" w))))
              (when unsaved
                (insert (format "  Unsaved buffers: %s\n"
                                (mapconcat #'buffer-name unsaved ", "))))
              (insert "\n"))))
        (goto-char (point-min)))
      (org-relay-report-mode))
    (when display
      (display-buffer buf))
    buf))

;;; Section 6: Public interactive commands

;;;###autoload
(defun org-relay-sync-all (&optional dry-run full)
  "Sync every configured source in `org-relay-sources'.
When DRY-RUN is non-nil, plan without writing.  When FULL (or prefix
argument) is non-nil, ignore saved cursors for a full resync.  Runs
`org-relay-after-sync-functions' once after live syncs when
`org-relay-sources' is non-empty.  Return the list of report plists."
  (interactive (list nil current-prefix-arg))
  (unless dry-run
    (org-relay--guard-reentrant-sync)
    (dolist (src org-relay-sources)
      (org-relay--cancel-active-async (org-relay-source-name src))))
  (let ((reports
         (let ((org-relay--in-sync (not dry-run)))
           (mapcar (lambda (src)
                     (org-relay--run-source-1 src dry-run full))
                   org-relay-sources))))
    (when (called-interactively-p 'any)
      (org-relay--render-report reports dry-run t))
    (unless dry-run
      (org-relay--run-after-sync-hooks reports))
    reports))

;;;###autoload
(defun org-relay-sync-source (source-name &optional dry-run full)
  "Sync the single configured source named SOURCE-NAME.
When DRY-RUN is non-nil, plan without writing.  When FULL (or prefix
argument) is non-nil, ignore any saved cursor.  Runs
`org-relay-after-sync-functions' once after live syncs with a
one-element list containing the report.  Return a report plist."
  (interactive
   (list (org-relay--read-source-name "Sync source: ")
         nil
         current-prefix-arg))
  (unless dry-run
    (org-relay--guard-reentrant-sync))
  (let* ((source (org-relay--find-source source-name))
         (report (org-relay--run-source source dry-run full)))
    (when (called-interactively-p 'any)
      (org-relay--render-report (list report) dry-run t))
    (unless dry-run
      (org-relay--run-after-sync-hooks (list report)))
    report))

;;;###autoload
(defun org-relay-sync-all-async (&optional full)
  "Asynchronously sync every configured source in `org-relay-sources'.
When FULL (or prefix argument) is non-nil, ignore saved cursors for a
full resync.  Signals `user-error' when `org-relay-sources' is empty.
Cancels any in-flight async syncs for target sources before starting.
When called interactively, populates `*org-relay-report*' without
displaying it and emits a concise echo-area summary.  Return a
zero-argument cancel thunk."
  (interactive (list current-prefix-arg))
  (org-relay--guard-reentrant-sync)
  (unless org-relay-sources
    (user-error "No sources configured in `org-relay-sources'"))
  (let* ((sources (copy-sequence org-relay-sources))
         (total (length sources))
         (reports (make-vector total nil))
         (remaining total)
         (interactive-p (called-interactively-p 'any))
         (cancels nil))
    (dolist (src sources)
      (org-relay--cancel-active-async (org-relay-source-name src)))
    (when interactive-p
      (message "org-relay: syncing %d source(s)..." total))
    (let ((idx 0)
          (finish-slot
           (lambda (slot report)
             (when report
               (aset reports slot report))
             (cl-decf remaining)
             (when (= remaining 0)
               (let ((all (delq nil (append reports nil))))
                 (when (and interactive-p all)
                   (org-relay--render-report all nil nil)
                   (org-relay--message-async-summary all)))))))
      (dolist (src sources)
        (let ((slot idx))
          (push (org-relay--run-source-async
                 src
                 :full full
                 :on-done (lambda (report) (funcall finish-slot slot report))
                 :on-cancel (lambda () (funcall finish-slot slot nil)))
                cancels))
        (setq idx (1+ idx))))
    (setq cancels (nreverse cancels))
    (lambda ()
      (dolist (fn cancels)
        (when (functionp fn) (funcall fn))))))

;;;###autoload
(defun org-relay-sync-source-async (source-name &optional full)
  "Asynchronously sync the single configured source named SOURCE-NAME.
When FULL (or prefix argument) is non-nil, ignore any saved cursor.
Cancels any in-flight async sync for SOURCE-NAME before starting.
When called interactively, populates `*org-relay-report*' without
displaying it and emits a concise echo-area summary.  Return a
zero-argument cancel thunk."
  (interactive
   (list (org-relay--read-source-name "Sync source (async): ")
         current-prefix-arg))
  (org-relay--guard-reentrant-sync)
  (let* ((source (org-relay--find-source source-name))
         (sname (org-relay-source-name source))
         (interactive-p (called-interactively-p 'any)))
    (org-relay--cancel-active-async sname)
    (when interactive-p
      (message "org-relay: syncing %s..." sname))
    (org-relay--run-source-async
     source
     :full full
     :on-done
     (lambda (report)
       (when (and interactive-p report)
         (org-relay--render-report (list report) nil nil)
         (org-relay--message-async-summary (list report)))))))

;;;###autoload
(defun org-relay-dry-run (&optional source-name)
  "Preview planned sync operations without modifying files or remotes.
When SOURCE-NAME is non-nil, preview only that source; otherwise
preview every source in `org-relay-sources'.  Populates the read-only
`*org-relay-report*' buffer and returns the list of report plists."
  (interactive
   (list (when current-prefix-arg
           (org-relay--read-source-name "Dry-run source: "))))
  (let* ((sources (if source-name
                      (list (org-relay--find-source source-name))
                    org-relay-sources))
         (reports (mapcar (lambda (src) (org-relay--run-source src t nil))
                          sources)))
    (org-relay--render-report reports t (not noninteractive))
    reports))

;;;###autoload
(defun org-relay-sync-item-at-point (&optional conflict-policy)
  "Sync the linked Org heading at point (or agenda `org-hd-marker').
Passes `:containers nil' in `ctx' to avoid extra round trips.  When
CONFLICT-POLICY (or interactively with `\\[universal-argument]') is
provided, overrides the source's `:conflict-policy' for this heading.
Signals `user-error' if the heading is unlinked.  Return a report plist."
  (interactive
   (list (when current-prefix-arg
           (intern (completing-read
                    "Conflict policy override: "
                    '(":prefer-local" ":prefer-remote")
                    nil t)))))
  (org-relay--guard-reentrant-sync)
  (let* ((marker (org-relay-org--resolve-point-marker))
         (snap (org-relay--snapshot-buffers))
         (pre-existing (car snap))
         (pre-clean (cdr snap)))
    (unwind-protect
        (pcase-let*
            ((buf (marker-buffer marker))
             (pos (marker-position marker))
             (entry (org-relay--at-heading buf pos
                      (org-relay-org--read-entry-at-point)))
             (`(,base-source . ,remote-id)
              (org-relay--resolve-linked-ref
               (org-relay-entry-prop entry "RELAY_REF")))
             (source-name (org-relay-source-name base-source))
             (source (if conflict-policy
                         (let ((cp (org-relay-source-copy base-source)))
                           (setf (org-relay-source-conflict-policy cp)
                                 conflict-policy)
                           cp)
                       base-source))
             (backend (org-relay-source-backend source)))
          (org-relay--cancel-active-async source-name)
          (let ((org-relay--in-sync t)
                (run-begun nil))
            (unwind-protect
                (progn
                  (org-relay-backend-begin-run backend)
                  (setq run-begun t)
                  (let* ((ctx (list :source source :containers nil))
                         (fetched (org-relay-backend-get backend remote-id))
                         (ops (if (eq fetched :not-found)
                                  (org-relay-plan-sync
                                   (list entry) nil (list remote-id) ctx :full)
                                (org-relay-plan-sync
                                 (list entry) (list fetched) nil ctx :full)))
                         (op (car ops))
                         (applied nil)
                         (conflicts nil)
                         (errors nil)
                         (warnings (copy-sequence (and op (org-relay-op-warnings op))))
                         (tracker (cons nil nil))
                         (fin nil))
                    (unwind-protect
                        (when op
                          (pcase (org-relay-op-kind op)
                            (:conflict (push op conflicts))
                            (:error (push (org-relay--integrity-error-record op) errors))
                            (:update
                             (condition-case item-err
                                 (pcase (org-relay--execute-update-at
                                         op buf pos ctx tracker 1)
                                   (`(,(and kind (or :applied :conflict :noop)) ,res-op)
                                    (pcase kind
                                      (:applied (push res-op applied))
                                      (:conflict (push res-op conflicts)))
                                    (dolist (w (org-relay-op-warnings res-op))
                                      (unless (member w warnings)
                                        (setq warnings
                                              (append warnings (list w)))))))
                               (org-relay-item-error
                                (push (org-relay--error-record :item item-err op)
                                      errors))))
                            (:remote-deleted
                             (condition-case item-err
                                 (progn
                                   (org-relay-org--preflight-buffer buf)
                                   (org-relay--apply-remote-delete-tracking
                                    buf pos entry source ctx tracker)
                                   (push op applied))
                               (org-relay-item-error
                                (push (org-relay--error-record :item item-err op)
                                      errors))))
                            (_ nil)))
                      (setq fin (org-relay--finish-tracked-buffers
                                 tracker pre-existing pre-clean)))
                    (list :source-name source-name
                          :ops ops
                          :applied (nreverse applied)
                          :conflicts (nreverse conflicts)
                          :errors (append (nreverse errors) (plist-get fin :save-errors))
                          :warnings warnings
                          :unsaved-buffers (plist-get fin :unsaved-buffers)
                          :saved-files (plist-get fin :saved-files))))
              (when run-begun
                (org-relay-backend-end-run backend)))))
      (set-marker marker nil))))

(defun org-relay--in-auto-repeat-p ()
  "Return non-nil when `org-auto-repeat-maybe' is active on the call stack."
  (let ((found nil))
    (mapbacktrace
     (lambda (_evald func _args _flags)
       (when (eq func 'org-auto-repeat-maybe)
         (setq found t))))
    found))

;;;###autoload
(defun org-relay-sync-item-at-point-maybe (&optional change-plist)
  "Hook-safe single-item sync wrapper for `org-trigger-hook'.
CHANGE-PLIST is the plist passed by `org-trigger-hook'.  Returns nil
immediately when `org-relay--in-sync' is non-nil, not in `org-mode',
before the first heading, `:type' is not `todo-state-change', the
heading lacks `:RELAY_REF:', the referenced source is unregistered or
read-only, `:type' is `todo-state-change' on a source that does not own
`status', or `org-auto-repeat-maybe' is active on the call stack.
When an async sync is already active for the heading's source,
snapshots the heading into `org-relay--pending-trigger-mutations' and
returns `:queued'.  Catches errors and emits a warning without
aborting `org-todo'."
  (unless (or org-relay--in-sync
              (and change-plist
                   (not (eq (plist-get change-plist :type) 'todo-state-change)))
              (org-relay--in-auto-repeat-p))
    (let* ((pos (plist-get change-plist :position))
           (target-buf (if (and (markerp pos) (marker-buffer pos))
                           (marker-buffer pos)
                         (current-buffer))))
      (when (buffer-live-p target-buf)
        (with-current-buffer target-buf
          (when (derived-mode-p 'org-mode)
            (save-excursion
              (when (or (integerp pos) (markerp pos))
                (goto-char pos))
              (unless (org-before-first-heading-p)
                (org-back-to-heading t)
                (when-let* ((ref (org-entry-get (point) "RELAY_REF" nil))
                            (parsed (and (not (string-blank-p ref))
                                         (org-relay--parse-ref ref)))
                            (source (cl-find-if
                                     (lambda (s)
                                       (eq (org-relay-source-name s) (car parsed)))
                                     org-relay-sources))
                            (backend (org-relay-source-backend source)))
                  (unless (or (org-relay-backend-read-only-p backend)
                              (and (eq (plist-get change-plist :type)
                                       'todo-state-change)
                                   (not (memq 'status
                                              (org-relay--effective-owned-fields
                                               source)))))
                    (let ((source-name (org-relay-source-name source)))
                      (if (org-relay--source-async-active-p source-name)
                          (let ((entry (org-relay-org--read-entry-at-point)))
                            (org-relay--enqueue-trigger-mutation
                             source-name
                             (list :source-name source-name
                                   :remote-id (cdr parsed)
                                   :org-id (org-relay-entry-prop entry "ID")
                                   :file (org-relay-entry-file entry)
                                   :entry entry
                                   :from (plist-get change-plist :from)
                                   :to (plist-get change-plist :to)
                                   :queued-at (funcall org-relay--now-fn)
                                   :attempts 0))
                            :queued)
                        (condition-case err
                            (let ((report (org-relay-sync-item-at-point)))
                              (dolist (e (plist-get report :errors))
                                (when (eq (plist-get (plist-get e :detail) :reason)
                                          :save-error)
                                  (display-warning
                                   'org-relay
                                   (format "Single-item sync save error: %s"
                                           (plist-get e :message))
                                   :warning)))
                              report)
                          (error
                           (display-warning
                            'org-relay
                            (format "Single-item sync failed: %s"
                                    (error-message-string err))
                            :warning)
                           nil))))))))))))))

;;;###autoload
(defun org-relay-push-new-at-point (&optional source-name container-id)
  "Enroll the unlinked Org heading at point into SOURCE-NAME.
Optional CONTAINER-ID selects the remote container explicitly; with
prefix argument `\\[universal-argument]', forces a container prompt
when the backend lists containers.  Signals `user-error' if the
heading is already linked, and fails fast with
`org-relay-source-error' (`:reason :unsupported') on read-only
backends before modifying Org.  Return a report plist."
  (interactive
   (list (when (> (length org-relay-sources) 1)
           (org-relay--read-source-name "Push new item to source: "))
         nil))
  (org-relay--guard-reentrant-sync)
  (let* ((marker (org-relay-org--resolve-point-marker))
         (snap (org-relay--snapshot-buffers))
         (pre-existing (car snap))
         (pre-clean (cdr snap))
         (force-prompt (and current-prefix-arg (null container-id))))
    (unwind-protect
        (let* ((buf (marker-buffer marker))
               (pos (marker-position marker))
               (existing-ref
                (org-relay--at-heading buf pos
                  (org-entry-get (point) "RELAY_REF" nil))))
          (when (and (stringp existing-ref) (not (string-blank-p existing-ref)))
            (user-error "Heading at point is already linked (`:RELAY_REF:' %s)"
                        existing-ref))
          (let* ((source
                  (org-relay--find-source
                   (or source-name
                       (org-relay--read-source-name
                        "Push new item to source: "))))
                 (source-name (org-relay-source-name source))
                 (backend (org-relay-source-backend source)))
            (org-relay--ensure-writable source)
            (org-relay--cancel-active-async source-name)
            (org-relay-org--preflight-buffer buf)
            (let ((org-relay--in-sync t)
                  (run-begun nil))
              (unwind-protect
                  (progn
                    (org-relay-backend-begin-run backend)
                    (setq run-begun t)
                    (let* ((containers (org-relay-backend-list-containers backend))
                           (ctx (list :source source :containers containers))
                           (entry (org-relay--at-heading buf pos
                                    (org-relay-org--read-entry-at-point)))
                           (entry->item (or (org-relay-source-entry->item source)
                                            #'org-relay-default-entry->item))
                           (local-item (funcall entry->item entry ctx))
                           (tracker (cons nil nil))
                           (fin nil)
                           (planned-op (org-relay-op-create
                                        :kind :export
                                        :entry entry
                                        :local-item local-item))
                           (applied-op nil))
                      (unwind-protect
                          (setq applied-op
                                (org-relay--execute-export-at
                                 planned-op buf pos ctx tracker
                                 container-id t force-prompt))
                        (setq fin (org-relay--finish-tracked-buffers
                                   tracker pre-existing pre-clean)))
                      (list :source-name source-name
                            :ops (list planned-op)
                            :applied (list applied-op)
                            :conflicts nil
                            :errors (plist-get fin :save-errors)
                            :warnings nil
                            :unsaved-buffers (plist-get fin :unsaved-buffers)
                            :saved-files (plist-get fin :saved-files))))
                (when run-begun
                  (org-relay-backend-end-run backend))))))
      (set-marker marker nil))))

;;;###autoload
(defun org-relay-delete-at-point ()
  "Delete the remote record linked to the heading at point and unlink it.
Fails fast with `org-relay-source-error' (`:reason :unsupported') on
read-only backends, confirms interactively via `y-or-n-p', preflights
the buffer, calls `org-relay-backend-delete', and strips `:RELAY_REF:'
and `:RELAY_BASE:' only after `:ok'.  Return `:ok', or nil if canceled."
  (interactive)
  (org-relay--guard-reentrant-sync)
  (let* ((marker (org-relay-org--resolve-point-marker))
         (snap (org-relay--snapshot-buffers))
         (pre-existing (car snap))
         (pre-clean (cdr snap)))
    (unwind-protect
        (pcase-let*
            ((buf (marker-buffer marker))
             (pos (marker-position marker))
             (`(,source . ,remote-id)
              (org-relay--resolve-linked-ref
               (org-relay--at-heading buf pos
                 (org-entry-get (point) "RELAY_REF" nil))))
             (source-name (org-relay-source-name source))
             (backend (org-relay-source-backend source)))
          (org-relay--ensure-writable source)
          (org-relay--cancel-active-async source-name)
          (when (y-or-n-p
                 (format "Delete remote item `%s' from `%s'? "
                         remote-id source-name))
            (let ((org-relay--in-sync t)
                  (run-begun nil))
              (unwind-protect
                  (progn
                    (org-relay-org--preflight-buffer buf)
                    (org-relay-backend-begin-run backend)
                    (setq run-begun t)
                    (when (eq (org-relay-backend-delete backend remote-id) :ok)
                      (let ((tracker (cons nil nil)))
                        (unwind-protect
                            (org-relay--track-buffer-mutation buf tracker
                              (org-relay--at-heading buf pos
                                (org-relay-org--strip-sync-props)))
                          (dolist (se (plist-get (org-relay--finish-tracked-buffers
                                                  tracker pre-existing pre-clean)
                                                 :save-errors))
                            (display-warning
                             'org-relay (plist-get se :message) :warning))))
                      :ok))
                (when run-begun
                  (org-relay-backend-end-run backend))))))
      (set-marker marker nil))))

;;;###autoload
(defun org-relay-unlink-at-point ()
  "Strip `:RELAY_REF:' and `:RELAY_BASE:' from the heading at point locally.
Makes zero remote calls and returns nil."
  (interactive)
  (org-relay--guard-reentrant-sync)
  (let ((marker (org-relay-org--resolve-point-marker)))
    (unwind-protect
        (let* ((buf (marker-buffer marker))
               (pos (marker-position marker))
               (ref (org-relay--at-heading buf pos
                      (org-entry-get (point) "RELAY_REF" nil)))
               (parsed (and (stringp ref) (org-relay--parse-ref ref))))
          (when parsed
            (org-relay--cancel-active-async (car parsed)))
          (let ((org-relay--in-sync t))
            (org-relay-org--preflight-buffer buf)
            (org-relay--at-heading buf pos
              (org-relay-org--strip-sync-props))))
      (set-marker marker nil)))
  nil)

(provide 'org-relay)

;;; org-relay.el ends here
