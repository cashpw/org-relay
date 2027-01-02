;;; org-relay-auto.el --- Background periodic sync mode for org-relay -*- lexical-binding: t; -*-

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

;; Periodic background synchronization minor mode for `org-relay'.
;;
;; Schedules per-source one-shot timers driven by each source's
;; `:sync-interval' (or `org-relay-auto-default-interval'), runs remote
;; reads asynchronously, gates Stage 5 buffer application so active
;; minibuffers or modified target Org buffers are never disrupted,
;; coalesces overdue timers after system sleep/wake, applies
;; exponential backoff on transient failures, pauses on auth errors
;; until recovery, and exposes a read-only `*org-relay-status*' view.
;;
;; Loading `org-relay-auto' installs zero hooks, timers, or advice.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org-relay)

(defvar org-agenda-mode-hook)
(defvar org-relay-org-mem--non-blocking)

;;; Section 1: Customization and internal configuration

(defgroup org-relay-auto nil
  "Periodic background synchronization for `org-relay'."
  :group 'org-relay
  :prefix "org-relay-auto-")

(defcustom org-relay-auto-default-interval nil
  "Default periodic sync interval in seconds when a source omits `:sync-interval'.
When nil, only sources with an explicit `:sync-interval' sync automatically."
  :type '(choice (const :tag "Opt-in per source" nil)
                 (number :tag "Seconds"))
  :group 'org-relay-auto)

(defcustom org-relay-auto-save-buffers :unmodified
  "Buffer save policy dynamically bound to `org-relay-save-buffers' on auto-sync."
  :type '(choice (const :tag "Save and kill sync-opened buffers only" :opened-only)
                 (const :tag "Save sync-opened and pre-clean open buffers" :unmodified)
                 (const :tag "Save all modified buffers" :all)
                 (const :tag "Never save automatically" :never))
  :group 'org-relay-auto)

(defcustom org-relay-auto-push-budget-seconds 15
  "Wall-clock push time budget in seconds bound during auto-sync Stage 5."
  :type '(choice (const :tag "Unlimited" nil)
                 (number :tag "Seconds"))
  :group 'org-relay-auto)

(defcustom org-relay-auto-max-backoff-seconds 7200
  "Maximum backoff delay in seconds after repeated transient sync failures."
  :type 'number
  :group 'org-relay-auto)

(defcustom org-relay-auto-warn-after-failures 3
  "Number of consecutive transient failures before emitting a warning."
  :type 'integer
  :group 'org-relay-auto)

(defcustom org-relay-auto-startup-catch-up t
  "When non-nil, run an initial catch-up sync shortly after enabling the mode."
  :type 'boolean
  :group 'org-relay-auto)

(defcustom org-relay-auto-agenda-catch-up nil
  "When non-nil, trigger stale sources asynchronously when opening Org Agenda."
  :type 'boolean
  :group 'org-relay-auto)

(defcustom org-relay-auto-agenda-stale-seconds 300
  "Minimum seconds since a source's last attempt before agenda catch-up runs."
  :type 'number
  :group 'org-relay-auto)

(defconst org-relay-status-buffer-name "*org-relay-status*"
  "Name of the buffer displaying `org-relay' auto-sync status.")

(defconst org-relay-auto--auth-reasons
  '(:auth :missing-token :invalid-token)
  "Source error `:reason' keywords that pause auto-sync until recovery.")

(defvar org-relay-auto--wake-overshoot-seconds 60
  "Timer wall-clock overshoot in seconds interpreted as system sleep/wake.")

(defvar org-relay-auto--wake-settle-seconds 25
  "Coalesced settle delay in seconds before firing overdue post-wake syncs.")

(defvar org-relay-auto--defer-delay-seconds 5
  "Delay in seconds between apply-gate retries when Emacs is busy.")

(defvar org-relay-auto--max-apply-defers 12
  "Maximum apply-gate deferrals before aborting and rescheduling a tick.")

(defvar org-relay-auto--startup-delay-seconds 10
  "Delay in seconds after locator readiness before startup catch-up runs.")

(defvar org-relay-auto--now-fn #'float-time
  "Zero-argument clock returning epoch seconds as a number.")

(defvar org-relay-auto--run-at-time-fn #'run-at-time
  "Timer scheduling function matching `run-at-time'.")

(defvar org-relay-auto--cancel-timer-fn #'cancel-timer
  "Timer cancellation function matching `cancel-timer'.")

(defvar org-relay-auto--active-minibuffer-fn #'active-minibuffer-window
  "Zero-argument predicate returning non-nil while a minibuffer is active.")

(defvar org-relay-auto--selected-window-buffer-fn
  (lambda () (window-buffer (selected-window)))
  "Zero-argument function returning the buffer in the selected window.")

;;; Section 2: Per-source scheduler state

(cl-defstruct (org-relay-auto--state
               (:constructor org-relay-auto--state-create))
  "Runtime scheduler state tracked per source name."
  timer
  due-at
  in-flight
  cancel-fn
  last-attempt
  last-success
  (consecutive-failures 0)
  paused-reason
  last-error)

(defvar org-relay-auto--states (make-hash-table :test #'eq)
  "Hash table mapping source symbols to `org-relay-auto--state' structs.")

(defvar org-relay-auto--wake-timer nil
  "Coalesced timer waiting to dispatch overdue sources after sleep/wake.")

(defvar org-relay-auto--wake-sources nil
  "List of overdue source symbols coalesced into `org-relay-auto--wake-timer'.")

(defvar org-relay-auto--startup-timer nil
  "One-shot timer delaying startup catch-up after locator readiness.")

(defvar org-relay-auto--startup-unsub nil
  "Unsubscribe thunk waiting on locator `:on-ready' for startup catch-up.")

(defvar org-relay-auto--agenda-timers nil
  "List of pending zero-delay timers scheduled by agenda catch-up.")

(defvar org-relay-auto-sync-mode nil)

(defun org-relay-auto--ensure-state (source-name)
  "Return the `org-relay-auto--state' struct for SOURCE-NAME, creating if absent."
  (or (gethash source-name org-relay-auto--states)
      (puthash source-name (org-relay-auto--state-create)
               org-relay-auto--states)))

(defun org-relay-auto--find-source (source-name)
  "Return configured `org-relay-source' named SOURCE-NAME, or nil."
  (cl-find-if (lambda (s) (eq (org-relay-source-name s) source-name))
              org-relay-sources))

(defun org-relay-auto--source-interval (source)
  "Return positive sync interval in seconds for SOURCE, or nil."
  (let ((iv (or (org-relay-source-sync-interval source)
                org-relay-auto-default-interval)))
    (when (and (numberp iv) (> iv 0))
      iv)))

(defun org-relay-auto--cancel-state-timer (state)
  "Cancel any pending scheduled timer on STATE."
  (when-let* ((tm (org-relay-auto--state-timer state)))
    (setf (org-relay-auto--state-timer state) nil
          (org-relay-auto--state-due-at state) nil)
    (funcall org-relay-auto--cancel-timer-fn tm)))

(defun org-relay-auto--source-error (report)
  "Return the first `:source' scope error record in REPORT, or nil."
  (cl-find-if
   (lambda (e) (eq (plist-get e :scope) :source))
   (plist-get report :errors)))

;;; Section 3: Apply-gate checks

(defun org-relay-auto--buffer-blocks-apply-p (buf info)
  "Return non-nil when active BUF should defer Stage 5 application for INFO."
  (when (and (buffer-live-p buf)
             (buffer-file-name buf)
             (buffer-modified-p buf)
             (with-current-buffer buf (derived-mode-p 'org-mode)))
    (let* ((org-relay-org-mem--non-blocking t)
           (source (plist-get info :source))
           (source-name (org-relay-source-name source))
           (locator (or (plist-get info :locator) org-relay-locator))
           (target (org-relay-source-target source))
           (buf-path (org-relay--canonical-path (buffer-file-name buf))))
      (or
       (and buf-path
            (if (functionp target)
                (let ((ctx (plist-get info :ctx)))
                  (cl-some
                   (lambda (item)
                     (equal (condition-case nil
                                (org-relay--target-file-path
                                 (org-relay--resolve-target source item ctx)
                                 locator)
                              (error nil))
                            buf-path))
                   (plist-get info :all-remote)))
              (equal (condition-case nil
                         (org-relay--target-file-path target locator)
                       (error nil))
                     buf-path)))
       (with-current-buffer buf
         (save-excursion
           (org-with-wide-buffer
             (goto-char (point-min))
             (let ((case-fold-search t)
                   (re (concat "^[ \t]*:RELAY_REF:[ \t]+"
                               (regexp-quote (symbol-name source-name))
                               "/")))
               (not (null (re-search-forward re nil t)))))))))))

(defun org-relay-auto--make-apply-gate ()
  "Return an `:apply-gate' callback enforcing minibuffer/locator/buffer guards."
  (lambda (info proceed abort)
    (let ((defers 0)
          (defer-timer nil)
          (done nil))
      (cl-labels
          ((cancel ()
             (setq done t)
             (when defer-timer
               (let ((tm defer-timer))
                 (setq defer-timer nil)
                 (funcall org-relay-auto--cancel-timer-fn tm))))
           (blocked-p ()
             (or org-relay--in-sync
                 (not (null (funcall org-relay-auto--active-minibuffer-fn)))
                 (when-let* ((loc (or (plist-get info :locator) org-relay-locator))
                             (ready-p (and (listp loc) (plist-get loc :ready-p))))
                   (not (funcall ready-p)))
                 (org-relay-auto--buffer-blocks-apply-p
                  (funcall org-relay-auto--selected-window-buffer-fn) info)))
           (try-apply ()
             (unless done
               (setq defer-timer nil)
               (cond
                ((not org-relay-auto-sync-mode)
                 (cancel)
                 (funcall abort))
                ((not (blocked-p))
                 (setq done t)
                 (funcall proceed))
                ((>= defers org-relay-auto--max-apply-defers)
                 (setq done t)
                 (funcall abort))
                (t
                 (cl-incf defers)
                 (setq defer-timer
                       (funcall org-relay-auto--run-at-time-fn
                                org-relay-auto--defer-delay-seconds nil
                                #'try-apply)))))))
        (try-apply)
        #'cancel))))

;;; Section 4: Timer scheduling, wake settle, backoff, and dispatch

(defun org-relay-auto--arm-source (source &optional delay)
  "Schedule the next one-shot timer for SOURCE after optional DELAY seconds."
  (when org-relay-auto-sync-mode
    (when-let* ((base-interval (org-relay-auto--source-interval source)))
      (let* ((source-name (org-relay-source-name source))
             (state (org-relay-auto--ensure-state source-name)))
        (unless (or (org-relay-auto--state-paused-reason state)
                    (org-relay-auto--state-in-flight state))
          (org-relay-auto--cancel-state-timer state)
          (let* ((eff-delay (or delay base-interval))
                 (expected (+ (funcall org-relay-auto--now-fn) eff-delay)))
            (setf (org-relay-auto--state-due-at state) expected
                  (org-relay-auto--state-timer state)
                  (funcall org-relay-auto--run-at-time-fn
                           eff-delay nil
                           #'org-relay-auto--on-timer
                           source-name expected))))))))

(defun org-relay-auto--handle-report (source state report)
  "Update STATE for SOURCE from completed auto-sync REPORT and reschedule."
  (let* ((source-name (org-relay-source-name source))
         (base-interval (org-relay-auto--source-interval source))
         (now (funcall org-relay-auto--now-fn))
         (auth-err (cl-find-if
                    (lambda (e)
                      (memq (plist-get (plist-get e :detail) :reason)
                            org-relay-auto--auth-reasons))
                    (plist-get report :errors)))
         (src-err (org-relay-auto--source-error report)))
    (cond
     (auth-err
      (let ((reason (plist-get (plist-get auth-err :detail) :reason))
            (msg (plist-get auth-err :message)))
        (org-relay-auto--cancel-state-timer state)
        (cl-incf (org-relay-auto--state-consecutive-failures state))
        (setf (org-relay-auto--state-paused-reason state) reason
              (org-relay-auto--state-last-error state) msg)
        (display-warning
         'org-relay
         (format
          "Auto-sync paused for `%s' (%s): %s.  Run `M-x org-relay-auto-resume' or manual sync after fixing authentication."
          source-name reason msg)
         :warning)))
     (src-err
      (let* ((failures (cl-incf (org-relay-auto--state-consecutive-failures state)))
             (msg (plist-get src-err :message))
             (delay (when base-interval
                      (min org-relay-auto-max-backoff-seconds
                           (* base-interval (expt 2 (max 0 (1- failures))))))))
        (setf (org-relay-auto--state-last-error state) msg)
        (when (and (integerp org-relay-auto-warn-after-failures)
                   (> org-relay-auto-warn-after-failures 0)
                   (= failures org-relay-auto-warn-after-failures))
          (display-warning
           'org-relay
           (format "Auto-sync for `%s' failed %d consecutive times: %s"
                   source-name failures msg)
           :warning))
        (when delay
          (org-relay-auto--arm-source source delay))))
     (t
      (setf (org-relay-auto--state-consecutive-failures state) 0
            (org-relay-auto--state-paused-reason state) nil
            (org-relay-auto--state-last-error state) nil
            (org-relay-auto--state-last-success state) now)
      (org-relay-auto--arm-source source)))))

(defun org-relay-auto--start-source (source)
  "Launch an asynchronous auto-sync tick for SOURCE when eligible."
  (when org-relay-auto-sync-mode
    (let* ((source-name (org-relay-source-name source))
           (state (org-relay-auto--ensure-state source-name)))
      (unless (or (org-relay-auto--state-in-flight state)
                  (org-relay-auto--state-paused-reason state))
        (if (org-relay--source-async-active-p source-name)
            (org-relay-auto--arm-source source)
          (org-relay-auto--cancel-state-timer state)
          (setq org-relay-auto--wake-sources
                (delq source-name org-relay-auto--wake-sources))
          (setf (org-relay-auto--state-in-flight state) t
                (org-relay-auto--state-last-attempt state)
                (funcall org-relay-auto--now-fn))
          (let* ((settled nil)
                 (settle
                  (lambda (&optional report)
                    (unless settled
                      (setq settled t)
                      (setf (org-relay-auto--state-in-flight state) nil
                            (org-relay-auto--state-cancel-fn state) nil)
                      (when org-relay-auto-sync-mode
                        (when-let* ((cur (org-relay-auto--find-source
                                          source-name)))
                          (if (null report)
                              (org-relay-auto--arm-source cur)
                            (org-relay-auto--handle-report
                             cur state report)))))))
                 (cancel
                  (org-relay--run-source-async
                   source
                   :save-buffers org-relay-auto-save-buffers
                   :push-budget-seconds org-relay-auto-push-budget-seconds
                   :apply-gate (org-relay-auto--make-apply-gate)
                   :on-cancel settle
                   :on-done settle)))
            (unless settled
              (setf (org-relay-auto--state-cancel-fn state) cancel))))))))

(defun org-relay-auto--on-wake-settle ()
  "Dispatch overdue sources coalesced after a wall-clock wake overshoot."
  (let ((sources (nreverse org-relay-auto--wake-sources)))
    (setq org-relay-auto--wake-sources nil
          org-relay-auto--wake-timer nil)
    (when org-relay-auto-sync-mode
      (dolist (sname sources)
        (when-let* ((src (org-relay-auto--find-source sname)))
          (when (org-relay-auto--source-interval src)
            (org-relay-auto--start-source src)))))))

(defun org-relay-auto--on-timer (source-name expected)
  "Handle scheduled timer expiration for SOURCE-NAME expected at EXPECTED."
  (when org-relay-auto-sync-mode
    (let ((state (org-relay-auto--ensure-state source-name))
          (source (org-relay-auto--find-source source-name))
          (now (funcall org-relay-auto--now-fn)))
      (setf (org-relay-auto--state-timer state) nil
            (org-relay-auto--state-due-at state) nil)
      (when (and source (org-relay-auto--source-interval source))
        (if (> (- now expected) org-relay-auto--wake-overshoot-seconds)
            (progn
              (unless (memq source-name org-relay-auto--wake-sources)
                (push source-name org-relay-auto--wake-sources))
              ;; Selectively cancel ONLY overdue timers; leave future timers intact.
              (maphash
               (lambda (other-name other-state)
                 (when (and (not (eq other-name source-name))
                            (org-relay-auto--state-timer other-state)
                            (org-relay-auto--state-due-at other-state)
                            (<= (org-relay-auto--state-due-at other-state) now))
                   (org-relay-auto--cancel-state-timer other-state)
                   (unless (memq other-name org-relay-auto--wake-sources)
                     (push other-name org-relay-auto--wake-sources))))
               org-relay-auto--states)
              (unless org-relay-auto--wake-timer
                (setq org-relay-auto--wake-timer
                      (funcall org-relay-auto--run-at-time-fn
                               org-relay-auto--wake-settle-seconds nil
                               #'org-relay-auto--on-wake-settle))))
          (org-relay-auto--start-source source))))))

;;; Section 5: After-sync observer, startup catch-up, and agenda catch-up

(defun org-relay-auto--observe-after-sync (reports)
  "Observe completed REPORTS on `org-relay-after-sync-functions'.
Clears auth-pause and backoff on clean manual syncs and ensures every
active auto-sync source has a live timer or in-flight run."
  (when org-relay-auto-sync-mode
    (let ((now (funcall org-relay-auto--now-fn)))
      (dolist (report reports)
        (let* ((sname (plist-get report :source-name))
               (source (org-relay-auto--find-source sname)))
          (when (and source (org-relay-auto--source-interval source))
            (let ((state (org-relay-auto--ensure-state sname)))
              (unless (org-relay-auto--state-in-flight state)
                (setf (org-relay-auto--state-last-attempt state) now)
                (unless (org-relay-auto--source-error report)
                  (setf (org-relay-auto--state-paused-reason state) nil
                        (org-relay-auto--state-consecutive-failures state) 0
                        (org-relay-auto--state-last-error state) nil
                        (org-relay-auto--state-last-success state) now)
                  (org-relay-auto--arm-source source)))))))
      ;; Safety net: ensure no eligible non-paused source lacks a timer.
      (dolist (source org-relay-sources)
        (when (org-relay-auto--source-interval source)
          (let* ((sname (org-relay-source-name source))
                 (state (org-relay-auto--ensure-state sname)))
            (when (and (not (org-relay-auto--state-paused-reason state))
                       (not (org-relay-auto--state-in-flight state))
                       (not (org-relay-auto--state-timer state))
                       (not (memq sname org-relay-auto--wake-sources)))
              (org-relay-auto--arm-source source))))))))

(defun org-relay-auto--run-startup-catch-up ()
  "Run initial catch-up sync for auto-sync sources not yet attempted."
  (setq org-relay-auto--startup-timer nil)
  (when org-relay-auto-sync-mode
    (dolist (source org-relay-sources)
      (when (org-relay-auto--source-interval source)
        (let ((state (org-relay-auto--ensure-state
                      (org-relay-source-name source))))
          (unless (or (org-relay-auto--state-paused-reason state)
                      (org-relay-auto--state-in-flight state)
                      (org-relay-auto--state-last-attempt state))
            (org-relay-auto--start-source source)))))))

(defun org-relay-auto--schedule-startup-catch-up ()
  "Schedule startup catch-up after locator readiness and startup delay."
  (when (and org-relay-auto-sync-mode
             org-relay-auto-startup-catch-up
             (cl-some #'org-relay-auto--source-interval org-relay-sources))
    (cl-flet
        ((arm-delay ()
           (when (and org-relay-auto-sync-mode
                      (null org-relay-auto--startup-timer))
             (setq org-relay-auto--startup-timer
                   (funcall org-relay-auto--run-at-time-fn
                            org-relay-auto--startup-delay-seconds nil
                            #'org-relay-auto--run-startup-catch-up)))))
      (let* ((locator org-relay-locator)
             (ready-p (and (listp locator) (plist-get locator :ready-p)))
             (on-ready (and (listp locator) (plist-get locator :on-ready))))
        (cond
         ((or (null ready-p) (funcall ready-p))
          (arm-delay))
         ((functionp on-ready)
          (setq org-relay-auto--startup-unsub
                (funcall on-ready
                         (lambda ()
                           (setq org-relay-auto--startup-unsub nil)
                           (arm-delay))))))))))

(defun org-relay-auto--run-agenda-catch-up ()
  "Trigger stale non-paused auto-sync sources asynchronously."
  (when (and org-relay-auto-sync-mode
             org-relay-auto-agenda-catch-up
             (not org-relay--in-sync))
    (let ((now (funcall org-relay-auto--now-fn)))
      (dolist (source org-relay-sources)
        (when (org-relay-auto--source-interval source)
          (let* ((sname (org-relay-source-name source))
                 (state (org-relay-auto--ensure-state sname))
                 (last (org-relay-auto--state-last-attempt state)))
            (when (and (not (org-relay-auto--state-paused-reason state))
                       (not (org-relay-auto--state-in-flight state))
                       (not (org-relay--source-async-active-p sname))
                       (or (null last)
                           (>= (- now last) org-relay-auto-agenda-stale-seconds)))
              (org-relay-auto--start-source source))))))))

(defun org-relay-auto--on-agenda-open ()
  "Defer agenda catch-up via a zero-delay timer when opening Org Agenda."
  (when (and org-relay-auto-sync-mode
             org-relay-auto-agenda-catch-up
             (not org-relay--in-sync))
    (let ((tm nil))
      (setq tm
            (funcall org-relay-auto--run-at-time-fn
                     0 nil
                     (lambda ()
                       (setq org-relay-auto--agenda-timers
                             (delq tm org-relay-auto--agenda-timers))
                       (org-relay-auto--run-agenda-catch-up))))
      (push tm org-relay-auto--agenda-timers))))

;;; Section 6: Mode teardown and public commands

(defun org-relay-auto--teardown ()
  "Cancel all timers, hooks, subscriptions, and in-flight auto-syncs."
  (remove-hook 'org-relay-after-sync-functions
               #'org-relay-auto--observe-after-sync)
  (remove-hook 'org-agenda-mode-hook #'org-relay-auto--on-agenda-open)
  (when org-relay-auto--wake-timer
    (let ((tm org-relay-auto--wake-timer))
      (setq org-relay-auto--wake-timer nil)
      (funcall org-relay-auto--cancel-timer-fn tm)))
  (setq org-relay-auto--wake-sources nil)
  (when org-relay-auto--startup-timer
    (let ((tm org-relay-auto--startup-timer))
      (setq org-relay-auto--startup-timer nil)
      (funcall org-relay-auto--cancel-timer-fn tm)))
  (when (functionp org-relay-auto--startup-unsub)
    (let ((fn org-relay-auto--startup-unsub))
      (setq org-relay-auto--startup-unsub nil)
      (funcall fn)))
  (let ((agenda-tms org-relay-auto--agenda-timers))
    (setq org-relay-auto--agenda-timers nil)
    (dolist (tm agenda-tms)
      (funcall org-relay-auto--cancel-timer-fn tm)))
  (maphash
   (lambda (_sname state)
     (org-relay-auto--cancel-state-timer state)
     (when-let* ((cancel (org-relay-auto--state-cancel-fn state)))
       (setf (org-relay-auto--state-in-flight state) nil
             (org-relay-auto--state-cancel-fn state) nil)
       (funcall cancel))
     (setf (org-relay-auto--state-in-flight state) nil))
   org-relay-auto--states))

;;;###autoload
(define-minor-mode org-relay-auto-sync-mode
  "Global minor mode running periodic asynchronous `org-relay' syncs."
  :global t
  :lighter nil
  :group 'org-relay-auto
  (org-relay-auto--teardown)
  (when org-relay-auto-sync-mode
    (add-hook 'org-relay-after-sync-functions
              #'org-relay-auto--observe-after-sync 90)
    (add-hook 'org-agenda-mode-hook #'org-relay-auto--on-agenda-open)
    (dolist (source org-relay-sources)
      (when (org-relay-auto--source-interval source)
        (org-relay-auto--arm-source source)))
    (org-relay-auto--schedule-startup-catch-up)))

(define-derived-mode org-relay-status-mode special-mode "Org-Relay-Status"
  "Major mode for viewing `org-relay' auto-sync status."
  (setq-local truncate-lines t))

(defun org-relay-auto--format-due (due-at now)
  "Format timer DUE-AT relative to NOW, or \"-\" when nil."
  (if (numberp due-at)
      (let ((delta (round (- due-at now))))
        (if (<= delta 0)
            "overdue"
          (format "in %ds" delta)))
    "-"))

(defun org-relay-auto--source-state-label (source state)
  "Return a human-readable status label for SOURCE and STATE."
  (let ((sname (org-relay-source-name source))
        (interval (org-relay-auto--source-interval source)))
    (cond
     ((or (and state (org-relay-auto--state-in-flight state))
          (org-relay--source-async-active-p sname))
      "in-flight")
     ((and state (org-relay-auto--state-paused-reason state))
      "paused")
     ((null interval)
      "manual")
     ((not org-relay-auto-sync-mode)
      "disabled")
     ((memq sname org-relay-auto--wake-sources)
      "wake-settle")
     ((and state (org-relay-auto--state-timer state))
      "scheduled")
     (t "idle"))))

;;;###autoload
(defun org-relay-status ()
  "Display `org-relay' auto-sync status in `*org-relay-status*'."
  (interactive)
  (let ((buf (get-buffer-create org-relay-status-buffer-name))
        (now (funcall org-relay-auto--now-fn)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Org-Relay Auto-Sync Status\n")
        (insert (make-string 40 ?=) "\n\n")
        (insert (format "Mode: %s | Queued trigger mutations: %d\n\n"
                        (if org-relay-auto-sync-mode "enabled" "disabled")
                        (org-relay--pending-trigger-count)))
        (if (null org-relay-sources)
            (insert "No sources configured in `org-relay-sources'.\n")
          (dolist (source org-relay-sources)
            (let* ((sname (org-relay-source-name source))
                   (state (gethash sname org-relay-auto--states))
                   (interval (org-relay-auto--source-interval source))
                   (label (org-relay-auto--source-state-label source state))
                   (last-ok (and state (org-relay-auto--state-last-success state)))
                   (due-at (and state (org-relay-auto--state-due-at state)))
                   (fails (if state
                              (org-relay-auto--state-consecutive-failures state)
                            0))
                   (paused (and state (org-relay-auto--state-paused-reason state)))
                   (last-err (and state (org-relay-auto--state-last-error state)))
                   (queued (org-relay--pending-trigger-count sname)))
              (insert (format "Source: %s\n" sname))
              (insert (format "  Interval: %s | State: %s | Queued triggers: %d\n"
                              (if interval (format "%gs" interval) "manual")
                              label queued))
              (insert (format "  Last success: %s | Next due: %s | Failures: %d\n"
                              (if (numberp last-ok)
                                  (format-time-string "%Y-%m-%d %H:%M:%S" last-ok)
                                "never")
                              (org-relay-auto--format-due due-at now)
                              fails))
              (when paused
                (insert (format "  Paused reason: %s\n" paused)))
              (when last-err
                (insert (format "  Last error: %s\n" last-err)))
              (insert "\n"))))
        (goto-char (point-min)))
      (org-relay-status-mode))
    (when (or (called-interactively-p 'any) (not noninteractive))
      (display-buffer buf))
    buf))

;;;###autoload
(defun org-relay-auto-resume (&optional source-name)
  "Clear auth-pause and backoff and start an immediate async sync.
When SOURCE-NAME is nil, resumes every paused or scheduled source in
`org-relay-sources'; with prefix argument `\\[universal-argument]',
prompts for one source."
  (interactive
   (list (when current-prefix-arg
           (org-relay--read-source-name "Resume source: "))))
  (let ((targets
         (if source-name
             (list (org-relay--find-source source-name))
           (cl-remove-if-not
            (lambda (s)
              (let ((st (gethash (org-relay-source-name s)
                                 org-relay-auto--states)))
                (or (org-relay-auto--source-interval s)
                    (and st (org-relay-auto--state-paused-reason st)))))
            org-relay-sources))))
    (dolist (src targets)
      (let* ((sname (org-relay-source-name src))
             (state (org-relay-auto--ensure-state sname)))
        (org-relay-auto--cancel-state-timer state)
        (setf (org-relay-auto--state-paused-reason state) nil
              (org-relay-auto--state-consecutive-failures state) 0
              (org-relay-auto--state-last-error state) nil)
        (if org-relay-auto-sync-mode
            (org-relay-auto--start-source src)
          (org-relay-sync-source-async sname))))))

(provide 'org-relay-auto)

;;; org-relay-auto.el ends here
