;;; org-relay-auto-test.el --- Deterministic ERT tests for org-relay-auto -*- lexical-binding: t; -*-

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

;; Deterministic, zero-sleep ERT test suite for `org-relay-auto'.
;; Injects a fake clock, fake timer queue, fake minibuffer/window
;; queries, and controlled async backends to verify timer lifecycles,
;; `:on-cancel' re-arming, selective wake overshoot coalescing,
;; exponential backoff, auth-pause and recovery, startup/agenda
;; catch-up, apply-gate deferral, `*org-relay-status*' rendering, and
;; clean teardown.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-relay)
(require 'org-relay-auto)
(require 'org-relay-test-helpers)

(defvar org-agenda-mode-hook)

;;; Deterministic fake clock and timer scheduler harness

(cl-defstruct (org-relay-auto-test--timer
               (:constructor org-relay-auto-test--timer-create))
  "Fake scheduled timer entry."
  id
  fire-at
  fn
  args
  canceled)

(cl-defstruct (org-relay-auto-test--env
               (:constructor org-relay-auto-test--env-create))
  "Simulated time, timers, minibuffer, and selected-window state."
  (now 1000.0)
  (next-id 1)
  timers
  active-minibuffer
  selected-buffer
  warnings)

(defun org-relay-auto-test--live-timers (env)
  "Return non-canceled timers in ENV sorted by `fire-at' then `id'."
  (sort (cl-remove-if #'org-relay-auto-test--timer-canceled
                      (copy-sequence (org-relay-auto-test--env-timers env)))
        (lambda (a b)
          (let ((ta (org-relay-auto-test--timer-fire-at a))
                (tb (org-relay-auto-test--timer-fire-at b)))
            (if (= ta tb)
                (< (org-relay-auto-test--timer-id a)
                   (org-relay-auto-test--timer-id b))
              (< ta tb))))))

(defun org-relay-auto-test--fire-timer (env tm)
  "Fire fake timer TM in ENV if still live."
  (unless (org-relay-auto-test--timer-canceled tm)
    (setf (org-relay-auto-test--timer-canceled tm) t)
    (setf (org-relay-auto-test--env-timers env)
          (delq tm (org-relay-auto-test--env-timers env)))
    (apply (org-relay-auto-test--timer-fn tm)
           (org-relay-auto-test--timer-args tm))))

(defun org-relay-auto-test--advance (env delta)
  "Advance fake clock in ENV by DELTA seconds and fire all due timers."
  (let ((target (+ (org-relay-auto-test--env-now env) delta))
        (continue t))
    (while continue
      (let ((next (car (org-relay-auto-test--live-timers env))))
        (if (and next (<= (org-relay-auto-test--timer-fire-at next) target))
            (progn
              (setf (org-relay-auto-test--env-now env)
                    (max (org-relay-auto-test--env-now env)
                         (org-relay-auto-test--timer-fire-at next)))
              (org-relay-auto-test--fire-timer env next))
          (setq continue nil))))
    (setf (org-relay-auto-test--env-now env) target)))

(defun org-relay-auto-test--jump-and-fire-next (env delta)
  "Jump fake clock forward by DELTA (simulating sleep) and fire earliest due timer."
  (cl-incf (org-relay-auto-test--env-now env) delta)
  (when-let* ((next (car (org-relay-auto-test--live-timers env))))
    (when (<= (org-relay-auto-test--timer-fire-at next)
              (org-relay-auto-test--env-now env))
      (org-relay-auto-test--fire-timer env next))))

(defun org-relay-auto-test--call-with-env (fn)
  "Run FN with isolated fake clock, timers, warnings, and clean auto-sync state."
  (let* ((env (org-relay-auto-test--env-create))
         (org-relay-auto-default-interval nil)
         (org-relay-auto-save-buffers :unmodified)
         (org-relay-auto-push-budget-seconds 15)
         (org-relay-auto-max-backoff-seconds 7200)
         (org-relay-auto-warn-after-failures 3)
         (org-relay-auto-startup-catch-up nil)
         (org-relay-auto-agenda-catch-up nil)
         (org-relay-auto-agenda-stale-seconds 300)
         (org-relay-auto--wake-overshoot-seconds 60)
         (org-relay-auto--wake-settle-seconds 25)
         (org-relay-auto--defer-delay-seconds 5)
         (org-relay-auto--max-apply-defers 12)
         (org-relay-auto--startup-delay-seconds 10)
         (org-relay-auto--states (make-hash-table :test #'eq))
         (org-relay-auto--wake-timer nil)
         (org-relay-auto--wake-sources nil)
         (org-relay-auto--startup-timer nil)
         (org-relay-auto--startup-unsub nil)
         (org-relay-auto--agenda-timers nil)
         (org-relay-auto--now-fn
          (lambda () (org-relay-auto-test--env-now env)))
         (org-relay--now-fn org-relay-auto--now-fn)
         (org-relay-auto--run-at-time-fn
          (lambda (delay _repeat fn-cb &rest args)
            (let* ((id (org-relay-auto-test--env-next-id env))
                   (tm (org-relay-auto-test--timer-create
                        :id id
                        :fire-at (+ (org-relay-auto-test--env-now env)
                                    (or delay 0))
                        :fn fn-cb
                        :args args)))
              (cl-incf (org-relay-auto-test--env-next-id env))
              (push tm (org-relay-auto-test--env-timers env))
              tm)))
         (org-relay--run-at-time-fn org-relay-auto--run-at-time-fn)
         (org-relay-auto--cancel-timer-fn
          (lambda (tm)
            (when (org-relay-auto-test--timer-p tm)
              (setf (org-relay-auto-test--timer-canceled tm) t)
              (setf (org-relay-auto-test--env-timers env)
                    (delq tm (org-relay-auto-test--env-timers env))))))
         (org-relay--cancel-timer-fn org-relay-auto--cancel-timer-fn)
         (org-relay-auto--active-minibuffer-fn
          (lambda () (org-relay-auto-test--env-active-minibuffer env)))
         (org-relay-auto--selected-window-buffer-fn
          (lambda ()
            (or (org-relay-auto-test--env-selected-buffer env)
                (current-buffer))))
         (org-agenda-mode-hook nil))
    (unwind-protect
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (type msg &rest _)
                     (push (cons type msg)
                           (org-relay-auto-test--env-warnings env)))))
          (funcall fn env))
      (when org-relay-auto-sync-mode
        (org-relay-auto-sync-mode -1)))))

(defmacro org-relay-auto-test-with-env (var &rest body)
  "Bind fake scheduler environment to VAR and execute BODY."
  (declare (indent 1) (debug (symbolp body)))
  `(org-relay-auto-test--call-with-env (lambda (,var) ,@body)))

;;; Tests

(ert-deftest org-relay-auto-timers-lifecycle-and-clean-teardown ()
  "Mode arms one-shot timers only for interval sources and tears down cleanly."
  (org-relay-test-with-vault vault '(("a.org" "") ("m.org" ""))
    (org-relay-auto-test-with-env env
      (let* ((pending-ok nil)
             (canceled-backend nil)
             (be-auto (org-relay-test-fake-backend-create
                       :on-pull-async
                       (lambda (_be _cur on-ok _on-err)
                         (setq pending-ok on-ok)
                         (lambda () (setq canceled-backend t)))))
             (be-manual (org-relay-test-fake-backend-create))
             (src-auto (org-relay-source-create
                        :name 'auto-src :backend be-auto
                        :target (org-relay-test-vault-file vault "a.org")
                        :sync-interval 900))
             (src-manual (org-relay-source-create
                          :name 'manual-src :backend be-manual
                          :target (org-relay-test-vault-file vault "m.org")))
             (org-relay-sources (list src-auto src-manual))
             (org-relay-locator (org-relay-locator-files)))
        (org-relay-auto-sync-mode 1)
        (should (= (length (org-relay-auto-test--live-timers env)) 1))
        (should (memq #'org-relay-auto--observe-after-sync
                      org-relay-after-sync-functions))
        (should (memq #'org-relay-auto--on-agenda-open org-agenda-mode-hook))
        ;; Advance 900s: starts async run; no new timer armed until completion.
        (org-relay-auto-test--advance env 900)
        (should (functionp pending-ok))
        (should (org-relay--source-async-active-p 'auto-src))
        (should (= (length (org-relay-auto-test--live-timers env)) 0))
        ;; Complete async pull: re-arms next one-shot timer at +900s.
        (funcall pending-ok (list :kind :full :items nil :deleted-ids nil
                                  :next-cursor nil))
        (should-not (org-relay--source-async-active-p 'auto-src))
        (should (= (length (org-relay-auto-test--live-timers env)) 1))
        (should (= (org-relay-auto-test--timer-fire-at
                    (car (org-relay-auto-test--live-timers env)))
                   2800.0))
        ;; Start second tick, then disable mode: cancels in-flight backend & clears hooks.
        (setq pending-ok nil
              canceled-backend nil)
        (org-relay-auto-test--advance env 900)
        (should (org-relay--source-async-active-p 'auto-src))
        (org-relay-auto-sync-mode -1)
        (should canceled-backend)
        (should-not (org-relay--source-async-active-p 'auto-src))
        (should (null (org-relay-auto-test--live-timers env)))
        (should-not (memq #'org-relay-auto--observe-after-sync
                          org-relay-after-sync-functions))
        (should-not (memq #'org-relay-auto--on-agenda-open org-agenda-mode-hook))))))

(ert-deftest org-relay-auto-external-cancel-rearms-timer ()
  "External cancellation via `:on-cancel' clears in-flight state and re-arms timer."
  (org-relay-test-with-vault vault '(("inbox.org" ""))
    (org-relay-auto-test-with-env env
      (let* ((backend-canceled nil)
             (be (org-relay-test-fake-backend-create
                  :on-pull-async
                  (lambda (_be _cur _on-ok _on-err)
                    (lambda () (setq backend-canceled t)))))
             (src (org-relay-source-create
                   :name 'vikunja :backend be
                   :target (org-relay-test-vault-file vault "inbox.org")
                   :sync-interval 600))
             (org-relay-sources (list src))
             (org-relay-locator (org-relay-locator-files)))
        (org-relay-auto-sync-mode 1)
        (org-relay-auto-test--advance env 600)
        (should (org-relay--source-async-active-p 'vikunja))
        (should (null (org-relay-auto-test--live-timers env)))
        ;; External cancel (as invoked by single-item or manual sync commands).
        (should (org-relay--cancel-active-async 'vikunja))
        (should backend-canceled)
        (should-not (org-relay--source-async-active-p 'vikunja))
        (let ((st (gethash 'vikunja org-relay-auto--states)))
          (should-not (org-relay-auto--state-in-flight st))
          (should (org-relay-auto--state-timer st)))
        (should (= (length (org-relay-auto-test--live-timers env)) 1))))))

(ert-deftest org-relay-auto-selective-wake-overshoot ()
  "Wake overshoot cancels only overdue timers and leaves future timers intact."
  (org-relay-test-with-vault vault '(("a.org" "") ("b.org" "") ("c.org" ""))
    (org-relay-auto-test-with-env env
      (let* ((pulled nil)
             (mk-be (lambda (sym)
                      (org-relay-test-fake-backend-create
                       :on-pull (lambda (_be _cur)
                                  (push sym pulled)
                                  (list :kind :full :items nil
                                        :deleted-ids nil :next-cursor nil)))))
             (src-a (org-relay-source-create
                     :name 'a :backend (funcall mk-be 'a)
                     :target (org-relay-test-vault-file vault "a.org")
                     :sync-interval 900))
             (src-b (org-relay-source-create
                     :name 'b :backend (funcall mk-be 'b)
                     :target (org-relay-test-vault-file vault "b.org")
                     :sync-interval 1000))
             (src-c (org-relay-source-create
                     :name 'c :backend (funcall mk-be 'c)
                     :target (org-relay-test-vault-file vault "c.org")
                     :sync-interval 3600))
             (org-relay-sources (list src-a src-b src-c))
             (org-relay-locator (org-relay-locator-files)))
        (org-relay-auto-sync-mode 1)
        ;; Initial timers: a@1900, b@2000, c@4600.
        ;; Simulate sleep of 1200s (now = 2200): a and b are overdue (>60s), c is future.
        (let ((c-timer-before (org-relay-auto--state-timer
                               (gethash 'c org-relay-auto--states))))
          (org-relay-auto-test--jump-and-fire-next env 1200)
          ;; Nothing pulled yet; a & b coalesced into single 25s wake-settle timer;
          ;; c's original future timer is completely untouched.
          (should (null pulled))
          (should (eq (org-relay-auto--state-timer
                       (gethash 'c org-relay-auto--states))
                      c-timer-before))
          (should-not (org-relay-auto-test--timer-canceled c-timer-before))
          (should (= (length (org-relay-auto-test--live-timers env)) 2))
          ;; After 25s settle, both a and b run; c still hasn't run.
          (org-relay-auto-test--advance env 25)
          (should (equal (sort (copy-sequence pulled)
                               (lambda (x y)
                                 (string< (symbol-name x) (symbol-name y))))
                         '(a b)))
          ;; c fires later at its original 4600 mark (2375s remaining).
          (org-relay-auto-test--advance env 2375)
          (should (memq 'c pulled)))))))

(ert-deftest org-relay-auto-backoff-warnings-auth-pause-and-recovery ()
  "Verify exponential backoff, warning threshold, auth pause, manual recovery, and resume."
  (org-relay-test-with-vault vault '(("inbox.org" ""))
    (org-relay-auto-test-with-env env
      (let* ((mode 'fail-transport)
             (be (org-relay-test-fake-backend-create
                  :on-pull
                  (lambda (_be _cur)
                    (pcase mode
                      ('fail-transport
                       (signal 'org-relay-source-error
                               '("Network timeout" :reason :transport)))
                      ('fail-auth
                       (signal 'org-relay-source-error
                               '("Token expired" :reason :auth)))
                      ('ok
                       (list :kind :full :items nil
                             :deleted-ids nil :next-cursor nil))))))
             (src (org-relay-source-create
                   :name 'vikunja :backend be
                   :target (org-relay-test-vault-file vault "inbox.org")
                   :sync-interval 900))
             (org-relay-sources (list src))
             (org-relay-locator (org-relay-locator-files)))
        (org-relay-auto-sync-mode 1)
        ;; Failure 1 -> delay 900s (1x), zero warnings.
        (org-relay-auto-test--advance env 900)
        (should (= (org-relay-auto--state-consecutive-failures
                    (gethash 'vikunja org-relay-auto--states))
                   1))
        (should (= (org-relay-auto--state-due-at
                    (gethash 'vikunja org-relay-auto--states))
                   (+ (org-relay-auto-test--env-now env) 900)))
        (should (null (org-relay-auto-test--env-warnings env)))
        ;; Failure 2 -> delay 1800s (2x), zero warnings.
        (org-relay-auto-test--advance env 900)
        (should (= (org-relay-auto--state-consecutive-failures
                    (gethash 'vikunja org-relay-auto--states))
                   2))
        (should (= (org-relay-auto--state-due-at
                    (gethash 'vikunja org-relay-auto--states))
                   (+ (org-relay-auto-test--env-now env) 1800)))
        (should (null (org-relay-auto-test--env-warnings env)))
        ;; Failure 3 -> delay 3600s (4x), hits warn-after-failures (3) -> 1 warning.
        (org-relay-auto-test--advance env 1800)
        (should (= (org-relay-auto--state-consecutive-failures
                    (gethash 'vikunja org-relay-auto--states))
                   3))
        (should (= (org-relay-auto--state-due-at
                    (gethash 'vikunja org-relay-auto--states))
                   (+ (org-relay-auto-test--env-now env) 3600)))
        (should (= (length (org-relay-auto-test--env-warnings env)) 1))
        ;; Failure 4 -> delay capped at max-backoff 7200s, no duplicate warning spam.
        (org-relay-auto-test--advance env 3600)
        (should (= (org-relay-auto--state-due-at
                    (gethash 'vikunja org-relay-auto--states))
                   (+ (org-relay-auto-test--env-now env) 7200)))
        (should (= (length (org-relay-auto-test--env-warnings env)) 1))
        ;; Auth error pauses source (no timer armed) and warns immediately.
        (setq mode 'fail-auth)
        (org-relay-auto-test--advance env 7200)
        (let ((st (gethash 'vikunja org-relay-auto--states)))
          (should (eq (org-relay-auto--state-paused-reason st) :auth))
          (should (null (org-relay-auto--state-timer st)))
          (should (= (length (org-relay-auto-test--env-warnings env)) 2)))
        ;; Clean manual sync clears auth-pause & backoff and re-arms timer.
        (setq mode 'ok)
        (org-relay-sync-source 'vikunja)
        (let ((st (gethash 'vikunja org-relay-auto--states)))
          (should (null (org-relay-auto--state-paused-reason st)))
          (should (= (org-relay-auto--state-consecutive-failures st) 0))
          (should (org-relay-auto--state-timer st)))
        ;; Pause again, then recover via org-relay-auto-resume.
        (setq mode 'fail-auth)
        (org-relay-auto-test--advance env 900)
        (should (eq (org-relay-auto--state-paused-reason
                     (gethash 'vikunja org-relay-auto--states))
                    :auth))
        (setq mode 'ok)
        (org-relay-auto-resume 'vikunja)
        (let ((st (gethash 'vikunja org-relay-auto--states)))
          (should (null (org-relay-auto--state-paused-reason st)))
          (should (= (org-relay-auto--state-consecutive-failures st) 0))
          (should (org-relay-auto--state-timer st)))))))

(ert-deftest org-relay-auto-startup-catch-up-and-delay ()
  "Startup catch-up waits for locator `:on-ready' then startup delay, keeping regular timers."
  (org-relay-test-with-vault vault '(("inbox.org" ""))
    (org-relay-auto-test-with-env env
      (let* ((ready nil)
             (ready-cb nil)
             (unsub-called nil)
             (pulls 0)
             (be (org-relay-test-fake-backend-create
                  :on-pull (lambda (_be _cur)
                             (cl-incf pulls)
                             (list :kind :full :items nil
                                   :deleted-ids nil :next-cursor nil))))
             (src (org-relay-source-create
                   :name 'vikunja :backend be
                   :target (org-relay-test-vault-file vault "inbox.org")
                   :sync-interval 900))
             (base-loc (org-relay-locator-files))
             (org-relay-locator
              (list :managed (plist-get base-loc :managed)
                    :by-id (plist-get base-loc :by-id)
                    :ready-p (lambda () ready)
                    :on-ready (lambda (cb)
                                (setq ready-cb cb)
                                (lambda () (setq unsub-called t)))))
             (org-relay-sources (list src))
             (org-relay-auto-startup-catch-up t))
        ;; Enable while locator unready: regular 900s timer STILL armed, zero immediate I/O.
        (org-relay-auto-sync-mode 1)
        (should (= pulls 0))
        (should (functionp ready-cb))
        (should (org-relay-auto--state-timer
                 (gethash 'vikunja org-relay-auto--states)))
        ;; Locator becomes ready: arms 10s startup delay (still zero immediate I/O).
        (setq ready t)
        (funcall ready-cb)
        (should (= pulls 0))
        (org-relay-auto-test--advance env 9)
        (should (= pulls 0))
        (org-relay-auto-test--advance env 1)
        (should (= pulls 1))
        ;; Verify teardown invokes :on-ready unsub if disabled before ready.
        (org-relay-auto-sync-mode -1)
        (setq ready nil
              ready-cb nil
              unsub-called nil)
        (org-relay-auto-sync-mode 1)
        (should (functionp ready-cb))
        (org-relay-auto-sync-mode -1)
        (should unsub-called)))))

(ert-deftest org-relay-auto-agenda-catch-up-and-in-sync-guard ()
  "Agenda hook defers via 0s timer, syncs only stale sources, and skips under `org-relay--in-sync'."
  (org-relay-test-with-vault vault '(("inbox.org" ""))
    (org-relay-auto-test-with-env env
      (let* ((pulls 0)
             (be (org-relay-test-fake-backend-create
                  :on-pull (lambda (_be _cur)
                             (cl-incf pulls)
                             (list :kind :full :items nil
                                   :deleted-ids nil :next-cursor nil))))
             (src (org-relay-source-create
                   :name 'vikunja :backend be
                   :target (org-relay-test-vault-file vault "inbox.org")
                   :sync-interval 900))
             (org-relay-sources (list src))
             (org-relay-locator (org-relay-locator-files))
             (org-relay-auto-agenda-catch-up t)
             (org-relay-auto-agenda-stale-seconds 300))
        (org-relay-auto-sync-mode 1)
        ;; 1. Guarded under org-relay--in-sync: never schedules catch-up.
        (let ((org-relay--in-sync t))
          (run-hooks 'org-agenda-mode-hook))
        (org-relay-auto-test--advance env 0)
        (should (= pulls 0))
        ;; 2. Outside in-sync: defers via 0s timer (not synchronous inside hook).
        (run-hooks 'org-agenda-mode-hook)
        (should (= pulls 0))
        (org-relay-auto-test--advance env 0)
        (should (= pulls 1))
        ;; 3. Re-opening agenda before 300s staleness skips sync.
        (org-relay-auto-test--advance env 100)
        (run-hooks 'org-agenda-mode-hook)
        (org-relay-auto-test--advance env 0)
        (should (= pulls 1))
        ;; 4. After >= 300s since last attempt, agenda catch-up runs again.
        (org-relay-auto-test--advance env 200)
        (run-hooks 'org-agenda-mode-hook)
        (org-relay-auto-test--advance env 0)
        (should (= pulls 2))))))

(ert-deftest org-relay-auto-apply-gate-minibuffer-locator-and-dirty-buffers ()
  "Apply-gate defers for minibuffer, unready locator, static/lambda/ref dirty buffers, then aborts cleanly."
  (let* ((it1 (org-relay-item-create :remote-id "1" :title "Task 1" :status :open)))
    (org-relay-test-with-vault vault
        '(("dyn.org" :open t :content "* Keep\n")
          ("ref.org" :open t
                     :content "* TODO Linked\n:PROPERTIES:\n:ID: id-ref\n:RELAY_REF: vikunja/99\n:END:\n")
          ("other.org" :open t :content "* Unrelated\n"))
      (org-relay-auto-test-with-env env
        (let* ((dyn-file (org-relay-test-vault-file vault "dyn.org"))
               (dyn-buf (find-buffer-visiting dyn-file))
               (ref-file (org-relay-test-vault-file vault "ref.org"))
               (ref-buf (find-buffer-visiting ref-file))
               (other-file (org-relay-test-vault-file vault "other.org"))
               (other-buf (find-buffer-visiting other-file))
               (be (org-relay-test-fake-backend-create :items (list it1)))
               (src (org-relay-source-create
                     :name 'vikunja :backend be
                     :target (lambda (_item _ctx) (list :file dyn-file))
                     :sync-interval 900))
               (org-relay-sources (list src))
               (org-relay-locator (org-relay-locator-files))
               (after-hooks 0))
          (add-hook 'org-relay-after-sync-functions
                    (lambda (_rs) (cl-incf after-hooks)))
          ;; Dirty dyn-buf (lambda target), ref-buf (:RELAY_REF:), and other-buf (unrelated).
          (dolist (b (list dyn-buf ref-buf other-buf))
            (with-current-buffer b
              (goto-char (point-max))
              (insert "* User typing\n")))
          (org-relay-auto-sync-mode 1)
          ;; 1. Active minibuffer defers, then unblocking applies cleanly.
          (setf (org-relay-auto-test--env-active-minibuffer env) t
                (org-relay-auto-test--env-selected-buffer env) other-buf)
          (org-relay-auto-test--advance env 900)
          (should (org-relay--source-async-active-p 'vikunja))
          (should (= after-hooks 0))
          ;; Switch minibuffer off while selected buffer is dirty lambda target -> still deferred!
          (setf (org-relay-auto-test--env-active-minibuffer env) nil
                (org-relay-auto-test--env-selected-buffer env) dyn-buf)
          (org-relay-auto-test--advance env 5)
          (should (org-relay--source-async-active-p 'vikunja))
          (should (= after-hooks 0))
          ;; Switch selected buffer to dirty :RELAY_REF: buffer -> still deferred!
          (setf (org-relay-auto-test--env-selected-buffer env) ref-buf)
          (org-relay-auto-test--advance env 5)
          (should (org-relay--source-async-active-p 'vikunja))
          (should (= after-hooks 0))
          ;; Switch selected buffer to unrelated dirty org buffer -> proceeds!
          (setf (org-relay-auto-test--env-selected-buffer env) other-buf)
          (org-relay-auto-test--advance env 5)
          (should-not (org-relay--source-async-active-p 'vikunja))
          (should (= after-hooks 1))
          ;; 2. Exhausting max-apply-defers aborts cleanly (no after-sync hook, no failure)
          ;;    and reschedules normally.
          (let ((org-relay-auto--max-apply-defers 2))
            (setf (org-relay-auto-test--env-selected-buffer env) dyn-buf)
            (org-relay-auto-test--advance env 900)
            (should (org-relay--source-async-active-p 'vikunja))
            (org-relay-auto-test--advance env 5)
            (should (org-relay--source-async-active-p 'vikunja))
            (org-relay-auto-test--advance env 5)
            (should-not (org-relay--source-async-active-p 'vikunja))
            (should (= after-hooks 1))
            (let ((st (gethash 'vikunja org-relay-auto--states)))
              (should (= (org-relay-auto--state-consecutive-failures st) 0))
              (should (org-relay-auto--state-timer st)))))))))

(ert-deftest org-relay-auto-status-buffer-rendering ()
  "Verify `org-relay-status' renders `*org-relay-status*' in `special-mode'."
  (org-relay-test-with-vault vault '(("a.org" "") ("b.org" ""))
    (org-relay-auto-test-with-env _env
      (let* ((be-a (org-relay-test-fake-backend-create))
             (be-b (org-relay-test-fake-backend-create))
             (src-a (org-relay-source-create
                     :name 'vikunja :backend be-a
                     :target (org-relay-test-vault-file vault "a.org")
                     :sync-interval 900))
             (src-b (org-relay-source-create
                     :name 'manual-cal :backend be-b
                     :target (org-relay-test-vault-file vault "b.org")))
             (org-relay-sources (list src-a src-b))
             (org-relay-locator (org-relay-locator-files))
             (org-relay--pending-trigger-mutations
              (list (cons 'vikunja (list (list :remote-id "7"))))))
        (org-relay-auto-sync-mode 1)
        (let ((buf (org-relay-status)))
          (unwind-protect
              (with-current-buffer buf
                (should (equal (buffer-name) org-relay-status-buffer-name))
                (should (derived-mode-p 'special-mode))
                (let ((txt (buffer-string)))
                  (should (string-search "Mode: enabled" txt))
                  (should (string-search "Queued trigger mutations: 1" txt))
                  (should (string-search "Source: vikunja" txt))
                  (should (string-search "Interval: 900s | State: scheduled | Queued triggers: 1" txt))
                  (should (string-search "Source: manual-cal" txt))
                  (should (string-search "Interval: manual | State: manual" txt))))
            (when (buffer-live-p buf)
              (kill-buffer buf))))))))

(provide 'org-relay-auto-test)

;;; org-relay-auto-test.el ends here
