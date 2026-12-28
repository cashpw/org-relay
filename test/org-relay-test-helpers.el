;;; org-relay-test-helpers.el --- Shared ERT harness for org-relay -*- lexical-binding: t; -*-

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

;; Shared declarative ERT matchers (`ert-explainer'), builders, and
;; in-memory fake backend for `org-relay' test suites.
;;
;; Deliberately avoids requiring `org' at top level so pure model tests
;; run without loading Org-mode.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org-relay-backend)
(require 'org-relay-model)

;;; Section 1: Value matcher and spec diff engine

(defun org-relay-test--set-equal-p (actual expected)
  "Return non-nil when lists ACTUAL and EXPECTED hold the same multiset."
  (and (listp actual)
       (listp expected)
       (= (length actual) (length expected))
       (let ((rem (copy-sequence expected))
             (ok t))
         (dolist (el actual)
           (if (member el rem)
               (setq rem (cl-delete el rem :test #'equal :count 1))
             (setq ok nil)))
         (and ok (null rem)))))

(defun org-relay-test--match-value (actual expected)
  "Match ACTUAL against EXPECTED spec; return nil on match or diff sexpr."
  (pcase expected
    (:present
     (unless actual
       (list :expected :present :actual actual)))
    (`(:set ,elems)
     (unless (org-relay-test--set-equal-p actual elems)
       (list :expected-set elems :actual actual)))
    (`(:substr ,sub)
     (unless (and (stringp actual) (string-search sub actual))
       (list :expected-substr sub :actual actual)))
    (`(:regexp ,re)
     (unless (and (stringp actual) (string-match-p re actual))
       (list :expected-regexp re :actual actual)))
    (`(:not ,inner)
     (unless (org-relay-test--match-value actual inner)
       (list :expected-not inner :actual actual)))
    (`(:satisfies ,fn)
     (unless (funcall fn actual)
       (list :failed-predicate fn :actual actual)))
    (_
     (unless (equal actual expected)
       (ert--explain-equal actual expected)))))

(defun org-relay-test--check-specs
    (matcher actual type-pred type-name extractors specs)
  "Validate ACTUAL with TYPE-PRED and check SPECS via EXTRACTORS for MATCHER.
TYPE-NAME labels type failures.  Signals an error on unrecognized
spec keywords so typos fail loudly."
  (unless (zerop (% (length specs) 2))
    (error "%s: odd-length spec list: %S" matcher specs))
  (if (not (funcall type-pred actual))
      (list :matcher matcher :expected-type type-name :actual actual)
    (let ((tail specs)
          (mismatches nil))
      (while tail
        (let* ((key (car tail))
               (expected (cadr tail))
               (entry (assq key extractors)))
          (unless entry
            (error "%s: unrecognized spec keyword %S" matcher key))
          (let ((spec-fn (cdr entry))
                (diff nil))
            (if (and (consp spec-fn) (eq (car spec-fn) :check))
                (setq diff (funcall (cdr spec-fn) actual expected))
              (let ((val (funcall spec-fn actual)))
                (when-let* ((d (org-relay-test--match-value val expected)))
                  (setq diff (list :expected expected :actual val :detail d)))))
            (when diff
              (push (cons :field (cons key diff)) mismatches))))
        (setq tail (cddr tail)))
      (when mismatches
        (list :matcher matcher :mismatches (nreverse mismatches))))))

;;; Section 2: Pure `'ert-explainer' matchers

(defconst org-relay-test--item-extractors
  (list (cons :remote-id        #'org-relay-item-remote-id)
        (cons :revision         #'org-relay-item-revision)
        (cons :read-only-fields #'org-relay-item-read-only-fields)
        (cons :container-id     #'org-relay-item-container-id)
        (cons :title            #'org-relay-item-title)
        (cons :status           #'org-relay-item-status)
        (cons :priority         #'org-relay-item-priority)
        (cons :tags             #'org-relay-item-tags)
        (cons :start            #'org-relay-item-start)
        (cons :due              #'org-relay-item-due)
        (cons :end              #'org-relay-item-end)
        (cons :body             #'org-relay-item-body)
        (cons :extras           #'org-relay-item-extras))
  "Field extractors for `org-relay-test-item-p'.")

(defun org-relay-test--explain-item (item &rest specs)
  "Explain why ITEM does not match SPECS, or return nil."
  (org-relay-test--check-specs
   'org-relay-test-item-p item #'org-relay-item-p 'org-relay-item
   org-relay-test--item-extractors specs))

(defun org-relay-test-item-p (item &rest specs)
  "Return non-nil when `org-relay-item' ITEM satisfies SPECS."
  (null (apply #'org-relay-test--explain-item item specs)))
(put 'org-relay-test-item-p 'ert-explainer #'org-relay-test--explain-item)

(defun org-relay-test--plist-p (obj)
  "Return non-nil when OBJ is a proper even-length plist (or nil)."
  (and (proper-list-p obj) (zerop (% (length obj) 2))))

(defun org-relay-test--plist-keys (plist)
  "Return list of keys in PLIST in order."
  (let ((tail plist)
        (keys nil))
    (while tail
      (push (car tail) keys)
      (setq tail (cddr tail)))
    (nreverse keys)))

(defun org-relay-test--patch-slot-checker (slot-key)
  "Build a `:check' closure verifying SLOT-KEY in an `org-patch' plist."
  (cons :check
        (lambda (patch expected)
          (let ((member-tail (plist-member patch slot-key)))
            (cond
             ((eq expected :omitted)
              (when member-tail
                (list :expected :omitted
                      :actual (cadr member-tail))))
             ((null member-tail)
              (list :expected expected :actual :omitted))
             (t
              (when-let* ((d (org-relay-test--match-value
                              (cadr member-tail) expected)))
                (list :expected expected
                      :actual (cadr member-tail)
                      :detail d))))))))

(defconst org-relay-test--patch-extractors
  (cons (cons :keys #'org-relay-test--plist-keys)
        (mapcar (lambda (k) (cons k (org-relay-test--patch-slot-checker k)))
                '(:title :todo :priority :tags :scheduled :deadline
                  :body :properties)))
  "Field extractors for `org-relay-test-patch-p'.")

(defun org-relay-test--explain-patch (patch &rest specs)
  "Explain why PATCH does not match SPECS, or return nil."
  (org-relay-test--check-specs
   'org-relay-test-patch-p patch #'org-relay-test--plist-p 'org-patch
   org-relay-test--patch-extractors specs))

(defun org-relay-test-patch-p (patch &rest specs)
  "Return non-nil when `org-patch' PATCH satisfies SPECS.
Supports `:omitted' vs explicit nil on every patch slot."
  (null (apply #'org-relay-test--explain-patch patch specs)))
(put 'org-relay-test-patch-p 'ert-explainer #'org-relay-test--explain-patch)

(defun org-relay-test--op-remote-id (op)
  "Extract remote ID from OP via remote-item, local-item, or `:RELAY_REF:'."
  (or (when-let* ((ri (org-relay-op-remote-item op)))
        (org-relay-item-remote-id ri))
      (when-let* ((li (org-relay-op-local-item op)))
        (org-relay-item-remote-id li))
      (when-let* ((entry (org-relay-op-entry op))
                  (parsed (org-relay--parse-ref
                           (org-relay-entry-prop entry "RELAY_REF"))))
        (cdr parsed))))

(defconst org-relay-test--op-extractors
  (list (cons :kind            #'org-relay-op-kind)
        (cons :remote-id       #'org-relay-test--op-remote-id)
        (cons :entry-id        (lambda (op)
                                 (org-relay-entry-prop
                                  (org-relay-op-entry op) "ID")))
        (cons :push            #'org-relay-op-push-fields)
        (cons :pull            #'org-relay-op-pull-fields)
        (cons :conflicts       #'org-relay-op-conflicts)
        (cons :conflict-fields (lambda (op)
                                 (mapcar #'car (org-relay-op-conflicts op))))
        (cons :warnings        #'org-relay-op-warnings)
        (cons :error           #'org-relay-op-error)
        (cons :org-patch       #'org-relay-op-org-patch))
  "Field extractors for `org-relay-test-op-p'.")

(defun org-relay-test--explain-op (op &rest specs)
  "Explain why OP does not match SPECS, or return nil."
  (org-relay-test--check-specs
   'org-relay-test-op-p op #'org-relay-op-p 'org-relay-op
   org-relay-test--op-extractors specs))

(defun org-relay-test-op-p (op &rest specs)
  "Return non-nil when `org-relay-op' OP satisfies SPECS."
  (null (apply #'org-relay-test--explain-op op specs)))
(put 'org-relay-test-op-p 'ert-explainer #'org-relay-test--explain-op)

(defun org-relay-test--count-op-kinds (ops)
  "Count `org-relay-op' kinds in OPS as an alist `((KIND . COUNT) ...)'."
  (let ((counts nil))
    (dolist (op ops)
      (let* ((k (org-relay-op-kind op))
             (cell (assq k counts)))
        (if cell
            (setcdr cell (1+ (cdr cell)))
          (push (cons k 1) counts))))
    counts))

(defun org-relay-test--check-op-counts (report expected-plist)
  "Check REPORT's `:ops' counts strictly against EXPECTED-PLIST."
  (let ((actual-alist (org-relay-test--count-op-kinds (plist-get report :ops)))
        (exp-alist nil)
        (tail expected-plist))
    (while tail
      (when (> (cadr tail) 0)
        (push (cons (car tail) (cadr tail)) exp-alist))
      (setq tail (cddr tail)))
    (unless (org-relay-test--set-equal-p actual-alist exp-alist)
      (list :expected expected-plist :actual actual-alist))))

(defconst org-relay-test--report-extractors
  (list (cons :source-name     (lambda (r) (plist-get r :source-name)))
        (cons :clean           (lambda (r)
                                 (and (null (plist-get r :errors))
                                      (null (plist-get r :conflicts))
                                      (null (plist-get r :warnings)))))
        (cons :op-counts       (cons :check #'org-relay-test--check-op-counts))
        (cons :applied-count   (lambda (r) (length (plist-get r :applied))))
        (cons :error-scopes    (lambda (r)
                                 (mapcar (lambda (e) (plist-get e :scope))
                                         (plist-get r :errors))))
        (cons :errors          (lambda (r) (plist-get r :errors)))
        (cons :warnings        (lambda (r) (plist-get r :warnings)))
        (cons :unsaved-buffers (lambda (r) (plist-get r :unsaved-buffers))))
  "Field extractors for `org-relay-test-report-p'.")

(defun org-relay-test--explain-report (report &rest specs)
  "Explain why REPORT does not match SPECS, or return nil."
  (org-relay-test--check-specs
   'org-relay-test-report-p report #'org-relay-test--plist-p 'report
   org-relay-test--report-extractors specs))

(defun org-relay-test-report-p (report &rest specs)
  "Return non-nil when sync REPORT plist satisfies SPECS."
  (null (apply #'org-relay-test--explain-report report specs)))
(put 'org-relay-test-report-p 'ert-explainer #'org-relay-test--explain-report)

(defun org-relay-test--normalize-calls (backend-or-calls)
  "Return chronological call list from BACKEND-OR-CALLS."
  (if (org-relay-test-fake-backend-p backend-or-calls)
      (reverse (org-relay-test-fake-backend-calls backend-or-calls))
    backend-or-calls))

(defun org-relay-test--call-diff (call pattern)
  "Return nil if CALL plist matches partial PATTERN plist, else diff."
  (let ((tail pattern)
        (diffs nil))
    (while tail
      (let* ((k (car tail))
             (exp (cadr tail))
             (act (plist-get call k)))
        (when-let* ((d (org-relay-test--match-value act exp)))
          (push (list :key k :expected exp :actual act :detail d) diffs)))
      (setq tail (cddr tail)))
    (nreverse diffs)))

(defconst org-relay-test--calls-extractors
  (list (cons :count    #'length)
        (cons :sequence (lambda (cs)
                          (mapcar (lambda (c) (plist-get c :method)) cs)))
        (cons :none     (cons :check
                              (lambda (cs forbidden)
                                (let ((found
                                       (cl-remove-if-not
                                        (lambda (c)
                                          (memq (plist-get c :method) forbidden))
                                        cs)))
                                  (when found
                                    (list :forbidden forbidden :found found))))))
        (cons :has      (cons :check
                              (lambda (cs pattern)
                                (unless (cl-some
                                         (lambda (c)
                                           (null (org-relay-test--call-diff
                                                  c pattern)))
                                         cs)
                                  (list :expected-call pattern :calls cs)))))
        (cons :nth      (cons :check
                              (lambda (cs spec)
                                (let* ((idx (car spec))
                                       (pattern (cdr spec))
                                       (call (nth idx cs)))
                                  (if (null call)
                                      (list :index idx :out-of-bounds (length cs))
                                    (when-let* ((d (org-relay-test--call-diff
                                                    call pattern)))
                                      (list :index idx :call call :diffs d))))))))
  "Field extractors for `org-relay-test-calls-p'.")

(defun org-relay-test--explain-calls (backend-or-calls &rest specs)
  "Explain why BACKEND-OR-CALLS does not match SPECS, or return nil."
  (let ((calls (org-relay-test--normalize-calls backend-or-calls)))
    (org-relay-test--check-specs
     'org-relay-test-calls-p calls #'listp 'call-list
     org-relay-test--calls-extractors specs)))

(defun org-relay-test-calls-p (backend-or-calls &rest specs)
  "Return non-nil when recorded calls on BACKEND-OR-CALLS satisfy SPECS."
  (null (apply #'org-relay-test--explain-calls backend-or-calls specs)))
(put 'org-relay-test-calls-p 'ert-explainer #'org-relay-test--explain-calls)

(defun org-relay-test-calls-for (backend-or-calls method)
  "Return chronological calls for METHOD from BACKEND-OR-CALLS."
  (cl-remove-if-not (lambda (c) (eq (plist-get c :method) method))
                    (org-relay-test--normalize-calls backend-or-calls)))

;;; Section 3: Pure builders and utilities

(defun org-relay-test-date (str)
  "Construct a canonical all-day date timestamp from STR (\"YYYY-MM-DD\")."
  (cons :date str))

(defun org-relay-test-time (year month day hour minute &optional second)
  "Construct a UTC canonical timed timestamp from calendar components.
Encodes YEAR MONTH DAY HOUR MINUTE and optional SECOND in UTC."
  (cons :time
        (time-convert
         (encode-time (list (or second 0) minute hour day month year nil -1 t))
         'integer)))

(defun org-relay-test-only-op (ops)
  "Return the sole `org-relay-op' in OPS, or fail the test."
  (unless (= (length ops) 1)
    (ert-fail (list :expected-single-op :count (length ops)
                    :kinds (mapcar #'org-relay-op-kind ops))))
  (car ops))

(defun org-relay-test-op-by (ops remote-id)
  "Return the unique `org-relay-op' in OPS matching REMOTE-ID, or fail."
  (let ((matches (cl-remove-if-not
                  (lambda (op)
                    (equal (org-relay-test--op-remote-id op) remote-id))
                  ops)))
    (unless (= (length matches) 1)
      (ert-fail (list :expected-unique-op-for remote-id
                      :match-count (length matches)
                      :ops ops)))
    (car matches)))

(defun org-relay-test--merge-props (base-props overrides)
  "Merge OVERRIDES alist into a fresh copy of BASE-PROPS with uppercase keys."
  (let ((props (mapcar (lambda (c) (cons (upcase (car c)) (cdr c)))
                       base-props)))
    (dolist (cell overrides)
      (let ((k (upcase (car cell)))
            (v (cdr cell)))
        (setq props (cl-remove k props :key #'car :test #'equal))
        (when v
          (push (cons k v) props))))
    (nreverse props)))

(cl-defun org-relay-test-entry
    (&key file outline-path title todo priority tags scheduled deadline
          properties body id relay-ref relay-base archive-time)
  "Construct an `org-relay-entry' with convenience property keywords.
ID, RELAY-REF, RELAY-BASE, and ARCHIVE-TIME merge into PROPERTIES.
FILE, OUTLINE-PATH, TITLE, TODO, PRIORITY, TAGS, SCHEDULED, DEADLINE,
and BODY populate the corresponding struct slots."
  (let* ((extras (delq nil
                       (list (when id (cons "ID" id))
                             (when relay-ref (cons "RELAY_REF" relay-ref))
                             (when relay-base (cons "RELAY_BASE" relay-base))
                             (when archive-time
                               (cons "ARCHIVE_TIME" archive-time)))))
         (merged (org-relay-test--merge-props properties extras)))
    (org-relay-entry-create
     :file file
     :outline-path outline-path
     :title title
     :todo todo
     :priority priority
     :tags tags
     :scheduled scheduled
     :deadline deadline
     :properties merged
     :body body)))

(cl-defun org-relay-test-synced-entry
    (base-item
     &key remote-base-item ctx source-name owned-fields supported-statuses
     id file outline-path
     (title nil title-p)
     (todo nil todo-p)
     (priority nil priority-p)
     (tags nil tags-p)
     (scheduled nil scheduled-p)
     (deadline nil deadline-p)
     (body nil body-p)
     (relay-ref nil relay-ref-p)
     (relay-base nil relay-base-p)
     properties archive-time)
  "Build a synced `org-relay-entry' derived from BASE-ITEM with real hashes.
Computes `:RELAY_BASE:' from BASE-ITEM (and REMOTE-BASE-ITEM when
supplied) using CTX, SOURCE-NAME, OWNED-FIELDS, and
SUPPORTED-STATUSES, then applies any explicit local edit overrides
\(ID, FILE, OUTLINE-PATH, TITLE, TODO, PRIORITY, TAGS, SCHEDULED,
DEADLINE, BODY, RELAY-REF, RELAY-BASE, PROPERTIES, ARCHIVE-TIME)."
  (let* ((source (plist-get ctx :source))
         (map (and source (org-relay-source-map source)))
         (eff-src (or source-name (and source (org-relay-source-name source))
                      'test))
         (eff-owned (or owned-fields
                        (and source (org-relay--effective-owned-fields source))
                        '(title status priority tags start due body)))
         (eff-supported
          (cond
           (supported-statuses supported-statuses)
           (source (org-relay-backend-supported-statuses
                    (org-relay-source-backend source)))
           (t '(:open :done))))
         (prio-has (plist-member map :priority))
         (prio-map (plist-get map :priority))
         (todo-write (if (plist-member map :todo-write)
                         (plist-get map :todo-write)
                       '((:open . "TODO") (:done . "DONE"))))
         (prop-map (plist-get map :properties))
         (rid (org-relay-item-remote-id base-item))
         (default-ref (when rid (org-relay--format-ref eff-src rid)))
         (default-base (org-relay--format-baseline
                        (org-relay--compute-baseline
                         base-item (or remote-base-item base-item)
                         eff-owned eff-supported)))
         (default-todo
          (when (memq 'status eff-owned)
            (org-relay--map-status-to-todo
             (org-relay-item-status base-item) todo-write)))
         (raw-prio (org-relay-item-priority base-item))
         (default-prio (cond
                        ((null raw-prio) nil)
                        (prio-has (cdr (assoc raw-prio prio-map)))
                        (t raw-prio)))
         (default-sched (org-relay-format-org-timestamp
                         (org-relay-item-start base-item)
                         (when (memq 'end eff-owned)
                           (org-relay-item-end base-item))))
         (default-dead (org-relay-format-org-timestamp
                        (org-relay-item-due base-item)))
         (mapped-props
          (delq nil
                (mapcar (lambda (cell)
                          (when-let* ((v (org-relay-item-field
                                          base-item (car cell))))
                            (cons (upcase (cdr cell)) v)))
                        prop-map)))
         (all-props (org-relay-test--merge-props mapped-props properties)))
    (org-relay-test-entry
     :file file
     :outline-path outline-path
     :title (if title-p title (org-relay-item-title base-item))
     :todo (if todo-p todo default-todo)
     :priority (if priority-p priority default-prio)
     :tags (if tags-p tags (copy-sequence (org-relay-item-tags base-item)))
     :scheduled (if scheduled-p scheduled default-sched)
     :deadline (if deadline-p deadline default-dead)
     :body (if body-p body (org-relay-item-body base-item))
     :properties all-props
     :id (or id (when rid (concat "id-" rid)))
     :relay-ref (if relay-ref-p relay-ref default-ref)
     :relay-base (if relay-base-p relay-base default-base)
     :archive-time archive-time)))

;;; Section 4: In-memory fake backend

(cl-defstruct (org-relay-test-fake-backend
               (:constructor org-relay-test-fake-backend--create)
               (:copier org-relay-test-fake-backend-copy))
  "In-memory fake backend implementing the `org-relay-backend' protocol."
  items
  deleted-ids
  containers
  pull-kind
  next-cursor
  read-only-p
  owned-fields
  supported-statuses
  next-id
  rev
  calls
  on-pull
  on-get
  on-create
  on-update
  on-delete)

(cl-defun org-relay-test-fake-backend-create
    (&key items deleted-ids containers (pull-kind :full) next-cursor
          read-only-p
          (owned-fields '(title status priority tags start due body)
                        owned-fields-p)
          (supported-statuses '(:open :done) supported-statuses-p)
          (next-id 1) (rev 1)
          on-pull on-get on-create on-update on-delete)
  "Create an in-memory `org-relay-test-fake-backend'.
ITEMS may be a hash table or list of `org-relay-item' structs.
DELETED-IDS, CONTAINERS, PULL-KIND, NEXT-CURSOR, READ-ONLY-P,
OWNED-FIELDS, SUPPORTED-STATUSES, NEXT-ID, REV, and ON-* callbacks
configure state and fault injection."
  (let ((tbl (if (hash-table-p items)
                 items
               (let ((ht (make-hash-table :test #'equal)))
                 (dolist (it items)
                   (when-let* ((rid (org-relay-item-remote-id it)))
                     (puthash rid (org-relay-item-copy it) ht)))
                 ht))))
    (org-relay-test-fake-backend--create
     :items tbl
     :deleted-ids deleted-ids
     :containers containers
     :pull-kind pull-kind
     :next-cursor next-cursor
     :read-only-p read-only-p
     :owned-fields (if owned-fields-p
                       owned-fields
                     '(title status priority tags start due body))
     :supported-statuses (if supported-statuses-p
                             supported-statuses
                           '(:open :done))
     :next-id next-id
     :rev rev
     :calls nil
     :on-pull on-pull
     :on-get on-get
     :on-create on-create
     :on-update on-update
     :on-delete on-delete)))

(defun org-relay-test-fake-put (backend item)
  "Store a copy of ITEM in BACKEND's item table and return ITEM."
  (puthash (org-relay-item-remote-id item)
           (org-relay-item-copy item)
           (org-relay-test-fake-backend-items backend))
  item)

(cl-defmethod org-relay-backend-pull ((backend org-relay-test-fake-backend) cursor)
  (push (list :method 'pull :cursor cursor)
        (org-relay-test-fake-backend-calls backend))
  (if-let* ((fn (org-relay-test-fake-backend-on-pull backend)))
      (funcall fn backend cursor)
    (let ((items nil)
          (nc (org-relay-test-fake-backend-next-cursor backend)))
      (maphash (lambda (_k v) (push (org-relay-item-copy v) items))
               (org-relay-test-fake-backend-items backend))
      (list :kind (org-relay-test-fake-backend-pull-kind backend)
            :items (nreverse items)
            :deleted-ids (copy-sequence
                          (org-relay-test-fake-backend-deleted-ids backend))
            :next-cursor (if (functionp nc) (funcall nc cursor) nc)))))

(cl-defmethod org-relay-backend-get ((backend org-relay-test-fake-backend) remote-id)
  (push (list :method 'get :remote-id remote-id)
        (org-relay-test-fake-backend-calls backend))
  (if-let* ((fn (org-relay-test-fake-backend-on-get backend)))
      (funcall fn backend remote-id)
    (if-let* ((it (gethash remote-id
                           (org-relay-test-fake-backend-items backend))))
        (org-relay-item-copy it)
      :not-found)))

(cl-defmethod org-relay-backend-create ((backend org-relay-test-fake-backend) item)
  (push (list :method 'create :item (org-relay-item-copy item))
        (org-relay-test-fake-backend-calls backend))
  (if-let* ((fn (org-relay-test-fake-backend-on-create backend)))
      (funcall fn backend item)
    (let ((saved (org-relay-item-copy item)))
      (unless (org-relay-item-remote-id saved)
        (let ((id (number-to-string
                   (org-relay-test-fake-backend-next-id backend))))
          (cl-incf (org-relay-test-fake-backend-next-id backend))
          (setf (org-relay-item-remote-id saved) id)))
      (let ((rev (format "rev-%d" (org-relay-test-fake-backend-rev backend))))
        (cl-incf (org-relay-test-fake-backend-rev backend))
        (setf (org-relay-item-revision saved) rev))
      (org-relay-test-fake-put backend saved)
      (org-relay-item-copy saved))))

(cl-defmethod org-relay-backend-update
    ((backend org-relay-test-fake-backend) item remote-item changed-fields)
  (push (list :method 'update
              :remote-id (org-relay-item-remote-id remote-item)
              :changed-fields (copy-sequence changed-fields)
              :revision (org-relay-item-revision remote-item)
              :item (org-relay-item-copy item)
              :remote-item (org-relay-item-copy remote-item))
        (org-relay-test-fake-backend-calls backend))
  (if-let* ((fn (org-relay-test-fake-backend-on-update backend)))
      (funcall fn backend item remote-item changed-fields)
    (let ((rid (org-relay-item-remote-id remote-item)))
      (if (not (gethash rid (org-relay-test-fake-backend-items backend)))
          :not-found
        (let ((saved (org-relay-item-copy item))
              (rev (format "rev-%d" (org-relay-test-fake-backend-rev backend))))
          (cl-incf (org-relay-test-fake-backend-rev backend))
          (setf (org-relay-item-remote-id saved) rid
                (org-relay-item-revision saved) rev)
          (org-relay-test-fake-put backend saved)
          (org-relay-item-copy saved))))))

(cl-defmethod org-relay-backend-delete
    ((backend org-relay-test-fake-backend) remote-id &optional revision)
  (push (list :method 'delete :remote-id remote-id :revision revision)
        (org-relay-test-fake-backend-calls backend))
  (if-let* ((fn (org-relay-test-fake-backend-on-delete backend)))
      (funcall fn backend remote-id revision)
    (remhash remote-id (org-relay-test-fake-backend-items backend))
    :ok))

(cl-defmethod org-relay-backend-read-only-p ((backend org-relay-test-fake-backend))
  (org-relay-test-fake-backend-read-only-p backend))

(cl-defmethod org-relay-backend-list-containers ((backend org-relay-test-fake-backend))
  (push (list :method 'list-containers)
        (org-relay-test-fake-backend-calls backend))
  (copy-sequence (org-relay-test-fake-backend-containers backend)))

(cl-defmethod org-relay-backend-owned-fields ((backend org-relay-test-fake-backend))
  (org-relay-test-fake-backend-owned-fields backend))

(cl-defmethod org-relay-backend-supported-statuses ((backend org-relay-test-fake-backend))
  (org-relay-test-fake-backend-supported-statuses backend))

;;; Section 5: Org heading builder, lazy-Org heading matcher, and vault/scenario macros

(declare-function org-mode "org" ())
(declare-function org-back-to-heading "org" (&optional invisible-ok))
(declare-function org-before-first-heading-p "org" ())
(declare-function org-current-level "org" ())
(declare-function org-end-of-subtree "org" (&optional invisible-ok to-heading element))
(declare-function outline-next-heading "outline" ())
(declare-function org-element-at-point "org-element" (&optional pom cached-only))
(declare-function org-element-property "org-element-ast" (property node))
(declare-function org-relay-org--read-entry-at-point "org-relay-org" ())
(declare-function org-relay-org--goto-id-in-buffer "org-relay-org" (org-id))
(declare-function org-relay-locator-files "org-relay-org" (&optional files))

(defvar org-todo-keywords)
(defvar org-priority-highest)
(defvar org-priority-lowest)
(defvar org-priority-default)
(defvar org-log-done)
(defvar org-adapt-indentation)
(defvar org-trigger-hook)
(defvar org-after-todo-state-change-hook)
(defvar org-blocker-hook)
(defvar org-todo-state-tags-triggers)
(defvar org-clock-out-when-done)
(defvar org-id-locations)
(defvar org-id-locations-file)
(defvar org-id-track-globally)
(defvar org-agenda-files)
(defvar org-archive-location)
(defvar org-inhibit-startup)
(defvar org-relay-sources)
(defvar org-relay-locator)
(defvar org-relay-conflict-policy)
(defvar org-relay-remote-delete-policy)
(defvar org-relay-save-buffers)
(defvar org-relay-cursor-file)

(defun org-relay-test--format-priority-cookie (prio)
  "Format integer priority PRIO as \"[#2]\" or \"[#A]\"."
  (cond
   ((and (integerp prio) (<= 0 prio 64)) (format "[#%d]" prio))
   ((and (integerp prio) (<= ?A prio ?Z)) (format "[#%c]" prio))
   (t (error "Invalid test priority: %S" prio))))

(defun org-relay-test--ensure-trailing-nl (str)
  "Return STR with a trailing newline appended if not already present."
  (if (string-suffix-p "\n" str) str (concat str "\n")))

(cl-defun org-relay-test-org-heading
    (&key (level 1) todo priority title tags
          planning scheduled deadline closed
          id relay-ref relay-base props
          base-item remote-base-item source-name ctx
          owned-fields supported-statuses
          logbook drawers body subheadings)
  "Render a pure Org heading string from declarative keyword arguments.
LEVEL defaults to 1.  TODO, PRIORITY, TITLE, TAGS, PLANNING (or
SCHEDULED/DEADLINE/CLOSED), ID, RELAY-REF, RELAY-BASE, PROPS,
BASE-ITEM, REMOTE-BASE-ITEM, SOURCE-NAME, CTX, OWNED-FIELDS,
SUPPORTED-STATUSES, LOGBOOK, DRAWERS, BODY, and SUBHEADINGS build a
complete heading string ending in a newline without loading `org'."
  (let* ((source (plist-get ctx :source))
         (eff-src (or source-name (and source (org-relay-source-name source))
                      'test))
         (eff-owned (or owned-fields
                        (and source (org-relay--effective-owned-fields source))
                        '(title status priority tags start due body)))
         (eff-supported
          (cond
           (supported-statuses supported-statuses)
           (source (org-relay-backend-supported-statuses
                    (org-relay-source-backend source)))
           (t '(:open :done))))
         (rid (and base-item (org-relay-item-remote-id base-item)))
         (eff-id (or id (when (and base-item rid
                                   (not (assoc-string "ID" props t)))
                          (concat "id-" rid))))
         (eff-ref (or relay-ref
                      (when (and base-item rid)
                        (org-relay--format-ref eff-src rid))))
         (eff-base (or relay-base
                       (when base-item
                         (org-relay--format-baseline
                          (org-relay--compute-baseline
                           base-item (or remote-base-item base-item)
                           eff-owned eff-supported)))))
         (head-parts (delq nil
                           (list (make-string level ?*)
                                 todo
                                 (when priority
                                   (org-relay-test--format-priority-cookie
                                    priority))
                                 title
                                 (when tags
                                   (concat ":" (string-join tags ":") ":")))))
         (plan-line (or planning
                        (let ((toks (delq nil
                                          (list (when scheduled
                                                  (concat "SCHEDULED: "
                                                          scheduled))
                                                (when deadline
                                                  (concat "DEADLINE: "
                                                          deadline))
                                                (when closed
                                                  (concat "CLOSED: "
                                                          closed))))))
                          (when toks (string-join toks " ")))))
         (extra-props (delq nil
                            (list (when eff-id (cons "ID" eff-id))
                                  (when eff-ref (cons "RELAY_REF" eff-ref))
                                  (when eff-base (cons "RELAY_BASE" eff-base)))))
         (all-props (org-relay-test--merge-props props extra-props))
         (chunks (list (concat (string-join head-parts " ") "\n"))))
    (when plan-line
      (push (org-relay-test--ensure-trailing-nl plan-line) chunks))
    (when all-props
      (push ":PROPERTIES:\n" chunks)
      (dolist (cell all-props)
        (push (format ":%s: %s\n" (car cell) (cdr cell)) chunks))
      (push ":END:\n" chunks))
    (when logbook
      (push ":LOGBOOK:\n" chunks)
      (push (org-relay-test--ensure-trailing-nl logbook) chunks)
      (push ":END:\n" chunks))
    (dolist (dr drawers)
      (push (format ":%s:\n" (car dr)) chunks)
      (push (org-relay-test--ensure-trailing-nl (cdr dr)) chunks)
      (push ":END:\n" chunks))
    (when body
      (push (org-relay-test--ensure-trailing-nl body) chunks))
    (dolist (sub subheadings)
      (push (org-relay-test--ensure-trailing-nl sub) chunks))
    (apply #'concat (nreverse chunks))))

(defun org-relay-test--read-logbook-at-point ()
  "Return raw contents of `:LOGBOOK:' drawer under heading at point, or nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point)))
          (case-fold-search t))
      (forward-line 1)
      (when (re-search-forward "^[ \t]*:LOGBOOK:[ \t]*$" end t)
        (forward-line 1)
        (let ((beg (point)))
          (when (re-search-forward "^[ \t]*:END:[ \t]*$" end t)
            (let ((raw (buffer-substring-no-properties
                        beg (line-beginning-position))))
              (replace-regexp-in-string "\n\\'" "" raw))))))))

(defun org-relay-test--read-subheadings-at-point ()
  "Return list of direct child heading titles under heading at point."
  (save-excursion
    (org-back-to-heading t)
    (let* ((child-level (1+ (org-current-level)))
           (re (format "^\\*\\{%d\\} " child-level))
           (end (save-excursion (org-end-of-subtree t t) (point)))
           (titles nil))
      (forward-line 1)
      (while (re-search-forward re end t)
        (beginning-of-line)
        (let ((raw (or (org-element-property :raw-value (org-element-at-point))
                       "")))
          (push (substring-no-properties raw) titles))
        (end-of-line))
      (nreverse titles))))

(defun org-relay-test--snapshot-heading-at-point ()
  "Read a snapshot plist of the Org heading at point."
  (save-excursion
    (if (org-before-first-heading-p)
        (list :exists nil)
      (org-back-to-heading t)
      (let* ((el (org-element-at-point))
             (entry (org-relay-org--read-entry-at-point))
             (closed-el (org-element-property :closed el))
             (closed (when (and closed-el
                                (org-element-property :raw-value closed-el))
                       (substring-no-properties
                        (org-element-property :raw-value closed-el)))))
        (list :exists t
              :level (org-current-level)
              :entry entry
              :closed closed
              :logbook (org-relay-test--read-logbook-at-point)
              :subheadings (org-relay-test--read-subheadings-at-point))))))

(defun org-relay-test--goto-title-in-buffer (regexp)
  "Move point to first heading whose raw title matches REGEXP, or return nil."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (while (and (not found) (re-search-forward "^\\*+ " nil t))
        (beginning-of-line)
        (let ((raw (or (org-element-property :raw-value (org-element-at-point))
                       "")))
          (if (string-match-p regexp raw)
              (setq found (point))
            (end-of-line)))))
    (when found
      (goto-char found)
      found)))

(defun org-relay-test--inspect-heading (target)
  "Inspect Org heading designated by TARGET and return a snapshot plist.
TARGET is `:point' or `(list FILE-OR-BUF :id ID | :title REGEXP)'."
  (require 'org)
  (require 'org-relay-org)
  (cond
   ((eq target :point)
    (org-relay-test--snapshot-heading-at-point))
   ((and (listp target) (= (length target) 3))
    (let* ((loc (nth 0 target))
           (kind (nth 1 target))
           (key (nth 2 target))
           (inspect-fn
            (lambda ()
              (save-excursion
                (save-restriction
                  (widen)
                  (let ((pos (pcase kind
                               (:id (org-relay-org--goto-id-in-buffer key))
                               (:title (org-relay-test--goto-title-in-buffer key))
                               (_ (error "Unknown heading selector: %S" kind)))))
                    (if pos
                        (org-relay-test--snapshot-heading-at-point)
                      (list :exists nil))))))))
      (cond
       ((bufferp loc)
        (if (buffer-live-p loc)
            (with-current-buffer loc (funcall inspect-fn))
          (list :exists nil)))
       ((stringp loc)
        (if-let* ((vis (find-buffer-visiting loc)))
            (with-current-buffer vis (funcall inspect-fn))
          (if (file-exists-p loc)
              (with-temp-buffer
                (insert-file-contents loc)
                (let ((org-inhibit-startup t))
                  (delay-mode-hooks (org-mode)))
                (funcall inspect-fn))
            (list :exists nil))))
       (t (error "Invalid heading target location: %S" loc)))))
   (t (error "Invalid heading target: %S" target))))

(defconst org-relay-test--heading-extractors
  (list (cons :exists       (lambda (s) (plist-get s :exists)))
        (cons :level        (lambda (s) (plist-get s :level)))
        (cons :outline-path (lambda (s)
                              (org-relay-entry-outline-path
                               (plist-get s :entry))))
        (cons :title        (lambda (s)
                              (org-relay-entry-title (plist-get s :entry))))
        (cons :todo         (lambda (s)
                              (org-relay-entry-todo (plist-get s :entry))))
        (cons :priority     (lambda (s)
                              (org-relay-entry-priority (plist-get s :entry))))
        (cons :tags         (lambda (s)
                              (org-relay-entry-tags (plist-get s :entry))))
        (cons :scheduled    (lambda (s)
                              (org-relay-entry-scheduled (plist-get s :entry))))
        (cons :deadline     (lambda (s)
                              (org-relay-entry-deadline (plist-get s :entry))))
        (cons :closed       (lambda (s) (plist-get s :closed)))
        (cons :prop         (cons :check
                                  (lambda (s pair)
                                    (let* ((k (car pair))
                                           (exp (cdr pair))
                                           (act (org-relay-entry-prop
                                                 (plist-get s :entry) k)))
                                      (when-let* ((d (org-relay-test--match-value
                                                      act exp)))
                                        (list :prop k :expected exp
                                              :actual act :detail d))))))
        (cons :relay-ref    (lambda (s)
                              (org-relay-entry-prop (plist-get s :entry)
                                                    "RELAY_REF")))
        (cons :relay-base   (lambda (s)
                              (org-relay-entry-prop (plist-get s :entry)
                                                    "RELAY_BASE")))
        (cons :body         (lambda (s)
                              (org-relay-entry-body (plist-get s :entry))))
        (cons :logbook      (lambda (s) (plist-get s :logbook)))
        (cons :subheadings  (lambda (s) (plist-get s :subheadings))))
  "Field extractors for `org-relay-test-heading-p'.")

(defun org-relay-test--explain-heading (target &rest specs)
  "Explain why Org heading TARGET does not match SPECS, or return nil."
  (unless (zerop (% (length specs) 2))
    (error "org-relay-test-heading-p: odd-length spec list: %S" specs))
  (let ((tail specs))
    (while tail
      (unless (assq (car tail) org-relay-test--heading-extractors)
        (error "org-relay-test-heading-p: unrecognized spec keyword %S"
               (car tail)))
      (setq tail (cddr tail))))
  (let ((snap (org-relay-test--inspect-heading target)))
    (if (not (plist-get snap :exists))
        (if (equal specs '(:exists nil))
            nil
          (list :matcher 'org-relay-test-heading-p
                :target target
                :exists nil))
      (org-relay-test--check-specs
       'org-relay-test-heading-p snap #'org-relay-test--plist-p 'heading-snapshot
       org-relay-test--heading-extractors specs))))

(defun org-relay-test-heading-p (target &rest specs)
  "Return non-nil when Org heading TARGET satisfies SPECS.
TARGET is `:point' or `(list FILE-OR-BUF :id ID | :title REGEXP)'."
  (null (apply #'org-relay-test--explain-heading target specs)))
(put 'org-relay-test-heading-p 'ert-explainer #'org-relay-test--explain-heading)

(defun org-relay-test--call-with-org-buffer (content-or-opts fn)
  "Run zero-arg FN inside an isolated temp `org-mode' buffer for CONTENT-OR-OPTS."
  (require 'org)
  (let* ((opts (if (stringp content-or-opts)
                   (list :content content-or-opts)
                 content-or-opts))
         (content (or (plist-get opts :content) ""))
         (point-at (plist-get opts :point-at))
         (org-todo-keywords
          (if (plist-member opts :todo-keywords)
              (plist-get opts :todo-keywords)
            '((sequence "TODO(t)" "INPROGRESS(i)" "BLOCKED(b)" "|"
                        "DONE(d)" "CANCELLED(c)" "DECLINED(x)"))))
         (org-priority-highest
          (if (plist-member opts :priority-highest)
              (plist-get opts :priority-highest)
            0))
         (org-priority-lowest
          (if (plist-member opts :priority-lowest)
              (plist-get opts :priority-lowest)
            4))
         (org-priority-default
          (if (plist-member opts :priority-default)
              (plist-get opts :priority-default)
            2))
         (org-log-done
          (if (plist-member opts :log-done)
              (plist-get opts :log-done)
            'time))
         (org-adapt-indentation nil)
         (org-trigger-hook nil)
         (org-after-todo-state-change-hook nil)
         (org-blocker-hook nil)
         (org-todo-state-tags-triggers nil)
         (org-clock-out-when-done nil)
         (org-id-track-globally nil)
         (buf (generate-new-buffer " *org-relay-test-org*")))
    (unwind-protect
        (with-current-buffer buf
          (insert content)
          (org-mode)
          (goto-char (point-min))
          (cond
           (point-at
            (re-search-forward point-at)
            (beginning-of-line))
           ((re-search-forward "^\\*+ " nil t)
            (beginning-of-line)))
          (funcall fn))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(defmacro org-relay-test-with-org-buffer (content-or-opts &rest body)
  "Run BODY in an isolated temp `org-mode' buffer built from CONTENT-OR-OPTS."
  (declare (indent 1) (debug (form body)))
  `(org-relay-test--call-with-org-buffer
    ,content-or-opts
    (lambda () ,@body)))

(defun org-relay-test-vault-file (vault rel-path)
  "Return expanded truename path for REL-PATH inside VAULT directory."
  (expand-file-name rel-path (file-truename vault)))

(defun org-relay-test--index-ids-in-string (str file-truename id-table)
  "Record heading-level `:ID:' properties in STR into ID-TABLE for FILE-TRUENAME."
  (with-temp-buffer
    (insert str)
    (goto-char (point-min))
    (let ((first-heading (save-excursion
                           (when (re-search-forward "^\\*+ " nil t)
                             (match-beginning 0))))
          (case-fold-search t))
      (when first-heading
        (goto-char first-heading)
        (while (re-search-forward "^[ \t]*:ID:[ \t]+\\([^ \t\r\n]+\\)" nil t)
          (puthash (match-string-no-properties 1) file-truename id-table))))))

(defun org-relay-test--call-with-vault (file-specs fn)
  "Materialize FILE-SPECS in a temp vault directory and invoke FN with its path."
  (require 'org)
  (require 'org-id)
  (let* ((vault (file-truename (make-temp-file "org-relay-vault-" t)))
         (id-table (make-hash-table :test #'equal))
         (agenda-files nil)
         (org-todo-keywords
          '((sequence "TODO(t)" "INPROGRESS(i)" "BLOCKED(b)" "|"
                      "DONE(d)" "CANCELLED(c)" "DECLINED(x)")))
         (org-priority-highest 0)
         (org-priority-lowest 4)
         (org-priority-default 2)
         (org-log-done 'time)
         (org-adapt-indentation nil)
         (org-trigger-hook nil)
         (org-after-todo-state-change-hook nil)
         (org-blocker-hook nil)
         (org-todo-state-tags-triggers nil)
         (org-clock-out-when-done nil)
         (org-id-locations id-table)
         (org-id-locations-file (expand-file-name ".org-id-locations" vault))
         (org-id-track-globally t)
         (org-archive-location "%s_archive::")
         (org-relay-cursor-file (expand-file-name ".cursors.eld" vault))
         (org-relay-sources nil)
         (org-relay-locator nil)
         (org-relay-conflict-policy :error)
         (org-relay-remote-delete-policy :unlink)
         (org-relay-save-buffers :opened-only))
    (unwind-protect
        (progn
          (dolist (spec file-specs)
            (let* ((rel (car spec))
                   (full (expand-file-name rel vault))
                   (dir (file-name-directory full))
                   (rest (cdr spec)))
              (when (and dir (not (file-directory-p dir)))
                (make-directory dir t))
              (cond
               ((and (= (length rest) 1) (stringp (car rest)))
                (let ((content (car rest)))
                  (with-temp-file full (insert content))
                  (unless (string-match-p "\\.sync-conflict-"
                                          (file-name-nondirectory full))
                    (org-relay-test--index-ids-in-string content full id-table)
                    (when (string-suffix-p ".org" full)
                      (push full agenda-files)))))
               ((plist-member rest :symlink)
                (let ((target (expand-file-name (plist-get rest :symlink) vault)))
                  (make-symbolic-link target full)))
               (t
                (let ((content (or (plist-get rest :content) ""))
                      (open-p (plist-get rest :open))
                      (modified (plist-get rest :modified))
                      (ro-p (plist-get rest :read-only)))
                  (with-temp-file full (insert content))
                  (unless (string-match-p "\\.sync-conflict-"
                                          (file-name-nondirectory full))
                    (org-relay-test--index-ids-in-string
                     (or modified content) full id-table)
                    (when (string-suffix-p ".org" full)
                      (push full agenda-files)))
                  (when (or open-p modified ro-p)
                    (let ((buf (find-file-noselect full)))
                      (with-current-buffer buf
                        (unless (derived-mode-p 'org-mode)
                          (org-mode))
                        (when modified
                          (erase-buffer)
                          (insert modified))
                        (when ro-p
                          (setq buffer-read-only t))))))))))
          (let ((org-agenda-files (nreverse agenda-files)))
            (funcall fn vault)))
      (let ((prefix (file-name-as-directory vault)))
        (dolist (buf (buffer-list))
          (when-let* ((bf (buffer-file-name buf)))
            (let ((tn (condition-case nil
                          (file-truename (expand-file-name bf))
                        (error (expand-file-name bf)))))
              (when (string-prefix-p prefix tn)
                (with-current-buffer buf
                  (setq buffer-read-only nil)
                  (set-buffer-modified-p nil))
                (kill-buffer buf))))))
      (when (file-exists-p vault)
        (delete-directory vault t)))))

(defmacro org-relay-test-with-vault (var file-specs &rest body)
  "Create temp Org vault from FILE-SPECS, bind dir to VAR, and run BODY."
  (declare (indent 2) (debug (symbolp form body)))
  `(org-relay-test--call-with-vault
    ,file-specs
    (lambda (,var)
      (ignore ,var)
      ,@body)))

(defun org-relay-test--call-with-scenario (spec fn)
  "Set up vault, backend, and source from SPEC plist and invoke FN."
  (require 'org-relay-org)
  (org-relay-test--call-with-vault
   (plist-get spec :files)
   (lambda (vault)
     (let* ((source-name (or (plist-get spec :source-name) 'vikunja))
            (backend
             (or (plist-get spec :backend)
                 (apply #'org-relay-test-fake-backend-create
                        (append
                         (when (plist-member spec :remote-items)
                           (list :items (plist-get spec :remote-items)))
                         (when (plist-member spec :deleted-ids)
                           (list :deleted-ids (plist-get spec :deleted-ids)))
                         (when (plist-member spec :containers)
                           (list :containers (plist-get spec :containers)))
                         (when (plist-member spec :pull-kind)
                           (list :pull-kind (plist-get spec :pull-kind)))
                         (when (plist-member spec :next-cursor)
                           (list :next-cursor (plist-get spec :next-cursor)))
                         (plist-get spec :backend-opts)))))
            (target (if (plist-member spec :target)
                        (plist-get spec :target)
                      (org-relay-test-vault-file vault "inbox.org")))
            (source
             (apply #'org-relay-source-create
                    :name source-name
                    :backend backend
                    :target target
                    (append
                     (when (plist-member spec :map)
                       (list :map (plist-get spec :map)))
                     (when (plist-member spec :owned-fields)
                       (list :owned-fields (plist-get spec :owned-fields)))
                     (when (plist-member spec :conflict-policy)
                       (list :conflict-policy
                             (plist-get spec :conflict-policy)))
                     (when (plist-member spec :remote-delete-policy)
                       (list :remote-delete-policy
                             (plist-get spec :remote-delete-policy)))
                     (when (plist-member spec :entry-filter)
                       (list :entry-filter (plist-get spec :entry-filter)))
                     (when (plist-member spec :import-filter)
                       (list :import-filter (plist-get spec :import-filter)))
                     (when (plist-member spec :default-container)
                       (list :default-container
                             (plist-get spec :default-container)))
                     (plist-get spec :source-opts))))
            (org-relay-sources (list source))
            (org-relay-locator (or (plist-get spec :locator)
                                   (org-relay-locator-files)))
            (org-relay-save-buffers
             (if (plist-member spec :save-buffers)
                 (plist-get spec :save-buffers)
               :opened-only))
            (org-relay-conflict-policy
             (if (plist-member spec :global-conflict-policy)
                 (plist-get spec :global-conflict-policy)
               :error))
            (org-relay-remote-delete-policy
             (if (plist-member spec :global-remote-delete-policy)
                 (plist-get spec :global-remote-delete-policy)
               :unlink)))
       (when (plist-member spec :initial-cursor)
         (with-temp-file org-relay-cursor-file
           (prin1 (list (cons source-name (plist-get spec :initial-cursor)))
                  (current-buffer))))
       (funcall fn vault backend source)))))

(defmacro org-relay-test-with-scenario (spec &rest body)
  "Compose vault, backend, and source from SPEC plist and execute BODY.
Binds `vault', `backend', and `source' around BODY."
  (declare (indent 1) (debug t))
  `(org-relay-test--call-with-scenario
    (list ,@spec)
    (lambda (vault backend source)
      (ignore vault backend source)
      ,@body)))

(provide 'org-relay-test-helpers)

;;; org-relay-test-helpers.el ends here
