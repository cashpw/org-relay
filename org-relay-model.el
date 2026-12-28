;;; org-relay-model.el --- Pure data model and 3-way planner for org-relay -*- lexical-binding: t; -*-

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

;; Pure data structures, helpers, default mappers, canonical field hashing,
;; and 3-way sync planner for `org-relay'.
;;
;; Deliberately avoids requiring `org' or performing any I/O or buffer
;; mutation so all transforms and planning logic run fast in batch ERT
;; and outside `org-mode' buffers.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org-relay-backend)

(defvar org-todo-keywords)
(defvar org-relay-conflict-policy)
(defvar org-relay-remote-delete-policy)

;;; Section 1: Constants and core structs

(defconst org-relay--reserved-item-slots
  '(remote-id revision read-only-fields extras)
  "Item struct slots reserved for metadata and forbidden in owned fields.")

(defconst org-relay--reserved-org-props
  '("ID" "RELAY_REF" "RELAY_BASE")
  "Org property names managed exclusively by core and ignored in patches.")

(defconst org-relay--default-ignored-tags
  '("ARCHIVE" "ATTACH" "crypt")
  "Default local Org tags excluded from sync unless overridden in `:map'.")

(defconst org-relay--default-todo-write
  '((:open . "TODO") (:done . "DONE"))
  "Default `:todo-write' mapping from canonical status to Org TODO keyword.")

(defconst org-relay--terminal-statuses
  '(:done :cancelled :declined)
  "Canonical statuses treated as terminal for import filtering and archiving.")

(cl-defstruct (org-relay-entry (:constructor org-relay-entry-create)
                               (:copier org-relay-entry-copy))
  "Snapshot of native, non-derived fields read from an Org heading."
  file
  outline-path
  title
  todo
  priority
  tags
  scheduled
  deadline
  properties
  body)

(cl-defstruct (org-relay-item (:constructor org-relay-item-create)
                              (:copier org-relay-item-copy))
  "Canonical record shared between Org entries and external backends."
  remote-id
  revision
  read-only-fields
  container-id
  title
  status
  priority
  tags
  start
  due
  end
  body
  extras)

(cl-defstruct (org-relay-op (:constructor org-relay-op-create)
                            (:copier org-relay-op-copy))
  "Planned sync operation produced by `org-relay-plan-sync'."
  kind
  entry
  local-item
  remote-item
  push-fields
  pull-fields
  org-patch
  conflicts
  warnings
  error)

(cl-defstruct (org-relay-source (:constructor org-relay-source--create)
                                (:copier org-relay-source-copy))
  "Configured sync source binding a backend, mappers, and policies."
  name
  backend
  target
  default-container
  owned-fields
  conflict-policy
  remote-delete-policy
  entry-filter
  import-filter
  map
  entry->item
  item->patch)

(defun org-relay--validate-owned-field (field)
  "Signal an error if FIELD is not a valid owned-field symbol."
  (unless (and (symbolp field) (not (booleanp field)) (not (keywordp field)))
    (error "Owned field must be a non-keyword symbol: %S" field))
  (when (memq field org-relay--reserved-item-slots)
    (error "Reserved item slot cannot appear in `:owned-fields': %S" field))
  (when (string-match-p "[[:space:]=/]" (symbol-name field))
    (error "Owned field name cannot contain whitespace, `=', or `/': %S"
           field)))

(cl-defun org-relay-source-create
    (&key name backend target default-container owned-fields
          conflict-policy remote-delete-policy entry-filter
          (import-filter #'org-relay-default-import-filter)
          map
          (entry->item #'org-relay-default-entry->item)
          (item->patch #'org-relay-default-item->patch))
  "Create and validate an `org-relay-source' configuration struct.
NAME is the source symbol key used in `:RELAY_REF:'.  BACKEND is a
backend struct implementing `org-relay-backend'.  TARGET,
DEFAULT-CONTAINER, OWNED-FIELDS, CONFLICT-POLICY,
REMOTE-DELETE-POLICY, ENTRY-FILTER, IMPORT-FILTER, MAP, ENTRY->ITEM,
and ITEM->PATCH configure placement, field ownership, policies, and
pure transforms."
  (unless (and (symbolp name)
               (not (booleanp name))
               (not (keywordp name))
               (not (string-match-p "[[:space:]/]" (symbol-name name))))
    (error "Source `:name' must be a symbol without whitespace or `/': %S"
           name))
  (unless backend
    (error "Source `:backend' is required"))
  (let ((eff-fields (delete-dups
                     (copy-sequence
                      (or owned-fields
                          (org-relay-backend-owned-fields backend))))))
    (dolist (field eff-fields)
      (org-relay--validate-owned-field field))
    (org-relay-source--create
     :name name
     :backend backend
     :target target
     :default-container default-container
     :owned-fields eff-fields
     :conflict-policy conflict-policy
     :remote-delete-policy remote-delete-policy
     :entry-filter (or entry-filter #'always)
     :import-filter (or import-filter #'org-relay-default-import-filter)
     :map map
     :entry->item (or entry->item #'org-relay-default-entry->item)
     :item->patch (or item->patch #'org-relay-default-item->patch))))

(defun org-relay--effective-owned-fields (source)
  "Return the effective owned-field list for SOURCE."
  (or (org-relay-source-owned-fields source)
      (org-relay-backend-owned-fields (org-relay-source-backend source))))

(defun org-relay--effective-conflict-policy (source)
  "Return the effective conflict policy for SOURCE."
  (or (org-relay-source-conflict-policy source)
      (bound-and-true-p org-relay-conflict-policy)
      :error))

;;; Section 2: Entry and item helpers

(defun org-relay-entry-prop (entry key)
  "Return value of property KEY in ENTRY (case-insensitive), or nil.
Return nil when ENTRY or KEY is nil."
  (when (and entry key)
    (cdr (assoc-string key (org-relay-entry-properties entry) t))))

(defun org-relay-entry-archived-p (entry)
  "Return non-nil when ENTRY is archived.
Checks for an `_archive' file suffix, the `ARCHIVE' tag, or an
`ARCHIVE_TIME' property."
  (and entry
       (not (null
             (or (and (stringp (org-relay-entry-file entry))
                      (string-suffix-p "_archive" (org-relay-entry-file entry)))
                 (member "ARCHIVE" (org-relay-entry-tags entry))
                 (org-relay-entry-prop entry "ARCHIVE_TIME"))))))

(defun org-relay-item-field (item field)
  "Read FIELD from ITEM, falling back to `extras' for custom symbols.
Signal an error when FIELD names a reserved slot."
  (when (memq field org-relay--reserved-item-slots)
    (error "Cannot read reserved item slot `%S' via `org-relay-item-field'"
           field))
  (pcase field
    ('container-id (org-relay-item-container-id item))
    ('title        (org-relay-item-title item))
    ('status       (org-relay-item-status item))
    ('priority     (org-relay-item-priority item))
    ('tags         (org-relay-item-tags item))
    ('start        (org-relay-item-start item))
    ('due          (org-relay-item-due item))
    ('end          (org-relay-item-end item))
    ('body         (org-relay-item-body item))
    (_             (alist-get field (org-relay-item-extras item)))))

(defun org-relay-item-set-field (item field value)
  "Return a shallow copy of ITEM with FIELD set to VALUE.
When FIELD is stored in `extras', deduplicate keys and remove the key
when VALUE is nil.  Signal an error when FIELD names a reserved slot."
  (when (memq field org-relay--reserved-item-slots)
    (error "Cannot modify reserved item slot `%S' via `org-relay-item-set-field'"
           field))
  (let ((copy (org-relay-item-copy item)))
    (pcase field
      ('container-id (setf (org-relay-item-container-id copy) value))
      ('title        (setf (org-relay-item-title copy) value))
      ('status       (setf (org-relay-item-status copy) value))
      ('priority     (setf (org-relay-item-priority copy) value))
      ('tags         (setf (org-relay-item-tags copy) value))
      ('start        (setf (org-relay-item-start copy) value))
      ('due          (setf (org-relay-item-due copy) value))
      ('end          (setf (org-relay-item-end copy) value))
      ('body         (setf (org-relay-item-body copy) value))
      (_
       (let ((cleaned (cl-remove field (org-relay-item-extras copy)
                                 :key #'car :test #'eq)))
         (setf (org-relay-item-extras copy)
               (if (null value)
                   cleaned
                 (cons (cons field value) cleaned))))))
    copy))

;;; Section 3: Pure Org timestamp helpers

(defconst org-relay--single-ts-regexp
  (rx bos
      (group (in "<["))
      (group (= 4 digit)) "-" (group (= 2 digit)) "-" (group (= 2 digit))
      (opt (+ (in " \t")) alpha (* (in alpha ".")))
      (opt (+ (in " \t"))
           (group (repeat 1 2 digit)) ":" (group (= 2 digit))
           (opt "-" (group (repeat 1 2 digit)) ":" (group (= 2 digit))))
      (opt (+ (in " \t")) (group (+ (not (in ">]")))))
      (group (in ">]"))
      eos)
  "Regexp matching one active or inactive Org timestamp.")

(defconst org-relay--range-ts-regexp
  (rx bos
      (group (in "<[") (+ (not (in ">]"))) (in ">]"))
      "--"
      (group (in "<[") (+ (not (in ">]"))) (in ">]"))
      eos)
  "Regexp matching a double-bracketed Org timestamp range.")

(defun org-relay--normalize-zone (zone)
  "Normalize ZONE for `encode-time' and `format-time-string'.
Converts numeric offset strings like \"+0530\" or \"-07:00\" into
integer seconds east of UTC, since Emacs otherwise treats bare offset
strings as UTC."
  (if (and (stringp zone)
           (string-match
            "\\`\\([+-]\\)\\([0-9]\\{2\\}\\):?\\([0-9]\\{2\\}\\)\\'"
            zone))
      (let ((sign (if (string= (match-string 1 zone) "-") -1 1))
            (hours (string-to-number (match-string 2 zone)))
            (mins (string-to-number (match-string 3 zone))))
        (* sign (+ (* hours 3600) (* mins 60))))
    zone))

(defun org-relay--encode-local-time (year month day hour minute zone)
  "Encode YEAR MONTH DAY HOUR MINUTE in ZONE as UTC epoch seconds."
  (time-convert
   (encode-time (list 0 minute hour day month year nil -1 zone))
   'integer))

(defun org-relay--parse-single-org-ts (str zone)
  "Parse one bracketed Org timestamp STR using normalized ZONE.
Return `(:start TS :end TS-OR-NIL)' or nil when invalid."
  (when (and (stringp str)
             (string-match org-relay--single-ts-regexp str))
    (let ((open (match-string 1 str))
          (close (match-string 10 str)))
      (when (or (and (string= open "<") (string= close ">"))
                (and (string= open "[") (string= close "]")))
        (let ((year (string-to-number (match-string 2 str)))
              (month (string-to-number (match-string 3 str)))
              (day (string-to-number (match-string 4 str)))
              (h1-str (match-string 5 str))
              (m1-str (match-string 6 str))
              (h2-str (match-string 7 str))
              (m2-str (match-string 8 str)))
          (when (and (<= 1 month 12) (<= 1 day 31))
            (if (null h1-str)
                (list :start (cons :date (format "%04d-%02d-%02d"
                                                 year month day))
                      :end nil)
              (let ((h1 (string-to-number h1-str))
                    (m1 (string-to-number m1-str)))
                (when (and (<= 0 h1 23) (<= 0 m1 59))
                  (let ((start (cons :time
                                     (org-relay--encode-local-time
                                      year month day h1 m1 zone))))
                    (if (null h2-str)
                        (list :start start :end nil)
                      (let ((h2 (string-to-number h2-str))
                            (m2 (string-to-number m2-str)))
                        (when (and (<= 0 h2 23) (<= 0 m2 59))
                          (list :start start
                                :end (cons :time
                                           (org-relay--encode-local-time
                                            year month day h2 m2
                                            zone))))))))))))))))

(defun org-relay-parse-org-timestamp (str &optional zone)
  "Parse Org timestamp string STR using timezone ZONE into canonical form.
Return `(:start TIMESTAMP :end TIMESTAMP-OR-NIL)' or nil when STR is
nil or malformed.  Ignores repeater and warning cookies; returns
`:end nil' for single-day dates."
  (when (stringp str)
    (let ((trimmed (string-trim str))
          (norm-zone (org-relay--normalize-zone zone)))
      (if (string-match org-relay--range-ts-regexp trimmed)
          (let* ((s1 (match-string 1 trimmed))
                 (s2 (match-string 2 trimmed))
                 (part1 (org-relay--parse-single-org-ts s1 norm-zone))
                 (part2 (org-relay--parse-single-org-ts s2 norm-zone)))
            (when (and part1 part2)
              (let ((start (plist-get part1 :start))
                    (end (plist-get part2 :start)))
                (list :start start
                      :end (if (and (eq (car start) :date)
                                    (equal start end))
                               nil
                             end)))))
        (org-relay--parse-single-org-ts trimmed norm-zone)))))

(defun org-relay--extract-ts-cookies (existing-str)
  "Extract repeater and warning cookies from EXISTING-STR as a suffix.
Return a leading-space string like \" ++1w -2d\", or \"\" when none."
  (if (not (stringp existing-str))
      ""
    (let* ((trimmed (string-trim existing-str))
           (first-part (if (string-match org-relay--range-ts-regexp trimmed)
                           (match-string 1 trimmed)
                         trimmed)))
      (if (and (string-match org-relay--single-ts-regexp first-part)
               (match-string 9 first-part))
          (let* ((case-fold-search nil)
                 (cookies
                  (cl-remove-if-not
                   (lambda (tok)
                     (string-match-p
                      "\\`\\(?:\\+\\+\\|\\.\\+\\|\\+\\)[0-9]+[hdwmy]\\(?:/[0-9]+[hdwmy]\\)?\\'\\|\\`--?[0-9]+[hdwmy]\\'"
                      tok))
                   (split-string (match-string 9 first-part) "[ \t]+" t))))
            (if cookies
                (concat " " (string-join cookies " "))
              ""))
        ""))))

(defun org-relay--format-single-ts (ts cookies norm-zone &optional end-time)
  "Format canonical timestamp TS with COOKIES in NORM-ZONE.
When END-TIME is a same-day `(:time . EPOCH)', emit a compact time range."
  (pcase ts
    (`(:date . ,ymd)
     (unless (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)\\'"
                           ymd)
       (error "Invalid `:date' timestamp: %S" ts))
     ;; Midday UTC anchor ensures DST never shifts calendar weekday or date.
     (let* ((y (string-to-number (match-string 1 ymd)))
            (m (string-to-number (match-string 2 ymd)))
            (d (string-to-number (match-string 3 ymd)))
            (midday (encode-time (list 0 0 12 d m y nil -1 t)))
            (dow (format-time-string "%a" midday t)))
       (format "<%s %s%s>" ymd dow cookies)))
    (`(:time . ,epoch)
     (let ((start-part (format-time-string "%Y-%m-%d %a %H:%M" epoch norm-zone)))
       (if end-time
           (format "<%s-%s%s>"
                   start-part
                   (format-time-string "%H:%M" (cdr end-time) norm-zone)
                   cookies)
         (format "<%s%s>" start-part cookies))))
    (_ (error "Invalid canonical timestamp: %S" ts))))

(defun org-relay-format-org-timestamp (start &optional end existing-str zone)
  "Format canonical START and optional END as an active Org timestamp.
Preserves repeater and warning cookies from EXISTING-STR verbatim.
Uses timezone ZONE (default local timezone).  Return nil when START
is nil."
  (when start
    (let ((cookies (org-relay--extract-ts-cookies existing-str))
          (norm-zone (org-relay--normalize-zone zone)))
      (cond
       ((null end)
        (org-relay--format-single-ts start cookies norm-zone))
       ((and (eq (car start) :date) (eq (car end) :date))
        (if (string< (cdr start) (cdr end))
            (concat (org-relay--format-single-ts start cookies norm-zone)
                    "--"
                    (org-relay--format-single-ts end "" norm-zone))
          (org-relay--format-single-ts start cookies norm-zone)))
       ((and (eq (car start) :time) (eq (car end) :time))
        (let ((d1 (format-time-string "%Y-%m-%d" (cdr start) norm-zone))
              (d2 (format-time-string "%Y-%m-%d" (cdr end) norm-zone)))
          (if (and (string= d1 d2) (>= (cdr end) (cdr start)))
              (org-relay--format-single-ts start cookies norm-zone end)
            (concat (org-relay--format-single-ts start cookies norm-zone)
                    "--"
                    (org-relay--format-single-ts end "" norm-zone)))))
       (t
        (concat (org-relay--format-single-ts start cookies norm-zone)
                "--"
                (org-relay--format-single-ts end "" norm-zone)))))))

;;; Section 4: Container hierarchy and patch helpers

(defun org-relay-container-path (container-id ctx)
  "Return root-to-leaf name list for CONTAINER-ID in CTX, or nil.
Guards against cycles in `:parent-id' links."
  (let ((containers (plist-get ctx :containers)))
    (when (and container-id containers)
      (let ((cur container-id)
            (visited nil)
            (names nil))
        (while (and cur (not (member cur visited)))
          (let ((node (cl-find-if (lambda (c) (equal (plist-get c :id) cur))
                                  containers)))
            (if (null node)
                (setq cur nil)
              (push cur visited)
              (push (plist-get node :name) names)
              (setq cur (plist-get node :parent-id)))))
        names))))

(defun org-relay-container-by-path (path ctx)
  "Return container `:id' matching root-to-leaf PATH in CTX, or nil.
Return nil when PATH is missing or ambiguous."
  (when path
    (let* ((containers (plist-get ctx :containers))
           (matches (cl-loop for c in containers
                             for id = (plist-get c :id)
                             when (equal (org-relay-container-path id ctx) path)
                             collect id)))
      (when (= (length matches) 1)
        (car matches)))))

(defun org-relay--plist-without (plist key)
  "Return a fresh copy of PLIST with KEY omitted."
  (let ((res nil)
        (tail plist))
    (while tail
      (unless (eq (car tail) key)
        (push (car tail) res)
        (push (cadr tail) res))
      (setq tail (cddr tail)))
    (nreverse res)))

(defun org-relay-patch-set-props (patch entry props-alist)
  "Merge PROPS-ALIST into a fresh copy of PATCH's `:properties' for ENTRY.
Accepts nil PATCH and nil ENTRY (`:import').  Uppercases keys,
overrides prior keys in PATCH, omits nil values on `:import', omits
entries already matching ENTRY, never injects an empty `:properties'
key, and ignores `ID', `RELAY_REF', and `RELAY_BASE'."
  (let ((merged (mapcar (lambda (cell)
                          (cons (upcase (car cell)) (cdr cell)))
                        (plist-get patch :properties))))
    (dolist (cell props-alist)
      (let ((key (upcase (car cell)))
            (val (cdr cell)))
        (unless (member key org-relay--reserved-org-props)
          (setq merged (cl-remove key merged :key #'car :test #'equal))
          (cond
           ((null entry)
            (when val
              (setq merged (append merged (list (cons key val))))))
           ((not (equal val (org-relay-entry-prop entry key)))
            (setq merged (append merged (list (cons key val)))))))))
    (let ((base (org-relay--plist-without patch :properties)))
      (if merged
          (append base (list :properties merged))
        base))))

;;; Section 5: Wire formats, normalization, and canonical hashing

(defun org-relay--sanitize-tag (tag)
  "Sanitize TAG to valid Org tag syntax, returning a string or nil.
Replaces characters outside `[[:alnum:]_@#%]' with `_'."
  (when (and (stringp tag) (not (string-empty-p tag)))
    (let ((clean (replace-regexp-in-string "[^[:alnum:]_@#%]" "_" tag)))
      (unless (string-empty-p clean)
        clean))))

(defun org-relay--parse-todo-keywords (&optional keywords)
  "Parse Org `org-todo-keywords' KEYWORDS into `(ACTIVE . DONE)' string lists.
Uses `(bound-and-true-p org-todo-keywords)' when KEYWORDS is nil, and
defaults to `((\"TODO\") . (\"DONE\"))' when unbound."
  (let ((raw (or keywords (bound-and-true-p org-todo-keywords)))
        (active nil)
        (done nil))
    (if (null raw)
        (cons '("TODO") '("DONE"))
      (dolist (seq raw)
        (let* ((items (if (symbolp (car seq)) (cdr seq) seq))
               (bar (member "|" items))
               (act-raw (if bar
                            (cl-subseq items 0 (- (length items) (length bar)))
                          (butlast items)))
               (done-raw (if bar
                             (cdr bar)
                           (last items))))
          (dolist (kw act-raw)
            (when (stringp kw)
              (push (if (string-match "\\`\\([^(]+\\)(" kw)
                        (match-string 1 kw)
                      kw)
                    active)))
          (dolist (kw done-raw)
            (when (stringp kw)
              (push (if (string-match "\\`\\([^(]+\\)(" kw)
                        (match-string 1 kw)
                      kw)
                    done)))))
      (cons (delete-dups (nreverse active))
            (delete-dups (nreverse done))))))

(defun org-relay--parse-ref (str)
  "Parse `:RELAY_REF:' string STR into `(SOURCE-SYM . REMOTE-ID)' or nil.
Splits on the first `/' only so composite remote IDs remain intact."
  (when (stringp str)
    (when-let* ((slash (string-search "/" str)))
      (let ((src (substring str 0 slash))
            (rid (substring str (1+ slash))))
        (when (and (not (string-empty-p src))
                   (not (string-match-p "[[:space:]]" src))
                   (not (string-empty-p rid)))
          (cons (intern src) rid))))))

(defun org-relay--format-ref (source-name remote-id)
  "Format SOURCE-NAME and REMOTE-ID into a `:RELAY_REF:' string."
  (format "%s/%s" (symbol-name source-name) remote-id))

(defun org-relay--parse-baseline (str)
  "Parse `:RELAY_BASE:' string STR into a baseline alist, nil, or `:malformed'.
Returns nil when STR is nil or blank, `:malformed' on invalid syntax
or duplicate field keys, or an alist of `(FIELD . HASH-OR-PAIR)'."
  (cond
   ((or (null str) (and (stringp str) (string-blank-p str)))
    nil)
   ((not (stringp str))
    :malformed)
   (t
    (let ((case-fold-search nil)
          (tokens (split-string str "[ \t\n\r]+" t))
          (alist nil)
          (bad nil))
      (dolist (tok tokens)
        (unless bad
          (if (string-match
               "\\`\\([^[:space:]=/]+\\)=\\([0-9a-f]\\{8\\}\\)\\(?:/\\([0-9a-f]\\{8\\}\\)\\)?\\'"
               tok)
              (let ((field (intern (match-string 1 tok)))
                    (h1 (match-string 2 tok))
                    (h2 (match-string 3 tok)))
                (if (assq field alist)
                    (setq bad t)
                  (push (cons field (if h2 (cons h1 h2) h1)) alist)))
            (setq bad t))))
      (if bad :malformed (nreverse alist))))))

(defun org-relay--format-baseline (baseline)
  "Format BASELINE alist into a single-line `:RELAY_BASE:' string."
  (mapconcat
   (lambda (cell)
     (let ((field (car cell))
           (val (cdr cell)))
       (if (consp val)
           (format "%s=%s/%s" (symbol-name field) (car val) (cdr val))
         (format "%s=%s" (symbol-name field) val))))
   baseline
   " "))

(defun org-relay--narrow-status (status supported)
  "Narrow canonical STATUS against backend's SUPPORTED status domain.
Follows `:in-progress' -> `:open' and `:declined' -> `:cancelled' ->
`:done'.  Returns STATUS unchanged when SUPPORTED is `:any', or nil
when SUPPORTED is nil or no ancestor is supported."
  (cond
   ((null status) nil)
   ((eq supported :any) status)
   ((null supported) nil)
   ((listp supported)
    (let ((cur status)
          (result nil))
      (while (and cur (null result))
        (if (member cur supported)
            (setq result cur)
          (setq cur (pcase cur
                      (:in-progress :open)
                      (:declined :cancelled)
                      (:cancelled :done)
                      (_ nil)))))
      result))
   (t nil)))

(defun org-relay--alist-p (obj)
  "Return non-nil when OBJ is a non-empty proper alist with atomic keys."
  (and (consp obj)
       (proper-list-p obj)
       (cl-every (lambda (el)
                   (and (consp el)
                        (or (symbolp (car el))
                            (stringp (car el))
                            (numberp (car el)))))
                 obj)))

(defun org-relay--canonicalize-obj (obj)
  "Recursively strip text properties, truncate `:time', and sort alists in OBJ."
  (cond
   ((stringp obj)
    (substring-no-properties obj))
   ((and (consp obj) (eq (car obj) :time) (numberp (cdr obj)))
    (cons :time (floor (cdr obj) 60)))
   ((and (consp obj) (eq (car obj) :date) (stringp (cdr obj)))
    (cons :date (substring-no-properties (cdr obj))))
   ((org-relay--alist-p obj)
    (let ((norm (mapcar (lambda (cell)
                          (cons (org-relay--canonicalize-obj (car cell))
                                (org-relay--canonicalize-obj (cdr cell))))
                        obj)))
      (sort norm (lambda (a b)
                   (let ((print-length nil)
                         (print-level nil)
                         (print-circle nil))
                     (string< (format "%S" (car a))
                              (format "%S" (car b))))))))
   ((consp obj)
    (cons (org-relay--canonicalize-obj (car obj))
          (org-relay--canonicalize-obj (cdr obj))))
   ((vectorp obj)
    (vconcat (mapcar #'org-relay--canonicalize-obj obj)))
   (t obj)))

(defun org-relay--normalize-body (body)
  "Normalize BODY string for canonical hashing, returning string or nil."
  (when (stringp body)
    (let* ((plain (substring-no-properties body))
           (lf (replace-regexp-in-string "\r\n?" "\n" plain)))
      (unless (string-blank-p lf)
        (replace-regexp-in-string "\\(?:\n[ \t]*\\)+\\'" "" lf)))))

(defun org-relay--normalize-field-value (field value supported-statuses)
  "Normalize FIELD VALUE for hashing under SUPPORTED-STATUSES."
  (pcase field
    ('status
     (org-relay--narrow-status (org-relay--canonicalize-obj value)
                               supported-statuses))
    ('tags
     (when value
       (sort (delete-dups
              (mapcar (lambda (tag) (substring-no-properties tag)) value))
             #'string<)))
    ('body
     (org-relay--normalize-body value))
    (_
     (org-relay--canonicalize-obj value))))

(defun org-relay--hash-field (field value &optional supported-statuses)
  "Compute 8-character lowercase hex SHA-256 hash of FIELD VALUE.
Applies field-specific canonicalization under SUPPORTED-STATUSES."
  (let ((norm (org-relay--normalize-field-value field value supported-statuses))
        (print-length nil)
        (print-level nil)
        (print-circle nil)
        (print-escape-newlines t)
        (print-escape-nonascii nil)
        (print-quoted nil))
    (substring (secure-hash 'sha256 (format "%S" norm)) 0 8)))

(defun org-relay--base-local-hash (base-val)
  "Extract the local hash from baseline entry value BASE-VAL."
  (if (consp base-val) (car base-val) base-val))

(defun org-relay--base-remote-hash (base-val)
  "Extract the remote hash from baseline entry value BASE-VAL."
  (if (consp base-val) (cdr base-val) base-val))

(defun org-relay--compute-baseline
    (local-item remote-item owned-fields supported-statuses
                &optional prior-baseline preserved-fields)
  "Compute a baseline alist across OWNED-FIELDS for LOCAL-ITEM and REMOTE-ITEM.
Hashes values under SUPPORTED-STATUSES, storing `(LOCAL . REMOTE)'
pairs when lossy representations diverge.  Fields in PRESERVED-FIELDS
keep their prior value from PRIOR-BASELINE when present."
  (mapcar
   (lambda (field)
     (let ((prior (and (memq field preserved-fields)
                       (assq field prior-baseline))))
       (if prior
           (cons field (cdr prior))
         (let* ((lh (org-relay--hash-field
                     field (org-relay-item-field local-item field)
                     supported-statuses))
                (rh (if remote-item
                        (org-relay--hash-field
                         field (org-relay-item-field remote-item field)
                         supported-statuses)
                      lh)))
           (cons field (if (equal lh rh) lh (cons lh rh)))))))
   owned-fields))

;;; Section 6: Default mappers and Stage 1/4 pure seams

(defun org-relay-default-entry->item (entry ctx)
  "Convert Org ENTRY into an `org-relay-item' using `:map' in CTX.
Checks `:todo-read' before falling back to parsed global
`org-todo-keywords' so it works outside `org-mode' buffers."
  (let* ((source (plist-get ctx :source))
         (map (org-relay-source-map source))
         (owned (org-relay--effective-owned-fields source))
         (source-name (org-relay-source-name source))
         (prio-has (plist-member map :priority))
         (prio-map (plist-get map :priority))
         (todo-read (plist-get map :todo-read))
         (ignored-tags (if (plist-member map :ignored-tags)
                           (plist-get map :ignored-tags)
                         org-relay--default-ignored-tags))
         (prop-map (plist-get map :properties))
         (parsed-ref (org-relay--parse-ref
                      (org-relay-entry-prop entry "RELAY_REF")))
         (remote-id (when (and parsed-ref (eq (car parsed-ref) source-name))
                      (cdr parsed-ref)))
         (raw-todo (org-relay-entry-todo entry))
         (todo-cell (assoc raw-todo todo-read))
         (status (cond
                  (todo-cell (cdr todo-cell))
                  ((null raw-todo) nil)
                  (t
                   (let ((kws (org-relay--parse-todo-keywords)))
                     (cond
                      ((member raw-todo (cdr kws)) :done)
                      ((member raw-todo (car kws)) :open)
                      (t nil))))))
         (raw-prio (org-relay-entry-priority entry))
         (priority (cond
                    ((null raw-prio) nil)
                    (prio-has (car (rassoc raw-prio prio-map)))
                    (t raw-prio)))
         (tags (cl-remove-if (lambda (tag) (member tag ignored-tags))
                             (org-relay-entry-tags entry)))
         (sched (org-relay-parse-org-timestamp
                 (org-relay-entry-scheduled entry)))
         (dead (org-relay-parse-org-timestamp
                (org-relay-entry-deadline entry)))
         (item (org-relay-item-create
                :remote-id remote-id
                :title (org-relay-entry-title entry)
                :status status
                :priority priority
                :tags tags
                :start (plist-get sched :start)
                :end (when (memq 'end owned) (plist-get sched :end))
                :due (plist-get dead :start)
                :body (org-relay-entry-body entry))))
    (dolist (cell prop-map)
      (let* ((field (car cell))
             (prop (cdr cell))
             (raw (org-relay-entry-prop entry prop))
             (val (when (and (stringp raw) (not (string-blank-p raw))) raw)))
        (setq item (org-relay-item-set-field item field val))))
    item))

(defun org-relay--map-status-to-todo (status todo-write)
  "Map canonical STATUS to an Org TODO string or nil via TODO-WRITE."
  (let ((direct (assoc status todo-write)))
    (cond
     (direct (cdr direct))
     ((null status) nil)
     (t
      (let ((narrowed (org-relay--narrow-status status
                                                (mapcar #'car todo-write))))
        (when narrowed
          (cdr (assoc narrowed todo-write))))))))

(defun org-relay-default-item->patch (item entry fields ctx)
  "Build an `org-patch' for FIELDS of ITEM against ENTRY using CTX.
Return nil immediately when FIELDS is nil.  Preserves ignored local
tags and timestamp repeaters from ENTRY, emits explicit `:todo nil'
when `:todo-write' maps to nil, and invokes `:body-to-org' only when
`body' is in FIELDS and non-nil."
  (when fields
    (let* ((source (plist-get ctx :source))
           (map (org-relay-source-map source))
           (owned (org-relay--effective-owned-fields source))
           (prio-has (plist-member map :priority))
           (prio-map (plist-get map :priority))
           (todo-write (if (plist-member map :todo-write)
                           (plist-get map :todo-write)
                         org-relay--default-todo-write))
           (ignored-tags (if (plist-member map :ignored-tags)
                             (plist-get map :ignored-tags)
                           org-relay--default-ignored-tags))
           (prop-map (plist-get map :properties))
           (body-to-org (plist-get map :body-to-org))
           (patch nil)
           (props-alist nil))
      (when (memq 'title fields)
        (setq patch (plist-put patch :title (org-relay-item-title item))))
      (when (memq 'status fields)
        (setq patch (plist-put patch :todo
                               (org-relay--map-status-to-todo
                                (org-relay-item-status item) todo-write))))
      (when (memq 'priority fields)
        (let* ((raw-prio (org-relay-item-priority item))
               (org-prio (cond
                          ((null raw-prio) nil)
                          (prio-has (cdr (assoc raw-prio prio-map)))
                          (t raw-prio))))
          (setq patch (plist-put patch :priority org-prio))))
      (when (memq 'tags fields)
        (let* ((remote-tags (delq nil (mapcar #'org-relay--sanitize-tag
                                              (org-relay-item-tags item))))
               (local-ignored (when entry
                                (cl-remove-if-not
                                 (lambda (tag) (member tag ignored-tags))
                                 (org-relay-entry-tags entry))))
               (combined (delete-dups (append remote-tags local-ignored))))
          (setq patch (plist-put patch :tags combined))))
      (when (or (memq 'start fields) (memq 'end fields))
        (let ((end-val (when (or (memq 'end owned) (memq 'end fields))
                         (org-relay-item-end item)))
              (existing (when entry (org-relay-entry-scheduled entry))))
          (setq patch (plist-put patch :scheduled
                                 (org-relay-format-org-timestamp
                                  (org-relay-item-start item)
                                  end-val
                                  existing)))))
      (when (memq 'due fields)
        (let ((existing (when entry (org-relay-entry-deadline entry))))
          (setq patch (plist-put patch :deadline
                                 (org-relay-format-org-timestamp
                                  (org-relay-item-due item)
                                  nil
                                  existing)))))
      (when (memq 'body fields)
        (let* ((raw-body (org-relay-item-body item))
               (org-body (if (and raw-body body-to-org)
                             (funcall body-to-org raw-body)
                           raw-body)))
          (setq patch (plist-put patch :body org-body))))
      (dolist (cell prop-map)
        (when (memq (car cell) fields)
          (push (cons (cdr cell) (org-relay-item-field item (car cell)))
                props-alist)))
      (when props-alist
        (setq patch (org-relay-patch-set-props
                     patch entry (nreverse props-alist))))
      patch)))

(defun org-relay-default-import-filter (item _ctx)
  "Return non-nil when remote ITEM should be imported.
Skips items with terminal status (`:done', `:cancelled', `:declined'),
while importing open, custom, and nil (non-TODO) statuses."
  (not (memq (org-relay-item-status item) org-relay--terminal-statuses)))

(defun org-relay--overlay-item (local-item remote-item fields ctx)
  "Build outbound item by overlaying FIELDS from LOCAL-ITEM onto REMOTE-ITEM.
Narrows `status' against CTX's backend and applies `:body-to-remote'
only when `body' is in FIELDS and non-nil.  When REMOTE-ITEM is nil
\(create/export), copies LOCAL-ITEM as the base."
  (let* ((source (plist-get ctx :source))
         (backend (org-relay-source-backend source))
         (supported (org-relay-backend-supported-statuses backend))
         (body-to-remote (plist-get (org-relay-source-map source)
                                    :body-to-remote))
         (out (if remote-item
                  (org-relay-item-copy remote-item)
                (org-relay-item-copy local-item))))
    (dolist (field fields)
      (let ((val (org-relay-item-field local-item field)))
        (when (eq field 'status)
          (setq val (org-relay--narrow-status val supported)))
        (when (and (eq field 'body) val body-to-remote)
          (setq val (funcall body-to-remote val)))
        (setq out (org-relay-item-set-field out field val))))
    out))

(defun org-relay--local-dirty-p (local-item baseline owned-fields supported)
  "Return non-nil when LOCAL-ITEM differs from BASELINE on any owned field.
Returns t when BASELINE is nil or omits any field in OWNED-FIELDS.
Hashes values under SUPPORTED."
  (or (null baseline)
      (cl-some
       (lambda (field)
         (let ((cell (assq field baseline)))
           (or (null cell)
               (not (equal (org-relay--hash-field
                            field (org-relay-item-field local-item field)
                            supported)
                           (org-relay--base-local-hash (cdr cell)))))))
       owned-fields)))

(defun org-relay--entry-frozen-p
    (entry local-item baseline owned-fields supported)
  "Return non-nil when ENTRY qualifies for archive freezing.
Requires ENTRY to be archived, BASELINE to be present, LOCAL-ITEM to
have zero dirty fields across OWNED-FIELDS under SUPPORTED, and (when
`status' is owned) a terminal narrowed status."
  (and (org-relay-entry-archived-p entry)
       (not (null baseline))
       (not (org-relay--local-dirty-p local-item baseline
                                      owned-fields supported))
       (or (not (memq 'status owned-fields))
           (memq (org-relay--narrow-status
                  (org-relay-item-status local-item) supported)
                 org-relay--terminal-statuses))))

(defun org-relay--entry-needs-get-p (entry pull-kind ctx)
  "Return non-nil when missing linked ENTRY needs `get' under PULL-KIND and CTX."
  (let* ((source (plist-get ctx :source))
         (backend (org-relay-source-backend source)))
    (cond
     ((eq pull-kind :full) nil)
     ((and (eq pull-kind :delta) (org-relay-backend-read-only-p backend)) nil)
     (t
      (let* ((ref (org-relay--parse-ref
                   (org-relay-entry-prop entry "RELAY_REF")))
             (id (org-relay-entry-prop entry "ID"))
             (baseline (org-relay--parse-baseline
                        (org-relay-entry-prop entry "RELAY_BASE")))
             (entry-filter (org-relay-source-entry-filter source)))
        (when (and ref
                   (eq (car ref) (org-relay-source-name source))
                   id (not (string-blank-p id))
                   (not (eq baseline :malformed))
                   (or (null entry-filter) (funcall entry-filter entry ctx)))
          (let* ((owned (org-relay--effective-owned-fields source))
                 (supported (org-relay-backend-supported-statuses backend))
                 (entry->item (or (org-relay-source-entry->item source)
                                  #'org-relay-default-entry->item))
                 (local-item (funcall entry->item entry ctx))
                 (dirty-p (org-relay--local-dirty-p local-item baseline
                                                    owned supported)))
            (unless (org-relay--entry-frozen-p entry local-item baseline
                                               owned supported)
              (pcase pull-kind
                (:delta dirty-p)
                (:partial
                 (or dirty-p
                     (not (memq 'status owned))
                     (not (memq (org-relay--narrow-status
                                 (org-relay-item-status local-item) supported)
                                org-relay--terminal-statuses))))
                (_ nil))))))))))

;;; Section 7: Pure 3-way sync planner

(defun org-relay--field-read-only-p (field ro-spec)
  "Return non-nil when FIELD is read-only under RO-SPEC."
  (or (eq ro-spec :all)
      (and (listp ro-spec) (memq field ro-spec))))

(defun org-relay--resolve-conflict (policy field local-val remote-val ctx)
  "Resolve conflict on FIELD between LOCAL-VAL and REMOTE-VAL via POLICY and CTX.
Return `:local', `:remote', or `:error'."
  (cond
   ((eq policy :prefer-local) :local)
   ((eq policy :prefer-remote) :remote)
   ((eq policy :error) :error)
   ((functionp policy)
    (let ((res (funcall policy field local-val remote-val ctx)))
      (if (memq res '(:local :remote :error)) res :error)))
   (t :error)))

(defun org-relay--make-integrity-error (entry reason &rest detail)
  "Construct an `:error' `org-relay-op' for ENTRY with REASON and DETAIL."
  (org-relay-op-create
   :kind :error
   :entry entry
   :error (append (list :reason reason
                        :file (org-relay-entry-file entry)
                        :title (org-relay-entry-title entry)
                        :id (org-relay-entry-prop entry "ID"))
                  detail)))

(defun org-relay--plan-linked-pair
    (entry remote-id baseline remote-item deleted-p pull-kind ctx)
  "Plan one valid linked ENTRY with REMOTE-ID and BASELINE.
REMOTE-ITEM is the matching remote item or nil; DELETED-P is non-nil
when REMOTE-ID is in `:deleted-ids'.  PULL-KIND and CTX control pull
semantics, policies, and mappers."
  (let* ((source (plist-get ctx :source))
         (backend (org-relay-source-backend source))
         (owned (org-relay--effective-owned-fields source))
         (supported (org-relay-backend-supported-statuses backend))
         (backend-ro-p (org-relay-backend-read-only-p backend))
         (policy (org-relay--effective-conflict-policy source))
         (entry-filter (org-relay-source-entry-filter source))
         (entry->item (or (org-relay-source-entry->item source)
                          #'org-relay-default-entry->item))
         (item->patch (or (org-relay-source-item->patch source)
                          #'org-relay-default-item->patch)))
    (if (and entry-filter (not (funcall entry-filter entry ctx)))
        (org-relay-op-create :kind :noop :entry entry)
      (let ((local-item (funcall entry->item entry ctx)))
        (cond
         ;; Archive freezing preempts :remote-deleted and remote edits.
         ((org-relay--entry-frozen-p entry local-item baseline owned supported)
          (org-relay-op-create :kind :noop
                               :entry entry
                               :local-item local-item))
         ;; Remote deletion or absence under :full/:partial/:delta.
         ((or deleted-p (null remote-item))
          (if (or deleted-p (eq pull-kind :full))
              (org-relay-op-create :kind :remote-deleted
                                   :entry entry
                                   :local-item local-item)
            (org-relay-op-create :kind :noop
                                 :entry entry
                                 :local-item local-item)))
         ;; Both local and remote are present: 3-way field diff.
         (t
          (let ((ro-spec (if backend-ro-p
                             :all
                           (org-relay-item-read-only-fields remote-item)))
                (push-fields nil)
                (pull-fields nil)
                (conflicts nil)
                (warnings nil)
                (needs-baseline-refresh (null baseline)))
            (dolist (field owned)
              (let* ((lval (org-relay-item-field local-item field))
                     (rval (org-relay-item-field remote-item field))
                     (lh (org-relay--hash-field field lval supported))
                     (rh (org-relay--hash-field field rval supported))
                     (base-cell (assq field baseline))
                     (ro-p (org-relay--field-read-only-p field ro-spec)))
                (if (null base-cell)
                    (progn
                      (setq needs-baseline-refresh t)
                      (unless (equal lh rh)
                        (let ((choice (org-relay--resolve-conflict
                                       policy field lval rval ctx)))
                          (cond
                           ((eq choice :remote)
                            (push field pull-fields))
                           ((and (eq choice :local) (not ro-p))
                            (push field push-fields))
                           (t
                            (push (list field lval rval) conflicts))))))
                  (let* ((base-val (cdr base-cell))
                         (local-changed
                          (not (equal lh (org-relay--base-local-hash base-val))))
                         (remote-changed
                          (not (equal rh (org-relay--base-remote-hash base-val))))
                         (sides-same (equal lh rh)))
                    (cond
                     ;; Row 1: unchanged on both sides.
                     ((and (not local-changed) (not remote-changed))
                      nil)
                     ;; Row 2: identical edit on both sides -> baseline refresh.
                     ((and local-changed remote-changed sides-same)
                      (setq needs-baseline-refresh t))
                     ;; Row 3: remote-only edit -> pull.
                     ((and (not local-changed) remote-changed)
                      (push field pull-fields))
                     ;; Row 4: local-only edit -> push unless read-only.
                     ((and local-changed (not remote-changed))
                      (if ro-p
                          (push (format
                                 "Skipped local edit to read-only field `%s' on %s"
                                 field remote-id)
                                warnings)
                        (push field push-fields)))
                     ;; Row 5: both sides changed differently -> conflict policy.
                     (t
                      (let ((choice (org-relay--resolve-conflict
                                     policy field lval rval ctx)))
                        (cond
                         ((eq choice :remote)
                          (push field pull-fields))
                         ((and (eq choice :local) (not ro-p))
                          (push field push-fields))
                         (t
                          (push (list field lval rval) conflicts))))))))))
            (setq push-fields (nreverse push-fields)
                  pull-fields (nreverse pull-fields)
                  conflicts (nreverse conflicts)
                  warnings (nreverse warnings))
            (cond
             (conflicts
              (org-relay-op-create :kind :conflict
                                   :entry entry
                                   :local-item local-item
                                   :remote-item remote-item
                                   :push-fields push-fields
                                   :pull-fields pull-fields
                                   :conflicts conflicts
                                   :warnings warnings))
             ((or push-fields pull-fields needs-baseline-refresh)
              (org-relay-op-create :kind :update
                                   :entry entry
                                   :local-item local-item
                                   :remote-item remote-item
                                   :push-fields push-fields
                                   :pull-fields pull-fields
                                   :warnings warnings))
             (t
              (let ((derived (unless (org-relay-entry-archived-p entry)
                               (funcall item->patch remote-item entry nil ctx))))
                (if derived
                    (org-relay-op-create :kind :update
                                         :entry entry
                                         :local-item local-item
                                         :remote-item remote-item
                                         :org-patch derived
                                         :warnings warnings)
                  (org-relay-op-create :kind :noop
                                       :entry entry
                                       :local-item local-item
                                       :remote-item remote-item
                                       :warnings warnings))))))))))))

(defun org-relay-plan-sync (entries remote-items deleted-ids ctx
                                    &optional pull-kind)
  "Plan sync operations for ENTRIES, REMOTE-ITEMS, and DELETED-IDS under CTX.
PULL-KIND is `:full' (default), `:partial', or `:delta'.  Returns a
list of `org-relay-op' structs without performing any I/O."
  (let* ((source (plist-get ctx :source))
         (source-name (org-relay-source-name source))
         (entry-filter (org-relay-source-entry-filter source))
         (import-filter (or (org-relay-source-import-filter source)
                            #'org-relay-default-import-filter))
         (entry->item (or (org-relay-source-entry->item source)
                          #'org-relay-default-entry->item))
         (eff-pull-kind (or pull-kind :full))
         (remote-by-id (make-hash-table :test #'equal))
         (deleted-set (make-hash-table :test #'equal))
         (seen-remote-ids (make-hash-table :test #'equal))
         (ref-counts (make-hash-table :test #'equal))
         (id-counts (make-hash-table :test #'equal))
         (relevant nil)
         (ops nil))
    ;; Index remote items and deleted IDs.
    (dolist (ritem remote-items)
      (when-let* ((rid (org-relay-item-remote-id ritem)))
        (puthash rid ritem remote-by-id)))
    (dolist (did deleted-ids)
      (puthash did t deleted-set))
    ;; Pass 1: filter out foreign sources and count :RELAY_REF: / :ID:.
    (dolist (entry entries)
      (let ((ref-str (org-relay-entry-prop entry "RELAY_REF"))
            (id (org-relay-entry-prop entry "ID")))
        (if (null ref-str)
            (progn
              (when (and id (not (string-blank-p id)))
                (puthash id (1+ (gethash id id-counts 0)) id-counts))
              (push (list :unlinked entry id) relevant))
          (let ((parsed (org-relay--parse-ref ref-str)))
            (cond
             ((null parsed)
              (when (and id (not (string-blank-p id)))
                (puthash id (1+ (gethash id id-counts 0)) id-counts))
              (push (list :malformed-ref entry ref-str) relevant))
             ((not (eq (car parsed) source-name))
              ;; Foreign-source heading: ignore completely.
              nil)
             (t
              (let ((rid (cdr parsed)))
                (puthash rid t seen-remote-ids)
                (puthash rid (1+ (gethash rid ref-counts 0)) ref-counts)
                (when (and id (not (string-blank-p id)))
                  (puthash id (1+ (gethash id id-counts 0)) id-counts))
                (push (list :linked entry ref-str rid id) relevant))))))))
    ;; Pass 2: validate integrity and plan each relevant local entry.
    (dolist (rec (nreverse relevant))
      (pcase rec
        (`(:malformed-ref ,entry ,ref-str)
         (push (org-relay--make-integrity-error
                entry :malformed-ref :ref ref-str)
               ops))
        (`(:unlinked ,entry ,id)
         (cond
          ((and id (not (string-blank-p id)) (> (gethash id id-counts 0) 1))
           (push (org-relay--make-integrity-error entry :duplicate-id) ops))
          ((and entry-filter (not (funcall entry-filter entry ctx)))
           (push (org-relay-op-create :kind :noop :entry entry) ops))
          (t
           (push (org-relay-op-create :kind :export
                                      :entry entry
                                      :local-item (funcall entry->item entry ctx))
                 ops))))
        (`(:linked ,entry ,ref-str ,rid ,id)
         (let* ((base-str (org-relay-entry-prop entry "RELAY_BASE"))
                (baseline (org-relay--parse-baseline base-str)))
           (cond
            ((> (gethash rid ref-counts 0) 1)
             (push (org-relay--make-integrity-error
                    entry :duplicate-ref :ref ref-str)
                   ops))
            ((or (null id) (string-blank-p id))
             (push (org-relay--make-integrity-error
                    entry :missing-id :ref ref-str)
                   ops))
            ((> (gethash id id-counts 0) 1)
             (push (org-relay--make-integrity-error
                    entry :duplicate-id :ref ref-str)
                   ops))
            ((eq baseline :malformed)
             (push (org-relay--make-integrity-error
                    entry :malformed-base :ref ref-str :base base-str)
                   ops))
            (t
             (let ((deleted-p (gethash rid deleted-set))
                   (remote-item (gethash rid remote-by-id)))
               (push (org-relay--plan-linked-pair
                      entry rid baseline
                      (unless deleted-p remote-item)
                      deleted-p eff-pull-kind ctx)
                     ops))))))))
    ;; Pass 3: plan imports for unlinked remote items passing :import-filter.
    (dolist (ritem remote-items)
      (let ((rid (org-relay-item-remote-id ritem)))
        (when (and rid
                   (not (gethash rid seen-remote-ids))
                   (not (gethash rid deleted-set)))
          (puthash rid t seen-remote-ids)
          (when (funcall import-filter ritem ctx)
            (push (org-relay-op-create :kind :import :remote-item ritem)
                  ops)))))
    (nreverse ops)))

(provide 'org-relay-model)

;;; org-relay-model.el ends here
