;;; org-relay-org.el --- Org adapter and file locator for org-relay -*- lexical-binding: t; -*-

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

;; Org-mode buffer reader, non-interactive heading patcher, target heading
;; inserter, remote-delete executor, buffer lifecycle helpers, and the
;; zero-dependency file locator (`org-relay-locator-files') for `org-relay'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-element)
(require 'org-id)
(require 'org-relay-backend)
(require 'org-relay-model)

(defvar org-archive-subtree-save-file-p)

(defvar org-relay--in-sync nil
  "Non-nil while `org-relay' is writing buffers, saving, or running hooks.
Used to block re-entrant live syncs and suppress `org-trigger-hook' loops.")

(defun org-relay--canonical-path (path)
  "Return canonical expanded path for PATH, resolving existing symlinks."
  (when (and (stringp path) (not (string-empty-p path)))
    (let ((exp (expand-file-name path)))
      (cond
       ((file-exists-p exp)
        (file-truename exp))
       ((when-let* ((dir (file-name-directory exp)))
          (file-exists-p dir))
        (expand-file-name (file-name-nondirectory exp)
                          (file-truename (file-name-directory exp))))
       (t exp)))))

(defconst org-relay-org--planning-ts-re
  (rx (group-n 2
        (or (seq "<" (+ (not (in ">\n"))) ">"
                 (opt "--<" (+ (not (in ">\n"))) ">"))
            (seq "[" (+ (not (in "]\n"))) "]"
                 (opt "--[" (+ (not (in "]\n"))) "]")))))
  "Regexp matching one single or ranged Org timestamp on a planning line.")

;;; Section 1: Pure Org formatting and syntax helpers

(defun org-relay-org--format-priority (prio)
  "Format integer priority PRIO as an Org cookie like \"[#2]\" or \"[#A]\"."
  (cond
   ((and (integerp prio) (<= 0 prio 64))
    (format "[#%d]" prio))
   ((and (integerp prio) (<= ?A prio ?Z))
    (format "[#%c]" prio))
   (t
    (signal 'org-relay-item-error
            (list (format "Invalid Org priority value: %S" prio)
                  :reason :invalid-priority
                  :priority prio)))))

(defun org-relay-org--sanitize-title (title)
  "Sanitize headline TITLE by stripping CR and LF characters."
  (if (stringp title)
      (string-trim (replace-regexp-in-string "[\r\n]+" " " title))
    ""))

(defun org-relay-org--escape-body (body)
  "Normalize line endings in BODY and escape headline-like lines."
  (let ((lf (replace-regexp-in-string "\r\n?" "\n" body)))
    (replace-regexp-in-string "^\\(\\*+\\(?:[ \t]\\|$\\)\\)" ",\\1" lf)))

(defun org-relay-org--validate-patch (patch)
  "Validate PATCH before mutating an Org buffer.
Signals `org-relay-item-error' when `:priority' is invalid or any
non-reserved property value in `:properties' contains a newline or
carriage return."
  (when-let* ((prio (plist-get patch :priority)))
    (org-relay-org--format-priority prio))
  (when (plist-member patch :properties)
    (dolist (cell (plist-get patch :properties))
      (let ((key (upcase (car cell)))
            (val (cdr cell)))
        (unless (member key org-relay--reserved-org-props)
          (when (and (stringp val) (string-match-p "[\r\n]" val))
            (signal 'org-relay-item-error
                    (list (format "Org property `%s' value contains newline" key)
                          :reason :multiline-property
                          :property key
                          :value val))))))))

(defun org-relay-org--sync-conflict-file-p (path)
  "Return non-nil when PATH is a Syncthing conflict file path."
  (and (stringp path)
       (not (null (string-match-p "\\.sync-conflict-"
                                  (file-name-nondirectory path))))))

(defun org-relay-org--done-keyword-p (kw)
  "Return non-nil when TODO keyword KW is a done state in the current buffer."
  (and (stringp kw)
       (not (null (member kw (or org-done-keywords
                                 (cdr (org-relay--parse-todo-keywords))))))))

;;; Section 2: Org heading reader

(defun org-relay-org--body-bounds-at-point ()
  "Return `(BEG . END)' bounds of the current heading's body text.
BEG lies immediately after the headline, optional planning line, and
any leading drawers (`:PROPERTIES:', `:LOGBOOK:', custom drawers).
END lies at the start of the next heading or `point-max'."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion
                 (outline-next-heading)
                 (point)))
          (case-fold-search t))
      (forward-line 1)
      (when (and (< (point) end)
                 (looking-at-p org-planning-line-re))
        (forward-line 1))
      (let ((continue t))
        (while (and continue (< (point) end))
          (let ((drawer-start
                 (save-excursion
                   (while (and (< (point) end)
                               (looking-at-p "^[ \t]*$"))
                     (forward-line 1))
                   (when (and (< (point) end)
                              (looking-at-p "^[ \t]*:[[:alnum:]_-]+:[ \t]*$")
                              (not (looking-at-p "^[ \t]*:END:[ \t]*$")))
                     (point)))))
            (if (null drawer-start)
                (setq continue nil)
              (let ((drawer-end
                     (save-excursion
                       (goto-char drawer-start)
                       (forward-line 1)
                       (when (re-search-forward "^[ \t]*:END:[ \t]*$" end t)
                         (forward-line 1)
                         (point)))))
                (if drawer-end
                    (goto-char drawer-end)
                  (setq continue nil)))))))
      (cons (point) end))))

(defun org-relay-org--local-properties-at-point ()
  "Return local `:PROPERTIES:' alist at current heading with uppercase keys.
Omits Org's synthetic/inherited `CATEGORY' property unless `:CATEGORY:'
actually appears in the heading's own property drawer."
  (let ((range (org-get-property-block (point) nil)))
    (when range
      (let* ((has-local-cat
              (save-excursion
                (goto-char (car range))
                (let ((case-fold-search t))
                  (re-search-forward "^[ \t]*:CATEGORY\\+?:" (cdr range) t))))
             (org-use-property-inheritance nil)
             (raw (org-entry-properties nil 'standard))
             (props nil))
        (dolist (cell raw)
          (let ((k (upcase (substring-no-properties (car cell))))
                (v (substring-no-properties (cdr cell))))
            (when (or has-local-cat (not (string= k "CATEGORY")))
              (push (cons k v) props))))
        (nreverse props)))))

(defun org-relay-org--headline-priority-and-title (el)
  "Return `(PRIORITY . TITLE)' for headline element EL at point.
Normalize numeric priority cookies across Org 9.6, 9.7, and 9.8+."
  (let ((prio (org-element-property :priority el))
        (title (or (when-let* ((rv (org-element-property :raw-value el)))
                     (substring-no-properties rv))
                   "")))
    (cond
     ;; Org 9.6/9.7 parses single-digit `[#0]'..`[#9]' as ASCII ?0..?9 (48..57),
     ;; whereas Org 9.8 parses `[#48]'..`[#57]' as 48..57.  Disambiguate from
     ;; the raw headline line at point.
     ((and (integerp prio) (<= ?0 prio ?9))
      (let ((line (buffer-substring-no-properties
                   (line-beginning-position) (line-end-position))))
        (when (and (string-search (format "[#%c]" prio) line)
                   (not (string-search (format "[#%d]" prio) line)))
          (setq prio (- prio ?0)))))
     ;; Org 9.6/9.7 leaves numeric cookies unparsed inside `:raw-value' when
     ;; outside the configured range or multi-digit (`[#10]'..`[#64]').
     ((and (null prio)
           (string-match
            "\\`\\[#\\([0-9]\\|[1-5][0-9]\\|6[0-4]\\)\\]\\(?:[ \t]+\\|\\'\\)"
            title))
      (setq prio (string-to-number (match-string 1 title))
            title (substring title (match-end 0)))))
    (cons prio title)))

(defun org-relay-org--read-entry-at-point ()
  "Read the Org heading at point into a native `org-relay-entry' struct.
Reads non-inherited local tags and properties, raw headline priority
without defaulting, verbatim `SCHEDULED:' and `DEADLINE:' strings, and
body text strictly after leading drawers and before child headings."
  (save-excursion
    (org-back-to-heading t)
    (let* ((el (org-element-at-point))
           (file (when-let* ((f (buffer-file-name (buffer-base-buffer))))
                   (org-relay--canonical-path f)))
           (outline-path (mapcar #'substring-no-properties
                                 (org-get-outline-path)))
           (prio-title (org-relay-org--headline-priority-and-title el))
           (priority (car prio-title))
           (title (cdr prio-title))
           (todo (when-let* ((kw (org-element-property :todo-keyword el)))
                   (substring-no-properties kw)))
           (tags (mapcar #'substring-no-properties (org-get-tags nil t)))
           (scheduled (when-let* ((ts (org-element-property :scheduled el))
                                  (rv (org-element-property :raw-value ts)))
                        (substring-no-properties rv)))
           (deadline (when-let* ((ts (org-element-property :deadline el))
                                 (rv (org-element-property :raw-value ts)))
                       (substring-no-properties rv)))
           (properties (org-relay-org--local-properties-at-point))
           (bounds (org-relay-org--body-bounds-at-point))
           (raw-body (buffer-substring-no-properties (car bounds) (cdr bounds)))
           (trimmed (replace-regexp-in-string "\\(?:\n[ \t]*\\)+\\'" "" raw-body))
           (body (unless (string-blank-p trimmed) trimmed)))
      (org-relay-entry-create
       :file file
       :outline-path outline-path
       :title title
       :todo todo
       :priority priority
       :tags tags
       :scheduled scheduled
       :deadline deadline
       :properties properties
       :body body))))

;;; Section 3: Non-interactive heading patcher and sync property writers

(defun org-relay-org--set-planning-token (keyword val)
  "Patch planning line KEYWORD (\"SCHEDULED:\" or \"DEADLINE:\") verbatim to VAL.
Preserves repeaters, warnings, ranges, and sibling planning tokens.
Assumes point is at the beginning of a heading."
  (save-excursion
    (org-back-to-heading t)
    (let ((heading-pos (point))
          (clean-val (string-trim (replace-regexp-in-string "[\r\n]+" " " val)))
          (case-fold-search nil)
          (token-re (concat "\\(?:^\\|[ \t]\\)\\("
                            (regexp-quote keyword)
                            "[ \t]*"
                            org-relay-org--planning-ts-re
                            "\\)")))
      (if (and (zerop (forward-line 1))
               (not (eobp))
               (looking-at-p org-planning-line-re))
          (let ((eol (line-end-position)))
            (if (re-search-forward token-re eol t)
                (replace-match (concat keyword " " clean-val) t t nil 1)
              (goto-char eol)
              (delete-horizontal-space t)
              (insert " " keyword " " clean-val)))
        (goto-char heading-pos)
        (end-of-line)
        (let ((indent (if (eq org-adapt-indentation t)
                          (make-string (1+ (org-current-level)) ?\s)
                        "")))
          (insert "\n" indent keyword " " clean-val))))))

(defun org-relay-org--apply-patch-at-point (patch)
  "Apply `org-patch' plist PATCH to the Org heading at point non-interactively.
Never invokes `org-todo', `org-schedule', `org-deadline', or
`org-priority'.  Validates `:properties' for newlines before mutating
the buffer and binds `org-relay--in-sync' to t around all writes."
  (when patch
    (org-relay-org--validate-patch patch)
    (let ((org-relay--in-sync t))
      (atomic-change-group
        (save-excursion
          (org-back-to-heading t)
          (let* ((el (org-element-at-point))
                 (level (org-element-property :level el))
                 (old-todo (when-let* ((kw (org-element-property :todo-keyword el)))
                             (substring-no-properties kw)))
                 (prio-title (org-relay-org--headline-priority-and-title el))
                 (old-prio (car prio-title))
                 (old-title (cdr prio-title))
                 (old-tags (mapcar #'substring-no-properties (org-get-tags nil t)))
                 (has-todo (plist-member patch :todo))
                 (has-prio (plist-member patch :priority))
                 (has-title (plist-member patch :title))
                 (has-tags (plist-member patch :tags))
                 (new-todo (if has-todo (plist-get patch :todo) old-todo))
                 (new-prio (if has-prio (plist-get patch :priority) old-prio))
                 (new-title (if has-title
                                (org-relay-org--sanitize-title
                                 (plist-get patch :title))
                              old-title)))
            ;; 1. Patch headline prefix directly when todo/priority/title change.
            (when (or has-todo has-prio has-title)
              (let* ((parts (delq nil
                                  (list (make-string level ?*)
                                        (when (and (stringp new-todo)
                                                   (not (string-empty-p new-todo)))
                                          new-todo)
                                        (when new-prio
                                          (org-relay-org--format-priority new-prio))
                                        (when (and (stringp new-title)
                                                   (not (string-empty-p new-title)))
                                          new-title))))
                     (headline (if (cdr parts)
                                   (string-join parts " ")
                                 (concat (car parts) " "))))
                (delete-region (line-beginning-position) (line-end-position))
                (insert headline)
                (when (and (not has-tags) old-tags)
                  (insert " " (org-make-tag-string old-tags))
                  (when org-auto-align-tags
                    (org-align-tags)))
                (beginning-of-line)))
            ;; 2. Patch tags safely after sanitizing every tag.
            (when has-tags
              (let ((clean-tags
                     (delete-dups
                      (delq nil
                            (mapcar #'org-relay--sanitize-tag
                                    (plist-get patch :tags))))))
                (org-set-tags clean-tags)
                (beginning-of-line)))
            ;; 3. Update or clear CLOSED: only when TODO crosses done states.
            (when has-todo
              (let ((old-done (org-relay-org--done-keyword-p old-todo))
                    (new-done (org-relay-org--done-keyword-p new-todo)))
                (cond
                 ((and (not old-done) new-done)
                  (when org-log-done
                    (org-add-planning-info 'closed (org-current-effective-time))))
                 ((and old-done (not new-done))
                  (org-add-planning-info nil nil 'closed)))))
            ;; 4. Patch SCHEDULED: and DEADLINE: verbatim (or clear via planning API).
            (pcase-dolist (`(,key ,kw ,sym) '((:scheduled "SCHEDULED:" scheduled)
                                              (:deadline "DEADLINE:" deadline)))
              (when (plist-member patch key)
                (let ((val (plist-get patch key)))
                  (if (and (stringp val) (not (string-blank-p val)))
                      (org-relay-org--set-planning-token kw val)
                    (org-add-planning-info nil nil sym)))))
            ;; 5. Patch :properties drawer (ignoring reserved core properties).
            (when (plist-member patch :properties)
              (dolist (cell (plist-get patch :properties))
                (let ((key (upcase (car cell)))
                      (val (cdr cell)))
                  (unless (member key org-relay--reserved-org-props)
                    (if (null val)
                        (org-entry-delete (point) key)
                      (org-entry-put (point) key val))))))
            ;; 6. Patch :body after planning line and leading drawers.
            (when (plist-member patch :body)
              (let* ((new-body (plist-get patch :body))
                     (bounds (org-relay-org--body-bounds-at-point))
                     (beg (car bounds))
                     (end (cdr bounds)))
                (delete-region beg end)
                (goto-char beg)
                (when (and (stringp new-body) (not (string-empty-p new-body)))
                  (when (and (> (point) (point-min)) (not (bolp)))
                    (insert "\n"))
                  (let ((escaped (org-relay-org--escape-body new-body)))
                    (insert escaped)
                    (unless (string-suffix-p "\n" escaped)
                      (insert "\n")))))))))))
  nil)

(defun org-relay-org--write-sync-props (ref base)
  "Ensure `:ID:' exists on heading at point and write REF and BASE.
Writes `:RELAY_REF:' when REF is non-nil and `:RELAY_BASE:' when BASE
is non-nil under `org-relay--in-sync'.  Return the heading's `:ID:'."
  (let ((org-relay--in-sync t))
    (save-excursion
      (org-back-to-heading t)
      (let ((id (if (buffer-file-name (buffer-base-buffer))
                    (org-id-get-create)
                  (or (org-entry-get (point) "ID" nil)
                      (let ((new-id (org-id-new)))
                        (org-entry-put (point) "ID" new-id)
                        new-id)))))
        (when ref
          (org-entry-put (point) "RELAY_REF" ref))
        (when base
          (org-entry-put (point) "RELAY_BASE" base))
        id))))

(defun org-relay-org--strip-sync-props ()
  "Remove `:RELAY_REF:' and `:RELAY_BASE:' from heading at point."
  (let ((org-relay--in-sync t))
    (save-excursion
      (org-back-to-heading t)
      (org-entry-delete (point) "RELAY_REF")
      (org-entry-delete (point) "RELAY_BASE")))
  nil)

;;; Section 4: Heading lookup, target insertion, and remote-delete actions

(defun org-relay-org--goto-id-in-buffer (org-id)
  "Move point to heading with local `:ID:' equal to ORG-ID, or return nil.
Skips level-0 file property drawers and non-drawer body text."
  (let ((found nil)
        (case-fold-search t)
        (re (concat "^[ \t]*:ID:[ \t]+" (regexp-quote org-id) "[ \t]*$")))
    (save-excursion
      (org-with-wide-buffer
        (goto-char (point-min))
        (while (and (not found) (re-search-forward re nil t))
          (let ((match-pos (match-beginning 0)))
            (unless (org-before-first-heading-p)
              (save-excursion
                (org-back-to-heading t)
                (let ((range (org-get-property-block (point) nil)))
                  (when (and range
                             (>= match-pos (car range))
                             (<= match-pos (cdr range)))
                    (setq found (point))))))))))
    (when found
      (goto-char found)
      found)))

(defun org-relay-org--find-direct-child (title level region-beg region-end)
  "Find direct heading child with raw TITLE at LEVEL in [REGION-BEG, REGION-END].
Return heading start position or nil."
  (save-excursion
    (goto-char region-beg)
    (let ((re (format "^\\*\\{%d\\} " level))
          (found nil))
      (while (and (not found) (re-search-forward re region-end t))
        (beginning-of-line)
        (let ((raw (or (when-let* ((rv (org-element-property
                                        :raw-value (org-element-at-point))))
                         (substring-no-properties rv))
                       "")))
          (if (string= raw title)
              (setq found (point))
            (end-of-line))))
      found)))

(defun org-relay-org--open-target-file (path)
  "Open or create Org buffer visiting PATH, ensuring `org-mode'."
  (let* ((expanded (expand-file-name path))
         (dir (file-name-directory expanded)))
    (when (and dir (not (file-directory-p dir)))
      (make-directory dir t))
    (let ((buf (find-file-noselect expanded)))
      (with-current-buffer buf
        (unless (derived-mode-p 'org-mode)
          (org-mode)))
      buf)))

(defun org-relay-org--by-id-in-open-buffers (org-id)
  "Resolve ORG-ID across open file-visiting `org-mode' buffers, or return nil."
  (when (stringp org-id)
    (cl-loop for buf in (buffer-list)
             for file = (buffer-file-name buf)
             when (and file
                       (not (org-relay-org--sync-conflict-file-p file))
                       (with-current-buffer buf
                         (and (derived-mode-p 'org-mode)
                              (save-excursion
                                (org-relay-org--goto-id-in-buffer org-id)))))
             return (file-truename (expand-file-name file)))))

(defun org-relay-org--by-id-default (org-id)
  "Resolve ORG-ID via open buffers then direct `org-id-locations' hash lookup.
Never calls `org-id-find' or `org-id-update-id-locations'."
  (or (org-relay-org--by-id-in-open-buffers org-id)
      (when (and (stringp org-id) (hash-table-p org-id-locations))
        (when-let* ((file (gethash org-id org-id-locations)))
          (when (and (stringp file)
                     (file-exists-p file)
                     (not (org-relay-org--sync-conflict-file-p file)))
            (file-truename (expand-file-name file)))))))

(defun org-relay-org--insert-heading (target patch &optional locator)
  "Insert a new Org heading for PATCH at TARGET using optional LOCATOR.
TARGET may be a file path string, `(:file PATH :outline-path LIST
:create-missing BOOL)', or `(:id ORG-ID :outline-path LIST
:create-missing BOOL)'.  Return a live marker at the inserted heading.
Signals `org-relay-item-error' on nil target, missing `:id', missing
`:outline-path' when `:create-missing' is nil, or invalid PATCH."
  (org-relay-org--validate-patch patch)
  (when (null target)
    (signal 'org-relay-item-error
            (list "Cannot insert heading: `:target' is nil"
                  :reason :missing-target)))
  (let* ((file nil)
         (anchor-id nil)
         (outline-path nil)
         (create-missing nil))
    (cond
     ((stringp target)
      (setq file target))
     ((and (listp target) (plist-member target :file))
      (setq file (plist-get target :file)
            outline-path (plist-get target :outline-path)
            create-missing (plist-get target :create-missing))
      (unless (and (stringp file) (not (string-empty-p file)))
        (signal 'org-relay-item-error
                (list "Target `:file' must be a non-empty path string"
                      :reason :invalid-target
                      :target target))))
     ((and (listp target) (plist-member target :id))
      (setq anchor-id (plist-get target :id)
            outline-path (plist-get target :outline-path)
            create-missing (plist-get target :create-missing))
      (unless (and (stringp anchor-id) (not (string-empty-p anchor-id)))
        (signal 'org-relay-item-error
                (list "Target `:id' must be a non-empty string"
                      :reason :invalid-target
                      :target target)))
      (let ((by-id-fn (or (and locator (plist-get locator :by-id))
                          #'org-relay-org--by-id-default)))
        (setq file (funcall by-id-fn anchor-id)))
      (unless file
        (signal 'org-relay-item-error
                (list (format "Target Org `:id' not found: %s" anchor-id)
                      :reason :target-id-not-found
                      :id anchor-id))))
     (t
      (signal 'org-relay-item-error
              (list (format "Unsupported `:target' specification: %S" target)
                    :reason :invalid-target
                    :target target))))
    (let* ((expanded (expand-file-name file))
           (was-open (not (null (find-buffer-visiting expanded))))
           (buf (org-relay-org--open-target-file expanded))
           (org-relay--in-sync t)
           (succeeded nil))
      (unwind-protect
          (progn
            (org-relay-org--preflight-buffer buf)
            (with-current-buffer buf
              (org-with-wide-buffer
                (atomic-change-group
                  (let ((cur-level 0)
                        (cur-beg (point-min))
                        (cur-end (point-max)))
                    (when anchor-id
                      (unless (org-relay-org--goto-id-in-buffer anchor-id)
                        (signal 'org-relay-item-error
                                (list (format "Target `:id' %s not found in %s"
                                              anchor-id file)
                                      :reason :target-id-not-found
                                      :id anchor-id
                                      :file file)))
                      (setq cur-level (org-current-level)
                            cur-beg (line-end-position)
                            cur-end (save-excursion
                                      (org-end-of-subtree t t) (point))))
                    (dolist (seg outline-path)
                      (let* ((next-level (1+ cur-level))
                             (found (org-relay-org--find-direct-child
                                     seg next-level cur-beg cur-end)))
                        (if found
                            (save-excursion
                              (goto-char found)
                              (setq cur-level next-level
                                    cur-beg (line-end-position)
                                    cur-end (save-excursion
                                              (org-end-of-subtree t t) (point))))
                          (unless create-missing
                            (signal 'org-relay-item-error
                                    (list (format "Outline path segment `%s' not found in %s"
                                                  seg file)
                                          :reason :outline-path-not-found
                                          :segment seg
                                          :outline-path outline-path
                                          :file file)))
                          ;; Insert missing ancestor at end of current subtree.
                          (goto-char cur-end)
                          (unless (or (bobp) (bolp))
                            (insert "\n"))
                          (let ((new-pos (point)))
                            (insert (make-string next-level ?*)
                                    " "
                                    (org-relay-org--sanitize-title seg)
                                    "\n")
                            (setq cur-level next-level
                                  cur-beg (save-excursion
                                            (goto-char new-pos)
                                            (line-end-position))
                                  cur-end (point))))))
                    ;; Insert the target leaf heading at end of resolved subtree.
                    (goto-char cur-end)
                    (unless (or (bobp) (bolp))
                      (insert "\n"))
                    (let ((leaf-pos (point)))
                      (insert (make-string (1+ cur-level) ?*) " \n")
                      (goto-char leaf-pos)
                      (let ((marker (point-marker)))
                        (unwind-protect
                            (progn
                              (org-relay-org--apply-patch-at-point patch)
                              (setq succeeded t)
                              marker)
                          (unless succeeded
                            (set-marker marker nil))))))))))
        (when (and (not succeeded)
                   (not was-open)
                   (buffer-live-p buf)
                   (not (buffer-modified-p buf))
                   (not (get-buffer-window buf t)))
          (kill-buffer buf))))))

(defun org-relay-org--apply-remote-delete (policy entry ctx)
  "Apply remote-delete POLICY to heading at point for ENTRY under CTX.
POLICY may be `:unlink', `:archive', `:delete', an `org-patch' plist,
nil (`:unlink'), or a function `(ENTRY CTX)' returning one of those.
Always strips `:RELAY_REF:' and `:RELAY_BASE:' first and degrades
`:archive' to `:unlink' when ENTRY is already archived."
  (let ((action (if (functionp policy)
                    (funcall policy entry ctx)
                  policy))
        (org-relay--in-sync t))
    (save-excursion
      (org-back-to-heading t)
      (org-relay-org--strip-sync-props)
      (cond
       ((or (null action) (eq action :unlink))
        nil)
       ((eq action :archive)
        (unless (org-relay-entry-archived-p entry)
          (let ((org-archive-subtree-save-file-p nil))
            (org-archive-subtree))))
       ((eq action :delete)
        (let ((beg (point))
              (end (save-excursion (org-end-of-subtree t t) (point))))
          (delete-region beg end)))
       ((and (listp action) (keywordp (car action)) (zerop (% (length action) 2)))
        (org-relay-org--apply-patch-at-point action))
       (t
        (signal 'org-relay-item-error
                (list (format "Invalid remote-delete action: %S" action)
                      :reason :invalid-remote-delete-action
                      :action action))))))
  nil)

;;; Section 5: Buffer preflight, save lifecycle, and point resolution

(defun org-relay-org--preflight-buffer (buf)
  "Verify BUF is writable and matches disk modtime before remote writes.
Signals `org-relay-item-error' when BUF is read-only or externally
modified on disk."
  (with-current-buffer buf
    (when buffer-read-only
      (signal 'org-relay-item-error
              (list (format "Buffer `%s' is read-only" (buffer-name buf))
                    :reason :read-only
                    :buffer (buffer-name buf)
                    :file (buffer-file-name buf))))
    (when (and (buffer-file-name buf)
               (file-exists-p (buffer-file-name buf))
               (not (verify-visited-file-modtime buf)))
      (signal 'org-relay-item-error
              (list (format "File changed on disk: %s" (buffer-file-name buf))
                    :reason :stale-modtime
                    :buffer (buffer-name buf)
                    :file (buffer-file-name buf)))))
  t)

(defun org-relay-org--finish-buffers
    (mutated-buffers opened-buffers pre-existing-buffers save-policy
                     &optional pre-clean-buffers)
  "Finalize MUTATED-BUFFERS and OPENED-BUFFERS under SAVE-POLICY.
PRE-EXISTING-BUFFERS is the `buffer-list' snapshot taken before sync.
Optional PRE-CLEAN-BUFFERS lists pre-existing buffers that were
unmodified prior to sync.  SAVE-POLICY is `:opened-only' (default),
`:unmodified', `:all', or `:never'.  Only buffers in MUTATED-BUFFERS
are saved or reported in `:unsaved-buffers' and `:saved-files';
unmodified sync-opened buffers in OPENED-BUFFERS are killed unless
displayed in a live window.  Binds `org-relay--in-sync' to t around
all saves, verifies visited file modtimes before saving, and isolates
per-buffer `save-buffer' errors.  Return a plist
`(:unsaved-buffers BUFS :saved-files FILES :save-errors ERRORS)'."
  (let ((org-relay--in-sync t)
        (policy (or save-policy :opened-only))
        (all-bufs (delete-dups (append mutated-buffers
                                       (copy-sequence opened-buffers))))
        (unsaved nil)
        (saved-files nil)
        (save-errors nil))
    (dolist (buf all-bufs)
      (when (buffer-live-p buf)
        (let ((was-open (memq buf pre-existing-buffers))
              (dirty (buffer-modified-p buf)))
          (if (not (memq buf mutated-buffers))
              (when (and (not was-open)
                         (not dirty)
                         (not (get-buffer-window buf t)))
                (kill-buffer buf))
            (when (and dirty
                       (buffer-file-name buf)
                       (or (eq policy :all)
                           (and (eq policy :opened-only) (not was-open))
                           (and (eq policy :unmodified)
                                (or (not was-open)
                                    (memq buf pre-clean-buffers)))))
              (let ((buf-name (buffer-name buf))
                    (pre-file (org-relay--canonical-path
                               (buffer-file-name buf))))
                (condition-case err
                    (with-current-buffer buf
                      (when (and (buffer-file-name buf)
                                 (file-exists-p (buffer-file-name buf))
                                 (not (verify-visited-file-modtime buf)))
                        (signal 'file-error
                                (list "File changed on disk before save"
                                      (buffer-file-name buf))))
                      (save-buffer))
                  (error
                   (push (list :scope :source
                               :message (format "Failed to save %s: %s"
                                                (or pre-file buf-name)
                                                (error-message-string err))
                               :op nil
                               :detail (list :reason :save-error
                                             :file pre-file
                                             :buffer buf-name))
                         save-errors)))
                (when (buffer-live-p buf)
                  (setq dirty (buffer-modified-p buf))
                  (unless dirty
                    (when-let* ((f (or (org-relay--canonical-path
                                        (buffer-file-name buf))
                                       pre-file)))
                      (push f saved-files))))))
            (when (buffer-live-p buf)
              (if dirty
                  (push buf unsaved)
                (when (and (not was-open)
                           (not (get-buffer-window buf t)))
                  (kill-buffer buf))))))))
    (list :unsaved-buffers (nreverse unsaved)
          :saved-files (delete-dups (nreverse saved-files))
          :save-errors (nreverse save-errors))))

(defun org-relay-org--resolve-point-marker ()
  "Resolve point in `org-mode' or `org-agenda-mode' to a heading marker.
Signals `user-error' outside Org / Org Agenda buffers or before the
first heading."
  (cond
   ((derived-mode-p 'org-agenda-mode)
    (let ((marker (or (get-text-property (point) 'org-hd-marker)
                      (get-text-property (point) 'org-marker))))
      (unless (and (markerp marker) (marker-buffer marker))
        (user-error "No Org heading at agenda point"))
      (with-current-buffer (marker-buffer marker)
        (save-excursion
          (goto-char marker)
          (unless (and (derived-mode-p 'org-mode)
                       (not (org-before-first-heading-p)))
            (user-error "Agenda marker does not point to an Org heading"))
          (org-back-to-heading t)
          (point-marker)))))
   ((derived-mode-p 'org-mode)
    (when (org-before-first-heading-p)
      (user-error "Point is before the first Org heading"))
    (save-excursion
      (org-back-to-heading t)
      (point-marker)))
   (t
    (user-error "Command must be invoked from an Org or Org Agenda buffer"))))

;;; Section 6: Shared buffer scanner and zero-dependency file locator

(defun org-relay-org--scan-buffer (buf file-truename source-name)
  "Scan Org buffer BUF (at FILE-TRUENAME) for headings linked to SOURCE-NAME.
Skips level-0 file property drawers and literal text outside property
drawers.  Return a list of `(:file TRUENAME :id ID-OR-NIL :pos POS)'."
  (let ((hits nil)
        (seen-pos (make-hash-table :test #'eql)))
    (with-current-buffer buf
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (let ((case-fold-search t))
            (while (re-search-forward
                    "^[ \t]*:RELAY_REF:[ \t]+\\([^ \t\r\n]+\\)" nil t)
              (let ((match-pos (match-beginning 0))
                    (ref-val (match-string-no-properties 1)))
                (when-let* ((parsed (org-relay--parse-ref ref-val)))
                  (when (and (eq (car parsed) source-name)
                             (not (org-before-first-heading-p)))
                    (save-excursion
                      (org-back-to-heading t)
                      (let ((hd-pos (point))
                            (range (org-get-property-block (point) nil)))
                        (when (and range
                                   (>= match-pos (car range))
                                   (<= match-pos (cdr range))
                                   (not (gethash hd-pos seen-pos)))
                          (puthash hd-pos t seen-pos)
                          (let ((id (org-entry-get hd-pos "ID" nil)))
                            (push (list :file file-truename
                                        :id (when id
                                              (substring-no-properties id))
                                        :pos hd-pos)
                                  hits)))))))))))))
    (nreverse hits)))

(defun org-relay-org--scan-open-buffers (source)
  "Scan all open file-visiting `org-mode' buffers for SOURCE.
Excludes non-file buffers and Syncthing conflict files.  Return
`(HITS . SEEN-TRUENAMES)' where SEEN-TRUENAMES is a hash table of
every scanned open Org buffer's `file-truename' (even with zero hits)."
  (let ((source-name (org-relay-source-name source))
        (seen (make-hash-table :test #'equal))
        (hits nil))
    (dolist (buf (buffer-list))
      (when-let* ((raw-file (buffer-file-name buf)))
        (when (and (not (org-relay-org--sync-conflict-file-p raw-file))
                   (with-current-buffer buf (derived-mode-p 'org-mode)))
          (let ((tn (file-truename (expand-file-name raw-file))))
            (unless (gethash tn seen)
              (puthash tn t seen)
              (setq hits (nconc hits
                                (org-relay-org--scan-buffer
                                 buf tn source-name))))))))
    (cons hits seen)))

(defun org-relay-org--static-target-file (source)
  "Extract any static file path from SOURCE's `:target', or return nil."
  (let ((target (org-relay-source-target source)))
    (cond
     ((stringp target) target)
     ((and (listp target) (stringp (plist-get target :file)))
      (plist-get target :file))
     (t nil))))

(defun org-relay-org--archive-sibling (file)
  "Return the configured archive file path for Org FILE, or nil.
Computes the archive path purely from `org-archive-location' without
opening FILE in a buffer."
  (when (and (stringp file)
             (not (string-suffix-p "_archive" file)))
    (let ((loc (bound-and-true-p org-archive-location)))
      (if (and (stringp loc) (string-match "\\`\\([^:]+\\)::" loc))
          (let* ((tmpl (match-string 1 loc))
                 (dir (file-name-directory (expand-file-name file)))
                 (base (file-name-nondirectory file))
                 (name (if (string-search "%s" tmpl)
                           (replace-regexp-in-string "%s" base tmpl t t)
                         tmpl)))
            (expand-file-name name dir))
        (concat file "_archive")))))

(defun org-relay-org--collect-disk-files (files source seen-files)
  "Collect deduplicated disk truenames from FILES and SOURCE not in SEEN-FILES.
Dynamically resolves `(org-agenda-files t nil)' when FILES is nil
\(avoiding buffer leaks from `(org-agenda-files t t)'), unions any
static `:target' file path, includes existing archive siblings, and
excludes directories and `*.sync-conflict-*' files."
  (let* ((base (cond
                ((functionp files) (funcall files))
                (files (copy-sequence files))
                (t (org-agenda-files t nil))))
         (target-file (org-relay-org--static-target-file source))
         (candidates (if target-file (append base (list target-file)) base))
         (result nil))
    (cl-labels
        ((maybe-add (path)
           (when (and (stringp path)
                      (not (org-relay-org--sync-conflict-file-p path))
                      (file-exists-p path)
                      (not (file-directory-p path)))
             (let ((tn (file-truename (expand-file-name path))))
               (unless (gethash tn seen-files)
                 (puthash tn t seen-files)
                 (push tn result))))))
      (dolist (f candidates)
        (maybe-add f)
        (when-let* ((arch (org-relay-org--archive-sibling f)))
          (maybe-add arch))
        (when (and (stringp f) (not (string-suffix-p "_archive" f)))
          (maybe-add (concat f "_archive")))))
    (nreverse result)))

(defun org-relay-locator-files (&optional files)
  "Build the default zero-dependency file locator plist `(:managed :by-id)'.
When FILES is nil, dynamically resolves `(org-agenda-files t nil)'
plus archive siblings and any static `:target' file on each `:managed'
call without opening disk files into live buffers.  FILES may also be
a list of file paths or a zero-argument function.  Scans open Org
buffers first, deduplicates by `file-truename', scans remaining disk
files in one reusable hidden buffer, and resolves `:by-id' without
calling `org-id-find' or `org-id-update-id-locations'."
  (list
   :managed
   (lambda (source)
     (let* ((source-name (org-relay-source-name source))
            (open-res (org-relay-org--scan-open-buffers source))
            (hits (car open-res))
            (seen (cdr open-res))
            (disk-files (org-relay-org--collect-disk-files files source seen)))
       (when disk-files
         (let ((scan-buf (generate-new-buffer " *org-relay-scan*")))
           (unwind-protect
               (with-current-buffer scan-buf
                 (let ((org-inhibit-startup t)
                       (org-element-use-cache nil))
                   (delay-mode-hooks (org-mode))
                   (dolist (tn disk-files)
                     (erase-buffer)
                     (insert-file-contents tn)
                     (setq hits (nconc hits
                                       (org-relay-org--scan-buffer
                                        scan-buf tn source-name))))))
             (when (buffer-live-p scan-buf)
               (kill-buffer scan-buf)))))
       hits))
   :by-id #'org-relay-org--by-id-default))

(provide 'org-relay-org)

;;; org-relay-org.el ends here
