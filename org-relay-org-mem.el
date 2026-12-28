;;; org-relay-org-mem.el --- Optional org-mem locator adapter for org-relay -*- lexical-binding: t; -*-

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

;; Optional `org-mem' locator adapter for `org-relay'.
;;
;; Avoids top-level `(require 'org-mem)' so core builds and tests have
;; zero third-party dependencies.  Waits for running `org-mem' scans via
;; `org-mem-await', filters ID nodes in RAM while skipping level-0 file
;; nodes, and replaces cached entries for every open Org buffer (whether
;; modified or not) to eliminate post-save debounce races.

;;; Code:

(require 'cl-lib)
(require 'org-relay-org)

(declare-function org-mem-await "org-mem" (message n-secs))
(declare-function org-mem-all-id-nodes "org-mem" ())
(declare-function org-mem-entry-by-id "org-mem" (id))
(declare-function org-mem-entry-file "org-mem" (entry))
(declare-function org-mem-entry-id "org-mem" (x))
(declare-function org-mem-entry-property "org-mem" (prop entry))
(declare-function org-mem-entry-level "org-mem" (x))
(declare-function org-mem-entry-pos "org-mem" (x))

(defconst org-relay-org-mem--await-seconds 10
  "Maximum seconds to wait for an active `org-mem' scan before failing.")

(defun org-relay-org-mem--ensure-ready (&optional probe-fn)
  "Ensure `org-mem' is loaded and any active scan has completed.
PROBE-FN defaults to `org-mem-all-id-nodes' when checking whether
`org-mem' functions are already bound.  Signals
`org-relay-source-error' if `org-mem' is unavailable or if
`org-mem-await' times out before the cache is ready."
  (unless (or (fboundp (or probe-fn 'org-mem-all-id-nodes))
              (require 'org-mem nil t))
    (signal 'org-relay-source-error
            (list "Optional dependency `org-mem' is not available"
                  :reason :missing-dependency)))
  (unless (org-mem-await "org-relay waiting for org-mem..."
                         org-relay-org-mem--await-seconds)
    (signal 'org-relay-source-error
            (list "Timed out waiting for `org-mem' scan to finish"
                  :reason :org-mem-unready))))

(defun org-relay-org-mem--managed (source)
  "Locate all managed headings for SOURCE via `org-mem' plus open Org buffers.
Subtracts cached `org-mem' entries for every open file-visiting Org
buffer (by `file-truename', whether modified or not) and replaces them
with live buffer scans."
  (org-relay-org-mem--ensure-ready 'org-mem-all-id-nodes)
  (let* ((source-name (org-relay-source-name source))
         (open-res (org-relay-org--scan-open-buffers source))
         (open-hits (car open-res))
         (open-truenames (cdr open-res))
         (mem-hits nil))
    (dolist (entry (org-mem-all-id-nodes))
      (let ((level (or (org-mem-entry-level entry) 0)))
        (when (> level 0)
          (when-let* ((ref (org-mem-entry-property "RELAY_REF" entry))
                      (parsed (org-relay--parse-ref ref)))
            (when (eq (car parsed) source-name)
              (when-let* ((raw-file (org-mem-entry-file entry)))
                (unless (org-relay-org--sync-conflict-file-p raw-file)
                  (let ((tn (file-truename (expand-file-name raw-file))))
                    (unless (gethash tn open-truenames)
                      (push (list :file tn
                                  :id (org-mem-entry-id entry)
                                  :pos (org-mem-entry-pos entry))
                            mem-hits))))))))))
    (append open-hits (nreverse mem-hits))))

(defun org-relay-org-mem--by-id (org-id)
  "Resolve ORG-ID to a file truename via open buffers then `org-mem'.
Uses `org-mem-entry-by-id' and `org-mem-entry-file' (never calling
`org-mem-file-by-id' or `org-id-update-id-locations')."
  (or (org-relay-org--by-id-in-open-buffers org-id)
      (when (stringp org-id)
        (org-relay-org-mem--ensure-ready 'org-mem-entry-by-id)
        (when-let* ((entry (org-mem-entry-by-id org-id))
                    (raw-file (org-mem-entry-file entry)))
          (unless (org-relay-org--sync-conflict-file-p raw-file)
            (file-truename (expand-file-name raw-file)))))))

(defun org-relay-locator-org-mem ()
  "Build an `org-mem'-backed locator plist `(:managed :by-id)'.
Lazily loads `org-mem' when available and falls back to signaling
`org-relay-source-error' if unavailable or unready at sync time."
  (require 'org-mem nil t)
  (list :managed #'org-relay-org-mem--managed
        :by-id #'org-relay-org-mem--by-id))

(provide 'org-relay-org-mem)

;;; org-relay-org-mem.el ends here
