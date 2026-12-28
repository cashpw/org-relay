;;; org-relay-backend.el --- Backend plugin protocol for org-relay -*- lexical-binding: t; -*-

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

;; Org-agnostic backend plugin protocol for `org-relay'.
;;
;; Defines the standard error hierarchy (`org-relay-error',
;; `org-relay-source-error', `org-relay-item-error') and the nine
;; `cl-defgeneric' methods that third-party service backends implement.
;; Read-only feeds only need `org-relay-backend-pull'; full two-way
;; backends also specialize `get', `create', `update', and `delete'.

;;; Code:

(require 'cl-lib)

;;; Section 1: Standard error conditions

(define-error 'org-relay-error "Org-relay error")
(define-error 'org-relay-source-error "Org-relay source error" 'org-relay-error)
(define-error 'org-relay-item-error "Org-relay item error" 'org-relay-error)

;;; Section 2: Required pull protocol

(cl-defgeneric org-relay-backend-pull (backend cursor)
  "Pull remote items from BACKEND starting at CURSOR.
Return `:cursor-expired' when CURSOR is no longer valid, or a plist
with `:kind' (`:full', `:partial', or `:delta'), `:items' (list of
`org-relay-item' structs), `:deleted-ids' (list of remote ID strings),
and `:next-cursor' (any serializable value, or nil).")

;;; Section 3: Item I/O methods

(cl-defgeneric org-relay-backend-get (backend remote-id)
  "Fetch one item from BACKEND by its self-contained REMOTE-ID.
Return an `org-relay-item' struct or `:not-found'."
  (ignore remote-id)
  (signal 'org-relay-source-error
          (list (format "Backend %S does not support `get'" (type-of backend))
                :reason :unsupported)))

(cl-defgeneric org-relay-backend-create (backend item)
  "Create ITEM remotely on BACKEND.
Return the server's saved `org-relay-item' with assigned `remote-id',
`revision', and any server-populated fields."
  (ignore item)
  (signal 'org-relay-source-error
          (list (format "Backend %S does not support `create'"
                        (type-of backend))
                :reason :unsupported)))

(cl-defgeneric org-relay-backend-update (backend item remote-item changed-fields)
  "Push CHANGED-FIELDS from ITEM onto REMOTE-ITEM on BACKEND.
ITEM is pre-merged onto REMOTE-ITEM with status narrowed and any body
converter applied when `body' is in CHANGED-FIELDS.  Return the
server's post-write `org-relay-item', `:conflict', or `:not-found'."
  (ignore item remote-item changed-fields)
  (signal 'org-relay-source-error
          (list (format "Backend %S does not support `update'"
                        (type-of backend))
                :reason :unsupported)))

(cl-defgeneric org-relay-backend-delete (backend remote-id &optional revision)
  "Delete REMOTE-ID from BACKEND, optionally guarded by REVISION.
Treat already-deleted records as success and return `:ok'."
  (ignore remote-id revision)
  (signal 'org-relay-source-error
          (list (format "Backend %S does not support `delete'"
                        (type-of backend))
                :reason :unsupported)))

;;; Section 4: Capability and metadata methods

(cl-defgeneric org-relay-backend-read-only-p (backend)
  "Return non-nil when BACKEND is read-only."
  (ignore backend)
  nil)

(cl-defgeneric org-relay-backend-list-containers (backend)
  "Return BACKEND's containers as a list of plists.
Each plist carries at least `:id', `:name', and `:parent-id'."
  (ignore backend)
  nil)

(cl-defgeneric org-relay-backend-owned-fields (backend)
  "Return default list of synced field symbols owned by BACKEND."
  (ignore backend)
  '(title status priority tags start due body))

(cl-defgeneric org-relay-backend-supported-statuses (backend)
  "Return status domain supported by BACKEND.
Return a list of supported statuses, `:any' for pass-through workflow
trackers, or nil for non-TODO sources."
  (ignore backend)
  '(:open :done))

(provide 'org-relay-backend)

;;; org-relay-backend.el ends here
