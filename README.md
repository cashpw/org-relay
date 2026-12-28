# org-relay

`org-relay` is a two-way sync library connecting Org-mode headings with
external task managers, calendars, issue trackers, and property-driven
services. Core requires GNU Emacs 29.1+ with zero third-party dependencies and
installs zero hooks, timers, advice, or file watchers on load.

## Architecture

Sync runs in a five-stage pipeline separating pure transforms from I/O edges:

1. **Read (I/O)**: A pluggable locator scans managed Org headings (by `:ID:`
   and `:RELAY_REF:`), and the backend pulls remote records.
2. **Normalize and check (pure)**: Mappers convert native `org-relay-entry`
   snapshots into canonical `org-relay-item` records and flag duplicate refs,
   missing `:ID:`s, or malformed baselines.
3. **Plan (pure)**: `org-relay-plan-sync` runs a 3-way diff over per-field
   hashes stored in `:RELAY_BASE:` (including dual `local/remote` hashes for
   lossy fields) and emits typed `org-relay-op` steps.
4. **Build patches (pure)**: Mappers produce minimal `org-patch` plists and
   outbound items lazily (skipping body converters on `:noop` items).
5. **Execute (I/O)**: Preflights target buffers, runs remote writes before
   local Org patches, reconciles server-mutated fields back to Org, saves
   crash-safe buffers via `unwind-protect`, and atomically commits disposable
   `.eld` cursors only after clean runs.

Repository layout:

- `org-relay-backend.el`: Org-agnostic `cl-defgeneric` plugin SPI and standard
  error conditions (`org-relay-error`, `org-relay-source-error`,
  `org-relay-item-error`).
- `org-relay-model.el`: Core structs (`entry`, `item`, `op`, `source`),
  timestamp and container-path helpers, default mappers, hashing, and the pure
  3-way planner.
- `org-relay-org.el`: Heading reader, non-interactive Org patcher, `:target`
  inserter, remote-delete executor, buffer lifecycle helpers, and the default
  zero-dependency file locator (`org-relay-locator-files`).
- `org-relay-org-mem.el`: Optional lazy-loaded `org-mem` locator adapter
  (`org-relay-locator-org-mem`) for large vaults.
- `org-relay.el`: Configuration variables, disposable cursor cache, Stage 1-5
  orchestrator, read-only report buffer, and interactive commands.

## Quick setup

Pair `org-relay` with an external backend plugin such as `org-relay-vikunja`:

```elisp
(use-package org-relay
  :commands (org-relay-sync-all org-relay-sync-source org-relay-dry-run
             org-relay-sync-item-at-point org-relay-sync-item-at-point-maybe
             org-relay-push-new-at-point org-relay-delete-at-point
             org-relay-unlink-at-point)
  :hook (org-trigger . org-relay-sync-item-at-point-maybe)
  :config
  (require 'org-relay-vikunja)
  (setq org-relay-conflict-policy :error
        org-relay-remote-delete-policy :unlink
        org-relay-save-buffers :opened-only
        org-relay-sources
        (list
         (org-relay-source-create
          :name 'vikunja
          :backend (org-relay-vikunja-create
                    :url "https://todo.example.com"
                    :token (lambda () (getenv "VIKUNJA_TOKEN")))
          :target (lambda (item ctx)
                    (list :file "~/org/vikunja.org"
                          :outline-path (org-relay-container-path
                                         (org-relay-item-container-id item) ctx)
                          :create-missing t))
          :default-container "Inbox"
          :map '(:priority ((5 . 0) (4 . 1) (3 . 2) (2 . 3) (1 . 4))
                 :todo-read (("TODO" . :open) ("INPROGRESS" . :in-progress)
                             ("DONE" . :done) ("CANCELLED" . :cancelled))
                 :todo-write ((:open . "TODO") (:done . "DONE")))))))
```

For vaults with thousands of Org files, load `org-relay-org-mem` and set
`(setq org-relay-locator (org-relay-locator-org-mem))`.

## Commands

All `*-at-point` commands work in both `org-mode` and `org-agenda-mode` (via
`org-hd-marker`):

| Command | Behavior |
| --- | --- |
| `org-relay-sync-all` | Sync every source in `org-relay-sources` (`C-u` ignores saved cursors) |
| `org-relay-sync-source` | Sync one named source (`C-u` forces a full resync) |
| `org-relay-dry-run` | Run planning only and open a read-only preview in `*org-relay-report*` |
| `org-relay-sync-item-at-point` | Sync the linked heading at point (`C-u` overrides conflict policy) |
| `org-relay-sync-item-at-point-maybe` | Hook-safe wrapper for `org-trigger-hook` (skips repeat recursion and warns on offline errors) |
| `org-relay-push-new-at-point` | Push an unlinked heading remotely (`C-u` forces container prompt) |
| `org-relay-delete-at-point` | Confirm, delete remotely, and strip sync properties after `:ok` |
| `org-relay-unlink-at-point` | Strip `:RELAY_REF:` and `:RELAY_BASE:` locally with zero remote calls |

## Backend plugin SPI

Third-party backends define a `cl-defstruct` and specialize `cl-defgeneric`
methods from `org-relay-backend.el`. Read-only feeds only need `pull` and
`read-only-p`; full two-way plugins also specialize `get`, `create`, `update`,
and `delete`:

| Method | Required | Return contract |
| --- | --- | --- |
| `org-relay-backend-pull` `(backend cursor)` | Yes | `:cursor-expired` or `(:kind (:full \| :partial \| :delta) :items LIST :deleted-ids LIST :next-cursor ANY)` |
| `org-relay-backend-get` `(backend remote-id)` | Two-way | `org-relay-item` or `:not-found` |
| `org-relay-backend-create` `(backend item)` | Two-way | Saved `org-relay-item` with `remote-id` and `revision` |
| `org-relay-backend-update` `(backend item remote-item changed-fields)` | Two-way | Saved `org-relay-item`, `:conflict`, or `:not-found` |
| `org-relay-backend-delete` `(backend remote-id &optional revision)` | Two-way | `:ok` (treat 404/410 as `:ok`) |
| `org-relay-backend-read-only-p` `(backend)` | Optional | Non-nil for read-only feeds (default `nil`) |
| `org-relay-backend-list-containers` `(backend)` | Optional | List of `(:id ID :name NAME :parent-id PARENT-OR-NIL ...)` |
| `org-relay-backend-owned-fields` `(backend)` | Optional | Default synced field symbols (default `'(title status priority tags start due body)`) |
| `org-relay-backend-supported-statuses` `(backend)` | Optional | Supported status list, `:any`, or `nil` (default `'(:open :done)`) |

Signal `org-relay-source-error` for source-level failures (auth, rate limits,
unreachable host) and `org-relay-item-error` for single-item failures (400/422
validation errors).

## Development

```sh
make check
make check PACKAGE_LINT_DIR=/path/to/package-lint
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
