# org-relay

`org-relay` syncs Org-mode headings two-way with external task managers,
calendars, and other services. Keep working in your Org files and Org Agenda
while a backend plugin such as
[`org-relay-vikunja`](https://github.com/cashpw/org-relay-vikunja) handles the
remote service.

## Why use `org-relay`

- Manage external tasks, shared checklists, and calendar items in your Org
  files and Org Agenda instead of jumping between apps
- Store sync state in Org properties on each heading, with no separate database
  to maintain or corrupt
- Refile synced headings anywhere in your Org files; headings stay linked by
  `:ID:`, not by file name or line position
- Mirror nested remote projects or folders as nested Org headings, or route
  items into any file layout with a small Elisp function
- Catch conflicting edits with a three-way comparison per field and a read-only
  dry run before anything changes
- Decide when sync runs instead of fighting background timers: run full syncs
  manually, or wire one hook to sync single headings as you change TODO states

## Usage

Install `org-relay` alongside a backend plugin such as
[`org-relay-vikunja`](https://github.com/cashpw/org-relay-vikunja), then
register one or more sources in `org-relay-sources`. The example below maps
Vikunja tasks into nested Org headings using Org's default alphabetical
priorities (`A`, `B`, `C`):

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
          :map '(:priority ((5 . ?A) (4 . ?A) (3 . ?B) (2 . ?C) (1 . ?C))
                 :todo-read (("TODO" . :open) ("DONE" . :done))
                 :todo-write ((:open . "TODO") (:done . "DONE")))))))
```

Start with `M-x org-relay-dry-run` to preview what a sync would import, push,
or flag in `*org-relay-report*` without touching files or remote items. Run
`M-x org-relay-sync-all` when the preview looks right, or
`M-x org-relay-push-new-at-point` on a local Org heading to create it remotely.

### Commands

Every `*-at-point` command works in both `org-mode` and `org-agenda-mode`:

| Command | Behavior |
| :--- | :--- |
| `org-relay-dry-run` | Preview planned changes in a read-only `*org-relay-report*` buffer without modifying files or remotes |
| `org-relay-sync-all` | Sync every source in `org-relay-sources` (`C-u` ignores saved cursors for a full resync) |
| `org-relay-sync-source` | Sync one named source (`C-u` forces a full resync) |
| `org-relay-sync-item-at-point` | Sync the linked heading at point (`C-u` overrides conflict policy) |
| `org-relay-sync-item-at-point-maybe` | Hook-safe wrapper for `org-trigger-hook` that skips repeat recursion and warns instead of aborting when offline |
| `org-relay-push-new-at-point` | Export an unlinked heading to a remote source (`C-u` prompts for a container) |
| `org-relay-delete-at-point` | Ask for confirmation, delete remotely, and strip sync properties locally |
| `org-relay-unlink-at-point` | Remove `:RELAY_REF:` and `:RELAY_BASE:` locally without touching the remote item |

### Large Org vaults

By default `org-relay` scans your `org-agenda-files` (plus sibling archive
files). If your Org directory holds thousands of files and you already use
`org-mem`, switch to the included `org-mem` locator so scans stay fast:

```elisp
(require 'org-relay-org-mem)
(setq org-relay-locator (org-relay-locator-org-mem))
```

## Available backends

- [`org-relay-vikunja`](https://github.com/cashpw/org-relay-vikunja) syncs Org
  TODO headings with Vikunja tasks and project hierarchies

`org-relay` stays backend-agnostic so other task managers, calendars, issue
trackers, and read-only feeds can plug in through the same protocol.

## How sync works

Sync separates pure data transformations from file and network I/O:

1. Read managed Org headings through the configured locator (matching `:ID:`
   and `:RELAY_REF:`) and pull remote items from the backend
2. Convert each Org heading into a canonical `org-relay-item` record and flag
   integrity issues such as duplicate refs, missing `:ID:` values, or malformed
   baselines
3. Run a three-way diff per field in `org-relay-plan-sync` against the hashes
   saved in `:RELAY_BASE:` (including dual `local/remote` hashes for lossy
   fields like sanitized tags or bucketed priorities)
4. Build minimal `org-patch` plists and outbound items lazily, skipping body
   converters on unchanged items
5. Verify target buffers are writable and match disk, send remote writes before
   patching Org locally, reconcile server-mutated fields back into Org, save
   buffers under `unwind-protect`, and commit disposable `.eld` incremental
   cursors only after clean runs

## Writing a backend plugin

Backends define a `cl-defstruct` and implement `cl-defgeneric` methods from
`org-relay-backend.el`. Read-only feeds only need `pull` and `read-only-p`;
full two-way backends also implement `get`, `create`, `update`, and `delete`:

| Method | Required | Return contract |
| :--- | :--- | :--- |
| `org-relay-backend-pull` `(backend cursor)` | Yes | `:cursor-expired` or `(:kind (:full \| :partial \| :delta) :items LIST :deleted-ids LIST :next-cursor ANY)` |
| `org-relay-backend-get` `(backend remote-id)` | Two-way | `org-relay-item` or `:not-found` |
| `org-relay-backend-create` `(backend item)` | Two-way | Saved `org-relay-item` with `remote-id` and `revision` |
| `org-relay-backend-update` `(backend item remote-item changed-fields)` | Two-way | Saved `org-relay-item`, `:conflict`, or `:not-found` |
| `org-relay-backend-delete` `(backend remote-id &optional revision)` | Two-way | `:ok` (treat HTTP 404/410 as `:ok`) |
| `org-relay-backend-read-only-p` `(backend)` | Optional | Non-nil for read-only feeds (default `nil`) |
| `org-relay-backend-list-containers` `(backend)` | Optional | List of `(:id ID :name NAME :parent-id PARENT-OR-NIL ...)` |
| `org-relay-backend-owned-fields` `(backend)` | Optional | Default synced field symbols (default `'(title status priority tags start due body)`) |
| `org-relay-backend-supported-statuses` `(backend)` | Optional | Supported status list, `:any`, or `nil` (default `'(:open :done)`) |

Signal `org-relay-source-error` for source-level failures (auth, rate limits,
unreachable host) and `org-relay-item-error` for single-item failures (such as
HTTP 400 or 422 validation errors).

## Requirements and repository layout

Core requires GNU Emacs 29.1 or newer, has zero third-party runtime
dependencies, and installs zero hooks, timers, advice, or file watchers on
load.

| File | Role |
| :--- | :--- |
| `org-relay-backend.el` | Org-agnostic `cl-defgeneric` plugin protocol and error conditions |
| `org-relay-model.el` | Core structs, timestamp and container-path helpers, default mappers, hashing, and the three-way planner |
| `org-relay-org.el` | Heading reader, non-interactive patcher, target inserter, remote-delete handler, and default file locator |
| `org-relay-org-mem.el` | Optional lazy-loaded `org-mem` locator adapter |
| `org-relay.el` | Configuration options, cursor cache, sync orchestrator, report buffer, and interactive commands |

## Development

```sh
make check
make check PACKAGE_LINT_DIR=/path/to/package-lint
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
