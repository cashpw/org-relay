# org-relay

`org-relay` syncs Org-mode headings two-way with external task managers,
calendars, and other services through backend plugins such as
[`org-relay-vikunja`](https://github.com/cashpw/org-relay-vikunja),
[`org-relay-ics`](https://github.com/cashpw/org-relay-ics), and
[`org-relay-gcal`](https://github.com/cashpw/org-relay-gcal).

- Work on external tasks and shared checklists inside your normal Org files and
  Org Agenda instead of jumping between apps
- Keep sync state in Org properties on each heading, with no separate database
  and no broken links when you refile a heading by `:ID:`
- Mirror nested remote projects as nested Org headings, or route items to any
  file layout with a small Elisp function
- Protect local edits with field-level three-way diffing, a read-only dry run,
  and syncs you trigger manually, from a TODO hook, or in the background via
  `org-relay-auto-sync-mode`

## Usage

Install `org-relay` alongside a backend plugin such as
[`org-relay-vikunja`](https://github.com/cashpw/org-relay-vikunja), then
register a source in `org-relay-sources`. The example below maps Vikunja's
`1`-`5` priorities onto Org's default alphabetical priorities (`A`, `B`, `C`):

```elisp
(use-package org-relay
  :hook (org-trigger . org-relay-sync-item-at-point-maybe)
  :config
  (require 'org-relay-vikunja)
  (setq org-relay-sources
        (list
         (org-relay-source-create
          :name 'vikunja
          :backend (org-relay-vikunja-create
                    :url "https://todo.example.com"
                    :token (lambda () (getenv "VIKUNJA_TOKEN")))
          :target "~/org/vikunja.org"
          :default-container "Inbox"
          :map '(:priority ((5 . ?A) (4 . ?A) (3 . ?B) (2 . ?C) (1 . ?C)))))))
```

To mirror nested remote projects as nested Org headings instead of a flat file,
pass a function to `:target` using `org-relay-container-path`:

```elisp
:target (lambda (item ctx)
          (list :file "~/org/vikunja.org"
                :outline-path (org-relay-container-path
                               (org-relay-item-container-id item) ctx)
                :create-missing t))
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
| `org-relay-sync-all-async` | Asynchronously sync every source in `org-relay-sources` without popping `*org-relay-report*` |
| `org-relay-sync-source` | Sync one named source (`C-u` forces a full resync) |
| `org-relay-sync-source-async` | Asynchronously sync one named source (`C-u` forces a full resync) |
| `org-relay-auto-sync-mode` | Global minor mode scheduling periodic background syncs per source `:sync-interval` |
| `org-relay-status` | Display per-source auto-sync schedule, failures, pauses, and queued trigger counts in `*org-relay-status*` |
| `org-relay-auto-resume` | Clear auth-pause/backoff and immediately run an async sync |
| `org-relay-sync-item-at-point` | Sync the linked heading at point (`C-u` overrides conflict policy) |
| `org-relay-sync-item-at-point-maybe` | Hook-safe wrapper for `org-trigger-hook` that skips repeat recursion and read-only or non-status-owned sources, and warns instead of aborting when offline |
| `org-relay-push-new-at-point` | Export an unlinked heading to a remote source (`C-u` prompts for a container) |
| `org-relay-delete-at-point` | Ask for confirmation, delete remotely, and strip sync properties locally |
| `org-relay-unlink-at-point` | Remove `:RELAY_REF:` and `:RELAY_BASE:` locally without touching the remote item |

### Background auto-sync

Set `:sync-interval` (in seconds) on any source in `org-relay-sources` and
enable `org-relay-auto-sync-mode` to run periodic non-blocking background
syncs:

```elisp
(use-package org-relay-auto
  :commands (org-relay-auto-sync-mode org-relay-status org-relay-auto-resume)
  :custom
  (org-relay-auto-agenda-catch-up t))
```

`org-relay-auto-sync-mode` schedules per-source one-shot timers, binds
`org-relay-save-buffers` to `:unmodified` and `org-relay-push-budget-seconds`
to `15`, defers Stage 5 application while a minibuffer or a modified target Org
buffer is active, coalesces overdue timers after system sleep/wake, backs off
exponentially on transient errors, and pauses sources on auth errors until
`org-relay-auto-resume` or a clean manual sync succeeds.

### Large Org vaults

By default `org-relay` scans your `org-agenda-files` (plus sibling archive
files). If your Org directory holds thousands of files and you already use
`org-mem`, switch to the included `org-mem` locator so scans stay fast:

```elisp
(require 'org-relay-org-mem)
(setq org-relay-locator (org-relay-locator-org-mem))
```

### After-sync hooks

Add functions to `org-relay-after-sync-functions` to run post-processing,
agenda refreshes, notifications, or version-control commits after a live batch
sync. Each function receives `REPORTS`, a non-empty list of report plists (one
per source from `org-relay-sync-all`, or a single-element list from
`org-relay-sync-source`). The hook runs once after `org-relay` finalizes
buffers and writes cursors; it skips dry runs, empty `org-relay-sources`, and
`*-at-point` commands.

Each report includes `:saved-files` (canonical disk paths written by
`org-relay`, including archive files) alongside `:applied`, `:conflicts`,
`:errors`, `:warnings`, and `:unsaved-buffers`. Pass a numeric depth to
`add-hook` to order file edits before UI refreshes or commits, and deduplicate
`:saved-files` across `REPORTS` when sources share a file:

```elisp
(defun my/org-relay-refresh-agenda (reports)
  "Refresh open Org Agenda buffers when any synced source changed."
  (when (seq-some (lambda (r)
                    (or (plist-get r :applied) (plist-get r :saved-files)))
                  reports)
    (org-agenda-redo-all)))

(add-hook 'org-relay-after-sync-functions #'my/org-relay-refresh-agenda 50)
```

Call `add-hook` in `:init` or `:config` rather than `use-package :hook`, which
appends `-hook` to unbound names and emits a wrong autoload for `-functions`
hooks. In Doom Emacs, quote the symbol and pass a function
(`(add-hook! 'org-relay-after-sync-functions #'my/fn)`), because `add-hook!`
appends `-hook` to unquoted names and its body shorthand discards `REPORTS`.

## Available backends

- [`org-relay-vikunja`](https://github.com/cashpw/org-relay-vikunja) syncs Org
  TODO headings with Vikunja tasks and project hierarchies
- [`org-relay-ics`](https://github.com/cashpw/org-relay-ics) pulls read-only
  RFC 5545 `.ics` calendar feeds and local `.ics` files into Org headings
- [`org-relay-gcal`](https://github.com/cashpw/org-relay-gcal) syncs Org
  headings two-way with Google Calendar API v3 using a rolling event window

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
| `org-relay-backend-begin-run` / `end-run` `(backend)` | Optional | Run-lifecycle hooks for per-run caching such as resolved tokens |
| `org-relay-backend-list-containers-async` / `pull-async` / `get-async` | Optional | Non-blocking read methods taking `on-success`/`on-error` callbacks and returning a cancel thunk (default to sync delegation) |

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
| `org-relay.el` | Configuration options, cursor cache, sync/async orchestrator, report buffer, and interactive commands |
| `org-relay-auto.el` | Optional background periodic sync minor mode (`org-relay-auto-sync-mode`), wake/backoff scheduler, and `*org-relay-status*` view |

## Development

```sh
make check
make check PACKAGE_LINT_DIR=/path/to/package-lint
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
