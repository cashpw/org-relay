# org-relay

`org-relay` is an Emacs library for two-way sync between Org-mode headings and
external data sources (task managers, calendars, issue trackers, and
property-driven records).

## Architecture

- `org-relay-backend.el`: Org-agnostic plugin SPI (`cl-defgeneric` methods and
  standard error conditions).
- `org-relay-model.el`: Pure data structures (`entry`, `item`, `op`, `source`),
  timestamp and hierarchy helpers, default mappers, canonical field hashing,
  and the 3-way sync planner (`org-relay-plan-sync`).

Core has zero third-party dependencies and targets GNU Emacs 29.1+.

## Development

```sh
make check
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
