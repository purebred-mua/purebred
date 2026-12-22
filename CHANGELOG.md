# Changelog

User-visible changes to Purebred are recorded here. Entries under Unreleased
will be assigned a version and date when the first release is prepared.

## Unreleased

### Added

- An About dialog (`F1`) showing the application version, authors and release
  contributors.
- Mutt-inspired terminal interface for searching and browsing email threads
  using notmuch.
- Tag management for messages and threads, including bulk changes and undo/redo.
- Message composition in an external editor, replies, group replies,
  forwarding, and draft support.
- Sending mail through a configurable sendmail-compatible program.
- Attachment browsing, saving, opening with external programs, and piping to
  commands.
- Address completion using Mutt alias files.
- Type-checked Haskell configuration with custom keybindings, themes, and
  plugins, automatically recompiled through Dyre when changed. This design
  catches type errors before running the configuration. Compiling configuration
  requires GHC and access to the Purebred library and any configured plugin
  libraries.
- Plugin hooks for startup configuration and processing outgoing messages.
  Hook and capability types support compile-time checks; explicit capability
  annotations can reject plugin upgrades that require broader access.
- In-message text search and contextual keybinding help.
- Configurable thread search ordering via `confNotmuch . nmThreadSort`,
  including newest-first (the default) and oldest-first, with the current
  order shown in the thread-list status bar. Press `o` in the thread list to
  cycle through the orders and refresh the search, or bind the exported
  `cycleThreadSort` action to another key.

### Known limitations

- Purebred is still in development and is not ready for serious use.
- OpenPGP and S/MIME support are not yet implemented.
