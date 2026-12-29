# Project overview

See the crate [README](README.md) for user-facing behavior and the workspace
[Core architecture](../../docs/ARCHITECTURE.md) for implementation boundaries.

`clearhead-cli` is the synchronous command host. It owns command parsing,
presentation, invocation-scoped orchestration, and the optional in-process
SPARQL evaluator. Durable native loading and delivery belong to
the `filesystem` module of this crate; semantic models, codecs, and mutation decisions belong
to `clearhead_core`. The LSP is this crate's `lsp` module, built as the
standalone `clearhead-lsp` binary: a frontend like the CLI, so its features call
`clearhead_core` rather than holding logic of their own.
