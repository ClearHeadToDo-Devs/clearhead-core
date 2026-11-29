# UUID-sigil reference resolution

Core implements Decision 65 step 2 against specification v0.10.0
(`reference_syntax.md`, “Writing a UUID reference” and “Matching Rules”) and
registry grammar `tree-sitter-actions =0.14.0`.

The syntax selects the namespace, not a precedence search:

- `#deadbeef` matches UUIDs only. Full UUIDs and prefixes of 4–32 contiguous
  hex digits match case-insensitively. A malformed `#` reference is invalid
  syntax, including when there are no candidate entities or workspaces.
- `deadbeef` matches aliases only, even if it looks like a complete UUID.
  Aliases are exact and ASCII case-insensitive. Titles, Action names and Plan
  summaries are not references; Plans have no aliases.
- `deadbeef/sub` is an alias path. UUID references stand alone, never as path
  segments. Type prefixes still restrict the candidate set (`p:#deadbeef`).
- Multiple matches are ambiguous, including matches across entity types.
  Neither UUID nor alias lookup falls back to the other namespace.

The predecessor codec reads the grammar's `<#...` form, retaining `#` in
`raw_ref`. It records complete UUID identities directly; prefix and alias
resolution needs a candidate scope. Formatting preserves the sigil. Habit
stamping also writes rebased internal predecessors with `#`, so a subsequent
parse retains their identity rather than treating them as aliases.

Resolver unit tests and generated invariants cover namespace separation,
hex aliases in paths, ambiguity, invalid syntax and predecessor round trips.
The CLI's `snapshots_from_examples` resolves the specification's
`with_short_uuid` fixture against its parsed Actions before snapshotting, so
its snapshot records successful short UUID, full UUID and alias resolution.

## Deferred consumers

CLI arguments and unique short-ID display are Decision 65 step 4, not this
change. Existing argument selectors, Plan argument filters and scoped calendar
conflict choices use `reference::legacy` as an explicit compatibility boundary
for their existing UUID-before-alias behavior. Authored reference resolution
and predecessor scopes do not use that adapter. Remove the compatibility
boundary when migrating those argument contracts; do not reintroduce fallback
in the canonical resolver. W018/W011 diagnostics remain step 3.
