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

## Frontmatter field contract

Charter `parent`, charter `objectives` entries, and objective `parent` use a
field-specific contract. They accept aliases, a complete bare UUID (hyphenated
or compact 32-hex), or a quoted `#` UUID reference. For example, these are three
supported ways to name the same parent when its alias is `work`:

```yaml
parent: 01951111-cfa6-718d-b303-d7107f4005b3
```

```yaml
parent: '#01951111-cfa6-718d-b303-d7107f4005b3'
```

```yaml
parent: work
```

This allowance comes from specification v0.10.0's
[charter Optional Frontmatter](https://github.com/ClearHeadToDo-Devs/specifications/blob/v0.10.0/charters.md#optional-frontmatter)
(parent uses reference syntax **or the UUID of the parent**) and
[objective Optional Frontmatter](https://github.com/ClearHeadToDo-Devs/specifications/blob/v0.10.0/objectives.md#optional-frontmatter)
(objectives are named by alias or id, as charter parents are). The general
[Writing a UUID reference](https://github.com/ClearHeadToDo-Devs/specifications/blob/v0.10.0/reference_syntax.md#writing-a-uuid-reference)
rule supplies the quoted `#` form. The explicit decision recorded below resolves
how these provisions apply together; this is not an agent-selected persisted
format or a UUID-before-alias fallback in the canonical resolver.

`match_frontmatter_reference` implements this field rule for domain hierarchy
and objectives, RDF `partOf` and inherited `base` conditions, archive parent
resolution, and doctor ancestry. It does not change authored `.actions` or
alias-path reference syntax. CLI argument compatibility remains separate, as
described below. Full and short sigil references accept only the grammar's
hyphenated UUID or contiguous hex forms, not braced UUIDs or `urn:uuid:` forms.

There is **no migration** of existing full bare UUID parent fields to `#`.
They remain valid, and archive materialization continues to write a YAML-safe
full bare UUID; an already materialized parent needs no rewrite. Bare short
prefixes are **not** UUID identities in these fields: they match only an alias.
The pre-sigil implementation did accept bare short UUID parents, so an old file
relying on that behavior no longer links by UUID. This change does not restore
that behavior or add short-prefix support; it also does not add a diagnostic or
automatic rewrite for those old fields. W018 diagnostics remain step 3.

An unquoted `parent: #uuid` is a YAML comment, not a UUID value. Quote the `#`
form as above. Detecting such comments is outside this step; a step 3 lint may
flag them. Parsing must not guess a parent from comment text.

`crates/clearhead-core/tests/archive_parent.rs` covers the supported parent
forms across hierarchy, paths, filters, RDF and archival, objective references,
UUID-sigil grammar boundaries, bare-prefix alias behavior, and preservation of
existing bare full UUID parents.

### Review decision record (6#1, 6#2)

The following approval provenance was supplied in the human/orchestrator notes
for review session `20261129-224741/6` and is recorded here to make the contract
and the historical test commit's rationale auditable:

- **2026-11-29T23:10:48Z, agent-facilitator, iteration 1:** directed the field
  matcher to retain full bare UUIDs, aliases and `#` references; restore archive
  writes to bare full UUIDs; and cover hierarchy, objectives, archive round
  trips and RDF. The supplied instruction explicitly said: "Tests first, in a
  separate test(...) commit that fails, then the fix as fix(...)." This is the
  approval referred to by test commit `9fa7f97`, not an independent design
  decision made by those tests.
- **2026-11-30T00:50:27Z, agent-facilitator, iteration 2:** relayed Darrion's
  answer to `=frontmatter-uuid-ref`: **(b)**. Keep full bare UUIDs and quoted
  `#uuid` in frontmatter; elsewhere bare means alias (subject to the deferred
  CLI compatibility boundary). Do not migrate full bare UUIDs or add bare
  short-prefix support to `parent`. Leave unquoted YAML comments out of scope
  for this step. The same feedback confirmed the split of mixed commit
  `2cb5047` into a test-extraction refactor, tests-only red commit naming its
  failing tests, and production fix, and required rejecting braced and
  `urn:uuid:` forms after `#`.

That split is already present as `ea96b6f` (test extraction), `9fa7f97`
(tests-only regressions, with failing test names in its message), and `182c734`
(production fix). The current review adds boundary coverage and this decision
record, not another syntax change or a rewrite of that historical approval.
The new boundary tests pass against the existing implementation, and each new
commit is gated with the full suite.

## Deferred consumers

CLI arguments and unique short-ID display are Decision 65 step 4, not this
change. Existing argument selectors, Plan argument filters and scoped calendar
conflict choices use `reference::legacy` as an explicit compatibility boundary
for their existing UUID-before-alias behavior. Authored reference resolution
and predecessor scopes do not use that adapter. Remove the compatibility
boundary when migrating those argument contracts; do not reintroduce fallback
in the canonical resolver. W018/W011 diagnostics remain step 3.
