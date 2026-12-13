# ClearHead Core architecture

This document describes the internal architecture of the `clearhead_core` crate.
For platform-level systems, executable composition, external tools, and durable
stores, see the platform's [Structurizr workspace][Structurizr]. For runtime
event order, see the platform [workflow diagrams][Workflows].

## Boundary

Core is a host-neutral decision library. It owns the domain model, semantic
configuration, representation codecs, reference resolution, publication, and
the decisions behind workspace mutations and calendar reconciliation. It does
not discover files, inspect directories, read environment variables, acquire
locks, or deliver effects.

The governing rule is:

> **Core decides; adapters observe and deliver.**

A host supplies explicit evidence:

- resource inventories and immutable byte snapshots;
- resource revisions and expected-presence facts;
- workspace scope and mount identity;
- typed mutation or synchronization requests.

Core parses that evidence, applies policy, and returns a typed outcome paired
with an `EffectBatch`. An adapter validates the batch's preconditions (a
per-resource revision compare-and-swap) and delivers the effects; a precondition
conflict or delivery failure means the caller reloads and recomputes. Core keeps
no speculative next-state: files remain the truth, so a driver simply re-reads.

The native implementation of observation and delivery is the `filesystem`
module of the sibling `clearhead_cli` crate. Neovim, operating-system paths,
calendar networking, and query-engine hosting are outside this crate.

## Internal organization

| Responsibility | Primary source |
|---|---|
| Entities, lifecycle, diff, filter, and update semantics | `src/domain/` |
| UUID, prefix, alias, and path reference policy | `src/reference.rs` |
| Host-neutral semantic configuration | `src/config.rs` |
| `.actions` parsing, trust, linting, formatting, and patching | `src/workspace/actions/` |
| Charter, sidecar, template, and archive representations | `src/workspace/` |
| Recurrence, VTODO codecs, reconciliation, and deviations ([how calendar sync works](calendar-sync.md)) | `src/workspace/calendar/` |
| Snapshot-to-workspace assembly and diagnosis | `src/workspace/store/` |
| Logical resources, revisions, preconditions, and effects | `src/workspace/resource.rs` |
| Multi-operation transaction planning | `src/workspace/transaction.rs` |
| Deterministic RDF dataset projection and serialization | `src/rdf/` |
| Host-neutral telemetry records | `src/telemetry.rs` |

These are ownership roots, not an exhaustive file index. Module declarations
and generated Rust documentation are the detailed source map.

## Domain and representations

`DomainModel` is Core's canonical in-memory semantic interpretation. Durable
authority remains outside Core in the plaintext workspace observed by a host.
Those statements are complementary: the workspace owns persisted facts, while
the typed model owns their meaning during computation.

Core maps between the model and several representations:

- `.actions` source for executable Action facts;
- charter Markdown and JSON sidecar content;
- iCalendar components for Plan and Action interoperability;
- deterministic RDF quads and serializations for publication.

A representation is not automatically authoritative. In particular, RDF is a
replaceable publication, while calendar resources participate through explicit
reconciliation policy. Normative format and workspace behavior belongs in the
[specifications][Specifications], not in this implementation document.

## Resource/effect protocol

Core and delivery adapters communicate through
`clearhead_core::workspace::resource`:

- `WorkspacePath` and `ResourceLocation` identify logical resources without
  probing a host filesystem.
- `ResourceSnapshot` contains bytes already observed by a host.
- `ResourceRevision` is opaque concurrency evidence.
- `ResourcePrecondition` records the revision or absence expected at delivery.
- `Effect` describes a logical write, remove, or move.
- `EffectBatch` groups effects with their preconditions and validates their
  internal consistency (every affected resource carries a precondition).
- A mutation verb returns a plain `(EffectBatch, outcome)`; the effects are
  applied in additive order (writes and moves before removals) so an interrupted
  multi-file delivery leaves a recoverable duplicate, never a hole.

Path values may occur as inert source-location or representation data. Calling
filesystem APIs on those values is an adapter responsibility.

## Dependency direction

`clearhead_core` must not depend on the native adapter or either executable.
The intended dependency direction is:

```text
clearhead_cli ── (cli / lsp / mcp frontends ─> filesystem + query) ─> clearhead_core
other host adapter ───────────────────────────────────────────────────┘
```

Hosts may also invoke Core directly for pure calculations. Core must never name
or invoke those downstream hosts.

## Fitness checks

The boundary is protected by repository gates:

- the crate boundary keeps Core filesystem-free by construction: it does not
  depend on the effectful crate, so the compiler enforces the purity a
  source-gate script once policed by hand;
- `scripts/wasm-dependency-gate.sh` rejects native-only dependencies from
  Core's portable dependency graph;
- the workspace build checks Core without default features;
- tests exercise decisions from supplied snapshots and effects rather than
  requiring native delivery.

When new behavior needs filesystem state, the adapter should observe that state
and pass a typed fact into Core. Do not add a convenient probe to Core and treat
it as an exception to the boundary.

[Specifications]: https://github.com/ClearHeadToDo-Devs/specifications
[Structurizr]: https://github.com/ClearHeadToDo-Devs/platform/tree/main/structurizr
[Workflows]: https://github.com/ClearHeadToDo-Devs/platform/blob/main/docs/workflows.md
