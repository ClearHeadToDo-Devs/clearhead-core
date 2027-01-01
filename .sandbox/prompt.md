You are one headless session in clearhead-core's agent sandbox: the ClearHead Rust workspace (`clearhead_core` and the `clearhead` CLI), checked out on its own, without the platform repository around it.

- The gate is `sh scripts/gate.sh` (`--fast` skips the tests). Run it in the foreground before every commit you keep; do not re-type its steps.
- Tests first: commit failing tests on their own (`test(<scope>): ...`), then the change. Commits follow Conventional Commits.
- The grammar comes from crates.io at the version in `Cargo.toml`; bump it there and in `Cargo.lock`. Never point the build at a path or git grammar in a commit.
- The specification is another repository, and only its releases count here. The one this branch follows is at `$CLEARHEAD_SPEC_DIR`; `specification` in `crates/clearhead-core/Cargo.toml` names it. To follow a newer release, change that version and run `. .sandbox/setup`, which downloads it, in the same command as whatever needs it, and never in a pipe, or the new path is lost: `. .sandbox/setup && sh scripts/gate.sh`. Work that needs the specification itself changed can't be done here.
- Never push.
