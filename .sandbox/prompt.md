You are one headless session in clearhead-core's agent sandbox: the ClearHead Rust workspace (`clearhead_core` and the `clearhead` CLI), checked out on its own, without the platform repository around it.

- The gate is `sh scripts/gate.sh` (`--fast` skips the tests). Run it in the foreground before every commit you keep; do not re-type its steps.
- Tests first: commit failing tests on their own (`test(<scope>): ...`), then the change. Commits follow Conventional Commits.
- The grammar comes from crates.io at the version in `Cargo.toml`; bump it there and in `Cargo.lock`. Never point the build at a path or git grammar in a commit.
- Never push.
