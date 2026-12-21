# Agent Instructions (`cl-LILAC/cadrlet`)

`cadrlet` is the console-only Common Lisp tool/client in the LILAC constellation.

## Engineering Rules

1. **Work in a dedicated git worktree** on a feature branch; never edit directly on `main`.
2. Keep dependencies minimal, run all unit/integration checks before merging, and avoid leaking private hostnames or credentials into public commits.

## Generix Handbook (Required on Every Change)

Whenever you add, modify, refactor, or remove user-visible behavior, apps, commands, settings, keybindings, Lisp APIs, wire protocols, or host/OS tools:

1. Check drift in the sibling [`cl-LILAC/generix-handbook`](https://github.com/cl-LILAC/generix-handbook) checkout (`make drift`, `make drift-os`, `make drift-repo REPO=<repo>`, or `bin/lilac-handbook which ...`).
2. Update, add, refactor, or remove the affected chapters under `generix-handbook/pages/` (plus `covers`, typed refs, `command-lines.sexp`, and `INVESTIGATIONS.md` when applicable) following `generix-handbook/CONTRIBUTING.md`.
3. Verify with `make test lint` and `make check` (plus the relevant volume/integration tests). Only advance a chapter's `verified` commit after running its checks against that revision.

Use `make drift-repo REPO=cadrlet` in `../generix-handbook` to catch any affected chapters or command references.

## Post-Merge Packaging

- If a merged change affects binaries or tools shipped in a LILAC OS host or desktop generation, prepare and preflight the next Herbarium generation via `../lilac-os/scripts/lilac-release` and **ask for explicit operator confirmation before publishing**.
