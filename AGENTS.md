# AGENTS.md

## Context Hygiene

Do not preload `.project/` files or scan `R/` and `src/` upfront. Read only what the current task requires, using the lookup order below.

## When to Read What

1. **Always start here for unfamiliar tasks:**
   - Read `.project/ARCHITECTURE.md` first when orienting to the package, planning non-trivial changes, or tracing how subsystems connect.
   - Skip it for isolated, self-contained edits (e.g., a typo fix or a single-function bug where you already have the file and line).

2. **Locating functions, classes, or signatures:**
   - Search `.project/SYMBOLS.md` (e.g., via grep/search) instead of scanning `R/`, `src/`, or `NAMESPACE`.
   - Do **not** read `.project/SYMBOLS.md` in full unless the task requires a package-wide API audit.
   - Never hand-edit `.project/SYMBOLS.md`.

3. **Checking rationale or past trade-offs:**
   - Read `.project/DECISIONS.md` only when:
     - changing public APIs, class structures, or core invariants,
     - questioning why something is implemented a certain way, or
     - evaluating a refactor that might reintroduce a rejected approach.

4. **Verifying contracts and behavior:**
   - Read `DESCRIPTION` and `NAMESPACE` only for dependency, export, or metadata tasks.
   - Read relevant files in `tests/testthat/` before modifying behavior to see executable specs.
   - Read `vignettes/` only when changing user-facing workflows or documentation.

## Maintaining `.project/` Docs

Invoke the `r-package-overview` skill to update `.project/` **only** when a task introduces:
- new or renamed exported symbols, or changed function signatures,
- structural changes to conceptual layers, entry points, data flow, or invariants, or
- a consequential design decision worth recording.

Do **not** run `r-package-overview` for routine refactors, internal cleanups, or typo fixes.
