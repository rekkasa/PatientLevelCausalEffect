# Agent Instructions — PatientLevelCausalEffect

## 1. Context Loading & File Navigation (Mandatory First Step)

1. **Load only `.project/overview.qmd` first.** At the start of any task, read `.project/overview.qmd` as your sole project reference and nothing else. Do **not** preload other files (`README.md`, `DESCRIPTION`, `.project/OBJECTIVES.md`, `.project/TASKS/*`, `R/*`, `tests/*`, etc.) or run exploratory directory listings or repository searches up front.
2. **Load additional files only on demand.** After reading `.project/overview.qmd`, open only the specific source, SQL, test, or task files required for the task at hand.
3. **Locate files from `.project/overview.qmd` — do not search.** Use the codebase map, relative links, and `tests/testthat/test-<module>.R` naming convention in `.project/overview.qmd` to go directly to the files you need instead of searching the repository with `find`, `glob`, `grep`, or directory scans.
4. **Fallback when a file is not in `.project/overview.qmd`.** Only if a needed file cannot be located through `.project/overview.qmd`, search the repository for it—and **explicitly inform the user in the process** (noting which file was not listed or was mislocated in `overview.qmd`).

## 2. Project Conventions

- **Style (OHDSI HADES-aligned R):**
  - Use `camelCase` for functions, arguments, and variables; `PascalCase` for R6/S4 classes and `R/*.R` filenames.
  - Use tabs for indentation.
  - Qualify non-base package calls explicitly (`pkg::fn()`) and use `rlang::abort()` for error signaling.
  - Document functions with `roxygen2` markdown syntax and keep tests in `tests/testthat/` using `testthat` edition 3 (1-to-1 `test-<module>.R` structure).
- **Environment & Dependencies:**
  - `.Rprofile` activates `renv` automatically when running R from the package root.
  - Declare package dependencies in `DESCRIPTION`. Do not modify `renv.lock` unless explicitly requested.
- **Workspace Hygiene:**
  - `.project/` is ignored by `.Rbuildignore`. Keep planning notes, task specs, and validation write-ups inside `.project/` rather than adding scratch files to the package root.

## 3. Architecture & Safety Guardrails

Respect all design decisions and invariants documented in `.project/overview.qmd`, especially:

- **Sign convention:** `plce` is always comparator risk minus target risk (`mu0 - mu1`), with target encoded as `1L` and comparator as `0L`.
- **Non-mutating data stores:** Never mutate a caller-owned `PlceData` / Andromeda store during fitting or prediction.
- **Logging hygiene:** Emit operational logs via the shared `ParallelLogger` helpers using allowlisted metadata only—never log connection details, subject/row IDs, dates, or model payloads; never silently configure global log appenders.
- **Fit boundaries:** Keep fit output directories new or empty, and commit in-memory fitted state only after all components succeed.

## 4. Verification & Keeping `overview.qmd` Current

- Use the dev commands in `.project/overview.qmd` to run targeted or full tests (`devtools::test()`), regenerate docs (`devtools::document()`) whenever roxygen2 comments or exports change, and run `devtools::check()` when appropriate.
- **Maintain `.project/overview.qmd` as the source of truth:** Whenever a change adds, renames, or removes files, modifies exported APIs, or alters architecture or invariants, update `.project/overview.qmd` in the same change so future agents can continue locating everything from it directly.
