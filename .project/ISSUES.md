# Implementation Issues

## 2026-10-06 — Public naming convention conflict

- Checklist item: Phase 1 items 5–13, public constructor/function names.
- The task plan specifies snake_case names such as
  `create_cate_study_settings()` and `get_db_cate_data()`.
- `.project/OBJECTIVES.md` requires public HADES-style camelCase names,
  including `createCateStudySettings()` and `getDbCateData()`.
- These conventions conflict; implementation was not started to avoid
  guessing which public API is approved.

## 2026-10-07 — Cycle 3 test deadlock for foundation task

- Cycle 1 was blocked by the missing `testthat` environment dependency; the
  environment was repaired before Cycle 2.
- Cycle 2 found five code bugs; the Bugfixer addressed validation, table
  access, SQL parameter rendering, and local table assignment.
- Cycle 3 still fails in `new_plce_data()` and `getDbCateData()` because valid
  fixtures are rejected for `integer64` row-ID contract checks.
- The absolute three-cycle test limit has been reached; no Cycle 4 is allowed.

## 2026-10-07 — Settings/validation task Cycle 3 test stop

- Cycle 1 found three bugs in interaction IDs and canonical `covariateRef`
  handling; Cycle 2 found three follow-up bugs, all fixed.
- Cycle 3 has no remaining code bugs; targeted and full-suite reruns verify the
  fixes.
- Three pre-existing extraction tests still abort at event start because
  operational event metadata is rejected; the three-cycle limit is reached.
