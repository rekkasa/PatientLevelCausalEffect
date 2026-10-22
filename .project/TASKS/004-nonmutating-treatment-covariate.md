# Batch 004 - Non-mutating Treatment Covariate

**Status:** Implemented

## Objective

Change internal `addTreatmentAsCovariate()` so it preserves the caller-owned
`PlceData` object and returns an independently backed copy containing the
treatment covariate and metadata.

## Implementation

- Add internal `copyPlceData()` support in `R/PlceDataClass.R`.
- Copy the complete Andromeda store with `Andromeda::copyAndromeda()`.
- Preserve population, outcomes, study settings, and object-level metadata.
- Close partially constructed copies on failure.
- Apply treatment covariate writes only to the copied object.
- Close the copied object if treatment preparation or table writes fail.
- Leave the original object open and unchanged in all cases.

## Contract

- `addTreatmentAsCovariate(data)` accepts an open valid `PlceData` object.
- It returns a new open `PlceData` backed by an independent store.
- The returned object contains the treatment covariate with ID `999`, analysis
  ID `999`, and name `"Treatment"`.
- Existing validation, collision checks, sparse encoding, and transaction
  rollback behavior remain in force.
- The caller owns and must close both the input and returned objects.

## Authorized Files

- `R/PlceDataClass.R`
- `R/TreatmentCovariate.R`
- `tests/testthat/test-plce-data.R`
- `tests/testthat/test-treatment-covariate.R`
- `.project/docs/specs/003-add-treatment-as-covariate.md`
- `.project/TASKS/003-add-treatment-as-covariate.md`
- `.project/TASKS/004-nonmutating-treatment-covariate.md`

No dependency, export, or `NAMESPACE` changes are required.

## Verification

- Test independent copying for in-memory and Andromeda-backed population and
  outcome slots.
- Test treatment rows and metadata on the returned object.
- Test that the original object remains unchanged and usable.
- Test collision, validation, repeated-call, and rollback behavior.
- Test cleanup of failed temporary copies.
- Run focused treatment-covariate tests and the full package test suite.
