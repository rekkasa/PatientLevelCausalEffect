# Batch 003 - Add Treatment as Covariate

**Status:** Superseded by Batch 004

The in-place mutation contract in this task is superseded by
`.project/TASKS/004-nonmutating-treatment-covariate.md`. The implementation
must leave caller-owned `PlceData` unchanged and return an independent copy.

## Objective

Implement internal `addTreatmentAsCovariate()` to add the current binary
treatment assignment as FeatureExtraction-compatible sparse covariate data,
with fixed IDs and metadata, strict validation, collision rejection, and
atomic in-place mutation.

## Function specifications

- `.project/docs/specs/003-add-treatment-as-covariate.md`
  - Implement only `addTreatmentAsCovariate(data)`.
  - The function remains internal and must not alter `NAMESPACE`.

## Dependencies

Existing and available:

- `PlceData`
- `validatePlceData()`
- `collectTable()`
- `validateRowIds()`
- `validateBinaryValues()`
- Andromeda-backed FeatureExtraction tables
- `Andromeda`

The existing `validatePlceData(data, purpose = "prediction")` supports
single-arm populations, as required here.

## Authorized files

- `R/TreatmentCovariate.R` - new focused implementation file.
- `tests/testthat/test-treatment-covariate.R` - new test file.

No changes to `NAMESPACE`, `DESCRIPTION`, existing specifications, or the
function index.

## Implementation constraints

- Follow HADES style:
  - camelCase R identifiers.
  - Explicit package namespaces.
  - `<-` assignment.
  - Actual tab indentation.
  - Named arguments for multi-argument calls.
  - No `library()` or `require()` calls.
- Keep the function internal and unexported.
- Mutate the supplied open `PlceData` object in place.
- Return the same object backed by the same open Andromeda store.
- Validate all inputs and collisions before mutation.
- Require exact canonical schemas for `covariates`, `covariateRef`, and
  `analysisRef`.
- Use covariate and analysis ID `999` and metadata name `"Treatment"`.
- Add sparse value rows only for treatment `1L`.
- Preserve all existing rows and metadata.
- Do not modify population, outcomes, study settings, or object-level metadata.
- Ensure all three table updates are atomic, including rollback when a write
  fails.
- Do not close or copy the supplied store.

## Acceptance criteria

- Valid two-arm data succeeds and returns the identical open `PlceData` object.
- Mutations are observable through the original input object.
- Exactly one covariate row is added for each treated population row.
- No rows are added for treatment-zero population rows.
- All-zero populations still receive both reference rows.
- All-one and single-arm populations are accepted.
- Added metadata exactly matches the specification.
- Existing covariate rows and metadata remain unchanged.
- Row matching uses row IDs, never physical table order.
- Invalid objects, closed stores, malformed schemas, invalid treatment values,
  invalid IDs, and duplicate IDs are rejected.
- All reserved IDs and `"Treatment"` name collisions are rejected.
- Repeated invocation is rejected.
- Validation failures leave all three tables unchanged.
- Simulated failures during each table update roll back all treatment-related
  changes.
- Failed operations leave the store open.
- Existing package tests remain unaffected.
- No export or dependency changes are introduced.

## Completion requirements

- Add the internal function with appropriate roxygen documentation.
- Add testthat coverage for successful mutation, arm boundaries, validation,
  collisions, repeated invocation, and atomic rollback.
- Verify the implementation and tests conform to HADES style.
- Run the relevant test file and full package test suite after implementation.
- Report any unavailable database-dependent verification separately.

## Out of scope

- Copying `PlceData`.
- Changing treatment assignments.
- S-learner fitting or prediction.
- Treatment interactions.
- Dynamic identifier selection.
- Temporal or aggregated covariate support.
- Repairing or overwriting conflicting metadata.
- Changes to specifications, function indexes, or architecture.
