# Code Implementation Plan: Prediction Schema Alignment

**Status:** Proposed

## Overview

Allow predictions on independently extracted OMOP cohorts when valid sparse
covariate references differ from the training reference. Align at the outcome
model adapters so S-, T-, and X-learners benefit through their existing
`predict()` methods. glmnet will receive a sparse matrix in fitted column order;
PatientLevelPrediction (PLP) will receive an aligned covariate view in its usual
Andromeda-backed format.

The current exact-set check in the adapters rejects both missing and unexpected
IDs. For example, a model fitted with `101, 102` cannot score a valid cohort
with `101, 103`, even when feature `102` is absent under the same extraction
definitions. The new behavior must produce the same result as scoring that
cohort with the original reference, `102` all zero, and `103` omitted.

## Assumptions and scope

- Train and prediction data must use compatible covariate definitions and
  encodings. IDs are the cross-cohort feature keys. Check contradictions in
  available metadata; a match does not prove that the extraction settings,
  vocabulary, or site data coverage are equivalent.
- A fitted ID absent from the prediction reference is eligible for an implicit
  zero unless its fitted analysis explicitly declares `missingMeansZero = "N"`.
  When metadata is unavailable, including for existing ID-only references, use
  the package's existing sparse-zero convention. This applies to whole missing
  features; preserve existing treatment of omitted rows for features present in
  the reference. Alignment must not rewrite recorded values, including `NA`;
  existing backend value validation still applies.
- Do not impose a minimum overlap threshold. An empty prediction reference must
  be a valid, typed zero-row table, with no dangling covariate rows. If all
  absent features are eligible for zero, an empty or disjoint reference can be
  scored with zero contributions from those features.
- Keep PLP's settings opaque. Its built-in Cyclops predictor already joins
  coefficients by ID, and its matrix predictors use a fitted column map. Align
  the adapter's input on its private copy to give custom PLP predictors the
  fitted reference too, without depending on the predictor name or calling PLP
  internals.
- Limit the change to prediction schema handling. Treatment penalty, glmnet
  lambda selection, learner formulas, extraction, public signatures, and
  serialized model formats are out of scope.

## Language and stack

- **Language:** R 4.3+, using the project's `renv` environment.
- **Existing packages:** R6, Matrix, Andromeda, DBI, dplyr,
  PatientLevelPrediction, rlang, and testthat. No new dependencies.
- **Conventions:** HADES-style `camelCase`, tab indentation, explicit
  namespaces, `rlang::abort()` for validation, and existing lifecycle logging.

## File layout

```text
R/
├── FeatureAlignment.R                  (new)
├── GlmnetOutcomeModel.R                (modify)
└── PlpOutcomeModel.R                   (modify)
tests/testthat/
├── test-feature-alignment.R            (new)
├── test-glmnet-outcome-model.R         (modify)
├── test-plp-outcome-model.R            (modify)
├── test-s-learner.R                    (modify)
├── test-t-learner.R                    (modify)
└── test-x-learner.R                    (modify)
README.md                               (modify)
.project/docs/specs/outcome-model-class.md (modify)
```

Keep `toSparseMatrix()` and its public output unchanged. It still describes the
supplied data's own schema. Keep `createFeatureSchema()`, the strict
`validateFeatureSchema()` helper, and `validatePlceData(featureSchema = ...)`
unchanged. The adapters will use the fitted-schema alignment helpers below
instead of requesting exact equality at prediction.

## Module specs

### `R/FeatureAlignment.R` — New

**Responsibility:** Record the reference used to construct model inputs, check
prediction compatibility, and project a sparse matrix onto fitted columns. All
functions are internal. No caller-owned data is modified.

#### `captureOutcomeFeatures(covariateRef, analysisRef = NULL)`

- **Arguments:** `covariateRef` is a `data.frame` or an Andromeda table with
  `covariateId`. `analysisRef` is a `data.frame`, Andromeda table, or `NULL`.
- **Returns:** A list with `schema` (existing `PlceFeatureSchema`, containing
  sorted numeric `covariateIds`), `covariateRef` (local `data.frame`, rows in
  `schema$covariateIds` order, original metadata columns preserved), and
  `analysisRef` (local `data.frame` or `NULL`). The list is an in-memory
  snapshot independent of the source store.
- **Errors:** Use `createFeatureSchema()` for malformed `covariateRef` and
  invalid or duplicate IDs. If `analysisRef` is present, require a data frame
  with unique, finite, whole-number numeric `analysisId` keys; an empty table
  with those columns is valid. Other metadata columns are optional.
- **Pseudocode:**
  1. Collect `covariateRef` with `collectTable()`; build the existing
     `PlceFeatureSchema` from it. Reorder the reference rows by numeric ID to
     match that schema.
  2. If present, collect and validate the analysis reference. Retain the full
     analysis table for the PLP input, including its non-key columns.
  3. Return the schema and references. Do not consult covariate prevalence or
     model coefficients when deciding which IDs form the fitted schema.

#### `getPredictionFeatureAlignment(fittedFeatures, predictionFeatures)`

- **Arguments:** Both are lists from `captureOutcomeFeatures()`. Always pass
  the exact snapshot retained by the adapter that will score the rows.
- **Returns:** A list containing:
  - `fittedColumnByPredictionColumn`: integer vector in prediction-column
    order; each element is its fitted column index, or `NA_integer_` for a
    prediction-only ID.
  - `missingIds`: numeric fitted IDs absent from the prediction reference, in
    fitted order.
  - `unexpectedIds`: numeric prediction IDs absent from the fitted reference, in
    prediction order.
- **Errors:** `Incompatible feature schema: ...` if available feature metadata
  disagrees or a fitted ID marked `missingMeansZero = "N"` is absent. Identify
  the conflicting field in the error. Do not send feature IDs, names, values, or
  metadata to lifecycle logs.
- **Pseudocode:**
  1. Match the numeric prediction IDs against the fitted IDs and compute the
     missing and unexpected subsets. Never match by column position or display
     name.
  2. For shared covariate IDs, compare `analysisId` and `conceptId` by
     `covariateId` when the field exists and is nonmissing on both sides.
     For analysis IDs referenced by fitted covariates and present in both
     analysis references, compare `domainId`, `startDay`, `endDay`, `isBinary`,
     and `missingMeansZero` by `analysisId`, likewise only where both values
     are available. Compare numeric values by value (integer and double
     equivalents match), and character values as text. Do these checks even
     when the covariate-ID sets are identical. Ignore display names, metadata
     row order, and prediction-only analyses.
  3. Match each missing fitted ID to its fitted `analysisId`. Reject if its
     fitted analysis has `missingMeansZero = "N"`; absent reference tables,
     absent columns, and `NA` flags do not establish this restriction.
  4. Return the mapping and ID subsets. An ID in `covariateRef` with no
     observations for the requested population is still a present feature.

#### `alignSparsePredictionMatrix(dataMatrix, fittedIds, alignment)`

- **Arguments:** `dataMatrix` is the `Matrix::dgCMatrix` from
  `toSparseMatrix()`, `fittedIds` is the fitted schema's ordered numeric ID
  vector, and `alignment` is the result above for the same input matrix.
- **Returns:** `Matrix::dgCMatrix` with unchanged row positions, exactly
  `length(fittedIds)` columns, and `as.character(fittedIds)` as column names.
- **Errors:** Internal preconditions are that mapping length equals input
  column count and matched positions are valid fitted column indices. No
  user-facing schema validation belongs in this helper.
- **Pseudocode:**
  1. If no IDs are missing or unexpected and the mapping is the identity,
     assign the fitted column names and return the input matrix directly.
  2. Otherwise use `Matrix::summary()` to get sparse triplets `i`, `j`, `x`.
     Map each `j` through `fittedColumnByPredictionColumn`; discard triplets
     with no fitted position.
  3. Use `Matrix::sparseMatrix()` with compressed-column representation,
     retained triplets, explicit dimensions `(nrow(dataMatrix),
     length(fittedIds))`, and the fitted names. Explicit dimensions preserve
     trailing or entirely empty columns and patients without covariate rows.
     Use typed zero-length vectors when there are no surviving entries.
     Do not densify, add per-patient zero records, or repeat COO aggregation;
     `toSparseMatrix()` has already combined duplicates.

### `R/GlmnetOutcomeModel.R` — Modify

**Responsibility:** Align both binomial and Gaussian predictions to the exact
columns used by the fitted glmnet model.

- **`fit(data, population, outputDirectory, response = NULL)`** keeps its
  contract (`PlceData`; ordered `data.frame`; character directory; keyed
  `data.frame` or `NULL`; fitted glmnet object returned). Capture the fitted
  snapshot from `sparseData$covariateRef` and `data$analysisRef`. Use
  `featureSchema$schema$covariateIds` for `x` column names. Store the extended
  snapshot privately only after a successful fit and artifact write. Continue
  saving the original ID-only `PlceFeatureSchema` under `featureSchema` in
  `model.rds`; the snapshot is for live prediction, and reloading fitted
  learners remains out of scope.
- **`predict(data, population)`** takes an open `PlceData` and an ordered
  `data.frame` of requested `rowId` values, returning one numeric prediction per
  row. Keep fitted-state, data and row-key checks. Build `sparseData` with
  `toSparseMatrix()` before projection so that invalid values and observation
  IDs missing from the input reference cannot be discarded as extras. Capture
  the prediction snapshot from `sparseData$covariateRef` and
  `data$analysisRef`, compute alignment, and pass the aligned matrix to the
  existing `stats::predict()` call. Use the retained lambda, response link,
  dimension/probability checks, and logging. The fit-only two-column minimum
  must not be applied to the incoming prediction reference.

### `R/PlpOutcomeModel.R` — Modify

**Responsibility:** Provide the fitted reference and filtered sparse covariate
rows via the public `PatientLevelPrediction::predictPlp()` interface.

- **`fit(data, population, outputDirectory)`** keeps its contract (`PlceData`;
  ordered training `data.frame`; character directory; `plpModel` returned).
  Replace ID-only capture with `captureOutcomeFeatures()` using the
  learner-prepared `covariateRef` and `analysisRef` before PLP preprocessing.
  Commit the snapshot along with the model and horizon only after PLP saves
  successfully. Preserve prior state on a failed refit.
- **`predict(data, population)`** takes an open `PlceData` and an ordered
  `data.frame` of requested `rowId` values, returning one binary risk per row:
  1. Keep existing fitted, structure, and row-ID validation. Capture the
     prediction references and compute alignment. Check coverage against
     the **input** reference: use `dplyr::distinct()` and `dplyr::pull()` to
     retrieve only distinct observation `covariateId` values and reject any
     not declared in the input `covariateRef`. Do this before projecting so an
     orphan ID is never mistaken for a valid prediction-only feature.
  2. Create the private `plpData` copy through `createPlpData()` and retain
     existing `on.exit(closePlpCovariateData(...))` cleanup. If both ID subsets
     are empty, pass the copy through without rewriting its tables.
  3. Otherwise pass the copied store and fitted snapshot to
     `projectPlpCovariates()`. Delegate feature engineering and model
     prediction to `predictPlp()` as before. Preserve the fitted risk horizon,
     match PLP's returned risks to the requested row order, and keep probability
     validation and logging.

#### `projectPlpCovariates(covariateData, fittedFeatures)` — Internal

- **Arguments:** `covariateData` is the adapter-owned open Andromeda
  `CovariateData` copy already checked against its input reference.
  `fittedFeatures` is the snapshot from the current successful fit.
- **Returns:** Invisibly returns the projected store. Errors from the store
  propagate through the adapter's existing prediction failure path.
- **Pseudocode:**
  1. Replace the copy's `covariateRef` with the full fitted reference and, if
     captured at fit, its `analysisRef` with the fitted analysis reference. If
     the fit has no analysis table, leave the predictor's existing analysis
     table alone. Use the existing Andromeda table assignment interface.
  2. Filter the sparse `covariates` table **in DuckDB**, using
     `DBI::dbExecute()` with a fixed `DELETE ... WHERE NOT EXISTS` statement
     against `covariateRef`, joined by `covariateId`. This uses the copied store
     only, with no ID string interpolation, dense conversion, extra temporary
     tables, or R-side collection of observation rows. Fitted IDs absent from
     the cohort appear in metadata only; do not insert zero-valued records.
  3. Keep all other PLP input and population assembly behavior. If a copy
     operation or prediction fails, the adapter discards the copy; caller
     ownership and the fitted state are unaffected.

### Regression tests

| File | Required coverage |
| --- | --- |
| `tests/testthat/test-feature-alignment.R` | Map reordered, partially overlapping, disjoint, and empty references. Assert exact `dgCMatrix` dimensions, ordering and nonzero entries, including a missing final column, empty rows, and no surviving triplets. Test numeric IDs larger than the integer range, duplicate/invalid reference IDs, ID-only fallback, display-name changes, a shared ID with conflicting `conceptId`, a fitted analysis with changed lookback, and rejection of an absent feature with `missingMeansZero = "N"`. Also verify an `N` feature present in the reference with no requested observations continues to be accepted. |
| `tests/testthat/test-glmnet-outcome-model.R` | Revise the old rejection test: arbitrary valid ID-set changes no longer fail, but orphan IDs, malformed references, invalid row IDs, and invalid covariate values still do. Use separate, internally valid prediction fixtures with a real nonzero extra feature, a missing feature, reordered requested rows, and an empty reference/COO pair. Assert binomial and Gaussian predictions match direct prediction on a manually zero-padded fitted-order reference matrix with the same model and lambda. Keep same-schema and artifact assertions. |
| `tests/testthat/test-plp-outcome-model.R` | Reuse the test that dispatches through real PLP Cyclops prediction with mocked fitting. Fit with `101, 102`, predict with `101, 103`, give the extra feature a nonzero value, and compare with manually specified logistic risks for fitted ID `101` only, in requested row order. Add an adapter mock that verifies the projected copy has fitted references, keeps only shared observation IDs, and preserves the fitted horizon. Replace the former mismatched-ID failure with a true malformed case (e.g. an orphan observation ID). Confirm the caller's covariate and reference tables are unchanged, the copy is closed after a backend error, and failed refits preserve the previous snapshot and horizon. |
| `tests/testthat/test-s-learner.R` | Replace the extra-ID rejection assertion with successful prediction on a separately prepared cohort. In the mock predictor, check that extra baseline ID `103` is absent, treatment ID `999` is in the fitted reference for both calls, and its sparse values are respectively absent for comparator and `1` for target. Return different risks by world and assert ordered `rowId`, `mu0`, `mu1`, and `plce`. Retain duplicate row-ID validation. |
| `tests/testthat/test-t-learner.R` | Convert the current unexpected-ID case to a success with an actual extra observation; assert both arm adapters score, return the same values as the equivalent fitted-schema input, and preserve requested row and adapter call order. |
| `tests/testthat/test-x-learner.R` | Extend the existing real glmnet fit test to compare the complete X-learner prediction from a changed reference against a fitted-reference fixture with identical shared values and omitted COO rows for fitted-only IDs. This exercises the two Gaussian meta-models and the binary weights model without adding learner-level alignment. |

Use the existing test fixture constructors, `withr::defer()` ownership
patterns, fixed penalties/seeds, and separately owned `PlceData` copies. A test
which removes a reference ID must remove its observation rows too unless the
point is to exercise malformed input. Use small manually constructed matrices
as expected results; never use the new aligner to build the expected matrix.

### Documentation

- **`README.md`**: Add a prediction paragraph covering same-definition
  independent cohorts, dropped prediction-only IDs, implicit zeros for eligible
  fitted-only IDs, and errors for known incompatible definitions. State that
  callers must use compatible extraction settings; alignment cannot establish
  feature availability at another site.
- **`.project/docs/specs/outcome-model-class.md`**: Replace the exact-match
  requirement in the prediction contract, behavior, and test sections with the
  new rules. Leave the historical completed task files intact.

## Data flow

```text
Fit: learner-prepared PlceData → adapter captures ordered training references
                              → successful backend fit/save → retained snapshot

Predict: learner prepares S counterfactuals or passes T/X prediction data
       → adapter validates data/row IDs and computes ID alignment against its fit
       → glmnet: remap sparse columns, preserving fitted dimensions
         PLP: project the private CovariateData copy, preserving sparse rows
       → backend prediction → existing ordered validation and learner output
```

## Execution checklist

1. [ ] Add snapshot and compatibility helpers with mapping and metadata unit tests.
2. [ ] Add the sparse remapper; verify empty, disjoint, and reordered inputs
   produce the fitted width without a dense allocation.
3. [ ] Wire glmnet through capture and alignment. Verify numeric equivalence to
   manual projection and preserve the `model.rds` schema layout.
4. [ ] Wire PLP through capture, input-reference validation, and private store
   projection. Check real Cyclops prediction and copy cleanup on error.
5. [ ] Update S-, T-, and X-learner regression assertions through their normal
   entry points. Confirm no alignment logic is duplicated in learner classes.
6. [ ] Update both documentation locations. No new help exports, generated
   namespace entries, dependency changes, or model-setting changes.
7. [ ] In the project R environment, run `testthat::test_local()` with
   `filter = "^(feature-alignment|sparse-matrix|validation-logging|glmnet-outcome-model|plp-outcome-model|s-learner|t-learner|x-learner)$"`.
   Then run the full suite and the standard `R CMD build` / `R CMD check`
   workflow in a temporary directory.
8. [ ] Inspect the final diff. Confirm same-schema predictions, fitted-state
   retention, source data ownership, selected lambda, and treatment penalties
   retain their existing behavior. Report test failures and unavailable checks.
