# Function: `addTreatmentAsCovariate()`

**Status:** Approved

## Purpose

Add the current binary treatment assignment in a `CateData` population as a
FeatureExtraction-compatible sparse covariate for use by an S-learner.

The function is an internal non-mutating helper. It creates an independent
`CateData` copy, adds the treatment feature to that copy, and returns it.

## Signature

```r
addTreatmentAsCovariate(data)
```

The function is internal and is not exported.

## Inputs

### `data`

An open, valid `CateData` object.

Its population must:

- contain `rowId` and `treatment`;
- have valid, unique population row IDs;
- contain only integer treatment values `0L` and `1L`;
- contain either one or both treatment arms.

The function accepts single-arm populations so it can prepare counterfactual
prediction data.

The underlying `CovariateData` must contain canonical, non-temporal
FeatureExtraction tables:

### `covariates`

Exactly these columns:

- `rowId`
- `covariateId`
- `covariateValue`

### `covariateRef`

Exactly these columns:

- `covariateId`
- `covariateName`
- `analysisId`
- `conceptId`

### `analysisRef`

Exactly these columns:

- `analysisId`
- `analysisName`
- `domainId`
- `startDay`
- `endDay`
- `isBinary`
- `missingMeansZero`

Missing or malformed tables cause an error. The function does not reconstruct
them.

The following identifiers and metadata name are reserved:

- covariate ID: `999`
- analysis ID: `999`
- canonical name: `"Treatment"`

The input must not already contain:

- covariate ID `999` in `covariates` or `covariateRef`;
- analysis ID `999` in `covariateRef` or `analysisRef`;
- covariate or analysis metadata named exactly `"Treatment"`.

Consequently, invoking the function twice on the same object is an error.

## Output

On success, the function returns a new open `CateData` object. The supplied
object remains unchanged and open.

The returned object:

- uses an independent Andromeda backing store;
- contains the added treatment feature and metadata;
- preserves population, outcomes, study settings, and object metadata;
- remains open;
- is owned by the caller.

The caller owns both the input and returned stores and must close them
independently.

## Dependencies

### Project dependencies

- `CateData`
- `validateCateData()`
- `collectTable()`
- existing row-ID and binary-value validation
- existing `CateData` and feature-schema contracts

### External dependencies

- `Andromeda`
- FeatureExtraction table conventions
- database operations needed for atomic table updates

## Behavior

### Validation

Before copying and mutation, the function:

1. Confirms that `data` is an open `CateData` object.
2. Validates the applicable `CateData` contract.
3. Validates the required FeatureExtraction table schemas.
4. Confirms that every treatment value is `0L` or `1L`.
5. Checks all reserved-ID and `"Treatment"` metadata collisions.
6. Prepares all treatment rows and metadata before modifying the store.

A validation failure leaves `data` unchanged.

### Treatment values

The treatment covariate mirrors the treatment values currently stored in
`data@population$treatment`.

The function does not change the population table or decide whether the
population represents observed treatment assignment, an all-comparator
counterfactual, or an all-target counterfactual.

For every population row where `treatment == 1L`, it adds:

| `rowId` | `covariateId` | `covariateValue` |
|---|---:|---:|
| population row ID | 999 | 1 |

Rows where `treatment == 0L` are omitted. Their absent value represents zero.

Exactly one treatment-covariate row is added for each treated population row.
If all treatment values are zero, no value rows are added, but the reference
metadata is still added.

### Covariate metadata

The following row is added to `covariateRef`:

| Field | Value |
|---|---|
| `covariateId` | `999` |
| `covariateName` | `"Treatment"` |
| `analysisId` | `999` |
| `conceptId` | `0` |

### Analysis metadata

The following row is added to `analysisRef`:

| Field | Value |
|---|---|
| `analysisId` | `999` |
| `analysisName` | `"Treatment"` |
| `domainId` | `"Treatment"` |
| `startDay` | `0` |
| `endDay` | `0` |
| `isBinary` | `"Y"` |
| `missingMeansZero` | `"Y"` |

### Mutation guarantees

The update is atomic across `covariates`, `covariateRef`, and `analysisRef`.

- All three updates succeed together on the returned copy.
- If validation or writing fails, the original input remains unchanged.
- Existing rows and metadata are not overwritten.
- The input `population`, `outcomes`, `studySettings`, and object-level metadata
  are not modified.
- A failed operation closes its temporary copied store and leaves the input
  store open.

Physical table row order is not part of the contract.

## Tests

### Successful preparation

- Accept a valid `CateData` object containing both treatment arms.
- Return a new `CateData` object backed by an independent store.
- Leave the original input tables unchanged.
- Preserve population, outcomes, study settings, and object-level metadata.
- Add one value row for every population row where treatment is `1L`.
- Give every added value row `covariateId = 999` and `covariateValue = 1`.
- Add the exact `covariateRef` row specified above.
- Add the exact `analysisRef` row specified above.
- Preserve all pre-existing covariate values and metadata.
- Leave population, outcomes, study settings, and object metadata unchanged.
- Leave the store open after returning.

### Treatment-arm boundaries

- Accept a population containing only treatment zero.
- Add no treatment value rows for an all-zero population.
- Still add the treatment covariate and analysis references.
- Accept a population containing only treatment one.
- Add exactly one treatment value row for every row in an all-one population.
- Match values to population row IDs without relying on table order.

### Input validation

- Reject an object that is not `CateData`.
- Reject a closed or otherwise invalid `CateData` object.
- Reject missing or malformed `covariates`, `covariateRef`, or `analysisRef`.
- Reject invalid, missing, or nonbinary treatment values.
- Reject invalid or duplicate population row IDs.

### Collision handling

- Reject existing covariate ID `999` in `covariates`.
- Reject existing covariate ID `999` in `covariateRef`.
- Reject existing analysis ID `999` in `covariateRef`.
- Reject existing analysis ID `999` in `analysisRef`.
- Reject existing covariate metadata named `"Treatment"`.
- Reject existing analysis metadata named `"Treatment"`.
- Reject a second invocation on the same object.
- Never overwrite or reinterpret conflicting records.

### Atomicity

- Confirm that every validation failure leaves the original input unchanged.
- Simulate failure during each table update and confirm rollback of all
  treatment-related changes.
- Confirm that a failed invocation closes the temporary copy.
- Confirm that a failed invocation does not close the input store.

## Out of scope

- Changing `population$treatment`.
- Choosing observed or counterfactual treatment assignments.
- Creating treatment-covariate interaction features.
- Selecting interaction covariates.
- Fitting or predicting with an S-learner.
- Supporting aggregated or temporal covariate data.
- Dynamically selecting treatment covariate or analysis IDs.
- Replacing or repairing conflicting treatment metadata.

---

## Confirmed decisions

- The function is internal.
- It leaves the supplied `CateData` unchanged.
- It visibly returns a new open object.
- The returned object has an independent Andromeda backing store.
- Mutation is atomic.
- Treatment uses sparse binary representation.
- The feature mirrors the current population treatment values.
- One-arm and two-arm populations are accepted.
- Covariate and analysis IDs are fixed at `999`.
- The canonical metadata name is `"Treatment"`.
- Standard FeatureExtraction metadata is required and added.
- Any reserved-ID or treatment-name collision causes an error.
- Repeated invocation causes an error.

## Remaining assumptions and limitations

No material contract decisions remain unresolved.

The function copies the Andromeda-backed tables before adding the treatment
feature. Inputs already using covariate or analysis ID `999` cannot be prepared
by this helper.

---

## Preliminary implementation batch outline

**Status:** Preliminary - not an approved implementation batch

### Objective

Implement the internal `addTreatmentAsCovariate()` helper with sparse treatment
encoding, canonical FeatureExtraction metadata, strict collision checks, and
atomic mutation of an independent copy.

### Referenced specification

`.project/docs/specs/003-add-treatment-as-covariate.md`

### Expected dependencies

- Existing `CateData` validation and table-collection utilities
- `Andromeda`
- FeatureExtraction covariate table conventions
- Transactional or equivalent rollback behavior

### Likely authorized files

- A new focused R source file such as `R/TreatmentCovariate.R`, or the relevant
  existing `CateData` source file
- `tests/testthat/test-treatment-covariate.R`

No export or `NAMESPACE` change should be required.

### Likely implementation constraints

- Internal function only.
- Fixed covariate and analysis ID `999`.
- Sparse values derived from current population treatment.
- Copy the supplied store without modifying or closing it.
- No mutation outside the three covariate tables.
- All collision checks occur before writing.
- Atomic update or complete rollback on failure.

### Candidate acceptance criteria

- Treatment values and metadata match the specification exactly.
- One-arm and two-arm populations behave correctly.
- Existing contents remain unchanged in the caller-owned input; only the
  returned copy receives the three additions.
- Collision and repeated-call checks are enforced.
- Failed operations leave the store unchanged and open.
- Existing package tests continue to pass.
