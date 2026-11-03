# Batch 009 - Generate Outcome-Specific Pseudo-Population

**Status:** Approved

## Objective

Implement the internal `generatePseudoPopulation()` helper, deriving the
eligible training population, obtaining validated binary-outcome predictions
from target and comparator adapters, and calculating the benefit-oriented
`pseudoOutcome`.

## Function specifications

- `specification.md`
  - Function: `generatePseudoPopulation(data, outcomeId, targetOutcomeModel, comparatorOutcomeModel)`
  - Internal, not exported.
  - Returns the six derived training-population columns plus `pseudoOutcome`.
  - Positive pseudo-outcomes follow the `mu0 - mu1` convention.

## Dependencies

### Existing project dependencies

- `PlceData`
- `validatePlceData()`
- `validateOutcomeId()`
- `deriveTrainingPopulation()`
- `validateTrainingPopulation()`
- `validateOutcomeModelPredictions()`
- `GlmnetOutcomeModel`
- `PlpOutcomeModel`

### Dependency status

All required dependencies are implemented and expose the interfaces required
by the specification:

- Both adapters provide `$predict(data, population)`.
- Both adapters provide `$isFitted()` and `$getSettings()`.
- Adapter prediction methods validate feature schemas and return ordered
  predictions.
- `deriveTrainingPopulation()` returns the required six-column population.

## Authorized files

- `R/PseudoPopulation.R` - new
- `tests/testthat/test-pseudo-population.R` - new

No `NAMESPACE` or export changes are authorized.

## Implementation constraints

- Keep the function internal; do not add an export.
- Accept only fitted `GlmnetOutcomeModel` or `PlpOutcomeModel` adapters.
- Require binary-outcome model configurations.
- Reject raw backend model objects and unfitted adapters.
- Derive the population exactly once using `deriveTrainingPopulation()`.
- Call each adapter once over the complete derived population.
- Preserve derived row order and the six existing column order.
- Calculate:
  - Target-treated rows: `comparatorPrediction - outcomeCount`
  - Comparator-treated rows: `outcomeCount - targetPrediction`
- Validate prediction vectors before calculation.
- Validate the resulting pseudo-outcome as finite, nonmissing, and within
  `[-1, 1]`.
- Do not mutate or close `data`, either adapter, or the derived population.
- Do not emit helper-specific logging.
- Do not add raw backend prediction logic or new package dependencies.

## Acceptance criteria

- Accept two fitted `GlmnetOutcomeModel` adapters.
- Accept two fitted `PlpOutcomeModel` adapters.
- Accept mixed supported adapter types.
- Reject invalid or closed `PlceData`.
- Reject invalid or unavailable `outcomeId`.
- Reject unsupported, raw, unfitted, or continuous-outcome adapters.
- Reject incompatible feature schemas.
- Reject missing, nonnumeric, non-finite, incorrectly sized, or out-of-range
  predictions.
- Propagate population-derivation and adapter-prediction failures.
- Call both adapters once with the complete derived population.
- Return exactly:
  - `rowId`
  - `treatment`
  - `outcomeCount`
  - `timeAtRisk`
  - `daysToEvent`
  - `survivalTime`
  - `pseudoOutcome`
- Preserve row and column ordering.
- Exclude prediction columns.
- Produce the specified mathematical values, including boundary values `-1`
  and `1`.
- Leave all caller-owned inputs unchanged.
- Never return invalid pseudo-outcomes.

## Completion requirements

- Implement the function in the authorized R file.
- Add focused tests covering successful behavior, mathematical behavior,
  validation, failures, ordering, and non-mutation.
- Confirm no export or unrelated file changes are introduced.
- Run the focused tests and the existing package test suite.
- Review the final diff against `specification.md`.

## Out of scope

- Implementing an `XLearner`.
- Fitting outcome models.
- Verifying treatment-arm training provenance.
- Cross-fitting or out-of-fold predictions.
- Propensity-score estimation.
- Second-stage treatment-effect modeling.
- Supporting raw backend models.
- Supporting continuous, survival, or nonbinary outcomes.
- Returning prediction columns.
- Modifying `data@population`.
- Persisting models or pseudo-populations.
