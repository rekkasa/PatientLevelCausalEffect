# PatientLevelCausalEffect — Architecture

## Scope & non-goals

- **Problem solved:** Estimates patient-level conditional average treatment
  effects (CATE / PLCE) for a single binary treatment contrast (target `1L` vs.
  comparator `0L`) and a single binary outcome per learner from OMOP CDM v5
  data using HADES data structures.
- **Primary users:** OHDSI/HADES researchers working with pre-instantiated
  target, comparator, and outcome cohorts in an OMOP CDM database.
- **Main workflows:** (1) Configure study rules and extract a reusable,
  outcome-neutral `PlceData` store once; (2) configure and fit an S-, T-, or
  X-learner for a selected outcome; (3) score new or held-out populations on
  compatible feature schemas; optionally export covariates via
  `toSparseMatrix()`.
- **Non-goals / out of scope:** Cohort definition or instantiation, survival or
  continuous clinical endpoints, confidence intervals / uncertainty
  quantification, overlap or positivity diagnostics, causal cross-fitting or
  subject-clustered CV folds, treatment-policy recommendations, S-learner
  treatment-covariate interactions (retained in settings, warned and ignored),
  and reloading complete fitted learners from disk.

## Conceptual layers & entry points

- **Extraction & local storage (`R/StudySettings.R`, `R/GetDbPlceData.R`,
  `R/PlceDataClass.R`, `inst/sql/sql_server/`):** `createPlceStudySettings()`
  builds validated extraction rules; `getDbPlceData()` executes population and
  outcome SQL templates plus `FeatureExtraction::getDbCovariateData()` over a
  single connection and wraps the result in `PlceData`. `toSparseMatrix()`
  (`R/SparseMatrix.R`) provides a standalone COO-to-`dgCMatrix` conversion.
- **Settings & validation (`R/LearnerSettings.R`, `R/ValidationLogging.R`):**
  S3 constructors (`createPlpOutcomeModelSettings()`,
  `createLinearRegressionMetaModelSettings()`,
  `createRandomForestMetaModelSettings()`, `createSLearnerSettings()`,
  `createTLearnerSettings()`, `createXLearnerSettings()`) validate backend and
  learner specs at the public boundary. Shared boundary validators and
  sanitized `ParallelLogger` hooks live in `R/ValidationLogging.R`.
- **Learner orchestration (`R/LearnerBoundary.R`, `R/TrainingPopulation.R`,
  `R/TreatmentCovariate.R`, `R/WeightsModel.R`, `R/PseudoPopulation.R`,
  `R/MetaModel.R`):** `createPlceLearner()` dispatches on S3 settings class to
  an unfitted R6 `SLearner`, `TLearner`, or `XLearner` (inheriting from
  `MetaLearner`) and orchestrates training-population derivation, arm
  splitting, counterfactual preparation, propensity weights, pseudo-outcomes,
  and meta-model fitting.
- **Model adapters & feature alignment (`R/OutcomeModelFactory.R`,
  `R/PlpOutcomeModel.R`, `R/CyclopsLinearMetaModel.R`,
  `R/RangerRandomForestMetaModel.R`, `R/OutcomeModelUtilities.R`,
  `R/FeatureAlignment.R`):** Internal R6 adapters encapsulate backend-specific
  data conversion, persistence, prediction-time feature-schema alignment, and
  output normalization. `RangerRandomForestMetaModel` uses the optional
  `Suggests: ranger (>= 0.16.0)` dependency and fails fast if unavailable.

## Execution flow & key objects

1. **Extraction -> `PlceData` (S4, extends `FeatureExtraction::CovariateData`):**
   `getDbPlceData()` runs `CreatePlcePopulation.sql` (observation-period join,
   same-day conflict drop, washout, optional first-exposure filter, follow-up
   capping), stages `#plce_population` keyed by `row_id`, runs
   `GetPlceOutcomes.sql` across all configured `outcomeIds`, extracts sparse
   covariates, attaches `population` and `outcomes` tables to the Andromeda
   store, and validates the `PlceData` contract (`@population`, `@outcomes`,
   `@studySettings`). Source temp table and DB connection always close via
   `withr::defer()`; the caller owns the returned open Andromeda store.
2. **Learner dispatch & fitting (S3 settings -> R6 learners & adapters):**
   `createPlceLearner()` revalidates settings and constructs an unfitted R6
   learner (`$fit()`, `$predict()`, `$getModel()`, `$getSettings()`,
   `$isFitted()`). `$fit(data, outputDirectory)` derives an outcome-specific
   binary training population (`deriveTrainingPopulation()`), then dispatches
   to adapters:
   - **S-learner:** Copies `PlceData` via `addTreatmentAsCovariate()` to add
     sparse feature `999` (`"Treatment"`), passes `treatmentCovariateId = 999`
     through `createOutcomeModel()` to `PlpOutcomeModel`, and fits one binary
     model in `outputDirectory`.
   - **T-learner:** Splits `trainingPopulation` by `treatment` (`1L`/`0L`) and
     fits two independent `PlpOutcomeModel` instances under `target/` and
     `comparator/`.
   - **X-learner:** Fits `target/` and `comparator/` `PlpOutcomeModel`s, fits a
     propensity `PlpOutcomeModel` under `weights/` (`fitWeightsModel()`,
     encoding `outcomeCount = treatment`), builds benefit-oriented
     pseudo-outcomes (`generatePseudoPopulation()`), and dispatches each arm's
     Stage 2 meta-model under `target-meta/` and `comparator-meta/` via
     `fitMetaModel()` to either `CyclopsLinearMetaModel` (`modelType = "ls"`)
     or `RangerRandomForestMetaModel` (regression `ranger` over sparse
     `dgCMatrix` inputs with optional OOB MSE grid tuning), allowing mixed
     linear + random-forest arm configurations.
3. **Prediction & schema alignment:**
   `$predict(data, population)` validates fitted state, `PlceData`, and unique
   requested `rowId`s. Each adapter compares a prediction snapshot against its
   fit-time snapshot via `getPredictionFeatureAlignment()`: prediction-only IDs
   are dropped, absent fitted IDs contribute implicit zeros unless their fitted
   analysis declares `missingMeansZero = "N"`, and conflicting metadata
   (`analysisId`, `conceptId`, `domainId`, `startDay`, `endDay`, `isBinary`,
   `missingMeansZero`) aborts. `PlpOutcomeModel` copies and projects its
   adapter-owned Andromeda store (`projectPlpCovariates()`);
   `CyclopsLinearMetaModel` filters COO covariates, aggregates duplicate
   `(rowId, covariateId)` entries, drops zeros, applies stored `featureScales`,
   and short-circuits intercept-only models. `RangerRandomForestMetaModel`
   aligns sparse `dgCMatrix` inputs via `toSparseMatrix()` and
   `alignSparsePredictionMatrix()` before calling `stats::predict()`.
   - **Outputs (in requested `population$rowId` order):** S and T score
     counterfactuals / arm models and return `rowId`, `mu0`, `mu1`,
     `plce = mu0 - mu1`. X scores `tau_0`, `tau_1`, and `weight` and returns
     `rowId`, `tau_0`, `tau_1`, `weight`,
     `plce = weight * tau_0 + (1 - weight) * tau_1`.

## Invariants & constraints

- **Sign convention:** Target is `1L`, comparator is `0L`; `plce` is always
  comparator risk minus target risk (`mu0 - mu1`, finite in `[-1, 1]`), so
  positive `plce` means lower risk under target treatment. X-learner
  pseudo-outcomes follow the same sign (`mu0 - y` for treated, `y - mu1` for
  comparator). Non-finite meta-model predictions still abort, while finite
  out-of-range `tau_0`/`tau_1` linear extrapolations are clamped to `[-1, 1]`
  before propensity weighting with a base R warning and an allowlisted
  `x_learner.predict.meta_clipped` operational log event (`plce` safeguarded
  to `[-1, 1]`).
- **Identifier & store contract:** All ID columns (`rowId`, `subjectId`,
  `cohortDefinitionId`, `outcomeId`, `covariateId`) must be finite, nonmissing,
  whole-valued base-R numerics (not `integer64`); `population$rowId` is unique.
  Caller-owned `PlceData`/Andromeda stores are never mutated by fitting or
  prediction; temporary copies are closed on exit.
- **S-learner treatment covariate `999`:** Reserved covariate ID `999`,
  analysis ID `999`, and name `"Treatment"` must not pre-exist in baseline
  `PlceData` passed to learners. Recognized PLP Ridge logistic models
  (`setRidgeRegression()`) exempt `999` in a fit-local copy of `modelSettings`
  and fail if a nonempty `includeCovariateIds` omits `999`.
- **Fit atomicity & persistence:** Output directories must be new or empty;
  learners commit in-memory fitted state only after all component fits and
  saves succeed (`model/` for PLP, `model.rds` for Cyclops). Failed fits may
  leave partial artifacts on disk and must be retried in a fresh directory.
- **Outcome & CV requirements:** Training requires both arms and both outcome
  classes (within each arm for T and X). `CyclopsLinearMetaModel` requires
  `Cyclops (>= 4.0.2)` (`Remotes: OHDSI/Cyclops@develop`), enforces
  `return_flag == "SUCCESS"` with finite coefficients, performs adapter-managed
  per-`covariateId` scaling (`normalize = "max"` default, `"stdev"`, or
  `"none"`) before `Cyclops::convertToCyclopsData(..., normalize = NULL)`,
  persists `featureScales` in `model.rds` (reapplying them at prediction time,
  with raw `cyclopsFit` coefficients on the scaled space when
  `normalize != "none"`), and checks `nrow(population) >= fold` and
  `minCVData` when CV is enabled. `RangerRandomForestMetaModel` requires
  optional `Suggests: ranger (>= 0.16.0)` (checked upfront in `XLearner$fit()`
  before Stage 1 fitting or directory creation), forces continuous regression
  (`classification = FALSE`, `write.forest = TRUE`), tunes candidate vectors
  by OOB MSE (with deterministic first-position tie-breaking and a single
  importance refit when `importance != "none"`), and persists
  `tuningResults` alongside the winning `ranger` object in `model.rds`.
- **Logging hygiene:** `logPlceEvent()` emits only allowlisted operational
  keys via `ParallelLogger`, never configures global appenders, and never logs
  credentials, subject/row IDs, dates, or model payloads.

## Where to look next

- Symbol signatures & locations: `.project/SYMBOLS.md`
- Enduring rationale & history: `.project/DECISIONS.md`
- Executable behavior specs: `tests/testthat/` (1-to-1 `test-<module>.R` plus
  `test-{s,t,x}-learner.R`)
- Usage overview & task specs: `README.md`, `man/`, and `.project/TASKS/`
