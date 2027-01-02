# PatientLevelCausalEffect — Design Decisions & Change Log

## Design decisions

- **Outcome-neutral `PlceData` store with fit-time training derivation.**
  `getDbPlceData()` extracts all configured `outcomeIds` once into an
  Andromeda-backed S4 `PlceData` (extending `FeatureExtraction::CovariateData`),
  while `deriveTrainingPopulation()` applies outcome-specific risk-window,
  prior-outcome, and time-at-risk rules at fit time. *Trade-off:* avoids
  repeated database hits across outcomes and learners, at the cost of requiring
  prediction-time `PlceData` stores to still satisfy the full contract
  (including a valid `outcomes` table). *Evidence:* `R/PlceDataClass.R`,
  `R/GetDbPlceData.R`, `R/TrainingPopulation.R`, commit `f8e0d98`.

- **Non-mutating Andromeda copies for S-learner treatment & PLP projection.**
  `addTreatmentAsCovariate()`, `setTreatment()`, and `PlpOutcomeModel` copy the
  caller's Andromeda store (`copyPlceData()` / `Andromeda::copyAndromeda()`)
  before writing feature `999` or projecting covariates, closing copies on exit.
  *Trade-off:* extra I/O and temp disk usage during fit/predict, in exchange for
  strict caller-store immutability across repeated fits and predictions.
  *Evidence:* `R/TreatmentCovariate.R`, `R/PlpOutcomeModel.R`,
  `.project/TASKS/004-nonmutating-treatment-covariate.md`.

- **Benefit-oriented sign convention (`plce = mu0 - mu1`).**
  Target is `1L`, comparator is `0L`, and PLCE is comparator risk minus target
  risk (positive = reduced risk under target). X-learner pseudo-outcomes match
  this sign (`mu0 - y` for treated, `y - mu1` for comparator); finite
  out-of-range meta-model predictions outside `[-1, 1]` are clamped to
  `[-1, 1]` before propensity weighting (with a base R warning and an
  allowlisted `x_learner.predict.meta_clipped` operational log event), while
  non-finite outputs are strictly rejected.
  *Trade-off:* opposite to standard `mu1 - mu0` CATE notation for benefit
  outcomes, but consistent with adverse-event risk reduction in OHDSI studies.
  *Evidence:* `R/LearnerBoundary.R`, `R/PseudoPopulation.R`, commit `a8e0e63`.

- **Explicit S3 settings decoupled from R6 learner/adapter instances.**
  Settings constructors (`R/LearnerSettings.R`) validate configurations upfront
  as plain classed lists; `createPlceLearner()` revalidates and constructs R6
  learners (`R/LearnerBoundary.R`), which delegate backend execution and
  persistence to R6 adapters (`PlpOutcomeModel`, `CyclopsLinearMetaModel`,
  `RangerRandomForestMetaModel`).
  *Trade-off:* verbose constructor boilerplate, but clean separation between
  serializable specs and stateful fitted adapters and no leakage of backend
  details into learner logic. *Evidence:* `R/LearnerSettings.R`,
  `R/OutcomeModelFactory.R`, commit `e60dd81`.

- **ID- and metadata-checked prediction feature alignment.**
  Adapters capture fit-time `covariateRef` and `analysisRef` snapshots
  (`captureOutcomeFeatures()`) and align prediction inputs by `covariateId`
  (`getPredictionFeatureAlignment()`). Extra prediction features are ignored;
  absent fitted features impute to zero unless their fitted analysis declares
  `missingMeansZero = "N"`; conflicting shared metadata aborts. *Trade-off:*
  enables cross-cohort and cross-site scoring without silent schema drift,
  while assuming compatible extraction definitions across sites. *Evidence:*
  `R/FeatureAlignment.R`, `.project/TASKS/012-prediction-schema-alignment.md`,
  commit `9b4cf22`.

- **Mandatory fit-local treatment-penalty exemption for S-learner PLP Ridge.**
  `SLearner` passes `treatmentCovariateId = 999` to `PlpOutcomeModel`, which
  adds `999` to `param$priorParams$exclude` in a fit-local copy of recognized
  `setRidgeRegression()` settings and errors if a nonempty
  `includeCovariateIds` omits `999`. Other PLP models are forwarded unchanged.
  *Trade-off:* prevents direct regularization shrinkage of the treatment main
  effect on high-dimensional OMOP covariates without mutating caller settings,
  but is not opt-out and does not cover non-Ridge PLP models. *Evidence:*
  `R/PlpOutcomeModel.R`, `.project/TASKS/013-s-learner-treatment-penalty.qmd`,
  commit `65acfc3`.

- **PLP-only binary models and Cyclops `"ls"` for X-learner meta-models.**
  Binary outcome and propensity models use `PatientLevelPrediction`
  exclusively, while X-learner continuous linear meta-models use `Cyclops`
  (`modelType = "ls"`, row-level CV via `rowId` only, strict
  `return_flag == "SUCCESS"` check, and an explicit intercept-only prediction
  guard because `Cyclops:::predict.cyclopsFit()` indexes `2:1` on
  1-coefficient fits). Covariate scaling (`normalize = "max"` default,
  `"stdev"`, or `"none"`) is managed inside `CyclopsLinearMetaModel` before
  calling `Cyclops::convertToCyclopsData(..., normalize = NULL)` because
  `Cyclops 4.0.2`'s `predict.cyclopsFit()` multiplies unrescaled `coef(fit)`
  directly against raw `newCovariates` when Cyclops built-in normalization is
  non-`NULL`. Training-arm `(covariateId, scale)` divisors are persisted in
  `model.rds$featureScales` (and exposed via `getFeatureScales()`) and
  reapplied during `predict()`. `alignSparsePredictionMatrix()` in
  `R/FeatureAlignment.R` serves sparse-matrix meta-models (used by
  `RangerRandomForestMetaModel`). *Trade-off:* drops `glmnet` and aligns on HADES/Cyclops tooling, at
  the cost of requiring `Cyclops (>= 4.0.2)` via `Remotes: OHDSI/Cyclops@develop`
  (not yet on CRAN); additionally, when `normalize != "none"`, raw `cyclopsFit`
  coefficients in `getModel()` / `model.rds$model` live on the scaled feature
  space, so direct `stats::predict()` callers must apply `featureScales` first
  (or fit with `normalize = "none"`). *Evidence:* `DESCRIPTION`,
  `R/CyclopsLinearMetaModel.R`, `R/LearnerSettings.R`,
  `.project/TASKS/015-cyclops-linear-drop-glmnet.md`,
  `.project/TASKS/017-normalize-cyclops-meta-model-covariates.md`, commit
  `8dfcdf5`.

- **Optional `ranger` random-forest meta-model adapter (`RangerRandomForestMetaModel`).**
  X-learner Stage 2 dispatches `RandomForestMetaModelSettings` to
  `RangerRandomForestMetaModel`, backed by optional
  `Suggests: ranger (>= 0.16.0)` rather than a hard `Imports` dependency;
  `XLearner$fit()` calls `checkRangerInstalled()` upfront before creating
  `outputDirectory` or running Stage 1 PLP fits. The adapter defaults
  `numberOfThreads = 1L` for deterministic, polite resource usage, maps
  `splitSelectionWeights` and `alwaysSplitCovariateIds` numerically against
  fitted `covariateId`s before column-name indexing, and persists canonical
  non-scientific covariate column names (`sprintf("%.0f", ...)`) across fit and
  predict to avoid `options("scipen")` mismatches. Unset optional arguments are
  omitted from `do.call(ranger::ranger, ...)` so `ranger`'s native defaults
  (such as `sample.fraction`) are preserved; `seed = 0L` delegates
  non-deterministic seeding to `ranger` (positive integers give reproducible
  fits). Multi-candidate grids tune by OOB MSE
  with streaming best-model retention, deterministic first-position
  tie-breaking, full importance-flag override during candidate search followed
  by a single importance refit of the winner when `importance != "none"` (note
  that `importance = "impurityCorrected"` refits with permuted shadow
  variables, so the refitted model's `prediction.error` may differ from
  `tuningResults$bestOobMse` and `ranger::predict()` warns), and
  strict fail-fast checks (duplicate/invalid candidate values, OOB feasibility
  when `gridSize > 1`, zero-weight `mtry` bounds, and non-finite OOB MSE).
  *Trade-off:* optional `Suggests` keeps base installation lightweight while
  requiring callers using RF meta-models to install `ranger (>= 0.16.0)`, and
  OOB tuning avoids $K$-fold CV runtime cost at the expense of requiring OOB
  error availability on multi-candidate grids. *Evidence:* `DESCRIPTION`,
  `R/RangerRandomForestMetaModel.R`, `R/LearnerSettings.R`, `R/MetaModel.R`,
  `R/LearnerBoundary.R`, `.project/TASKS/018-ranger-random-forest-meta-model.md`,
  commit `ffeb5d7`.

- **Allowlisted operational logging without mutating global logger state.**
  `logPlceEvent()` and `withPlceEvent()` log only allowlisted coarse operational
  fields via caller-configured `ParallelLogger` appenders, omitting connection
  details, subject/row IDs, dates, and model payloads. *Trade-off:* callers
  must configure `ParallelLogger` themselves if they want log output, in
  exchange for PHI/credential safety and zero global side effects. *Evidence:*
  `R/ValidationLogging.R`.

## What changed and why

- **2027-01-02 (`ffeb5d7`):** Implemented `RangerRandomForestMetaModel` and wired
  `RandomForestMetaModelSettings` into `fitMetaModel()` and `XLearner$fit()`
  (supporting RF on either or both arms, including mixed linear + RF configs).
  Added `Suggests: ranger (>= 0.16.0)`, appended `numberOfThreads = 1L` to
  `createRandomForestMetaModelSettings()`, added strict tunable-vector and OOB
  feasibility validation (including `maximumDepth = 0L` unlimited), numeric
  `covariateId` mapping for `splitSelectionWeights`/`alwaysSplitCovariateIds`,
  streaming OOB MSE grid tuning with first-position tie-breaking and a single
  importance refit, and upfront `checkRangerInstalled()` fail-fast guards.
  *Why:* Enable nonlinear sparse-matrix meta-models in X-learner while keeping
  `ranger` optional and preventing wasted Stage 1 work on missing dependencies
  or invalid specs (`.project/TASKS/018-ranger-random-forest-meta-model.md`).

- **2026-12-31:** Added adapter-managed covariate normalization (Fix 2) to
  `CyclopsLinearMetaModel` and exposed `normalize = "max"` (default; allowed:
  `"max"`, `"stdev"`, `"none"`) on `createLinearRegressionMetaModelSettings()`.
  Per-`covariateId` training-arm scales are computed in pure R (preserving
  sparsity and keeping binary `0/1` indicators at scale `1`), applied before
  `Cyclops::convertToCyclopsData(..., normalize = NULL)`, persisted in
  `model.rds$featureScales` (and accessible via `getFeatureScales()`), and
  reapplied in `predict()`. *Why:* Mixed-scale covariates distorted regularized
  Cyclops `"ls"` meta-models, while `Cyclops 4.0.2`'s `predict.cyclopsFit()`
  bug silently mis-scales new-data predictions when built-in normalization is
  enabled (`.project/TASKS/017-normalize-cyclops-meta-model-covariates.md`).

- **2026-12-31:** Updated `XLearner$predict()` (Fix 1) to clamp finite
  out-of-range `tau_0`/`tau_1` meta-model predictions to `[-1, 1]` before
  propensity weighting, emitting an allowlisted `ParallelLogger` `"warn"` event
  (`x_learner.predict.meta_clipped` with coarse per-arm counts
  `clipped_tau0_count` and `clipped_tau1_count`) and a base R warning, while
  continuing to abort on non-finite predictions and safeguarding combined `plce`
  to `[-1, 1]`. *Why:* Unconstrained identity-link `Cyclops` `"ls"` meta-models
  can extrapolate linearly outside `[-1, 1]` for tail patients even when
  training pseudo-outcomes lie in `[-1, 1]`; aborting prediction broke scoring
  valid cohorts. Clamping is unconditional rather than controlled by an
  `XLearnerSettings` flag because `validateLearnerSettings()` enforces an exact
  6-field schema and `[-1, 1]` is the mathematical domain of binary risk
  differences (`.project/TASKS/016-clamp-x-learner-meta-predictions.md`).

- **2026-12-28 (`8dfcdf5`):** Replaced `glmnet` with `Cyclops` (`modelType = "ls"`,
  `>= 4.0.2` via `OHDSI/Cyclops@develop`). Removed `GlmnetOutcomeModel` and
  exported `createGlmnetOutcomeModelSettings()`; made binary outcome and
  propensity models PLP-only; redesigned
  `createLinearRegressionMetaModelSettings()` around `Cyclops::createPrior()`
  and `Cyclops::createControl()`; added `CyclopsLinearMetaModel` adapter for
  X-learner meta-models. *Why:* Consolidate on OHDSI/HADES Cyclops tooling and
  remove the `glmnet` dependency (`.project/TASKS/015-cyclops-linear-drop-glmnet.md`).

- **2026-12-15 (`fe0b070`, superseded by `8dfcdf5`):** Added configurable
  `lambdaSelection` (`"lambda.1se"` / `"lambda.min"`) for glmnet CV fits to
  mitigate overly aggressive shrinkage; subsequently removed when `glmnet` was
  replaced by Cyclops.

- **2026-12-15 (`65acfc3`):** Exempted S-learner treatment covariate `999` from
  regularization penalty in supported regularized backends (PLP Ridge logistic
  regression, plus glmnet before its removal). *Why:* Regularizing treatment
  alongside high-dimensional OMOP features shrunk counterfactual risk
  differences toward zero (`fixes.qmd`,
  `.project/TASKS/013-s-learner-treatment-penalty.qmd`).

- **2026-12-15 (`9b4cf22`):** Added `R/FeatureAlignment.R` and updated adapters
  to align prediction features by ID and metadata instead of requiring exact
  `covariateRef` ID set equality. *Why:* Exact-set validation blocked scoring
  independently extracted train/test and cross-site cohorts (`fixes.qmd`,
  `.project/TASKS/012-prediction-schema-alignment.md`).

- **2026-11-03 to 2026-11-23 (`839abad`..`d69de15`):** Implemented the full
  X-learner pipeline: `generatePseudoPopulation()`, `createXLearnerSettings()`
  and meta-model settings constructors, `fitWeightsModel()`, `fitMetaModel()`,
  and `XLearner` fitting and prediction.

- **2026-10-21 to 2026-10-22 (`e60dd81`, `21e3507`, `7695dad`):** Renamed the
  package and public symbols from `OmopCate` / `cate` to
  `PatientLevelCausalEffect` / `plce`, and introduced backend-neutral outcome
  model settings (`createPlpOutcomeModelSettings()`) and `toSparseMatrix()`.

- **2026-10-15 (`a8e0e63`):** Normalized S-learner binary predictions to
  probability scale before computing treatment differences (PLP already returns
  probabilities; no second inverse link applied).
