# glmnet CV lambda selection benchmark

## Decision

Retain `lambda.1se` as the package-wide default `lambdaSelection`. Keep
`lambda.min` as a validated, named opt-in.

For the treatment-exempt Ridge S-learner condition that matches the current
S-learner, the benchmark often favored `lambda.min`: it reduced PLCE RMSE,
risk RMSE, calibration error, and factual error in the main-effect scenarios
and in the null scenario. However, it did not consistently improve PLCE error:
there was no material PLCE RMSE change in the randomized weak-effect scenario,
and in the effect-modification scenario PLCE RMSE was unchanged while PLCE
correlation collapsed, `mu0` RMSE and calibration worsened, and factual error
improved. Under all-penalized fits, `lambda.min` worsened PLCE RMSE in the null
scenario. The default selector is shared by lasso, separate-arm T/X outcome
models, and continuous Gaussian fits; switching it requires separate evidence
for those regimes. This simulation does not establish causal-performance
improvement from `lambda.min`, from the treatment exemption, or from a default
choice alone.

## Reproducible run and environment

Run from the repository root in the active `renv`:

```sh
Rscript extras/evaluateGlmnetCvSelection.R /path/to/metrics.csv
```

The output path must be new and have an existing parent directory. The run used
for this note wrote `/tmp/opencode/glmnet-cv-selection-metrics.csv` (600 rows:
5 scenarios × 30 replicates × 2 selectors × 2 treatment-penalty conditions).
All fits, public-S-learner checks, fold-ID checks, and CV-path invariants
passed; no replicate or cell failed.

- R version: 4.6.1 (2026-06-24)
- glmnet version: 5.1
- Package version: 0.0.0.9000

`devtools` and `roxygen2` were not installed in the local renv library, so the
benchmark script used its `pkgload::load_all()` fallback when loading the
source (it calls `devtools::load_all()` when available). The Rd files were
updated to match the roxygen comments and `R CMD check --no-tests` validated
them.

## Simulation design

Five scenarios were run in table order (`scenarioIndex` 1 through 5), each with
replicates 1 through 30:

| Scenario | Training rows | Treatment probability `e` | Log-odds effect `tau` |
|---|---:|---|---|
| Randomized, main effect | 2,000 | `0.5` | `-0.7` |
| Confounded, main effect | 2,000 | `plogis(-0.3 + 1.1*X1 - 0.8*X2 + 0.5*X3)` | `-0.7` |
| Confounded, effect modification | 2,000 | same measured propensity | `-0.45 + 1.1*X1 - 0.8*X2` |
| Confounded, null | 2,000 | same measured propensity | `0` |
| Randomized, weak effect | 400 | `0.5` | `-0.35` |

- Seeds: training `10000 * scenarioIndex + 2 * replicate`, held-out one
  higher, CV `50000 + replicate`.
- Each replicate independently generated training and 4,000 held-out rows
  using `withr::with_seed()`, with disjoint numeric row IDs (`1..n` and
  `3000001..3004000`) and subject IDs (`1000001..` and `5000001..`), one
  episode per subject.
- Features `X1..X32` were independent binary draws with probabilities `0.3`,
  `0.2`, `0.1`, and `0.05` for `X4..X32`. Baseline log odds were
  `eta = -2 + 0.9*X1 - 0.6*X2 + 0.5*X3`; `mu0True = plogis(eta)` and
  `mu1True = plogis(eta + tau)`. Treatment was drawn from `e`, outcome from
  its factual risk, and both true risks were retained in a held-out oracle
  data frame keyed by `rowId` outside `PlceData`.
- Both splits used `FeatureExtraction::createEmptyCovariateData()` and
  `newPlceData()` with baseline covariate IDs `101:132` stored as ones only,
  identical baseline `covariateRef`/`analysisRef` (`isBinary = "Y"`,
  `missingMeansZero = "Y"`), integer treatment, cohort IDs 10/20, outcome ID
  30, follow-up through day 31, a 14-day risk window, and day-5 events.
- Training and held-out treatment features were prepared once with
  `addTreatmentAsCovariate()`; the training population was derived once; held-out
  comparator and target stores were created once with `setTreatment()`.
- All four fits used `alpha = 0`, `lambda = NULL`, 10 folds, and the CV seed:
  selector `lambda.1se`/`lambda.min` crossed with treatment penalized
  (`treatmentCovariateId = NULL`) or treatment exempt (`999`). Each cell used
  the internal outcome-model adapter factory in its own empty directory.
- The public S-learner predictions were compared with the exempt
  `lambda.1se` adapter in scenario 1, replicate 1; selected lambdas and
  predictions matched within `1e-10`.
- Fold IDs computed from each cell's settings and response were identical
  across all four cells. `cv.glmnet` `lambda`, `cvm`, and `cvsd` paths were
  identical across selectors within each penalty condition; paths were not
  compared across penalty conditions because glmnet rescales penalty factors.
- Metrics were computed on the 4,000 held-out rows after alignment by `rowId`.
  Calibration errors used ten equal-width probability bins including 1 in the
  final bin and row-weighted absolute differences across nonempty bins. `NA`
  correlations were kept as `NA`, not replaced by zero. Paired intervals are
  `mean difference ± t(0.975, pairs - 1) × SE`; correlation contrasts use only
  pairs with both correlations defined and report the pair count.

## Results

All tables report scenario means across paired replicates and the paired
difference with its 95% Monte Carlo interval. For correlation, undefined pairs
are excluded only from the correlation contrast and its pair count; all other
metrics retain all 30 replicates. Exempt (current S-learner) pairs for
`plceCorrelation` were 27 (randomized main), 29 (confounded main), 30 (effect
modification), 0 (null), and 9 (weak effect); penalized pairs were 30, 29, 30,
0, and 9 respectively.

### Primary: treatment-exempt (S-learner) selector contrast

Mean selected lambdas fell substantially under `lambda.min` in every scenario.
In the main-effect scenarios and the null scenario, `lambda.min` generally
reduced PLCE error, risk RMSE, calibration error, and factual error:

- Randomized, main effect: PLCE RMSE `0.0250 -> 0.0214`, paired difference
  `-0.0036` (95% CI `-0.0046, -0.0025`); `mu0`/`mu1` RMSE and factual Brier and
  log loss also improved. `lambda.1se` still had high mean PLCE correlation
  (`0.780`) despite a strongly shrunken PLCE spread (`sdPlce` `0.0069`), while
  `lambda.min` had `sdPlce` `0.0206`; the correlation increase alone was small
  (`0.0029`, CI `0.0009, 0.0049`).
- Confounded, main effect: PLCE RMSE `0.0358 -> 0.0270`, difference `-0.0088`
  (CI `-0.0105, -0.0070`); PLCE bias moved toward zero (`-0.0234 -> -0.0127`),
  and both risk RMSEs, risk calibration errors, factual Brier/log loss improved.
- Confounded, null: PLCE RMSE `0.0317 -> 0.0208`, difference `-0.0108` (CI
  `-0.0139, -0.0078`); absolute bias fell (`-0.0306 -> -0.0171`), both risk
  RMSEs fell by about `0.013`, and both calibration errors and factual errors
  improved. Correlation was undefined in all 30 pairs because true PLCE is
  constant zero (`0/30` defined pairs).
- Randomized, weak effect: PLCE RMSE did not materially change (`0.0310 ->
  0.0313`, difference `+0.0004`, CI `-0.0007, 0.0014`); factual Brier
  (`-0.0003`, CI `-0.0007, 0.0000`) and log loss (`-0.0017`, CI `-0.0031,
  -0.0003`) improved slightly, while factual calibration error showed no clear
  improvement (`+0.0015`, CI `-0.0010, 0.0041`). Both selectors were heavily
  shrunken, and only 9 of 30 pairs had defined correlations.
- Confounded, effect modification: PLCE RMSE was essentially unchanged
  (`0.0791 -> 0.0786`, difference `-0.0005`, CI `-0.0033, 0.0023`), and PLCE
  bias magnitude improved (`-0.0246 -> -0.0058`). However, PLCE correlation
  collapsed (`0.7388 -> 0.2308`, difference `-0.5080`, CI `-0.8065, -0.2096`);
  `mu0` RMSE worsened (`0.0337 -> 0.0449`) and `mu0` calibration error worsened
  (`0.0139 -> 0.0238`), while `mu1` RMSE/calibration, factual Brier/log loss,
  and factual calibration error improved. This reflects the known S-learner
  specification limit: it does not fit treatment-covariate interactions.

| Scenario | Metric | `lambda.1se` mean | `lambda.min` mean | Paired difference `lambda.min - lambda.1se` (95% CI) | Pairs |
|---|---|---:|---:|---:|---:|
| Randomized, main effect | selectedLambda | 3.8621 | 0.0826 | -3.7795 (-7.3401, -0.2188) | 30 |
| Randomized, main effect | treatmentCoefficient | -0.7408 | -0.7491 | -0.0083 (-0.0134, -0.0033) | 30 |
| Randomized, main effect | meanAbsPlce | 0.0734 | 0.0733 | -0.0001 (-0.0006, 0.0003) | 30 |
| Randomized, main effect | sdPlce | 0.0069 | 0.0206 | 0.0137 (0.0120, 0.0154) | 30 |
| Randomized, main effect | plceBias | 0.0043 | 0.0042 | -0.0001 (-0.0006, 0.0003) | 30 |
| Randomized, main effect | plceRmse | 0.0250 | 0.0214 | -0.0036 (-0.0046, -0.0025) | 30 |
| Randomized, main effect | plceCorrelation | 0.7804 | 0.7833 | 0.0029 (0.0009, 0.0049) | 27 |
| Randomized, main effect | mu0Rmse | 0.0572 | 0.0456 | -0.0116 (-0.0141, -0.0090) | 30 |
| Randomized, main effect | mu1Rmse | 0.0359 | 0.0293 | -0.0066 (-0.0080, -0.0051) | 30 |
| Randomized, main effect | mu0CalibrationError | 0.0096 | 0.0109 | 0.0013 (-0.0003, 0.0029) | 30 |
| Randomized, main effect | mu1CalibrationError | 0.0126 | 0.0091 | -0.0034 (-0.0053, -0.0015) | 30 |
| Randomized, main effect | factualBrier | 0.1021 | 0.1013 | -0.0008 (-0.0010, -0.0006) | 30 |
| Randomized, main effect | factualLogLoss | 0.3536 | 0.3501 | -0.0036 (-0.0044, -0.0027) | 30 |
| Randomized, main effect | factualCalibrationError | 0.0106 | 0.0107 | 0.0000 (-0.0015, 0.0016) | 30 |
| Confounded, main effect | selectedLambda | 1.7156 | 0.0829 | -1.6327 (-3.4283, 0.1629) | 30 |
| Confounded, main effect | treatmentCoefficient | -0.4555 | -0.5682 | -0.1127 (-0.1232, -0.1022) | 30 |
| Confounded, main effect | meanAbsPlce | 0.0458 | 0.0565 | 0.0107 (0.0097, 0.0117) | 30 |
| Confounded, main effect | sdPlce | 0.0044 | 0.0156 | 0.0112 (0.0096, 0.0128) | 30 |
| Confounded, main effect | plceBias | -0.0234 | -0.0127 | 0.0107 (0.0097, 0.0117) | 30 |
| Confounded, main effect | plceRmse | 0.0358 | 0.0270 | -0.0088 (-0.0105, -0.0070) | 30 |
| Confounded, main effect | plceCorrelation | 0.7717 | 0.7855 | 0.0137 (0.0108, 0.0167) | 29 |
| Confounded, main effect | mu0Rmse | 0.0601 | 0.0466 | -0.0135 (-0.0153, -0.0117) | 30 |
| Confounded, main effect | mu1Rmse | 0.0362 | 0.0285 | -0.0076 (-0.0090, -0.0063) | 30 |
| Confounded, main effect | mu0CalibrationError | 0.0171 | 0.0153 | -0.0018 (-0.0040, 0.0005) | 30 |
| Confounded, main effect | mu1CalibrationError | 0.0146 | 0.0096 | -0.0050 (-0.0076, -0.0024) | 30 |
| Confounded, main effect | factualBrier | 0.1017 | 0.1010 | -0.0007 (-0.0009, -0.0006) | 30 |
| Confounded, main effect | factualLogLoss | 0.3546 | 0.3515 | -0.0031 (-0.0040, -0.0022) | 30 |
| Confounded, main effect | factualCalibrationError | 0.0119 | 0.0113 | -0.0006 (-0.0024, 0.0012) | 30 |
| Confounded, effect modification | selectedLambda | 0.1433 | 0.0328 | -0.1105 (-0.1237, -0.0973) | 30 |
| Confounded, effect modification | treatmentCoefficient | 0.2059 | 0.0645 | -0.1414 (-0.1504, -0.1324) | 30 |
| Confounded, effect modification | meanAbsPlce | 0.0273 | 0.0170 | -0.0103 (-0.0154, -0.0052) | 30 |
| Confounded, effect modification | sdPlce | 0.0069 | 0.0071 | 0.0002 (-0.0014, 0.0019) | 30 |
| Confounded, effect modification | plceBias | -0.0246 | -0.0058 | 0.0188 (0.0178, 0.0199) | 30 |
| Confounded, effect modification | plceRmse | 0.0791 | 0.0786 | -0.0005 (-0.0033, 0.0023) | 30 |
| Confounded, effect modification | plceCorrelation | 0.7388 | 0.2308 | -0.5080 (-0.8065, -0.2096) | 30 |
| Confounded, effect modification | mu0Rmse | 0.0337 | 0.0449 | 0.0112 (0.0066, 0.0157) | 30 |
| Confounded, effect modification | mu1Rmse | 0.0953 | 0.0700 | -0.0253 (-0.0269, -0.0238) | 30 |
| Confounded, effect modification | mu0CalibrationError | 0.0139 | 0.0238 | 0.0099 (0.0065, 0.0133) | 30 |
| Confounded, effect modification | mu1CalibrationError | 0.0735 | 0.0425 | -0.0310 (-0.0327, -0.0293) | 30 |
| Confounded, effect modification | factualBrier | 0.1267 | 0.1247 | -0.0020 (-0.0023, -0.0017) | 30 |
| Confounded, effect modification | factualLogLoss | 0.4129 | 0.4066 | -0.0063 (-0.0073, -0.0053) | 30 |
| Confounded, effect modification | factualCalibrationError | 0.0411 | 0.0232 | -0.0179 (-0.0209, -0.0148) | 30 |
| Confounded, null | selectedLambda | 0.6077 | 0.0835 | -0.5241 (-0.8060, -0.2423) | 30 |
| Confounded, null | treatmentCoefficient | 0.2368 | 0.1345 | -0.1023 (-0.1112, -0.0934) | 30 |
| Confounded, null | meanAbsPlce | 0.0315 | 0.0203 | -0.0112 (-0.0142, -0.0083) | 30 |
| Confounded, null | sdPlce | 0.0028 | 0.0048 | 0.0019 (0.0009, 0.0030) | 30 |
| Confounded, null | plceBias | -0.0306 | -0.0171 | 0.0135 (0.0123, 0.0147) | 30 |
| Confounded, null | plceRmse | 0.0317 | 0.0208 | -0.0108 (-0.0139, -0.0078) | 30 |
| Confounded, null | plceCorrelation | NA | NA | NA | 0 |
| Confounded, null | mu0Rmse | 0.0568 | 0.0438 | -0.0131 (-0.0150, -0.0112) | 30 |
| Confounded, null | mu1Rmse | 0.0562 | 0.0432 | -0.0130 (-0.0148, -0.0112) | 30 |
| Confounded, null | mu0CalibrationError | 0.0166 | 0.0129 | -0.0037 (-0.0053, -0.0021) | 30 |
| Confounded, null | mu1CalibrationError | 0.0255 | 0.0152 | -0.0103 (-0.0142, -0.0064) | 30 |
| Confounded, null | factualBrier | 0.1266 | 0.1257 | -0.0009 (-0.0011, -0.0007) | 30 |
| Confounded, null | factualLogLoss | 0.4185 | 0.4152 | -0.0033 (-0.0040, -0.0026) | 30 |
| Confounded, null | factualCalibrationError | 0.0134 | 0.0110 | -0.0024 (-0.0048, 0.0000) | 30 |
| Randomized, weak effect | selectedLambda | 32.1191 | 8.9837 | -23.1355 (-31.6649, -14.6061) | 30 |
| Randomized, weak effect | treatmentCoefficient | -0.3857 | -0.3899 | -0.0042 (-0.0124, 0.0041) | 30 |
| Randomized, weak effect | meanAbsPlce | 0.0450 | 0.0450 | 0.0000 (-0.0010, 0.0009) | 30 |
| Randomized, weak effect | sdPlce | 0.0009 | 0.0082 | 0.0072 (0.0037, 0.0108) | 30 |
| Randomized, weak effect | plceBias | 0.0044 | 0.0043 | -0.0001 (-0.0010, 0.0009) | 30 |
| Randomized, weak effect | plceRmse | 0.0310 | 0.0313 | 0.0004 (-0.0007, 0.0014) | 30 |
| Randomized, weak effect | plceCorrelation | 0.6384 | 0.6468 | 0.0084 (-0.0079, 0.0247) | 9 |
| Randomized, weak effect | mu0Rmse | 0.0690 | 0.0657 | -0.0033 (-0.0062, -0.0004) | 30 |
| Randomized, weak effect | mu1Rmse | 0.0570 | 0.0537 | -0.0034 (-0.0055, -0.0013) | 30 |
| Randomized, weak effect | mu0CalibrationError | 0.0185 | 0.0201 | 0.0016 (-0.0010, 0.0043) | 30 |
| Randomized, weak effect | mu1CalibrationError | 0.0203 | 0.0206 | 0.0004 (-0.0013, 0.0020) | 30 |
| Randomized, weak effect | factualBrier | 0.1160 | 0.1156 | -0.0003 (-0.0007, 0.0000) | 30 |
| Randomized, weak effect | factualLogLoss | 0.3935 | 0.3918 | -0.0017 (-0.0031, -0.0003) | 30 |
| Randomized, weak effect | factualCalibrationError | 0.0168 | 0.0183 | 0.0015 (-0.0010, 0.0041) | 30 |

### Treatment-penalized selector contrast and interaction with exemption

Under all-penalized fits, `lambda.min` again improved PLCE RMSE in randomized
main (`0.0500 -> 0.0284`, difference `-0.0216`, CI `-0.0231, -0.0201`),
confounded main (`0.0611 -> 0.0385`, difference `-0.0227`, CI `-0.0253,
-0.0200`), and weak effect (`0.0392 -> 0.0326`, difference `-0.0066`, CI
`-0.0093, -0.0039`), with improved risk/calibration/factual metrics. In the
penalized null scenario, however, `lambda.min` worsened PLCE RMSE (`0.0079 ->
0.0121`, difference `+0.0043`, CI `0.0021, 0.0064`), even though risk RMSE and
factual error improved. In effect modification, penalized PLCE RMSE was
unchanged (`0.0769 -> 0.0780`, difference `+0.0011`, CI `-0.0003, 0.0025`) and
correlation again collapsed (`0.7413 -> 0.2895`, difference `-0.4519`, CI
`-0.7390, -0.1647`). The selector and exemption therefore interact: exempting
treatment made `lambda.min` beneficial in the null scenario, whereas under
penalized treatment `lambda.min` was worse there.

Comparing exemption with penalization within selector, exemption generally
increased treatment-coefficient and PLCE magnitudes, reduced PLCE RMSE in the
main-effect scenarios under both selectors, and had tiny PLCE RMSE effects in
effect modification (`+0.0022` under `lambda.1se`, `+0.0006` under
`lambda.min`) and weak effect (`-0.0082` under `lambda.1se`, `-0.0013` with CI
crossing zero under `lambda.min`). In the null scenario, exemption worsened PLCE
RMSE relative to penalization under both selectors, but `lambda.min` reduced
the harm (`+0.0238` under `lambda.1se` vs `+0.0087` under `lambda.min`). These
results show the selector cannot be interpreted independently of the treatment
penalty policy.

| Scenario | Metric | `lambda.1se` mean | `lambda.min` mean | Paired difference `lambda.min - lambda.1se` (95% CI) | Pairs |
|---|---|---:|---:|---:|---:|
| Randomized, main effect | selectedLambda | 0.2147 | 0.0526 | -0.1621 (-0.1867, -0.1376) | 30 |
| Randomized, main effect | treatmentCoefficient | -0.2442 | -0.4899 | -0.2457 (-0.2728, -0.2186) | 30 |
| Randomized, main effect | meanAbsPlce | 0.0249 | 0.0486 | 0.0237 (0.0214, 0.0260) | 30 |
| Randomized, main effect | sdPlce | 0.0045 | 0.0162 | 0.0117 (0.0101, 0.0132) | 30 |
| Randomized, main effect | plceBias | -0.0442 | -0.0205 | 0.0237 (0.0214, 0.0260) | 30 |
| Randomized, main effect | plceRmse | 0.0500 | 0.0284 | -0.0216 (-0.0231, -0.0201) | 30 |
| Randomized, main effect | plceCorrelation | 0.7718 | 0.7732 | 0.0014 (-0.0014, 0.0043) | 30 |
| Randomized, main effect | mu0Rmse | 0.0564 | 0.0466 | -0.0098 (-0.0119, -0.0077) | 30 |
| Randomized, main effect | mu1Rmse | 0.0361 | 0.0306 | -0.0055 (-0.0069, -0.0041) | 30 |
| Randomized, main effect | mu0CalibrationError | 0.0238 | 0.0150 | -0.0088 (-0.0108, -0.0067) | 30 |
| Randomized, main effect | mu1CalibrationError | 0.0222 | 0.0112 | -0.0111 (-0.0123, -0.0099) | 30 |
| Randomized, main effect | factualBrier | 0.1020 | 0.1013 | -0.0007 (-0.0009, -0.0005) | 30 |
| Randomized, main effect | factualLogLoss | 0.3534 | 0.3504 | -0.0030 (-0.0037, -0.0023) | 30 |
| Randomized, main effect | factualCalibrationError | 0.0160 | 0.0107 | -0.0054 (-0.0076, -0.0031) | 30 |
| Confounded, main effect | selectedLambda | 1.4563 | 0.0641 | -1.3922 (-3.2409, 0.4565) | 30 |
| Confounded, main effect | treatmentCoefficient | -0.1319 | -0.3711 | -0.2392 (-0.2696, -0.2088) | 30 |
| Confounded, main effect | meanAbsPlce | 0.0135 | 0.0373 | 0.0237 (0.0207, 0.0267) | 30 |
| Confounded, main effect | sdPlce | 0.0021 | 0.0116 | 0.0095 (0.0077, 0.0113) | 30 |
| Confounded, main effect | plceBias | -0.0556 | -0.0319 | 0.0237 (0.0207, 0.0267) | 30 |
| Confounded, main effect | plceRmse | 0.0611 | 0.0385 | -0.0227 (-0.0253, -0.0200) | 30 |
| Confounded, main effect | plceCorrelation | 0.7379 | 0.7651 | 0.0272 (0.0224, 0.0319) | 29 |
| Confounded, main effect | mu0Rmse | 0.0644 | 0.0500 | -0.0144 (-0.0161, -0.0127) | 30 |
| Confounded, main effect | mu1Rmse | 0.0413 | 0.0321 | -0.0092 (-0.0108, -0.0076) | 30 |
| Confounded, main effect | mu0CalibrationError | 0.0307 | 0.0197 | -0.0110 (-0.0123, -0.0096) | 30 |
| Confounded, main effect | mu1CalibrationError | 0.0255 | 0.0147 | -0.0108 (-0.0121, -0.0095) | 30 |
| Confounded, main effect | factualBrier | 0.1019 | 0.1012 | -0.0007 (-0.0009, -0.0005) | 30 |
| Confounded, main effect | factualLogLoss | 0.3552 | 0.3522 | -0.0029 (-0.0038, -0.0021) | 30 |
| Confounded, main effect | factualCalibrationError | 0.0116 | 0.0113 | -0.0003 (-0.0026, 0.0020) | 30 |
| Confounded, effect modification | selectedLambda | 0.1501 | 0.0352 | -0.1149 (-0.1272, -0.1026) | 30 |
| Confounded, effect modification | treatmentCoefficient | 0.0933 | 0.0484 | -0.0450 (-0.0662, -0.0238) | 30 |
| Confounded, effect modification | meanAbsPlce | 0.0124 | 0.0130 | 0.0006 (-0.0022, 0.0034) | 30 |
| Confounded, effect modification | sdPlce | 0.0033 | 0.0055 | 0.0022 (0.0010, 0.0033) | 30 |
| Confounded, effect modification | plceBias | -0.0100 | -0.0038 | 0.0062 (0.0036, 0.0087) | 30 |
| Confounded, effect modification | plceRmse | 0.0769 | 0.0780 | 0.0011 (-0.0003, 0.0025) | 30 |
| Confounded, effect modification | plceCorrelation | 0.7413 | 0.2895 | -0.4519 (-0.7390, -0.1647) | 30 |
| Confounded, effect modification | mu0Rmse | 0.0314 | 0.0441 | 0.0127 (0.0092, 0.0162) | 30 |
| Confounded, effect modification | mu1Rmse | 0.0946 | 0.0700 | -0.0246 (-0.0261, -0.0231) | 30 |
| Confounded, effect modification | mu0CalibrationError | 0.0121 | 0.0229 | 0.0108 (0.0074, 0.0141) | 30 |
| Confounded, effect modification | mu1CalibrationError | 0.0724 | 0.0428 | -0.0296 (-0.0316, -0.0276) | 30 |
| Confounded, effect modification | factualBrier | 0.1268 | 0.1247 | -0.0021 (-0.0024, -0.0018) | 30 |
| Confounded, effect modification | factualLogLoss | 0.4129 | 0.4065 | -0.0064 (-0.0073, -0.0054) | 30 |
| Confounded, effect modification | factualCalibrationError | 0.0434 | 0.0228 | -0.0206 (-0.0239, -0.0173) | 30 |
| Confounded, null | selectedLambda | 0.4069 | 0.0877 | -0.3192 (-0.3919, -0.2466) | 30 |
| Confounded, null | treatmentCoefficient | 0.0581 | 0.0757 | 0.0176 (-0.0016, 0.0368) | 30 |
| Confounded, null | meanAbsPlce | 0.0078 | 0.0118 | 0.0040 (0.0019, 0.0061) | 30 |
| Confounded, null | sdPlce | 0.0009 | 0.0029 | 0.0020 (0.0013, 0.0026) | 30 |
| Confounded, null | plceBias | -0.0075 | -0.0096 | -0.0021 (-0.0046, 0.0004) | 30 |
| Confounded, null | plceRmse | 0.0079 | 0.0121 | 0.0043 (0.0021, 0.0064) | 30 |
| Confounded, null | plceCorrelation | NA | NA | NA | 0 |
| Confounded, null | mu0Rmse | 0.0524 | 0.0420 | -0.0104 (-0.0117, -0.0091) | 30 |
| Confounded, null | mu1Rmse | 0.0521 | 0.0417 | -0.0104 (-0.0118, -0.0090) | 30 |
| Confounded, null | mu0CalibrationError | 0.0091 | 0.0099 | 0.0008 (-0.0005, 0.0021) | 30 |
| Confounded, null | mu1CalibrationError | 0.0142 | 0.0128 | -0.0014 (-0.0049, 0.0021) | 30 |
| Confounded, null | factualBrier | 0.1265 | 0.1256 | -0.0008 (-0.0010, -0.0007) | 30 |
| Confounded, null | factualLogLoss | 0.4179 | 0.4149 | -0.0031 (-0.0037, -0.0025) | 30 |
| Confounded, null | factualCalibrationError | 0.0134 | 0.0110 | -0.0023 (-0.0048, 0.0001) | 30 |
| Randomized, weak effect | selectedLambda | 32.9816 | 9.3063 | -23.6753 (-32.4402, -14.9104) | 30 |
| Randomized, weak effect | treatmentCoefficient | -0.0201 | -0.0996 | -0.0795 (-0.1162, -0.0427) | 30 |
| Randomized, weak effect | meanAbsPlce | 0.0023 | 0.0112 | 0.0089 (0.0050, 0.0127) | 30 |
| Randomized, weak effect | sdPlce | 0.0003 | 0.0035 | 0.0033 (0.0013, 0.0053) | 30 |
| Randomized, weak effect | plceBias | -0.0366 | -0.0279 | 0.0087 (0.0048, 0.0126) | 30 |
| Randomized, weak effect | plceRmse | 0.0392 | 0.0326 | -0.0066 (-0.0093, -0.0039) | 30 |
| Randomized, weak effect | plceCorrelation | 0.6409 | 0.6474 | 0.0064 (-0.0096, 0.0225) | 9 |
| Randomized, weak effect | mu0Rmse | 0.0687 | 0.0652 | -0.0035 (-0.0063, -0.0006) | 30 |
| Randomized, weak effect | mu1Rmse | 0.0565 | 0.0540 | -0.0025 (-0.0051, 0.0001) | 30 |
| Randomized, weak effect | mu0CalibrationError | 0.0198 | 0.0199 | 0.0001 (-0.0024, 0.0026) | 30 |
| Randomized, weak effect | mu1CalibrationError | 0.0206 | 0.0203 | -0.0003 (-0.0034, 0.0028) | 30 |
| Randomized, weak effect | factualBrier | 0.1160 | 0.1157 | -0.0004 (-0.0007, 0.0000) | 30 |
| Randomized, weak effect | factualLogLoss | 0.3936 | 0.3919 | -0.0017 (-0.0033, -0.0001) | 30 |
| Randomized, weak effect | factualCalibrationError | 0.0124 | 0.0157 | 0.0033 (0.0010, 0.0056) | 30 |

### Exemption contrast within each selector

| Scenario | Metric | `lambda.1se`: exempt - penalized (95% CI) | Pairs | `lambda.min`: exempt - penalized (95% CI) | Pairs |
|---|---|---:|---:|---:|---:|
| Randomized, main effect | treatmentCoefficient | -0.4966 (-0.5363, -0.4568) | 30 | -0.2592 (-0.2796, -0.2388) | 30 |
| Randomized, main effect | meanAbsPlce | 0.0485 (0.0453, 0.0517) | 30 | 0.0247 (0.0230, 0.0264) | 30 |
| Randomized, main effect | plceBias | 0.0485 (0.0453, 0.0517) | 30 | 0.0247 (0.0230, 0.0264) | 30 |
| Randomized, main effect | plceRmse | -0.0251 (-0.0282, -0.0220) | 30 | -0.0070 (-0.0110, -0.0031) | 30 |
| Randomized, main effect | plceCorrelation | 0.0003 (-0.0016, 0.0021) | 27 | 0.0019 (0.0007, 0.0031) | 30 |
| Randomized, main effect | mu0Rmse | 0.0008 (-0.0009, 0.0025) | 30 | -0.0010 (-0.0018, -0.0001) | 30 |
| Randomized, main effect | mu1Rmse | -0.0002 (-0.0028, 0.0025) | 30 | -0.0012 (-0.0031, 0.0007) | 30 |
| Randomized, main effect | mu0CalibrationError | -0.0141 (-0.0190, -0.0092) | 30 | -0.0041 (-0.0072, -0.0010) | 30 |
| Randomized, main effect | mu1CalibrationError | -0.0097 (-0.0125, -0.0068) | 30 | -0.0020 (-0.0054, 0.0013) | 30 |
| Randomized, main effect | factualBrier | 0.0000 (-0.0001, 0.0002) | 30 | -0.0001 (-0.0002, 0.0000) | 30 |
| Randomized, main effect | factualLogLoss | 0.0002 (-0.0006, 0.0010) | 30 | -0.0003 (-0.0007, 0.0000) | 30 |
| Randomized, main effect | factualCalibrationError | -0.0054 (-0.0078, -0.0030) | 30 | 0.0000 (-0.0012, 0.0012) | 30 |
| Confounded, main effect | treatmentCoefficient | -0.3237 (-0.3621, -0.2853) | 30 | -0.1971 (-0.2155, -0.1788) | 30 |
| Confounded, main effect | meanAbsPlce | 0.0322 (0.0285, 0.0360) | 30 | 0.0193 (0.0175, 0.0210) | 30 |
| Confounded, main effect | plceBias | 0.0322 (0.0285, 0.0360) | 30 | 0.0193 (0.0175, 0.0210) | 30 |
| Confounded, main effect | plceRmse | -0.0254 (-0.0276, -0.0231) | 30 | -0.0114 (-0.0142, -0.0087) | 30 |
| Confounded, main effect | plceCorrelation | 0.0338 (0.0274, 0.0402) | 29 | 0.0215 (0.0171, 0.0259) | 30 |
| Confounded, main effect | mu0Rmse | -0.0043 (-0.0055, -0.0032) | 30 | -0.0034 (-0.0043, -0.0026) | 30 |
| Confounded, main effect | mu1Rmse | -0.0051 (-0.0065, -0.0037) | 30 | -0.0035 (-0.0046, -0.0025) | 30 |
| Confounded, main effect | mu0CalibrationError | -0.0136 (-0.0159, -0.0113) | 30 | -0.0044 (-0.0070, -0.0018) | 30 |
| Confounded, main effect | mu1CalibrationError | -0.0109 (-0.0133, -0.0085) | 30 | -0.0052 (-0.0071, -0.0033) | 30 |
| Confounded, main effect | factualBrier | -0.0001 (-0.0002, 0.0000) | 30 | -0.0001 (-0.0002, -0.0001) | 30 |
| Confounded, main effect | factualLogLoss | -0.0006 (-0.0012, 0.0001) | 30 | -0.0007 (-0.0011, -0.0004) | 30 |
| Confounded, main effect | factualCalibrationError | 0.0003 (-0.0025, 0.0030) | 30 | 0.0000 (-0.0011, 0.0010) | 30 |
| Confounded, effect modification | treatmentCoefficient | 0.1125 (0.0804, 0.1446) | 30 | 0.0161 (0.0013, 0.0308) | 30 |
| Confounded, effect modification | meanAbsPlce | 0.0148 (0.0108, 0.0189) | 30 | 0.0040 (0.0027, 0.0052) | 30 |
| Confounded, effect modification | plceBias | -0.0147 (-0.0188, -0.0105) | 30 | -0.0020 (-0.0038, -0.0002) | 30 |
| Confounded, effect modification | plceRmse | 0.0022 (0.0006, 0.0037) | 30 | 0.0006 (0.0001, 0.0011) | 30 |
| Confounded, effect modification | plceCorrelation | -0.0025 (-0.0035, -0.0014) | 30 | -0.0586 (-0.1770, 0.0597) | 30 |
| Confounded, effect modification | mu0Rmse | 0.0023 (0.0008, 0.0039) | 30 | 0.0008 (0.0003, 0.0013) | 30 |
| Confounded, effect modification | mu1Rmse | 0.0007 (-0.0002, 0.0016) | 30 | 0.0000 (-0.0003, 0.0002) | 30 |
| Confounded, effect modification | mu0CalibrationError | 0.0018 (-0.0008, 0.0043) | 30 | 0.0009 (0.0003, 0.0016) | 30 |
| Confounded, effect modification | mu1CalibrationError | 0.0011 (-0.0003, 0.0025) | 30 | -0.0003 (-0.0007, 0.0001) | 30 |
| Confounded, effect modification | factualBrier | -0.0001 (-0.0002, 0.0000) | 30 | 0.0000 (0.0000, 0.0000) | 30 |
| Confounded, effect modification | factualLogLoss | 0.0001 (-0.0003, 0.0004) | 30 | 0.0001 (0.0000, 0.0002) | 30 |
| Confounded, effect modification | factualCalibrationError | -0.0024 (-0.0034, -0.0013) | 30 | 0.0003 (-0.0002, 0.0009) | 30 |
| Confounded, null | treatmentCoefficient | 0.1786 (0.1392, 0.2180) | 30 | 0.0587 (0.0362, 0.0812) | 30 |
| Confounded, null | meanAbsPlce | 0.0237 (0.0191, 0.0284) | 30 | 0.0085 (0.0061, 0.0109) | 30 |
| Confounded, null | plceBias | -0.0231 (-0.0282, -0.0180) | 30 | -0.0075 (-0.0103, -0.0046) | 30 |
| Confounded, null | plceRmse | 0.0238 (0.0192, 0.0285) | 30 | 0.0087 (0.0062, 0.0112) | 30 |
| Confounded, null | plceCorrelation | NA | 0 | NA | 0 |
| Confounded, null | mu0Rmse | 0.0044 (0.0028, 0.0060) | 30 | 0.0018 (0.0009, 0.0026) | 30 |
| Confounded, null | mu1Rmse | 0.0041 (0.0023, 0.0059) | 30 | 0.0015 (0.0008, 0.0022) | 30 |
| Confounded, null | mu0CalibrationError | 0.0075 (0.0041, 0.0110) | 30 | 0.0030 (0.0015, 0.0046) | 30 |
| Confounded, null | mu1CalibrationError | 0.0113 (0.0075, 0.0151) | 30 | 0.0024 (0.0010, 0.0037) | 30 |
| Confounded, null | factualBrier | 0.0001 (0.0000, 0.0003) | 30 | 0.0001 (0.0000, 0.0001) | 30 |
| Confounded, null | factualLogLoss | 0.0005 (0.0000, 0.0011) | 30 | 0.0003 (0.0001, 0.0005) | 30 |
| Confounded, null | factualCalibrationError | 0.0000 (-0.0009, 0.0009) | 30 | -0.0001 (-0.0007, 0.0006) | 30 |
| Randomized, weak effect | treatmentCoefficient | -0.3656 (-0.4676, -0.2636) | 30 | -0.2903 (-0.3742, -0.2065) | 30 |
| Randomized, weak effect | meanAbsPlce | 0.0427 (0.0325, 0.0529) | 30 | 0.0338 (0.0254, 0.0422) | 30 |
| Randomized, weak effect | plceBias | 0.0409 (0.0297, 0.0521) | 30 | 0.0322 (0.0229, 0.0414) | 30 |
| Randomized, weak effect | plceRmse | -0.0082 (-0.0145, -0.0020) | 30 | -0.0013 (-0.0087, 0.0062) | 30 |
| Randomized, weak effect | plceCorrelation | -0.0025 (-0.0091, 0.0040) | 9 | -0.0018 (-0.0048, 0.0013) | 26 |
| Randomized, weak effect | mu0Rmse | 0.0002 (-0.0015, 0.0019) | 30 | 0.0005 (-0.0009, 0.0019) | 30 |
| Randomized, weak effect | mu1Rmse | 0.0005 (-0.0018, 0.0029) | 30 | -0.0003 (-0.0022, 0.0015) | 30 |
| Randomized, weak effect | mu0CalibrationError | -0.0014 (-0.0072, 0.0044) | 30 | 0.0002 (-0.0043, 0.0046) | 30 |
| Randomized, weak effect | mu1CalibrationError | -0.0003 (-0.0053, 0.0048) | 30 | 0.0004 (-0.0043, 0.0051) | 30 |
| Randomized, weak effect | factualBrier | 0.0000 (-0.0002, 0.0001) | 30 | 0.0000 (-0.0002, 0.0001) | 30 |
| Randomized, weak effect | factualLogLoss | -0.0001 (-0.0009, 0.0007) | 30 | -0.0001 (-0.0008, 0.0005) | 30 |
| Randomized, weak effect | factualCalibrationError | 0.0044 (0.0016, 0.0072) | 30 | 0.0026 (0.0007, 0.0045) | 30 |

## Scope and follow-up

This benchmark covers one backend (`glmnet`), one learner (S-learner), one
mixing parameter (`alpha = 0`, Ridge), binary outcomes, and one set of
simulated data-generating processes. It supports documenting `lambda.min` as an
opt-in for Ridge S-learners where improved risk calibration and main-effect
prediction error are desired, while retaining `lambda.1se` as the package-wide
default. It does not support changing the shared default for lasso,
separate-arm T/X outcome models, or continuous Gaussian fits without additional
evidence in those consumers, nor does it establish a causal-performance benefit
in clinical data.
