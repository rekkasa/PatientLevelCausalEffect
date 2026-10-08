# Function: `fit()`

## Purpose
Function that trains a model using `PatientLevelPrediction` R-pacakge (from now on called PLP).

## Signature
`fit(data, population)`
It should be called as SLearner$fit(data, population). It is a new method of class SLearner

## Inputs
- data: an object of class CateData
- population: a dataframe generated with function `deriveTrainingPopulation`.

## Output
- A PLP model object.

## Dependencies

## Behavior
- Both `data` and `population` are always passed to `fit`.
- This is a new method for R-6 class SLearner.
- The method fits the model on the entire population predicting the outcome.
- The covariates used come from cateData.
- The plp model is stored in directory `results/BaseModels` directory.
- If `results/BaseModels` does not exist, create it.
- The exact `PatientLevelPrediction` fitting and tuning settings for PLP should
  be available from SLearner$getSettings() method.
- The logger:
  - Informs of launching the prediction session
  - Hands over to PLP logger
  - Make sure that the PLP logger is writing to our logger and it doesnt start
    a new one.

## Tests

## Out of scope
- Computation of conditional average treatment effect.
- Plots of any kind.
- Derivation of `data` or `population` or `cateData`.
