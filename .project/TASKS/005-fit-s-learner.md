# Function: `trainSLearner()`

## Purpose
Fits an S-Learner model.

## Signature
fitSLearner(data, settings, outcomeId, outputDirectory)

## Inputs
- data: An object of class `PlceData`.
- settings: An object of class `SLearnerSettings`.
- outcomeId: An integer, the id of the outcome we are developing the predictions
- outputDirectory: The location the model will be stored.

## Output
An object of class `SLearner`. Contains the follwing methods

- fit(): Trains the S-learner model.
- predict(): Predicts conditional average treatment effect for dataset.
- getModel(): Returns the trained model of class `OutcomeModel`.
- getData(): Returns the object of class `PlceData` the model was trained on.

## Dependencies

## Behavior

### fit(cateData, sLearnerSettings, outcomeId, outputDirectory)

- Starts with input validations.
- cateData <- addTreatmentAsCovariate(cateData)
- population <- deriveTrainingPopulation(cateData, outcomeId)
- Before fitting, there should be evaluation of correlation beween treatment
  covariate and the rest of the covariates.
    - If correlation larger than 0.9 throw an error.
    - The issue in this case is that maybe some of the covariates used to
      define treatment have not been excluded from the covariates.
    - The error message should point to the covariate ids that were problematic.
- model <- PlpOutcomeModel$new(sLearnerSettings$modelSettings)
- fit <- model$fit(cateData, population, outputDirectory)

### predict(data, population, model)

Inputs:

- data: object of class `PlceData`.
- model: variable created from `SLearner$getModel()`.
- population: a `data.frame` with columns:
    - rowId
    - treatment
    - outcomeCount
    - timeAtRisk
    - daysToEvent
    - survivalTime

How it works:

- Predicts once setting all patients to treatment = 1 to get predictionAllTreated:
    - cateData1 <- setTreatment(data = cateData, setTo = 1) -- See below for setTreatment()
    - fit$predict(cateData1, population)
- Predicts once setting all patients to treatment = 0 to get predictionAllUntreated:
    - cateData0 <- setTreatment(data = cateData, setTo = 0) -- See below for setTreatment()
    - fit$predict(cateData0, population)
- Returns for every patient the difference predictionAllUntreated - predictionAllTreated
    - This is done by adding a new column named `cate` to the population
      data.frame.
- At the moment we only support logistic regression models.

#### setTreatment(data, setTo)

This is a helper function, not exported. It receives an object `data` of class
`PlceData` and sets the treatment variable to the value of input `setTo`.

> **IMPORTANT:** 
>
> It generates a copy of cateData and modifies that. It should never modify it
> in place. The function returns the updated copy of cateData.

- Runs validations on input:
    - `data` must be of class `PlceData` and must have a covariate named Treatment.
    - `setTo`: For now it must be 0 or 1.


## Tests

## Out of scope
