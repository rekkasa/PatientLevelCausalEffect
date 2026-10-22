# Function: `TLearner$predict()`

## Purpose
Predicts outcome probabilities on for treated and untreated patients in a
population using the treatment and comparator trained models using
TLearner$fit(). Then, calculates the risk differences mu0-mu1 as the estiamted
conditional average treatment effect.

## Signature

`TLearner$predict(data, population)`

## Inputs

### data

An object of class `PlceData`.

### population

An object accessed through `data@population`.

## Output

An object of class `data.frame` with columns:

- rowId
- mu0: prediction on every patient in the population using the model trained on the comparator group.
- mu1: prediction on every patient in the population using the model trained on the treatment group.
- cate: mu0 - mu1, the predicted conditional average treatment effect on every patient in the population.

## Dependencies

## Behavior

- Validates that the model is fitted.
- Validates inputs.
- It does NOT add treatment as covariate.
- Predicts on all members of the population, using the two different models:

```
mu0 <- private$comparatorOutcomeModel$predictRisk(data = data, population = population)
mu1 <- private$targetOutcomeModel$predictRisk(data = data, population = population)
```

- Checks if a `Cyclops` logistic regression model was fitted in any case (try to make the code below more efficient):

```
settingsComparatorOutcomeModel <- private$comparatorOutcomeModel$getSettings()
isLogistic <- identical(
			    x = settingsComparatorOutcomeModel$modelSettings$settings$modelType,
				y = "binary"
			  ) && identical(
				     x = settingsComparatorOutcomeModel$modelSettings$settings$cyclopsModelType,
					 y = "logistic"
				   )
if (isLogistic) {
  mu0 <- plogis(mu0)
}

settingsTargetOutcomeModel <- private$targetOutcomeModel$getSettings()
isLogistic <- identical(
			    x = settingsTargetOutcomeModel$modelSettings$settings$modelType,
				y = "binary"
			  ) && identical(
				     x = settingsTargetOutcomeModel$modelSettings$settings$cyclopsModelType,
					 y = "logistic"
				   )
if (isLogistic) {
  mu1 <- plogis(mu1)
}
```

- Validates probabilities
- Returns the data.frame with the predictions on the supplied population.


## Tests

## Out of scope
