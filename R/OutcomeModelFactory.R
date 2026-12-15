createOutcomeModel <- function(outcomeModelSettings, treatmentCovariateId = NULL) {
	validateOutcomeModelSettings(settings = outcomeModelSettings)
	treatmentCovariateId <- validateTreatmentCovariateId(
		treatmentCovariateId = treatmentCovariateId
	)
	if (inherits(x = outcomeModelSettings, what = "PlpOutcomeModelSettings")) {
		return(PlpOutcomeModel$new(
			outcomeModelSettings = outcomeModelSettings,
			treatmentCovariateId = treatmentCovariateId
		))
	}
	GlmnetOutcomeModel$new(
		outcomeModelSettings = outcomeModelSettings,
		treatmentCovariateId = treatmentCovariateId
	)
}

validateTreatmentCovariateId <- function(treatmentCovariateId) {
	if (is.null(treatmentCovariateId)) {
		return(NULL)
	}
	valid <- is.numeric(treatmentCovariateId) &&
		!is.complex(treatmentCovariateId) &&
		is.null(dim(treatmentCovariateId)) &&
		is.null(attributes(treatmentCovariateId)) &&
		length(treatmentCovariateId) == 1L &&
		!is.na(treatmentCovariateId) &&
		is.finite(treatmentCovariateId) &&
		treatmentCovariateId == floor(treatmentCovariateId)
	if (!valid) {
		rlang::abort(
			"treatmentCovariateId must be NULL or one finite whole-number numeric ID."
		)
	}
	as.numeric(treatmentCovariateId)
}

validateTreatmentCovariateFeature <- function(featureSchema, treatmentCovariateId) {
	if (is.null(treatmentCovariateId)) {
		return(invisible(NULL))
	}
	matches <- sum(featureSchema$covariateIds == treatmentCovariateId)
	if (matches != 1L) {
		rlang::abort("treatmentCovariateId must identify exactly one fitted feature.")
	}
	invisible(NULL)
}
