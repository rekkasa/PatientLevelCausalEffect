createOutcomeModel <- function(outcomeModelSettings) {
	validateOutcomeModelSettings(settings = outcomeModelSettings)
	if (inherits(x = outcomeModelSettings, what = "PlpOutcomeModelSettings")) {
		return(PlpOutcomeModel$new(outcomeModelSettings = outcomeModelSettings))
	}
	GlmnetOutcomeModel$new(outcomeModelSettings = outcomeModelSettings)
}
