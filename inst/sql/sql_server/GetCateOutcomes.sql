SELECT
	population.row_id,
	outcome.cohort_definition_id AS outcome_id,
	outcome.cohort_start_date AS outcome_date,
	DATEDIFF(DAY, population.index_date, outcome.cohort_start_date) AS days_to_event
FROM @population_table AS population
INNER JOIN @outcome_database_schema.@outcome_table AS outcome
	ON population.subject_id = outcome.subject_id
	AND outcome.cohort_definition_id IN (@outcome_ids)
	AND outcome.cohort_start_date >= DATEADD(
		DAY,
		-@prior_outcome_lookback,
		population.index_date
	)
	AND outcome.cohort_start_date <= population.follow_up_end_date
