SELECT
  population.rowId,
  outcome.cohort_definition_id AS outcomeId,
  outcome.cohort_start_date AS outcomeDate,
  DATEDIFF(day, population.indexDate, outcome.cohort_start_date)
    AS daysToEvent
FROM @population_table AS population
INNER JOIN @outcome_database_schema.@outcome_table AS outcome
  ON population.subjectId = outcome.subject_id
 AND outcome.cohort_definition_id IN (@outcome_ids)
 AND outcome.cohort_start_date >= DATEADD(
   day,
   -@prior_outcome_lookback,
   population.indexDate
 )
 AND outcome.cohort_start_date <= population.followUpEndDate
