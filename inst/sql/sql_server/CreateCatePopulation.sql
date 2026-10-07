WITH treatment_episodes AS (
  SELECT
    subject_id AS subjectId,
    cohort_start_date AS indexDate,
    cohort_end_date AS cohortEndDate,
    cohort_definition_id AS cohortDefinitionId,
    1 AS treatment
  FROM @cohort_database_schema.@cohort_table
  WHERE cohort_definition_id = @target_id
  UNION ALL
  SELECT
    subject_id AS subjectId,
    cohort_start_date AS indexDate,
    cohort_end_date AS cohortEndDate,
    cohort_definition_id AS cohortDefinitionId,
    0 AS treatment
  FROM @cohort_database_schema.@cohort_table
  WHERE cohort_definition_id = @comparator_id
), observed_episodes AS (
  SELECT
    episode.*,
    observation_period.observation_period_start_date AS
      observationPeriodStartDate,
    observation_period.observation_period_end_date AS
      observationPeriodEndDate
  FROM treatment_episodes AS episode
  INNER JOIN @cdm_database_schema.observation_period AS observation_period
    ON episode.subjectId = observation_period.person_id
   AND episode.indexDate BETWEEN
     observation_period.observation_period_start_date AND
     observation_period.observation_period_end_date
), unambiguous_episodes AS (
  SELECT episode.*
  FROM observed_episodes AS episode
  WHERE NOT EXISTS (
    SELECT 1
    FROM observed_episodes AS other_episode
    WHERE other_episode.subjectId = episode.subjectId
      AND other_episode.indexDate = episode.indexDate
      AND other_episode.treatment <> episode.treatment
  )
), washed_out_episodes AS (
  SELECT episode.*
  FROM unambiguous_episodes AS episode
  WHERE NOT EXISTS (
    SELECT 1
    FROM @cohort_database_schema.@cohort_table AS prior_episode
    WHERE prior_episode.subject_id = episode.subjectId
      AND prior_episode.cohort_definition_id IN (@target_id, @comparator_id)
      AND prior_episode.cohort_start_date < episode.indexDate
      AND prior_episode.cohort_start_date >= DATEADD(
        day,
        -@washout_period,
        episode.indexDate
      )
  )
), selected_episodes AS (
  SELECT
    episode.*,
    CASE
      WHEN episode.cohortEndDate < episode.observationPeriodEndDate
        THEN episode.cohortEndDate
      ELSE episode.observationPeriodEndDate
    END AS followUpEndDate,
    ROW_NUMBER() OVER (
      PARTITION BY episode.subjectId
      ORDER BY episode.indexDate, episode.treatment
    ) AS subjectEpisodeNumber
  FROM washed_out_episodes AS episode
)
SELECT
  ROW_NUMBER() OVER (
    ORDER BY subjectId, indexDate, treatment, cohortDefinitionId
  ) AS rowId,
  subjectId,
  treatment,
  cohortDefinitionId,
  indexDate,
  cohortEndDate,
  observationPeriodStartDate,
  observationPeriodEndDate,
  followUpEndDate
FROM selected_episodes
WHERE @first_exposure_only = 0
   OR subjectEpisodeNumber = 1
