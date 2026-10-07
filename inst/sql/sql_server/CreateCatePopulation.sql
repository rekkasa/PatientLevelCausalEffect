WITH treatment_episodes AS (
	SELECT
		subject_id,
		cohort_start_date AS index_date,
		cohort_end_date,
		cohort_definition_id,
		1 AS treatment
	FROM @cohort_database_schema.@cohort_table
	WHERE cohort_definition_id = @target_id
	UNION ALL
	SELECT
		subject_id,
		cohort_start_date AS index_date,
		cohort_end_date,
		cohort_definition_id,
		0 AS treatment
	FROM @cohort_database_schema.@cohort_table
	WHERE cohort_definition_id = @comparator_id
),
observed_episodes AS (
	SELECT
		episode.*,
		observation_period.observation_period_start_date AS observation_period_start_date,
		observation_period.observation_period_end_date AS observation_period_end_date
	FROM treatment_episodes AS episode
	INNER JOIN @cdm_database_schema.observation_period AS observation_period
		ON episode.subject_id = observation_period.person_id
		AND episode.index_date BETWEEN
			observation_period.observation_period_start_date AND
			observation_period.observation_period_end_date
),
unambiguous_episodes AS (
	SELECT episode.*
	FROM observed_episodes AS episode
	WHERE NOT EXISTS (
		SELECT 1
		FROM observed_episodes AS other_episode
		WHERE other_episode.subject_id = episode.subject_id
			AND other_episode.index_date = episode.index_date
			AND other_episode.treatment <> episode.treatment
	)
),
washed_out_episodes AS (
	SELECT episode.*
	FROM unambiguous_episodes AS episode
	WHERE NOT EXISTS (
		SELECT 1
		FROM @cohort_database_schema.@cohort_table AS prior_episode
		WHERE prior_episode.subject_id = episode.subject_id
			AND prior_episode.cohort_definition_id IN (@target_id, @comparator_id)
			AND prior_episode.cohort_start_date < episode.index_date
			AND prior_episode.cohort_start_date >= DATEADD(
				DAY,
				-@washout_period,
				episode.index_date
			)
	)
),
selected_episodes AS (
	SELECT
		episode.*,
		CASE
			WHEN episode.cohort_end_date < episode.observation_period_end_date
				THEN episode.cohort_end_date
			ELSE episode.observation_period_end_date
		END AS follow_up_end_date,
		ROW_NUMBER() OVER (
			PARTITION BY episode.subject_id
			ORDER BY episode.index_date, episode.treatment
		) AS subject_episode_number
	FROM washed_out_episodes AS episode
)
SELECT
	ROW_NUMBER() OVER (
		ORDER BY subject_id, index_date, treatment, cohort_definition_id
	) AS row_id,
	subject_id,
	treatment,
	cohort_definition_id,
	index_date,
	cohort_end_date,
	observation_period_start_date,
	observation_period_end_date,
	follow_up_end_date
FROM selected_episodes
WHERE @first_exposure_only = 0
	OR subject_episode_number = 1
