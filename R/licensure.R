box::use(
  DBI[dbGetQuery],
  shiny[div, span, h5, p],
)

# Projections longer than this show no completion date
MAX_PROJECTION_MONTHS <- 600

#' Derive the required hours for each category from a user's goals
#' @param user_cfg Named list of the signed-in user's tracking goals (see R/users.R get_user_config)
#' @return Named list of required hours. The main categories always add up to `total`.
get_required_hours <- function(user_cfg) {
  therapy <- user_cfg$therapy_hours_goal
  supervision <- user_cfg$supervision_individual_goal +
    user_cfg$supervision_group_goal
  admin <- max(0, user_cfg$total_hours_goal - therapy - supervision)

  list(
    total = therapy + supervision + admin,
    therapy = therapy,
    individual = max(0, therapy - user_cfg$relational_hours_goal),
    relational = user_cfg$relational_hours_goal,
    supervision = supervision,
    supervision_individual = user_cfg$supervision_individual_goal,
    supervision_group = user_cfg$supervision_group_goal,
    admin = admin
  )
}

#' Count the logged hours that apply toward licensure
#'
#' Hours past a main category goal do not count. Relational hours are a minimum
#' within therapy: extra relational hours can fill the therapy goal, but extra
#' individual hours cannot replace missing relational hours. Each supervision
#' type counts up to its own goal. The total therefore reaches the required
#' hours only when every goal is met.
#' @param hours Named list of logged hours (individual, relational, supervision_individual, supervision_group, admin)
#' @param required Required hours from get_required_hours()
#' @return Named list of counted hours per main category, and their total
#' @export
count_licensure_hours <- function(hours, required) {
  therapy <- min(
    required$therapy,
    hours$relational + min(hours$individual, required$individual)
  )
  supervision <- min(
    hours$supervision_individual,
    required$supervision_individual
  ) +
    min(hours$supervision_group, required$supervision_group)
  admin <- min(hours$admin, required$admin)

  list(
    therapy = therapy,
    supervision = supervision,
    admin = admin,
    total = therapy + supervision + admin
  )
}

#' Project the months until every licensure goal is met
#' @param hours Named list of logged hours (see count_licensure_hours)
#' @param pace Named list of recent average monthly hours, with the same names as `hours`
#' @param required Required hours from get_required_hours()
#' @return Whole months (0 when all goals are met), or NA when the recent pace does not meet them
#' @export
project_months_remaining <- function(hours, pace, required) {
  for (month in 0:MAX_PROJECTION_MONTHS) {
    projected <- Map(
      function(logged, monthly) logged + monthly * month,
      hours,
      pace[names(hours)]
    )
    if (
      count_licensure_hours(projected, required)$total >= required$total - 1e-6
    ) {
      return(month)
    }
  }
  NA_integer_
}

#' Sum logged hours by licensure category
#' @param pool Database connection pool
#' @param tbl Hours table name (see db$get_table_name)
#' @param track_relational Whether the user tracks relational hours
#' @param where Optional SQL WHERE clause
#' @return Named list with `hours` (sums per category) and `months` (calendar months with entries)
sum_hours <- function(pool, tbl, track_relational, where = "") {
  result <- dbGetQuery(
    pool,
    sprintf(
      "
      SELECT
        SUM(individual) as individual,
        SUM(%s) as relational,
        SUM(supervision_individual) as supervision_individual,
        SUM(supervision_group) as supervision_group,
        SUM(consultation + case_notes + session_plan + emails + letters +
            staff_meetings + cont_ed + exam_prep + travel + shopping + other) as admin,
        COUNT(DISTINCT date_trunc('month', start_date)) as months
      FROM %s %s",
      if (track_relational) "relational_couple + relational_family" else "0",
      tbl,
      where
    )
  )
  result[is.na(result)] <- 0 # brand-new accounts have zero rows, so every SUM() comes back NULL/NA
  result <- lapply(result, as.numeric)

  list(
    hours = result[setdiff(names(result), "months")],
    months = result$months
  )
}

# Rounds down, so 100% shows only when the goal is met
safe_percent <- function(completed, required) {
  if (required <= 0) {
    return(0)
  }
  min(100, floor(round(completed / required * 1000, 6)) / 10)
}

#' Get licensure progress metrics
#' @param pool Database connection pool
#' @param tbl Hours table name (see db$get_table_name)
#' @param user_cfg Named list of the signed-in user's tracking goals (see R/users.R get_user_config)
#' @return Named list with licensure progress metrics. `*_total` values are logged
#'   hours, except `licensure_total`, which is counted hours.
#' @export
get_licensure_progress <- function(pool, tbl, user_cfg) {
  required <- get_required_hours(user_cfg)
  track_relational <- required$relational > 0
  track_supervision_individual <- required$supervision_individual > 0
  track_supervision_group <- required$supervision_group > 0

  hours <- sum_hours(pool, tbl, track_relational)$hours
  recent <- sum_hours(
    pool,
    tbl,
    track_relational,
    "WHERE start_date >= current_date - interval '3 months'"
  )
  if (!track_supervision_individual) {
    hours$supervision_individual <- 0
  }
  if (!track_supervision_group) {
    hours$supervision_group <- 0
  }

  counted <- count_licensure_hours(hours, required)
  pace <- lapply(recent$hours, function(total) total / max(1, recent$months))

  therapy_total <- hours$individual + hours$relational
  supervision_total <- hours$supervision_individual + hours$supervision_group

  list(
    has_hours = sum(unlist(hours)) > 0,
    months_remaining = project_months_remaining(hours, pace, required),

    licensure_total = round(counted$total, 1),
    licensure_remaining = round(max(0, required$total - counted$total), 1),
    licensure_percent = safe_percent(counted$total, required$total),
    licensure_required = required$total,

    therapy_total = round(therapy_total, 1),
    therapy_required = required$therapy,
    therapy_percent = safe_percent(counted$therapy, required$therapy),
    therapy_uncounted = round(therapy_total - counted$therapy, 1),

    individual_total = round(hours$individual, 1),
    individual_required = required$individual,
    individual_percent = safe_percent(hours$individual, required$individual),

    relational_total = round(hours$relational, 1),
    relational_required = required$relational,
    relational_percent = safe_percent(hours$relational, required$relational),

    supervision_total = round(supervision_total, 1),
    supervision_required = required$supervision,
    supervision_percent = safe_percent(
      counted$supervision,
      required$supervision
    ),
    supervision_uncounted = round(supervision_total - counted$supervision, 1),

    supervision_individual_total = round(hours$supervision_individual, 1),
    supervision_individual_required = required$supervision_individual,
    supervision_individual_percent = safe_percent(
      hours$supervision_individual,
      required$supervision_individual
    ),

    supervision_group_total = round(hours$supervision_group, 1),
    supervision_group_required = required$supervision_group,
    supervision_group_percent = safe_percent(
      hours$supervision_group,
      required$supervision_group
    ),

    admin_total = round(hours$admin, 1),
    admin_required = required$admin,
    admin_percent = safe_percent(counted$admin, required$admin),
    admin_uncounted = round(hours$admin - counted$admin, 1),

    track_relational = track_relational,
    track_supervision_individual = track_supervision_individual,
    track_supervision_group = track_supervision_group
  )
}

#' Generate a progress bar UI component
#' @param value Current value
#' @param max Maximum value
#' @param percent_complete Percentage complete (0-100)
#' @param label Label for the progress bar
#' @param color Color for the progress bar
#' @param uncounted Logged hours that do not count toward licensure
#' @return HTML for the progress bar component
#' @export
create_progress_bar <- function(
  value,
  max,
  percent_complete,
  label,
  color = "primary",
  uncounted = 0
) {
  div(
    class = "mb-3",
    div(
      class = "d-flex justify-content-between align-items-center mb-1",
      span(label, style = "font-weight: 500;"),
      span(
        paste0(value, " / ", max, " hrs (", percent_complete, "%)"),
        class = "small"
      )
    ),
    div(
      class = "progress",
      style = "height: 12px;",
      div(
        class = paste0("progress-bar bg-", color),
        role = "progressbar",
        style = paste0("width: ", percent_complete, "%;"),
        `aria-valuenow` = percent_complete,
        `aria-valuemin` = "0",
        `aria-valuemax` = "100"
      )
    ),
    if (uncounted > 0) {
      div(
        class = "text-muted small mt-1",
        paste0(
          uncounted,
          if (percent_complete >= 100 || max <= 0) {
            " hrs over goal, not counted"
          } else {
            " hrs not counted, another sub-goal is still short"
          }
        )
      )
    }
  )
}

#' Generate licensure progress UI
#' @param licensure_data Licensure progress data
#' @param estimated_completion_date Estimated completion date (optional)
#' @return UI elements for licensure progress display
#' @export
render_licensure_progress <- function(
  licensure_data,
  estimated_completion_date = "..."
) {
  div(
    class = "licensure-progress",
    div(
      class = "row mb-3",
      div(
        class = "col-6 mb-2",
        div(
          class = "card h-100",
          div(
            class = "card-body p-3",
            h5("Hours Completed", class = "card-title mb-1"),
            p(
              class = "card-text display-6 mb-0",
              licensure_data$licensure_total
            ),
            p(
              class = "card-text text-muted small",
              paste0(licensure_data$licensure_percent, "% of required hours")
            )
          )
        )
      ),
      div(
        class = "col-6 mb-2",
        div(
          class = "card h-100",
          div(
            class = "card-body p-3",
            h5("Hours Remaining", class = "card-title mb-1"),
            p(
              class = "card-text display-6 mb-0",
              licensure_data$licensure_remaining
            ),
            p(
              class = "card-text text-muted small",
              span(id = "estimated_completion", estimated_completion_date)
            )
          )
        )
      )
    ),

    create_progress_bar(
      licensure_data$licensure_total,
      licensure_data$licensure_required,
      licensure_data$licensure_percent,
      "Overall Progress",
      "custom-pink"
    ),

    h5("Requirements", class = "mt-3 mb-3"),

    create_progress_bar(
      licensure_data$therapy_total,
      licensure_data$therapy_required,
      licensure_data$therapy_percent,
      "Therapy Hours",
      "custom-pink",
      uncounted = licensure_data$therapy_uncounted
    ),

    div(
      class = "ms-4 mb-2",
      create_progress_bar(
        licensure_data$individual_total,
        licensure_data$individual_required,
        licensure_data$individual_percent,
        "Individual Therapy",
        "custom-pink"
      )
    ),

    if (licensure_data$track_relational) {
      div(
        class = "ms-4 mb-2",
        create_progress_bar(
          licensure_data$relational_total,
          licensure_data$relational_required,
          licensure_data$relational_percent,
          "Relational Therapy",
          "custom-pink"
        )
      )
    },

    create_progress_bar(
      licensure_data$supervision_total,
      licensure_data$supervision_required,
      licensure_data$supervision_percent,
      "Supervision Hours",
      "custom-pink",
      uncounted = licensure_data$supervision_uncounted
    ),

    if (licensure_data$track_supervision_individual) {
      div(
        class = "ms-4 mb-2",
        create_progress_bar(
          licensure_data$supervision_individual_total,
          licensure_data$supervision_individual_required,
          licensure_data$supervision_individual_percent,
          "Individual Supervision",
          "custom-pink"
        )
      )
    },

    if (licensure_data$track_supervision_group) {
      div(
        class = "ms-4 mb-2",
        create_progress_bar(
          licensure_data$supervision_group_total,
          licensure_data$supervision_group_required,
          licensure_data$supervision_group_percent,
          "Group Supervision",
          "custom-pink"
        )
      )
    },

    create_progress_bar(
      licensure_data$admin_total,
      licensure_data$admin_required,
      licensure_data$admin_percent,
      "Admin/Other Hours",
      "custom-pink",
      uncounted = licensure_data$admin_uncounted
    )
  )
}
