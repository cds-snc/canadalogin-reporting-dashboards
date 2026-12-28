#' Preflight data-source validation.
#'
#' Runs in the dashboard's setup chunk. Prints a numbered checklist and returns
#' the result. A failed check raises a banner instead of stopping the render.
#' The banner and status writers are shared, in common/preflight.R.
#'
#' Source common/setup.R and R/metrics.R first. Expects an open `con`.

run_preflight_safety_check <- function(con,
                                       today = Sys.Date(),
                                       lookback_days = 14L,
                                       min_auth_success_rate = 0.50,
                                       collapse_to = 0.10,
                                       collapse_min_prior = 1000,
                                       coverage_min_days = 7L) {

  # Helpers --------------------------------------------------------------------

  # "Sun Aug 10", or "no data" for the non-finite max() an empty table yields.
  format_date <- function(d) {
    labels <- rep("no data", length(d))
    finite <- is.finite(as.numeric(d))
    labels[finite] <- format(as.Date(d[finite], origin = "1970-01-01"),
                             "%a %b %d")
    labels
  }

  as_percent <- function(x) sprintf("%.0f%%", x * 100)

  # Accumulated so every check runs, rather than stopping at the first problem.
  checks <- list()
  record_check <- function(slug, title, passed, details = character()) {
    checks[[length(checks) + 1L]] <<- list(
      slug = slug, title = as.character(title), passed = passed,
      details = as.character(details)
    )
  }

  # Date anchors ---------------------------------------------------------------

  # Yesterday's rows land at about 06:00 ET, so this is the newest day to expect
  newest_expected <- today - ibm_verify_lag_days
  expected_days <- seq(newest_expected - (lookback_days - 1L), newest_expected,
                       by = "day")
  as_of <- ibm_verify_data_through(con)

  # Check 1 - freshness (daily rows through yesterday, no gaps) -----------------

  tables <- list(
    events_auth_total_logins = auth_totals(con),
    events_app_login_counts  = app_logins(con),
    events_mfa_activity      = mfa_activity(con)
  )

  freshness_problems <- character()
  for (name in names(tables)) {
    days_present <- unique(tables[[name]]$date)
    missing <- expected_days[!expected_days %in% days_present]
    if (length(missing) > 0) {
      # Capped: the full list would overflow the banner.
      shown <- format_date(utils::head(missing, 5))
      freshness_problems <- c(
        freshness_problems,
        glue("{name}: no rows for {length(missing)} day(s), including ",
             "{glue_collapse(shown, sep = ', ')}; newest day is ",
             "{format_date(max(days_present))}")
      )
    }
  }

  record_check(
    "verify-freshness",
    glue("All three tables must report through ",
         "{format_date(newest_expected)} with no gaps over the last ",
         "{lookback_days} days"),
    passed = length(freshness_problems) == 0,
    details = if (length(freshness_problems) == 0) {
      glue("{glue_collapse(names(tables), sep = ', ')} are all current ",
           "through {format_date(newest_expected)}")
    } else {
      freshness_problems
    }
  )

  # Check 1b - average daily users coverage -------------------------------------
  #
  # average_daily_users() divides by the days in the window, not the rows, so a
  # missing day reads as a day with no users. Covers both windows the value box
  # compares, which reach past the freshness lookback. Nothing exists before
  # launch, so the span starts there at the earliest.
  coverage_start <- max(as_of - (2L * summary_window_days - 1L),
                        ibm_verify_launch)
  coverage_days <- seq(coverage_start, as_of, by = "day")
  uncovered_days <- coverage_days[!coverage_days %in% unique(auth_totals(con)$date)]

  record_check(
    "daily-users-coverage",
    glue("Daily users must cover every day of the two ",
         "{summary_window_days}-day windows ending {format_date(as_of)}"),
    passed = length(uncovered_days) == 0,
    details = if (length(uncovered_days) == 0) {
      glue("events_auth_total_logins has all {length(coverage_days)} days from ",
           "{format_date(coverage_start)} through {format_date(as_of)}")
    } else {
      glue("events_auth_total_logins: no rows for {length(uncovered_days)} ",
           "day(s), including ",
           "{glue_collapse(format_date(utils::head(uncovered_days, 5)), sep = ', ')}")
    }
  )

  # Check 2 - service coverage ---------------------------------------------------
  #
  # An application that quietly stops reporting while the tables stay current
  # renders as a service nobody used, not as a gap. Internal services are low
  # volume and exempt, here and in check 5; unlabelled ones count as external.
  # Only a service used on coverage_min_days or more counts: a month's silence
  # after a few days of traffic, such as a go-live burst, is not evidence of a
  # fault.
  service_window_sso_events <- function(as_of) {
    labelled_app_logins(con) |>
      filter(!coalesce(is_internal, FALSE)) |>
      in_window(as_of) |>
      group_by(service_name, date) |>
      summarise(sso_events = sum(successful_logins), .groups = "drop_last") |>
      summarise(active_days = sum(sso_events > 0),
                sso_events = sum(sso_events), .groups = "drop")
  }

  current <- service_window_sso_events(as_of)
  prior <- service_window_sso_events(as_of - summary_window_days)

  went_quiet <- prior |>
    filter(active_days >= coverage_min_days) |>
    anti_join(filter(current, sso_events > 0), by = "service_name")

  record_check(
    "service-coverage",
    glue("Every external service with traffic on {coverage_min_days} or more ",
         "of the preceding {summary_window_days} days must still have traffic"),
    passed = nrow(went_quiet) == 0,
    details = if (nrow(went_quiet) == 0) {
      glue("{nrow(current)} external service(s) reporting SSO events in the ",
           "{summary_window_days} days ending {format_date(as_of)}")
    } else {
      glue(
        "{went_quiet$service_name}: {format(went_quiet$sso_events, big.mark = ',')} ",
        "SSO event(s) on {went_quiet$active_days} day(s) of the preceding ",
        "{summary_window_days} days and none since; check whether the ",
        "application stopped reporting or stopped being used"
      )
    }
  )

  # Check 3 - relying-party resolution -------------------------------------------
  #
  # The sheet is kept by hand. Labels match on ID, but the current name needs
  # a row too: the Partner Portal export and Slack metrics match on name.
  applications <- labelled_app_logins(con) |>
    filter(!application_id %in% ibm_excluded_application_ids) |>
    distinct(application_id, app_label, service_name, name_aliased)
  unmapped <- filter(applications, is.na(service_name))
  unaliased <- filter(applications, !is.na(service_name), !name_aliased)
  rp_problems <- c(
    if (nrow(unmapped) > 0) {
      ids <- glue("{unmapped$application_id} ({unmapped$app_label})")
      glue("Application ID(s) with no row in rp.alias: ",
           "{glue_collapse(ids, sep = ', ')}; ",
           "add them to the CanadaLogin Relying Parties sheet")
    },
    if (nrow(unaliased) > 0) {
      glue("Current application name(s) with no row in rp.alias, likely a ",
           "rename: {glue_collapse(unaliased$app_label, sep = ', ')}; ",
           "add them to the CanadaLogin Relying Parties sheet")
    }
  )

  record_check(
    "rp-resolution",
    "Every application ID and current name must be labelled",
    passed = length(rp_problems) == 0,
    details = if (length(rp_problems) == 0) {
      glue("{nrow(applications)} application(s) in events_app_login_counts, ",
           "all resolved by ID and by current name through rp.alias to ",
           "{length(all_services(con))} service(s)")
    } else {
      rp_problems
    }
  )

  # Check 4 - one application id per current name --------------------------------
  #
  # Units are current names, so two IDs sharing one would merge and
  # double-count users.
  shared_names <- applications |>
    count(app_label, name = "ids") |>
    filter(ids > 1)

  record_check(
    "application-ids",
    "Every current application name must belong to one application ID",
    passed = nrow(shared_names) == 0,
    details = if (nrow(shared_names) == 0) {
      glue("{nrow(applications)} application ID(s), each with its own name")
    } else {
      glue("{shared_names$app_label}: {shared_names$ids} application IDs ",
           "share this name; rename one in IBM Verify or add a way to tell ",
           "them apart")
    }
  )

  # Check 5 - plausibility --------------------------------------------------------
  #
  # We don't display success rate, because folks tend to confuse it with task success
  # rate. But we do confirm that it looks about right, because it can indicate a data
  # quality issue.

  window_totals <- auth_totals(con) |> in_window(as_of)
  attempts <- sum(window_totals$successful_logins + window_totals$failed_logins)
  success_rate <- if (attempts == 0) {
    NA_real_
  } else {
    sum(window_totals$successful_logins) / attempts
  }

  plausibility_problems <- character()
  if (is.na(success_rate)) {
    plausibility_problems <- c(
      plausibility_problems,
      glue("no authentication events at all in the {summary_window_days} days ",
           "ending {format_date(as_of)}")
    )
  } else if (success_rate < min_auth_success_rate) {
    plausibility_problems <- c(
      plausibility_problems,
      glue("CanadaLogin-wide authentication success rate is ",
           "{as_percent(success_rate)} over the {summary_window_days} days ",
           "ending {format_date(as_of)}, below the ",
           "{as_percent(min_auth_success_rate)} floor; the observed range is ",
           "roughly 75% to 87%, so a rate this low means something stopped ",
           "working rather than that users stopped succeeding")
    )
  }

  collapsed <- full_join(
    select(current, service_name, now = sso_events),
    select(prior, service_name, before = sso_events),
    by = "service_name"
  ) |>
    mutate(now = coalesce(now, 0), before = coalesce(before, 0)) |>
    filter(before >= collapse_min_prior, now <= collapse_to * before)

  if (nrow(collapsed) > 0) {
    plausibility_problems <- c(
      plausibility_problems,
      glue(
        "{collapsed$service_name}: SSO events fell from ",
        "{format(collapsed$before, big.mark = ',')} to ",
        "{format(collapsed$now, big.mark = ',')} against the preceding ",
        "{summary_window_days} days"
      )
    )
  }

  record_check(
    "plausibility",
    glue("Authentication success rate must be at or above ",
         "{as_percent(min_auth_success_rate)}, with no external service's ",
         "SSO events collapsing"),
    passed = length(plausibility_problems) == 0,
    details = if (length(plausibility_problems) == 0) {
      glue("authentication success rate is {as_percent(success_rate)} over the ",
           "{summary_window_days} days ending {format_date(as_of)}, and no ",
           "service with {format(collapse_min_prior, big.mark = ',')} or more ",
           "SSO events in the preceding window lost ",
           "{as_percent(1 - collapse_to)} of them")
    } else {
      plausibility_problems
    }
  )

  for (i in seq_along(checks)) {
    check <- checks[[i]]
    mark <- if (check$passed) "PASS" else "FAIL"
    message(glue("[{mark}] {i}. {check$slug}: {check$title}"))
    for (detail in check$details) message(glue("       {detail}"))
  }

  failed_checks <- purrr::keep(checks, \(check) !check$passed)
  if (length(failed_checks) > 0) {
    failed_slugs <- purrr::map_chr(failed_checks, "slug")
    warning(
      glue("Data quality check failed: ",
           "{glue_collapse(failed_slugs, sep = ', ', last = ' and ')} ",
           "did not hold (see the checklist above). The dashboard will still ",
           "render, with a banner across the top; do not publish it."),
      call. = FALSE
    )
  }

  invisible(list(
    passed = length(failed_checks) == 0,
    checks = checks,
    failed = failed_checks
  ))
}
