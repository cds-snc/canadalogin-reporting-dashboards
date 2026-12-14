# Sign-in activity metric layer, over three ibm_verify_events_transformed tables,
# built nightly from the IBM Verify event stream.

# The day CanadaLogin launched, and the first day any of these tables covers.
ibm_verify_launch <- as.Date("2026-04-22")

# Every summary figure is over this window, compared against the one before it.
summary_window_days <- 28L

# Yesterday's rows land at about 06:00 ET, so the newest day to expect is
# today minus one. The `freshness` preflight check is what reports a table
# that fell behind.
ibm_verify_lag_days <- 1L

# Reads ----------------------------------------------------------------------

# Read a whole derived table once and cache it for the session. Every page
# reads the same rows, and the data cannot change mid-render.
read_once <- function(name, prepare) {
  cache <- new.env(parent = emptyenv())
  function(con) {
    if (!is.null(cache$value)) {
      return(cache$value)
    }
    raw <- dplyr::tbl(con, dbplyr::in_schema("ibm_verify_events_transformed", name)) |>
      dplyr::collect()
    cache$value <- raw |>
      dplyr::mutate(date = as.Date(date)) |>
      prepare() |>
      dplyr::arrange(date)
    cache$value
  }
}

# CanadaLogin-wide daily totals
auth_totals <- read_once("events_auth_total_logins", \(x) {
  dplyr::select(
    x, date, unique_users, successful_logins, failed_logins,
    mtd_unique_users, ytd_unique_users
  )
})

# Daily counts, one row per application_id. application_name is that day's
# name, so group on the ID.
app_logins <- read_once("events_app_login_counts", \(x) {
  dplyr::select(
    x, date, application_id, application_name, total_logins, unique_users,
    successful_logins, failed_logins, mtd_unique_users, ytd_unique_users
  )
})

# Daily MFA attempts, one row per factor per outcome.
mfa_activity <- read_once("events_mfa_activity", \(x) {
  dplyr::select(x, date, mfa_type, result, count)
})

# The newest day every table covers
ibm_verify_data_through <- function(con) {
  min(
    max(auth_totals(con)$date),
    max(app_logins(con)$date),
    max(mfa_activity(con)$date)
  )
}

# Windows ---------------------------------------------------------------------

# The `days` days ending on `as_of` inclusive
in_window <- function(rows, as_of, days = summary_window_days) {
  as_of <- as.Date(as_of)
  dplyr::filter(rows, date > as_of - days, date <= as_of)
}

# The value of a cumulative column on the newest day of a set of rows
latest_value <- function(rows, column) {
  if (nrow(rows) == 0) {
    return(NA_real_)
  }
  rows[[column]][which.max(rows$date)]
}

# Mean of the daily active-user counts
average_daily_users <- function(rows, as_of, days = summary_window_days) {
  daily <- in_window(rows, as_of, days) |>
    dplyr::group_by(date) |>
    dplyr::summarise(users = sum(unique_users), .groups = "drop")
  sum(daily$users) / days
}

# CanadaLogin-wide calendar months -  useful for billing and monthly reporting
#
# `estimated_sign_ins` is based on the number of completed "first factor" events.
# see the Cookbook `Completed Sign-In Sessions (Estimated)` recipe.
monthly_auth_totals <- function(rows, mfa, as_of) {
  as_of <- as.Date(as_of)
  mfa_successes_by_month <- mfa |>
    dplyr::filter(date <= as_of, result == "success",
                  mfa_type %in% sign_in_mfa_types) |>
    dplyr::mutate(month = as.Date(format(date, "%Y-%m-01"))) |>
    dplyr::group_by(month) |>
    dplyr::summarise(mfa_successes = sum(count), .groups = "drop")

  rows |>
    dplyr::filter(date <= as_of) |>
    dplyr::mutate(month = as.Date(format(date, "%Y-%m-01"))) |>
    dplyr::group_by(month) |>
    dplyr::summarise(
      authentication_events = sum(successful_logins + failed_logins),
      successful_events = sum(successful_logins),
      users = mtd_unique_users[which.max(date)],
      .groups = "drop"
    ) |>
    dplyr::left_join(mfa_successes_by_month, by = "month") |>
    dplyr::mutate(
      estimated_sign_ins = successful_events - dplyr::coalesce(mfa_successes, 0)
    ) |>
    dplyr::select(month, authentication_events, estimated_sign_ins, users) |>
    dplyr::arrange(dplyr::desc(month))
}

# Each unit's newest row - for info boxes
latest_per_unit <- function(rows, from, to) {
  rows |>
    dplyr::filter(date >= as.Date(from), date <= as.Date(to)) |>
    dplyr::group_by(unit) |>
    dplyr::slice_max(date, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
}

# Services --------------------------------------------------------------------

# Application rows labelled by application_id, so a rename changes nothing.
# app_label is the ID's newest name; name_aliased is whether that name is in
# rp.alias too. An unknown ID is NA, and fails `rp-resolution`.
label_app_logins <- function(apps, lookup) {
  labels <- apps |>
    dplyr::group_by(application_id) |>
    dplyr::slice_max(date, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(application_id, app_label = application_name,
                     name_aliased = app_label %in% lookup$alias)
  services <- dplyr::select(lookup, application_id = alias, service_name,
                            is_internal)
  apps |>
    dplyr::left_join(labels, by = "application_id") |>
    dplyr::left_join(services, by = "application_id")
}

labelled_app_logins <- local({
  cached <- NULL
  function(con) {
    if (!is.null(cached)) {
      return(cached)
    }
    cached <<- label_app_logins(app_logins(con), relying_party_lookup(con))
    cached
  }
})

# Busiest first, which is the relying-party table's row order.
services_by_volume <- function(rows) {
  rows |>
    dplyr::filter(!is.na(service_name)) |>
    dplyr::group_by(service_name) |>
    dplyr::summarise(sso_events = sum(successful_logins), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(sso_events)) |>
    dplyr::pull(service_name)
}

# Every service that has ever had traffic, internal included. Used for preflight
all_services <- function(con) {
  services_by_volume(labelled_app_logins(con))
}

# What the Services page lists. Excludes internal services, and with
# `active_since`, any service with no SSO events on or after that day.
external_services <- function(con, active_since = NULL) {
  rows <- dplyr::filter(labelled_app_logins(con), !is_internal)
  if (!is.null(active_since)) {
    active <- rows |>
      dplyr::filter(date >= as.Date(active_since), successful_logins > 0) |>
      dplyr::distinct(service_name)
    rows <- dplyr::semi_join(rows, active, by = "service_name")
  }
  services_by_volume(rows)
}

# Daily rows for one service; `unit` is each application's current name.
service_daily <- function(con, service) {
  labelled_app_logins(con) |>
    dplyr::filter(service_name == service) |>
    dplyr::mutate(unit = app_label) |>
    dplyr::select(date, unit, unique_users, successful_logins,
                  failed_logins, mtd_unique_users, ytd_unique_users)
}

# The first day a service's rows carry any traffic, which is when it came onto
# CanadaLogin.
service_launch <- function(rows) {
  if (nrow(rows) == 0) as.Date(NA) else min(rows$date)
}

# Each unit's own first day
unit_first_seen <- function(rows) {
  rows |>
    dplyr::group_by(unit) |>
    dplyr::summarise(first_seen = min(date), .groups = "drop")
}

# Active users per unit per calendar month. Current month is partial.
#
# NA, not zero, before a unit existed, instead of zero.
monthly_unit_users <- function(rows, as_of) {
  as_of <- as.Date(as_of)
  current_month <- as.Date(format(as_of, "%Y-%m-01"))
  months <- seq(as.Date(format(min(rows$date), "%Y-%m-01")), current_month,
                by = "1 month")

  measured <- purrr::map(months, function(m) {
    month_end <- min(seq(m, by = "1 month", length.out = 2)[2] - 1L, as_of)
    latest_per_unit(rows, m, month_end) |>
      dplyr::transmute(month = m, unit, users = mtd_unique_users)
  }) |>
    dplyr::bind_rows()

  tidyr::expand_grid(month = months, unit = service_units(rows)) |>
    dplyr::left_join(measured, by = c("month", "unit")) |>
    dplyr::left_join(unit_first_seen(rows), by = "unit") |>
    dplyr::mutate(
      users = dplyr::if_else(
        month < as.Date(format(first_seen, "%Y-%m-01")),
        NA_real_, dplyr::coalesce(users, 0)
      )
    ) |>
    dplyr::select(month, unit, users)
}

# SSO events per unit per calendar month

monthly_unit_sso_events <- function(rows, as_of) {
  as_of <- as.Date(as_of)
  current_month <- as.Date(format(as_of, "%Y-%m-01"))
  months <- seq(as.Date(format(min(rows$date), "%Y-%m-01")), current_month,
                by = "1 month")

  measured <- rows |>
    dplyr::filter(date <= as_of) |>
    dplyr::mutate(month = as.Date(format(date, "%Y-%m-01"))) |>
    dplyr::group_by(month, unit) |>
    dplyr::summarise(sso_events = sum(successful_logins), .groups = "drop")

  tidyr::expand_grid(month = months, unit = service_units(rows)) |>
    dplyr::left_join(measured, by = c("month", "unit")) |>
    dplyr::left_join(unit_first_seen(rows), by = "unit") |>
    dplyr::mutate(
      sso_events = dplyr::if_else(
        month < as.Date(format(first_seen, "%Y-%m-01")),
        NA_real_, dplyr::coalesce(sso_events, 0)
      )
    ) |>
    dplyr::select(month, unit, sso_events)
}

# User-days and active users per unit per calendar month, for the cookbook's
# Daily Share of Monthly Users. Only months that have ended and that the unit
# was live for in full: a part month reads high.
monthly_unit_daily_share <- function(rows, as_of) {
  as_of <- as.Date(as_of)
  rows |>
    dplyr::filter(date <= as_of) |>
    dplyr::mutate(month = as.Date(format(date, "%Y-%m-01"))) |>
    dplyr::group_by(month, unit) |>
    dplyr::summarise(
      user_days = sum(unique_users),
      # Grows through the month, so the maximum is the month's total even
      # when the last day has no row
      users = max(mtd_unique_users),
      .groups = "drop"
    ) |>
    dplyr::left_join(unit_first_seen(rows), by = "unit") |>
    dplyr::mutate(
      next_month = as.Date(format(month + 31, "%Y-%m-01")),
      days_in_month = as.numeric(next_month - month)
    ) |>
    dplyr::filter(next_month - 1 <= as_of, first_seen < month) |>
    dplyr::select(month, unit, user_days, users, days_in_month)
}

# Units, busiest first, so the stack and the table read in the same order.
service_units <- function(rows) {
  rows |>
    dplyr::group_by(unit) |>
    dplyr::summarise(sso_events = sum(successful_logins), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(sso_events)) |>
    dplyr::pull(unit)
}

# MFA -------------------------------------------------------------------------

# The factors a member of the public can present when signing in. email_otp is
# left out because its only used for sign-up, not sign-in.
sign_in_mfa_types <- c("sms_otp", "voice_otp", "fido2")

# Display names, so the dashboard speaks the report's language.
mfa_labels <- c(
  sms_otp         = "SMS OTP",
  email_otp       = "Email OTP",
  voice_otp       = "Voice OTP",
  fido2           = "Passkey (FIDO2)",
  totp            = "TOTP",
  kq              = "Knowledge question",
  qr              = "QR code",
  ibm_verify_push = "IBM Verify push"
)

# An unknown factor keeps its raw name
mfa_label <- function(x) dplyr::coalesce(unname(mfa_labels[x]), x)

# Successful MFA attempts per day per factor
mfa_successes <- function(con, types = NULL) {
  rows <- mfa_activity(con) |>
    dplyr::filter(result == "success")
  if (!is.null(types)) rows <- dplyr::filter(rows, mfa_type %in% types)
  rows |>
    dplyr::select(date, mfa_type, count) |>
    dplyr::mutate(factor_label = mfa_label(mfa_type))
}

# Change ----------------------------------------------------------------------

# Relative change from `before` to `after`. Undefined against a zero base,
# which is a new arrival rather than a percentage rise.
relative_change <- function(after, before) {
  dplyr::if_else(before == 0 | is.na(before), NA_real_,
                 (after - before) / before)
}
