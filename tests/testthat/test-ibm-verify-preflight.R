# Baseline --------------------------------------------------------------------

test_that("clean data passes every check", {
  result <- run_ibm_preflight(ibm_with_data())
  expect_true(result$passed)
  expect_length(result$failed, 0)
})

test_that("every check keeps its slug", {
  result <- run_ibm_preflight(ibm_with_data())
  expect_identical(
    purrr::map_chr(result$checks, "slug"),
    c("verify-freshness", "daily-users-coverage", "service-coverage",
      "rp-resolution", "application-ids", "plausibility")
  )
})

# verify-freshness ------------------------------------------------------------

test_that("freshness fails when one table misses a day", {
  mfa <- dplyr::filter(ibm_mfa(), date != as.Date("2026-09-10"))
  result <- run_ibm_preflight(ibm_with_data(mfa = mfa))
  expect_identical(failed_slugs(result), "verify-freshness")
})

test_that("freshness names the table that missed a day", {
  mfa <- dplyr::filter(ibm_mfa(), date != as.Date("2026-09-10"))
  result <- run_ibm_preflight(ibm_with_data(mfa = mfa))
  details <- check_named(result, "verify-freshness")$details
  expect_length(details, 1)
  expect_match(details, "^events_mfa_activity: no rows for 1 day")
})

test_that("freshness fails when every table stops before yesterday", {
  days <- ibm_days[ibm_days <= as.Date("2026-09-15")]
  env <- ibm_with_data(auth = ibm_auth(days), apps = ibm_apps(days),
                       mfa = ibm_mfa(days))
  result <- run_ibm_preflight(env)
  expect_identical(failed_slugs(result), "verify-freshness")
})

test_that("freshness ignores a gap older than the lookback", {
  auth <- dplyr::filter(ibm_auth(), date != as.Date("2026-07-10"))
  result <- run_ibm_preflight(ibm_with_data(auth = auth))
  expect_true(result$passed)
})

# daily-users-coverage --------------------------------------------------------

test_that("daily users coverage fails on a gap in the current window", {
  auth <- dplyr::filter(ibm_auth(), date != as.Date("2026-08-30"))
  result <- run_ibm_preflight(ibm_with_data(auth = auth))
  expect_identical(failed_slugs(result), "daily-users-coverage")
})

test_that("daily users coverage fails on a gap in the prior window", {
  auth <- dplyr::filter(ibm_auth(), date != as.Date("2026-07-25"))
  result <- run_ibm_preflight(ibm_with_data(auth = auth))
  expect_identical(failed_slugs(result), "daily-users-coverage")
  expect_match(check_named(result, "daily-users-coverage")$details,
               "no rows for 1 day")
})

test_that("daily users coverage ignores a gap before both windows", {
  auth <- dplyr::filter(ibm_auth(), date != as.Date("2026-07-21"))
  result <- run_ibm_preflight(ibm_with_data(auth = auth))
  expect_true(result$passed)
})

test_that("daily users coverage starts no earlier than launch", {
  # Data through May 19: the two windows would reach back to Mar 25.
  days <- seq(as.Date("2026-04-22"), as.Date("2026-05-19"), by = "day")
  env <- ibm_with_data(auth = ibm_auth(days), apps = ibm_apps(days),
                       mfa = ibm_mfa(days))
  result <- run_ibm_preflight(env, today = as.Date("2026-05-20"))
  expect_true(check_named(result, "daily-users-coverage")$passed)
})

# service-coverage ------------------------------------------------------------

test_that("service coverage fails when a service with traffic goes quiet", {
  apps <- dplyr::filter(ibm_apps(), !(application_name == "app-b" &
                                        date > as.Date("2026-08-19")))
  result <- run_ibm_preflight(ibm_with_data(apps = apps))
  expect_true("service-coverage" %in% failed_slugs(result))
  expect_match(check_named(result, "service-coverage")$details, "^Service B:")
})

# app-b with 5 SSO events on each of `n` days of the prior window, then none.
# Under check 5's 100-event floor, so only service coverage can flag it.
ibm_sparse_apps <- function(n) {
  sparse_days <- seq(as.Date("2026-08-01"), by = "day", length.out = n)
  ibm_apps() |>
    dplyr::filter(application_name != "app-b") |>
    dplyr::bind_rows(
      ibm_apps(days = sparse_days, applications = "app-b") |>
        dplyr::mutate(successful_logins = 5)
    )
}

test_that("service coverage ignores a sparse service going quiet", {
  result <- run_ibm_preflight(ibm_with_data(apps = ibm_sparse_apps(6)))
  expect_true(result$passed)
})

test_that("service coverage fails a service used on the minimum days going quiet", {
  result <- run_ibm_preflight(ibm_with_data(apps = ibm_sparse_apps(7)))
  expect_identical(failed_slugs(result), "service-coverage")
  expect_match(check_named(result, "service-coverage")$details,
               "^Service B: 35 SSO event\\(s\\) on 7 day\\(s\\)")
})

test_that("service coverage counts a day once across a service's applications", {
  # Service B's two applications share the same 6 days.
  twin <- ibm_sparse_apps(6) |>
    dplyr::filter(application_name == "app-b") |>
    dplyr::mutate(application_id = "id-app-b2", application_name = "app-b2")
  env <- ibm_with_data(
    apps = dplyr::bind_rows(ibm_sparse_apps(6), twin),
    lookup = dplyr::add_row(ibm_lookup, alias = c("app-b2", "id-app-b2"),
                            service_name = "Service B", is_internal = FALSE)
  )
  expect_true(run_ibm_preflight(env)$passed)
})

test_that("service coverage ignores an internal service going quiet", {
  apps <- dplyr::filter(ibm_apps(), !(application_name == "cl-admin" &
                                        date > as.Date("2026-08-19")))
  result <- run_ibm_preflight(ibm_with_data(apps = apps))
  expect_true(result$passed)
})

# rp-resolution ---------------------------------------------------------------

test_that("relying-party resolution fails on an unlabelled application", {
  apps <- ibm_apps(applications = c(ibm_applications, "new-app"))
  result <- run_ibm_preflight(ibm_with_data(apps = apps))
  expect_identical(failed_slugs(result), "rp-resolution")
  expect_match(check_named(result, "rp-resolution")$details,
               "id-new-app (new-app)", fixed = TRUE)
})

test_that("relying-party resolution fails on a rename with no alias for the new name", {
  result <- run_ibm_preflight(ibm_with_data(apps = ibm_renamed_apps()))
  expect_identical(failed_slugs(result), "rp-resolution")
  expect_match(check_named(result, "rp-resolution")$details,
               "likely a rename: app-a-renamed", fixed = TRUE)
})

test_that("relying-party resolution passes a rename once the new name is added", {
  env <- ibm_with_data(apps = ibm_renamed_apps(),
                       lookup = ibm_lookup_with("app-a-renamed"))
  expect_true(run_ibm_preflight(env)$passed)
})

test_that("relying-party resolution ignores events with no application ID", {
  unknown <- ibm_apps(applications = "UNKNOWN") |>
    dplyr::mutate(application_id = "UNKNOWN")
  env <- ibm_with_data(apps = dplyr::bind_rows(ibm_apps(), unknown))
  expect_true(run_ibm_preflight(env)$passed)
})

# application-ids -------------------------------------------------------------

test_that("application ids fail when two ids share a current name", {
  twin <- ibm_apps(applications = "app-a") |> dplyr::mutate(application_id = "id-new")
  env <- ibm_with_data(apps = dplyr::bind_rows(ibm_apps(), twin),
                       lookup = ibm_lookup_with("id-new"))
  result <- run_ibm_preflight(env)
  expect_identical(failed_slugs(result), "application-ids")
  expect_match(check_named(result, "application-ids")$details, "app-a", fixed = TRUE)
})

# plausibility ----------------------------------------------------------------

test_that("plausibility fails when the success rate falls below the floor", {
  result <- run_ibm_preflight(ibm_with_data(auth = ibm_auth(failed = 1000)))
  expect_identical(failed_slugs(result), "plausibility")
})

test_that("plausibility fails when a busy service's traffic collapses", {
  apps <- ibm_apps() |>
    dplyr::mutate(successful_logins = dplyr::if_else(
      application_name == "app-b" & date > as.Date("2026-08-19"), 2, successful_logins
    ))
  result <- run_ibm_preflight(ibm_with_data(apps = apps))
  expect_identical(failed_slugs(result), "plausibility")
  expect_match(check_named(result, "plausibility")$details,
               "Service B: SSO events fell from 1,400 to 56", fixed = TRUE)
})

test_that("plausibility ignores a collapse in an internal service", {
  apps <- ibm_apps() |>
    dplyr::mutate(successful_logins = dplyr::if_else(
      application_name == "cl-admin" & date > as.Date("2026-08-19"), 2,
      successful_logins
    ))
  result <- run_ibm_preflight(ibm_with_data(apps = apps))
  expect_true(result$passed)
})

test_that("plausibility ignores a collapse in a service below the minimum volume", {
  apps <- ibm_apps() |>
    dplyr::mutate(successful_logins = dplyr::case_when(
      application_name != "app-b" ~ successful_logins,
      date > as.Date("2026-08-19") ~ 0.1,
      .default = 3
    ))
  result <- run_ibm_preflight(ibm_with_data(apps = apps))
  expect_true(result$passed)
})
