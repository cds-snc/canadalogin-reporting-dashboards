env <- load_dashboard("errors")

# Weeks -----------------------------------------------------------------------

test_that("the report week is the last Monday-to-Sunday week GA has finished", {
  expect_identical(env$report_week(errors_today), errors_week)
  # A Monday render sees only Saturday, so the week before.
  expect_identical(env$report_week(as.Date("2026-11-16"))$start,
                   as.Date("2026-11-02"))
})

test_that("the weeks needed end with the report week", {
  weeks <- env$weeks_needed(errors_week, errors_thresholds)
  expect_length(weeks, 16L)
  expect_identical(max(weeks), errors_week$start)
  expect_true(all(diff(weeks) == 7))
})

test_that("a week with no events reads as zero, not missing", {
  errors <- dplyr::filter(errors_rows(),
                          !(error_code == "CSIAQ0287E" &
                              day >= as.Date("2026-10-19") &
                              day <= as.Date("2026-10-25")))
  codes <- errors_codes(env, errors)
  trend <- codes$trend[[which(codes$error_code == "CSIAQ0287E")]]
  expect_length(trend, 12L)
  expect_identical(sum(trend == 0), 1L)
})

# Flags -----------------------------------------------------------------------

test_that("a steady code is not flagged and shows no change", {
  codes <- errors_codes(env)
  expect_false(any(codes$flagged))
  expect_false(any(codes$new))
  expect_equal(codes$change, rep(0, 3))
})

test_that("a code at twice its usual rate on enough events is flagged", {
  errors <- dplyr::bind_rows(errors_rows(),
                             errors_code("CSIBN0021E", "signup", 5, 10))
  codes <- errors_codes(env, errors)
  row <- dplyr::filter(codes, error_code == "CSIBN0021E")
  expect_true(row$flagged)
  expect_identical(row$events, 70)
  expect_equal(row$change, 1)
  # Listed by volume, not ahead of busier codes.
  expect_identical(match("CSIBN0021E", codes$error_code), 4L)
})

test_that("a doubling on too few events is not flagged", {
  errors <- dplyr::bind_rows(errors_rows(),
                             errors_code("CSIBN0021E", "signup", 1, 7))
  row <- dplyr::filter(errors_codes(env, errors), error_code == "CSIBN0021E")
  expect_identical(row$events, 49)
  expect_false(row$flagged)
})

test_that("less than twice the usual rate is not flagged", {
  errors <- dplyr::bind_rows(errors_rows(),
                             errors_code("CSIBN0021E", "signup", 10, 19))
  row <- dplyr::filter(errors_codes(env, errors), error_code == "CSIBN0021E")
  expect_false(row$flagged)
})

test_that("a code with no errors in the history weeks is new, not flagged", {
  days <- errors_days()
  errors <- dplyr::bind_rows(
    errors_rows(),
    errors_code("CSIAH0001E", "signin", 0, 100, days = days) |>
      dplyr::filter(events > 0)
  )
  codes <- errors_codes(env, errors)
  row <- dplyr::filter(codes, error_code == "CSIAH0001E")
  expect_true(row$new)
  expect_false(row$returning)
  expect_false(row$flagged)
  expect_identical(env$fmt_against(row$change, row$new, row$returning, row$typical,
                                   row$events), "New")
})

test_that("a code quiet for the history weeks but seen before is returning", {
  errors <- dplyr::bind_rows(
    errors_rows(),
    tibble::tibble(day = as.Date("2026-09-01"), error_code = "FID024E",
                   form_id = "add_passkey", events = 2),
    tibble::tibble(day = errors_week$start, error_code = "FID024E",
                   form_id = "add_passkey", events = 5)
  )
  row <- dplyr::filter(errors_codes(env, errors), error_code == "FID024E")
  expect_true(row$new)
  expect_true(row$returning)
  expect_identical(env$fmt_against(row$change, row$new, row$returning,
                                   row$typical, row$events), "Returning")
})

test_that("a typical week of zero, with some history, flags from zero", {
  # One week of errors in the history, then a busy report week.
  errors <- dplyr::bind_rows(
    errors_rows(),
    tibble::tibble(day = as.Date("2026-10-13"), error_code = "CSIAH0001E",
                   form_id = "signin", events = 3),
    tibble::tibble(day = errors_week$start, error_code = "CSIAH0001E",
                   form_id = "signin", events = 60)
  )
  row <- dplyr::filter(errors_codes(env, errors), error_code == "CSIAH0001E")
  expect_false(row$new)
  expect_true(row$flagged)
  expect_identical(env$fmt_against(row$change, row$new, row$returning, row$typical,
                                   row$events), "▲ from 0")
})

test_that("the codes table lists new codes, then the rest from a minimum, by volume", {
  errors <- dplyr::bind_rows(
    errors_rows(),
    errors_code("QUIET", "signin", 2),
    tibble::tibble(day = errors_week$start, error_code = "BRAND_NEW",
                   form_id = "signin", events = 6)
  )
  codes <- errors_codes(env, errors)
  # QUIET has 14 a week, under the minimum of 20.
  expect_identical(codes$error_code,
                   c("BRAND_NEW", "26", "CSIAH3315E", "CSIAQ0287E"))
})

# Features --------------------------------------------------------------------

test_that("forms map to features, and passkey setup spans its forms", {
  errors <- dplyr::bind_rows(errors_rows(),
                             errors_code("CSIAH3315E", "add_passkey", 10))
  features <- errors_features(env, errors)
  passkey <- dplyr::filter(features, feature == "Passkey setup")
  expect_identical(passkey$events, 7 * 60)
  expect_setequal(features$feature,
                  c("Password recovery", "Passkey setup", "Sign in"))
})

test_that("an unlabelled form keeps its own row, named by its form_id", {
  errors <- dplyr::bind_rows(errors_rows(),
                             errors_code("NEW_CODE", "brand_new_form", 4))
  features <- errors_features(env, errors)
  expect_true("brand_new_form" %in% features$feature)
  expect_identical(env$unlabelled_forms(errors), "brand_new_form")
})

test_that("a feature's top codes carry their share of its errors", {
  errors <- dplyr::bind_rows(errors_rows(),
                             errors_code("PHONE_VALIDATION_ERROR",
                                         "passwordrecovery", 0.1))
  row <- dplyr::filter(errors_features(env, errors),
                       feature == "Password recovery")
  expect_match(row$codes,
               paste0('<div class="code-share-bar"><div role=\'img\' ',
                      "aria-label='100% of errors'"),
               fixed = TRUE)
  expect_match(row$codes, "aria-label='&lt;1% of errors'", fixed = TRUE)
  # Busiest first.
  expect_lt(regexpr("<code>26</code>", row$codes),
            regexpr("<code>PHONE_VALIDATION_ERROR</code>", row$codes))
})

test_that("the overall rate is every GA error over sessions", {
  overall <- env$overall_rate(errors_rows(), errors_sessions(), errors_week,
                              errors_thresholds)
  expect_equal(overall$rate, 170)
  expect_equal(overall$change, 0)
})

# Formatting ------------------------------------------------------------------

test_that("rates show three significant figures", {
  expect_identical(env$fmt_rate(c(170.886, 59.757, 1.5674, 0.0392, 2, NA)),
                   c("171", "59.8", "1.57", "0.0392", "2.00", "-"))
})

test_that("small shares read as under one per cent", {
  expect_identical(env$fmt_share(c(0.004, 0.88)), c("<1%", "88%"))
})

# Messages --------------------------------------------------------------------

errors_catalogue <- list(
  "6" = list(
    shows = list(list(en = "Invalid password.", fr = "Mot de passe invalide.")),
    cause = "The password is the example one.",
    aliases = list(api = list("006"))
  ),
  CSIBN0021E = list(
    shows = list(
      list(en = "Code is invalid.", fr = "Code invalide.", where = list("signin")),
      list(en = "Invalid code. 3 left.", fr = NULL,
           where = list("mfa_phone_number", "contact_phone_number_update"))
    ),
    cause = "The code does not match."
  ),
  NO_CAUSE = list(shows = list(list(en = "Something went wrong.", fr = NULL))),
  CAUSE_ONLY = list(cause = "A known cause."),
  STUB = list(observed = list(forms = list("signin"), last_seen = "2026-11")),
  OLD_NAME = list(
    renamed_to = "6",
    shows = list(list(en = "Invalid password.", fr = "Mot de passe invalide.")),
    cause = "The password is the example one."
  )
)

message_of <- function(code) {
  messages <- env$code_messages(errors_catalogue)
  messages$message[messages$error_code == code]
}

test_that("every key of the built catalogue gets a message", {
  codes <- env$code_messages(errors_catalogue)$error_code
  expect_setequal(codes, names(errors_catalogue))
})

test_that("one text shows on one line, then the cause", {
  expect_identical(
    message_of("6"),
    'Shows: "Invalid password."\nCause: The password is the example one.'
  )
})

test_that("several messages are listed one a line, without their forms", {
  expect_identical(message_of("CSIBN0021E"), paste(
    "Shows (2 messages):",
    '- "Code is invalid."',
    '- "Invalid code. 3 left."',
    "Cause: The code does not match.",
    sep = "\n"
  ))
})

test_that("one English repeated with different French per form is listed once", {
  catalogue <- list(X = list(
    shows = list(
      list(en = "Cancelled.", fr = "Annulée.", where = list("signin")),
      list(en = "Cancelled.", fr = "Annulé.", where = list("passwordrecovery"))
    ),
    cause = "The user cancelled."
  ))
  expect_identical(
    env$code_messages(catalogue)$message,
    'Shows: "Cancelled."\nCause: The user cancelled.'
  )
})

test_that("a YAML 1.1 built file keeps words like No and off as text", {
  path <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(
    "# Source commit: abc1234", "", "%YAML 1.1", "---",
    "'No':", "  shows:", "  - en: 'Yes'", "    fr: null", "  cause: 'off'"
  ), path)
  messages <- env$code_messages(yaml::read_yaml(path))
  expect_identical(messages$error_code, "No")
  expect_identical(messages$message, 'Shows: "Yes"\nCause: off')
})

test_that("a missing cause says so", {
  expect_match(message_of("NO_CAUSE"), "Cause: (No cause on record)", fixed = TRUE)
})

test_that("a missing text says so", {
  expect_match(message_of("CAUSE_ONLY"), "Shows: (No text on record)", fixed = TRUE)
})

test_that("a stub says it has neither text nor cause", {
  expect_identical(message_of("STUB"), "(No text or cause on record)")
})

test_that("a renamed code leads with its new name, then the new code's text", {
  expect_identical(message_of("OLD_NAME"), paste(
    "Renamed to 6.", 'Shows: "Invalid password."',
    "Cause: The password is the example one.", sep = "\n"
  ))
})

test_that("API ids match GA's form; the zero-padded alias does not", {
  expect_identical(message_of("006"), character())
})

test_that("an empty catalogue gives no messages, but is still a catalogue", {
  messages <- env$code_messages(stats::setNames(list(), character()))
  expect_identical(nrow(messages), 0L)
  expect_identical(names(messages), c("error_code", "message"))
})

test_that("no catalogue means no messages, not an error", {
  expect_null(env$code_messages(NULL))
})

test_that("the built file as yaml reads it gives the same messages", {
  path <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(
    "# Source commit: abc1234",
    "'6':",
    "  shows:",
    "  - en: Invalid password.",
    "    fr: null",
    "  observed:",
    "    last_seen: 2026-12",
    "  updated: '2026-12-03'"
  ), path)
  messages <- env$code_messages(yaml::read_yaml(path))
  expect_identical(messages$error_code, "6")
  expect_match(messages$message, 'Shows: "Invalid password."', fixed = TRUE)
})

test_that("a code with a message gets an escaped tooltip", {
  messages <- tibble::tibble(error_code = "X1", message = "Use <b> & \"this\"\nnext")
  html <- env$code_html(c("X1", "X2"), messages)
  expect_match(html[1], 'class="hover-tip"', fixed = TRUE)
  expect_match(html[1], "&lt;b&gt; &amp; &quot;this&quot;&#10;next", fixed = TRUE)
  # A code the catalogue does not know says so.
  expect_match(html[2], 'title="(No error message on record)"', fixed = TRUE)
})

test_that("with an empty catalogue, every code says it has no message", {
  html <- env$code_html("X2", env$code_messages(stats::setNames(list(), character())))
  expect_match(html, 'title="(No error message on record)"', fixed = TRUE)
})

test_that("without a catalogue, codes have no tooltip", {
  expect_identical(env$code_html("X2"), "<code>X2</code>")
  expect_identical(env$code_html(c("X1", "X2"), NULL),
                   c("<code>X1</code>", "<code>X2</code>"))
})

test_that("feature top codes carry the tooltips", {
  messages <- tibble::tibble(error_code = "26", message = "No account.")
  features <- env$feature_table(errors_rows(), errors_sessions(), errors_week,
                                errors_thresholds, "red", messages)
  row <- dplyr::filter(features, feature == "Password recovery")
  expect_match(row$codes, 'title="No account."', fixed = TRUE)
})

test_that("a feature's tooltip lists every form the map gives it", {
  html <- env$feature_html(c("Passkey setup", "brand_new_form"))
  expect_match(html[1], 'title="fido2_enrollment_form&#10;add_passkey"',
               fixed = TRUE)
  expect_match(html[2], "(No feature name yet: shown by its form ID)", fixed = TRUE)
  expect_match(html[2], ">brand_new_form</span>", fixed = TRUE)
})

test_that("for errors a rise is bad, a fall good, and a new code has no verdict", {
  expect_identical(
    env$error_verdict(change = c(0.5, -0.5, 0.001, NA, NA),
                      new = c(FALSE, FALSE, FALSE, FALSE, TRUE),
                      typical = c(10, 10, 10, 0, 0), events = c(15, 5, 10, 60, 3)),
    c("bad", "good", "flat", "bad", NA)
  )
})

test_that("a new code below the event minimum is left out of the table", {
  errors <- dplyr::bind_rows(
    errors_rows(),
    tibble::tibble(day = errors_week$start, error_code = c("RARE", "ENOUGH"),
                   form_id = "signin", events = c(4, 5))
  )
  codes <- errors_codes(env, errors)
  expect_false("RARE" %in% codes$error_code)
  expect_true("ENOUGH" %in% codes$error_code)
})

test_that("the charts start at the first whole week of data, up to a limit", {
  # Data from a Friday: the chart starts the Monday after.
  span <- env$chart_span(errors_week, errors_thresholds, as.Date("2026-07-10"))
  expect_identical(span[1], as.Date("2026-07-13"))
  expect_identical(max(span), errors_week$start)
  # Data from a Monday starts that Monday.
  expect_identical(
    env$chart_span(errors_week, errors_thresholds, as.Date("2026-07-13"))[1],
    as.Date("2026-07-13")
  )
  # Plenty of data: capped at chart_weeks.
  long <- env$chart_span(errors_week, errors_thresholds, as.Date("2025-01-01"))
  expect_length(long, errors_thresholds$chart_weeks)
})

# Lookup ----------------------------------------------------------------------

lookup_catalogue <- list(
  "6" = list(
    shows = list(list(
      en = "Invalid password.", fr = "Mot de passe invalide.",
      where = list("signin", "signup"),
      defined_in = list(list(
        repo = "gc-signin-ibm-configuration", file = "Flows/gcs_flows_api.json",
        url = paste0("https://github.com/cds-snc/gc-signin-ibm-configuration/",
                     "blob/main/Flows/gcs_flows_api.json")
      ))
    )),
    cause = "The password is the example one.",
    aliases = list(api = list("006")),
    updated = "2026-12-03",
    lifecycle = "active",
    observed = list(forms = list("signin"), first_seen = "2026-07-10")
  ),
  CSIAQ0287E = list(
    shows = list(list(
      en = "Something went wrong", fr = NULL,
      defined_in = list(list(repo = "repo", file = "labels.properties"))
    )),
    lifecycle = "unseen",
    ibm_url = "https://www.ibm.com/docs/en/security-verify?topic=messages-aq"
  ),
  STUB = list(lifecycle = "inactive",
              observed = list(forms = list("signin"), first_seen = "2026-07-11",
                              last_seen = "2026-09-02")),
  OLD_NAME = list(
    renamed_to = "6",
    shows = list(list(en = "Invalid password.", fr = "Mot de passe invalide."))
  )
)

lookup_html <- function(code) {
  as.character(env$lookup_detail(lookup_catalogue[[code]]))
}

test_that("the lookup has one row per catalogue code, in catalogue order", {
  rows <- env$lookup_rows(lookup_catalogue)
  expect_identical(rows$code, names(lookup_catalogue))
})

test_that("a lookup row holds the English and cause, and no last seen date", {
  row <- env$lookup_rows(lookup_catalogue)[1, ]
  expect_identical(row$message, "Invalid password.")
  expect_identical(row$cause, "The password is the example one.")
  expect_false("last_seen" %in% names(row))
})

test_that("a lookup row holds French and aliases for the search box", {
  row <- env$lookup_rows(lookup_catalogue)[1, ]
  expect_identical(row$french, "Mot de passe invalide.")
  expect_identical(row$aliases, "006")
})

test_that("a lookup row lists several messages one a line, each once", {
  catalogue <- list(X = list(shows = list(
    list(en = "One.", fr = "Un."), list(en = "Two.", fr = "Deux."),
    list(en = "One.", fr = "Une.")
  )))
  row <- env$lookup_rows(catalogue)
  expect_identical(row$message, "One.\nTwo.")
  expect_identical(row$french, "Un.\nDeux.\nUne.")
})

test_that("a stub's lookup row has no message, cause or aliases", {
  row <- env$lookup_rows(lookup_catalogue)[3, ]
  expect_true(is.na(row$message))
  expect_true(is.na(row$cause))
  expect_true(is.na(row$aliases))
})

test_that("a lookup row with no French leaves the French empty", {
  expect_true(is.na(env$lookup_rows(lookup_catalogue)$french[2]))
})

test_that("a renamed code's lookup row holds its new code for the search box", {
  expect_identical(env$lookup_rows(lookup_catalogue)$renamed_to[4], "6")
})

test_that("an empty catalogue gives an empty lookup", {
  rows <- env$lookup_rows(stats::setNames(list(), character()))
  expect_identical(nrow(rows), 0L)
})

test_that("no catalogue gives no lookup rows", {
  expect_null(env$lookup_rows(NULL))
})

test_that("the details show both languages", {
  html <- lookup_html("6")
  expect_match(html, "Invalid password.", fixed = TRUE)
  expect_match(html, "Mot de passe invalide.", fixed = TRUE)
})

test_that("one message has no forms line of its own, only the code's", {
  html <- lookup_html("6")
  expect_no_match(html, "Shows on", fixed = TRUE)
  expect_match(html, "<strong>Seen on forms: </strong>\\s*signin\\s*</p>")
})

test_that("several messages each show the forms they appear on", {
  catalogue <- list(X = list(shows = list(
    list(en = "One.", fr = "Un.", where = list("signin")),
    list(en = "Two.", fr = "Deux.", where = list("signup", "passwordrecovery"))
  )))
  html <- as.character(env$lookup_detail(catalogue$X))
  expect_match(html, "<strong>Shows on: </strong>\\s*signin\\s*</p>")
  expect_match(html, "<strong>Shows on: </strong>\\s*signup, passwordrecovery\\s*</p>")
})

test_that("a message among several with no recorded forms has no forms line", {
  catalogue <- list(X = list(shows = list(
    list(en = "One.", fr = "Un.", where = list("signin")),
    list(en = "Two.", fr = "Deux.")
  )))
  html <- as.character(env$lookup_detail(catalogue$X))
  expect_identical(lengths(regmatches(html, gregexpr("Shows on", html))), 1L)
})

test_that("the details list each source file as repo and file", {
  expect_match(lookup_html("6"),
               "<code>gc-signin-ibm-configuration: Flows/gcs_flows_api.json</code>",
               fixed = TRUE)
})

test_that("each source file links to GitHub in a new tab", {
  html <- lookup_html("6")
  url <- paste0("https://github.com/cds-snc/gc-signin-ibm-configuration/",
                "blob/main/Flows/gcs_flows_api.json")
  expect_match(html, paste0('<a href="', url, '" target="_blank" rel="noopener">'),
               fixed = TRUE)
})

test_that("a source file without a url is listed without a link", {
  html <- lookup_html("CSIAQ0287E")
  expect_match(html, "<li>\\s*<code>repo: labels.properties</code>\\s*</li>")
})

test_that("a message with no source files has no Defined in", {
  expect_no_match(lookup_html("OLD_NAME"), "Defined in", fixed = TRUE)
})

test_that("the details say when French is missing", {
  expect_match(lookup_html("CSIAQ0287E"), "(No French on record yet)", fixed = TRUE)
})

test_that("the details leave out aliases and the updated date", {
  html <- lookup_html("6")
  expect_no_match(html, "006", fixed = TRUE)
  expect_no_match(html, "2026-12-03", fixed = TRUE)
})

test_that("an active code's details show lifecycle and first seen, no last seen", {
  html <- lookup_html("6")
  expect_match(html, "Active (seen in the last two months)", fixed = TRUE)
  expect_match(html, "<strong>First seen: </strong>\\s*2026-07-10\\s*</p>")
  expect_no_match(html, "Last seen", fixed = TRUE)
})

test_that("an inactive code's details show when GA last saw it", {
  html <- lookup_html("STUB")
  expect_match(html, "<strong>Lifecycle: </strong>\\s*Inactive")
  expect_match(html, "<strong>Last seen: </strong>\\s*2026-09-02\\s*</p>")
})

test_that("the details say when GA has never seen the code", {
  html <- lookup_html("CSIAQ0287E")
  expect_match(html, "<strong>Lifecycle: </strong>\\s*Unseen")
  expect_match(html, "<strong>First seen: </strong>\\s*Not seen in Google Analytics")
  expect_no_match(html, "Seen on forms", fixed = TRUE)
})

test_that("a code with no lifecycle has no lifecycle line", {
  expect_no_match(lookup_html("OLD_NAME"), "Lifecycle", fixed = TRUE)
})

test_that("the details leave out the forms line when no forms are recorded", {
  catalogue <- list(X = list(observed = list(first_seen = "2026-11-01")))
  html <- as.character(env$lookup_detail(catalogue$X))
  expect_match(html, "<strong>First seen: </strong>\\s*2026-11-01")
  expect_no_match(html, "Seen on forms", fixed = TRUE)
})

test_that("the details link to IBM's reference in a new tab", {
  html <- lookup_html("CSIAQ0287E")
  url <- "https://www.ibm.com/docs/en/security-verify?topic=messages-aq"
  expect_match(html, paste0('href="', url, '"'), fixed = TRUE)
  expect_match(html, 'rel="noopener"', fixed = TRUE)
})

test_that("the details have no IBM link without an ibm_url", {
  expect_no_match(lookup_html("6"), "IBM Verify", fixed = TRUE)
})

test_that("a stub's details say it has no text and no cause", {
  html <- lookup_html("STUB")
  expect_match(html, "(No text on record)", fixed = TRUE)
  expect_match(html, "(No cause on record)", fixed = TRUE)
})

test_that("a renamed code's details lead with its new code", {
  expect_match(
    lookup_html("OLD_NAME"),
    "^<div class=\"lookup-detail\">\\s*<p>\\s*<strong>Renamed to: </strong>\\s*6"
  )
})

test_that("catalogue text is escaped in the details", {
  catalogue <- list(X = list(shows = list(list(en = "<b>Bold</b> & co", fr = NULL))))
  html <- as.character(env$lookup_detail(catalogue$X))
  expect_match(html, "&lt;b&gt;Bold&lt;/b&gt; &amp; co", fixed = TRUE)
})

test_that("the lookup table is a searchable widget with one row per code", {
  table <- env$lookup_table(lookup_catalogue)
  expect_s3_class(table, "reactable")
  expect_true(table$x$tag$attribs$searchable)
})
