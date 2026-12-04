# Errors metric layer: Google Analytics error events per 1,000 site-wide
# sessions, by week, for each feature and each error code. Thresholds come from
# the qmd setup chunk, so this file holds no tunable numbers.

# GA exports each day two days late: a Wednesday render sees Monday.
ga_lag_days <- 2L

local_tz <- "America/Toronto"

# Features as readers know them, by GA form_id. A form missing here keeps its
# own row under its form_id, so the map only renames and never filters.
feature_of_form <- c(
  signin = "Sign in",
  signup = "Sign up",
  passwordrecovery = "Password recovery",
  fido2_enrollment_form = "Passkey setup",
  add_passkey = "Passkey setup",
  sms_enrollment_form = "2-step phone setup",
  phone_enrollment_form = "2-step phone setup",
  mfa_phone_number = "2-step phone setup",
  contact_phone_number_update = "Manage account settings",
  email_address_update = "Manage account settings",
  password_change = "Manage account settings",
  delete_passkey = "Manage account settings",
  delete_mfa_phone_number = "Manage account settings"
)

feature_label <- function(form_id) {
  form_id <- dplyr::coalesce(form_id, "(no form)")
  unname(ifelse(form_id %in% names(feature_of_form),
                feature_of_form[form_id], form_id))
}

# Forms with errors that the map does not name.
unlabelled_forms <- function(errors) {
  sort(unique(setdiff(dplyr::coalesce(errors$form_id, "(no form)"),
                      names(feature_of_form))))
}

# Today in Toronto. The runner's clock is UTC, which is a day ahead late in
# the Toronto evening.
toronto_today <- function(now = Sys.time()) {
  as.Date(format(now, "%Y-%m-%d", tz = local_tz))
}

monday_of <- function(day) day - (as.integer(format(day, "%u")) - 1L)

# The Monday-to-Sunday week the page reports: the last one GA has finished.
report_week <- function(today) {
  through <- today - ga_lag_days
  week_end <- through - as.integer(format(through, "%u")) %% 7L
  list(through = through, start = week_end - 6L, end = week_end)
}

# The Mondays of every week the page needs: the trend, which ends with the
# report week, and the history the oldest trend week is compared against.
weeks_needed <- function(week, thresholds) {
  n <- thresholds$trend_weeks + thresholds$history_weeks
  week$start - 7L * rev(seq_len(n) - 1L)
}

# Reads ----------------------------------------------------------------------

# Caches a read for the session, keyed by its start date.
read_once <- function(read) {
  cache <- new.env(parent = emptyenv())
  function(con, from) {
    key <- as.character(from)
    if (is.null(cache[[key]])) cache[[key]] <- read(con, key)
    cache[[key]]
  }
}

# `date` is varchar. noctua turns a date-shaped string into a date literal,
# which Athena will not compare with varchar, so the bound goes in as SQL.
since <- function(from) dbplyr::sql(glue::glue("\"date\" >= '{from}'"))

# GA error events per day, code and form, from `from` on.
error_rows <- read_once(\(con, from) {
  dplyr::tbl(con, dbplyr::in_schema("google_analytics", "error_events")) |>
    dplyr::filter(!!since(from)) |>
    dplyr::group_by(date, error_code, form_id) |>
    dplyr::summarise(events = sum(eventcount, na.rm = TRUE), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::transmute(day = as.Date(date), error_code, form_id,
                     events = as.numeric(events))
})

# Site-wide sessions per day.
session_days <- read_once(\(con, from) {
  dplyr::tbl(con, dbplyr::in_schema("google_analytics", "property_traffic")) |>
    dplyr::filter(!!since(from)) |>
    dplyr::select(date, sessions) |>
    dplyr::collect() |>
    dplyr::transmute(day = as.Date(date), sessions = as.numeric(sessions)) |>
    dplyr::arrange(day)
})

# Weeks ----------------------------------------------------------------------

# Events per key and week, with a zero for every week a key had none, so a
# quiet week reads as zero rather than missing. `errors` has day, key, events.
weekly_events <- function(errors, weeks) {
  errors |>
    dplyr::mutate(week = monday_of(day)) |>
    dplyr::filter(week %in% weeks) |>
    dplyr::group_by(key, week) |>
    dplyr::summarise(events = sum(events), .groups = "drop") |>
    tidyr::complete(key, week = weeks, fill = list(events = 0))
}

weekly_sessions <- function(sessions, weeks) {
  sessions |>
    dplyr::mutate(week = monday_of(day)) |>
    dplyr::filter(week %in% weeks) |>
    dplyr::group_by(week) |>
    dplyr::summarise(sessions = sum(sessions), .groups = "drop")
}

# Errors per 1,000 sessions per key and week.
weekly_rates <- function(errors, sessions, weeks) {
  weekly_events(errors, weeks) |>
    dplyr::left_join(weekly_sessions(sessions, weeks), by = "week") |>
    dplyr::mutate(rate = ifelse(sessions > 0, events / sessions * 1000,
                                NA_real_)) |>
    dplyr::arrange(key, week)
}

# Each key's report week against the median of the weeks before it.
#
# - new: no events in any of the history weeks, and some this week.
# - returning: new, but with events in an earlier week the page read.
# - flagged: not new, at least `min_events` events, and a rate at least
#   `ratio` times the typical week, a typical week of zero included.
# - change: the rate against the typical week, NA when that is zero.
# - trend: the rate for each of the last `trend_weeks` weeks, oldest first.
score_weeks <- function(rates, week_start, thresholds) {
  history_from <- week_start - 7L * thresholds$history_weeks
  trend_from <- week_start - 7L * (thresholds$trend_weeks - 1L)

  rates |>
    dplyr::group_by(key) |>
    # History first: summarise() sees each new column, so `rate` and `events`
    # must still be weekly when read.
    dplyr::summarise(
      typical = stats::median(rate[week >= history_from & week < week_start]),
      history_events = sum(events[week >= history_from & week < week_start]),
      earlier_events = sum(events[week < history_from]),
      trend = list(rate[week >= trend_from & week <= week_start]),
      events = sum(events[week == week_start]),
      rate = sum(rate[week == week_start]),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      new = history_events == 0 & events > 0,
      returning = new & earlier_events > 0,
      flagged = !new & events >= thresholds$min_events &
        dplyr::coalesce(rate >= thresholds$ratio * typical, FALSE),
      change = ifelse(typical > 0, rate / typical - 1, NA_real_)
    )
}

# Messages ---------------------------------------------------------------------

no_messages <- tibble::tibble(error_code = character(), message = character())

# Bracketed so it is not read as the message itself.
no_message <- "(No error message on record)"

# Bracketed, like no_message, for the gaps inside an entry.
no_entry_text <- "(No text or cause on record)"
no_text <- "(No text on record)"
no_cause <- "(No cause on record)"

# The tooltip for one entry of the built catalogue: what the user saw, then
# why. Several messages are listed one a line; an English message the
# catalogue repeats with different French on other forms is listed once. A
# renamed code leads with its new name.
entry_message <- function(entry) {
  shows <- entry$shows %||% list()
  lines <- character()
  if (!is.null(entry$renamed_to)) {
    lines <- paste0("Renamed to ", entry$renamed_to, ".")
  }
  if (length(shows) == 0 && is.null(entry$cause)) {
    return(paste(c(lines, no_entry_text), collapse = "\n"))
  }
  texts <- unique(purrr::map_chr(shows, \(item) paste0('"', item$en, '"')))
  lines <- c(lines, switch(
    as.character(min(length(texts), 2L)),
    "0" = paste("Shows:", no_text),
    "1" = paste("Shows:", texts),
    "2" = c(paste0("Shows (", length(texts), " messages):"), paste("-", texts))
  ))
  c(lines, paste("Cause:", entry$cause %||% no_cause)) |> paste(collapse = "\n")
}

# One tooltip per code from the built error catalogue, error-catalog.yml,
# keyed by GA's error_code; rename pointers arrive already resolved. NULL
# without a catalogue, which is not the same as an empty one.
code_messages <- function(catalogue) {
  if (is.null(catalogue)) return(NULL)
  if (length(catalogue) == 0) return(no_messages)
  tibble::tibble(
    error_code = names(catalogue),
    message = purrr::map_chr(unname(catalogue), entry_message)
  )
}

# HTML with a hover tooltip, or the HTML alone where `tip` is NA.
tip_html <- function(html, tip) {
  ifelse(
    is.na(tip), html,
    paste0('<span class="hover-tip" title="',
           htmltools::htmlEscape(tip, attribute = TRUE), '">', html, "</span>")
  )
}

# A code as HTML with its message as a tooltip. A code the catalogue lacks says
# so; with no catalogue, codes have no tooltip.
code_html <- function(code, messages = NULL) {
  message <- messages$message[match(code, messages$error_code)] %||%
    rep(NA_character_, length(code))
  if (!is.null(messages)) message[is.na(message)] <- no_message
  tip_html(paste0("<code>", htmltools::htmlEscape(code), "</code>"), message)
}

# A feature name as HTML with a tooltip listing every form the map gives it.
feature_html <- function(feature) {
  tip <- purrr::map_chr(feature, \(name) {
    forms <- names(feature_of_form)[feature_of_form == name]
    if (length(forms) == 0) return("(No feature name yet: shown by its form ID)")
    paste(forms, collapse = "\n")
  })
  tip_html(htmltools::htmlEscape(feature), tip)
}

# Lookup ---------------------------------------------------------------------

no_french <- "(No French on record yet)"

# A list field of the catalogue as one string, or NA when it is empty.
joined <- function(values, sep = "\n") {
  values <- unlist(values)
  if (length(values) == 0) NA_character_ else paste(unique(values), collapse = sep)
}

# One row per code for lookup_table(). The table shows the code, its English
# and its cause; the search box also matches the French, the aliases and a
# rename's new code, held in hidden columns.
lookup_rows <- function(catalogue) {
  if (is.null(catalogue)) return(NULL)
  shows <- purrr::map(unname(catalogue), \(entry) entry$shows %||% list())
  text_of <- \(field) purrr::map_chr(shows, \(items) joined(purrr::map(items, field)))
  tibble::tibble(
    code = names(catalogue) %||% character(),
    message = text_of("en"),
    cause = purrr::map_chr(unname(catalogue), \(entry) entry$cause %||% NA_character_),
    french = text_of("fr"),
    aliases = purrr::map_chr(unname(catalogue), \(entry) joined(entry$aliases, " ")),
    renamed_to = purrr::map_chr(
      unname(catalogue), \(entry) entry$renamed_to %||% NA_character_
    )
  )
}

# A label and its value, for the expanded row.
detail_line <- function(label, ...) {
  htmltools::tags$p(htmltools::tags$strong(paste0(label, ": ")), ...)
}

# The source files holding a text, one a line as "repo: file" in code type,
# each linked to the file on GitHub.
source_list <- function(places) {
  htmltools::tags$ul(lapply(places, \(place) {
    label <- htmltools::tags$code(paste0(place$repo, ": ", place$file))
    link <- if (is.null(place$url)) {
      label
    } else {
      htmltools::tags$a(href = place$url, target = "_blank", rel = "noopener", label)
    }
    htmltools::tags$li(link)
  }))
}

# One message of an entry: English, French, the source files that hold it,
# and, with `forms`, the forms it shows on, which tell several messages apart.
message_detail <- function(item, forms = FALSE) {
  where <- joined(item$where, ", ")
  htmltools::tags$div(
    class = "lookup-message",
    detail_line("English", item$en %||% no_text),
    detail_line("French", item$fr %||% no_french),
    if (forms && !is.na(where)) detail_line("Shows on", where),
    if (length(item$defined_in) > 0) {
      htmltools::tagList(detail_line("Defined in"), source_list(item$defined_in))
    }
  )
}

not_seen <- "Not seen in Google Analytics"

# The catalogue's lifecycle values, as the expanded row words them.
lifecycle_labels <- c(
  proposed = "Proposed (not live yet)",
  active = "Active (seen in the last two months)",
  inactive = "Inactive (not seen in over two months)",
  unseen = "Unseen",
  retired = "Retired (can no longer be thrown)"
)

# The code's lifecycle, when GA first saw it, the forms it saw it on, and,
# for an inactive code only, when GA last saw it: the catalogue records
# last_seen only once a code goes inactive.
seen_lines <- function(entry) {
  observed <- entry$observed
  lifecycle <- lifecycle_labels[entry$lifecycle %||% ""]
  forms <- joined(observed$forms, ", ")
  htmltools::tagList(
    if (!is.na(lifecycle)) detail_line("Lifecycle", unname(lifecycle)),
    detail_line("First seen", observed$first_seen %||% not_seen),
    if (!is.null(observed$last_seen)) detail_line("Last seen", observed$last_seen),
    if (!is.na(forms)) detail_line("Seen on forms", forms)
  )
}

# Everything the catalogue holds on one code, for its expanded row.
lookup_detail <- function(entry) {
  shows <- entry$shows %||% list()
  htmltools::tags$div(
    class = "lookup-detail",
    if (!is.null(entry$renamed_to)) {
      detail_line("Renamed to", entry$renamed_to)
    },
    if (length(shows) == 0) detail_line("Shows", no_text),
    lapply(shows, message_detail, forms = length(shows) > 1),
    detail_line("Cause", entry$cause %||% no_cause),
    seen_lines(entry),
    if (!is.null(entry$ibm_url)) {
      detail_line("IBM Verify", htmltools::tags$a(
        href = entry$ibm_url, target = "_blank", rel = "noopener",
        "message reference"
      ))
    }
  )
}

# The Message and Cause columns' text size: long text, so smaller than the rest.
small_text <- "0.875rem"

# The searchable table of every catalogue code. A row expands to show all
# the catalogue holds on that code.
lookup_table <- function(catalogue) {
  rows <- lookup_rows(catalogue)
  hidden <- reactable::colDef(show = FALSE, searchable = TRUE)
  reactable::reactable(
    rows,
    searchable = TRUE,
    highlight = TRUE,
    onClick = "expand",
    defaultPageSize = 20,
    theme = reactable::reactableTheme(searchInputStyle = list(width = "100%")),
    language = reactable::reactableLang(
      searchPlaceholder = "Search codes and messages",
      searchLabel = "Search error codes and messages, English or French",
      detailsExpandLabel = "Show details"
    ),
    columns = list(
      code = reactable::colDef(name = "Code", minWidth = 130),
      message = reactable::colDef(
        name = "Message", minWidth = 280, na = no_text,
        style = list(whiteSpace = "pre-line", fontSize = small_text)
      ),
      cause = reactable::colDef(
        name = "Cause", minWidth = 240, na = no_cause,
        style = list(fontSize = small_text)
      ),
      french = hidden,
      aliases = hidden,
      renamed_to = hidden
    ),
    details = function(index) lookup_detail(catalogue[[index]])
  )
}

# Tables ---------------------------------------------------------------------

# Each key's report week scored against its history; `key` runs alongside
# `errors`, naming the feature, code or total each event counts towards.
score_by <- function(errors, key, sessions, week, thresholds) {
  rows <- tibble::tibble(day = errors$day, key = key, events = errors$events)
  weekly_rates(rows, sessions, weeks_needed(week, thresholds)) |>
    score_weeks(week$start, thresholds)
}

# The report week's errors, each with its feature.
week_errors <- function(errors, week_start) {
  errors |>
    dplyr::filter(day >= week_start, day <= week_start + 6L) |>
    dplyr::mutate(feature = feature_label(form_id))
}

# The top codes in each feature this week as HTML, one a line: the shared
# share_bar() for the code's share of the feature's errors in a fixed slot, then
# the code. No number, so a code like 26 is not read as one.
top_codes <- function(errors, week_start, n, bar_fill, messages = NULL) {
  week_errors(errors, week_start) |>
    dplyr::group_by(feature, error_code) |>
    dplyr::summarise(events = sum(events), .groups = "drop_last") |>
    dplyr::mutate(share = events / sum(events)) |>
    dplyr::arrange(dplyr::desc(events), error_code, .by_group = TRUE) |>
    dplyr::slice_head(n = n) |>
    dplyr::summarise(
      codes = paste0(
        '<div class="code-share"><div class="code-share-bar">',
        share_bar(share, bar_fill, label = paste(fmt_share(share), "of errors")),
        "</div>", code_html(error_code, messages), "</div>",
        collapse = ""
      ),
      .groups = "drop"
    )
}

# One row per feature, flagged first, then by events.
feature_table <- function(errors, sessions, week, thresholds, bar_fill,
                          messages = NULL) {
  codes <- top_codes(errors, week$start, thresholds$feature_codes, bar_fill,
                     messages)
  score_by(errors, feature_label(errors$form_id), sessions, week, thresholds) |>
    dplyr::rename(feature = key) |>
    dplyr::left_join(codes, by = "feature") |>
    dplyr::mutate(codes = dplyr::coalesce(codes, "-")) |>
    dplyr::arrange(dplyr::desc(flagged), dplyr::desc(events), feature)
}

# Where a code happened most this week, by feature.
main_feature <- function(errors, week_start) {
  week_errors(errors, week_start) |>
    dplyr::group_by(error_code, feature) |>
    dplyr::summarise(events = sum(events), .groups = "drop_last") |>
    dplyr::arrange(dplyr::desc(events), feature, .by_group = TRUE) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup() |>
    dplyr::select(error_code, feature)
}

# New and returning codes from `new_min_events`, then every other code from
# `list_min_events`, each by volume. Flagged codes clear both minimums.
code_table <- function(errors, sessions, week, thresholds) {
  scored <- score_by(errors, errors$error_code, sessions, week, thresholds) |>
    dplyr::rename(error_code = key) |>
    dplyr::filter(events > 0)

  arrivals <- scored |>
    dplyr::filter(new, events >= thresholds$new_min_events) |>
    dplyr::arrange(dplyr::desc(events), error_code)
  regulars <- scored |>
    dplyr::filter(!new, events >= thresholds$list_min_events) |>
    dplyr::arrange(dplyr::desc(events), error_code)

  dplyr::bind_rows(arrivals, regulars) |>
    dplyr::left_join(main_feature(errors, week$start), by = "error_code")
}

# All errors per 1,000 sessions: the report week and its typical week.
overall_rate <- function(errors, sessions, week, thresholds) {
  score_by(errors, rep("all", nrow(errors)), sessions, week, thresholds)
}

# The Mondays the charts span: up to `chart_weeks` weeks ending with the report
# week, starting no earlier than the first whole week of data.
chart_span <- function(week, thresholds, first_day) {
  from <- max(week$start - 7L * (thresholds$chart_weeks - 1L),
              first_day + (8L - as.integer(format(first_day, "%u"))) %% 7L)
  seq(from, week$start, by = "week")
}

# Errors per 1,000 sessions for every week the charts span: all errors as one
# series, or one series per feature.
chart_weeks <- function(errors, sessions, week, thresholds, by_feature = FALSE) {
  key <- if (by_feature) feature_label(errors$form_id) else rep("all", nrow(errors))
  weekly_rates(tibble::tibble(day = errors$day, key = key, events = errors$events),
               sessions, chart_span(week, thresholds, min(errors$day)))
}

# Formatting -----------------------------------------------------------------

# "Aug 8"
format_short_date <- function(d) {
  d <- as.Date(d)
  paste0(format(d, "%b"), " ", as.integer(format(d, "%d")))
}

# "August 8, 2026", not "August 08".
format_long_date <- function(d) {
  d <- as.Date(d)
  paste0(format(d, "%B"), " ", as.integer(format(d, "%d")), ", ",
         format(d, "%Y"))
}

# Errors per 1,000 sessions to three significant figures, trailing zeros kept:
# "171", "59.8", "0.0392", "2.00".
fmt_rate <- function(x) {
  ifelse(is.na(x), "-",
         trimws(formatC(signif(x, 3), format = "fg", digits = 3, flag = "#",
                        big.mark = ",")))
}

# "▲ +150%" against the typical week; "New" or "Returning" with no errors in
# the history; "▲ from 0" with some errors in the history but a typical week
# of none.
fmt_against <- function(change, new, returning, typical, events) {
  dplyr::case_when(
    returning ~ "Returning",
    new ~ "New",
    typical == 0 & events > 0 ~ "\u25b2 from 0",
    .default = fmt_delta(change)
  )
}

# "88%", or "<1%" rather than a misleading "0%".
fmt_share <- function(x) {
  ifelse(x < 0.005, "<1%", scales::percent(x, accuracy = 1))
}

# change_verdict() for errors, where down is good. Rising from a typical week
# of zero is a rise; a new or returning code has no verdict.
error_verdict <- function(change, new, typical, events) {
  delta <- ifelse(!new & typical == 0 & events > 0, Inf, change)
  verdict <- change_verdict(delta, good = "down")
  verdict[new] <- NA_character_
  verdict
}

# Spaces to non-breaking, so a value box value stays one Str and keeps its class.
nbsp <- function(x) gsub(" ", "\u00a0", x, fixed = TRUE)
