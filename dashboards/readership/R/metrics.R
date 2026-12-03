# Readership metric layer: who reads Signal Check, the dashboards and the
# Metrics Cookbook, from the meta-analytics GA4 property.
#
# A page is always `pagepath_redacted`, never the raw `pagepath`, which holds
# each edition's private token. Neither read below selects `pagepath`.

# The first day the meta-analytics tables cover. Editions 1 and 2 were
# published before it.
tracking_from <- as.Date("2026-07-23")

# A Signal Check is compared over its first two weeks, publication day
# included.
edition_window_days <- 14L

# The dwell milestones every edition and dashboard fires, in seconds.
dwell_marks <- c(1, 5, 15, 30, 60, 120, 300, 600)
dwell_events <- paste0("read_", dwell_marks, "s")

# The sections a Signal Check tags with data-track, top of the page first,
# and how the page names them. Every Signal Check has three figures.
edition_sections <- c(
  "intro" = "Intro",
  "figure-1" = "Figure 1",
  "figure-2" = "Figure 2",
  "figure-3" = "Figure 3",
  "footer" = "Footer"
)

edition_pattern <-
  "^/canadalogin-signal-check-publishing/r/([0-9]{8})_signal-check\\.html$"
dashboard_pattern <- "^/canadalogin-signal-check-publishing/r/([^/]+)\\.html$"

# The dashboards reported, by published file, each with the name it is shown
# under. Any other page of kind dashboard, such as a one-off report or a
# template, is left out of every count.
shown_dashboards <- c(
  "automated-traffic" = "Automated Traffic",
  "errors" = "Errors",
  "experience-monitoring" = "Experience",
  "ibm-verify" = "Sign-In Activity",
  "readership" = "Reporting Readership",
  "support" = "Support"
)

# A published file counted as a shown dashboard's: renamed since, or a test copy.
dashboard_aliases <- c(
  "task-success-monitoring" = "experience-monitoring",
  "support-test" = "support"
)

drop_unshown_dashboards <- function(rows) {
  dplyr::filter(rows, page_kind != "dashboard" |
                  dashboard_file(pagepath_redacted) %in% names(shown_dashboards))
}

# How a session started, in legend order: the announcement posts and our own
# pages tag their links; anything else is the referrer GA saw, if any.
source_groups <- tibble::tribble(
  ~group,        ~label,
  "slack",       "Slack",
  "teams",       "Teams",
  "email",       "Email",
  "our_links",   "Our own links",
  "direct",      "No link recorded",
  "other",       "Other sites"
)

source_group <- function(source) {
  dplyr::case_when(
    source == "slack" ~ "slack",
    source == "teams" | startsWith(source, "teams.") ~ "teams",
    source == "email" ~ "email",
    source %in% c("latest-link", "report_link", "dashboard_link") ~ "our_links",
    source %in% c("(direct)", "(not set)") ~ "direct",
    .default = "other"
  )
}

# Today in Toronto. The runner's clock is UTC, which is a day ahead late in
# the Toronto evening.
toronto_today <- function(now = Sys.time()) {
  as.Date(format(now, "%Y-%m-%d", tz = "America/Toronto"))
}

# Reads ----------------------------------------------------------------------

# Cache a read for the session. Every page reads the same rows, and the data
# cannot change mid-render.
read_once <- function(read) {
  cache <- new.env(parent = emptyenv())
  function(con) {
    if (is.null(cache$value)) cache$value <- read(con)
    cache$value
  }
}

# Views and sessions per day, page, title and session source. The campaign
# is dropped: tagged links carry a source only.
page_traffic <- read_once(\(con) {
  dplyr::tbl(con, dbplyr::in_schema("google_analytics", "meta_page_traffic")) |>
    dplyr::group_by(date, streamname, page_kind, pagepath_redacted, pagetitle,
                    sessionsource, sessionmedium) |>
    dplyr::summarise(sessions = sum(sessions, na.rm = TRUE),
                     views = sum(screenpageviews, na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::collect() |>
    drop_unshown_dashboards() |>
    dplyr::mutate(day = as.Date(date), .keep = "unused") |>
    dplyr::arrange(day)
})

# Page views and dwell milestones per day and page.
page_events <- read_once(\(con) {
  dplyr::tbl(con, dbplyr::in_schema("google_analytics", "meta_page_events")) |>
    dplyr::filter(eventname %in% !!c("page_view", dwell_events)) |>
    dplyr::group_by(date, page_kind, pagepath_redacted, eventname) |>
    dplyr::summarise(events = sum(eventcount, na.rm = TRUE), .groups = "drop") |>
    dplyr::collect() |>
    drop_unshown_dashboards() |>
    dplyr::mutate(day = as.Date(date), .keep = "unused") |>
    dplyr::arrange(day)
})

# Section views and prints per day and Signal Check, each sent once per page
# view. A section counts after half of it (or half the screen) is in view for
# 2 seconds. A print has no section.
reading_events <- read_once(\(con) {
  dplyr::tbl(con, dbplyr::in_schema("google_analytics", "meta_page_events")) |>
    dplyr::filter(page_kind == "signal_check",
                  eventname %in% c("section_view", "print")) |>
    dplyr::group_by(date, pagepath_redacted, eventname, section) |>
    dplyr::summarise(events = sum(eventcount, na.rm = TRUE), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::mutate(day = as.Date(date), .keep = "unused") |>
    dplyr::arrange(day)
})

# The newest day exported for the CanadaLogin property, in the same run as the
# meta tables but never empty: a day nobody reads our pages leaves no meta rows.
export_through <- read_once(\(con) {
  dplyr::tbl(con, dbplyr::in_schema("google_analytics", "property_traffic")) |>
    dplyr::summarise(day = max(date, na.rm = TRUE)) |>
    dplyr::collect() |>
    dplyr::pull(day) |>
    as.Date()
})

# Editions --------------------------------------------------------------------

# "CanadaLogin Signal Check #6" to 6; NA for a title with no number.
edition_number <- function(title) {
  as.integer(stringr::str_match(title, "#([0-9]+)")[, 2])
}

# Every number an edition's titles carry, one row per page and number. More
# than one, or none, is a preflight failure.
edition_titles <- function(traffic) {
  traffic |>
    dplyr::filter(grepl(edition_pattern, pagepath_redacted)) |>
    dplyr::distinct(pagepath_redacted, number = edition_number(pagetitle))
}

# One row per edition: page, number and publication date, oldest first. The
# date is the one in the file name, which is the day it was sent.
edition_list <- function(traffic) {
  edition_titles(traffic) |>
    dplyr::filter(!is.na(number)) |>
    dplyr::group_by(pagepath_redacted) |>
    dplyr::summarise(number = if (dplyr::n() == 1L) number else NA_integer_,
                     .groups = "drop") |>
    dplyr::filter(!is.na(number)) |>
    dplyr::mutate(
      published = as.Date(sub(edition_pattern, "\\1", pagepath_redacted),
                          "%Y%m%d"),
      # Never a bare "#6": readers know them as Signal Checks.
      label = paste0("Signal Check #", number)
    ) |>
    dplyr::arrange(published)
}

# Each edition's views per day since tracking began. `age` is days since
# publication; a view before it is the team reviewing the draft.
edition_days <- function(traffic, editions) {
  traffic |>
    dplyr::inner_join(editions, by = "pagepath_redacted") |>
    dplyr::group_by(number, label, published, day) |>
    dplyr::summarise(views = sum(views), .groups = "drop") |>
    dplyr::mutate(age = as.integer(day - published))
}

# How many of an edition's first 14 days have data, and whether tracking saw
# all of them.
edition_coverage <- function(editions, through) {
  editions |>
    dplyr::mutate(
      days_seen = pmax(0L, pmin(edition_window_days,
                                as.integer(through - published) + 1L)),
      window_end = published + edition_window_days - 1L,
      comparable = published >= tracking_from,
      complete = comparable & window_end <= through
    )
}

# Cumulative views by day since publication, over the first 14 days or as
# many as have passed. A day with no rows is a day with no views.
cumulative_views <- function(days, coverage) {
  coverage |>
    dplyr::filter(comparable, days_seen > 0) |>
    dplyr::select(number, label, days_seen) |>
    dplyr::mutate(age = purrr::map(days_seen, \(n) seq_len(n) - 1L)) |>
    tidyr::unnest(age) |>
    dplyr::left_join(dplyr::select(days, number, age, views),
                     by = c("number", "age")) |>
    dplyr::mutate(views = dplyr::coalesce(views, 0)) |>
    dplyr::group_by(number, label) |>
    dplyr::arrange(age, .by_group = TRUE) |>
    dplyr::mutate(cumulative = cumsum(views)) |>
    dplyr::ungroup()
}

# Median cumulative views at `age` over the Signal Checks with two full weeks.
typical_at_age <- function(cumulative, coverage, age) {
  complete <- coverage$number[coverage$complete]
  at <- cumulative[cumulative$number %in% complete & cumulative$age == age, ]
  if (nrow(at) == 0L) NA_real_ else stats::median(at$cumulative)
}

# Each edition's events within its first `days` days (or as many as have
# passed).
edition_window_events <- function(events, editions,
                                  days = edition_window_days) {
  events |>
    dplyr::inner_join(editions, by = "pagepath_redacted") |>
    dplyr::filter(day >= published, day < published + days)
}

# Dwell per edition over its first `days` days.
edition_dwell <- function(events, editions, days = edition_window_days) {
  edition_window_events(events, editions, days) |>
    dwell_curve(c("number", "label")) |>
    dwell_summary(c("number", "label"))
}

# Dwell ------------------------------------------------------------------------

# The share of page views that reached each milestone, per group of `by`
# columns. Page views, not `totalusers`, since users cannot be summed.
dwell_curve <- function(events, by) {
  totals <- events |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(by, "eventname")))) |>
    dplyr::summarise(events = sum(events), .groups = "drop")
  views <- totals |>
    dplyr::filter(eventname == "page_view") |>
    dplyr::select(dplyr::all_of(by), page_views = events)

  totals |>
    dplyr::filter(eventname %in% dwell_events) |>
    dplyr::mutate(seconds = dwell_marks[match(eventname, dwell_events)]) |>
    dplyr::select(dplyr::all_of(by), seconds, reached = events) |>
    # Every milestone, so one nobody reached reads as zero, not missing.
    dplyr::right_join(tidyr::crossing(views[by], seconds = dwell_marks),
                      by = c(by, "seconds")) |>
    dplyr::mutate(reached = dplyr::coalesce(reached, 0)) |>
    dplyr::inner_join(views, by = by) |>
    dplyr::filter(page_views > 0) |>
    # Capped at 100%: a view whose page_view falls just outside the days
    # counted can still have its milestones inside them.
    dplyr::mutate(share = pmin(reached / page_views, 1)) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(c(by, "seconds"))))
}

# The time half the page views were still open, interpolated on a log scale
# between the milestones either side of 50%. Zero when fewer than half
# reached a second; Inf when half were still open at the last milestone.
median_read <- function(seconds, share) {
  ordered <- order(seconds)
  seconds <- seconds[ordered]
  share <- share[ordered]
  above <- which(share >= 0.5)
  if (length(above) == 0L) return(0)
  i <- max(above)
  if (i == length(seconds)) return(Inf)
  step <- (share[i] - 0.5) / (share[i] - share[i + 1L])
  exp(log(seconds[i]) + step * (log(seconds[i + 1L]) - log(seconds[i])))
}

# The least time a curve's page views add up to, in seconds: each view that
# reached a milestone but not the next counts as the milestone alone, and the
# last milestone caps it.
reading_seconds <- function(seconds, reached) {
  ordered <- order(seconds)
  seconds <- seconds[ordered]
  reached <- reached[ordered]
  stopped_here <- reached - c(reached[-1], 0)
  sum(pmax(stopped_here, 0) * seconds)
}

# One row per group: page views, median dwell, the share past one and five
# minutes, and reading time.
dwell_summary <- function(curve, by) {
  curve |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      page_views = dplyr::first(page_views),
      median_seconds = median_read(seconds, share),
      past_minute = share[seconds == 60],
      past_five = share[seconds == 300],
      reading_seconds = reading_seconds(seconds, reached),
      .groups = "drop"
    )
}

# Sections seen ---------------------------------------------------------------

# One row per edition and section, top of the page first: the share of page
# views (from `events`) that saw the section, and the floor on the share that
# scrolled that far, the most that saw it or any section below. An edition
# with no section views in its window is untracked, with NA shares.
sections_seen <- function(events, reading, editions,
                          days = edition_window_days) {
  views <- edition_window_events(events, editions, days) |>
    dplyr::filter(eventname == "page_view") |>
    dplyr::summarise(page_views = sum(events), .by = number)
  seen <- edition_window_events(reading, editions, days) |>
    dplyr::filter(eventname == "section_view",
                  section %in% names(edition_sections)) |>
    dplyr::summarise(seen = sum(events), .by = c(number, section))

  tidyr::crossing(dplyr::select(editions, number, label),
                  section = names(edition_sections)) |>
    dplyr::left_join(views, by = "number") |>
    dplyr::left_join(seen, by = c("number", "section")) |>
    dplyr::mutate(
      section = factor(section, levels = names(edition_sections)),
      tracked = any(!is.na(seen)) & dplyr::coalesce(page_views, 0) > 0,
      .by = number
    ) |>
    dplyr::arrange(number, section) |>
    dplyr::mutate(
      # Capped at 100%, as dwell is: a view just outside the window can still
      # have its sections inside it.
      share = dplyr::if_else(tracked,
                             pmin(dplyr::coalesce(seen, 0) / page_views, 1),
                             NA_real_),
      scrolled = rev(cummax(rev(dplyr::coalesce(share, 0)))),
      scrolled = dplyr::if_else(tracked, scrolled, NA_real_),
      .by = number
    ) |>
    dplyr::select(number, label, section, tracked, page_views, share, scrolled)
}

# Prints per edition in its window, zero where nobody printed.
edition_prints <- function(reading, editions, days = edition_window_days) {
  edition_window_events(reading, editions, days) |>
    dplyr::filter(eventname == "print") |>
    dplyr::summarise(prints = sum(events), .by = number) |>
    dplyr::right_join(dplyr::select(editions, number), by = "number") |>
    dplyr::mutate(prints = dplyr::coalesce(prints, 0)) |>
    dplyr::arrange(number)
}

# Dashboards ------------------------------------------------------------------

# The dashboard file a path belongs to; an aliased file reads as its target.
dashboard_file <- function(path) {
  file <- sub(dashboard_pattern, "\\1", path)
  aliased <- dashboard_aliases[file]
  ifelse(is.na(aliased), file, aliased)
}

# One row per shown dashboard with any views: file, name from
# shown_dashboards, first view and accent.
dashboard_list <- function(traffic, dashboards_dir = "..") {
  traffic |>
    dplyr::filter(page_kind == "dashboard") |>
    dplyr::mutate(file = dashboard_file(pagepath_redacted)) |>
    dplyr::filter(file %in% names(shown_dashboards)) |>
    dplyr::summarise(first_seen = min(day), .by = file) |>
    dplyr::mutate(name = unname(shown_dashboards[file]),
                  accent = dashboard_accent(file, dashboards_dir)) |>
    dplyr::select(file, name, first_seen, accent)
}

# The `$primary` in a dashboard folder's _theme.scss, named like its published
# file, so its bars match its navbar. NA when there is no such file or line.
dashboard_accent <- function(file, dashboards_dir = "..") {
  vapply(file, \(f) {
    path <- file.path(dashboards_dir, f, "_theme.scss")
    if (!file.exists(path)) return(NA_character_)
    found <- grep("^\\$primary:\\s*#[0-9A-Fa-f]{6}", readLines(path, warn = FALSE),
                  value = TRUE)
    if (length(found) == 0L) return(NA_character_)
    sub("^.*(#[0-9A-Fa-f]{6}).*$", "\\1", found[1])
  }, character(1), USE.NAMES = FALSE)
}

# Weeks ------------------------------------------------------------------------

# The Monday a day's week starts on. Weeks run Monday to Sunday, as on
# Sign-In Activity.
monday_of <- function(day) day - (as.integer(format(day, "%u")) - 1L)

# "current" for the `days` days through `through`, "prior" for the same span
# before, NA otherwise.
window_of <- function(day, through, days = 28L) {
  dplyr::case_when(
    day > through - days & day <= through ~ "current",
    day > through - 2L * days & day <= through - days ~ "prior"
  )
}

# Window totals: the `days` days through `through`, and the same span before.
window_totals <- function(rows, value, through, days = 28L) {
  window <- window_of(rows$day, through, days)
  c(current = sum(rows[[value]][window %in% "current"]),
    prior = sum(rows[[value]][window %in% "prior"]))
}

# Change ----------------------------------------------------------------------

# Relative change from `before` to `after`. Undefined against a zero base,
# which is a new arrival rather than a percentage rise.
relative_change <- function(after, before) {
  dplyr::if_else(before == 0 | is.na(before), NA_real_,
                 (after - before) / before)
}

# Formatting ------------------------------------------------------------------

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

# Spaces to non-breaking, so a value box value stays one Str and keeps its class.
nbsp <- function(x) gsub(" ", " ", x, fixed = TRUE)

# Short axis label for a milestone: "30s", "2m".
fmt_mark_short <- function(seconds) {
  ifelse(seconds < 60, paste0(seconds, "s"), paste0(seconds / 60, "m"))
}

# A median read in minutes to one decimal: "0.4 min", "1.4 min", "2 min".
# Zero when fewer than half the views stayed a second.
fmt_read <- function(seconds) {
  minutes <- as.character(round(seconds / 60, 1))
  dplyr::case_when(
    is.na(seconds) ~ "-",
    is.infinite(seconds) ~ "Over 10 min",
    .default = paste(minutes, "min")
  )
}

# Seconds as hours or minutes: "3.4 hours", "45 minutes".
fmt_reading <- function(seconds) {
  dplyr::case_when(
    is.na(seconds) ~ "-",
    seconds >= 3600 ~ paste(formatC(seconds / 3600, format = "f", digits = 1),
                            "hours"),
    .default = paste(round(seconds / 60), "minutes")
  )
}
