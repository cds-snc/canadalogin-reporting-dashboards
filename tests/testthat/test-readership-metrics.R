readership <- load_dashboard("readership")

# Editions --------------------------------------------------------------------

test_that("edition numbers come from the title", {
  expect_identical(
    readership$edition_number(c("CanadaLogin Signal Check #6", "Signal Check #12",
                                "CanadaLogin Signal Check")),
    c(6L, 12L, NA)
  )
})

test_that("editions are dated by their file name, oldest first", {
  editions <- readership$edition_list(readership_traffic())
  expect_identical(editions$number, 3:5)
  expect_identical(editions$published,
                   as.Date(c("2026-08-10", "2026-08-24", "2026-10-03")))
  expect_identical(editions$label,
                   c("Signal Check #3", "Signal Check #4", "Signal Check #5"))
})

test_that("an edition sent before tracking is not comparable", {
  traffic <- dplyr::bind_rows(
    readership_traffic(),
    tibble::tibble(day = as.Date("2026-07-30"), page_kind = "signal_check",
                   pagepath_redacted = readership_edition("20260713"),
                   pagetitle = "CanadaLogin Signal Check #2", views = 1,
                   streamname = "Signal Check", sessionsource = "slack",
                   sessionmedium = "(not set)", sessions = 1)
  )
  editions <- readership$edition_list(traffic)
  coverage <- readership$edition_coverage(editions, readership_through)
  expect_false(coverage$comparable[coverage$number == 2])
  expect_true(coverage$comparable[coverage$number == 3])
})

test_that("only an edition with all 14 days seen is complete", {
  editions <- readership$edition_list(readership_traffic())
  coverage <- readership$edition_coverage(editions, readership_through)
  expect_identical(coverage$complete, c(TRUE, TRUE, FALSE))
  expect_identical(coverage$days_seen, c(14L, 14L, 4L))
})

test_that("cumulative views stop at day 14 and count quiet days as zero", {
  traffic <- readership_traffic() |>
    dplyr::filter(!(day == as.Date("2026-08-12") & page_kind == "signal_check"))
  editions <- readership$edition_list(traffic)
  coverage <- readership$edition_coverage(editions, readership_through)
  cumulative <- readership$cumulative_views(
    readership$edition_days(traffic, editions), coverage
  )
  third <- cumulative[cumulative$number == 3, ]
  expect_identical(third$age, 0:13)
  # 10 on the day sent, then 2 a day, with day 3 missing.
  expect_equal(third$cumulative[3], 12)
  expect_equal(max(third$cumulative), 10 + 2 * 12)
})

test_that("views before an edition is sent stay out of its first 14 days", {
  traffic <- dplyr::bind_rows(
    readership_traffic(),
    tibble::tibble(day = as.Date("2026-08-08"), page_kind = "signal_check",
                   pagepath_redacted = readership_edition("20260810"),
                   pagetitle = "CanadaLogin Signal Check #3", views = 7,
                   streamname = "Signal Check", sessionsource = "(direct)",
                   sessionmedium = "(none)", sessions = 7)
  )
  editions <- readership$edition_list(traffic)
  days <- readership$edition_days(traffic, editions)
  coverage <- readership$edition_coverage(editions, readership_through)
  cumulative <- readership$cumulative_views(days, coverage)
  expect_equal(sum(days$views[days$age < 0]), 7)
  expect_equal(max(cumulative$cumulative[cumulative$number == 3]), 10 + 2 * 13)
})

test_that("the typical edition is the median of complete ones at that age", {
  editions <- readership$edition_list(readership_traffic())
  coverage <- readership$edition_coverage(editions, readership_through)
  cumulative <- readership$cumulative_views(
    readership$edition_days(readership_traffic(), editions), coverage
  )
  expect_equal(readership$typical_at_age(cumulative, coverage, 1), 12)
})

# Dwell -----------------------------------------------------------------------

curve_of <- function(views, reached) {
  events <- tibble::tibble(
    page = "a",
    eventname = c("page_view", readership$dwell_events),
    events = c(views, reached)
  )
  # A milestone nobody reached has no row, as in the table.
  readership$dwell_curve(dplyr::filter(events, events > 0), "page")
}

test_that("a milestone nobody reached reads as zero", {
  curve <- curve_of(10, c(10, 8, 6, 5, 3, 0, 0, 0))
  expect_identical(nrow(curve), 8L)
  expect_equal(curve$share[curve$seconds == 600], 0)
})

test_that("a milestone with more events than page views reads as all of them", {
  # A view whose page_view falls on the day before the window.
  curve <- curve_of(31, c(32, 30, 29, 20, 17, 14, 8, 7))
  expect_equal(curve$share[curve$seconds == 1], 1)
})

test_that("the median read sits between the milestones either side of half", {
  # 60% open at 15 s, 40% at 30 s: halfway on a log scale, about 21 s.
  curve <- curve_of(10, c(10, 8, 6, 4, 3, 1, 0, 0))
  expect_equal(readership$median_read(curve$seconds, curve$share),
               sqrt(15 * 30))
})

test_that("the median read lands on a milestone exactly half reached", {
  curve <- curve_of(10, c(10, 8, 6, 5, 3, 1, 0, 0))
  expect_equal(readership$median_read(curve$seconds, curve$share), 30)
})

test_that("the median read is zero when fewer than half reach a second", {
  curve <- curve_of(10, c(4, 2, 0, 0, 0, 0, 0, 0))
  expect_equal(readership$median_read(curve$seconds, curve$share), 0)
})

test_that("the median read is unbounded when half stay past 10 minutes", {
  curve <- curve_of(10, c(10, 9, 9, 8, 8, 7, 6, 6))
  expect_identical(readership$median_read(curve$seconds, curve$share), Inf)
})

test_that("reading time counts each view down to its last milestone", {
  # Two views stop at 1 s, one at 30 s, one reaches 10 minutes.
  seconds <- readership$dwell_marks
  reached <- c(4, 2, 2, 2, 1, 1, 1, 1)
  expect_equal(readership$reading_seconds(seconds, reached),
               2 * 1 + 1 * 30 + 1 * 600)
})

test_that("dwell is pooled across days by page view, not by user", {
  events <- tibble::tibble(
    page = "a",
    day = rep(as.Date(c("2026-09-01", "2026-09-02")), each = 2),
    eventname = rep(c("page_view", "read_60s"), 2),
    events = c(4, 4, 6, 0)
  )
  curve <- readership$dwell_curve(events, "page")
  expect_equal(curve$share[curve$seconds == 60], 0.4)
})

# Sections seen ---------------------------------------------------------------

# Section views on Signal Check #5, sent 2026-10-03, which has 16 page views
# through the render: ten on the day and two a day after.
sections_of <- function(section, events, day = "2026-10-03",
                        stamp = "20261003", eventname = "section_view") {
  tibble::tibble(day = as.Date(day),
                 pagepath_redacted = readership_edition(stamp),
                 eventname = eventname, section = section, events = events)
}

seen_for <- function(sections) {
  traffic <- readership_traffic()
  readership$sections_seen(readership_events(traffic), sections,
                           readership$edition_list(traffic))
}

test_that("sections seen are a share of page views, top of the page first", {
  seen <- seen_for(sections_of(c("footer", "intro", "figure-1"), c(4, 16, 8)))
  five <- dplyr::filter(seen, number == 5)
  expect_identical(as.character(five$section),
                   c("intro", "figure-1", "figure-2", "figure-3", "footer"))
  expect_equal(five$share, c(1, 0.5, 0, 0, 0.25))
})

test_that("a section seen more than the one above it lifts the scrolled floor", {
  # Readers who saw Figure 3 scrolled past Figure 2, even if it did not count.
  seen <- seen_for(sections_of(names(readership$edition_sections),
                               c(16, 16, 8, 12, 4)))
  five <- dplyr::filter(seen, number == 5)
  expect_equal(five$share, c(1, 1, 0.5, 0.75, 0.25))
  expect_equal(five$scrolled, c(1, 1, 0.75, 0.75, 0.25))
})

test_that("a Signal Check with no section views is untracked, not zero", {
  seen <- seen_for(sections_of("intro", 16))
  four <- dplyr::filter(seen, number == 4)
  expect_identical(nrow(four), 5L)
  expect_false(any(four$tracked))
  expect_true(all(is.na(four$share)) && all(is.na(four$scrolled)))
})

test_that("section views after the first 14 days are left out", {
  # Signal Check #3 was sent 2026-08-10; day 14 is 2026-08-24.
  late <- sections_of("intro", 5, day = "2026-08-24", stamp = "20260810")
  seen <- seen_for(late)
  expect_false(any(seen$tracked[seen$number == 3]))
})

test_that("a section the page does not tag is ignored", {
  seen <- seen_for(sections_of(c("intro", "figure-4"), c(16, 9)))
  expect_identical(nrow(dplyr::filter(seen, number == 5)), 5L)
  expect_equal(seen$share[seen$number == 5 & seen$section == "intro"], 1)
})

test_that("a print is no section", {
  reading <- dplyr::bind_rows(
    sections_of("intro", 16),
    sections_of(NA_character_, 3, eventname = "print")
  )
  five <- dplyr::filter(seen_for(reading), number == 5)
  expect_identical(nrow(five), 5L)
  expect_equal(five$share[five$section == "intro"], 1)
})

test_that("prints are counted in the first 14 days, zero where none", {
  reading <- dplyr::bind_rows(
    sections_of(NA_character_, 2, eventname = "print"),
    sections_of(NA_character_, 1, day = "2026-10-04", eventname = "print"),
    # Signal Check #3's day 14, past its window.
    sections_of(NA_character_, 4, day = "2026-08-24", stamp = "20260810",
                eventname = "print")
  )
  prints <- readership$edition_prints(
    reading, readership$edition_list(readership_traffic())
  )
  expect_identical(prints$number, 3:5)
  expect_equal(prints$prints, c(0, 0, 3))
})

# Dashboards and sources ----------------------------------------------------------

test_that("a dashboard's accent is the primary in its theme", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "support"))
  writeLines(c("// Forest", "/*-- scss:defaults --*/", "$primary: #115740;",
               "$info: #D9E5D3;"),
             file.path(dir, "support", "_theme.scss"))
  expect_identical(readership$dashboard_accent(c("support", "gone"), dir),
                   c("#115740", NA))
})

test_that("a window is the last 28 days through the end, then the 28 before", {
  through <- as.Date("2026-10-07")
  expect_identical(
    readership$window_of(through - c(0L, 27L, 28L, 55L, 56L), through),
    c("current", "current", "prior", "prior", NA)
  )
})

test_that("a renamed dashboard is counted under the file it became", {
  traffic <- readership_with_dashboards(
    c("task-success-monitoring", "experience-monitoring"),
    c("Task Success Monitoring Dashboard", "Experience Dashboard"),
    c("2026-08-11", "2026-11-20")
  )
  dashboards <- readership$dashboard_list(traffic)
  expect_setequal(dashboards$name, c("Sign-In Activity", "Experience"))
  expect_identical(
    dashboards$first_seen[dashboards$name == "Experience"],
    as.Date("2026-08-11")
  )
})

test_that("an aliased test copy is counted under the file it copies", {
  traffic <- readership_with_dashboards(
    c("support", "support-test"), c("Support Dashboard", "Support Test"),
    c("2026-09-04", "2026-10-09")
  )
  dashboards <- readership$dashboard_list(traffic)
  expect_setequal(dashboards$file, c("ibm-verify", "support"))
})

test_that("a dashboard takes its shown name, not its page title", {
  traffic <- readership_with_dashboards("errors", "Unusual Errors Dashboard",
                                        "2026-11-10")
  dashboards <- readership$dashboard_list(traffic)
  expect_identical(dashboards$name[dashboards$file == "errors"], "Errors")
})

test_that("a page not on the list is no dashboard", {
  traffic <- readership_with_dashboards(
    c("support", "20261123_canadalogin-btn", "north-star"),
    c("Support Dashboard", "CanadaLogin by the Numbers 2026-11-23",
      "North Star Metrics"),
    "2026-11-24"
  )
  dashboards <- readership$dashboard_list(traffic)
  expect_setequal(dashboards$file, c("ibm-verify", "support"))
})

test_that("unshown dashboards are dropped and every other page is kept", {
  rows <- readership_with_dashboards(
    c("electric-feel", "20261123_canadalogin-btn", "support-test"),
    c("Electric Feel", "CanadaLogin by the Numbers 2026-11-23",
      "Support Dashboard"),
    "2026-11-24"
  )
  kept <- readership$drop_unshown_dashboards(rows)
  expect_false(any(grepl("electric-feel|canadalogin-btn",
                         kept$pagepath_redacted)))
  expect_true(any(grepl("support-test", kept$pagepath_redacted)))
  expect_identical(nrow(kept), nrow(rows) - 2L)
})

test_that("a dashboard's accent comes from its folder's theme", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "support"))
  writeLines("$primary: #115740;", file.path(dir, "support", "_theme.scss"))
  traffic <- readership_with_dashboards("support", "Support Dashboard",
                                        "2026-09-04")
  dashboards <- readership$dashboard_list(traffic, dir)
  expect_identical(dashboards$accent[dashboards$name == "Support"], "#115740")
  expect_identical(dashboards$accent[dashboards$name == "Sign-In Activity"],
                   NA_character_)
})

test_that("sources fall into their groups", {
  expect_identical(
    readership$source_group(c("slack", "teams", "teams.public.onecdn.static.microsoft",
                              "email", "latest-link", "report_link",
                              "dashboard_link", "(direct)", "(not set)",
                              "github.com")),
    c("slack", "teams", "teams", "email", "our_links", "our_links",
      "our_links", "direct", "direct", "other")
  )
})

# Formatting ------------------------------------------------------------------

test_that("a median read reads as decimal minutes", {
  expect_identical(
    readership$fmt_read(c(0, 30, 21.2, 85, 120, Inf, NA)),
    c("0 min", "0.5 min", "0.4 min", "1.4 min", "2 min", "Over 10 min", "-")
  )
})
