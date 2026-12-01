#' A dashboard's lifecycle, set by the `lifecycle` param in its YAML header.
#' Each value implies who the page is for:
#'
#'   alpha        its author only, a work in progress
#'   beta         the EDCP Data and Research team, while it is tested
#'   internal     Enterprise Digital Credentials
#'   external     readers outside EDCP
#'   unmonitored  EDCP, updating with no one checking
#'   retired      no one: off the schedule, refreshed only on request
#'
#' The lifecycle sets the page strip under the navbar, the figure watermark,
#' and a field in the preflight status file that publishing reads to choose
#' Slack channels.

# label: lead word on the strip and in the watermark, NA for none.
# text: what the strip says after the data-through phrase.
lifecycles <- list(
  alpha = list(
    label = "Alpha",
    text = "Work in progress, not yet ready for review. Its numbers may be wrong."
  ),
  beta = list(
    label = "Beta",
    text = paste(
      "For the EDCP Data and Research team only. Still in testing, so the",
      "numbers and layout may change."
    )
  ),
  internal = list(
    label = NA_character_,
    text = "Internal to Enterprise Digital Credentials, not for public consumption."
  ),
  external = list(label = NA_character_, text = ""),
  unmonitored = list(
    label = "Unmonitored",
    text = paste(
      "Internal to EDCP. Not reviewed right now. Ask the Data and Research",
      "team before quoting the numbers."
    )
  ),
  retired = list(
    label = "Retired",
    text = paste(
      "This dashboard is retired and no longer updated on a schedule. It may",
      "still be refreshed on request: contact the Data and Research team."
    )
  )
)

# Returns the lifecycle unchanged, or stops the render: a typo that fell back
# to internal would drop the caveat it was meant to show.
check_lifecycle <- function(lifecycle) {
  valid <- names(lifecycles)
  if (!is.character(lifecycle) || length(lifecycle) != 1 ||
        !lifecycle %in% valid) {
    shown <- if (is.null(lifecycle)) "nothing" else deparse(lifecycle)
    stop(
      "The `lifecycle` param must be one of ",
      paste(valid, collapse = ", "), "; got ", shown, ".",
      call. = FALSE
    )
  }
  lifecycle
}

# "Beta", or NA for a lifecycle that carries no label.
lifecycle_label <- function(lifecycle) {
  lifecycles[[check_lifecycle(lifecycle)]]$label
}

# Appends the page strip to the page header file, after the preflight banner.
# `data_through` is the dashboard's own phrase, such as "Data through
# November 22, 2026", without a closing full stop.
write_page_strip <- function(lifecycle, data_through,
                             path = "page-header.html") {
  spec <- lifecycles[[check_lifecycle(lifecycle)]]

  parts <- c(
    # A badge; the full stop is for screen readers, which read it as a sentence.
    if (!is.na(spec$label)) {
      glue::glue('<span class="page-strip-label">{spec$label}',
                 '<span class="visually-hidden">.</span></span>')
    },
    glue::glue("<strong>{htmltools::htmlEscape(data_through)}.</strong>"),
    if (nzchar(spec$text)) spec$text
  )

  cat(
    c(
      glue::glue('<div class="page-strip page-strip-{lifecycle}">'),
      paste0("  <p>", paste(parts, collapse = " "), "</p>"),
      "</div>"
    ),
    file = path, sep = "\n", append = TRUE
  )

  invisible(path)
}
