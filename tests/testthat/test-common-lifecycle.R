strip_html <- function(lifecycle, data_through = "Data through November 22, 2026") {
  path <- withr::local_tempfile(fileext = ".html", .local_envir = parent.frame())
  write_page_strip(lifecycle, data_through, path)
  paste(readLines(path), collapse = "\n")
}

# Validation ------------------------------------------------------------------

test_that("every lifecycle is accepted", {
  for (lifecycle in c("alpha", "beta", "internal", "external", "unmonitored",
                      "retired")) {
    expect_identical(check_lifecycle(lifecycle), lifecycle)
  }
})

test_that("an unknown lifecycle stops with the valid values", {
  expect_error(check_lifecycle("unmonitered"),
               "alpha, beta, internal, external, unmonitored, retired")
})

test_that("a missing lifecycle stops", {
  expect_error(check_lifecycle(NULL), "got nothing")
})

test_that("a lifecycle must be a single string", {
  expect_error(check_lifecycle(c("beta", "internal")), "must be one of")
  expect_error(check_lifecycle(1), "must be one of")
})

# Page strip ------------------------------------------------------------------

test_that("the internal strip is the date and the internal sentence", {
  expect_identical(
    strip_html("internal"),
    paste(
      '<div class="page-strip page-strip-internal">',
      paste("  <p><strong>Data through November 22, 2026.</strong> Internal to",
            "Enterprise Digital Credentials, not for public consumption.</p>"),
      "</div>",
      sep = "\n"
    )
  )
})

test_that("the external strip is the date only", {
  expect_match(strip_html("external"),
               "<p><strong>Data through November 22, 2026.</strong></p>",
               fixed = TRUE)
})

test_that("a labelled lifecycle leads with its label as a badge", {
  for (label in c("Alpha", "Beta", "Unmonitored", "Retired")) {
    expect_match(
      strip_html(tolower(label)),
      paste0('<p><span class="page-strip-label">', label,
             '<span class="visually-hidden">.</span></span> <strong>Data'),
      fixed = TRUE
    )
  }
})

test_that("internal and external carry no badge", {
  expect_no_match(strip_html("internal"), "page-strip-label", fixed = TRUE)
  expect_no_match(strip_html("external"), "page-strip-label", fixed = TRUE)
})

test_that("the beta strip names the Data and Research team", {
  expect_match(strip_html("beta"),
               "For the EDCP Data and Research team only.",
               fixed = TRUE)
})

test_that("the unmonitored strip says it is internal and unreviewed", {
  html <- strip_html("unmonitored")
  expect_match(html, "Internal to EDCP. Not reviewed right now", fixed = TRUE)
  expect_match(html, "before quoting the numbers", fixed = TRUE)
})

test_that("the retired strip offers a refresh on request", {
  html <- strip_html("retired")
  expect_match(html, "no longer updated on a schedule", fixed = TRUE)
  expect_match(html, "refreshed on request", fixed = TRUE)
  expect_no_match(html, "Internal to", fixed = TRUE)
})

test_that("the strip carries a class for its lifecycle", {
  expect_match(strip_html("unmonitored"),
               'class="page-strip page-strip-unmonitored"', fixed = TRUE)
})

test_that("the strip escapes HTML in the data-through phrase", {
  html <- strip_html("internal", "Data through <today> & more")
  expect_match(html, "Data through &lt;today&gt; &amp; more.", fixed = TRUE)
})

test_that("the strip appends after the preflight banner", {
  path <- withr::local_tempfile(fileext = ".html")
  writeLines('<div class="preflight-banner"></div>', path)
  write_page_strip("internal", "Data through November 22, 2026", path)
  lines <- readLines(path)
  expect_identical(lines[1], '<div class="preflight-banner"></div>')
  expect_match(lines[2], "page-strip", fixed = TRUE)
})

test_that("the strip refuses an unknown lifecycle", {
  path <- withr::local_tempfile(fileext = ".html")
  expect_error(write_page_strip("gamma", "Data through today", path),
               "must be one of")
})

# Watermark -------------------------------------------------------------------

test_that("the watermark names a labelled lifecycle in brackets", {
  expect_identical(
    watermark_label("beta", "CanadaLogin Errors", "November 22, 2026"),
    "CanadaLogin Errors (Beta) // Data through November 22, 2026"
  )
  expect_identical(
    watermark_label("unmonitored", "CanadaLogin Support", "November 22, 2026"),
    "CanadaLogin Support (Unmonitored) // Data through November 22, 2026"
  )
})

test_that("the watermark is unchanged for internal and external", {
  for (lifecycle in c("internal", "external")) {
    expect_identical(
      watermark_label(lifecycle, "CanadaLogin Errors", "November 22, 2026"),
      "CanadaLogin Errors // Data through November 22, 2026"
    )
  }
})
