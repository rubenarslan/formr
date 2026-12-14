library(testthat)

test_that("formr_render_commonmark works correctly", {
  # Test with example from documentation
  set.seed(123)  # For reproducibility with sample()
  result <- formr_render_commonmark("There are only `r sample(2:3, 1)` types of people.")
  
  # Should contain a number (2 or 3)
  expect_match(result, "There are only [23] types of people")
  
  # Test with other markdown elements
  result <- formr_render_commonmark("**Bold** and *italic*")
  expect_match(result, "<strong>Bold</strong>")
  expect_match(result, "<em>italic</em>")
})

# Regression: rforms.org/OpenCPU serves the rendered page via
# getFiles("knit.html") from the session working directory, so inside an
# OpenCPU/formr session (simulated here via the formr.in_opencpu option)
# formr_render() must emit a file literally named "knit.html" in the working
# directory. v1.1.1 moved this into tempdir() with a random name and broke
# production rendering; this guards against a recurrence.
test_that("formr_render writes knit.html to the working directory inside OpenCPU", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("withr")

  wd <- file.path(tempdir(), "formr_render_wd")
  dir.create(wd, showWarnings = FALSE)
  old <- setwd(wd)
  on.exit({ setwd(old); unlink(wd, recursive = TRUE) }, add = TRUE)

  withr::local_options(formr.in_opencpu = TRUE)
  out <- formr_render("# Hi\n\nThere are `r 1 + 1` types.")

  expect_identical(basename(out), "knit.html")
  expect_true(file.exists(file.path(wd, "knit.html")))
})

# CRAN policy: in an ordinary R session the default must NOT touch the
# working directory -- rendering goes through tempdir() instead.
test_that("formr_render stays out of the working directory outside OpenCPU", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("withr")

  wd <- file.path(tempdir(), "formr_render_local_wd")
  dir.create(wd, showWarnings = FALSE)
  old <- setwd(wd)
  on.exit({ setwd(old); unlink(wd, recursive = TRUE) }, add = TRUE)

  withr::local_options(formr.in_opencpu = FALSE)
  out <- formr_render("# Hi\n\nThere are `r 1 + 1` types.")

  expect_identical(basename(out), "knit.html")
  expect_identical(normalizePath(dirname(out)), normalizePath(tempdir()))
  expect_false(file.exists(file.path(wd, "knit.html")))
  expect_false(file.exists(file.path(wd, "knit.Rmd")))
})

test_that("formr_render honours an explicit dir argument", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("withr")

  out_dir <- file.path(tempdir(), "formr_render_explicit_dir")
  dir.create(out_dir, showWarnings = FALSE)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  withr::local_options(formr.in_opencpu = FALSE)
  out <- formr_render("Hi", dir = out_dir)

  expect_identical(normalizePath(dirname(out)), normalizePath(out_dir))
  expect_true(file.exists(file.path(out_dir, "knit.html")))
})

test_that("in_opencpu() detects the rforms.org per-request environment", {
  skip_if_not_installed("withr")
  skip_if("opencpu" %in% loadedNamespaces())

  # the option override wins in both directions
  withr::with_options(list(formr.in_opencpu = TRUE),
                      expect_true(formr:::in_opencpu()))
  withr::with_options(list(formr.in_opencpu = FALSE),
                      expect_false(formr:::in_opencpu()))

  # outside a formr session nothing is populated
  expect_false(formr:::in_opencpu())

  # rforms.org fills .formr before user code runs
  .formr$host <- "https://api.rforms.org"
  on.exit(.formr$host <- NULL, add = TRUE)
  expect_true(formr:::in_opencpu())
})

test_that("paste.knit_asis works correctly", {
  # Test with example from documentation
  result <- paste.knit_asis("# Headline 1", "## Headline 2")
  
  # Check class
  expect_s3_class(result, "knit_asis")
  
  # Check content
  expect_equal(as.character(result), "# Headline 1\n\n\n## Headline 2")
}) 
# With self_contained = FALSE, long base64 data URIs (formr's figures,
# knitr::image_uri) are hidden from pandoc, which parses them slowly, and
# from rmarkdown's URLdecode of each <img src>, and put back afterwards. The
# HTML has to be exactly what pandoc makes of the data URIs themselves.
data_uri_test_payload <- function(n, from) {
  bytes <- as.raw(rep_len(c(from, rev(from)), n))
  gsub("[[:space:]]", "", jsonlite::base64_enc(bytes))
}

data_uri_test_doc <- function() {
  payloads <- c(data_uri_test_payload(6000, 0:255),
                data_uri_test_payload(3000, 10:200))
  # @1@ and @2@: placeholders that base64 can't contain
  md <- c(
    "Text before ![a plot](data:image/png;base64,@1@) and after it, long enough for pandoc to wrap the line.",
    "",
    "<img src=\"data:image/png;base64,@1@\" width=\"50%\" />",
    "",
    "| a | b |", "|---|---|", "| ![](data:image/svg+xml;base64,@2@) | x |",
    "",
    "A bare data:image/png;base64,@2@ in text, `data:image/png;base64,@2@` in code.",
    "",
    "```{=html}",
    "<div style=\"background: url(data:image/gif;base64,@2@)\"></div>",
    "```",
    "",
    "Grüße ![](data:image/png;base64,iVBORw0KGgo=)")
  md <- gsub("@1@", payloads[1], md, fixed = TRUE)
  md <- gsub("@2@", payloads[2], md, fixed = TRUE)
  list(text = paste(md, collapse = "\n"), payloads = payloads)
}

render_data_uri_test_doc <- function(text, hide) {
  dir <- tempfile("formr_data_uris")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  withr::local_options(formr.hide_data_uris_from_pandoc = hide)
  pandoc_input <- NULL
  format <- markdown_hard_line_breaks(self_contained = FALSE,
    fragment.only = TRUE, section_divs = FALSE, keep_md = TRUE)
  format$pandoc$convert_fun <- function(input, ...) {
    pandoc_input <<- read_bytes(input)
    rmarkdown::pandoc_convert(input, ...)
  }
  input <- file.path(dir, "knit.Rmd")
  writeLines(text, input, useBytes = TRUE)
  output <- rmarkdown::render(input, output_format = format, quiet = TRUE)
  list(html = read_bytes(output), pandoc_input = pandoc_input,
       md = read_bytes(file.path(dir, "knit.md")))
}

test_that("pandoc doesn't see long data URIs and the HTML is the same", {
  skip_if_not(rmarkdown::pandoc_available())
  skip_if_not_installed("withr")
  skip_if_not("convert_fun" %in% names(formals(rmarkdown::pandoc_options)))

  doc <- data_uri_test_doc()
  shown <- render_data_uri_test_doc(doc$text, hide = FALSE)
  hidden <- render_data_uri_test_doc(doc$text, hide = TRUE)

  expect_identical(hidden$html, shown$html)
  expect_identical(hidden$md, shown$md)
  for (payload in doc$payloads) {
    expect_true(grepl(payload, shown$pandoc_input, fixed = TRUE))
    expect_false(grepl(payload, hidden$pandoc_input, fixed = TRUE))
    expect_true(grepl(payload, hidden$html, fixed = TRUE))
  }
  expect_true(grepl("base64,iVBORw0KGgo=", hidden$pandoc_input, fixed = TRUE))
  expect_false(grepl("formrdatauri", hidden$html, fixed = TRUE))
})

test_that("formr_inline_render keeps knitted figures as data URIs", {
  skip_if_not(rmarkdown::pandoc_available())
  skip_if_not(capabilities("png"))

  dir <- tempfile("formr_data_uri_figure")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  html <- formr_inline_render(paste(
    "```{r, echo = FALSE}",
    "knitr::opts_knit$set(upload.fun = knitr::image_uri)",
    "plot(1:10)",
    "```", sep = "\n"), self_contained = FALSE, dir = dir, quiet = TRUE)

  # perl: R-devel's TRE refuses a repetition count above 255
  expect_match(html, "<img src=\"data:image/png;base64,[A-Za-z0-9+/]{1000,}",
               perl = TRUE)
  expect_false(grepl("formrdatauri", html, fixed = TRUE))
})
