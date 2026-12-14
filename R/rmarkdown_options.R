.datatable.aware = TRUE

#' HTML output format with your own pandoc markdown extensions
#'
#' Custom rmarkdown input format options based on the standard [rmarkdown::html_document()], but with options that you can specify. Find the format options here in the pandoc documentation: <https://pandoc.org/MANUAL.html#pandocs-markdown>.
#' Pandoc's enhanced version of markdown includes syntax for footnotes, tables, flexible ordered lists, definition lists, fenced code blocks, superscript, subscript, strikeout, title blocks, automatic tables of contents, embedded LaTeX math, citations, and markdown inside HTML block elements or spoken in options: +escaped_line_breaks, +header_attributes, +yaml_metadata_block, +auto_identifiers, +implicit_header_references, +blank_before_blockquote, +fenced_code_blocks, +fenced_code_attributes, +line_blocks, +definition_lists, +startnum, +fancy_lists, +pipe_tables, +pandoc_title_block, +intraword_underscores, +strikeout, +superscript, +subscript, +tex_math_dollars, +raw_html, +markdown_in_html_blocks, +implicit_figures, +footnotes, +inline_notes, +citations.
#' The current default rmarkdown additions to Pandoc's enhanced markdown are: +autolink_bare_uris, +ascii_identifiers, +tex_math_single_backslash, -implicit_figures. 
#' Errors in R chunks are shown in the output instead of stopping the
#' rendering, unless `break_on_error = TRUE`.
#'
#' With `self_contained = FALSE`, pandoc doesn't see base64 data URIs of 1000
#' characters or more, such as figures knitted with
#' `knitr::opts_knit$set(upload.fun = knitr::image_uri)`: it gets a short
#' stand-in for each, and the data URIs replace them in the rendered HTML,
#' which is the same as before. pandoc and rmarkdown took seconds for each
#' such figure. `options(formr.hide_data_uris_from_pandoc = FALSE)` renders
#' without the stand-ins.
#'
#' @param add_to_format add these arguments to the default specification
#' @param fragment.only whether to get only a html fragment
#' @param section_divs whether to disable --section-divs (headings generate section including everything up to the next same-or-higher-level heading)
#' @param break_on_error should an error in the R code execution interrupt the rendering or should rendering continue, defaults to FALSE
#' @param ... all other arguments passed to [rmarkdown::html_document()]
#'
#' @return An rmarkdown `output_format` object (from [rmarkdown::html_document()]/`html_fragment()`) with customised pandoc/knitr options.
#' @export

markdown_custom_options = function(add_to_format = c("+autolink_bare_uris", 
  "+ascii_identifiers", "+tex_math_single_backslash", "-implicit_figures"), 
  fragment.only = FALSE, section_divs = TRUE, break_on_error = FALSE, 
  ...) {
  if (fragment.only) {
    output = rmarkdown::html_fragment(...)
  } else {
    output = rmarkdown::html_document(...)
  }
  
  # always show errors inline, try to finish
  output$knitr$opts_chunk$error = !break_on_error
  
  if (stringr::str_sub(output$pandoc$from, 1, 8) == "markdown") {
    output$pandoc$from = paste0("markdown", paste(add_to_format, 
      collapse = ""))
  }
  if (!section_divs) {
    output$pandoc$to = "html5"
    output$pandoc$args = setdiff(output$pandoc$args, "--section-divs")
  }

  self_contained = list(...)[["self_contained"]]
  if (length(self_contained) == 1 && identical(as.logical(self_contained), FALSE)) {
    output = hide_data_uris_from_pandoc(output)
  }

  output
}

# Long base64 data URIs cost a render seconds: pandoc 3.1 parses them at
# 5-7 ms per KB, and rmarkdown up to 2.32 runs every <img src> of a
# self_contained = FALSE render through utils::URLdecode, whose time grows
# with the square of the length in R up to 4.5 (rstudio/rmarkdown#2651).
# formr renders labels and feedback that way, every figure a data URI
# (knitr::image_uri), so a page with two plots spent seconds, with R's
# URLdecode up to 20 s per figure, on strings no step needs to read.
# So pandoc gets a short stand-in for each long payload, and the payloads go
# back into the HTML once rmarkdown's own post-processing is done, and into
# the Markdown file, which rmarkdown keeps with keep_md. A stand-in is
# longer than pandoc's 72 columns, as each payload it stands for is, so pandoc
# breaks lines and sizes pipe tables as it would have.
# options(formr.hide_data_uris_from_pandoc = FALSE), also from a chunk of
# the document itself, renders without it.
hide_data_uris_from_pandoc = function(output) {
  base_pre_processor = output$pre_processor
  base_post_processor = output$post_processor
  hidden = NULL

  output$pre_processor = function(metadata, input_file, runtime, knit_meta,
                                  files_dir, output_dir) {
    args = NULL
    if (is.function(base_pre_processor)) {
      args = base_pre_processor(metadata, input_file, runtime, knit_meta,
                                files_dir, output_dir)
    }
    hidden <<- NULL
    if (isTRUE(getOption("formr.hide_data_uris_from_pandoc", TRUE))) {
      hidden <<- data_uris_hide(input_file)
    }
    args
  }

  output$post_processor = function(metadata, input_file, output_file, clean,
                                   verbose) {
    if (is.function(base_post_processor)) {
      output_file = base_post_processor(metadata, input_file, output_file,
                                        clean, verbose)
    }
    if (!is.null(hidden)) {
      data_uris_restore(output_file, hidden)
      write_bytes(input_file, hidden$original)
      hidden <<- NULL
    }
    output_file
  }
  output
}

# The base64 payload of a data URI, 1000 characters or longer.
data_uri_payload_pattern = paste0(
  "data:[A-Za-z0-9!#$&^_.+-]+/[A-Za-z0-9!#$&^_.+-]+",
  "(?:;[A-Za-z0-9!#$&^_.+=-]+)*;base64,\\K[A-Za-z0-9+/]{1000,}={0,2}")

# Replaces each long data URI payload in `path` by a stand-in. Returns NULL
# if there is none, else what data_uris_restore() needs. A stand-in is the
# file's MD5 (which the file can't contain), the payload's number and the MD5
# again, in lower case letters and digits, so pandoc passes it on unchanged.
data_uris_hide = function(path) {
  original = read_bytes(path)
  matches = gregexpr(data_uri_payload_pattern, original, perl = TRUE,
                     useBytes = TRUE)
  if (matches[[1]][1] == -1) {
    return(NULL)
  }
  payloads = regmatches(original, matches)[[1]]
  key = unname(tools::md5sum(path))
  hidden_text = original
  regmatches(hidden_text, matches) = list(
    paste0("formrdatauri", key, sprintf("%06d", seq_along(payloads)), key))
  write_bytes(path, hidden_text)
  list(original = original, payloads = payloads,
       stand_in = paste0("formrdatauri", key, "([0-9]{6})", key))
}

# Puts the payloads back in place of their stand-ins in `path`.
data_uris_restore = function(path, hidden) {
  text = read_bytes(path)
  matches = gregexpr(hidden$stand_in, text, perl = TRUE, useBytes = TRUE)
  if (matches[[1]][1] == -1) {
    return(invisible(path))
  }
  number = as.integer(sub(hidden$stand_in, "\\1",
                          regmatches(text, matches)[[1]], perl = TRUE,
                          useBytes = TRUE))
  regmatches(text, matches) = list(hidden$payloads[number])
  write_bytes(path, text)
  invisible(path)
}

read_bytes = function(path) {
  size = file.info(path)$size
  if (is.na(size) || size == 0) {
    return("")
  }
  rawToChar(readBin(path, "raw", size))
}

write_bytes = function(path, text) {
  writeBin(charToRaw(text), path)
}



#' HTML output format for GitHub-flavoured markdown
#'
#'
#' Custom template with github-flavoured markdown based on the standard [rmarkdown::html_document()]. Adds +pipe_tables, +raw_html, +tex_math_single_backslash, +fenced_code_blocks, +auto_identifiers, +ascii_identifiers, +backtick_code_blocks, +autolink_bare_uris, +intraword_underscores, +strikeout, +hard_line_breaks over markdown_strict. A number of pandoc features are disabled (see [markdown_custom_options()]), but +yaml_metadata_block is re-enabled, so that it is possible to specify this output function using YAML.
#' 
#' @param fragment.only whether to get only a html fragment
#' @param break_on_error should an error in the R code execution interrupt the rendering or should rendering continue, defaults to FALSE
#' @param ... all other arguments passed to [rmarkdown::html_document()]
#'
#' @return An rmarkdown `output_format` object configured for GitHub-flavoured markdown.
#' @export

markdown_github = function(fragment.only = FALSE, break_on_error = FALSE, 
  ...) {
  if (fragment.only) {
    output = rmarkdown::html_fragment(...)
  } else {
    output = rmarkdown::html_document(...)
  }
  
  output$knitr$opts_chunk$error = !break_on_error
  
  if (stringr::str_sub(output$pandoc$from, 1, 8) == "markdown") {
    output$pandoc$from = "markdown_github+yaml_metadata_block"
  }
  output
}


#' HTML output format in which every line break is kept
#'
#'
#' Custom rmarkdown template based on the standard [rmarkdown::html_document()], but with hard line breaks. Will add the pandoc '+hard_line_breaks' argument if the origin format is markdown.
#' Uses the extensions of [markdown_custom_options()]; formr renders
#' participant-facing R Markdown with it.
#'
#' @param ... all other arguments passed to [rmarkdown::html_document()]
#' 
#' @return An rmarkdown `output_format` object with hard line breaks enabled.
#' @export

markdown_hard_line_breaks = function(...) {
  markdown_custom_options(add_to_format = c("+autolink_bare_uris", 
    "+ascii_identifiers", "+tex_math_single_backslash", "-implicit_figures", 
    "+hard_line_breaks"), ...)
}

#' Render R Markdown text and return the output as a string
#'
#'
#' Writes `text` to a temporary `.Rmd` file, renders it with
#' [rmarkdown::render()] and returns the contents of the rendered file.
#' Without an `output_format` (here or in the text's YAML header) that is a
#' complete HTML document.
#'
#' @param text that will be written to a tmp file and used as the input argument
#' @param ... all other arguments passed to [rmarkdown::render()]
#' 
#' @return A length-1 character string with the contents of the rendered
#'   file (by default HTML).
#' @export

render_text = function(text, ...) {
  fileName = rmarkdown::render(input = write_to_file(text, 
    ext = ".Rmd"), ...)
  readChar(fileName, file.info(fileName)$size)
}


#' Render R Markdown text to an HTML fragment for formr
#'
#'
#' Knits and renders `text` with [markdown_hard_line_breaks()] to an HTML
#' fragment (no `<html>` or `<head>`, no section divs) and returns it as a
#' string. formr uses it for dynamic text inserted into its own pages, such
#' as item labels and email bodies.
#'
#' @param text that will be written to a tmp file and used as the input argument
#' @param self_contained passed to \link{markdown_custom_options}
#' @param dir directory in which the intermediate `knit.Rmd` and the rendered
#'   `knit.html` are written. Defaults to the working directory inside an
#'   OpenCPU/formr session and to [tempdir()] in ordinary R sessions; see
#'   [formr_render()] for details.
#' @param ... all other arguments passed to [rmarkdown::render()]
#'
#' @return A length-1 character string of rendered inline HTML.
#' @export

formr_inline_render = function(text, self_contained = TRUE, dir = NULL, ...) {
  fileName = rmarkdown::render(input = write_to_file(text,
    name = "knit", ext = ".Rmd", dir = dir), output_format = formr::markdown_hard_line_breaks(self_contained = self_contained,
    fragment.only = TRUE, section_divs = FALSE), ...)
  readChar(fileName, file.info(fileName)$size)
}

#' Knit R Markdown text to Markdown
#'
#'
#' Runs the R chunks and inline R code in `text` with [knitr::knit()] and
#' returns the resulting Markdown, without converting it to HTML.
#'
#' @param text rmarkdown that will be knit
#' 
#' @return A length-1 character string of knitted markdown.
#' @export

formr_knit = function(text) {
   knitr::knit(text = text, quiet = TRUE, encoding = "utf-8")
}

#' Knit R Markdown text and render it to HTML with CommonMark
#'
#'
#' Runs the R code in `text` with [knitr::knit()] and converts the result
#' to HTML with [commonmark::markdown_html()] (hard line breaks, autolinks,
#' strikethrough, tables and smart punctuation) instead of pandoc.
#'
#' @param text that will be passed to knitr
#' 
#' @return A length-1 character string of HTML rendered from CommonMark.
#' @export
#' @examples 
#' formr_render_commonmark("There are only `r sample(2:3, 1)` types of people.")

formr_render_commonmark = function(text) {
	rlang::check_installed("commonmark",
		reason = "to render CommonMark markdown in formr_render_commonmark().")
	commonmark::markdown_html(text =
															knitr::knit(text = text, 
																					quiet = TRUE, 
																					encoding = "utf-8"), 
														hardbreaks = TRUE, 
														extensions = c("autolink", "strikethrough",
																					 "table"),
														smart = TRUE)
}

#' Render R Markdown text to an HTML file for formr
#'
#'
#' Writes `text` to `knit.Rmd` in `dir`, renders it with
#' [markdown_hard_line_breaks()] to a complete HTML page and returns the path
#' of that page. formr uses it to show feedback pages in an iframe.
#'
#' @param text that will be written to a tmp file and used as the input argument
#' @param self_contained passed to \link{markdown_custom_options}
#' @param dir directory in which the intermediate `knit.Rmd` and the rendered
#'   `knit.html` are written. Defaults to the working directory when the code
#'   runs inside an OpenCPU/formr session (there, the working directory is the
#'   ephemeral per-request session directory from which rforms.org retrieves
#'   the rendered page via `getFiles("knit.html")`) and to [tempdir()] in
#'   ordinary R sessions, so the package never writes into your working
#'   directory unless you ask it to. Set
#'   `options(formr.in_opencpu = TRUE/FALSE)` to force either default.
#' @param ... all other arguments passed to [rmarkdown::render()]
#'
#' @return A length-1 character string: the path to the rendered HTML file.
#' @export

formr_render = function(text, self_contained = FALSE, dir = NULL, ...) {
  fileName = rmarkdown::render(input = write_to_file(text,
    name = "knit", ext = ".Rmd", dir = dir), output_format = formr::markdown_hard_line_breaks(self_contained = self_contained,
    fragment.only = FALSE), clean = TRUE, quiet = TRUE, ...)
  fileName
}


# Are we evaluating inside an OpenCPU request (i.e. on rforms.org)?
#
# Two signals, either suffices:
# * The opencpu package evaluates every request in-process (forked children
#   inherit loaded namespaces), so its namespace is loaded whenever code runs
#   on an OpenCPU server -- but never in an ordinary user session.
# * rforms.org populates the per-request `.formr` environment before user
#   code runs, so any of its fields being set marks a formr study session.
# `options(formr.in_opencpu = TRUE/FALSE)` overrides the detection.
in_opencpu <- function() {
  override <- getOption("formr.in_opencpu")
  if (!is.null(override)) {
    return(isTRUE(override))
  }
  if ("opencpu" %in% loadedNamespaces()) {
    return(TRUE)
  }
  !is.null(.formr$host) || !is.null(.formr$run_name) ||
    !is.null(.formr$access_token) || !is.null(.formr$last_action_time)
}

# Default directory for the named knit artifacts (knit.Rmd/knit.html).
knit_dir <- function() {
  if (in_opencpu()) getwd() else tempdir()
}

write_to_file <- function(..., name = NULL, ext = ".Rmd", dir = NULL) {
  if (is.null(name)) {
    filename <- paste0(tempfile(), ext)
  } else {
    # Named writes (formr_render()/formr_inline_render() pass name = "knit")
    # must land in the OpenCPU session working directory when running on
    # rforms.org: the server serves the rendered page via getFiles("knit.html"),
    # and routing this through tempdir() (v1.1.1) broke that lookup in
    # production -- see issue #45's follow-up. In ordinary user sessions that
    # same write would violate CRAN policy, so knit_dir() picks getwd() only
    # inside OpenCPU (see in_opencpu()) and tempdir() everywhere else.
    if (is.null(dir)) {
      dir <- knit_dir()
    }
    filename = file.path(dir, paste0(name, ext))
  }
  mytext <- eval(...)
  write(mytext, filename)
  return(filename)
}

#' knit prefixed
#'
#'
#' Knit using knitr, but prefix file name to figure and cache folder (to knit in parallel on e.g. a cluster)
#'
#' @param input input document
#' @param ... all arguments passed to [knitr::knit()]
#' 
#' @return A length-1 character string of knitted output, with figure/cache paths prefixed by the input file name.
#' @export
#' @import knitr
#' 
knit_prefixed = function(input, ...) {
  prefix = tools::file_path_sans_ext(basename(input))
  opts_chunk$set(fig.path = paste0(prefix, "/figure/"), cache.path = paste0(prefix, 
    "/cache/"))
  knit(input, ...)
}

#' word_document from rmarkdown, but has an added option not to break on error
#'
#'
#' Exactly like [rmarkdown::word_document()], but with one added argument
#' 
#' @param ... all other arguments passed to [rmarkdown::word_document()]
#' @param break_on_error should an error in the R code execution interrupt the rendering or should rendering continue, defaults to FALSE
#'
#' @return An rmarkdown `output_format` object like [rmarkdown::word_document()], with an added option not to break on error.
#' @export

word_document = function(..., break_on_error = FALSE) {
  output = rmarkdown::word_document(...)
  output$knitr$opts_chunk$error = !break_on_error
  output
}

#' knit_child as is
#' 
#' This slightly modifies the [knitr::knit_child()] function to have different defaults.
#' - the environment defaults to the calling environment.
#' - the output receives the class knit_asis, so that the output will be rendered "as is" by knitr when calling inside a chunk (no need to set results='asis' as a chunk option).
#' - defaults to quiet = TRUE
#' 
#' Why default to the calling environment? Typically this function defaults to the global environment. This makes sense if you want to use knit_children in the same context as the rest of the document.
#' However, you may also want to use knit_children inside functions to e.g. summarise a regression using a set of commands (e.g. plot some diagnostic graphs and a summary for a regression nicely formatted).
#' 
#' Some caveats:
#' - the function has to return to the top-level. There's no way to [cat()] this from loops or an if-condition without without setting results='asis'. You can however concatenate these objects with [paste.knit_asis()]
#'
#' 
#' @param input if you specify a file path here, it will be read in before being passed to knitr (to avoid a working directory mess)
#' @param text passed to [knitr::knit_child()]
#' @param ... passed to [knitr::knit_child()]
#' @param quiet passed to [knitr::knit_child()]
#' @param options defaults to NULL.
#' @param envir passed to [knitr::knit_child()]
#'
#' @return A length-1 character string of class `knit_asis` (the knitted child document).
#' @export
#' @examples
#' \dontrun{
#' # Not run: requires a knitr session and an external child .Rmd document.
#' # an example of a wrapper function that calls asis_knit_child with an argument
#' # ensures distinct paths for cache and figures, so that these calls can be looped in parallel
#' regression_summary = function(model) {
#'    child_hash = digest::digest(model)
#'    options = list(
#'        fig.path = paste0(knitr::opts_chunk$get("fig.path"), child_hash, "-"), 
#'        cache.path = paste0(knitr::opts_chunk$get("cache.path"), child_hash, "-"))
#'    asis_knit_child("_regression_summary.Rmd", options = options)
#' }
#' }
asis_knit_child = function(input = NULL, text = NULL, ..., quiet = TRUE, options = NULL, envir = parent.frame()) {
	stopifnot( xor(is.null(text), is.null(input)))
	if (!is.null(input)) {
		text = paste0(readLines(input), collapse = "\n")
	}
	if (interactive()) {
		if (!is.null(options)) {
			warning("options ignored in interactive mode")
		}
		output = knitr::knit(text = text, ..., quiet = quiet, envir = envir)
	} else {
		output = knitr::knit_child(text = text, ..., quiet = quiet, options = options, envir = envir)
	}
	knitr::asis_output(output)
}


#' paste.knit_asis
#' 
#' Helper function for knit_asis objects, useful when e.g. [asis_knit_child()] was used in a loop.
#'
#' Works like [paste()] with both the sep and the collapse argument set to two empty lines
#' 
#' @param ... passed to [paste()]
#' @param sep defaults to two empty lines, passed to [paste()]
#' @param collapse defaults to two empty lines, passed to [paste()]
#'
#' @return A length-1 character string of class `knit_asis` (the inputs concatenated).
#' @export
#' @examples
#' paste.knit_asis("# Headline 1", "## Headline 2")
paste.knit_asis = function(..., sep = "\n\n\n", collapse = "\n\n\n") {
	knitr::asis_output(paste(..., sep = sep, collapse = collapse))
}

#' Print new lines in knit_asis outputs
#' 
#' @param x the knit_asis object
#' @param ... ignored
#' 
#' @return Invisibly `NULL`; called for its side effect of printing the `knit_asis` content.
#' @export
print.knit_asis = function(x, ...) {
	cat(x, sep = '\n')
}
