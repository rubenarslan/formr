library(testthat)
library(formr)

# formr_api_fetch_results defaults run_name to .formr$run_name and errors
# if neither the argument nor the env field carries a usable value. The
# happy-path (env value flows into the API request) is exercised here via
# a stub; the full HTTP round-trip is covered by test-api_integration.R.

clear_formr_run_name <- function() {
	if (exists("run_name", envir = .formr)) {
		rm("run_name", envir = .formr)
	}
}

test_that("formr_api_fetch_results errors when run_name is unavailable", {
	clear_formr_run_name()
	expect_error(formr_api_fetch_results(), "run_name is required")
	expect_error(formr_api_fetch_results(run_name = NULL), "run_name is required")
	expect_error(formr_api_fetch_results(run_name = ""), "run_name is required")
})

test_that("formr_api_fetch_results picks up .formr$run_name when set", {
	skip_if_not_installed("mockery")

	clear_formr_run_name()
	on.exit(clear_formr_run_name(), add = TRUE)
	assign("run_name", "scoped-run", envir = .formr)

	captured <- NULL
	mockery::stub(formr_api_fetch_results, "formr_api_request", function(endpoint, ...) {
		captured <<- endpoint
		list()
	})

	formr_api_fetch_results()
	expect_match(captured, "runs/scoped-run/results", fixed = TRUE)
})

# Regression: a `calculate` item can legitimately store strings (e.g. a CSV
# blob read from a file that merely starts with a number). formr_api_recognise
# used to force every "numeric" item through as.numeric(), silently turning
# such columns into all-NA. See https://github.com/rubenarslan/formr/issues/45
test_that("formr_api_recognise keeps string-valued calculate items intact", {
	item_list <- dplyr::tibble(
		name = "mycalc", type = "calculate",
		label = "External CSV blob", choices = list(NULL)
	)
	df <- dplyr::tibble(
		session = c("a", "b"),
		mycalc = c("6136,63,50,woman,man,friendship", "1234,99,40,man,woman,romance")
	)

	out <- formr_api_recognise(item_list, df)

	expect_type(out$mycalc, "character")
	expect_identical(as.vector(out$mycalc), df$mycalc)
	expect_false(any(is.na(out$mycalc)))
})

test_that("formr_api_recognise keeps calculate items as strings even when numeric-looking", {
	item_list <- dplyr::tibble(
		name = "mycalc", type = "calculate",
		label = "A number-like blob", choices = list(NULL)
	)
	df <- dplyr::tibble(session = c("a", "b", "c"), mycalc = c("3.5", "7", "12"))

	out <- formr_api_recognise(item_list, df)

	# calculate is NEVER coerced to numeric, even when every value looks numeric
	expect_type(out$mycalc, "character")
	expect_identical(as.vector(out$mycalc), c("3.5", "7", "12"))
})

test_that("formr_api_recognise leaves number/range items numeric", {
	item_list <- dplyr::tibble(
		name = c("age", "slider"), type = c("number", "range"),
		label = c("Age", "Slider"), choices = list(NULL, NULL)
	)
	df <- dplyr::tibble(session = c("a", "b"), age = c("25", "40"), slider = c("1", "7"))

	out <- formr_api_recognise(item_list, df)

	expect_type(out$age, "double")
	expect_type(out$slider, "double")
	expect_equal(as.vector(out$age), c(25, 40))
})

# PHP's json_encode() writes choices named 0, 1, 2, ... as an array, so they
# arrive without names.
stress_items <- function(choices) {
	items <- sprintf('{"type": "mc", "name": "%s", "label": "%s", "choices": %s}',
		c("stress1", "stress2R", "stress3"), c("Tense", "Calm", "Nervous"), choices)
	structure <- sprintf(
		'{"units": [{"type": "Survey", "survey_data": {"name": "stress", "items": [%s]}}]}',
		paste(items, collapse = ", "))
	formr:::.extract_items_for_survey(
		jsonlite::fromJSON(structure, simplifyVector = FALSE), "stress")
}

score_stress <- function(item_list, results) {
	results <- formr_api_reverse(formr_api_recognise(item_list, results), item_list)
	formr_api_aggregate(results, item_list)
}

test_that("choices coded 0, 1, 2, ... are labelled, reversed and scored", {
	item_list <- stress_items('["never", "rarely", "sometimes", "often", "always"]')
	results <- data.frame(session = c("a", "b"),
		stress1 = c(0, 4), stress2R = c(4, 0), stress3 = c(4, 0))

	expect_no_warning(out <- score_stress(item_list, results))

	expect_equal(attr(out$stress1, "labels"),
		c(never = 0, rarely = 1, sometimes = 2, often = 3, always = 4))
	expect_equal(attr(out$stress1, "label"), "Tense")
	expect_equal(as.numeric(out$stress2R), c(0, 4))
	# the labels move with the values: 4 was "always", now 0 is
	expect_equal(as.character(haven::as_factor(out$stress2R)), c("always", "never"))
	expect_equal(as.numeric(out$stress), c(4 / 3, 8 / 3))
})

test_that("choices coded 1, 2, 3, ... are labelled, reversed and scored as before", {
	item_list <- stress_items(
		'{"1": "never", "2": "rarely", "3": "sometimes", "4": "often", "5": "always"}')
	results <- data.frame(session = c("a", "b"),
		stress1 = c(1, 5), stress2R = c(5, 1), stress3 = c(5, 1))

	expect_no_warning(out <- score_stress(item_list, results))

	expect_equal(attr(out$stress1, "labels"),
		c(never = 1, rarely = 2, sometimes = 3, often = 4, always = 5))
	expect_equal(as.numeric(out$stress2R), c(1, 5))
	expect_equal(as.numeric(out$stress), c(7 / 3, 11 / 3))
})

test_that("formr_api_recognise keeps the time of datetimes written with a T", {
	item_list <- dplyr::tibble(name = "bedtime", type = "datetime", label = "Bed time")
	df <- dplyr::tibble(session = c("a", "b", "c", "d"),
		bedtime = c("2024-05-01T23:45", "2024-05-02 22:30:15", NA, "2024-05-03 21:05"))

	out <- formr_api_recognise(item_list, df)

	expect_s3_class(out$bedtime, "POSIXct")
	expect_equal(format(out$bedtime, "%Y-%m-%d %H:%M:%S"),
		c("2024-05-01 23:45:00", "2024-05-02 22:30:15", NA, "2024-05-03 21:05:00"))
})

test_that("formr_api_recognise leaves text it can't read as a datetime", {
	item_list <- dplyr::tibble(name = "bedtime", type = "datetime", label = "Bed time")
	df <- dplyr::tibble(session = "a", bedtime = "After Ten")

	expect_identical(as.vector(formr_api_recognise(item_list, df)$bedtime), "After Ten")
})
