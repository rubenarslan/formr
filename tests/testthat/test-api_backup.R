library(testthat)
library(formr)

# Without the files and the item tables, which are downloads of their own
backup_run <- function(results, structure, .env = parent.frame()) {
	local_fake_api(list(
		"runs/my-study/structure" = structure,
		"runs/my-study/files" = list(),
		"runs/my-study/sessions" = fake_sessions(
			c("real", "AnnaXXXnamed", "OwnTest"), c(FALSE, FALSE, TRUE)),
		"runs/my-study/results" = results
	), .env = .env)

	item_tables <- character(0)
	testthat::local_mocked_bindings(
		formr_api_survey_structure = function(survey_name, ...) {
			item_tables <<- c(item_tables, survey_name)
			NULL
		},
		.package = "formr", .env = .env
	)

	dir <- withr::local_tempdir(.local_envir = .env)
	formr_api_backup_run("my-study", dir = dir, prompt = FALSE, verbose = FALSE)
	list(
		rds = readRDS(file.path(dir, "results.rds")),
		json = jsonlite::read_json(file.path(dir, "results.json")),
		item_tables = item_tables
	)
}

entries <- function(code, n = 1, ...) {
	lapply(seq_len(n), function(i) {
		list(session = code, created = sprintf("2026-01-%02d 10:00:00", i),
			current_position = 20, ...)
	})
}

test_that("formr_api_backup_run saves every row, unprocessed", {
	skip_if_not_installed("withr")

	items <- list(
		list(type = "number", name = "mood", label = "Mood"),
		list(type = "text", name = "zip", label = "ZIP code")
	)
	results <- list(
		morning = c(entries("real", 14, mood = "3", zip = "01234"),
			entries("AnnaXXXnamed", 1, mood = "4", zip = "04109"),
			entries("OwnTest", 1, mood = "1", zip = "00000")),
		evening = entries("real", 14, mood = "2", zip = "01234"),
		shuffles = list(list(run_session = "real", position = 10, unit_id = 7,
			group = "group_1", created = "2026-01-01 09:00:00"))
	)

	backup <- backup_run(results, fake_structure(list(morning = items, evening = items)))

	expect_named(backup$rds, c("morning", "evening", "shuffles"))
	expect_equal(nrow(backup$rds$morning), 16)
	expect_equal(nrow(backup$rds$evening), 14)
	expect_setequal(backup$rds$morning$session, c("real", "AnnaXXXnamed", "OwnTest"))
	expect_true("current_position" %in% names(backup$rds$morning))

	expect_equal(backup$json, results)
})

test_that("formr_api_backup_run saves a list for one survey too", {
	skip_if_not_installed("withr")

	backup <- backup_run(
		list(morning = entries("real", 2, mood = "3"), shuffles = list()),
		fake_structure(list(morning = list(list(type = "number", name = "mood", label = "Mood"))))
	)

	expect_named(backup$rds, "morning")
	expect_equal(nrow(backup$rds$morning), 2)
})

test_that("formr_api_backup_run saves the item tables of all surveys", {
	skip_if_not_installed("withr")

	run <- fake_structure(list(morning = list(), evening = list()), type = "Questionnaire")
	run$units <- c(run$units, list(list(type = "Pause", position = 50)))

	backup <- backup_run(list(morning = list(), evening = list(), shuffles = list()), run)

	expect_equal(backup$item_tables, c("morning", "evening"))
})
