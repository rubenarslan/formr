library(testthat)
library(formr)

# formr's list of unit sessions: the participants who started first come first,
# pages of at most 10,000
fake_unit_sessions <- function(n_participants, positions = c(10, 20)) {
	rows <- list()
	for (i in seq_len(n_participants)) {
		for (position in positions) {
			rows[[length(rows) + 1]] <- list(
				unit_session_id = length(rows) + 1, session = sprintf("p%03d", i),
				testing = FALSE, unit_id = position, unit_type = "Survey",
				unit_description = paste("survey", position), position = position,
				iteration = 1, created = "2026-01-01 10:00:00",
				ended = "2026-01-01 11:00:00")
		}
	}
	function(query, body) {
		from <- query$offset + 1
		to <- min(query$offset + min(query$limit, 10000), length(rows))
		if (from > to) list() else rows[from:to]
	}
}

test_that("formr_overview_sankey counts all participants", {
	skip_if_not_installed("plotly")
	requests <- local_fake_api(list("runs/my-study/unit_sessions" = fake_unit_sessions(750)))

	plot <- formr_overview_sankey("my-study")

	expect_match(plot$x$layoutAttrs[[1]]$title, "n = 750, each position")
	expect_equal(requests$log[[1]]$query, list(limit = 10000, offset = 0, testing = 0))
	expect_length(requests$log, 1)
})

test_that("formr_overview_sankey says when a limit left participants out", {
	skip_if_not_installed("plotly")
	local_fake_api(list("runs/my-study/unit_sessions" = fake_unit_sessions(50)))

	plot <- formr_overview_sankey("my-study", limit = 40)
	expect_match(plot$x$layoutAttrs[[1]]$title, "n = 20, the first to start, each position")

	plot <- formr_overview_sankey("my-study", limit = 100)
	expect_match(plot$x$layoutAttrs[[1]]$title, "n = 50, each position")
})

test_that("formr_overview_sankey draws each participant's way once", {
	skip_if_not_installed("plotly")
	local_fake_api(list("runs/my-study/unit_sessions" = fake_unit_sessions(3, c(10, 20, 10))))

	drawn <- formr_overview_sankey("my-study")$x$attrs[[1]]
	nodes <- drawn$node$label
	links <- paste(nodes[drawn$link$source + 1], "to", nodes[drawn$link$target + 1])

	expect_equal(stats::setNames(drawn$link$value, links), c(
		"p10: survey 10 (avg 2.0 visits) to p20: survey 20" = 3,
		"p20: survey 20 to Completed" = 3))
})

test_that("formr_overview_sankey says when there is nothing to plot", {
	local_fake_api(list("runs/my-study/unit_sessions" = list()))
	expect_message(plot <- formr_overview_sankey("my-study"), "No participants yet")
	expect_null(plot)
})

test_that("the unit sessions are read page by page, each once", {
	answer <- fake_unit_sessions(5)
	requests <- local_fake_api(list("runs/my-study/unit_sessions" = function(query, body) {
		# a participant moved on after the first page: the rows behind them shift by one
		if (query$offset > 0) query$offset <- query$offset - 1
		answer(query, body)
	}))

	us <- formr:::.fetch_unit_sessions("my-study", page_size = 4L)

	expect_equal(us$unit_session_id, 1:10)
	expect_equal(vapply(requests$log, function(r) r$query$offset, 0), c(0, 4, 8))

	# a limit stops the paging: one row more than it says whether there are more
	requests$log <- list()
	us <- formr:::.fetch_unit_sessions("my-study", limit = 5, page_size = 4L)
	expect_equal(nrow(us), 5)
	expect_true(attr(us, "limited"))
	expect_length(requests$log, 2)
})
