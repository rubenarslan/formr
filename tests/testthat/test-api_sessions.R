library(testthat)
library(formr)

act <- function(...) {
	formr_api_session_action("my-study", "abc", ..., verbose = FALSE)
}

test_that("toggle_testing sends what the sessions are to be", {
	requests <- local_fake_api(list("runs/my-study/sessions/abc/actions" = list(message = "ok")))

	expect_true(act("toggle_testing", testing = TRUE))
	expect_true(act("toggle_testing", testing = FALSE))

	expect_equal(requests$log[[1]]$body, list(action = "toggle_testing", testing = 1))
	expect_equal(requests$log[[2]]$body, list(action = "toggle_testing", testing = 0))
})

test_that("toggle_testing without testing is refused", {
	requests <- local_fake_api(list())

	expect_error(act("toggle_testing"), "'testing' is required")
	expect_error(act("toggle_testing", testing = NA), "'testing' is required")
	expect_length(requests$log, 0)
})

test_that("other actions don't send testing", {
	requests <- local_fake_api(list("runs/my-study/sessions/abc/actions" = list(message = "ok")))

	act("move_to_position", position = 50, testing = TRUE)
	act("advance")

	expect_equal(requests$log[[1]]$body, list(action = "move_to_position", position = 50))
	expect_equal(requests$log[[2]]$body, list(action = "advance"))
})
