library(testthat)
library(formr)

test_that("formr_api_session returns NULL when no session exists", {
	if (exists("session", envir = formr:::.formr_state)) {
		rm("session", envir = formr:::.formr_state)
	}

	session <- formr_api_session()
	expect_null(session)
})

test_that("formr_api_session validates session structure", {
	session <- list(
		base_url = httr::parse_url("https://rforms.org"),
		token = "test_token_12345",
		expires_at = Sys.time() + 3600
	)

	expect_true(formr:::.validate_session(session, silent = TRUE))
})

test_that("formr_api_session rejects corrupted sessions", {
	expect_error(
		formr:::.validate_session("not_a_list", silent = FALSE),
		"Session corrupted: not a list"
	)

	expect_error(
		formr:::.validate_session(list(token = NULL), silent = FALSE),
		"Session corrupted: missing token"
	)

	expect_error(
		formr:::.validate_session(list(token = ""), silent = FALSE),
		"Session corrupted: invalid token"
	)

	expect_error(
		formr:::.validate_session(list(token = "abc"), silent = FALSE),
		"Session corrupted: missing base_url"
	)
})

test_that("formr_api_session rejects expired sessions", {
	expired_session <- list(
		base_url = httr::parse_url("https://rforms.org"),
		token = "test_token",
		expires_at = Sys.time() - 100
	)

	expect_error(
		formr:::.validate_session(expired_session, silent = FALSE),
		"Session expired"
	)
})

test_that("formr_api_is_authenticated works correctly", {
	if (exists("session", envir = formr:::.formr_state)) {
		rm("session", envir = formr:::.formr_state)
	}

	expect_false(formr_api_is_authenticated())

	valid_session <- list(
		base_url = httr::parse_url("https://rforms.org"),
		token = "valid_token_12345",
		expires_at = Sys.time() + 3600
	)
	assign("session", valid_session, envir = formr:::.formr_state)
	expect_true(formr_api_is_authenticated())

	expired_session <- list(
		base_url = httr::parse_url("https://rforms.org"),
		token = "expired_token",
		expires_at = Sys.time() - 100
	)
	assign("session", expired_session, envir = formr:::.formr_state)
	expect_false(formr_api_is_authenticated())

	if (exists("session", envir = formr:::.formr_state)) {
		rm("session", envir = formr:::.formr_state)
	}
})

test_that("formr_api_token_expiry returns correct information", {
	if (exists("session", envir = formr:::.formr_state)) {
		rm("session", envir = formr:::.formr_state)
	}

	result <- formr_api_token_expiry()
	expect_null(result$expires_at)
	expect_true(result$is_expired)

	valid_session <- list(
		base_url = httr::parse_url("https://rforms.org"),
		token = "test_token",
		expires_at = Sys.time() + 1800
	)
	assign("session", valid_session, envir = formr:::.formr_state)

	result <- formr_api_token_expiry()
	expect_false(result$is_expired)
	expect_true(result$seconds_left > 0)
	expect_true(result$seconds_left <= 1800)

	expired_session <- list(
		base_url = httr::parse_url("https://rforms.org"),
		token = "test_token",
		expires_at = Sys.time() - 100
	)
	assign("session", expired_session, envir = formr:::.formr_state)

	result <- formr_api_token_expiry()
	expect_true(result$is_expired)
	expect_true(is.na(result$seconds_left) || result$seconds_left < 0)

	if (exists("session", envir = formr:::.formr_state)) {
		rm("session", envir = formr:::.formr_state)
	}
})

test_that("formr_api_logout handles missing session gracefully", {
	if (exists("session", envir = formr:::.formr_state)) {
		rm("session", envir = formr:::.formr_state)
	}

	expect_message(res <- formr_api_logout(), "No active session found")
	expect_false(res)
})

test_that("formr_api_authenticate captures expiry time from OAuth response", {
	if (exists("session", envir = formr:::.formr_state)) {
		rm("session", envir = formr:::.formr_state)
	}

	session <- list(
		base_url = httr::parse_url("https://rforms.org"),
		token = "test_token_123",
		expires_at = Sys.time() + 3600
	)
	assign("session", session, envir = formr:::.formr_state)

	expiry_info <- formr_api_token_expiry()
	expect_false(expiry_info$is_expired)
	expect_true(expiry_info$seconds_left > 0)
	expect_true(inherits(expiry_info$expires_at, "POSIXct"))

	if (exists("session", envir = .formr_state)) {
		rm("session", envir = .formr_state)
	}
})

local_clean_auth_state <- function(.env = parent.frame()) {
	clear <- function() {
		if (exists("session", envir = formr:::.formr_state)) {
			rm("session", envir = formr:::.formr_state)
		}
		if (exists("auth_params", envir = formr:::.formr_state)) {
			rm("auth_params", envir = formr:::.formr_state)
		}
	}
	clear()
	had_host <- exists("host", envir = .formr, inherits = FALSE)
	had_token <- exists("access_token", envir = .formr, inherits = FALSE)
	old_host <- if (had_host) get("host", envir = .formr, inherits = FALSE) else NULL
	old_token <- if (had_token) get("access_token", envir = .formr, inherits = FALSE) else NULL
	if (had_host) rm("host", envir = .formr)
	if (had_token) rm("access_token", envir = .formr)
	cleanup <- function() {
		clear()
		if (had_host) {
			assign("host", old_host, envir = .formr)
		} else if (exists("host", envir = .formr, inherits = FALSE)) {
			rm("host", envir = .formr)
		}
		if (had_token) {
			assign("access_token", old_token, envir = .formr)
		} else if (exists("access_token", envir = .formr, inherits = FALSE)) {
			rm("access_token", envir = .formr)
		}
	}
	do.call(on.exit, list(as.call(list(cleanup)), add = TRUE), envir = .env)
}

test_that("formr_api_authenticate ignores host and access_token in calling environments", {
	local_clean_auth_state()

	if (requireNamespace("keyring", quietly = TRUE)) {
		old_backend <- getOption("keyring_backend")
		options(keyring_backend = "env")
		on.exit(options(keyring_backend = old_backend), add = TRUE)
	}

	host <- "https://db.example.org"
	access_token <- "other_service_token"

	expect_error(formr_api_authenticate(verbose = FALSE), "No credentials found")
	expect_null(formr_api_session())

	call_from_nested <- function() formr_api_authenticate(verbose = FALSE)
	expect_error(call_from_nested(), "No credentials found")
	expect_null(formr_api_session())
})

test_that("formr_api_authenticate does not use caller host for keyring lookup", {
	skip_if_not_installed("keyring")
	local_clean_auth_state()

	old_backend <- getOption("keyring_backend")
	options(keyring_backend = "env")
	on.exit(options(keyring_backend = old_backend), add = TRUE)

	formr_store_keys(
		host = "https://db.example.org",
		access_token = "db_keyring_token",
		verbose = FALSE
	)
	on.exit(
		try(keyring::key_delete("formr_https://db.example.org", "access_token"), silent = TRUE),
		add = TRUE,
		after = FALSE
	)

	host <- "https://db.example.org"
	expect_error(formr_api_authenticate(verbose = FALSE), "No credentials found")
	expect_null(formr_api_session())
})

test_that("formr_api_authenticate uses .formr and prefers explicit arguments over .formr", {
	local_clean_auth_state()

	.formr$host <- "https://study.example.org"
	.formr$access_token <- "study_token"
	host <- "https://db.example.org"
	access_token <- "other_service_token"

	formr_api_authenticate(verbose = FALSE)
	s <- formr_api_session()
	expect_equal(s$base_url$hostname, "study.example.org")
	expect_equal(s$token, "study_token")

	formr_api_authenticate(
		host = "https://explicit.example.org",
		access_token = "explicit_token",
		verbose = FALSE
	)
	s <- formr_api_session()
	expect_equal(s$base_url$hostname, "explicit.example.org")
	expect_equal(s$token, "explicit_token")
})
