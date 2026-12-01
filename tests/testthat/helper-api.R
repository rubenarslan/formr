# Answers the package's API requests from R lists, as if the server had sent them
# as JSON. `answers` holds, by endpoint, a list or a function of the request's
# query and body that returns one. Returns an environment whose `log` holds the
# requests.
local_fake_api <- function(answers, .env = parent.frame()) {
	testthat::skip_if_not_installed("testthat", "3.2.0")

	requests <- new.env()
	requests$log <- list()

	testthat::local_mocked_bindings(
		formr_api_request = function(endpoint, method = "GET", body = NULL, query = NULL, ...) {
			requests$log[[length(requests$log) + 1]] <- list(
				endpoint = endpoint, method = method, body = body, query = query)
			answer <- answers[[endpoint]]
			if (is.function(answer)) answer <- answer(query, body)
			json <- jsonlite::toJSON(answer, auto_unbox = TRUE, null = "null", digits = NA)
			jsonlite::fromJSON(json, simplifyVector = FALSE)
		},
		.package = "formr", .env = .env
	)
	requests
}

# formr's list of sessions: newest first, `testing` filter, pages of at most
# 10,000. `codes` are the sessions' codes, oldest first.
fake_sessions <- function(codes, testing, max_limit = 10000) {
	sessions <- Map(function(code, test) list(session = code, testing = test),
		rev(codes), rev(testing))
	function(query, body) {
		found <- unname(sessions)
		if (!is.null(query$testing)) {
			found <- Filter(function(s) s$testing == (query$testing == 1), found)
		}
		from <- query$offset + 1
		to <- min(query$offset + min(query$limit, max_limit), length(found))
		if (from > to) list() else found[from:to]
	}
}

# A run with one unit per survey; `surveys` holds the surveys' items by name.
fake_structure <- function(surveys, type = "Survey") {
	list(name = "my-study", units = unname(Map(function(name, items, position) {
		list(type = type, position = position,
			survey_data = list(name = name, items = items))
	}, names(surveys), surveys, 10 * seq_along(surveys))))
}
