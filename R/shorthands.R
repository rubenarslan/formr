#' Gives the first non-missing element
#'
#' Just a simple shorthand to get the first, non-missing argument per default.
#' Can give more than one element and can include missing elements.
#' The inverse of [last()].
#'
#' @param x vector of which you want the first element
#' @param n number of elements to take from the beginning
#' @param na.rm whether to remove missings first, defaults to TRUE
#' @return A vector of the same type as `x` holding its first `n` elements
#'   (after dropping `NA`s when `na.rm = TRUE`); an empty vector if none remain.
#' @export
#' @examples
#' first( c(NA,1:10) )
#' first( c(NA, 1:10), 2, TRUE )

first = function(x, n = 1, na.rm = TRUE) {
  if (na.rm) 
    x = stats::na.omit(x)
  if (length(x) == 0) return(x)  # preserve type for empty vector
  utils::head(x, n)
}

#' Gives the last non-missing element
#'
#' Just a simple shorthand to get the last, non-missing argument per default.
#' Can give more than one element and can include missing elements.
#' The inverse of [first()].
#'
#' @param x vector of which you want the last element
#' @param n number of elements to take from the end
#' @param na.rm whether to remove missings first, defaults to TRUE
#' @return A vector of the same type as `x` holding its last `n` elements
#'   (after dropping `NA`s when `na.rm = TRUE`); an empty vector if none remain.
#' @export
#' @examples
#' last( c(1:10,NA) )
#' last( c(1:10,NA), 2, TRUE )

last = function(x, n = 1, na.rm = TRUE) {
  if (na.rm) 
    x = stats::na.omit(x)
  if (length(x) == 0) return(x)  # preserve type for empty vector
  utils::tail(x, n)
}

#' Gives the last element, doesn't omit missings
#'
#' Just a simple shorthand to get the current element (in a formr df,
#' where the last element is always the one from the current session).
#'
#' @param x vector of which you want the current element
#' @return A length-1 vector (the last element of `x`), keeping `x`'s type.
#' @export
#' @examples
#' current( c(1:10,NA) )
#' current( 1:10 )
current = function(x) {
  utils::tail(x, 1)  # preserve type of input
}


#' How many surveys were finished?
#'
#' Just a simple to check how many times a survey (e.g. diary)
#' was finished. It defaults to checking the "ended" variable for this.
#'
#' @param survey which survey are you asking about?
#' @param variable which variable should be filled out, defaults to "ended"
#' @return An integer: the count of non-missing values in `survey[[variable]]`
#'   (0 when the survey or column is empty).
#' @export
#' @examples
#' survey = data.frame(ended = c("2016-05-28 10:11:00", NA, "2016-05-30 11:18:28"))
#' finished(survey = survey)
finished = function(survey, variable = "ended") {
	if (length(survey) > 0) {
		if (length(survey[, variable]) > 0) {
			sum(!is.na(survey[, variable]))
		} else {
			0
		}
	} else {
		0
	}
}

#' How many surveys were expired?
#'
#' Just a simple to check how many times a survey (e.g. diary)
#' has expired (i.e. user missed it). It defaults to checking the "expired" variable for this.
#'
#' @param survey which survey are you asking about?
#' @param variable which variable should be filled out, defaults to "ended"
#' @return An integer: the count of expired sessions (non-missing values in
#'   `survey[[variable]]`).
#' @export
#' @examples
#' survey = data.frame(expired = c(NA, "2016-05-29 10:11:00", NA))
#' expired(survey = survey)
expired = function(survey, variable = "expired") {
	finished(survey, variable)
}

#' check whether a character string contains another
#'
#' Just a simple shorthand so that inexperienced R users don't have
#' to use somewhat complex functions such as [grepl()] and [stringr::str_detect()]
#' with non-default arguments (e.g. fixed params).
#'
#' @param haystack string in which you search
#' @param needle string to search for
#' @return A logical vector, `TRUE` where `haystack` contains `needle` as a fixed substring.
#' @export
#' @examples
#' "1, 2, 3, 4, you" %contains% "you"
#' "1, 2, 3, 4, you" %contains% 1 # unlike str_detect casts all needles as characters
#' "1, 2, 3, 4, you" %contains% 343

"%contains%" = function(haystack, needle) {
  stringr::str_detect(haystack, stringr::fixed(as.character(needle)))
}


# from Hmisc to keep formr pkg small
escapeRegex = function(string) 
{
	gsub("([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1", string)
}

#' check whether a character string contains another as a word
#'
#' Looks for a string appearing on its own. This is needed e.g.
#' when checking whether the replies to a mmc item, stored as a 
#' comma-separated list from 1 to 12 contain option 1 - you wouldn't
#' want to get a hit for 11 and 12.
#' Only works for search terms containing alphanumeric characters.
#' Just a simple shorthand so that inexperienced R users don't have
#' to use somewhat complex functions such as [grepl()] and [stringr::str_detect()].
#'
#' @param haystack string in which you search
#' @param needle string to search for
#' @return A logical vector, `TRUE` where `haystack` contains `needle` as a whole word.
#' @export
#' @examples
#' "1, 3, 4" %contains_word% "1" # TRUE
#' "1, 3, 4" %contains_word% 1 # TRUE unlike str_detect casts all needles as characters
#' "12, 14, 17" %contains_word% "1" # FALSE even though 12 contains 1

"%contains_word%" = function(haystack, needle) {
  stringr::str_detect(haystack, paste0("\\b", escapeRegex(as.character(needle)), 
    "\\b"))
}

#' check whether a character string begins with a string
#'
#' Escapes any special RegExp characters in the search term. A way to check whether the search term 
#' (e.g. a variable name) is the beginning.
#' Just a simple shorthand so that inexperienced R users won't have to use somewhat complex functions such as [grepl()] and [stringr::str_detect()]. 
#' You can also use \\%starts_with\\%.
#'
#' @param haystack string in which you search
#' @param needle string to search for
#' @return A logical vector, `TRUE` where `haystack` begins with `needle`.
#' @export
#' @aliases %starts_with%
#' @examples
#' "1, 3, 4" %begins_with% "1" # TRUE
#' "1, 3, 4" %begins_with% 1 # unlike str_detect casts all needles as characters
#' "1, 3, 4" %begins_with% "." # FALSE

"%begins_with%" = function(haystack, needle) {
  stringr::str_detect(haystack, paste0("^", escapeRegex(as.character(needle))))
}

#' @export
"%starts_with%" = `%begins_with%`

#' check whether a character string ends with a string
#'
#' Escapes any special RegExp characters in the search term. A way to check whether the search term (e.g. a variable name) is the ending.
#' Just a simple shorthand so that inexperienced R users don't have
#' to use somewhat complex functions such as [grepl()] and [stringr::str_detect()].
#'
#' @param haystack string in which you search
#' @param needle string to search for
#' @return A logical vector, `TRUE` where `haystack` ends with `needle`.
#' @export
#' @examples
#' "1, 3, 4" %ends_with% "4" # TRUE
#' "1, 3, 4" %ends_with% 4 # unlike str_detect casts all needles as characters
#' "1, 3, 4" %ends_with% "." # FALSE

"%ends_with%" = function(haystack, needle) {
  stringr::str_detect(haystack, paste0(escapeRegex(as.character(needle)), 
    "$"))
}

#' Per-request environment populated by rforms.org
#'
#' An environment that the rforms.org server fills with per-request state
#' when R code runs inside an OpenCPU session on a formr study (for
#' example, in an item's value or showif, a condition, a feedback page or
#' the run's overview script). Useful fields the server may set:
#'
#' * `.formr$run_name` -- the name of the current run.
#' * `.formr$host` -- the API host (e.g. `https://api.rforms.org`).
#' * `.formr$access_token` -- a short-lived OAuth token for the request.
#'   These three are set only when the code contains a call to
#'   `formr_api_authenticate(` (see [formr_api_authenticate()]).
#' * `.formr$nr_of_participants` -- the number of sessions in the run:
#'   everyone who has opened the study, including test sessions, people who
#'   left early and the current participant.
#' * `.formr$login_code` -- the participant's login code (see
#'   [login_code()]). Set only when the code contains `.formr$login_code`.
#' * `.formr$last_action_time` / `.formr$last_action_date` -- timestamps
#'   used by [time_passed()] and the other shorthands.
#'
#' Several user-facing functions (e.g. [formr_api_authenticate()],
#' [formr_api_results()], [formr_overview_sankey()]) default their `host`
#' / `run_name` / `access_token` arguments to these fields, so the same
#' code runs unchanged locally and on a formr study. Outside a formr
#' session the environment is empty.
#'
#' @format An environment.
#' @return An [environment] holding per-request state in its bindings (the
#'   fields listed above). `.formr` is a data object, not a
#'   function, so it does not itself return a value; the rforms.org server
#'   populates these bindings before user code runs and the environment is empty
#'   outside a formr/OpenCPU session.
#' @export
.formr <- new.env()
.formr$last_action_time <- NULL
.formr$last_action_date <- NULL

#' Gives the participant's login code, or its last characters
#'
#' Use the last characters of the code, say 10, to connect a participant's data
#' with those of somebody else, such as a peer who rates them in another study.
#' The peer gets that part of the code in their link, and their study stores it;
#' you then merge by it. Ten characters are enough to tell participants apart,
#' but don't let the peer log in as the participant: the whole code does, so
#' don't give it to anybody but the participant.
#'
#' The part is taken from the end because the codes of test sessions and of the
#' participants you added with *New Named User* start with a name.
#'
#' formr passes the login code only to code that contains `.formr$login_code`.
#' If `login_code()` stops with "No login code available" inside your study, add
#' that in a comment: `login_code(10) # .formr$login_code`.
#'
#' @param substring_length how many characters to give, counted from the end of
#'   the code. Defaults to `Inf`, the whole code.
#' @return A length-1 character string. Outside a formr study there is no login
#'   code, and the function stops with an error.
#' @export
#' @examples
#' \dontrun{
#' # Not run: works only inside a formr study, e.g. in an email's text.
#' # A link for a peer, whose study stores what comes after ?target=
#' paste0("https://peers.example.org/?target=", login_code(10)) # .formr$login_code
#' }
#'
#' # In your data, the same part of each participant's code
#' session <- c("ZmFrZS1leGFtcGxlLWNvZGUtMQ", "QW5vdGhlci1mYWtlLWNvZGUtMg")
#' substr(session, nchar(session) - 9, nchar(session))
login_code = function(substring_length = Inf) {
  stopifnot(is.numeric(substring_length), length(substring_length) == 1, 
    !is.na(substring_length), substring_length >= 1)
  code = .formr$login_code
  if (is.null(code)) {
    stop("No login code available. login_code() works only inside a formr study, ", 
      "and only if the code there also contains .formr$login_code, e.g. in a comment.")
  }
  n = nchar(code)
  substr(code, max(1, n - substring_length + 1), n)
}

#' checks how much time has passed relative to the user's last action
#'
#' checks how much time has passed. You can choose the unit. Implemented via [lubridate::dseconds()], not periods, i.e. a minute has 60 seconds, an hour 60 minutes, a day 24 hours. Months and years are not well-defined durations, but we offer them anyway for convenience.  Returns true or false.
#'
#' @param seconds argument to [lubridate::dseconds()]
#' @param minutes 60 seconds
#' @param hours 60 minutes
#' @param days 24 hours
#' @param weeks 7 days
#' @param months 30 days
#' @param years 365 days
#' @param time defaults to .formr$last_action_time, a hidden variable that is automatically set by rforms.org
#' @return A length-1 logical: `TRUE` if at least the specified duration has elapsed since `time`.
#' @export
#' @examples
#' 
#' time_passed(hours = 7, time = Sys.time())

time_passed = function(years = 0, months = 0, weeks = 0, days = 0, 
  hours = 0, minutes = 0, seconds = 0, time = NULL) {
  if (is.null(time) & !is.null(.formr$last_action_time)) {
    time = .formr$last_action_time
  }
  time = as.POSIXct(time)
  stopifnot(!is.null(time))
  
  (time + lubridate::dseconds(seconds + 60 * minutes + 60 * 
    60 * hours + 60 * 60 * 24 * days + 60 * 60 * 24 * 7 * 
    weeks + 60 * 60 * 24 * 30 * months + 60 * 60 * 24 * 365 * 
    years)) < lubridate::now() # local time
}

#' checks whether a new day has broken (date has increased by at least one day)
#'
#' a simple utility functions to avoid that looped Skip Backwards/Skip Forwards in formr are true repeatedly.
#'
#' @param date defaults to .formr$last_action_date, a hidden variable that is automatically set by rforms.org. Will be coerced to POSIXct.
#' @return A POSIXct: midnight at the start of the day after `date`.
#' @export
#' @examples
#' next_day(Sys.time())

next_day = function(date = NULL) {
  if (is.null(date) & !is.null(.formr$last_action_date)) 
    date = .formr$last_action_date
  stopifnot(!is.null(date))
  date = lubridate::floor_date(as.POSIXct(date), unit = 'days')
  date + lubridate::days(1)
}

#' checks whether the current time is in a certain time window
#'
#' supply min,max as POSIXct
#'
#' @param min POSIXct < max
#' @param max POSIXct > min
#' @return A length-1 logical: `TRUE` if the current time lies between `min` and `max`.
#' @export
#' @examples
#' in_time_window(Sys.time() - 1, Sys.time() + 1)

in_time_window = function(min, max) {
  min < lubridate::now() && max > lubridate::now()
}


#' Like [ifelse()], but allows you to assign a third value to missings.
#' 
#' Deprecated. Please use [dplyr::if_else()] in the future.
#' Defaults to assigning the "no" value to missing values as well. Often missings encapsulate
#' some sort of meaning for the variable you're trying to define.
#' 
#' @param test passed to ifelse
#' @param yes passed to ifelse
#' @param no passed to ifelse
#' @param missing defaults to the value for no
#' @return A vector like [ifelse()]'s result, with `NA` positions replaced by `missing`.
#' @export
#' @examples
#' \dontrun{
#' # Not run: ifelsena() is deprecated; use dplyr::if_else() instead.
#' data(beavers)
#' beaver1$activ[1:10] = NA
#' beaver1$hyperactive = ifelse(beaver1$activ > 1, 1, 0)
#' table(beaver1$hyperactive)
#' beaver1$hyperactive = ifelsena(beaver1$activ > 1, 1, 0)
#' table(beaver1$hyperactive)
#' }
ifelsena = function(test, yes, no, missing = no) {
	.Deprecated("dplyr::if_else")
	x = ifelse(test, yes, no)
	x[is.na(x)] = missing
	x
}

#' This function makes sure you know what to expect when evaluating uncertain results in an
#' if-clause. In most cases, you should not use this function, because it can lump a lot of very 
#' different cases together, but it may have some use for fool-proofing
#' certain if-clauses on rforms.org, where a field in a survey may either not exist, be missing or have
#' a value to check. 
#' 
#' @param test condition. can only have length 0 or length 1
#' @param na returned if the condition has a missing value
#' @param null passed to ifelse
#' @return A length-0-or-1 value: `test` when it is non-missing, `na` when `test`
#'   is `NA`, or `null` when `test` has length 0.
#' @export
#' @examples
#' testdf = data.frame(test1 = 1, test2 = NA)
#' if ( if_na_null(testdf$test1 == 1) ) { print("go on") }
#' if ( if_na_null(testdf$test2 == 1) ) { print("not shown") }
#' if ( if_na_null(testdf$test3 == 1) ) { print("not shown") }
#' tryCatch({ if ( if_na_null(testdf2$test1 == 1) ) { print("causes error") } }, 
#'    error = function(e) { warning(e) }) 
if_na_null = function(test, na = FALSE, null = FALSE) {
	if (length(test) > 1) {
		stop("test must have length 0 or 1, has length ", length(test))
	} else if (length(test) != 0) {
		if (!is.na(test)) {
			return = test
		} else {
			return = na
		}
	} else {
		return = null
	}
	return
}


#' Replace NA values with something else
#' 
#' Often, you want to substitute missing values with some implicit known value (e.g. if the question on number of sexual partners was skipped for sexually inactive people, you know the missing should turn into zero)
#' 
#' @param x the variable
#' @param missing What to replace missing values with
#' @return `x` with its `NA` values replaced by `missing`.
#' @export
#' @examples
#' number_of_sex_partners <- c(1, 3, 5, 10, NA, 29)
#' if_na(number_of_sex_partners, 0)

if_na = function(x, missing) {
  if (length(missing) > 1) {
    na_positions <- which(is.na(x))
    if (length(na_positions) > 0) {
      x[na_positions] <- missing[1:length(na_positions)]
    }
  } else {
    x[is.na(x)] <- missing
  }
  x
}


