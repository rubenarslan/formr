#' Lower-level API Result Fetcher
#'
#' Fetches raw results. Advanced users can use this if they want 
#' completely raw data without any type coercion or processing.
#'
#' The server sends one table per survey in the run (or per survey named in
#' `surveys`; a survey without the requested items comes back empty), and a
#' table of Shuffle assignments once anyone has passed a Shuffle. Each survey
#' table has a row for each time a participant was given that survey (a diary
#' filled out 14 times gives 14 rows with the same `session`), with the
#' columns `session`, `created`, `current_position` and the items. Test
#' sessions are included.
#'
#' When more than one table comes back, including the Shuffle table,
#' `join = TRUE` adds the survey's name as a suffix to every column except
#' `session` (`mood` becomes `mood_diary`, `created` becomes
#' `created_diary`), not only to names that occur in several surveys.
#'
#' @param run_name Name of the run. Defaults to `.formr$run_name`,
#'   which is set automatically when the code runs inside an OpenCPU
#'   session on rforms.org.
#' @param surveys Optional character vector of survey names to filter by.
#' @param session_ids Optional character vector of session codes to filter
#'   by. The server matches every code that starts with one of them.
#' @param item_names Optional character vector of item names to filter by.
#' @param join Logical. If TRUE, joins the results into a single data frame
#'   by `session` (see Details for the column names).
#' @return With `join = FALSE` (the default), a tibble if only one survey
#'   table came back and there are no Shuffle assignments, otherwise a named
#'   list of tibbles, one per survey (plus `shuffles`). With `join = TRUE`, a
#'   single tibble.
#' @export
#' @examples
#' \dontrun{
#' # Not run: needs a live formr server and an authenticated session.
#' diary <- formr_api_fetch_results("my-study", surveys = "diary",
#'   item_names = c("mood", "sleep_hours"))
#' # A tibble if only this table came back, else a list with one per survey
#' if (!is.data.frame(diary)) diary <- diary$diary
#' mean(diary$mood, na.rm = TRUE)
#'
#' # Everything, joined by session: in a run with several surveys (or a
#' # Shuffle), every column gets the survey's name as a suffix
#' all <- formr_api_fetch_results("my-study", join = TRUE)
#' grep("_intake$", names(all), value = TRUE)
#' }
formr_api_fetch_results <- function(run_name = .formr$run_name, surveys = NULL, session_ids = NULL, item_names = NULL, join = FALSE) {

	if (is.null(run_name) || !nzchar(run_name)) {
		stop("run_name is required (no .formr$run_name available -- pass it explicitly when running outside rforms.org)")
	}

	query <- list()
	if (!is.null(surveys)) query$surveys <- paste(surveys, collapse = ",")
	if (!is.null(session_ids)) query$sessions <- paste(session_ids, collapse = ",")
	if (!is.null(item_names)) query$items <- paste(item_names, collapse = ",")
	
	res <- formr_api_request(endpoint = paste0("runs/", run_name, "/results"), query = query)
	
	if (length(res) == 0) {
		message("No results found.")
		return(dplyr::tibble(session = character()))
	}
	
	clean_json_to_df <- function(rows) {
		if (length(rows) == 0) return(dplyr::tibble(session = character()))
		df <- dplyr::bind_rows(rows)
		suppressMessages(readr::type_convert(df, col_types = readr::cols()))
	}
	
	shuffle_df <- NULL
	if ("shuffles" %in% names(res)) {
		raw_shuffles <- res$shuffles
		res$shuffles <- NULL
		if (length(raw_shuffles) > 0) {
			s_df <- clean_json_to_df(raw_shuffles)
			if (nrow(s_df) > 0 && "unit_id" %in% names(s_df)) {
				if (!"position" %in% names(s_df)) s_df$position <- NA
				shuffle_df <- s_df %>%
					dplyr::select(session = "run_session", "position", "unit_id", "group") %>%
					dplyr::mutate(position_col = dplyr::case_when(
						!is.na(.data$position) ~ paste0("shuffle_", .data$position),
						TRUE ~ paste0("shuffle_unit_", .data$unit_id)
					)) %>%
					dplyr::distinct(.data$session, .data$position_col, .keep_all = TRUE) %>%
					tidyr::pivot_wider(id_cols = "session", names_from = "position_col", values_from = "group", values_fn = list(group = toString))
			}
		}
	}
	
	results_list <- purrr::map(res, clean_json_to_df)
	if (!is.null(shuffle_df)) results_list$shuffles <- shuffle_df
	
	if (join) return(.join_results(results_list))
	
	if (length(results_list) == 1 && is.null(shuffle_df)) return(results_list[[1]])
	return(results_list)
}

#' Get and Process Run Results
#'
#' This is the main function for scientists. It fetches data from the API,
#' automatically cleans types (dates/numbers), reverses items, computes scales,
#' and joins everything into one dataframe.
#'
#' @param run_name Name of the run. Defaults to `.formr$run_name`, which
#'   is set automatically when the code runs inside an OpenCPU session on
#'   rforms.org -- so portable run code can omit this argument.
#' @param ... Filters passed to API (e.g. `surveys = c("Daily", "Intake")`, `session_ids = "..."`).
#' @param compute_scales Logical. Should scales (e.g. `extraversion`) be computed from items (e.g. `extra_1`, `extra_2`)?
#' @param join Logical. If TRUE (default), joins all surveys into one wide dataframe.
#' @param remove_test_sessions Logical. Remove the sessions that formr marks
#'   as tests (`testing` in [formr_api_sessions()])? Only if formr doesn't
#'   say which ones those are (e.g. because your API credential lacks the
#'   `session:read` scope) are the sessions removed whose code contains
#'   `"XXX"`, with a warning. Test sessions have such codes, but so do the
#'   participants you added with *New Named User*.
#' @param verbose Logical. Print progress messages?
#'
#' @details Joining works as in [formr_api_fetch_results()]: when more than
#'   one table comes back (several surveys, or one survey plus the run's
#'   Shuffle assignments), every column except `session` gets the survey's
#'   name as a suffix, e.g. `extraversion_intake`.
#'
#' @return With `join = TRUE`, a processed tibble with class `formr_results`.
#'   With `join = FALSE`, a named list of processed tibbles, one per survey
#'   (plus `shuffles` when the run has Shuffle assignments).
#'
#'   Either way, when only one table comes back and it can't be matched to
#'   one survey in the run (the survey is placed in the run twice, or
#'   `item_names` asks for half of its items or fewer), you get that table
#'   unprocessed, test sessions included, with a warning.
#' @export
#' @examples
#' \dontrun{
#' # Not run: needs a live formr server and an authenticated session.
#' results <- formr_api_results("my-study")
#' summary(results)   # what was filtered, reversed and scored
#'
#' # The intake survey only, as its own tibble
#' intake <- formr_api_results("my-study", surveys = "intake", join = FALSE)$intake
#' }
formr_api_results <- function(run_name = .formr$run_name,
															...,
															compute_scales = TRUE,
															join = TRUE,
															remove_test_sessions = TRUE,
															verbose = TRUE) {

	if (is.null(run_name) || !nzchar(run_name)) {
		stop("run_name is required (no .formr$run_name available -- pass it explicitly when running outside rforms.org)")
	}

	log_msg <- function(...) if(verbose) message(sprintf(...))
	
	# 1. Fetch Metadata
	log_msg("Fetching metadata for '%s'...", run_name)
	structure <- formr_api_run_structure(run_name)
	
	# 2. Prepare Test Session Filter
	test_session_codes <- NULL
	
	if (remove_test_sessions) {
		test_session_codes <- .fetch_test_session_codes(run_name)
		if (length(test_session_codes) > 0) {
			log_msg("... Identified %d test sessions via API.", length(test_session_codes))
		}
	}
	
	drop_test_sessions <- function(df) {
		if (!remove_test_sessions || !"session" %in% names(df)) return(df)
		
		is_test <- if (is.null(test_session_codes)) {
			grepl("XXX", df$session)
		} else {
			df$session %in% test_session_codes
		}
		if (!any(is_test)) return(df)
		
		.log_action(df[!is_test, ], "Filter", sprintf("Removed %d test sessions", sum(is_test)))
	}
	
	# 3. Fetch Results
	log_msg("Fetching results...")
	raw_results_list <- formr_api_fetch_results(run_name, ..., join = FALSE)
	
	# --- SAFE FINGERPRINTING (Single DF Case) ---
	if (inherits(raw_results_list, "data.frame")) {
		data_cols <- names(raw_results_list)
		possible_matches <- c()
		
		if (!is.null(structure$units)) {
			for (unit in structure$units) {
				if (unit$type == "Survey" && !is.null(unit$survey_data$items)) {
					meta_items <- dplyr::bind_rows(unit$survey_data$items)
					relevant_items <- meta_items$name[ !meta_items$type %in% c("note", "submit", "block") ]
					
					overlap_count <- sum(relevant_items %in% data_cols)
					total_relevant <- length(relevant_items)
					
					if (total_relevant > 0 && (overlap_count / total_relevant) > 0.5) {
						possible_matches <- c(possible_matches, unit$survey_data$name)
					}
				}
			}
		}
		
		if (length(possible_matches) == 1) {
			guessed_name <- possible_matches[1]
			log_msg("... Auto-detected survey: '%s'", guessed_name)
			raw_results_list <- list(raw_results_list)
			names(raw_results_list) <- guessed_name
		} else {
			warning("Could not match single result dataframe to Run Structure. Returning raw data.")
			return(raw_results_list)
		}
	}
	
	# 4. Processing Pipeline
	process_single_survey <- function(df, survey_name) {
		if (nrow(df) == 0) return(df)
		
		# 1. Filter Test Sessions
		df <- drop_test_sessions(df)
		
		# 2. Identify and Drop Non-Data Columns
		survey_meta <- .extract_items_for_survey(structure, survey_name)
		if (is.null(survey_meta)) return(df)
		
		# Define types that DO NOT contain user data
		ignored_types <- c("note", "submit", "block", "mcq_header", "button", "image")
		
		# Get names of items that are NOT in the ignored list
		data_item_names <- survey_meta$name[ !survey_meta$type %in% ignored_types ]
		
		# Always keep these system columns
		system_cols <- c("session", "created", "modified", "ended", "expired")
		
		# Perform the subset
		final_cols <- intersect(names(df), c(system_cols, data_item_names))
		
		dropped_count <- length(setdiff(names(df), final_cols))
		df <- df[, final_cols, drop = FALSE]
		
		if (dropped_count > 0) {
			df <- .log_action(df, "Clean", sprintf("Dropped %d decorative columns (notes/pics/headers)", dropped_count))
		}
		
		# 3. Standard Processing (Recognise, Reverse, Aggregate)
		df <- formr_api_recognise(survey_meta, df) 
		df <- formr_api_reverse(df, survey_meta)   
		
		if (compute_scales) {
			df <- formr_api_aggregate(df, survey_meta)
		}
		return(df)
	}
	
	# 5. Apply & Join
	log_msg("Processing data...")
	processed_list <- purrr::imap(raw_results_list, function(df, name) {
		if (name == "shuffles") return(drop_test_sessions(df))
		process_single_survey(df, name)
	})
	
	if (join) {
		log_msg("Joining surveys...")
		result <- .join_results(processed_list)
		
		survey_names <- names(processed_list)
		survey_names <- survey_names[survey_names != "shuffles"]
		if(length(survey_names) > 1) {
			result <- .log_action(result, "Join", sprintf("Joined %d surveys: %s", length(survey_names), paste(survey_names, collapse=", ")))
		}
		
		class(result) <- c("formr_results", class(result))
		return(result)
	}
	
	return(processed_list)
}

#' Apply Type Definitions and Labels
#'
#' Turns the `created`, `modified` and `ended` columns (where present) into
#' date-times, gives choice items their value labels ([haven::labelled()])
#' and every item its label, and converts `number`, `range`, `date` and
#' `datetime` items.
#'
#' @param item_list A data frame containing item metadata.
#' @param results A data frame containing the raw results.
#' @return The results data.frame with item types applied: POSIXct timestamps and choice items as `haven::labelled` vectors.
#' @export
#' @examples
#' agree <- list(`1` = "Strongly disagree", `2` = "Disagree", `3` = "Neutral",
#'   `4` = "Agree", `5` = "Strongly agree")
#' item_list <- data.frame(name = c("extra_1", "extra_2R", "extra_3"),
#'   type = "rating_button",
#'   label = c("I am talkative.", "I am reserved.", "I like parties."))
#' item_list$choices <- list(agree, agree, agree)
#' results <- data.frame(session = c("a", "b", "c"),
#'   extra_1 = c(5, 2, 4), extra_2R = c(1, 4, 2), extra_3 = c(4, 1, 5))
#'
#' results <- formr_api_recognise(item_list, results)
#' results$extra_1
formr_api_recognise <- function(item_list, results) {
	if (is.null(results) || nrow(results) == 0) return(results)
	if (is.null(item_list) || nrow(item_list) == 0) return(results)
	
	# 1. Timestamps
	time_cols <- intersect(names(results), c("created", "modified", "ended"))
	for(col in time_cols) {
		if(!inherits(results[[col]], "POSIXct")) {
			results[[col]] <- tryCatch(as.POSIXct(results[[col]]), error = function(e) results[[col]])
		}
		attr(results[[col]], "label") <- paste("Timestamp:", tools::toTitleCase(col))
	}
	
	# 2. Items
	items_to_process <- item_list[item_list$name %in% names(results), ]
	if(nrow(items_to_process) == 0) return(results)
	
	for (i in seq_len(nrow(items_to_process))) {
		item_row <- items_to_process[i, ]
		name <- item_row$name
		type <- item_row$type
		
		# Extract Label (but don't apply it yet)
		raw_label <- if(!is.null(item_row$label)) item_row$label else ""
		clean_label <- trimws(gsub("<[^>]+>", "", raw_label))
		
		# Choice Handling (Labelled/Factor)
		if ("choices" %in% names(item_row) && !is.null(item_row$choices[[1]])) {
			choices <- .name_choices(item_row$choices[[1]])
			
			# Prune NULLs
			if (is.list(choices)) {
				choices <- choices[ !vapply(choices, is.null, logical(1)) ]
			}
			
			if (length(choices) > 0) {
				ch_names  <- names(choices)
				ch_values <- vapply(choices, function(x) {
					if (is.null(x) || length(x) == 0) return(NA_character_)
					as.character(x[[1]])
				}, character(1))
				
				if (length(ch_names) != length(ch_values)) next # Skip silently
				
				# Detect if choices are Value = Label or Label = Value
				names_num  <- suppressWarnings(as.numeric(ch_names))
				values_num <- suppressWarnings(as.numeric(ch_values))
				
				if (!any(is.na(names_num))) {
					data_values <- names_num
					value_labels <- as.character(ch_values)
				} else if (!any(is.na(values_num))) {
					data_values <- values_num
					value_labels <- ch_names
				} else {
					data_values <- as.character(ch_values)
					value_labels <- ch_names
				}
				
				# Match the type of data_values to the type of the actual column
				if (is.numeric(results[[name]])) {
					data_values <- suppressWarnings(as.numeric(data_values))
				} else {
					data_values <- as.character(data_values)
				}
				
				# Apply haven labels silently
				tryCatch({
					results[[name]] <- haven::labelled(results[[name]], stats::setNames(data_values, value_labels))
				}, error = function(e) NULL)
			}
		} 
		# Explicit Types for non-choice items
		else if (type %in% c("date", "datetime")) {
			results[[name]] <- tryCatch(.as_datetime(results[[name]]), error = function(e) results[[name]])
		} else if (type == "calculate") {
			# `calculate` items can hold arbitrary text (e.g. a CSV blob read
			# from a file that merely starts with a number). They are NEVER
			# numeric -- the old as.numeric() silently turned such values into
			# NA in every row. Always keep them as strings. See issue #45.
			results[[name]] <- as.character(results[[name]])
		} else if (type %in% c("number", "range")) {
			# number/range are UI-constrained numeric; coerce only when lossless
			# so a stray non-numeric value can never silently nuke the column.
			results[[name]] <- .lossless_as_numeric(results[[name]])
		}
		
		# APPLY LABEL TO FINAL VECTOR
		# Placed here so it isn't stripped by the conversions above
		if (nchar(clean_label) > 0) {
			attr(results[[name]], "label") <- clean_label
		}
	}
	
	if (exists(".log_action", mode="function")) {
		results <- .log_action(results, "Recognize", sprintf("Applied types/labels to %d items", nrow(items_to_process)))
	}
	results
}

#' Reverse Items and Update Labels
#' 
#' Reverses numeric items ending in 'R' based on metadata bounds.
#' Critically, it also updates `haven::labelled` attributes so that 
#' the text labels point to the new, reversed values.
#' 
#' @param results A data frame containing the results.
#' @param item_list A data frame containing item metadata.
#' @return The results data.frame with reverse-keyed items (those ending in `R`) flipped and their value labels remapped.
#' @export
#' @examples
#' agree <- list(`1` = "Strongly disagree", `2` = "Disagree", `3` = "Neutral",
#'   `4` = "Agree", `5` = "Strongly agree")
#' item_list <- data.frame(name = c("extra_1", "extra_2R", "extra_3"),
#'   type = "rating_button")
#' item_list$choices <- list(agree, agree, agree)
#' results <- data.frame(session = c("a", "b", "c"),
#'   extra_1 = c(5, 2, 4), extra_2R = c(1, 4, 2), extra_3 = c(4, 1, 5))
#'
#' # extra_2R runs from 1 to 5, so each answer x becomes 6 - x
#' formr_api_reverse(results, item_list)$extra_2R
formr_api_reverse <- function(results, item_list) {
	if (is.null(item_list)) return(results)
	
	item_names <- names(results)
	reversed_vars <- item_names[stringr::str_detect(item_names, "(?i)[a-z0-9_]+?[0-9]+R$")]
	processed_count <- 0
	
	for (var in reversed_vars) {
		val_vec <- results[[var]]
		meta <- item_list[item_list$name == var, ]
		if(nrow(meta) == 0) next
		
		choices <- if(is.list(meta$choices)) meta$choices[[1]] else meta$choices
		if(is.null(choices)) next 
		choices <- .name_choices(choices)
		
		# Robust Bounds Detection
		meta_vals <- suppressWarnings(as.numeric(unlist(choices)))
		if(all(is.na(meta_vals)) && !is.null(names(choices))) {
			meta_vals <- suppressWarnings(as.numeric(names(choices)))
		}
		
		if(all(is.na(meta_vals))) {
			warning(sprintf("Skipped reversal for '%s': Non-numeric choices.", var))
			next 
		}
		
		reversal_const <- max(meta_vals, na.rm=TRUE) + min(meta_vals, na.rm=TRUE)
		
		# Safe Data Conversion
		raw_data <- as.vector(val_vec)
		if (is.character(raw_data)) {
			converted <- suppressWarnings(as.numeric(raw_data))
			if (sum(is.na(converted)) > sum(is.na(raw_data))) {
				warning(sprintf("Skipped reversal for '%s': Data contains non-numeric strings.", var))
				next
			}
			raw_data <- converted
		}
		
		reversed_numeric <- reversal_const - raw_data
		
		# Handle Attributes
		if (inherits(val_vec, "haven_labelled")) {
			old_labels <- attr(val_vec, "labels")
			if (!is.null(old_labels)) {
				old_lbl_vals <- suppressWarnings(as.numeric(unname(old_labels)))
				
				if (any(is.na(old_lbl_vals))) {
					warning(sprintf("Reversed '%s' but dropped labels (labels were non-numeric).", var))
					results[[var]] <- reversed_numeric
				} else {
					new_vals <- reversal_const - old_lbl_vals
					results[[var]] <- haven::labelled(reversed_numeric, sort(stats::setNames(new_vals, names(old_labels))))
				}
			} else {
				results[[var]] <- reversed_numeric
			}
			if (!is.null(attr(val_vec, "label"))) attr(results[[var]], "label") <- attr(val_vec, "label")
		} else {
			results[[var]] <- reversed_numeric
			if (!is.null(attr(val_vec, "label"))) attr(results[[var]], "label") <- attr(val_vec, "label")
		}
		
		attr(results[[var]], "reversed") <- TRUE
		processed_count <- processed_count + 1
	}
	
	if (processed_count > 0) {
		results <- .log_action(results, "Reverse", sprintf("Reversed %d items (e.g. %s)", processed_count, reversed_vars[1]))
	}
	results
}

#' Aggregate Scales
#'
#' Computes a scale for each group of numeric items that share a stem
#' (`extra_1`, `extra_2R`, `extra_3` make the scale `extra`), unless a
#' column of that name exists already. Reverse-keyed items should be
#' reversed first ([formr_api_reverse()]).
#' 
#' @param results A data frame/tibble containing the run results.
#' @param item_list A data frame containing item metadata (names, types, choices).
#' @param min_items Minimum number of numeric items a stem needs for a scale
#'   to be computed (default 2). Each row's mean uses all of the scale's
#'   items, so a missing answer gives a missing scale value.
#' @return The results data.frame with one added numeric column per scale (the row mean of its items); scale reliability stored in attributes.
#' @importFrom stats var
#' @export
#' @examples
#' agree <- list(`1` = "Strongly disagree", `2` = "Disagree", `3` = "Neutral",
#'   `4` = "Agree", `5` = "Strongly agree")
#' item_list <- data.frame(name = c("extra_1", "extra_2R", "extra_3"),
#'   type = "rating_button")
#' item_list$choices <- list(agree, agree, agree)
#' results <- data.frame(session = c("a", "b", "c"),
#'   extra_1 = c(5, 2, 4), extra_2R = c(1, 4, 2), extra_3 = c(4, 1, 5))
#'
#' scored <- formr_api_aggregate(formr_api_reverse(results, item_list), item_list)
#' scored$extra
#' attr(scored$extra, "reliability_alpha")
formr_api_aggregate <- function(results, item_list, min_items = 2) {
	item_names <- names(results)
	stems <- stringr::str_match(item_names, "^([a-zA-Z0-9_]+?)[_]?\\d+[R]?$")[, 2]
	unique_stems <- unique(stats::na.omit(stems))
	unique_stems <- unique_stems[!grepl("^shuffle", unique_stems)]
	
	scales_created <- 0
	
	for (scale in unique_stems) {
		if (scale %in% names(results)) next 
		
		pattern <- paste0("^", scale, "[_]?\\d+[R]?$")
		scale_cols <- item_names[stringr::str_detect(item_names, pattern)]
		
		# Filter for numeric columns only
		is_num <- vapply(results[scale_cols], function(x) is.numeric(x) || inherits(x, "haven_labelled"), logical(1))
		valid_cols <- scale_cols[is_num]
		
		if (length(valid_cols) >= min_items) {
			subset_df <- as.data.frame(lapply(results[valid_cols], as.numeric))
			
			# 1. Mean
			results[[scale]] <- rowMeans(subset_df, na.rm = FALSE)
			
			# 2. Reliability (Cronbach's Alpha)
			alpha_val <- NA
			if(ncol(subset_df) > 1) {
				k <- ncol(subset_df)
				var_sum <- sum(apply(subset_df, 2, var, na.rm = TRUE))
				var_tot <- var(rowSums(subset_df, na.rm = TRUE), na.rm = TRUE)
				alpha_val <- (k / (k - 1)) * (1 - (var_sum / var_tot))
			}
			
			# 3. Attributes
			attr(results[[scale]], "scale_items") <- valid_cols
			attr(results[[scale]], "reliability_alpha") <- alpha_val
			attr(results[[scale]], "label") <- sprintf("%s Scale (Mean)", scale)
			
			scales_created <- scales_created + 1
		}
	}
	
	if (scales_created > 0) {
		results <- .log_action(results, "Scale", sprintf("Computed %d scales (means)", scales_created))
	}
	results
}

#' Helper: Codes of a run's test sessions
#'
#' Read from the sessions' `testing` flag. Returns `NULL`, with a warning, if
#' the flags can't be read, so that callers fall back on the code pattern.
#' @noRd
.fetch_test_session_codes <- function(run_name, page_size = 10000L) {
	codes <- tryCatch({
		sessions <- .fetch_all_pages(function(limit, offset) {
			formr_api_sessions(run_name, testing = TRUE, limit = limit,
				offset = offset, verbose = FALSE)
		}, page_size)
		
		if (nrow(sessions) == 0) {
			character(0)
		} else if (all(c("session", "testing") %in% names(sessions))) {
			unique(sessions$session[sessions$testing %in% TRUE])
		}
	}, error = function(e) NULL)
	
	if (is.null(codes)) {
		warning("Could not fetch session metadata from API. Falling back to 'XXX' pattern matching.", call. = FALSE)
	}
	codes
}

#' Helper: Restore the names of choices sent as a JSON array
#'
#' formr sends an item's choices as a JSON object, `{"1": "never", ...}`. When
#' the choices' names are 0, 1, 2, ... in this order, PHP's `json_encode()`
#' writes an array instead, so they arrive here without names.
#' @noRd
.name_choices <- function(choices) {
	if (length(choices) > 0 && is.null(names(choices))) {
		names(choices) <- as.character(seq_along(choices) - 1L)
	}
	choices
}

#' Helper: Read date-times written with a space or, as in ISO 8601, with a T
#'
#' None of `as.POSIXct()`'s default formats has a T, so it reads
#' "2024-05-01T23:45" as midnight, and so does every other value of the column.
#' @noRd
.as_datetime <- function(x) {
	if (is.character(x)) {
		x <- sub("T", " ", x, fixed = TRUE)
		# as.POSIXct() uses one format for all values: give them all seconds,
		# else it drops those of the values that have them
		x <- sub("^(.{10} [0-9]{2}:[0-9]{2})$", "\\1:00", x)
	}
	as.POSIXct(x)
}

#' Helper: Coerce to numeric only when lossless
#'
#' Returns `as.numeric(x)` only if the conversion introduces no new missings
#' among values that were non-empty to begin with. Otherwise the input is
#' returned untouched, so a stray non-numeric value can never silently flatten
#' a `number`/`range` column to all-NA.
#' @noRd
.lossless_as_numeric <- function(x) {
	if (is.numeric(x)) return(x)
	chr <- as.character(x)
	not_missing <- !is.na(chr) & nzchar(trimws(chr))
	converted <- suppressWarnings(as.numeric(chr))
	# A value that was present but no longer parses means coercion lost data.
	if (any(not_missing & is.na(converted))) {
		return(x)
	}
	converted
}

#' Helper: Join results safely
#' @noRd
.join_results <- function(results_list) {
	if (length(results_list) == 0) return(dplyr::tibble(session = character()))
	if (length(results_list) == 1) return(results_list[[1]])
	
	results_list_renamed <- purrr::imap(results_list, function(df, name) {
		if (name == "shuffles") return(df)
		
		cols_to_rename <- setdiff(names(df), "session")
		if (length(cols_to_rename) > 0) {
			new_names <- paste0(cols_to_rename, "_", name)
			names(df)[match(cols_to_rename, names(df))] <- new_names
		}
		return(df)
	})
	
	purrr::reduce(results_list_renamed, function(x, y) dplyr::full_join(x, y, by = "session"))
}

#' Helper: Extract items for survey
#' @noRd
.extract_items_for_survey <- function(structure, survey_name) {
	if (is.null(structure$units)) return(NULL)
	
	for (unit in structure$units) {
		if (unit$type == "Survey" && !is.null(unit$survey_data$name)) {
			if (trimws(unit$survey_data$name) == trimws(survey_name)) {
				items <- unit$survey_data$items
				if (is.null(items) || length(items) == 0) return(NULL)
				
				df <- dplyr::bind_rows(items)
				
				# If an item name appears multiple times, aggregate its choices
				if ("name" %in% names(df) && any(duplicated(df$name))) {
					df <- df %>%
						dplyr::group_by(.data$name) %>%
						dplyr::mutate(
							# Combine all fragmented choices into a single list
							choices = if ("choices" %in% names(.)) list(do.call(c, .data$choices)) else list(NULL)
						) %>%
						dplyr::slice(1) %>% # Keep only the first row for the core metadata
						dplyr::ungroup()
				}
				
				return(df)
			}
		}
	}
	return(NULL)
}

#' Processing Log Helper
#' @noRd
.log_action <- function(df, category, message) {
	history <- attr(df, "processing_history")
	if (is.null(history)) history <- list()
	
	entry <- list(
		timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
		category = category,
		message = message
	)
	history[[length(history) + 1]] <- entry
	
	attr(df, "processing_history") <- history
	df
}

#' Summarize Processing History
#' 
#' Prints a human-readable audit trail of all data cleaning steps.
#' 
#' @param object A `formr_results` object.
#' @param ... Additional arguments passed to summary (ignored).
#' @return Invisibly `NULL`; called for its side effect of printing the processing audit trail.
#' @export
summary.formr_results <- function(object, ...) {
	history <- attr(object, "processing_history")
	
	if (is.null(history) || length(history) == 0) {
		cat("No processing history recorded.\n")
		return(invisible(NULL))
	}
	
	cat("=== Processing Audit Trail ===\n\n")
	categories <- unique(vapply(history, function(x) x$category, character(1)))
	
	for (category in categories) {
		cat(toupper(category), "\n")
		cat(paste0(rep("-", nchar(category)), collapse = ""), "\n")

		cat_entries <- Filter(function(x) x$category == category, history)
		for (entry in cat_entries) {
			cat("  - ", entry$message, "\n", sep = "")
		}
		cat("\n")
	}
	invisible(NULL)
}
