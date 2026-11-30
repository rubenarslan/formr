# Running R Inside Your formr Study

``` r

library(formr)
```

If you haven’t already, read the [Getting
Started](https://rubenarslan.github.io/formr/articles/getting-started.md)
guide for authentication basics.

Most code in this vignette is meant to be **pasted into a formr study**
(a calculate item, a condition or a label), where the server injects the
run context and credentials. Those snippets are shown but not executed
here. The local helper functions
([`current()`](https://rubenarslan.github.io/formr/reference/current.md),
[`first()`](https://rubenarslan.github.io/formr/reference/first.md),
[`last()`](https://rubenarslan.github.io/formr/reference/last.md), and
JSON parsing), however, run anywhere — and are executed below.

## 1. Why Run R Inside Your Study?

Running R code inside your formr study has always been possible —
calculate items, showif conditions, and inline labels can already draw
on the current participant’s own data. The V1 API **broadens** this to
data from *other* participants. A calculate item can now ask “what did
everyone else answer?” and branch, display, or store based on the
answer. Here is what becomes possible:

- **Adapt in real time.** Check what other participants have answered so
  far and branch, skip, or compute norms on the fly.
- **Balance experimental groups automatically.** Count participants per
  condition and route each new participant to the smaller cell, without
  manual intervention.
- **Synchronise participants.** Check how many people have arrived and
  advance a whole cohort at once — enabling live dyadic tasks, focus
  groups, or team exercises inside an asynchronous survey framework.

All of these patterns are built on the same small set of tools:
authentication, context variables, and a single data-fetching function.
The walkthroughs in §4–§7 show each pattern from start to finish.

These are just starting points — since you can run arbitrary R code, any
server-side logic that benefits from cross-session data or further API
functions is fair game.

## 2. Where the API Code Goes

API calls work in the R code that formr runs for a participant: an
item’s `value` (e.g. a calculate item) or `showif`, a Skip Forward or
Skip Backward condition, a Pause’s *relative to*, item and choice
labels, the feedback text of a Stop point or Page, an email body, and
the run’s overview script. They do **not** work in email subjects or
push notifications, which formr renders as plain text (see §3). Three of
these places are shown below.

### A. Calculate Items

A calculate item evaluates the R code in its `value` column and stores
the result with the participant’s answers, where showifs, labels,
conditions and later modules can use it. If the code depends on answers
from the same survey, put the calculate item in the last row, after the
last submit button.

``` r

# Inside a calculate item's "value" field:
formr_api_authenticate()

quiz <- formr_api_fetch_results(surveys = "quiz", item_names = "score")
if (!is.data.frame(quiz)) quiz <- quiz$quiz   # see "Fetching Data" in §3
mean(quiz$score, na.rm = TRUE)
```

Use calculate items for any logic that needs cross-session data:
computing norms, generating tokens, processing JSON, or counting
participants per experimental cell.

### B. Inline R in Labels (Display + Fetch)

Labels render text and plots to the participant. They can call API
functions just like calculate items —
[`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md)
and
[`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md)
work here too.

``` r

# In a note item's label — fetch and display in one step:
# ```{r, echo=FALSE, results='asis'}
# formr_api_authenticate()
# scores <- formr_api_fetch_results(surveys = "burnout",
#   item_names = "engagement")
# if (!is.data.frame(scores)) scores <- scores$burnout
# cat("The sample mean is ", mean(scores$engagement, na.rm = TRUE), ".")
# ```
```

Use `echo=FALSE` to hide the code and `results='asis'` to print raw
output. You can also render `ggplot2` charts this way (see the Group
Norms walkthrough in §5).

As a style choice, you can separate fetch logic into a calculate item
and keep labels minimal — this makes studies easier to debug. But
nothing prevents you from doing both in one label, as the Group Norms
walkthrough in §5 does.

### C. Inline R in Choices (Display)

Choice labels can also display dynamic content, useful when a dropdown
menu should reflect live database contents.

``` r

# Inside a mc_multiple choice option's label — fetch and display in one step:
# ```{r}
# formr_api_authenticate()
# posts <- formr_api_fetch_results(surveys = "forum", item_names = "title")
# if (!is.data.frame(posts)) posts <- posts$forum
# posts$title[which.max(posts$created)]
# ```
```

## 3. Your Toolkit

Every piece of server-side R code needs the same few ingredients.

### Authentication

Inside a run, credentials are injected automatically. Just call:

``` r

formr_api_authenticate()
```

Before formr sends a piece of R code to OpenCPU, it looks for a call to
`formr_api_authenticate(` in that code. If it finds one, and the study
owner’s account has API access (admin level 2), it creates a temporary
token for that account and sets `.formr$access_token`, `.formr$host` and
`.formr$run_name`, which
[`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md)
picks up when called without arguments.

- **The study owner needs API access.** Without it, formr creates no
  token, and R stops with “No credentials found. Use formr_store_keys()
  or provide arguments.” Storing keys doesn’t help there: ask the
  administrators of your formr instance to give the owner’s account API
  access.
- **Write the call in the code that uses the data.** formr only looks at
  the code of the item, condition or text itself. If
  [`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md)
  appears only inside a function defined in the study’s R Functions, no
  token is created and the call fails. Functions from R Functions can
  still use the API, as long as the code that calls them also calls
  [`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md).
- **Not in email subjects or push notifications.** A subject, and a push
  notification’s title and message, are rendered as plain text without a
  token. Put API code in the email body, or compute the value in a
  calculate item beforehand.
- **What the token can do.** It works for the current run only, with the
  scopes `user:read`, `session:read`, `session:write`, `run:read` and
  `data:read`: your code can read the run’s structure, sessions and
  results, and move participants with
  [`formr_api_session_action()`](https://rubenarslan.github.io/formr/reference/formr_api_session_action.md),
  but it cannot change modules, settings, surveys or files.
- **How long it lasts.** At most 180 seconds (OpenCPU’s time limit for
  one request), and formr deletes it as soon as the request is answered.
  The next item, condition or page gets a token of its own, so each of
  them calls
  [`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md)
  again.

### Run Context

These hidden variables are available inside a run:

| Variable | What it holds |
|----|----|
| `.formr$run_name` | The name of the current run (e.g. `"daily_diary"`). Set together with the token, so only in code that calls [`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md). The results functions use it as their default `run_name`; pass it to [`formr_api_sessions()`](https://rubenarslan.github.io/formr/reference/formr_api_sessions.md) yourself. |
| `.formr$nr_of_participants` | How many sessions the run has: everyone who has opened the study, including test sessions, people who left after the first page, and the current participant. Needs no API call. |
| `survey_run_sessions$session` | The current participant’s session code |

``` r

run_name <- .formr$run_name
user_session <- survey_run_sessions$session
```

Use these to fetch the right data and associate new data with the right
session, making your code portable across runs.

### Fetching Data from Other Surveys

The function for reading data *from within a run* is
[`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md).
It differs from
[`formr_api_results()`](https://rubenarslan.github.io/formr/reference/formr_api_results.md)
in important ways:

|  | [`formr_api_results()`](https://rubenarslan.github.io/formr/reference/formr_api_results.md) | [`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md) |
|----|----|----|
| Requests to the server | 3 (structure, sessions, results) | 1 |
| Removes test sessions | Yes (by default) | No |
| Auto-reverses items | Yes | No |
| Auto-computes scales | Yes | No |
| Default `run_name` | `.formr$run_name` | `.formr$run_name` |
| Default `join` | `TRUE` | `FALSE` |

Inside a run,
[`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md)
is usually the better choice: one request instead of three, and raw data
without transformations is safer when you process it yourself.

[`formr_api_results()`](https://rubenarslan.github.io/formr/reference/formr_api_results.md)
drops test sessions because `remove_test_sessions = TRUE` by default. It
drops every session marked as a test session and, in addition, every
session whose code contains `"XXX"`. formr gives test sessions such
codes, but participants you add with *New Named User* get them too, so
they are dropped as well. If you use named users, set
`remove_test_sessions = FALSE` and remove the test sessions that
[`formr_api_sessions()`](https://rubenarslan.github.io/formr/reference/formr_api_sessions.md)
lists instead (see §8).

**What comes back.** Name the survey and the items you need:

``` r

scores <- formr_api_fetch_results(surveys = "burnout", item_names = "engagement")
if (!is.data.frame(scores)) scores <- scores$burnout
scores$engagement
```

The server sends one table per survey: the ones you name in `surveys`,
or every survey in the run if you name none (those without the requested
items come back empty). Once anyone has passed a Shuffle, it also sends
a table of Shuffle assignments. What you get in R depends on how many
tables arrive:

- With `join = FALSE` (the default), a single tibble if only one survey
  table came back and the run has no Shuffle assignments, and otherwise
  a named list with one tibble per survey (plus `shuffles`). The second
  line above picks the survey’s table in either case.
- With `join = TRUE`, one tibble joined by `session`. Whenever more than
  one table came back, including the Shuffle table, **every** column
  except `session` gets the survey’s name as a suffix: `engagement`
  becomes `engagement_burnout` and `created` becomes `created_burnout`.
  If you name one survey, as above, this happens once anyone has passed
  a Shuffle; if you name none, as soon as the run has a second survey.
  `scores$engagement` is then `NULL`.

Each survey table has a row for each time a participant was given that
survey (a diary filled out 14 times gives 14 rows with the same
`session`), with the columns `session`, `created`, `current_position`
and the items you asked for. Items a participant hasn’t answered yet are
`NA`, and test sessions are included. Always specify `item_names` to
keep requests fast.

### The `current()` Shorthand

In showif conditions and value expressions, formr repeats items within a
session. The helper `current(x)` returns the **most recent submission**
of an item — the last element of the vector, which is always the current
session’s value:

``` r

# formr repeats items within a session; current() returns the latest value.
# Here is a participant's history of one menu item across repeats:
choice_history <- c("option_a", "option_b", "option_a")
current(choice_history)                 # the current (most recent) selection
#> [1] "option_a"

# In a showif you would compare it directly, e.g.:
current(choice_history) == "option_a"   # TRUE
#> [1] TRUE

# first() and last() are siblings that drop missing values by default:
first(c(NA, 2, 3))   # 2
#> [1] 2
last(c(1, 2, NA))    # 2
#> [1] 2
```

This is cleaner than the equivalent base-R `x[length(x)]` pattern and
makes your intent explicit. See
[`?current`](https://rubenarslan.github.io/formr/reference/current.md)
for details.

------------------------------------------------------------------------

## 4. Walkthrough: Participant Counter

The simplest complete example: greet each participant by their number in
the study, using cross-session data.

### Run Structure

| Position | Type | Name | What it does |
|----|----|----|----|
| 10 | Survey | `register` | Collects participant’s name; its last row, after the last submit button, is a calculate item `participant_number` |
| 20 | Survey | `welcome` | Shows “You are participant \#N” |

### Calculate item: `participant_number`

``` r

formr_api_authenticate()

registered <- formr_api_fetch_results(surveys = "register", item_names = "name")
if (!is.data.frame(registered)) registered <- registered$register

sum(!is.na(registered$name))
```

This counts everyone who has entered a name so far. The current
participant is included, because their name is saved before the
calculate item after the submit button runs, and so are test sessions.
Two participants who submit at the same moment can get the same number.

### Survey: `welcome`

A note item with this label:

``` r

# ```{r, echo=FALSE, results='asis'}
# cat("## Welcome, Participant #", register$participant_number, "\n\n", sep = "")
# cat("Please proceed with the study.")
# ```
```

If a rough number is enough, you don’t need the API. A label can show
how many sessions the run has:

``` r

# In a note item's label:
# You are one of `r .formr$nr_of_participants` people in this study so far.
```

`.formr$nr_of_participants` counts everyone who has opened the study —
test sessions, people who never got past the first page, and the current
participant — so it runs ahead of the number of people who registered.

## 5. Walkthrough: Real-Time Group Norms

**Problem:** A single score tells a participant nothing. Showing how
they compare to the current sample (descriptive norms) increases
engagement and provides real value.

**Research context example:** Occupational burnout surveys where
participants see their score plotted against the organisational
distribution in real time.

### Run Structure

| Position | Type | Name | What it does |
|----|----|----|----|
| 10 | Survey | `burnout` | Contains a regular item called `engagement` |
| 20 | Survey | `feedback` | Note item whose label fetches, plots, and displays |

The `burnout` survey has a regular item called `engagement` where the
participant enters their score. The feedback label does everything in
one step — no separate calculate item needed, no data stored between
units.

### Survey: `feedback` (label)

A note item whose label fetches all engagement scores via the API and
renders a ggplot comparing the current participant against the sample
distribution:

``` r

# ```{r, echo=FALSE, results='asis', fig.width=6, fig.height=3}
# library(ggplot2)
# formr_api_authenticate()
#
# # Fetch all participants' engagement scores (the current one's included)
# all_scores <- formr_api_fetch_results(surveys = "burnout",
#   item_names = "engagement")
# if (!is.data.frame(all_scores)) all_scores <- all_scores$burnout
#
# # Current participant's own score — local, no API needed
# my_engagement <- current(burnout$engagement)
#
# ggplot(all_scores, aes(x = engagement)) +
#   geom_density(fill = "grey70") +
#   geom_vline(xintercept = my_engagement, colour = "red", linewidth = 1) +
#   labs(
#     title = "Your engagement score vs. the organisation",
#     subtitle = paste0("Sample: ", sum(!is.na(all_scores$engagement)),
#       " answers"),
#     x = "Engagement", y = ""
#   ) +
#   theme_minimal()
# ```
```

Note two patterns worth reusing:

1.  The current participant’s own score (`current(burnout$engagement)`)
    is available locally from the session — no API roundtrip needed.
2.  The API call (`formr_api_fetch_results`) only fetches what the label
    cannot already see: *other* participants’ data. This is one
    roundtrip, one OpenCPU session, and nothing stored in the database
    beyond what the `burnout` survey already saves.

In the first days, the sample is a handful of people (and your test
sessions), so you may want to show the comparison only once there are,
say, 30 answers.

------------------------------------------------------------------------

## 6. Walkthrough: Dynamic Group Balancing

**Problem:** In field experiments, attrition often differs between
conditions. Static random assignment at the start produces unequal cell
sizes by the end. Manually monitoring and rebalancing is tedious and
error-prone.

**Solution:** Count the participants per condition on every new entry
and route the participant to the currently smaller group.

### Run Structure

Survey modules have no showif of their own; a run routes participants
with Skip Forward modules.

| Position | Type | Name | What it does |
|----|----|----|----|
| 10 | Survey | `intake` | Baseline demographics; its last row, after the last submit button, is a calculate item `condition` |
| 20 | Skip Forward |  | If `intake$condition == "B"`, jumps to position 50 |
| 30 | Survey | `intervention_a` | Treatment module A |
| 40 | Skip Forward |  | Condition `TRUE`: always jumps to position 60 |
| 50 | Survey | `intervention_b` | Treatment module B |
| 60 | Stop point |  | End of the study |

### Calculate item: `condition`

``` r

formr_api_authenticate()

# Everyone's condition so far (the current participant's is still empty)
intake_all <- formr_api_fetch_results(surveys = "intake", item_names = "condition")
if (!is.data.frame(intake_all)) intake_all <- intake_all$intake

n <- table(factor(intake_all$condition, levels = c("A", "B")))

# Assign to the smaller group; break ties randomly
sample(names(n)[n == min(n)], 1)
```

This counts everyone who got a condition, including people who dropped
out later and test sessions. Counting only those who finished would make
up for different drop-out, but then everyone who starts before the next
person finishes lands in the same group. And when the counts differ, the
order in which people arrive decides their group, not chance: if your
design needs random assignment, use a Shuffle.

------------------------------------------------------------------------

## 7. Walkthrough: Synchronising with a Waiting Room

**Problem:** Live dyadic tasks, focus groups, and team exercises require
multiple participants to start a module simultaneously. Asynchronous
survey frameworks let everyone progress at their own pace.

**Solution:** Hold early arrivals on a page that reloads itself, check
at every round how many people have arrived, and let the whole cohort go
on once there are enough.

### Run Structure

| Position | Type | Name | What it does |
|----|----|----|----|
| 10 | Survey | `lobby` | Intake survey |
| 20 | Skip Forward |  | Jumps to position 50 once enough people are there (condition below) |
| 30 | Survey | `waiting_room` | A note (“Waiting for the others. This page reloads itself.”) and a `submit 10000` button |
| 40 | Skip Backward |  | Condition `TRUE`: always goes back to position 20 |
| 50 | Survey | `group_task` | The live interaction |

The waiting room’s submit item has the type `submit 10000`, so the page
submits itself after 10 seconds (10,000 ms). The Skip Backward at
position 40 then sends the participant back to the check at position 20.

### Skip Forward condition (position 20)

``` r

formr_api_authenticate()
people <- formr_api_sessions(.formr$run_name, limit = 10000)
sum(people$position >= 20) >= 4
```

Everyone who has reached position 20 counts, including someone who
closed the page while waiting. Test sessions count too, so you can try
the loop with a few test users and a lower number; add `testing = FALSE`
to
[`formr_api_sessions()`](https://rubenarslan.github.io/formr/reference/formr_api_sessions.md)
before the real thing. This holds back one group: once four people have
arrived, everyone after them goes straight on.

**Why 10 seconds and not 2?** Each round runs the Skip Forward’s R code
again, on OpenCPU and with an API request, for every participant who is
waiting. Four people waiting for ten minutes make 1,200 checks at a
2-second interval and 240 at 10 seconds. If your formr instance sets a
monthly compute limit, that time counts toward it, and when you reach
the limit formr makes all your studies private and switches off their
automated actions. So don’t make the interval much shorter than 10
seconds. If the wait can take hours or days, use a Pause with the same
code as its *relative to* instead, followed by an Email that invites
participants back.

### Starting the group yourself

You can also release the people who wait from your own computer, e.g. at
a fixed time, with
[`formr_api_session_action()`](https://rubenarslan.github.io/formr/reference/formr_api_session_action.md):

``` r

# On your own computer, not inside the study
formr_api_authenticate(host = "https://api.rforms.org", account = "my-study")

sessions <- formr_api_sessions("my-study", active = TRUE, limit = 10000)
waiting <- sessions$session[sessions$position %in% c(20, 30, 40)]

if (length(waiting) >= 2) {
  formr_api_session_action("my-study",
    session_codes = waiting, action = "move_to_position", position = 50)
  message("Released ", length(waiting), " participants to the group task.")
}
```

### Participant experience

1.  Complete the lobby survey.
2.  Land on the waiting room — the page submits itself every 10 seconds,
    keeping them in the loop.
3.  When enough participants have arrived (or you release them), the
    Skip Forward at position 20 lets them through to the live task.

------------------------------------------------------------------------

## 8. Patterns for Robust Code

The walkthroughs above keep code minimal for clarity. When you adapt
them to a real study, a few defensive habits will save you debugging
time — code running inside formr runs on the server and a single
unhandled error can break a participant’s flow.

**Handling JSON data.**

1.  **Storing several values:** A calculate item stores one value. For
    complex state that must survive across OpenCPU requests (e.g., a
    balancing matrix or network adjacency list), use
    `jsonlite::toJSON(x, auto_unbox = TRUE)` to store it as a JSON
    string, and
    [`jsonlite::fromJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)
    to read it back in a later calculate item.
2.  **Parsing responses:** Columns you fetch can contain JSON (e.g.,
    values you stored with `toJSON()`, or the records of data_quality
    items). Always wrap parsing in a `tryCatch`:

``` r

safe_parse_json <- function(x) {
  tryCatch(
    jsonlite::fromJSON(x),
    error = function(e) list()
  )
}

safe_parse_json('{"score": 5, "label": "high"}')   # parses to a list
#> $score
#> [1] 5
#> 
#> $label
#> [1] "high"
safe_parse_json("not valid json")                    # returns list(), no error
#> list()
```

**Guard against empty results.** Before processing fetched data, check
that it has rows:

``` r

quiz <- formr_api_fetch_results(surveys = "quiz", item_names = "score")
if (!is.data.frame(quiz)) quiz <- quiz$quiz

if (nrow(quiz) == 0 || all(is.na(quiz$score))) {
  result <- 0
} else {
  result <- max(quiz$score, na.rm = TRUE)
}
result
```

**Leave out test sessions.**
[`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md)
returns test sessions too. To count only real participants, ask for the
codes of the test sessions (one more request) and remove them:

``` r

test <- formr_api_sessions(.formr$run_name, testing = TRUE, limit = 10000)
quiz <- quiz[!quiz$session %in% test$session, ]
```

**Use `surveys` and `item_names`.** Always specify the survey and the
exact columns you need when calling
[`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md)
inside a run. This keeps requests fast, avoids pulling unnecessary data,
and keeps the column names predictable.

------------------------------------------------------------------------

## Next Steps

- The [Fetch & Process
  Results](https://rubenarslan.github.io/formr/articles/fetch-and-process-results.md)
  vignette covers the downstream analysis pipeline.
- The
  [`?formr_api_fetch_results`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md)
  and
  [`?formr_api_authenticate`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md)
  help pages have the full parameter details.
- See
  [`?.formr`](https://rubenarslan.github.io/formr/reference/dot-formr.md)
  for the hidden variables formr sets inside a run.
- See
  [`?current`](https://rubenarslan.github.io/formr/reference/current.md),
  [`?first`](https://rubenarslan.github.io/formr/reference/first.md),
  and [`?last`](https://rubenarslan.github.io/formr/reference/last.md)
  for the other shorthand helpers available inside a run.
