#' Check that the December event page loads its scores and venue.
#'
#' Run from the project root with `Rscript tests/test_dec26_page.R`.

page <- readLines("Events/2026-7/dec26.qmd", warn = FALSE)
chunk_start <- which(grepl("^event_date <- ", page))
chunk_end <- which(seq_along(page) > chunk_start & page == "```")[1]
summary_line <- page[grepl("^`\\{r\\} if \\(has_scores\\)", page)]

stopifnot(
  length(chunk_start) == 1L,
  length(summary_line) == 1L,
  'date: "2026-12-13"' %in% page
)

#' Evaluate the page's setup and summary against simulated event data.
#' @param event_scores Data frame returned by the mocked score loader.
#' @param event_venue Data frame returned by the mocked venue loader.
#' @return An environment containing the page's computed values.
check_page <- function(event_scores, event_venue) {
  env <- new.env(parent = globalenv())
  env$ymd <- function(x) as.Date(as.character(x), format = "%Y%m%d")
  env$load_archer_scores <- function(date) {
    stopifnot(date == as.Date("2026-12-13"))
    event_scores
  }
  env$venue <- function(date) {
    stopifnot(date == as.Date("2026-12-13"))
    event_venue
  }
  env$n_distinct <- function(x) length(unique(x))
  env$as.english <- as.character
  env$str_to_title <- identity
  env$tibble <- function() data.frame()
  eval(parse(text = page[chunk_start:(chunk_end - 1L)]), envir = env)
  env$summary <- eval(parse(text = sub("`$", "", sub("^`\\{r\\} ", "", summary_line))), envir = env)
  env
}

scores <- data.frame(club = c("Glasgow", "Glasgow", "Linwood"))
event_venue <- data.frame(location = "Test venue", town = "Test town",
                          w3w = "one.two.three", postcode = "TEST")
populated <- check_page(scores, event_venue)
stopifnot(
  identical(populated$scores, scores),
  populated$venue_name == "Test venue",
  populated$has_scores,
  populated$num_teams == 2L,
  grepl("2 teams took part", populated$summary, fixed = TRUE)
)

empty <- check_page(scores[0, , drop = FALSE], event_venue[0, , drop = FALSE])
stopifnot(
  !empty$has_scores,
  empty$venue_name == "Eastwood High School",
  empty$summary == "Scores have not yet been recorded for this event."
)

stopifnot(
  all(c("### Ladies Compound", "## Giffnock", "## UWS") %in% page),
  any(grepl("score_table\\('Compound', 'Ladies', scores", page)),
  any(grepl('club_scores\\("Giffnock", scores\\)', page)),
  any(grepl('club_scores\\("UWS", scores\\)', page))
)
