#' Verify season handicaps, threshold boundaries and historical page placement.
#'
#' Run from the project root with `Rscript tests/test_season_handicaps.R`.
source("functions/utility_functions.R")

#' Create scores for one archer in distinct events.
#' @param id Archer database identifier.
#' @param name Archer name.
#' @param bowstyle Archer bow style.
#' @param scores Event scores.
#' @return A data frame of event scores.
archer_scores <- function(id, name, bowstyle, scores) {
  data.frame(
    archer_id = id,
    event_id = seq_along(scores),
    archer = name,
    bowstyle = bowstyle,
    score = scores
  )
}

thresholds <- read.delim("data/handicaps.csv", check.names = FALSE, strip.white = TRUE)

scores <- dplyr::bind_rows(
  archer_scores(1, "Alun ap Rhisiart", "Recurve", c(600, 599, 598, 500)),
  archer_scores(2, "Amy Baker", "Compound", c(588, 586, 585, 550)),
  archer_scores(3, "Zoe Baker", "Barebow", c(600, 599, 0, NA)),
  archer_scores(4, "Sam Taylor", "Recurve", c(600, 599, 598)),
  archer_scores(5, "Sam Taylor", "Compound", c(588, 586, 586)),
  archer_scores(6, "Pat Young", "Recurve", c(550, 550, 550)),
  data.frame(archer_id = 7, event_id = c(1, 1, 2),
             archer = "Lee Zero", bowstyle = "Recurve", score = c(600, 599, 598))
)

result <- season_handicaps(scores, thresholds)

stopifnot(
  identical(names(result), c("Name", "Handicap")),
  identical(result$Name, c("Alun ap Rhisiart", "Amy Baker", "Sam Taylor", "Sam Taylor", "Pat Young")),
  identical(as.integer(result$Handicap), c(12L, 1L, 12L, 0L, 42L)),
  !any(result$Name %in% c("Zoe Baker", "Lee Zero"))
)

empty <- season_handicaps(scores[0, ], thresholds)
stopifnot(identical(names(empty), c("Name", "Handicap")), nrow(empty) == 0L)

below_range <- archer_scores(8, "Low Score", "Recurve", c(4, 4, 4))
stopifnot(inherits(try(season_handicaps(below_range, thresholds), silent = TRUE), "try-error"))

season_fixture <- dplyr::bind_rows(
  transform(archer_scores(11, "First Archer", "Recurve", c(600, 599, 598)),
            event_date = as.Date("2025-03-20") + 0:2),
  transform(archer_scores(12, "Second Archer", "Compound", c(588, 586, 585)),
            event_date = as.Date("2026-03-19") + 0:2),
  transform(archer_scores(13, "Current Archer", "Recurve", c(600, 599, 598)),
            event_date = as.Date("2026-10-18") + 0:2)
)
paths <- file.path("Events", c("2024-5", "2025-6"), "events.qmd")
expected_names <- c("First Archer", "Second Archer")

for (i in seq_along(paths)) {
  path <- paths[i]
  page <- readLines(path, warn = FALSE)
  handicap_heading <- which(page == "## Handicaps")
  progress_heading <- which(page == "## Progress charts")
  stopifnot(
    length(handicap_heading) == 1L,
    length(progress_heading) == 1L,
    handicap_heading < progress_heading,
    handicap_heading > max(which(grepl("^### Stage [0-9]+$", page))),
    any(grepl("season_handicaps\\(", page))
  )

  chunk_start <- handicap_heading + which(page[(handicap_heading + 1L):length(page)] == "```{r}")[1L]
  table_line <- chunk_start + which(grepl("^knitr::kable\\(", page[(chunk_start + 1L):length(page)]))[1L]
  page_env <- new.env(parent = globalenv())
  page_env$load_all_archer_scores <- function() season_fixture
  page_env$here <- file.path
  eval(parse(text = page[(chunk_start + 1L):(table_line - 1L)]), envir = page_env)
  page_table <- season_handicaps(page_env$season_scores, page_env$handicap_thresholds)
  stopifnot(identical(page_table$Name, expected_names[i]))
}

current_page <- readLines("Events/2026-7/events.qmd", warn = FALSE)
stopifnot(!any(grepl("season_handicaps\\(", current_page)))
