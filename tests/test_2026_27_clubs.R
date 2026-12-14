#' Check club tabs and Ladies Compound results on 2026–27 event pages.
#'
#' Run from the project root with `Rscript tests/test_2026_27_clubs.R`.
source("functions/utility_functions.R")

pages <- file.path("Events", "2026-7",
                   c("oct26.qmd", "nov26.qmd", "dec26.qmd",
                     "jan27.qmd", "feb27.qmd", "mar27.qmd"))
scores <- tibble::tibble(
  archer = c("Test Giffnock", "Test UWS", "Test Compound"),
  club = c("Giffnock", "UWS", "Glasgow"),
  bowstyle = c("Recurve", "Barebow", "Compound"),
  sex = c("Open", "Open", "Ladies"),
  score = c(500, 450, 550),
  hits = c(60, 59, 60),
  golds = c(10, 5, 20)
)

#' Evaluate one result section with or without event scores.
#' @param page Lines of a Quarto event page.
#' @param heading The exact section heading to locate.
#' @param has_scores Whether to exercise the populated or empty state.
#' @return The rendered table and captured output as text.
section_output <- function(page, heading, has_scores) {
  section <- which(page == heading)
  stopifnot(length(section) == 1L)
  start <- section + which(page[(section + 1L):length(page)] == "```{r}")[1L]
  end <- start + which(page[(start + 1L):length(page)] == "```")[1L]
  env <- new.env(parent = globalenv())
  env$scores <- scores
  env$has_scores <- has_scores
  output <- capture.output(result <- eval(parse(text = page[(start + 1L):(end - 1L)]), env))
  paste(c(output, result), collapse = "\n")
}

for (path in pages) {
  page <- readLines(path, warn = FALSE)
  compound <- section_output(page, "### Ladies Compound", TRUE)
  stopifnot(
    grepl("Test Compound", compound, fixed = TRUE),
    !grepl("Test Giffnock", compound, fixed = TRUE),
    grepl("No scores yet.", section_output(page, "### Ladies Compound", FALSE), fixed = TRUE)
  )
  for (club in c("Giffnock", "UWS")) {
    other_club <- setdiff(c("Giffnock", "UWS"), club)
    output <- section_output(page, paste("##", club), TRUE)
    stopifnot(
      grepl(paste("Test", club), output, fixed = TRUE),
      !grepl(paste("Test", other_club), output, fixed = TRUE),
      grepl("No scores yet.", section_output(page, paste("##", club), FALSE), fixed = TRUE)
    )
  }
}
