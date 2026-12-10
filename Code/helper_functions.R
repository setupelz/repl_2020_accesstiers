# Helper sourced by Steps 1 and 2: mutate_cond(), a mutate() on the rows that
# satisfy a condition. Reads and writes nothing.

# This function is like dplyr::mutate but acts on rows satisfying the condition.
mutate_cond <- function(.data, condition, ..., envir = parent.frame()) {
  condition <- eval(substitute(condition), .data, envir)
  condition[is.na(condition)] = FALSE
  .data[condition, ] <- .data[condition, ] %>% mutate(...)
  .data
}