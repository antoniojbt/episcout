#' Generate a Wide-Format Summary Table for Multiple Variables
#'
#' This function creates a summary table for a dependent variable and one or more independent variables. It calculates frequencies, reshapes the data into a wide format, and adds totals and percentages dynamically.
#'
#' Percentages use rows with observed outcomes and complete grouping values.
#' Unused factor levels are retained. Groups with zero observed outcomes have
#' missing percentages.
#'
#' @param df A data frame containing the data to analyze.
#' @param dep_var A string specifying the dependent variable (column in `df`).
#' @param ind_vars A character vector specifying the independent variable(s) (columns in `df`).
#' @return A data frame summarizing the relationships between the dependent variable and the independent variable(s).
#' @examples
#' # Example dataset
#' set.seed(42)
#' test_data <- data.frame(
#'   Outcome = sample(c("Yes", "No"), 100, replace = TRUE),
#'   Group = sample(c("A", "B", "C"), 100, replace = TRUE),
#'   Gender = sample(c("Male", "Female"), 100, replace = TRUE)
#' )
#'
#' # Generate a summary table
#' result <- epi_stats_contingency_nxn(test_data, dep_var = "Outcome", ind_vars = c("Group", "Gender"))
#' print(result)
#'
#' @importFrom tidyr pivot_wider
#' @importFrom stats xtabs
#' @importFrom stats reformulate ftable
#' @export
epi_stats_contingency_nxn <- function(df, dep_var, ind_vars) {
  if (!length(ind_vars) || anyDuplicated(c(dep_var, ind_vars)) ||
        !all(c(dep_var, ind_vars) %in% names(df))) {
    stop("All specified variables must exist in the data frame and be distinct.", call. = FALSE)
  }
  outcome <- df[[dep_var]]
  categories <- if (is.factor(outcome)) levels(outcome) else unique(as.character(outcome[!is.na(outcome)]))
  percent_names <- paste0("perc_", categories)
  if (anyDuplicated(c(ind_vars, categories, "total", percent_names))) {
    stop("Categories conflict with output column names.", call. = FALSE)
  }

  groups <- as.data.frame(df[ind_vars])
  if (!length(categories)) {
    result <- unique(groups[stats::complete.cases(groups), , drop = FALSE])
    result$total <- rep(0, nrow(result))
    return(result)
  }
  groups[[dep_var]] <- factor(as.character(outcome), levels = categories)
  counts <- do.call(table, list(groups, dnn = names(groups)))
  grid <- expand.grid(dimnames(counts)[ind_vars], stringsAsFactors = TRUE)
  counts <- matrix(as.integer(counts), nrow = nrow(grid), ncol = length(categories))
  grid[categories] <- as.data.frame(counts)
  grid$total <- rowSums(counts)
  denominators <- replace(grid$total, grid$total == 0, NA_real_)
  grid[percent_names] <- as.data.frame(round(100 * counts / denominators, 2))
  tibble::as_tibble(grid[order(grid[[percent_names[[1L]]]], decreasing = TRUE), , drop = FALSE])
}
