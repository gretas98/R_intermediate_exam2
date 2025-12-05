library("ggplot2")

#' Title
#'
#' @param data dataframe
#' @param column_of_interest define as string your column of interest
#'
#' @returns Simple line plot with x as time and y as your column of interest
#' @export
#'
#' @examples
#' # Create example data
#' example_data <- data.frame(
#'   time = 1:10,
#'   acceleration = rnorm(10),
#' )
#'
#' # Plot the acceleration column
#' plot_results(example_data, "acceleration")

plot_results <- function(data, column_of_interest) {
  ggplot(data = data, aes_string(x = "time", y = column_of_interest)) +
    geom_line() +
    theme_classic()

}

