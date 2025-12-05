
#' Title
#'
#' @param path
#'
#' @returns
#' @export
#'
#' @examples
display_data_function <- function (path) {
  #load file
  data <- read.csv(path)

  #change time to POSIXct
  data$time <- as.POSIXct(data$time)

  #calculate acceleration
  euclidean_norm <- sqrt(data$x^2 + data$y^2 + data$z^2)

  #store acceleration in separate column
  data$acceleration_raw <- euclidean_norm

  #return data
  return(data)
}
