#' window_changing_values
#' @param window vector
#' @param threshold integer or floating point number
#'
#' @returns returns maximum difference in the window or baseline if nothing exceeded threshold
#' @export
#'
#' @examples  window_changing_values(c(1 2 3 4 -4 -2), 3)
#'
#'                   difference <- 1 - (2 3 4 -4 -2)
#'
#'                   difference <- c(-1 -2 -3 5 3)
#'
#'                   max_abs <- 5
#'
#'                   if (max_abs >= 3){
#'                     return(max_abs)
#'                   }
#'
#'                   #here it return max_abs, if threshold would be 6, 1 would be returned
#'
#'
window_changing_values <- function(window, threshold) {
  #calculate difference between first value of window with the rest of the values
  difference <- window[1] - window[2:length(window)]

  #select maximum absolute value
  max_abs <- max(abs(difference))

  #if max is bigger then threshold, return max
  if (max_abs >= threshold) {
    return(max_abs)
  }
  #else return windows first element (baseline)
  else {
    return(window[1])
  }


}









#' acceleration_binary
#'
#' @param window vector
#'
#' @returns -1 or 1 if there is acceleration or not
#' @export
#'
#' @examples  acceleration_binary(c(2, 3, 4, 5))  # 1
#'            acceleration_binary(c(5, 4, 3, 2))  # -1

acceleration_binary <- function(window) {

  #if acceleration increases return +1
  if (window[1] > tail(window, n = 1)) {
    return(+1)
  }
  #else return -1 as no acceleration is happening
  else  {
    return(-1)
  }

}









#' sliding_window
#'
#' @param data datframe
#' @param windowsize window size for sliding window
#' @param threshold integer or floating point number
#'
#' @returns
#' @export
#'
#' @examples
sliding_window <- function(data, windowsize, threshold) {
  #column on which sliding window should run through
  acceleration <- data$acceleration_raw

  #smoothed vector
  smoothed <- acceleration

  #binary vector
  binary <- integer(length(acceleration))

  #loop through each value in vector
  for (i in 1:length(acceleration)) {

    #define window: value of vector plus n_windowsize
    #check if there is enough values left for the window size
    #check if that difference is smaller of window size: if yes take missing values from the beginning of the vector
    if (i + windowsize - 1 <= length(acceleration)) {
      window <- acceleration[i:(i + windowsize - 1)]

    #if there is enough space for window: window is the vectors current value plus the next values of window size
    } else {
      needed <- windowsize - (length(acceleration) - i + 1)
      window <- c(acceleration[i:length(acceleration)], acceleration[1:needed])
    }


    #change value if it exceeds threshold
    smoothed[i] <- window_changing_values(window, threshold)

    #calculate acceleration binary
    binary[i] <- acceleration_binary(window)

  }

  #store result in separate window
  data$acceleration_filtered <- smoothed
  data$acceleration_binary <- binary

  return(data)

}




