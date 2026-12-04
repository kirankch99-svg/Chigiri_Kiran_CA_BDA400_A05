crossover <- function(arr1, arr2) {
  
  if(length(arr1) != length(arr2)) {
    stop("Both arrays should have same length")
  }
  
  crossover_signals <-
    rep("None", length(arr1))
  
  for(i in 2:length(arr1)) {
    
    if(arr1[i] > arr2[i] &&
       arr1[i-1] <= arr2[i-1]) {
      
      crossover_signals[i] <- "Up"
      
    } else if(arr1[i] < arr2[i] &&
              arr1[i-1] >= arr2[i-1]) {
      
      crossover_signals[i] <- "Down"
    }short_ma <- c(10, 12, 14, 16, 18)
long_ma  <- c(11, 11, 13, 15, 17)

crossover(short_ma, long_ma)

  }
  
  return(crossover_signals)
}
