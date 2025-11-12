library(RWeka)

windowing <- function(data, window = 0.05, limit = 0.05){
  data <- as.data.frame(data)
  colnames(data)[ncol(data)] <- "Class"
  win_size <- (nrow(data) * window) |> round()
  limit <- (nrow(data) * limit) |> round()
  
  idx <- seq(nrow(data)) %in% sample(nrow(data), win_size)
  window <- data[idx,]
  remaining <- data[!idx,]
  
  iteration <- 0
  while(iteration == 0 | nrow(remaining) != 0){ #T
    iteration <- iteration + 1
    model <- RWeka::J48(Class~., window)
    
    pred <- predict(model, remaining)
    errors <- remaining$Class != pred
    exceptions <- remaining[errors,] 
    idx_exceptions <- row.names(exceptions)
    
    if (nrow(exceptions) == 0){
      break
    }
    
    if(length(idx_exceptions) > limit){
      idx_exceptions <- sample(idx_exceptions, limit)
    }
    
    selected_exceptions <- row.names(remaining) %in% idx_exceptions
    window <- rbind(window, remaining[selected_exceptions, ])
    remaining <- remaining[!selected_exceptions, ]
  }
  
  return(c("iterations" =  iteration, 
           "window" = list(row.names(window)),
           "model" = list(model)))
}
