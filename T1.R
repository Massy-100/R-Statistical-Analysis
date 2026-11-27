library(rstudioapi)
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

#Produce the summary statistics:
#the mean of each variable,
#sandard deviation of each variable,
#minimum and maximum values of each variable.

data <- read.csv("data_for_ontario.csv",
                 skip = 1,
                 fileEncoding = "UTF-8-BOM",
                 stringsAsFactors = FALSE,
                 check.names = FALSE
)

data <- data[, !grepl("^Unnamed", names(data))]
data[] <- lapply(data, function(x) type.convert(x, as.is = TRUE))

numeric_data <- data[sapply(data, is.numeric)]

Summary_stats <- data.frame(
  Mean   = sapply(numeric_data, function(x) mean(x, na.rm = TRUE)),
  SD     = sapply(numeric_data, function(x) sd(x,   na.rm = TRUE)),
  median = sapply(numeric_data, function(x) median(x, na.rm = TRUE)),
  Length = sapply(numeric_data, function(x) length(x)),
  
)


#rownames(Summary_stats) <- names(numeric_data)

Summary_stats