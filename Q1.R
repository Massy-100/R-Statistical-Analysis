library(rstudioapi)
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

get_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}


data <- read.csv(
  "heart-disease.csv",
  skip = 2,
  fileEncoding = "UTF-8-BOM",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

data <- data[, !grepl("^Unnamed", names(data))]
data[] <- lapply(data, function(x) type.convert(x, as.is = TRUE))

numeric_data <- data[sapply(data, is.numeric)]

Summary_stats <- data.frame(
  Mean   = sapply(numeric_data, function(x) mean(x, na.rm = TRUE)),
  Sum    = sapply(numeric_data, function(x) sum(x,  na.rm = TRUE)),
  SD     = sapply(numeric_data, function(x) sd(x,   na.rm = TRUE)),
  median = sapply(numeric_data, function(x) median(x, na.rm = TRUE)),
  Var    = sapply(numeric_data, function(x) var(x,  na.rm = TRUE)),
  Length = sapply(numeric_data, function(x) length(x)),
  Mode   = sapply(numeric_data, get_mode),
  stringsAsFactors = FALSE
)

rownames(Summary_stats) <- names(numeric_data)

Summary_stats