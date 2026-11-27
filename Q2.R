library(rstudioapi)
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

dataFile <- read.csv("heart-disease.csv",
                     skip = 2,
                     fileEncoding = "UTF-8-BOM",
                     stringsAsFactors = FALSE,
                     check.names = FALSE)

dataFile <- dataFile[, !grepl("^Unnamed", names(dataFile))]
dataFile[] <- lapply(dataFile, function(x) type.convert(x, as.is = TRUE))

# ===== Histograms for all numeric columns =====
num_data <- dataFile[sapply(dataFile, is.numeric)]
for (col in names(num_data)) {
  hist(num_data[[col]],
       main = paste("Histogram of", col),
       xlab = col,
       col = "lightblue",
       border = "white")
}
