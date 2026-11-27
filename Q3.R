# ===== Exact column names =====
col_pov  <- "Poverty Rate - all persons"
col_emp  <- "Employment Rate"
col_earn <- "Average Hourly Earnings"
col_mort <- "Age standardized Mortality Rate of Deaths due to Major Respiratory diseases such as heart disease, hypertension, and hypertensive renal disease"

# ===== Export histograms for ALL numeric columns (overwrite each run) =====
num_data <- dataFile[sapply(dataFile, is.numeric)]
for (col in names(num_data)) {
  file_name <- paste0("hist_", gsub("[^A-Za-z0-9]+", "_", col), ".png")
  png(file_name, width = 3000, height = 2000, res = 300)
  hist(num_data[[col]],
       main = paste("Histogram of", col),
       xlab = col,
       col = "lightblue",
       border = "white")
  dev.off()
}

# ===== Scatter + best-fit line 1: Hourly Earnings vs Poverty Rate =====
df1 <- dataFile[, c(col_earn, col_pov)]
df1 <- df1[complete.cases(df1), ]
fit1 <- lm(df1[[col_pov]] ~ df1[[col_earn]])

png("scatter_hourly_earnings_vs_poverty_rate_lr.png", width = 3000, height = 2000, res = 300)
plot(df1[[col_earn]],
     df1[[col_pov]],
     main = paste(col_earn, "vs", col_pov),
     xlab = col_earn,
     ylab = col_pov,
     pch = 19,
     col = "darkblue")
abline(fit1, lwd = 3, col = "red")
dev.off()

# ===== Scatter + best-fit line 2: Employment Rate vs Poverty Rate =====
df2 <- dataFile[, c(col_emp, col_pov)]
df2 <- df2[complete.cases(df2), ]
fit2 <- lm(df2[[col_pov]] ~ df2[[col_emp]])

png("scatter_employment_rate_vs_poverty_rate_lr.png", width = 3000, height = 2000, res = 300)
plot(df2[[col_emp]],
     df2[[col_pov]],
     main = paste(col_emp, "vs", col_pov),
     xlab = col_emp,
     ylab = col_pov,
     pch = 19,
     col = "darkblue")
abline(fit2, lwd = 3, col = "red")
dev.off()

# ===== Scatter + best-fit line 3: Employment Rate vs Mortality Rate =====
df3 <- dataFile[, c(col_emp, col_mort)]
df3 <- df3[complete.cases(df3), ]
fit3 <- lm(df3[[col_mort]] ~ df3[[col_emp]])

png("scatter_employment_rate_vs_mortality_rate_lr.png", width = 3000, height = 2000, res = 300)
plot(df3[[col_emp]],
     df3[[col_mort]],
     main = paste(col_emp, "vs", col_mort),
     xlab = col_emp,
     ylab = col_mort,
     pch = 19,
     col = "darkblue")
abline(fit3, lwd = 3, col = "red")
dev.off()

# ===== Scatter + best-fit line 4: Average Hourly Earnings vs Mortality Rate =====
df4 <- dataFile[, c(col_earn, col_mort)]
df4 <- df4[complete.cases(df4), ]
fit4 <- lm(df4[[col_mort]] ~ df4[[col_earn]])

png("scatter_average_hourly_earnings_vs_mortality_rate_lr.png", width = 3000, height = 2000, res = 300)
plot(df4[[col_earn]],
     df4[[col_mort]],
     main = paste(col_earn, "vs", col_mort),
     xlab = col_earn,
     ylab = col_mort,
     pch = 19,
     col = "darkblue")
abline(fit4, lwd = 3, col = "red")
dev.off()

# ===== Scatter + best-fit line 5: Poverty Rate vs Mortality Rate =====
df5 <- dataFile[, c(col_pov, col_mort)]
df5 <- df5[complete.cases(df5), ]
fit5 <- lm(df5[[col_mort]] ~ df5[[col_pov]])

png("scatter_poverty_rate_vs_mortality_rate_lr.png", width = 3000, height = 2000, res = 300)
plot(df5[[col_pov]],
     df5[[col_mort]],
     main = paste(col_pov, "vs", col_mort),
     xlab = col_pov,
     ylab = col_mort,
     pch = 19,
     col = "darkblue")
abline(fit5, lwd = 3, col = "red")
dev.off()