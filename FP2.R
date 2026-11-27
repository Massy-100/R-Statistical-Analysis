# ----- Plot Mortality vs Earnings -----
png("mortality_vs_earnings.png", width = 3000, height = 2000, res = 300)  # high-res PNG

visreg(fit4, "earnings",
       main="Mortality vs Earnings (adjusted for Employment)",
       xlab="Average Hourly Earnings",
       ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))

dev.off()  # finish saving the file

# ======================================================
# Multivariate Regression Models: Mortality vs Predictors
# ======================================================

# ----- Libraries -----
library(visreg)

# ----- Column Names -----
col_earn <- "Average Hourly Earnings"
col_emp  <- "Employment Rate"
col_pov  <- "Poverty Rate - all persons"
col_mort <- "Age standardized Mortality Rate of Deaths due to Major Respiratory diseases such as heart disease, hypertension, and hypertensive renal disease"

# ----- Prepare data -----
df <- dataFile[, c(col_earn, col_emp, col_pov, col_mort)]
df <- df[complete.cases(df), ]  # remove rows with NAs

# Rename for simplicity
colnames(df) <- c("earnings", "employment", "poverty", "mortality")

# Ensure numeric
df$earnings   <- as.numeric(df$earnings)
df$employment <- as.numeric(df$employment)
df$poverty    <- as.numeric(df$poverty)
df$mortality  <- as.numeric(df$mortality)

# ======================================================
# Model 4: Mortality ~ Earnings + Employment
# ======================================================
fit4 <- lm(mortality ~ earnings + employment, data = df)
summary(fit4)

# Plot and save PNGs
png("model4_mortality_vs_earnings.png", width=3000, height=2000, res=300)
visreg(fit4, "earnings",
       main="Model 4: Mortality vs Earnings (adjusted for Employment)",
       xlab="Average Hourly Earnings", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()

png("model4_mortality_vs_employment.png", width=3000, height=2000, res=300)
visreg(fit4, "employment",
       main="Model 4: Mortality vs Employment (adjusted for Earnings)",
       xlab="Employment Rate", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()


# ======================================================
# Model 5: Mortality ~ Employment + Poverty
# ======================================================
fit5 <- lm(mortality ~ employment + poverty, data = df)
summary(fit5)

png("model5_mortality_vs_employment.png", width=3000, height=2000, res=300)
visreg(fit5, "employment",
       main="Model 5: Mortality vs Employment (adjusted for Poverty)",
       xlab="Employment Rate", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()

png("model5_mortality_vs_poverty.png", width=3000, height=2000, res=300)
visreg(fit5, "poverty",
       main="Model 5: Mortality vs Poverty (adjusted for Employment)",
       xlab="Poverty Rate", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()


# ======================================================
# Model 6: Mortality ~ Earnings + Poverty
# ======================================================
fit6 <- lm(mortality ~ earnings + poverty, data = df)
summary(fit6)

png("model6_mortality_vs_earnings.png", width=3000, height=2000, res=300)
visreg(fit6, "earnings",
       main="Model 6: Mortality vs Earnings (adjusted for Poverty)",
       xlab="Average Hourly Earnings", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()

png("model6_mortality_vs_poverty.png", width=3000, height=2000, res=300)
visreg(fit6, "poverty",
       main="Model 6: Mortality vs Poverty (adjusted for Earnings)",
       xlab="Poverty Rate", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()


# ======================================================
# Model 7: Mortality ~ Earnings + Employment + Poverty
# ======================================================
fit7 <- lm(mortality ~ earnings + employment + poverty, data = df)
summary(fit7)

png("model7_mortality_vs_earnings.png", width=3000, height=2000, res=300)
visreg(fit7, "earnings",
       main="Model 7: Mortality vs Earnings (adjusted for Employment & Poverty)",
       xlab="Average Hourly Earnings", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()

png("model7_mortality_vs_employment.png", width=3000, height=2000, res=300)
visreg(fit7, "employment",
       main="Model 7: Mortality vs Employment (adjusted for Earnings & Poverty)",
       xlab="Employment Rate", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()

png("model7_mortality_vs_poverty.png", width=3000, height=2000, res=300)
visreg(fit7, "poverty",
       main="Model 7: Mortality vs Poverty (adjusted for Earnings & Employment)",
       xlab="Poverty Rate", ylab="Mortality Rate",
       line.par=list(col="red", lwd=2),
       points.par=list(col="blue", pch=19))
dev.off()