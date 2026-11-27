#Multivariate Regression Models
#Model 4: Heart disease rate regressed on average hourly earnings and employment rate
#Model 5: Heart disease rate regressed on employment rate and poverty rate
#Model 6: Heart disease rate regressed on average hourly earnings and poverty rate this is my code
#Model 7: Heart disease rate regressed on average hourly earnings, employment rate, and poverty rate

df <- data.frame(
  mortality  = dataFile[[col_mort]],
  earnings   = dataFile[[col_earn]],
  employment = dataFile[[col_emp]],
  poverty    = dataFile[[col_pov]]
)

df <- df[complete.cases(df), ]


model4 <- lm(mortality ~ earnings + employment, data = df)
summary(model4)

model5 <- lm(mortality ~ employment + poverty, data = df)
summary(model5)

model6 <- lm(mortality ~ earnings + poverty, data = df)
summary(model6)

model7 <- lm(mortality ~ earnings + employment + poverty, data = df)
summary(model7) 

