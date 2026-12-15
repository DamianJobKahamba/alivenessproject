# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$housing <- relevel(d$housing, ref = "Stable")
d$insurance <- relevel(d$insurance, ref = "Medicaid / Medicare")
d$food <- relevel(d$food, ref = "No")
fit <- glm(suppressed_12m ~ housing + insurance + food + scale(age) + scale(care_visits) + scale(baseline_vl) + scale(missed_appts), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$suppressed_12m == 1); n0 <- sum(d$suppressed_12m == 0)
cat("AUC:", round((sum(r[d$suppressed_12m == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
