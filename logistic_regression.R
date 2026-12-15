# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$language <- relevel(d$language, ref = "English")
d$referral_type <- relevel(d$referral_type, ref = "Medical")
d$source <- relevel(d$source, ref = "Testing event")
d$insurance <- relevel(d$insurance, ref = "Insured")
fit <- glm(referral_completed_30d ~ language + referral_type + source + insurance + scale(age) + scale(contacts_2wk), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$referral_completed_30d == 1); n0 <- sum(d$referral_completed_30d == 0)
cat("AUC:", round((sum(r[d$referral_completed_30d == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
