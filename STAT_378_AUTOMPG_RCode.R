d <- cars[complete.cases(cars), ]
cat("Complete vehicle records:", nrow(d), "\n")
d$origin <- factor(d$origin, levels = 1:3, labels = c("USA", "Europe", "Japan"))
d$cyl_group <- relevel(factor(d$cylinders), ref = "4")
d$W <- (d$weight - 3000) / 1000
d$H <- (d$horsepower - 100) / 50
d$T <- d$model_year - 76

print(summary(d[c("mpg", "weight", "horsepower", "model_year")]))
print(table(d$origin))
print(table(d$cyl_group))
numeric_cols <- c("mpg", "weight", "cylinders", "displacement", "horsepower",
                  "acceleration", "model_year")
print(round(cor(d[numeric_cols]), 3))

fig_dir <- "auto_mpg_figures"
dir.create(fig_dir, showWarnings = FALSE)
dot_col <- adjustcolor("#27617A", alpha.f = 0.55)
trend_col <- "#A84228"

pdf(file.path(fig_dir, "01_mpg_vs_weight.pdf"), width = 7, height = 3.65)
par(mar = c(4.2, 4.5, 0.8, 0.9), las = 1)
plot(mpg ~ weight, d, pch = 19, cex = 0.75, col = dot_col,
     xlab = "Vehicle weight (lb)", ylab = "City-cycle fuel economy (MPG)")
lines(lowess(d$weight, d$mpg), col = trend_col, lwd = 2.5)
legend("topright", legend = "LOWESS smooth", col = trend_col, lwd = 2.5, bty = "n")
invisible(dev.off())

pdf(file.path(fig_dir, "03_exploratory_pairs.pdf"), width = 8, height = 8)
pairs(d[numeric_cols], pch = 19, cex = 0.4, col = dot_col,
      labels = c("MPG", "Weight", "Cylinders", "Displacement", "Horsepower",
                 "Acceleration time", "Model year"))
invisible(dev.off())

# Baseline screen: treat cylinders as a count solely for simple numeric VIFs.
baseline_raw <- lm(mpg ~ W + T + origin + cylinders + displacement +
                     H + acceleration, data = d)
design <- as.data.frame(model.matrix(baseline_raw)[, -1])
vif <- vapply(names(design), function(term) {
  others <- setdiff(names(design), term)
  auxiliary <- lm(reformulate(others, response = term), data = design)
  1 / (1 - summary(auxiliary)$r.squared)
}, numeric(1))
print(round(vif[c("W", "cylinders", "displacement", "H", "acceleration")], 2))

straight <- lm(log(mpg) ~ W + H + T + origin + cyl_group + acceleration, data = d)
core <- lm(log(mpg) ~ W + H + I(H^2) + T + I(T^2) + origin, data = d)
final <- update(core, . ~ . + cyl_group + acceleration)
with_displacement <- update(final, . ~ . + displacement)
with_weight_square <- update(final, . ~ . + I(W^2))
raw_same_inputs <- update(final, mpg ~ .)
# Compare nested fits with the Fisher-Snedecor test, on the same response scale.
print(anova(straight, final))
print(anova(core, final))
print(anova(final, with_displacement))
print(anova(final, with_weight_square))
print(AIC(straight, core, final, with_displacement, with_weight_square))
print(BIC(straight, core, final, with_displacement, with_weight_square))
# Test whole groups, keeping the linear term whenever its square is present.
print(anova(update(final, . ~ . - origin), final))
print(anova(update(final, . ~ . - cyl_group), final))
print(anova(update(final, . ~ . - H - I(H^2)), final))
print(anova(update(final, . ~ . - T - I(T^2)), final))


fit_summary <- summary(final)
print(fit_summary)
overall <- fit_summary$fstatistic
print(overall)
print(pf(overall[1], overall[2], overall[3], lower.tail = FALSE))
ci <- confint(final)
print(ci)
# H and T contrasts are symmetric about their centers, so their squares cancel.
terms <- c("W", "H", "T", "originEurope", "originJapan", "acceleration")
percent <- 100 * expm1(cbind(Estimate = coef(final), ci)[terms, ])
print(round(percent, 2))
# 1975 to 1977 spans two years, equally spaced around 1976.
print(round(100 * expm1(2 * c(Estimate = coef(final)[["T"]], ci["T", ])), 2))

# Four equally sized groups ordered by fitted values.
quartile_sd <- function(model) {
  group <- cut(rank(fitted(model), ties.method = "first"),
               breaks = seq(0, nobs(model), length.out = 5), labels = FALSE)
  tapply(residuals(model), group, sd)
}
print(rbind(raw_mpg = quartile_sd(raw_same_inputs), log_mpg = quartile_sd(final)))

plot_residuals <- function(model, title, fitted_label) {
  x <- fitted(model)
  e <- rstandard(model)
  plot(x, e, pch = 19, cex = 0.56, col = dot_col, ylim = c(-4.5, 4.5),
       main = title, xlab = fitted_label, ylab = "Standardized residual")
  abline(h = 0, col = "#727272", lty = 2)
  lines(lowess(x, e), col = trend_col, lwd = 2)
}
pdf(file.path(fig_dir, "02_residual_comparison.pdf"), width = 8, height = 3.2)
par(mfrow = c(1, 2), mar = c(4.1, 4.15, 2.0, 0.65), las = 1, mgp = c(2.45, 0.65, 0))
plot_residuals(raw_same_inputs, "A. MPG response", "Fitted MPG")
plot_residuals(final, "B. Log MPG response", "Fitted log(MPG)")
invisible(dev.off())


diagnostics <- data.frame(
  d[c("row_id", "car_name", "cylinders", "mpg", "weight", "horsepower")],
  studentized = rstudent(final), leverage = hatvalues(final),
  cook = cooks.distance(final), row.names = NULL
)
n <- nobs(final)
p <- length(coef(final))  # Includes the intercept.
print(c(leverage_screen = 2 * p / n, cook_screen = 4 / n))
print(diagnostics[abs(diagnostics$studentized) > 3, ])
print(head(diagnostics[order(-diagnostics$leverage), ], 8))
print(head(diagnostics[order(-diagnostics$cook), ], 8))
# Focused sensitivity check: large studentized residual or one of the two
# highest Cook distances. Keep all rows in the main fit.
largest_cook_rows <- diagnostics$row_id[order(diagnostics$cook, decreasing = TRUE)[1:2]]
flagged <- abs(diagnostics$studentized) > 3 | diagnostics$row_id %in% largest_cook_rows
print(diagnostics[flagged, ])
sensitivity <- update(final, data = d[!flagged, ])
print(round(100 * expm1(rbind(main = coef(final)[c("W", "T")],
                              refit = coef(sensitivity)[c("W", "T")])), 2))
# Dependence cannot be established from a Q-Q plot or a residual plot.
print(c(rows = nrow(d), distinct_names = length(unique(d$car_name))))

pdf(file.path(fig_dir, "04_final_diagnostics.pdf"), width = 8, height = 6.25)
