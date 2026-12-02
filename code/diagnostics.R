# Checks the assumptions of the final model,
#   lm(log1p(hours_to_close) ~ service_name + agency_responsible + year +
#        supervisor_district),
# on the monthly sample, and compares its R-squared with the same model
# without supervisor_district. Loads sf311_monthly_sample.csv, applies the
# hours-to-close and cleaning chunks from "311-cases - Caterina.Rmd", saves
# residuals_vs_fitted.png and qq_plot.png, and prints summary checks.

library(dplyr)

df <- read.csv("sf311_monthly_sample.csv")

# Same as the hours-to-close and cleaning chunks.
cases <- df %>%
  select(-where(is.data.frame)) %>%
  mutate(
    opened = as.POSIXct(requested_datetime,
                        format = "%Y-%m-%dT%H:%M:%OS"),
    closed = as.POSIXct(closed_date,
                        format = "%Y-%m-%dT%H:%M:%OS"),
    hours_to_close = as.numeric(
      difftime(closed, opened, units = "hours")
    ),
    lat  = as.numeric(lat),
    long = as.numeric(long)
  )
cases_clean <- cases[
  !is.na(cases$hours_to_close) &
  cases$hours_to_close >= 0,
]

lump_rare <- function(x, min_cases = 25L) {
  counts <- table(x)
  x[x %in% names(counts[counts < min_cases])] <- "Other"
  # The most common level comes first, so it is the reference level.
  factor(x, levels = names(sort(table(x), decreasing = TRUE)))
}

data <- cases_clean[is.finite(cases_clean$hours_to_close) &
                      cases_clean$hours_to_close >= 0,
                    c("service_request_id", "hours_to_close", "opened",
                      "service_name", "agency_responsible", "supervisor_district",
                      "analysis_neighborhood")]
data$service_name <- trimws(as.character(data$service_name))
data$agency_responsible <- trimws(as.character(data$agency_responsible))
# lm() would silently drop these rows, so drop and count them here.
no_category <- is.na(data$service_name) | data$service_name == "" |
  is.na(data$agency_responsible) | data$agency_responsible == "" |
  is.na(data$opened)
data <- data[!no_category, ]

service_original <- data$service_name
data$service_name <- lump_rare(data$service_name)
data$agency_responsible <- lump_rare(data$agency_responsible)
data$year <- factor(format(data$opened, "%Y"))
# read.csv reads district as a number; it must be a category. Code 0 is not
# a supervisor district, so it counts as missing.
district <- trimws(as.character(data$supervisor_district))
district[is.na(district) | district %in% c("", "0")] <- "(Missing)"
data$supervisor_district <- factor(district)
neighborhood <- trimws(as.character(data$analysis_neighborhood))
neighborhood[is.na(neighborhood) | neighborhood == ""] <- "(Missing)"
data$analysis_neighborhood <- lump_rare(neighborhood)

# All models use the same cases, since missing location is its own level.
base_model <- lm(log1p(hours_to_close) ~ service_name + agency_responsible +
                   year, data = data)
fit <- lm(log1p(hours_to_close) ~ service_name + agency_responsible + year +
            supervisor_district, data = data)
with_neighborhood <- lm(log1p(hours_to_close) ~ service_name + agency_responsible +
                          year + analysis_neighborhood, data = data)
r_squared <- c(without = summary(base_model)$r.squared,
               with = summary(fit)$r.squared)
adjusted_r_squared <- c(without = summary(base_model)$adj.r.squared,
                        with = summary(fit)$adj.r.squared)
district_test <- anova(base_model, fit)
neighborhood_test <- anova(base_model, with_neighborhood)
fitted_values <- fitted(fit)
residual <- residuals(fit)
residual_sd <- sigma(fit)

subtitle <- sprintf(paste("lm(log1p(hours_to_close) ~ service_name +",
                          "agency_responsible + year + supervisor_district), n = %s"),
                    format(nobs(fit), big.mark = ","))
ink <- "#0b0b0b"
muted <- "#52514e"
grid_line <- "#e6e6e3"
point <- adjustcolor("#2a78d6", alpha.f = 0.25)

png("residuals_vs_fitted.png", width = 1600, height = 1200, res = 200)
par(mar = c(4.5, 4.5, 4.5, 1), las = 1, fg = muted, col.axis = muted, col.lab = ink)
plot(fitted_values, residual, type = "n", bty = "n",
     xlab = "Fitted value, log(1 + hours)", ylab = "Residual, log(1 + hours)")
grid(nx = NA, ny = NULL, col = grid_line, lty = 1)
points(fitted_values, residual, pch = 16, cex = 0.5, col = point)
abline(h = 0, col = ink, lwd = 1.5)
title(main = "Residuals vs fitted values", col.main = ink, line = 2.2)
mtext(subtitle, side = 3, line = 0.8, cex = 0.7, col = muted)
invisible(dev.off())

png("qq_plot.png", width = 1600, height = 1200, res = 200)
par(mar = c(4.5, 4.5, 4.5, 1), las = 1, fg = muted, col.axis = muted, col.lab = ink)
qq <- qqnorm(residual, plot.it = FALSE)
plot(qq, type = "n", bty = "n", xlab = "Theoretical normal quantiles",
     ylab = "Residual quantiles, log(1 + hours)")
grid(nx = NA, ny = NULL, col = grid_line, lty = 1)
points(qq, pch = 16, cex = 0.5, col = point)
qqline(residual, col = ink, lwd = 1.5)
title(main = "Normal Q-Q plot of residuals", col.main = ink, line = 2.2)
mtext(subtitle, side = 3, line = 0.8, cex = 0.7, col = muted)
invisible(dev.off())

largest <- order(abs(residual), decreasing = TRUE)[1:5]
largest_cases <- data.frame(
  service_request_id = format(data$service_request_id[largest], scientific = FALSE,
                              trim = TRUE),
  service_name = service_original[largest],
  supervisor_district = data$supervisor_district[largest],
  hours_to_close = data$hours_to_close[largest],
  predicted_hours = expm1(fitted_values[largest]),
  residual = residual[largest],
  row.names = NULL
)

cat("Cases:", nobs(fit), "(dropped", sum(no_category),
    "with no service_name, agency_responsible, or opening time)\n")
cat("Levels: service_name", nlevels(data$service_name),
    "/ agency_responsible", nlevels(data$agency_responsible),
    "/ year", nlevels(data$year),
    "/ supervisor_district", nlevels(data$supervisor_district),
    "/ analysis_neighborhood", nlevels(data$analysis_neighborhood), "\n")
cat(sprintf("R-squared without supervisor_district: %.4f (adjusted %.4f)\n",
            r_squared[["without"]], adjusted_r_squared[["without"]]))
cat(sprintf("R-squared with supervisor_district:    %.4f (adjusted %.4f)\n",
            r_squared[["with"]], adjusted_r_squared[["with"]]))
# Adding 0 after rounding prints a tiny negative difference as 0.0000, not -0.0000.
cat(sprintf("Difference:                            %.4f (adjusted %.4f)\n",
            round(r_squared[["with"]] - r_squared[["without"]], 4) + 0,
            round(adjusted_r_squared[["with"]] - adjusted_r_squared[["without"]], 4) + 0))
print_f_test <- function(test, term) {
  cat(sprintf("F-test for adding %s: F = %.2f on %d and %d df, p = %.3g\n", term,
              test$F[2L], as.integer(test$Df[2L]), as.integer(test$Res.Df[2L]),
              test[["Pr(>F)"]][2L]))
}
print_f_test(district_test, "supervisor_district")
cat(sprintf("\nAdjusted R-squared without analysis_neighborhood: %.4f\n",
            adjusted_r_squared[["without"]]))
cat(sprintf("Adjusted R-squared with analysis_neighborhood:    %.4f\n",
            summary(with_neighborhood)$adj.r.squared))
print_f_test(neighborhood_test, "analysis_neighborhood")
cat("\n")
cat("Residual standard deviation:", round(residual_sd, 3), "\n")
cat("Share of residuals more than 2 SD from zero:",
    sprintf("%.1f%%", 100 * mean(abs(residual) > 2 * residual_sd)),
    "(about 4.6% if the residuals were normal)\n\n")
cat("Five cases with the largest absolute residuals:\n")
print(largest_cases, digits = 3, row.names = FALSE)
