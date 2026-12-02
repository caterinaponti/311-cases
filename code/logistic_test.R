# Run the setup, load-data, hours-to-close, and cleaning chunks in
# "311-cases - Caterina.Rmd" first. Uses `cases_clean`. Tests whether source
# improves a logistic regression of closing within 24 hours on service_name
# and the year the case was opened.

lump_rare <- function(x, min_cases = 20L, fold = character(0)) {
  counts <- table(x)
  x[x %in% c(names(counts[counts < min_cases]), fold)] <- "Other"
  # The most common level comes first, so it is the reference level.
  factor(x, levels = names(sort(table(x), decreasing = TRUE)))
}

data <- cases_clean[is.finite(cases_clean$hours_to_close) &
                      cases_clean$hours_to_close >= 0,
                    c("hours_to_close", "opened", "service_name", "source")]
data$service_name <- trimws(as.character(data$service_name))
data$source <- trimws(as.character(data$source))
# glm() would drop these rows from the full model only, and the
# likelihood-ratio test needs both models fit to the same cases.
no_category <- is.na(data$service_name) | data$service_name == "" |
  is.na(data$source) | data$source == "" | is.na(data$opened)
data <- data[!no_category, ]

data$closed_24h <- as.integer(data$hours_to_close < 24)
data$year <- factor(format(data$opened, "%Y"))
data$source <- lump_rare(data$source)
# A service level whose cases all close on the same side of 24 hours has no
# finite coefficient, so group it with "Other" as well.
share_by_service <- tapply(data$closed_24h, lump_rare(data$service_name), mean)
separated <- setdiff(names(share_by_service)[share_by_service %in% c(0, 1)], "Other")
data$service_name <- lump_rare(data$service_name, fold = separated)

without_source <- glm(closed_24h ~ service_name + year, family = binomial, data = data)
full <- glm(closed_24h ~ service_name + year + source, family = binomial, data = data)
lrt <- anova(without_source, full, test = "Chisq")

source_terms <- paste0("source", levels(data$source)[-1L])
ci <- exp(confint(full, parm = source_terms))  # profile likelihood
odds_ratios <- data.frame(source = levels(data$source)[-1L],
                          cases = as.vector(table(data$source))[-1L],
                          odds_ratio = exp(coef(full)[source_terms]),
                          lower_95 = ci[, 1L], upper_95 = ci[, 2L],
                          row.names = NULL)

cat("Cases used:", nrow(data), "(dropped", sum(no_category),
    "with no source, service_name, or opening time)\n")
cat("Service levels grouped with Other because all their cases fall on one",
    "side of 24 hours:", if (length(separated)) paste(separated, collapse = ", ") else "none", "\n")
cat("Levels: service_name", nlevels(data$service_name), "/ year", nlevels(data$year),
    "/ source", nlevels(data$source), "\n\n")
print(lrt)
cat("\nLikelihood-ratio test, adding source: p-value =",
    signif(lrt[["Pr(>Chi)"]][2L], 3), "\n\n")
cat("Odds ratios for closing within 24 hours by source (full model).\n")
cat("Reference level:", levels(data$source)[1L],
    "(most common source), with service_name and year held fixed.\n")
print(odds_ratios, digits = 3, row.names = FALSE)
cat("\nShare of cases closed within 24 hours:",
    sprintf("%.1f%% (%d of %d)", 100 * mean(data$closed_24h),
            sum(data$closed_24h), nrow(data)), "\n")
