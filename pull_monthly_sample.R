# Pulls closed SF 311 cases spread evenly over time: the same number of cases
# from every month the data covers. Applies the cleaning from the
# hours-to-close and cleaning chunks in "311-cases - Caterina.Rmd", then saves
# the sample to sf311_monthly_sample.csv.
#
# To use the sample, replace the fromJSON() line in the load-data chunk with
#   df <- read.csv("sf311_monthly_sample.csv")
# and run the hours-to-close and cleaning chunks as usual.

library(jsonlite)
library(dplyr)

api <- "https://data.sf.gov/resource/vw6y-z8j6.json"  # data.sfgov.org now redirects here
per_month <- 25L
# Case IDs are assigned in order, so the IDs in one residue class are spread
# evenly through each month. One in 200 still leaves about 50 closed cases to
# sample from in the smallest months (2008).
id_step <- 200L
id_residue <- 37L

fetch <- function(params) {
  query <- paste0(names(params), "=",
                  vapply(params, URLencode, character(1), reserved = TRUE),
                  collapse = "&")
  url <- paste0(api, "?", query)
  for (attempt in 1:3) {
    result <- tryCatch(fromJSON(url), error = function(e) e)
    if (!inherits(result, "error")) return(result)
    Sys.sleep(5 * attempt)
  }
  stop("API request failed: ", conditionMessage(result))
}

pull_month <- function(start) {
  end <- seq(start, by = "month", length.out = 2L)[2L]
  where <- sprintf(paste("closed_date IS NOT NULL",
                         "AND requested_datetime >= '%sT00:00:00'",
                         "AND requested_datetime < '%sT00:00:00'",
                         "AND service_request_id %% %d = %d"),
                   start, end, id_step, id_residue)
  rows <- fetch(list("$where" = where, "$order" = "service_request_id",
                     "$limit" = "5000"))
  if (!length(rows)) return(NULL)
  # Nested columns (point, point_geom, media_url) break later steps.
  rows[, !vapply(rows, is.data.frame, logical(1)), drop = FALSE]
}

date_range <- fetch(list(
  "$select" = "min(requested_datetime) AS first, max(requested_datetime) AS last"))
months <- seq(as.Date(paste0(substr(date_range$first, 1L, 7L), "-01")),
              as.Date(paste0(substr(date_range$last, 1L, 7L), "-01")),
              by = "month")
pool <- bind_rows(lapply(months, function(start) {
  if (format(start, "%m") == "01") message("Pulling ", format(start, "%Y"))
  pull_month(start)
}))

# Same cleaning as the hours-to-close and cleaning chunks.
cases <- pool %>%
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

# Sample after cleaning so every month keeps the full per_month cases.
set.seed(311)
month_opened <- substr(cases_clean$requested_datetime, 1L, 7L)
keep <- unlist(lapply(split(seq_len(nrow(cases_clean)), month_opened), function(rows) {
  rows[sample.int(length(rows), min(per_month, length(rows)))]
}))
monthly_sample <- cases_clean[keep, ]
monthly_sample <- monthly_sample[order(monthly_sample$opened), ]

cat("Months covered:", format(min(months), "%Y-%m"), "to", format(max(months), "%Y-%m"),
    "(", length(months), "months )\n")
cat("Closed cases pulled before sampling:", nrow(pool), "\n")
cat("Dropped by cleaning: unreadable timestamps", sum(is.na(cases$hours_to_close)),
    "/ negative durations", sum(cases$hours_to_close < 0, na.rm = TRUE), "\n")
per_month_counts <- table(substr(monthly_sample$requested_datetime, 1L, 7L))
short <- per_month_counts[per_month_counts < per_month]
cat("Months with fewer than", per_month, "cases:",
    if (length(short)) paste(names(short), short, sep = ": ", collapse = ", ") else "none", "\n")
cat("Cases in sample:", nrow(monthly_sample), "\n\nCases per year:\n")
print(table(year = format(monthly_sample$opened, "%Y")))

# Write timestamps as text so midnight times keep their clock time.
out <- monthly_sample
out$opened <- format(out$opened, "%Y-%m-%d %H:%M:%S")
out$closed <- format(out$closed, "%Y-%m-%d %H:%M:%S")
write.csv(out, "sf311_monthly_sample.csv", row.names = FALSE)
