# agri_library.R : reusable functions for the agriculture framework

# Stop with a clear message if the input is not usable
validate_numeric <- function(x, name = "x") {
  if (!is.numeric(x)) stop(name, " must be numeric")
  if (all(is.na(x))) stop(name, " has no usable values")
  invisible(TRUE)
}

# Basic descriptive statistics
summarise_values <- function(x, digits = 2) {
  validate_numeric(x)
  round(c(Mean = mean(x, na.rm = TRUE), Median = median(x, na.rm = TRUE),
          SD = sd(x, na.rm = TRUE), Min = min(x, na.rm = TRUE),
          Max = max(x, na.rm = TRUE)), digits)
}

# Vectorised crop-health classification
classify_moisture <- function(moisture, low = 25, high = 32) {
  validate_numeric(moisture, "moisture")
  cut(moisture, breaks = c(-Inf, low, high, Inf), right = FALSE,
      labels = c("Stressed", "Moderate", "Healthy"), ordered_result = TRUE)
}

# Water (mm) needed to bring each farm up to a target moisture
irrigation_need <- function(moisture, target = 30, mm_per_percent = 2) {
  validate_numeric(moisture, "moisture")
  pmax(target - moisture, 0) * mm_per_percent
}

# Higher-order function: apply any statistic to each column
column_stats <- function(df, FUN = mean, ...) {
  nums <- df[sapply(df, is.numeric)]
  round(sapply(nums, FUN, ...), 2)
}

# Combine the functions into one farm report
farm_report <- function(df) {
  stopifnot(is.data.frame(df), all(c("FarmID", "Moisture") %in% names(df)))
  data.frame(FarmID = df$FarmID, Moisture = df$Moisture,
             Status = classify_moisture(df$Moisture),
             Water_mm = irrigation_need(df$Moisture))
}
