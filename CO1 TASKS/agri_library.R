# agri_library.R (version 2, refined after testing)
validate_numeric <- function(x, name = "x") {
  if (!is.numeric(x)) stop(name, " must be numeric")
  if (all(is.na(x))) stop(name, " has no usable values")
  invisible(TRUE)
}
validate_moisture <- function(x) {
  validate_numeric(x, "moisture")
  if (any(x < 0 | x > 100, na.rm = TRUE)) stop("moisture must be between 0 and 100")
  invisible(TRUE)
}
summarise_values <- function(x, digits = 2) {
  validate_numeric(x)
  round(c(Mean = mean(x, na.rm = TRUE), Median = median(x, na.rm = TRUE),
          SD = sd(x, na.rm = TRUE), Min = min(x, na.rm = TRUE),
          Max = max(x, na.rm = TRUE)), digits)
}
classify_moisture <- function(moisture, low = 25, high = 32) {
  validate_moisture(moisture)
  if (low >= high) stop("low must be less than high")
  cut(moisture, breaks = c(-Inf, low, high, Inf), right = FALSE,
      labels = c("Stressed", "Moderate", "Healthy"), ordered_result = TRUE)
}
irrigation_need <- function(moisture, target = 30, mm_per_percent = 2) {
  validate_moisture(moisture)
  if (mm_per_percent <= 0) stop("mm_per_percent must be positive")
  pmax(target - moisture, 0) * mm_per_percent
}
column_stats <- function(df, FUN = mean, ...) {
  nums <- df[sapply(df, is.numeric)]
  if (ncol(nums) == 0) stop("no numeric columns found")
  round(sapply(nums, FUN, ...), 2)
}
farm_report <- function(df) {
  stopifnot(is.data.frame(df), all(c("FarmID", "Moisture") %in% names(df)))
  if (anyDuplicated(df$FarmID)) stop("FarmID values must be unique")
  data.frame(FarmID = df$FarmID, Moisture = df$Moisture,
             Status = classify_moisture(df$Moisture),
             Water_mm = irrigation_need(df$Moisture))
}
