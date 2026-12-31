# agri_framework.R : integrated Smart Agriculture framework (Tasks 5 to 8)
source("agri_library.R")

# Task 5: observation array (farm x parameter x month)
build_observations <- function() {
  values <- c(
    32,28,41,25,  30,31,28,33,  72,68,80,61,  6.5,6.8,6.1,7.4,  110,95,140,60,
    29,26,38,21,  27,28,25,30,  68,64,77,55,  6.6,6.8,6.0,7.5,   70,55,105,30,
    27,23,35,18,  24,25,22,27,  65,60,74,50,  6.6,6.9,6.0,7.6,   25,18,48,8)
  array(values, dim = c(4, 5, 3), dimnames = list(
    Farm = c("F01", "F02", "F03", "F04"),
    Parameter = c("Moisture", "Temp", "Humidity", "pH", "Rainfall"),
    Month = c("Oct", "Nov", "Dec")))
}

# Task 6: farm records as a data frame with factors
build_records <- function() {
  data.frame(FarmID = c("F01", "F02", "F03", "F04"),
             Owner = c("Ravi", "Meena", "Arjun", "Priya"),
             Crop = factor(c("Rice", "Wheat", "Rice", "Cotton")),
             Area_ha = c(2.5, 3.0, 1.8, 4.2))
}

# Link: summaries are computed from the array, never typed in by hand
integrate_data <- function(obs, records) {
  missing_ids <- setdiff(records$FarmID, dimnames(obs)$Farm)
  if (length(missing_ids)) stop("no observations for: ", toString(missing_ids))
  avg <- apply(obs, c(1, 2), mean, na.rm = TRUE)
  id <- records$FarmID
  records$Moisture <- round(unname(avg[id, "Moisture"]), 2)
  records$Temp     <- round(unname(avg[id, "Temp"]), 2)
  records$Rainfall <- unname(rowSums(obs[id, "Rainfall", , drop = FALSE], na.rm = TRUE))
  records
}

# Task 7: S3 farm objects; rice farms get the child class automatically
new_farm <- function(id, crop, moisture) {
  validate_moisture(moisture)
  cls <- if (crop == "Rice") c("RiceFarm", "Farm") else "Farm"
  structure(list(id = id, crop = crop, moisture = moisture), class = cls)
}
advise <- function(x, ...) UseMethod("advise")
advise.Farm <- function(x, ...)
  if (x$moisture < 25) "Irrigate immediately" else "Monitor regularly"
advise.RiceFarm <- function(x, ...) paste("Keep field wet.", NextMethod())

# Task 8: one call runs the whole pipeline
run_framework <- function(obs = build_observations(), records = build_records()) {
  data <- integrate_data(obs, records)
  report <- farm_report(data)
  farms <- Map(new_farm, data$FarmID, as.character(data$Crop), data$Moisture)
  report$Advice <- unname(sapply(farms, advise))
  list(data = data, report = report)
}
