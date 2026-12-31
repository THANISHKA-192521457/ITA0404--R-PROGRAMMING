# Task 1 and 2: Smart Agriculture core-data representation (sample data)

# ---- Controlled vocabularies ----
soil_levels  <- c("Clay", "Loam", "Sandy", "Silt", "Black")
irrig_levels <- c("Drip", "Sprinkler", "Flood", "Rainfed")

# ---- Core tables ----
farms <- data.frame(
  farm_id   = c("F001", "F002", "F003"),
  farm_name = c("Green Valley", "River Side", "Sunrise"),
  district  = c("Thanjavur", "Erode", "Salem"),
  registered_on = as.Date(c("2025-06-10", "2025-07-02", "2025-08-15"))
)

fields <- data.frame(
  field_id   = c("FD01", "FD02", "FD03", "FD04", "FD05"),
  farm_id    = c("F001", "F001", "F002", "F003", "F003"),
  area_ha    = c(2.5, 1.8, 3.2, 1.2, 2.0),
  soil_type  = factor(c("Clay", "Loam", "Black", "Sandy", "Loam"), levels = soil_levels),
  irrigation = factor(c("Flood", "Drip", "Sprinkler", "Rainfed", "Drip"), levels = irrig_levels),
  latitude   = c(10.787, 10.791, 11.341, 11.664, 11.670),
  longitude  = c(79.138, 79.142, 77.717, 78.146, 78.151),
  soil_ph    = c(6.8, 7.1, 7.9, NA, 6.4)
)

# ---- Validation ----
validate_data <- function(farms, fields) {
  problems <- character(0)
  add <- function(bad, msg) if (any(bad, na.rm = TRUE)) problems <<- c(problems, msg)
  add(is.na(farms$farm_id) | duplicated(farms$farm_id), "farm_id missing or duplicated")
  add(is.na(fields$field_id) | duplicated(fields$field_id), "field_id missing or duplicated")
  add(!fields$farm_id %in% farms$farm_id, "field refers to unknown farm_id")
  add(is.na(fields$area_ha) | fields$area_ha <= 0, "area_ha must be positive")
  add(is.na(fields$soil_type), "unknown soil_type")
  add(is.na(fields$irrigation), "unknown irrigation method")
  add(abs(fields$latitude) > 90 | abs(fields$longitude) > 180, "invalid coordinates")
  add(fields$soil_ph < 0 | fields$soil_ph > 14, "soil_ph outside 0-14")
  problems
}

# ---- S3 class that holds the validated data ----
new_farm_registry <- function(farms, fields) {
  problems <- validate_data(farms, fields)
  if (length(problems) > 0) stop(paste(problems, collapse = "; "))
  structure(list(farms = farms, fields = fields), class = "farm_registry")
}

print.farm_registry <- function(x, ...) {
  cat("Farm registry:", nrow(x$farms), "farms,", nrow(x$fields), "fields,",
      sum(x$fields$area_ha), "hectares\n")
  invisible(x)
}

registry <- new_farm_registry(farms, fields)
print(registry)
str(registry$fields)

# ---- Queries ----
full <- merge(registry$fields, registry$farms, by = "farm_id")
print(aggregate(area_ha ~ farm_name, data = full, FUN = sum))
print(table(full$irrigation))
cat("Mean soil pH:", round(mean(full$soil_ph, na.rm = TRUE), 2),
    "| missing values:", sum(is.na(full$soil_ph)), "\n")

# ---- Test: invalid data must be rejected ----
bad <- fields
bad$area_ha[1] <- -4
bad$farm_id[2] <- "F999"
result <- tryCatch(new_farm_registry(farms, bad),
                   error = function(e) conditionMessage(e))
print(result)
