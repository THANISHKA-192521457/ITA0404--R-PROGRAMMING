# Tasks 3 and 4. Keep this file in the same folder as task2_farm_field.R
invisible(capture.output(source("task2_farm_field.R")))

# ================= TASK 3: Measurement-safe data preparation =================
# Raw records as received: mixed units, text numbers and errors
raw <- data.frame(
  record_id  = sprintf("R%02d", 1:10),
  field_id   = c("FD01","FD02","FD03","FD04","FD05","FD01","FD02","FD03","FD09","FD05"),
  crop       = c("rice","Maize ","cotton","Groundnut","maize","Groundnut","RICE","Maize","rice","cotton"),
  area       = c("2.5","4.45","3.2","1.2","2.0","1.0","1.8","two","1.0","2.0"),
  area_unit  = c("ha","acre","ha","ha","ha","ha","ha","ha","ha","ha"),
  production = c("11.0","9.0","6.4","2.4","10.4","-3","7.9","5.0","4.0",NA),
  prod_unit  = c("t","t","t","t","t","t","t","t","t","t"),
  temp       = c(31, 86, 30, 33, 29, 31, 30, 95, 30, 28),
  temp_unit  = c("C","F","C","C","C","C","C","F","C","C")
)

crop_levels <- c("Rice", "Maize", "Cotton", "Groundnut")

# Convert text to number and report failures instead of hiding them
safe_number <- function(x) {
  x <- trimws(x)
  ok <- grepl("^-?[0-9]+(\\.[0-9]+)?$", x)
  out <- rep(NA_real_, length(x))
  out[ok] <- as.numeric(x[ok])
  list(value = out, invalid = !ok & !is.na(x))
}

# Convert using a lookup table; an unknown unit gives NA, never a guess
to_hectare <- function(v, u) v * unname(c(ha = 1, acre = 0.40468564)[u])
to_tonne   <- function(v, u) v * unname(c(t = 1, quintal = 0.1, kg = 0.001)[u])
to_celsius <- function(v, u) ifelse(u == "C", v, ifelse(u == "F", (v - 32) * 5/9, NA))

prepare <- function(raw, fields) {
  a <- safe_number(raw$area)
  p <- safe_number(raw$production)
  name <- tolower(trimws(raw$crop))
  d <- data.frame(
    record_id = raw$record_id,
    field_id  = raw$field_id,
    crop      = factor(crop_levels[match(name, tolower(crop_levels))], levels = crop_levels),
    area_ha   = round(to_hectare(a$value, raw$area_unit), 2),
    prod_t    = to_tonne(p$value, raw$prod_unit),
    temp_c    = round(to_celsius(raw$temp, raw$temp_unit), 1)
  )
  issue <- rep("", nrow(d))
  flag <- function(bad, msg) {
    i <- which(bad)
    issue[i] <<- ifelse(issue[i] == "", msg, paste(issue[i], msg, sep = "; "))
  }
  flag(!d$field_id %in% fields$field_id, "unknown field")
  flag(is.na(d$crop), "unknown crop")
  flag(a$invalid, "area not numeric")
  flag(!is.na(d$area_ha) & d$area_ha <= 0, "area not positive")
  flag(p$invalid, "production not numeric")
  flag(!is.na(d$prod_t) & d$prod_t < 0, "negative production")
  flag(!is.na(d$temp_c) & (d$temp_c < -10 | d$temp_c > 60), "temperature out of range")
  d$issue <- issue
  list(clean = d[issue == "", names(d) != "issue"], rejected = d[issue != "", ])
}

res <- prepare(raw, registry$fields)
clean <- res$clean
cat("---- Clean records ----\n");    print(clean, row.names = FALSE)
cat("---- Rejected records ----\n"); print(res$rejected[, c("record_id", "issue")], row.names = FALSE)
cat("Raw:", nrow(raw), "| clean:", nrow(clean), "| rejected:", nrow(res$rejected), "\n")

# ================= TASK 4: Farm-by-crop matrix engine =================
clean$farm_id <- registry$fields$farm_id[match(clean$field_id, registry$fields$field_id)]
clean$farm <- factor(registry$farms$farm_name[match(clean$farm_id, registry$farms$farm_id)],
                     levels = registry$farms$farm_name)

# Sum of one measure; combinations with no record stay NA (not zero)
farm_crop <- function(d, value) {
  tapply(d[[value]], list(Farm = d$farm, Crop = d$crop), sum)
}
# Sum area only where production is known, so yield is not understated
known <- clean[!is.na(clean$prod_t), ]
area_m <- farm_crop(clean, "area_ha")
prod_m <- farm_crop(known, "prod_t")
yarea_m <- farm_crop(known, "area_ha")
yield_m <- prod_m / yarea_m                       # element-wise, t/ha
stopifnot(identical(dimnames(prod_m), dimnames(yarea_m)))

cat("\n---- Area (ha) ----\n");        print(area_m)
cat("---- Production (t) ----\n");     print(prod_m)
cat("---- Yield (t/ha) ----\n");       print(round(yield_m, 2))
cat("---- Farm totals: area ----\n");  print(rowSums(area_m, na.rm = TRUE))
cat("---- Crop totals: production ----\n"); print(colSums(prod_m, na.rm = TRUE))
cat("---- Crop share of each farm's area (%) ----\n")
print(round(100 * sweep(area_m, 1, rowSums(area_m, na.rm = TRUE), "/"), 1))

# Matrix multiplication: estimated value with sample prices (rupees per tonne)
price <- c(Rice = 23000, Maize = 22000, Cotton = 70000, Groundnut = 60000)
p0 <- prod_m; p0[is.na(p0)] <- 0                  # no recorded output adds no value
value <- p0 %*% price[colnames(p0)]
cat("---- Recorded value by farm (Rs) ----\n"); print(value)

cat("---- Best recorded farm for each crop ----\n")
best <- apply(yield_m, 2, function(x)
  if (all(is.na(x))) NA_character_ else names(which.max(x)))
print(best)

# Check: matrix total must equal the data total
stopifnot(isTRUE(all.equal(sum(prod_m, na.rm = TRUE), sum(known$prod_t))))
cat("Reconciliation passed:", sum(prod_m, na.rm = TRUE), "t\n")
