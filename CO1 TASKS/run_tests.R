# run_tests.R : the same tests are run on library version 1 and version 2
source("agri_framework.R")
v1 <- new.env(); sys.source("agri_library_v1.R", envir = v1)
v2 <- new.env(); sys.source("agri_library.R", envir = v2)

rejects <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
dup <- data.frame(FarmID = c("F01", "F01"), Moisture = c(20, 30))

tests <- list(
  "Boundary 25 is Moderate"       = function(L) L$classify_moisture(25) == "Moderate",
  "Boundary 32 is Healthy"        = function(L) L$classify_moisture(32) == "Healthy",
  "No water above target"         = function(L) L$irrigation_need(40) == 0,
  "Text input rejected"           = function(L) rejects(L$summarise_values("high")),
  "Moisture 150 rejected"         = function(L) rejects(L$classify_moisture(150)),
  "Negative moisture rejected"    = function(L) rejects(L$irrigation_need(-5)),
  "low above high rejected"       = function(L) rejects(L$classify_moisture(30, 40, 20)),
  "Negative water rate rejected"  = function(L) rejects(L$irrigation_need(20, 30, -2)),
  "No numeric column rejected"    = function(L) rejects(L$column_stats(data.frame(a = "x"))),
  "Duplicate FarmID rejected"     = function(L) rejects(L$farm_report(dup)))

run_one <- function(test, L)
  if (isTRUE(tryCatch(all(test(L)), error = function(e) FALSE))) "Pass" else "Fail"

unit_results <- data.frame(Test = names(tests),
  Version1 = unname(sapply(tests, run_one, L = v1)),
  Version2 = unname(sapply(tests, run_one, L = v2)))

# Integration tests on the complete pipeline
out <- run_framework()
gap <- build_observations(); gap["F02", "Moisture", "Nov"] <- NA
checks <- c(
  "All four farms reported"        = nrow(out$report) == 4,
  "Array mean matches report"      = out$report$Moisture[1] == round(mean(c(32, 29, 27)), 2),
  "Rainfall total matches array"   = out$data$Rainfall[4] == 60 + 30 + 8,
  "Missing reading handled"        = !anyNA(run_framework(obs = gap)$report),
  "Unknown farm rejected"          = rejects(integrate_data(build_observations(),
                                       data.frame(FarmID = "F09"))),
  "Rice advice applied"            = startsWith(out$report$Advice[1], "Keep field wet"))
integration_results <- data.frame(Check = names(checks),
                                  Result = ifelse(checks, "Pass", "Fail"), row.names = NULL)
