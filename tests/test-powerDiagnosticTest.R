if (file.exists("R/powerDiagnosticTest.R")) {
  env <- new.env()
  source("R/powerDiagnosticTest.R", local = env)
  power_diagnostic_test <- env$power.diagnostic.test
} else if (file.exists(file.path("..", "R", "powerDiagnosticTest.R"))) {
  env <- new.env()
  source(file.path("..", "R", "powerDiagnosticTest.R"), local = env)
  power_diagnostic_test <- env$power.diagnostic.test
} else {
  library(MKmisc)
  power_diagnostic_test <- MKmisc::power.diagnostic.test
}

res_spec <- power_diagnostic_test(spec = 0.85, delta = 0.085, power = 0.8)
stopifnot(
  "spec" %in% names(res_spec),
  identical(res_spec$spec, 0.85),
  !("sens" %in% names(res_spec))
)
out_spec <- paste(capture.output(print(res_spec)), collapse = "\n")
stopifnot(
  grepl("spec = 0.85", out_spec, fixed = TRUE),
  !grepl("sens = NULL", out_spec, fixed = TRUE)
)

res_spec_asym <- power_diagnostic_test(
  spec = 0.85,
  delta = 0.085,
  power = 0.8,
  prev = 0.2,
  method = "asymptotic"
)
stopifnot(
  "spec" %in% names(res_spec_asym),
  identical(res_spec_asym$spec, 0.85),
  !("sens" %in% names(res_spec_asym)),
  isTRUE(all.equal(res_spec_asym$n1, res_spec_asym$n * 0.2 / 0.8))
)

res_sens <- power_diagnostic_test(sens = 0.95, delta = 0.095, power = 0.8)
stopifnot(
  "sens" %in% names(res_sens),
  identical(res_sens$sens, 0.95),
  !("spec" %in% names(res_sens))
)
out_sens <- paste(capture.output(print(res_sens)), collapse = "\n")
stopifnot(grepl("sens = 0.95", out_sens, fixed = TRUE))
