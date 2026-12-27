test_that("eICU magnesium is converted from mEq/L to mg/dL", {
  dict <- get_config("concept-dict", default_config_path())
  sources <- dict[["mg"]][["sources"]]

  for (src in c("eicu", "eicu_demo")) {
    callback <- str_to_fun(sources[[src]][[1L]][["callback"]])
    data <- data.table(value = c(2, 1.8), unit = c("mEq/L", "mg/dL"))
    result <- callback(data, val_var = "value", unit_var = "unit")

    expect_equal(result[["value"]], c(2.43, 1.8))
    expect_identical(result[["unit"]], c("mg/dL", "mg/dL"))
  }
})
