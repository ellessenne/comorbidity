context("ICD-10 codes for the Charlson score (Swedish version) are properly identified")

test_that("Charlson code, ICD-10 codes, Swedish version", {
  this <- .maps[["charlson_icd10_se"]]
  for (i in seq_along(this)) {
    cmb <- names(this)[i]
    for (j in seq_along(this[[i]])) {
      # For debugging: cat(this[[i]][j], "\n")
      x <- data.frame(id = 1, code = this[[i]][j])
      test <- comorbidity(x = x, id = "id", code = "code", map = "charlson_icd10_se", assign0 = FALSE)
      expect_equal(object = test[[cmb]], expected = 1)
      if (x$code %in% c("F024")) {
        # These codes here overlap different domains
        expect_equal(object = sum(test[, -1]), expected = 2)
      } else {
        expect_equal(object = sum(test[, -1]), expected = 1)
      }
    }
  }
})

test_that("Codes B23 and I73.9 are in the Swedish version", {
  # Table 1 of Ludvigsson et al. (2021), doi:10.2147/CLEP.S282475
  x <- data.frame(id = 1:2, code = c("B232", "I739"))
  test <- comorbidity(x = x, id = "id", code = "code", map = "charlson_icd10_se", assign0 = FALSE)
  expect_equal(object = test[["aids"]], expected = c(1, 0))
  expect_equal(object = test[["pvd"]], expected = c(0, 1))
})
