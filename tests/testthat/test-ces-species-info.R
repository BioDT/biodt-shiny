box::use(
  testthat[test_that, expect_equal, expect_false, expect_match, expect_null],
)
box::use(
  .. / .. / app / logic / ces / sdm_data[species_label, species_name],
  .. / .. / app / view / ces / ces_species_info[reliability_label, species_reliability],
)

i18n <- list(t = function(text) paste0("<", text, ">"))

test_that("the reliability label shows the number first and the translated class", {
  expect_equal(reliability_label(0.637, i18n), "0.64 (<Low>)")
  expect_equal(reliability_label(NA_real_, i18n), "–")
})

test_that("reliability lists each species, with a link only where the source is known", {
  species <- data.frame(
    name = c("red deer", "cotton-grass"), auc = c(0.64, NA), gbif_doi = c("10.15468/dl.abc", NA)
  )
  html <- as.character(species_reliability(species, i18n))

  expect_match(html, "red deer")
  expect_match(html, "cotton-grass")
  expect_match(html, "https://doi.org/10.15468/dl.abc", fixed = TRUE)
  expect_false(grepl("doi.org/NA", html, fixed = TRUE))
  expect_null(species_reliability(species[0, ], i18n))
})

test_that("species without a common name are shown by their scientific name", {
  species <- data.frame(
    common_name = c("red deer", NA, ""),
    sci_name = c("Cervus elaphus", "Diobelonella palustris", "Calathus micropterus")
  )

  expect_equal(species_name(species), c("red deer", species$sci_name[2:3]))
  expect_equal(species_label(species), c("red deer (Cervus elaphus)", species$sci_name[2:3]))
})
