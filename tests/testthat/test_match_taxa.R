library(obistools)
context("match taxa")

test_names <- c("Abra alva", "Buccinum fusiforme", "Buccinum fusiforme", "Buccinum fusiforme", "ljkf hlqsdkf")

test_that("match_taxa works as expected", {

  results <- match_taxa(test_names, ask = FALSE)
  expect_true(nrow(results) == length(test_names))
  expect_true(sum(!is.na(results$scientificNameID)) == 1)

})

# For later maybe, test user interaction: see https://stackoverflow.com/questions/41372146/test-interaction-with-users-in-r-package for how to do this

test_that("match_taxa counts empty responses once per distinct name", {
  hit <- data.frame(scientificname = "Abra alba", lsid = "id",
                    match_type = "exact", valid_AphiaID = 141433)
  local_mocked_bindings(cache_call = function(key, expr) {
    list(hit, rbind(hit, hit), hit[0, ], NULL)
  })
  input <- c("A", "B", "C", "C", "D", NA)
  expect_message(result <- match_taxa(input, ask = FALSE),
                 "4 names, 2 without matches, 1 with multiple matches")
  expect_equal(result$scientificNameID, c("id", rep(NA_character_, 5)))
})

test_that("an empty name vector has no unmatched taxa", {
  expect_message(result <- match_taxa(character(), ask = FALSE),
                 "0 names, 0 without matches, 0 with multiple matches")
  expect_equal(nrow(result), 0)
})
