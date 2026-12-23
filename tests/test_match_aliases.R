library(testthat)
library(dplyr)
library(stringr)
library(purrr)

source("../scripts/00_helpers.R")

# Two real species whose common names overlap. Hickorynut is a substring of
# Round Hickorynut, but they are different species.
aliases <- tibble::tibble(
  species_id    = c(1, 1, 2, 2),
  species_name  = c("Hickorynut", "Hickorynut",
                    "Round Hickorynut", "Round Hickorynut"),
  alias         = c("Hickorynut", "Obovaria olivaria",
                    "Round Hickorynut", "Obovaria subrotunda"),
  alias_source  = c("cosewic_common", "cosewic_scientific",
                    "cosewic_common", "cosewic_scientific")
)

make_pubs <- function(...) {
  txt <- c(...)
  tibble::tibble(publication_id = seq_along(txt), search_text = tolower(txt))
}

test_that("a longer name from another species does not trigger the shorter one", {
  pubs <- make_pubs("Status report on the Round Hickorynut in Ontario")
  out  <- match_aliases(pubs, aliases)
  
  expect_equal(unique(out$species_name), "Round Hickorynut")
  expect_false("Hickorynut" %in% out$species_name)
})

test_that("the shorter name still matches when it appears alone", {
  pubs <- make_pubs("Recovery strategy for the Hickorynut")
  out  <- match_aliases(pubs, aliases)
  
  expect_equal(unique(out$species_name), "Hickorynut")
})

test_that("a document naming both species matches both", {
  pubs <- make_pubs("Hickorynut and Round Hickorynut compared")
  out  <- match_aliases(pubs, aliases)
  
  expect_setequal(unique(out$species_name), c("Hickorynut", "Round Hickorynut"))
})