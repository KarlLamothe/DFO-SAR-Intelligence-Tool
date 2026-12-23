library(testthat)
library(dplyr)
library(stringr)
library(purrr)

source("../scripts/00_helpers.R")

test_that("empty and junk values give no aliases", {
  expect_equal(extract_previous_names(NA), character(0))
  expect_equal(extract_previous_names(""), character(0))
  expect_equal(extract_previous_names("character(0)"), character(0))
  expect_equal(extract_previous_names("list()"), character(0))
})

test_that("a c() vector is split into separate names", {
  out <- extract_previous_names('c("Old Name A", "Old Name B")')
  expect_equal(out, c("Old Name A", "Old Name B"))
})

test_that("a plain string is returned trimmed", {
  expect_equal(extract_previous_names("  Old Name  "), "Old Name")
})

test_that("html tags are stripped", {
  expect_equal(extract_previous_scientific_names("<i>Salmo salar</i>"),
               "Salmo salar")
})

test_that("scientific names handle c() vectors", {
  out <- extract_previous_scientific_names('c("Genus one", "Genus two")')
  expect_equal(out, c("Genus one", "Genus two"))
})