soi_path <- path.expand("~/Documents/Data/irs_zip_soi")

test_that("duckdb_load_prepare_soi parses year from file name and accepts upper-case states", {
  skip_if_not(dir.exists(soi_path), "local IRS SOI files not available")
  years <- as.integer(sub("zipcode(\\d{4}).*", "\\1", list.files(soi_path, "^zipcode\\d{4}")))
  x <- duckdb_load_prepare_soi(states = "CT", path = file.path(soi_path, "*.csv.gz"))
  expect_setequal(unique(x$year), years)
  expect_true(all(x$state == "CT"))
})
