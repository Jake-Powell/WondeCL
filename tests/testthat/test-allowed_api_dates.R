
# ============================================================
# Tests: allowed_api_dates.R
# ============================================================

# Restore the user's existing R option and session override
# after each test, avoiding changes to other tests.

.with_api_date_settings <- function(code) {
  
  old_option <- getOption(
    "WondeCL.allowed_api_dates",
    default = NULL
  )
  
  old_override <- .allowed_api_dates$windows
  
  on.exit({
    
    options(
      WondeCL.allowed_api_dates = old_option
    )
    
    .allowed_api_dates$windows <- old_override
    
  }, add = TRUE)
  
  force(code)
}


testthat::test_that("Package defaults are available", {
  
  .with_api_date_settings({
    
    options(WondeCL.allowed_api_dates = NULL)
    reset_allowed_api_dates()
    
    result <- get_allowed_api_dates(source = TRUE)
    
    testthat::expect_identical(
      result$source,
      "package defaults"
    )
    
    testthat::expect_identical(
      result$dates,
      character(0)
    )
  })
})


testthat::test_that("R option overrides package defaults", {
  
  .with_api_date_settings({
    
    options(
      WondeCL.allowed_api_dates = c(
        "01/03-31/03",
        "01/10-31/10"
      )
    )
    
    reset_allowed_api_dates()
    
    result <- get_allowed_api_dates(source = TRUE)
    
    testthat::expect_identical(
      result$source,
      "R option"
    )
    
    testthat::expect_identical(
      result$dates,
      c("01/03-31/03", "01/10-31/10")
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-03-15"))
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-09-15"))
    )
  })
})


testthat::test_that("Session override takes highest priority", {
  
  .with_api_date_settings({
    
    options(
      WondeCL.allowed_api_dates = "01/09-30/09"
    )
    
    reset_allowed_api_dates()
    
    set_allowed_api_dates("01/03-31/03")
    
    result <- get_allowed_api_dates(source = TRUE)
    
    testthat::expect_identical(
      result$source,
      "session"
    )
    
    testthat::expect_identical(
      result$dates,
      "01/03-31/03"
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-03-15"))
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-09-15"))
    )
  })
})


testthat::test_that("Reset restores R option dates", {
  
  .with_api_date_settings({
    
    options(
      WondeCL.allowed_api_dates = "01/09-30/09"
    )
    
    reset_allowed_api_dates()
    
    set_allowed_api_dates("01/03-31/03")
    
    testthat::expect_identical(
      get_allowed_api_dates(),
      "01/03-31/03"
    )
    
    reset_allowed_api_dates()
    
    testthat::expect_identical(
      get_allowed_api_dates(),
      "01/09-30/09"
    )
    
    testthat::expect_identical(
      get_allowed_api_dates(source = TRUE)$source,
      "R option"
    )
  })
})


testthat::test_that("Changes to R option are read dynamically", {
  
  .with_api_date_settings({
    
    reset_allowed_api_dates()
    
    options(
      WondeCL.allowed_api_dates = "01/03-31/03"
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-03-15"))
    )
    
    options(
      WondeCL.allowed_api_dates = "01/04-30/04"
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-03-15"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-04-15"))
    )
  })
})


testthat::test_that("Allowed ranges include both endpoints", {
  
  .with_api_date_settings({
    
    set_allowed_api_dates("01/09-30/09")
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-08-31"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-09-01"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-09-30"))
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-10-01"))
    )
  })
})


testthat::test_that("Multiple annual date ranges are supported", {
  
  .with_api_date_settings({
    
    set_allowed_api_dates(
      c("01/09-30/09", "24/11-24/12")
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-09-15"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-11-24"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-12-24"))
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-11-23"))
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-12-25"))
    )
  })
})


testthat::test_that("Ranges crossing New Year are supported", {
  
  .with_api_date_settings({
    
    set_allowed_api_dates("20/12-10/01")
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-12-20"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2026-12-31"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2027-01-01"))
    )
    
    testthat::expect_true(
      .is_allowed_api_date(as.Date("2027-01-10"))
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2027-01-11"))
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-12-19"))
    )
  })
})


testthat::test_that("Empty R option blocks all queries", {
  
  .with_api_date_settings({
    
    options(
      WondeCL.allowed_api_dates = character(0)
    )
    
    reset_allowed_api_dates()
    
    testthat::expect_length(
      get_allowed_api_dates(),
      0L
    )
    
    testthat::expect_false(
      .is_allowed_api_date(as.Date("2026-09-15"))
    )
    
    testthat::expect_error(
      .check_allowed_api_date(
        as.Date("2026-09-15")
      ),
      "None configured"
    )
  })
})


testthat::test_that("Invalid calendar dates are rejected", {
  
  .with_api_date_settings({
    
    testthat::expect_error(
      set_allowed_api_dates("01/09-31/09"),
      "Invalid calendar date"
    )
    
    testthat::expect_error(
      set_allowed_api_dates("32/01-10/02"),
      "Invalid calendar date"
    )
    
    testthat::expect_error(
      set_allowed_api_dates("01/13-10/02"),
      "Invalid calendar date"
    )
    
    testthat::expect_error(
      set_allowed_api_dates("01/09/2026-30/09/2026"),
      "DD/MM-DD/MM"
    )
  })
})


testthat::test_that("Invalid R option produces an error", {
  
  .with_api_date_settings({
    
    reset_allowed_api_dates()
    
    options(
      WondeCL.allowed_api_dates = "01/09-31/09"
    )
    
    testthat::expect_error(
      get_allowed_api_dates(),
      "Invalid calendar date"
    )
    
    testthat::expect_error(
      .check_allowed_api_date(
        as.Date("2026-09-15")
      ),
      "Invalid calendar date"
    )
  })
})


testthat::test_that("Invalid updates preserve previous settings", {
  
  .with_api_date_settings({
    
    set_allowed_api_dates("01/09-30/09")
    
    testthat::expect_error(
      set_allowed_api_dates("01/09-31/09"),
      "Invalid calendar date"
    )
    
    testthat::expect_identical(
      get_allowed_api_dates(),
      "01/09-30/09"
    )
  })
})


testthat::test_that("Error messages include date and allowed windows", {
  
  .with_api_date_settings({
    
    options(
      WondeCL.allowed_api_dates = "01/09-30/09"
    )
    
    reset_allowed_api_dates()
    
    testthat::expect_error(
      .check_allowed_api_date(
        as.Date("2026-10-15")
      ),
      "15/10/2026"
    )
    
    testthat::expect_error(
      .check_allowed_api_date(
        as.Date("2026-10-15")
      ),
      "01/09-30/09"
    )
    
    testthat::expect_error(
      .check_allowed_api_date(
        as.Date("2026-10-15")
      ),
      "R option"
    )
  })
})


testthat::test_that("Valid dates pass without an error", {
  
  .with_api_date_settings({
    
    set_allowed_api_dates("01/09-30/09")
    
    testthat::expect_invisible(
      .check_allowed_api_date(
        as.Date("2026-09-15")
      )
    )
  })
})


testthat::test_that("Date-range configuration is normalised", {
  
  .with_api_date_settings({
    
    set_allowed_api_dates(
      c(
        " 01/09 - 30/09 ",
        "01/09-30/09"
      )
    )
    
    testthat::expect_identical(
      get_allowed_api_dates(),
      "01/09-30/09"
    )
  })
})


testthat::test_that("Invalid date argument is rejected", {
  
  .with_api_date_settings({
    
    set_allowed_api_dates("01/09-30/09")
    
    testthat::expect_error(
      .is_allowed_api_date("2026-09-15"),
      "date must be a single valid Date"
    )
    
    testthat::expect_error(
      .is_allowed_api_date(as.Date(NA)),
      "date must be a single valid Date"
    )
  })
})

