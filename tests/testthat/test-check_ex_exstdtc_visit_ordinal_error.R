
EX <- data.frame(USUBJID = 101:102,
                EXTRT = rep(c("A", "B"), 5),
                EXSTDTC = rep(c("2017-01-01T08:25", "2017-01-05T09:25",
                 "2017-01-15T10:25","2017-01-20T08:25","2017-01-25T08:25"), 2),
                VISITNUM = rep(1:5,2),
                VISIT = rep(c("Cycle 1", "Cycle 2", "Cycle 3", "Cycle 4", "uNscheDuledd"), 2),
                stringsAsFactors = FALSE)


test_that("Function returns true when no errors are present", {
  
  expect_true(check_ex_exstdtc_visit_ordinal_error(EX))
  
})

test_that("Function returns false when errors are present (earlier date)", {
  
  EX1 <- EX
  EX1$EXSTDTC[EX1$USUBJID == 101 & EX1$VISIT == "Cycle 4"] <- "2017-01-10T08:25"
  EX1$EXSTDTC[EX1$USUBJID == 102 & EX1$VISIT == "Cycle 2"] <- "2017-01-01T06:25"
  
  
  expect_false(check_ex_exstdtc_visit_ordinal_error(EX1))
  
})

test_that("Function returns false when errors are present (same date, but different time)", {
  
  EX2 <- EX
  EX2$EXSTDTC[EX2$USUBJID == 101 & EX2$VISIT == "Cycle 5"] <- "2017-01-10T08:25"
  EX2$EXSTDTC[EX2$USUBJID == 102 & EX2$VISIT == "Cycle 3"] <- "2017-01-01T06:25"  
  
  expect_false(check_ex_exstdtc_visit_ordinal_error(EX2))
  
})



test_that("Function returns true when no errors are present in records not starting with 'UNSCHED'", {
  
  EX2 <- EX
  EX2$EXSTDTC[EX2$USUBJID == 101 & EX2$VISIT == "UNSCHEDULED 1.03"] <- "2017-01-10T08:25"
  EX2$EXSTDTC[EX2$USUBJID == 102 & EX2$VISIT == "UNSCHEDULED 1.01"] <- "2017-01-01T06:25"  
  
  expect_true(check_ex_exstdtc_visit_ordinal_error(EX2))
  
})

test_that("Function returns false when VISIT is all missing", {

  EX_MISS <- EX
  EX_MISS$VISIT <- NA

  res <- check_ex_exstdtc_visit_ordinal_error(EX_MISS)
  expect_false(res)
  expect_null(attr(res, "data"))

  EX_EMPTY <- EX
  EX_EMPTY$VISIT <- ""

  res_empty <- check_ex_exstdtc_visit_ordinal_error(EX_EMPTY)
  expect_false(res_empty)
  expect_null(attr(res_empty, "data"))

})

test_that("Function returns false when no eligible records remain after excluding missing VISIT and unscheduled visits", {

  EX_NONE <- EX
  EX_NONE$VISIT[EX_NONE$VISIT != "uNscheDuledd"] <- NA

  res <- check_ex_exstdtc_visit_ordinal_error(EX_NONE)
  expect_false(res)
  expect_null(attr(res, "data"))

})

test_that("Function handles partial missing VISIT values without error", {

  EX_PARTIAL <- EX
  EX_PARTIAL$VISIT[EX_PARTIAL$USUBJID == 101 & EX_PARTIAL$VISIT == "Cycle 2"] <- NA
  expect_true(check_ex_exstdtc_visit_ordinal_error(EX_PARTIAL))

  EX_PARTIAL$EXSTDTC[EX_PARTIAL$USUBJID == 101 & EX_PARTIAL$VISIT == "Cycle 4"] <- "2017-01-10T08:25"
  res_err <- check_ex_exstdtc_visit_ordinal_error(EX_PARTIAL)
  expect_false(res_err)
  expect_s3_class(attr(res_err, "data"), "data.frame")

})
