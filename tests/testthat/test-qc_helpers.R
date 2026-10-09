test_that("check_columns finds existing columns", {

  df <- data.frame(x = 1)

  expect_true(
    check_columns(df, "x")
  )

})

test_that("check_columns detects missing columns", {

  df <- data.frame(x = 1)

  expect_warning(

    result <- check_columns(
      df,
      "y"
    ),

    "Missing required columns"
  )

  expect_false(result)

})

test_that("fix_cumulative_resets works", {

  x <- c(
    0,1,2,3,
    0,1,2
  )

  expect_equal(

    fix_cumulative_resets(x),

    c(
      0,1,2,3,
      3,4,5
    )

  )

})

test_that("calculate_events works", {

  expect_equal(

    calculate_events(
      c(0,1,2,3,3,4,5)
    ),

    c(
      0,1,1,1,0,1,1
    )

  )

})
