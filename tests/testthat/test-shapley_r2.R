# Tests for shapley_r2()

test_that(
  "shapley_r2 returns expected structure",
  {

    shp <- shapley_r2(
      test_mod
    )

    expect_s3_class(
      shp,
      "data.frame"
    )

    expect_true(
      "Variable" %in%
        names(shp)
    )

    expect_true(
      "Shapley_R2" %in%
        names(shp)
    )

    expect_gt(
      nrow(shp),
      0
    )

  }

)

test_that(
  "all Shapley values are finite",
  {

    shp <- shapley_r2(
      test_mod
    )

    expect_true(
      all(
        is.finite(
          shp$Shapley_R2
        )
      )
    )

  }

)
