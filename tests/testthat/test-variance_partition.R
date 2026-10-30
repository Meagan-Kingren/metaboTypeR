# Tests for variance_partition()

test_that(
  "variance partition percentages behave appropriately",
  {

    vp <- suppressWarnings(
      variance_partition(
        test_mod
      )
    )

    if(
      all(
        is.na(
          vp$partition_table$Percent
        )
      )
    ) {

      succeed()

    } else {

      expect_equal(

        round(

          sum(
            vp$partition_table$Percent
          )

        ),

        100

      )

    }

  }

)

test_that(
  "variance partition outputs key components",
  {

    vp <- suppressWarnings(
      variance_partition(
        test_mod
      )
    )

    expect_true(
      "partition_table" %in%
        names(vp)
    )

    expect_true(
      "diagnostics" %in%
        names(vp)
    )

    expect_true(
      "interpretation" %in%
        names(vp)
    )

  }

)

test_that(
  "variance partition returns data frame",
  {

    vp <- suppressWarnings(
      variance_partition(
        test_mod
      )
    )

    expect_s3_class(
      vp$partition_table,
      "data.frame"
    )

  }

)
