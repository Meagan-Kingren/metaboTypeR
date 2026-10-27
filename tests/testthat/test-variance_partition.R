# Tests for variance_partition()

test_that(
  "variance partition sums to 100 percent",
  {

    vp <- variance_partition(
      test_mod
    )

    expect_equal(

      round(
        sum(
          vp$partition_table$
            Percent
        )
      ),

      100

    )

  }

)

test_that(
  "variance partition outputs key components",
  {

    vp <- variance_partition(
      test_mod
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
