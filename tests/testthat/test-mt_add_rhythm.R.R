# Tests for mt_add_rhythm()

test_that(
  "mt_add_rhythm validates input objects",
  {

    expect_error(
      mt_add_rhythm(
        list(),
        variable = "FoodInA_M"
      ),
      "metabo_analysis"
    )

  }
)

test_that(
  "mt_add_rhythm rejects missing variables",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    expect_error(
      mt_add_rhythm(
        analysis,
        variable = "not_a_real_channel"
      ),
      "Variable not found"
    )

  }
)

test_that(
  "mt_add_rhythm stores subject-level metrics",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    analysis <- mt_add_rhythm(
      analysis,
      variable = "FoodInA_M"
    )

    expect_true(
      "FoodInA_M" %in%
        names(analysis$rhythm)
    )

    expect_true(
      is.data.frame(
        analysis$rhythm$FoodInA_M$metrics
      )
    )

    expect_true(
      "subject.id" %in%
        names(
          analysis$rhythm$FoodInA_M$metrics
        )
    )

  }
)

test_that(
  "mt_add_rhythm records variable provenance",
  {

    data(sham_example)

    analysis <- mt_analysis(
      sham_example
    )

    analysis <- mt_add_rhythm(
      analysis,
      variable = "FoodInA_M"
    )

    result <- analysis$rhythm$FoodInA_M

    expect_equal(
      result$variable_requested,
      "FoodInA_M"
    )

    expect_true(
      result$variable_used %in%
        names(analysis$data)
    )

  }
)
