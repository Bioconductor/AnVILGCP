test_that("show() method identifies the platform", {
    expect_output(
        show(gcp()), "class: gcp\nplatform: AnVIL on Google Cloud",
        fixed = TRUE
    )
})
