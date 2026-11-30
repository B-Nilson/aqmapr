test_that("WMS legends distinguish automatic, explicit and absent URLs", {
  layers <- make_wms_layers(
    urls = "https://example.invalid/wms",
    layers = c(a = "a", b = "b", c = "c", d = "d"),
    styles = "",
    class_names = "",
    legend_urls = c(NA_character_, "", "./icons/test.png", ""),
    legend_heading_only = c(FALSE, FALSE, FALSE, TRUE)
  )
  expect_match(layers[[1]]@legend_url, "GetLegendGraphic")
  expect_identical(layers[[2]]@legend_url, "")
  expect_false(layers[[2]]@legend_heading_only)
  expect_identical(layers[[3]]@legend_url, "./icons/test.png")
  expect_true(layers[[4]]@legend_heading_only)
})
