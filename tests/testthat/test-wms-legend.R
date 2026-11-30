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

wms_test_layer <- function(group = "test", legend_url = "", ...) {
  WMSLayer(url = "https://example.invalid/wms", layer = "test",
           style = "", group = group, legend_url = legend_url,
           display_by_default = FALSE, ...)
}

wms_calls <- function(map, method) {
  Filter(function(x) identical(x$method, method), map$x$calls)
}

test_that("invalid legend arguments fail at construction", {
  expect_error(wms_test_layer(legend_url = c("a", "b")), "legend_url")
  expect_error(wms_test_layer(legend_heading_only = NA), "TRUE or FALSE")
  expect_error(wms_test_layer(legend_heading_only = logical(0)), "TRUE or FALSE")
  expect_match(wms_test_layer(legend_url = character(0))@legend_url, "GetLegendGraphic")
})

test_that("widget controls are absent, heading-only or lazy as specified", {
  map <- leaflet::leaflet() |> add_to_map(layer = wms_test_layer())
  expect_length(wms_calls(map, "addControl"), 0)
  expect_length(wms_calls(map, "addWMSTiles"), 1)
  methods <- vapply(map$x$calls, function(x) x$method, character(1))
  expect_lt(match("hideGroup", methods), match("addWMSTiles", methods))
  heading <- leaflet::leaflet() |>
    add_to_map(layer = wms_test_layer(legend_heading_only = TRUE))
  expect_length(wms_calls(heading, "addControl"), 1)
  expect_false(grepl("<img", wms_calls(heading, "addControl")[[1]]$args[[1]], fixed = TRUE))
  lazy <- leaflet::leaflet() |>
    add_to_map(layer = wms_test_layer(legend_url = "https://example.invalid/legend.png"))
  html <- wms_calls(lazy, "addControl")[[1]]$args[[1]]
  expect_match(html, "data-legend-src=", fixed = TRUE)
  expect_false(grepl(" src=", html, fixed = TRUE))
})

test_that("group legends deduplicate and conflicts fail explicitly", {
  a <- wms_test_layer(legend_url = "a.png")
  map <- leaflet::leaflet() |> add_to_map(layer = a)
  map <- map |> add_to_map(layer = a) |> add_to_map(layer = wms_test_layer())
  expect_length(wms_calls(map, "addControl"), 1)
  expect_length(wms_calls(map, "addWMSTiles"), 3)
  expect_length(map$jsHooks$render, 1)
  expect_error(add_to_map(wms_test_layer(legend_url = "b.png"), map),
               "Conflicting WMS legend")
  expect_error(add_to_map(wms_test_layer(legend_url = "a.png", legend_position = "topright"), map),
               "Conflicting WMS legend")
})

test_that("group names travel as structured render data", {
  group <- "a'b\\c\n"
  map <- leaflet::leaflet() |>
    add_to_map(layer = wms_test_layer(group, "a.png"))
  expect_identical(map$jsHooks$render[[1]]$data$group, group)
  expect_false(grepl(group, map$jsHooks$render[[1]]$code, fixed = TRUE))
})
