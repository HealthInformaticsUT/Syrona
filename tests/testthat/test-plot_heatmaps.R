# Three concepts in the display order 3, 1, 2. Concepts 2 and 3 have different
# full names that shorten to the same label. The known fold values are in
# `log2_pr`: +2 is the top of the orange scale, -2 the top of the blue scale.
long_name <- function(ending) paste0("sharedconcept", strrep("x", 120), ending)

heatmap_input <- function(sexes = c("F", "M")) {
  concepts <- data.frame(
    concept_id = 1:3,
    concept_name = c("plainconcept", long_name("A"), long_name("B")),
    concept_code = c("111", "222", "333"),
    log2_pr = c(2, -2, 0)
  )
  strata <- expand.grid(
    concept_id = 1:3, sex = sexes, age_group = c("10-19", "20-29"),
    stringsAsFactors = FALSE
  )
  data <- merge(strata, concepts, by = "concept_id")
  data$ci_low <- data$log2_pr - 0.1
  data$ci_high <- data$log2_pr + 0.1
  data$p_value <- 0.01
  data
}

heatmap_weights <- data.frame(
  concept_id = 1:3,
  concept_name = c("plainconcept", long_name("A"), long_name("B")),
  pop_weight = c(10, 1, 0.1)
)

make_heatmap <- function(sexes = c("F", "M"), concept_order = c(3L, 1L, 2L),
                         concept_weights = heatmap_weights) {
  build_heatmap(heatmap_input(sexes), "Reference", "Comparison", scale_mode = "fold",
                concept_weights = concept_weights, concept_order = concept_order)
}

# The ggplot object build_heatmap() hands to girafe().
heatmap_plot <- function(...) {
  local_mocked_bindings(girafe = function(ggobj, ...) ggobj, .package = "ggiraph")
  make_heatmap(...)
}

rows_top_to_bottom <- function(plot) {
  tiles <- ggplot2::ggplot_build(plot)$data[[1]]
  rows <- unique(tiles[, c("data_id", "y")])
  as.character(rows$data_id[order(-rows$y)])
}

svg_text_count <- function(svg, text) {
  hits <- gregexpr(paste0(">", text), svg, fixed = TRUE)[[1]]
  sum(hits > 0)
}

test_that("the heatmap has one panel per sex", {
  skip_on_cran()

  expect_equal(nrow(ggplot2::ggplot_build(heatmap_plot())$layout$layout), 2)
  expect_equal(nrow(ggplot2::ggplot_build(heatmap_plot("F"))$layout$layout), 1)
})

test_that("every concept has its own row, also when shortened names are identical", {
  skip_on_cran()
  expect_equal(truncate_name(long_name("A")), truncate_name(long_name("B")))

  tiles <- ggplot2::ggplot_build(heatmap_plot())$data[[1]]
  rows <- unique(tiles[, c("data_id", "y")])

  expect_equal(nrow(rows), 3)
  expect_equal(length(unique(rows$y)), 3)
  expect_equal(svg_text_count(make_heatmap()$x$html, "sharedconcept"), 2)
})

test_that("rows follow concept_order from top to bottom", {
  skip_on_cran()

  tiles <- ggplot2::ggplot_build(heatmap_plot())$data[[1]]
  rows <- unique(tiles[, c("data_id", "y")])

  expect_equal(length(unique(rows$y)), 3)
  expect_equal(as.character(rows$data_id[order(-rows$y)]), c("3", "1", "2"))
})

test_that("a concept missing from concept_order is still shown, last", {
  skip_on_cran()

  expect_equal(rows_top_to_bottom(heatmap_plot(concept_order = c(3L, 1L))), c("3", "1", "2"))
})

test_that("without concept_order the rows are sorted by name", {
  skip_on_cran()

  rows <- rows_top_to_bottom(heatmap_plot(concept_order = NULL, concept_weights = NULL))
  expect_equal(rows, c("1", "2", "3"))
})

test_that("the heatmap labels sex, age groups and the x axis", {
  skip_on_cran()
  svg <- make_heatmap()$x$html

  expect_equal(svg_text_count(svg, "FEMALE"), 1)
  expect_equal(svg_text_count(svg, "MALE"), 1)
  # Each age range is shown at the top and bottom of both panels
  expect_equal(svg_text_count(svg, "10-19"), 4)
  expect_equal(svg_text_count(svg, "20-29"), 4)
  expect_equal(svg_text_count(svg, "Age Group"), 1)

  one_sex <- make_heatmap("F")$x$html
  expect_equal(svg_text_count(one_sex, "FEMALE"), 1)
  expect_equal(svg_text_count(one_sex, "MALE"), 0)
})

test_that("rows have a thin gap and columns touch", {
  skip_on_cran()

  tiles <- ggplot2::ggplot_build(heatmap_plot())$data[[1]]

  expect_equal(unique(round(tiles$ymax - tiles$ymin, 2)), 0.84)
  expect_equal(unique(round(tiles$xmax - tiles$xmin, 2)), 1)
})

test_that("tooltips, click ids and the Syrona colours are kept", {
  skip_on_cran()

  tiles <- ggplot2::ggplot_build(heatmap_plot())$data[[1]]

  expect_setequal(as.character(tiles$data_id), c("1", "2", "3"))
  plain <- tiles[as.character(tiles$data_id) == "1", ]
  expect_true(all(grepl("plainconcept", plain$tooltip, fixed = TRUE)))
  expect_true(all(grepl("Code: 111", plain$tooltip, fixed = TRUE)))
  expect_true(all(grepl("Population: 10% of persons", plain$tooltip, fixed = TRUE)))
  expect_equal(toupper(unique(plain$fill)), toupper(COLOR_DS_COMP))

  second <- tiles[as.character(tiles$data_id) == "2", ]
  expect_equal(toupper(unique(second$fill)), toupper(COLOR_DS_REF))
})
