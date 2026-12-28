# Mock nested_labelsets with two trees. "FUNCTIONAL:GREEN" appears in both
# with different labels; "APHIA:101" is shared by a primary group node and
# the taxon node beneath it within tree_a.

mock_nl <- data.frame(
  from = c("Algae", "Green Algae", "Gastropods", "Gastropoda", "green algae"),
  to = c("Root", "Algae", "Root", "Gastropods", "Root"),
  scientific_id = c(
    "FUNCTIONAL:ALGAE",
    "FUNCTIONAL:GREEN",
    "APHIA:101",
    "APHIA:101",
    "FUNCTIONAL:GREEN"
  ),
  type = c(NA, NA, "primary", NA, NA),
  tree_name = c("tree_a", "tree_a", "tree_a", "tree_a", "tree_b"),
  stringsAsFactors = FALSE
)

mock_metadata <- list(nested_labelsets = mock_nl)

test_that("returns the label for a single ID", {
  local_mocked_bindings(
    marinegeo_metadata = mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_identical(
    utl_mg_get_node_label("FUNCTIONAL:GREEN", "tree_a"),
    "Green Algae"
  )
})

test_that("label depends on the tree", {
  local_mocked_bindings(
    marinegeo_metadata = mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_identical(
    utl_mg_get_node_label("FUNCTIONAL:GREEN", "tree_b"),
    "green algae"
  )
})

test_that("is vectorized and returns NA for unknown or NA IDs", {
  local_mocked_bindings(
    marinegeo_metadata = mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_identical(
    utl_mg_get_node_label(
      c("FUNCTIONAL:ALGAE", "FUNCTIONAL:NOPE", NA, "FUNCTIONAL:GREEN"),
      "tree_a"
    ),
    c("Algae", NA, NA, "Green Algae")
  )
})

test_that("empty input returns empty character vector", {
  local_mocked_bindings(
    marinegeo_metadata = mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_identical(utl_mg_get_node_label(character(0), "tree_a"), character(0))
})

test_that("primary node wins when an ID is shared within a tree", {
  local_mocked_bindings(
    marinegeo_metadata = mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_identical(utl_mg_get_node_label("APHIA:101", "tree_a"), "Gastropods")
})

test_that("works when the table has no type column", {
  local_mocked_bindings(
    marinegeo_metadata = list(nested_labelsets = mock_nl[, -4]),
    .package = "marinegeo.utils"
  )

  expect_identical(
    utl_mg_get_node_label("FUNCTIONAL:ALGAE", "tree_a"),
    "Algae"
  )
})

test_that("errors on an unknown tree, listing available trees", {
  local_mocked_bindings(
    marinegeo_metadata = mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_error(
    utl_mg_get_node_label("FUNCTIONAL:GREEN", "no_such_tree"),
    "Available trees: tree_a, tree_b"
  )
})

test_that("validates arguments", {
  local_mocked_bindings(
    marinegeo_metadata = mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_error(utl_mg_get_node_label(1, "tree_a"), "character vector")
  expect_error(utl_mg_get_node_label("x", c("a", "b")), "single")
  expect_error(utl_mg_get_node_label("x", NA_character_), "single")
})
