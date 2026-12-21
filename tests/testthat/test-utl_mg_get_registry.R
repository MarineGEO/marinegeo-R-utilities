# ---------------------------------------------------------------------------
# Shared fixtures
# ---------------------------------------------------------------------------

.partner_codes <- data.frame(
  partner_code = c("USA-MDA", "BLZ-CBC", "AUS-SYD"),
  partner_name = c("Maryland", "Calabash Caye", "Sydney"),
  institution = c("SERC", "BCB", "UNSW"),
  partner_type = c("observatory", "project", "observatory"),
  stringsAsFactors = FALSE
)

.site_codes <- data.frame(
  partner_code = c("USA-MDA", "USA-MDA", "BLZ-CBC"),
  site_code = c("RHO-001", "CHB-001", "CCN-001"),
  site_name = c("Rhode River", "Chesapeake Bay", "Calabash Caye North"),
  country = c("USA", "USA", "BLZ"),
  habitat = c("seagrass", "estuary", "coral reef"),
  latitude = c(38.88, 38.72, 17.21),
  longitude = c(-76.55, -76.40, -87.90),
  stringsAsFactors = FALSE
)

.observation_lookup <- data.frame(
  scientific_name = c("Zostera marina", "Halodule wrightii"),
  scientific_id = c("APHIA:374p", "APHIA:374q"),
  stringsAsFactors = FALSE
)

.taxonomic_lookup <- data.frame(
  id = c(1L, 2L, 3L),
  scientific_id = c("APHIA:51", "APHIA:374534", "APHIA:145792"),
  parent_id = c(NA_character_, "APHIA:51", "APHIA:51"),
  rank = c("Kingdom", "Species", "Species"),
  name = c("Animalia", "Zostera marina", "Posidonia oceanica"),
  stringsAsFactors = FALSE
)

.nested_labelsets <- data.frame(
  scientific_id = c("FUNCTIONAL:1", "FUNCTIONAL:2"),
  parent_id = c(NA_character_, "FUNCTIONAL:1"),
  functional_group_name = c("Seagrasses", "Tropical seagrasses"),
  enroll_all_lower_ranks = c(FALSE, TRUE),
  stringsAsFactors = FALSE
)

.data_index <- data.frame(
  table_id = c("sav_cover_v1", "sav_density_v1"),
  protocol = c("seagrass", "seagrass"),
  table_name = c("SAV Percent Cover", "SAV Shoot Density"),
  stringsAsFactors = FALSE
)

.database_structure <- data.frame(
  protocol = c("seagrass", "seagrass", "seagrass", "seagrass"),
  table_id = c(
    "sav_cover_v1",
    "sav_cover_v1",
    "sav_cover_v1",
    "sav_density_v1"
  ),
  column_name = c("site_code", "site_name", "percent_cover", "shoot_density"),
  column_id = c(
    "site_code_marinegeo",
    "site_name_marinegeo",
    "percent_cover",
    "shoot_density"
  ),
  data_type = c("STRING", "STRING", "DOUBLE", "DOUBLE"),
  uuid_identity = c(FALSE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE
)

.column_ids <- data.frame(
  column_id = c(
    "site_code_marinegeo",
    "site_name_marinegeo",
    "percent_cover",
    "shoot_density",
    "habitat"
  ),
  label = c(
    "Site code",
    "Site name",
    "Percent cover",
    "Shoot density",
    "Habitat"
  ),
  unit = c(NA_character_, NA_character_, "percent", "shoots/m2", NA_character_),
  stringsAsFactors = FALSE
)

.controlled_vocabularies <- data.frame(
  column_id = c("habitat", "habitat", "percent_cover"),
  value = c("seagrass", "mixed", "seagrass"),
  stringsAsFactors = FALSE
)

.numeric_ranges <- data.frame(
  rule_id = c("percent_cover", "shoot_density"),
  column_id = c("percent_cover", "shoot_density"),
  scope_type = c(NA_character_, NA_character_),
  scope_value = c(NA_character_, NA_character_),
  min_fail = c(0, NA_real_),
  max_fail = c(100, 500),
  min_warn = c(NA_real_, NA_real_),
  max_warn = c(80, 300),
  range_type = c("inclusive", "inclusive"),
  stringsAsFactors = FALSE
)

.column_lookups <- data.frame(
  column_id = c(
    "site_code_marinegeo",
    "site_name_marinegeo",
    "scientific_name_seagrass_only"
  ),
  registry_table = c("site_codes", "site_codes", "observation_lookup"),
  registry_column = c("site_code", "site_name", "scientific_name"),
  scope_type = c(NA_character_, NA_character_, "in_labelset"),
  scope_value = c(NA_character_, NA_character_, "vegetation:Seagrass"),
  stringsAsFactors = FALSE
)

.mock_metadata <- list(
  partner_codes = .partner_codes,
  site_codes = .site_codes,
  observation_lookup = .observation_lookup,
  taxonomic_lookup = .taxonomic_lookup,
  nested_labelsets = .nested_labelsets,
  data_index = .data_index,
  database_structure = .database_structure,
  column_ids = .column_ids,
  controlled_vocabularies = .controlled_vocabularies,
  numeric_ranges = .numeric_ranges,
  column_lookups = .column_lookups
)

# ---------------------------------------------------------------------------
# Happy path — full table retrieval (original tables)
# ---------------------------------------------------------------------------

test_that("returns full partner_codes table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("partner_codes")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c("partner_code", "partner_name", "institution", "partner_type") %in%
      colnames(result)
  ))
  expect_false("country" %in% colnames(result))
  expect_equal(nrow(result), nrow(.partner_codes))
})

test_that("returns full site_codes table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("site_codes")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c(
      "partner_code",
      "site_code",
      "site_name",
      "country",
      "habitat",
      "latitude",
      "longitude"
    ) %in%
      colnames(result)
  ))
  expect_equal(nrow(result), nrow(.site_codes))
})

test_that("returns full observation_lookup table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("observation_lookup")

  expect_s3_class(result, "data.frame")
  expect_true(all(c("scientific_name", "scientific_id") %in% colnames(result)))
  expect_equal(nrow(result), nrow(.observation_lookup))
})

# ---------------------------------------------------------------------------
# Happy path — full table retrieval (new tables)
# ---------------------------------------------------------------------------

test_that("returns full taxonomic_lookup table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("taxonomic_lookup")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c("id", "scientific_id", "parent_id", "rank", "name") %in% colnames(result)
  ))
  expect_equal(nrow(result), nrow(.taxonomic_lookup))
})

test_that("returns full nested_labelsets table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("nested_labelsets")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c(
      "scientific_id",
      "parent_id",
      "functional_group_name",
      "enroll_all_lower_ranks"
    ) %in%
      colnames(result)
  ))
  expect_equal(nrow(result), nrow(.nested_labelsets))
})

test_that("returns full data_index table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("data_index")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c("table_id", "protocol", "table_name") %in% colnames(result)
  ))
  expect_equal(nrow(result), nrow(.data_index))
})

test_that("returns full database_structure table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("database_structure")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c(
      "protocol",
      "table_id",
      "column_name",
      "data_type",
      "uuid_identity"
    ) %in%
      colnames(result)
  ))
  expect_equal(nrow(result), nrow(.database_structure))
})

test_that("returns full controlled_vocabularies table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("controlled_vocabularies")

  expect_s3_class(result, "data.frame")
  expect_true(all(c("column_id", "value") %in% colnames(result)))
  expect_equal(nrow(result), nrow(.controlled_vocabularies))
})

test_that("returns full column_ids dictionary with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("column_ids")

  expect_s3_class(result, "data.frame")
  expect_true(all(c("column_id", "label", "unit") %in% colnames(result)))
  expect_equal(nrow(result), nrow(.column_ids))
})

test_that("returns full column_lookups table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("column_lookups")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c(
      "column_id",
      "registry_table",
      "registry_column",
      "scope_type",
      "scope_value"
    ) %in%
      colnames(result)
  ))
  expect_equal(nrow(result), nrow(.column_lookups))
})

test_that("column_lookups filters on scope_type", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("column_lookups", scope_type = "in_labelset")

  expect_equal(nrow(result), 1L)
  expect_equal(result$column_id, "scientific_name_seagrass_only")
})

test_that("returns full numeric_ranges table with expected columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("numeric_ranges")

  expect_s3_class(result, "data.frame")
  expect_true(all(
    c(
      "rule_id",
      "column_id",
      "scope_type",
      "scope_value",
      "min_fail",
      "max_fail",
      "min_warn",
      "max_warn",
      "range_type"
    ) %in%
      colnames(result)
  ))
  expect_equal(nrow(result), nrow(.numeric_ranges))
})

# ---------------------------------------------------------------------------
# Filtering — single value
# ---------------------------------------------------------------------------

test_that("single filter returns matching subset", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("site_codes", partner_code = "USA-MDA")

  expect_equal(nrow(result), 2L)
  expect_true(all(result$partner_code == "USA-MDA"))
})

test_that("filtering controlled_vocabularies by column_id returns matching rows", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry(
    "controlled_vocabularies",
    column_id = "percent_cover"
  )

  expect_equal(nrow(result), 1L)
  expect_true(all(result$column_id == "percent_cover"))
})

test_that("filtering numeric_ranges by column_id returns matching rows", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry("numeric_ranges", column_id = "percent_cover")

  expect_equal(nrow(result), 1L)
  expect_true(all(result$column_id == "percent_cover"))
})

test_that("rules are no longer addressable by table_id", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  # The re-key means a rule has no table of its own; asking for one is an
  # error rather than a silently unfiltered table.
  expect_error(
    utl_mg_get_registry("numeric_ranges", table_id = "sav_cover_v1"),
    "Unknown filter column"
  )
})

# ---------------------------------------------------------------------------
# Filtering — multi-value vector
# ---------------------------------------------------------------------------

test_that("multi-value filter returns union of matching rows", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry(
    "site_codes",
    partner_code = c("USA-MDA", "BLZ-CBC")
  )

  expect_equal(nrow(result), 3L)
  expect_true(all(result$partner_code %in% c("USA-MDA", "BLZ-CBC")))
})

# ---------------------------------------------------------------------------
# Filtering — multi-column AND logic
# ---------------------------------------------------------------------------

test_that("two filter args are combined with AND logic", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  result <- utl_mg_get_registry(
    "site_codes",
    partner_code = "USA-MDA",
    habitat = "seagrass"
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$site_name, "Rhode River")
})

# ---------------------------------------------------------------------------
# Error: invalid table name
# ---------------------------------------------------------------------------

test_that("stops with informative error for unrecognized table", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_error(
    utl_mg_get_registry("bad_table"),
    "not a recognized registry table"
  )
})

test_that("stops when table is not a single character string", {
  expect_error(
    utl_mg_get_registry(123),
    "`table` must be a single non-NA character string"
  )
})

# ---------------------------------------------------------------------------
# Error: unknown filter column
# ---------------------------------------------------------------------------

test_that("stops with informative error for unknown filter column", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_error(
    utl_mg_get_registry("site_codes", not_a_col = "USA-MDA"),
    "Unknown filter column"
  )
})

test_that("error for unknown filter column lists valid columns", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_error(
    utl_mg_get_registry("site_codes", not_a_col = "x"),
    "partner_code"
  )
})

# ---------------------------------------------------------------------------
# Empty result
# ---------------------------------------------------------------------------

test_that("returns 0-row data frame and emits message when filter matches nothing", {
  local_mocked_bindings(
    marinegeo_metadata = .mock_metadata,
    .package = "marinegeo.utils"
  )

  expect_message(
    result <- utl_mg_get_registry("site_codes", partner_code = "ZZZ-XXX"),
    "No rows matched"
  )
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)
})
