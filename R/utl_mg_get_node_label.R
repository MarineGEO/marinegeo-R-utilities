#' Get the display label of nested labelset nodes by scientific ID
#'
#' @description
#' Looks up the display label (the `from` column of `nested_labelsets`) for
#' each supplied `scientific_id` within a single tree. Returns a character
#' vector the same length as the input, so it can be used directly inside
#' [dplyr::mutate()].
#'
#' @param scientific_ids Character vector of `scientific_id` values to look up
#'   (e.g. `"FUNCTIONAL:GREEN_ALGAE"`). `NA` values are allowed and return
#'   `NA`.
#' @param tree_name Character scalar. Name of the tree to look in (e.g.
#'   `"vegetation"`), matched against the `tree_name` column of
#'   `nested_labelsets`.
#'
#' @return A character vector the same length as `scientific_ids`, holding the
#'   node label for each ID, or `NA` where the ID is `NA` or does not appear
#'   in the tree.
#'
#' @details
#' `tree_name` is required because the same `scientific_id` can appear in
#' several trees with different labels (e.g. `"FUNCTIONAL:GREEN_ALGAE"` is
#' `"green algae"` in `fouling` but `"Green Algae"` in `vegetation`).
#'
#' Within one tree, a curated group node can share its Aphia ID with the taxon
#' node beneath it (e.g. `"Gastropods"` and `"Gastropoda"` in
#' `oyster_density`). When that happens the group node's label (the row with
#' `type == "primary"`) is returned.
#'
#' @seealso [utl_mg_get_functional_groups()] to get a node's group-level
#'   ancestors as well.
#'
#' @export
#'
#' @examples
#' utl_mg_get_node_label("FUNCTIONAL:GREEN_ALGAE", tree_name = "vegetation")
#'
#' # Vectorized, with NA for unknown IDs
#' utl_mg_get_node_label(
#'   c("FUNCTIONAL:SEAGRASS", "FUNCTIONAL:NOT_A_NODE", NA),
#'   tree_name = "vegetation"
#' )
utl_mg_get_node_label <- function(scientific_ids, tree_name) {
  if (!is.character(scientific_ids) && !all(is.na(scientific_ids))) {
    stop("`scientific_ids` must be a character vector.")
  }
  if (!is.character(tree_name) || length(tree_name) != 1 || is.na(tree_name)) {
    stop("`tree_name` must be a single, non-NA character string.")
  }

  nl <- .mg_get_registry_table("nested_labelsets")
  fg <- nl[nl$tree_name == tree_name, , drop = FALSE]

  if (nrow(fg) == 0) {
    stop(
      "No rows in `nested_labelsets` for tree_name '",
      tree_name,
      "'. Available trees: ",
      paste(sort(unique(nl$tree_name)), collapse = ", "),
      "."
    )
  }

  # Put primary (group-level) rows first so match() picks them when a group
  # node shares its scientific_id with a taxon node in the same tree.
  is_primary <- if ("type" %in% names(fg)) {
    !is.na(fg$type) & fg$type == "primary"
  } else {
    rep(FALSE, nrow(fg))
  }
  fg <- fg[order(!is_primary), , drop = FALSE]

  fg$from[match(as.character(scientific_ids), fg$scientific_id)]
}
