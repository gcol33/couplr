# ==============================================================================
# Unified Output Layer - match_data() generic
# ==============================================================================

#' Extract Analysis-Ready Data from a Matching Result
#'
#' A generic function that converts any couplr matching result into a single
#' analysis-ready data frame with \code{weights}, \code{subclass}, and
#' \code{distance} columns. This is the couplr equivalent of MatchIt's
#' \code{match.data()}.
#'
#' @param result A couplr result object (matching_result, full_matching_result,
#'   cem_result, or subclass_result)
#' @param ... Additional arguments passed to methods
#'
#' @return A tibble with all original variables plus standardized columns. A
#'   column of the data that already has one of these names is replaced, with
#'   a warning when that changes its values:
#' \describe{
#'   \item{id}{Unit identifier}
#'   \item{treatment}{1 for left/treated, 0 for right/control}
#'   \item{weights}{Matching weights}
#'   \item{subclass}{Matched group/stratum identifier}
#'   \item{distance}{Matching distance (where applicable)}
#' }
#'
#' @details
#' The output format is compatible with downstream packages like \pkg{cobalt},
#' \pkg{WeightIt}, and \pkg{marginaleffects}. The stacked (long) format with
#' \code{treatment} and \code{weights} columns is the standard layout expected
#' by these tools.
#'
#' @examples
#' set.seed(42)
#' left <- data.frame(id = 1:5, age = c(25, 35, 45, 55, 65))
#' right <- data.frame(id = 6:15, age = runif(10, 20, 70))
#' result <- match_couples(left, right, vars = "age")
#' md <- match_data(result, left, right)
#' head(md)
#'
#' @export
match_data <- function(result, ...) {
  UseMethod("match_data")
}


# Row positions in `df` for a vector of ids, keyed on `id_col`. Every id-keyed
# lookup in this file goes through here rather than attaching a column onto a
# separately-ordered frame, which is what made weights and subclass follow
# merge()'s lexicographic order instead of their own units.
.id_row_index <- function(df, id_col, ids, side) {
  if (!id_col %in% names(df)) {
    stop(sprintf("id column '%s' not found in %s", id_col, side), call. = FALSE)
  }
  key <- check_unique_ids(as.character(df[[id_col]]), id_col, side)
  idx <- match(as.character(ids), key)
  if (anyNA(idx)) {
    missing <- unique(as.character(ids)[is.na(idx)])
    shown <- paste(utils::head(missing, 5L), collapse = ", ")
    if (length(missing) > 5L) {
      shown <- paste0(shown, ", ... (", length(missing), " in total)")
    }
    stop(sprintf(
      "%d matched %s id(s) are absent from `%s`: %s. Pass the same data the matching was run on, and the same %s_id column.",
      length(missing), side, side, shown, side), call. = FALSE)
  }
  idx
}

# Write the standardized output columns onto rows of the caller's data. A
# column of the data that already has one of these names is replaced.
.set_output_columns <- function(rows, columns) {
  for (name in names(columns)) rows[[name]] <- columns[[name]]
  rows
}

# The data columns that .set_output_columns() would replace with other values.
# A logical column is read as 0/1, the coding the output uses for treatment.
.replaced_columns <- function(rows, columns) {
  differs <- vapply(names(columns), function(name) {
    old <- rows[[name]]
    if (is.null(old)) return(FALSE)
    if (is.logical(old)) old <- as.integer(old)
    !isTRUE(all.equal(as.vector(old), as.vector(columns[[name]]),
                      check.attributes = FALSE))
  }, logical(1))
  names(columns)[differs]
}

.warn_replaced_columns <- function(replaced) {
  if (length(replaced) > 0) {
    warning(sprintf(
      paste0("The data already has column(s) named %s; in the output they ",
             "hold the matching result. Rename them in the data to keep ",
             "their values."),
      paste(unique(replaced), collapse = ", ")), call. = FALSE)
  }
  invisible(NULL)
}

# Stack the two sides under one key column called `id`, which is the name the
# output is documented under and the one as_matchit() reads. Renaming only
# when the two sides disagreed left a frame keyed on the caller's own column
# name whenever they agreed on something other than "id".
.harmonize_id_names <- function(left_rows, right_rows, left_id, right_id) {
  names(left_rows)[names(left_rows) == left_id] <- "id"
  names(right_rows)[names(right_rows) == right_id] <- "id"
  tibble::as_tibble(rbind(left_rows, right_rows))
}

# The stacked output of a two-sided result: the left rows as treated, the right
# rows as controls, each with its weights, subclass and distance. Each of those
# arguments is list(left values, right values); a design without pair
# distances leaves `distance` out and gets NA.
.stack_sides <- function(left_rows, right_rows, left_id, right_id,
                         weights, subclass,
                         distance = list(NA_real_, NA_real_)) {
  side_columns <- function(k, treatment) {
    list(treatment = rep(treatment, length(weights[[k]])),
         weights = weights[[k]],
         subclass = subclass[[k]],
         distance = rep_len(distance[[k]], length(weights[[k]])))
  }
  left_columns <- side_columns(1L, 1L)
  right_columns <- side_columns(2L, 0L)
  .warn_replaced_columns(c(.replaced_columns(left_rows, left_columns),
                           .replaced_columns(right_rows, right_columns)))
  left_rows <- .set_output_columns(left_rows, left_columns)
  right_rows <- .set_output_columns(right_rows, right_columns)
  out <- .harmonize_id_names(left_rows, right_rows, left_id, right_id)
  rownames(out) <- NULL
  out
}

#' @rdname match_data
#' @param left Data frame of left (treated) units
#' @param right Data frame of right (control) units
#' @param left_id Name of ID column in left (default: \code{"id"})
#' @param right_id Name of ID column in right (default: \code{"id"})
#' @export
match_data.matching_result <- function(result, left, right,
                                       left_id = "id", right_id = "id",
                                       ...) {
  pairs <- result$pairs
  if (nrow(pairs) == 0) {
    return(tibble::tibble())
  }

  li <- .id_row_index(left, left_id, pairs$left_id, "left")
  ri <- .id_row_index(right, right_id, pairs$right_id, "right")

  # One row per matched pair. A ratio > 1 design puts each left unit in `ratio`
  # pairs and a with-replacement design reuses a right unit across pairs, so a
  # unit appears once per pair it belongs to and carries that pair's subclass
  # and distance.
  #
  # The weight on a pair row is 1 / (pairs its left unit is in), so every
  # matched left unit totals 1 and the right side totals the same. On the 1:1
  # design every share is 1.
  share <- 1 / as.numeric(
    table(as.character(pairs$left_id))[as.character(pairs$left_id)]
  )
  subclass <- seq_len(nrow(pairs))

  .stack_sides(
    left[li, , drop = FALSE], right[ri, , drop = FALSE], left_id, right_id,
    weights = list(share, share),
    subclass = list(subclass, subclass),
    distance = list(pairs$distance, pairs$distance)
  )
}


#' @rdname match_data
#' @export
match_data.full_matching_result <- function(result, left, right,
                                            left_id = "id", right_id = "id",
                                            ...) {
  groups <- result$groups
  if (nrow(groups) == 0) return(tibble::tibble())

  # Left units. Full-matching weights vary per unit, so each one is read
  # through its own id rather than assigned by position from a sorted merge.
  left_groups <- groups[groups$side == "left", ]
  li <- .id_row_index(left, left_id, left_groups$id, "left")
  right_groups <- groups[groups$side == "right", ]
  ri <- .id_row_index(right, right_id, right_groups$id, "right")

  .stack_sides(
    left[li, , drop = FALSE], right[ri, , drop = FALSE], left_id, right_id,
    weights = list(left_groups$weight, right_groups$weight),
    subclass = list(left_groups$group_id, right_groups$group_id)
  )
}


#' @rdname match_data
#' @param data Data frame containing all units (for CEM and subclassification,
#'   left and right are not always needed separately)
#' @export
match_data.cem_result <- function(result, left, right,
                                  left_id = "id", right_id = "id",
                                  ...) {
  matched <- result$matched

  # Left units. CEM stratum weights vary per unit, so each is read through its
  # own id rather than assigned by position from a sorted merge.
  left_matched <- matched[matched$side == "left", ]
  li <- .id_row_index(left, left_id, left_matched$id, "left")
  right_matched <- matched[matched$side == "right", ]
  ri <- .id_row_index(right, right_id, right_matched$id, "right")

  out <- .stack_sides(
    left[li, , drop = FALSE], right[ri, , drop = FALSE], left_id, right_id,
    weights = list(left_matched$weight, right_matched$weight),
    subclass = list(left_matched$stratum, right_matched$stratum)
  )

  # Only include matched units (weight > 0)
  out[out$weights > 0, ]
}


#' @rdname match_data
#' @export
match_data.subclass_result <- function(result, data = NULL, ...) {
  matched <- result$matched

  if (!is.null(data)) {
    data <- .subclass_keyed_data(result, data)
    # Each row of the data reads its unit's record through the id. Rows whose
    # unit was not subclassified are left out.
    unit <- match(as.character(data$id), as.character(matched$id))
    out <- data[!is.na(unit), , drop = FALSE]
    unit <- unit[!is.na(unit)]
    columns <- list(
      subclass = matched$subclass[unit],
      ps = matched$ps[unit],
      treatment = ifelse(matched$side[unit] == "left", 1L, 0L),
      weights = matched$weight[unit],
      distance = matched$ps[unit]
    )
    .warn_replaced_columns(.replaced_columns(out, columns))
    out <- .set_output_columns(out, columns)
    rownames(out) <- NULL
  } else {
    out <- matched
    out$treatment <- ifelse(out$side == "left", 1L, 0L)
    out$weights <- out$weight
    out$weight <- NULL
    out$distance <- out$ps
  }

  # Only include units with weight > 0
  out <- out[out$weights > 0, ]
  tibble::as_tibble(out)
}
