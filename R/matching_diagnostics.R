# ==============================================================================
# Balance Diagnostics for Matching Results
# ==============================================================================
# Functions to assess the quality of matches by comparing distributions
# of matching variables between left and right units in matched pairs

# Weighted mean and (unbiased) weighted variance/sd. With all weights equal to
# 1 this is the mean and the n-1 sample variance. Computed in plain double
# arithmetic (lap::plain::weighted_moments), so the moment constraints that
# divide by this spread hold the same numbers on every platform.
.weighted_moments <- function(x, w) {
  m <- cpp_weighted_moments(as.numeric(x), as.numeric(w))
  list(mean = m$mean, var = m$var, sd = sqrt(m$var))
}

#' Calculate Standardized Difference
#'
#' Computes the standardized mean difference between two groups.
#' This is a key metric for assessing balance in matched samples.
#'
#' @param x1 Numeric vector for group 1
#' @param x2 Numeric vector for group 2
#' @param pooled Logical, if TRUE use pooled standard deviation (default),
#'   if FALSE use group 1 standard deviation
#'
#' @return Numeric value representing the standardized difference
#'
#' @details
#' Standardized difference = (mean1 - mean2) / pooled_sd
#' where pooled_sd = sqrt((sd1^2 + sd2^2) / 2)
#'
#' Common thresholds: less than 0.1 is excellent balance, 0.1-0.25 is good
#' balance, 0.25-0.5 is acceptable balance, and greater than 0.5 is poor balance.
#'
#' @keywords internal
standardized_difference <- function(x1, x2, pooled = TRUE, w1 = NULL, w2 = NULL) {
  if (is.null(w1)) w1 <- rep(1, length(x1))
  if (is.null(w2)) w2 <- rep(1, length(x2))

  # Remove NA values (in tandem with their weights)
  ok1 <- !is.na(x1) & !is.na(w1)
  ok2 <- !is.na(x2) & !is.na(w2)
  x1 <- x1[ok1]; w1 <- w1[ok1]
  x2 <- x2[ok2]; w2 <- w2[ok2]

  # Handle edge cases
  if (length(x1) == 0 || length(x2) == 0) {
    return(NA_real_)
  }

  m1 <- .weighted_moments(x1, w1)
  m2 <- .weighted_moments(x2, w2)
  mean_diff <- m1$mean - m2$mean

  if (pooled) {
    pooled_sd <- sqrt((m1$var + m2$var) / 2)
  } else {
    pooled_sd <- m1$sd
  }

  # Avoid division by zero
  if (is.na(pooled_sd) || pooled_sd == 0) {
    return(0)
  }

  return(mean_diff / pooled_sd)
}


#' Calculate Variable-Level Balance Statistics
#'
#' @param left_vals Numeric vector of values from left group
#' @param right_vals Numeric vector of values from right group
#' @param var_name Character, name of the variable
#' @param w_left Optional numeric vector of weights for \code{left_vals}
#'   (e.g. stratum weights from full matching, CEM, or subclassification).
#'   Defaults to equal weights.
#' @param w_right Optional numeric vector of weights for \code{right_vals}.
#'
#' @return List with balance statistics for this variable
#'
#' @keywords internal
calculate_var_balance <- function(left_vals, right_vals, var_name,
                                  w_left = NULL, w_right = NULL) {
  if (is.null(w_left)) w_left <- rep(1, length(left_vals))
  if (is.null(w_right)) w_right <- rep(1, length(right_vals))

  # Remove NAs (in tandem with their weights)
  okL <- !is.na(left_vals) & !is.na(w_left)
  okR <- !is.na(right_vals) & !is.na(w_right)
  left_clean <- left_vals[okL];  wl <- w_left[okL]
  right_clean <- right_vals[okR]; wr <- w_right[okR]

  # Weighted moments (reduce to plain mean/sd when weights are all 1)
  mL <- .weighted_moments(left_clean, wl)
  mR <- .weighted_moments(right_clean, wr)
  mean_left <- mL$mean
  mean_right <- mR$mean
  mean_diff <- mean_left - mean_right

  sd_left <- mL$sd
  sd_right <- mR$sd

  # Standardized difference
  std_diff <- standardized_difference(left_clean, right_clean, pooled = TRUE,
                                      w1 = wl, w2 = wr)

  # Variance ratio (left / right), the conventional matching-balance diagnostic
  var_ratio <- if (!is.na(sd_right) && sd_right > 0) (sd_left / sd_right)^2 else NA_real_

  ks_statistic <- .ks_statistic(left_clean, right_clean, wl, wr)

  # Return statistics
  list(
    variable = var_name,
    mean_left = mean_left,
    mean_right = mean_right,
    mean_diff = mean_diff,
    sd_left = sd_left,
    sd_right = sd_right,
    std_diff = std_diff,
    var_ratio = var_ratio,
    ks_statistic = ks_statistic,
    n_left = length(left_clean),
    n_right = length(right_clean)
  )
}


#' Two-sample Kolmogorov-Smirnov statistic of weighted samples
#'
#' The largest absolute difference between the two weighted empirical
#' distribution functions, evaluated at every observed value. Tied values are
#' summed into one step, so ties need no special treatment; with unit weights
#' this is the statistic of \code{stats::ks.test()}. Balance is described by
#' the statistic alone, without a p-value.
#'
#' @return The statistic, or \code{NA} when either sample is empty.
#' @keywords internal
.ks_statistic <- function(x, y, wx = rep(1, length(x)), wy = rep(1, length(y))) {
  if (length(x) == 0L || length(y) == 0L || sum(wx) <= 0 || sum(wy) <= 0) {
    return(NA_real_)
  }
  grid <- sort(unique(c(x, y)))
  cdf <- function(v, w) {
    mass <- tapply(w, factor(v, levels = grid), sum)
    mass[is.na(mass)] <- 0
    cumsum(mass) / sum(w)
  }
  max(abs(cdf(x, wx) - cdf(y, wy)))
}

#' Add the standardized differences before matching to a balance table
#'
#' Each variable's standardized difference over all left and all right units,
#' the reference a matched sample's balance is read against.
#'
#' @return \code{var_stats} with the column \code{std_diff_unmatched}.
#' @keywords internal
.with_unmatched_balance <- function(var_stats, left_all, right_all) {
  var_stats$std_diff_unmatched <- vapply(var_stats$variable, function(v) {
    l <- left_all[[v]]
    r <- right_all[[v]]
    standardized_difference(l[!is.na(l)], r[!is.na(r)], pooled = TRUE)
  }, numeric(1), USE.NAMES = FALSE)
  var_stats
}

#' Summarise a per-variable balance table
#'
#' The three headline numbers every balance object reports, read off the
#' per-variable table each of them builds.
#'
#' @param var_stats A per-variable balance table, as
#'   \code{calculate_var_balance()} rows bound together.
#' @param n_vars How many variables the balance was asked about. This is the
#'   number asked for rather than \code{nrow(var_stats)}, which is smaller when
#'   a variable produced no statistics.
#'
#' @return List with \code{mean_abs_std_diff}, \code{max_abs_std_diff},
#'   \code{pct_large_imbalance} and \code{n_vars}.
#'
#' @keywords internal
.overall_balance <- function(var_stats, n_vars) {
  abs_std_diffs <- abs(var_stats$std_diff)
  list(
    mean_abs_std_diff = mean(abs_std_diffs, na.rm = TRUE),
    max_abs_std_diff = if (all(is.na(abs_std_diffs))) NA_real_ else
      max(abs_std_diffs, na.rm = TRUE),
    pct_large_imbalance = mean(abs_std_diffs > 0.25, na.rm = TRUE) * 100,
    n_vars = n_vars
  )
}


#' Balance Diagnostics for Matched Samples
#'
#' Computes comprehensive balance statistics comparing the distribution of
#' matching variables between left and right units in the matched sample.
#'
#' @param result A matching result object from \code{match_couples()},
#'   \code{full_match()}, \code{cem_match()}, or
#'   \code{subclass_match()}
#' @param left Data frame of left units
#' @param right Data frame of right units
#' @param vars Character vector of variable names to check balance for.
#'   Defaults to the variables used in matching (if available in result).
#' @param left_id Character, name of ID column in left data (default: "id")
#' @param right_id Character, name of ID column in right data (default: "id")
#' @param ... Additional arguments passed to methods
#'
#' @return An S3 object of class \code{balance_diagnostics} containing:
#' \describe{
#'   \item{var_stats}{Tibble with per-variable balance statistics}
#'   \item{overall}{List with overall balance metrics}
#'   \item{pairs}{Tibble of matched pairs with variables}
#'   \item{n_matched}{Number of matched pairs}
#'   \item{n_unmatched_left}{Number of unmatched left units}
#'   \item{n_unmatched_right}{Number of unmatched right units}
#'   \item{method}{Matching method used}
#'   \item{has_blocks}{Whether blocking was used}
#'   \item{block_stats}{Per-block statistics (if blocking used)}
#' }
#'
#' @details
#' This function computes several balance metrics:
#'
#' Standardized Difference: The difference in means divided by the pooled
#' standard deviation. Values less than 0.1 indicate excellent balance,
#' 0.1-0.25 good balance.
#'
#' Variance Ratio: The ratio of variances (left/right). Values close to 1
#' are ideal; the conventional acceptable range is 0.5 to 2. For weighted
#' estimators (full matching, CEM, subclassification) the means and variances
#' are computed using the stratum weights.
#'
#' KS Statistic: Kolmogorov-Smirnov test statistic comparing distributions.
#' Lower values indicate more similar distributions.
#'
#' Overall Metrics include mean absolute standardized difference across
#' all variables, proportion of variables with large imbalance
#' (|std diff| > 0.25), and maximum standardized difference.
#'
#' @examples
#' # Create sample data
#' set.seed(123)
#' left <- data.frame(
#'   id = 1:10,
#'   age = rnorm(10, 45, 10),
#'   income = rnorm(10, 50000, 15000)
#' )
#' right <- data.frame(
#'   id = 11:30,
#'   age = rnorm(20, 47, 10),
#'   income = rnorm(20, 52000, 15000)
#' )
#'
#' # Match
#' result <- match_couples(left, right, vars = c("age", "income"))
#'
#' # Get balance diagnostics
#' balance <- balance_diagnostics(result, left, right, vars = c("age", "income"))
#' print(balance)
#'
#' # Get balance table
#' balance_table(balance)
#'
#' @export
balance_diagnostics <- function(result, ...) {
  UseMethod("balance_diagnostics")
}


#' @export
balance_diagnostics.default <- function(result, ...) {
  stop("result must be a matching_result object from match_couples()")
}


#' @rdname balance_diagnostics
#' @export
balance_diagnostics.matching_result <- function(result,
                                                left,
                                                right,
                                                vars = NULL,
                                                left_id = "id",
                                                right_id = "id",
                                                ...) {

  if (!left_id %in% names(left)) {
    stop("left_id '", left_id, "' not found in left data")
  }

  if (!right_id %in% names(right)) {
    stop("right_id '", right_id, "' not found in right data")
  }

  # If vars not specified, try to get from result
  if (is.null(vars)) {
    if (!is.null(result$info$vars)) {
      vars <- result$info$vars
    } else {
      stop("vars must be specified (could not infer from result)")
    }
  }

  # Validate vars exist
  missing_left <- setdiff(vars, names(left))
  missing_right <- setdiff(vars, names(right))

  if (length(missing_left) > 0) {
    stop("Variables not found in left: ", paste(missing_left, collapse = ", "))
  }

  if (length(missing_right) > 0) {
    stop("Variables not found in right: ", paste(missing_right, collapse = ", "))
  }

  # Extract matched pairs
  pairs <- result$pairs

  # Every row of `pairs` is a matched pair. The two id columns are read by
  # name: a blocked result leads with block_id, and an id may be any value,
  # zero and negative numbers included.
  matched_pairs <- pairs[!is.na(pairs$left_id) & !is.na(pairs$right_id), ]
  n_matched <- nrow(matched_pairs)

  # Count unmatched. Count distinct matched right units (not pair rows), since
  # with ratio > 1 or replacement a right unit can appear in several pairs.
  n_total_left <- nrow(left)
  n_unmatched_left <- n_total_left - length(unique(matched_pairs$left_id))
  n_total_right <- nrow(right)
  n_matched_right <- length(unique(matched_pairs$right_id))
  n_unmatched_right <- n_total_right - n_matched_right

  # Join variables for matched pairs
  left_matched <- merge(
    matched_pairs[, "left_id", drop = FALSE],
    left[, c(left_id, vars), drop = FALSE],
    by.x = "left_id",
    by.y = left_id,
    all.x = TRUE
  )

  right_matched <- merge(
    matched_pairs[, "right_id", drop = FALSE],
    right[, c(right_id, vars), drop = FALSE],
    by.x = "right_id",
    by.y = right_id,
    all.x = TRUE
  )

  # Calculate balance for each variable
  var_stats_list <- lapply(vars, function(v) {
    left_vals <- left_matched[[v]]
    right_vals <- right_matched[[v]]
    calculate_var_balance(left_vals, right_vals, v)
  })

  # Convert to tibble (use bind_rows for robust column name preservation)
  var_stats <- dplyr::bind_rows(lapply(var_stats_list, tibble::as_tibble))
  var_stats <- .with_unmatched_balance(var_stats, left, right)

  overall <- .overall_balance(var_stats, length(vars))

  # Check for blocking
  has_blocks <- "block_id" %in% names(pairs)
  block_stats <- NULL

  if (has_blocks) {
    # Calculate per-block statistics
    blocks <- unique(matched_pairs$block_id)
    blocks <- blocks[!is.na(blocks)]

    block_stats_list <- lapply(blocks, function(b) {
      block_pairs <- matched_pairs[matched_pairs$block_id == b, ]

      # Get left and right values for this block
      left_block <- merge(
        block_pairs[, "left_id", drop = FALSE],
        left[, c(left_id, vars), drop = FALSE],
        by.x = "left_id",
        by.y = left_id
      )

      right_block <- merge(
        block_pairs[, "right_id", drop = FALSE],
        right[, c(right_id, vars), drop = FALSE],
        by.x = "right_id",
        by.y = right_id
      )

      # Calculate mean std diff for this block
      block_var_stats <- lapply(vars, function(v) {
        calculate_var_balance(left_block[[v]], right_block[[v]], v)
      })

      mean_std_diff <- mean(abs(sapply(block_var_stats, function(x) x$std_diff)), na.rm = TRUE)

      # Determine quality (handle NA/NaN from empty blocks)
      quality <- if (is.na(mean_std_diff) || is.nan(mean_std_diff)) {
        "Unknown"
      } else if (mean_std_diff < 0.1) {
        "Excellent"
      } else if (mean_std_diff < 0.25) {
        "Good"
      } else if (mean_std_diff < 0.5) {
        "Fair"
      } else {
        "Poor"
      }

      # Find worst variable
      std_diffs <- sapply(block_var_stats, function(x) abs(x$std_diff))
      worst_var_idx <- which.max(std_diffs)
      worst_var <- if (length(worst_var_idx) > 0) vars[worst_var_idx] else NA_character_

      data.frame(
        block_id = b,
        n_pairs = nrow(block_pairs),
        mean_std_diff = mean_std_diff,
        quality = quality,
        worst_var = worst_var,
        stringsAsFactors = FALSE
      )
    })

    block_stats <- dplyr::bind_rows(block_stats_list)
  }

  # Build result object
  result_obj <- list(
    var_stats = var_stats,
    overall = overall,
    pairs = matched_pairs,
    n_matched = n_matched,
    n_unmatched_left = n_unmatched_left,
    n_unmatched_right = n_unmatched_right,
    n_total_left = n_total_left,
    n_total_right = n_total_right,
    method = result$info$method %||% "unknown",
    has_blocks = has_blocks,
    block_stats = block_stats
  )

  class(result_obj) <- "balance_diagnostics"
  return(result_obj)
}


#' @rdname balance_diagnostics
#' @export
balance_diagnostics.full_matching_result <- function(result,
                                                     left, right,
                                                     vars = NULL,
                                                     left_id = "id",
                                                     right_id = "id",
                                                     ...) {
  if (is.null(vars)) vars <- result$info$vars
  if (is.null(vars)) stop("vars must be specified", call. = FALSE)

  groups <- result$groups
  left_in <- groups[groups$side == "left", ]
  right_in <- groups[groups$side == "right", ]

  left_matched <- left[as.character(left[[left_id]]) %in% left_in$id, ]
  right_matched <- right[as.character(right[[right_id]]) %in% right_in$id, ]

  # Weighted balance: apply the full-matching group weights on both sides.
  left_weights <- stats::setNames(left_in$weight, left_in$id)
  right_weights <- stats::setNames(right_in$weight, right_in$id)

  var_stats_list <- lapply(vars, function(v) {
    lv <- left_matched[[v]]
    rv <- right_matched[[v]]
    lw <- unname(left_weights[as.character(left_matched[[left_id]])])
    rw <- unname(right_weights[as.character(right_matched[[right_id]])])
    calculate_var_balance(lv, rv, v, w_left = lw, w_right = rw)
  })

  var_stats <- dplyr::bind_rows(lapply(var_stats_list, tibble::as_tibble))
  var_stats <- .with_unmatched_balance(var_stats, left, right)
  overall <- .overall_balance(var_stats, length(vars))

  result_obj <- list(
    var_stats = var_stats,
    overall = overall,
    pairs = NULL,
    n_matched = nrow(left_matched) + nrow(right_matched),
    n_unmatched_left = result$info$n_unmatched_left,
    n_unmatched_right = result$info$n_unmatched_right,
    n_total_left = result$info$n_left,
    n_total_right = result$info$n_right,
    method = "full",
    has_blocks = FALSE,
    block_stats = NULL
  )

  class(result_obj) <- "balance_diagnostics"
  result_obj
}


#' @rdname balance_diagnostics
#' @export
balance_diagnostics.cem_result <- function(result,
                                           left, right,
                                           vars = NULL,
                                           left_id = "id",
                                           right_id = "id",
                                           ...) {
  if (is.null(vars)) vars <- result$info$vars
  if (is.null(vars)) stop("vars must be specified", call. = FALSE)

  matched <- result$matched
  left_side <- matched[matched$side == "left" & matched$weight > 0, ]
  right_side <- matched[matched$side == "right" & matched$weight > 0, ]

  left_matched <- left[as.character(left[[left_id]]) %in% left_side$id, ]
  right_matched <- right[as.character(right[[right_id]]) %in% right_side$id, ]

  # CEM stratum weights, applied on both sides.
  left_weights <- stats::setNames(left_side$weight, left_side$id)
  right_weights <- stats::setNames(right_side$weight, right_side$id)

  var_stats_list <- lapply(vars, function(v) {
    lw <- unname(left_weights[as.character(left_matched[[left_id]])])
    rw <- unname(right_weights[as.character(right_matched[[right_id]])])
    calculate_var_balance(left_matched[[v]], right_matched[[v]], v,
                          w_left = lw, w_right = rw)
  })

  var_stats <- dplyr::bind_rows(lapply(var_stats_list, tibble::as_tibble))
  var_stats <- .with_unmatched_balance(var_stats, left, right)
  overall <- .overall_balance(var_stats, length(vars))

  result_obj <- list(
    var_stats = var_stats,
    overall = overall,
    pairs = NULL,
    n_matched = nrow(left_matched) + nrow(right_matched),
    n_unmatched_left = result$info$n_pruned_left,
    n_unmatched_right = result$info$n_pruned_right,
    n_total_left = result$info$n_matched_left + result$info$n_pruned_left,
    n_total_right = result$info$n_matched_right + result$info$n_pruned_right,
    method = "cem",
    has_blocks = FALSE,
    block_stats = NULL
  )

  class(result_obj) <- "balance_diagnostics"
  result_obj
}


#' @rdname balance_diagnostics
#' @param data Data frame used for subclassification (when \code{result} is a
#'   subclass_result)
#' @export
balance_diagnostics.subclass_result <- function(result,
                                                data = NULL,
                                                vars = NULL,
                                                ...) {
  if (is.null(vars)) vars <- result$info$vars
  if (is.null(vars) && !is.null(data)) {
    # Infer from data (exclude treatment, id, etc.)
    exclude <- c("id", "treatment", "weights", "subclass", "ps", "weight")
    vars <- setdiff(names(data), exclude)
  }
  if (is.null(vars)) stop("vars must be specified", call. = FALSE)

  matched <- result$matched
  weighted <- matched[matched$weight > 0, ]

  left_side <- weighted[weighted$side == "left", ]
  right_side <- weighted[weighted$side == "right", ]

  if (!is.null(data)) {
    data <- .subclass_keyed_data(result, data)
    left_data <- data[as.character(data$id) %in% left_side$id, ]
    right_data <- data[as.character(data$id) %in% right_side$id, ]
  } else {
    stop("data must be provided for subclass_result balance diagnostics",
         call. = FALSE)
  }

  # Subclassification weights, applied on both sides.
  left_weights <- stats::setNames(left_side$weight, left_side$id)
  right_weights <- stats::setNames(right_side$weight, right_side$id)

  var_stats_list <- lapply(vars, function(v) {
    if (!v %in% names(data)) return(NULL)
    lw <- unname(left_weights[as.character(left_data$id)])
    rw <- unname(right_weights[as.character(right_data$id)])
    calculate_var_balance(left_data[[v]], right_data[[v]], v,
                          w_left = lw, w_right = rw)
  })
  var_stats_list <- var_stats_list[!sapply(var_stats_list, is.null)]

  var_stats <- dplyr::bind_rows(lapply(var_stats_list, tibble::as_tibble))
  all_left <- data[as.character(data$id) %in% matched$id[matched$side == "left"], ]
  all_right <- data[as.character(data$id) %in% matched$id[matched$side == "right"], ]
  var_stats <- .with_unmatched_balance(var_stats, all_left, all_right)
  overall <- .overall_balance(var_stats, length(vars))

  result_obj <- list(
    var_stats = var_stats,
    overall = overall,
    pairs = NULL,
    n_matched = nrow(weighted),
    n_unmatched_left = result$info$n_left - nrow(left_side),
    n_unmatched_right = result$info$n_right - nrow(right_side),
    n_total_left = result$info$n_left,
    n_total_right = result$info$n_right,
    method = "subclassification",
    has_blocks = FALSE,
    block_stats = NULL
  )

  class(result_obj) <- "balance_diagnostics"
  result_obj
}


#' Balance Table of a Balance Diagnostics Object
#'
#' Formats balance diagnostics into a clean table for display or export.
#'
#' @param balance A balance_diagnostics object from \code{balance_diagnostics()}
#' @param digits Number of decimal places for rounding (default: 3)
#'
#' @return A tibble with formatted balance statistics
#'
#' @examples
#' set.seed(123)
#' left <- data.frame(id = 1:10, age = rnorm(10, 45, 10),
#'                    income = rnorm(10, 50000, 15000))
#' right <- data.frame(id = 11:30, age = rnorm(20, 47, 10),
#'                     income = rnorm(20, 52000, 15000))
#' result <- match_couples(left, right, vars = c("age", "income"))
#' balance <- balance_diagnostics(result, left, right,
#'                                vars = c("age", "income"))
#' balance_table(balance, digits = 2)
#'
#' @export
balance_table <- function(balance, digits = 3) {
  if (!inherits(balance, "balance_diagnostics")) {
    stop("balance must be a balance_diagnostics object")
  }

  # Format variable statistics
  before <- balance$var_stats$std_diff_unmatched
  tbl <- balance$var_stats[, c("variable", "mean_left", "mean_right", "mean_diff",
                                "std_diff", "var_ratio", "ks_statistic")]

  # Round numeric columns
  tbl$mean_left <- round(tbl$mean_left, digits)
  tbl$mean_right <- round(tbl$mean_right, digits)
  tbl$mean_diff <- round(tbl$mean_diff, digits)
  tbl$std_diff <- round(tbl$std_diff, digits)
  tbl$var_ratio <- round(tbl$var_ratio, digits)
  tbl$ks_statistic <- round(tbl$ks_statistic, digits)

  # Rename columns
  names(tbl) <- c("Variable", "Mean Left", "Mean Right", "Mean Diff",
                  "Std Diff", "Var Ratio", "KS Stat")
  if (!is.null(before)) tbl[["Std Diff Before"]] <- round(before, digits)

  return(tibble::as_tibble(tbl))
}


#' @rdname balance_diagnostics
#' @param x,object A `balance_diagnostics` object.
#' @export
print.balance_diagnostics <- function(x, ...) {
  cat(sprintf("Balance of %d matched %s\n  unmatched: %d of %d left, %d of %d right units\n",
              x$n_matched, if (is.null(x$pairs)) "units" else "pairs",
              x$n_unmatched_left, x$n_total_left,
              x$n_unmatched_right, x$n_total_right))
  tbl <- as.data.frame(balance_table(x, digits = 3))
  print(tbl[, intersect(c("Variable", "Std Diff Before", "Std Diff", "Var Ratio",
                         "KS Stat"), names(tbl))], row.names = FALSE)
  cat(sprintf("Largest |Std Diff|: %.3f\n", x$overall$max_abs_std_diff))
  invisible(x)
}

#' @rdname balance_diagnostics
#' @export
summary.balance_diagnostics <- function(object, ...) {
  class(object) <- c("summary.balance_diagnostics", class(object))
  object
}

#' @export
print.summary.balance_diagnostics <- function(x, ...) {
  cat(sprintf("Balance diagnostics (%s matching)\n", x$method))
  cat(sprintf("  Matched %s: %d\n", if (is.null(x$pairs)) "units" else "pairs",
              x$n_matched))
  cat(sprintf("  Unmatched: %d of %d left, %d of %d right units\n\n",
              x$n_unmatched_left, x$n_total_left,
              x$n_unmatched_right, x$n_total_right))
  print(as.data.frame(balance_table(x, digits = 3)), row.names = FALSE)
  std <- abs(x$var_stats$std_diff)
  cat(sprintf("\n  Mean |Std Diff|: %.3f, largest: %.3f\n",
              x$overall$mean_abs_std_diff, x$overall$max_abs_std_diff))
  cat(sprintf("  Variables with |Std Diff| < 0.1: %d of %d; above 0.25: %d\n",
              sum(std < 0.1, na.rm = TRUE), length(std),
              sum(std > 0.25, na.rm = TRUE)))
  if (isTRUE(x$has_blocks) && !is.null(x$block_stats)) {
    cat("\nBalance within blocks:\n")
    print(x$block_stats, n = Inf)
  }
  invisible(x)
}

#' @param type For `plot()`: `"love"` (default) for a Love plot of the
#'   standardized differences, `"histogram"` or `"variance"`.
#' @param threshold For `plot()`: position of the reference line for the
#'   standardized differences (default 0.1).
#' @param main,xlab For the Love plot: title and x-axis label. The default
#'   draws no title and labels the axis "Standardized mean difference".
#' @rdname balance_diagnostics
#' @export
plot.balance_diagnostics <- function(x,
                                     type = c("love", "histogram", "variance"),
                                     threshold = 0.1,
                                     main = NULL,
                                     xlab = NULL,
                                     ...) {
  type <- match.arg(type)

  switch(type,
    love = {
      # Love plot (dot plot of standardized differences)
      std_diffs <- x$var_stats$std_diff
      before <- x$var_stats$std_diff_unmatched
      vars <- x$var_stats$variable
      n <- length(std_diffs)

      # Largest absolute difference (before matching where known) on top
      ord <- order(abs(if (is.null(before)) std_diffs else before),
                   decreasing = FALSE)
      std_diffs <- std_diffs[ord]
      before <- before[ord]
      vars <- vars[ord]
      limits <- range(c(std_diffs, before, -threshold, threshold), finite = TRUE)
      beyond <- abs(std_diffs) > threshold
      key <- data.frame(label = "after matching", pch = 19, col = "steelblue")
      if (any(beyond, na.rm = TRUE)) {
        key <- rbind(key, data.frame(
          label = paste0("after, beyond ", threshold),
          pch = 19, col = "firebrick"))
      }
      if (!is.null(before)) {
        key <- rbind(data.frame(label = "before matching", pch = 1,
                                col = "gray40"), key)
      }

      # Reserve space below the axis for a single row or a stacked key.
      items <- nrow(key)
      char_width <- graphics::par("cin")[1L] * graphics::par("cex")
      key_width <- items * max(graphics::strwidth(key$label, units = "inches")) +
        (2 * items + 0.5) * char_width
      one_row <- key_width <= graphics::par("fin")[1L]
      key_rows <- if (items == 1L) 0L else if (one_row) 1L else items

      titled <- !is.null(main) && nzchar(main)
      label_width <- max(graphics::strwidth(vars, units = "inches",
                                            cex = graphics::par("cex.axis")))
      left <- 2.5 + label_width / graphics::par("csi")
      bottom <- if (key_rows) 5 + key_rows else 4.5
      old_par <- graphics::par(mar = c(bottom, left, if (titled) 3 else 1, 1))
      on.exit(graphics::par(old_par))

      graphics::plot(std_diffs, seq_len(n),
                     xlim = limits,
                     yaxt = "n",
                     xlab = if (is.null(xlab)) "Standardized mean difference" else xlab,
                     ylab = "",
                     main = if (titled) main else "",
                     pch = 19,
                     col = ifelse(beyond, "firebrick", "steelblue"),
                     ...)
      graphics::axis(2, at = seq_len(n), labels = vars, las = 1)
      graphics::abline(v = 0, lty = 1, col = "gray50")
      graphics::abline(v = c(-threshold, threshold), lty = 2, col = "firebrick")
      if (!is.null(before)) {
        graphics::points(before, seq_len(n), pch = 1, col = "gray40")
        graphics::segments(before, seq_len(n), std_diffs, seq_len(n),
                           col = "gray70")
      }
      if (items > 1L) {
        graphics::legend(graphics::grconvertX(0.5, from = "nfc"),
                         graphics::grconvertY(0, from = "nfc"),
                         legend = key$label, pch = key$pch, col = key$col,
                         horiz = one_row, bty = "n",
                         xjust = 0.5, yjust = 0, xpd = TRUE)
      }
    },
    histogram = {
      # Histogram of standardized differences
      std_diffs <- abs(x$var_stats$std_diff)
      graphics::hist(std_diffs,
                     main = "Distribution of |Standardized Differences|",
                     xlab = "|Standardized Difference|",
                     col = "steelblue",
                     border = "white",
                     ...)
      graphics::abline(v = threshold, lty = 2, col = "firebrick", lwd = 2)
    },
    variance = {
      # Variance ratio plot
      var_ratios <- x$var_stats$var_ratio
      vars <- x$var_stats$variable
      n <- length(var_ratios)

      # Order by distance from 1
      ord <- order(abs(log(var_ratios)), decreasing = TRUE)
      var_ratios <- var_ratios[ord]
      vars <- vars[ord]

      old_par <- graphics::par(mar = c(4, 8, 3, 2))
      on.exit(graphics::par(old_par))

      graphics::plot(var_ratios, seq_len(n),
                     xlim = c(0.5, max(2, max(var_ratios, na.rm = TRUE) * 1.1)),
                     yaxt = "n",
                     xlab = "Variance Ratio (left/right)",
                     ylab = "",
                     main = "Balance: Variance Ratios",
                     pch = 19,
                     col = ifelse(var_ratios < 0.5 | var_ratios > 2, "firebrick", "steelblue"),
                     log = "x",
                     ...)
      graphics::axis(2, at = seq_len(n), labels = vars, las = 1, cex.axis = 0.8)
      graphics::abline(v = 1, lty = 1, col = "gray50")
      graphics::abline(v = c(0.5, 2), lty = 2, col = "firebrick")
    }
  )

  invisible(x)
}
