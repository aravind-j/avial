#' Optimally Combine Consecutive Blocks
#'
#' Partitions consecutive experimental blocks into mega-blocks such
#' that every mega-block contains all specified treatments.
#' The partition is optimized by maximizing the number of mega-blocks,
#' retaining originally complete individual blocks, and minimizing
#' differences in mega-block sizes.
#'
#' @param data A data frame containing block and treatment information.
#' @param block Character string specifying the block column name.
#' @param treatment Character string specifying the treatment column name.
#' @param checks Character vector of treatments required in every
#'   mega-block.
#'
#' @return A list containing:
#' \describe{
#'   \item{result_wide}{One row per mega-block, with original block
#'   membership.}
#'   \item{result_long}{Long-format mapping of original blocks
#'   (\code{block_old}) to mega-blocks (\code{block_new}).}
#'   \item{n_mega_blocks}{Total number of mega-blocks.}
#'   \item{standalone_complete_blocks}{Number of originally complete
#'   blocks retained separately.}
#'   \item{group_sizes}{Number of original blocks in each mega-block.}
#'   \item{group_imbalance}{Sum of squared deviations of group sizes
#'   from their mean.}
#' }
#'
#' @examples
#' df <- data.frame(block = factor(rep(1:6, each = 3)),
#'                  treatment = factor(rep(c("C1", "C2", "C3"), 6)))
#'
#' soln <- combine.blocks(dat, block = "block",
#'                        treatment = "treatment",
#'                        checks = c("C1", "C2", "C3"))
#'
#' soln$result_wide
#' soln$result_long
#'
#' @importFrom gtools mixedsort
#' @export
combine.blocks <- function(data,
                         block = "block",
                         treatment = "treatment",
                         checks) {
  # Checks ----

  if (!is.data.frame(data)) {
    stop("'data' must be a data frame.")
  }

  if (!block %in% names(data)) {
    stop("Specified block column not found.")
  }

  if (!treatment %in% names(data)) {
    stop("Specified treatment column not found.")
  }

  if (missing(checks) || length(checks) == 0) {
    stop("'checks' must specify required treatments.")
  }

  if (anyNA(data[[block]]) || anyNA(data[[treatment]])) {
    stop("Missing values in block or treatment columns.")
  }

  # Arrange blocks ----

  blocks <- gtools::mixedsort(unique(as.character(data[[block]])))

  n <- length(blocks)

  checks <- as.character(checks)

  # Treatment presence in each block ----
  presence <- lapply(blocks, function(b) {
    unique(as.character(data[[treatment]][as.character(data[[block]]) == b]))
  })

  # Identify originally complete blocks
  block_complete <- vapply(presence, function(x) {
    all(checks %in% x)
  }, logical(1))

  # Check completeness of consecutive groups ----

  complete <- function(i, j) {
    observed <- unique(unlist(presence[i:j]))

    all(checks %in% observed)
  }

  # 5. Dynamic programming ----

  # Priority:
  # 1. Maximum number of groups
  # 2. Maximum standalone complete blocks
  # 3. Minimum sum of squared deviations in group sizes


  dp <- vector("list", n + 1)

  dp[[1]] <- list(groups = 0, standalone = 0,
                  sizes = integer(0), partition = list())

  for (j in seq_len(n)) {
    best <- NULL

    for (i in seq_len(j)) {
      if (!complete(i, j)) {
        next
      }

      previous <- dp[[i]]

      if (is.null(previous)) {
        next
      }

      current_group <- blocks[i:j]

      group_size <- j - i + 1

      # A standalone block is counted only if it was
      # originally complete and remains a singleton.
      standalone_count <-
        sum(block_complete[i:j] & (group_size == 1))

      candidate <-
        list(groups = previous$groups + 1,
             standalone = previous$standalone +
               standalone_count,
             sizes = c(previous$sizes, group_size),
             partition = c(previous$partition, list(current_group)))

      # Calculate imbalance
      imbalance <- function(x) {
        if (length(x) <= 1) {
          return(0)
        }
        sum((x - mean(x))^2)
      }

      candidate$imbalance <- imbalance(candidate$sizes)

      # Compare candidates lexicographically
      better <- is.null(best) ||
        candidate$groups > best$groups ||
        (candidate$groups == best$groups &&
           candidate$standalone > best$standalone) ||
        (candidate$groups == best$groups &&
           candidate$standalone == best$standalone &&
           candidate$imbalance < best$imbalance)

      if (better) {
        best <- candidate
      }
    }

    dp[[j + 1]] <- best
  }

  # Recover optimal partition ----


  solution <- dp[[n + 1]]

  if (is.null(solution)) {
    stop("No valid partition exists for all blocks.")
  }

  groups <- solution$partition

  # Wide output ----

  result_wide <-
    data.frame(mega_block = seq_along(groups),
               first_block = vapply(groups, `[`, character(1), 1),
               last_block = vapply(groups, function(x) x[length(x)],
                                   character(1)))

  result_wide$blocks <- I(groups)

  # Long output ----

  result_long <-
    data.frame(block_new = rep(seq_along(groups),
                               lengths(groups)),
               block_old = unlist(groups))

  # Return results  ----

  list(result_wide = result_wide,
       result_long = result_long,
       n_mega_blocks = solution$groups,
       standalone_complete_blocks = solution$standalone,
       group_sizes = solution$sizes,
       group_imbalance = solution$imbalance)
}
