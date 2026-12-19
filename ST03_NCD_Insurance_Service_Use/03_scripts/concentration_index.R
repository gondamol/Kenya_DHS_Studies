# Study: ST03_NCD_Insurance_Service_Use
# Script: concentration_index.R (sourced by 00_setup.R; also usable on its own)
# Purpose: Weighted concentration indices (standard and Erreygers) with design-based bootstrap intervals.
#
# Why a design-based bootstrap:
#   KDHS is a stratified two-stage cluster sample. Respondents in the same PSU (cluster) share wealth and
#   service access, so they are not independent. Resampling individuals (the previous approach) treats
#   every respondent as an independent draw and understates the sampling variance, so the intervals are
#   too narrow. The point estimates use the PSU/strata design (make_design() in 00_setup.R); the
#   intervals now do too.
#
# Method: Rao-Wu (1988) rescaling bootstrap, the "subbootstrap" of survey::as.svrepdesign().
#   Within each stratum h with n_h >= 2 PSUs, draw n_h - 1 PSUs with replacement. A respondent in PSU i
#   gets replicate weight  w * n_h / (n_h - 1) * (times PSU i was drawn).  The index is re-estimated
#   with each replicate weight; the 2.5th/97.5th percentiles give the interval.
#   Strata with a single PSU in the analytic sample cannot contribute a variance term; their weights are
#   kept unchanged in every replicate and the number of such strata is reported. (survey's own
#   as.svrepdesign(type = "subbootstrap") stops with an error in that case.)
#
# bootstrap_type = "iid" is the previous individual-level bootstrap, kept for comparison only.
#
# Ties in the ranking variable: wealth_rank is the wealth QUINTILE (1-5), so ~20% of respondents share each
# value. The original code ranked tied respondents by their row order, which makes the index depend on how
# rows happen to be sorted (in the pooled file all women come before all men within a quintile). The default
# ties = "average" gives every member of a tie group the same fractional rank (the midpoint of the group's
# weight share). ties = "row_order" reproduces the original point estimates exactly.
# (Using the continuous DHS wealth score, hv271/v191, instead of quintiles would avoid ties altogether.)

ci_fractional_rank <- function(rank_sorted, w_matrix, ties) {
  # Weighted fractional rank of respondents already sorted by rank. w_matrix: rows = respondents,
  # columns = weight vectors. ties = "average": everyone sharing a rank value (e.g. a wealth quintile) gets
  # the midpoint of that group's cumulative weight share, the standard definition. ties = "row_order":
  # ties are ranked by their row order in the data, as the original code did (results then depend on how
  # the rows happen to be ordered, e.g. women before men in the pooled file).
  total <- colSums(w_matrix)
  w_norm <- sweep(w_matrix, 2, total, "/")
  if (ties == "row_order") {
    frac_rank <- apply(w_norm, 2, cumsum) - 0.5 * w_norm
    return(matrix(frac_rank, nrow = nrow(w_matrix)))
  }
  group <- cumsum(c(TRUE, rank_sorted[-1] != rank_sorted[-length(rank_sorted)]))
  group_share <- rowsum(w_norm, group, reorder = FALSE)
  group_mid <- apply(group_share, 2, cumsum) - 0.5 * group_share
  matrix(group_mid, ncol = ncol(w_matrix))[group, , drop = FALSE]
}

ci_calculate_indices_matrix <- function(y, rank_x, w_matrix, ties = "average") {
  # Standard and Erreygers indices for many weight columns at once (rows = respondents, columns =
  # replicates). Returns a 2 x ncol matrix; NA where the weighted mean is 0. The ranking variable is
  # fixed, so the sort order is the same for every replicate.
  w_matrix <- as.matrix(w_matrix)
  ord <- order(rank_x)  # stable: ties keep their row order
  y <- y[ord]
  w_matrix <- w_matrix[ord, , drop = FALSE]
  total <- colSums(w_matrix)
  frac_rank <- ci_fractional_rank(rank_x[ord], w_matrix, ties)
  mu <- colSums(w_matrix * y) / total
  covariance_value <- colSums(w_matrix * outer(y, mu, "-") * (frac_rank - 0.5)) / total
  standard <- 2 * covariance_value / mu
  standard[!is.finite(mu) | mu == 0] <- NA_real_
  rbind(standard = standard, erreygers = 4 * mu * standard)
}

ci_calculate_indices <- function(y, rank_x, wt, ties = "average") {
  # One estimate. Returns c(standard = , erreygers = ); both NA when the weighted mean is 0.
  out <- ci_calculate_indices_matrix(y, rank_x, matrix(wt, ncol = 1), ties = ties)
  c(standard = unname(out["standard", 1]), erreygers = unname(out["erreygers", 1]))
}

rao_wu_replicate_factors <- function(psu, strata, bootstrap_n) {
  # n x bootstrap_n matrix of weight multipliers. PSUs are identified within strata (nest = TRUE).
  strata_key <- as.character(strata)
  psu_key <- paste(strata_key, psu, sep = "::")
  factors <- matrix(1, nrow = length(psu_key), ncol = bootstrap_n)
  lonely <- 0L
  for (h in unique(strata_key)) {
    rows_h <- which(strata_key == h)
    psus_h <- unique(psu_key[rows_h])
    n_h <- length(psus_h)
    if (n_h < 2) {
      lonely <- lonely + 1L
      next
    }
    draws <- matrix(sample.int(n_h, (n_h - 1) * bootstrap_n, replace = TRUE), nrow = n_h - 1)
    counts <- apply(draws, 2, tabulate, nbins = n_h)
    if (is.null(dim(counts))) {
      counts <- matrix(counts, nrow = n_h)
    }
    psu_pos <- match(psu_key[rows_h], psus_h)
    factors[rows_h, ] <- counts[psu_pos, , drop = FALSE] * (n_h / (n_h - 1))
  }
  attr(factors, "lonely_strata") <- lonely
  factors
}

weighted_concentration_indices <- function(data, y_var, weight_var = "weight", rank_var = "wealth_rank",
                                           bootstrap_n = 1000, bootstrap_type = c("psu", "iid"),
                                           psu_var = "psu", strata_var = "strata", seed = 20260318,
                                           ties = c("average", "row_order")) {
  bootstrap_type <- match.arg(bootstrap_type)
  ties <- match.arg(ties)
  needed <- c(y_var, rank_var, weight_var)
  if (bootstrap_type == "psu") {
    missing_design <- setdiff(c(psu_var, strata_var), names(data))
    if (length(missing_design) > 0) {
      stop("PSU bootstrap needs design columns: ", paste(missing_design, collapse = ", "))
    }
    needed <- c(needed, psu_var, strata_var)
  }
  keep <- stats::complete.cases(as.data.frame(data)[, needed, drop = FALSE])
  data_use <- as.data.frame(data)[keep, , drop = FALSE]

  empty <- tibble::tibble(
    measure = c("Standard CI", "Erreygers CI"),
    estimate = c(NA_real_, NA_real_),
    ci_low = c(NA_real_, NA_real_),
    ci_high = c(NA_real_, NA_real_),
    se = c(NA_real_, NA_real_)
  )
  y <- as.numeric(data_use[[y_var]])
  if (nrow(data_use) < 25 || mean(y) == 0) {
    return(empty)
  }
  rank_x <- data_use[[rank_var]]
  wt <- as.numeric(data_use[[weight_var]])

  set.seed(seed)
  point_estimate <- ci_calculate_indices(y, rank_x, wt, ties = ties)

  if (bootstrap_type == "psu") {
    factors <- rao_wu_replicate_factors(data_use[[psu_var]], data_use[[strata_var]], bootstrap_n)
    lonely <- attr(factors, "lonely_strata")
    if (lonely > 0) {
      message(sprintf(
        "weighted_concentration_indices(%s): %d single-PSU strata held fixed in the bootstrap (no variance contribution).",
        y_var, lonely
      ))
    }
    bootstrap_values <- ci_calculate_indices_matrix(y, rank_x, wt * factors, ties = ties)
  } else {
    bootstrap_values <- vapply(seq_len(bootstrap_n), function(b) {
      idx <- sample.int(length(y), replace = TRUE)
      ci_calculate_indices(y[idx], rank_x[idx], wt[idx], ties = ties)
    }, numeric(2))
    rownames(bootstrap_values) <- c("standard", "erreygers")
  }

  summarise_row <- function(name) {
    v <- bootstrap_values[name, ]
    v <- v[is.finite(v)]
    c(
      as.numeric(stats::quantile(v, 0.025)),
      as.numeric(stats::quantile(v, 0.975)),
      stats::sd(v)
    )
  }
  s <- summarise_row("standard")
  e <- summarise_row("erreygers")

  tibble::tibble(
    measure = c("Standard CI", "Erreygers CI"),
    estimate = unname(c(point_estimate["standard"], point_estimate["erreygers"])),
    ci_low = c(s[1], e[1]),
    ci_high = c(s[2], e[2]),
    se = c(s[3], e[3])
  )
}

weighted_ci_estimate <- function(data, y_var, weight_var = "weight", rank_var = "wealth_rank", bootstrap_n = 1000,
                                 bootstrap_type = c("psu", "iid"), ties = c("average", "row_order")) {
  standard_ci <- weighted_concentration_indices(
    data = data,
    y_var = y_var,
    weight_var = weight_var,
    rank_var = rank_var,
    bootstrap_n = bootstrap_n,
    bootstrap_type = match.arg(bootstrap_type),
    ties = match.arg(ties)
  ) %>%
    dplyr::filter(measure == "Standard CI")

  c(
    ci = standard_ci$estimate[[1]],
    ci_low = standard_ci$ci_low[[1]],
    ci_high = standard_ci$ci_high[[1]]
  )
}
