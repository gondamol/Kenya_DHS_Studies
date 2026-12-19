# Checks for ST03 concentration_index.R. Needs no DHS microdata: it builds a SYNTHETIC stratified
# two-stage cluster sample. Nothing here is a KDHS estimate.
#
#   Rscript _CHECKS/test_concentration_index.R            # from the repository root
#
# 1. ties = "row_order" + bootstrap_type = "iid" reproduces the original function's output exactly.
# 2. ties = "average" does not depend on row order within a wealth quintile; "row_order" does.
# 3. The Rao-Wu replicate weights reproduce the design-based (linearisation) SE of a weighted mean.
# 4. Old (individual iid) vs new (PSU within strata) interval widths on the synthetic sample.

suppressPackageStartupMessages({
  library(dplyr)
  library(survey)
})
options(survey.lonely.psu = "adjust")

source(file.path("ST03_NCD_Insurance_Service_Use", "03_scripts", "concentration_index.R"))

failures <- 0L
check <- function(ok, label) {
  cat(sprintf("[%s] %s\n", if (isTRUE(ok)) "PASS" else "FAIL", label))
  if (!isTRUE(ok)) failures <<- failures + 1L
}

# ---- synthetic stratified cluster sample ---------------------------------------------------------------
make_synthetic <- function(seed = 1, n_strata = 40, psu_per_stratum = 6, people_per_psu = 12) {
  set.seed(seed)
  n_psu <- n_strata * psu_per_stratum
  psu_tbl <- tibble::tibble(
    strata = rep(seq_len(n_strata), each = psu_per_stratum),
    psu = rep(seq_len(psu_per_stratum), n_strata),
    psu_wealth = rnorm(n_psu, sd = 1),          # wealth is strongly clustered, as in DHS
    psu_access = rnorm(n_psu, sd = 0.8),        # so is service access
    psu_weight = runif(n_psu, 0.5, 2)
  )
  people <- psu_tbl[rep(seq_len(n_psu), each = people_per_psu), ] %>%
    mutate(
      wealth_score = psu_wealth + rnorm(n(), sd = 0.6),
      weight = psu_weight * runif(n(), 0.9, 1.1),
      sex = sample(c("Women", "Men"), n(), replace = TRUE),
      p = plogis(-1 + 0.6 * wealth_score + psu_access + 0.4 * (sex == "Men")),
      insured_any = rbinom(n(), 1, p)
    )
  people$wealth_rank <- as.numeric(cut(people$wealth_score,
    stats::quantile(people$wealth_score, 0:5 / 5), include.lowest = TRUE, labels = FALSE))
  # pooled-file layout: all women first, then all men (as bind_rows(analytic_women, analytic_men))
  people %>% arrange(desc(sex == "Women"))
}

# ---- the original implementation (00_setup.R before this change), verbatim logic ----------------------
original_concentration_indices <- function(data, y_var, weight_var = "weight", rank_var = "wealth_rank", bootstrap_n = 1000) {
  data_use <- data %>%
    dplyr::filter(!is.na(.data[[y_var]]), !is.na(.data[[rank_var]]), !is.na(.data[[weight_var]])) %>%
    dplyr::mutate(y = .data[[y_var]], rank_x = .data[[rank_var]], wt = .data[[weight_var]])
  calculate_indices <- function(input_data) {
    ranked_data <- input_data %>%
      dplyr::arrange(rank_x) %>%
      dplyr::mutate(w_norm = wt / sum(wt), frac_rank = cumsum(w_norm) - 0.5 * w_norm)
    mu <- stats::weighted.mean(ranked_data$y, ranked_data$wt)
    if (!is.finite(mu) || mu == 0) return(NA_real_)
    covariance_value <- stats::weighted.mean((ranked_data$y - mu) * (ranked_data$frac_rank - 0.5), ranked_data$wt)
    standard_ci <- 2 * covariance_value / mu
    c(standard = standard_ci, erreygers = 4 * mu * standard_ci)
  }
  set.seed(20260318)
  point_estimate <- calculate_indices(data_use)
  bootstrap_values <- replicate(bootstrap_n, {
    sample_index <- sample.int(nrow(data_use), replace = TRUE)
    calculate_indices(data_use[sample_index, , drop = FALSE])
  })
  q <- function(name, p) as.numeric(stats::quantile(bootstrap_values[name, is.finite(bootstrap_values[name, ])], p, na.rm = TRUE))
  tibble::tibble(
    measure = c("Standard CI", "Erreygers CI"),
    estimate = c(point_estimate["standard"], point_estimate["erreygers"]),
    ci_low = c(q("standard", 0.025), q("erreygers", 0.025)),
    ci_high = c(q("standard", 0.975), q("erreygers", 0.975))
  )
}

d <- make_synthetic()

# 1. backwards compatibility
old <- original_concentration_indices(d, "insured_any", bootstrap_n = 200)
compat <- weighted_concentration_indices(d, "insured_any", bootstrap_n = 200, bootstrap_type = "iid", ties = "row_order")
check(isTRUE(all.equal(unname(as.matrix(old[, c("estimate", "ci_low", "ci_high")])),
                       unname(as.matrix(compat[, c("estimate", "ci_low", "ci_high")])), tolerance = 1e-12)),
      "iid + row_order reproduces the original estimates and intervals")

# 2. ties
set.seed(7)
shuffled <- d[sample.int(nrow(d)), ]
pe <- function(data, ties) ci_calculate_indices(data$insured_any, data$wealth_rank, data$weight, ties = ties)
check(isTRUE(all.equal(pe(d, "average"), pe(shuffled, "average"), tolerance = 1e-12)),
      "ties = 'average': point estimate does not depend on row order")
row_order_shift <- abs(pe(d, "row_order")["standard"] - pe(shuffled, "row_order")["standard"])
check(row_order_shift > 1e-6, sprintf("ties = 'row_order' depends on row order (standard CI moves by %.4f)", row_order_shift))
cont <- ci_calculate_indices(d$insured_any, d$wealth_score, d$weight)
check(isTRUE(all.equal(cont, ci_calculate_indices(d$insured_any, d$wealth_score, d$weight, ties = "row_order"))),
      "without ties, 'average' and 'row_order' agree")
check(all(is.na(ci_calculate_indices(rep(0, 30), rep(1:5, 6), rep(1, 30)))), "zero mean gives NA for both indices")

# 3. replicate factors vs linearisation SE of a weighted mean
set.seed(11)
f <- rao_wu_replicate_factors(d$psu, d$strata, 2000)
rep_means <- colSums(d$weight * f * d$insured_any) / colSums(d$weight * f)
des <- svydesign(ids = ~psu, strata = ~strata, weights = ~weight, data = d, nest = TRUE)
lin_se <- as.numeric(SE(svymean(~insured_any, des)))
ratio <- sd(rep_means) / lin_se
check(ratio > 0.9 && ratio < 1.1, sprintf("Rao-Wu bootstrap SE / linearisation SE of the mean = %.3f", ratio))
lonely <- rbind(d, transform(d[1:5, ], strata = 999, psu = 1))
check(attr(rao_wu_replicate_factors(lonely$psu, lonely$strata, 3), "lonely_strata") == 1L,
      "single-PSU strata are counted and held fixed")

# 4. old vs new interval widths on the synthetic sample
cat("\nSynthetic sample:", nrow(d), "people,", length(unique(paste(d$strata, d$psu))), "PSUs,",
    length(unique(d$strata)), "strata\n")
widths <- dplyr::bind_rows(
  original_concentration_indices(d, "insured_any") %>% mutate(method = "original: iid individuals, row-order ties"),
  weighted_concentration_indices(d, "insured_any", bootstrap_type = "iid") %>% mutate(method = "iid individuals, average ties"),
  weighted_concentration_indices(d, "insured_any") %>% mutate(method = "new default: PSU within strata, average ties")
) %>%
  mutate(width = ci_high - ci_low) %>%
  select(method, measure, estimate, ci_low, ci_high, width)
print(as.data.frame(widths), digits = 4, row.names = FALSE)
w_old <- widths$width[widths$method == "original: iid individuals, row-order ties" & widths$measure == "Standard CI"]
w_new <- widths$width[widths$method == "new default: PSU within strata, average ties" & widths$measure == "Standard CI"]
cat(sprintf("\nStandard CI interval width: new / original = %.2f\n", w_new / w_old))
check(w_new > w_old, "PSU bootstrap interval is wider than the individual bootstrap on clustered data")

if (failures > 0) {
  stop(sprintf("%d check(s) failed", failures))
}
cat("\nAll checks passed.\n")
