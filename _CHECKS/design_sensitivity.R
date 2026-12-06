# Script: _CHECKS/design_sensitivity.R
# Purpose: Survey-design sensitivity checks for ST02 and ST03.
#
#   Check 1 (both studies): domain estimation. The published workflows filter
#     the data to the analytic sample and build the survey design on the
#     filtered rows. Here each model is refitted on a design built from the
#     full respondent file and restricted with survey::subset(), the standard
#     approach for subpopulations. Point estimates should be identical; the
#     check compares standard errors and confidence intervals.
#
#   Check 2 (ST02): subsample weight. The Washington Group disability items
#     are only asked in long-questionnaire households (a half sample). The
#     published workflow uses the full-sample household weight (hv005). Here the
#     models are also fitted with the subsample household weight (hv028).
#
#   Check 3 (ST03): pooled weights. Both the NCD items (women) and the men's
#     interview come from long-questionnaire households only. The published
#     pooled analysis scales men's weights by a per-stratum factor
#     (all households / subsample households) but leaves women's weights
#     unscaled. Here women's weights are scaled by the same factor, so both
#     sexes represent the same households.
#
# Requirements: run both study workflows first, so that the derived .rds files
# exist, and keep the KDHS 2022 files in ../01_DHS_Data/KDHS_2022/ as the study
# READMEs describe.
#
# Run from the repository root:
#   Rscript _CHECKS/design_sensitivity.R
#
# Outputs (not versioned): _CHECKS/output/*.csv and a printed summary.

suppressPackageStartupMessages({
  library(dplyr)
  library(survey)
  library(haven)
})

options(survey.lonely.psu = "adjust")

repo_root <- normalizePath(".", mustWork = TRUE)
stopifnot(dir.exists(file.path(repo_root, "ST02_Disability_Insurance_Equity")))
dhs_root <- normalizePath(file.path(repo_root, "..", "01_DHS_Data", "KDHS_2022"), mustWork = TRUE)
out_dir <- file.path(repo_root, "_CHECKS", "output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

ids <- c("cluster", "household", "line")

tidy_ratio <- function(model, label) {
  est <- coef(model)
  se <- sqrt(diag(vcov(model)))
  tibble(
    spec = label,
    term = names(est),
    ratio = exp(est),
    ci_low = exp(est - 1.96 * se),
    ci_high = exp(est + 1.96 * se),
    se_log = se
  )
}

svy_prop <- function(design, var, label) {
  f <- as.formula(paste0("~", var))
  m <- svymean(f, design, na.rm = TRUE)
  ci <- confint(m)
  tibble(spec = label, metric = var, est = coef(m)[[1]],
         ci_low = ci[1, 1], ci_high = ci[1, 2])
}

compare_specs <- function(tab, base_label) {
  base <- tab %>% filter(spec == base_label) %>%
    select(term, base_ratio = ratio, base_se = se_log)
  tab %>%
    left_join(base, by = "term") %>%
    mutate(ratio_change_pct = 100 * (ratio / base_ratio - 1),
           se_ratio = se_log / base_se)
}

# =============================================================================
# ST02: disability, insurance and payment
# =============================================================================
message("== ST02 ==")
st02_dir <- file.path(repo_root, "ST02_Disability_Insurance_Equity")
adults <- readRDS(file.path(st02_dir, "07_derived_data", "st02_analytic_pr_adults.rds"))

pr_raw <- read_dta(
  file.path(dhs_root, "PR_Person_Recode", "KEPR8CFL.DTA"),
  col_select = c(hv001, hv002, hvidx, hv005, hv028, hv021, hv022)
) %>%
  transmute(
    cluster = as.numeric(hv001), household = as.numeric(hv002), line = as.numeric(hvidx),
    w_hh = as.numeric(hv005) / 1e6, w_sub = as.numeric(hv028) / 1e6,
    psu = as.numeric(hv021), strata = as.numeric(hv022)
  )

model_vars <- c("sex", "age_group", "wealth", "residence", "education", "wg_severity")
prep02 <- function(d) {
  d %>% mutate(
    sex = factor(sex),
    age_group = factor(age_group, levels = c("18-29", "30-44", "45-59", "60+")),
    wealth = factor(wealth, levels = c("Richest", "Richer", "Middle", "Poorer", "Poorest")),
    residence = factor(residence, levels = c("Urban", "Rural")),
    education = factor(education, levels = c("No education", "Primary", "Secondary", "Higher")),
    wg_severity = factor(wg_severity, levels = c("Moderate functional difficulty", "Severe functional difficulty"))
  )
}

adults <- adults %>%
  mutate(
    in_unins = wg_disability %in% 1 & !is.na(uninsured) &
      if_all(all_of(model_vars), ~ !is.na(.x)),
    in_pay = wg_disability %in% 1 & outpatient_last4w %in% 1 &
      !is.na(paid_outpatient_recent) & !is.na(insured_any) &
      if_all(all_of(model_vars), ~ !is.na(.x)),
    in_long = long_questionnaire %in% TRUE & !is.na(wg_disability)
  )

# Full respondent file, analytic variables attached; rows outside the analytic
# adults keep the design information but no outcome data.
full02 <- pr_raw %>%
  left_join(adults %>% select(all_of(ids), all_of(model_vars), uninsured,
                              paid_outpatient_recent, insured_any, wg_disability,
                              in_unins, in_pay, in_long),
            by = ids) %>%
  mutate(across(c(in_unins, in_pay, in_long), ~ coalesce(.x, FALSE))) %>%
  prep02()

f_unins <- uninsured ~ sex + age_group + wealth + residence + education + wg_severity
f_pay <- paid_outpatient_recent ~ insured_any + sex + age_group + wealth + residence + education + wg_severity

fit02 <- function(formula, design) svyglm(formula, design = design, family = quasipoisson(link = "log"))

# A: as published (filtered data, hv005)
pub_unins <- full02 %>% filter(in_unins)
pub_pay <- full02 %>% filter(in_pay)
des_pub_unins <- svydesign(ids = ~psu, strata = ~strata, weights = ~w_hh, data = pub_unins, nest = TRUE)
des_pub_pay <- svydesign(ids = ~psu, strata = ~strata, weights = ~w_hh, data = pub_pay, nest = TRUE)

# B and C: full design, subset(); hv005 and hv028 weights
des_full_hh <- svydesign(ids = ~psu, strata = ~strata, weights = ~w_hh, data = full02, nest = TRUE)
des_full_sub <- svydesign(ids = ~psu, strata = ~strata, weights = ~w_sub, data = full02, nest = TRUE)

st02_models <- bind_rows(
  tidy_ratio(fit02(f_unins, des_pub_unins), "A_published_filter_hv005") %>% mutate(model = "uninsured"),
  tidy_ratio(fit02(f_unins, subset(des_full_hh, in_unins)), "B_subset_hv005") %>% mutate(model = "uninsured"),
  tidy_ratio(fit02(f_unins, subset(des_full_sub, in_unins)), "C_subset_hv028") %>% mutate(model = "uninsured"),
  tidy_ratio(fit02(f_pay, des_pub_pay), "A_published_filter_hv005") %>% mutate(model = "paid_outpatient"),
  tidy_ratio(fit02(f_pay, subset(des_full_hh, in_pay)), "B_subset_hv005") %>% mutate(model = "paid_outpatient"),
  tidy_ratio(fit02(f_pay, subset(des_full_sub, in_pay)), "C_subset_hv028") %>% mutate(model = "paid_outpatient")
) %>%
  group_by(model) %>%
  group_modify(~ compare_specs(.x, "A_published_filter_hv005")) %>%
  ungroup()

# Headline prevalence among long-questionnaire adults
st02_prev <- bind_rows(
  svy_prop(subset(des_full_hh, in_long), "wg_disability", "hv005"),
  svy_prop(subset(des_full_sub, in_long), "wg_disability", "hv028"),
  svy_prop(subset(des_full_hh, in_long & wg_disability %in% 1), "insured_any", "hv005"),
  svy_prop(subset(des_full_sub, in_long & wg_disability %in% 1), "insured_any", "hv028")
)

write.csv(st02_models, file.path(out_dir, "st02_model_sensitivity.csv"), row.names = FALSE)
write.csv(st02_prev, file.path(out_dir, "st02_prevalence_sensitivity.csv"), row.names = FALSE)

# =============================================================================
# ST03: NCD insurance and treatment gap
# =============================================================================
message("== ST03 ==")
st03_dir <- file.path(repo_root, "ST03_NCD_Insurance_Service_Use")
prep <- readRDS(file.path(st03_dir, "07_derived_data", "st03_prepared.rds"))

read_ind <- function(file, prefix) {
  cols <- paste0(prefix, c("001", "002", "003", "005", "021", "022"))
  raw <- read_dta(file, col_select = all_of(cols))
  names(raw) <- c("cluster", "household", "line", "w", "psu", "strata")
  raw %>% mutate(across(everything(), as.numeric), w = w / 1e6)
}
ir_raw <- read_ind(file.path(dhs_root, "IR_Individual_Recode", "KEIR8CFL.DTA"), "v")
mr_raw <- read_ind(file.path(dhs_root, "MR_Mens_Recode", "KEMR8CFL.DTA"), "mv")

model_vars03 <- c("insured_any", "age", "dx_group", "wealth", "education", "residence",
                  "employment_pub", "province_pub", "treatment_gap")

# Recreate the published model variables (as in 03_analysis_main.R).
pub_vars <- function(d) {
  d %>% mutate(
    insured_any = factor(insured_any, levels = c(0, 1), labels = c("Uninsured", "Insured")),
    dx_group = factor(dx_group, levels = c("Both HTN and DM", "HTN only", "DM only")),
    wealth = factor(wealth, levels = c("Richest", "Richer", "Middle", "Poorer", "Poorest")),
    residence = factor(residence, levels = c("Rural", "Urban"))
  )
}

# Rebuild the publication frames the same way 03_analysis_main.R does, by
# sourcing its data-preparation section into a sandbox.
sandbox <- new.env(parent = globalenv())
old_wd <- setwd(st03_dir)
sys.source(file.path(st03_dir, "03_scripts", "00_setup.R"), envir = sandbox)
src <- readLines(file.path(st03_dir, "03_scripts", "03_analysis_main.R"))
stop_at <- grep("^design_w <- make_design", src)[1] - 1
eval(parse(text = src[seq_len(stop_at)]), envir = sandbox)
setwd(old_wd)

f_sex <- analysis_outcome ~ insured_any + age + dx_group + wealth + education + residence + employment_pub + province_pub
f_pool <- analysis_outcome ~ insured_any + sex + age + dx_group + wealth + education + residence + employment_pub + province_pub

full_design <- function(raw, model_df, weight = "w") {
  d <- raw %>%
    left_join(model_df %>% select(-any_of(c("psu", "strata", "weight", "pooled_weight"))) %>%
                mutate(in_model = TRUE),
              by = ids) %>%
    mutate(in_model = coalesce(in_model, FALSE))
  svydesign(ids = ~psu, strata = ~strata, weights = as.formula(paste0("~", weight)),
            data = d, nest = TRUE)
}

fit03 <- function(formula, design) svyglm(formula, design = design, family = quasipoisson(link = "log"))
mk <- function(d, w) svydesign(ids = ~psu, strata = ~strata, weights = as.formula(paste0("~", w)), data = d, nest = TRUE)

st03_models <- bind_rows(
  tidy_ratio(fit03(f_sex, mk(sandbox$model_df_w, "weight")), "A_published_filter") %>% mutate(model = "women"),
  tidy_ratio(fit03(f_sex, subset(full_design(ir_raw, sandbox$model_df_w), in_model)), "B_subset") %>% mutate(model = "women"),
  tidy_ratio(fit03(f_sex, mk(sandbox$model_df_m, "weight")), "A_published_filter") %>% mutate(model = "men"),
  tidy_ratio(fit03(f_sex, subset(full_design(mr_raw, sandbox$model_df_m), in_model)), "B_subset") %>% mutate(model = "men")
)

# Pooled model: published weights vs women scaled by the same subsample factor
pool <- sandbox$model_df_p %>%
  left_join(prep$men_factor %>% select(strata, fac = male_pool_factor), by = "strata") %>%
  mutate(w_alt = if_else(sex == "Women", weight * fac, pooled_weight))

st03_models <- bind_rows(
  st03_models,
  tidy_ratio(fit03(f_pool, mk(pool, "pooled_weight")), "A_published_filter") %>% mutate(model = "pooled"),
  tidy_ratio(fit03(f_pool, mk(pool, "w_alt")), "C_women_scaled") %>% mutate(model = "pooled")
) %>%
  group_by(model) %>%
  group_modify(~ compare_specs(.x, "A_published_filter")) %>%
  ungroup()

# Headline pooled prevalences
cascade <- prep$analytic_pooled %>%
  left_join(prep$men_factor %>% select(strata, fac = male_pool_factor), by = "strata") %>%
  mutate(w_alt = if_else(sex == "Women", weight * fac, pooled_weight),
         men = as.numeric(sex == "Men"))
st03_prev <- bind_rows(
  lapply(c("insured_any", "treatment_gap", "men"), function(v) bind_rows(
    svy_prop(mk(cascade, "pooled_weight"), v, "published_pooled_weight"),
    svy_prop(mk(cascade, "w_alt"), v, "women_scaled")
  ))
)

write.csv(st03_models, file.path(out_dir, "st03_model_sensitivity.csv"), row.names = FALSE)
write.csv(st03_prev, file.path(out_dir, "st03_prevalence_sensitivity.csv"), row.names = FALSE)

# =============================================================================
# Summary
# =============================================================================
summarise_models <- function(tab) {
  tab %>%
    filter(term != "(Intercept)", !grepl("^A_", spec)) %>%
    group_by(model, spec) %>%
    summarise(
      terms = n(),
      max_abs_ratio_change_pct = round(max(abs(ratio_change_pct)), 2),
      median_se_ratio = round(median(se_ratio), 3),
      min_se_ratio = round(min(se_ratio), 3),
      max_se_ratio = round(max(se_ratio), 3),
      .groups = "drop"
    )
}

cat("\n=== ST02 models: change relative to published specification ===\n")
print(as.data.frame(summarise_models(st02_models)))
cat("\n=== ST02 prevalence (long-questionnaire adults) ===\n")
print(as.data.frame(st02_prev %>% mutate(across(where(is.numeric), ~ round(100 * .x, 1)))))
cat("\n=== ST03 models: change relative to published specification ===\n")
print(as.data.frame(summarise_models(st03_models)))
cat("\n=== ST03 pooled prevalence ===\n")
print(as.data.frame(st03_prev %>% mutate(across(where(is.numeric), ~ round(100 * .x, 1)))))
cat("\nFull tables in", out_dir, "\n")
