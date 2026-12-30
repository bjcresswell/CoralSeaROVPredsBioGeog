## Write notes/RESULTS_SUMMARY.md from the saved data and models
# Everything in that file is computed here, so it can be shared without
# hand-copied numbers. Run after the model scripts (run_all.R does this last).

suppressMessages({
  source(here::here("code/packages.R"))
  source(here::here("code/helper_functions.R"))
})

rdata <- function(file) load(here::here("data/Rdata", file), envir = globalenv())
invisible(lapply(c("predsum.Rdata", "tid_sr_obs.Rda",
                   "abun_biogeo_model.Rda", "abun_checks.Rda", "sr_biogeo_model.Rda",
                   "abun_habgeo_mod.Rdata", "sr_habgeo_model.Rda", "sr_nested_model.Rda",
                   "boral_site_mod.rda", "boral_site_mod_size.rda"), rdata))


# Formatting helpers ------------------------------------------------------

md_table <- function(x, digits = 3) c("", knitr::kable(x, format = "pipe", digits = digits), "")
options(knitr.kable.NA = "")

# One row per parameter: fixed effects (back-transformed), then sd and shape
effects_table <- function(mod) {
  fixef_table(mod) |>
    select(variable, median, lower, upper, `P(<null)` = Pl, `P(>null)` = Pg,
           rhat, ess_bulk, ess_tail) |>
    md_table()
}

model_spec <- function(mod) {
  priors <- prior_summary(mod) |>
    as_tibble() |>
    filter(prior != "") |>
    mutate(text = str_squish(paste(class, coef, dpar, "~", prior)))
  c(paste0("- Formula: `", paste(deparse(mod$formula$formula, width.cutoff = 500), collapse = " "), "`"),
    paste0("- Family: ", mod$family$family, " (", mod$family$link, " link); n = ", nrow(mod$data)),
    paste0("- Priors (as set, or brms default): ", paste0("`", priors$text, "`", collapse = ", ")))
}

# Expected value at the smallest and largest reef, and their ratio
reef_contrast <- function(mod, data) {
  at <- list(Reef_1_Area = range(data$Reef_1_Area))
  est <- emmeans(mod, ~ Reef_1_Area, at = at, tran = "log") |> regrid(transform = "response")
  ratio <- pairs(regrid(est, transform = "log"), type = "response")
  c("Expected value per transect (95% HPD):",
    md_table(as.data.frame(est) |> rename(any_of(c(expected = "prob", expected = "response")))),
    "Smallest / largest reef ratio (95% HPD):",
    md_table(as.data.frame(ratio)))
}

response_summary <- function(x) {
  tibble(n = length(x), mean = mean(x), median = median(x), sd = sd(x),
         min = min(x), max = max(x), zeros = sum(x == 0), prop_zero = mean(x == 0))
}

boral_species <- function(mod, term) {
  extract_boral_xcoefs(mod, term) |>
    filter(significant) |>
    select(Species, Median, Lower, Upper) |>
    arrange(Median)
}


# Assemble ----------------------------------------------------------------

commit <- tryCatch(
  system2("git", c("-C", shQuote(here::here()), "rev-parse", "--short", "HEAD"), stdout = TRUE),
  error = \(e) "unknown")

pkgs <- c("brms", "cmdstanr", "loo", "emmeans", "tidybayes", "DHARMa", "boral")

out <- c(
  "# Results summary: Coral Sea predator biogeography",
  "",
  paste0("Generated ", format(Sys.Date(), "%d/%m/%Y"), " by `code/summarise_results.R` (code at commit ",
         commit, ", plus any uncommitted changes). Do not edit by hand."),
  "Fixed effects are multiplicative (exponentiated) unless stated; sd and shape are on their native scale.",
  "Intervals are 95% HDIs. Predictors are z-scored.",
  "`Reef_1_Area` and `Reef_100` are in km² (not kha as in earlier notes), and `Reef_100` has 1 added.",
  "`dCT` and `dGBR` are distances to the nearest edge, in km.",
  "Decisions and open questions are in `DECISION_LOG.md`.",
  "",
  "## Data",
  paste0(nrow(predsum), " transects, ", n_distinct(predsum$Site), " sites, ",
         n_distinct(predsum$Reef_1), " reefs."),
  md_table(bind_rows("Abundance (No_Preds)" = response_summary(predsum$No_Preds),
                     "Species richness (ObsRich)" = response_summary(tid_sr_obs$ObsRich),
                     .id = "response"), 2),

  "## 1. Abundance biogeography model (Step 1)",
  model_spec(abun_biogeo_model),
  effects_table(abun_biogeo_model),
  "### Diagnostics",
  md_table(abun_checks$diagnostics),
  "### Collinearity among predictors",
  paste0("Pairwise correlations across ", abun_checks$n_reefs, " reefs (all four predictors are reef-level):"),
  md_table(as.data.frame(abun_checks$cor), 2),
  "Variance inflation factors:",
  md_table(tibble(predictor = names(abun_checks$vif), VIF = abun_checks$vif), 2),
  "### Model comparison (PSIS-LOO)",
  md_table(as.data.frame(abun_checks$loo[, c("elpd_diff", "se_diff", "elpd_loo", "p_loo")]) |>
             rownames_to_column("model"), 1),
  "Observations with Pareto k > 0.7, before and after moment matching:",
  md_table(abun_checks$pareto_k),
  "### Nested random effect, `(1 | Reef_1/Site)`",
  "Predictors are reef-level, so compare these intervals with the primary model above.",
  md_table(abun_checks$nested |>
             select(variable, median, lower, upper, `P(<null)` = Pl, `P(>null)` = Pg)),
  "### Prior sensitivity",
  md_table(abun_checks$sensitivity |>
             select(priors, variable, median, lower, upper, `P(<null)` = Pl, `P(>null)` = Pg)),
  "### Reef size contrast",
  reef_contrast(abun_biogeo_model, predsum),

  "## 2. Species richness biogeography model",
  model_spec(sr_biogeo_mod_final),
  effects_table(sr_biogeo_mod_final),
  "### Nested random effect, `(1 | Reef_1/Site)`",
  effects_table(srOBS_TID_nb_mod2),
  "### Reef size contrast",
  reef_contrast(sr_biogeo_mod_final, tid_sr_obs),

  "## 3. Reef size x benthic complexity",
  "### Abundance",
  model_spec(abun_habgeo_mod),
  effects_table(abun_habgeo_mod),
  "### Species richness",
  model_spec(sr_habgeo_mod),
  effects_table(sr_habgeo_mod),

  "## 4. Composition (boral, site level)",
  paste0(nrow(boral_site_mod$y), " sites x ", ncol(boral_site_mod$y), " species (present at 8+ sites)."),
  paste0("Conditional DIC: full model ", round(boral_site_mod$ics[["Conditional DIC"]], 1),
         ", reef size only ", round(boral_site_mod_size$ics[["Conditional DIC"]], 1), "."),
  unlist(lapply(c("scale(Reef_1_Area)", "scale(dCT)", "scale(dGBR)", "scale(Reef_100)"), \(term) {
    sp <- boral_species(boral_site_mod, term)
    c(paste0("### Species whose 95% HPD excludes zero: `", term, "` (link scale)"),
      if (nrow(sp) == 0) c("", "None.", "") else md_table(sp))
  })),

  "## Software",
  paste0(R.version.string, "; CmdStan ", cmdstanr::cmdstan_version(), "; ",
         paste(pkgs, map_chr(pkgs, \(p) as.character(packageVersion(p))), collapse = ", "), ".")
)

dir.create(here::here("notes"), showWarnings = FALSE)
writeLines(out, here::here("notes/RESULTS_SUMMARY.md"))
message("Wrote notes/RESULTS_SUMMARY.md")
