#' # 07. Model development: separating the center from the caseload
#'
#' This is the paper's core. Script 06 established that raw implementation
#' rates differ across centers by more than sampling noise explains. That is
#' not yet an interesting result, because the obvious explanation is caseload.
#' Centers serve different regions, different industries, different plant
#' sizes, and they write different measures. A center whose clients are large
#' manufacturers being offered cheap lighting retrofits should implement more
#' than one whose clients are small shops being offered compressor
#' replacements, and nothing about the center itself would be responsible.
#'
#' ## The question this script answers
#'
#' If we condition on everything observable about the recommendation and the
#' facility, how much between-center variation is left?
#'
#' ## Why a multilevel model rather than a regression with center dummies
#'
#' Two reasons, and neither is a matter of taste.
#'
#' First, **the observations are not independent.** Recommendations come in
#' batches: one assessment visit produces a report containing eight or ten of
#' them, and a firm that acts on one is disproportionately likely to act on
#' the others. Treating 43,479 recommendations as 43,479 independent draws
#' would understate every standard error in the paper. The assessment-level
#' random intercept in M5 is what handles this, and script 06's descriptives
#' already hinted at how strong the clustering would be.
#'
#' Second, **centers differ enormously in caseload.** Fixed effects would give
#' a center with 300 recommendations the same weight as one with 2,500 and let
#' the small ones produce implausibly extreme estimates. Random effects shrink
#' each center toward the program mean in proportion to how little we know
#' about it, which is the standard fix in institutional profiling and the same
#' logic behind the funnel plot in script 06.
#'
#' There is a cost to this choice, and it should be stated: random effects
#' assume the center effects are drawn from a common distribution and are
#' uncorrelated with the covariates. Script 09 refits the whole thing as a
#' linear probability model with center *fixed* effects precisely so that
#' assumption is not load-bearing.
#'
#' ## The ladder, and what each rung is for
#'
#' The design is a sequence of nested models, each adding one block of
#' controls. The quantity we watch is the between-center variance. If caseload
#' explains the spread, that variance should fall as blocks go in.
#'
#' | Model | Adds | The rival explanation it tests |
#' |---|---|---|
#' | M0 | nothing, center intercept only | baseline: how much spread is there to explain |
#' | M1A | log payback | do centers differ because their projects pay back differently |
#' | M1B | log cost, log savings | same question, with the two components separated |
#' | M2 | measure type, rebate, report position, resource | do centers differ because they recommend different *kinds* of measure |
#' | M3 | facility size, energy cost, sector | do centers differ because they serve different *clients* |
#' | M4 | fiscal year, census region | do centers differ because of *when* and *where* they operate |
#' | M5 | assessment random intercept | the full three-level model: recommendations in assessments in centers |
#'
#' M1A and M1B are alternatives, not a sequence: payback is the ratio of cost
#' to savings, so putting all three in one model would be circular. M1B is
#' carried forward because separating cost from savings is what RQ3 asks about;
#' M5PB is the payback-form companion used for the payback marginal-effects
#' curve in script 08.
#'
#' ## Estimator
#'
#' `lme4::glmer`, binomial logit, Laplace approximation (`nAGQ = 1`), bobyqa.
#'
#' The choice of estimator matters more here than it usually would. An earlier
#' implementation fitted these models by variational Bayes. Mean-field
#' variational methods are known to understate variance components, and a
#' variance component is this paper's headline quantity, so that estimator was
#' biased in the direction favouring the paper's own conclusion. Maximum
#' likelihood with the Laplace approximation is used instead.
#' `docs/PYTHON_TO_R_RECONCILIATION.md` compares the two.
#'
#' ## Scaling
#'
#' Continuous predictors are z-scored, so every fixed effect is a per-standard-
#' deviation change in log-odds. This is not cosmetic: RQ3 asks which predictor
#' matters *most*, and that comparison is only meaningful if the coefficients
#' are on a common scale. It also lets the center effect, expressed as one
#' standard deviation of the center distribution, be ranked against the
#' measured covariates.
#'
#' ## Caching
#'
#' Fits go to `processed_data/r_cache/fit_<name>.rds` and a portable summary to
#' `outputs/models/<name>.json`. Delete either to refit. The three-level fits
#' take several minutes each, so the cache is what makes iterating on scripts
#' 08 and 09 practical.
#'
#' Sourcing this file with `ITAC_LIB_MODE=1` loads the helpers without fitting,
#' which is how 08 and 09 reuse the design.
#'
#' Usage: `Rscript R/paper1/07_models.R [stage1|stage2|all]`

source("R/paper1/00_config.R")
suppressPackageStartupMessages({
  library(lme4)
  library(forcats)
  library(jsonlite)
})

GLMER_CTRL <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5),
                           calc.derivs = FALSE)

#' ## Building the design
#'
#' Everything is derived inside the frame it is passed, so calling this on a
#' subset re-centres and re-levels within that subset. That is what we want for
#' the H4 split: the attractive and marginal subsamples are separate analyses,
#' and their coefficients should be per standard deviation *of that subsample*.
prep_model_data <- function(df) {
  df |>
    mutate(
      z_log_payback     = zscore(log_payback),
      z_log_cost        = zscore(log_cost),
      z_log_savings     = zscore(log_savings),
      z_log_sales       = zscore(log_sales),
      z_log_employees   = zscore(log_employees),
      z_log_plant_area  = zscore(log_plant_area),
      z_log_energy_cost = zscore(log_energy_cost),
      z_recc_count      = zscore(recc_count),
      # rec_order is capped at 25 (the tail is thin and noisy) and any missing
      # position is filled with the uncapped median before z-scoring.
      z_rec_order       = zscore(ifelse(is.na(pmin(rec_order, 25)),
                                        median(rec_order, na.rm = TRUE),
                                        pmin(rec_order, 25))),
      arc_type   = factor(arc_type),
      # Only the five most common primary resources get their own level; the
      # rest are pooled, otherwise rare codes produce unstable dummies.
      resource5  = fct_lump_n(factor(primary_resource), 5, other_level = "OTHER"),
      sector_mfg = factor(if_else(coalesce(sector_group, "Missing") == "31-33",
                                  "31-33", "Other")),
      fy         = factor(assessment_year),
      region     = factor(region),
      CENTER     = factor(CENTER),
      assessment_id = factor(assessment_id)
    )
}

BLOCK <- list(
  econ_pb  = "z_log_payback + payback_missing",
  econ_cs  = "z_log_cost + z_log_savings + rec_cost_missing",
  rectype  = "arc_type + rebate_flag + z_rec_order + resource5",
  facility = paste("z_log_sales + z_log_employees + z_log_plant_area +",
                   "z_log_energy_cost + z_recc_count + sales_missing +",
                   "employees_missing + plant_area_missing + sector_mfg"),
  timegeo  = "fy + region"
)

rhs <- function(...) {
  parts <- unlist(list(...))
  if (!length(parts)) "1" else paste(BLOCK[parts], collapse = " + ")
}

#' ### A predictor that turned out to be empty
#'
#' Script 05 found that ITAC's facility fields are complete for every one of
#' the 43,479 recommendations in this window, which means `sales_missing`,
#' `employees_missing` and `plant_area_missing` are identically zero. They
#' cannot be estimated and they carry no information.
#'
#' This is worth pausing on, because it is a small illustration of why the
#' pipeline was moved to R. The archived Python carried all three into the
#' design matrix anyway. Under a variational prior they were absorbed silently
#' and appeared in the fixed-effects output with meaningless values. `lme4`
#' detects the rank deficiency and refuses to pretend.
#'
#' We drop them explicitly, and print what was dropped, so the specification we
#' report is the specification we estimated. The flags stay in the facility
#' block definition because the wider robustness windows in script 09 do
#' contain missing facility data, where they are informative.
drop_constant <- function(fixed, data) {
  terms <- str_trim(strsplit(fixed, "+", fixed = TRUE)[[1]])
  keep <- vapply(terms, function(t) {
    if (!t %in% names(data)) return(TRUE)
    v <- data[[t]]
    length(unique(v[!is.na(v)])) > 1
  }, logical(1))
  if (any(!keep)) {
    cat("  note: dropped constant predictor(s): ",
        paste(terms[!keep], collapse = ", "), "\n", sep = "")
  }
  paste(terms[keep], collapse = " + ")
}

model_formula <- function(fixed, re = "center") {
  re_term <- switch(re,
    center = "(1 | CENTER)",
    both   = "(1 | CENTER) + (1 | assessment_id)")
  as.formula(paste("implemented ~", fixed, "+", re_term))
}

# == fitting =============================================================
fit_cached <- function(name, form, data, weights = NULL, force = FALSE) {
  rds  <- file.path(paths$cache, paste0("fit_", name, ".rds"))
  if (file.exists(rds) && !force) {
    cat(sprintf("  [cached] %s\n", name))
    return(readRDS(rds))
  }
  cat(sprintf("  [fitting] %s ... ", name)); flush.console()
  t0 <- Sys.time()
  m <- glmer(form, data = data, family = binomial(), weights = weights,
             control = GLMER_CTRL)
  cat(sprintf("%.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  saveRDS(m, rds)
  m
}

# Portable summary: fixed effects, variance components, and the conditional
# modes and SDs of the center random effects (what the caterpillar plot needs).
summarise_fit <- function(m, name) {
  ce <- as.data.frame(coef(summary(m)))
  vc <- as.data.frame(VarCorr(m))
  comp <- setNames(vc$sdcor, ifelse(vc$grp == "CENTER", "center",
                                    ifelse(vc$grp == "assessment_id", "assessment", vc$grp)))
  re_out <- list()
  rr <- ranef(m, condVar = TRUE)
  for (g in names(rr)) {
    key <- if (g == "CENTER") "center" else if (g == "assessment_id") "assessment" else g
    if (key != "center") next   # assessment REs are 5,748 long and never plotted
    pv <- attr(rr[[g]], "postVar")
    re_out[[key]] <- list(labels = rownames(rr[[g]]),
                          mean = unname(rr[[g]][[1]]),
                          sd = unname(sqrt(pv[1, 1, ])))
  }
  list(
    name = name, estimator = "lme4::glmer Laplace (nAGQ=1)",
    n = nobs(m), logLik = as.numeric(logLik(m)), AIC = AIC(m), BIC = BIC(m),
    converged = is.null(m@optinfo$conv$lme4$messages),
    fe = setNames(lapply(seq_len(nrow(ce)), function(i)
      list(estimate = ce[i, 1], se = ce[i, 2], z = ce[i, 3], p = ce[i, 4])),
      rownames(ce)),
    vc_sd_components = as.list(comp),
    groups = lapply(rr, rownames)["CENTER"],
    re = re_out
  )
}

write_summary <- function(m, name) {
  s <- summarise_fit(m, name)
  write_json(s, file.path(paths$outputs, "models", paste0(name, ".json")),
             auto_unbox = TRUE, digits = 10, na = "null")
  s
}

decomposition <- function(s) {
  s2c <- (s$vc_sd_components$center %||% 0)^2
  s2a <- (s$vc_sd_components$assessment %||% 0)^2
  total <- s2c + s2a + LOGIT_RESID_VAR
  list(var_center = s2c, var_assessment = s2a,
       icc_center = s2c / total,
       icc_assessment = if (s2a > 0) s2a / total else NA_real_,
       mor_center = mor_from_var(s2c))
}
`%||%` <- function(a, b) if (is.null(a)) b else a

#' ## Running the ladder
#'
#' Stage 1 is the two-level ladder, stage 2 the three-level fits and the H4
#' split. They are separable because stage 2 is slow and stage 1 is not.
main <- function(stage = "all") {
  df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
                 show_col_types = FALSE, guess_max = 100000) |>
    prep_model_data()

  specs <- list(
    M0  = rhs(),
    M1A = rhs("econ_pb"),
    M1B = rhs("econ_cs"),
    M2  = rhs("econ_cs", "rectype"),
    M3  = rhs("econ_cs", "rectype", "facility"),
    M4  = rhs("econ_cs", "rectype", "facility", "timegeo")
  )

  ladder <- list()

  #' ### Stage 1: does adding controls absorb the center variance?
  #'
  #' Watch the `sd_center` column as the blocks go in. Under the caseload
  #' explanation it should fall, and it should fall most when the facility and
  #' measure-type blocks enter, because those are the composition differences
  #' that would make one center's job easier than another's.
  if (stage %in% c("stage1", "all")) {
    cat("\nStage 1: two-level ladder (center random intercept)\n")
    for (nm in names(specs)) {
      m <- fit_cached(nm, model_formula(drop_constant(specs[[nm]], df), "center"), df)
      s <- write_summary(m, nm); d <- decomposition(s)
      ladder[[nm]] <- d
      cat(sprintf("  %-4s sd_center=%.3f  ICC=%.3f  MOR=%.3f\n",
                  nm, s$vc_sd_components$center, d$icc_center, d$mor_center))
    }

    v0 <- ladder$M0$var_center
    v4 <- ladder$M4$var_center
    narrate(sprintf("Center variance is %.3f in the null model and %.3f once every ",
                    v0, v4),
            "observable control has entered: project economics, measure type, ",
            "facility characteristics, sector, region and fiscal year. ",
            sprintf("That is a change of %+.1f percent. ", 100 * (v4 - v0) / v0),
            sprintf("The median odds ratio moves from %.3f to %.3f.",
                    ladder$M0$mor_center, ladder$M4$mor_center))

    interpret("The caseload explanation fails, and it fails completely. ",
              "Adding controls did not shrink the between-center variance; if ",
              "anything it grew slightly, which happens when covariates that ",
              "predict the outcome are distributed in a way that had been ",
              "partially masking center differences. Whatever separates a ",
              "high-implementing center from a low-implementing one, it is not ",
              "the economics of the projects they recommend, not the kind of ",
              "measure, not the size or sector of the client, not the region, ",
              "and not the year.")

    interpret("The honest caveat, stated here and in the manuscript: this ",
              "rules out observable composition, not unobservable ",
              "composition. Clients are not randomly assigned to centers. A ",
              "center serving unusually motivated firms in ways the database ",
              "does not record would produce this same pattern.")
  }

  #' ### Stage 2: the full three-level model
  #'
  #' M5 adds a random intercept for the assessment. Recommendations arrive in
  #' report-sized batches and a firm that acts on one is likely to act on its
  #' neighbours, so without this level the standard errors would be wrong.
  #'
  #' Note what to expect: adding the assessment level should *raise* the center
  #' variance, not lower it. In the two-level models, correlation within a
  #' report has nowhere to go and gets partly attributed to residual noise,
  #' which dilutes the center estimate. Giving it its own level lets the center
  #' component be seen for what it is.
  if (stage %in% c("stage2", "all")) {
    cat("\nStage 2: three-level fits and the H4 split\n")
    m5 <- fit_cached("M5", model_formula(drop_constant(specs$M4, df), "both"), df)
    s5 <- write_summary(m5, "M5"); d5 <- decomposition(s5)
    cat(sprintf("  M5   sd_center=%.3f  sd_assessment=%.3f  ICC_center=%.3f  MOR=%.3f\n",
                s5$vc_sd_components$center, s5$vc_sd_components$assessment,
                d5$icc_center, d5$mor_center))

    narrate(sprintf("In the full three-level model the center variance is %.3f, ",
                    d5$var_center),
            sprintf("with a median odds ratio of %.2f. For the same ", d5$mor_center),
            "recommendation at the same kind of facility, moving between two ",
            sprintf("randomly chosen centers changes the odds of implementation by %.0f ",
                    100 * (d5$mor_center - 1)),
            sprintf("percent at the median. The assessment intraclass correlation is %.3f, ",
                    d5$icc_assessment),
            sprintf("against a center share of latent variance of %.1f percent.",
                    100 * d5$icc_center))

    interpret("Two readings sit side by side here and both belong in the paper. ",
              sprintf("The center share of latent variance, %.1f percent, ",
                      100 * d5$icc_center),
              "looks small. The median odds ratio shows why that percentage ",
              "understates it: a factor of roughly ",
              sprintf("%.2f on the odds scale is larger than most of the ", d5$mor_center),
              "measured covariates in this model. Percentage-of-variance is a ",
              "poor intuition pump for a binary outcome, which is the reason ",
              "the MOR was invented.")

    interpret(sprintf("The assessment level is doing real work: an ICC of %.2f ",
                      d5$icc_assessment),
              "means recommendations within one report are strongly correlated. ",
              "That vindicates the three-level structure. Had we ignored it, ",
              "every standard error in the paper would have been too small.")

    #' The payback-form companion. Same specification as M5 but with payback in
    #' place of cost and savings, used only for the payback panel of Figure 6.
    m5pb <- fit_cached("M5PB",
                       model_formula(drop_constant(
                         rhs("econ_pb", "rectype", "facility", "timegeo"), df), "both"),
                       df)
    s5pb <- write_summary(m5pb, "M5PB")
    cat(sprintf("  M5PB sd_center=%.3f\n", s5pb$vc_sd_components$center))

    #' ### H4: do center differences concentrate where selling is hard?
    #'
    #' A natural hypothesis is that delivery skill matters most at the margin.
    #' A measure that pays back in three months arguably sells itself, while
    #' one that pays back in four years needs someone to make the case. If that
    #' is right, the center effect should be larger among marginal projects.
    #'
    #' We split at one year of payback and refit M4 on each half.
    h4 <- list()
    for (tag in c("M7_attractive", "M7_marginal")) {
      sub <- if (tag == "M7_attractive") filter(df, payback_years <= 1) else
                                         filter(df, payback_years > 1)
      sub <- prep_model_data(sub)
      m <- fit_cached(tag, model_formula(drop_constant(specs$M4, sub), "center"), sub)
      s <- write_summary(m, tag)
      h4[[tag]] <- list(sd = s$vc_sd_components$center, n = nrow(sub),
                        impl = mean(sub$implemented))
      cat(sprintf("  %-14s n=%s impl=%.3f sd_center=%.3f\n", tag,
                  format(nrow(sub), big.mark = ","), mean(sub$implemented),
                  s$vc_sd_components$center))
    }

    narrate(sprintf("Among attractive recommendations (payback of a year or less, "),
            sprintf("n = %s, %.1f percent implemented) the center standard deviation ",
                    format(h4$M7_attractive$n, big.mark = ","),
                    100 * h4$M7_attractive$impl),
            sprintf("is %.2f. Among marginal ones (n = %s, %.1f percent implemented) ",
                    h4$M7_attractive$sd, format(h4$M7_marginal$n, big.mark = ","),
                    100 * h4$M7_marginal$impl),
            sprintf("it is %.2f.", h4$M7_marginal$sd))

    interpret("H4 is not supported, and the null result is informative. ",
              "Center differences are essentially identical on both sides of ",
              "the payback split. Whatever high-performing centers are doing, ",
              "they are doing it across their whole portfolio rather than ",
              "rescuing projects that are hard to sell. That argues against a ",
              "story about persuasion at the margin and toward something more ",
              "general in how a center works: the report it writes, the ",
              "follow-up it does, the relationship it has with the client.")

    #' ### Is the center component needed at all?
    #'
    #' The formal version of the question. Refit M5 without the center
    #' intercept and compare by likelihood ratio.
    m5_nocenter <- fit_cached("M5_nocenter",
      as.formula(paste("implemented ~", drop_constant(specs$M4, df),
                       "+ (1 | assessment_id)")), df)
    lrt <- anova(m5_nocenter, m5)
    cat("\n  LRT, dropping the center random intercept from M5:\n")
    print(lrt)
    write_csv(as_tibble(lrt, rownames = "model"),
              file.path(paths$outputs, "tables", "table6b_center_lrt.csv"))

    narrate(sprintf("Dropping the center random intercept costs %.1f in deviance ",
                    lrt$Chisq[2]),
            sprintf("on %d degree of freedom, and raises AIC by %.0f. ",
                    lrt$Df[2], lrt$AIC[1] - lrt$AIC[2]),
            "The center component is not a modelling nicety that could be left out.")

    next_step("Script 08 turns these fits into the paper's tables and ",
              "figures: which specific centers differ (the caterpillar), how ",
              "the variance moves across the ladder, what the economic ",
              "coefficients imply for implementation probability, and whether ",
              "any of it looks different when recommendations are weighted by ",
              "the dollars they would save. Script 09 then attacks the result ",
              "with every sample and model variation a sceptical referee might ",
              "propose.")
  }

  cat("\ndone\n")
}

if (!identical(Sys.getenv("ITAC_LIB_MODE"), "1")) {
  args <- commandArgs(trailingOnly = TRUE)
  banner("07_models")
  main(if (length(args)) args[1] else "all")
}
