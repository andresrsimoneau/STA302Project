# Run from the STA302Project R project.
source("STA302File1.R")

# Check the analysis sample and build the transformations used in Part 2.
analysis_data <- as.data.frame(analysis_data)
stopifnot(
  nrow(analysis_data) == 2048L,
  !anyDuplicated(analysis_data$yy1),
  all(analysis_data$term_coverage_2025 > 0),
  all(analysis_data$norminc >= 0),
  all(analysis_data$debt_100k >= 0),
  all(analysis_data$assets_100k >= 0)
)
rownames(analysis_data) <- analysis_data$yy1

# Both income transformations are centered at $100,000. The $1 asset
# offset is expressed in units of $100,000.
analysis_data <- transform(
  analysis_data,
  log_coverage = log(term_coverage_2025),
  log_income_c = log((norminc + 1000) / 101000),
  cube_income_c = (norminc / 100000)^(1 / 3) - 1,
  sqrt_debt = sqrt(debt_100k),
  log_assets = log(assets_100k + 1 / 100000)
)

# Part 1 baseline, used by preliminary-plots.R.
model <- lm(
  term_coverage_2025 ~ normal_income_c * children + debt_100k +
    partnered + age_c + assets_100k + education + employment + homeowner,
  data = analysis_data,
  na.action = na.fail
)

# Primary model and cube-root income sensitivity.
final_model <- lm(
  log_coverage ~ log_income_c * children + sqrt_debt + log_assets +
    age_c + I(age_c^2) + partnered + education + employment + homeowner,
  data = analysis_data,
  na.action = na.fail
)
sensitivity_model <- update(
  final_model, . ~ . - log_income_c * children + cube_income_c * children
)
stopifnot(
  identical(rownames(model.frame(final_model)), rownames(model.frame(sensitivity_model))),
  final_model$rank == 12L,
  sensitivity_model$rank == 12L
)
transformed_model <- final_model

# Estimate the coverage multipliers and ordinary model-based intervals
# for the $50,000 and $100,000 usual-income comparisons.
coverage_ratios <- function(fit) {
  # Other predictors enter additively and cancel when held fixed.
  profiles <- analysis_data[rep(1, 4), , drop = FALSE]
  income <- rep(c(50000, 100000), each = 2)
  profiles$log_income_c <- log((income + 1000) / 101000)
  profiles$cube_income_c <- (income / 100000)^(1 / 3) - 1
  profiles$children <- factor(rep(c("No", "Yes"), 2), levels = c("No", "Yes"))
  design <- model.matrix(
    delete.response(terms(fit)), profiles, contrasts.arg = fit$contrasts
  )

  income_no_children <- design[3, ] - design[1, ]
  income_listed_children <- design[4, ] - design[2, ]
  contrasts <- rbind(
    "Income 100k / 50k, no children" = income_no_children,
    "Income 100k / 50k, listed children" = income_listed_children,
    "Children / none at 50k" = design[2, ] - design[1, ],
    "Children / none at 100k" = design[4, ] - design[3, ],
    "Ratio of income ratios" = income_listed_children - income_no_children
  )

  estimate <- drop(contrasts %*% coef(fit))
  se <- sqrt(diag(contrasts %*% vcov(fit) %*% t(contrasts)))
  margin <- qt(.975, df.residual(fit)) * se
  data.frame(
    ratio = exp(estimate),
    lower = exp(estimate - margin),
    upper = exp(estimate + margin)
  )
}

# Run compare_candidates() for the model comparison shown on the poster.
# AIC/BIC differences use full-sample fits. Prediction errors come from
# refits on the same 80% training set and are measured on the log scale.
# All families informed model development, so this is internal validation.
compare_candidates <- function() {
  ordered_families <- analysis_data[order(analysis_data$yy1), ]
  set.seed(302)
  train_rows <- sample.int(nrow(ordered_families), floor(0.8 * nrow(ordered_families)))
  train_data <- ordered_families[train_rows, ]
  test_data <- ordered_families[-train_rows, ]
  stopifnot(
    nrow(train_data) == 1638L,
    nrow(test_data) == 410L,
    !any(train_data$yy1 %in% test_data$yy1)
  )

  candidates <- list(
    "Shifted log, all controls" = final_model,
    "Shifted log, omit homeownership" = update(final_model, . ~ . - homeowner),
    "Cube root, all controls" = sensitivity_model
  )
  full_sample_ids <- rownames(model.frame(final_model))

  do.call(rbind, lapply(names(candidates), function(candidate) {
    full_fit <- candidates[[candidate]]
    stopifnot(identical(rownames(model.frame(full_fit)), full_sample_ids))
    training_fit <- update(full_fit, data = train_data)
    test_errors <- test_data$log_coverage - predict(training_fit, newdata = test_data)
    training_contrast <- coverage_ratios(training_fit)["Ratio of income ratios", ]

    data.frame(
      Candidate = candidate,
      delta_AIC = AIC(full_fit) - AIC(final_model),
      delta_BIC = BIC(full_fit) - BIC(final_model),
      test_RMSE = sqrt(mean(test_errors^2)),
      test_MAE = mean(abs(test_errors)),
      training_AIC = AIC(training_fit),
      training_BIC = BIC(training_fit),
      training_ratio = training_contrast$ratio,
      training_lower = training_contrast$lower,
      training_upper = training_contrast$upper
    )
  }))
}

print(coverage_ratios(final_model))

# Inspect these objects for coefficient tests, R-squared and a
# design-column collinearity screen in the final model.
final_model_summary <- summary(final_model)
X <- model.matrix(final_model)[, -1, drop = FALSE]
final_design_vif <- diag(solve(cor(X)))
