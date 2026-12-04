# From the RStudio project, source this file and call export_poster().
# The default output directory is results/poster.
source("statistical modeling.R")

poster_sample_plot <- function(data) {
  dollars <- function(x) paste0("$", format(round(x), big.mark = ",", trim = TRUE))
  counts <- table(data$children)
  panel_label <- function(name, values) {
    sprintf("%s\nMedian %s  |  Max %s", name, dollars(median(values)), dollars(max(values)))
  }
  labels <- c(panel_label("Usual annual family income", data$norminc),
              panel_label("Total term-life coverage", data$term_coverage_2025))
  amounts <- data.frame(
    value = c(data$norminc, data$term_coverage_2025),
    variable = factor(rep(labels, each = nrow(data)), levels = labels)
  )
  # Equal widths in log10(1 + amount / 1000) preserve zeros and show the upper tail.
  amounts$position <- log10(1 + amounts$value / 1000)
  ticks <- c(0, 1e4, 1e5, 1e6, 1e7, 1e8)
  ggplot(amounts, aes(position)) +
    geom_histogram(binwidth = 0.22, boundary = 0, fill = "#216F88", color = "#164456",
                   linewidth = 0.16) +
    facet_wrap(vars(variable), ncol = 1) +
    scale_x_continuous(breaks = log10(1 + ticks / 1000),
                       labels = c("$0", "$10k", "$100k", "$1M", "$10M", "$100M")) +
    labs(title = "Figure 1. Income and coverage have long right tails",
         subtitle = sprintf("%s families listed children and %s listed none",
                            format(counts["Yes"], big.mark = ","),
                            format(counts["No"], big.mark = ",")),
         x = "2025 US dollars (log-compressed scale)", y = "Families per bin",
         caption = "Unweighted counts from the first imputed dataset. Both panels show the full range.\nSource: 2022 Survey of Consumer Finances (2,048 term-insured families).")
}

poster_interval_plot <- function(estimates, row_labels, reference, breaks, limits, axis_labels) {
  estimates$group <- factor(row_labels, levels = rev(row_labels))
  ggplot(estimates, aes(ratio, group)) +
    geom_vline(xintercept = reference, linetype = "dashed", color = "#687680") +
    geom_segment(aes(x = lower, xend = upper, yend = group), color = "#216F88",
                 linewidth = 1.35) +
    geom_point(shape = 21, size = 4, color = "#164456", fill = "#216F88") +
    geom_text(aes(x = limits[2], label = label), hjust = 1, size = 5, color = "#213342") +
    scale_x_continuous(limits = limits, breaks = breaks, labels = axis_labels,
                       expand = expansion(mult = c(0.025, 0.01))) +
    scale_y_discrete(expand = expansion(add = 0.55)) +
    labs(y = NULL) +
    theme(panel.grid.major.y = element_blank())
}

poster_results_plot <- function(fit) {
  result <- coverage_ratios(fit)[c(1, 2, 5), ]
  result <- 100 * (result - 1)
  result$label <- sprintf("%+.1f%% (%+.1f%% to %+.1f%%)", result$ratio, result$lower, result$upper)
  poster_interval_plot(result,
    c("No children listed", "Children listed", "Interaction\n(relative difference)"),
    reference = 0, breaks = seq(-10, 50, 10), limits = c(-10, 98),
    axis_labels = function(x) paste0(x, "%")) +
    labs(title = "Figure 3. Adjusted coverage was about 42% higher in both groups",
         subtitle = paste("Final model (shifted-log income)",
                          "Geometric mean term coverage at $100,000 versus $50,000 usual income (2025 USD)",
                          sep = "\n"),
         x = "Estimated difference (%)",
         caption = paste("Model-based 95% confidence intervals. The interaction gives the percent difference in multipliers",
                         "for families listing children versus none. Its interval includes zero.",
                         "Source: 2022 Survey of Consumer Finances (2,048 term-insured families).", sep = "\n"))
}

poster_sensitivity_plot <- function(primary, alternative, data) {
  cutoff <- quantile(data$norminc, 0.99)
  below_tail <- data[data$norminc <= cutoff, ]
  fits <- list(primary, alternative, update(primary, data = below_tail),
               update(alternative, data = below_tail))
  result <- do.call(rbind, lapply(fits, function(fit) coverage_ratios(fit)[5, ]))
  result$label <- sprintf("%.3f (%.3f to %.3f)", result$ratio, result$lower, result$upper)
  poster_interval_plot(result, c("Shifted-log income\nAll families (final model)",
                                 "Cube-root income\nAll families",
                                 "Shifted-log income\nTop 1% excluded",
                                 "Cube-root income\nTop 1% excluded"),
    reference = 1, breaks = seq(0.92, 1.06, 0.02), limits = c(0.92, 1.15),
    axis_labels = function(x) sprintf("%.2f", x)) +
    labs(title = "Figure 4. The interaction was similar across sensitivity checks",
         subtitle = paste("Adjusted comparison of $100,000 versus $50,000 usual income (2025 USD)",
                          "Coverage multiplier for families listing children divided by that for families listing none",
                          sep = "\n"),
         x = "Ratio of coverage multipliers",
         caption = sprintf(paste("Model-based 95%% confidence intervals all include 1, the value for equal multipliers.",
                                 "The reduced sample excludes the %d highest-income families out of %s.",
                                 "Source: 2022 Survey of Consumer Finances.", sep = "\n"),
                           nrow(data) - nrow(below_tail), format(nrow(data), big.mark = ",")))
}

# Poster exports. Run from the R project with ggplot2 installed.
export_poster <- function(directory = file.path("results", "poster"), background = "#F6F1E7") {
  library(ggplot2)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  poster_theme <- theme_minimal(base_size = 16, base_family = "sans") +
    theme(text = element_text(color = "#213342"),
          plot.title = element_text(face = "bold", size = 19),
          plot.subtitle = element_text(size = 14, margin = margin(b = 8)),
          plot.caption = element_text(hjust = 0, size = 12, color = "#334954",
                                      margin = margin(t = 8)),
          plot.caption.position = "plot",
          plot.title.position = "plot",
          plot.margin = margin(10, 18, 10, 12),
          plot.background = element_rect(fill = background, color = NA),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#CFC7B8", linewidth = 0.38),
          panel.spacing = grid::unit(14, "pt"),
          strip.text = element_text(face = "bold", color = "#213342"),
          axis.text = element_text(color = "#213342"),
          axis.title.x = element_text(margin = margin(t = 8)),
          axis.title.y = element_text(margin = margin(r = 8)))
  display_diagnostics <- function(fit, label) {
    data.frame(
      percentile = (rank(fitted(fit)) - 0.5) / nobs(fit) * 100,
      spread = sqrt(abs(rstandard(fit))),
      panel = label
    )
  }
  labels <- c("A. Preliminary model\nDollar coverage",
              "B. Final model (shifted-log income)\nLog coverage")
  data <- rbind(display_diagnostics(model, labels[1]),
                display_diagnostics(final_model, labels[2]))
  data$panel <- factor(data$panel, levels = labels)
  smooth <- do.call(rbind, lapply(split(data, data$panel), function(d) {
    trend <- lowess(d$percentile, d$spread, f = 2/3, iter = 3)
    data.frame(percentile = trend$x, spread = trend$y, panel = d$panel[1])
  }))
  spread_plot <- ggplot(data, aes(percentile, spread)) +
    geom_point(size = 0.85, alpha = 0.28, color = "#345466") +
    geom_line(data = smooth, linewidth = 1.25, color = "#A14725") +
    facet_wrap(vars(panel), ncol = 2) +
    scale_x_continuous(breaks = seq(0, 100, by = 25), limits = c(0, 100)) +
    scale_y_continuous(breaks = seq(0, 4), expand = expansion(mult = c(0.01, 0.08))) +
    labs(title = "Figure 2. Residual spread became more even after refitting",
         x = "Fitted-value percentile within each model",
         y = expression(sqrt("|Standardized residual|")),
         caption = paste("Each dot represents one family. The orange curve summarizes residual spread.",
                         "The refit changed both the coverage scale and predictor forms.",
                         "Source: 2022 Survey of Consumer Finances (2,048 term-insured families).", sep = "\n")) +
    poster_theme
  ratios <- coverage_ratios(final_model)
  group <- ratios[1:2, ]
  group$label <- factor(c("No children listed", "Children listed"),
                        levels = c("Children listed", "No children listed"))
  group$estimate <- sprintf("%.3f (%.3f–%.3f)", group$ratio, group$lower, group$upper)
  group_plot <- ggplot(group, aes(y = label)) +
    geom_vline(xintercept = 1, linetype = 2, color = "#71828A") +
    geom_segment(aes(x = lower, xend = upper, yend = label), linewidth = 1.6,
                 color = "#356978") +
    geom_point(aes(x = ratio), size = 4, color = "#163643") +
    geom_text(aes(x = 1.54, label = estimate), hjust = 0, size = 5) +
    scale_x_continuous(limits = c(.98, 1.86), breaks = seq(1, 1.5, .1)) +
    labs(title = "Figure 3. Adjusted coverage was about 42% higher in both groups",
         subtitle = "Final model (shifted-log income)\nGeometric mean term coverage at $100,000 versus $50,000 usual income (2025 USD)",
         x = "Coverage multiplier (1 = equal coverage at both incomes)", y = NULL,
         caption = sprintf(paste0("Dots and lines show estimates and model-based 95%% intervals. Listed children / none: %.3f (%.3f–%.3f).\n",
                                  "Unweighted, first implicate, 2,048 term-insured families. Source: 2022 Survey of Consumer Finances."),
                           ratios$ratio[5], ratios$lower[5], ratios$upper[5])) +
    poster_theme + theme(panel.grid.major.y = element_blank())
  sample_plot <- poster_sample_plot(analysis_data) + poster_theme +
    theme(strip.text = element_text(hjust = 0))
  results_plot <- poster_results_plot(final_model) + poster_theme +
    theme(panel.grid.major.y = element_blank())
  sensitivity_plot <- poster_sensitivity_plot(final_model, sensitivity_model, analysis_data) +
    poster_theme + theme(panel.grid.major.y = element_blank())
  plots <- list("STA302-Data-Distributions" = sample_plot,
                "STA302-Methods-Residual-Spread" = spread_plot,
                "STA302-Results-Income-and-Interaction" = results_plot,
                "STA302-Results-Sensitivity" = sensitivity_plot)
  heights <- c(5.65, 4.85, 4.85, 5.35)
  for (i in seq_along(plots)) {
    ggsave(file.path(directory, paste0(names(plots)[i], ".png")), plots[[i]],
           width = 9, height = heights[i], dpi = 400, bg = background)
  }
  # Keep the two-row alternative available under its existing export name.
  ggsave(file.path(directory, "Figure-2-Income-Comparison.png"), group_plot,
         width = 9, height = 4.85, dpi = 400, bg = background)
  comparison <- compare_candidates()[, c("Candidate", "delta_AIC", "delta_BIC", "test_RMSE")]
  write.table(comparison, file.path(directory, "Table-1-Candidates.tsv"),
              sep = "\t", row.names = FALSE, quote = FALSE)

  # ggsave writes the files without displaying them in RStudio's Plots pane.
  if (interactive()) {
    for (figure in plots) print(figure)
  }
  invisible(comparison)
}
