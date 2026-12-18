library(ggplot2)
library(dplyr)

save_dir <- "."
dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)

alpha <- 0.05
Z_CRIT <- qnorm(1-alpha/2)

# function that returns whether the HI rule rejects H0: p=p0
# for a given vector of counts k, sample size n, and null value p0
rejects_HI <- function(k, n, p0, z = Z_CRIT) {
  phat <- k/n
  se <- sqrt(p0*(1-p0)/n)
  
  abs(phat-p0)>z*se
}

# function that returns whether the Wald rule rejects H0: p=p0
# for a given vector of counts k, sample size n, and null value p0
rejects_Wald <- function(k, n, p0, z = Z_CRIT) {
  phat <- k/n
  
  out <- rep(FALSE, length(phat))
  boundary <- (phat == 0) | (phat == 1)
  
  # at phat = 0 or phat = 1, the Wald standard error is zero, so the
  # interval collapses to a single point; reject whenever p0 differs from that point
  out[boundary] <- p0 != phat[boundary]
  
  if (any(!boundary)) {
    se <- sqrt(phat[!boundary]*(1-phat[!boundary])/n)
    out[!boundary] <- abs(phat[!boundary]-p0) > z*se
  }
  
  out
}

# function that computes the exact probability, under H0: p=p0,
# that the HI and Wald rules disagree
disagreement_prob <- function(n, p0, z = Z_CRIT) {
  k <- 0:n
  
  hi_rejects <- rejects_HI(k, n, p0, z)
  wald_rejects <- rejects_Wald(k, n, p0, z)
  
  disagreement <- hi_rejects != wald_rejects
  
  # since X ~ Binomial(n, p0) under H0, the disagreement probability is
  # sum_{k=0}^n1_{HI and Wald disagree at k}P_{p0}(X = k)
  probabilities <- dbinom(k, size = n, prob = p0)
  
  sum(probabilities[disagreement])
}

# function that computes a centered rolling mean of a numeric vector,
# used here only to smooth the disagreement probabilities for visual clarity,
# since the exact probabilities oscillate a lot due to the shifting of the grid k/n
rolling_mean <- function(values, window) {
  values <- as.numeric(values)
  pad <- floor(window/2)
  out <- numeric(length(values))
  
  for (i in seq_along(values)) {
    lo <- max(1, i-pad)
    hi <- min(length(values), i+pad)
    out[i] <- mean(values[lo:hi])
  }
  
  out
}

# plot raw probabilities alone and alongside the original rolling mean
plot_disagreement_probabilities <- function(
    n_min = 20,
    n_max = 1000,
    p0_values = c(0.05, 0.10, 0.20, 0.30, 0.50),
    rolling_window = 31
) {
  stopifnot(rolling_window >= 1, rolling_window %% 2 == 1)
  n_grid <- n_min:n_max
  colors <- c(
    "p0 = 0.05" = "#d62728",
    "p0 = 0.10" = "#31688e",
    "p0 = 0.20" = "#35b779",
    "p0 = 0.30" = "#440154",
    "p0 = 0.50" = "#e6550d"
  )
  raw_data <- bind_rows(lapply(p0_values, function(p0) {
    probs <- sapply(n_grid, function(n) disagreement_prob(n, p0, Z_CRIT))
    data.frame(n = n_grid, p0 = p0,
               p0_label = sprintf("p0 = %.2f", p0),
               disagreement_prob = probs)
  }))
  raw_data$p0_label <- factor(raw_data$p0_label, levels = names(colors))
  smooth_data <- bind_rows(lapply(p0_values, function(p0) {
    dat <- raw_data[raw_data$p0 == p0, ]
    dat$disagreement_prob <- rolling_mean(dat$disagreement_prob, rolling_window)
    dat
  }))
  panel_names <- c("Raw probabilities", paste0(rolling_window, "-point rolling mean"))
  raw_data$panel <- factor(panel_names[1], levels = panel_names)
  smooth_data$panel <- factor(panel_names[2], levels = panel_names)
  plot_data <- bind_rows(raw_data, smooth_data)

  # logarithmic n-axis and linear probability axis
  base <- ggplot(mapping = aes(x = n, y = disagreement_prob, color = p0_label)) +
    scale_color_manual(values = colors, name = NULL,
      labels = function(x) parse(text = sub("p0 = ", "p[0] == ", x))) +
    scale_x_log10(breaks = c(20, 50, 100, 200, 500, 1000)) +
    scale_y_continuous(limits = c(0, max(raw_data$disagreement_prob) * 1.03)) +
    labs(x = expression(n), y = "Disagreement probability / rolling mean") +
    theme_bw(base_size = 12) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())

  raw_plot <- base +
    geom_point(data = raw_data, size = 0.55, alpha = 0.7) +
    labs(y = "Disagreement probability",
         title = expression(paste("Disagreement probability under ", H[0])))
  side_by_side <- base +
    geom_point(data = raw_data, size = 0.55, alpha = 0.7) +
    geom_line(data = smooth_data, linewidth = 0.8, alpha = 0.95) +
    facet_wrap(~panel, nrow = 1) +
    labs(title = expression(paste("Disagreement probability under ", H[0])))

  ggsave(file.path(save_dir, "disagreement_raw_R.pdf"), raw_plot,
         width = 7, height = 5, device = cairo_pdf)
  ggsave(file.path(save_dir, "disagreement_raw_and_mean_R.pdf"), side_by_side,
         width = 12, height = 5, device = cairo_pdf)
  ggsave(file.path(save_dir, "disagreement_raw_and_mean_R.png"), side_by_side,
         width = 12, height = 5, dpi = 300)
  print(side_by_side)
  invisible(plot_data)
}

plot_disagreement_probabilities()