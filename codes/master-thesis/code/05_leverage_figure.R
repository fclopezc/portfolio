# Figure: effect of leverage on R&D intensity, by method.
# Uses only the tables in results/, so it runs without the Compustat data.
# Working directory: the "master-thesis" folder.

library(ggplot2)

path <- "results/02_individual_effects/"

# Read one estimate and its standard error from a results table
get_row <- function(file, row, learner, method) {
  tab <- read.csv(paste0(path, file, ".csv"), row.names = 1)
  data.frame(learner = learner, method = method,
             estimate = tab[row, 1], se = tab[row, 2])
}

theo <- "LASSO, theoretical penalty"
cv   <- "LASSO, cross-validated penalty"
xgb  <- "XGBoost, 300 trees"

df <- rbind(
  get_row("lasso_dml", "Leverage_Theo", theo, "DML"),
  get_row("lasso_cre", "Leverage_Theo", theo, "CRE"),
  get_row("lasso_fd", "Leverage_Theo", theo, "FD"),
  get_row("lasso_nlo_theoretical", "Leverage_Theo", theo, "NLO"),
  get_row("lasso_dml", "Leverage", cv, "DML"),
  get_row("lasso_cre", "Leverage_CV", cv, "CRE"),
  get_row("lasso_fd", "Leverage_CV", cv, "FD"),
  get_row("lasso_nlo_cv", "Leverage_CV", cv, "NLO"),
  get_row("xgb_dml", "Leverage_300", xgb, "DML"),
  get_row("xgb_cre", "Leverage_300", xgb, "CRE"),
  get_row("xgb_fd", "Leverage_300", xgb, "FD"),
  get_row("xgb_nlo_300", "Leverage_CV_300", xgb, "NLO")
)
stopifnot(!anyNA(df))

df$low  <- df$estimate - 1.96 * df$se
df$high <- df$estimate + 1.96 * df$se
df$significant <- ifelse(df$low > 0 | df$high < 0, "Significant at 5%", "Not significant")
df$learner <- factor(df$learner, levels = c(theo, xgb, cv))
df$method  <- factor(df$method, levels = c("NLO", "FD", "CRE", "DML"))
print(df)

p <- ggplot(df, aes(estimate, method)) +
  geom_vline(xintercept = 0, colour = "#666666", linewidth = 0.5) +
  geom_segment(aes(x = low, xend = high, yend = method), colour = "#257de0", linewidth = 0.9) +
  geom_point(aes(fill = significant), shape = 21, colour = "#257de0", size = 3.4, stroke = 1.1) +
  facet_wrap(~learner, ncol = 1) +
  scale_fill_manual(values = c("Significant at 5%" = "#257de0", "Not significant" = "#ffffff"),
                    breaks = c("Significant at 5%", "Not significant"), name = NULL) +
  scale_x_continuous(breaks = seq(-0.04, 0.06, 0.02),
                     labels = function(x) sprintf("%.2f", x)) +
  labs(title = "Higher leverage goes with slightly lower R&D intensity",
       subtitle = "Except with a cross-validated LASSO, where the effect is not distinguishable from zero",
       x = "Estimated effect of leverage on R&D intensity (point and 95% confidence interval)",
       y = NULL,
       caption = paste("331 firms, 1985-2019. DML: standard Double Machine Learning. CRE: correlated random effects.",
                       "FD: first differences. NLO: neighbours-leave-out.", sep = "\n")) +
  theme_minimal(base_size = 12) +
  theme(text = element_text(colour = "#191919"),
        plot.title = element_text(face = "bold", size = 15),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.subtitle = element_text(colour = "#666666"),
        plot.caption = element_text(colour = "#666666", hjust = 0),
        axis.title.x = element_text(colour = "#666666", margin = margin(t = 8)),
        axis.text = element_text(colour = "#666666"),
        strip.text = element_text(face = "bold", hjust = 0, size = 11.5),
        panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "#e7e7e7", linewidth = 0.4),
        panel.spacing.y = unit(10, "pt"),
        legend.position = "top", legend.justification = "left",
        plot.background = element_rect(fill = "#ffffff", colour = NA),
        plot.margin = margin(14, 18, 12, 14))

ggsave("results/leverage_effect.png", p, width = 8.4, height = 6.8, dpi = 160)
