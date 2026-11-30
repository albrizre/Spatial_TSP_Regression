# 06. Produce the four figures from the revised manuscript.
# Run scripts 02 and 05 first. No models are fitted in this script.
library(ggplot2)
library(ggrepel)
dir.create("figures", showWarnings = FALSE)

sim <- readRDS("results/simulation.rds")$data
dat <- readRDS("results/tsplib.rds")$data
tab_sim <- readRDS("results/simulation.rds")$cv
tab_tsplib <- readRDS("results/tsplib.rds")$cv

pal <- c(Clustered = "#66c2a5", Random = "#fc8d62", Regular = "#8da0cb")
base <- theme_bw() + theme(text = element_text(size = 20))

# Figure 1: Clark-Evans statistic in the three simulated pattern classes.
p1 <- ggplot(sim, aes(x = type, y = R, fill = type)) +
  geom_boxplot(outlier.shape = NA) +
  geom_point(size = 1.5, position = position_jitter(width = 0.2, height = 0, seed = 2026)) +
  geom_hline(yintercept = 1, lty = "dashed", col = "gray40") +
  scale_fill_manual(values = pal) +
  labs(x = "Pattern type", y = "Clark-Evans statistic (CE)") +
  base + theme(legend.position = "none")
ggsave("figures/CE_distribution.pdf", p1, width = 9, height = 6)

# Figure 2: variation in log(SD) and log(optimal tour length).
p2 <- ggplot(sim, aes(x = log(sd), y = log(opt), col = type)) +
  geom_point(size = 2) +
  scale_color_manual(values = pal, name = "Pattern type") +
  labs(y = bquote(log(italic(L)^"*")), x = expression(log(italic(SD)))) +
  base + theme(legend.position = "bottom")
ggsave("figures/Covariate_response_values.pdf", p2, width = 9, height = 6.5)

# Figure 3: classification of the 77 TSPLIB instances.
# show.legend=FALSE prevents label glyphs from appearing in the legend.
p3 <- ggplot(dat, aes(x = n, y = R, col = type)) +
  scale_x_log10() +
  geom_hline(yintercept = 1, lty = "dashed", col = "gray40") +
  geom_point() +
  scale_color_manual(values = pal, name = "Pattern type") +
  labs(x = "Number of nodes", y = "Clark-Evans statistic") +
  base + theme(legend.position = "bottom") +
  geom_label_repel(aes(label = key), size = 3,
                   box.padding = 0.35, point.padding = 0.5,
                   segment.color = "grey50", max.overlaps = 20,
                   show.legend = FALSE, seed = 2026)
ggsave("figures/TSPLib_revised.pdf", p3, width = 11, height = 8)

# Figure 4: out-of-sample MAPE for comparable models in both studies.
# The fitted models use different names in the two analyses.
labels_sim <- c(SD = "Model 1", SD_CE = "Model 2",
                SD_class = "Model 1, class-specific",
                SD_classXCE = "Model 2, class-specific",
                n_only = "Scale only", n_logCE = "Model 3")
labels_tsplib <- c(SD = "Model 1", SD_CE = "Model 2",
                   SD_class = "Model 1, class-specific",
                   SD_classXCE = "Model 2, class-specific",
                   BHH = "Scale only", BHH_logCE = "Model 3")

select_models <- function(tab, labels, dataset) {
  keep <- tab$model %in% names(labels)
  x <- tab[keep, c("model", "type", "MAPE")]
  x$model <- unname(labels[x$model])
  data.frame(dataset = dataset, x)
}
oos <- rbind(select_models(tab_sim, labels_sim, "Simulated"),
             select_models(tab_tsplib, labels_tsplib, "TSPLIB"))
oos$model <- factor(oos$model, levels = c(
  "Model 1", "Model 2", "Model 1, class-specific",
  "Model 2, class-specific", "Scale only", "Model 3"))
oos$dataset <- factor(oos$dataset, levels = c("Simulated", "TSPLIB"))
oos$type <- factor(oos$type, levels = c("Clustered", "Random", "Regular", "Overall"))
write.csv(oos, "results/oos_mape_summary.csv", row.names = FALSE)

p4 <- ggplot(oos, aes(x = model, y = MAPE, fill = type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  facet_wrap(~ dataset, ncol = 1) +
  scale_fill_manual(values = c(pal, Overall = "gray60"), name = "Pattern type") +
  labs(x = NULL, y = "Out-of-sample MAPE (%)") +
  theme_bw(base_size = 18) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 20, hjust = 1))
ggsave("figures/Figure_oos_MAPE_summary_revised.pdf", p4, width = 10, height = 8)
