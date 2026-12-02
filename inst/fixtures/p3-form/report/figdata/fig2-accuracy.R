# fig2-accuracy.R: draws figures/fig2-accuracy.png and .pdf from figdata/fig2-accuracy.csv
suppressPackageStartupMessages(library(ggplot2))
here <- function(...) file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(), value = TRUE))), ...)
d <- read.csv(here("fig2-accuracy.csv"))
d$method <- factor(d$method, c("pearson", "polychoric"), c("Pearson PA", "Polychoric PA"))
g <- ggplot(d, aes(factor(n), accuracy, shape = method, linetype = method, group = method)) +
  geom_line(position = position_dodge(0.3)) +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.3), size = 0.4) +
  scale_y_continuous(limits = c(0.5, 1), name = "Correct retention (2 factors)") +
  scale_x_discrete(name = "Sample size (4-point skewed items)") +
  theme_classic(base_size = 10) + theme(legend.position = "top", legend.title = element_blank())
out <- file.path(here(), "..", "..", "figures", "fig2-accuracy")
ggsave(paste0(out, ".png"), g, width = 3.5, height = 2.8, dpi = 600)
ggsave(paste0(out, ".pdf"), g, width = 3.5, height = 2.8)
