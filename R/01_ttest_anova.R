#Recipe 1: Unpaired t-test and one-way ANOVA
#Project: Prism-to-R:Preclinical Stats Recipes
#Data: built-in R datasets (no files to download)
#Load packages----
library(tidyverse)
library(rstatix)
library(ggpubr)
library(datarium)
# Data----
# PlantGrowth (base R): dried plant weight (g), ctrl vs trt1 vs trt2, n = 10/group
# Analogy: Vehicle vs Drug A vs Drug B
data("PlantGrowth")
head(PlantGrowth)
str(PlantGrowth)
PlantGrowth |> count(group)
# Descriptive Statistics----
PlantGrowth |> 
  group_by(group) |>
  get_summary_stats(weight,type="mean_se")
# Unpaired t-test: ctrl vs trt1----
pg_t <- PlantGrowth |> 
  filter(group %in% c("ctrl", "trt1")) |> 
  droplevels()
res_t <- pg_t |> 
  t_test(weight~group, var.equal = TRUE, detailed = TRUE)
res_t |> 
  select(estimate, statistic, df, p, conf.low, conf.high, method)

# Common mistake: R's default is Welch's t-test, Prism's default is Student's
pg_t |> 
  t_test(weight ~ group, detailed = TRUE) |>
  select(statistic, df, p, method)

# One-way ANOVA: ctrl vs trt1 vs trt2----
res_aov <- PlantGrowth |>
  anova_test(weight ~ group, detailed = TRUE)
res_aov

# Post-hoc: Tukey (all pairwise comparisons; Prism's default)
res_tukey <- PlantGrowth |>
  tukey_hsd(weight ~ group)
res_tukey
 
# Figures----
res_tukey <- res_tukey |>
  add_xy_position(x = "group")
  
fig1 <- ggbarplot(PlantGrowth, x = "group", y = "weight",
                  add = c("jitter", "mean_se"),
                  fill = "grey85",
                  xlab = "", ylab = "Dried weight (g)") +
  stat_pvalue_manual(res_tukey, label = "p.adj.signif",
                     hide.ns = TRUE, label.size = 6) +
  scale_x_discrete(labels = c("Control", "Treatment 1", "Treatment 2"))

fig1

ggsave("figures/01_oneway_anova.png", fig1,
       width = 4, height = 4, dpi = 300)

