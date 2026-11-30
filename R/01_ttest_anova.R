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
 
