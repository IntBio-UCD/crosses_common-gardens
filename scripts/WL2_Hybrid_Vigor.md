---
title: "WL2_Hybrid_Vigor"
author: "Brandie QC"
date: "2026-12-18"
output: 
  html_document: 
    keep_md: true
---



# Evidence for hybrid vigor?

-   Fitness of F1s higher than parents?

    -   If signs of heterosis in fitness, look at size and other traits too

-   Relationship between heterozygosity of F1s and fitness?

All crosses, even those without WL2

## Libraries


``` r
library(tidyverse)
```

```
## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
## ✔ dplyr     1.2.1     ✔ readr     2.2.0
## ✔ forcats   1.0.1     ✔ stringr   1.6.0
## ✔ ggplot2   4.0.2     ✔ tibble    3.3.1
## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
## ✔ purrr     1.2.2     
## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
## ✖ dplyr::filter() masks stats::filter()
## ✖ dplyr::lag()    masks stats::lag()
## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors
```

``` r
library(emmeans)
```

```
## Welcome to emmeans.
## Caution: You lose important information if you filter this package's results.
## See '? untidy'
```

``` r
library(lmerTest) #for adding random effects to models 
```

```
## Loading required package: lme4
## Loading required package: Matrix
## 
## Attaching package: 'Matrix'
## 
## The following objects are masked from 'package:tidyr':
## 
##     expand, pack, unpack
## 
## 
## Attaching package: 'lmerTest'
## 
## The following object is masked from 'package:lme4':
## 
##     lmer
## 
## The following object is masked from 'package:stats':
## 
##     step
```

``` r
cbPalette <- c("#999999", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")

sem <- function(x, na.rm=FALSE) {  #for calculating standard error
  sd(x,na.rm=na.rm)/sqrt(length(na.omit(x)))
} 
```

## Read in Fitness Data


``` r
total_fit_2024 <- read_csv("../output/WL2_Traits/WL2_2024_AllFitness.csv") %>% 
  mutate(num.fruit=if_else(is.na(num.fruit) | num.fruit==0, NA, num.fruit)) %>%  #make num fruit, per-capita rep output (no 0s)
  rename(FruitsY2=num.fruit)
```

```
## Rows: 807 Columns: 16
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: ","
## chr  (6): loc, bed, col, Pop.Type, pop, LifeHistory
## dbl (10): row, unique.ID, rep, Establishment, Y1Surv, WintSurv, SurvtoBud, n...
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```

``` r
total_fit_2025 <- read_csv("../output/WL2_Traits/WL2_2025_AllFitness.csv")  %>% 
  mutate(FruitsY1=if_else(is.na(FruitsY1) | FruitsY1==0, NA, FruitsY1),
         FruitsY2=if_else(is.na(FruitsY2) | FruitsY2==0, NA, FruitsY2),
         TotalFruit=if_else(is.na(TotalFruit) | TotalFruit==0, NA, TotalFruit)) #make num fruit, per-capita rep output (no 0s)
```

```
## Rows: 682 Columns: 21
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: ","
## chr  (9): block, bed, col, Pop.Type, pop.id, mf, dame_mf, sire_mf, LifeHistory
## dbl (12): row, Unique.ID, rep, FruitsY1, Establishment, Y1Surv, WintSurv, Su...
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```

## Read in Fst and other distances 


``` r
clim_dist_2024 <- read_csv("../output/Climate/WL2_2024_Clim_Dist.csv") %>% select(-conf.low, -conf.high)
```

```
## Rows: 20 Columns: 14
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: ","
## chr  (4): parent.pop, elevation.group, timeframe, Season
## dbl (10): elev_m, Lat, Long, Year, Gowers_Dist, conf.low, conf.high, WL2_Lat...
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```

``` r
clim_dist_2024_wide <- clim_dist_2024 %>% 
  pivot_wider(names_from = timeframe, values_from = Gowers_Dist, names_prefix = "GD_") %>% 
  rename(pop=parent.pop)

all_pops_fst <- read_delim("../input/WL2_2023_fst_matrix_Rishav.tsv") #From Rishav's WL2 2023 analysis 
```

```
## New names:
## Rows: 22 Columns: 23
## ── Column specification
## ──────────────────────────────────────────────────────── Delimiter: "\t" chr
## (1): ...1 dbl (22): BH, CC, CP2, CP3, DPR, FR, IH, LV1, LV3, LVTR1, SC, SQ1,
## SQ2, SQ3,...
## ℹ Use `spec()` to retrieve the full column specification for this data. ℹ
## Specify the column types or set `show_col_types = FALSE` to quiet this message.
## • `` -> `...1`
```

``` r
wl2_fst <- all_pops_fst %>% 
  select(pop=`...1`, FSTtoWL2=WL2) 

clim_dist_2025 <- read_csv("../output/Climate/WL2_2025_Clim_Dist.csv") %>% select(-conf.low, -conf.high)
```

```
## Rows: 20 Columns: 14
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: ","
## chr  (4): parent.pop, elevation.group, timeframe, Season
## dbl (10): elev_m, Lat, Long, Year, Gowers_Dist, conf.low, conf.high, WL2_Lat...
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```

``` r
clim_dist_2025_wide <- clim_dist_2025 %>% 
  pivot_wider(names_from = timeframe, values_from = Gowers_Dist, names_prefix = "GD_") %>% 
  rename(pop=parent.pop)

fst_clim_dist_2024 <- clim_dist_2024_wide %>% left_join(wl2_fst) #no info for WV
```

```
## Joining with `by = join_by(pop)`
```

``` r
fst_clim_dist_2025 <- clim_dist_2025_wide %>% left_join(wl2_fst)
```

```
## Joining with `by = join_by(pop)`
```

## Summaries


``` r
total_fit_2024_summary <- total_fit_2024 %>% 
  rename(TotalFruit=FruitsY2) %>% 
  filter(Pop.Type!="F2") %>% 
  group_by(Pop.Type, pop) %>% 
  summarise(n=n(), meanEst=mean(Establishment, na.rm=TRUE), 
            meanY1Surv=mean(Y1Surv, na.rm=TRUE), 
            meanWintSurv=mean(WintSurv, na.rm=TRUE), 
            meanSurvtoBud=mean(SurvtoBud, na.rm=TRUE), 
            meanTotalFruit=mean(TotalFruit, na.rm=TRUE), 
            meanProbFruit=mean(ProbFruit, na.rm=TRUE), 
            meanTotalFit=mean(TotalFitness, na.rm=TRUE),
            semEst=sem(Establishment, na.rm=TRUE), 
            semY1Surv=sem(Y1Surv, na.rm=TRUE), 
            semWintSurv=sem(WintSurv, na.rm=TRUE), 
            semSurvtoBud=sem(SurvtoBud, na.rm=TRUE), 
            semTotalFruit=sem(TotalFruit, na.rm=TRUE), 
            semProbFruit=sem(ProbFruit, na.rm=TRUE), 
            semTotalFit=sem(TotalFitness, na.rm=TRUE)) %>% 
  filter(n>2) %>% 
  select(-n)
```

```
## `summarise()` has regrouped the output.
## ℹ Summaries were computed grouped by Pop.Type and pop.
## ℹ Output is grouped by Pop.Type.
## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
## ℹ Use `summarise(.by = c(Pop.Type, pop))` for per-operation grouping
##   (`?dplyr::dplyr_by`) instead.
```

``` r
total_fit_2024_summary_parent1 <- total_fit_2024_summary %>% 
  filter(Pop.Type=="Parent") %>% 
  ungroup() %>% 
  select(-Pop.Type) %>% 
  rename_with(~ paste0(., "_Parent1"))
total_fit_2024_summary_parent2 <- total_fit_2024_summary %>% 
  filter(Pop.Type=="Parent") %>% 
  ungroup() %>% 
  select(-Pop.Type) %>% 
  rename_with(~ paste0(., "_Parent2"))

total_fit_2025_summary <- total_fit_2025 %>% 
  filter(Pop.Type!="F2") %>% 
  group_by(Pop.Type, pop.id) %>% 
  summarise(n=n(), meanEst=mean(Establishment, na.rm=TRUE), 
            meanY1Surv=mean(Y1Surv, na.rm=TRUE), 
            meanWintSurv=mean(WintSurv, na.rm=TRUE), 
            meanSurvtoBud=mean(SurvtoBud, na.rm=TRUE), 
            meanTotalFruit=mean(TotalFruit, na.rm=TRUE), 
            meanProbFruit=mean(ProbFruit, na.rm=TRUE), 
            meanTotalFit=mean(TotalFitness, na.rm=TRUE),
            semEst=sem(Establishment, na.rm=TRUE), 
            semY1Surv=sem(Y1Surv, na.rm=TRUE), 
            semWintSurv=sem(WintSurv, na.rm=TRUE), 
            semSurvtoBud=sem(SurvtoBud, na.rm=TRUE), 
            semTotalFruit=sem(TotalFruit, na.rm=TRUE), 
            semProbFruit=sem(ProbFruit, na.rm=TRUE), 
            semTotalFit=sem(TotalFitness, na.rm=TRUE)) %>% 
  filter(n>2) %>% 
  select(-n)
```

```
## `summarise()` has regrouped the output.
## ℹ Summaries were computed grouped by Pop.Type and pop.id.
## ℹ Output is grouped by Pop.Type.
## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
## ℹ Use `summarise(.by = c(Pop.Type, pop.id))` for per-operation grouping
##   (`?dplyr::dplyr_by`) instead.
```

``` r
total_fit_2025_summary_parent1 <- total_fit_2025_summary %>% 
  filter(Pop.Type=="Parent") %>% 
  ungroup() %>% 
  select(-Pop.Type) %>% 
  rename_with(~ paste0(., "_Parent1"))
total_fit_2025_summary_parent2 <- total_fit_2025_summary %>% 
  filter(Pop.Type=="Parent") %>% 
  ungroup() %>% 
  select(-Pop.Type) %>% 
  rename_with(~ paste0(., "_Parent2"))
```

## Calculate mid-parent values


``` r
total_fit_2024_midparent_calcs <- total_fit_2024_summary %>% 
  filter(Pop.Type=="F1") %>% 
  separate(pop, c("Pop1", NA, "Pop2"), remove = FALSE) %>% 
  left_join(total_fit_2024_summary_parent1, by=join_by(Pop1==pop_Parent1)) %>% 
  left_join(total_fit_2024_summary_parent2, by=join_by(Pop2==pop_Parent2)) %>% 
  mutate(mid_parent_Est=(meanEst_Parent1+meanEst_Parent2)/2,
         mid_parent_Y1Surv=(meanY1Surv_Parent1+meanY1Surv_Parent2)/2,
         mid_parent_WintSurv=(meanWintSurv_Parent1+meanWintSurv_Parent2)/2,
         mid_parent_SurvtoBud=(meanSurvtoBud_Parent1+meanSurvtoBud_Parent2)/2,
         mid_parent_TotalFruit=(meanTotalFruit_Parent1+meanTotalFruit_Parent2)/2,
         mid_parent_ProbFruit=(meanProbFruit_Parent1+meanProbFruit_Parent2)/2,
         mid_parent_TotalFit=(meanTotalFit_Parent1+meanTotalFit_Parent2)/2) %>% 
  #standard error of the mean of two independent groups (midparent value) = 0.5 * sqrt(VarA/nA + VarB/nB):
  mutate(mid_parent_SE_Est=(semEst_Parent1+semEst_Parent2)/2, 
         mid_parent_SE_Y1Surv=(semY1Surv_Parent1+semY1Surv_Parent2)/2,
         mid_parent_SE_WintSurv=(semWintSurv_Parent1+semWintSurv_Parent2)/2,
         mid_parent_SE_SurvtoBud=(semSurvtoBud_Parent1+semSurvtoBud_Parent2)/2,
         mid_parent_SE_TotalFruit=(semTotalFruit_Parent1+semTotalFruit_Parent2)/2,
         mid_parent_SE_ProbFruit=(semProbFruit_Parent1+semProbFruit_Parent2)/2,
         mid_parent_SE_TotalFit=(semTotalFit_Parent1+semTotalFit_Parent2)/2) %>% 
  mutate(dist_Est=(meanEst-mid_parent_Est),
         dist_Y1Surv=(meanY1Surv-mid_parent_Y1Surv),
         dist_WintSurv=(meanWintSurv-mid_parent_WintSurv),
         dist_SurvtoBud=(meanSurvtoBud-mid_parent_SurvtoBud),
         dist_TotalFruit=(meanTotalFruit-mid_parent_TotalFruit),
         dist_ProbFruit=(meanProbFruit-mid_parent_ProbFruit),
         dist_TotalFit=(meanTotalFit-mid_parent_TotalFit)) %>% 
  mutate(Year="2024")

total_fit_2025_midparent_calcs <- total_fit_2025_summary %>% 
  filter(Pop.Type=="F1") %>% 
  separate(pop.id, c("Pop1", NA, "Pop2"), remove = FALSE) %>% 
  left_join(total_fit_2025_summary_parent1, by=join_by(Pop1==pop.id_Parent1)) %>% 
  left_join(total_fit_2025_summary_parent2, by=join_by(Pop2==pop.id_Parent2)) %>% 
  mutate(mid_parent_Est=(meanEst_Parent1+meanEst_Parent2)/2,
         mid_parent_Y1Surv=(meanY1Surv_Parent1+meanY1Surv_Parent2)/2,
         mid_parent_WintSurv=(meanWintSurv_Parent1+meanWintSurv_Parent2)/2,
         mid_parent_SurvtoBud=(meanSurvtoBud_Parent1+meanSurvtoBud_Parent2)/2,
         mid_parent_TotalFruit=(meanTotalFruit_Parent1+meanTotalFruit_Parent2)/2,
         mid_parent_ProbFruit=(meanProbFruit_Parent1+meanProbFruit_Parent2)/2,
         mid_parent_TotalFit=(meanTotalFit_Parent1+meanTotalFit_Parent2)/2)  %>% 
  mutate(mid_parent_SE_Est=(semEst_Parent1+semEst_Parent2)/2,
         mid_parent_SE_Y1Surv=(semY1Surv_Parent1+semY1Surv_Parent2)/2,
         mid_parent_SE_WintSurv=(semWintSurv_Parent1+semWintSurv_Parent2)/2,
         mid_parent_SE_SurvtoBud=(semSurvtoBud_Parent1+semSurvtoBud_Parent2)/2,
         mid_parent_SE_TotalFruit=(semTotalFruit_Parent1+semTotalFruit_Parent2)/2,
         mid_parent_SE_ProbFruit=(semProbFruit_Parent1+semProbFruit_Parent2)/2,
         mid_parent_SE_TotalFit=(semTotalFit_Parent1+semTotalFit_Parent2)/2) %>% 
  mutate(dist_Est=(meanEst-mid_parent_Est),
         dist_Y1Surv=(meanY1Surv-mid_parent_Y1Surv),
         dist_WintSurv=(meanWintSurv-mid_parent_WintSurv),
         dist_SurvtoBud=(meanSurvtoBud-mid_parent_SurvtoBud),
         dist_TotalFruit=(meanTotalFruit-mid_parent_TotalFruit),
         dist_ProbFruit=(meanProbFruit-mid_parent_ProbFruit),
         dist_TotalFit=(meanTotalFit-mid_parent_TotalFit)) %>% 
  mutate(Year="2025")
```

### Merge with distances 

``` r
total_fit_2024_midparent_fstclim <- total_fit_2024_midparent_calcs %>% 
  select(-Year) %>% 
  filter(str_detect(pop, "WL2")) %>% 
  mutate(Other.Parent=if_else(Pop1=="WL2", Pop2, Pop1)) %>% 
  left_join(fst_clim_dist_2024, join_by(Other.Parent==pop)) %>% 
  select(Pop.Type:Pop2, Other.Parent, dist_Est:dist_TotalFit, elev_m:FSTtoWL2)

total_fit_2025_midparent_fstclim <- total_fit_2025_midparent_calcs %>% 
  select(-Year) %>% 
  filter(str_detect(pop.id, "WL2")) %>% 
  mutate(Other.Parent=if_else(Pop1=="WL2", Pop2, Pop1)) %>% 
  left_join(fst_clim_dist_2025, join_by(Other.Parent==pop)) %>% 
  select(Pop.Type:Pop2, Other.Parent, dist_Est:dist_TotalFit, elev_m:FSTtoWL2)
```

## Figures

### Establishment


``` r
total_fit_2024_midparent_calcs %>% 
  rename(pop.id=pop) %>% 
  bind_rows(total_fit_2025_midparent_calcs) %>% 
  ggplot(aes(x=pop.id, y=dist_Est, colour = Year)) +
  geom_point(size=6) +
  theme_classic() +
  scale_color_manual(values = cbPalette) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  labs(x="F1", y="Establishment \n Mid-Parent Distance") +
  theme(text=element_text(size=30), axis.text.x = element_text(angle = 45, hjust = 1)) 
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-7-1.png)<!-- -->

``` r
ggsave("../output/WL2_Traits/WL2_Est_MidParentDist.png", width = 12, height = 6, units = "in")
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=FSTtoWL2, y=dist_Est, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.00005) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 1 row containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 1 row containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-7-2.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=elev_m, y=dist_Est, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 100) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-7-3.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=Geographic_Dist, y=dist_Est, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 10500) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-7-4.png)<!-- -->

``` r
#note that BH is the only cross with WL2 as mom 

total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=GD_Recent, y=dist_Est, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-7-5.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=GD_Historic, y=dist_Est, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-7-6.png)<!-- -->

### Y1 Survival


``` r
total_fit_2024_midparent_calcs %>% 
  rename(pop.id=pop) %>% 
  bind_rows(total_fit_2025_midparent_calcs) %>% 
  ggplot(aes(x=pop.id, y=dist_Y1Surv, colour = Year)) +
  geom_point(size=6) +
  theme_classic() +
  scale_color_manual(values = cbPalette) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  labs(x="F1", y="Y1 Survival \n Mid-Parent Distance") +
  theme(text=element_text(size=30), axis.text.x = element_text(angle = 45, hjust = 1)) 
```

```
## Warning: Removed 3 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-1.png)<!-- -->

``` r
ggsave("../output/WL2_Traits/WL2_Y1Surv_MidParentDist.png", width = 12, height = 6, units = "in")
```

```
## Warning: Removed 3 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=FSTtoWL2, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.00005) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-2.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=elev_m, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 100) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 1 row containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 1 row containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-3.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=Geographic_Dist, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 10500) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 1 row containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 1 row containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-4.png)<!-- -->

``` r
#note that BH is the only cross with WL2 as mom 

total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=GD_Recent, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 1 row containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 1 row containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-5.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=GD_Historic, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 1 row containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 1 row containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-6.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=FSTtoWL2, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.00005) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 3 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 3 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-7.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=elev_m, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 100) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-8.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=Geographic_Dist, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 10500) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-9.png)<!-- -->

``` r
#note that BH is the only cross with WL2 as mom 

total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=GD_Recent, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-10.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=GD_Historic, y=dist_Y1Surv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-8-11.png)<!-- -->

### Winter Surv


``` r
total_fit_2024_midparent_calcs %>% 
  rename(pop.id=pop) %>% 
  bind_rows(total_fit_2025_midparent_calcs) %>% 
  ggplot(aes(x=pop.id, y=dist_WintSurv, colour = Year)) +
  geom_point(size=6) +
  theme_classic() +
  scale_color_manual(values = cbPalette) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  labs(x="F1", y="Winter Surv \n Mid-Parent Distance") +
  theme(text=element_text(size=30), axis.text.x = element_text(angle = 45, hjust = 1)) 
```

```
## Warning: Removed 9 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-1.png)<!-- -->

``` r
ggsave("../output/WL2_Traits/WL2_WintSurv_MidParentDist.png", width = 12, height = 6, units = "in")
```

```
## Warning: Removed 9 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=FSTtoWL2, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.00005) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-2.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=elev_m, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 100) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-3.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=Geographic_Dist, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 10500) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-4.png)<!-- -->

``` r
#note that BH is the only cross with WL2 as mom 

total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=GD_Recent, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-5.png)<!-- -->

``` r
total_fit_2024_midparent_fstclim %>% 
  ggplot(aes(x=GD_Historic, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-6.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=FSTtoWL2, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.00005) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 3 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 3 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-7.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=elev_m, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 100) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-8.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=Geographic_Dist, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 10500) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-9.png)<!-- -->

``` r
#note that BH is the only cross with WL2 as mom 

total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=GD_Recent, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-10.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=GD_Historic, y=dist_WintSurv, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 2 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-9-11.png)<!-- -->

### Surv to Bud


``` r
total_fit_2024_midparent_calcs %>% 
  rename(pop.id=pop) %>% 
  bind_rows(total_fit_2025_midparent_calcs) %>% 
  ggplot(aes(x=pop.id, y=dist_SurvtoBud, colour = Year)) +
  geom_point(size=6) +
  theme_classic() +
  scale_color_manual(values = cbPalette) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  labs(x="F1", y="Surv to Bud \n Mid-Parent Distance") +
  theme(text=element_text(size=30), axis.text.x = element_text(angle = 45, hjust = 1)) 
```

```
## Warning: Removed 13 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-10-1.png)<!-- -->

``` r
ggsave("../output/WL2_Traits/WL2_SurvtoBud_MidParentDist.png", width = 12, height = 6, units = "in")
```

```
## Warning: Removed 13 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=FSTtoWL2, y=dist_SurvtoBud, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.00005) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 6 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 6 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-10-2.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=elev_m, y=dist_SurvtoBud, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 100) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-10-3.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=Geographic_Dist, y=dist_SurvtoBud, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 10500) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-10-4.png)<!-- -->

``` r
#note that BH is the only cross with WL2 as mom 

total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=GD_Recent, y=dist_SurvtoBud, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-10-5.png)<!-- -->

``` r
total_fit_2025_midparent_fstclim %>% 
  ggplot(aes(x=GD_Historic, y=dist_SurvtoBud, label=Other.Parent)) +
  geom_point(size=6) +
  geom_text(nudge_x = 0.02) +
  theme_classic() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1)
```

```
## Warning: Removed 5 rows containing missing values or values outside the scale range
## (`geom_point()`).
## Removed 5 rows containing missing values or values outside the scale range
## (`geom_text()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-10-6.png)<!-- -->

### Fecundity


``` r
total_fit_2024_midparent_calcs %>% 
  rename(pop.id=pop) %>% 
  bind_rows(total_fit_2025_midparent_calcs) %>% 
  ggplot(aes(x=pop.id, y=dist_TotalFruit, colour = Year)) +
  geom_point(size=6) +
  theme_classic() +
  scale_color_manual(values = cbPalette) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  labs(x="F1", y="Fecundity \n Mid-Parent Distance") +
  theme(text=element_text(size=30), axis.text.x = element_text(angle = 45, hjust = 1)) 
```

```
## Warning: Removed 18 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-11-1.png)<!-- -->

``` r
ggsave("../output/WL2_Traits/WL2_TotalFruit_MidParentDist.png", width = 12, height = 6, units = "in")
```

```
## Warning: Removed 18 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

### Total Fitness


``` r
total_fit_2024_midparent_calcs %>% 
  rename(pop.id=pop) %>% 
  bind_rows(total_fit_2025_midparent_calcs) %>% 
  ggplot(aes(x=pop.id, y=dist_TotalFit, colour = Year)) +
  geom_point(size=6) +
  theme_classic() +
  scale_color_manual(values = cbPalette) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  labs(x="F1", y="Total Fitness \n Mid-Parent Distance") +
  theme(text=element_text(size=30), axis.text.x = element_text(angle = 45, hjust = 1)) 
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

![](WL2_Hybrid_Vigor_files/figure-html/unnamed-chunk-12-1.png)<!-- -->

``` r
ggsave("../output/WL2_Traits/WL2_TotalFit_MidParentDist.png", width = 12, height = 6, units = "in")
```

```
## Warning: Removed 2 rows containing missing values or values outside the scale range
## (`geom_point()`).
```

## Stats

### Method 1: t test comparing F1s to mid-parent (can only use this on fruit number) 

-   T test formula: t = (mean(g1) - mean(g2)) / (SE(g1) + SE(g2))

-   Critical value table: <https://www.stat.purdue.edu/~lfindsen/stat503/t-Dist.pdf>


``` r
sample_sizes <- total_fit_2024 %>% 
  group_by(Pop.Type, pop) %>% 
  summarise(n_Fruits=sum(!is.na(FruitsY2)))
```

```
## `summarise()` has regrouped the output.
## ℹ Summaries were computed grouped by Pop.Type and pop.
## ℹ Output is grouped by Pop.Type.
## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
## ℹ Use `summarise(.by = c(Pop.Type, pop))` for per-operation grouping
##   (`?dplyr::dplyr_by`) instead.
```

``` r
sample_sizes
```

```
## # A tibble: 84 × 3
## # Groups:   Pop.Type [3]
##    Pop.Type pop        n_Fruits
##    <chr>    <chr>         <int>
##  1 F1       BH x TM2          0
##  2 F1       BH x WL2          0
##  3 F1       CC x TM2          0
##  4 F1       DPR x WL2         0
##  5 F1       LV1 x TM2         3
##  6 F1       LV1 x WL2         2
##  7 F1       SQ3 x WL2         0
##  8 F1       TM2 x WL2         2
##  9 F1       TM2 x YO11        0
## 10 F1       WL2 x BH          0
## # ℹ 74 more rows
```

``` r
#sample sizes too low 
```

### Method 2: Contingency Table

Counts of parents vs. F1s with survival vs. no survival


``` r
total_fit_2024 %>% 
  filter(Pop.Type!="F2") %>% 
  filter(pop=="WL2 x BH" | pop=="BH" | pop=="WL2") %>% 
  count(pop, Establishment)
```

```
## # A tibble: 5 × 3
##   pop      Establishment     n
##   <chr>            <dbl> <int>
## 1 BH                   0     6
## 2 BH                   1    15
## 3 WL2                  0    65
## 4 WL2                  1    29
## 5 WL2 x BH             0     4
```

``` r
BH_WL2_table <- matrix(c(71, 4, 44, 0), nrow = 2, ncol = 2, byrow = T)
rownames(BH_WL2_table) <- c('0', '1')
colnames(BH_WL2_table) <- c('Parents', 'F1')
BH_WL2_table
```

```
##   Parents F1
## 0      71  4
## 1      44  0
```

``` r
fisher.test(BH_WL2_table) #not significant 
```

```
## 
## 	Fisher's Exact Test for Count Data
## 
## data:  BH_WL2_table
## p-value = 0.2952
## alternative hypothesis: true odds ratio is not equal to 1
## 95 percent confidence interval:
##  0.000000 2.562005
## sample estimates:
## odds ratio 
##          0
```


``` r
total_fit_2024 %>% 
  filter(Pop.Type!="F2") %>% 
  filter(pop=="WV x TM2" | pop=="WV" | pop=="TM2") %>% 
  count(pop, Establishment)
```

```
## # A tibble: 6 × 3
##   pop      Establishment     n
##   <chr>            <dbl> <int>
## 1 TM2                  0    58
## 2 TM2                  1    38
## 3 WV                   0    10
## 4 WV                   1     3
## 5 WV x TM2             0    11
## 6 WV x TM2             1    14
```

``` r
WV_TM2_table <- matrix(c(68, 11, 41, 14), nrow = 2, ncol = 2, byrow = T)
rownames(WV_TM2_table) <- c('0', '1')
colnames(WV_TM2_table) <- c('Parents', 'F1')
WV_TM2_table
```

```
##   Parents F1
## 0      68 11
## 1      41 14
```

``` r
fisher.test(WV_TM2_table) #not significant 
```

```
## 
## 	Fisher's Exact Test for Count Data
## 
## data:  WV_TM2_table
## p-value = 0.1156
## alternative hypothesis: true odds ratio is not equal to 1
## 95 percent confidence interval:
##  0.7995128 5.6449033
## sample estimates:
## odds ratio 
##   2.098697
```


``` r
total_fit_2024 %>% 
  filter(Pop.Type!="F2") %>% 
  filter(pop=="WV x WL2" | pop=="WV" | pop=="WL2") %>% 
  count(pop, Establishment)
```

```
## # A tibble: 6 × 3
##   pop      Establishment     n
##   <chr>            <dbl> <int>
## 1 WL2                  0    65
## 2 WL2                  1    29
## 3 WV                   0    10
## 4 WV                   1     3
## 5 WV x WL2             0     1
## 6 WV x WL2             1     8
```

``` r
WV_WL2_table <- matrix(c(75, 1, 32, 8), nrow = 2, ncol = 2, byrow = T)
rownames(WV_WL2_table) <- c('0', '1')
colnames(WV_WL2_table) <- c('Parents', 'F1')
WV_WL2_table
```

```
##   Parents F1
## 0      75  1
## 1      32  8
```

``` r
fisher.test(WV_WL2_table) #significant!
```

```
## 
## 	Fisher's Exact Test for Count Data
## 
## data:  WV_WL2_table
## p-value = 0.0008025
## alternative hypothesis: true odds ratio is not equal to 1
## 95 percent confidence interval:
##    2.296729 838.908145
## sample estimates:
## odds ratio 
##   18.28882
```

### Method 3: ANOVA with linear contrasts

See: https://academic.oup.com/jeb/article/32/6/592/7326229#429647013 for example 


``` r
total_fit_2024 %>% 
  filter(Pop.Type!="F2") %>% 
  group_by(Pop.Type, pop) %>% 
  summarise(n_Est=sum(!is.na(Establishment))) %>% 
  arrange(pop)
```

```
## `summarise()` has regrouped the output.
## ℹ Summaries were computed grouped by Pop.Type and pop.
## ℹ Output is grouped by Pop.Type.
## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
## ℹ Use `summarise(.by = c(Pop.Type, pop))` for per-operation grouping
##   (`?dplyr::dplyr_by`) instead.
```

```
## # A tibble: 22 × 3
## # Groups:   Pop.Type [2]
##    Pop.Type pop       n_Est
##    <chr>    <chr>     <int>
##  1 Parent   BH           21
##  2 F1       BH x TM2      8
##  3 F1       BH x WL2      2
##  4 Parent   CC            2
##  5 F1       CC x TM2      2
##  6 Parent   DPR           8
##  7 F1       DPR x WL2     4
##  8 Parent   LV1          18
##  9 F1       LV1 x TM2    23
## 10 F1       LV1 x WL2    11
## # ℹ 12 more rows
```

``` r
#remove TM2xYO11, BHxWL2, CCxTM2, CC, YO11 (sample size =< 2)
```


``` r
#BHxTM2, LV1xTM2, TM2xWL2, WVxTM2
total_fit_2024_TM2_crosses <- total_fit_2024 %>% 
  filter(Pop.Type!="F2") %>% 
  filter(pop=="BH"|pop=="LV1"|pop=="WL2"|pop=="WV"|
           pop=="BH x TM2"|pop=="LV1 x TM2"|pop=="TM2 x WL2"|pop=="WV x TM2") %>% 
  mutate(Pop.Type=if_else(Pop.Type=="F1", "F1", "Other_Parent"),
         Pop.Pair=if_else(str_detect(pop, "BH"), "BH-TM2",
                          if_else(str_detect(pop, "LV1"), "LV1-TM2",
                                  if_else(str_detect(pop, "WL2"), "TM2-WL2",
                                          "WV-TM2")))) %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment) 

total_fit_2024_BHTM2 <- total_fit_2024 %>% 
  filter(pop=="TM2") %>% 
  mutate(Pop.Type="TM2_Parent") %>% 
  mutate(Pop.Pair="BH-TM2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_LV1TM2 <- total_fit_2024 %>% 
  filter(pop=="TM2") %>% 
  mutate(Pop.Type="TM2_Parent") %>% 
  mutate(Pop.Pair="LV1-TM2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_WL2TM2 <- total_fit_2024 %>% 
  filter(pop=="TM2") %>% 
  mutate(Pop.Type="TM2_Parent") %>% 
  mutate(Pop.Pair="TM2-WL2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_WVTM2 <- total_fit_2024 %>% 
  filter(pop=="TM2") %>% 
  mutate(Pop.Type="TM2_Parent") %>% 
  mutate(Pop.Pair="WV-TM2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_TM2_forstats <- total_fit_2024_TM2_crosses %>% 
  bind_rows(total_fit_2024_BHTM2, total_fit_2024_LV1TM2,
            total_fit_2024_WL2TM2, total_fit_2024_WVTM2)

TM2_est <- glm(Establishment ~ Pop.Pair*Pop.Type, 
               family = "binomial",
               data=total_fit_2024_TM2_forstats)
summary(TM2_est)
```

```
## 
## Call:
## glm(formula = Establishment ~ Pop.Pair * Pop.Type, family = "binomial", 
##     data = total_fit_2024_TM2_forstats)
## 
## Coefficients:
##                                      Estimate Std. Error z value Pr(>|z|)  
## (Intercept)                          -0.51083    0.73030  -0.699   0.4843  
## Pop.PairLV1-TM2                       0.24846    0.84277   0.295   0.7681  
## Pop.PairTM2-WL2                      -0.18232    1.01653  -0.179   0.8577  
## Pop.PairWV-TM2                        0.75199    0.83407   0.902   0.3673  
## Pop.TypeOther_Parent                  1.42712    0.87559   1.630   0.1031  
## Pop.TypeTM2_Parent                    0.08797    0.75953   0.116   0.9078  
## Pop.PairLV1-TM2:Pop.TypeOther_Parent -2.77419    1.15913  -2.393   0.0167 *
## Pop.PairTM2-WL2:Pop.TypeOther_Parent -1.54106    1.14740  -1.343   0.1792  
## Pop.PairWV-TM2:Pop.TypeOther_Parent  -2.87225    1.16719  -2.461   0.0139 *
## Pop.PairLV1-TM2:Pop.TypeTM2_Parent   -0.24846    0.89296  -0.278   0.7808  
## Pop.PairTM2-WL2:Pop.TypeTM2_Parent    0.18232    1.05851   0.172   0.8632  
## Pop.PairWV-TM2:Pop.TypeTM2_Parent    -0.75199    0.88475  -0.850   0.3954  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## (Dispersion parameter for binomial family taken to be 1)
## 
##     Null deviance: 795.77  on 594  degrees of freedom
## Residual deviance: 774.94  on 583  degrees of freedom
## AIC: 798.94
## 
## Number of Fisher Scoring iterations: 4
```

``` r
anova(TM2_est)
```

```
## Analysis of Deviance Table
## 
## Model: binomial, link: logit
## 
## Response: Establishment
## 
## Terms added sequentially (first to last)
## 
## 
##                   Df Deviance Resid. Df Resid. Dev Pr(>Chi)  
## NULL                                594     795.77           
## Pop.Pair           3   3.3963       591     792.37   0.3345  
## Pop.Type           2   2.0819       589     790.29   0.3531  
## Pop.Pair:Pop.Type  6  15.3498       583     774.94   0.0177 *
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
#"Mid‐parent heterosis (or outbreeding depression) was therefore tested with linear contrasts between the F1 and the mean of the parental values."
TM2_est_emm <- emmeans(TM2_est, ~Pop.Type | Pop.Pair)
contrast(TM2_est_emm, 
         method=list("F1 vs MidParent"=c(1, -0.5, -0.5)))
```

```
## Pop.Pair = BH-TM2:
##  contrast        estimate    SE  df z.ratio p.value
##  F1 vs MidParent  -0.7575 0.776 Inf  -0.976  0.3291
## 
## Pop.Pair = LV1-TM2:
##  contrast        estimate    SE  df z.ratio p.value
##  F1 vs MidParent   0.7538 0.536 Inf   1.405  0.1600
## 
## Pop.Pair = TM2-WL2:
##  contrast        estimate    SE  df z.ratio p.value
##  F1 vs MidParent  -0.0782 0.723 Inf  -0.108  0.9139
## 
## Pop.Pair = WV-TM2:
##  contrast        estimate    SE  df z.ratio p.value
##  F1 vs MidParent   1.0546 0.531 Inf   1.987  0.0469
## 
## Results are given on the log odds ratio (not the response) scale.
```

``` r
#significant heterosis in WV x TM2 only 

#"Values of heterosis (or outbreeding depression) were calculated from population‐level least‐square means as a per cent increase/decrease in the fitness of the F1 relative to the mid‐parent."
TM2_est_emm
```

```
## Pop.Pair = BH-TM2:
##  Pop.Type     emmean    SE  df asymp.LCL asymp.UCL
##  F1           -0.511 0.730 Inf   -1.9422    0.9205
##  Other_Parent  0.916 0.483 Inf   -0.0305    1.8630
##  TM2_Parent   -0.423 0.209 Inf   -0.8319   -0.0138
## 
## Pop.Pair = LV1-TM2:
##  Pop.Type     emmean    SE  df asymp.LCL asymp.UCL
##  F1           -0.262 0.421 Inf   -1.0868    0.5620
##  Other_Parent -1.609 0.632 Inf   -2.8490   -0.3698
##  TM2_Parent   -0.423 0.209 Inf   -0.8319   -0.0138
## 
## Pop.Pair = TM2-WL2:
##  Pop.Type     emmean    SE  df asymp.LCL asymp.UCL
##  F1           -0.693 0.707 Inf   -2.0791    0.6928
##  Other_Parent -0.807 0.223 Inf   -1.2448   -0.3694
##  TM2_Parent   -0.423 0.209 Inf   -0.8319   -0.0138
## 
## Pop.Pair = WV-TM2:
##  Pop.Type     emmean    SE  df asymp.LCL asymp.UCL
##  F1            0.241 0.403 Inf   -0.5485    1.0309
##  Other_Parent -1.204 0.658 Inf   -2.4942    0.0862
##  TM2_Parent   -0.423 0.209 Inf   -0.8319   -0.0138
## 
## Results are given on the logit (not the response) scale. 
## Confidence level used: 0.95
```

``` r
WV_TM2_MID <- (-1.204+-0.423)/2 
WV_TM2 <- 0.241
((WV_TM2-WV_TM2_MID)/abs(WV_TM2_MID))*100
```

```
## [1] 129.6251
```

``` r
#129% increase in establishment compared to midparent 
```


``` r
#DPRxWL2, LV1xWL2, SQ3xWL2, TM2xWL2, WL2xBH, WVxWL2
total_fit_2024_WL2_crosses <- total_fit_2024 %>% 
  filter(Pop.Type!="F2") %>% 
  filter(pop=="DPR"|pop=="LV1"|pop=="SQ3"|pop=="TM2"|pop=="BH"|pop=="WV"|
           pop=="DPR x WL2"|pop=="LV1 x WL2"|pop=="SQ3 x WL2"|
           pop=="TM2 x WL2"|pop=="WL2 x BH"|pop=="WV x WL2") %>% 
  mutate(Pop.Type=if_else(Pop.Type=="F1", "F1", "Other_Parent"),
         Pop.Pair=if_else(str_detect(pop, "DPR"), "DPR-WL2",
                          if_else(str_detect(pop, "LV1"), "LV1-WL2",
                                  if_else(str_detect(pop, "SQ3"), "SQ3-WL2",
                                          if_else(str_detect(pop, "TM2"), "TM2-WL2",
                                                if_else(str_detect(pop, "BH"), "WL2-BH",
                                          "WV-WL2")))))) %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment) 

total_fit_2024_DPRWL2 <- total_fit_2024 %>% 
  filter(pop=="WL2") %>% 
  mutate(Pop.Type="WL2_Parent") %>% 
  mutate(Pop.Pair="DPR-WL2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_LV1WL2 <- total_fit_2024 %>% 
  filter(pop=="WL2") %>% 
  mutate(Pop.Type="WL2_Parent") %>% 
  mutate(Pop.Pair="LV1-WL2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_SQ3WL2 <- total_fit_2024 %>% 
  filter(pop=="WL2") %>% 
  mutate(Pop.Type="WL2_Parent") %>% 
  mutate(Pop.Pair="SQ3-WL2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_TM2WL2 <- total_fit_2024 %>% 
  filter(pop=="WL2") %>% 
  mutate(Pop.Type="WL2_Parent") %>% 
  mutate(Pop.Pair="TM2-WL2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_BHWL2 <- total_fit_2024 %>% 
  filter(pop=="WL2") %>% 
  mutate(Pop.Type="WL2_Parent") %>% 
  mutate(Pop.Pair="WL2-BH") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_WVWL2 <- total_fit_2024 %>% 
  filter(pop=="WL2") %>% 
  mutate(Pop.Type="WL2_Parent") %>% 
  mutate(Pop.Pair="WV-WL2") %>% 
  select(loc:Pop.Type, Pop.Pair, pop:Establishment)

total_fit_2024_WL2_forstats <- total_fit_2024_WL2_crosses %>% 
  bind_rows(total_fit_2024_DPRWL2, total_fit_2024_LV1WL2,total_fit_2024_SQ3WL2,
            total_fit_2024_TM2WL2,total_fit_2024_BHWL2, total_fit_2024_WVWL2)

WL2_est <- glm(Establishment ~ Pop.Pair*Pop.Type, 
               family = "binomial",
               data=total_fit_2024_WL2_forstats)
summary(WL2_est)
```

```
## 
## Call:
## glm(formula = Establishment ~ Pop.Pair * Pop.Type, family = "binomial", 
##     data = total_fit_2024_WL2_forstats)
## 
## Coefficients:
##                                        Estimate Std. Error z value Pr(>|z|)  
## (Intercept)                          -1.382e-13  1.000e+00   0.000   1.0000  
## Pop.PairLV1-WL2                       1.823e-01  1.169e+00   0.156   0.8761  
## Pop.PairSQ3-WL2                       1.099e+00  1.528e+00   0.719   0.4720  
## Pop.PairTM2-WL2                      -6.931e-01  1.225e+00  -0.566   0.5714  
## Pop.PairWL2-BH                       -1.457e+01  4.414e+02  -0.033   0.9737  
## Pop.PairWV-WL2                        2.079e+00  1.458e+00   1.426   0.1537  
## Pop.TypeOther_Parent                  5.108e-01  1.238e+00   0.413   0.6800  
## Pop.TypeWL2_Parent                   -8.071e-01  1.025e+00  -0.788   0.4309  
## Pop.PairLV1-WL2:Pop.TypeOther_Parent -2.303e+00  1.517e+00  -1.518   0.1289  
## Pop.PairSQ3-WL2:Pop.TypeOther_Parent -3.114e+00  1.865e+00  -1.670   0.0950 .
## Pop.PairTM2-WL2:Pop.TypeOther_Parent -2.405e-01  1.441e+00  -0.167   0.8674  
## Pop.PairWL2-BH:Pop.TypeOther_Parent   1.497e+01  4.414e+02   0.034   0.9729  
## Pop.PairWV-WL2:Pop.TypeOther_Parent  -3.794e+00  1.758e+00  -2.158   0.0309 *
## Pop.PairLV1-WL2:Pop.TypeWL2_Parent   -1.823e-01  1.211e+00  -0.151   0.8803  
## Pop.PairSQ3-WL2:Pop.TypeWL2_Parent   -1.099e+00  1.560e+00  -0.704   0.4812  
## Pop.PairTM2-WL2:Pop.TypeWL2_Parent    6.931e-01  1.265e+00   0.548   0.5837  
## Pop.PairWL2-BH:Pop.TypeWL2_Parent     1.457e+01  4.414e+02   0.033   0.9737  
## Pop.PairWV-WL2:Pop.TypeWL2_Parent    -2.079e+00  1.492e+00  -1.394   0.1633  
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## (Dispersion parameter for binomial family taken to be 1)
## 
##     Null deviance: 989.12  on 771  degrees of freedom
## Residual deviance: 945.23  on 754  degrees of freedom
## AIC: 981.23
## 
## Number of Fisher Scoring iterations: 13
```

``` r
anova(WL2_est)
```

```
## Analysis of Deviance Table
## 
## Model: binomial, link: logit
## 
## Response: Establishment
## 
## Terms added sequentially (first to last)
## 
## 
##                   Df Deviance Resid. Df Resid. Dev Pr(>Chi)    
## NULL                                771     989.12             
## Pop.Pair           5   1.5211       766     987.60 0.910619    
## Pop.Type           2  11.6030       764     976.00 0.003023 ** 
## Pop.Pair:Pop.Type 10  30.7670       754     945.23 0.000641 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
#"Mid‐parent heterosis (or outbreeding depression) was therefore tested with linear contrasts between the F1 and the mean of the parental values."
WL2_est_emm <- emmeans(WL2_est, ~Pop.Type | Pop.Pair)
contrast(WL2_est_emm, 
         method=list("F1 vs MidParent"=c(1, -0.5, -0.5)))
```

```
## Pop.Pair = DPR-WL2:
##  contrast        estimate      SE  df z.ratio p.value
##  F1 vs MidParent   0.1481   1.070 Inf   0.138  0.8899
## 
## Pop.Pair = LV1-WL2:
##  contrast        estimate      SE  df z.ratio p.value
##  F1 vs MidParent   1.3906   0.692 Inf   2.009  0.0445
## 
## Pop.Pair = SQ3-WL2:
##  contrast        estimate      SE  df z.ratio p.value
##  F1 vs MidParent   2.2542   1.220 Inf   1.841  0.0656
## 
## Pop.Pair = TM2-WL2:
##  contrast        estimate      SE  df z.ratio p.value
##  F1 vs MidParent  -0.0782   0.723 Inf  -0.108  0.9139
## 
## Pop.Pair = WL2-BH:
##  contrast        estimate      SE  df z.ratio p.value
##  F1 vs MidParent -14.6207 441.000 Inf  -0.033  0.9736
## 
## Pop.Pair = WV-WL2:
##  contrast        estimate      SE  df z.ratio p.value
##  F1 vs MidParent   3.0850   1.120 Inf   2.764  0.0057
## 
## Results are given on the log odds ratio (not the response) scale.
```

``` r
#SIG: LV1xWL2, WVxWL2
#MARG: SQ3xWL2

#"Values of heterosis (or outbreeding depression) were calculated from population‐level least‐square means as a per cent increase/decrease in the fitness of the F1 relative to the mid‐parent." - test a few easy values and see if it all makes and also look at the paper and how it describes the values 
WL2_est_emm 
```

```
## Pop.Pair = DPR-WL2:
##  Pop.Type      emmean      SE  df asymp.LCL asymp.UCL
##  F1             0.000   1.000 Inf   -1.9600    1.9600
##  Other_Parent   0.511   0.730 Inf   -0.9205    1.9422
##  WL2_Parent    -0.807   0.223 Inf   -1.2448   -0.3694
## 
## Pop.Pair = LV1-WL2:
##  Pop.Type      emmean      SE  df asymp.LCL asymp.UCL
##  F1             0.182   0.606 Inf   -1.0045    1.3691
##  Other_Parent  -1.609   0.632 Inf   -2.8490   -0.3698
##  WL2_Parent    -0.807   0.223 Inf   -1.2448   -0.3694
## 
## Pop.Pair = SQ3-WL2:
##  Pop.Type      emmean      SE  df asymp.LCL asymp.UCL
##  F1             1.099   1.150 Inf   -1.1646    3.3618
##  Other_Parent  -1.504   0.782 Inf   -3.0363    0.0281
##  WL2_Parent    -0.807   0.223 Inf   -1.2448   -0.3694
## 
## Pop.Pair = TM2-WL2:
##  Pop.Type      emmean      SE  df asymp.LCL asymp.UCL
##  F1            -0.693   0.707 Inf   -2.0791    0.6928
##  Other_Parent  -0.423   0.209 Inf   -0.8319   -0.0138
##  WL2_Parent    -0.807   0.223 Inf   -1.2448   -0.3694
## 
## Pop.Pair = WL2-BH:
##  Pop.Type      emmean      SE  df asymp.LCL asymp.UCL
##  F1           -14.566 441.000 Inf -879.6387  850.5065
##  Other_Parent   0.916   0.483 Inf   -0.0305    1.8630
##  WL2_Parent    -0.807   0.223 Inf   -1.2448   -0.3694
## 
## Pop.Pair = WV-WL2:
##  Pop.Type      emmean      SE  df asymp.LCL asymp.UCL
##  F1             2.079   1.060 Inf    0.0006    4.1583
##  Other_Parent  -1.204   0.658 Inf   -2.4942    0.0862
##  WL2_Parent    -0.807   0.223 Inf   -1.2448   -0.3694
## 
## Results are given on the logit (not the response) scale. 
## Confidence level used: 0.95
```

``` r
LV1_WL2_MID <- (-1.609+-0.807)/2 
LV1_WL2 <- 0.182
((LV1_WL2-LV1_WL2_MID)/abs(LV1_WL2_MID))*100
```

```
## [1] 115.0662
```

``` r
#115% increase in establishment compared to midparent 

WV_WL2_MID <- (-1.204+-0.807)/2 
WV_WL2 <- 2.079
((WV_WL2-WV_WL2_MID)/abs(WV_WL2_MID))*100
```

```
## [1] 306.7628
```

``` r
#306% increase in establishment compared to midparent

SQ3_WL2_MID <- (-1.504+-0.807)/2 
SQ3_WL2 <- 1.099
((SQ3_WL2-SQ3_WL2_MID)/abs(SQ3_WL2_MID))*100
```

```
## [1] 195.1103
```

``` r
#195% increase in establishment compared to midparent
```



### Method 4: Bayesian Framework

Compare posterior distributions 

See: https://www.journals.uchicago.edu/doi/10.1086/728669#sec-1  for example 
