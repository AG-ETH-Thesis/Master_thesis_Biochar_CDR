#' ---
#' title: "Mapping Biochar Carbon Removal Projects: How Policy and Regulatory Conditions Shape the Development Pathways of Registry-Listed Biochar Carbon Removal Projects in Europe and the U.S."
#' subtitle: "Master's Thesis"
#' author: "Anna Grether"
#' ---

#' Contents
#' 0. Setup: packages, data, helper functions, figure style
#' 1. Project database: Figure 1
#' 2. Survey: cleaning the data
#' 3. Survey: sample description
#' 4. H1: barriers by project stage (Table 2, Figure 2)
#' 5. H2: credit-revenue uncertainty and revenue stacking
#' 6. H3: regulatory clarity and barriers
#' 7. H4: VCM revenue and public policy support (Figure 3)
#' 8. Table D3: all tests with effect sizes and 95% CIs
#' 9. Differences between Europe and the US


# ===========================================================================
#' ## 0. Setup
# ===========================================================================

# Install once:
# install.packages(c("effectsize", "coin", "ggplot2", "tidyr", "flextable", "knitr", "scales", "readxl", "dplyr", "sf", "rnaturalearth", "rnaturalearthdata", "maps", "patchwork"))

# Library
library(effectsize)
library(coin)
library(ggplot2)
library(tidyr)
library(flextable)
library(readxl)
library(dplyr)
library(sf)
library(rnaturalearth)
library(patchwork)

# Load data (the files sit in the same folder as this script; set the working directory to that folder)
setwd("/Users/annagrether/Library/Mobile Documents/com~apple~CloudDocs/ETH /Master /Master thesis/Survey/survey_files_for_repo")
survey_data <- read.csv("survey_analysis_shareable.csv", check.names = FALSE)

# Overview: Print all questions in the console
questions <- names(survey_data)
#print(questions)

#' **Code preparation**
# 95% confidence interval for Spearman's rho (Fisher z method), because cor.test() gives no CI for Spearman
spearman_ci <- function(x, y) {
  ok  <- complete.cases(x, y)                          # only projects that answered both questions
  n   <- sum(ok)
  rho <- cor(x[ok], y[ok], method = "spearman")
  z   <- atanh(rho)                                    # Fisher z transformation
  se  <- 1 / sqrt(n - 3)                               # standard error of z
  round(c(rho = rho, CI_low = tanh(z - 1.96 * se), CI_high = tanh(z + 1.96 * se), n = n), 2)
}

# Shared look for all figures
thesis_theme <- theme_minimal(base_size = 11) +
  theme(legend.position    = "bottom",
        legend.location    = "plot",
        legend.key.size    = unit(0.4, "cm"),
        axis.text          = element_text(size = rel(1), colour = "black"),
        strip.text         = element_text(size = rel(1)),
        legend.text        = element_text(size = rel(0.9)),
        panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank(),
        plot.margin        = margin(5, 25, 5, 5),
        plot.tag           = element_text(face = "bold"))


# ===========================================================================
#' ## 1. Project database: Figure 1
# ===========================================================================

#' *Figure 1: overview of the 86 projects in the database*

#' **Read the database and keep the 86 projects in Europe and the U.S.**
db <- read_excel("BCR_project_database_2026-06-30.xlsx", sheet = "Data", na = c("", "NA"))

# Harmonize labels: remove line breaks and extra spaces, capital letter only at the start
clean_label <- function(x) {
  x <- trimws(gsub("\\s+", " ", x))
  ifelse(is.na(x), NA, paste0(toupper(substr(x, 1, 1)), tolower(substr(x, 2, nchar(x)))))
}

db <- db %>%
  filter(region %in% c("Europe", "North America")) %>%
  mutate(region     = recode(region, "North America" = "U.S."),
         stage      = clean_label(stage),
         technology = clean_label(technology),
         technology = recode(technology,
                             "Pyrolysis plant (stationary)" = "Stationary pyrolysis plant",
                             "Biomass boiler or power plant (biochar recovered)" = "Biomass boiler or power plant"),
         technology = ifelse(is.na(technology), "NA", technology),
         registry   = recode(registry,
                             "PuroEarth"     = "Puro.earth",
                             "Berkeley, CAR" = "CAR",
                             "Berkeley, VCS" = "Verra"))

# Checks: 86 projects, 46 in Europe and 40 in the U.S.; the numbers for the Results paragraph
nrow(db)
table(db$region)
table(db$registry, db$stage)
table(db$technology, db$region)

#' **Panel a: number of projects per European country and U.S. state**
eu_counts <- db %>%
  filter(region == "Europe") %>%
  count(country, name = "projects") %>%
  mutate(country = recode(country, "Serbia" = "Republic of Serbia"))   # Natural Earth's name for Serbia
us_counts <- db %>%
  filter(region == "U.S.") %>%
  count(state = tolower(`state/canton/province/departement`), name = "projects")

europe <- ne_countries(scale = "medium", returnclass = "sf") %>%
  left_join(eu_counts, by = c("admin" = "country"))
us <- st_as_sf(maps::map("state", plot = FALSE, fill = TRUE)) %>%
  left_join(us_counts, by = c("ID" = "state"))

# Check: both should print character(0), i.e. every country and state was found on the map
setdiff(eu_counts$country, europe$admin)
setdiff(us_counts$state, us$ID)

# One blue scale for both maps, so the colors mean the same number of projects
map_fill <- scale_fill_gradient(low = "#84b9f3", high = "#0e3d7e",
                                limits = c(1, 11), breaks = c(1, 4, 8, 11),
                                na.value = "grey92", name = "Projects")

eu_map <- ggplot(europe) +
  geom_sf(aes(fill = projects), colour = "white", linewidth = 0.2) +
  coord_sf(crs = 3035, xlim = c(2550000, 5950000), ylim = c(1380000, 5450000), expand = FALSE) +
  map_fill +
  labs(tag = "a") +
  theme_void(base_size = 11) +
  theme(legend.position = "none", plot.tag = element_text(face = "bold"))

us_map <- ggplot(us) +
  geom_sf(aes(fill = projects), colour = "white", linewidth = 0.2) +
  coord_sf(crs = 5070, expand = FALSE) +
  map_fill +
  theme_void(base_size = 11)

#' **Panel b: projects by registry and stage**
registry_order <- names(sort(table(db$registry)))

p_registry <- db %>%
  mutate(registry = factor(registry, levels = registry_order),
         stage    = factor(stage, levels = c("Credits issued", "Validated, no credits yet",
                                             "Before validation", "Inactive"))) %>%
  ggplot(aes(y = registry, fill = stage)) +
  geom_bar(position = position_stack(reverse = TRUE), colour = "white", width = 0.7) +
  geom_text(data = count(db, registry) %>% mutate(registry = factor(registry, levels = registry_order)),
            aes(x = n, y = registry, label = n), inherit.aes = FALSE,
            hjust = -0.3, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  scale_fill_manual(values = c("#00441b", "#238b45", "#74c476", "#d9d9d9")) +
  labs(x = "Projects", y = NULL, fill = NULL, tag = "b") +
  thesis_theme +
  guides(fill = guide_legend(nrow = 2))

#' **Panel c: projects by technology and region**
tech_order <- names(sort(table(db$technology)))
tech_order <- c("NA", setdiff(tech_order, "NA"))

p_tech <- db %>%
  mutate(technology = factor(technology, levels = tech_order),
         region     = factor(region, levels = c("Europe", "U.S."))) %>%
  ggplot(aes(y = technology, fill = region)) +
  geom_bar(position = position_stack(reverse = TRUE), colour = "white", width = 0.7) +
  geom_text(data = count(db, technology) %>% mutate(technology = factor(technology, levels = tech_order)),
            aes(x = n, y = technology, label = n), inherit.aes = FALSE,
            hjust = -0.3, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  scale_fill_manual(values = c("Europe" = "#7b3294", "U.S." = "#e66101")) +
  labs(x = "Projects", y = NULL, fill = NULL, tag = "c") +
  thesis_theme

#' **Combine the panels and save**
fig_db <- (eu_map | us_map) /
  ((p_registry | p_tech) + plot_layout(widths = c(1.25, 1))) +
  plot_layout(heights = c(1.1, 1))

ggsave("Database_overview.png", fig_db, width = 8, height = 7.5, dpi = 300, bg = "white")


# ===========================================================================
#' ## 2. Survey: cleaning the data
# ===========================================================================

# Renaming columns necessary for coding to names that are easier to read and type in the code (bar for barrier)
names(survey_data)[c(1, 2, 5, 6, 7, 8, 9, 16)] <- c("id", "submitted", "region", "country",
                                                    "stage", "role", "feedstock",
                                                    "registry")
names(survey_data)[43:49] <- c("bar_permits_and_regulatory_approvals",
                               "bar_sufficient_financing",
                               "bar_uncertainty_policy_support",
                               "bar_uncertainty_constraining_regulations",
                               "bar_mrv",
                               "bar_certification_or_registry_compliance",
                               "bar_buyers")
names(survey_data)[52:54] <- c("attention_check",
                               "credit_revenue_uncertainty",
                               "revenue_stacking_importance")
names(survey_data)[55] <- "credit_share"
names(survey_data)[63:64] <- c("uncertainty_increases_risk",
                               "policy_clarity")
names(survey_data)[79:82] <- c("vcm_needed", "vcm_sufficient",
                               "combination_policy_VCM",
                               "more_policy")

# Answer scales: Likert scale text into numbers
barrier_scale <- c("Not at all" = 1, "Slightly" = 2, "Moderately" = 3,
                   "Very" = 4, "Extremely" = 5)
agree_scale   <- c("Strongly disagree" = 1, "Disagree" = 2,
                   "Neither agree nor disagree" = 3,
                   "Agree" = 4, "Strongly agree" = 5)

# Turn text answers of the barrier scale and agree scale into numbers
for (i in 43:49) {
  survey_data[[i]] <- as.numeric(barrier_scale[survey_data[[i]]])
}
for (i in c(63, 64, 79:82)) {
  survey_data[[i]] <- as.numeric(agree_scale[survey_data[[i]]])
}

# Capital raised: withheld from the shared data because it could identify projects. survey_analysis_capital_PRIVATE.R reads the full de-identified file

# Excluding respondent who failed the attention check (1) or are neither project owners nor developers (3)
data_clean <- survey_data[survey_data$attention_check == "Moderately" &
                            survey_data$role %in% c("Both owner and developer", "Project owner", "Project developer"), ]
nrow(data_clean)

# Stage groups for the analysis:
# "advanced" = projects already issuing carbon removal credits
# "early"    = all other projects (listed, registered, under verification, and the one relaunching project under "Other")
# Credit issuance is the cut-off because it is the only stage that means the same in every registry.
data_clean$stage_group <- "early"
data_clean$stage_group[data_clean$stage == "Issuing carbon removal credits (active)"] <- "advanced"
data_clean$stage_group <- factor(data_clean$stage_group, levels = c("early", "advanced"))
table(data_clean$stage_group, useNA = "ifany")  # useNA = "ifany" to also see the NAs


# ===========================================================================
#' ## 3. Survey: sample description
# ===========================================================================

table(data_clean$stage)
table(data_clean$role)
# Feedstock and registry: withheld from the shared data; counts in survey_analysis_capital_PRIVATE.R, which reads the full de-identified file.

# Stages per region
table(data_clean$region, data_clean$stage_group)

# Capital raised and barrier ratings: in survey_analysis_capital_PRIVATE.R, which reads the full de-identified file.

#' **Power: smallest effects the tests could detect (alpha = .05, two-sided, 80% power)**
# Sum of the z values for alpha = .05 (two-sided) and 80% power
z_sum <- qnorm(1 - .05 / 2) + qnorm(.80)
# Smallest detectable correlation with 41 projects (Fisher z approximation)
r_detectable <- tanh(z_sum / sqrt(41 - 3))
# Smallest detectable standardized difference d between 19 early and 22 advanced projects
d_detectable <- z_sum * sqrt(1 / 19 + 1 / 22)
# d converted to a rank-biserial correlation via the common-language effect size
rrb_detectable <- 2 * pnorm(d_detectable / sqrt(2)) - 1
round(c(r = r_detectable, rrb = rrb_detectable), 2)

# ===========================================================================
#' ## 4. H1: barriers by project stage
# ===========================================================================

#' *H1: The type of policy barrier reported differs by project stage. Early-stage projects are more likely to report permitting, financing, and regulatory uncertainty; more advanced projects are more likely to report MRV, certification, and market-access barriers.*

#' ### Data preparation
early_bar <- c("bar_permits_and_regulatory_approvals",
               "bar_sufficient_financing",
               "bar_uncertainty_policy_support",
               "bar_uncertainty_constraining_regulations")
late_bar  <- c("bar_mrv", "bar_certification_or_registry_compliance",
               "bar_buyers")

# Calculate the barrier profile score per row: one number per project that shows which kind of barrier (early vs late expected) weighed more.
# (the four early expected barriers' mean per respondent - the three later expected barriers' mean per respondent)
data_clean$bar_profile <- rowMeans(data_clean[early_bar], na.rm = TRUE) -
  rowMeans(data_clean[late_bar], na.rm = TRUE)

# Short labels for the barriers (used in Figure 2 and Table D3)
short_labels <- c(bar_permits_and_regulatory_approvals     = "Permits",
                  bar_sufficient_financing                 = "Financing",
                  bar_uncertainty_policy_support           = "Uncertainty: supporting policies",
                  bar_uncertainty_constraining_regulations = "Uncertainty: constraining regulations",
                  bar_mrv                                  = "MRV",
                  bar_certification_or_registry_compliance = "Certification/registry",
                  bar_buyers                               = "Buyers")

#' ### Data description

# Overall ranking of the seven barriers across all 41 projects
bar_rank <- data.frame(item = c(early_bar, late_bar), n = NA, median = NA, mean = NA, pct_very_extremely = NA)

for (i in 1:7) {
  x <- data_clean[[bar_rank$item[i]]]
  
  bar_rank$n[i]                  <- sum(!is.na(x))
  bar_rank$median[i]             <- median(x, na.rm = TRUE)
  bar_rank$mean[i]               <- mean(x, na.rm = TRUE)
  bar_rank$pct_very_extremely[i] <- mean(x >= 4, na.rm = TRUE) * 100
}

bar_rank$item <- c("Permits and regulatory approvals",
                   "Accessing sufficient financing",
                   "Uncertainty: future supporting policies",
                   "Uncertainty: future constraining regulations",
                   "Meeting MRV requirements",
                   "Certification or registry compliance",
                   "Securing buyers or offtake")

# Rank: highest mean first; ties broken by % very/extremely
bar_rank <- bar_rank[order(-bar_rank$mean, -bar_rank$pct_very_extremely), ]

knitr::kable(bar_rank, digits = 2, row.names = FALSE, col.names = c("Barrier", "n", "Median", "Mean", "% very or extremely"))

# Do the seven barriers differ in severity within projects? Friedman test: each project's seven ratings are compared with each other
complete_bar <- na.omit(data_clean[c(early_bar, late_bar)])  # na.omit keeps only projects that rated all 7 barriers
nrow(complete_bar)
friedman.test(as.matrix(complete_bar))

# Effect size: Kendall's W (0 = no consistent ranking, 1 = all projects rank identically)
kendalls_w(complete_bar)

# Which barriers differ? Paired Wilcoxon tests for all 21 pairs, Holm-corrected
bar_long <- stack(as.data.frame(complete_bar))
pairwise.wilcox.test(bar_long$values, bar_long$ind, paired = TRUE,
                     p.adjust.method = "holm", exact = FALSE)

#' *Table 2: barrier ratings (survey) next to how many interviewees named each barrier*
interview_named <- c("Permits and regulatory approvals"             = 18,
                     "Accessing sufficient financing"               = 13,
                     "Uncertainty: future supporting policies"      = 12,
                     "Uncertainty: future constraining regulations" = 5,
                     "Meeting MRV requirements"                     = 4,
                     "Certification or registry compliance"         = 14,
                     "Securing buyers or offtake"                   = 18)

tab_barriers <- data.frame(Barrier    = bar_rank$item,
                           n          = as.character(bar_rank$n),
                           Mean       = formatC(bar_rank$mean, format = "f", digits = 2),
                           pct        = formatC(bar_rank$pct_very_extremely, format = "f", digits = 1),
                           Interviews = as.vector(interview_named[bar_rank$item]))

# Two barriers named only in the interviews ("–" = not asked in the survey)
extra <- data.frame(Barrier    = c("Design of public support programs",
                                   "Technology, feedstock or operations"),
                    n = "–", Mean = "–", pct = "–", Interviews = c(14, 14))
tab_barriers <- rbind(tab_barriers, extra)

names(tab_barriers) <- c("Barrier", "n", "Mean (1-5)", "% very or extremely",
                         "Interviewees naming it (of 19)")
knitr::kable(tab_barriers, row.names = FALSE)

save_as_docx(autofit(flextable(tab_barriers)), path = "Table2_barriers.docx")

# Calculate the median for stage_group, so for early and advanced and look at it on a boxplot
tapply(data_clean$bar_profile, data_clean$stage_group, median)
boxplot(bar_profile ~ stage_group, data = data_clean)
stripchart(bar_profile ~ stage_group, data = data_clean, vertical = TRUE,
           method = "jitter", pch = 16, add = TRUE)

# Numbers reported in Section 4.2
# Financing ratings by stage group (how many rated it "very" (4) or "extremely" (5))
table(data_clean$bar_sufficient_financing, data_clean$stage_group)
# Median rating of uncertainty about constraining regulations by region and stage group
tapply(data_clean$bar_uncertainty_constraining_regulations,
       list(data_clean$region, data_clean$stage_group), median, na.rm = TRUE)

#' *Figure 2: answers to the seven barriers, early vs advanced*
# Long format: one row per project and barrier
plot_data <- pivot_longer(data_clean[c("stage_group", early_bar, late_bar)],
                          cols = -stage_group,
                          names_to = "barrier", values_to = "rating")
plot_data <- plot_data[!is.na(plot_data$rating), ]

# Same order as Table 2: highest mean first, ties broken by % very or extremely
bar_mean  <- sapply(data_clean[c(early_bar, late_bar)], mean, na.rm = TRUE)
bar_high  <- sapply(data_clean[c(early_bar, late_bar)], function(x) mean(x >= 4, na.rm = TRUE))
bar_order <- c(early_bar, late_bar)[order(-bar_mean, -bar_high)]

plot_data$barrier <- factor(plot_data$barrier, levels = bar_order,
                            labels = short_labels[bar_order])
plot_data$rating  <- factor(plot_data$rating, levels = 1:5,
                            labels = c("Not at all", "Slightly", "Moderately",
                                       "Very", "Extremely"))

# Number of projects that rated each barrier, per stage group (for the caption)
table(plot_data$barrier, plot_data$stage_group)

# Panel titles with the number of projects per stage group, e.g. "Early (n = 19)"
n_group <- table(data_clean$stage_group)
stage_labels <- c(early    = paste0("Early (n = ", n_group["early"], ")"),
                  advanced = paste0("Advanced (n = ", n_group["advanced"], ")"))

# One blue from light (not at all) to dark (extremely)
severity_colours <- c("#84b9f3", "#519ced", "#257de0", "#1b64be", "#0e3d7e")

ggplot(plot_data, aes(y = barrier, fill = rating)) +
  geom_bar(position = position_fill(reverse = TRUE), colour = "white", width = 0.7) +
  facet_wrap(~ stage_group, labeller = as_labeller(stage_labels)) +
  scale_y_discrete(limits = rev(levels(plot_data$barrier))) +
  scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_fill_manual(values = severity_colours) +
  labs(x = "Share of projects", y = NULL, fill = "Barrier rating") +
  thesis_theme +
  theme(panel.spacing = unit(2, "lines")) +
  guides(fill = guide_legend(nrow = 1))

ggsave("H1_barriers_by_stage.png", width = 8, height = 4.5, dpi = 300, bg = "white")


#' ### Hypothesis test
# Mann-Whitney U test / Wilcoxon test with two groups: Do the groups differ? Early vs advanced
# exact = FALSE because many people gave the same answers (ties) -> uses stand. approx.
(h1 <- wilcox.test(bar_profile ~ stage_group, data = data_clean, exact = FALSE))

# Effect size
rank_biserial(bar_profile ~ stage_group, data = data_clean)

# Is there a difference in the 7 barriers? (with Holm correction bc otherwise more chance of a false positive: 1-(0.95^7)... so finding an effect bc we tested so many times).
# Comparing the median of the early vs the advanced projects per barrier
tab1 <- data.frame(item = c(early_bar, late_bar), median_early = NA, median_advanced = NA, effect_size = NA, CI_low = NA, CI_high = NA, p = NA)    # table with 7 barrier rows and 7 columns

# Fill each row: medians per stage group, rank-biserial r with its 95% CI, Wilcoxon p-value
for (i in 1:7) {
  f   <- as.formula(paste(tab1$item[i], "~ stage_group"))
  med <- tapply(data_clean[[tab1$item[i]]], data_clean$stage_group, median, na.rm = TRUE)
  rb  <- rank_biserial(f, data = data_clean)
  
  tab1$median_early[i]    <- med["early"]
  tab1$median_advanced[i] <- med["advanced"]
  tab1$effect_size[i]     <- rb$r_rank_biserial
  tab1$CI_low[i]          <- rb$CI_low
  tab1$CI_high[i]         <- rb$CI_high
  tab1$p[i]               <- wilcox.test(f, data = data_clean, exact = FALSE)$p.value
}

# Barrier ratings ("To what extent have the following issues acted as barriers?"):
# 1 = Not at all, 2 = Slightly, 3 = Moderately, 4 = Very, 5 = Extremely
# positive effect size means: early projects rated this barrier as a bigger barrier than advanced projects
# negative effect size means: advanced projects rated it as a bigger barrier
tab1$p_holm <- p.adjust(tab1$p, method = "holm")                      # corrects all 7 p-values and inserts it into new column p_holm
knitr::kable(tab1, digits = 2, col.names = c("Barrier", "Median early", "Median advanced", "effect size", "CI low", "CI high", "p", "p (Holm)"))

# Permutation version of the Mann-Whitney test on the profile score
# Shuffles early and advanced labels randomly among the 41 projects 10000 times and recomputes the group difference after each shuffle. That shows how large differences get by chance.
# Good bc it doesn't rely on the large-sample approximation that exact = FALSE uses.
set.seed(1001)
wilcox_test(bar_profile ~ stage_group, data = data_clean, distribution = approximate(nresample = 10000))
# Matches normal test, so the conclusion holds

#' ### Robustness check: other ways of grouping the stages
# (A) Two groups, split at validation instead of at the first credits
data_clean$stage_valid <- ifelse(data_clean$stage %in% c("Under verification", "Issuing carbon removal credits (active)"), "after", "before")
data_clean$stage_valid <- factor(data_clean$stage_valid, levels = c("before", "after"))
table(data_clean$stage_valid)
wilcox.test(bar_profile ~ stage_valid, data = data_clean, exact = FALSE)
rank_biserial(bar_profile ~ stage_valid, data = data_clean)

# (B) Three groups
data_clean$stage3 <- "listed or registered"
data_clean$stage3[data_clean$stage == "Under verification"] <- "under verification"
data_clean$stage3[data_clean$stage == "Issuing carbon removal credits (active)"] <- "issuing credits"
data_clean$stage3 <- factor(data_clean$stage3, levels = c("listed or registered", "under verification", "issuing credits"))
table(data_clean$stage3)
tapply(data_clean$bar_profile, data_clean$stage3, median)
kruskal.test(bar_profile ~ stage3, data = data_clean)
set.seed(1)
rank_epsilon_squared(bar_profile ~ stage3, data = data_clean, alternative = "two.sided")


# ===========================================================================
#' ## 5. H2: credit-revenue uncertainty and revenue stacking
# ===========================================================================

#' *H2: The greater the perceived uncertainty around receiving carbon-credit revenue, the more developers emphasize revenue stacking as necessary for financing.*

#' ### Data preparation
names(data_clean)[56:61]

# Add a column to data_clean which gives the number of revenue sources used besides carbon credits (without grants and offtake agreements)
data_clean$n_revenue_sources <- 0
for (i in c(56, 57, 60, 61)) {
  data_clean$n_revenue_sources <- data_clean$n_revenue_sources + grepl("Minor|Significant|Dominant", data_clean[[i]])
}
table(data_clean$n_revenue_sources)

# Share of revenue from carbon credits as ordered groups (put into data prep but is only needed in data description)
data_clean$credit_share <- factor(data_clean$credit_share,
                                  levels = c("None (0%)", "Minor (&lt;25%)", "Significant (25-50%)", "Dominant (&gt;50%)"),
                                  labels = c("None (0%)", "Minor (<25%)", "Significant (25-50%)", "Dominant (>50%)"))

#' ### Data description
# Uncertainty about future carbon credit revenue: 1 = Not at all, 2 = Slightly, 3 = Moderately, 4 = Very, 5 = Extremely
table(data_clean$credit_revenue_uncertainty, useNA = "ifany")
# Importance of revenue stacking: 1 = Not important, 2 = Slightly important, 3 = Moderately important, 4 = Important, 5 = Very important
table(data_clean$revenue_stacking_importance, useNA = "ifany")
# Number of revenue sources besides carbon credits: top row = number of sources, bottom row = number of projects
table(data_clean$n_revenue_sources)
# Cross table: rows = uncertainty (1-5, scale above), columns = importance of stacking (1-5, scale above)
table(data_clean$credit_revenue_uncertainty, data_clean$revenue_stacking_importance)

plot(jitter(data_clean$credit_revenue_uncertainty), jitter(data_clean$revenue_stacking_importance),
     xlab = "Uncertainty about credit revenue (1-5)", ylab = "Importance of revenue stacking (1-5)", pch = 16)

# Uncertainty and importance of revenue stacking by how much of a project's revenue comes from carbon credits (None 0%, Minor <25%, Significant 25-50%, Dominant >50%).
# For each group: number of projects (n) and median answers
table(data_clean$credit_share, useNA = "ifany")

# Table: n and medians of uncertainty and stacking importance per carbon-credit revenue share
tab2 <- data.frame(
  credit_share = names(table(data_clean$credit_share)),
  n = as.vector(table(data_clean$credit_share)),
  median_uncertainty = tapply(data_clean$credit_revenue_uncertainty, data_clean$credit_share, median),
  median_stacking_importance = tapply(data_clean$revenue_stacking_importance, data_clean$credit_share, median),
  row.names = NULL
)

knitr::kable(tab2, digits = 1,
             col.names = c("Credit share", "n", "Median uncertainty", "Median stacking importance"))

#' ### Hypothesis test
# Two-sided Spearman rank correlation, x: uncertainty about credit revenue, y: importance of revenue stacking
(h2 <- cor.test(data_clean$credit_revenue_uncertainty, data_clean$revenue_stacking_importance, method = "spearman", exact = FALSE))
spearman_ci(data_clean$credit_revenue_uncertainty, data_clean$revenue_stacking_importance)

#' ### Exploratory analysis
# x: uncertainty, y: number of revenue sources actually used
cor.test(data_clean$credit_revenue_uncertainty, data_clean$n_revenue_sources, method = "spearman", exact = FALSE)
spearman_ci(data_clean$credit_revenue_uncertainty, data_clean$n_revenue_sources)
# Convergent validity check: x: number of sources, y: importance of stacking
cor.test(data_clean$n_revenue_sources, data_clean$revenue_stacking_importance, method = "spearman", exact = FALSE)
spearman_ci(data_clean$n_revenue_sources, data_clean$revenue_stacking_importance)

# Ceiling effect: how many gave stacking the top rating (5 = very important)
sum(data_clean$revenue_stacking_importance == 5, na.rm = TRUE)

# Permutation version of the Spearman test
set.seed(1001)
spearman_test(revenue_stacking_importance ~ credit_revenue_uncertainty, data = data_clean, distribution = approximate(nresample = 10000))
# Matches normal test, so the conclusion holds


# ===========================================================================
#' ## 6. H3: regulatory clarity and barriers
# ===========================================================================

#' *H3: Lower perceived regulatory clarity is associated with higher perceived barriers to project development.*

#' ### Data description
# "The policy, regulatory, standards, and certification requirements affecting my project are clear":
# 1 = Strongly disagree, 2 = Disagree, 3 = Neither agree nor disagree, 4 = Agree, 5 = Strongly agree
table(data_clean$policy_clarity, useNA = "ifany")
# "Policy and regulatory uncertainty increases the development risk of my project": same agreement scale (1-5) (2 is missing because nobody chose it)
table(data_clean$uncertainty_increases_risk, useNA = "ifany")

# Ceiling effect: how many agree or strongly agree (4 or 5)
sum(data_clean$uncertainty_increases_risk >= 4, na.rm = TRUE)

#' ### Hypothesis test
# Two-sided Spearman rank correlation, x: policy clarity, y: barrier uncertainty about future supporting policies
(h3_support <- cor.test(data_clean$policy_clarity, data_clean$bar_uncertainty_policy_support, method = "spearman", exact = FALSE))
spearman_ci(data_clean$policy_clarity, data_clean$bar_uncertainty_policy_support)
# Two-sided Spearman, x: policy clarity, y: barrier uncertainty about future constraining regulations
(h3_constrain <- cor.test(data_clean$policy_clarity, data_clean$bar_uncertainty_constraining_regulations, method = "spearman", exact = FALSE))
spearman_ci(data_clean$policy_clarity, data_clean$bar_uncertainty_constraining_regulations)

# Holm correction
p.adjust(c(h3_support$p.value, h3_constrain$p.value), method = "holm")

# Secondary tests (Two-sided Spearman rank correlation with Holm correction)
# x: policy clarity, y: MRV barrier
(h3_mrv <- cor.test(data_clean$policy_clarity, data_clean$bar_mrv, method = "spearman", exact = FALSE))
spearman_ci(data_clean$policy_clarity, data_clean$bar_mrv)
# x: policy clarity, y: certification and registration barrier
(h3_cert <- cor.test(data_clean$policy_clarity, data_clean$bar_certification_or_registry_compliance, method = "spearman", exact = FALSE))
spearman_ci(data_clean$policy_clarity, data_clean$bar_certification_or_registry_compliance)

# Holm correction
p.adjust(c(h3_cert$p.value, h3_mrv$p.value), method = "holm")

#' ### Exploratory analysis (not planned, so not part of the Holm correction)
# x: policy clarity, y: permits and regulatory approvals barrier
(h3_permits <- cor.test(data_clean$policy_clarity, data_clean$bar_permits_and_regulatory_approvals, method = "spearman", exact = FALSE))
spearman_ci(data_clean$policy_clarity, data_clean$bar_permits_and_regulatory_approvals)


# ===========================================================================
#' ## 7. H4: VCM revenue and public policy support
# ===========================================================================

#' *H4: Project developers do not consider VCM revenues sufficient to support investment decisions without complementary public policy support.*

#' ### Data description
# All four questions: 1 = Strongly disagree, 2 = Disagree, 3 = Neither agree nor disagree, 4 = Agree, 5 = Strongly agree
table(data_clean$vcm_sufficient, useNA = "ifany")
table(data_clean$vcm_needed, useNA = "ifany")
table(data_clean$combination_policy_VCM, useNA = "ifany")
table(data_clean$more_policy, useNA = "ifany")

# Neutral answers (3), which the Wilcoxon test drops: one number per statement
sapply(data_clean[c("vcm_sufficient", "vcm_needed", "combination_policy_VCM", "more_policy")],
       function(x) sum(x == 3, na.rm = TRUE))

#' *Figure 3: agreement with four statements on the VCM and public policy*
# Plot for perceived sufficiency of voluntary carbon market revenue and the need for complementary public policy support
h4_items <- c("vcm_sufficient", "vcm_needed", "combination_policy_VCM", "more_policy")

# Long format: one row per project and statement
plot_h4 <- pivot_longer(data_clean[h4_items], cols = everything(),
                        names_to = "statement", values_to = "answer")
plot_h4 <- plot_h4[!is.na(plot_h4$answer), ]

# Labels for the answers and the statements
plot_h4$answer <- factor(plot_h4$answer, levels = 1:5,
                         labels = c("Strongly disagree", "Disagree", "Neither agree nor disagree",
                                    "Agree", "Strongly agree"))
plot_h4$statement <- factor(plot_h4$statement, levels = h4_items,
                            labels = c("VCMs provide sufficient revenue\nto support investment decisions",
                                       "Without VCMs, my project would not\nhave been financially viable",
                                       "A combination of public policy support and\ncarbon market revenues is necessary",
                                       "Additional public policy support is\nnecessary for large-scale deployment"))

ggplot(plot_h4, aes(y = statement, fill = answer)) +
  geom_bar(position = position_fill(reverse = TRUE), colour = "white", width = 0.7) +
  scale_y_discrete(limits = rev(levels(plot_h4$statement))) +
  scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_fill_manual(values = c("#e66101", "#fdb863", "#d9d9d9", "#92c5de", "#0571b0")) +
  labs(x = paste0("Share of projects (n = ", nrow(data_clean), ")"), y = NULL, fill = NULL) +
  thesis_theme +
  guides(fill = guide_legend(nrow = 1))

ggsave("H4_VCM_and_policy_statements.png", width = 8, height = 3.6, dpi = 300, bg = "white")

#' ### Hypothesis test
# Two-sided one-sample Wilcoxon signed-rank test against 3 (neither agree nor disagree: these answers are dropped by the test)
# Sufficiency: "VCMs provide sufficient revenue to support investment decisions"
(h4_sufficient <- wilcox.test(data_clean$vcm_sufficient, mu = 3, exact = FALSE))
rank_biserial(data_clean$vcm_sufficient, mu = 3)
median(data_clean$vcm_sufficient, na.rm = TRUE)

# Secondary tests
# Viability: "Without VCMs, my project would not have been financially viable"
(h4_viable <- wilcox.test(data_clean$vcm_needed, mu = 3, exact = FALSE))
rank_biserial(data_clean$vcm_needed, mu = 3)
# Combination: "A combination of public policy support and carbon market revenues is necessary"
(h4_combination <- wilcox.test(data_clean$combination_policy_VCM, mu = 3, exact = FALSE))
rank_biserial(data_clean$combination_policy_VCM, mu = 3)
# More policy: "Additional public policy support is necessary for large-scale deployment"
(h4_policy <- wilcox.test(data_clean$more_policy, mu = 3, exact = FALSE))
rank_biserial(data_clean$more_policy, mu = 3)
# Holm correction over the three secondary tests
p.adjust(c(h4_viable$p.value, h4_combination$p.value, h4_policy$p.value), method = "holm")

#' ### Exploratory: usefulness of support programs (Q17)
# Europe: columns 65-69, U.S.: 72-76
for (i in c(65:69, 72:76)) {
  cat(names(data_clean)[i], "\n")
  print(table(data_clean[[i]]))
}


# ===========================================================================
#' ## 8. Table D3: all tests with effect sizes and 95% CIs
# ===========================================================================

d <- data_clean

# One row for a rank test (Mann-Whitney or Wilcoxon signed-rank) with rank-biserial r
rb_row <- function(hyp, type, family, comparison, test, stat, rb, p) {
  data.frame(Hypothesis = hyp, Type = type, family = family, Comparison = comparison,
             Test = test, Statistic = round(unname(stat), 1), Effect = "r_rb",
             Estimate = rb$r_rank_biserial, CI_low = rb$CI_low, CI_high = rb$CI_high, p = p)
}
# One row for a Spearman correlation with Fisher z CI (uses spearman_ci from the setup)
rho_row <- function(hyp, type, family, comparison, x, y) {
  ci <- spearman_ci(x, y)
  data.frame(Hypothesis = hyp, Type = type, family = family, Comparison = comparison,
             Test = "Spearman", Statistic = NA, Effect = "\u03c1",
             Estimate = unname(ci["rho"]), CI_low = unname(ci["CI_low"]), CI_high = unname(ci["CI_high"]),
             p = cor.test(x, y, method = "spearman", exact = FALSE)$p.value)
}

# H1: main test and the seven barriers (family = tests Holm-corrected together; NA = none)
rows <- list(rb_row("H1", "Main", NA, "Barrier profile score, early vs. advanced", "Mann-Whitney U",
                    h1$statistic, rank_biserial(bar_profile ~ stage_group, data = d), h1$p.value))
for (i in 1:7) {
  item <- c(early_bar, late_bar)[i]
  f <- as.formula(paste(item, "~ stage_group"))
  w <- wilcox.test(f, data = d, exact = FALSE)
  rows[[length(rows) + 1]] <- rb_row("H1", "Item level", "H1 items", paste0(short_labels[[item]], ", early vs. advanced"),
                                     "Mann-Whitney U", w$statistic, rank_biserial(f, data = d), w$p.value)
}

# H1 robustness: other ways of grouping the stages (groups defined in Section 4; not Holm-corrected)
w_valid <- wilcox.test(bar_profile ~ stage_valid, data = d, exact = FALSE)
rows[[length(rows) + 1]] <- rb_row("H1", "Robustness", NA, "Barrier profile score, before vs. after validation",
                                   "Mann-Whitney U", w_valid$statistic,
                                   rank_biserial(bar_profile ~ stage_valid, data = d), w_valid$p.value)
kw <- kruskal.test(bar_profile ~ stage3, data = d)
set.seed(1)
eps <- rank_epsilon_squared(bar_profile ~ stage3, data = d, alternative = "two.sided")
rows[[length(rows) + 1]] <- data.frame(Hypothesis = "H1", Type = "Robustness", family = NA,
                                       Comparison = "Barrier profile score, listed or registered vs. under verification vs. issuing credits",
                                       Test = "Kruskal-Wallis", Statistic = round(unname(kw$statistic), 2), Effect = "\u03b5\u00b2",
                                       Estimate = eps$rank_epsilon_squared, CI_low = eps$CI_low, CI_high = eps$CI_high,
                                       p = kw$p.value)

# H2 and H3
rows <- c(rows, list(
  rho_row("H2", "Main", NA, "Credit-revenue uncertainty x importance of stacking", d$credit_revenue_uncertainty, d$revenue_stacking_importance),
  rho_row("H2", "Exploratory", NA, "Credit-revenue uncertainty x number of other revenue sources", d$credit_revenue_uncertainty, d$n_revenue_sources),
  rho_row("H2", "Exploratory", NA, "Number of other revenue sources x importance of stacking", d$n_revenue_sources, d$revenue_stacking_importance),
  rho_row("H3", "Main", "H3 main", "Clarity x uncertainty: supporting policies", d$policy_clarity, d$bar_uncertainty_policy_support),
  rho_row("H3", "Main", "H3 main", "Clarity x uncertainty: constraining regulations", d$policy_clarity, d$bar_uncertainty_constraining_regulations),
  rho_row("H3", "Secondary", "H3 secondary", "Clarity x MRV", d$policy_clarity, d$bar_mrv),
  rho_row("H3", "Secondary", "H3 secondary", "Clarity x certification/registry", d$policy_clarity, d$bar_certification_or_registry_compliance),
  rho_row("H3", "Exploratory", NA, "Clarity x permits", d$policy_clarity, d$bar_permits_and_regulatory_approvals)
))

# H4: four statements against the neutral midpoint 3
h4_labels <- c(vcm_sufficient         = "VCMs provide sufficient revenue",
               vcm_needed             = "Without VCMs not financially viable",
               combination_policy_VCM = "Combination of policy and VCM necessary",
               more_policy            = "More public policy support necessary")
for (v in names(h4_labels)) {
  w    <- wilcox.test(d[[v]], mu = 3, exact = FALSE)
  main <- v == "vcm_sufficient"
  rows[[length(rows) + 1]] <- rb_row("H4", ifelse(main, "Main", "Secondary"), ifelse(main, NA, "H4 secondary"),
                                     h4_labels[[v]], "Wilcoxon signed-rank vs. 3",
                                     w$statistic, rank_biserial(d[[v]], mu = 3), w$p.value)
}

tab3 <- do.call(rbind, rows)

# Holm correction within each family
tab3$p_holm <- NA
for (fam in unique(na.omit(tab3$family))) {
  sel <- which(tab3$family == fam)
  tab3$p_holm[sel] <- p.adjust(tab3$p[sel], method = "holm")
}

# Format for Word
fmt_p <- function(p) ifelse(is.na(p), "–", ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p)))
tab3_out <- data.frame(Hypothesis = tab3$Hypothesis,
                       Type       = tab3$Type,
                       Comparison = tab3$Comparison,
                       Test       = tab3$Test,
                       Statistic  = ifelse(is.na(tab3$Statistic), "–", as.character(tab3$Statistic)),
                       Effect     = sprintf("%s = %.2f [%.2f, %.2f]", tab3$Effect, tab3$Estimate, tab3$CI_low, tab3$CI_high),
                       p          = fmt_p(tab3$p),
                       p_holm     = fmt_p(tab3$p_holm))
names(tab3_out) <- c("Hypothesis", "Type", "Comparison", "Test", "Statistic",
                     "Effect size [95% CI]", "p", "p (Holm)")
knitr::kable(tab3_out, row.names = FALSE)
save_as_docx(autofit(flextable(tab3_out)), path = "TableD3_tests.docx")


# ===========================================================================
#' ## 9. Differences between Europe and the US
# ===========================================================================

# Mann-Whitney U test per item, not corrected
items <- c(early_bar, late_bar, "credit_revenue_uncertainty", "revenue_stacking_importance",
           "policy_clarity", "uncertainty_increases_risk",
           "vcm_sufficient", "vcm_needed", "combination_policy_VCM", "more_policy")
region_tab <- data.frame(item = items, high_Europe = NA, high_US = NA, p = NA)
for (i in seq_along(items)) {
  x <- data_clean[[items[i]]]
  region_tab$high_Europe[i] <- mean(x[data_clean$region == "Europe"] >= 4, na.rm = TRUE) * 100
  region_tab$high_US[i]     <- mean(x[data_clean$region == "United States (US)"] >= 4, na.rm = TRUE) * 100
  region_tab$p[i] <- wilcox.test(as.formula(paste(items[i], "~ region")), data = data_clean, exact = FALSE)$p.value
}
knitr::kable(region_tab, digits = 2, col.names = c("Item", "% rating 4-5, Europe", "% rating 4-5, U.S.", "p"))