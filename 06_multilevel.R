# ============================================================
# 06_multilevel.R
# Pollster House Effects — Multilevel Model
# ============================================================
# Fits a multilevel model to estimate each pollster's
# systematic deviation from the consensus (house effect).
#
# Model specification:
#   vote_share ~ party + days_ago + (1 | pollster)
#
# Fixed effects:
#   party    — captures the baseline share for each party
#   days_ago — captures any trend over the 30-day window
#
# Random effects:
#   (1 | pollster) — each pollster's random intercept,
#   i.e. their systematic deviation from the average
#   across all parties. This is the house effect estimate.
#
# The model automatically shrinks house effect estimates
# toward zero for pollsters with fewer polls (partial
# pooling), making it more robust than simple subtraction.
#
# Requires: lme4
# install.packages("lme4")
# ============================================================

library(tidyverse)
library(here)
library(lme4)
library(ggplot2)

# ============================================================
# SECTION 1: LOAD DATA
# ============================================================

polls <- read.csv(here("output", "polls_2026_clean_30d.csv")) %>%
  mutate(
    end_date   = as.Date(end_date),
    start_date = as.Date(start_date)
  )

clusters <- read.csv(here("output", "cluster_assignments.csv"))

polls <- polls %>%
  left_join(clusters, by = "org")

today  <- max(polls$end_date)
lambda <- 0.04

polls <- polls %>%
  mutate(days_ago = as.numeric(today - end_date))

cat(sprintf("Polls loaded: %d\n", nrow(polls)))
cat(sprintf("Pollsters: %d\n", n_distinct(polls$org)))
cat(sprintf("Date range: %s to %s\n\n",
            format(min(polls$end_date)),
            format(max(polls$end_date))))


# ============================================================
# SECTION 2: RESHAPE TO LONG FORMAT
# ============================================================
# The model needs one row per poll x party combination.
# We include the main parties only — SNP and PC are excluded
# as they are only meaningful in Scotland and Wales
# respectively and will distort GB-wide house effect estimates.

party_cols <- c("Lab", "Con", "LD", "Grn", "Ref")

party_labels <- c(
  "Lab" = "Labour",
  "Con" = "Conservative",
  "LD"  = "Lib Dem",
  "Grn" = "Green",
  "Ref" = "Reform"
)

polls_long <- polls %>%
  select(org, cluster, days_ago, N, all_of(party_cols)) %>%
  pivot_longer(
    cols      = all_of(party_cols),
    names_to  = "party",
    values_to = "vote_share"
  ) %>%
  filter(!is.na(vote_share)) %>%
  mutate(
    party    = factor(party, levels = party_cols),
    pollster = factor(org)
  )

cat(sprintf("Long format rows: %d\n", nrow(polls_long)))
cat(sprintf("Observations per party:\n"))
polls_long %>% count(party) %>% print()
cat("\n")


# ============================================================
# SECTION 3: FIT MULTILEVEL MODEL
# ============================================================
# party is a fixed effect — captures baseline share per party
# days_ago is a fixed effect — captures trend over window
# (1 | pollster) is a random intercept per pollster
#
# The random intercept captures each pollster's overall
# tendency to read higher or lower than the consensus,
# averaged across all parties.

cat("Fitting multilevel model...\n\n")

model <- lmer(
  vote_share ~ party + days_ago + (1 | pollster),
  data = polls_long,
  REML = TRUE
)

cat("Model summary:\n")
print(summary(model))
cat("\n")


# ============================================================
# SECTION 4: EXTRACT HOUSE EFFECTS
# ============================================================
# The random intercepts from the model are each pollster's
# estimated house effect — their systematic deviation from
# the consensus, shrunk toward zero based on how many polls
# they contributed.

random_effects <- ranef(model)$pollster %>%
  rownames_to_column("org") %>%
  rename(house_effect = `(Intercept)`) %>%
  mutate(house_effect = round(house_effect, 2)) %>%
  left_join(
    polls %>%
      group_by(org, cluster) %>%
      summarise(n_polls = n(), .groups = "drop"),
    by = "org"
  ) %>%
  arrange(desc(house_effect))

cat("-------------------------------------------------------\n")
cat("Pollster house effects (random intercepts):\n")
cat("Positive = systematically higher than consensus\n")
cat("Negative = systematically lower than consensus\n")
cat("-------------------------------------------------------\n\n")
print(random_effects)
cat("\n")

# Variance components — how much of total variance is
# explained by pollster vs residual
var_components <- as.data.frame(VarCorr(model))

cat("-------------------------------------------------------\n")
cat("Variance components:\n")
cat("-------------------------------------------------------\n\n")
print(var_components)

pollster_var  <- var_components$vcov[1]
residual_var  <- var_components$vcov[2]
icc_model     <- round(pollster_var / (pollster_var + residual_var), 3)
cat(sprintf("\nIntraclass correlation (ICC): %.3f\n", icc_model))
cat(sprintf("%.1f%% of variance is between pollsters\n\n",
            icc_model * 100))


# ============================================================
# SECTION 5: COMPARE MODEL VS SIMPLE HOUSE EFFECTS
# ============================================================
# Compare the model-estimated house effects to the simple
# subtraction approach from Stage 5 (YouGov vs cluster avg).
# If they agree, that validates both approaches.

# Simple house effect: pollster mean vs overall mean
simple_house_effects <- polls_long %>%
  group_by(org) %>%
  summarise(
    mean_share = mean(vote_share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    overall_mean        = mean(mean_share),
    simple_house_effect = round(mean_share - overall_mean, 2)
  ) %>%
  select(org, simple_house_effect)

comparison <- random_effects %>%
  left_join(simple_house_effects, by = "org") %>%
  select(org, cluster, n_polls, house_effect, simple_house_effect) %>%
  arrange(desc(abs(house_effect)))

cat("-------------------------------------------------------\n")
cat("Model vs simple house effects:\n")
cat("house_effect = model estimate (shrunk)\n")
cat("simple_house_effect = raw deviation from mean\n")
cat("-------------------------------------------------------\n\n")
print(comparison)
cat("\n")

# YouGov specifically
yougov_he <- comparison %>%
  filter(str_detect(tolower(org), "yougov"))

cat("YouGov house effect:\n")
cat(sprintf("  Model estimate:  %+.2f pp\n",
            yougov_he$house_effect))
cat(sprintf("  Simple estimate: %+.2f pp\n\n",
            yougov_he$simple_house_effect))

write_csv(random_effects, here("output", "house_effects_model.csv"))
write_csv(comparison,     here("output", "house_effects_comparison.csv"))
cat("Saved: output/house_effects_model.csv\n")
cat("Saved: output/house_effects_comparison.csv\n\n")


# ============================================================
# SECTION 6: VISUALISATION
# ============================================================

party_colours <- c(
  "Labour"       = "#E4003B",
  "Conservative" = "#0087DC",
  "Lib Dem"      = "#FAA61A",
  "Green"        = "#02A95B",
  "Reform"       = "#12B6CF"
)

# --- Figure 1: House effects by pollster --------------------
# Bar chart showing each pollster's random intercept.
# Coloured by cluster so panel family groupings are visible.

cluster_colours <- c(
  "1" = "#2C7BB6",
  "2" = "#D7191C",
  "3" = "#1A9850",
  "4" = "#F46D43"
)

p1 <- random_effects %>%
  mutate(
    org           = fct_reorder(org, house_effect),
    cluster_label = paste0("Cluster ", cluster),
    yougov        = str_detect(tolower(org), "yougov")
  ) %>%
  ggplot(aes(x = house_effect, y = org,
             fill = as.character(cluster))) +
  geom_col(alpha = 0.85) +
  geom_vline(xintercept = 0, linewidth = 0.8, colour = "grey20") +
  geom_text(aes(label = sprintf("%+.2f", house_effect),
                hjust = ifelse(house_effect >= 0, -0.2, 1.2)),
            size = 3.2, fontface = "bold") +
  scale_fill_manual(values = cluster_colours,
                    name   = "Cluster",
                    labels = c("1" = "Cluster 1",
                               "2" = "Cluster 2",
                               "3" = "Cluster 3",
                               "4" = "Cluster 4")) +
  scale_x_continuous(limits = c(-3, 3),
                     labels = function(x) paste0(x, " pp")) +
  labs(
    title    = "Pollster House Effects — Multilevel Model",
    subtitle = paste0(
      "Random intercepts from lmer(vote_share ~ party + days_ago + (1 | pollster))\n",
      "+ve = systematically higher than consensus | ",
      "-ve = systematically lower"),
    x        = "House effect (percentage points)",
    y        = NULL,
    caption  = paste0(
      "Estimates shrunk toward zero for pollsters with fewer polls (partial pooling).\n",
      "Based on Lab, Con, LD, Green, Reform vote shares. Last 30 days of 2026 polling.")
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(colour = "grey40", size = 9),
    plot.caption       = element_text(colour = "grey50", size = 8),
    legend.position    = "right",
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_blank()
  )

ggsave(here("output", "fig_house_effects.png"),
       plot = p1, width = 10, height = 6, dpi = 300)
cat("Saved: output/fig_house_effects.png\n")


# --- Figure 2: Model vs simple house effects ----------------
# Scatter plot — if points fall on the diagonal, model and
# simple estimates agree. Points off the diagonal are
# pollsters where shrinkage has made a meaningful difference
# (typically those with only 1 poll).

p2 <- comparison %>%
  mutate(yougov = str_detect(tolower(org), "yougov")) %>%
  ggplot(aes(x = simple_house_effect,
             y = house_effect,
             colour = as.character(cluster),
             size   = n_polls)) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", colour = "grey50") +
  geom_point(alpha = 0.85) +
  geom_text(aes(label = org),
            vjust = -0.8, size = 2.8, show.legend = FALSE) +
  scale_colour_manual(values = cluster_colours,
                      name   = "Cluster") +
  scale_size_continuous(name = "Polls", range = c(3, 7)) +
  labs(
    title    = "Model vs Simple House Effect Estimates",
    subtitle = "Points on dashed line = model and simple estimates agree | Off-diagonal = shrinkage effect",
    x        = "Simple house effect (raw deviation from mean)",
    y        = "Model house effect (shrunk estimate)",
    caption  = "Shrinkage pulls estimates toward zero for pollsters with fewer polls"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(colour = "grey40", size = 9),
    plot.caption     = element_text(colour = "grey50", size = 8),
    panel.grid.minor = element_blank()
  )

ggsave(here("output", "fig_house_effects_comparison.png"),
       plot = p2, width = 9, height = 7, dpi = 300)
cat("Saved: output/fig_house_effects_comparison.png\n\n")


