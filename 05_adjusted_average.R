# ============================================================
# 05_adjusted_average.R
# Cluster-Adjusted Polling Average — Part 3
# ============================================================
# Builds on the cluster assignments from 04_clustering.R
# to produce two adjusted polling averages that correct for
# panel overlap between pollsters:
#
#   1. Cluster-weighted average — average within each cluster
#      first, then average across clusters equally. Pollsters
#      sharing a panel no longer get disproportionate weight.
#
#   2. Effective N adjustment — within each cluster, correlated
#      polls contribute less independent information than their
#      raw sample sizes suggest. We down-weight using the
#      intra-cluster correlation (ICC).
#
# Then compares both adjusted averages to:
#   - The naive combined weighted average from Part 1
#   - YouGov's most recent poll
# ============================================================

library(tidyverse)
library(here)
library(ggplot2)
library(forcats)



polls <- read.csv(here("output", "polls_2026_clean_30d.csv")) %>%
  mutate(
    end_date   = as.Date(end_date),
    start_date = as.Date(start_date)
  )

clusters <- read.csv(here("output", "cluster_assignments.csv"))


# Join cluster assignments to polls
polls <- polls %>%
  left_join(clusters %>% mutate(org = gsub(" \\(.*\\)", "", org)), by = "org")

# Check all polls have a cluster
missing_cluster <- polls %>% filter(is.na(cluster))
if (nrow(missing_cluster) > 0) {
  cat(sprintf("WARNING: %d polls have no cluster assignment:\n",
              nrow(missing_cluster)))
  print(missing_cluster %>% select(org, end_date))
  cat("\n")
}

polls <- polls %>% 
  filter(!is.na(cluster))

# ============================================================
# SECTION 2: PARTY SETUP
# ============================================================

party_cols <- c("Lab", "Con", "LD", "Grn", "SNP", "PC", "Ref")

party_colours <- c(
  "Labour"       = "#E4003B",
  "Conservative" = "#0087DC",
  "Lib Dem"      = "#FAA61A",
  "Green"        = "#02A95B",
  "SNP"          = "#FDF38E",
  "Reform"       = "#12B6CF",
  "SNP"          = "#FDF38E",
  "Plaid Cymru"  = "#3F8428"
)

party_labels <- c(
  "Lab" = "Labour",
  "Con" = "Conservative",
  "LD"  = "Lib Dem",
  "Grn" = "Green",
  "SNP" = "SNP",
  "PC"  = "Plaid Cymru",
  "Ref" = "Reform"
)

# ============================================================
# SECTION 3: NAIVE WEIGHTED AVERAGE (BASELINE FROM PART 1)
# ============================================================
# Replicates the combined recency + sample-size weighted
# average from 02_averages_30d.R as the baseline to compare
# the adjusted averages against.

today  <- max(polls$end_date)
lambda <- 0.04
n_cap  <- quantile(polls$N, 0.90, na.rm = TRUE)

weighted_avg <- function(x, w) {
  valid <- !is.na(x) & !is.na(w)
  if (sum(valid) == 0) return(NA_real_)
  sum(x[valid] * w[valid]) / sum(w[valid])
}

polls <- polls %>%
  mutate(
    days_ago        = as.numeric(today - end_date),
    recency_weight  = exp(-lambda * days_ago),
    n_weight        = pmin(N, n_cap),
    combined_weight = recency_weight * n_weight
  )

naive_avg <- polls %>% 
  summarise(across(all_of(party_cols), ~ round(weighted_avg(., combined_weight), 1))) %>% 
  mutate(method = "Naive weighted average", .before="Lab")

cat("Naive weighted average (baseline):\n")
print(naive_avg)
cat("\n")


# ============================================================
# SECTION 4: CLUSTER-WEIGHTED AVERAGE
# ============================================================
# Step 1: Within each cluster, compute a weighted average
#         using each poll's combined weight
# Step 2: Average across clusters with equal cluster weights
#
# This means a cluster of 4 pollsters gets the same total
# weight as a cluster of 1 pollster — correcting for the
# over-representation of shared-panel groups.


# The within-cluster step still applies recency and sample-
# size weights, so more recent and larger polls within a
# cluster are appropriately emphasised before the clusters
# themselves are equalised.

n_clusters <- n_distinct(na.omit(polls$cluster))
cat(sprintf("Number of clusters: %d\n\n", n_clusters))

# Step 1: Within-cluster weighted average
cluster_avgs <- polls %>%
  filter(!is.na(cluster)) %>%
  group_by(cluster) %>%
  summarise(
    across(all_of(party_cols),
           ~ weighted_avg(., combined_weight)),
    n_polls     = n(),
    n_pollsters = n_distinct(org),
    members     = paste(unique(org), collapse = ", "),
    .groups = "drop"
  )

cat("Within-cluster averages:\n")
print(cluster_avgs %>% select(cluster, members, n_polls, all_of(party_cols)))
cat("\n")

# Step 2: Equal-weight average across clusters
cluster_weighted_avg <- cluster_avgs %>% 
  summarise(across(all_of(party_cols), ~ round(mean(., na.rm = TRUE),1))) %>%
  mutate(method = "Cluster-weighted average", .before = "Lab") 

cat("Cluster-weighted average:\n")
print(cluster_weighted_avg)
cat("\n")


# ============================================================
# SECTION 5: EFFECTIVE N ADJUSTMENT
# ============================================================
# Within a cluster of correlated pollsters, the effective
# independent information is less than the sum of raw N.
# Estimate effective N using the formula:
#
#   n_eff = n_total / (1 + (cluster_size - 1) * ICC)
#
# where ICC is the mean intra-cluster correlation.
# Polls are then weighted by n_eff rather than raw N,
# combined with recency weighting.


# A cluster with only one pollster returns ICC = 0 (no
# correlation possible), leaving that poll's sample size
# unchanged. Higher ICC = more correlated = larger n_eff
# reduction = more down-weighting of that cluster's polls.

# The n_eff weight is then capped at its 90th percentile,
# consistent with the n_cap approach in the naive average,
# before being combined with recency weighting

# Load correlation matrix to get ICC per cluster
# Recalculate from the polls data directly
party_cols_present <- party_cols[party_cols %in% names(polls)]

# Build pollster-level matrix (mean shares per pollster)
pollster_matrix <- polls %>%
  group_by(org, cluster) %>%
  summarise(across(all_of(party_cols_present),
                   ~ mean(., na.rm = TRUE)),
            .groups = "drop")

# Calculate mean intra-cluster correlation per cluster
calc_icc <- function(cluster_id, pm) {
  members <- pm %>% filter(cluster == cluster_id)
  if (nrow(members) < 2) return(0)  # single pollster: no correlation
  mat <- members %>%
    select(all_of(party_cols_present)) %>%
    as.matrix()
  # Correlation between pollsters (rows)
  cor_mat <- cor(t(mat), use = "pairwise.complete.obs")
  # Mean of off-diagonal elements
  upper   <- cor_mat[upper.tri(cor_mat)]
  mean(upper, na.rm = TRUE)
}

cluster_icc <- tibble(
  cluster = unique(pollster_matrix$cluster)
) %>%
  mutate(
    icc         = map_dbl(cluster, calc_icc, pm = polls),
    n_pollsters = map_int(cluster, ~ sum(polls$cluster == .))
  )

cat("Intra-cluster correlations (ICC):\n")
print(cluster_icc)
cat("\n")

# Calculate effective N per poll
polls <- polls %>%
  left_join(cluster_icc %>% select(cluster, icc, n_pollsters),
            by = "cluster") %>%
  mutate(
    n_eff        = N / (1 + (n_pollsters - 1) * icc),
    n_eff_weight = recency_weight * pmin(n_eff, quantile(n_eff, 0.90, na.rm = TRUE))
  )

cat("Effective N vs raw N by cluster:\n")
polls %>%
  group_by(cluster) %>%
  summarise(
    mean_raw_N = round(mean(N), 0),
    mean_n_eff = round(mean(n_eff), 0),
    reduction  = paste0(round((1 - mean(n_eff)/mean(N)) * 100), "%"),
    .groups = "drop"
  ) %>%
  print()
cat("\n")

# Effective N weighted average
eff_n_avg <- polls %>% 
  summarise(across(all_of(party_cols), ~round(weighted_avg(.x, n_eff_weight), 1))) %>%
  mutate(method="Effective N adjusted average", .before="Lab")

cat("Effective N adjusted average:\n")
print(eff_n_avg)
cat("\n")


# ============================================================
# SECTION 6: YOUGOV LATEST POLL
# ============================================================


#Extracts YouGov's single most recent poll from the 30-day
# window to use as a comparator. Treating it as a single
# data point rather than an average makes the house effect
# calculation straightforward: it is simply the difference
# between YouGov's reported share and the cluster-weighted
# consensus for each party.





yougov_latest <- polls %>%
  filter(str_detect(tolower(org), "yougov")) %>%
  arrange(desc(end_date)) %>%
  slice(1)

cat(sprintf("YouGov latest poll: %s\n", format(yougov_latest$end_date)))

yougov_avg <- yougov_latest %>%
  select(all_of(party_cols)) %>%
  mutate(across(everything(), ~ round(., 1))) %>%
  mutate(method = "YouGov (latest poll)", .before = "Lab")


cat("YouGov latest:\n")
print(yougov_avg)
cat("\n")


# ============================================================
# SECTION 7: COMPARISON TABLE
# ============================================================

# Stacks all four estimates (naive, cluster-weighted,
# effective N, YouGov) into a single comparison tibble and
# computes YouGov's house effect as the signed difference
# between its poll and the cluster-weighted average for each
# party. A positive house effect means YouGov reads that
# party higher than the consensus; negative means lower.



comparison <- bind_rows(
  naive_avg,
  cluster_weighted_avg,
  eff_n_avg,
  yougov_avg
)

cat("-------------------------------------------------------\n")
cat("Full comparison — all methods:\n")
cat("-------------------------------------------------------\n\n")
print(comparison %>% select(method, Lab, Con, LD, Grn, Ref, SNP, PC))
cat("\n")

# YouGov house effect vs cluster-weighted average
cat("-------------------------------------------------------\n")
cat("YouGov house effects vs cluster-weighted average:\n")
cat("(positive = YouGov higher than adjusted average)\n")
cat("-------------------------------------------------------\n\n")

house_effects <- tibble(
  party      = party_cols,
  cluster_wt = as.numeric(cluster_weighted_avg[1, party_cols]),
  yougov     = as.numeric(yougov_avg[1, party_cols]),
  house_effect = round(yougov - cluster_wt, 1)
) %>%
  mutate(party_label = party_labels[party]) %>%
  arrange(desc(abs(house_effect)))

print(house_effects %>% select(party_label, cluster_wt, yougov, house_effect))
cat("\n")

write_csv(comparison,    here("output", "adjusted_averages.csv"))
write_csv(house_effects, here("output", "yougov_house_effects.csv"))
cat("Saved: output/adjusted_averages.csv\n")
cat("Saved: output/yougov_house_effects.csv\n\n")


# ============================================================
# SECTION 8: VISUALISATION
# ============================================================


# Figure 1 (method comparison dot plot): shows all four
#   estimates side by side for each party, using a dodged
#   point layout. Restricted to the main parties for
#   readability. Allows quick visual comparison of how much
#   the cluster adjustments shift the estimates relative to
#   the naive baseline.
#
# Figure 2 (YouGov house effects bar chart): horizontal bars
#   showing the signed difference between YouGov and the
#   cluster-weighted average for each party. Blue = YouGov
#   higher; red = YouGov lower. Reform and Green are
#   highlighted in the Word table as the standout findings.







# Reshape for plotting
plot_data <- comparison %>%
  pivot_longer(cols = all_of(party_cols),
               names_to  = "party",
               values_to = "share") %>%
  mutate(
    party_label  = party_labels[party],
    method       = factor(method, levels = c(
      "Naive weighted average",
      "Cluster-weighted average",
      "Effective N adjusted average",
      "YouGov (latest poll)"
    ))
  ) %>%
  filter(party %in% c("Lab", "Con", "LD", "Grn", "Ref")) %>%
  filter(!is.na(share))

method_colours <- c(
  "Naive weighted average"       = "grey60",
  "Cluster-weighted average"     = "#2C7BB6",
  "Effective N adjusted average" = "#1A9850",
  "YouGov (latest poll)"         = "#D73027"
)

# --- Figure 1: Dot plot comparing all methods by party ------

p1 <- ggplot(plot_data,
             aes(x = share, y = fct_reorder(party_label, share),
                 colour = method, shape = method)) +
  geom_point(size = 4, alpha = 0.9,
             position = position_dodge(width = 0.5)) +
  geom_text(aes(label = share),
            position = position_dodge(width = 0.5),
            hjust = -0.4, size = 3, show.legend = FALSE) +
  scale_colour_manual(values = method_colours) +
  scale_shape_manual(values = c(16, 17, 15, 18)) +
  scale_x_continuous(limits = c(0, 40),
                     labels = function(x) paste0(x, "%")) +
  labs(
    title    = "Polling Average — Naive vs Adjusted",
    subtitle = paste0("Last 30 days of 2026 polling | ",
                      format(today, "%d %B %Y")),
    x        = "Vote share (%)",
    y        = NULL,
    colour   = NULL,
    shape    = NULL,
    caption  = paste0(
      "Cluster-weighted: equal weight per cluster, corrects for panel overlap.\n",
      "Effective N: down-weights correlated polls within clusters.\n",
      "Source: Wikipedia — Opinion polling for the next UK general election")
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(colour = "grey40", size = 9),
    plot.caption     = element_text(colour = "grey50", size = 8),
    legend.position  = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank()
  )

ggsave(here("output", "fig_adjusted_average.png"),
       plot = p1, width = 11, height = 6, dpi = 300)
cat("Saved: output/fig_adjusted_average.png\n")


# --- Figure 2: YouGov house effects -------------------------

p2 <- house_effects %>%
  mutate(party_label = fct_reorder(party_label, house_effect)) %>%
  ggplot(aes(x = house_effect, y = party_label,
             fill = house_effect > 0)) +
  geom_col(alpha = 0.85) +
  geom_vline(xintercept = 0, linewidth = 0.8, colour = "grey20") +
  geom_text(aes(label = sprintf("%+.1f", house_effect),
                hjust = ifelse(house_effect >= 0, -0.3, 1.3)),
            size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c("TRUE" = "#2C7BB6", "FALSE" = "#D73027"),
                    guide = "none") +
  scale_x_continuous(limits = c(-10, 10),
                     labels = function(x) paste0(x, " pp")) +
  labs(
    title    = "YouGov House Effects",
    subtitle = "YouGov latest poll vs cluster-weighted average | +ve = YouGov higher",
    x        = "Difference (percentage points)",
    y        = NULL,
    caption  = "House effect = YouGov estimate minus cluster-weighted average"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(colour = "grey40", size = 9),
    plot.caption       = element_text(colour = "grey50", size = 8),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_blank()
  )

ggsave(here("output", "fig_yougov_house_effects.png"),
       plot = p2, width = 9, height = 5, dpi = 300)
cat("Saved: output/fig_yougov_house_effects.png\n")





library(flextable)
library(officer)

# ============================================================
# TABLE 1: Comparison of averaging methods
# ============================================================

ft_comparison <- comparison %>%
  mutate(method = case_when(
    method == "Naive weighted average"       ~ "Naive weighted",
    method == "Effective N adjusted average" ~ "Effective N adjusted",
    method == "Cluster-weighted average"     ~ "Cluster-weighted",
    method == "YouGov (latest poll)"         ~ "YouGov (latest poll)",
    TRUE ~ method
  )) %>%
  select(method, Lab, Con, LD, Grn, Ref, SNP, PC) %>%
  flextable() %>%
  set_header_labels(
    method = "Method",
    Lab    = "Labour",
    Con    = "Conservative",
    LD     = "Lib Dem",
    Grn    = "Green",
    Ref    = "Reform",
    SNP    = "SNP",
    PC     = "Plaid Cymru"
  ) %>%
  theme_vanilla() %>%
  set_table_properties(layout = "fixed") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2C7BB6") %>%
  color(part = "header", color = "white") %>%
  fontsize(size = 9, part = "all") %>%
  align(align = "center", part = "all") %>%
  align(j = "method", align = "left", part = "body") %>%
  # Highlight YouGov row
  bg(i = ~ method == "YouGov (latest poll)", bg = "#FFF3CD") %>%
  # Bold the cluster-weighted row as the main adjusted estimate
  bold(i = ~ method == "Cluster-weighted", part = "body") %>%
  width(j = "method", width = 1.5) %>%
  width(j = c("Lab", "Con", "LD", "Grn", "Ref", "SNP", "PC"),
        width = 0.75)

doc1 <- read_docx() %>%
  body_add_par("Table X: Polling Averages — Naive vs Adjusted Methods (Last 30 days, March 2026)",
               style = "heading 2") %>%
  body_add_flextable(ft_comparison)

print(doc1, target = here("output", "table_comparison.docx"))
cat("Saved: output/table_comparison.docx\n\n")


# ============================================================
# TABLE 2: YouGov house effects
# ============================================================

ft_house <- house_effects %>%
  select(party_label, cluster_wt, yougov, house_effect) %>%
  arrange(house_effect) %>%
  flextable() %>%
  set_header_labels(
    party_label  = "Party",
    cluster_wt   = "Cluster-weighted avg",
    yougov       = "YouGov latest",
    house_effect = "House effect (pp)"
  ) %>%
  theme_vanilla() %>%
  set_table_properties(layout = "fixed") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2C7BB6") %>%
  color(part = "header", color = "white") %>%
  fontsize(size = 9, part = "all") %>%
  align(align = "center", part = "all") %>%
  align(j = "party_label", align = "left", part = "body") %>%
  # Colour house effect column: red = YouGov lower, blue = YouGov higher
  color(i = ~ house_effect < 0, j = "house_effect", color = "#D73027") %>%
  color(i = ~ house_effect > 0, j = "house_effect", color = "#2C7BB6") %>%
  bold(j = "house_effect", part = "body") %>%
  # Highlight Reform and Green as the standout findings
  bg(i = ~ party_label == "Reform",  bg = "#FFE8E8") %>%
  bg(i = ~ party_label == "Green",   bg = "#E8F4E8") %>%
  width(j = "party_label",  width = 1.2) %>%
  width(j = "cluster_wt",   width = 1.4) %>%
  width(j = "yougov",       width = 1.2) %>%
  width(j = "house_effect", width = 1.2)

doc2 <- read_docx() %>%
  body_add_par("Table X: YouGov House Effects vs Cluster-weighted Average",
               style = "heading 2") %>%
  body_add_flextable(ft_house)

print(doc2, target = here("output", "table_house_effects.docx"))
cat("Saved: output/table_house_effects.docx\n")