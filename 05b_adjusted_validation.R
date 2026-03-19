# ============================================================
# 05b_adjusted_validation.R
# Historical Validation of Cluster-Adjusted Average
# ============================================================
# Tests whether the cluster-weighted and effective N adjusted
# averages from 05_adjusted_average.R produce lower RMSE
# than the naive combined weighted average when applied to
# the 30 days before the 2024 general election.

#
# Requires: polls_pre_election_30d.csv (from 03_historical_rmse.R)
#           cluster_assignments.csv    (from 04_clustering.R)
# ============================================================

library(tidyverse)
library(here)
library(flextable)
library(officer)
library(ggnewscale)




# ============================================================
# SECTION 1: LOAD DATA
# ============================================================

# Historical pre-election polls
polls_hist <- read.csv(here("output", "polls_pre_election_30d.csv")) %>%
  mutate(
    end_date   = as.Date(end_date),
    start_date = as.Date(start_date)
  )

# Cluster assignments from 2026 analysis
clusters <- read.csv(here("output", "cluster_assignments.csv"))

# Filter to 2024 election window only
election_date <- as.Date("2024-07-04")
cutoff_date   <- election_date - 30

polls_2024 <- polls_hist %>%
  filter(election == "2024") %>%
  filter(!is.na(end_date)) %>%
  filter(end_date >= cutoff_date, end_date < election_date)

cat(sprintf("2024 pre-election polls: %d\n", nrow(polls_2024)))
cat(sprintf("Date range: %s to %s\n\n",
            format(min(polls_2024$end_date)),
            format(max(polls_2024$end_date))))

# Join cluster assignments
polls_2024 <- polls_2024 %>%
  left_join(clusters %>% mutate(org = gsub(" \\(.*\\)", "", org)), by = "org")

# Report any pollsters without cluster assignments
missing <- polls_2024 %>% filter(is.na(cluster))
if (nrow(missing) > 0) {
  cat(sprintf(
    "NOTE: %d polls from %d pollster(s) have no 2026 cluster assignment:\n",
    nrow(missing), n_distinct(missing$org)
  ))
  cat(paste(unique(missing$org), collapse = ", "), "\n")
  cat("These polls will be included in naive average only.\n\n")
} else {
  cat("All 2024 pollsters matched to cluster assignments.\n\n")
}

# Actual 2024 results
actual_2024 <- tribble(
  ~party, ~actual,
  "Lab",   33.7,
  "Con",   23.7,
  "LD",    12.2,
  "Grn",    6.8,
  "SNP",    2.5,
  "PC",     0.7,
  "Ref",   14.3
)

party_cols <- c("Lab", "Con", "LD", "Grn", "SNP", "PC", "Ref")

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
# SECTION 2: SHARED PARAMETERS
# ============================================================


# Uses the same lambda and 90th-percentile sample size cap as
# scripts 02, 03 and 05, ensuring like-for-like comparison
# across all averaging methods. Recency weights are calculated
# relative to the election date rather than today, so polls
# closer to polling day receive more weight — consistent with
# the approach in script 03's compute_poll_average() function.




lambda <- 0.04
n_cap  <- quantile(polls_2024$N, 0.90, na.rm = TRUE)

cat(sprintf("Sample size cap (90th percentile): %d\n\n", round(n_cap)))

weighted_avg <- function(x, w) {
  valid <- !is.na(x) & !is.na(w)
  if (sum(valid) == 0) return(NA_real_)
  sum(x[valid] * w[valid]) / sum(w[valid])
}

# Add weights to all polls
polls_2024 <- polls_2024 %>%
  mutate(
    days_ago        = as.numeric(election_date - end_date),
    recency_weight  = exp(-lambda * days_ago),
    n_weight        = pmin(N, n_cap),
    combined_weight = recency_weight * n_weight
  )


# ============================================================
# SECTION 3: NAIVE WEIGHTED AVERAGE
# ============================================================


# Computes the baseline combined recency-and-sample-size
# weighted average across all polls in the 2024 window,
# including those without cluster assignments. This is the
# direct equivalent of the naive average from script 02
# applied to the 2024 pre-election data.


naive_avg <- polls_2024 %>% 
  summarise(across(all_of(party_cols), ~round(weighted_avg(.x, combined_weight), 1))) %>% 
  mutate(method = "Naive weighted average", .before = 1)

cat("Naive weighted average (2024 pre-election):\n")
print(naive_avg)
cat("\n")


# ============================================================
# SECTION 4: CLUSTER-WEIGHTED AVERAGE
# ============================================================
# Only use polls that have a cluster assignment

# Mirrors the two-stage approach from script 05:
#   Step 1 — weighted average within each cluster
#   Step 2 — equal-weight average across clusters

polls_2024_clustered <- polls_2024 %>% filter(!is.na(cluster))

n_clusters <- n_distinct(polls_2024_clustered$cluster)
cat(sprintf("Clusters represented in 2024 data: %d\n\n", n_clusters))

# Step 1: within-cluster weighted average
cluster_avgs_2024 <- polls_2024_clustered %>%
  group_by(cluster) %>%
  summarise(
    across(all_of(party_cols),
           ~ weighted_avg(., combined_weight)),
    n_polls     = n(),
    n_pollsters = n_distinct(org),
    members     = paste(unique(org), collapse = ", "),
    .groups = "drop"
  )

cat("Within-cluster averages (2024):\n")
print(cluster_avgs_2024 %>%
        select(cluster, members, n_polls, Lab, Con, LD, Grn, Ref))
cat("\n")

# Step 2: equal-weight average across clusters

cluster_weighted_avg <- polls_2024_clustered %>% 
  summarise(across(all_of(party_cols), ~ round(mean(.x, na.rm=TRUE),1))) %>% 
  mutate(method = "Cluster weighted average", .before = 1)


cat("Cluster-weighted average (2024):\n")
print(cluster_weighted_avg)
cat("\n")


# ============================================================
# SECTION 5: EFFECTIVE N ADJUSTMENT
# ============================================================

# Replicates the effective N procedure from script 05 but
# using only the 2024 pre-election pollsters. The ICC is
# recalculated from the 2024 data rather than imported from
# script 05, because the set of pollsters — and therefore
# the within-cluster correlations — may differ between the
# 2024 pre-election window and the 2026 current window.
# The same formula applies: n_eff = N / (1 + (k-1) * ICC),
# with the n_eff weight capped at its own 90th percentile
# before being combined with the recency weight.





# Build pollster-level mean share matrix for 2024 clustered polls

pollster_matrix_2024 <- polls_2024_clustered %>%
  group_by(org, cluster) %>%
  summarise(across(all_of(party_cols),
                   ~ mean(., na.rm = TRUE)),
            .groups = "drop")


# Compute mean intra-cluster correlation from the 2024 pollster matrix

calc_icc <- function(cluster_id, pm) {
  members <- pm %>% filter(cluster == cluster_id)
  if (nrow(members) < 2) return(0)
  mat <- members %>%
    select(all_of(party_cols)) %>%
    as.matrix()
  cor_mat <- cor(t(mat), use = "pairwise.complete.obs")
  upper   <- cor_mat[upper.tri(cor_mat)]
  mean(upper, na.rm = TRUE)
}

cluster_icc_2024 <- tibble(
  cluster = unique(pollster_matrix_2024$cluster)
) %>%
  mutate(
    icc         = map_dbl(cluster, calc_icc, pm = pollster_matrix_2024),
    n_pollsters = map_int(cluster,
                          ~ sum(pollster_matrix_2024$cluster == .))
  )

cat("Intra-cluster correlations (2024):\n")
print(cluster_icc_2024)
cat("\n")


# Apply effective N formula and cap at 90th percentile before weighting

polls_2024_clustered <- polls_2024_clustered %>%
  left_join(cluster_icc_2024 %>% select(cluster, icc, n_pollsters),
            by = "cluster") %>%
  mutate(
    n_eff        = N / (1 + (n_pollsters - 1) * icc),
    n_eff_cap    = quantile(n_eff, 0.90, na.rm = TRUE),
    n_eff_weight = recency_weight * pmin(n_eff, n_eff_cap)
  )

eff_n_avg <- polls_2024_clustered %>% 
  summarise(across(all_of(party_cols), ~round(weighted_avg(.x, n_eff_weight), 1))) %>% 
  mutate(method = "Effective N adjusted average", .before = 1)



cat("Effective N adjusted average (2024):\n")
print(eff_n_avg)
cat("\n")


# ============================================================
# SECTION 6: CALCULATE RMSE FOR ALL THREE METHODS
# ============================================================



# Stacks the three method estimates, pivots to long format,
# joins the actual 2024 results, and computes signed errors
# (predicted minus actual) and squared errors for each
# party-method combination.

comparison_2024 <- bind_rows(naive_avg, cluster_weighted_avg, eff_n_avg)

# Pivot to long, join actuals, compute errors
errors_2024 <- comparison_2024 %>%
  pivot_longer(cols = all_of(party_cols),
               names_to  = "party",
               values_to = "predicted") %>%
  left_join(actual_2024, by = "party") %>%
  filter(!is.na(actual), !is.na(predicted)) %>%
  mutate(
    party_label = party_labels[party],
    error       = predicted - actual,
    sq_error    = error ^ 2
  )

# RMSE per method
rmse_2024 <- errors_2024 %>%
  group_by(method) %>%
  summarise(
    RMSE          = round(sqrt(mean(sq_error)), 2),
    mean_error    = round(mean(error), 2),
    max_abs_error = round(max(abs(error)), 2),
    .groups = "drop"
  ) %>%
  arrange(RMSE)

cat("-------------------------------------------------------\n")
cat("RMSE comparison — 2024 election (lower = more accurate):\n")
cat("-------------------------------------------------------\n\n")
print(rmse_2024)
cat("\n")

# Per-party errors for the main methods
cat("-------------------------------------------------------\n")
cat("Per-party errors (predicted minus actual):\n")
cat("-------------------------------------------------------\n\n")
errors_2024 %>%
  select(method, party_label, predicted, actual, error) %>%
  mutate(method = str_remove(method, " average| adjusted average")) %>%
  pivot_wider(names_from = method,
              values_from = c(predicted, error)) %>%
  select(party_label, actual,
         starts_with("predicted"),
         starts_with("error")) %>%
  print()
cat("\n")

write_csv(errors_2024, here("output", "validation_errors_2024.csv"))
write_csv(rmse_2024,   here("output", "validation_rmse_2024.csv"))
cat("Saved: output/validation_errors_2024.csv\n")
cat("Saved: output/validation_rmse_2024.csv\n\n")


# ============================================================
# SECTION 7: VISUALISATION
# ============================================================

#Figure 1 (predicted vs actual dot plot): shows all three
#   method estimates alongside the actual result for each
#   party.

# Figure 2 (RMSE bar chart): horizontal bars showing the
#   overall RMSE for each method, sorted from lowest to
#   highest. Provides a clean single-number summary of
#   which method performed best in the 2024 validation,
#   and is the figure referenced in the Part III discussion






# --- Figure 1: Predicted vs actual by method ----------------
party_colours_plot <- c(
  "Labour"       = "#E4003B",
  "Conservative" = "#0087DC",
  "Reform"       = "#12B6CF",
  "Lib Dem"      = "#FAA61A",
  "Green"        = "#02A95B",
  "SNP"          = "#FDF38E",
  "Plaid Cymru"  = "#3F8428"
)

method_colours <- c(
  "Naive weighted average"       = "grey60",
  "Cluster-weighted average"     = "#2C7BB6",
  "Effective N adjusted average" = "#1A9850"
)

# Separate actual results for the party-coloured marker
actuals_2024 <- errors_2024 %>%
  distinct(party_label, actual) %>%
  mutate(party_label = fct_reorder(party_label, actual))

p1 <- errors_2024 %>%
  mutate(
    method      = factor(method, levels = names(method_colours)),
    party_label = fct_reorder(party_label, actual)
  ) %>%
  ggplot(aes(y = party_label)) +
  
  # Actual result — party-coloured star at true vote share
  geom_point(data = actuals_2024,
             aes(x = actual, colour = party_label),
             shape = 18, size = 6, show.legend = FALSE) +
  scale_colour_manual(values = party_colours_plot) +
  
  # Method estimates
  ggnewscale::new_scale_colour() +
  geom_point(aes(x = predicted, colour = method, shape = method),
             size = 3.5, alpha = 0.9,
             position = position_dodge(width = 0.5)) +
  geom_text(aes(x = predicted, label = predicted, colour = method),
            position = position_dodge(width = 0.5),
            hjust = -0.4, size = 2.8, show.legend = FALSE) +
  scale_colour_manual(values = method_colours) +
  scale_shape_manual(values = c(16, 17, 15)) +
  scale_x_continuous(limits = c(0, 45),
                     labels = function(x) paste0(x, "%")) +
  labs(
    title    = "2024 Polling Estimates vs Actual Result",
    subtitle = "30-day pre-election window | Diamond = actual result (party colour)",
    x        = "Vote share (%)",
    y        = NULL,
    colour   = NULL,
    shape    = NULL,
    caption  = paste0(
      "Cluster assignments derived from 2026 polling data — see caveat in text.\n",
      "Source: Wikipedia polling tables; House of Commons Library")
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(colour = "grey40", size = 9),
    plot.caption       = element_text(colour = "grey50", size = 8),
    legend.position    = "bottom",
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_blank()
  )

ggsave(here("output", "fig_validation_2024.png"),
       plot = p1, width = 11, height = 6, dpi = 300)
cat("Saved: output/fig_validation_2024.png\n")

# --- Figure 2: RMSE comparison bar chart --------------------

p2 <- rmse_2024 %>%
  mutate(
    method = str_remove(method, " average| adjusted average"),
    method = fct_reorder(method, RMSE)
  ) %>%
  ggplot(aes(x = RMSE, y = method, fill = method)) +
  geom_col(alpha = 0.85, width = 0.5) +
  geom_text(aes(label = sprintf("%.2f pp", RMSE)),
            hjust = -0.2, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c(
    "Naive weighted"       = "grey60",
    "Cluster-weighted"     = "#2C7BB6",
    "Effective N adjusted" = "#1A9850"
  ), guide = "none") +
  scale_x_continuous(limits = c(0, 8),
                     labels = function(x) paste0(x, " pp")) +
  labs(
    title    = "RMSE by Averaging Method — 2024 Election Validation",
    subtitle = "Lower RMSE = more accurate | Across Lab, Con, LD, Green, SNP, PC, Reform",
    x        = "RMSE (percentage points)",
    y        = NULL,
    caption  = "Cluster assignments derived from 2026 polling data — see caveat in text."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(colour = "grey40", size = 9),
    plot.caption     = element_text(colour = "grey50", size = 8),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank()
  )

ggsave(here("output", "fig_validation_rmse.png"),
       plot = p2, width = 9, height = 4, dpi = 300)
cat("Saved: output/fig_validation_rmse.png\n\n")

cat("=======================================================\n")
cat("  VALIDATION COMPLETE\n")
cat("  CSV outputs:\n")
cat("    output/validation_errors_2024.csv\n")
cat("    output/validation_rmse_2024.csv\n")
cat("  Figures:\n")
cat("    output/fig_validation_2024.png\n")
cat("    output/fig_validation_rmse.png\n")
cat("=======================================================\n")
