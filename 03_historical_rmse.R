# ============================================================
# 03_historical_rmse.R
# Historical Polling Accuracy — RMSE Validation
# ============================================================
# Applies the same averaging function from 02_averages_30d.R
# to the 30 days before each past UK general election,
# then compares the predicted average to the actual result.
#


#

# ============================================================

library(tidyverse)
library(here)


polls <- read.csv(here("output", "polls_pre_election_30d.csv")) %>%
  mutate(
    end_date   = as.Date(end_date),
    start_date = as.Date(start_date)
  )


polls <- polls %>%
  mutate(Ref = case_when(
    !is.na(Ref)  ~ Ref,
    !is.na(Brx)  ~ Brx,
    !is.na(UKIP) ~ UKIP,
    TRUE ~ NA_real_
  ))


# ============================================================
# SECTION 2: ACTUAL ELECTION RESULTS
# ============================================================
# Hard-coded GB vote shares from each election.
# The right-populist party changes across elections:
#   2015 = UKIP, 2017 = UKIP, 2019 = Brexit Party, 2024 = Reform
#  Store all of these in 'Ref' so the function works
# consistently — the polls dataframe already does this.
# Sources: House of Commons Library election results.

actual_results <- tribble(
  ~election, ~election_date,  ~party, ~actual,
  
  
  # 2005 (5 May 2005)
  "2005", "2005-05-05", "Lab",   35.2,
  "2005", "2005-05-05", "Con",   32.4,
  "2005", "2005-05-05", "LD",    22.0,
  "2005", "2005-05-05", "Grn",    1.0,
  "2005", "2005-05-05", "SNP",    1.5,
  "2005", "2005-05-05", "PC",     0.6,
  "2005", "2005-05-05", "Ref",  2.2,  # UKIP 
  "2005", "2005-05-05", "Others",  5.1,
  
  ##2010 (6 May 2010)
  
  
  "2010", "2010-05-06", "Lab",   29.0,
  "2010", "2010-05-06", "Con",   36.1,
  "2010", "2010-05-06", "LD",    23.0,
  "2010", "2010-05-06", "Grn",    1.0,
  "2010", "2010-05-06", "SNP",    1.7,
  "2010", "2010-05-06", "PC",     0.6,
  "2010", "2010-05-06", "Ref",  3.1,  # UKIP  
  "2010", "2010-05-06", "Others",  5.5,

  # 2015 (7 May 2015)
  "2015", "2015-05-07", "Lab",   30.4,
  "2015", "2015-05-07", "Con",   36.9,
  "2015", "2015-05-07", "LD",     7.9,
  "2015", "2015-05-07", "Grn",    3.8,
  "2015", "2015-05-07", "SNP",    4.7,
  "2015", "2015-05-07", "PC",     0.6,
  "2015", "2015-05-07", "Ref", 12.6,  # UKIP
  "2015", "2015-05-07", "Others",  3.1, 
  

  # 2017 (8 June 2017)
  "2017", "2017-06-08", "Lab",   40.0,
  "2017", "2017-06-08", "Con",   42.4,
  "2017", "2017-06-08", "LD",     7.4,
  "2017", "2017-06-08", "Grn",    1.6,
  "2017", "2017-06-08", "SNP",    3.0,
  "2017", "2017-06-08", "PC",     0.5,
  "2017", "2017-06-08", "Ref",  1.8,
  "2017", "2017-06-08", "Others", 3.3,
  

  # 2019 (12 December 2019)
  "2019", "2019-12-12", "Lab",   32.2,
  "2019", "2019-12-12", "Con",   43.6,
  "2019", "2019-12-12", "LD",    11.6,
  "2019", "2019-12-12", "Grn",    2.7,
  "2019", "2019-12-12", "SNP",    3.9,
  "2019", "2019-12-12", "PC",     0.5,
  "2019", "2019-12-12", "Ref",  2.0,
  "2019", "2019-12-12", "Others", 3.5,

  # 2024 (4 July 2024)
  "2024", "2024-07-04", "Lab",   33.7,
  "2024", "2024-07-04", "Con",   23.7,
  "2024", "2024-07-04", "LD",    12.2,
  "2024", "2024-07-04", "Grn",    6.8,
  "2024", "2024-07-04", "SNP",    2.5,
  "2024", "2024-07-04", "PC",     0.7,
  "2024", "2024-07-04", "Ref",   14.3,
  "2024", "2024-07-04", "Others",   6.1 

  
) %>%
  mutate(election_date = as.Date(election_date))

cat("Actual results loaded:\n")
actual_results %>%
  pivot_wider(names_from = party, values_from = actual) %>%
  select(election, Con, Lab, LD, Grn, SNP, PC, Ref) %>%
  print()
cat("\n")


# ============================================================
# SECTION 3: AVERAGING FUNCTION
# ============================================================
# Identical weighted_avg helper and parameters from
# 02_averages_30d.R — ensuring like-for-like comparison.



weighted_avg <- function(x, w) {
  valid <- !is.na(x) & !is.na(w)
  if (sum(valid) == 0) return(NA_real_)
  sum(x[valid] * w[valid]) / sum(w[valid])
}

lambda     <- 0.04
party_cols <- c("Lab", "Con", "LD", "Grn", "SNP", "PC", "Ref")

compute_poll_average <- function(df, reference_date) {

  n_cap <- quantile(df$N, 0.90, na.rm = TRUE)

  df <- df %>%
    mutate(
      days_ago        = as.numeric(reference_date - end_date),
      recency_weight  = exp(-lambda * days_ago),
      n_weight        = pmin(N, n_cap),
      combined_weight = recency_weight * n_weight
    )

  tibble(
    method = c("Simple mean", "Recency weighted",
               "Sample-size weighted", "Combined (main)"),
    Lab = c(
      mean(df$Lab, na.rm = TRUE),
      weighted_avg(df$Lab, df$recency_weight),
      weighted_avg(df$Lab, df$n_weight),
      weighted_avg(df$Lab, df$combined_weight)
    ),
    Con = c(
      mean(df$Con, na.rm = TRUE),
      weighted_avg(df$Con, df$recency_weight),
      weighted_avg(df$Con, df$n_weight),
      weighted_avg(df$Con, df$combined_weight)
    ),
    LD = c(
      mean(df$LD, na.rm = TRUE),
      weighted_avg(df$LD, df$recency_weight),
      weighted_avg(df$LD, df$n_weight),
      weighted_avg(df$LD, df$combined_weight)
    ),
    Grn = c(
      mean(df$Grn, na.rm = TRUE),
      weighted_avg(df$Grn, df$recency_weight),
      weighted_avg(df$Grn, df$n_weight),
      weighted_avg(df$Grn, df$combined_weight)
    ),
    SNP = c(
      mean(df$SNP, na.rm = TRUE),
      weighted_avg(df$SNP, df$recency_weight),
      weighted_avg(df$SNP, df$n_weight),
      weighted_avg(df$SNP, df$combined_weight)
    ),
    PC = c(
      mean(df$PC, na.rm = TRUE),
      weighted_avg(df$PC, df$recency_weight),
      weighted_avg(df$PC, df$n_weight),
      weighted_avg(df$PC, df$combined_weight)
    ),
    Ref = c(
      mean(df$Ref, na.rm = TRUE),
      weighted_avg(df$Ref, df$recency_weight),
      weighted_avg(df$Ref, df$n_weight),
      weighted_avg(df$Ref, df$combined_weight)
    )
  ) %>%
    mutate(across(all_of(party_cols), ~ round(., 2)))
}


# ============================================================
# SECTION 4: APPLY TO EACH PAST ELECTION
# ============================================================
# Loop through each election, filter polls to the 30-day
# window before polling day, compute all four averages.

elections <- list(
  list(year = "2005", date = as.Date("2005-05-05")),
  list(year = "2010", date = as.Date("2010-05-06")),
  list(year = "2015", date = as.Date("2015-05-07")),
  list(year = "2017", date = as.Date("2017-06-08")),
  list(year = "2019", date = as.Date("2019-12-12")),
  list(year = "2024", date = as.Date("2024-07-04"))
)
all_predictions <- list()

for (el in elections) {

  yr     <- el$year
  edate  <- el$date
  cutoff <- edate - 30

  polls_window <- polls %>%
    filter(Area == "GB" | is.na(Area)) %>%
    filter(MRP == "No") %>%
    filter(!is.na(end_date)) %>%
    filter(end_date >= cutoff, end_date < edate)

  cat(sprintf(
    "Election %s: %d polls between %s and %s\n",
    yr, nrow(polls_window),
    format(cutoff), format(edate - 1)
  ))

  if (nrow(polls_window) == 0) {
    cat(sprintf("  WARNING: No polls found for %s — skipping\n", yr))
    next
  }

  avgs <- compute_poll_average(polls_window, edate) %>%
    mutate(election = yr, n_polls = nrow(polls_window))

  all_predictions[[yr]] <- avgs
}

predictions <- bind_rows(all_predictions)

cat("\nPredictions (combined method):\n")
predictions %>%
  filter(method == "Combined (main)") %>%
  select(election, n_polls, Lab, Con, LD, Grn, Ref) %>%
  print()
cat("\n")






# ============================================================
# SECTION 5: CALCULATE RMSE
# ============================================================
# Join predictions to actuals, compute error per party,
# then aggregate to RMSE per election x method.

# Two RMSE summaries are produced:
#   rmse_by_election — RMSE per election x method (6 x 4 rows)
#   rmse_overall     — RMSE pooled across all elections per
#                      method (4 rows), used to identify the
#                      best-performing method overall


predictions_long <- predictions %>%
  pivot_longer(cols = all_of(party_cols),
               names_to  = "party",
               values_to = "predicted")




errors <- predictions_long %>%
  left_join(
    actual_results %>% select(election, party, actual),
    by = c("election", "party")
  ) %>%
  filter(!is.na(actual), !is.na(predicted)) %>%
  mutate(
    error    = predicted - actual,   # +ve = overestimate
    sq_error = error ^ 2
  )



party_labels <- c(
  "Lab" = "Labour",
  "Con" = "Conservative",
  "LD"  = "Lib Dem",
  "Grn" = "Green",
  "SNP" = "SNP",
  "PC"  = "Plaid Cymru",
  "Ref" = "Reform/UKIP/Brexit"
)


errors <- errors %>%
  mutate(party_label = case_when(
    party == "Ref" & election %in% c("2005", "2010", "2015", "2017") ~ "UKIP",
    party == "Ref" & election == "2019" ~ "Brexit Party",
    party == "Ref" & election == "2024" ~ "Reform",
    TRUE ~ party_labels[party]
  ))

errors <- errors %>%
  mutate(party_label = case_when(
    party == "Ref" & election %in% c("2005", "2010", "2015", "2017") ~ "UKIP",
    party == "Ref" & election == "2019" ~ "Brexit Party",
    party == "Ref" & election == "2024" ~ "Reform",
    TRUE ~ party_labels[party]
  ))

# RMSE per election x method
rmse_by_election <- errors %>%
  group_by(election, method, n_polls) %>%
  summarise(
    RMSE          = round(sqrt(mean(sq_error)), 2),
    mean_error    = round(mean(error), 2),
    max_abs_error = round(max(abs(error)), 2),
    .groups = "drop"
  ) %>%
  arrange(election, RMSE)

cat("-------------------------------------------------------\n")
cat("RMSE by election and method (lower = more accurate):\n")
cat("-------------------------------------------------------\n\n")
print(rmse_by_election)
cat("\n")



ft_rmse <- rmse_by_election %>%
  mutate(method = str_remove(method, " \\(main\\)")) %>%
  flextable() %>%
  set_header_labels(
    election      = "Election",
    method        = "Method",
    n_polls       = "Number of Polls",
    RMSE          = "RMSE",
    mean_error    = "Mean Error",
    max_abs_error = "Max Abs. Error"
  ) %>%
  theme_vanilla() %>%
  set_table_properties(layout = "fixed") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2C7BB6") %>%
  color(part = "header", color = "white") %>%
  fontsize(size = 9, part = "all") %>%
  align(align = "center", part = "all") %>%
  align(j = "method", align = "left", part = "body") %>%
  width(j = "election",      width = 0.7)  %>%
  width(j = "method",        width = 1.6)  %>%
  width(j = "n_polls",       width = 1.0)  %>%
  width(j = "RMSE",          width = 0.7)  %>%
  width(j = "mean_error",    width = 0.9)  %>%
  width(j = "max_abs_error", width = 1.0)

doc <- read_docx() %>%
  body_add_par("Table 3: RMSE by Election and Method",
               style = "heading 2") %>%
  body_add_flextable(ft_rmse)

print(doc, target = here("output", "table_rmse_by_election.docx"))
cat("Saved: output/table_rmse_by_election.docx\n")


# Overall RMSE across all elections
rmse_overall <- errors %>%
  group_by(method) %>%
  summarise(
    overall_RMSE       = round(sqrt(mean(sq_error)), 2),
    overall_mean_error = round(mean(error), 2),
    .groups = "drop"
  ) %>%
  arrange(overall_RMSE)

cat("-------------------------------------------------------\n")
cat("Overall RMSE across all four elections:\n")
cat("-------------------------------------------------------\n\n")
print(rmse_overall)
cat("\n")

write_csv(errors,           here("output", "prediction_errors.csv"))
write_csv(rmse_by_election, here("output", "rmse_by_election.csv"))
write_csv(rmse_overall,     here("output", "rmse_overall.csv"))



# ============================================================
# SECTION 6: VISUALISATION
# ============================================================

party_colours <- c(
  "Lab" = "#E4003B", "Con" = "#0087DC", "LD"  = "#FAA61A",
  "Grn" = "#02A95B", "SNP" = "#FDF38E", "PC"  = "#3F8428",
  "Ref" = "#12B6CF"
)
party_labels <- c(
  "Lab" = "Labour",    "Con" = "Conservative", "LD"  = "Lib Dem",
  "Grn" = "Green",     "SNP" = "SNP",          "PC"  = "Plaid Cymru",
  "Ref" = "Reform/UKIP/Brexit"
)

# --- Figure 1: Predicted vs Actual --------------------------
# Each point is one party. Points on the dashed line = perfect.
# Above the line = overestimate, below = underestimate.

p1 <- errors %>%
  filter(method == "Combined (main)") %>%
  mutate(election_label = paste0(election, " GE")) %>%
  ggplot(aes(x = actual, y = predicted, colour = party)) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", colour = "grey50", linewidth = 0.7) +
  geom_point(size = 3.5, alpha = 0.85) +
  geom_text(aes(label = party_label),
            vjust = -0.7, size = 2.6, show.legend = FALSE) +
  facet_wrap(~ election_label, ncol = 2) +
  scale_colour_manual(values = party_colours) +
  scale_x_continuous(limits = c(0, 50),
                     labels = function(x) paste0(x, "%")) +
  scale_y_continuous(limits = c(0, 50),
                     labels = function(x) paste0(x, "%")) +
  labs(
    title    = "Polling Average vs Actual Result",
    subtitle = "Combined weighted average, 30-day window | Dashed line = perfect prediction",
    x = "Actual result (%)", y = "Polling average (%)",
    caption  = "Source: Wikipedia polling tables; House of Commons Library"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "grey40", size = 9),
        plot.caption = element_text(colour = "grey50", size = 8),
        legend.position = "none", strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank())

ggsave(here("output", "fig_predicted_vs_actual.png"),
       plot = p1, width = 10, height = 8, dpi = 300)



# --- Figure 2: Error bars -----------------------------------
# +ve bar = polls overestimated that party.
# -ve bar = polls underestimated that party.

p2 <- errors %>%
  filter(method == "Combined (main)") %>%
  mutate(election_label = paste0(election, " GE")) %>%
  ggplot(aes(x = party_label, y = error, fill = party)) +
  geom_col(alpha = 0.85) +
  geom_hline(yintercept = 0, linewidth = 0.7, colour = "grey20") +
  geom_text(aes(label = sprintf("%+.1f", error),
                vjust = ifelse(error >= 0, -0.3, 1.3)),
            size = 3, fontface = "bold") +
  facet_wrap(~ election_label, ncol = 2) +
  scale_fill_manual(values = party_colours) +
  scale_y_continuous(limits = c(-10, 10),
                     labels = function(x) paste0(x, " pp")) +
  labs(
    title    = "Polling Error by Party and Election",
    subtitle = "Combined weighted average, 30-day window | +ve = overestimate, -ve = underestimate",
    x = NULL, y = "Error (percentage points)",
    caption  = "Source: Wikipedia polling tables; House of Commons Library"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "grey40", size = 9),
        plot.caption = element_text(colour = "grey50", size = 8),
        legend.position = "none", strip.text = element_text(face = "bold"),
        axis.text.x = element_text(angle = 35, hjust = 1, size = 8),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank())

ggsave(here("output", "fig_polling_errors.png"),
       plot = p2, width = 10, height = 8, dpi = 300)



# --- Figure 3: RMSE by method across elections --------------
# Key chart — shows combined method outperforms simpler ones,
# justifying its use as the main model.

dodge <- position_dodge(width = 0.3)

p3 <- rmse_by_election %>%
  ggplot(aes(x = election, y = RMSE,
             colour = method, group = method)) +
  geom_line(linewidth = 1.0, position = dodge, alpha = 0.7) +
  geom_point(size = 4.5, position = dodge) +
  scale_colour_brewer(palette = "Set2") +
  scale_y_continuous(limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.10)),
                     labels = function(x) paste0(x, " pp")) +
  labs(
    title    = "RMSE by Averaging Method and Election",
    subtitle = "Lower RMSE = more accurate | Validates choice of combined weighted average as main model",
    x        = "Election",
    y        = "RMSE (percentage points)",
    colour   = "Method",
    caption  = "RMSE across Lab, Con, LD, Green, SNP, PC, Reform/UKIP/Brexit"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title         = element_text(face = "bold", size = 15),
    plot.subtitle      = element_text(colour = "grey40", size = 10),
    plot.caption       = element_text(colour = "grey50", size = 9),
    axis.text          = element_text(size = 12),
    axis.title         = element_text(size = 12),
    legend.text        = element_text(size = 11),
    legend.position    = "bottom",
    panel.grid.minor   = element_blank()
  )

ggsave(here("output", "fig_rmse_by_method.png"),
       plot = p3, width = 11, height = 7, dpi = 300)



